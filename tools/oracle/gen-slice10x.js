#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10x" (Transform, Imposter, Illusion, Revival Blessing, Imprison, Copycat, Instruct, Fusion Bolt and Fusion Flare) and records each
// on Showdown.
//
// About 14% of the battles are plain random play with the nine entries sprinkled on the sets (and Ditto, Zoroark and the Ogerpon and Terapagos formes among the
// species); the rest are scripted openings of one kind each (a pair of choices per decision point; the random policy takes over when the script ends, and a
// script Showdown rejects is repaired with the next candidate, or cut to its longest accepted prefix):
//   revive       Revival Blessing on most of both teams, in weak teams that lose members early (the revive request, with and without a bench; a slow user whose foe
//                explodes first, so that the foe's faint is flagged only after the revive)
//   transform    Transform by a Ditto (or another user) into a boosted foe, a foe with a Substitute, another Ditto, a Terastallized Ogerpon or Terapagos, an
//                Illusion holder; then the copied moves, a switch-out (the revert), a Tera of the copy and a copied ability that starts (Intimidate)
//   imposter     Imposter on a lead and on a switch-in (against a Substitute, a boosted foe, a fainted foe, an Illusion holder, another Imposter)
//   illusion     Illusion on Zoroark and Zoroark-Hisui with the last unfainted party member as the mask (an Ogerpon at the end of the party with a Tera,
//                Neutralizing Gas, a hit that ends it, a faint) against Transform and Imposter users
//   imprison     Imprison against a foe that shares moves (the faster Imprison makes the foe's chosen shared move `cant`), with Pressure on the foe, and with a scripted
//                choice of an imprisoned move (Showdown refuses it; the repair takes another)
//   copycat      Copycat after every kind of last move (none yet, a move with failcopycat, Protect, a charge move, a status move, Struggle)
//   instruct     Instruct on a Quick Claw holder, a Choice item holder, a move out of PP (Revival Blessing), a charge move, a recharge move, Protect, Encore, Struggle
//   fusion       Fusion Bolt and Fusion Flare on both sides in both orders, after a miss, a Protect, and through Copycat and Instruct
//
// Usage: node gen-slice10x.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10x-<seed>.json and slice10x-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is
// computed by wrapping Showdown's own methods (observation only).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { BattleActions } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-actions'));
const { record } = require('./record.js');
const { makeScenario } = require('./gen-slice1.js');
const { assign: assign5 } = require('./gen-slice5.js');

const dex = Dex.mod('gen9');

function mulberry32(seed) {
	let a = seed >>> 0;
	return function () {
		a = (a + 0x6D2B79F5) >>> 0;
		let t = a;
		t = Math.imul(t ^ (t >>> 15), t | 1);
		t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
		return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
	};
}

const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';
const teamMoves = new Set(), teamAbilities = new Set(), teamSpecies = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100001);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasAb = (id) => pool.abilities.includes(id);
	const hasIt = (id) => pool.items.includes(id);
	const hasSp = (id) => pool.species.includes(id);
	const short = (sc) => sc.teams[0].length !== 6 || sc.teams[1].length !== 6;
	let scenario = assign5(scenario0, pool, seed);
	for (let k = 1; short(scenario) && k < 30; k++) {
		const s2 = seed + 1000003 * k;
		scenario = assign5(makeScenario(s2, 'gen9ou', pool), pool, s2);
	}
	delete scenario.choices;
	scenario.tera = true;
	scenario.teraChance = Math.round((0.1 + 0.1 * int(5)) * 10) / 10;
	const mv = (id) => dex.moves.get(id);
	const speciesName = (id) => dex.species.get(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const only = (ids) => ids.filter(has);
	const itemsOnly = (ids) => ids.filter(hasIt);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !['transform', 'copycat', 'revivalblessing', 'imprison'].includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination', 'fusionbolt', 'fusionflare'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const inertPool = pool.moves.filter(id => inert(id) && mv(id).category === 'Status' ? quiet.includes(id) : inert(id));
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet.length ? quiet : inertPool); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const put = (s, id) => {
		if (!id || !has(id) || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const species = (s, id) => { if (hasSp(id)) s.species = speciesName(id); };
	// every forme with its item and ability (team acceptance is the recorder's: unvalidated, but a forme without its item is not what Showdown would play)
	const forme = (s, id) => {
		if (!hasSp(id)) return;
		species(s, id);
		const sp = dex.species.get(id);
		if (sp.requiredItem && hasIt(dex.items.get(sp.requiredItem).id)) item(s, dex.items.get(sp.requiredItem).id);
		else if (sp.requiredItems) item(s, dex.items.get(sp.requiredItems[0]).id);
		if (sp.abilities && sp.abilities['0'] && hasAb(dex.abilities.get(sp.abilities['0']).id)) ab(s, dex.abilities.get(sp.abilities['0']).id);
	};
	const ILLUSIONISTS = ['zoroark', 'zoroarkhisui'].filter(hasSp);
	const MASKED = ['ogerpon', 'ogerponcornerstone', 'ogerponwellspring'].filter(hasSp);

	const KIT = only(['transform', 'copycat', 'instruct', 'imprison', 'revivalblessing', 'fusionbolt', 'fusionflare', 'substitute', 'encore', 'protect', 'swordsdance', 'nastyplot', 'quiverdance',
		'focusenergy', 'hyperbeam', 'solarbeam', 'sleeptalk', 'rest', 'thunderwave', 'taunt', 'recover', 'roost', 'extremespeed']);
	const MINE = only(['transform', 'copycat', 'instruct', 'imprison', 'revivalblessing', 'fusionbolt', 'fusionflare']);
	const SPRINKLE = itemsOnly(['quickclaw', 'choicescarf', 'focussash', 'leftovers', 'lifeorb', 'sitrusberry', 'lumberry', 'mentalherb', 'powerherb']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 40) item(s, pick(SPRINKLE));
		if (int(100) < 50) put(s, pick(MINE));
		if (int(100) < 25) put(s, pick(KIT));
		if (int(100) < 7) ab(s, pick(['imposter', 'illusion', 'neutralizinggas']));
		if (int(100) < 5) species(s, pick(['ditto', 'zoroark', 'zoroarkhisui']));
		if (int(100) < 3) forme(s, pick(MASKED.concat(['terapagos'])));
	}
	const kinds = [
		['random', 14], ['revive', 14], ['transform', 18], ['imposter', 10], ['illusion', 12], ['imprison', 10], ['copycat', 8], ['instruct', 9], ['fusion', 8],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const forced = process.env.SLICE10X_KIND;
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (forced) kind = forced;
	lastKind = kind;
	const noteTeams = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) { for (const m of s.moves) teamMoves.add(m); teamAbilities.add(dex.abilities.get(s.ability).id); teamSpecies.add(dex.species.get(s.species).id); } };
	if (kind === 'random') { noteTeams(); return scenario; }

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
	const hIdx = hIsA ? aIdx : bIdx;
	const benchH = (i) => scenario.teams[hIdx][i], benchO = (i) => scenario.teams[1 - hIdx][i];
	const duoRaw = (a, b) => { const p = [null, null]; p[aIdx] = a; p[bIdx] = b; return p; };
	const hc = (h, o) => (hIsA ? duoRaw(h, o) : duoRaw(o, h));
	const full = () => { const p = [null, null]; p[aIdx] = 'team 123456'; p[bIdx] = 'team 123456'; return p; };
	const speciesPair = (aFaster, levelA, levelB) => {
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, levelA, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, levelB, 0) + 10 : speStat(b, levelB, 0) > sa + 10));
			if (bs.length) { species(A, a); species(B, pick(bs)); return; }
		}
		species(A, pick(real)); species(B, pick(real));
	};
	// H is faster when hFast
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const boosters = only(['swordsdance', 'nastyplot', 'calmmind', 'dragondance', 'quiverdance', 'focusenergy', 'bulkup', 'agility']);
	const weak = (s, level) => { steady(s, level, 0); s.evs.hp = 0; s.evs.def = 0; s.evs.spd = 0; };

	if (kind === 'revive') {
		const v = int(4);
		duel(int(2) === 0, 60 + int(40), 100);
		// weak teams that lose members early; Revival Blessing on most members of one side, some of the other
		for (let i = 0; i < 6; i++) {
			for (const sd of [0, 1]) {
				const s = scenario.teams[sd][i];
				if (i > 0 && int(100) < 70) weak(s, 5 + int(30));
				if (int(100) < (sd === hIdx ? 85 : 35)) put(s, 'revivalblessing');
			}
		}
		set(H, 'revivalblessing', strike(), strike(), idle());
		set(O, strikeAt(H), strikeAt(H), strike(), v === 3 ? 'revivalblessing' : idle());
		scenario.choices = [full()];
		if (v === 2 && has('explosion')) {
			// a slow Blessing user and a fast foe that explodes first: the foe's faint is flagged at the end of the turn (checkFainted waits for the last action), after the revive
			duel(false, 100, 100);
			species(H, 'blissey'); steady(H, 100, 0); H.evs.hp = 252;
			set(H, 'revivalblessing', strike(), idle(), idle());
			set(O, 'explosion', strikeAt(H), strike(), idle());
			weak(benchH(1), 5);
			scenario.choices = [full(), hc('switch 2', 'move 2'), hc('switch 2', 'move 2'), hc('move 1', 'move 1'), hc('switch 2', 'switch 2')];
		}
	} else if (kind === 'transform') {
		const v = int(8);
		duel(v === 0 || int(2) === 0, 100, 100);
		const tf = has('transform') ? 'transform' : strike();
		species(H, v === 7 ? pick(real) : 'ditto');
		ab(H, v === 1 ? 'imposter' : 'limber');
		item(H, pick(itemsOnly(['', 'choicescarf', 'focussash', 'leftovers', 'quickclaw'])));
		set(H, tf, strike(), idle(), strike());
		const oAbs = ['intimidate', 'neutralizinggas', 'disguise', 'protosynthesis', 'quarkdrive', 'illusion'].filter(hasAb);
		if (int(100) < 45 && oAbs.length) ab(O, pick(oAbs));
		set(O, boosters.length ? pick(boosters) : idle(), boosters.length ? pick(boosters) : idle(), strikeAt(H), v === 2 && has('substitute') ? 'substitute' : strike());
		let script;
		if (v === 2 && has('substitute')) {
			// the foe puts up a Substitute (turn 1), the Transform (and the Imposter of v 1) fails against it
			set(O, 'substitute', strike(), idle(), strikeAt(H));
			script = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 2')];
		} else if (v === 3) {
			// a second Ditto: the first copies the foe, the foe (a Ditto too) cannot copy a transformed Pokemon
			species(O, 'ditto'); set(O, tf, strike(), idle(), strike());
			script = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 2', 'move 2')];
		} else if (v === 4 && MASKED.length) {
			// the foe is an Ogerpon that Terastallizes first: no Transform into a Terastallized Ogerpon; then into an unterastallized one (a copy cannot Terastallize)
			forme(O, pick(MASKED)); O.teraType = 'Grass'; set(O, boosters.length ? pick(boosters) : idle(), strikeAt(H), idle(), strikeAt(H));
			script = [full(), hc('move 1', 'move 1 terastallize'), hc('move 1', 'move 2'), hc('move 3', 'move 2')];
		} else if (v === 5) {
			// the copy switches out (the revert) and back in, then copies again
			script = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 3'), hc('switch 2', 'move 1'), hc('switch 2', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 3'), hc('move 3', 'move 1')];
			steady(benchH(1), 100, 0);
		} else if (v === 6) {
			// the copy Terastallizes (its own Tera type)
			script = [full(), hc('move 1', 'move 1'), hc('move 2 terastallize', 'move 3'), ...cycle(5, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else {
			script = [full(), hc('move 1', 'move 1'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		}
		scenario.choices = script;
	} else if (kind === 'imposter') {
		const v = int(6);
		duel(int(2) === 0, 100, 100);
		species(H, 'ditto'); ab(H, 'imposter');
		item(H, pick(itemsOnly(['', 'choicescarf', 'focussash', 'leftovers'])));
		set(H, strike(), idle(), strike(), idle());
		const b1 = benchH(1), o1 = benchO(1);
		if (v === 0 && hasAb('illusion')) {
			// the lead of the foe is an Illusion holder: the Imposter on our lead cannot copy it
			species(O, pick(ILLUSIONISTS.length ? ILLUSIONISTS : ['ditto'])); ab(O, 'illusion');
		} else if (v === 1) {
			// the foe is a Ditto with Imposter too: both leads try at the start
			species(O, 'ditto'); ab(O, 'imposter');
		} else if (v === 2 && has('substitute')) {
			set(O, 'substitute', strike(), idle(), strikeAt(H)); species(b1, 'ditto'); ab(b1, 'imposter');
		} else if (v === 3) {
			// the Imposter comes in later, against a boosted foe
			species(b1, 'ditto'); ab(b1, 'imposter'); steady(b1, 100, 0);
			set(O, boosters.length ? pick(boosters) : idle(), boosters.length ? pick(boosters) : idle(), strike(), idle());
		} else if (v === 4) {
			species(b1, 'ditto'); ab(b1, 'imposter'); steady(b1, 100, 0); species(o1, pick(real));
			set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		} else {
			if (oAbilityPool(hasAb).length) ab(O, pick(oAbilityPool(hasAb)));
			set(O, boosters.length ? pick(boosters) : idle(), strikeAt(H), strike(), idle());
		}
		scenario.choices = v === 3 || v === 4 || v === 2
			? [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('switch 2', 'move 1'), hc('move 2', 'move 1'), hc('move 1', 'move 3'), hc('move 3', 'move 2')]
			: [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'illusion') {
		const v = int(7);
		duel(int(2) === 0, 100, 100);
		const z = pick(ILLUSIONISTS.length ? ILLUSIONISTS : ['ditto']);
		species(O, z); ab(O, 'illusion');
		set(O, strike(), strikeAt(H), idle(), strike());
		const last = scenario.teams[1 - hIdx][5];
		if (v === 0 && MASKED.length) {
			// an Ogerpon at the end of the party and the holder Terastallizes: the mask is Ogerpon, Terastallizing ends the Illusion; no mask at all when it was Terastallized already
			forme(last, pick(MASKED));
			O.teraType = 'Dark';
			scenario.choices = [full(), hc('move 1', 'move 1 terastallize'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 3', 'move 3'), hc('move 1', 'move 2')];
		} else if (v === 1) {
			// Transform before the Illusion is broken (fails), then after a hit (works)
			species(H, 'ditto'); set(H, has('transform') ? 'transform' : strike(), strike(), idle(), strike());
			scenario.choices = [full(), hc('move 1', 'move 3'), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), hc('move 1', 'move 3')];
		} else if (v === 2) {
			// Neutralizing Gas breaks the Illusion; then a Transform copies
			ab(H, 'neutralizinggas'); species(H, 'weezinggalar');
			scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else if (v === 3) {
			// the holder switches out and in with a hit between; the party order changes the mask
			const b1 = scenario.teams[1 - hIdx][1];
			steady(b1, 100, 0); species(b1, pick(ILLUSIONISTS.length ? ILLUSIONISTS : ['ditto'])); ab(b1, 'illusion');
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), ...cycle(4, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else if (v === 4) {
			// an Imposter lead against an Illusion lead, and the Illusion holder faints with the mask on
			species(H, 'ditto'); ab(H, 'imposter'); set(H, strike(), strike(), strike(), strike());
			O.level = 40;
			scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else if (v === 5) {
			// a fainted party member is skipped for the mask; Illusion holders on both sides
			ab(H, 'illusion'); species(H, pick(ILLUSIONISTS.length ? ILLUSIONISTS : ['ditto'])); steady(last, 5, 0);
			scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else {
			species(H, 'ditto'); ab(H, 'imposter');
			set(H, has('transform') ? 'transform' : strike(), strike(), idle(), strike());
			scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		}
	} else if (kind === 'imprison') {
		const v = int(5);
		duel(true, 100, 100);
		const shared = [...new Set([strike(), strike(), idle(), strike()])];
		while (shared.length < 4) shared.push(pick(only(['protect', 'substitute', 'recover', 'swordsdance', 'rest'])) || idle());
		set(H, 'imprison', ...shared.slice(0, 3));
		if (v === 0) {
			// the foe shares three moves with the user and has an Encore of its own; the user's Imprison comes in turn 2
			set(O, ...H.moves.filter(m => m !== 'imprison'), has('encore') ? 'encore' : idle());
			set(H, 'imprison', ...O.moves.slice(0, 3));
			scenario.choices = [full(), hc('move 1', 'move 4'), hc('move 2', 'move 1'), hc('move 3', 'move 1'), hc('move 3', 'move 2'), hc('move 3', 'move 3')];
		} else if (v === 1) {
			// the foe has Pressure (Imprison's `mustpressure` drains its PP) and its first move is the user's: the faster Imprison makes that move `cant` in turn 1
			set(O, shared[0], shared[1], strike(), idle());
			if (hasAb('pressure')) ab(O, 'pressure');
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 3'), hc('move 3', 'move 2'), hc('move 3', 'move 1')];
		} else if (v === 2) {
			// the script picks an imprisoned move (Showdown refuses it, the recorder takes the next candidate)
			set(O, shared[0], shared[1], strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 4'), hc('move 3', 'move 1'), hc('move 3', 'move 2'), hc('move 3', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 1')];
		} else if (v === 3) {
			// Imprison, then a switch-out of the user (the volatile ends) and back in
			set(O, shared[0], shared[1], shared[2], idle());
			steady(benchH(1), 100, 0);
			scenario.choices = [full(), hc('move 1', 'move 2'), hc('move 3', 'move 1'), hc('switch 2', 'move 1'), hc('move 1', 'move 1'), hc('switch 2', 'move 3'), hc('move 1', 'move 3'), hc('move 2', 'move 1')];
		} else {
			set(O, shared[0], shared[1], strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 3'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		}
	} else if (kind === 'copycat') {
		const v = int(5);
		duel(int(2) === 0, 100, 100);
		set(H, has('copycat') ? 'copycat' : strike(), strike(), idle(), has('copycat') ? 'copycat' : idle());
		const odd = only(['protect', 'hyperbeam', 'solarbeam', 'substitute', 'sleeptalk', 'encore', 'thunderwave', 'transform', 'revivalblessing', 'imprison', 'instruct', 'fusionflare']);
		set(O, pick(odd.length ? odd : [idle()]), pick(odd.length ? odd : [idle()]), strikeAt(H), strike());
		if (v === 4) set(O, has('copycat') ? 'copycat' : idle(), strikeAt(H), strike(), idle());
		scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'instruct') {
		const v = int(7);
		duel(int(2) === 0, 100, 100);
		set(H, has('instruct') ? 'instruct' : strike(), strike(), idle(), strike());
		const prot = only(['protect', 'hyperbeam', 'solarbeam', 'revivalblessing', 'encore', 'substitute', 'swordsdance']);
		set(O, pick(prot.length ? prot : [idle()]), strikeAt(H), strike(), pick(prot.length ? prot : [idle()]));
		if (v === 0) item(O, 'quickclaw');
		else if (v === 1) item(O, 'choicescarf');
		else if (v === 2 && has('revivalblessing')) set(O, 'revivalblessing', strikeAt(H), strike(), idle());
		else if (v === 3 && has('hyperbeam')) set(O, 'hyperbeam', strikeAt(H), strike(), idle());
		else if (v === 4 && has('solarbeam')) set(O, 'solarbeam', strikeAt(H), strike(), idle());
		else if (v === 5 && has('protect')) set(O, 'protect', strikeAt(H), strike(), idle());
		scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'fusion') {
		const v = int(5);
		duel(int(2) === 0, 100, 100);
		set(H, has('fusionflare') ? 'fusionflare' : strike(), has('fusionbolt') ? 'fusionbolt' : strike(), v === 3 && has('copycat') ? 'copycat' : strike(), v === 4 && has('instruct') ? 'instruct' : idle());
		set(O, has('fusionbolt') ? 'fusionbolt' : strike(), has('fusionflare') ? 'fusionflare' : strike(), has('protect') ? 'protect' : idle(), strike());
		if (v === 3) set(O, has('fusionflare') ? 'fusionflare' : strike(), has('fusionbolt') ? 'fusionbolt' : strike(), has('copycat') ? 'copycat' : idle(), strike());
		scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	}
	noteTeams();
	return scenario;
}

// The first step at which a side with a live bench has every move slot disabled and a legal list with no switch (see the main loop), or at which a scripted choice is not
// in the legal list, or -1.
function allDisabledQuirk(trace) {
	for (let k = 0; k < trace.steps.length; k++) {
		const st = trace.steps[k];
		// a scripted choice that is not in the recorded legal list (Showdown ignores `terastallize` for a locked move, which the list leaves out): the parity test replays
		// only legal choices, so such a step is not kept either
		for (let i = 0; i < 2; i++) if (st.chosen[i] !== null && st.legal[i].length > 0 && st.legal[i][0] !== 'team' && !st.legal[i].includes(st.chosen[i])) return k;
		for (let i = 0; i < 2; i++) {
			const side = st.state.sides[i];
			const legal = st.legal[i];
			if (!legal.includes('move 2') || legal.some(c => c.startsWith('switch'))) continue;
			const active = side.pokemon[0];
			const bench = side.pokemon.some(p => !p.active && !p.fainted);
			if (bench && active.moves.length > 1 && active.moves.every(m => m.disabled || m.pp <= 0)) return k;
		}
	}
	return -1;
}

function oAbilityPool(hasAb) { return ['intimidate', 'neutralizinggas', 'disguise', 'protosynthesis', 'quarkdrive', 'illusion'].filter(hasAb); }

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return {
		revive: { used: 0, requests: 0, withNoBench: 0, failedNoFainted: 0 },
		transform: { moveOk: 0, impostorOk: 0, failed: 0, failedSubstitute: 0, failedIllusion: 0, failedTransformed: 0, failedTera: 0, intoBoosted: 0, copiedAbilityStarted: 0, copyTeraBarred: 0, reverted: 0, dittoVsDitto: 0 },
		illusion: { masked: 0, brokenByHit: 0, brokenByTera: 0, brokenByGas: 0, noMaskTera: 0, faintedMasked: 0, switchedOutMasked: 0, transformVsMask: 0 },
		imprison: { used: 0, cant: 0, rejectedScript: 0 },
		copycat: { used: 0, called: 0, noLastMove: 0, failcopycat: 0 },
		instruct: { used: 0, queued: 0, quickClaw: 0, noLastMove: 0, failinstruct: 0, outOfPP: 0, chargeRefused: 0, onTransformed: 0 },
		fusion: { bolt: 0, flare: 0, doubled: 0, viaCopycat: 0, viaInstruct: 0 },
	};
}

function install() {
	const c = () => tally;
	const transformInto = Pokemon.prototype.transformInto;
	Pokemon.prototype.transformInto = function (target, effect) {
		const t = c();
		const pre = { boosted: Object.values(target.boosts).some(x => x !== 0), ability: target.ability, was: this.ability, teraBefore: !!this.terastallized, tera: !!target.terastallized, sub: !!target.volatiles.substitute };
		const r = transformInto.call(this, target, effect);
		if (t) {
			const imposter = effect && effect.id === 'imposter';
			if (r) {
				if (imposter) t.transform.impostorOk++; else t.transform.moveOk++;
				if (pre.boosted) t.transform.intoBoosted++;
				if (['intimidate'].includes(target.ability) && pre.was !== target.ability) t.transform.copiedAbilityStarted++;
				if (['ogerpon', 'terapagos'].includes(target.species.baseSpecies.toLowerCase()) && this.canTerastallize === false) t.transform.copyTeraBarred++;
				if (this.species.id === 'ditto' && target.species.id === 'ditto') t.transform.dittoVsDitto++;
				if (target.illusion === null && pre.illusionTarget) t.illusion.transformVsMask++;
			} else {
				t.transform.failed++;
				if (pre.sub) t.transform.failedSubstitute++;
				if (this.illusion || target.illusion) { t.transform.failedIllusion++; t.illusion.transformVsMask++; }
				if (target.transformed || this.transformed) t.transform.failedTransformed++;
				if (pre.tera || pre.teraBefore) t.transform.failedTera++;
			}
		}
		return r;
	};
	const clearVolatile = Pokemon.prototype.clearVolatile;
	Pokemon.prototype.clearVolatile = function (...args) {
		const t = c();
		if (t && this.transformed) t.transform.reverted++;
		return clearVolatile.apply(this, args);
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t) {
			const [kind, , a2] = args;
			if (kind === '-heal' && args.some(a => a === '[from] move: Revival Blessing')) t.revive.used++;
			if (kind === 'cant' && a2 === 'move: Imprison') {
				t.imprison.cant++;
			}
			if (kind === '-singleturn' && a2 === 'move: Instruct') t.instruct.queued++;
		}
		return add.apply(this, args);
	};
	// Illusion: the disguise made, ended (by a hit, a Terastallization, Neutralizing Gas), kept across a switch-out, cleared by a faint
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, ...rest) {
		const t = c();
		const wasMasked = t && eventid === 'Faint' && target && target.illusion;
		const r = runEvent.call(this, eventid, target, ...rest);
		if (t && eventid === 'BeforeSwitchIn' && target && target.ability === 'illusion') {
			if (target.illusion) t.illusion.masked++;
			else if (target.terastallized && target.side.pokemon.slice(1).some(p => !p.fainted && ['Ogerpon', 'Terapagos'].includes(p.species.baseSpecies))) t.illusion.noMaskTera++;
		}
		if (wasMasked) t.illusion.faintedMasked++;
		return r;
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (...args) {
		const [eventid, effect, , target, , sourceEffect] = args;
		const t = c();
		if (t && eventid === 'End' && effect && effect.id === 'illusion' && target && target.illusion) {
			const stack = new Error().stack;
			if (sourceEffect === 'neutralizinggas') t.illusion.brokenByGas++;
			else if (/terastallize/.test(stack)) t.illusion.brokenByTera++;
			else if (this.event && this.event.id === 'DamagingHit') t.illusion.brokenByHit++;
			else if (/switchIn/.test(stack)) t.illusion.switchedOutMasked++;
		}
		return singleEvent.apply(this, args);
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const am = this.battle.activeMove;
		if (t) {
			const via = am && am.id !== id ? am.id : null;
			if (id === 'revivalblessing' && !pokemon.side.pokemon.some(p => p.fainted)) t.revive.failedNoFainted++;
			if (id === 'revivalblessing' && !this.battle.canSwitch(pokemon.side)) t.revive.withNoBench++;
			if (id === 'imprison') t.imprison.used++;
			if (id === 'copycat') { t.copycat.used++; const lm = this.battle.lastMove; if (!lm) t.copycat.noLastMove++; else if (lm.flags.failcopycat) t.copycat.failcopycat++; }
			if (via === 'copycat') t.copycat.called++;
			if (id === 'instruct') {
				t.instruct.used++;
				const foe = pokemon.side.foe.active[0], lm = foe && foe.lastMove;
				if (!lm) t.instruct.noLastMove++;
				else {
					const slot = foe.getMoveData(lm.id);
					if (lm.flags.failinstruct) t.instruct.failinstruct++;
					if (lm.flags.charge || lm.flags.recharge) t.instruct.chargeRefused++;
					if (slot && slot.pp <= 0) t.instruct.outOfPP++;
					if (foe.transformed) t.instruct.onTransformed++;
				}
			}
			if (id === 'fusionbolt' || id === 'fusionflare') {
				if (id === 'fusionbolt') t.fusion.bolt++; else t.fusion.flare++;
				const partner = id === 'fusionbolt' ? 'fusionflare' : 'fusionbolt';
				if (this.battle.lastSuccessfulMoveThisTurn === partner) t.fusion.doubled++;
				if (via === 'copycat') t.fusion.viaCopycat++;
			}
		}
		return useMove.call(this, move, pokemon, options);
	};
	const prio = Battle.prototype.runAction;
	Battle.prototype.runAction = function (action) {
		const t = c();
		if (t && action.choice === 'move' && action.order === 3) {
			const id = action.move && action.move.id;
			if (id === 'fusionbolt' || id === 'fusionflare') t.fusion.viaInstruct++;
			if (pokemon_hasQuickClaw(action.pokemon)) t.instruct.quickClaw++;
		}
		if (t && action.choice === 'revivalblessing') t.revive.requests++;
		return prio.call(this, action);
	};
}
function pokemon_hasQuickClaw(p) { return !!p && p.item === 'quickclaw'; }

// A scripted choice that Showdown rejects (a move disabled by Imprison, a locked move that only accepts move 1, a request for a switch after a faint) is repaired
// rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no candidate left ends the script
// (the random policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step that is being rejected.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

function recordScenario(scenario, rnd) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		try {
			return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10X_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
			if (/disabled/i.test(m[3]) && tally) tally.imprison.rejectedScript++;
			const idx = commits, side = m[1] === 'p1' ? 0 : 1;
			if (idx >= choices.length) throw e;
			const key = `${idx}/${side}`;
			const done = tried.get(key) || new Set([m[2]]);
			tried.set(key, done);
			const noTera = m[2].replace(/ terastallize$/, '');
			const cands = /terastallize$/.test(m[2]) && !done.has(noTera) ? [noTera] :
				/switch response/.test(m[3]) ? ['switch 2', 'switch 3', 'switch 4', 'switch 5', 'switch 6'] :
				['move 1', 'move 2', 'move 3', 'move 4', 'switch 2', 'switch 3'];
			const next = cands.find(c => !done.has(c));
			if (next === undefined) { choices = choices.slice(0, idx); if (choices.length === 0) choices = undefined; continue; }
			done.add(next);
			choices[idx][side] = next;
			repairs++;
			void rnd;
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10x.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10x-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.SLICE10X_NOHOOK) install(); // (the hooks only observe: a recording with them off must be the same, which the nohook check compares)
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0;
	let policyRetries = 0, quirkRetries = 0, skipped = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		// the random policy can pick a switch that record.js's legal list offers and Showdown then refuses (a script's own rejection is repaired inside):
		// the battle is recorded again with another policy seed
		const snapshotTally = JSON.stringify(tally);
		for (let attempt = 0; ; attempt++) {
			try {
				result = recordScenario(scenario, null);
				// record.js lists no switch when every move slot is disabled (its early `return out` in the all-disabled branch), though chooseSwitch accepts one:
				// the trace would hold a legal list that is not the set of accepted choices (reported to the lead). Such a battle is recorded again, its script cut
				// before the step, or with another policy seed after it.
				const q = allDisabledQuirk(result.trace);
				if (q < 0) break;
				quirkRetries++;
				if (process.env.SLICE10X_VERBOSE) { const st = result.trace.steps[q]; console.error(`quirk (${kind}) step ${q} of ${result.trace.steps.length}: ${JSON.stringify(st.legal)} ${JSON.stringify(st.state.sides.map(sd => sd.pokemon[0].moves.map(m => [m.id, m.pp, m.disabled])))} script ${scenario.choices ? scenario.choices.length : 0}`); }
				tally = JSON.parse(snapshotTally);
				if (attempt >= 14) { result = null; break; }
				const sc = scenario.choices;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 }, sc && q < sc.length ? { choices: sc.slice(0, Math.max(0, q - 1)) } : {});
			} catch (e) {
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
			}
		}
		if (!result) { skipped++; continue; }
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10x-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10x seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed, ${quirkRetries} for a state with every move disabled and a bench (${skipped} seeds skipped)`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	for (const id of ['transform', 'copycat', 'instruct', 'imprison', 'revivalblessing', 'fusionbolt', 'fusionflare']) console.error(teamMoves.has(id) ? `${id} is on some team` : `${id.toUpperCase()} ON NO TEAM`);
	for (const id of ['imposter', 'illusion']) console.error(teamAbilities.has(id) ? `${id} is on some team` : `${id.toUpperCase()} ON NO TEAM`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
