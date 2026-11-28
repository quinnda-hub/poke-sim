#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9i" (held items) and records each on Showdown.
//
// Slice 9i adds 14 items: Air Balloon, Focus Sash, Loaded Dice, Covert Cloak, Weakness Policy, Mental Herb, Mirror Herb, Throat Spray, Wide
// Lens, Scope Lens, Sticky Barb, Clear Amulet, Punching Glove and the Metronome item. About a quarter of the battles are plain random play over
// teams with the items sprinkled on the sets (and the moves that meet them); the rest are scripted openings (a pair of choices per decision
// point; the random policy takes over when the script ends, and a script Showdown rejects is cut to its longest accepted prefix):
//   balloon    Air Balloon against Ground moves (immune), hazards on a switch-in (and the balloon on the bench), a Substitute, an item move
//              (Knock Off, Trick, Switcheroo, Thief) and a multi-hit move, with and without Unburden
//   sash       Focus Sash at full HP against one hit, several hits, Sturdy, Endure, a Substitute, residual damage first and an item move
//   dice       Loaded Dice against the 2-5 hit moves and the fixed ones (and a control), into a Substitute, a Focus Sash and an Air Balloon
//   cloak      Covert Cloak (or a control) against moves with secondary effects, and a user with the cloak using them
//   policy     Weakness Policy against super effective, neutral, resisted, fixed-damage and multi-hit moves, behind a Substitute, with Contrary,
//              and at +6
//   throat     Throat Spray with sound moves (damaging and status), against Soundproof, Magic Bounce and a Substitute
//   mental     Mental Herb against Taunt and Encore (and a second one after the herb is gone)
//   mirror     Mirror Herb against the foe's boosts (also boosts made by a switch-in or a Terastallization), both sides holding one
//   lens       Wide Lens with low-accuracy moves (against evasion and an accuracy drop), Scope Lens with high-critical moves, repeated
//   barb       Sticky Barb on a holder hit by contact moves (an attacker with an item, with none), with Magic Guard, an item move and Pickpocket
//   amulet     Clear Amulet against stat drops, Intimidate, Parting Shot and self drops, with Contrary and Mold Breaker
//   glove      Punching Glove with punch moves against Rocky Helmet, Rough Skin, Flame Body, Static, Spiky Shield and Pickpocket
//   metronome  the Metronome item with one move repeated, a move that fails in between, a switch, Protect and a miss
//
// Usage: node gen-slice9i.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice9i-<seed>.json and slice9i-{moves,species,abilities,items}.json (copies of the pool). A tally of each branch is
// printed to stderr; it is computed by wrapping Showdown's own methods (observation only).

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

// the 14 items of slice 9i
const NEW_ITEMS = [
	'airballoon', 'clearamulet', 'covertcloak', 'focussash', 'loadeddice', 'mentalherb', 'metronome', 'mirrorherb', 'punchingglove', 'scopelens',
	'stickybarb', 'throatspray', 'weaknesspolicy', 'widelens',
];

const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';
const teamItems = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 91009);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasAb = (id) => pool.abilities.includes(id);
	for (const id of NEW_ITEMS) if (!pool.items.includes(id)) throw new Error(`the pool has no ${id}`);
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
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'encore' && id !== 'taunt' && id !== 'memento' && id !== 'explosion' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff';
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch;
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const inertPool = pool.moves.filter(inert);
	const put = (s, id) => {
		if (!id || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(Boolean))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(inertPool); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { s.ability = abilityName(id); };
	const item = (s, id) => { s.item = itemName(id); };

	// sprinkle: the slice's items on the sets, and the moves that meet them
	const KIT = only(['earthquake', 'spikes', 'stealthrock', 'substitute', 'knockoff', 'trick', 'taunt', 'encore', 'swordsdance', 'nastyplot', 'shellsmash', 'hypervoice',
		'icepunch', 'firepunch', 'bulletseed', 'iciclespear', 'stoneedge', 'thunder', 'endure', 'protect', 'partingshot', 'closecombat', 'icywind', 'gunkshot', 'uturn']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 50) item(s, pick(NEW_ITEMS));
		if (int(100) < 45) put(s, pick(KIT));
		if (int(100) < 25) put(s, pick(KIT));
	}
	const kinds = [
		['random', 25], ['balloon', 8], ['sash', 8], ['dice', 5], ['cloak', 4], ['policy', 8], ['throat', 4], ['mental', 4], ['mirror', 6], ['lens', 6],
		['barb', 6], ['amulet', 5], ['glove', 5], ['metronome', 6],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const noteItems = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) teamItems.add(s.item); };
	if (kind === 'random') { noteItems(); return scenario; }

	const aIdx = int(2), bIdx = 1 - aIdx;
	let A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const duo = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const teams = (an, bn) => { const pair = [null, null]; pair[aIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, an).join('')}`; pair[bIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, bn).join('')}`; return pair; };
	const full = () => teams(6, 6);
	const benchA = (i) => scenario.teams[aIdx][i], benchB = (i) => scenario.teams[bIdx][i];
	const pair = (aFaster, levelA, levelB) => {
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, levelA, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, levelB, 0) + 10 : speStat(b, levelB, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const duel = (aFaster, levelA, levelB) => { steady(A, levelA || 100, aFaster ? 252 : 0); steady(B, levelB || 100, 0); pair(aFaster, levelA || 100, levelB || 100); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 15 ? `${m} terastallize` : m);
	const aFast = int(2) === 0;
	const types = (id) => dex.species.get(id).types;
	const speciesIdOf = (s) => dex.species.get(s.species).id;
	const effective = (s) => {
		const ts = types(speciesIdOf(s));
		const se = attacks.filter(id => dex.getEffectiveness(mv(id).type, ts) > 0 && mv(id).basePower >= 60 && dex.getImmunity(mv(id).type, ts));
		return se.length ? pick(se) : pick(attacks);
	};
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(speciesIdOf(s)));
	const pickHit = (l, s) => { const ok = l.filter(id => hits(id, s)); return pick(ok.length ? ok : l); };
	const strike = () => pick(mild);
	const strikeAt = (s) => pickHit(mild, s);
	const strong = (s) => pickHit(attacks.filter(id => mv(id).basePower >= 90), s);
	const kindOf = (pred, fallback) => { const l = pool.moves.filter(id => inert(id) && pred(mv(id))); return l.length ? l : (fallback || attacks); };
	const contact = mild.filter(id => mv(id).flags.contact);
	const multi25 = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && Array.isArray(m.multihit) && (m.accuracy === true || m.accuracy >= 85) && m.priority === 0; });
	const multi = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.multihit && (m.accuracy === true || m.accuracy >= 85) && m.priority === 0 && !m.selfdestruct; });
	const ground = only(['earthquake', 'highhorsepower', 'bulldoze', 'stompingtantrum', 'headlongrush', 'precipiceblades']).filter(id => attacks.includes(id) || mv(id).category !== 'Status');
	const hazards = only(['spikes', 'toxicspikes', 'stealthrock', 'stickyweb']);
	const soundMoves = pool.moves.filter(id => mv(id).flags.sound && inert(id));
	const punches = pool.moves.filter(id => mv(id).flags.punch && mv(id).category !== 'Status' && inert(id) && (mv(id).accuracy === true || mv(id).accuracy >= 90));
	const lowAcc = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.accuracy !== true && m.accuracy <= 85 && !m.ohko && m.priority === 0 && !m.flags.charge && !m.flags.recharge && !m.selfdestruct && inert(id); });
	const highCrit = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && ((m.critRatio || 1) >= 2 || m.willCrit) && inert(id) && !m.flags.charge && !m.flags.recharge; });
	const boosters = pool.moves.filter(id => { const m = mv(id); return m.category === 'Status' && m.target === 'self' && m.boosts && Object.values(m.boosts).some(v => v > 0) && inert(id); });
	const drops = pool.moves.filter(id => { const m = mv(id); return m.category === 'Status' && m.target === 'normal' && m.boosts && Object.values(m.boosts).some(v => v < 0) && inert(id); });
	const secondaryMoves = kindOf(m => m.category !== 'Status' && m.secondary && (m.secondary.status || m.secondary.boosts || m.secondary.volatileStatus) &&
		(m.secondary.chance || 0) >= 20 && !m.flags.charge && !m.flags.recharge && !m.selfSwitch);
	const fixedDamage = only(['seismictoss', 'nightshade', 'superfang']);
	const pairc = (hSide, h, o) => (hSide ? duo(h, o) : duo(o, h));
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
	const benchH = (i) => (hIsA ? benchA(i) : benchB(i)), benchO = (i) => (hIsA ? benchB(i) : benchA(i));
	const hc = (h, o) => pairc(hIsA, h, o);
	const repeat = (n, h, o) => Array.from({ length: n }, () => hc(h, o));
	const itemOnTeam = (s, id) => { item(s, id); };
	void benchO; void itemOnTeam;

	if (kind === 'balloon') {
		const v = int(6);
		duel(aFast, 100, 100);
		item(H, 'airballoon');
		if (v === 4 && hasAb('unburden')) ab(H, 'unburden');
		if (v === 0 || v === 4) { // Ground moves (immune), then a hit that pops it, then the Ground move again
			set(O, pick(ground.length ? ground : attacks), strikeAt(H), pick(ground.length ? ground : attacks), idle());
			set(H, idle(), strike(), idle(), strike());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 2', 'move 3'), hc('move 2', 'move 1')];
		} else if (v === 1) { // hazards on the holder's side, the holder switching out and in (the balloon on the bench too)
			item(benchH(1), 'airballoon'); steady(benchH(1), 100, 0); item(benchH(1), 'airballoon');
			set(O, pick(hazards), pick(hazards), pick(hazards), strikeAt(H));
			set(H, strike(), idle(), strike(), idle());
			set(benchH(1), strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('switch 2', 'move 3'), hc('move 1', 'move 1'), hc('move 2', 'move 4')];
		} else if (v === 2) { // a Substitute takes the hit (AfterSubDamage), then the balloon
			set(H, has('substitute') ? 'substitute' : idle(), idle(), strike(), idle());
			set(O, strikeAt(H), strikeAt(H), pick(ground.length ? ground : attacks), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 3', 'move 3')];
		} else if (v === 3) { // an item move takes or swaps the balloon
			const im = pick(only(['knockoff', 'trick', 'switcheroo', 'thief']).concat(['tackle'].filter(has)));
			set(O, im, pick(ground.length ? ground : attacks), strikeAt(H), idle());
			set(H, strike(), idle(), strike(), idle());
			if (int(2) === 0) item(O, 'airballoon');
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc('move 3', 'move 2')];
		} else { // a multi-hit move
			set(O, pick(multi), pick(ground.length ? ground : attacks), strikeAt(H), idle());
			set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 2', 'move 3')];
		}
	} else if (kind === 'sash') {
		const v = int(7);
		const levelH = int(2) === 0 ? 100 : 15 + int(40); // a low level, so that one hit can take all the HP
		duel(aFast, hIsA ? levelH : 100, hIsA ? 100 : levelH);
		item(H, 'focussash');
		const hit = () => strong(H);
		if (v === 0) { // one hit, then another
			set(O, hit(), hit(), hit(), idle()); set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 3')];
		} else if (v === 1) { // several hits
			set(O, pick(multi), pick(multi), hit(), idle()); set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3')];
		} else if (v === 2) { // Sturdy as well
			if (hasAb('sturdy')) ab(H, 'sturdy');
			set(O, hit(), pick(multi), hit(), idle()); set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3')];
		} else if (v === 3) { // Endure first
			set(H, has('endure') ? 'endure' : idle(), strike(), idle(), strike()); set(O, hit(), hit(), hit(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3')];
		} else if (v === 4) { // a Substitute
			set(H, has('substitute') ? 'substitute' : idle(), strike(), idle(), strike()); set(O, hit(), hit(), hit(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3')];
		} else if (v === 5) { // chip damage first: the sash is no longer at full HP
			const chip = pick(only(['toxic', 'willowisp', 'stealthrock', 'spikes']).concat(['toxic'].filter(has)));
			set(O, chip, hit(), hit(), idle()); set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3')];
		} else { // an item move takes the sash before the hit
			const im = pick(only(['knockoff', 'thief', 'trick', 'switcheroo']).concat(['tackle'].filter(has)));
			set(O, im, hit(), hit(), idle()); set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3')];
		}
	} else if (kind === 'dice') {
		const v = int(5);
		duel(aFast, 100, 100);
		item(H, int(100) < 80 ? 'loadeddice' : '');
		const heavy = [...multi25, ...multi25, ...multi];
		set(H, pick(heavy), pick(heavy), pick(heavy), pick(multi25));
		set(O, idle(), strike(), idle(), strike());
		steady(O, 100, 0); O.evs.hp = 252; O.evs.def = 252;
		if (v === 1 && has('substitute')) { set(O, 'substitute', strike(), idle(), strike()); }
		if (v === 2) item(O, 'focussash');
		if (v === 3) item(O, 'airballoon');
		if (v === 4) { item(O, 'rockyhelmet'); }
		const seq = [full()];
		for (let k = 0; k < 7; k++) seq.push(hc(`move ${1 + int(4)}`, v === 1 && k === 0 ? 'move 1' : 'move 1'));
		scenario.choices = seq;
	} else if (kind === 'cloak') {
		const v = int(3);
		duel(aFast, 100, 100);
		item(H, int(100) < 80 ? 'covertcloak' : '');
		if (v === 1) { const x = H; // the holder uses the moves
			set(x, pick(secondaryMoves), pick(secondaryMoves), pick(secondaryMoves), strike());
			set(O, idle(), strike(), idle(), strike());
			scenario.choices = [full(), ...Array.from({ length: 7 }, (_, k) => hc(`move ${1 + (k % 3)}`, 'move 1'))];
		} else {
			set(O, pick(secondaryMoves), pick(secondaryMoves), pick(secondaryMoves), pick(secondaryMoves));
			set(H, idle(), strike(), idle(), strike());
			scenario.choices = [full(), ...Array.from({ length: 7 }, (_, k) => hc('move 1', `move ${1 + (k % 4)}`))];
		}
	} else if (kind === 'policy') {
		const v = int(6);
		duel(aFast, 100, 100);
		item(H, 'weaknesspolicy');
		if (v === 3 && hasAb('contrary')) ab(H, 'contrary');
		set(H, strike(), idle(), strike(), idle());
		if (v === 0) { // super effective, neutral, resisted
			set(O, effective(H), strikeAt(H), effective(H), idle());
			scenario.choices = [full(), hc('move 1', 'move 2'), hc('move 1', 'move 1'), hc('move 1', 'move 3')];
		} else if (v === 1) { // fixed damage, then multi-hit
			set(O, pick(fixedDamage.length ? fixedDamage : attacks), pick(multi), effective(H), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3')];
		} else if (v === 2) { // behind a Substitute
			set(H, has('substitute') ? 'substitute' : idle(), strike(), idle(), strike());
			set(O, effective(H), effective(H), effective(H), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3')];
		} else if (v === 3) { // Contrary (when the pool has it): the boosts become drops
			set(O, effective(H), effective(H), strikeAt(H), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 3')];
		} else if (v === 4) { // the holder at +6 (the boost from the item is capped)
			const b = pick(boosters.filter(id => mv(id).boosts.atk > 0 || mv(id).boosts.spa > 0));
			set(H, b, b, b, strike());
			set(O, idle(), idle(), effective(H), effective(H));
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 4', 'move 4')];
		} else { // a super effective move into a target that cannot take two hits, then the holder hits back
			set(O, effective(H), effective(H), effective(H), idle());
			steady(O, 100, aFast ? 252 : 0);
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), hc('move 1', 'move 1')];
		}
	} else if (kind === 'throat') {
		const v = int(5);
		duel(aFast, 100, 100);
		item(H, 'throatspray');
		const snd = pick(soundMoves), snd2 = pick(soundMoves);
		set(H, snd, snd2, strike(), pick(soundMoves));
		if (v === 1 && hasAb('soundproof')) { ab(O, 'soundproof'); set(O, strike(), idle(), strike(), idle()); }
		else if (v === 2 && hasAb('magicbounce')) { ab(O, 'magicbounce'); set(O, strike(), idle(), strike(), idle()); }
		else if (v === 3 && has('substitute')) set(O, 'substitute', strike(), idle(), strike());
		else set(O, strike(), idle(), strike(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 4', 'move 1'), hc('move 1', 'move 2')];
	} else if (kind === 'mental') {
		const v = int(3);
		duel(!aFast, 100, 100); // the other side is faster, so the volatile lands before the holder moves
		item(H, 'mentalherb');
		const t = pick(only(['taunt', 'encore']));
		set(O, t, t === 'taunt' && has('encore') ? 'encore' : 'taunt', strike(), idle());
		set(H, pick(statuses.concat(attacks)), strike(), pick(statuses.concat(attacks)), idle());
		if (v === 1) set(O, 'taunt', 'encore', strike(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 3')];
	} else if (kind === 'mirror') {
		const v = int(5);
		duel(aFast, 100, 100);
		item(H, 'mirrorherb');
		if (v === 1) item(O, 'mirrorherb');
		const b1 = pick(boosters), b2 = pick(boosters), b3 = pick(boosters);
		set(O, b1, b2, b3, strike());
		set(H, strike(), idle(), strike(), idle());
		if (v === 2) { steady(benchH(1), 100, 0); item(benchH(1), 'mirrorherb'); set(benchH(1), strike(), idle(), strike(), idle()); }
		if (v === 3 && hasAb('contrary')) ab(O, 'contrary');
		if (v === 4) { item(H, 'mirrorherb'); set(H, pick(boosters), strike(), idle(), strike()); }
		const x = teraMaybe;
		scenario.choices = v === 2
			? [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('move 1', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 1')]
			: [full(), hc('move 1', x('move 1')), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc(x('move 1'), 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 4')];
	} else if (kind === 'lens') {
		const v = int(4);
		duel(aFast, 100, 100);
		if (v <= 1) { // Wide Lens (or a control) with low-accuracy moves
			item(H, int(100) < 85 ? 'widelens' : '');
			set(H, pick(lowAcc), pick(lowAcc), pick(lowAcc), pick(lowAcc));
			set(O, v === 1 && has('doubleteam') ? 'doubleteam' : idle(), idle(), strike(), idle());
			if (v === 1) { steady(O, 100, 0); O.evs.hp = 252; }
			scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 4)}`, 'move 1'))];
		} else if (v === 2) { // Scope Lens with high-critical moves
			item(H, int(100) < 85 ? 'scopelens' : '');
			set(H, pick(highCrit), pick(highCrit), pick(highCrit), pick(highCrit));
			set(O, idle(), idle(), strike(), idle());
			scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 4)}`, 'move 1'))];
		} else { // both lenses on the two sides, against an accuracy-lowering foe
			item(H, 'widelens'); item(O, 'scopelens');
			set(H, pick(lowAcc), pick(lowAcc), strike(), idle());
			set(O, pick(highCrit), pick(drops), pick(lowAcc), idle());
			scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${1 + ((k + 1) % 3)}`))];
		}
	} else if (kind === 'barb') {
		const v = int(6);
		duel(aFast, 100, 100);
		item(H, 'stickybarb');
		if (v === 1 && hasAb('magicguard')) ab(H, 'magicguard');
		if (v === 2 && hasAb('pickpocket')) ab(O, 'pickpocket');
		const k = () => pick(contact.length ? contact : attacks);
		set(O, k(), k(), strike(), idle());
		set(H, strike(), idle(), strike(), idle());
		if (v === 0 || v === 1 || v === 2) item(O, int(2) === 0 ? 'leftovers' : '');
		if (v === 3) { item(O, ''); }
		if (v === 4) { item(O, ''); set(O, pick(only(['knockoff', 'thief']).concat(['tackle'].filter(has))), k(), strike(), idle()); }
		if (v === 5) { item(O, 'rockyhelmet'); set(H, k(), k(), strike(), idle()); set(O, idle(), k(), strike(), idle()); }
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 1')];
	} else if (kind === 'amulet') {
		const v = int(5);
		duel(aFast, 100, 100);
		item(H, 'clearamulet');
		if (v === 1 && hasAb('contrary')) ab(H, 'contrary');
		if (v === 2 && hasAb('moldbreaker')) ab(O, 'moldbreaker');
		if (v === 3 && hasAb('intimidate')) { ab(O, 'intimidate'); steady(benchO(1), 100, 0); ab(benchO(1), 'intimidate'); }
		const secDrop = kindOf(m => m.category !== 'Status' && m.secondary && m.secondary.boosts && Object.values(m.secondary.boosts).some(x => x < 0));
		const selfDrop = only(['closecombat', 'superpower', 'overheat', 'dracometeor', 'leafstorm']);
		set(O, pick(drops), pick(secDrop), has('partingshot') ? 'partingshot' : pick(drops), pick(drops));
		set(H, strike(), pick(selfDrop.length ? selfDrop : attacks), idle(), strike());
		if (v === 4) { steady(benchH(1), 100, 0); }
		scenario.choices = v === 3
			? [full(), hc('move 1', 'move 1'), hc('move 1', 'switch 2'), hc('move 1', 'switch 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3')]
			: [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 4'), hc('move 1', 'move 1'), hc('move 2', 'move 2')];
	} else if (kind === 'glove') {
		const v = int(6);
		duel(aFast, 100, 100);
		item(O, 'punchingglove');
		const reactor = [['rockyhelmet', null], [null, 'roughskin'], [null, 'flamebody'], [null, 'static'], ['rockyhelmet', null], [null, 'pickpocket']][v];
		if (reactor[0]) item(H, reactor[0]);
		if (reactor[1] && hasAb(reactor[1])) ab(H, reactor[1]);
		if (v === 4 && has('spikyshield')) set(H, 'spikyshield', strike(), idle(), strike());
		else set(H, strike(), idle(), strike(), idle());
		const p1 = punches.length ? pick(punches) : strike();
		set(O, p1, pick(punches.length ? punches : attacks), pick(contact.length ? contact : attacks), pick(punches.length ? punches : attacks));
		scenario.choices = [full(), ...Array.from({ length: 7 }, (_, k) => hc(v === 4 && k % 2 === 0 ? 'move 1' : 'move 2', `move ${1 + (k % 4)}`))];
	} else if (kind === 'metronome') {
		const v = int(5);
		duel(aFast, 100, 100);
		item(H, 'metronome');
		const m1 = strikeAt(O), m2 = strikeAt(O);
		set(H, m1, m2, has('protect') ? 'protect' : idle(), pick(lowAcc.length ? lowAcc : attacks));
		set(O, idle(), strike(), idle(), strike());
		steady(O, 100, 0); O.evs.hp = 252; O.evs.def = 252; O.evs.spd = 252;
		if (v === 0) scenario.choices = [full(), ...repeat(7, 'move 1', 'move 1')];
		else if (v === 1) scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1')];
		else if (v === 2) { // Protect (the move fails when repeated), then the attack again
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 3', 'move 1'), hc('move 3', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1')];
		} else if (v === 3) { // a switch in the middle: the volatile is new at each switch-in
			steady(benchH(1), 100, 0); item(benchH(1), 'metronome'); set(benchH(1), m1, m2, idle(), strike());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('switch 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('switch 1', 'move 1'), hc('move 1', 'move 1')];
		} else { // a low-accuracy move that misses now and then
			scenario.choices = [full(), ...repeat(8, 'move 4', 'move 1')];
		}
	}
	noteItems();
	return scenario;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return {
		balloon: { switchInLogged: 0, poppedByHit: 0, poppedOnSub: 0, groundImmune: 0, hazardSkipped: 0 },
		sash: { used: 0, sturdyAndSashBothApply: 0, multiHit: 0 },
		dice: { held25: 0, rolledUp: 0 },
		cloak: { secondariesKept: 0 },
		policy: { used: 0, contrary: 0, capped: 0 },
		throat: { used: 0, statusMove: 0 },
		mental: { used: 0, tauntRemoved: 0, encoreRemoved: 0 },
		mirror: { ready: 0, used: 0, bothHolders: 0 },
		lens: { wide: 0, scope: 0 },
		barb: { transferred: 0, residualDamage: 0 },
		amulet: { dropBlocked: 0, intimidateBlocked: 0 },
		glove: { contactRemoved: 0, boosted: 0 },
		metronome: { boosted: 0, boostedFive: 0 },
	};
}
const STRUCTURAL_ZERO = [];

function install() {
	const t = () => tally;
	const useItem = Pokemon.prototype.useItem;
	Pokemon.prototype.useItem = function (...args) {
		const c = t();
		const id = this.item;
		const hadTaunt = !!this.volatiles.taunt, hadEncore = !!this.volatiles.encore;
		const r = useItem.apply(this, args);
		if (c && r) {
			if (id === 'focussash') {
				c.sash.used++;
				if (this.battle.activeMove && this.battle.activeMove.multihit) c.sash.multiHit++;
			}
			if (id === 'weaknesspolicy') {
				c.policy.used++;
				if (this.ability === 'contrary') c.policy.contrary++;
				if (this.boosts.atk === 6 || this.boosts.spa === 6) c.policy.capped++;
			}
			if (id === 'throatspray') {
				c.throat.used++;
				if (this.battle.activeMove && this.battle.activeMove.category === 'Status') c.throat.statusMove++;
			}
			if (id === 'mentalherb') {
				c.mental.used++;
				if (hadTaunt) c.mental.tauntRemoved++;
				if (hadEncore) c.mental.encoreRemoved++;
			}
			if (id === 'mirrorherb') {
				c.mirror.used++;
				if (this.battle.sides.every(s => s.active.some(p => p && (p.item === 'mirrorherb' || p === this)))) c.mirror.bothHolders++;
			}
		}
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const c = t();
		if (c && args[0] === '-item' && args[2] === 'Air Balloon') c.balloon.switchInLogged++;
		if (c && args[0] === '-enditem' && args[2] === 'Air Balloon') {
			if (this.activeMove) c.balloon.poppedByHit++;
		}
		return add.apply(this, args);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c) {
			const tgt = Array.isArray(target) ? target[0] : target;
			if (eventid === 'ModifyAccuracy' && source && source.item === 'widelens' && typeof relayVar === 'number') c.lens.wide++;
			if (eventid === 'ModifyCritRatio' && target && target.item === 'scopelens') c.lens.scope++;
			if (eventid === 'ModifySecondaries' && tgt && tgt.item === 'covertcloak' && Array.isArray(relayVar) && relayVar.length > 0) c.cloak.secondariesKept++;
			if (eventid === 'TryBoost' && tgt && tgt.item === 'clearamulet' && relayVar && Object.values(relayVar).some(v => v < 0) && source !== tgt) {
				c.amulet.dropBlocked++;
				if (sourceEffect && sourceEffect.name === 'Intimidate') c.amulet.intimidateBlocked++;
			}
			if (eventid === 'BasePower' && source && source.item === 'punchingglove' && sourceEffect && sourceEffect.flags && sourceEffect.flags.punch) c.glove.boosted++;
			if (eventid === 'ModifyDamage' && target && target.volatiles && target.volatiles.metronome) {
				const n = target.volatiles.metronome.numConsecutive;
				if (n >= 1) c.metronome.boosted++;
				if (n >= 5) c.metronome.boostedFive++;
			}
			if (eventid === 'Hit' && tgt && tgt.item === 'stickybarb' && source && !source.item && sourceEffect && sourceEffect.flags && sourceEffect.flags.contact) c.barb.transferred++;
			if (eventid === 'Damage' && tgt && tgt.item === 'focussash' && tgt.ability === 'sturdy' && tgt.hp === tgt.maxhp && relayVar >= tgt.hp && sourceEffect && sourceEffect.effectType === 'Move') c.sash.sturdyAndSashBothApply++;
			if (eventid === 'AfterBoost' && tgt && tgt.side) {
				const foe = tgt.side.foe.active[0];
				if (foe && foe.item === 'mirrorherb' && relayVar && Object.values(relayVar).some(v => v > 0)) c.mirror.ready++;
			}
			if (eventid === 'AfterSubDamage' && tgt && tgt.item === 'airballoon') c.balloon.poppedOnSub++;
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const runImmunity = Pokemon.prototype.runImmunity;
	Pokemon.prototype.runImmunity = function (source, message) {
		const r = runImmunity.call(this, source, message);
		const c = t();
		const type = typeof source === 'string' ? source : source && source.type;
		if (c && !r && this.item === 'airballoon' && type === 'Ground' && this.isActive) c.balloon.groundImmune++;
		return r;
	};
	const hitLoop = BattleActions.prototype.hitStepMoveHitLoop;
	BattleActions.prototype.hitStepMoveHitLoop = function (targets, pokemon, move) {
		const c = t();
		if (c && pokemon.item === 'loadeddice' && Array.isArray(move.multihit)) {
			c.dice.held25++;
		}
		return hitLoop.call(this, targets, pokemon, move);
	};
	const sample = Battle.prototype.sample;
	Battle.prototype.sample = function (items) {
		const r = sample.call(this, items);
		const c = t();
		if (c && this.activeMove && this.activeMove.multihit && Array.isArray(this.activeMove.multihit) && this.activeMove.multihit[1] === 5) {
			const user = this.activePokemon;
			if (user && user.item === 'loadeddice' && r < 4) c.dice.rolledUp++;
		}
		return r;
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		const c = t();
		const eff = effect || this.effect;
		if (c && eff && eff.id === 'stickybarb') c.barb.residualDamage++;
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
	const checkContact = Battle.prototype.checkMoveMakesContact;
	Battle.prototype.checkMoveMakesContact = function (move, attacker, defender, announcePads) {
		const r = checkContact.call(this, move, attacker, defender, announcePads);
		const c = t();
		if (c && !r && attacker && attacker.item === 'punchingglove' && move && move.id && this.dex.moves.get(move.id).flags.contact && this.dex.moves.get(move.id).flags.punch) c.glove.contactRemoved++;
		return r;
	};
	const isGrounded = Pokemon.prototype.isGrounded;
	Pokemon.prototype.isGrounded = function (negateImmunity) {
		const r = isGrounded.call(this, negateImmunity);
		const c = t();
		if (c && !r && this.item === 'airballoon' && this.isActive && !this.getTypes().includes('Flying') && !this.hasAbility('levitate') &&
			['spikes', 'toxicspikes', 'stickyweb'].some(k => this.side.sideConditions[k])) c.balloon.hazardSkipped++;
		return r;
	};
}

function recordScenario(scenario) {
	const before = JSON.stringify(tally);
	try {
		return { trace: record(scenario), scripted: !!scenario.choices };
	} catch (e) {
		if (!scenario.choices) throw e;
		// the script ran into a request it did not expect (a faint, a pivot): keep its longest prefix that Showdown accepts
		for (let n = scenario.choices.length - 1; n >= 1; n--) {
			tally = JSON.parse(before);
			try {
				return { trace: record(Object.assign({}, scenario, { choices: scenario.choices.slice(0, n) })), scripted: true, cut: scenario.choices.length - n };
			} catch (e2) { /* a shorter prefix */ }
		}
		tally = JSON.parse(before);
		const plain = Object.assign({}, scenario);
		delete plain.choices;
		return { trace: record(plain), scripted: false, dropped: e.message };
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9i.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9i-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	const kindCount = {}, kindDropped = {}, kindCut = {};
	let cutCount = 0;
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, dropped = 0;
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		if (result.dropped) {
			dropped++; kindDropped[kind] = (kindDropped[kind] || 0) + 1;
			if (process.env.SLICE9I_VERBOSE) console.error(`seed ${seed} (${kind}): script dropped: ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9i-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9i seeds, ${written} traces written (${scripted} scripted, ${dropped} scripts dropped), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	console.error(`  dropped by kind: ${JSON.stringify(kindDropped)}`);
	const missing = NEW_ITEMS.filter(id => !teamItems.has(itemName(id)));
	console.error(missing.length ? `ITEMS ON NO TEAM: ${missing.join(', ')}` : `all ${NEW_ITEMS.length} slice 9i items are on some team`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
