#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9e" (slot conditions) and records each on Showdown.
//
// Slice 9e lets in four moves that put a condition on a slot of the side (`side.slotConditions`): Wish (heals the Pokemon in the slot a turn
// later, by half of the maximum HP of the user), Healing Wish and Lunar Dance (the user faints; the next Pokemon to switch into the slot is
// fully healed and cured, Lunar Dance restores PP too, and the condition waits until a Pokemon that needs it arrives), and Future Sight
// (`futuremove`: a hit on the slot two turns later, made by the user whether it is in play, benched or fainted).
//
// The teams are slice 6's (gen-slice6.js `assign`: slice 1's teams under the hazards, weather, terrain, Paradox and pivots of slices 3 to 6),
// with the four moves on a share of the sets and, around them, the items and abilities they meet. About 30% of the battles are plain random
// play over those teams; the rest are scripted openings (a pair of choices per decision point; the random policy takes over when the script ends,
// and a script that Showdown rejects is cut back to the longest prefix it accepts):
//   wishstay      A uses Wish after taking damage and stays; the heal lands at the end of the next turn (Leftovers on A: order 4 before 5)
//   wishtwice     A uses Wish two turns running: the second fails (the slot has one)
//   wishswitch    A uses Wish and switches out: the replacement (hit as it comes in) is the one healed, by A's half
//   wishfaint     A (a weak level, faster) uses Wish and is knocked out the same turn: the replacement is healed at the next turn's end
//   wishholder    A uses Wish and is knocked out on the next turn before the residual: the condition runs for a fainted holder and heals no one
//   hwpending     A uses Healing Wish after Stealth Rock was set; its replacement is at full HP when it enters (the condition waits), the hazard
//                 hurts it, and the Pokemon later switched back in (hurt, or with a status from the foe) is healed and cured
//   ldpending     the same with Lunar Dance, where the Pokemon that is healed has also used its PP
//   hwnoswitch    A has no one to switch to: Healing Wish and Lunar Dance fail and the user lives
//   fsstay        A uses Future Sight and stays; B attacks, sets a Substitute or is a Dark type (immune); the hit lands two turns later
//   fsswitch      A uses Future Sight and switches out: the hit comes from a benched user (a Life Orb on A deals no recoil then)
//   fsfaintsource A (a weak level) uses Future Sight and is knocked out, in the turn it lands or before: the hit comes from a fainted user
//   fsreplace     B switches out after Future Sight: its replacement is hit
//   fstwice       A uses Future Sight two turns running (the second fails), and again after the first lands
//   fsfainted     the foe's Shedinja faints to its own Life Orb before A's Future Sight: the condition is put on the empty slot and hits the replacement
//   fskill        Future Sight knocks out a weak target (a lone one: the battle ends there)
//   fsboth        both sides use Future Sight and Wish, so that their conditions land in the same residual phase
//   overflow      a long game of switches, then Wish and Future Sight used around turn 255, where the turn count wraps (they never resolve, or do)
//
// Usage:
//   node gen-slice9e.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9e-<seed>.json, plus slice9e-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches each
// mechanic took is printed to stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and
// result through and call nothing the battle would not call).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { Side } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'side'));
const { record } = require('./record.js');
const { makeScenario } = require('./gen-slice1.js');
const { assign: assign6 } = require('./gen-slice6.js');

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

const SLOT_MOVES = ['wish', 'healingwish', 'lunardance', 'futuresight'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const FS_ITEMS = ['lifeorb', 'leftovers', 'rockyhelmet', 'ejectbutton', 'heavydutyboots', 'choicescarf', 'blacksludge'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 3266489917 + 668265263);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	for (const id of [...SLOT_MOVES, 'stealthrock', 'quickattack', 'recover', 'substitute', 'thunderwave', 'willowisp', 'toxic', 'uturn']) {
		if (!has(id)) throw new Error(`the pool has no ${id}`);
	}
	if (!pool.species.includes('shedinja') || !pool.items.includes('lifeorb')) throw new Error('the pool has no shedinja or lifeorb');
	let scenario = assign6(scenario0, pool, seed);
	const short = (sc) => sc.teams[0].length !== 6 || sc.teams[1].length !== 6;
	for (let k = 1; short(scenario) && k < 30; k++) {
		const s2 = seed + 1000003 * k;
		scenario = assign6(makeScenario(s2, 'gen9ou', pool), pool, s2);
	}
	delete scenario.choices;
	scenario.tera = true;
	scenario.teraChance = Math.round((0.1 + 0.1 * int(5)) * 10) / 10;
	const mv = (id) => dex.moves.get(id);
	const speciesName = (id) => dex.species.get(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAb = (s, id) => { s.ability = id === '' || id === 'noability' ? 'No Ability' : dex.abilities.get(id).name; };
	const presentItems = FS_ITEMS.filter(id => pool.items.includes(id));
	// the abilities that meet a slot condition's effect: a Future Sight's hit is not an ordinary use (Infiltrator's and Mold Breaker's edits do not
	// reach it, Libero and Protean skip it), Pressure costs PP at the use, the guards and absorbers act on the hit, the switch-in abilities come after
	// a Healing Wish
	const MEETING = ['infiltrator', 'moldbreaker', 'pressure', 'protean', 'libero', 'magicguard', 'sturdy', 'multiscale', 'regenerator', 'naturalcure', 'intimidate',
		'neutralizinggas', 'magicbounce', 'prankster', 'speedboost', 'poisonheal', 'flashfire', 'shellarmor', 'unaware', 'heatproof', 'levitate'].filter(id => pool.abilities.includes(id));

	// the sprinkle: the four moves on many sets, and the items that meet them
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 22) put(s, pick(SLOT_MOVES));
		if (int(100) < 8) put(s, 'futuresight');
		if (int(100) < 6) put(s, pick(['stealthrock', 'spikes', 'toxicspikes'].filter(has)));
		if (int(100) < 15) setItem(s, pick(presentItems));
		if (int(100) < 30) setAb(s, pick(MEETING));
	}
	const kinds = [
		['random', 30], ['wishstay', 5], ['wishtwice', 3], ['wishswitch', 5], ['wishfaint', 4], ['wishholder', 4], ['hwpending', 6], ['ldpending', 5],
		['hwnoswitch', 3], ['fsstay', 7], ['fsswitch', 5], ['fsfaintsource', 5], ['fsreplace', 4], ['fstwice', 3], ['fsfainted', 4], ['fskill', 3], ['fsboth', 3],
		['overflow', 1],
	];
	const roll = int(100);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1], B2 = scenario.teams[bIdx][1], A3 = scenario.teams[aIdx][2];
	const duoC = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const full = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
	const attacks = pool.moves.filter(id => {
		const m = mv(id);
		return m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 65 && (m.accuracy === true || m.accuracy === 100);
	}).filter(id => {
		const m = mv(id);
		return m.priority === 0 && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain && m.flags.protect && !m.secondary && !m.secondaries;
	});
	const strong = pool.moves.filter(id => {
		const m = mv(id);
		return m.category !== 'Status' && m.basePower >= 80 && m.accuracy === 100 && !m.multihit && m.priority === 0 && !m.selfSwitch && !m.forceSwitch && !m.self && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.recoil;
	});
	const types = (s) => dex.species.get(s.species).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const steady = (s, spe) => {
		s.level = 100; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.item === 'Assault Vest' || s.item === 'Heavy-Duty Boots') s.item = '';
		if (s.species === 'Shedinja') s.species = speciesName(pick(real));
	};
	// A faster or slower than B (by more than a margin)
	const speeds = (aFaster) => {
		steady(A, aFaster ? 252 : 0); steady(B, 0);
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, 100, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, 100, 0) + 10 : speStat(b, 100, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const steadyBench = (...ss) => { for (const s of ss) { s.level = 100; s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; s.ability = 'No Ability'; if (s.species === 'Shedinja') s.species = speciesName(pick(real)); } };
	const setPlain = () => { for (const s of [A, B, A2, B2, A3]) { setItem(s, ''); } };
	const aFaster = int(2) === 0;
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const noPsychic = () => { // a foe that Future Sight (Psychic) can hit
		if (!canHit('futuresight', B)) B.species = speciesName(pick(real.filter(id => canHit('futuresight', { species: speciesName(id) }))));
	};
	const tm = (m) => (int(100) < 12 ? `${m} terastallize` : m);

	if (kind === 'wishstay') {
		// A takes a hit, uses Wish (slot 1), stays: the heal lands at the end of the following turn
		speeds(aFaster); setPlain(); steadyBench(A2);
		if (int(2) === 0) setItem(A, 'leftovers');
		moves(A, 'wish', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		scenario.choices = [full, duoC(tm('move 2'), 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 2', 'move 1'), duoC('move 3', 'move 1')];
	} else if (kind === 'wishtwice') {
		speeds(aFaster); setPlain(); steadyBench(A2);
		moves(A, 'wish', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		scenario.choices = [full, duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 1', 'move 2'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'wishswitch') {
		// the replacement is hit as it switches in, so it is hurt when the Wish ends the same turn
		speeds(aFaster); setPlain(); steadyBench(A2, A3);
		moves(A, 'wish', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		scenario.choices = [full, duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('switch 2', 'move 2'), duoC('move 2', 'move 1'), duoC('switch 3', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'wishfaint') {
		// A (level 5, faster) wishes and is knocked out the same turn; the replacement is hurt next turn and healed by A's half of the HP
		speeds(true); setPlain(); steadyBench(A2);
		A.level = 5; B.level = 100;
		moves(A, 'wish', pickFor(attacks, B)); moves(B, pickFor(strong, A), pickFor(strong, A));
		scenario.choices = [full, duoC('move 1', 'move 1'), duoC('switch 2', null), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'wishholder') {
		// A (level 5) wishes on turn 1 and is knocked out on turn 2 before the residual: the holder of the condition has fainted
		speeds(aFaster); setPlain(); steadyBench(A2);
		A.level = 5;
		moves(A, 'wish', pickFor(attacks, B)); moves(B, pickFor(strong, A), pickFor(strong, A), 'recover');
		B.moves = [...new Set([pickFor(strong, A), pickFor(strong, A), 'recover', 'calmmind'])];
		scenario.choices = [full, duoC('move 1', 'move 3'), duoC('move 3', 'move 1'), duoC('switch 2', null), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'hwpending' || kind === 'ldpending') {
		// the user faints, the replacement enters at full HP (the condition waits), Stealth Rock hurts it; later a hurt (or statused) Pokemon comes in
		const lunar = kind === 'ldpending';
		speeds(aFaster); setPlain(); steadyBench(A2, A3);
		const statusMove = pick(['toxic', 'willowisp', 'thunderwave']);
		moves(A, lunar ? 'lunardance' : 'healingwish', pickFor(attacks, B), pickFor(attacks, B));
		B.moves = [...new Set(['stealthrock', pickFor(attacks, A), statusMove, pickFor(attacks, A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		A2.moves = [...new Set([pickFor(attacks, B), pickFor(attacks, B), ...IDLE])].slice(0, 4);
		// the replacements' abilities (a switch-in ability runs after the condition: Intimidate, Speed Boost) and the foe's
		setAb(A2, pick(['intimidate', 'regenerator', 'naturalcure', 'speedboost', 'neutralizinggas', 'magicbounce', ''].filter(id => id === '' || pool.abilities.includes(id))));
		setAb(A3, pick(['intimidate', 'regenerator', 'naturalcure', 'pressure', ''].filter(id => id === '' || pool.abilities.includes(id))));
		const twice = int(5) < 2;
		if (twice) A2.moves = [lunar ? 'lunardance' : 'healingwish', ...A2.moves.filter(m => m !== 'lunardance' && m !== 'healingwish')].slice(0, 4);
		// the party order after a faint and a forced switch is [A2, A(fainted), A3, ...]: A3 is slot 3, and so is A2 after it goes out
		scenario.choices = [full,
			duoC('move 2', 'move 1'), duoC('move 1', 'move 2'), duoC('switch 2', null),
			// A2 (hurt by the rocks, and in the Lunar Dance case with PP used) goes out and a fresh A3 in, then A2 back in; or A2 uses the same move
			// while the first condition still waits (the second fails and the user faints all the same)
			...(twice ? [duoC('move 1', 'move 2'), duoC('switch 3', null), duoC('move 1', 'move 2')]
				: [duoC(lunar ? 'move 1' : 'switch 3', 'move 2'), duoC(lunar ? 'switch 3' : 'switch 3', int(2) ? 'move 3' : 'move 2'), duoC(lunar ? 'switch 3' : 'move 1', 'move 2'), duoC('move 1', 'move 2')])];
	} else if (kind === 'hwnoswitch') {
		// a team of one: Healing Wish and Lunar Dance fail (no one to switch to) and the user stays
		speeds(aFaster); setPlain();
		scenario.teams[aIdx] = [A];
		moves(A, 'healingwish', 'lunardance', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		const first = [`team 1`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
		scenario.choices = [aIdx === 0 ? first : [first[1], first[0]], duoC('move 3', 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 1', 'move 1')];
	} else if (kind === 'fsstay') {
		// A uses Future Sight and stays; B attacks, sets a Substitute (the hit lands on it) or is a Dark type (immune)
		speeds(aFaster); setPlain(); steadyBench(A2);
		const variant = int(5);
		if (variant === 0) B.species = speciesName(pick(real.filter(id => dex.species.get(id).types.includes('Dark'))));
		else noPsychic();
		if (int(3) === 0) setItem(A, 'lifeorb');
		const bItem = int(3) === 0 ? pick(['ejectbutton', 'redcard', 'rockyhelmet', 'leftovers'].filter(id => pool.items.includes(id))) : '';
		if (bItem) setItem(B, bItem);
		// A's ability (Infiltrator against the Substitute, Mold Breaker against a breakable ability) and B's
		setAb(A, int(3) < 2 ? pick(['infiltrator', 'moldbreaker', 'protean', 'libero', 'protean', 'libero', 'pressure'].filter(id => pool.abilities.includes(id))) : '');
		setAb(B, int(2) === 0 ? pick(['multiscale', 'sturdy', 'magicguard', 'pressure', 'shellarmor', 'unaware', 'flashfire'].filter(id => pool.abilities.includes(id))) : '');
		moves(A, 'futuresight', pickFor(attacks, B), pick(['substitute', 'recover']));
		moves(B, pickFor(attacks, A), variant === 1 ? 'substitute' : pickFor(attacks, A), pickFor(attacks, A));
		// (an Eject Button on B would be set off by A's own attacks, so A idles until the Future Sight has landed)
		const am = bItem === 'ejectbutton' || bItem === 'redcard' ? 'move 3' : 'move 2';
		scenario.choices = [full, duoC(tm('move 1'), 'move 1'), duoC(am, variant === 1 ? 'move 2' : 'move 1'), duoC(am, 'move 3'), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'fsswitch') {
		// A uses Future Sight and switches out; the hit is made by the benched A (a Life Orb on A deals no recoil then)
		speeds(aFaster); setPlain(); steadyBench(A2);
		noPsychic();
		if (int(2) === 0) setItem(A, 'lifeorb');
		moves(A, 'futuresight', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		const out = 2 + int(2);
		scenario.choices = [full, duoC('move 1', 'move 1'), ...cycle(4, (i) => duoC(i === out - 2 ? 'switch 2' : 'move 2', 'move 1'))];
	} else if (kind === 'fsfaintsource') {
		// A (level 5) uses Future Sight and is knocked out either the turn before it lands (replaced at the turn's end) or in the turn it lands
		speeds(aFaster); setPlain(); steadyBench(A2);
		noPsychic();
		A.level = 5;
		moves(A, 'futuresight', pickFor(attacks, B));
		B.moves = [...new Set(['recover', 'calmmind', pickFor(strong, A), pickFor(strong, A)])];
		if (int(2) === 0) setItem(A, 'lifeorb');
		scenario.choices = int(2) === 0
			? [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 3'), duoC('switch 2', null), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')]
			: [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('move 2', 'move 3'), duoC('switch 2', null), duoC('move 2', 'move 1')];
	} else if (kind === 'fsreplace') {
		// B switches out after Future Sight was used: its replacement (or the one after it) takes the hit
		speeds(aFaster); setPlain(); steadyBench(B2, A2);
		noPsychic();
		moves(A, 'futuresight', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		const out = int(2);
		scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', out === 0 ? 'switch 2' : 'move 1'), duoC('move 2', out === 1 ? 'switch 2' : 'move 1'), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'fstwice') {
		speeds(aFaster); setPlain(); steadyBench(A2);
		noPsychic();
		moves(A, 'futuresight', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pickFor(attacks, A));
		scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('move 2', 'move 2'), duoC('move 2', 'move 1')];
	} else if (kind === 'fsfainted') {
		// B's lead is a Shedinja with a Life Orb: its Quick Attack faints it (the recoil) before A's Future Sight, which goes on the empty slot
		speeds(aFaster); setPlain(); steadyBench(A2, B2);
		B.species = 'Shedinja'; B.level = 100; B.ability = 'No Ability'; B.item = 'Life Orb'; B.nature = 'Hardy';
		if (types(A).includes('Ghost')) A.species = speciesName(pick(real.filter(id => !dex.species.get(id).types.includes('Ghost') && canHit('futuresight', { species: speciesName(id) }))));
		if (!canHit('futuresight', B2)) B2.species = speciesName(pick(real.filter(id => canHit('futuresight', { species: speciesName(id) }))));
		moves(A, 'futuresight', pickFor(attacks, B2)); B.moves = ['quickattack', 'swift', 'tackle', 'recover'].filter(has).slice(0, 4);
		moves(B2, pickFor(attacks, A), pickFor(attacks, A));
		scenario.choices = [full, duoC('move 1', 'move 1'), duoC(null, 'switch 2'), duoC('move 2', 'move 1'), duoC('move 2', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'fskill') {
		// B (level 1) is knocked out by the hit: with one Pokemon on its team the battle ends at once, else it must switch
		speeds(aFaster); setPlain(); steadyBench(A2, B2);
		noPsychic();
		B.level = 1;
		const alone = int(2) === 0;
		if (alone) scenario.teams[bIdx] = [B];
		moves(A, 'futuresight', pickFor(attacks, B), 'recover'); moves(B, 'recover', 'calmmind', 'swordsdance');
		const first = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, alone ? 'team 1' : `team ${[1, 2, 3, 4, 5, 6].join('')}`];
		scenario.choices = [aIdx === 0 ? first : [first[1], first[0]], duoC('move 1', 'move 1'), duoC('move 3', 'move 1'), duoC('move 3', 'move 1'), duoC(null, 'switch 2'), duoC('move 3', 'move 1')];
	} else if (kind === 'fsboth') {
		// both sides use Future Sight and Wish, offset by a turn, so that the conditions of both slots come due together or in turn
		speeds(aFaster); setPlain(); steadyBench(A2, B2);
		noPsychic();
		if (!canHit('futuresight', A)) A.species = speciesName(pick(real.filter(id => canHit('futuresight', { species: speciesName(id) }))));
		// both Future Sights on turn 1 and both Wishes on turn 2 come due together on turn 3; half the time the two are the same Pokemon (a speed tie in the
		// residual's sort)
		if (int(2) === 0) { B.species = A.species; B.nature = A.nature; B.evs = { ...A.evs }; B.ivs = { ...A.ivs }; B.level = A.level; B.gender = A.gender; }
		moves(A, 'futuresight', 'wish', pickFor(attacks, B)); moves(B, 'futuresight', 'wish', pickFor(attacks, A));
		if (int(2) === 0) { setItem(A, 'leftovers'); if (int(2) === 0) setItem(B, 'leftovers'); }
		scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 3', 'move 3'), duoC('move 3', 'move 3'), duoC('move 1', 'move 1'), duoC('move 3', 'move 3')];
	} else if (kind === 'overflow') {
		// switches until the turn count is about to wrap (the first battle turn is 1), then Wish and Future Sight around turn 255 (Wish used on turn 255 resolves,
		// used on 256 never does; Future Sight used up to turn 254 resolves, from 255 on never does)
		speeds(aFaster); setPlain(); steadyBench(A2, B2);
		noPsychic();
		const tf = 253 + int(4), tw = 254 + int(4);
		moves(A, 'futuresight', pickFor(attacks, B)); moves(B, 'wish', pickFor(attacks, A), 'recover');
		scenario.maxTurns = 400;
		const turns = [];
		for (let turn = 1; turn <= tw + 5; turn++) {
			const a = turn === tf ? 'move 1' : turn > tf ? 'move 2' : 'switch 2';
			const b = turn === tw ? 'move 1' : turn > tw ? 'move 2' : 'switch 2';
			turns.push(duoC(a, b));
		}
		scenario.choices = [full, ...turns];
	}
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		wish: { set: 0, restartFailed: 0, ended: 0, healed: 0, endedFullHp: 0, endedFainted: 0, healedOther: 0, neverResolves: 0 },
		healingwish: { set: 0, restartFailed: 0, failedNoSwitch: 0, swapped: 0, healedHp: 0, curedStatus: 0, waited: 0 },
		lunardance: { set: 0, restartFailed: 0, failedNoSwitch: 0, swapped: 0, restoredPP: 0, waited: 0 },
		futuremove: {
			set: 0, restartFailed: 0, setOnFainted: 0, ended: 0, hit: 0, skippedFainted: 0, fromActive: 0, fromBenched: 0, fromFainted: 0, lifeOrbRecoil: 0,
			hitImmune: 0, hitSubstitute: 0, knockedOut: 0, atReplacement: 0, neverResolves: 0, endedBattle: 0,
		},
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const addSlotCondition = Side.prototype.addSlotCondition;
	Side.prototype.addSlotCondition = function (target, status, source, sourceEffect) {
		const c = t();
		const id = this.battle.dex.conditions.get(status).id;
		const pos = target && target.position !== undefined ? target.position : target;
		const had = !!(this.slotConditions[pos] && this.slotConditions[pos][id]);
		const fainted = target && target.fainted;
		const r = addSlotCondition.call(this, target, status, source, sourceEffect);
		const b = c && c[id === 'futuremove' ? 'futuremove' : id];
		if (b) {
			if (r) {
				b.set++;
				if (id === 'futuremove') { if (fainted) b.setOnFainted++; this.slotConditions[pos][id].origTarget = target; }
			} else if (had) b.restartFailed++;
		}
		return r;
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && effect) {
			if ((effect.id === 'healingwish' || effect.id === 'lunardance') && eventid === 'TryHit' && target && target.side) {
				// the move's own onTryHit (effect is the move here): a fail when the side cannot switch
				const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
				if (r === this.NOT_FAIL) c[effect.id].failedNoSwitch++;
				return r;
			}
			if (effect.id === 'wish' && eventid === 'End' && target) {
				c.wish.ended++;
				if (target.fainted) c.wish.endedFainted++;
				else if (target.hp >= target.maxhp) c.wish.endedFullHp++;
				else {
					const before = target.hp;
					const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
					if (target.hp > before) { c.wish.healed++; if (state.source && state.source !== target) c.wish.healedOther++; }
					return r;
				}
			}
			if (effect.id === 'wish' && eventid === 'Start' && this.turn >= 256) c.wish.neverResolves++;
			if (effect.id === 'futuremove' && eventid === 'Start' && this.turn >= 255) c.futuremove.neverResolves++;
			if ((effect.id === 'healingwish' || effect.id === 'lunardance') && eventid === 'Swap' && target) {
				const b = c[effect.id];
				b.swapped++;
				const hurt = target.hp < target.maxhp, status = !!target.status;
				const ppShort = target.moveSlots.some(m => m.pp < m.maxpp);
				const needs = !target.fainted && (hurt || status || (effect.id === 'lunardance' && ppShort));
				if (!needs) b.waited++;
				else if (effect.id === 'healingwish') { if (hurt) b.healedHp++; if (status) b.curedStatus++; } else if (ppShort) b.restoredPP++;
			}
			if (effect.id === 'futuremove' && eventid === 'End' && target) {
				const f = c.futuremove;
				f.ended++;
				const src = state.source;
				if (target.fainted || target === src) f.skippedFainted++;
				else {
					f.hit++;
					if (src.isActive && !src.fainted) f.fromActive++; else if (src.fainted) f.fromFainted++; else f.fromBenched++;
					if (target.volatiles.substitute) f.hitSubstitute++;
					if (state.origTarget && state.origTarget !== target) f.atReplacement++;
					if (target.hasType && !dex.getImmunity('Psychic', target.getTypes())) f.hitImmune++;
					const hpBefore = target.hp, srcHp = src.hp;
					const sideLeft = target.side.pokemonLeft;
					const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
					if (target.hp === 0 || target.fainted || target.faintQueued) f.knockedOut++;
					if (src.isActive && src.hp < srcHp && src.item === 'lifeorb') f.lifeOrbRecoil++;
					if (this.ended) f.endedBattle++;
					void hpBefore; void sideLeft;
					return r;
				}
			}
		}
		return singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
	};
}

// counters that cannot be hit by construction or are rare by nature
// - futuremove.endedBattle: a lone target knocked out by the hit; scripted ('fskill'), but the script can be cut short by a miss.
// - the neverResolves counters need a game of 255 turns ('overflow'), a small share of the set.
const STRUCTURAL_ZERO = [];

// The random policy can pick a switch that the request lists and Showdown then rejects ("The Pokemon in slot N can only switch in once": a
// mid-turn request for a Pokemon that has just been switched in, whose slot is the one the same side chose for the turn; Showdown's `clearChoice`
// takes the queued switch for a choice already made). That is the recorder's, not the engine's: the battle is recorded again with the policy's
// next seed.
function recordWithPolicy(scenario) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		try { return record(attempt); } catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

// A script that Showdown rejects (a faint asks for a switch where the script has a move) is cut back to the longest prefix that it accepts;
// the random policy plays on from there. Only a script with no accepted prefix is dropped altogether.
function recordScenario(scenario) {
	const before = JSON.stringify(activeTally);
	const choices = scenario.choices;
	let lastError = null;
	for (let n = choices ? choices.length : 0; ; n--) {
		const attempt = Object.assign({}, scenario);
		if (choices) { if (n >= 1) attempt.choices = choices.slice(0, n); else delete attempt.choices; }
		try {
			const trace = recordWithPolicy(attempt);
			return { trace, scripted: !!attempt.choices, cut: choices && attempt.choices && attempt.choices.length < choices.length, dropped: lastError && !attempt.choices ? lastError : null };
		} catch (e) {
			if (!attempt.choices) throw e;
			lastError = e.message;
			if (process.env.SLICE9E_VERBOSE) console.error(`  ${scenario.kind}: script of ${n} choices rejected: ${e.message.split('\n')[0].slice(0, 160)}`);
			activeTally = JSON.parse(before);
		}
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9e.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	for (const id of pool.moves) if (!dex.moves.get(id).exists) throw new Error(`unknown move ${id}`);
	for (const id of pool.species) if (!dex.species.get(id).exists) throw new Error(`unknown species ${id}`);
	for (const id of pool.abilities) if (id !== 'noability' && !dex.abilities.get(id).exists) throw new Error(`unknown ability ${id}`);
	for (const id of pool.items) if (id !== '' && !dex.items.get(id).exists) throw new Error(`unknown item ${id}`);
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9e-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, dropped = 0, cutCount = 0;
	const droppedBy = {}, cutBy = {}, byKind = {};
	const moveSeen = new Set();
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		byKind[scenario.kind] = (byKind[scenario.kind] || 0) + 1;
		for (const side of scenario.teams) for (const s of side) for (const m of s.moves) moveSeen.add(m);
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scriptedCount++;
		if (result.cut) { cutCount++; cutBy[scenario.kind] = (cutBy[scenario.kind] || 0) + 1; }
		if (result.dropped) {
			dropped++;
			droppedBy[scenario.kind] = (droppedBy[scenario.kind] || 0) + 1;
			if (process.env.SLICE9E_VERBOSE) console.error(`seed ${seed}: script dropped (${scenario.kind}, turn ${(scenario.choices || []).length}): ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9e-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9e seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short, ${dropped} scripts dropped), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(byKind)}`);
	console.error(`scripts cut short by kind: ${JSON.stringify(cutBy)}`);
	console.error(`scripts dropped by kind: ${JSON.stringify(droppedBy)}`);
	const missing = SLOT_MOVES.filter(id => !moveSeen.has(id));
	console.error(missing.length ? `MOVES NOT IN ANY TEAM: ${missing.join(', ')}` : 'every slice 9e move is in some team');
	console.error('tally (from Showdown\'s own events):');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(activeTally)) {
		console.error(`  ${k}: ${JSON.stringify(v)}`);
		walk(k, v);
	}
	if (zeros.length) console.error(`ZERO COUNTERS (not structural): ${zeros.join(', ')}`);
	else console.error('no counter is zero except the structural ones');
}

module.exports = { assign, install, newTally, setTally: (x) => { activeTally = x; } };
