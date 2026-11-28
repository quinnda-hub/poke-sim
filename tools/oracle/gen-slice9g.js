#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9g" (the one-off moves) and records each on Showdown.
//
// Slice 9g lets in the moves that need a mechanic of their own, none shared with another phase: the crash moves (High Jump Kick, Supercell Slam,
// Steel Beam: `onMoveFail`, and Steel Beam's `mindBlownRecoil`; Axe Kick has the same crash but its confusion secondary is 9b's), the moves that
// faint their user (Explosion, Misty Explosion, Self-Destruct: `selfdestruct: 'always'`, before the hit steps; Memento: `'ifHit'`), First Impression
// (`activeMoveActions`), Upper Hand (the foe's queued action and its priority), the `cantusetwice` moves (Gigaton Hammer, Blood Moon: disabled at
// `endTurn`), the `willCrit` moves (Flower Trick, Wicked Blow, Frost Breath, Surging Strikes), Dragon Darts (`smartTarget`, which in singles is a
// plain two-hit move), Belly Drum, Clangorous Soul, Take Heart and Growth (self boosts that cost HP, cure a status or read the weather), Sparkling
// Aria (`onAfterMove`: its burn cure) and Burning Jealousy (a secondary `onHit` that reads `statsRaisedThisTurn`).
//
// The teams are slice 6's (gen-slice6.js `assign`), with one of the new moves on 45% of the sets, the moves and abilities that meet them on many,
// and a Pokemon of a team that is often the user of a move. About 30% of the battles are plain random play over those teams; the rest are scripted
// openings (a pair of choices per decision point; the random policy takes over when the script ends, and a script that Showdown rejects is cut
// back to the prefix it accepts):
//   crash      a crash move against a Ghost or Ground foe (immune), Protect, a Substitute, or an accuracy miss; a Magic Guard user (no crash damage);
//              a one-HP user; Steel Beam's recoil after a hit, on a Substitute, and with Magic Guard
//   boom       Explosion, Misty Explosion or Self-Destruct against a Ghost foe (no hit, the user faints all the same), Protect, a Substitute, a foe
//              it knocks out (a last Pokemon on each side too: the winner), with and without Misty Terrain
//   memento    Memento against Protect, a Substitute, Clear Body, Mirror Armor, Contrary, Defiant, Unaware, a foe at -6, and repeated
//   drum       Belly Drum (at full HP, below half, at +6, with Contrary), repeated; the Shedinja clause
//   soul       Clangorous Soul at, above and below 33% of the HP, with Contrary, at +6 in every stat, and a one-HP user
//   heart      Take Heart with each major status, with no status, at +6
//   growth     Growth in sun (Sunny Day, Drought) and out of it, up to +6
//   first      First Impression on the first turn, the second turn (fails), after a switch out and in, against Protect and a Substitute
//   hand       Upper Hand against a foe that moves with priority, with a status move, with a normal attack, or switches out
//   hammer     Gigaton Hammer or Blood Moon twice in a row (the second is disabled), under a Choice item (Struggle), and with Encore
//   crit       a `willCrit` move against Shell Armor, Reflect, Light Screen, a Substitute, a burned user, and an Intimidated one
//   aria       Sparkling Aria against a burned foe (cured), Shield Dust, a Substitute, Protect, Water Absorb, Soundproof, and a foe it knocks out
//   jealousy   Burning Jealousy against a foe that has raised its stats (Swords Dance, Defiant), one that has not, Shield Dust and a Substitute
//   darts      Dragon Darts against a Fairy type (immune), a Substitute, Protect, Multiscale and Weak Armor
//
// Usage: node gen-slice9g.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice9g-<seed>.json and slice9g-{moves,species,abilities,items}.json (copies of the pool). A tally of each branch is printed to
// stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result through).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { BattleActions } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-actions'));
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

// the moves this phase accepts that the pool of slice 8g did not have (Axe Kick is not among them: its confusion is 9b's). The list is checked
// against the pool, and the pool's difference from slice 8g's is added: a move that the engine accepts for a reason of this phase is on a team.
const WANTED = [
	'dragondarts', 'gigatonhammer', 'flowertrick', 'firstimpression', 'upperhand', 'highjumpkick', 'supercellslam', 'steelbeam', 'explosion',
	'memento', 'mistyexplosion', 'bellydrum', 'clangoroussoul', 'takeheart', 'sparklingaria', 'growth', 'burningjealousy',
];
let newMoves = WANTED;
const CRASH = ['highjumpkick', 'supercellslam', 'steelbeam'];
const BOOM = ['explosion', 'mistyexplosion', 'selfdestruct'];
const WILL_CRIT = ['flowertrick', 'wickedblow', 'frostbreath', 'surgingstrikes'];
const HAMMER = ['gigatonhammer', 'bloodmoon'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const PRIORITY_MOVES = (pool) => pool.moves.filter(id => { const m = dex.moves.get(id); return m.priority >= 1 && m.category !== 'Status' && !m.flags.charge && !m.selfdestruct; });

const abilityName = (id) => id === '' || id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';
const teamMoves = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 3266489917);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	for (const id of newMoves) if (!has(id)) throw new Error(`the pool has no ${id}`);
	const short = (sc) => sc.teams[0].length !== 6 || sc.teams[1].length !== 6;
	let scenario = assign6(scenario0, pool, seed);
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
		if (!has(id) || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const ab = (s, id) => { s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || pool.items.includes(id)) s.item = itemName(id); };

	// sprinkle: the new moves on 45% of the sets, and what meets them on many
	const KIT = ['protect', 'substitute', 'willowisp', 'swordsdance', 'sunnyday', 'mistyterrain', 'reflect', 'lightscreen', 'toxic', 'recover', 'thunderwave', 'encore', 'taunt',
		'knockoff', 'suckerpunch', 'quickattack', 'extremespeed', 'partingshot', 'uturn', 'trick'].filter(has);
	const ABILITIES = ['magicguard', 'contrary', 'clearbody', 'mirrorarmor', 'defiant', 'shielddust', 'shellarmor', 'sturdy', 'pressure', 'flamebody', 'levitate', 'drought',
		'unaware', 'multiscale', 'weakarmor', 'waterabsorb', 'soundproof', 'intimidate', 'sniper', 'guts', 'flashfire', 'heatproof', 'moxie', 'berserk', 'magician',
		'pickpocket', 'roughskin', 'static', 'synchronize', 'regenerator', 'naturalcure', 'justified', 'gooey', 'speedboost', 'poisonheal', 'toxicchain', 'magicbounce',
		'moldbreaker', 'neutralizinggas', 'prankster', 'libero', 'protean'].filter(a => pool.abilities.includes(a));
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) put(s, pick(newMoves));
		if (int(100) < 20) put(s, pick(newMoves));
		if (int(100) < 30) put(s, pick(KIT));
		if (int(100) < 25) ab(s, pick(ABILITIES));
		const r = int(100);
		if (r < 6) item(s, 'choicescarf'); else if (r < 12) item(s, 'choiceband'); else if (r < 16) item(s, 'rockyhelmet'); else if (r < 20) item(s, 'lifeorb');
		else if (r < 23) item(s, 'focussash'); else if (r < 27) item(s, 'ejectbutton'); else if (r < 30) item(s, 'redcard'); else if (r < 33) item(s, 'leftovers');
	}
	for (const side of [0, 1]) for (const s of scenario.teams[side]) for (const m of s.moves) teamMoves.add(m);

	const kinds = [
		['random', 28], ['crash', 8], ['boom', 8], ['memento', 4], ['drum', 4], ['soul', 4], ['heart', 4], ['growth', 3], ['first', 5], ['hand', 5], ['hammer', 5],
		['crit', 5], ['aria', 6], ['jealousy', 6], ['darts', 5],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1], B2 = scenario.teams[bIdx][1];
	const duo = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const teams = (an, bn) => { const pair = [null, null]; pair[aIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, an).join('')}`; pair[bIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, bn).join('')}`; return pair; };
	const full = () => teams(6, 6);
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.species === 'Shedinja') s.species = speciesName(pick(real));
	};
	const speciesOf = (s) => dex.species.get(s.species);
	const types = (s) => speciesOf(s).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	// A faster or slower than B (by more than a margin)
	const pair = (aFaster, levelA, levelB) => {
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, levelA, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, levelB, 0) + 10 : speStat(b, levelB, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		// (a low-level foe is slower than anything at a higher level: any pair will do)
		A.species = speciesName(pick(real)); B.species = speciesName(pick(real));
	};
	const duel = (aFaster, levelA, levelB) => { steady(A, levelA || 100, aFaster ? 252 : 0); steady(B, levelB || 100, 0); pair(aFaster, levelA || 100, levelB || 100); };
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(Boolean))].slice(0, 4);
		for (const m of IDLE.concat(['tackle'])) { if (s.moves.length < 4 && has(m) && !s.moves.includes(m)) s.moves.push(m); }
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const attacks = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 90 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.hasCrashDamage && !m.willCrit; });
	const strike = (s) => { const ok = attacks.filter(id => hits(id, s)); return pick(ok.length ? ok : attacks); };
	const bySpecies = (pred) => real.filter(id => pred(dex.species.get(id)));
	const immuneTo = (type) => bySpecies(sp => !dex.getImmunity(type, sp.types));
	const idle = () => pick(IDLE.filter(has));
	const x = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const aFast = int(2) === 0;

	if (kind === 'crash') {
		// A (a crash move in slot 1) against an immune foe, Protect, a Substitute or none of them
		duel(aFast, 100, 100);
		const m1 = pick(CRASH.filter(has));
		const variant = pick(['immune', 'protect', 'sub', 'plain', 'guard', 'one', 'beam', 'beamguard', 'miss', 'miss']);
		let first = m1;
		if ((variant === 'beam' || variant === 'beamguard') && has('steelbeam')) first = 'steelbeam';
		set(A, first, strike(B), idle());
		set(B, strike(A), idle(), 'protect', 'substitute');
		if (variant === 'immune') {
			const ims = immuneTo(mv(first).type);
			if (ims.length) B.species = speciesName(pick(ims));
		} else if (variant === 'guard') {
			ab(A, 'magicguard'); if (pool.items.includes('lifeorb') && int(2)) item(A, 'lifeorb');
		} else if (variant === 'one') {
			A.species = 'Shedinja'; A.level = 100; A.nature = 'Hardy'; A.evs = { hp: 0, atk: 252, def: 0, spa: 252, spd: 0, spe: 252 }; if (int(2)) ab(A, 'magicguard');
		}
		if (variant === 'beam') { B.level = 100; ab(B, int(2) ? 'noability' : 'sturdy'); }
		if (variant === 'beamguard') { ab(A, 'magicguard'); if (int(2)) A.species = 'Shedinja'; }
		if (variant === 'miss') B.moves = [...new Set([strike(A), ...['sandattack', 'doubleteam', 'flash', 'smokescreen'].filter(has)])].slice(0, 4);
		if (variant === 'miss') while (B.moves.length < 4) B.moves.push('tackle');
		const Bmove = (i) => (variant === 'protect' ? (i % 2 ? 'move 3' : 'move 1') : variant === 'sub' ? (i % 3 === 0 ? 'move 4' : 'move 1') : variant === 'miss' ? (i < 4 ? `move ${Math.min(2 + (i % 2), B.moves.length)}` : 'move 1') : 'move 1');
		scenario.choices = [full(), ...cycle(8, (i) => duo(i === 5 ? x('move 1') : 'move 1', Bmove(i)))];
	} else if (kind === 'boom') {
		// A (an exploding move in slot 1) against a Ghost foe (Explosion), Protect, a Substitute, a foe it knocks out, with Misty Terrain
		duel(aFast, 100, int(3) === 0 ? 5 : 100);
		const m1 = pick(BOOM.filter(has));
		const variant = pick(['ghost', 'protect', 'sub', 'ko', 'last', 'misty', 'misty', 'plain']);
		set(A, m1, variant === 'misty' ? 'mistyterrain' : strike(B), idle());
		if (variant === 'misty') { A.moves = [m1, 'mistyterrain', ...A.moves.filter(m => m !== m1 && m !== 'mistyterrain')].slice(0, 4); }
		set(B, strike(A), 'protect', 'substitute', idle());
		if (variant === 'ghost') { const g = bySpecies(sp => sp.types.includes('Ghost')); if (g.length) B.species = speciesName(pick(g)); }
		if (variant === 'ko') B.level = 1;
		if (variant === 'last') {
			B.level = 1;
			// one Pokemon on each side (the engine's team preview takes a permutation of the whole team)
			scenario.teams[aIdx] = [A]; scenario.teams[bIdx] = [B];
			scenario.choices = [teams(1, 1), duo('move 1', 'move 1')];
			return scenario;
		}
		const Bmove = (i) => (variant === 'protect' ? 'move 2' : variant === 'sub' ? 'move 3' : 'move 1');
		scenario.choices = [full(), ...(variant === 'misty'
			? [duo('move 2', 'move 1'), duo('move 1', Bmove(1)), duo('move 1', 'move 1'), duo('move 1', 'move 1')]
			: [duo(variant === 'sub' ? 'move 1' : 'move 1', Bmove(0)), duo('move 1', 'move 1'), duo('move 1', 'move 1')])];
	} else if (kind === 'memento') {
		duel(aFast, 100, 100);
		const foeAb = pick(['noability', 'clearbody', 'mirrorarmor', 'contrary', 'defiant', 'unaware', 'noability', 'magicbounce', 'guarddog', 'shielddust']
			.filter(a => a === 'noability' || pool.abilities.includes(a)));
		ab(B, foeAb);
		const prot = pick(['protect', 'substitute', null]);
		for (const s of [A, A2]) { s.level = 100; s.moves = [...new Set(['memento', strike(B), idle()])]; while (s.moves.length < 4) s.moves.push('tackle'); }
		set(B, strike(A), prot || idle(), idle());
		const A3 = scenario.teams[aIdx][2];
		A3.moves = ['memento', 'tackle', 'recover', 'swordsdance'].filter(has).slice(0, 4);
		scenario.choices = [full(), duo('move 1', prot ? 'move 2' : 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1')];
	} else if (kind === 'drum') {
		duel(aFast, 100, 100);
		if (int(3) === 0) ab(A, 'contrary');
		if (int(8) === 0) { A.species = 'Shedinja'; A.nature = 'Hardy'; }
		set(A, 'bellydrum', 'recover', 'swordsdance', strike(B));
		set(B, strike(A), idle(), strike(A), 'substitute');
		const seq = [1, 1, 2, 1, 3, 1, 2, 1];
		scenario.choices = [full(), ...seq.map((m, i) => duo(`move ${m}`, i % 3 === 2 ? 'move 2' : 'move 1'))];
	} else if (kind === 'soul') {
		const lvB = pick([30, 45, 60, 80, 100]);
		duel(aFast, 100, lvB);
		if (int(3) === 0) ab(A, 'contrary');
		if (int(8) === 0) { A.species = 'Shedinja'; A.nature = 'Hardy'; }
		set(A, 'clangoroussoul', 'recover', strike(B), idle());
		set(B, strike(A), strike(A), idle(), 'substitute');
		const seq = [1, 2, 1, 2, 1, 2, 1, 2, 1, 2, 1, 2, 1];
		scenario.choices = [full(), ...seq.map((m, i) => duo(`move ${m}`, i % 4 === 3 ? 'move 3' : i % 2 ? 'move 4' : 'move 1'))];
	} else if (kind === 'heart') {
		duel(aFast, 100, 100);
		const st = ['willowisp', 'toxic', 'thunderwave', 'poisonpowder', 'glare', 'nuzzle', 'toxicspikes'].filter(has);
		set(A, 'takeheart', 'recover', strike(B), 'swordsdance');
		set(B, pick(st), pick(st), strike(A), idle());
		const seq = [1, 1, 1, 1, 1, 2, 1, 1];
		scenario.choices = [full(), ...seq.map((m, i) => duo(`move ${m}`, i < 2 ? `move ${i + 1}` : i % 2 ? 'move 3' : 'move 1'))];
	} else if (kind === 'growth') {
		duel(aFast, 100, 100);
		const sun = int(3) !== 0;
		if (sun && has('sunnyday') && int(2) === 0) { ab(A, pool.abilities.includes('drought') ? 'drought' : 'noability'); }
		set(A, 'growth', has('sunnyday') ? 'sunnyday' : idle(), strike(B), 'recover');
		set(B, strike(A), idle(), has('sunnyday') && int(3) === 0 ? 'sunnyday' : strike(A), 'recover');
		const seq = sun ? [2, 1, 1, 1, 1, 3, 1] : [1, 1, 1, 1, 1, 3, 1];
		scenario.choices = [full(), ...seq.map((m, i) => duo(`move ${m}`, i % 3 === 2 ? 'move 2' : 'move 1'))];
	} else if (kind === 'first') {
		duel(aFast, 100, 100);
		set(A, 'firstimpression', strike(B), idle());
		set(B, strike(A), 'protect', 'substitute', idle());
		const variant = pick(['plain', 'prot', 'sub', 'switch']);
		const b = (i) => (variant === 'prot' ? (i === 0 ? 'move 2' : 'move 1') : variant === 'sub' ? (i === 0 ? 'move 3' : 'move 1') : 'move 1');
		scenario.choices = variant === 'switch'
			? [full(), duo('move 1', 'move 1'), duo('move 1', 'move 1'), duo('switch 2', 'move 1'), duo('switch 2', 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1')]
			: [full(), ...cycle(4, (i) => duo('move 1', b(i))), duo('move 2', 'move 1')];
		if (variant === 'switch') A2.moves = ['firstimpression', ...[strike(B), idle()]].slice(0, 4);
		if (variant === 'switch') { A2.moves = [...new Set(A2.moves)]; while (A2.moves.length < 4) A2.moves.push('tackle'); }
	} else if (kind === 'hand') {
		duel(aFast, 100, 100);
		const prios = PRIORITY_MOVES(pool);
		set(A, 'upperhand', strike(B), idle());
		const B1 = prios.length ? pick(prios) : strike(A);
		set(B, B1, strike(A), 'protect', idle());
		B.moves = [...new Set([B1, ...B.moves.filter(m => m !== B1)])].slice(0, 4);
		while (B.moves.length < 4) B.moves.push('tackle');
		scenario.choices = [full(), ...cycle(8, (i) => duo('move 1', `move ${(i % 4) + 1}`)), duo('move 1', 'switch 2'), duo('move 1', 'move 1')];
	} else if (kind === 'hammer') {
		duel(aFast, 100, 100);
		const hm = pick(HAMMER.filter(has));
		const variant = pick(['plain', 'choice', 'encore', 'plain', 'switch']);
		set(A, hm, strike(B), idle());
		if (variant === 'choice') item(A, pick(['choiceband', 'choicescarf', 'choicespecs'].filter(i => pool.items.includes(i))));
		set(B, strike(A), has('encore') ? 'encore' : idle(), idle());
		if (variant === 'encore') B.moves = ['encore', ...B.moves.filter(m => m !== 'encore')].slice(0, 4);
		scenario.choices = variant === 'switch'
			? [full(), duo('move 1', 'move 1'), duo('switch 2', 'move 1'), duo('switch 2', 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1'), duo('move 2', 'move 1')]
			: [full(), duo('move 1', variant === 'encore' ? 'move 1' : 'move 2'), duo('move 1', 'move 1'), duo('move 1', 'move 2'), duo('move 2', 'move 1'), duo('move 1', 'move 1'), duo('move 1', 'move 1')];
		if (variant === 'encore') scenario.choices = [full(), duo('move 1', 'move 2'), duo('move 1', 'move 1'), duo('move 1', 'move 3'), duo('move 1', 'move 1'), duo('move 2', 'move 1')];
	} else if (kind === 'crit') {
		duel(aFast, 100, 100);
		const cm = pick(WILL_CRIT.filter(has));
		const variant = pick(['shell', 'reflect', 'lscreen', 'sub', 'burn', 'plain', 'intim', 'sniper']);
		set(A, cm, strike(B), idle());
		set(B, strike(A), 'substitute', 'reflect', 'lightscreen');
		if (variant === 'shell') ab(B, pool.abilities.includes('shellarmor') ? 'shellarmor' : 'noability');
		if (variant === 'burn') { item(A, pool.items.includes('flameorb') ? 'flameorb' : ''); if (pool.abilities.includes('guts') && int(2)) ab(A, 'guts'); }
		if (variant === 'intim') { ab(B, 'intimidate'); }
		if (variant === 'sniper') ab(A, pool.abilities.includes('sniper') ? 'sniper' : 'noability');
		const b = (i) => (variant === 'reflect' ? (i === 0 ? 'move 3' : 'move 1') : variant === 'lscreen' ? (i === 0 ? 'move 4' : 'move 1') : variant === 'sub' ? (i === 0 ? 'move 2' : 'move 1') : 'move 1');
		scenario.choices = [full(), ...cycle(6, (i) => duo('move 1', b(i)))];
	} else if (kind === 'aria') {
		duel(aFast, 100, int(3) === 0 ? 30 : 100);
		const variant = pick(['burn', 'burn', 'dust', 'sub', 'protect', 'absorb', 'sound', 'ko']);
		set(A, has('willowisp') ? 'willowisp' : idle(), 'sparklingaria', strike(B), idle());
		A.moves = [...new Set(['willowisp', 'sparklingaria', ...A.moves])].filter(has).slice(0, 4);
		set(B, strike(A), 'substitute', 'protect', idle());
		if (variant === 'dust') ab(B, pool.abilities.includes('shielddust') ? 'shielddust' : 'noability');
		if (variant === 'absorb') ab(B, pool.abilities.includes('waterabsorb') ? 'waterabsorb' : 'noability');
		if (variant === 'sound') ab(B, pool.abilities.includes('soundproof') ? 'soundproof' : 'noability');
		if (variant === 'ko') B.level = 20;
		const b = (i) => (variant === 'sub' ? (i === 0 ? 'move 2' : 'move 1') : variant === 'protect' ? (i % 2 ? 'move 3' : 'move 1') : 'move 1');
		scenario.choices = [full(), duo('move 1', b(0)), ...cycle(5, (i) => duo('move 2', b(i + 1))), duo('move 2', 'move 1')];
	} else if (kind === 'jealousy') {
		duel(aFast, 100, 100);
		const variant = pick(['boost', 'boost', 'none', 'dust', 'sub', 'defiant', 'fire']);
		set(A, 'burningjealousy', strike(B), idle());
		const boosters = ['swordsdance', 'calmmind', 'dragondance', 'nastyplot', 'bulkup', 'agility', 'shellsmash', 'quiverdance'].filter(has);
		set(B, pick(boosters), strike(A), 'substitute', pick(boosters));
		if (variant === 'dust') ab(B, pool.abilities.includes('shielddust') ? 'shielddust' : 'noability');
		if (variant === 'defiant') { ab(B, pool.abilities.includes('defiant') ? 'defiant' : 'noability'); ab(A, pool.abilities.includes('intimidate') ? 'intimidate' : 'noability'); }
		if (variant === 'fire') { const f = bySpecies(sp => sp.types.includes('Fire')); if (f.length) B.species = speciesName(pick(f)); }
		const b = (i) => (variant === 'none' ? 'move 2' : variant === 'sub' ? (i === 0 ? 'move 3' : i % 2 ? 'move 1' : 'move 4') : variant === 'defiant' ? 'move 2' : i % 2 ? 'move 1' : 'move 4');
		scenario.choices = [full(), ...cycle(6, (i) => duo(variant === 'defiant' ? 'move 1' : i % 2 ? 'move 1' : 'move 3', b(i)))];
		if (variant === 'boost' || variant === 'dust' || variant === 'fire') scenario.choices = [full(), duo('move 3', 'move 1'), duo('move 1', 'move 2'), duo('move 1', 'move 4'), duo('move 1', 'move 1'), duo('move 1', 'move 2'), duo('move 1', 'move 2')];
	} else if (kind === 'darts') {
		duel(aFast, 100, 100);
		const variant = pick(['fairy', 'sub', 'protect', 'multiscale', 'weak', 'plain']);
		set(A, 'dragondarts', strike(B), idle());
		set(B, strike(A), 'substitute', 'protect', idle());
		if (variant === 'fairy') { const f = bySpecies(sp => sp.types.includes('Fairy')); if (f.length) B.species = speciesName(pick(f)); }
		if (variant === 'multiscale') ab(B, pool.abilities.includes('multiscale') ? 'multiscale' : 'noability');
		if (variant === 'weak') ab(B, pool.abilities.includes('weakarmor') ? 'weakarmor' : 'noability');
		if (variant === 'plain' && pool.items.includes('rockyhelmet')) item(B, 'rockyhelmet');
		const b = (i) => (variant === 'sub' ? (i === 0 ? 'move 2' : 'move 1') : variant === 'protect' ? (i % 2 ? 'move 3' : 'move 1') : 'move 1');
		scenario.choices = [full(), ...cycle(6, (i) => duo('move 1', b(i)))];
	}
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		moveFail: { highjumpkick: 0, supercellslam: 0, steelbeam: 0, other: 0 },
		crash: { damaged: 0, blockedByMagicGuard: 0, onOneHpUser: 0, userFainted: 0 },
		crashIntoImmune: 0,
		crashIntoProtect: 0,
		steelBeam: { recoilAfterHit: 0, recoilOnSubstitute: 0, recoilBlockedByMagicGuard: 0 },
		selfdestruct: { always: 0, alwaysMissed: 0, alwaysTie: 0, ifHit: 0, ifHitBoostsFailed: 0, ifHitBlocked: 0, mistyBoosted: 0 },
		bellyDrum: { used: 0, failedHp: 0, failedPlus6: 0, contrary: 0, onOneHp: 0 },
		clangorous: { used: 0, failedHp: 0, failedAtCap: 0, contrary: 0 },
		takeHeart: { cured: 0, boostOnly: 0, failed: 0 },
		growth: { sun: 0, plain: 0 },
		firstImpression: { used: 0, failed: 0 },
		upperHand: { worked: 0, failed: 0 },
		cantUseTwice: { disabled: 0, struggle: 0, encoreHeld: 0 },
		willCrit: { hits: 0, cancelledByShellArmor: 0, bypassedScreen: 0 },
		darts: { hits: 0, onSubstitute: 0, immune: 0 },
		aria: { cured: 0, volatileKept: 0, intoBurned: 0, intoShieldDust: 0 },
		jealousy: { burned: 0, notBurned: 0, intoDust: 0, onSubstitute: 0 },
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'MoveFail' && effect && source) {
			const id = effect.id;
			if (id in c.moveFail) c.moveFail[id]++; else c.moveFail.other++;
			if (CRASH.includes(id)) {
				if (target && target.volatiles.substitute) { /* the substitute took it: no failure */ }
				if (source.maxhp === 1) c.crash.onOneHpUser++;
				if (target && target.types.some(ty => !this.dex.getImmunity(effect.type, [ty]))) c.crashIntoImmune++;
				if (target && target.volatiles.protect) c.crashIntoProtect++;
			}
		}
		return singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, instafaint) {
		const c = t();
		const eff = effect && typeof effect === 'object' ? effect : null;
		const r = damage.call(this, dmg, target, source, effect, instafaint);
		if (c && eff && eff.effectType === 'Condition' && eff.exists === false && [...CRASH, 'axekick'].includes(eff.id) && source && source === target) {
			if (r) { c.crash.damaged++; if (!source.hp) c.crash.userFainted++; } else if (source.hasAbility('magicguard')) c.crash.blockedByMagicGuard++;
			// Steel Beam's damage after a hit (applyRecoilDamage) and after a miss (onMoveFail) have the same effect: told apart by whether the move hit
			if (eff.id === 'steelbeam' && this.activeMove && this.activeMove.totalDamage > 0) {
				if (r) c.steelBeam.recoilAfterHit++; else if (source.hasAbility('magicguard')) c.steelBeam.recoilBlockedByMagicGuard++;
			}
		}
		return r;
	};
	const faint = Pokemon.prototype.faint;
	Pokemon.prototype.faint = function (source, effect) {
		const c = t();
		if (c && effect && effect.effectType === 'Move' && effect.selfdestruct && source === this) {
			if (effect.selfdestruct === 'always') {
				c.selfdestruct.always++;
				if (effect.id === 'mistyexplosion' && this.battle.field.isTerrain('mistyterrain') && this.isGrounded()) c.selfdestruct.mistyBoosted++;
				const foe = this.side.foe.active[0];
				if (foe && (foe.volatiles.protect || foe.volatiles.substitute || !this.battle.dex.getImmunity(effect.type, foe.types))) c.selfdestruct.alwaysMissed++;
				if (foe && this.side.pokemonLeft === 1 && foe.side.pokemonLeft === 1) c.selfdestruct.alwaysTie++;
			} else {
				c.selfdestruct.ifHit++;
				const foe = this.side.foe.active[0];
				if (foe && (foe.boosts.atk <= -6 || foe.ability === 'clearbody' || foe.ability === 'mirrorarmor' || foe.ability === 'contrary')) c.selfdestruct.ifHitBoostsFailed++;
			}
		}
		return faint.call(this, source, effect);
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const c = t();
		const m = typeof move === 'string' ? this.dex.moves.get(move) : move;
		if (c && m && m.id === 'memento') {
			const foe = pokemon.side.foe.active[0];
			if (foe && (foe.volatiles.protect || foe.volatiles.substitute)) c.selfdestruct.ifHitBlocked++;
		}
		if (c && m && m.id === 'bellydrum') {
			c.bellyDrum.used++;
			if (pokemon.hp <= pokemon.maxhp / 2 || pokemon.maxhp === 1) c.bellyDrum.failedHp++;
			else if (pokemon.boosts.atk >= 6) c.bellyDrum.failedPlus6++;
			if (pokemon.ability === 'contrary') c.bellyDrum.contrary++;
			if (pokemon.maxhp === 1) c.bellyDrum.onOneHp++;
		}
		if (c && m && m.id === 'clangoroussoul') {
			c.clangorous.used++;
			if (pokemon.hp <= pokemon.maxhp * 33 / 100 || pokemon.maxhp === 1) c.clangorous.failedHp++;
			else if (['atk', 'def', 'spa', 'spd', 'spe'].every(k => pokemon.boosts[k] >= 6)) c.clangorous.failedAtCap++;
			if (pokemon.ability === 'contrary') c.clangorous.contrary++;
		}
		if (c && m && m.id === 'takeheart') {
			const raised = pokemon.boosts.spa < 6 || pokemon.boosts.spd < 6;
			if (pokemon.status) c.takeHeart.cured++; else if (raised) c.takeHeart.boostOnly++; else c.takeHeart.failed++;
		}
		if (c && m && m.id === 'growth') { if (['sunnyday', 'desolateland'].includes(pokemon.effectiveWeather())) c.growth.sun++; else c.growth.plain++; }
		if (c && m && m.id === 'firstimpression') { if (pokemon.activeMoveActions > 1) c.firstImpression.failed++; else c.firstImpression.used++; }
		if (c && m && m.id === 'upperhand') {
			const foe = pokemon.side.foe.active[0];
			const action = foe && this.battle.queue.willMove(foe);
			const fm = action && action.choice === 'move' ? action.move : null;
			if (fm && fm.priority > 0.1 && fm.category !== 'Status') c.upperHand.worked++; else c.upperHand.failed++;
		}
		if (c && m && m.id === 'sparklingaria') {
			const foe = pokemon.side.foe.active[0];
			if (foe && foe.status === 'brn') { c.aria.intoBurned++; if (foe.ability === 'shielddust') c.aria.intoShieldDust++; }
		}
		if (c && m && m.id === 'burningjealousy') {
			const foe = pokemon.side.foe.active[0];
			if (foe && foe.ability === 'shielddust') c.jealousy.intoDust++;
			if (foe && foe.volatiles.substitute) c.jealousy.onSubstitute++;
		}
		if (c && m && m.id === 'dragondarts') {
			const foe = pokemon.side.foe.active[0];
			if (foe && foe.volatiles.substitute) c.darts.onSubstitute++;
			if (foe && foe.types.includes('Fairy')) c.darts.immune++;
			c.darts.hits++;
		}
		return useMove.call(this, move, pokemon, options);
	};
	const cureStatus = Pokemon.prototype.cureStatus;
	Pokemon.prototype.cureStatus = function (silent) {
		const c = t();
		const had = this.status;
		const r = cureStatus.call(this, silent);
		if (c && r && had === 'brn' && this.battle.activeMove && this.battle.activeMove.id === 'sparklingaria') c.aria.cured++;
		return r;
	};
	const trySetStatus = Pokemon.prototype.trySetStatus;
	Pokemon.prototype.trySetStatus = function (status, source, sourceEffect) {
		const c = t();
		const r = trySetStatus.call(this, status, source, sourceEffect);
		if (c && sourceEffect && sourceEffect.id === 'burningjealousy') { if (r) c.jealousy.burned++; else c.jealousy.notBurned++; }
		return r;
	};
	const getDamage = BattleActions.prototype.getDamage;
	BattleActions.prototype.getDamage = function (source, target, move, suppressMessages) {
		const c = t();
		const r = getDamage.call(this, source, target, move, suppressMessages);
		if (c && typeof move === 'object' && move.willCrit && typeof r === 'number') {
			c.willCrit.hits++;
			const hd = target.getMoveHitData(move);
			if (!hd.crit) c.willCrit.cancelledByShellArmor++;
			else if (target.side.getSideCondition('reflect') || target.side.getSideCondition('lightscreen')) c.willCrit.bypassedScreen++;
		}
		return r;
	};
	const applyRecoilDamage = BattleActions.prototype.applyRecoilDamage;
	BattleActions.prototype.applyRecoilDamage = function (damageDealt, move, pokemon) {
		const c = t();
		if (c && move.mindBlownRecoil && this.battle.activeMove && target_is_sub(this.battle, pokemon)) c.steelBeam.recoilOnSubstitute++;
		return applyRecoilDamage.call(this, damageDealt, move, pokemon);
	};
	const struggleCount = Battle.prototype.makeRequest;
	Battle.prototype.makeRequest = function (type, ...rest) {
		const r = struggleCount.call(this, type, ...rest);
		const c = t();
		if (c && type === 'move') {
			for (const side of this.sides) {
				const p = side.active[0];
				if (!p || p.fainted) continue;
				const hammer = p.moveSlots.find(s => this.dex.moves.get(s.id).flags.cantusetwice && p.lastMove && p.lastMove.id === s.id);
				if (hammer) {
					if (hammer.disabled) c.cantUseTwice.disabled++;
					if (p.moveSlots.every(s => s.disabled || !s.pp)) c.cantUseTwice.struggle++;
					if (p.volatiles.encore) c.cantUseTwice.encoreHeld++;
				}
			}
		}
		return r;
	};
}
function target_is_sub(battle, pokemon) {
	const foe = pokemon.side.foe.active[0];
	return !!(foe && foe.volatiles.substitute);
}

// counters that cannot be hit by construction or are rare by nature
// - crash.onOneHpUser: only a Shedinja user, rare;
// - cantUseTwice.encoreHeld: Encore after the hammer needs the foe to be faster and the hammer to be the last move;
// - selfdestruct.alwaysTie: a last Pokemon on each side with an exploding move in the first slot of both.
const STRUCTURAL_ZERO = ['crash.onOneHpUser', 'cantUseTwice.encoreHeld', 'aria.volatileKept', 'selfdestruct.ifHitBoostsFailed'];

function recordWithPolicy(scenario) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		try { return record(attempt); } catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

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
			activeTally = JSON.parse(before);
		}
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9g.js <outDir> <count> <poolFile> [firstSeed=1]');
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
	// the moves of this phase: the wanted ones, and whatever else the pool has that slice 8g's did not (the extras of the same rules)
	const prevFile = path.resolve(__dirname, '..', '..', 'local', 'traces', 'slice8g-pool.json');
	const prev = JSON.parse(fs.readFileSync(prevFile, 'utf8'));
	newMoves = [...new Set([...WANTED, ...pool.moves.filter(id => !prev.moves.includes(id))])];
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9g-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, dropped = 0, cutCount = 0;
	const droppedBy = {};
	const kindCount = {};
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		kindCount[scenario.kind || lastKind] = (kindCount[scenario.kind || lastKind] || 0) + 1;
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scriptedCount++;
		if (result.cut) cutCount++;
		if (result.dropped) {
			dropped++;
			droppedBy[lastKind] = (droppedBy[lastKind] || 0) + 1;
			if (process.env.SLICE9G_VERBOSE) console.error(`seed ${seed}: script dropped (${lastKind}): ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9g-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9g seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short, ${dropped} scripts dropped), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`scripts dropped by kind: ${JSON.stringify(droppedBy)}`);
	const missing = newMoves.filter(id => !teamMoves.has(id));
	console.error(missing.length ? `MOVES NOT ON ANY TEAM: ${missing.join(', ')}` : 'every slice 9g move is on some team');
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

module.exports = { assign, install, newTally };
