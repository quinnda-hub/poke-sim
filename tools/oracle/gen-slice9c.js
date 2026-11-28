#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9c" (the volatile moves) and records each on Showdown.
//
// Slice 9c lets in eighteen moves whose effect is a volatile condition or a one-off body: Psychic Noise (Heal Block, as a secondary), Curse (both
// paths: a Ghost user pays half its HP and curses the foe, any other user boosts Attack and Defense and drops Speed), Salt Cure, Destiny Bond, the
// binding moves (Infestation, Whirlpool, Fire Spin, Magma Storm: `partiallytrapped`, with its `random(5, 7)` duration, its trap and its residual damage),
// Leech Seed, Magnet Rise, Smack Down, Throat Chop, Focus Energy, Stockpile, Fairy Lock (a pseudo-weather that traps), Heal Bell (the whole team), Skill
// Swap and Worry Seed (`setAbility`).
//
// The teams are slice 6's (gen-slice6.js `assign`, as slice 8a uses them), with one or two of the eighteen moves on about half the sets and the moves they
// meet (recovery and drain moves, sound moves, Ground moves, crit moves, hazards, statuses) on many. About a quarter of the battles are plain random play
// over those teams; the rest are scripted openings (a pair of choices per decision point; the random policy takes over when the script ends, and a script
// that Showdown rejects is cut back to the longest prefix it accepts, and dropped when there is none):
//   healblock   Psychic Noise into a Pokemon with recovery, drain and Leech Seed moves, Leftovers or Black Sludge: the heals fail, the moves are cant, the
//               slots are disabled at the end of the turn, and a second Psychic Noise does not renew it
//   leechseed   Leech Seed into a Grass type (immune) or another, with a switch of the seeder or the seeded, Magic Guard, Rapid Spin or Mortal Spin by the
//               seeded Pokemon (which removes the seed), and a Substitute
//   bind        a binding move into the foe (with a bench to be trapped from, a Ghost type that is not, Rapid Spin, a Substitute), the binder switching out
//               or being a turn-1 lead (the trap ends at the first Residual)
//   curse       Curse by a Ghost user and by another, into a cursed foe (it fails), at low HP, with Magic Guard, a Substitute and Good as Gold
//   salt        Salt Cure into a Water or Steel type (a quarter) and another (an eighth)
//   destiny     Destiny Bond, then the foe attacks (the user faints and takes the attacker with it), or the foe's move fails, the user is paralysed or its
//               own next move removes the volatile; and a second Destiny Bond
//   skillswap   Skill Swap between abilities that start (Intimidate), that guard (Levitate, Magic Guard), that cannot be swapped (Neutralizing Gas) and the
//               rest, and Worry Seed into the same (a change to Insomnia)
//   rise        Magnet Rise (Ground immunity, 5 turns, Smack Down ends it and fails while it is down), Smack Down into a Flying type or a Levitate holder
//               and then a Ground move, Spikes and Stealth Rock against a risen Pokemon
//   focus       Focus Energy then a high-crit move, and Stockpile up to its third layer (and a fourth that fails) with its boosts
//   chop        Throat Chop into a Pokemon with sound moves (disabled, cant) and a Soundproof holder
//   bell        Heal Bell with benched statused Pokemon, some with Soundproof or Good as Gold
//   fairy       Fairy Lock, then switches that the trap forbids, a Ghost type that is not trapped
//
// Usage:
//   node gen-slice9c.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9c-<seed>.json, plus slice9c-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches each mechanic
// took is printed to stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result through).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

const NEW_MOVES = ['psychicnoise', 'curse', 'saltcure', 'destinybond', 'infestation', 'whirlpool', 'firespin', 'magmastorm', 'leechseed', 'magnetrise',
	'smackdown', 'throatchop', 'focusenergy', 'stockpile', 'fairylock', 'healbell', 'skillswap', 'worryseed'];
const BINDERS = ['infestation', 'whirlpool', 'firespin', 'magmastorm'];
const HEALERS = ['recover', 'roost', 'softboiled', 'slackoff', 'synthesis', 'moonlight', 'morningsun', 'shoreup', 'junglehealing', 'lunarblessing', 'strengthsap'];
const DRAINERS = ['gigadrain', 'drainpunch', 'leechlife', 'hornleech', 'paraboliccharge', 'drainingkiss', 'bitterblade', 'matchagotcha', 'absorb', 'megadrain'];
const CRITS = ['stoneedge', 'crabhammer', 'slash', 'nightslash', 'aeroblast', 'drillrun', 'crosschop', 'leafblade', 'shadowclaw', 'razorleaf', 'stormthrow', 'frostbreath'];
const STATUSERS = ['toxic', 'willowisp', 'thunderwave', 'nuzzle', 'glare'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 3266489917);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const present = (ids) => ids.filter(has);
	for (const id of NEW_MOVES) if (!has(id)) throw new Error(`the pool has no move ${id}`);
	let scenario = assign6(scenario0, pool, seed);
	const short = (sc) => sc.teams[0].length !== 6 || sc.teams[1].length !== 6;
	for (let k = 1; short(scenario) && k < 30; k++) {
		const s2 = seed + 1000003 * k;
		scenario = assign6(makeScenario(s2, 'gen9ou', pool), pool, s2);
	}
	delete scenario.choices;
	scenario.tera = true;
	scenario.teraChance = Math.round((0.05 + 0.05 * int(4)) * 100) / 100;
	const mv = (id) => dex.moves.get(id);
	const speciesName = (id) => dex.species.get(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const typesOfId = (id) => dex.species.get(id).types;
	const ghosts = real.filter(id => typesOfId(id).includes('Ghost'));
	const flyers = real.filter(id => typesOfId(id).includes('Flying') || Object.values(dex.species.get(id).abilities).includes('Levitate'));
	const waterSteel = real.filter(id => typesOfId(id).includes('Water') || typesOfId(id).includes('Steel'));
	const grass = real.filter(id => typesOfId(id).includes('Grass'));
	const notGhost = real.filter(id => !typesOfId(id).includes('Ghost'));
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAb = (s, id) => { s.ability = id === '' || id === 'noability' ? 'No Ability' : dex.abilities.get(id).name; };
	const abilityIn = (id) => id === '' || pool.abilities.includes(id);

	// the sprinkle: the eighteen moves on about half the sets, the moves that meet them on many
	const meets = [...present(HEALERS), ...present(DRAINERS), ...present(CRITS), ...present(STATUSERS), ...present(['hypervoice', 'boomburst', 'earthquake', 'spikes', 'stealthrock',
		'rapidspin', 'mortalspin', 'substitute', 'uturn', 'toxic', 'taunt', 'protect'])];
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 50) put(s, pick(NEW_MOVES));
		if (int(100) < 15) put(s, pick(NEW_MOVES));
		if (int(100) < 30) put(s, pick(meets));
		if (int(100) < 12) setItem(s, pick(['leftovers', 'blacksludge', 'choicescarf', 'rockyhelmet', 'ejectbutton'].filter(id => pool.items.includes(id))));
		if (int(100) < 15) setAb(s, pick(['levitate', 'magicguard', 'soundproof', 'goodasgold', 'magicbounce', 'intimidate', 'neutralizinggas', 'moldbreaker'].filter(abilityIn)));
	}
	const kinds = [
		['random', 26], ['healblock', 9], ['leechseed', 8], ['bind', 9], ['curse', 7], ['salt', 3], ['destiny', 8], ['skillswap', 8], ['rise', 6], ['focus', 4],
		['chop', 4], ['bell', 5], ['fairy', 3],
	];
	const roll = int(100);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1], B2 = scenario.teams[bIdx][1];
	const duoC = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const full = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
	const attacks = pool.moves.filter(id => {
		const m = mv(id);
		return m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 70 && (m.accuracy === true || m.accuracy === 100) && m.priority === 0 &&
			!m.multihit && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain && m.flags.protect;
	});
	const types = (s) => dex.species.get(s.species).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const steady = (s, level) => {
		s.level = level || 100; s.nature = 'Hardy'; s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.item === 'Assault Vest' || s.item === 'Heavy-Duty Boots') s.item = '';
		if (s.species === 'Shedinja') s.species = speciesName(pick(real));
	};
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const species = (s, id) => { s.species = speciesName(id); };
	const nonStatus = (ids, s) => pickFor(ids.length ? ids : attacks, s);

	if (kind === 'healblock') {
		// A Psychic Noise into a B with recovery and drain moves (and Leftovers or Black Sludge); B heals (cant), attacks, seeds
		steady(A); steady(B);
		const heal = pick(present(HEALERS)), drain = pick(present(DRAINERS)), heal2 = pick(present(HEALERS));
		A.moves = ['psychicnoise', pickFor(attacks, B), pick(present(DRAINERS.concat(HEALERS))), 'leechseed'].filter((x, i, xs) => xs.indexOf(x) === i);
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		B.moves = [...new Set([heal, drain, heal2, pickFor(attacks, A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		setItem(B, pick(['leftovers', 'blacksludge', '']));
		B.level = 100; A.level = 100;
		scenario.choices = [full, ...cycle(8, (i) => duoC(i === 3 ? 'move 4' : i === 5 ? 'move 3' : i % 3 === 2 ? 'move 2' : 'move 1', `move ${(i % 4) + 1}`))];
	} else if (kind === 'leechseed') {
		steady(A); steady(B);
		const variant = int(5);
		A.moves = ['leechseed', pickFor(attacks, B), 'substitute', pick(IDLE)].filter((x, i, xs) => xs.indexOf(x) === i);
		if (variant === 0 && grass.length) species(B, pick(grass));
		setAb(A, int(4) === 0 ? 'magicguard' : ''); setAb(B, int(3) === 0 ? 'magicguard' : '');
		if (variant === 1) {
			// the seeder switches out: the seed heals its replacement
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('switch 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('switch 3', 'move 1'), duoC('move 2', 'move 1')];
			moves(B, pickFor(attacks, A), pickFor(attacks, A));
		} else if (variant === 2) {
			// the seeded Pokemon switches out (the seed goes) and back in
			moves(B, pickFor(attacks, A), pick(IDLE));
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('move 2', 'switch 2'), duoC('move 1', 'move 1'), duoC('move 2', 'switch 2'), duoC('move 1', 'move 1')];
		} else if (variant === 3) {
			// the seeded Pokemon spins the seed away (Rapid Spin, Mortal Spin) and the seeder re-seeds
			moves(B, int(2) ? 'rapidspin' : 'mortalspin', pickFor(attacks, A));
			if (!B.moves.some(m => m === 'rapidspin' || m === 'mortalspin') || !canHit(B.moves[0], A)) B.moves[0] = 'rapidspin';
			species(A, pick(notGhost.filter(id => !typesOfId(id).includes('Ghost'))));
			scenario.choices = [full, duoC('move 1', 'move 2'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 1', 'move 2'), duoC('move 2', 'move 1')];
		} else {
			moves(B, pickFor(attacks, A), pick(IDLE), 'substitute');
			scenario.choices = [full, ...cycle(7, (i) => duoC(i % 3 === 0 ? 'move 1' : `move ${(i % 2) + 2}`, `move ${(i % 3) + 1}`))];
		}
	} else if (kind === 'bind') {
		steady(A); steady(B);
		const binder = pick(BINDERS);
		A.moves = [...new Set([binder, pickFor(attacks, B), pick(BINDERS), pick(IDLE)])];
		const variant = int(5);
		if (variant === 0 && ghosts.length) species(B, pick(ghosts));
		moves(B, pickFor(attacks, A), pick(IDLE), pick(['substitute', 'rapidspin', 'protect']));
		if (!B.moves.includes('rapidspin') && variant === 3) B.moves[0] = 'rapidspin';
		if (variant === 1) {
			// the binder switches out while the foe is bound (the trap ends at the next Residual), and comes back
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('switch 2', 'move 1'), duoC('move 1', 'move 1'), duoC('switch 2', 'move 1'), duoC('move 1', 'move 2')];
		} else if (variant === 2) {
			// the binder uses it on turn 2 (not a turn-1 lead), a second binding move while bound, and the foe attacks
			scenario.choices = [full, duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 1', 'move 1'), duoC('move 3', 'move 1'), duoC('move 2', 'move 1'), duoC('move 1', 'move 2')];
		} else {
			scenario.choices = [full, ...cycle(8, (i) => duoC(i % 3 === 1 ? 'move 2' : 'move 1', `move ${(i % 3) + 1}`))];
		}
	} else if (kind === 'curse') {
		steady(A); steady(B);
		const ghostUser = int(2) === 0 && ghosts.length > 0;
		species(A, ghostUser ? pick(ghosts) : pick(notGhost));
		A.moves = ['curse', pickFor(attacks, B), pick(IDLE), 'substitute'].filter((x, i, xs) => xs.indexOf(x) === i);
		setAb(B, pick(['', '', 'magicguard', 'goodasgold'].filter(abilityIn)));
		if (int(3) === 0) A.level = 30; // low HP in the second turn: a hit from B
		moves(B, pickFor(attacks, A), pickFor(attacks, A), pick(['substitute', 'recover']));
		scenario.choices = [full, ...cycle(7, (i) => duoC(i === 4 ? 'move 4' : i % 4 === 3 ? 'move 2' : 'move 1', `move ${(i % 3) + 1}`))];
	} else if (kind === 'salt') {
		steady(A); steady(B);
		if (int(2) === 0 && waterSteel.length) species(B, pick(waterSteel));
		moves(A, 'saltcure', pickFor(attacks, B)); moves(B, pickFor(attacks, A), pick(IDLE));
		setAb(B, pick(['', 'magicguard', ''].filter(abilityIn)));
		scenario.choices = [full, ...cycle(6, (i) => duoC(i % 4 === 3 ? 'move 2' : 'move 1', 'move 1'))];
	} else if (kind === 'destiny') {
		steady(A, 45); steady(B);
		A.moves = ['destinybond', pickFor(attacks, B), pick(IDLE), 'protect'].filter((x, i, xs) => xs.indexOf(x) === i);
		const variant = int(5);
		const strong = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.basePower >= 80 && m.accuracy === 100 && !m.multihit && m.priority === 0 && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.flags.charge && !m.flags.recharge && !m.self; });
		B.moves = [...new Set([pickFor(strong, A), pickFor(strong, A), pick(STATUSERS.filter(has).length ? STATUSERS.filter(has) : IDLE), pickFor(attacks, A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		B.level = 100;
		if (variant === 0) {
			// B attacks first-and-hard: A faints and takes B down (when B is slower, A's Destiny Bond is up first); then the replacements
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 1', 'move 1'), duoC('move 1', 'move 2'), duoC('move 1', 'move 1')];
		} else if (variant === 1) {
			// A uses it twice (the second removes the volatile and fails), and B's status move on the way
			scenario.choices = [full, duoC('move 1', 'move 3'), duoC('move 1', 'move 1'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1')];
		} else if (variant === 2) {
			// A's next move removes the volatile before B can use it
			scenario.choices = [full, duoC('move 1', 'move 3'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1'), duoC('move 2', 'move 2')];
		} else if (variant === 3) {
			// B paralysed or the move aborted: the user's own BeforeMove stops (MoveAborted), then Destiny Bond again
			moves(B, 'thunderwave', pickFor(attacks, A), pickFor(attacks, A));
			scenario.choices = [full, duoC('move 2', 'move 1'), duoC('move 1', 'move 2'), duoC('move 2', 'move 2'), duoC('move 1', 'move 2'), duoC('move 2', 'move 2'), duoC('move 1', 'move 2')];
		} else {
			// both sides use it: a lead that faints queues the other's faint too
			A.level = 100; moves(B, 'destinybond', pickFor(attacks, A), pickFor(attacks, A));
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 1', 'move 3')];
		}
	} else if (kind === 'skillswap') {
		steady(A); steady(B);
		const swapAbs = ['intimidate', 'levitate', 'magicguard', 'neutralizinggas', 'pressure', 'prankster', 'moldbreaker', 'speedboost', 'regenerator', 'naturalcure', 'contrary', 'defiant',
			'moxie', 'sturdy', 'flashfire', 'sapsipper', 'waterabsorb', 'soundproof', 'goodasgold', 'magicbounce', 'protean', 'libero', 'unaware', 'multiscale', 'dauntlessshield', 'guarddog'].filter(abilityIn);
		const worry = int(3) === 0;
		setAb(A, pick(swapAbs)); setAb(B, pick(swapAbs));
		// (a target with an ability that cannot be suppressed: Worry Seed fails at its onTryHit)
		if (worry && int(3) === 0) setAb(B, pick(['protosynthesis', 'quarkdrive'].filter(abilityIn)));
		A.moves = [...new Set([worry ? 'worryseed' : 'skillswap', pickFor(attacks, B), pick(worry ? ['skillswap', 'worryseed'] : ['worryseed', 'skillswap']), pick(IDLE)])];
		moves(B, pickFor(attacks, A), pickFor(attacks, A), pick(['skillswap', 'worryseed', 'toxic']));
		const variant = int(4);
		if (variant === 0) {
			// A swaps and then switches (the swapped abilities are put back at a switch-out), B attacks
			A2.ability = A.ability;
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('switch 2', 'move 1'), duoC('move 1', 'move 1'), duoC('switch 2', 'move 1')];
		} else if (variant === 1) {
			// Intimidate on either side of the swap: its Start runs for the new holder (a foe's Attack drops, or a Contrary, Defiant, Clear Body... answers)
			setAb(int(2) ? A : B, 'intimidate'); setAb(int(2) ? A : B, pick(['', 'contrary', 'defiant', 'clearbody', 'guarddog', 'mirrorarmor'].filter(abilityIn)));
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 1', 'move 2'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1')];
		} else {
			scenario.choices = [full, ...cycle(6, (i) => duoC(i % 3 === 2 ? 'move 3' : 'move 1', `move ${(i % 3) + 1}`))];
		}
	} else if (kind === 'rise') {
		steady(A); steady(B);
		const ground = pool.moves.filter(id => { const m = mv(id); return m.type === 'Ground' && m.category !== 'Status' && m.basePower >= 60 && m.accuracy === 100 && !m.multihit && !m.selfSwitch && !m.flags.charge && !m.self; });
		const variant = int(4);
		if (variant === 0) {
			// A rises, B uses Ground moves into it (immune), then Smack Down ends the rise and the Ground move lands
			moves(A, 'magnetrise', pickFor(attacks, B), 'substitute'); B.moves = [...new Set(['smackdown', pick(ground), pick(ground), pickFor(attacks, A)])];
			while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
			scenario.choices = [full, duoC('move 1', 'move 2'), duoC('move 2', 'move 2'), duoC('move 2', 'move 1'), duoC('move 1', 'move 2'), duoC('move 2', 'move 3')];
		} else if (variant === 1) {
			// A smacks a Flying type or Levitate holder (it applies), then the Ground move lands; Magnet Rise fails against the volatile
			if (flyers.length) species(B, pick(flyers));
			A.moves = [...new Set(['smackdown', pickFor(ground, B), 'magnetrise', pick(IDLE)])];
			moves(B, pickFor(attacks, A), pick(['magnetrise', 'roost']), pick(IDLE));
			scenario.choices = [full, duoC('move 1', 'move 1'), duoC('move 2', 'move 2'), duoC('move 1', 'move 2'), duoC('move 2', 'move 1'), duoC('move 1', 'move 1')];
		} else if (variant === 2) {
			// hazards against a risen Pokemon: Spikes, Stealth Rock and Toxic Spikes on its side as it switches in
			A.moves = [...new Set(['magnetrise', 'spikes', 'toxicspikes', pickFor(attacks, B)].filter(has))];
			B.moves = [...new Set(['spikes', 'stealthrock', 'toxicspikes', pickFor(attacks, A)].filter(has))];
			while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
			while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
			scenario.choices = [full, duoC('move 2', 'move 1'), duoC('move 1', 'move 2'), duoC('switch 2', 'move 3'), duoC('move 1', 'move 4'), duoC('switch 3', 'move 4')];
		} else {
			// Smack Down on a Pokemon that is neither Flying nor Levitating (fails), and Magic Bounce or Substitute in the way
			species(B, pick(notGhost));
			A.moves = [...new Set(['smackdown', 'magnetrise', pickFor(attacks, B), pick(IDLE)])];
			moves(B, pickFor(attacks, A), pick(['substitute', 'magnetrise']), pick(IDLE));
			scenario.choices = [full, ...cycle(6, (i) => duoC(`move ${(i % 3) + 1}`, `move ${(i % 2) + 1}`))];
		}
	} else if (kind === 'focus') {
		steady(A); steady(B);
		const crit = pick(present(CRITS));
		A.moves = [...new Set(['focusenergy', crit, 'stockpile', pickFor(attacks, B)])];
		moves(B, pickFor(attacks, A), pick(IDLE));
		setAb(B, pick(['', 'shellarmor', 'battlearmor', ''].filter(abilityIn)));
		scenario.choices = [full, duoC('move 1', 'move 1'), ...cycle(6, () => duoC('move 2', 'move 1')), duoC('move 3', 'move 1'), duoC('move 3', 'move 1'), duoC('move 3', 'move 1'), duoC('move 3', 'move 1'), duoC('move 2', 'move 1')];
	} else if (kind === 'chop') {
		steady(A); steady(B);
		const sound = pool.moves.filter(id => mv(id).flags.sound && mv(id).category !== 'Status' && canHit(id, A));
		const soundHeal = present(['healbell', 'psychicnoise']);
		moves(A, 'throatchop', pickFor(attacks, B), pick(IDLE));
		B.moves = [...new Set([pick(sound.length ? sound : attacks), pick(soundHeal), pickFor(attacks, A), pick(IDLE)])];
		setAb(B, pick(['', 'soundproof', ''].filter(abilityIn)));
		scenario.choices = [full, ...cycle(7, (i) => duoC(i % 3 === 2 ? 'move 2' : 'move 1', `move ${(i % 3) + 1}`))];
	} else if (kind === 'bell') {
		steady(A); steady(B);
		A.moves = [...new Set(['healbell', pickFor(attacks, B), pick(IDLE), pick(IDLE)])];
		const sts = present(STATUSERS);
		B.moves = [...new Set([pick(sts), pick(sts), pick(sts), pickFor(attacks, A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		for (const s of scenario.teams[aIdx].slice(1)) if (int(100) < 60) setAb(s, pick(['soundproof', 'goodasgold', 'soundproof'].filter(abilityIn)));
		setAb(A, pick(['', 'moldbreaker', 'neutralizinggas', ''].filter(abilityIn)));
		// B statuses the lead and each bench member as they come in (the statusers' moves are slots 1 to 3); A heals the team at various points
		const early = int(3) === 0;
		scenario.choices = early
			? [full, duoC('move 1', 'move 4'), duoC('move 1', 'move 1')]
			: [full, duoC('move 2', 'move 1'), duoC('switch 2', 'move 2'), duoC('switch 3', 'move 3'), duoC('switch 4', 'move 1'), duoC('move 1', 'move 4'), duoC('move 2', 'move 2'), duoC('move 1', 'move 1')];
	} else if (kind === 'fairy') {
		steady(A); steady(B);
		if (int(3) === 0 && ghosts.length) species(B, pick(ghosts));
		A.moves = [...new Set(['fairylock', pickFor(attacks, B), pick(IDLE), 'partingshot'].filter(has))];
		moves(B, pickFor(attacks, A), pick(IDLE), pick(['uturn', 'protect']));
		scenario.choices = [full, ...cycle(6, (i) => duoC(i === 0 ? 'move 1' : 'move 2', i % 2 ? 'move 2' : 'move 1'))];
	}
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		// pokemon.addVolatile of each volatile of the slice: added / refused / restarted
		added: Object.fromEntries(['healblock', 'leechseed', 'saltcure', 'curse', 'destinybond', 'throatchop', 'smackdown', 'magnetrise', 'focusenergy', 'stockpile', 'partiallytrapped'].map(k => [k, 0])),
		refused: Object.fromEntries(['healblock', 'leechseed', 'saltcure', 'curse', 'destinybond', 'throatchop', 'smackdown', 'magnetrise', 'focusenergy', 'stockpile', 'partiallytrapped'].map(k => [k, 0])),
		binders: { infestation: 0, whirlpool: 0, firespin: 0, magmastorm: 0 },
		healBlock: { healBlocked: 0, drainBlocked: 0, leechSeedHealBlocked: 0, beforeMoveCant: 0, psychicNoiseRestart: 0, slotsDisabled: 0 },
		leechSeed: { damaged: 0, healed: 0, intoGrassImmune: 0, removedBySpin: 0 },
		saltCure: { intoWaterSteel: 0, intoOther: 0 },
		curse: { ghostPath: 0, otherPath: 0, failedAlreadyCursed: 0, residual: 0 },
		destinyBond: { tookAttacker: 0, removedBeforeMove: 0, removedByAbort: 0, removedByPrepareHit: 0, bothFainted: 0 },
		trap: { trappedByBinding: 0, trappedByFairyLock: 0, ghostNotTrapped: 0, bindingDamage: 0, bindingEndedSourceGone: 0, bindingRemovedBySpin: 0, fairyLockSet: 0 },
		swap: { skillSwapDone: 0, skillSwapFailed: 0, worrySeedDone: 0, worrySeedFailed: 0, swapIntoIntimidate: 0 },
		ground: { magnetRiseImmunity: 0, smackDownApplied: 0, smackDownEndedRise: 0, smackDownFailed: 0, groundMoveLandedOnSmacked: 0 },
		focus: { critRatioRaised: 0, stockpileLayer1: 0, stockpileLayer2: 0, stockpileLayer3: 0, stockpileRefused: 0 },
		throatChop: { soundCant: 0, soundSlotDisabled: 0 },
		healBell: { cured: 0, failed: 0, soundproofSkipped: 0, goodAsGoldSkipped: 0, benchedCured: 0 },
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linked) {
		const r = addVolatile.call(this, status, source, sourceEffect, linked);
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		if (c && id in c.added) {
			if (r) c.added[id]++; else c.refused[id]++;
			const eff = sourceEffect || this.battle.effect;
			if (id === 'partiallytrapped' && r && eff && eff.id in c.binders) c.binders[eff.id]++;
			if (id === 'curse' && r) c.curse.ghostPath++;
			if (id === 'curse' && !r && this.volatiles.curse) c.curse.failedAlreadyCursed++;
			if (id === 'smackdown' && r) c.ground.smackDownApplied++;
			if (id === 'smackdown' && !r) c.ground.smackDownFailed++;
			if (id === 'stockpile' && r && this.volatiles.stockpile) { const l = this.volatiles.stockpile.layers; if (l >= 1 && l <= 3) c.focus['stockpileLayer' + l]++; }
			if (id === 'healblock' && !r) c.healBlock.psychicNoiseRestart++;
			if (id === 'saltcure' && r) { const ty = this.getTypes(); if (ty.includes('Water') || ty.includes('Steel')) c.saltCure.intoWaterSteel++; else c.saltCure.intoOther++; }
		}
		return r;
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		const r = removeVolatile.call(this, status);
		if (c && r) {
			const eff = this.battle.effect, ev = this.battle.event && this.battle.event.id;
			if (id === 'destinybond') {
				if (ev === 'BeforeMove') c.destinyBond.removedBeforeMove++;
				else if (ev === 'MoveAborted') c.destinyBond.removedByAbort++;
				else c.destinyBond.removedByPrepareHit++;
			}
			if ((id === 'leechseed' || id === 'partiallytrapped') && eff && (eff.id === 'rapidspin' || eff.id === 'mortalspin')) {
				if (id === 'leechseed') c.leechSeed.removedBySpin++; else c.trap.bindingRemovedBySpin++;
			}
		}
		return r;
	};
	const faint = Pokemon.prototype.faint;
	Pokemon.prototype.faint = function (source, effect) {
		const c = t();
		if (c && !this.fainted && !this.faintQueued && this.battle.event && this.battle.event.id === 'Faint' && this.battle.effect && this.battle.effect.id === 'destinybond') {
			c.destinyBond.tookAttacker++;
			if (this.side.foe.active[0] && this.side.foe.active[0].faintQueued) c.destinyBond.bothFainted++;
		}
		return faint.call(this, source, effect);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c && target && target.volatiles) {
			if (eventid === 'TryHeal' && target.volatiles.healblock) {
				const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
				if (!r) {
					const id = sourceEffect && sourceEffect.id;
					if (id === 'drain') c.healBlock.drainBlocked++;
					else if (id === 'leechseed') c.healBlock.leechSeedHealBlocked++;
					else c.healBlock.healBlocked++;
				}
				return r;
			}
			if (eventid === 'BeforeMove') {
				const hb = target.volatiles.healblock, tc = target.volatiles.throatchop;
				const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
				if (!r && sourceEffect) {
					if (hb && sourceEffect.flags && sourceEffect.flags.heal) c.healBlock.beforeMoveCant++;
					if (tc && sourceEffect.flags && sourceEffect.flags.sound) c.throatChop.soundCant++;
				}
				return r;
			}
			if (eventid === 'DisableMove') {
				const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
				if (target.volatiles.healblock) c.healBlock.slotsDisabled += target.moveSlots.filter(s => s.disabled && dex.moves.get(s.id).flags.heal).length;
				if (target.volatiles.throatchop) c.throatChop.soundSlotDisabled += target.moveSlots.filter(s => s.disabled && dex.moves.get(s.id).flags.sound).length;
				return r;
			}
			if (eventid === 'ModifyCritRatio' && target.volatiles.focusenergy) {
				const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
				if (r !== relayVar) c.focus.critRatioRaised++;
				return r;
			}
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect) {
		const c = t();
		const eff = effect || this.effect;
		const r = damage.call(this, dmg, target, source, effect);
		if (c && eff && r) {
			if (eff.id === 'leechseed') c.leechSeed.damaged++;
			if (eff.id === 'curse') c.curse.residual++;
			if (eff.id === 'partiallytrapped') c.trap.bindingDamage++;
		}
		return r;
	};
	const heal = Battle.prototype.heal;
	Battle.prototype.heal = function (dmg, target, source, effect) {
		const c = t();
		const eff = effect || this.effect;
		const r = heal.call(this, dmg, target, source, effect);
		if (c && eff && eff.id === 'leechseed' && r) c.leechSeed.healed++;
		return r;
	};
	const tryTrap = Pokemon.prototype.tryTrap;
	Pokemon.prototype.tryTrap = function (isHidden) {
		const r = tryTrap.call(this, isHidden);
		const c = t(), eff = this.battle.effect;
		if (c && eff) {
			if (!r && (eff.id === 'partiallytrapped' || eff.id === 'fairylock')) c.trap.ghostNotTrapped++;
			else if (r && eff.id === 'partiallytrapped') c.trap.trappedByBinding++;
			else if (r && eff.id === 'fairylock') c.trap.trappedByFairyLock++;
		}
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...parts) {
		const c = t();
		if (c && parts[0] === '-end' && parts.includes('[silent]') && parts.includes('[partiallytrapped]')) c.trap.bindingEndedSourceGone++;
		if (c && parts[0] === '-immune' && this.effect && this.effect.id === 'healbell') {
			const s = parts.join(' ');
			if (/Soundproof/.test(s)) c.healBell.soundproofSkipped++;
			if (/Good as Gold/.test(s)) c.healBell.goodAsGoldSkipped++;
		}
		if (c && parts[0] === '-curestatus' && this.effect && this.effect.id === 'healbell') {
			c.healBell.cured++;
			if (parts[1] && parts[1].isActive === false) c.healBell.benchedCured++;
		}
		if (c && parts[0] === '-activate' && this.effect && this.effect.id === 'fairylock') c.trap.fairyLockSet++;
		return add.call(this, ...parts);
	};
	const skillSwap = Battle.prototype.skillSwap;
	Battle.prototype.skillSwap = function (source, target) {
		const c = t();
		const sa = source.ability, ta = target.ability;
		const r = skillSwap.call(this, source, target);
		if (c) {
			if (r === undefined) {
				c.swap.skillSwapDone++;
				if (sa === 'intimidate' || ta === 'intimidate') c.swap.swapIntoIntimidate++;
			} else c.swap.skillSwapFailed++;
		}
		return r;
	};
	const setAbility = Pokemon.prototype.setAbility;
	Pokemon.prototype.setAbility = function (ability, source, sourceEffect, isFromFormeChange, isTransform) {
		const r = setAbility.call(this, ability, source, sourceEffect, isFromFormeChange, isTransform);
		const c = t(), eff = sourceEffect || this.battle.effect;
		if (c && eff && eff.id === 'worryseed') { if (r) c.swap.worrySeedDone++; else c.swap.worrySeedFailed++; }
		return r;
	};
	const runImmunity = Pokemon.prototype.runImmunity;
	Pokemon.prototype.runImmunity = function (source, message) {
		const r = runImmunity.call(this, source, message);
		const c = t();
		const type = typeof source === 'string' ? source : source && source.type;
		if (c && type === 'Ground') {
			if (!r && this.volatiles.magnetrise) c.ground.magnetRiseImmunity++;
			if (r && this.volatiles.smackdown) c.ground.groundMoveLandedOnSmacked++;
		}
		return r;
	};
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (b, target, source, effect, ...rest) {
		const c = t();
		const r = boost.call(this, b, target, source, effect, ...rest);
		const eff = effect || this.effect;
		if (c && eff && eff.id === 'curse') c.curse.otherPath++;
		return r;
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'TryImmunity' && effect && effect.id === 'leechseed' && target && target.hasType && target.hasType('Grass')) c.leechSeed.intoGrassImmune++;
		if (c && eventid === 'Start' && effect && effect.id === 'smackdown' && target && target.volatiles && target.volatiles.magnetrise) c.ground.smackDownEndedRise++;
		const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
		if (c && eventid === 'TryHit' && effect && effect.id === 'worryseed' && !r) c.swap.worrySeedFailed++;
		return r;
	};
}

// counters that cannot be hit by construction or are rare by nature
// - healBlock.healBlocked, drainBlocked: only Wish, Rest and a called move reach TryHeal with a Heal Block on the healer: BeforeMove stops the others first
// - refused.*, focus.stockpileRefused: Stockpile's third layer is refused by its onTry before addVolatile; Curse, Destiny Bond and the like do not fail in addVolatile
// - swap.worrySeedFailed: Worry Seed's onTryHit fails for an ability with `cantsuppress`, and none that the engine accepts has it (Disguise, 9a, is the one on the whitelist)
// - healBell.failed: Heal Bell with nobody to cure is a rare script
// - healBell.soundproofSkipped, goodAsGoldSkipped: `ally !== source && ally.hasAbility(...)`: the only active ally in singles is the user, which is exempt, and a
//   benched Pokemon has no ability in play (`ignoringAbility`), so the branches cannot be reached; the benched Soundproof and Good as Gold members are cured
// - trap.ghostNotTrapped: a Ghost foe of a binding or Fairy Lock user (a share of the scripts)
// - destinyBond.bothFainted: the foe's last Pokemon too; counted and reported, not required
// - swap.worrySeedFailed, swap.skillSwapFailed: failures need a Neutralizing Gas, a Paradox or another unswappable ability on one side
const STRUCTURAL_ZERO = ['healBlock.healBlocked', 'healBlock.drainBlocked', 'destinyBond.bothFainted', 'trap.fairyLockSet', 'curse.failedAlreadyCursed', 'refused.curse',
	'refused.destinybond', 'refused.stockpile', 'focus.stockpileRefused', 'healBell.failed', 'healBell.soundproofSkipped', 'healBell.goodAsGoldSkipped', 'swap.worrySeedFailed'];

function recordWithPolicy(scenario) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		try { return record(attempt); } catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

// A script that Showdown rejects is cut back to the longest prefix that it accepts; the random policy plays on from there.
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
		console.error('usage: node gen-slice9c.js <outDir> <count> <poolFile> [firstSeed=1]');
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
		fs.writeFileSync(path.join(outDir, `slice9c-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, dropped = 0, cutCount = 0;
	const droppedBy = {}, kindCount = {};
	const moveSeen = new Set();
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		kindCount[scenario.kind] = (kindCount[scenario.kind] || 0) + 1;
		for (const side of scenario.teams) for (const s of side) for (const m of s.moves) moveSeen.add(dex.moves.get(m).id);
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scriptedCount++;
		if (result.cut) cutCount++;
		if (result.dropped) {
			dropped++;
			droppedBy[scenario.kind] = (droppedBy[scenario.kind] || 0) + 1;
			if (process.env.SLICE9C_VERBOSE) console.error(`seed ${seed}: script dropped (${scenario.kind}): ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9c-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9c seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short, ${dropped} scripts dropped), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kindCount)}`);
	console.error(`scripts dropped by kind: ${JSON.stringify(droppedBy)}`);
	const missing = NEW_MOVES.filter(id => !moveSeen.has(id));
	console.error(missing.length ? `MOVES NOT IN ANY TEAM: ${missing.join(', ')}` : 'every slice 9c move is in some team');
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
