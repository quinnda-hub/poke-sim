#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9f" (power and damage callbacks) and records each on Showdown.
//
// Slice 9f lets in twelve moves whose damage depends on state the engine keeps: Counter and Mirror Coat (`beforeTurnCallback`, the `counter` and
// `mirrorcoat` volatiles, `damageCallback`), Endeavor (`damageCallback`, `onTryImmunity`), Triple Axel and Population Bomb (`multiaccuracy`: each hit
// after the first rolls its own accuracy, with Showdown's float table; Triple Axel's power rises with the hit), Payback (`newlySwitched`, the
// queue), Temper Flare and Stomping Tantrum (`moveLastTurnResult === false`), Avalanche (`attackedBy`), Eruption (the user's HP), Electro Ball
// (the Speed ratio) and Beat Up (`move.allies`, one hit per healthy ally).
//
// The teams are slice 5's (gen-slice5.js `assign`), with the twelve moves on about half the sets and the moves that meet them (Protect, Substitute,
// stat moves, accuracy and evasion moves, status moves for the bench) on many. About 30% of the battles are plain random play over those teams; the
// rest are scripted openings (a pair of choices per decision point; the random policy takes over when the script ends, and a script that Showdown
// rejects is cut back to the longest prefix it accepts):
//   counter      Counter or Mirror Coat (the user the slower one) against physical, special, multi-hit and status moves, a Substitute, a Protect, a
//                switch, a Ghost type (Counter), the user fainting to the hit, and a second use the next turn
//   endeavor     Endeavor from a low-HP user against a healthier foe, against a foe with the same or less HP (it fails), and against a Ghost type
//   multiacc     Triple Axel or Population Bomb against evasion boosts (Double Team, Minimize), with accuracy drops on the user (Sand Attack,
//                Mud-Slap, Flash), a Substitute, a Focus Sash and a foe that faints on a middle hit
//   payback      Payback against a foe that moves first, one that moves after the user, and one that switched in this turn
//   failed       Temper Flare or Stomping Tantrum the turn after a move failed (a Protect used twice, a move into a Protect, a miss, a failed
//                status move) and the turn after one that worked
//   avalanche    Avalanche (priority -4) against a foe that hit the user this turn, one that did not (a status move, a Protect, a switch)
//   eruption     Eruption at full, half and low HP; Electro Ball against equal, faster and much slower foes (and under paralysis and a Choice Scarf)
//   beatup       Beat Up with a full bench, with fainted and statused allies (the team is hit by weakening foes first), and alone
//
// Usage:
//   node gen-slice9f.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9f-<seed>.json, plus slice9f-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches each move
// took is printed to stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result
// through and call nothing the battle would not call).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

// the twelve moves of slice 9f
const NEW_MOVES = ['counter', 'mirrorcoat', 'endeavor', 'tripleaxel', 'populationbomb', 'payback', 'temperflare', 'stompingtantrum', 'avalanche', 'eruption',
	'electroball', 'beatup'];
const MULTI = ['tripleaxel', 'populationbomb'];
const FAILED = ['temperflare', 'stompingtantrum'];
const EVASION = ['doubleteam', 'minimize'];
const ACC_DROP = ['sandattack', 'mudslap', 'flash', 'smokescreen', 'kinesis', 'mudshot'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost', 'protect'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let teamMoves = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 3266489917);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	for (const id of NEW_MOVES) if (!has(id)) throw new Error(`the pool has no ${id}`);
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
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAb = (s, id) => { s.ability = id === '' || id === 'noability' ? 'No Ability' : dex.abilities.get(id).name; };

	// the sprinkle: the twelve moves on half the sets (a few on both), and what meets them on many
	const kit = ['protect', 'substitute', 'swordsdance', 'calmmind', 'doubleteam', 'sandattack', 'willowisp', 'thunderwave', 'toxic', 'uturn', 'roar', 'dragontail',
		'closecombat', 'earthquake', 'surf', 'icebeam', 'thunderbolt', 'bulletseed', 'iciclespear', 'rockblast', 'suckerpunch', 'quickattack', 'extremespeed',
		'machpunch', 'iceshard', 'fakeout', 'recover', 'protect'].filter(has);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 55) put(s, pick(NEW_MOVES));
		if (int(100) < 15) put(s, pick(NEW_MOVES));
		if (int(100) < 35) put(s, pick(kit));
		if (int(100) < 8) setItem(s, pick(['focussash', 'choicescarf', 'choiceband', 'leftovers', 'lifeorb', 'rockyhelmet', 'sitrusberry'].filter(id => pool.items.includes(id))));
	}
	const kinds = [
		['random', 30], ['counter', 16], ['endeavor', 7], ['multiacc', 10], ['payback', 7], ['failed', 8], ['avalanche', 6], ['eruption', 8], ['beatup', 8],
	];
	const roll = int(100);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') { for (const side of [0, 1]) for (const s of scenario.teams[side]) for (const m of s.moves) teamMoves.add(m); return scenario; }

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1], B2 = scenario.teams[bIdx][1];
	const duo = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const full = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
	const attackOk = (m) => m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 90 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.multihit && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil &&
		!m.drain && m.flags.protect && !NEW_MOVES.includes(m.id);
	const attacks = pool.moves.filter(id => attackOk(mv(id)));
	const physical = attacks.filter(id => mv(id).category === 'Physical');
	const special = attacks.filter(id => mv(id).category === 'Special');
	const multiHit = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.multihit && !NEW_MOVES.includes(id) && m.accuracy !== true; });
	const types = (s) => dex.species.get(s.species).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const present = (ids) => ids.filter(has);
	const steady = (s, level, spe) => {
		s.level = level; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (['Assault Vest', 'Heavy-Duty Boots', 'Focus Sash', 'Choice Scarf', 'Choice Band', 'Choice Specs', 'Air Balloon'].includes(s.item)) s.item = '';
		if (s.species === 'Shedinja') s.species = speciesName(pick(real));
	};
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids.filter(Boolean), ...IDLE.filter(has)])].slice(0, 4); };
	// A faster or slower than B by a margin, at the given levels
	const speeds = (aFaster, la, lb) => {
		steady(A, la, aFaster ? 252 : 0); steady(B, lb, 0);
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, la, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, lb, 0) + 10 : speStat(b, lb, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const tm = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const setPlain = () => { for (const s of [A, B, A2, B2]) { setItem(s, ''); } };
	const aFaster = int(2) === 0;

	if (kind === 'counter') {
		// A (the slower: Counter and Mirror Coat move at -5) against B's physical and special hits, multi-hit moves and status moves
		const useCounter = pick(['counter', 'mirrorcoat', 'counter', 'mirrorcoat']);
		const both = int(3) === 0;
		speeds(false, 100, 100); setPlain();
		const sub = int(4) === 0, prot = int(5) === 0;
		const bMoves = [pickFor(physical, A), pickFor(special, A), int(2) ? pickFor(multiHit.length ? multiHit : attacks, A) : pick(present(['willowisp', 'thunderwave', 'toxic', 'swordsdance'])), prot ? 'protect' : pickFor(attacks, A)];
		B.moves = [...new Set(bMoves)];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => has(m) && !B.moves.includes(m))));
		A.moves = [...new Set(both ? ['counter', 'mirrorcoat', sub ? 'substitute' : pickFor(attacks, B), 'recover'] : [useCounter, sub ? 'substitute' : pickFor(attacks, B), 'recover', pickFor(attacks, B)])].filter(has);
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => has(m) && !A.moves.includes(m))));
		if (int(4) === 0) A.level = 40 + int(60);
		if (int(5) === 0) { A.species = speciesName(pick(real.filter(id => types({ species: speciesName(id) }).includes('Ghost')))); }
		const seq = cycle(8, (i) => [1 + (i % 2), 1 + ((i * 3 + 1) % 4)]);
		scenario.choices = [full, ...seq.map(([a, b], i) => duo(i === 2 ? tm(`move ${a}`) : `move ${a}`, `move ${b}`)), duo('switch 2', 'move 1'), duo('move 1', 'move 2')];
	} else if (kind === 'endeavor') {
		// A (slow, low level) Endeavors a healthier foe; B's hits bring A down, and the same HP or less leaves the move failing
		const variant = int(4);
		speeds(false, 30 + int(40), 100); setPlain();
		if (variant === 3) { A.level = 100; B.level = 100; B.species = A.species; }
		moves(A, 'endeavor', pickFor(attacks, B), 'endeavor');
		moves(B, pickFor(attacks, A), pickFor(attacks, A), variant === 2 ? 'substitute' : 'recover');
		if (variant === 1) { const g = real.filter(id => types({ species: speciesName(id) }).includes('Ghost')); B.species = speciesName(pick(g)); }
		scenario.choices = [full, ...cycle(7, (i) => duo(i % 3 === 1 ? 'move 2' : tm('move 1'), `move ${(i % 2) + 1}`))];
	} else if (kind === 'multiacc') {
		const mk = pick(MULTI);
		speeds(aFaster, 100, 100); setPlain();
		const v = int(5);
		const evade = pick(present(EVASION));
		moves(A, mk, mk, pickFor(attacks, B));
		if (v === 0) moves(B, evade, evade, evade, 'recover');
		else if (v === 1) moves(B, pick(present(ACC_DROP)), pick(present(ACC_DROP)), 'recover', pickFor(attacks, A));
		else if (v === 2) moves(B, 'substitute', evade, 'recover', pickFor(attacks, A));
		else if (v === 3) { if (pool.items.includes('focussash')) setItem(B, 'focussash'); moves(B, evade, pickFor(attacks, A), 'recover'); } // (Focus Sash is 9i's: until then a plain foe)
		else { B.level = 5 + int(40); moves(B, evade, evade, pickFor(attacks, A)); }
		if (v === 1 && int(2) === 0) setAb(B, pick(['keeneye', 'noability']));
		scenario.choices = [full, ...cycle(8, (i) => duo(i === 3 ? tm('move 1') : i % 4 === 3 ? 'move 3' : 'move 1', `move ${(i % 3) + 1}`))];
	} else if (kind === 'payback') {
		speeds(aFaster, 100, 100); setPlain(); steadyBench(A2, B2);
		moves(A, 'payback', 'payback', pickFor(attacks, B));
		moves(B, pickFor(attacks, A), 'protect', pickFor(attacks, A));
		scenario.choices = [full, duo('move 1', 'move 1'), duo('move 1', 'switch 2'), duo('move 2', 'move 2'), duo('move 1', 'move 1'), duo('switch 2', 'move 1'), duo('move 1', 'move 3'), duo('move 1', 'switch 2'), duo('move 1', 'move 1')];
	} else if (kind === 'failed') {
		const mk = pick(FAILED);
		speeds(aFaster, 100, 100); setPlain();
		const v = int(4);
		if (v === 0) { moves(A, mk, 'protect', pickFor(attacks, B)); moves(B, pickFor(attacks, A), 'recover'); scenario.choices = [full, ...cycle(6, (i) => duo(i % 3 === 0 ? 'move 2' : i % 3 === 1 ? 'move 2' : 'move 1', 'move 1'))]; }
		else if (v === 1) { moves(A, mk, pickFor(attacks, B), pickFor(attacks, B)); moves(B, 'protect', 'protect', pickFor(attacks, A)); scenario.choices = [full, ...cycle(6, (i) => duo(i % 2 ? 'move 1' : 'move 2', i % 2 ? 'move 3' : 'move 1'))]; }
		else if (v === 2) { moves(A, mk, 'thunderwave', 'willowisp', pickFor(attacks, B)); moves(B, 'substitute', pickFor(attacks, A), 'recover'); scenario.choices = [full, ...cycle(7, (i) => duo(`move ${[2, 1, 3, 1, 2, 1, 4][i]}`, `move ${(i % 2) + 1}`))]; }
		else {
			const sa = pick(present(['thunder', 'hurricane', 'blizzard', 'focusblast', 'zapcannon']));
			moves(A, mk, sa, pickFor(attacks, B)); moves(B, pickFor(attacks, A), 'recover', pickFor(attacks, A));
			scenario.choices = [full, ...cycle(8, (i) => duo(`move ${[2, 1, 1, 2, 1, 2, 1, 1][i]}`, `move ${(i % 2) + 1}`))];
		}
	} else if (kind === 'avalanche') {
		speeds(aFaster, 100, 100); setPlain(); steadyBench(A2, B2);
		moves(A, 'avalanche', 'avalanche', pickFor(attacks, B));
		moves(B, pickFor(attacks, A), 'protect', pick(present(['willowisp', 'swordsdance', 'recover'])), pickFor(attacks, A));
		scenario.choices = [full, duo('move 1', 'move 1'), duo('move 1', 'move 2'), duo('move 1', 'move 3'), duo('move 1', 'move 4'), duo('move 2', 'switch 2'), duo('move 1', 'move 1'), duo('move 1', 'move 1')];
	} else if (kind === 'eruption') {
		const v = int(3);
		if (v === 0) {
			speeds(aFaster, 100, 100); setPlain();
			moves(A, 'eruption', pickFor(attacks, B), pickFor(attacks, B), 'recover');
			moves(B, pickFor(attacks, A), pickFor(attacks, A), 'recover');
			A.level = 60 + int(40);
			scenario.choices = [full, ...cycle(8, (i) => duo(i % 2 ? 'move 2' : 'move 1', `move ${(i % 2) + 1}`))];
		} else {
			// Electro Ball: equal speeds, faster and slower foes, under paralysis (the foe's Thunder Wave) and a Choice Scarf
			speeds(aFaster, 100, 100); setPlain();
			if (v === 1 && int(3) === 0) { B.species = A.species; B.nature = A.nature; B.evs = { ...A.evs }; B.ivs = { ...A.ivs }; }
			if (int(4) === 0) setItem(A, 'choicescarf');
			moves(A, 'electroball', pickFor(attacks, B), 'electroball');
			moves(B, pick(present(['thunderwave', 'agility', 'swordsdance'])), pickFor(attacks, A), pick(present(['agility', 'recover'])));
			scenario.choices = [full, ...cycle(7, (i) => duo(i % 2 ? 'move 3' : 'move 1', `move ${(i % 3) + 1}`))];
		}
	} else if (kind === 'beatup') {
		// Beat Up with allies that are fainted or statused (the foe's moves leave statuses, an earlier faint a hole), and with none
		speeds(aFaster, 100, 100); setPlain();
		for (const k of [1, 2, 3, 4, 5]) { const s = scenario.teams[aIdx][k]; if (s) { if (int(3) === 0) s.level = 1 + int(5); s.item = ''; } }
		moves(A, 'beatup', 'beatup', pickFor(attacks, B), 'recover');
		B.moves = [...new Set([pick(present(['willowisp', 'toxic', 'thunderwave', 'spikes'])), pickFor(attacks, A), pick(present(['roar', 'dragontail', 'whirlwind'])), pickFor(attacks, A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => has(m) && !B.moves.includes(m))));
		const v = int(3);
		if (v === 0) scenario.choices = [full, ...cycle(6, (i) => duo('move 1', `move ${(i % 4) + 1}`))];
		else if (v === 1) scenario.choices = [full, duo('switch 2', 'move 1'), duo('switch 3', 'move 3'), duo('move 1', 'move 2'), duo('switch 4', 'move 3'), duo('move 1', 'move 1'), duo('move 2', 'move 2'), duo('move 1', 'move 4')];
		else scenario.choices = [full, ...cycle(8, (i) => duo(i === 4 ? tm('move 1') : 'move 1', `move ${[3, 3, 1, 3, 2, 3, 1, 3][i]}`))];
	}
	for (const side of [0, 1]) for (const s of scenario.teams[side]) for (const m of s.moves) teamMoves.add(m);
	return scenario;

	function steadyBench(...ss) { for (const s of ss) { s.level = 100; s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; if (s.species === 'Shedinja') s.species = speciesName(pick(real)); } }
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		counter: { used: 0, damaged: 0, failedNoHit: 0, afterMultiHit: 0 },
		mirrorcoat: { used: 0, damaged: 0, failedNoHit: 0, afterMultiHit: 0 },
		endeavor: { used: 0, damaged: 0, immune: 0 },
		multiaccuracy: { tripleAxelHits1: 0, tripleAxelHits2: 0, tripleAxelHits3: 0, populationBombHits: 0, populationBombFull: 0, stoppedByAccuracy: 0, evasionStage: 0, accuracyStage: 0 },
		power: {
			paybackBase: 0, paybackBoosted: 0,
			failedBase: 0, failedBoosted: 0,
			avalancheBase: 0, avalancheBoosted: 0,
			eruptionFull: 0, eruptionPartial: 0,
			electroBall: { 40: 0, 60: 0, 80: 0, 120: 0, 150: 0 },
			beatUpHits: 0, beatUpAlone: 0, beatUpWithBench: 0,
		},
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c && eventid === 'BasePower' && sourceEffect && sourceEffect.effectType === 'Move' && typeof relayVar === 'number') {
			const id = sourceEffect.id, p = relayVar;
			if (id === 'payback') (p > sourceEffect.basePower ? c.power.paybackBoosted++ : c.power.paybackBase++);
			else if (id === 'temperflare' || id === 'stompingtantrum') (p > sourceEffect.basePower ? c.power.failedBoosted++ : c.power.failedBase++);
			else if (id === 'avalanche') (p > sourceEffect.basePower ? c.power.avalancheBoosted++ : c.power.avalancheBase++);
			else if (id === 'eruption') (p >= 150 ? c.power.eruptionFull++ : c.power.eruptionPartial++);
			else if (id === 'electroball') c.power.electroBall[p] = (c.power.electroBall[p] || 0) + 1;
			else if (id === 'beatup') {
				c.power.beatUpHits++;
				if (source && source.side.pokemon.filter(x => !x.fainted && !x.status).length > 1) c.power.beatUpWithBench++; else c.power.beatUpAlone++;
			}
			else if (id === 'tripleaxel') c.multiaccuracy[`tripleAxelHits${p / 20}`]++;
			else if (id === 'populationbomb') { c.multiaccuracy.populationBombHits++; if (sourceEffect.hit === 10) c.multiaccuracy.populationBombFull++; }
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const getDamage = BattleActions.prototype.getDamage;
	BattleActions.prototype.getDamage = function (source, target, move, suppress) {
		const c = t();
		const r = getDamage.call(this, source, target, move, suppress);
		if (c && typeof move === 'object') {
			if (move.id === 'counter' || move.id === 'mirrorcoat') {
				c[move.id].used++;
				if (typeof r === 'number' && r > 0) c[move.id].damaged++;
				const last = source.attackedBy[source.attackedBy.length - 1];
				if (last && last.move && dex.moves.get(last.move).multihit) c[move.id].afterMultiHit++;
			}
			if (move.id === 'endeavor') { c.endeavor.used++; if (typeof r === 'number' && r > 0) c.endeavor.damaged++; }
		}
		return r;
	};
	const hitStepMoveHitLoop = BattleActions.prototype.hitStepMoveHitLoop;
	BattleActions.prototype.hitStepMoveHitLoop = function (targets, pokemon, move) {
		const c = t();
		const r = hitStepMoveHitLoop.call(this, targets, pokemon, move);
		if (c && move.multiaccuracy && targets[0] && targets[0].hp && move.hit < move.multihit) c.multiaccuracy.stoppedByAccuracy++;
		if (c && move.multiaccuracy && targets[0]) {
			if (targets[0].boosts.evasion !== 0) c.multiaccuracy.evasionStage++;
			if (pokemon.boosts.accuracy !== 0) c.multiaccuracy.accuracyStage++;
		}
		return r;
	};
	// Counter and Mirror Coat that failed in onTry (no hit recorded)
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
		if (c && eventid === 'Try' && effect && (effect.id === 'counter' || effect.id === 'mirrorcoat') && r === false) c[effect.id].failedNoHit++;
		if (c && eventid === 'TryImmunity' && effect && effect.id === 'endeavor' && !r) c.endeavor.immune++;
		return r;
	};
}

// counters that cannot be hit by construction or are rare by nature
// - electroBall.150, 120: a ratio of 3 or more needs a foe three times slower than the user.
const STRUCTURAL_ZERO = [];

// The random policy can pick a switch that the request lists and Showdown then rejects ("The Pokemon in slot N can only switch in once"): that is the
// recorder's, not the engine's: the battle is recorded again with the policy's next seed.
function recordWithPolicy(scenario) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		try { return record(attempt); } catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

// A script that Showdown rejects is cut back to the longest prefix that it accepts; the random policy plays on from there. Only a script with no
// accepted prefix is dropped altogether.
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
		console.error('usage: node gen-slice9f.js <outDir> <count> <poolFile> [firstSeed=1]');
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
		fs.writeFileSync(path.join(outDir, `slice9f-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, dropped = 0, cutCount = 0;
	const droppedBy = {};
	const kindCount = {};
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		kindCount[scenario.kind] = (kindCount[scenario.kind] || 0) + 1;
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scriptedCount++;
		if (result.cut) cutCount++;
		if (result.dropped) {
			dropped++;
			droppedBy[scenario.kind] = (droppedBy[scenario.kind] || 0) + 1;
			if (process.env.SLICE9F_VERBOSE) console.error(`seed ${seed}: script dropped (${scenario.kind}, turn ${(scenario.choices || []).length}): ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9f-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9f seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short, ${dropped} scripts dropped), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kindCount)}`);
	console.error(`scripts dropped by kind: ${JSON.stringify(droppedBy)}`);
	const missing = NEW_MOVES.filter(id => !teamMoves.has(id));
	console.error(missing.length ? `MOVES NOT IN ANY TEAM: ${missing.join(', ')}` : 'every slice 9f move is in some team');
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

module.exports = { assign };
