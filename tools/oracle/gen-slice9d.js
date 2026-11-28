#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9d" (locked and charging moves) and records each on Showdown.
//
// Slice 9d lets in the moves that lock their user or make it wait: Outrage (and Petal Dance, Thrash and Raging Fury, which share its
// `lockedmove` volatile), Hyper Beam (and the other `mustrecharge` moves: Giga Impact, Blast Burn, Frenzy Plant, Hydro Cannon, Prismatic Laser,
// Roar of Time, Rock Wrecker), the two-turn moves Solar Beam, Solar Blade, Meteor Beam and Phantom Force (`twoturnmove`: Phantom Force is
// semi-invulnerable on its charge turn and breaks Protect; Feint and Hyperspace Hole break Protect too), and Power Herb (`ChargeMove`).
//
// The teams are slice 6's (gen-slice6.js `assign`), with the moves of the phase on a share of the sets, Power Herb, Choice items and the moves
// that meet them (Protect and its kin, Substitute, Encore, Taunt, Sucker Punch, Thunder Wave, the weathers) on others. About a fifth of the
// battles are plain random play over those teams; the rest are scripted openings (a pair of choices per decision point; the random policy takes
// over when the script ends, and a script that Showdown rejects is cut back to its longest accepted prefix):
//   outrage    a locker (Outrage, Petal Dance, Thrash, Raging Fury) against a foe that idles, protects (the lock's reset), makes a Substitute, is
//              immune to it, switches, raises its evasion (a miss ends the lock), or paralyses the locker (full paralysis aborts a move)
//   recharge   a recharger against a foe that idles, attacks, uses Sucker Punch (fails on a recharging target), Encore or Taunt, with a Choice item
//   charge     a two-turn move under no weather, sun (Solar Beam and Solar Blade: no charge), rain, sand or snow (weakened), Power Herb or not, against
//              a foe that attacks, paralyses (an aborted second turn: MoveAborted), flinches, or switches out in between
//   phantom    Phantom Force against a foe that attacks (it misses), protects (Phantom Force passes Protect and breaks it), or uses Feint
//   choice     a Choice item on a locker, recharger or charger (Struggle, the lock's own request)
//   encore     Encore or Taunt put on a locker, a recharger or a charger
//
// Showdown ends an Outrage lock with `confusion` (fatigue). Confusion is slice 9b's, so a battle in which it appears is recorded again with the
// turn limit set just before it (a truncated trace, which the parity test replays up to its last decision point). LATENT(9b): 9j records the
// whole battle.
//
// Usage:
//   node gen-slice9d.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9d-<seed>.json, plus slice9d-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches each
// mechanic took is printed to stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and
// result through and call nothing the battle would not call).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Pokemon, Battle } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

const CHARGERS = ['solarbeam', 'solarblade', 'meteorbeam', 'phantomforce'];
const PROTECTS = ['protect', 'spikyshield', 'banefulbunker'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const WEATHER_MOVES = { sun: 'sunnyday', rain: 'raindance', sand: 'sandstorm', snow: 'snowscape' };
const WEATHER_ABILITIES = { sun: 'drought', rain: 'drizzle', sand: 'sandstream', snow: 'snowwarning' };
const FLINCHERS = ['ironhead', 'airslash', 'rockslide', 'headbutt', 'zenheadbutt', 'waterfall', 'extrasensory'];
const CHOICE = ['choiceband', 'choicespecs', 'choicescarf'];

// the moves and the item this slice added to the pool: everything of the pool that the previous set's pool (slice 8g) does not hold
function newOfPool(pool) {
	const prev = JSON.parse(fs.readFileSync(path.resolve(__dirname, '..', '..', 'local', 'traces', 'slice8g-pool.json'), 'utf8'));
	return {
		moves: pool.moves.filter(id => !prev.moves.includes(id)),
		items: pool.items.filter(id => !prev.items.includes(id)),
		species: pool.species.filter(id => !prev.species.includes(id)),
		abilities: pool.abilities.filter(id => !prev.abilities.includes(id)),
	};
}

let NEW = null;
let LOCKERS = null, RECHARGERS = null, BREAKERS = null;
function classify(pool) {
	const m = (id) => dex.moves.get(id);
	LOCKERS = pool.moves.filter(id => m(id).self && m(id).self.volatileStatus === 'lockedmove');
	RECHARGERS = pool.moves.filter(id => m(id).flags.recharge);
	BREAKERS = pool.moves.filter(id => m(id).breaksProtect);
}

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 3266489917 + 374761393);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	for (const id of [...CHARGERS, 'outrage', 'hyperbeam', 'protect', 'substitute', 'encore', 'taunt', 'suckerpunch', 'thunderwave', 'sunnyday', 'raindance',
		'doubleteam', 'recover', 'ironhead', 'closecombat']) {
		if (!has(id)) throw new Error(`the pool has no ${id}`);
	}
	if (!pool.items.includes('powerherb')) throw new Error('the pool has no powerherb');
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
	const abilityOk = (id) => id === '' || pool.abilities.includes(id);

	// the sprinkle: the moves of the phase on a share of the sets, and the items and moves that meet them
	// (the lockers end in a fatigue confusion, which is 9b's and cuts the trace short: they are a smaller share of the sprinkle)
	const present = (ids) => ids.filter(has);
	const kit = [...RECHARGERS, ...CHARGERS, ...BREAKERS].filter(has);
	const meets = [...PROTECTS, 'substitute', 'encore', 'taunt', 'suckerpunch', 'thunderwave', 'sunnyday', 'raindance', 'sandstorm', 'snowscape', 'doubleteam'].filter(has);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 38) put(s, pick(kit));
		if (int(100) < 3) put(s, pick(present(LOCKERS)));
		if (int(100) < 22) put(s, pick(meets));
		if (int(100) < 14) setItem(s, pick(['powerherb', ...CHOICE, 'leftovers', 'rockyhelmet'].filter(id => pool.items.includes(id))));
		if (int(100) < 5) setAb(s, pick(['drought', 'drizzle', 'sandstream', 'snowwarning'].filter(abilityOk)));
	}
	// the moves and the item this slice adds are on some team: each one goes on a set of a seed in turn
	const newMoves = NEW.moves, newItems = NEW.items;
	const nth = (seed - 1) % Math.max(1, newMoves.length + newItems.length);
	if (nth < newMoves.length) put(scenario.teams[int(2)][int(6)], newMoves[nth]);
	else setItem(scenario.teams[int(2)][int(6)], newItems[nth - newMoves.length]);

	const kinds = [['random', 20], ['outrage', 15], ['recharge', 13], ['charge', 17], ['phantom', 10], ['choice', 8], ['encore', 9], ['flinch', 8]];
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
		return m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 70 && (m.accuracy === true || m.accuracy === 100);
	}).filter(id => {
		const m = mv(id);
		return m.priority === 0 && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain && m.flags.protect;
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
	const steadyBench = (...ss) => { for (const s of ss) { s.level = 100; s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; if (s.species === 'Shedinja') s.species = speciesName(pick(real)); } };
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const setPlain = () => { for (const s of [A, B, A2, B2]) { setItem(s, ''); } };
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const aFaster = int(2) === 0;
	// A's move one is the lock, whatever the slot the request offers; B's choices cycle over its slots
	const run = (n, bChoice, aChoice) => [full, ...cycle(n, (i) => duoC(aChoice ? aChoice(i) : 'move 1', bChoice(i)))];
	const survive = (s) => { s.level = 100; s.evs.hp = 252; s.evs.def = 252; s.evs.spd = 252; };
	const lockMove = () => pick(present(LOCKERS));
	const rechargeMove = () => pick(present(RECHARGERS));
	const chargeMove = () => pick(present(CHARGERS));
	const weatherFor = (m) => {
		// a weather for the charge move: none, or one of the four, set by a foe's move at the start or by A's ability
		return pick(['none', 'none', 'sun', 'rain', 'sand', 'snow']);
	};

	if (kind === 'outrage') {
		speeds(aFaster); setPlain(); survive(B);
		const lock = lockMove();
		const v = pick(['idle', 'idle', 'protect', 'protect', 'sub', 'immune', 'switch', 'evasion', 'para']);
		moves(A, lock, pickFor(attacks, B));
		if (int(4) === 0) setItem(A, pick(CHOICE));
		if (v === 'idle') {
			moves(B, 'recover', pickFor(attacks, A));
			scenario.choices = run(9, (i) => (i % 3 === 2 ? 'move 2' : 'move 1'));
		} else if (v === 'protect') {
			// B protects on the turn the lock is on (the lock's reset when it has not been restarted), and at other turns
			moves(B, pick(present(PROTECTS)), 'recover', pickFor(attacks, A));
			const seq = [2, 1, 1, 2, 1, 3, 1, 1, 2, 1];
			scenario.choices = run(10, (i) => `move ${seq[i]}`);
		} else if (v === 'sub') {
			moves(B, 'substitute', 'recover', pickFor(attacks, A));
			scenario.choices = run(8, (i) => `move ${i === 0 ? 1 : (i % 3) + 1}`);
		} else if (v === 'immune') {
			// B cannot be hit by the lock's type: the move fails before the lock starts
			const lt = mv(lock).type;
			const immune = real.filter(id => !dex.getImmunity(lt, dex.species.get(id).types));
			if (immune.length) B.species = speciesName(pick(immune));
			moves(B, 'recover', pickFor(attacks, A));
			scenario.choices = run(6, () => 'move 1');
		} else if (v === 'switch') {
			// B switches out while A is locked: the lock goes on against the replacement
			steadyBench(B2);
			moves(B, pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => (i === 1 || i === 3 ? 'switch 2' : i === 4 ? 'switch 1' : 'move 1'));
		} else if (v === 'evasion') {
			// B raises its evasion, so that the lock's accuracy check can fail (a miss ends the lock)
			B.moves = [...new Set(['doubleteam', 'doubleteam', 'recover', pickFor(attacks, A)])];
			scenario.choices = run(10, (i) => (i < 5 ? 'move 1' : i % 2 ? 'move 3' : 'move 1'));
		} else {
			// B paralyses A (a full paralysis aborts the move, and the lock goes with its duration)
			speeds(false);
			B.moves = [...new Set(['thunderwave', pickFor(attacks, A), 'recover', pickFor(attacks, A)])];
			scenario.choices = run(10, (i) => (i === 0 ? 'move 1' : 'move 2'), (i) => 'move 1');
		}
	} else if (kind === 'recharge') {
		speeds(aFaster); setPlain(); survive(B);
		const rc = rechargeMove();
		const v = pick(['idle', 'attack', 'suckerpunch', 'encore', 'taunt', 'choice', 'protect', 'sub']);
		moves(A, rc, pickFor(attacks, B));
		if (v === 'choice') setItem(A, pick(CHOICE));
		if (v === 'idle') {
			moves(B, 'recover', 'swordsdance', pickFor(attacks, A));
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`);
		} else if (v === 'attack') {
			moves(B, pickFor(attacks, A), pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`);
		} else if (v === 'suckerpunch') {
			// Sucker Punch against a recharging Pokemon fails (data/moves.ts onTry: `target.volatiles['mustrecharge']`)
			moves(B, 'suckerpunch', pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => (i % 2 === 1 ? 'move 1' : 'move 2'));
		} else if (v === 'encore') {
			B.moves = [...new Set(['encore', pickFor(attacks, A), 'recover', pickFor(attacks, A)])];
			scenario.choices = run(8, (i) => (i < 2 ? 'move 1' : `move ${(i % 3) + 2}`));
		} else if (v === 'taunt') {
			B.moves = [...new Set(['taunt', pickFor(attacks, A), 'recover', pickFor(attacks, A)])];
			scenario.choices = run(8, (i) => (i < 2 ? 'move 1' : `move ${(i % 3) + 2}`));
		} else if (v === 'choice') {
			moves(B, pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`);
		} else if (v === 'protect') {
			moves(B, pick(present(PROTECTS)), pickFor(attacks, A), 'recover');
			scenario.choices = run(9, (i) => `move ${[1, 2, 2, 1, 2, 1, 2, 2, 1][i]}`);
		} else {
			moves(B, 'substitute', pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`);
		}
	} else if (kind === 'charge' || kind === 'phantom') {
		speeds(aFaster); setPlain(); survive(B);
		const cm = kind === 'phantom' ? 'phantomforce' : chargeMove();
		const w = kind === 'phantom' ? 'none' : weatherFor(cm);
		moves(A, cm, pickFor(attacks, B));
		if (int(3) === 0) setItem(A, 'powerherb');
		if (w !== 'none') {
			if (int(2) === 0 && abilityOk(WEATHER_ABILITIES[w])) setAb(A, WEATHER_ABILITIES[w]);
			else setAb(B, WEATHER_ABILITIES[w] && abilityOk(WEATHER_ABILITIES[w]) ? WEATHER_ABILITIES[w] : '');
		}
		const v = kind === 'phantom'
			? pick(['attack', 'attack', 'protect', 'protect', 'feint', 'status'])
			: pick(['attack', 'attack', 'para', 'flinch', 'switch', 'protect', 'weather']);
		if (v === 'attack') {
			moves(B, pickFor(attacks, A), pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`);
		} else if (v === 'protect') {
			moves(B, pick(present(PROTECTS)), pickFor(attacks, A), 'recover');
			scenario.choices = run(9, (i) => `move ${[1, 1, 2, 1, 2, 1, 1, 2, 2][i]}`);
		} else if (v === 'feint') {
			// Feint breaks a Protect the foe makes, and hits Phantom Force's target as any move would
			B.moves = [...new Set([BREAKERS.includes('feint') ? 'feint' : pickFor(attacks, A), pickFor(attacks, A), 'recover', pick(present(PROTECTS))])];
			A.moves = [...new Set([cm, pick(present(PROTECTS)), pickFor(attacks, B), 'recover'])];
			scenario.choices = run(8, (i) => `move ${(i % 2) + 1}`, (i) => (i === 0 || i === 4 ? 'move 1' : i % 2 ? 'move 2' : 'move 3'));
		} else if (v === 'status') {
			B.moves = [...new Set(['toxic', 'willowisp', pickFor(attacks, A), 'recover'])].filter(has);
			scenario.choices = run(8, (i) => `move ${(i % Math.max(1, B.moves.length)) + 1}`);
		} else if (v === 'para') {
			// B paralyses A: a full paralysis on the second turn aborts the charge (`MoveAborted`)
			speeds(false);
			B.moves = [...new Set(['thunderwave', pickFor(attacks, A), 'recover', pickFor(attacks, A)])];
			scenario.choices = run(10, (i) => (i === 0 ? 'move 1' : 'move 2'), (i) => 'move 1');
		} else if (v === 'flinch') {
			// a faster foe with a flinching move: the flinch cancels the second turn
			speeds(false);
			B.moves = [...new Set([pick(present(FLINCHERS)), pick(present(FLINCHERS)), pickFor(attacks, A), 'recover'])];
			scenario.choices = run(8, (i) => `move ${(i % Math.min(2, B.moves.length)) + 1}`, () => 'move 1');
		} else if (v === 'switch') {
			// B switches out between the charge and the second turn, and the move lands on the replacement
			steadyBench(B2);
			moves(B, pickFor(attacks, A), 'recover');
			scenario.choices = run(8, (i) => (i === 1 || i === 4 ? 'switch 2' : i === 5 ? 'switch 1' : 'move 1'));
		} else {
			// B sets a weather during the charge
			const wk = pick(['sun', 'rain', 'sand', 'snow']);
			B.moves = [...new Set([WEATHER_MOVES[wk], WEATHER_MOVES[pick(['sun', 'rain', 'sand', 'snow'])], pickFor(attacks, A), 'recover'])].filter(has);
			scenario.choices = run(8, (i) => `move ${(i % Math.min(2, B.moves.length)) + 1}`);
		}
	} else if (kind === 'choice') {
		speeds(aFaster); setPlain(); survive(B);
		const m1 = pick([rechargeMove(), chargeMove(), chargeMove(), lockMove()]);
		moves(A, m1, pickFor(attacks, B), pickFor(attacks, B));
		setItem(A, pick(CHOICE));
		moves(B, pickFor(attacks, A), 'recover');
		// A picks its second move first, which the Choice item locks; later turns return to the locking move's own request
		scenario.choices = run(9, (i) => `move ${(i % 2) + 1}`, (i) => (i === 0 ? 'move 1' : i === 4 ? 'move 2' : 'move 1'));
	} else if (kind === 'encore') {
		speeds(aFaster); setPlain(); survive(B);
		const m1 = pick([rechargeMove(), chargeMove(), chargeMove(), lockMove()]);
		moves(A, m1, pickFor(attacks, B));
		const e = pick(['encore', 'taunt']);
		B.moves = [...new Set([e, pickFor(attacks, A), 'recover', pickFor(attacks, A)])];
		scenario.choices = run(9, (i) => (i % 3 === 0 ? 'move 1' : `move ${(i % 3) + 1}`));
	} else if (kind === 'flinch') {
		// a faster foe's flinching move against a locker, a recharger and a charger (the flinch is a BeforeMove stop at priority 8)
		speeds(false); setPlain(); survive(B);
		const m1 = pick([rechargeMove(), chargeMove(), lockMove()]);
		moves(A, m1, pickFor(attacks, B));
		B.moves = [...new Set([pick(present(FLINCHERS)), pick(present(FLINCHERS)), pickFor(attacks, A), 'recover'])];
		scenario.choices = run(8, (i) => `move ${(i % Math.min(2, B.moves.length)) + 1}`, () => 'move 1');
	}
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		lock: { started: 0, restarted: 0, endedByAfterMove: 0, endedByDuration: 0, fatigue: 0, protectReset: 0, endedAsleep: 0 },
		recharge: { started: 0, ran: 0, suckerPunchFailed: 0, encoredWhileRecharging: 0, tauntedWhileRecharging: 0, choiceWhileRecharging: 0 },
		charge: { started: 0, skippedBySun: 0, skippedByPowerHerb: 0, secondTurn: 0, abortedBeforeMove: 0, meteorBoost: 0, weakened: 0 },
		phantom: { charged: 0, attackerMissed: 0, brokeProtect: 0, protectedThenBroke: 0 },
		interactions: { lockerHoldsChoice: 0, lockedAndEncored: 0, lockedAndTaunted: 0, chargingSwitchTarget: 0 },
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		const had = !!this.volatiles[id];
		const r = addVolatile.call(this, status, source, sourceEffect, ...rest);
		if (c && r) {
			if (id === 'lockedmove') {
				if (had) c.lock.restarted++; else c.lock.started++;
				if (this.getItem().isChoice) c.interactions.lockerHoldsChoice++;
				if (this.volatiles.encore) c.interactions.lockedAndEncored++;
				if (this.volatiles.taunt) c.interactions.lockedAndTaunted++;
			}
			if (id === 'confusion' && sourceEffect && sourceEffect.id === 'lockedmove') c.lock.fatigue++;
			if (id === 'mustrecharge') c.recharge.started++;
			if (id === 'twoturnmove') {
				c.charge.started++;
				if (this.volatiles.phantomforce) c.phantom.charged++;
			}
		}
		return r;
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		const v = this.volatiles[id];
		const r = removeVolatile.call(this, status);
		if (c && r && id === 'lockedmove') {
			if (v && v.duration === 1) c.lock.endedByAfterMove++; else c.lock.endedByDuration++;
		}
		return r;
	};
	const useItem = Pokemon.prototype.useItem;
	Pokemon.prototype.useItem = function (...args) {
		const c = t();
		const item = this.item;
		const r = useItem.call(this, ...args);
		if (c && r && item === 'powerherb') c.charge.skippedByPowerHerb++;
		return r;
	};
	const hitStepInvulnerabilityEvent = BattleActions.prototype.hitStepInvulnerabilityEvent;
	BattleActions.prototype.hitStepInvulnerabilityEvent = function (targets, pokemon, move) {
		const c = t();
		const r = hitStepInvulnerabilityEvent.call(this, targets, pokemon, move);
		if (c) targets.forEach((tg, i) => { if (r[i] === false && tg.volatiles.phantomforce) c.phantom.attackerMissed++; });
		return r;
	};
	const hitStepBreakProtect = BattleActions.prototype.hitStepBreakProtect;
	BattleActions.prototype.hitStepBreakProtect = function (targets, pokemon, move) {
		const c = t();
		const had = targets.map(tg => ['protect', 'spikyshield', 'banefulbunker'].some(k => tg.volatiles[k]));
		const r = hitStepBreakProtect.call(this, targets, pokemon, move);
		if (c && move.breaksProtect) {
			const after = targets.map(tg => ['protect', 'spikyshield', 'banefulbunker'].some(k => tg.volatiles[k]));
			if (had.some((h, i) => h && !after[i])) {
				c.phantom.brokeProtect++;
				if (move.id === 'phantomforce') c.phantom.protectedThenBroke++;
			}
		}
		return r;
	};
	const runMove = BattleActions.prototype.runMove;
	BattleActions.prototype.runMove = function (moveOrName, pokemon, targetLoc, options) {
		const c = t();
		if (c) {
			const id = typeof moveOrName === 'string' ? moveOrName : moveOrName.id;
			if (id === 'recharge') {
				c.recharge.ran++;
				if (pokemon.volatiles.encore) c.recharge.encoredWhileRecharging++;
				if (pokemon.volatiles.taunt) c.recharge.tauntedWhileRecharging++;
				if (pokemon.getItem().isChoice) c.recharge.choiceWhileRecharging++;
			}
			if (id === 'suckerpunch') {
				const foe = pokemon.side.foe.active[0];
				if (foe && foe.volatiles.mustrecharge) c.recharge.suckerPunchFailed++;
			}
			const mid = id;
			if (pokemon.volatiles.twoturnmove && pokemon.volatiles[mid]) c.charge.secondTurn++;
		}
		return runMove.call(this, moveOrName, pokemon, targetLoc, options);
	};
	const BattleClass = Battle;
	const runEvent = BattleClass.prototype.runEvent;
	BattleClass.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c && eventid === 'MoveAborted' && target && target.volatiles && target.volatiles.twoturnmove) c.charge.abortedBeforeMove++;
		// Solar Beam's and Solar Blade's own BasePower handler runs through `onEffect`: the attacker is the event's target
		if (c && eventid === 'BasePower' && sourceEffect && ['solarbeam', 'solarblade'].includes(sourceEffect.id) && target &&
			['raindance', 'primordialsea', 'sandstorm', 'hail', 'snowscape'].includes(target.effectiveWeather())) c.charge.weakened++;
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const singleEvent = BattleClass.prototype.singleEvent;
	BattleClass.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'TryMove' && effect && ['solarbeam', 'solarblade'].includes(effect.id) && target && target.volatiles && !target.volatiles[effect.id]) {
			const w = target.effectiveWeather();
			if (w === 'sunnyday' || w === 'desolateland') c.charge.skippedBySun++;
		}
		if (c && eventid === 'TryMove' && effect && effect.id === 'meteorbeam' && target && target.volatiles && !target.volatiles[effect.id]) c.charge.meteorBoost++;
		return singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
	};
	// Protect's reset of the lock: `delete source.volatiles['lockedmove']` is no method call, so it is read off the state around each hit
	const hitStepTryHitEvent = BattleActions.prototype.hitStepTryHitEvent;
	BattleActions.prototype.hitStepTryHitEvent = function (targets, pokemon, move) {
		const c = t();
		const lockBefore = pokemon.volatiles.lockedmove;
		const r = hitStepTryHitEvent.call(this, targets, pokemon, move);
		if (c && lockBefore && lockBefore.duration === 2 && !pokemon.volatiles.lockedmove) c.lock.protectReset++;
		return r;
	};
}

// counters that cannot be hit by construction or are rare by nature
// - lock.endedAsleep: no sleep move is accepted (slice 9b), so a sleeping locker cannot happen.
// - lock.fatigue is counted at the time the recording ends the lock, which the truncation keeps out of the trace: the confusion is 9b's.
// - lock.protectReset: the lock is restarted (duration 2) only by a hit, so a Protect meets it at duration 2 only through a second use in the
//   same turn, which singles never has; Showdown's clause is for Petal Dance's chains in doubles. Counted and reported, not required.
// - charge.skippedBySun counts Solar Beam and Solar Blade only; phantom.protectedThenBroke needs a foe that protects that turn.
const STRUCTURAL_ZERO = ['lock.endedAsleep', 'lock.protectReset', 'lock.fatigue', 'recharge.choiceWhileRecharging', 'interactions.chargingSwitchTarget'];

// the trace, and the turn in which a Pokemon first became confused (read off the battle's log: a Pokemon that is confused and leaves play in the
// same turn is never seen with the volatile at a decision point), or null
function recordWithPolicy(scenario) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		let log = [];
		try {
			const trace = record(attempt, { onEnd: (battle) => { log = battle.log.slice(); } });
			return { trace, confusion: confusionStart(log) };
		} catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

// the `|turn|N` that the first `|-start|...|confusion` line follows: the turn whose actions made it
function confusionStart(log) {
	let turn = 0;
	for (const line of log) {
		const m = /^\|turn\|(\d+)/.exec(line);
		if (m) turn = +m[1];
		if (/^\|-start\|[^|]*\|confusion/.test(line)) return turn;
	}
	return null;
}

function recordScenario(scenario) {
	const before = JSON.stringify(activeTally);
	const choices = scenario.choices;
	let lastError = null;
	for (let n = choices ? choices.length : 0; ; n--) {
		const attempt = Object.assign({}, scenario);
		if (choices) { if (n >= 1) attempt.choices = choices.slice(0, n); else delete attempt.choices; }
		try {
			let { trace, confusion } = recordWithPolicy(attempt);
			let cutAt = null;
			if (confusion !== null) {
				// the fatigue confusion of a lock, made in turn N: record again, stopping at the decision point where turn N is about to be chosen
				// (record.js breaks at the top of its loop when `battle.turn > maxTurns`; the same battle up to there)
				activeTally = JSON.parse(before);
				cutAt = confusion;
				const shorter = Object.assign({}, attempt, { maxTurns: Math.max(0, confusion - 1) });
				const again = recordWithPolicy(shorter);
				trace = again.trace;
				if (again.confusion !== null) throw new Error('confusion still in the shortened trace');
			}
			return { trace, scripted: !!attempt.choices, cut: choices && attempt.choices && attempt.choices.length < choices.length, dropped: lastError && !attempt.choices ? lastError : null, cutAt };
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
		console.error('usage: node gen-slice9d.js <outDir> <count> <poolFile> [firstSeed=1]');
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
	NEW = newOfPool(pool);
	classify(pool);
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9d-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, dropped = 0, cutCount = 0, confusionCut = 0;
	const droppedBy = {};
	const kinds = {};
	const moveSeen = new Set(), itemSeen = new Set();
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		for (const side of scenario.teams) for (const s of side) { for (const m of s.moves) moveSeen.add(m); itemSeen.add(s.item); }
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		kinds[scenario.kind] = (kinds[scenario.kind] || 0) + 1;
		if (result.scripted) scriptedCount++;
		if (result.cut) cutCount++;
		if (result.cutAt !== null) confusionCut++;
		if (result.dropped) {
			dropped++;
			droppedBy[scenario.kind] = (droppedBy[scenario.kind] || 0) + 1;
			if (process.env.SLICE9D_VERBOSE) console.error(`seed ${seed}: script dropped (${scenario.kind}, turn ${(scenario.choices || []).length}): ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9d-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9d seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short, ${dropped} scripts dropped), ${truncated} truncated at the turn limit ` +
		`(${confusionCut} of them just before a fatigue confusion), ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kinds)}`);
	console.error(`scripts dropped by kind: ${JSON.stringify(droppedBy)}`);
	const missingMoves = NEW.moves.filter(id => !moveSeen.has(id));
	const missingItems = NEW.items.filter(id => !itemSeen.has(itemName(id)));
	console.error(`new moves (${NEW.moves.length}): ${NEW.moves.join(' ')}; new items: ${NEW.items.join(' ')}`);
	console.error(missingMoves.length || missingItems.length ? `NOT IN ANY TEAM: ${[...missingMoves, ...missingItems].join(', ')}` : 'every move and item the slice adds is on some team');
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
