#!/usr/bin/env node
'use strict';
// Generates battles for "fixpowerspot" (Power Spot and Battery on the hit of a Future Sight or Doom Desire whose user has switched out) and records each on Showdown.
//
// Power Spot and Battery (`onAllyBasePower`, data/abilities.ts 3415-3420 and 344-349) boost a hit when `attacker !== this.effectState.target`. The event runs for the attacker's
// `alliesAndSelf()`; for a benched attacker (the user of a future move that has since switched out) that is its side's active Pokemon, which is not the attacker, so the holder
// boosts the hit by 5325/4096 (Battery for a Special move, which both future moves are).
//
// About a tenth of the battles are plain random play; the rest are scripted openings (a pair of choices per decision point, null for a side that is not asked; the random policy
// takes over when the script ends, a script Showdown rejects is repaired with the next candidate or cut to its longest accepted prefix). One opening in eight each:
//   v 0, 1   Future Sight set on turn 1, its user switches to a Power Spot (v 0) or Battery (v 1) holder on turn 2, the hit lands at the end of turn 3
//   v 2, 3   the same with Doom Desire
//   v 4      control: the user stays in, the holder never comes in
//   v 5      control: the user switches to the holder and back before the hit lands
//   v 6      control: the holder is on the target's side
//   v 7      the target switches out too (the hit lands on its replacement), the user's replacement holds one of the two
// Battery's `move.category === 'Special'` branch for a Physical move is unreachable here: both future moves are Special.
// The tally (from Showdown's own methods, observation only) counts the cases the hits reach, and the run ends with a line saying whether a counter is zero.
// The scaffolding is gen-fixpowerspot.js's.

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


const teamMoves = new Set(), teamAbilities = new Set(), teamSpecies = new Set(), teamItems = new Set();
let lastKind = 'random';
const counters = {};
const nextOf = (k) => { counters[k] = (counters[k] || 0); return counters[k]++; };

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100003);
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
	const real = pool.species.filter(id => id !== 'shedinja');
	const inert = (id) => !['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail', 'roar', 'whirlwind', 'dragontail', 'circlethrow',
		'memento', 'explosion', 'mistyexplosion', 'selfdestruct', 'trick', 'switcheroo', 'thief', 'knockoff', 'healingwish', 'lunardance', 'transform', 'copycat', 'metronome',
		'sleeptalk', 'mimic', 'sketch', 'safeguard', 'roost', 'snowscape', 'gastroacid', 'worryseed', 'simplebeam'].includes(id) && !mv(id).flags.charge && !mv(id).flags.recharge &&
		!mv(id).flags.dance;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !['revivalblessing', 'imprison', 'instruct'].includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !m.damage && !m.damageCallback && !m.flags.dance && !['present', 'round', 'fling', 'beatup'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const exact = (s, id) => { const sid = dex.species.get(id).id; if (hasSp(sid)) s.species = dex.species.get(id).name; };
	const species = exact;
	const weak = (s, level) => { steady(s, level, 0); s.evs.hp = 0; s.evs.def = 0; s.evs.spd = 0; };

	const kinds = [['random', 10], ['powerspot', 90]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (process.env.FIXPOWERSPOT_KIND) kind = process.env.FIXPOWERSPOT_KIND;
	lastKind = kind;
	const noteTeams = () => {
		for (const side of [0, 1]) for (const s of scenario.teams[side]) {
			for (const m of s.moves) teamMoves.add(m);
			teamAbilities.add(dex.abilities.get(s.ability).id);
			teamSpecies.add(dex.species.get(s.species).id);
			teamItems.add(dex.items.get(s.item).id);
		}
	};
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
	// H is faster when hFast (the species are drawn, so the callers that name a species set it after, and keep the order by the levels and the EVs)
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const strike = (cat) => pick(mild.filter(id => !cat || mv(id).category === cat));
	const idle = () => pick(quiet);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(`move ${pick(hMoves)}`, `move ${pick(oMoves)}`));
	const ofType = (types, cat) => attacks.filter(id => types.includes(mv(id).type) && (!cat || mv(id).category === cat));
	const nSpeedUp = (s, base) => { s.evs.spe = 252; s.level = base; };
	void nSpeedUp;
	// The future move is set on turn 1 and lands at the end of turn 3 (the user of it is `O`, the target `H`; the holder is the user's replacement `benchO(1)` unless a control says
	// otherwise). The replacement and the target use quiet moves, so the hit is the only damage of the opening.
	const n = nextOf('powerspot');
	const v = n % 8;
	duel(int(2) === 0, 100, 100);
	H.evs.spe = 0; // (duel's 252 HP, 128 Def, 128 SpD and 128 Spe exceed the 510 total)
	const ability = (v === 1 || v === 3) ? 'battery' : 'powerspot';
	const fm = (v === 2 || v === 3) && has('doomdesire') ? 'doomdesire' : 'futuresight';
	steady(benchO(1), 100, 0);
	set(benchO(1), idle(), idle(), idle(), idle());
	set(O, fm, idle(), idle(), idle());
	set(H, idle(), idle(), idle(), idle());
	if (v === 6) ab(H, pick(['powerspot', 'battery'])); else ab(benchO(1), v === 7 ? pick(['powerspot', 'battery']) : ability);
	if (v === 4) {
		// the control: the user stays in, the holder never comes in (alliesAndSelf of the active attacker is the attacker itself)
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 2')];
	} else if (v === 5) {
		// the control: the user switches to the holder and back before the hit lands (the attacker is active again at the end of turn 3)
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), hc('move 3', 'switch 2'), hc('move 1', 'move 4'), hc('move 2', 'move 2')];
	} else {
		// v 0-3: the user switches to the holder; v 6: a holder on the target's side (no boost: it is not an ally of the attacker); v 7: the target switches too
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), hc(v === 7 ? 'switch 2' : 'move 3', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 2')];
	}
	noteTeams();
	return scenario;
}

// The first step at which a scripted choice is not in the recorded legal list, or at which a side with a live bench has every move slot disabled with no switch in the
// legal list (record.js's early return), or -1.
function allDisabledQuirk(trace) {
	for (let k = 0; k < trace.steps.length; k++) {
		const st = trace.steps[k];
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

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return {
		// the BasePower event of the hit of a future move, by who is in play on the user's side and whose side the ability is on
		hitUserBenchedHolderIn: { powerspot: 0, battery: 0 },
		hitUserBenchedHolderIn_doomdesire: { powerspot: 0, battery: 0 },
		hitUserInHolderBenched: { any: 0 },
		hitUserSwitchedBackIn: { any: 0 },
		hitHolderOnTargetSide: { any: 0 },
	};
}

function install() {
	const c = () => tally;
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, ...rest) {
		const t = c();
		if (t && eventid === 'BasePower' && sourceEffect && sourceEffect.flags && sourceEffect.flags.futuremove && target && target.side) {
			const attacker = target, defender = source;
			const holderIn = attacker.side.active.find(p => p && p.hp && p !== attacker && ['powerspot', 'battery'].includes(p.ability));
			const benchHolder = attacker.side.pokemon.some(p => p !== attacker && !p.isActive && p.hp && ['powerspot', 'battery'].includes(p.ability));
			const bucket = sourceEffect.id === 'doomdesire' ? t.hitUserBenchedHolderIn_doomdesire : t.hitUserBenchedHolderIn;
			if (!attacker.isActive && holderIn) bucket[holderIn.ability]++;
			if (attacker.isActive && benchHolder) t.hitUserInHolderBenched.any++;
			if (attacker.isActive && attacker.previouslySwitchedIn > 1 && benchHolder) t.hitUserSwitchedBackIn.any++;
			if (defender && ['powerspot', 'battery'].includes(defender.ability)) t.hitHolderOnTargetSide.any++;
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, ...rest);
	};
}

// A scripted choice that Showdown rejects is repaired rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a
// step with no candidate left ends the script (the random policy takes over there). 'commits' counts the decision points Showdown has committed.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

function recordScenario(scenario) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		try {
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.FIXPOWERSPOT_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-fixpowerspot.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `fixpowerspot-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.FIXPOWERSPOT_NOHOOK) install(); // (the hooks only observe)
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0, policyRetries = 0, quirkRetries = 0, skipped = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		const snapshotTally = JSON.stringify(tally);
		for (let attempt = 0; ; attempt++) {
			try {
				result = recordScenario(scenario);
				const q = allDisabledQuirk(result.trace);
				if (q < 0) break;
				quirkRetries++;
				tally = JSON.parse(snapshotTally);
				if (attempt >= 14) { result = null; break; }
				const sc = scenario.choices;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 }, sc && q < sc.length ? { choices: sc.slice(0, Math.max(0, q - 1)) } : {});
			} catch (e) {
				tally = JSON.parse(snapshotTally);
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
		fs.writeFileSync(path.join(outDir, `fixpowerspot-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} fixpowerspot seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed, ${quirkRetries} for a state with every move disabled and a bench (${skipped} seeds skipped)`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
