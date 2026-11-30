#!/usr/bin/env node
'use strict';
// Generates battles for "fixallyacc" (the Accuracy event of the status moves whose target is `allies`) and records each on Showdown.
//
// battle-actions.ts 796-801 skips the `Accuracy` event only for a Status move whose target is literally `self`; Howl, Jungle Healing, Life Dew and Lunar Blessing target
// `allies`, so `ModifyAccuracy` and `Accuracy` run on the user, as for Acupressure. Two effects are observable: the `micleberry` volatile (data/items.ts 4107-4119)
// removes itself in `onSourceAccuracy`, and tied `onAnyAccuracy` handlers (No Guard on both Pokemon at one speed) are speed-sorted, which draws.
//
// About a tenth of the battles are plain random play; the rest are scripted openings of one kind each (a pair of choices per decision point, null for a side that is not
// asked; the random policy takes over when the script ends, a script Showdown rejects is repaired with the next candidate or cut to its longest accepted prefix):
//   micle      a Micle Berry holder (half of them with Gluttony) that a faster foe hits into its range (a quarter of its HP, a half with Gluttony) and that then uses
//              Howl, Jungle Healing, Life Dew or Lunar Blessing in the same turn (the volatile ends there; before the fix the engine kept it), or the controls: Acupressure
//              (it ends there too) and a plain self move (it stays)
//   noguard    No Guard on both Pokemon, the same species, level and EVs (one speed), the user of one of the four moves: the tied Accuracy handlers' speed sort draws
// The tally (from Showdown's own methods, observation only) counts the cases each kind reaches, and the run ends with a line saying whether a counter is zero.
// The scaffolding is gen-fixallyacc.js's.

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

	const kinds = [['random', 10], ['micle', 60], ['noguard', 30]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (process.env.FIXALLYACC_KIND) kind = process.env.FIXALLYACC_KIND;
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
	const ON_ALLIES = ['howl', 'junglehealing', 'lifedew', 'lunarblessing'].filter(has);
	// a hit into Micle's range: the foe is faster, the holder takes everything (no HP, no Defence EVs) from a weak move, and the user's own move is the first slot
	const micleDuel = (holderMoves) => {
		duel(false, 100, 100);
		weak(H, 100);
		steady(O, 100, 0);
		O.evs.spe = 252;
		item(H, 'micleberry');
		if (int(2) === 0) ab(H, 'gluttony');
		const lows = attacks.filter(id => mv(id).basePower <= 70);
		set(O, pick(lows), pick(lows), pick(lows), idle());
		set(H, ...holderMoves);
		// the holder is slower for sure: a species pair with the holder's speed under the foe's
		const hs = speStat(dex.species.get(H.species).id, 100, 0);
		if (speStat(dex.species.get(O.species).id, 100, 252) <= hs) species(O, pick(real.filter(id => speStat(id, 100, 252) > hs + 10 && id !== 'ditto')) || O.species);
	};
	const turns = (k) => Array.from({ length: k }, () => hc('move 1', 'move 1'));

	if (kind === 'micle') {
		const n = nextOf('micle');
		const v = n % 12;
		if (v <= 7) {
			// Howl, Jungle Healing, Life Dew, Lunar Blessing, each twice (the second with Gluttony's threshold or not by the draw)
			const m = ON_ALLIES[v % ON_ALLIES.length] || 'howl';
			micleDuel([m, idle(), idle(), idle()]);
		} else if (v <= 9) {
			micleDuel(['acupressure', idle(), idle(), idle()]); // the control: Acupressure ends the volatile as the engine already did
		} else {
			micleDuel([pick(quiet), idle(), idle(), idle()]); // the control: a move on `self` runs no Accuracy event, the volatile stays
		}
		scenario.choices = [full(), ...turns(8)];
	} else {
		const n = nextOf('noguard');
		const m = ON_ALLIES[n % ON_ALLIES.length] || 'howl';
		// one speed: the same species, level, EVs and nature on both sides, No Guard on both
		const sp = pick(real.filter(id => id !== 'ditto'));
		steady(A, 100, 0); steady(B, 100, 0);
		species(A, sp); species(B, sp);
		ab(A, 'noguard'); ab(B, 'noguard');
		set(H, m, idle(), idle(), idle());
		set(O, n % 3 === 0 ? idle() : strike(), idle(), idle(), idle());
		scenario.choices = [full(), ...turns(5)];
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

const ON_ALLIES_IDS = ['howl', 'junglehealing', 'lifedew', 'lunarblessing'];
let tally = null;
function newTally() {
	const per = () => Object.fromEntries(ON_ALLIES_IDS.map(id => [id, 0]));
	return {
		// a Micle Berry volatile on the user of the move, and the move ended it (the fix) or left it (the controls)
		micleEndedByAlliesMove: per(),
		micleEndedByAcupressure: { acupressure: 0 },
		micleKeptBySelfMove: { selfMove: 0 },
		// the Accuracy event on the user of the move, with two No Guard handlers collected at one speed
		noGuardTieOnUser: per(),
	};
}

function install() {
	const c = () => tally;
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const had = t && !!pokemon.volatiles.micleberry;
		const r = useMove.call(this, move, pokemon, options);
		if (t && had) {
			const m = dex.moves.get(id);
			const ended = !pokemon.volatiles.micleberry;
			if (ON_ALLIES_IDS.includes(id)) { if (ended) t.micleEndedByAlliesMove[id]++; }
			else if (id === 'acupressure') { if (ended) t.micleEndedByAcupressure.acupressure++; }
			else if (m.target === 'self' && m.category === 'Status' && !ended) t.micleKeptBySelfMove.selfMove++;
		}
		return r;
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, ...rest) {
		const t = c();
		if (t && eventid === 'Accuracy' && target && target === source && sourceEffect && ON_ALLIES_IDS.includes(sourceEffect.id)) {
			const both = [].concat(...this.sides.map(s => s.active)).filter(p => p && p.hp && p.ability === 'noguard');
			if (both.length === 2 && both[0].getActionSpeed() === both[1].getActionSpeed()) t.noGuardTieOnUser[sourceEffect.id]++;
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
			if (process.env.FIXALLYACC_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		console.error('usage: node gen-fixallyacc.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `fixallyacc-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.FIXALLYACC_NOHOOK) install(); // (the hooks only observe)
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
		fs.writeFileSync(path.join(outDir, `fixallyacc-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} fixallyacc seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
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
