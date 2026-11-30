#!/usr/bin/env node
'use strict';
// Generates battles for "fixwishinstruct" and records each on Showdown: Healing Wish and Lunar Dance landing on a Pokemon whose status is gone but whose statusState is not, and
// Instruct on a Pokemon whose last move is Counter, Mirror Coat or Chilly Reception.
//
// (a) healingwish.condition.onSwap and lunardance.condition.onSwap (data/moves.ts 8373-8381, 10592-10605) heal the switch-in and call `target.clearStatus()`, which returns first when
// the Pokemon has no status (pokemon.ts 1777): the `time` and `startTime` that Rest wrote after a Lum Berry cured the sleep (data/moves.ts 14988-14994) stay in `statusState`.
// (b) Instruct queues the target's last move through `resolveAction(...)[0]` (data/moves.ts 9668): for Counter and Mirror Coat that is the 'beforeTurnMove' action, for Chilly
// Reception the 'priorityChargeMove' action, and no move runs (the v-g fix, PR 94). Chilly Reception's user keeps its last move only when it has no one to switch to, so its
// side is a team of one.
//
// About a tenth of the battles are plain random play; the rest are scripted openings (a pair of choices per decision point, null for a side that is not asked; the random policy
// takes over when the script ends, a script Showdown rejects is repaired with the next candidate or cut to its longest accepted prefix). One opening in twelve each, by the seed's
// place in the run (v = n mod 12):
//   v 0, 2   X (Lum Berry, faster than the foe) is hurt, uses Rest (the Lum cures it), is hurt again, switches to W, which uses Healing Wish and faints; X comes back onto the wish, hurt
//   v 1, 3   the same with Lunar Dance
//   v 4      control: X has no berry and is asleep when it comes back onto the wish (Healing Wish or Lunar Dance)
//   v 5      control: X comes back at full HP and statusless onto Healing Wish (not consumed)
//   v 6      control: X comes back at full HP and statusless onto Lunar Dance, with the PP Rest used (consumed for the PP)
//   v 7      Instruct on a foe whose last move is Counter (the user hit it with a Physical move first)
//   v 8      the same with Mirror Coat (a Special move)
//   v 9, 11  the same with Chilly Reception (the foe's team is one Pokemon, so it does not switch out)
//   v 10     control: the foe's last move is a plain damaging move
// The tally (from Showdown's own methods, observation only) counts the cases reached, and the run ends with a line saying whether a counter is zero.
// The scaffolding is gen-fixpowerspot.js's (itself gen-slice10fix.js's).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { BattleQueue } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-queue'));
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

	const kinds = [['random', 10], ['wishinstruct', 90]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (process.env.FIXWISHINSTRUCT_KIND) kind = process.env.FIXWISHINSTRUCT_KIND;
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

	const n = nextOf('wishinstruct');
	const v = n % 12;
	const aIdx = int(2), bIdx = 1 - aIdx;
	// side `aIdx` is the side of the Pokemon the script is about (X, W: the wish; I: the Instruct user); side `bIdx` has the foe F (T for Instruct)
	const duoRaw = (a, b) => { const p = [null, null]; p[aIdx] = a; p[bIdx] = b; return p; };
	const full = () => { const p = [null, null]; p[aIdx] = 'team 123456'; p[bIdx] = 'team 123456'; return p; };
	const typesOf = (s) => dex.species.get(s.species).types;
	// a move of this category that surely hits (100 or always) and does damage to `target`'s species
	const hitsFor = (target, cat) => {
		const ok = attacks.filter(id => (!cat || mv(id).category === cat) && mv(id).basePower <= 80 && (mv(id).accuracy === true || mv(id).accuracy === 100) && !mv(id).secondary && !mv(id).secondaries &&
			dex.getImmunity(mv(id).type, typesOf(target)) && dex.getEffectiveness(mv(id).type, typesOf(target)) >= 0);
		return ok.length ? pick(ok) : null;
	};
	const idle = () => pick(quiet);
	const fill = (s, ...ids) => { s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4); while (s.moves.length < 4) { const m = idle(); if (!s.moves.includes(m)) s.moves.push(m); } };
	const slotOf = (s, id) => s.moves.indexOf(id) + 1;
	const [A, B] = [scenario.teams[aIdx][0], scenario.teams[bIdx][0]];

	if (v <= 6) {
		// X = A, the wisher W = the second member of A's team, F = B. X is faster than F by a margin.
		const X = A, W = scenario.teams[aIdx][1], F = B;
		const lum = v !== 4;
		const lunar = v === 1 || v === 3 || v === 6 || (v === 4 && int(2) === 0);
		const wishMove = lunar ? 'lunardance' : 'healingwish';
		if (!has('rest') || !has(wishMove) || (lum && !hasIt('lumberry'))) throw new Error('the pool lacks rest, the wish or Lum Berry');
		for (let k = 0; k < 400; k++) {
			const x = pick(real);
			const sx = speStat(x, 100, 252);
			const fs_ = real.filter(f => sx > speStat(f, 70, 0) + 10 && !dex.species.get(f).types.includes('Ghost'));
			if (fs_.length) { X.species = dex.species.get(x).name; F.species = dex.species.get(pick(fs_)).name; break; }
		}
		steady(X, 100, 252); steady(W, 100, 0); steady(F, 70, 0);
		W.species = dex.species.get(pick(real)).name;
		if (lum) item(X, 'lumberry');
		const hit = hitsFor(X, null);
		if (!hit) throw new Error('no attack for F');
		fill(X, 'rest', idle(), idle(), idle());
		fill(W, wishMove, idle(), idle(), idle());
		fill(F, hit, idle(), idle(), idle());
		const hurt = v <= 4; // F keeps attacking while X is in, and X is hurt when it leaves; the controls v 5, v 6 leave it unhurt
		const att = 'move 1', no = 'move 2';
		// turn 1: X idles, F hits it; turn 2: X rests (the Lum cures it) and F hits again (X is faster); turn 3: X goes to W; turn 4: W wishes and faints; X comes in
		scenario.choices = [full(),
			duoRaw('move 2', att),
			duoRaw('move 1', hurt ? att : no),
			duoRaw('switch 2', no),
			duoRaw('move 1', no),
			duoRaw('switch 2', null),
			duoRaw('move 2', no)];
	} else {
		// I = A (Instruct, a Physical and a Special attack, an idle move), T = B (the move whose last use Instruct repeats, then idle moves). The attacks do damage to T.
		const I = A, T = B;
		const move1 = v === 7 ? 'counter' : v === 8 ? 'mirrorcoat' : (v === 9 || v === 11) ? 'chillyreception' : null;
		if (!has('instruct') || (move1 && !has(move1))) throw new Error('the pool lacks instruct or the move');
		I.species = dex.species.get(pick(real)).name; T.species = dex.species.get(pick(real)).name;
		steady(I, 100, 0); steady(T, 70, 0);
		const phys = hitsFor(T, 'Physical'), spec = hitsFor(T, 'Special'), plain = hitsFor(I, null);
		if (!phys || !spec || !plain) throw new Error('no attacks');
		fill(I, 'instruct', phys, spec, idle());
		fill(T, move1 || plain, idle(), idle(), idle());
		if (v === 9 || v === 11) scenario.teams[bIdx] = [T];
		const first = v === 7 ? 'move 2' : v === 8 ? 'move 3' : 'move 4';
		const second = int(3) === 0 ? 'move 1' : 'move 2'; // T's own choice on the turn it is instructed: its move again, or an idle move
		const teams = full();
		if (v === 9 || v === 11) teams[bIdx] = 'team 1';
		scenario.choices = [teams, duoRaw(first, 'move 1'), duoRaw('move 1', second), duoRaw('move 4', 'move 2'), duoRaw('move 4', 'move 3')];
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
		// the Swap event of healingwish and lunardance, by the switch-in's state when it comes in
		wishStatuslessWithState: { healingwish: 0, lunardance: 0 }, // hurt, no status, `time` or `startTime` in statusState (clearStatus returns first)
		wishOnRealStatus: { healingwish: 0, lunardance: 0 },
		wishNotConsumedFullStatusless: { healingwish: 0 }, // full HP, no status: the wish waits (Lunar Dance also needs PP unspent, which the script never leaves)
		wishConsumedForPPOnly: { lunardance: 0 }, // Lunar Dance at full HP and no status, with PP spent
		// the action Instruct queues, by the target's last move
		instruct: { counter: 0, mirrorcoat: 0, chillyreception: 0, plainMove: 0 },
	};
}

function install() {
	const c = () => tally;
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, ...rest) {
		const t = c();
		if (t && eventid === 'Swap' && effect && ['healingwish', 'lunardance'].includes(effect.id) && target && !target.fainted) {
			const id = effect.id;
			const hurt = target.hp < target.maxhp;
			const short = id === 'lunardance' && target.moveSlots.some(ms => ms.pp < ms.maxpp);
			const hasState = target.statusState && (target.statusState.time !== undefined || target.statusState.startTime !== undefined);
			if (target.status) t.wishOnRealStatus[id]++;
			else if (hurt && hasState) t.wishStatuslessWithState[id]++;
			if (id === 'healingwish' && !hurt && !target.status) t.wishNotConsumedFullStatusless[id]++;
			if (id === 'lunardance' && !hurt && !target.status && short) t.wishConsumedForPPOnly.lunardance++;
		}
		return singleEvent.call(this, eventid, effect, state, target, ...rest);
	};
	const prioritize = BattleQueue.prototype.prioritizeAction;
	BattleQueue.prototype.prioritizeAction = function (action, ...rest) {
		const t = c();
		if (t && this.battle.effect && this.battle.effect.id === 'instruct' && action) {
			if (action.choice === 'beforeTurnMove' && action.move && ['counter', 'mirrorcoat'].includes(action.move.id)) t.instruct[action.move.id]++;
			else if (action.choice === 'priorityChargeMove' && action.move && action.move.id === 'chillyreception') t.instruct.chillyreception++;
			else if (action.choice === 'move') t.instruct.plainMove++;
		}
		return prioritize.call(this, action, ...rest);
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
			if (process.env.FIXWISHINSTRUCT_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		console.error('usage: node gen-fixwishinstruct.js <outDir> <count> <poolFile> [firstSeed=7400001]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '7400001', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `fixwishinstruct-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.FIXWISHINSTRUCT_NOHOOK) install(); // (the hooks only observe)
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
		fs.writeFileSync(path.join(outDir, `fixwishinstruct-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} fixwishinstruct seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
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
