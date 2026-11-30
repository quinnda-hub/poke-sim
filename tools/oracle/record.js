#!/usr/bin/env node
'use strict';
// Oracle trace recorder.
//
// Plays one battle on a pinned Pokemon Showdown build and records everything
// another engine needs to reproduce it: the teams, every random draw in order,
// the choices made at each decision point, the legal choices offered, and a
// snapshot of the game state at each decision point.
//
// Usage:
//   node record.js <scenario.json> [out.json]      (stdout when out is omitted)
//
// Scenario:
//   { "format": "gen9ou",
//     "seed": "gen5,0001000200030004",   // Showdown PRNG seed
//     "policySeed": 1,                    // seed for the random-choice policy
//     "maxTurns": 300,
//     "rejectRate": 0.2,                  // optional, default 0: see "Rejected choices" below
//     "teams": [[set, ...], [set, ...]],  // Showdown PokemonSet JSON
//     "choices": [["team 123456", "team 123456"], ["move 1", "switch 2"], ...] }
//
// "choices" is optional. When present it is used first, one pair per decision
// point (null for a side that is not asked); once exhausted, the random policy
// takes over.
//
// Per decision point the trace also holds what the protocol tells the players (trace format v3, traceVersion 2):
// `log`, the omniscient lines Showdown streamed since the previous decision point (with the `|split|` markers; the
// first point's starts at the battle's first line), and `requests`, each side's activeRequest as JSON (null for a side
// with none). The trace's `endLog` holds the lines streamed after the last decision point.
//
// The log is the stream, not battle.log: a server sends `battle.log.slice(sentLogPos)` after each batch of input and never
// resends (sim/battle.ts sendUpdates 3326-3333, which also flushes by itself when more than 500 lines are unsent, 3088), and
// attrLastMove and retargetLastMove edit the last `|move|` or `|-anim|` line in place whenever it was sent (3176-3205, which
// never resets `lastMoveLine`). The recorder collects the `update` chunks that `send` receives, calling sendUpdates at each
// decision point as the stream does. A line streamed before the point and edited since (tags appended, the target
// blanked for `[still]`, or retargeted; anything else throws) is a late edit: the step lists it in `lateEdits`, as
// {line, text} (the line's index in the whole omniscient stream, the edited text), omitted when there is none. The parity
// test does not compare `lateEdits`: the lines as sent are the contract. `Date.now` is stubbed to a constant
// while a battle is recorded, so the `|t:|` lines (sim/battle.ts 194, 2999, the only readers of the clock in sim/) are
// deterministic.
//
// Rejected choices: with `rejectRate` p > 0, at a decision point where a side's request offers a choice that
// Showdown does not accept, the policy submits it with probability p (and again, with probability p, while the updated
// request still offers one), records it in the step's `rejected` list, then chooses from the accepted list as before.
// A rejection draws nothing and changes nothing but the request (the recorder checks both). Its entry holds the
// player, the choice, Showdown's `|error|` line (null for `testfight`, which answers with the request alone) and the
// updated request. The rejection policy has
// a random stream of its own, so the accepted choices of a battle are the same with any rejectRate.
//
// The Showdown checkout is found via $SHOWDOWN_DIR, else <repo>/local/showdown.

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Battle, PRNG } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));

// 2: the per-step `log`, `requests` and `rejected` keys and the trace's `endLog` (trace format v3); 1 had none of them.
const TRACE_VERSION = 2;

// The clock every recorded battle sees (milliseconds), so `|t:|` is 1700000000.
const FIXED_NOW = 1700000000000;

/** A PRNG that records every draw. All Showdown randomness goes through random(). */
class RecordingPRNG extends PRNG {
	constructor(seed, sink) {
		super(seed);
		this.sink = sink;
	}
	random(from, to) {
		const result = super.random(from, to);
		// Normalise to a half-open integer range [lo, hi), matching PRNG.random:
		//   random()      -> real in [0,1): recorded as lo=0, hi=0 (not expected in battles)
		//   random(n)     -> [0, n)
		//   random(m, n)  -> [m, n)
		let lo = 0, hi = 0;
		if (from !== undefined) {
			const f = Math.floor(from);
			if (!to) { hi = f; } else { lo = f; hi = Math.floor(to); }
		}
		this.sink.push([lo, hi, result]);
		return result;
	}
}

/** Small deterministic generator for the choice policy (independent of the battle's PRNG). */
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

/**
 * Legal choice strings for one side: the choices Showdown's `Side.choose` accepts, which is not always what the
 * request shows. The request hides a trap that `tryTrap(true)` made (Shadow Tag, Arena Trap, Magnet Pull: it
 * shows `maybeTrapped`, pokemon.ts 1149-1153, yet `chooseSwitch` rejects the switch, side.ts 996) and a disable
 * that was made hidden (Imprison: `disabled: 'hidden'` shows the move as enabled, pokemon.ts 1046-1047, yet
 * `chooseMove` rejects it, side.ts 740-755, because it reads `getMoves()` unrestricted). So trapping and disabling
 * are read from the Pokemon objects (`trapped` and a move slot's `disabled`, truthy when `'hidden'`), and the
 * request gives the rest. During a Revival Blessing revive request the choices are the fainted party members
 * (side.ts 943-945, 976-987), not the live ones.
 * When every slot is disabled (hidden ones included) or out of PP, `getMoves()` is empty and `chooseMove` turns any
 * `move N` of the request into Struggle (side.ts 719-728), however the request showed the slots.
 */
function legalChoices(side, opts) {
	return choicesOf(side, opts, false);
}

/**
 * What the request alone offers a client (the choices `legalChoices` would list if the Pokemon objects hid nothing):
 * a move slot is offered when the request shows it enabled, a switch unless the request says `trapped`. The accepted
 * choices are a subset; the difference is the choices Showdown rejects with an update (see `rejectable`).
 */
function offeredChoices(side, opts) {
	return choicesOf(side, opts, true);
}

/** Every move slot disabled (hidden ones included) or out of PP: `chooseMove` turns any `move N` into Struggle. */
function allMovesBlocked(request, mon) {
	const active = request.active[0];
	const unlocked = active.moves.every(m => m.disabled !== undefined) && !(active.moves.length === 1 && active.moves[0].id === 'struggle');
	return unlocked && !!mon && mon.moveSlots.length === active.moves.length && mon.moveSlots.every(sl => sl.disabled || sl.pp <= 0);
}

function choicesOf(side, opts, requestOnly) {
	const request = side.activeRequest;
	if (!request || request.wait) return [];
	if (request.teamPreview) return ['team'];
	const mons = request.side.pokemon;
	const switches = [];
	for (let i = 0; i < mons.length; i++) {
		if (mons[i].active) continue;
		if (mons[i].condition.endsWith(' fnt')) continue;
		switches.push(`switch ${i + 1}`);
	}
	if (request.forceSwitch) {
		if (!request.forceSwitch[0]) return [];
		const mon = side.active[0];
		if (mon && side.slotConditions[mon.position]['revivalblessing']) {
			// chooseSwitch with the slot condition: a fainted Pokemon only ("You have to pass to a fainted Pokémon")
			const revives = [];
			for (let i = 0; i < mons.length; i++) {
				if (mons[i].condition.endsWith(' fnt')) revives.push(`switch ${i + 1}`);
			}
			return revives;
		}
		return switches;
	}
	const active = request.active[0];
	const mon = side.active[0];
	const out = [];
	const trapped = requestOnly ? !!active.trapped : (!!active.trapped || !!(mon && mon.trapped));
	if (!requestOnly && allMovesBlocked(request, mon)) {
		active.moves.forEach((m, i) => {
			out.push(`move ${i + 1}`);
			if (opts.tera && active.canTerastallize) out.push(`move ${i + 1} terastallize`);
		});
		// chooseSwitch reads no move's disable, only the trap (side.ts 926-1000)
		if (!trapped) out.push(...switches);
		return out;
	}
	active.moves.forEach((m, i) => {
		if (m.disabled) return;
		if (m.pp !== undefined && m.pp <= 0) return;
		// an unlocked request lists every move slot, in order, with a `disabled` field; a locked one or Struggle
		// does not, and chooseMove returns before the disabled check for a lock
		const slot = mon && mon.moveSlots.length === active.moves.length ? mon.moveSlots[i] : undefined;
		if (!requestOnly && m.disabled !== undefined && slot && slot.id === m.id && slot.disabled) return;
		out.push(`move ${i + 1}`);
		if (opts.tera && active.canTerastallize) out.push(`move ${i + 1} terastallize`);
	});
	if (!trapped) out.push(...switches);
	return out;
}

/**
 * The choices Showdown rejects although the request offers them, each answered with an updated request
 * (`emitChoiceError` with an `update`, side.ts 529-539, which also sends `|error|[Unavailable choice] ...`; `testfight`
 * answers with the request only, side.ts 719-729):
 *  - `switch N` out of a hidden trap (`Pokemon.trapped` set but the request shows only `maybeTrapped`, side.ts 996-1004);
 *  - a move slot the request shows enabled but whose slot is disabled `'hidden'` (Imprison, side.ts 740-770), with or
 *    without `terastallize`;
 *  - `testfight`, the client's probe of a `maybeLocked` Pokemon, once per decision point and side.
 * Returns [{ kind, choice }].
 */
function rejectable(side, opts, legal, probed) {
	const request = side.activeRequest;
	if (!request || request.wait || request.teamPreview || request.forceSwitch || !request.active) return [];
	const mon = side.active[0];
	const out = offeredChoices(side, opts)
		.filter(c => !legal.includes(c))
		.map(c => ({ kind: c.startsWith('switch') ? 'trapped-switch' : 'disabled-move', choice: c }));
	const active = request.active[0];
	const unlocked = active.moves.every(m => m.disabled !== undefined) && !(active.moves.length === 1 && active.moves[0].id === 'struggle');
	if (!probed && mon && mon.maybeLocked && unlocked && !allMovesBlocked(request, mon)) out.push({ kind: 'testfight', choice: 'testfight' });
	return out;
}

function snapshotPokemon(p, origIndex) {
	const volatiles = {};
	for (const id of Object.keys(p.volatiles).sort()) {
		const v = p.volatiles[id];
		const entry = {};
		for (const k of ['duration', 'time', 'startTime', 'counter', 'layers', 'hp', 'move', 'stage']) {
			if (v[k] !== undefined) entry[k] = v[k];
		}
		volatiles[id] = entry;
	}
	const statusState = {};
	for (const k of ['duration', 'time', 'startTime', 'stage', 'counter']) {
		if (p.statusState[k] !== undefined) statusState[k] = p.statusState[k];
	}
	return {
		orig: origIndex,
		species: p.species.id,
		level: p.level,
		gender: p.gender,
		hp: p.hp,
		maxhp: p.maxhp,
		status: p.status,
		statusState,
		fainted: p.fainted,
		active: p.isActive,
		stats: { ...p.storedStats },
		boosts: { ...p.boosts },
		speed: p.speed,
		types: p.getTypes(),
		teraType: p.teraType,
		terastallized: p.terastallized || '',
		ability: p.ability,
		item: p.item,
		moves: p.moveSlots.map(m => ({ id: m.id, pp: m.pp, maxpp: m.maxpp, disabled: !!m.disabled })),
		volatiles,
	};
}

function conditionMap(conds) {
	const out = {};
	for (const id of Object.keys(conds).sort()) {
		const c = conds[id];
		const entry = {};
		for (const k of ['duration', 'layers']) if (c[k] !== undefined) entry[k] = c[k];
		out[id] = entry;
	}
	return out;
}

function snapshot(battle, origOf) {
	return {
		turn: battle.turn,
		request: battle.requestState,
		ended: battle.ended,
		winner: battle.ended ? (battle.winner ? battle.sides.find(s => s.name === battle.winner).id : 'tie') : null,
		field: {
			weather: battle.field.weather,
			weatherDuration: battle.field.weatherState.duration ?? null,
			terrain: battle.field.terrain,
			terrainDuration: battle.field.terrainState.duration ?? null,
			pseudoWeather: conditionMap(battle.field.pseudoWeather),
		},
		// Pokemon are listed in Showdown's current slot order (the order `switch N` indexes).
		sides: battle.sides.map(s => ({
			id: s.id,
			pokemonLeft: s.pokemonLeft,
			sideConditions: conditionMap(s.sideConditions),
			pokemon: s.pokemon.map(p => snapshotPokemon(p, origOf.get(p))),
		})),
	};
}

// A team may give a Pokemon at most 510 EVs in all, 252 in one stat, as the
// gen9ou validator requires. Sets recorded before 2026-11-29 often exceed the
// total: Showdown's Battle does not validate, so they replay, but no real team
// has them. From then on record() refuses such a set, and generators bring
// their spreads within the cap with capEvs.

const EV_TOTAL = 510, EV_STAT = 252;

// Scales a spread down in proportion until it totals at most 510, keeping each
// value a multiple of 4. Draws nothing, so the rest of a generated team is
// unchanged. Returns the same object.
function capEvs(evs) {
	const total = Object.values(evs).reduce((a, b) => a + b, 0);
	if (total > EV_TOTAL) for (const s of Object.keys(evs)) evs[s] = Math.floor(evs[s] * EV_TOTAL / total / 4) * 4;
	return evs;
}

function checkEvs(teams) {
	teams.forEach((team, t) => team.forEach((set, i) => {
		const evs = Object.values(set.evs || {});
		const total = evs.reduce((a, b) => a + b, 0);
		if (total > EV_TOTAL || evs.some(e => e < 0 || e > EV_STAT))
			throw new Error(`team ${t + 1}, set ${i + 1} (${set.species}): EVs ${JSON.stringify(set.evs)} exceed ${EV_STAT} per stat or ${EV_TOTAL} in all; see capEvs`);
	}));
}

const clone = (x) => (x === null || x === undefined ? null : JSON.parse(JSON.stringify(x)));

function record(scenario, hooks) {
	const realNow = Date.now;
	Date.now = () => FIXED_NOW;
	try {
		return recordBattle(scenario, hooks);
	} finally {
		Date.now = realNow;
	}
}

function recordBattle(scenario, hooks) {
	checkEvs(scenario.teams);
	const draws = [];
	const prng = new RecordingPRNG(scenario.seed, draws);
	// `send` receives what a server would pass on: `sideupdate` carries a side's requests and errors (side.ts 523-539)
	// and `update` the log lines it streams (battle.ts sendUpdates), which are what the trace's logs hold
	const sent = [];
	const known = [];
	let pending = [];
	const battle = new Battle({
		formatid: scenario.format,
		prng,
		send: (type, data) => {
			if (type === 'sideupdate') sent.push(data);
			else if (type === 'update') for (const line of data) { known.push(line); pending.push(line); }
		},
	});
	const policy = mulberry32(scenario.policySeed ?? 1);
	// tera: offer `move N terastallize` choices. teraChance (optional, with tera): the policy picks among the other choices
	// uniformly, then takes a move's Tera variant with this probability, so a side terastallizes at varied turns rather than
	// almost always on the first. Without teraChance the pick is uniform over every legal choice.
	const opts = { tera: !!scenario.tera, teraChance: scenario.teraChance };
	const maxTurns = scenario.maxTurns ?? 300;
	const rejectRate = scenario.rejectRate ?? 0;
	// the rejection policy's own stream, so that the accepted choices do not depend on rejectRate
	const rejectPolicy = mulberry32(((scenario.policySeed ?? 1) ^ 0x5bd1e995) >>> 0);
	const scripted = (scenario.choices || []).slice();

	battle.setPlayer('p1', { name: 'P1', team: scenario.teams[0] });
	battle.setPlayer('p2', { name: 'P2', team: scenario.teams[1] });

	const origOf = new Map();
	for (const side of battle.sides) side.pokemon.forEach((p, i) => origOf.set(p, i));

	// Each step: the draws consumed since the previous decision point, then the
	// state at this decision point, the legal choices, and the choices taken.
	const steps = [];
	let drawCursor = 0;
	let truncated = false;

	const pickTeam = (side) => {
		const n = side.pokemon.length;
		const order = Array.from({ length: n }, (_, i) => i + 1);
		for (let i = n - 1; i > 0; i--) {
			const j = Math.floor(policy() * (i + 1));
			[order[i], order[j]] = [order[j], order[i]];
		}
		return `team ${order.join('')}`;
	};

	const pick = (list) => {
		if (opts.teraChance === undefined) return list[Math.floor(policy() * list.length)];
		const plain = list.filter(c => !c.endsWith(' terastallize'));
		const c = plain[Math.floor(policy() * plain.length)];
		const tera = `${c} terastallize`;
		return list.includes(tera) && policy() < opts.teraChance ? tera : c;
	};

	// The omniscient stream. `known[i]` is what line i last was to the recorder: as streamed, then as late-edited (battle.log[i] now).
	/** Whether `now` is the streamed line `prev` after attrLastMove or retargetLastMove (battle.ts 3182-3205). */
	const isMoveLineEdit = (prev, now) => {
		const p = prev.split('|');
		const n = now.split('|');
		if (p[1] !== n[1] || (p[1] !== 'move' && p[1] !== '-anim') || p[2] !== n[2] || p[3] !== n[3]) return false;
		if (now.startsWith(prev + '|')) return true;
		const ptags = p.slice(5);
		const ntags = n.slice(5);
		return n.length >= 5 && ptags.length <= ntags.length && ptags.every((t, i) => t === ntags[i]);
	};
	/** The stream since the previous call: the lines, and the late edits (edits made since then to lines sent before). */
	const takeLog = () => {
		const late = [];
		if (battle.log.length < known.length) throw new Error(`the battle log lost lines behind the last decision point (${known.length} streamed, ${battle.log.length} now)`);
		for (let i = 0; i < known.length; i++) {
			if (battle.log[i] === known[i]) continue;
			if (!isMoveLineEdit(known[i], battle.log[i])) {
				throw new Error(`the battle log changed behind the last decision point (line ${i}: ${JSON.stringify(known[i])} -> ${JSON.stringify(battle.log[i])})`);
			}
			late.push({ line: i, text: battle.log[i] });
			known[i] = battle.log[i];
		}
		battle.sendUpdates(); // what a server does after each batch of input (battle-stream.ts 46)
		if (known.length !== battle.log.length) throw new Error(`streamed ${known.length} lines of ${battle.log.length}`);
		const lines = pending;
		pending = [];
		return { lines, late };
	};
	/** Attach the late edits of a takeLog to the step that was being played. */
	const attachLate = (late) => {
		if (late.length === 0) return;
		if (steps.length === 0) throw new Error(`a late edit before the first decision point: ${JSON.stringify(late)}`);
		steps[steps.length - 1].lateEdits = late;
	};

	/** Submit a choice Showdown rejects; the entry for the step's `rejected` list. */
	const submitRejected = (side, choice) => {
		const before = JSON.stringify(snapshot(battle, origOf));
		const nDraws = draws.length;
		sent.length = 0;
		const accepted = battle.choose(side.id, choice);
		if (accepted) throw new Error(`Showdown accepted ${side.id} "${choice}", which the recorder meant to be rejected`);
		if (draws.length !== nDraws) throw new Error(`a rejected choice drew: ${side.id} "${choice}"`);
		if (JSON.stringify(snapshot(battle, origOf)) !== before) throw new Error(`a rejected choice changed the state: ${side.id} "${choice}"`);
		// Showdown answers with the `|error|` line (none for testfight) and the updated request, to this side only
		const lines = sent.map(d => {
			const nl = d.indexOf('\n');
			if (d.slice(0, nl) !== side.id) throw new Error(`sideupdate for ${d.slice(0, nl)} while rejecting ${side.id}'s choice`);
			return d.slice(nl + 1);
		});
		const requestLine = `|request|${JSON.stringify(side.activeRequest)}`;
		if (lines.length === 0 || lines[lines.length - 1] !== requestLine || lines.length > 2 || (lines.length === 2 && !lines[0].startsWith('|error|'))) {
			throw new Error(`unexpected sideupdate answering ${side.id} "${choice}": ${JSON.stringify(lines)}`);
		}
		const error = lines.length === 2 ? lines[0] : null;
		return { player: side.id, choice, error, request: clone(side.activeRequest) };
	};

	while (!battle.ended) {
		if (battle.turn > maxTurns) { truncated = true; break; }
		const newDraws = draws.slice(drawCursor);
		drawCursor = draws.length;
		const state = snapshot(battle, origOf);
		const { lines: log, late } = takeLog();
		attachLate(late);
		const requests = battle.sides.map(s => clone(s.activeRequest));
		const legal = battle.sides.map(s => legalChoices(s, opts));
		const script = scripted.shift();
		const chosen = battle.sides.map((s, i) => {
			if (legal[i].length === 0) return null;
			if (script && script[i]) return script[i];
			if (legal[i][0] === 'team') return pickTeam(s);
			return pick(legal[i]);
		});
		const rejected = [];
		const step = { draws: newDraws, state, legal, chosen, log, requests };
		steps.push(step);
		battle.sides.forEach((s, i) => {
			if (chosen[i] === null) return;
			if (rejectRate > 0) {
				let probed = false;
				for (;;) {
					const candidates = rejectable(s, opts, legal[i], probed);
					if (candidates.length === 0 || rejectPolicy() >= rejectRate) break;
					const c = candidates[Math.floor(rejectPolicy() * candidates.length)];
					if (c.kind === 'testfight') probed = true;
					rejected.push(submitRejected(s, c.choice));
				}
			}
			if (!battle.choose(s.id, chosen[i])) {
				throw new Error(`Showdown rejected ${s.id} "${chosen[i]}": ${s.choice.error}`);
			}
		});
		if (rejected.length > 0) step.rejected = rejected;
	}
	const { lines: endLog, late: endLate } = takeLog();
	attachLate(endLate);

	if (hooks && hooks.onEnd) hooks.onEnd(battle);

	return {
		traceVersion: TRACE_VERSION,
		showdownVersion: require(path.join(SHOWDOWN_DIR, 'package.json')).version,
		format: scenario.format,
		seed: scenario.seed,
		policySeed: scenario.policySeed ?? 1,
		// Present (true) only when the policy was offered `move N terastallize` choices; older traces never were.
		...(opts.tera ? { tera: true } : {}),
		teams: scenario.teams,
		steps,
		truncated,
		// The log after the last decision point.
		endLog,
		// Draws after the last decision point, and the final state.
		finalDraws: draws.slice(drawCursor),
		final: snapshot(battle, origOf),
	};
}

module.exports = { record, capEvs };
// record(scenario, hooks): hooks.onEnd(battle) is called with the finished Battle (for its log), before
// the trace is returned. Optional; the trace is the same with or without it.

if (require.main === module) {
	const [scenarioPath, outPath] = process.argv.slice(2);
	if (!scenarioPath) {
		console.error('usage: node record.js <scenario.json> [out.json]');
		process.exit(2);
	}
	const scenario = JSON.parse(fs.readFileSync(scenarioPath, 'utf8'));
	const trace = JSON.stringify(record(scenario));
	if (outPath) fs.writeFileSync(outPath, trace); else process.stdout.write(trace + '\n');
}
