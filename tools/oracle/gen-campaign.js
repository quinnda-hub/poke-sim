#!/usr/bin/env node
'use strict';
// Generates battles for the "random-team campaign" and records each on Showdown.
//
// The campaign (docs/roadmap.md, "A broad random-team campaign") plays random legal teams across the whole Gen 9 dex, to find the
// combinations that no slice's generator designed. The teams do not come from the engine's pool: they come from Showdown's own idea
// of a legal team, so a species, move, ability or item that the engine does not accept makes the parity test fail with `teams`. That
// failure is a finding, and the generator tallies every such entry. The pool file is only copied into the side files (the parity
// test needs them) and used to count what the engine lacks.
//
// Each side's team is drawn independently from one of three sources (so the sources also meet each other):
//   about 60%  whole-dex random legal sets. Species uniform over the species that Showdown's `[Gen 9] Anything Goes` validates (not
//              battle-only formes); ability from the species'; 1 to 4 distinct moves (mostly 4) from its full Gen 9 learnset,
//              prevolutions included; item uniform over the Gen 9 items; a random nature, EVs (each at most 252, total at most 510) and
//              IVs (mostly 31); level 100 or, for about 1 set in 5, uniform up to 100 from the species' evolution level; a Tera type
//              uniform over the 18 types and Stellar. The species include the cosmetic formes that `Dex.species.get` builds (Sawsbuck-Summer, ...).
//              A species that is only obtainable from events takes its set from one of its events (the validator's own table): the event's
//              level, shininess, gender, nature, IVs and ability, and its moves (each kept with probability 3/4) with the rest from the learnset.
//              A set the validator rejects is resampled (bounded), then the species is.
//   about 25%  Showdown's own `[Gen 9] Random Battle` team generator, used as generated.
//   about 15%  Showdown's own `[Gen 9] Battle Factory` team generator, used as generated.
// Battles are recorded as `gen9ou` with Tera choices offered (`tera: true`, a `teraChance` of 0.1-0.5) and a random policy.
//
// Workarounds, ported from gen-slice10z.js (a seed that cannot be recorded without a quirk is skipped here; the parity test never skips):
//   - a switch that the policy chose and Showdown refuses: recorded again with another policy seed (+7919);
//   - record.js lists no switch when every move slot is disabled, though Showdown accepts one: recorded again, another policy seed;
//   - a Metal Burst or Comeuppance hit into a Substitute that leaves fractional HP (the owner's recorded exception): another policy seed.
//
// Usage: node gen-campaign.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/record/campaign-pool.json`.
// Output: <outDir>/campaign-<seed>.json and campaign-{moves,species,abilities,items}.json (copies of the pool). Each seed is
// independent (its teams, battle seed and policy seed derive from the seed alone), so any split of the seeds into shards gives the
// same files. The tally goes to stderr; its last line is `CAMPAIGN_TALLY {json}`, which `--merge` (below) sums over shards.
//
// Merge shard tallies: node gen-campaign.js --merge <stderr file>...

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, toID } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { BattleActions } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-actions'));
const { Teams } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'teams'));
const { TeamValidator } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'team-validator'));
const { record } = require('./record.js');

const dex = Dex.mod('gen9');
const STATS = ['hp', 'atk', 'def', 'spa', 'spd', 'spe'];
const NATURES = dex.natures.all().map(n => n.name);
const TYPES = ['Normal', 'Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Fighting', 'Poison', 'Ground', 'Flying', 'Psychic', 'Bug', 'Rock',
	'Ghost', 'Dragon', 'Dark', 'Steel', 'Fairy', 'Stellar'];
// The set's name (its files are <set>-<seed>.json and <set>-{moves,...}.json) and the recorder's rejectRate. gen-view0.js changes both.
// `transform(scenario, seed, tally)`, when set, may edit a scenario's teams before they are checked and recorded (gen-viewb.js puts targeted sets in).
// `makeScenario`, when set, replaces the scenario builder (seed, tally) -> scenario, `sources` included: gen-viewf.js builds its teams itself.
const config = { set: 'campaign', rejectRate: 0, transform: null, makeScenario: null };
const SPECIES_ATTEMPTS = 25, SET_ATTEMPTS = 6, POLICY_ATTEMPTS = 15;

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

// ---------------------------------------------------------------------------
// The whole-dex source

const validator = TeamValidator.get('gen9anythinggoes');
// Species the generator may draw: in Gen 9 (no isNonstandard) and not battle-only (Showdown sets those formes itself), the cosmetic formes
// that `Dex.species.get` builds from a base species included (Sawsbuck-Summer, Florges-Blue, ...: `all()` lacks them, dex-species.ts 464-484). The
// validator decides the rest: a species it rejects on every try is dropped for that draw.
const SPECIES = (() => {
	const out = dex.species.all().filter(s => s.exists && !s.isNonstandard && !s.battleOnly);
	const have = new Set(out.map(s => s.id));
	for (const base of dex.species.all().filter(s => s.exists && !s.isNonstandard && !s.battleOnly)) {
		for (const name of base.cosmeticFormes || []) {
			const forme = dex.species.get(name);
			if (forme.exists && !forme.isNonstandard && !forme.battleOnly && !have.has(forme.id)) { have.add(forme.id); out.push(forme); }
		}
	}
	return out;
})();
const ITEMS = dex.items.all().filter(i => i.exists && !i.isNonstandard);
const learnCache = new Map();
// every move that has a Gen 9 source in the species' learnset or a prevolution's (this equals what the validator accepts on a
// one-move set, checked for several species). A cosmetic forme learns what its base species does.
function learnable(species) {
	let r = learnCache.get(species.id);
	if (r) return r;
	if (species.isCosmeticForme && species.baseSpecies !== species.name) {
		r = learnable(dex.species.get(species.baseSpecies));
		learnCache.set(species.id, r);
		return r;
	}
	const out = new Set();
	for (let s = species; s && s.exists; s = s.prevo ? dex.species.get(s.prevo) : null) {
		const l = dex.species.getLearnsetData(s.id).learnset || {};
		for (const m of Object.keys(l)) if (l[m].some(src => src[0] === '9')) out.add(m);
	}
	// a forme that has no learnset of its own learns what its base species does
	if (out.size === 0 && species.baseSpecies !== species.name) for (const m of learnable(dex.species.get(species.baseSpecies))) out.add(m);
	r = [...out].sort();
	learnCache.set(species.id, r);
	return r;
}
function minLevel(species) {
	let lv = 1;
	for (let s = species; s && s.exists; s = s.prevo ? dex.species.get(s.prevo) : null) if (s.evoLevel) lv = Math.max(lv, s.evoLevel);
	return lv;
}
// The events of a species that is only obtainable from events (the validator's own table, team-validator.ts 503-519: a forme without its own events
// takes its base species', an evolution its prevolution's), or null
function eventsOf(species) {
	try {
		const r = validator.getEventOnlyData(species);
		return r && r.eventData.length ? r : null;
	} catch (e) {
		return null;
	}
}

function wholeDexSet(rnd, tally) {
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	for (let sp = 0; sp < SPECIES_ATTEMPTS; sp++) {
		const species = pick(SPECIES);
		const pool = learnable(species);
		const events = eventsOf(species);
		for (let attempt = 0; attempt < SET_ATTEMPTS; attempt++) {
			const set = { name: '', species: species.name };
			// a species that is only obtainable from events takes its set from one of them: the event's level, shininess, gender, nature, IVs, ability and moves
			// (the moves each kept with probability 3/4, the rest from the learnset), which the validator then checks
			const event = events ? pick(events.eventData) : null;
			const abilities = [...new Set(Object.values(species.abilities))];
			set.ability = event && event.abilities && event.abilities.length && int(4) !== 0 ? pick(event.abilities) : pick(abilities);
			const moves = new Set();
			if (species.requiredMove) moves.add(toID(species.requiredMove));
			const want = int(5) === 0 ? 1 + int(3) : 4;
			if (event) for (const m of event.moves || []) if (moves.size < want && int(4) !== 0 && dex.moves.get(m).exists) moves.add(toID(m));
			while (moves.size < Math.min(want, Math.max(pool.length, moves.size))) moves.add(pick(pool));
			set.moves = [...moves];
			const required = species.requiredItems && species.requiredItems.map(n => dex.items.get(n)).filter(i => !i.isNonstandard);
			set.item = required && required.length ? pick(required).name : pick(ITEMS).name;
			set.nature = event && event.nature ? event.nature : pick(NATURES);
			const evs = {};
			let left = 510;
			const order = STATS.slice();
			for (let i = order.length - 1; i > 0; i--) { const j = int(i + 1); [order[i], order[j]] = [order[j], order[i]]; }
			const arbitrary = int(10) === 0;
			for (const s of order) {
				const cap = Math.min(252, left);
				let ev = int(4) === 0 ? 0 : arbitrary ? int(cap + 1) : Math.min(cap, int(64) * 4);
				ev = Math.min(ev, cap);
				evs[s] = ev;
				left -= ev;
			}
			if (STATS.every(s => evs[s] === 0)) evs[pick(STATS)] = 4;
			set.evs = evs;
			const ivs = {};
			const randomIvs = !event && int(6) === 0;
			for (const s of STATS) ivs[s] = randomIvs && int(2) === 0 ? int(32) : 31;
			if (event && event.ivs) for (const s of Object.keys(event.ivs)) ivs[s] = event.ivs[s];
			set.ivs = ivs;
			const floor = Math.max(minLevel(species), event && event.level ? event.level : 1);
			set.level = event ? (int(3) === 0 ? floor + int(101 - floor) : floor) : int(5) === 0 ? floor + int(101 - floor) : 100;
			set.teraType = species.requiredTeraType || pick(TYPES);
			if (event && event.shiny) set.shiny = true;
			if (event && event.gender) set.gender = event.gender;
			else if (species.gender) { if (int(2) === 0) set.gender = species.gender; } else { const g = int(3); if (g < 2) set.gender = g === 0 ? 'M' : 'F'; }
			let problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {});
			if (problems && problems.some(p => /perfect IVs/.test(p))) {
				// a legendary needs three perfect IVs: make three stats 31 and check again
				tally.ivRepairs++;
				const s3 = STATS.slice().sort(() => rnd() - 0.5).slice(0, 3);
				for (const s of s3) set.ivs[s] = 31;
				problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {});
			}
			const tt = problems && problems.map(p => /Terastal type needs to be (\w+)/.exec(p)).find(Boolean);
			if (tt) {
				// a forced Tera type: set it and check again
				set.teraType = tt[1];
				problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {});
			}
			if (events) tally.eventAttempts++;
			if (!problems) {
				tally.setsValid++;
				tally.setAttempts += attempt + 1;
				if (attempt > 0 || sp > 0) tally.resampledSets++;
				if (events) { tally.eventSets++; tally.eventBySpecies[species.name] = (tally.eventBySpecies[species.name] || 0) + 1; }
				if (species.isCosmeticForme) tally.cosmeticSets++;
				return set;
			}
			tally.validatorRejects++;
			const why = problems[0].replace(species.name, 'X').replace(/\d+/g, 'N').replace(/'s move [^ ]+( [^ ]+)* is learned/, "'s move Y is learned").slice(0, 70);
			tally.rejectReasons[why] = (tally.rejectReasons[why] || 0) + 1;
		}
		tally.speciesDropped++;
		tally.droppedSpecies[species.name] = (tally.droppedSpecies[species.name] || 0) + 1;
	}
	throw new Error('no legal whole-dex set found');
}

// ---------------------------------------------------------------------------
// Teams

function side(seed, i, tally) {
	const rnd = mulberry32(seed * 2654435761 + 7001 + (i + 1) * 104729);
	const u = rnd();
	const source = u < 0.60 ? 'whole' : u < 0.85 ? 'random' : 'factory';
	tally.sources[source]++;
	if (source === 'whole') return { source, team: Array.from({ length: 6 }, () => wholeDexSet(rnd, tally)) };
	const format = source === 'random' ? 'gen9randombattle' : 'gen9battlefactory';
	for (let k = 0; k < 10; k++) {
		const prngSeed = Array.from({ length: 4 }, () => Math.floor(rnd() * 65536));
		try {
			const gen = Teams.getGenerator(format, prngSeed);
			const team = gen.getTeam();
			if (team.length !== 6) throw new Error(`team of ${team.length}`);
			if (source === 'factory') tally.factoryTiers[gen.factoryTier] = (tally.factoryTiers[gen.factoryTier] || 0) + 1;
			return { source, team };
		} catch (e) {
			tally.teamGeneratorErrors++;
			console.error(`seed ${seed} side ${i} ${format}: ${e.message}`);
		}
	}
	throw new Error(`no ${format} team`);
}

function makeScenario(seed, tally) {
	const rnd = mulberry32(seed * 2654435761 + 100003);
	const hex = (n) => n.toString(16).padStart(4, '0');
	const battleSeed = `gen5,${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}`;
	const teamCount0 = tally.setsValid;
	void teamCount0;
	const sides = [side(seed, 0, tally), side(seed, 1, tally)];
	return {
		format: 'gen9ou',
		seed: battleSeed,
		policySeed: seed,
		tera: true,
		teraChance: 0.1 + rnd() * 0.4,
		maxTurns: 300,
		...(config.rejectRate > 0 ? { rejectRate: config.rejectRate } : {}),
		teams: [sides[0].team, sides[1].team],
		sources: [sides[0].source, sides[1].source],
	};
}

// ---------------------------------------------------------------------------
// Recording, with the quirks of gen-slice10z.js

// record.js lists no switch when every move slot is disabled (its early `return out` in the all-disabled branch), though chooseSwitch
// accepts one; and a chosen choice outside the legal list (a locked move's `terastallize`) is not replayable either
function allDisabledQuirk(trace) {
	for (let k = 0; k < trace.steps.length; k++) {
		const st = trace.steps[k];
		for (let i = 0; i < 2; i++) if (st.chosen[i] !== null && st.legal[i].length > 0 && st.legal[i][0] !== 'team' && !st.legal[i].includes(st.chosen[i])) return k;
		for (let i = 0; i < 2; i++) {
			const sd = st.state.sides[i];
			const legal = st.legal[i];
			if (!legal.includes('move 2') || legal.some(c => c.startsWith('switch'))) continue;
			const active = sd.pokemon[0];
			const bench = sd.pokemon.some(p => !p.active && !p.fainted);
			if (bench && active.moves.length > 1 && active.moves.every(m => m.disabled || m.pp <= 0)) return k;
		}
	}
	return -1;
}

// A Metal Burst or Comeuppance hit into a Substitute that leaves fractional HP: Showdown subtracts a float from the Substitute's HP
let fractional = false;
function installFractionalGuard() {
	const hpOf = (p) => p && p.volatiles && p.volatiles.substitute && p.volatiles.substitute.hp;
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const r = useMove.call(this, move, pokemon, options);
		for (const sd of this.battle.sides) for (const p of sd.pokemon) { const h = hpOf(p); if (typeof h === 'number' && !Number.isInteger(h)) fractional = true; }
		return r;
	};
}

// Records the scenario, re-recording with another policy seed on a quirk. Returns { trace } or { skipped: cause }.
function recordSeed(scenario, tally) {
	let cause = 'none';
	for (let attempt = 0; attempt < POLICY_ATTEMPTS; attempt++) {
		const sc = Object.assign({}, scenario, { policySeed: scenario.policySeed + 7919 * attempt, teams: JSON.parse(JSON.stringify(scenario.teams)) });
		fractional = false;
		let trace;
		try {
			trace = record(sc);
		} catch (e) {
			const m = /^Showdown rejected/.test(e.message);
			cause = m ? 'rejected' : 'crash';
			if (!m) { tally.crashMessages[e.message.slice(0, 120)] = (tally.crashMessages[e.message.slice(0, 120)] || 0) + 1; }
			tally.rerecords[cause] = (tally.rerecords[cause] || 0) + 1;
			continue;
		}
		if (fractional) { cause = 'fractional'; tally.rerecords.fractional = (tally.rerecords.fractional || 0) + 1; continue; }
		if (allDisabledQuirk(trace) >= 0) { cause = 'allDisabled'; tally.rerecords.allDisabled = (tally.rerecords.allDisabled || 0) + 1; continue; }
		return { trace, attempts: attempt + 1 };
	}
	return { skipped: cause };
}

// ---------------------------------------------------------------------------
// Tally

function newTally() {
	return {
		seeds: 0, written: 0, truncated: 0, steps: 0, turns: 0,
		sources: { whole: 0, random: 0, factory: 0 }, factoryTiers: {},
		teamGeneratorErrors: 0,
		setsValid: 0, eventSets: 0, eventAttempts: 0, eventBySpecies: {}, cosmeticSets: 0, setAttempts: 0, resampledSets: 0, validatorRejects: 0, speciesDropped: 0, ivRepairs: 0,
		rejectReasons: {}, droppedSpecies: {},
		rerecords: {}, skipped: {}, crashMessages: {},
		seen: { species: [], moves: [], abilities: [], items: [] },
		missing: { species: {}, moves: {}, abilities: {}, items: {} },
		missingEntries: { species: 0, moves: 0, abilities: 0, items: 0 },
		teamsWithMissing: 0,
	};
}

function sumInto(a, b) {
	for (const [k, v] of Object.entries(b)) {
		if (typeof v === 'number') a[k] = (a[k] || 0) + v;
		else if (Array.isArray(v)) a[k] = [...new Set([...(a[k] || []), ...v])];
		else { a[k] = a[k] || {}; sumInto(a[k], v); }
	}
}

function report(t, pool, label) {
	const n = t.written || 1;
	const log = (s) => console.error(s);
	log(`${label}: ${t.seeds} seeds, ${t.written} traces written, ${t.truncated} truncated, mean ${(t.steps / n).toFixed(1)} steps and ${(t.turns / n).toFixed(1)} turns a battle`);
	log(`  team sources (sides): ${JSON.stringify(t.sources)}; factory tiers ${JSON.stringify(t.factoryTiers)}; team generator errors ${t.teamGeneratorErrors}`);
	log(`  whole-dex sets: ${t.setsValid} valid, ${t.resampledSets} needed a resample (${t.setAttempts} validator calls for the valid ones), ${t.validatorRejects} validator rejections, ${t.ivRepairs} IV repairs, ${t.speciesDropped} species dropped`);
	log(`  event-built sets: ${t.eventSets} valid (${t.eventAttempts} attempts) for ${Object.keys(t.eventBySpecies).length} species; cosmetic-forme sets ${t.cosmeticSets}`);
	log(`  event-built sets by species: ${JSON.stringify(t.eventBySpecies)}`);
	log(`  validator rejections by reason: ${JSON.stringify(t.rejectReasons)}`);
	log(`  species dropped: ${JSON.stringify(t.droppedSpecies)}`);
	for (const k of ['species', 'moves', 'abilities', 'items']) {
		const miss = Object.entries(t.missing[k]).sort((x, y) => y[1] - x[1]);
		log(`  distinct ${k} seen: ${t.seen[k].length} of the pool's ${pool[k].length}; entries the engine pool lacks: ${t.missingEntries[k]} uses of ${miss.length} distinct`);
		log(`    lacking ${k}: ${miss.slice(0, 40).map(([id, c]) => `${id}x${c}`).join(' ')}${miss.length > 40 ? ' ...' : ''}`);
	}
	log(`  re-records by cause: ${JSON.stringify(t.rerecords)}; seeds skipped: ${JSON.stringify(t.skipped)}`);
	log(`  crash messages: ${JSON.stringify(t.crashMessages)}`);
}

function main() {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-campaign.js <outDir> <count> <poolFile> [firstSeed=1]\n       node gen-campaign.js --merge <poolFile> <stderr file>...');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		const tmp = path.join(outDir, `.${config.set}-${k}.${process.pid}.tmp`);
		fs.writeFileSync(tmp, JSON.stringify(pool[k]));
		fs.renameSync(tmp, path.join(outDir, `${config.set}-${k}.json`));
	}
	const have = {};
	for (const k of ['moves', 'species', 'abilities', 'items']) have[k] = new Set(pool[k]);
	installFractionalGuard();
	const tally = newTally();
	const seen = { species: new Set(), moves: new Set(), abilities: new Set(), items: new Set() };
	for (let seed = first; seed < first + count; seed++) {
		tally.seeds++;
		const scenario = (config.makeScenario || makeScenario)(seed, tally);
		if (config.transform) config.transform(scenario, seed, tally);
		const note = (k, id, onTeam) => {
			seen[k].add(id);
			if (!have[k].has(id)) { tally.missing[k][id] = (tally.missing[k][id] || 0) + 1; tally.missingEntries[k]++; onTeam.missing = true; }
		};
		const flags = { missing: false };
		for (const team of scenario.teams) for (const s of team) {
			note('species', toID(s.species), flags);
			note('abilities', toID(s.ability) || 'noability', flags);
			note('items', toID(s.item), flags);
			for (const m of s.moves) note('moves', toID(m), flags);
		}
		if (flags.missing) tally.teamsWithMissing++;
		const sources = scenario.sources;
		delete scenario.sources;
		const r = recordSeed(scenario, tally);
		if (r.skipped) { tally.skipped[r.skipped] = (tally.skipped[r.skipped] || 0) + 1; console.error(`seed ${seed} (${sources}): skipped (${r.skipped})`); continue; }
		const trace = r.trace;
		tally.written++;
		if (trace.truncated) tally.truncated++;
		tally.steps += trace.steps.length;
		tally.turns += trace.final.turn;
		fs.writeFileSync(path.join(outDir, `${config.set}-${seed}.json`), JSON.stringify(trace));
	}
	for (const k of Object.keys(seen)) tally.seen[k] = [...seen[k]].sort();
	report(tally, pool, `${count} campaign seeds from ${first}`);
	console.error(`CAMPAIGN_TALLY ${JSON.stringify(tally)}`);
}

function merge() {
	const [, poolFile, ...files] = process.argv.slice(2);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	const total = newTally();
	for (const f of files) {
		const line = fs.readFileSync(f, 'utf8').split('\n').find(l => l.startsWith('CAMPAIGN_TALLY '));
		if (!line) throw new Error(`${f}: no CAMPAIGN_TALLY line`);
		sumInto(total, JSON.parse(line.slice('CAMPAIGN_TALLY '.length)));
	}
	report(total, pool, `merged ${files.length} shards`);
}

module.exports = { config, main, makeScenario, newTally, mulberry32 };

if (require.main === module) {
	if (process.argv[2] === '--merge') merge(); else main();
}
