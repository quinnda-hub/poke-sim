#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9b" (sleep, confusion and attraction) and records each on Showdown.
//
// Slice 9b lets in the `slp` status (put on a Pokemon by Rest; Sleep Talk is the only move that works through it), the `confusion` volatile
// (the secondary of Hurricane, Strange Steam, Dynamic Punch, Psybeam and Water Pulse; Alluring Voice's `onHit`; Poison Puppeteer), the `attract`
// volatile (Attract, Cute Charm), and the sleep paths of Bad Dreams and Sweet Veil. The teams are slice 5's (gen-slice5.js `assign`: slice 1's teams
// under the hazards, weather, terrain, Paradox and pivots of slices 3 to 5, with Tera), with the slice's moves and abilities sprinkled on the
// sets, and genders set outright on many (Attract and Cute Charm need a man and a woman). About 30% of the battles are plain random play over those
// teams; the rest are scripted openings (a pair of choices per decision point; the random policy takes over when the script ends, and a script that
// Showdown rejects is cut to its longest prefix it accepts):
//   rest       A uses Rest after taking a hit (or at full HP: the move fails), then lies asleep for turns on end. Variants: A has a status first
//              (Rest replaces it), Electric or Misty Terrain is up (Rest fails), A holds Sweet Veil (Rest fails), B holds Bad Dreams (damage each
//              residual while A sleeps), A holds Natural Cure, Leftovers or Poison Heal
//   sleeptalk  A holds Rest and Sleep Talk and attacks: Sleep Talk before sleeping (it fails), asleep (a random move of A's: through Pressure, with
//              Prankster, Facade, a Choice item, Libero or Protean), Hex into a sleeper
//   confuse    A confuses B for turns on end (Hurricane under rain or sun, Strange Steam, Dynamic Punch, Psybeam, Water Pulse); B holds Magic Guard,
//              Sturdy, Berserk, Unaware, a Substitute, or sits under Misty Terrain, and the confused B hits itself (or not) turn after turn
//   alluring   B raises a stat the turn A uses Alluring Voice (confusion), or does not (nothing), and again on later turns
//   attract    A (a man) uses Attract on B (a woman, or not: the move fails against the same or no gender), B's moves are stopped half the time, A
//              switches out (the volatile goes), B holds Magic Bounce (the move is sent back), Oblivious-free targets
//   cutecharm  A holds Cute Charm (with the opposite gender to B, or not) and B hits it with contact moves for turns on end
//   puppeteer  A is a Pecharunt with Poison Puppeteer (Malignant Chain and the other poisoning moves) against B, which may be Poison, Steel or hold
//              Poison Heal, Magic Guard or a Substitute
//   baddreams  A holds Bad Dreams; B uses Rest (and Sleep Talk) and takes the eighth every residual until it wakes
//
// Usage:
//   node gen-slice9b.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9b-<seed>.json, plus slice9b-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches each part took
// is printed to stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result through and
// call nothing the battle would not call).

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

// What slice 9b accepts that no earlier set can hold: its moves (the five of the whitelist, Attract, and the three more whose secondary confuses) and
// its two abilities. Every one must be on some team of this set.
const NEW_MOVES = ['hurricane', 'strangesteam', 'alluringvoice', 'rest', 'sleeptalk', 'attract', 'dynamicpunch', 'psybeam', 'waterpulse'];
const NEW_ABILITIES = ['cutecharm', 'poisonpuppeteer'];
const CONFUSERS = ['hurricane', 'strangesteam', 'dynamicpunch', 'psybeam', 'waterpulse'];
const BOOSTERS = ['swordsdance', 'dragondance', 'calmmind', 'nastyplot', 'bulkup', 'shellsmash', 'agility', 'workup', 'quiverdance'];
const POISONERS = ['malignantchain', 'toxic', 'poisonjab', 'sludgebomb', 'gunkshot', 'poisonfang', 'sludgewave', 'banefulbunker'];
const STATUSERS = ['toxic', 'willowisp', 'thunderwave', 'glare', 'nuzzle', 'stunspore'];
const CONTACT_HITTERS = ['tackle', 'closecombat', 'ironhead', 'knockoff', 'crunch', 'extremespeed', 'bodyslam', 'return', 'doubleedge', 'earthquake'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost', 'protect'];
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const abilityName = (id) => id === 'noability' || id === '' ? 'No Ability' : dex.abilities.get(id).name;

let lastKind = 'random';
const teamMoves = new Set(), teamAbilities = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 3266489917);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	for (const id of NEW_MOVES) if (!has(id)) throw new Error(`the pool has no ${id}`);
	for (const id of NEW_ABILITIES) if (!pool.abilities.includes(id)) throw new Error(`the pool has no ability ${id}`);
	if (!pool.species.includes('pecharunt')) throw new Error('the pool has no pecharunt');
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
	const real = pool.species.filter(id => id !== 'shedinja' && dex.species.get(id).gender !== 'N');
	const present = (ids) => ids.filter(has);
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAb = (s, id) => { s.ability = abilityName(id); };
	const hasAb = (id) => pool.abilities.includes(id);

	// the sprinkle: the slice's moves and abilities on the sets, and what meets them
	const kit = [...present(NEW_MOVES), ...present(CONFUSERS), ...present(BOOSTERS), 'facade', 'hex', 'substitute', 'electricterrain', 'mistyterrain', 'raindance', 'sunnyday'].filter(has);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) put(s, pick(kit));
		if (int(100) < 20) put(s, pick(present(NEW_MOVES)));
		if (int(100) < 18) setAb(s, pick(NEW_ABILITIES.concat(['baddreams', 'sweetveil', 'naturalcure', 'magicguard', 'poisonheal'].filter(hasAb))));
		if (int(100) < 12) setItem(s, pick(['leftovers', 'lifeorb', 'choicescarf', 'choiceband', 'rockyhelmet'].filter(id => pool.items.includes(id))));
		const g = int(3);
		if (int(100) < 50) { if (g === 0) s.gender = 'M'; else if (g === 1) s.gender = 'F'; else delete s.gender; }
	}
	const kinds = [
		['random', 30], ['rest', 14], ['sleeptalk', 12], ['confuse', 12], ['alluring', 6], ['attract', 9], ['cutecharm', 6], ['puppeteer', 5], ['baddreams', 6],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const note = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) { s.moves.forEach(m => teamMoves.add(m)); teamAbilities.add(s.ability); } };
	if (kind === 'random') { note(); return scenario; }

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1];
	const duo = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const full = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
	const plain = pool.moves.filter(id => {
		const m = mv(id);
		return m.category !== 'Status' && m.basePower >= 40 && m.basePower <= 100 && (m.accuracy === true || m.accuracy >= 85) && m.priority === 0 && !m.multihit &&
			!m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain &&
			!m.secondary && !m.secondaries?.length && m.id !== 'struggle' && !m.ohko && !m.willCrit && !m.damage && !m.isZ && !m.isMax;
	});
	const contact = plain.filter(id => mv(id).flags.contact);
	const types = (s) => dex.species.get(s.species).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const steady = (s, spe) => {
		s.level = 100; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.species === 'Shedinja') s.species = speciesName(pick(real));
	};
	// A faster or slower than B (by more than a margin), both on real species
	const speeds = (aFaster, noAbility) => {
		steady(A, aFaster ? 252 : 0); steady(B, 0);
		if (noAbility) { A.ability = 'No Ability'; B.ability = 'No Ability'; }
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, 100, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, 100, 0) + 10 : speStat(b, 100, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const moves = (s, ...ids) => {
		s.moves = [...new Set([...ids.filter(Boolean), ...IDLE])].slice(0, 4);
	};
	const tm = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const aFaster = int(2) === 0;
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const strike = (s) => pickFor(plain, s);
	// the weaker side's level, so that the script runs for turns before a faint ends it
	const weaken = (s, lo, span) => { s.level = lo + int(span); };
	const noItem = (...ss) => { for (const s of ss) s.item = ''; };

	if (kind === 'rest') {
		// A (Rest in slot 1) is hit, rests, and sleeps; the variants change what Rest meets
		speeds(aFaster, true); noItem(A, B); weaken(B, 25, 30);
		const variant = pick(['plain', 'plain', 'status', 'status', 'electric', 'misty', 'sweetveil', 'baddreams', 'naturalcure', 'leftovers', 'poisonheal', 'fullhp']);
		let b1 = strike(A);
		if (variant === 'status') b1 = pick(present(STATUSERS));
		if (variant === 'electric') b1 = 'electricterrain';
		if (variant === 'misty') b1 = 'mistyterrain';
		if (variant === 'sweetveil') setAb(A, 'sweetveil');
		if (variant === 'baddreams') setAb(B, 'baddreams');
		if (variant === 'naturalcure') setAb(A, 'naturalcure');
		if (variant === 'poisonheal') { setAb(A, 'poisonheal'); b1 = 'toxic'; }
		if (variant === 'leftovers') setItem(A, 'leftovers');
		const second = variant === 'status' || variant === 'poisonheal' ? strike(A) : pick(present(STATUSERS.concat([strike(A)])));
		A.moves = [...new Set(['rest', strike(B), pick(IDLE), 'sleeptalk'])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		B.moves = [...new Set([b1, strike(A), second, strike(A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		const bSeq = [1, 2, 3, 2, 4, 2, 3, 2, 4, 1];
		// turn 1: A hits (or rests at full HP in the fullhp variant) while B opens; turn 2 on: A rests, then picks moves it cannot use while asleep
		const aSeq = variant === 'fullhp' ? [1, 1, 2, 4, 2, 4, 2, 2, 1, 2] : [2, 1, 2, 2, 4, 2, 4, 2, 1, 2];
		scenario.choices = [full, ...aSeq.map((a, i) => duo(i === 1 ? tm(`move ${a}`) : `move ${a}`, `move ${bSeq[i]}`))];
	} else if (kind === 'sleeptalk') {
		speeds(aFaster, true); noItem(A, B); weaken(B, 25, 30); weaken(A, 60, 40);
		const variant = pick(['plain', 'plain', 'pressure', 'prankster', 'facade', 'choice', 'libero', 'hex', 'awake']);
		if (variant === 'pressure') setAb(B, 'pressure');
		if (variant === 'prankster') setAb(A, 'prankster');
		if (variant === 'libero') setAb(A, pick(['libero', 'protean'].filter(hasAb)) || 'libero');
		if (variant === 'choice') setItem(A, pick(['choicescarf', 'choiceband'].filter(id => pool.items.includes(id))));
		const extra = variant === 'facade' ? 'facade' : strike(B);
		A.moves = [...new Set(['rest', 'sleeptalk', extra, strike(B)])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		const hex = variant === 'hex';
		B.moves = [...new Set([strike(A), hex ? 'hex' : strike(A), 'rest', pick(IDLE)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		// awake: Sleep Talk first (fails), then the damage, Rest, and Sleep Talk turn after turn
		const aSeq = variant === 'awake' ? [2, 3, 1, 2, 2, 2, 2, 3, 2, 2] : [3, 1, 2, 2, 2, 2, 3, 2, 2, 2];
		const bSeq = hex ? [1, 2, 2, 2, 1, 2, 2, 1, 2, 2] : [1, 1, 2, 1, 1, 1, 1, 2, 1, 1];
		scenario.choices = [full, ...aSeq.map((a, i) => duo(i === 1 ? tm(`move ${a}`) : `move ${a}`, `move ${bSeq[i]}`))];
	} else if (kind === 'confuse') {
		speeds(aFaster, true); noItem(A, B); weaken(A, 35, 30);
		const confusers = [...new Set([pick(present(CONFUSERS)), pick(present(CONFUSERS))])];
		const variant = pick(['plain', 'plain', 'magicguard', 'sturdy', 'berserk', 'unaware', 'substitute', 'misty', 'rain', 'sun', 'lifeorb', 'moxie']);
		if (variant === 'magicguard') setAb(B, 'magicguard');
		if (variant === 'sturdy') { setAb(B, 'sturdy'); B.level = 1 + int(6); }
		if (variant === 'berserk') setAb(B, 'berserk');
		if (variant === 'unaware') setAb(A, 'unaware'), setAb(B, 'unaware');
		if (variant === 'moxie') { setAb(B, 'moxie'); B.level = 5 + int(10); }
		if (variant === 'lifeorb') setItem(B, 'lifeorb');
		const weatherMove = variant === 'rain' ? 'raindance' : variant === 'sun' ? 'sunnyday' : null;
		A.moves = [...new Set([...confusers, weatherMove, strike(B), 'recover'].filter(Boolean))].slice(0, 4);
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		B.moves = [...new Set([strike(A), strike(A), variant === 'substitute' ? 'substitute' : variant === 'misty' ? 'mistyterrain' : pick(IDLE), strike(A)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		const nA = A.moves.length;
		const setup = variant === 'substitute' || variant === 'misty' ? 3 : 0;
		const aSeq = cycle(11, (i) => `move ${(i % Math.min(nA, 3)) + 1}`);
		const bSeq = cycle(11, (i) => (setup && i === 0 ? `move ${setup}` : `move ${(i % 2) + 1}`));
		scenario.choices = [full, ...aSeq.map((a, i) => duo(i === 2 ? tm(a) : a, bSeq[i]))];
	} else if (kind === 'alluring') {
		// B raises (or not) in the turn A uses Alluring Voice: B faster, so its boost lands first
		speeds(!aFaster, true); noItem(A, B); weaken(A, 35, 30);
		A.moves = [...new Set(['alluringvoice', strike(B), 'recover', pick(IDLE)])];
		const behindSub = int(4) === 0;
		B.moves = [...new Set([pick(present(BOOSTERS)), strike(A), pick(present(BOOSTERS)), behindSub ? 'substitute' : 'protect'])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		if (int(3) === 0) setAb(B, pick(['contrary', 'defiant', 'unaware', 'sweetveil'].filter(hasAb)));
		// behind a Substitute: B makes it first (turn 1), then boosts in the turns A uses Alluring Voice
		const bSeq = behindSub ? [4, 1, 1, 1, 3, 1, 2, 1, 1, 2] : [1, 2, 1, 1, 4, 3, 2, 1, 1, 2];
		scenario.choices = [full, ...bSeq.map((b, i) => duo(i === 3 ? 'move 2' : 'move 1', `move ${b}`))];
	} else if (kind === 'attract') {
		speeds(aFaster, true); noItem(A, B); weaken(B, 25, 30);
		const gA = pick(['M', 'M', 'F']);
		A.gender = gA;
		B.gender = int(5) === 0 ? gA : (gA === 'M' ? 'F' : 'M');
		if (int(8) === 0) delete B.gender;
		const bounce = int(4) === 0;
		if (bounce) setAb(B, 'magicbounce');
		const guard = bounce ? null : pick([null, 'sturdy', 'magicguard', 'unaware'].filter(a => a === null || hasAb(a)));
		if (guard) setAb(B, guard);
		A.moves = [...new Set(['attract', strike(B), 'recover', pick(IDLE)])];
		B.moves = [...new Set([strike(A), strike(A), pick(IDLE), strike(A)])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		const aSeq = ['move 1', 'move 2', 'move 2', 'switch 2', 'move 2', 'move 1', 'move 2', 'move 1', 'move 2', 'switch 2', 'move 2'];
		scenario.choices = [full, ...aSeq.map((a, i) => duo(a, `move ${(i % 3) + 1}`))];
		// the bench member is a man or a woman too
		A2.gender = pick(['M', 'F']);
	} else if (kind === 'cutecharm') {
		speeds(aFaster, true); noItem(A, B);
		setAb(A, 'cutecharm');
		if (int(4) === 0) setAb(A2, 'cutecharm');
		const gA = pick(['M', 'F']);
		A.gender = gA;
		B.gender = int(5) === 0 ? gA : (gA === 'M' ? 'F' : 'M');
		const hit1 = pickFor(contact.length ? contact : plain, A), hit2 = pickFor(contact.length ? contact : plain, A);
		A.moves = [...new Set([strike(B), 'recover', pick(IDLE), 'protect'])];
		B.moves = [...new Set([hit1, hit2, strike(A), pick(IDLE)])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		A.level = 100; weaken(B, 25, 25);
		const aSeq = ['move 2', 'move 2', 'move 1', 'move 2', 'switch 2', 'move 2', 'move 2', 'switch 2', 'move 2', 'move 2'];
		scenario.choices = [full, ...aSeq.map((a, i) => duo(a, `move ${(i % 2) + 1}`))];
	} else if (kind === 'puppeteer') {
		speeds(aFaster, true); noItem(A, B); weaken(B, 30, 30);
		A.species = 'Pecharunt'; A.ability = 'Poison Puppeteer'; A.gender = '';
		A.moves = [...new Set(['malignantchain', pick(present(POISONERS)), pick(present(POISONERS)), strike(B)])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		const variant = pick(['plain', 'plain', 'plain', 'poisonheal', 'magicguard', 'substitute', 'misty', 'poisontype', 'steel']);
		if (variant === 'poisonheal') setAb(B, 'poisonheal');
		if (variant === 'magicguard') setAb(B, 'magicguard');
		if (variant === 'poisontype') B.species = speciesName(pick(real.filter(id => dex.species.get(id).types.includes('Poison'))));
		if (variant === 'steel') B.species = speciesName(pick(real.filter(id => dex.species.get(id).types.includes('Steel'))));
		B.moves = [...new Set([strike(A), variant === 'substitute' ? 'substitute' : variant === 'misty' ? 'mistyterrain' : strike(A), strike(A), pick(IDLE)])];
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		const aSeq = cycle(10, (i) => `move ${(i % 3) + 1}`);
		scenario.choices = [full, ...aSeq.map((a, i) => duo(a, i === 0 && (variant === 'substitute' || variant === 'misty') ? 'move 2' : `move ${(i % 2) + 1}`))];
	} else if (kind === 'baddreams') {
		// A (Bad Dreams) against a B that rests, so that A's residual hits a sleeper; B may carry Sleep Talk
		speeds(aFaster, true); noItem(A, B); weaken(A, 30, 25);
		setAb(A, 'baddreams');
		if (int(4) === 0) setAb(B, 'sweetveil');
		if (int(5) === 0) setAb(B, 'magicguard');
		A.moves = [...new Set([strike(B), strike(B), pick(IDLE), strike(B)])];
		B.moves = [...new Set(['rest', strike(A), 'sleeptalk', strike(A)])];
		while (A.moves.length < 4) A.moves.push(pick(IDLE.filter(m => !A.moves.includes(m))));
		while (B.moves.length < 4) B.moves.push(pick(IDLE.filter(m => !B.moves.includes(m))));
		const bSeq = [2, 1, 3, 3, 3, 4, 3, 3, 1, 3];
		scenario.choices = [full, ...bSeq.map((b, i) => duo(`move ${(i % 3) + 1}`, `move ${b}`))];
	}
	note();
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		sleep: { rested: 0, restFailedFullHp: 0, restFailedAsleep: 0, restReplacedStatus: 0, restBlockedTerrain: 0, restBlockedSweetVeil: 0, stoppedByCant: 0, woke: 0 },
		sleepTalk: { used: 0, calledMove: 0, failedAwake: 0, calledUnderPressure: 0, byPrankster: 0, calledFacade: 0, byChoiceHolder: 0, byLiberoHolder: 0 },
		badDreams: { damaged: 0, sleeperWithMagicGuard: 0 },
		confusion: { started: 0, startedBySecondary: 0, startedByAlluring: 0, startedByPuppeteer: 0, endedByTime: 0, selfHit: 0, noSelfHit: 0, selfHitKo: 0, blockedByMisty: 0,
			selfHitMagicGuard: 0, selfHitSturdy: 0, selfHitBerserk: 0, behindSubstitute: 0, alluringRaised: 0, alluringNotRaised: 0 },
		attract: { used: 0, failedGender: 0, started: 0, stuck: 0, free: 0, removedBySwitch: 0, bounced: 0, byCuteCharm: 0, cuteCharmContactNoProc: 0 },
		puppeteer: { poisoned: 0, confused: 0, notPecharunt: 0 },
	};
}
let tally = newTally();
const t = () => tally;

function install() {
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c) {
			if (eventid === 'BeforeMove' && target && target.status === 'slp') {
				// the slp handler is about to run: the counter says whether the Pokemon wakes
				const time = target.statusState.time;
				const dec = target.hasAbility('earlybird') ? 2 : 1;
				if (time - dec <= 0) c.sleep.woke++; else c.sleep.stoppedByCant++;
			}
			if (eventid === 'SetStatus' && target && relayVar && relayVar.id === 'slp' && sourceEffect && sourceEffect.id === 'rest') {
				const bs = this.field.terrain;
				const sweet = target.side.active.some(p => p && p.hp && p.hasAbility('sweetveil'));
				if (sweet) c.sleep.restBlockedSweetVeil++;
				else if ((bs === 'electricterrain' || bs === 'mistyterrain') && target.isGrounded()) c.sleep.restBlockedTerrain++;
				if (target.status && target.status !== 'slp') c.sleep.restReplacedStatus++;
			}
			if (eventid === 'TryAddVolatile' && target && relayVar && relayVar.id === 'confusion' && this.field.terrain === 'mistyterrain' && target.isGrounded()) c.confusion.blockedByMisty++;
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, relayVar, ...rest) {
		const c = t();
		if (c && effect) {
			if (eventid === 'Try' && effect.id === 'rest' && target) {
				if (target.status === 'slp') c.sleep.restFailedAsleep++;
				else if (target.hp === target.maxhp) c.sleep.restFailedFullHp++;
			}
			if (eventid === 'Try' && effect.id === 'sleeptalk' && target && target.status !== 'slp' && !target.hasAbility('comatose')) c.sleepTalk.failedAwake++;
			if (eventid === 'Hit' && effect.id === 'rest') c.sleep.rested++;
			if (eventid === 'Hit' && effect.id === 'sleeptalk') c.sleepTalk.used++;
			if (eventid === 'TryImmunity' && effect.id === 'attract') c.attract.used++;
			if (eventid === 'TryImmunity' && effect.id === 'attract' && target && source) {
				const ok = (target.gender === 'M' && source.gender === 'F') || (target.gender === 'F' && source.gender === 'M');
				if (!ok) c.attract.failedGender++;
			}
			if (eventid === 'Start' && effect.id === 'confusion') c.confusion.started++;
			if (eventid === 'Start' && effect.id === 'confusion' && sourceEffect && sourceEffect.effectType === 'Move' && sourceEffect.id === 'alluringvoice') c.confusion.startedByAlluring++;
			else if (eventid === 'Start' && effect.id === 'confusion' && sourceEffect && sourceEffect.effectType === 'Move') c.confusion.startedBySecondary++;
			if (eventid === 'Start' && effect.id === 'confusion' && sourceEffect && sourceEffect.id === 'poisonpuppeteer') { c.confusion.startedByPuppeteer++; c.puppeteer.confused++; }
			if (eventid === 'Start' && effect.id === 'attract' && target && source) {
				const ok = (target.gender === 'M' && source.gender === 'F') || (target.gender === 'F' && source.gender === 'M');
				if (ok) { c.attract.started++; if (sourceEffect && sourceEffect.id === 'cutecharm') c.attract.byCuteCharm++; }
			}
			if (eventid === 'End' && effect.id === 'confusion' && target && target.volatiles && target.volatiles.confusion && target.volatiles.confusion.time <= 0) c.confusion.endedByTime++;
		}
		return singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, relayVar, ...rest);
	};
	// the active move's use through Sleep Talk, and the secondary rolls of Alluring Voice
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const c = t();
		const id = typeof move === 'string' ? move : move && move.id;
		const caller = this.battle.effect;
		if (c && caller && caller.id === 'sleeptalk' && pokemon && this.battle.activeMove && this.battle.activeMove.id === 'sleeptalk') {
			c.sleepTalk.calledMove++;
			const foe = pokemon.side.foe.active[0];
			if (foe && foe.hasAbility('pressure')) c.sleepTalk.calledUnderPressure++;
			if (pokemon.hasAbility('prankster')) c.sleepTalk.byPrankster++;
			if (id === 'facade') c.sleepTalk.calledFacade++;
			if (pokemon.getItem().isChoice) c.sleepTalk.byChoiceHolder++;
			if (pokemon.hasAbility('libero') || pokemon.hasAbility('protean')) c.sleepTalk.byLiberoHolder++;
		}
		if (c && id === 'alluringvoice') { /* counted at the hit */ }
		return useMove.call(this, move, pokemon, options);
	};
	// confusion's self-hit: the pseudo-move 'confused' damages the Pokemon
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		const c = t();
		if (c && effect && effect.id === 'confused' && target) {
			const hpBefore = target.hp;
			const r = damage.call(this, dmg, target, source, effect, ...rest);
			c.confusion.selfHit++;
			if (target.hp <= 0) c.confusion.selfHitKo++;
			if (target.hasAbility('magicguard')) c.confusion.selfHitMagicGuard++;
			if (target.hasAbility('sturdy') && hpBefore === target.maxhp) c.confusion.selfHitSturdy++;
			if (target.hasAbility('berserk')) c.confusion.selfHitBerserk++;
			return r;
		}
		if (c && !effect && this.effect && this.effect.id === 'baddreams' && target) {
			c.badDreams.damaged++;
			if (target.hasAbility('magicguard')) c.badDreams.sleeperWithMagicGuard++;
		}
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
	// a confused Pokemon that moved without hurting itself, and an attracted one that was stopped or not
	const randomChance = Battle.prototype.randomChance;
	Battle.prototype.randomChance = function (numerator, denominator) {
		const r = randomChance.call(this, numerator, denominator);
		const c = t();
		const e = this.effect;
		if (c && e) {
			if (e.id === 'confusion' && numerator === 33 && denominator === 100 && !r) c.confusion.noSelfHit++;
			if (e.id === 'attract' && numerator === 1 && denominator === 2) { if (r) c.attract.stuck++; else c.attract.free++; }
			if (e.id === 'cutecharm' && !r) c.attract.cuteCharmContactNoProc++;
		}
		return r;
	};
	// poisoning by a Pecharunt's move (Poison Puppeteer's trigger) and by anyone else
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		const c = t();
		const id = typeof status === 'string' ? status : status && status.id;
		if (c && r && (id === 'psn' || id === 'tox') && source && source !== this && sourceEffect && sourceEffect.effectType === 'Move') {
			if (source.baseSpecies.name === 'Pecharunt' && source.hasAbility('poisonpuppeteer')) c.puppeteer.poisoned++; else c.puppeteer.notPecharunt++;
		}
		return r;
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const c = t();
		const id = typeof status === 'string' ? status : status && status.id;
		if (c && id === 'attract' && this.volatiles.attract && this.volatiles.attract.source && !this.volatiles.attract.source.isActive) c.attract.removedBySwitch++;
		return removeVolatile.call(this, status);
	};
	// Alluring Voice's secondary: did the target raise a stat this turn
	const secondaries = BattleActions.prototype.secondaries;
	BattleActions.prototype.secondaries = function (targets, source, move, moveData, isSelf) {
		const c = t();
		if (c && move && move.id === 'alluringvoice' && !isSelf) {
			for (const target of targets) {
				if (!target) continue;
				if (target.statsRaisedThisTurn) c.confusion.alluringRaised++; else c.confusion.alluringNotRaised++;
			}
		}
		return secondaries.call(this, targets, source, move, moveData, isSelf);
	};
	// a Magic Bounce holder sending Attract back, and a confusion that a Substitute let through
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linkedStatus) {
		const c = t();
		const id = typeof status === 'string' ? status : status && status.id;
		if (c && id === 'attract' && sourceEffect && sourceEffect.id === 'attract' && source && source.hasAbility && this.battle.activeMove && this.battle.activeMove.hasBounced) c.attract.bounced++;
		if (c && id === 'confusion') {
			const e = this.battle.effect;
			if (this.volatiles.confusion === undefined && e && e.id !== 'confusion' && this.side.active.includes(this) && this.battle.field.terrain === 'mistyterrain' && this.isGrounded()) { /* blocked: counted at TryAddVolatile */ }
			if (this.volatiles.substitute && sourceEffect && sourceEffect.effectType === 'Move') c.confusion.behindSubstitute++;
		}
		return addVolatile.call(this, status, source, sourceEffect, linkedStatus);
	};
}

// zero counters that cannot be anything else: the structure of the set makes them unreachable or Showdown has no such branch
// confusion.selfHitSturdy: the self-hit's base power is 40, so no Pokemon is knocked out from full HP by it (a level 1 Pokemon has about 11 HP and the
// hit does at most about 5), and Sturdy only acts at full HP; the Sturdy holder's branch (the damage handler's) is the same one that Magic Guard's
// holder and Berserk's take through the same damage path
const STRUCTURAL_ZERO = ['confusion.selfHitSturdy'];

function recordScenario(scenario) {
	const before = JSON.stringify(tally);
	try {
		return { trace: record(scenario), scripted: !!scenario.choices };
	} catch (e) {
		if (!scenario.choices) throw e;
		if (process.env.SLICE9B_VERBOSE) console.error(`seed ${scenario.policySeed} (${lastKind}): ${e.message}`);
		// the script ran into a request it did not expect (a faint, a pivot): keep its longest prefix that Showdown accepts
		for (let n = scenario.choices.length - 1; n >= 1; n--) {
			tally = JSON.parse(before);
			try {
				return { trace: record(Object.assign({}, scenario, { choices: scenario.choices.slice(0, n) })), scripted: true, cut: scenario.choices.length - n };
			} catch (e2) { /* a shorter prefix */ }
		}
		tally = JSON.parse(before);
		const plain = Object.assign({}, scenario);
		delete plain.choices;
		return { trace: record(plain), scripted: false, dropped: e.message };
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9b.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9b-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	const kindCount = {}, kindDropped = {}, kindCut = {};
	let cutCount = 0;
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, dropped = 0;
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		if (result.dropped) {
			dropped++; kindDropped[kind] = (kindDropped[kind] || 0) + 1;
			if (process.env.SLICE9B_VERBOSE) console.error(`seed ${seed} (${kind}): script dropped: ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9b-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9b seeds, ${written} traces written (${scripted} scripted, ${dropped} scripts dropped), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	console.error(`  dropped by kind: ${JSON.stringify(kindDropped)}`);
	const missingMoves = NEW_MOVES.filter(id => !teamMoves.has(id));
	console.error(missingMoves.length ? `MOVES ON NO TEAM: ${missingMoves.join(', ')}` : `all ${NEW_MOVES.length} moves of the slice are on some team`);
	const missingAb = NEW_ABILITIES.filter(id => !teamAbilities.has(abilityName(id)));
	console.error(missingAb.length ? `ABILITIES ON NO TEAM: ${missingAb.join(', ')}` : `all ${NEW_ABILITIES.length} abilities of the slice are on some team`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
