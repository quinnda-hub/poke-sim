#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10d" (status and volatile guards, on-hit reactions, absorbs and residual abilities) and records each on Showdown.
//
// Slice 10d accepts 30 abilities: Aftermath, Aroma Veil, Comatose, Corrosion, Cursed Body, Damp, Early Bird, Earth Eater, Effect Spore, Electromorphosis,
// Hospitality, Ice Body, Immunity, Lightning Rod, Limber, Liquid Ooze, Magma Armor, Moody, Motor Drive, Oblivious, Opportunist, Own Tempo, Pickup,
// Poison Point, Poison Touch, Queenly Majesty, Rain Dish, Rattled, Rock Head and Sand Spit. Every kind below gives the holder of one group its trigger,
// scripted for a few turns (a pair of choices per decision point; the random policy takes over when the script ends, and a script Showdown rejects is
// repaired or cut). About a fifth of the battles are plain random play with the abilities sprinkled on the sets.
//   contact    the holder of Aftermath, Effect Spore, Poison Point, Poison Touch, Rattled, Cursed Body, Electromorphosis or Sand Spit against contact moves
//   absorb     Earth Eater, Lightning Rod or Motor Drive against a move of the absorbed type
//   guard      Immunity, Limber, Magma Armor, Comatose, Oblivious, Own Tempo, Aroma Veil or Corrosion against the status moves and confusion
//   swapcure   Skill Swap hands Immunity, Limber, Magma Armor, Oblivious or Own Tempo to a Pokemon that already has the status or volatile
//   weather    Rain Dish or Ice Body under Rain Dance or Snowscape
//   residual   Moody; Pickup against a foe that eats a berry or flings an item; Opportunist against the foe's boost moves
//   drain      Liquid Ooze against draining moves and Leech Seed
//   recoil     Rock Head with recoil moves
//   priority   Queenly Majesty against priority moves
//   boom       Damp against Explosion, Self-Destruct and Misty Explosion; Aftermath held against a Damp holder
//   comatose   Comatose with Rest, Sleep Talk and Hex, against Hex and Bad Dreams; Early Bird with Rest
//
// Cursed Body and Electromorphosis add the @disable@ and @charge@ volatiles, whose conditions are 10f's (the Disable and Charge moves). Until 10z merges
// them, a battle is cut (re-recorded with fewer turns, `maxTurns`) before the turn in which Showdown first adds either by one of these abilities: the
// engine's draws up to there are the ability's own (the `randomChance(3, 10)` of Cursed Body is drawn at every damaging hit), and the state after it
// is not yet modelled. A battle that would have to be cut before turn 1 is dropped.
//
// Usage: node gen-slice10d.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10d-<seed>.json and slice10d-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to
// stderr; it is computed from Showdown's own log (observation only).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { record } = require('./record.js');
const { makeScenario } = require('./gen-slice1.js');
const { assign: assign5 } = require('./gen-slice5.js');

const dex = Dex.mod('gen9');

const MINE = ['aftermath', 'aromaveil', 'comatose', 'corrosion', 'cursedbody', 'damp', 'earlybird', 'eartheater', 'effectspore', 'electromorphosis', 'hospitality',
	'icebody', 'immunity', 'lightningrod', 'limber', 'liquidooze', 'magmaarmor', 'moody', 'motordrive', 'oblivious', 'opportunist', 'owntempo', 'pickup', 'poisonpoint',
	'poisontouch', 'queenlymajesty', 'raindish', 'rattled', 'rockhead', 'sandspit'];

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

const abilityName = (id) => dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';

// ---- the tally: Showdown's own log, and four abilities that log nothing in the cases of interest
const NAMES = new Map(MINE.map(id => [abilityName(id), id]));
let tally = {};
const bump = (id, what) => { const t = tally[id] || (tally[id] = {}); t[what] = (t[what] || 0) + 1; };
// the first turn in which Cursed Body or Electromorphosis tried to add its volatile (the recording is cut before it)
let firstUnsupported = Infinity;
// the attempts that cut a battle, by ability and volatile (not restored when a recording is repeated: it counts the cuts, not the battles)
const cutTally = {};
function install() {
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const tag = String(args[0]);
		for (const a of args) {
			if (typeof a !== 'string') continue;
			const m = /ability: (.+)$/.exec(a);
			if (m && NAMES.has(m[1])) bump(NAMES.get(m[1]), tag);
		}
		if (tag === '-ability' && typeof args[2] === 'string' && NAMES.has(args[2])) bump(NAMES.get(args[2]), args[3] ? `-ability ${args[3]}` : '-ability');
		return add.apply(this, args);
	};
	const addVol = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id;
		const eff = sourceEffect || this.battle.effect;
		if ((id === 'disable' || id === 'charge') && eff && (eff.id === 'cursedbody' || eff.id === 'electromorphosis')) {
			if (firstUnsupported === Infinity) cutTally[`${eff.id} adds ${id}`] = (cutTally[`${eff.id} adds ${id}`] || 0) + 1;
			firstUnsupported = Math.min(firstUnsupported, this.battle.turn);
		}
		return addVol.call(this, status, source, sourceEffect, ...rest);
	};
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id;
		const had = this.status;
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		if (r && !had && (id === 'psn' || id === 'tox') && source && source.hasAbility('corrosion') &&
			(this.hasType('Poison') || this.hasType('Steel'))) bump('corrosion', 'poisoned an immune type');
		return r;
	};
	const statusImmunity = Pokemon.prototype.runStatusImmunity;
	Pokemon.prototype.runStatusImmunity = function (type, message) {
		if (type === 'frz' && this.hasAbility('magmaarmor') && !this.hasType('Fire')) bump('magmaarmor', 'a freeze met the holder');
		return statusImmunity.call(this, type, message);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, ...rest) {
		if (eventid === 'BeforeMove' && target && target.status === 'slp' && target.hasAbility('earlybird')) bump('earlybird', 'a sleeper moved or woke');
		return runEvent.call(this, eventid, target, ...rest);
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, ...rest) {
		if (eventid === 'Start' && effect && effect.id === 'hospitality') bump('hospitality', 'Start');
		return singleEvent.call(this, eventid, effect, state, target, ...rest);
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		if (effect && (effect === 'recoil' || effect.id === 'recoil') && target && target.hasAbility('rockhead')) bump('rockhead', 'recoil cancelled');
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
}

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100401);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasAb = (id) => pool.abilities.includes(id);
	const hasIt = (id) => pool.items.includes(id);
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
	const only = (ids) => ids.filter(has);
	const pickOf = (ids, fallback) => { const l = only(ids); return l.length ? pick(l) : fallback; };
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && !['memento', 'explosion', 'mistyexplosion', 'selfdestruct', 'trick', 'switcheroo', 'thief', 'knockoff',
		'healingwish', 'lunardance', 'rest', 'fling', 'bugbite'].includes(id) && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const contactMild = mild.filter(id => mv(id).flags.contact);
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
	const species = (s, id) => { s.species = dex.species.get(id).name; };

	// sprinkle: the abilities of this phase on a third of the Pokemon of every battle, and a few of their trigger moves
	const KIT = only(['earthquake', 'thunderbolt', 'quickattack', 'extremespeed', 'aquajet', 'suckerpunch', 'gigadrain', 'drainpunch', 'leechseed', 'bravebird', 'doubleedge',
		'toxic', 'thunderwave', 'willowisp', 'attract', 'taunt', 'encore', 'hurricane', 'raindance', 'snowscape', 'swordsdance', 'nastyplot', 'skillswap', 'explosion',
		'selfdestruct', 'mistyexplosion', 'rest', 'sleeptalk', 'hex', 'shadowball', 'bugbuzz', 'darkpulse', 'uturn', 'recycle', 'fling']);
	const SPRINKLE = ['sitrusberry', 'lumberry', 'chestoberry', 'leftovers', 'focussash', 'lifeorb', 'rockyhelmet', 'covertcloak', 'mentalherb', 'electricseed', 'airballoon'].filter(hasIt);
	const mine = MINE.filter(hasAb);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 34) ab(s, pick(mine));
		if (int(100) < 30) { const m = pick(KIT); if (!s.moves.includes(m)) s.moves[int(4)] = m; s.moves = [...new Set(s.moves)]; while (s.moves.length < 4) { const m2 = pick(pool.moves); if (!s.moves.includes(m2)) s.moves.push(m2); } }
		if (int(100) < 25) item(s, pick(SPRINKLE));
	}
	// ten of the abilities are listed for the coverage of the teams: every team slot 6 of a battle holds one, in turn
	ab(scenario.teams[int(2)][5], MINE[seed % MINE.length]);

	const kinds = [
		['random', 20], ['contact', 14], ['absorb', 6], ['guard', 10], ['swapcure', 6], ['weather', 5], ['residual', 8], ['drain', 4], ['recoil', 3], ['priority', 4], ['boom', 5], ['comatose', 6],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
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
	// H is faster when hFast; the holder is the bulky one so that a short script mostly ends before a faint
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 10 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const genders = () => { H.gender = 'M'; O.gender = 'F'; if (int(2)) { H.gender = 'F'; O.gender = 'M'; } };
	const ofType = (t, special) => pool.moves.filter(id => { const m = mv(id); return m.type === t && m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && inert(id) && !m.multihit && (special === undefined || (m.category === 'Special') === special); });
	const aggressive = [1, 2, 3, 4];

	if (kind === 'contact') {
		const ability = pick(['aftermath', 'effectspore', 'poisonpoint', 'poisontouch', 'rattled', 'cursedbody', 'electromorphosis', 'sandspit', 'effectspore', 'poisonpoint', 'aftermath']);
		const fragile = ability === 'aftermath';
		duel(int(2) === 0, fragile ? 5 + int(25) : 100, fragile ? 100 : 70);
		const holder = ability === 'poisontouch' ? O : H, other = ability === 'poisontouch' ? H : O;
		ab(holder, ability);
		const contact = () => pick(contactMild.length ? contactMild : mild);
		if (ability === 'rattled') {
			const dark = pickOf(['darkpulse', 'shadowball', 'bugbuzz', 'crunch', 'xscissor', 'shadowclaw', 'suckerpunch', 'lunge', 'leechlife', 'knockoff'], strike());
			set(other, dark, contact(), strikeAt(H), idle());
		} else if (ability === 'electromorphosis') {
			set(other, contact(), strikeAt(H), contact(), idle());
			set(holder, pickOf(['thunderbolt', 'voltswitch', 'wildcharge', 'discharge'], strike()), strike(), idle(), strike());
		} else {
			set(other, contact(), contact(), strikeAt(H), idle());
		}
		if (ability !== 'rattled' && ability !== 'electromorphosis') set(holder, strike(), idle(), strike(), idle());
		if (int(3) === 0) item(holder, pick(['rockyhelmet', 'covertcloak', 'sitrusberry', 'leftovers'].filter(hasIt)));
		if (ability === 'poisontouch') { item(H, int(2) ? 'covertcloak' : ''); ab(H, int(2) ? 'shielddust' : 'No Ability'); }
		scenario.choices = [full(), ...cycle(7, aggressive, aggressive)];
	} else if (kind === 'absorb') {
		const ability = pick(['eartheater', 'lightningrod', 'motordrive']);
		duel(int(2) === 0);
		ab(H, ability);
		const t = ability === 'eartheater' ? 'Ground' : 'Electric';
		const pool2 = ofType(t);
		set(O, pickOf(pool2, strike()), pickOf(pool2, strike()), strikeAt(H), idle());
		set(H, strike(), idle(), strike(), idle());
		if (ability === 'eartheater') H.item = '';
		scenario.choices = [full(), ...cycle(6, aggressive, [1, 1, 2, 3])];
	} else if (kind === 'guard') {
		const ability = pick(['immunity', 'limber', 'magmaarmor', 'comatose', 'oblivious', 'owntempo', 'aromaveil', 'corrosion', 'comatose', 'oblivious', 'corrosion', 'owntempo', 'owntempo', 'magmaarmor']);
		duel(int(2) === 0);
		genders();
		ab(H, ability);
		const confusers = only(['hurricane', 'dynamicpunch', 'psybeam', 'signalbeam', 'waterpulse', 'strangesteam', 'alluringvoice', 'rockclimb', 'confusion', 'dizzypunch']);
		const stat = only(['toxic', 'thunderwave', 'willowisp', 'glare', 'poisonjab', 'sludgebomb', 'nuzzle', 'gunkshot', 'icebeam', 'scald', 'flamethrower', 'toxicspikes', 'poisongas', 'stunspore']);
		const volat = only(['attract', 'taunt', 'encore', 'leechseed']);
		if (ability === 'corrosion') {
			// the holder poisons Steel and Poison types, which Showdown's immunity step would otherwise refuse
			const steelPoison = real.filter(id => types({ species: id }).some(t => t === 'Steel' || t === 'Poison'));
			species(O, pick(steelPoison));
			set(H, pickOf(['toxic', 'poisongas', 'toxic'], idle()), pickOf(['sludgebomb', 'poisonjab', 'gunkshot'], strike()), idle(), strike());
			set(O, strikeAt(H), strikeAt(H), idle(), strike());
		} else if (ability === 'aromaveil') {
			set(O, pickOf(volat, idle()), pickOf(volat, idle()), strikeAt(H), pickOf(volat, idle()));
			set(H, strike(), idle(), strike(), idle());
		} else if (ability === 'oblivious') {
			set(O, pickOf(['attract', 'taunt'], idle()), pickOf(['taunt', 'attract'], idle()), strikeAt(H), pickOf(['hurricane', 'toxic'], idle()));
			set(H, strike(), idle(), strike(), idle());
			if (int(3) === 0) ab(O, 'intimidate');
		} else if (ability === 'magmaarmor' || ability === 'owntempo') {
			// a freeze (or a confusion) is the only thing these two refuse that no other ability of the phase does: aim several slots at it
			const aim = ability === 'magmaarmor' ? only(['icebeam', 'blizzard', 'icepunch', 'freezedry', 'iceshard', 'iciclecrash', 'avalanche', 'triplearrows']) : confusers;
			set(O, pickOf(aim, idle()), pickOf(aim, idle()), pickOf(aim, strikeAt(H)), strikeAt(H));
			set(H, strike(), idle(), strike(), idle());
		} else {
			set(O, pickOf(stat, idle()), pickOf(confusers.concat(stat), idle()), strikeAt(H), pickOf(stat, idle()));
			set(H, strike(), idle(), strike(), idle());
		}
		scenario.choices = [full(), ...cycle(7, aggressive, [1, 2, 3, 4, 1, 2])];
	} else if (kind === 'swapcure') {
		const ability = pick(['immunity', 'limber', 'oblivious', 'owntempo', 'immunity', 'limber', 'magmaarmor']);
		duel(int(2) === 0);
		genders();
		// O holds the guard ability; it statuses the holder, then Skill Swap hands the ability over, whose onUpdate cures it
		ab(O, ability);
		H.ability = 'No Ability';
		const inflict = ability === 'immunity' ? pickOf(['toxic', 'poisongas'], 'toxic')
			: ability === 'limber' ? pickOf(['thunderwave', 'glare', 'stunspore'], 'thunderwave')
			: ability === 'oblivious' ? pickOf(['attract', 'taunt'], 'attract')
			: ability === 'owntempo' ? pickOf(['hurricane', 'dynamicpunch', 'psybeam'], strike())
			: pickOf(['icebeam', 'blizzard', 'icepunch'], 'icebeam');
		set(O, inflict, 'skillswap', strikeAt(H), idle());
		set(H, strike(), idle(), strike(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), ...cycle(4, aggressive, [1, 2, 3])];
	} else if (kind === 'weather') {
		const ability = pick(['raindish', 'icebody', 'raindish', 'icebody']);
		duel(int(2) === 0);
		ab(H, ability);
		const w = ability === 'raindish' ? 'raindance' : 'snowscape';
		const caster = int(2) === 0 ? H : O;
		set(caster, w, strike(), idle(), strike());
		const other = caster === H ? O : H;
		set(other, strikeAt(H), strikeAt(H), idle(), strike());
		if (ability === 'raindish' && int(3) === 0) item(H, 'damprock');
		if (ability === 'icebody' && int(3) === 0) item(H, 'icyrock');
		if (int(3) === 0) item(H, pick(['sitrusberry', 'leftovers'].filter(hasIt)));
		scenario.choices = [full(), hc(caster === H ? 'move 1' : 'move 2', caster === O ? 'move 1' : 'move 1'), ...cycle(8, [2, 3, 4], aggressive)];
	} else if (kind === 'residual') {
		const ability = pick(['moody', 'moody', 'pickup', 'pickup', 'opportunist', 'opportunist']);
		duel(int(2) === 0);
		ab(H, ability);
		if (ability === 'moody') {
			set(H, strike(), idle(), strike(), idle());
			set(O, strikeAt(H), idle(), strikeAt(H), idle());
			scenario.choices = [full(), ...cycle(9, aggressive, aggressive)];
		} else if (ability === 'pickup') {
			// the foe eats a berry (or flings its item) in reach of the holder, which has none
			const v = int(3);
			H.item = '';
			item(O, v === 2 ? pick(['sitrusberry', 'lumberry', 'leftovers', 'mentalherb', 'airballoon', 'focussash'].filter(hasIt)) : pick(['sitrusberry', 'sitrusberry', 'lumberry', 'chestoberry', 'roseliberry'].filter(hasIt)));
			set(O, pickOf(['fling', 'recycle', 'toxic'], idle()), strikeAt(H), idle(), strikeAt(H));
			set(H, strike(), strike(), idle(), strike());
			if (v === 2) O.moves[0] = 'fling';
			O.moves = [...new Set(O.moves)]; while (O.moves.length < 4) { const m = pick(pool.moves); if (!O.moves.includes(m)) O.moves.push(m); }
			scenario.choices = [full(), ...cycle(8, aggressive, [1, 2, 3, 4])];
		} else {
			const boosters = only(['swordsdance', 'nastyplot', 'dragondance', 'calmmind', 'bulkup', 'quiverdance', 'shellsmash', 'irondefense', 'agility', 'bellydrum', 'workup', 'growth', 'curse']);
			set(O, pickOf(boosters, idle()), pickOf(boosters, idle()), strikeAt(H), idle());
			set(H, strike(), idle(), strike(), idle());
			if (int(3) === 0) item(O, 'mirrorherb');
			scenario.choices = [full(), ...cycle(8, aggressive, [1, 2, 3, 1, 2])];
		}
	} else if (kind === 'drain') {
		duel(int(2) === 0);
		ab(H, 'liquidooze');
		const drain = pickOf(['gigadrain', 'drainpunch', 'hornleech', 'drainingkiss', 'paraboliccharge', 'leechlife', 'absorb', 'megadrain', 'oblivionwing', 'bitterblade'], strikeAt(H));
		set(O, drain, pickOf(['leechseed', 'gigadrain', 'drainpunch'], idle()), strikeAt(H), idle());
		set(H, strike(), idle(), strike(), idle());
		scenario.choices = [full(), ...cycle(7, aggressive, [1, 2, 1, 2, 3, 4])];
	} else if (kind === 'recoil') {
		duel(int(2) === 0);
		ab(H, 'rockhead');
		const recoil = only(['bravebird', 'doubleedge', 'flareblitz', 'headsmash', 'wildcharge', 'woodhammer', 'volttackle', 'headcharge', 'wavecrash', 'takedown', 'submission']);
		set(H, pickOf(recoil, strike()), pickOf(recoil, strike()), strike(), idle());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), ...cycle(7, [1, 2, 1, 3], aggressive)];
	} else if (kind === 'priority') {
		duel(false);
		ab(H, 'queenlymajesty');
		const prio = only(['quickattack', 'extremespeed', 'aquajet', 'suckerpunch', 'shadowsneak', 'iceshard', 'machpunch', 'bulletpunch', 'accelerock', 'vacuumwave', 'jetpunch', 'protect', 'grassyglide']);
		set(O, pickOf(prio, strikeAt(H)), pickOf(prio, strikeAt(H)), strikeAt(H), pickOf(['protect', 'detect'], idle()));
		set(H, strike(), pickOf(prio, strike()), idle(), strike());
		scenario.choices = [full(), ...cycle(7, aggressive, [1, 2, 3, 4, 1, 2])];
	} else if (kind === 'boom') {
		const v = int(3);
		duel(int(2) === 0, v === 2 ? 100 : 100, 70);
		const boom = only(['explosion', 'selfdestruct', 'mistyexplosion']);
		if (v < 2) {
			ab(H, 'damp');
			set(O, pick(boom), strikeAt(H), strikeAt(H), pickOf(boom, idle()));
			set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), ...cycle(5, aggressive, [1, 4, 1, 2, 3])];
		} else {
			// an Aftermath holder at 1 HP-ish level meets a Damp holder: Aftermath's damage is cancelled
			steady(H, 6 + int(10), 0); ab(H, 'aftermath'); ab(O, 'damp');
			speciesPair(hIsA, A.level, B.level);
			set(O, pickOf(contactMild.length ? contactMild : mild, strike()), strikeAt(H), idle(), strike());
			set(H, strike(), idle(), strike(), idle());
			scenario.choices = [full(), ...cycle(5, aggressive, aggressive)];
		}
	} else if (kind === 'comatose') {
		const v = int(4);
		duel(int(2) === 0);
		if (v === 3) {
			ab(H, 'earlybird');
			set(H, 'rest', strike(), idle(), strike());
			set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
			scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 2'), ...cycle(6, [1, 2, 2, 3], aggressive)];
		} else {
			ab(H, 'comatose');
			set(H, pickOf(['rest', 'sleeptalk'], idle()), pickOf(['sleeptalk', 'rest'], idle()), strike(), pickOf(['hex', 'toxic'], strike()));
			set(O, pickOf(['hex', 'willowisp', 'toxic'], idle()), strikeAt(H), idle(), strikeAt(H));
			if (v === 0) ab(O, 'baddreams');
			if (v === 1) ab(O, 'effectspore');
			scenario.choices = [full(), ...cycle(8, aggressive, aggressive)];
		}
	}
	return scenario;
}

// A scripted choice that Showdown rejects is repaired rather than the script cut: the step's rejected side gets the next candidate, in the order moves then
// switches, and a step with no candidate left ends the script (the random policy takes over there). 'commits' counts the decision points Showdown has committed.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

// One recording attempt. The tally is restored if it fails, so a repaired script counts once.
function recordOnce(scenario, choices) {
	const before = JSON.stringify(tally);
	commits = 0;
	firstUnsupported = Infinity;
	try {
		return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), cutAt: firstUnsupported };
	} catch (e) {
		tally = JSON.parse(before);
		throw e;
	}
}

function recordScenario(scenario) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		try {
			let r = recordOnce(scenario, choices);
			let cut = false;
			if (r.cutAt !== Infinity) {
				// cut before the turn of the first disable or charge by Cursed Body or Electromorphosis: the tally of the first recording is kept for the abilities'
				// own draws only through the log of the shorter one
				tally = JSON.parse(before);
				const maxTurns = r.cutAt - 1;
				if (maxTurns < 1) return { dropped: true, repairs };
				r = recordOnce(Object.assign({}, scenario, { maxTurns }), choices);
				cut = true;
				if (r.cutAt !== Infinity) return { dropped: true, repairs };
			}
			return { trace: r.trace, scripted: !!choices, cut, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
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
		console.error('usage: node gen-slice10d.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10d-${k}.json`), JSON.stringify(pool[k]));
	}
	install();
	installCounters();
	const kindCount = {};
	let policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, dropped = 0, cutCount = 0;
	const onTeams = new Set();
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		for (let attempt = 0; ; attempt++) {
			try { result = recordScenario(scenario); break; } catch (e) {
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
			}
		}
		if (result.dropped) { dropped++; continue; }
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) cutCount++;
		for (const t of trace.teams) for (const s of t) onTeams.add(s.ability);
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10d-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10d seeds, ${written} traces written (${scripted} scripted), ${dropped} dropped, ${cutCount} cut before a disable or charge, ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	const missing = MINE.filter(id => !onTeams.has(abilityName(id)));
	console.error(missing.length ? `ABILITIES ON NO TEAM: ${missing.join(', ')}` : 'every ability of the phase is on some team');
	for (const id of MINE) console.error(`  ${id}: ${JSON.stringify(tally[id] || {})}`);
	console.error(`  cut recordings (the first try to add disable or charge): ${JSON.stringify(cutTally)}`);
	console.error(`  never triggered: ${MINE.filter(id => !tally[id]).join(', ') || 'none'}`);
}

module.exports = { assign };
