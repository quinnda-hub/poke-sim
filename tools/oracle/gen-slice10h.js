#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10h" (type, ability, stat and move-slot rewrites, and the ability copiers) and records each on Showdown.
//
// Slice 10h adds 30 entries. Moves: Acupressure, Conversion, Conversion 2, Doodle, Double Shock, Entrainment, Forest's Curse, Gastro Acid, Guard Split, Guard Swap, Heart Swap,
// Last Resort, Magic Powder, Mimic, Power Split, Power Trick, Rage Fist, Reflect Type, Retaliate, Role Play, Simple Beam, Sketch, Soak, Speed Swap, Tera Blast, Tera Starstorm.
// Abilities: Trace, Receiver, Power of Alchemy, Lingering Aroma. (Block, Jawlock, Present, Round and Sheer Cold are other phases' work: see docs/handlers.md.)
// About a fifth of the battles are plain random play over teams with the entries sprinkled on the sets; the rest are scripted openings (a pair of choices per decision
// point; the random policy takes over when the script ends, and a script Showdown rejects is cut to its longest accepted prefix):
//   types     a type move (Soak, Conversion, Conversion 2, Forest's Curse, Magic Powder, Reflect Type, Double Shock) then attacks, a switch out and in (the types come back)
//   ability   an ability move (Role Play, Entrainment, Doodle, Simple Beam, Gastro Acid), Trace, Lingering Aroma or a Receiver / Power of Alchemy holder, over varied abilities
//   stats     Guard Split, Power Split, Speed Swap or Power Trick (twice: it undoes itself), attacks, a switch out and in (the stats come back)
//   boosts    Guard Swap, Heart Swap or Acupressure against a foe that sets up
//   slots     Mimic or Sketch after the foe moved, the copied move, a switch out and in; Last Resort after the user's other moves
//   power     Rage Fist after hits taken, Retaliate
//   faint     a low-level user that faints, then Retaliate from the bench
//   tera      Tera Blast and Tera Starstorm, Terastallized (Stellar too)
//
// Showdown has no Simple here (10a's ability): a battle in which a Pokemon holding Simple (Simple Beam, or Trace copying it) is boosted is not written, since the engine
// cannot match it until 10a lands. The tally counts them.
//
// Usage: node gen-slice10h.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10h-<seed>.json and slice10h-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is computed
// by wrapping Showdown's own methods (observation only).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

const NEW_MOVES = [
	'acupressure', 'conversion', 'conversion2', 'doodle', 'doubleshock', 'entrainment', 'forestscurse', 'gastroacid', 'guardsplit', 'guardswap', 'heartswap', 'lastresort',
	'magicpowder', 'mimic', 'powersplit', 'powertrick', 'ragefist', 'reflecttype', 'retaliate', 'roleplay', 'simplebeam', 'sketch', 'soak', 'speedswap', 'terablast', 'terastarstorm',
];
const NEW_ABILITIES = ['trace', 'receiver', 'powerofalchemy', 'lingeringaroma'];
const TYPES = ['Normal', 'Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Fighting', 'Poison', 'Ground', 'Flying', 'Psychic', 'Bug', 'Rock', 'Ghost', 'Dragon', 'Dark', 'Steel', 'Fairy'];

const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';
const teamMoves = new Set();
const teamAbilities = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 10801);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasAb = (id) => pool.abilities.includes(id);
	for (const id of NEW_MOVES) if (!pool.moves.includes(id)) throw new Error(`the pool has no ${id}`);
	for (const id of NEW_ABILITIES) if (!pool.abilities.includes(id)) throw new Error(`the pool has no ${id}`);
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
	const only = (ids) => ids.filter(has);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'encore' && id !== 'taunt' && id !== 'memento' && id !== 'explosion' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && !NEW_MOVES.includes(id) && id !== 'metronome';
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch;
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const inertPool = pool.moves.filter(inert);
	const put = (s, id) => {
		if (!id || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(Boolean))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(inertPool); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { s.ability = abilityName(id); };

	// sprinkle: the slice's moves and abilities on the sets, and a few moves that meet them
	const KIT = only(['earthquake', 'swordsdance', 'nastyplot', 'substitute', 'protect', 'closecombat', 'thunderbolt', 'surf', 'icebeam', 'toxic', 'willowisp', 'recover',
		'bulkup', 'calmmind', 'outrage', 'knockoff', 'uturn', 'stealthrock', 'leechseed', 'taunt', 'trickroom', 'psychic']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) put(s, pick(NEW_MOVES));
		if (int(100) < 18) put(s, pick(NEW_MOVES));
		if (int(100) < 20) put(s, pick(KIT));
		if (int(100) < 9) ab(s, pick(NEW_ABILITIES));
	}
	const kinds = [['random', 22], ['types', 14], ['ability', 16], ['stats', 9], ['boosts', 7], ['slots', 11], ['power', 6], ['faint', 8], ['tera', 7]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const note = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) { for (const m of s.moves) teamMoves.add(m); teamAbilities.add(s.ability); } };
	if (kind === 'random') { note(); return scenario; }

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const teams = (an, bn) => { const pair = [null, null]; pair[aIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, an).join('')}`; pair[bIdx] = `team ${[1, 2, 3, 4, 5, 6].slice(0, bn).join('')}`; return pair; };
	const full = () => teams(6, 6);
	const benchA = (i) => scenario.teams[aIdx][i], benchB = (i) => scenario.teams[bIdx][i];
	const pairOf = (aFaster, levelA, levelB) => {
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, levelA, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, levelB, 0) + 10 : speStat(b, levelB, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const duel = (aFaster, levelA, levelB) => {
		steady(A, levelA || 100, aFaster ? 252 : 0); steady(B, levelB || 100, 0); pairOf(aFaster, levelA || 100, levelB || 100);
		for (const s of [A, B]) { s.evs.hp = 252; s.evs.def = 128; s.evs.spd = 128; } // bulky, so that a script of several turns is not cut by a faint
	};
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 15 ? `${m} terastallize` : m);
	const aFast = int(2) === 0;
	const types = (id) => dex.species.get(id).types;
	const speciesIdOf = (s) => dex.species.get(s.species).id;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(speciesIdOf(s)));
	const pickHit = (l, s) => { const ok = l.filter(id => hits(id, s)); return pick(ok.length ? ok : l); };
	const strike = () => pick(mild);
	const strikeAt = (s) => pickHit(mild, s);
	const contact = mild.filter(id => mv(id).flags.contact);
	const boosters = pool.moves.filter(id => { const m = mv(id); return m.category === 'Status' && m.target === 'self' && m.boosts && Object.values(m.boosts).some(v => v > 0) && inert(id); });
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
	const benchH = (i) => (hIsA ? benchA(i) : benchB(i)), benchO = (i) => (hIsA ? benchB(i) : benchA(i));
	const hc = (h, o) => { const pair = [null, null]; pair[hIsA ? aIdx : bIdx] = h; pair[hIsA ? bIdx : aIdx] = o; return pair; };
	const repeat = (n, h, o) => Array.from({ length: n }, () => hc(h, o));
	const abilityIds = pool.abilities.filter(id => id !== 'noability');
	const cantSuppress = abilityIds.filter(id => dex.abilities.get(id).flags.cantsuppress);
	const interesting = ['intimidate', 'levitate', 'sturdy', 'magicguard', 'clearbody', 'unaware', 'contrary', 'defiant', 'competitive', 'regenerator', 'speedboost', 'moldbreaker',
		'neutralizinggas', 'disguise', 'libero', 'protean', 'flashfire', 'voltabsorb', 'waterabsorb', 'roughskin', 'static', 'flamebody', 'poisonpoint', 'cutecharm', 'multiscale',
		'hugepower', 'drizzle', 'drought', 'sandstream', 'snowwarning', 'trace', 'lingeringaroma', 'magicbounce', 'prankster', 'synchronize', 'effectspore', 'angerpoint', 'berserk']
		.filter(hasAb);
	const anyAb = () => pick(int(100) < 70 && interesting.length ? interesting : abilityIds);

	if (kind === 'types') {
		const x = pick(only(['soak', 'conversion', 'conversion2', 'forestscurse', 'magicpowder', 'reflecttype', 'doubleshock']));
		duel(aFast, 100, 100);
		if (x === 'doubleshock') {
			const el = real.filter(id => types(id).includes('Electric'));
			H.species = speciesName(pick(el));
		}
		if (int(100) < 35) { H.item = ''; if (hasAb('libero') && int(100) < 30) ab(H, 'libero'); }
		set(H, strike(), x, strike(), idle());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (int(100) < 30 && has('roost')) set(O, strikeAt(H), 'roost', idle(), strikeAt(H));
		if (x === 'doubleshock') {
			scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 2', 'move 1'), hc('switch 2', 'move 1'), hc('switch 2', 'move 2'), hc('move 2', 'move 1')];
		} else {
			scenario.choices = [full(), hc('move 1', 'move 1'), hc(teraMaybe('move 2'), teraMaybe('move 2')), hc('move 3', 'move 1'), hc('move 2', 'move 3'), hc('switch 2', 'move 1'),
				hc('switch 2', 'move 2'), hc('move 2', 'move 1'), hc('move 3', 'move 4')];
		}
	} else if (kind === 'ability') {
		const x = pick(['roleplay', 'entrainment', 'doodle', 'simplebeam', 'gastroacid', 'trace', 'lingeringaroma', 'receiver', 'trace', 'lingeringaroma', 'gastroacid']);
		duel(aFast, 100, 100);
		const bH = benchH(1);
		if (x === 'trace' || x === 'lingeringaroma' || x === 'receiver') {
			const name = x === 'receiver' ? pick(['receiver', 'powerofalchemy']) : x;
			ab(H, name); ab(bH, int(2) === 0 ? name : anyAb());
			ab(O, anyAb()); ab(benchO(1), int(100) < 40 ? 'intimidate' : anyAb());
			if (x === 'lingeringaroma') {
				ab(O, int(100) < 25 && cantSuppress.length ? pick(cantSuppress) : anyAb());
				set(O, pick(contact.length ? contact : attacks), pick(contact.length ? contact : attacks), strike(), idle());
				steady(bH, 100, 0); bH.ability = H.ability; ab(bH, name);
				set(H, strike(), idle(), strike(), idle());
				set(bH, strike(), idle(), strike(), idle());
				scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('switch 2', 'move 1'), hc('move 1', 'move 2'), hc('move 3', 'move 1'), hc('switch 2', 'move 2')];
			} else {
				set(H, strike(), idle(), strike(), idle());
				set(O, strike(), idle(), strike(), idle());
				set(bH, strike(), idle(), strike(), idle()); set(benchO(1), strike(), idle(), strike(), idle());
				scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 1'), hc('move 1', 'switch 2'), hc('switch 2', 'move 2'), hc('move 3', 'switch 2'), hc('move 1', 'move 1')];
			}
		} else {
			// the ability moves, over varied abilities
			ab(H, anyAb()); ab(O, anyAb());
			if (x === 'gastroacid' && int(100) < 40 && hasAb('levitate')) ab(O, 'levitate');
			if (x === 'gastroacid' && int(100) < 25 && cantSuppress.length) ab(O, pick(cantSuppress));
			if (x === 'entrainment' && int(100) < 30 && hasAb('intimidate')) ab(H, 'intimidate');
			if (x === 'doodle' && int(100) < 30 && hasAb('intimidate')) ab(O, 'intimidate');
			set(H, strike(), x, strike(), idle());
			set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
			if (x === 'gastroacid' && int(100) < 40) set(O, strikeAt(H), idle(), strikeAt(H), has('earthquake') ? 'earthquake' : strike());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc(teraMaybe('move 2'), 'move 2'), hc('move 3', 'move 3'), hc('move 2', 'move 1'), hc('switch 2', 'move 2'), hc('switch 2', 'move 1'),
				hc('move 2', 'move 4')];
		}
	} else if (kind === 'stats') {
		const x = pick(only(['guardsplit', 'powersplit', 'speedswap', 'powertrick']));
		duel(aFast, 100, 100);
		set(H, x, strike(), x, idle());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (int(100) < 30) { steady(O, 100, int(2) === 0 ? 252 : 0); }
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), hc('move 2', 'move 3'), hc('switch 2', 'move 1'), hc('switch 2', 'move 2'),
			hc('move 2', 'move 1'), hc('move 1', 'move 1')];
	} else if (kind === 'boosts') {
		const x = pick(only(['guardswap', 'heartswap', 'acupressure']));
		duel(aFast, 100, 100);
		const b1 = pick(boosters), b2 = pick(boosters);
		if (x === 'acupressure') {
			set(H, 'acupressure', strike(), idle(), strike());
			set(O, idle(), strikeAt(H), idle(), strikeAt(H));
			steady(O, 100, 0); steady(H, 100, aFast ? 252 : 0);
			if (int(100) < 30) { // every stage maxed out: the 22nd use fails
				set(O, ...quiet.slice(0, 4));
				scenario.choices = [full(), ...repeat(24, 'move 1', 'move 1')];
			} else scenario.choices = [full(), ...repeat(10, 'move 1', 'move ' + (1 + int(4)))];
		} else {
			set(H, x, b1, strike(), idle());
			set(O, b2, b1, strike(), idle());
			scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 3', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'),
				hc('switch 2', 'move 3'), hc('move 1', 'move 1')];
		}
	} else if (kind === 'slots') {
		const x = pick(only(['mimic', 'sketch', 'lastresort', 'mimic', 'sketch']));
		duel(aFast, 100, 100);
		if (x === 'lastresort') {
			const three = [...new Set([strike(), strike(), strike(), strike(), strike()])].slice(0, 3);
			while (three.length < 3) three.push(pick(mild.filter(id => !three.includes(id))));
			set(H, ...three, 'lastresort');
			set(O, idle(), strikeAt(H), idle(), strikeAt(H));
			const early = int(100) < 30;
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move ' + (early ? 4 : 2), 'move 2'), hc('move 3', 'move 2'), hc('move 4', 'move 1'), hc('move 4', 'move 2'), hc('move 4', 'move 1')];
		} else {
			if (x === 'sketch' && real.includes('smeargle')) H.species = 'Smeargle';
			set(H, idle(), x, strike(), idle());
			set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
			if (int(100) < 25) set(O, idle(), strikeAt(H), idle(), 'mimic');
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3'), hc('move 2', 'move 1'), hc('switch 2', 'move 2'), hc('switch 2', 'move 1'),
				hc('move 2', 'move 3'), hc('move 2', 'move 1')];
		}
	} else if (kind === 'power') {
		const x = pick(['ragefist', 'ragefist', 'retaliate']);
		duel(aFast, 100, 100);
		steady(H, 100, aFast ? 252 : 0); H.evs.def = 252; H.evs.spd = 252;
		set(H, x, idle(), strike(), idle());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'),
			hc('move 1', 'move 3')];
	} else if (kind === 'faint') {
		// a user that faints on the first turn, then Retaliate (or Rage Fist) from the bench
		const low = 5 + int(10); // the user is slower, so that its foe's hit comes first
		duel(!hIsA, hIsA ? low : 100, hIsA ? 100 : low);
		const bH = benchH(1);
		steady(bH, 60 + int(41), 0); set(bH, pick(['retaliate', 'retaliate', 'ragefist']), strike(), idle(), strike());
		set(H, strike(), idle(), strike(), idle());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', null), hc('move 1', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 1')];
	} else { // tera
		const stellar = int(100) < 40;
		duel(aFast, 100, 100);
		const phys = real.filter(id => dex.species.get(id).baseStats.atk > dex.species.get(id).baseStats.spa + 20);
		const spec = real.filter(id => dex.species.get(id).baseStats.spa > dex.species.get(id).baseStats.atk + 20);
		H.species = speciesName(pick(int(2) === 0 ? phys : spec));
		H.teraType = stellar ? 'Stellar' : pick(TYPES);
		set(H, 'terablast', 'terastarstorm', strike(), idle());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (int(100) < 40) steady(O, 100, 0);
		scenario.choices = [full(), hc(int(100) < 30 ? 'move 1' : 'move 1 terastallize', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 3'), hc('move 2', 'move 1'),
			hc('move 1', 'move 1'), hc('switch 2', 'move 2')];
	}
	note();
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally: Showdown's own methods, wrapped (observation only)

const newTally = () => ({
	uses: {},
	typeMoves: { typechange: 0, typeadd: 0, doubleShockQuestion: 0, setTypeRefusedTera: 0 },
	abilityChanges: { roleplay: 0, entrainment: 0, doodle: 0, simplebeam: 0, trace: 0, lingeringaroma: 0, traceDraw: 0, gastroacidStarted: 0, gastroacidBlocked: 0, abilityIgnoredByGastro: 0 },
	stats: { guardsplit: 0, powersplit: 0, speedswap: 0, powertrickOn: 0, powertrickOff: 0, storedStatsRestoredOnSwitch: 0 },
	boosts: { guardswap: 0, heartswap: 0, acupressureBoost: 0, acupressureFail: 0 },
	slots: { mimic: 0, mimicRestored: 0, sketch: 0, sketchKept: 0, lastresortHit: 0, lastresortFailed: 0 },
	power: { ragefistBoosted: 0, ragefistPlain: 0, retaliateBoosted: 0, retaliatePlain: 0, terablastTera: 0, terablastStellar: 0, terablastPhysical: 0, terastarstormUsed: 0, terastarstormStellarForme: 0 },
	conversion2: { used: 0, failed: 0 },
	reflecttype: { copied: 0, withAdded: 0 },
	simpleBoost: 0,
});
let tally = newTally();
// the zero counters that can never be reached: Terapagos-Stellar is 10i's forme; the Stellar-forme Tera Starstorm cannot happen here
const STRUCTURAL_ZERO = ['power.terastarstormStellarForme'];

let current = null; // the trace under construction: a set of flags the wrappers raise
const t = () => tally;

function install() {
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const c = t();
		const m = this.activeMove;
		const id = m && m.id;
		if (c) {
			if (args[0] === '-start' && args[2] === 'typechange') {
				c.typeMoves.typechange++;
				if (String(args[3]).includes('???')) c.typeMoves.doubleShockQuestion++;
			}
			if (args[0] === '-start' && args[2] === 'typeadd') c.typeMoves.typeadd++;
			if (args[0] === '-start' && args[2] === 'Mimic') c.slots.mimic++;
			if (args[0] === '-activate' && args[2] === 'move: Sketch') c.slots.sketch++;
			if (args[0] === '-activate' && args[2] === 'move: Guard Split') c.stats.guardsplit++;
			if (args[0] === '-activate' && args[2] === 'move: Power Split') c.stats.powersplit++;
			if (args[0] === '-activate' && args[2] === 'move: Speed Swap') c.stats.speedswap++;
			if (args[0] === '-start' && args[2] === 'Power Trick') c.stats.powertrickOn++;
			if (args[0] === '-end' && args[2] === 'Power Trick') c.stats.powertrickOff++;
			if (args[0] === '-swapboost' && String(args[args.length - 1]).includes('Guard Swap')) c.boosts.guardswap++;
			if (args[0] === '-swapboost' && String(args[args.length - 1]).includes('Heart Swap')) c.boosts.heartswap++;
			if (args[0] === '-boost' && id === 'acupressure') c.boosts.acupressureBoost++;
			if (args[0] === '-fail' && id === 'acupressure') c.boosts.acupressureFail++;
			if ((args[0] === '-fail' || args[0] === '-block') && id === 'gastroacid') c.abilityChanges.gastroacidBlocked++;
			if (args[0] === '-fail' && id === 'conversion2') c.conversion2.failed++;
			if (args[0] === '-start' && args[2] === 'typechange' && args.includes('[from] move: Reflect Type')) {
				c.reflecttype.copied++;
				const foe = this.activePokemon && this.activePokemon.side.foe.active[0];
				if (foe && foe.addedType) c.reflecttype.withAdded++;
			}
			if (args[0] === '-ability' && typeof args[args.length - 1] === 'string') {
				const from = args.find(a => typeof a === 'string' && a.startsWith('[from] '));
				if (from === '[from] move: Role Play') c.abilityChanges.roleplay++;
				if (from === '[from] move: Entrainment') c.abilityChanges.entrainment++;
				if (from === '[from] move: Doodle') c.abilityChanges.doodle++;
				if (from === '[from] move: Simple Beam') c.abilityChanges.simplebeam++;
				if (from === '[from] ability: Trace') c.abilityChanges.trace++;
			}
			if (args[0] === '-activate' && typeof args[2] === 'string' && args[2].includes('Lingering Aroma')) c.abilityChanges.lingeringaroma++;
			if (args[0] === '-endability') c.abilityChanges.gastroacidStarted++;
			if (args[0] === '-damage' && id === 'lastresort') c.slots.lastresortHit++;
			if (args[0] === '-fail' && id === 'lastresort') c.slots.lastresortFailed++;
			if (args[0] === '-damage' && id === 'ragefist' && this.activePokemon) {
				if (this.activePokemon.timesAttacked > 0) c.power.ragefistBoosted++; else c.power.ragefistPlain++;
			}
			if (args[0] === '-damage' && id === 'retaliate' && this.activePokemon) {
				if (this.activePokemon.side.faintedLastTurn) c.power.retaliateBoosted++; else c.power.retaliatePlain++;
			}
			if (args[0] === '-damage' && id === 'terablast' && this.activePokemon && this.activePokemon.terastallized) {
				c.power.terablastTera++;
				if (this.activePokemon.terastallized === 'Stellar') c.power.terablastStellar++;
				if (m.category === 'Physical') c.power.terablastPhysical++;
			}
			if (args[0] === '-damage' && id === 'terastarstorm') c.power.terastarstormUsed++;
			if (args[0] === '-damage' && id === 'terastarstorm' && this.activePokemon && this.activePokemon.species.name === 'Terapagos-Stellar') c.power.terastarstormStellarForme++;
		}
		return add.apply(this, args);
	};
	const addMove = Battle.prototype.addMove;
	Battle.prototype.addMove = function (...args) {
		const c = t();
		if (c && args[0] === 'move' && typeof args[2] === 'string') {
			const mid = dex.moves.get(args[2]).id;
			c.uses[mid] = (c.uses[mid] || 0) + 1;
		}
		return addMove.apply(this, args);
	};
	const setType = Pokemon.prototype.setType;
	Pokemon.prototype.setType = function (newType, enforce) {
		const r = setType.call(this, newType, enforce);
		const c = t();
		if (c && !r && this.terastallized) c.typeMoves.setTypeRefusedTera++;
		return r;
	};
	const sample = Battle.prototype.sample;
	Battle.prototype.sample = function (items) {
		const r = sample.call(this, items);
		const c = t();
		if (c && this.activeMove && this.activeMove.id === 'conversion2') c.conversion2.used++;
		if (c && this.effect && this.effect.id === 'trace') c.abilityChanges.traceDraw++;
		return r;
	};
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (boosts, target, source, effect, ...rest) {
		const tg = target || (this.event && this.event.target);
		if (current && tg && tg.ability === 'simple') current.simpleBoosted = true;
		return boost.call(this, boosts, target, source, effect, ...rest);
	};
	const ignoring = Pokemon.prototype.ignoringAbility;
	Pokemon.prototype.ignoringAbility = function () {
		const r = ignoring.call(this);
		const c = t();
		if (c && r && this.volatiles && this.volatiles.gastroacid && this.isActive) c.abilityChanges.abilityIgnoredByGastro++;
		return r;
	};
	const clearVolatile = Pokemon.prototype.clearVolatile;
	Pokemon.prototype.clearVolatile = function (includeSwitchFlags) {
		const c = t();
		if (c && this.hp) {
			// a slot Mimic made goes back; a slot Sketch made stays (its move is none of the set's)
			if (this.moveSlots.some(ms => ms.virtual)) c.slots.mimicRestored++;
			const own = this.set.moves.map(m => dex.toID(m));
			if (this.baseMoveSlots.some(ms => !own.includes(ms.id))) c.slots.sketchKept++;
			const st = this.storedStats, bs = this.baseStoredStats;
			if (st.atk !== bs.atk || st.def !== bs.def || st.spa !== bs.spa || st.spd !== bs.spd || st.spe !== bs.spe) c.stats.storedStatsRestoredOnSwitch++;
		}
		return clearVolatile.call(this, includeSwitchFlags);
	};
	void current;
}

function recordScenario(scenario) {
	const before = JSON.stringify(tally);
	const attempt = (sc) => {
		current = { simpleBoosted: false };
		const trace = record(sc);
		const flagged = current.simpleBoosted;
		current = null;
		return { trace, flagged };
	};
	try {
		return Object.assign(attempt(scenario), { scripted: !!scenario.choices });
	} catch (e) {
		current = null;
		if (process.env.SLICE10H_VERBOSE) console.error(`cut: ${e.message}`);
		if (!scenario.choices) throw e;
		// the script ran into a request it did not expect (a faint, a pivot): keep its longest prefix that Showdown accepts
		for (let n = scenario.choices.length - 1; n >= 1; n--) {
			tally = JSON.parse(before);
			try {
				return Object.assign(attempt(Object.assign({}, scenario, { choices: scenario.choices.slice(0, n) })), { scripted: true, cut: scenario.choices.length - n });
			} catch (e2) { current = null; /* a shorter prefix */ }
		}
		tally = JSON.parse(before);
		const plain = Object.assign({}, scenario);
		delete plain.choices;
		return Object.assign(attempt(plain), { scripted: false, dropped: e.message });
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10h.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10h-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	const kindCount = {}, kindDropped = {}, kindCut = {};
	let cutCount = 0, simpleSkipped = 0;
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, dropped = 0;
	for (let seed = first; written < count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		const snapshot = JSON.stringify(tally);
		let result;
		try { result = recordScenario(scenario); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		if (result.flagged) { // a Simple holder was boosted: the engine has no Simple (10a). The seed is skipped, its tally with it.
			tally = JSON.parse(snapshot);
			tally.simpleBoost++;
			simpleSkipped++;
			continue;
		}
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		if (result.dropped) {
			dropped++; kindDropped[kind] = (kindDropped[kind] || 0) + 1;
			if (process.env.SLICE10H_VERBOSE) console.error(`seed ${seed} (${kind}): script dropped: ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10h-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10h traces written (${scripted} scripted, ${dropped} scripts dropped, ${simpleSkipped} seeds skipped for a boosted Simple holder), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	console.error(`  dropped by kind: ${JSON.stringify(kindDropped)}`);
	const missingMoves = NEW_MOVES.filter(id => !teamMoves.has(id));
	const missingAbs = NEW_ABILITIES.filter(id => ![...teamAbilities].some(a => dex.abilities.get(a).id === id));
	console.error(missingMoves.length || missingAbs.length ? `ON NO TEAM: ${[...missingMoves, ...missingAbs].join(', ')}` : `all ${NEW_MOVES.length} moves and ${NEW_ABILITIES.length} abilities are on some team`);
	const used = {};
	for (const id of NEW_MOVES) used[id] = tally.uses[id] || 0;
	console.error(`  uses of the new moves: ${JSON.stringify(used)}`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) if (prefix !== 'uses') walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { if (k !== 'uses') console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
