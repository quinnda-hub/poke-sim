#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10k" (one-off move bodies and key translations, second half of the one-off moves) and records each on Showdown.
//
// Slice 10k adds 41 moves: the translation-only ones (Spore, Sleep Powder, Sing, Supersonic, Sweet Kiss, Teeter Dance, Swagger, Toxic Thread, Sand Tomb, Thunder Cage, Wrap,
// Moongeist Beam, Sunsteel Strike, Snipe Shot) and the one-off bodies (Last Respects, Metal Burst, Order Up, Photon Geyser, Pollen Puff, Power Swap, Psych Up, Quash, Rage
// Powder, Revelation Dance, Reversal, Sandsear Storm, Shadow Force, Shell Side Arm, Sky Attack, Snore, Spite, Spit Up, Steel Roller, Swallow, Topsy-Turvy,
// Tri Attack, Triple Kick, Water Pledge, Water Shuriken, Water Spout, Wildbolt Storm). Splash is not accepted (no executable shape for a status move with no effect).
// The translation also lets in three moves of phase 10j (Hypnosis, Confuse Ray, Flatter), which share the sleep and confusion shapes.
//
// About 16% of the battles are plain random play with the moves sprinkled on the sets; the rest are scripted openings of one kind each (a pair of choices per decision
// point; the random policy takes over when the script ends, and a script Showdown rejects is repaired, as 9j's):
//   sleep       the sleep moves against Insomnia, Overcoat, a Grass type; Snore awake and asleep
//   confuse     the confusion moves (Swagger at +6, on a confused foe), Toxic Thread against a Steel type and a poisoned foe
//   bind        Sand Tomb, Thunder Cage and Wrap, with the foe trying to switch
//   ignore      Moongeist Beam, Sunsteel Strike and Photon Geyser against abilities that break (Sturdy, Multiscale, Solid Rock, Filter, Levitate, Flash Fire, Disguise)
//   swapboost   Power Swap, Psych Up and Topsy-Turvy against stages and Focus Energy
//   stockpile   Stockpile, Spit Up and Swallow, with and without layers
//   hp          Reversal, Water Spout and Last Respects (after a faint)
//   metalburst  Metal Burst before and after the foe moves
//   charge      Shadow Force and Sky Attack against Protect, Substitute and a Power Herb
//   misc        Pollen Puff, Quash, Rage Powder, Snipe Shot, Order Up, Tri Attack, Triple Kick, Water Shuriken, Water Pledge, Spite
//   wind        Wildbolt Storm and Sandsear Storm in rain
//   terrain     Steel Roller with and without a terrain, and a Substitute
//   shell       Revelation Dance (Tera, Roost) and Shell Side Arm (equal stats: the tie draws)
//
// Usage: node gen-slice10k.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10k-<seed>.json and slice10k-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is
// computed by wrapping Showdown's own methods (observation only).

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

// the 41 moves of the phase
const MINE = ['lastrespects', 'metalburst', 'moongeistbeam', 'orderup', 'photongeyser', 'pollenpuff', 'powerswap', 'psychup', 'quash', 'ragepowder', 'revelationdance', 'reversal',
	'sandsearstorm', 'sandtomb', 'shadowforce', 'shellsidearm', 'sing', 'skyattack', 'sleeppowder', 'snipeshot', 'snore', 'spite', 'spitup', 'spore', 'steelroller',
	'sunsteelstrike', 'supersonic', 'swagger', 'swallow', 'sweetkiss', 'teeterdance', 'thundercage', 'topsyturvy', 'toxicthread', 'triattack', 'triplekick', 'waterpledge',
	'watershuriken', 'waterspout', 'wildboltstorm', 'wrap'];
const WITH10J = ['hypnosis', 'confuseray', 'flatter'];

let lastKind = 'random';
const teamMoves = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100071);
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
	const speciesName = (id) => dex.species.get(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const only = (ids) => ids.filter(has);
	const itemsOnly = (ids) => ids.filter(hasIt);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !MINE.includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !MINE.includes(m.id) && !['counter', 'mirrorcoat', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const put = (s, id) => {
		if (!id || !has(id) || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const species = (s, id) => { s.species = speciesName(id); };

	// sprinkle: the moves of the phase on random teams, and what meets them
	const KIT = MINE.concat(WITH10J, ['stockpile', 'swordsdance', 'nastyplot', 'focusenergy', 'raindance', 'electricterrain', 'substitute', 'protect', 'rest', 'sleeptalk']);
	const SPRINKLE = itemsOnly(['lumberry', 'chestoberry', 'sitrusberry', 'focussash', 'powerherb', 'leftovers', 'mentalherb', 'lifeorb', 'redcard', 'ejectbutton', 'weaknesspolicy',
		'airballoon', 'lightclay', 'widelens']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 30) item(s, pick(SPRINKLE));
		if (int(100) < 55) put(s, pick(MINE));
		if (int(100) < 20) put(s, pick(MINE));
		if (int(100) < 12) put(s, pick(WITH10J));
		if (int(100) < 15) put(s, pick(KIT));
		if (int(100) < 6) ab(s, pick(['insomnia', 'overcoat', 'sturdy', 'multiscale']));
	}
	const kinds = [
		['random', 16], ['sleep', 8], ['confuse', 8], ['bind', 5], ['ignore', 6], ['swapboost', 7], ['stockpile', 6], ['hp', 6], ['metalburst', 6], ['charge', 6],
		['misc', 12], ['wind', 4], ['terrain', 4], ['shell', 3], ['spite', 3],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const noteMoves = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) for (const m of s.moves) teamMoves.add(m); };
	if (kind === 'random') { noteMoves(); return scenario; }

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
	// H is faster when hFast; the holder is the bulky one (the foe is weaker), so that a script of 9 turns mostly ends before a faint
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
	const idle = () => pick(quiet);
	const teraMaybe = (m) => (int(100) < 10 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const ofType = (t) => real.filter(id => dex.species.get(id).types.includes(t));
	const choose = (ids) => pick(only(ids));
	const boostMoves = only(['swordsdance', 'nastyplot', 'calmmind', 'bulkup', 'dragondance', 'agility', 'quiverdance', 'shellsmash', 'curse']);

	if (kind === 'sleep') {
		const v = int(6);
		duel(int(2) === 0);
		const sl = choose(['spore', 'sleeppowder', 'sing', 'hypnosis', 'spore', 'sing']);
		set(H, sl, 'snore', strike(), has('rest') ? 'rest' : idle());
		set(O, choose(['spore', 'sleeppowder', 'sing', 'hypnosis']), 'snore', strikeAt(H), idle());
		if (v === 0) ab(O, 'insomnia');
		else if (v === 1) ab(O, 'overcoat');
		else if (v === 2) { const g = ofType('Grass'); if (g.length) species(O, pick(g)); }
		else if (v === 3) ab(H, 'insomnia');
		else if (v === 4) item(O, pick(itemsOnly(['lumberry', 'chestoberry', 'mentalherb', ''])));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), ...cycle(10, [1, 2, 2, 3, 4], [1, 2, 2, 3, 4])];
	} else if (kind === 'confuse') {
		const v = int(5);
		duel(int(2) === 0);
		const cf = choose(['supersonic', 'sweetkiss', 'teeterdance', 'swagger', 'confuseray', 'flatter', 'swagger', 'teeterdance']);
		set(H, cf, 'toxicthread', choose(['swagger', 'supersonic', 'sweetkiss']), strike());
		set(O, choose(['swagger', 'flatter', 'confuseray']), strikeAt(H), strike(), idle());
		if (v === 0) { const s = ofType('Steel'); if (s.length) species(O, pick(s)); }
		else if (v === 1) { const s = ofType('Poison'); if (s.length) species(O, pick(s)); }
		else if (v === 2) ab(O, 'contrary');
		else if (v === 3) { H.moves = ['swagger', 'swagger', 'swagger', 'toxicthread'].filter(has); set(H, ...H.moves, 'swagger'); }
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'bind') {
		duel(int(2) === 0);
		set(H, choose(['sandtomb', 'thundercage', 'wrap']), choose(['wrap', 'sandtomb', 'thundercage']), strikeAt(O), idle());
		set(O, strikeAt(H), strikeAt(H), idle(), has('uturn') ? 'uturn' : idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'switch 2'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'ignore') {
		const v = int(7);
		duel(int(2) === 0);
		const ig = choose(['moongeistbeam', 'sunsteelstrike', 'photongeyser', 'moongeistbeam', 'sunsteelstrike', 'photongeyser']);
		set(H, ig, choose(['moongeistbeam', 'sunsteelstrike', 'photongeyser']), choose(['swordsdance', 'nastyplot', 'calmmind', 'bulkup']), strike());
		set(O, strikeAt(H), strikeAt(H), idle(), idle());
		const breakers = ['sturdy', 'multiscale', 'solidrock', 'filter', 'levitate', 'flashfire', 'unaware'];
		if (v < 6) ab(O, breakers[v]);
		else { species(O, 'mimikyu'); ab(O, 'disguise'); }
		if (v === 0 || v === 1) { O.evs.hp = 252; }
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 4 === 3 ? 2 : k % 3)}`, `move ${1 + (k % 3)}`))];
	} else if (kind === 'swapboost') {
		const v = int(4);
		duel(int(2) === 0);
		set(H, choose(['powerswap', 'psychup', 'topsyturvy']), choose(['powerswap', 'psychup', 'topsyturvy']), choose(['powerswap', 'psychup', 'topsyturvy']), boostMoves.length ? pick(boostMoves) : strike());
		set(O, ...[pick(boostMoves), pick(boostMoves), has('focusenergy') ? 'focusenergy' : strikeAt(H), strikeAt(H)]);
		if (v === 1) { set(H, 'psychup', 'focusenergy', pick(boostMoves), strike()); set(O, 'focusenergy', pick(boostMoves), 'psychup', strikeAt(H)); }
		if (v === 2) { set(H, 'powerswap', 'topsyturvy', pick(boostMoves), strike()); set(O, pick(boostMoves), pick(boostMoves), 'powerswap', strikeAt(H)); }
		scenario.choices = [full(), hc('move 4', 'move 1'), hc('move 4', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'stockpile') {
		const v = int(6);
		duel(int(2) === 0);
		set(H, 'stockpile', 'spitup', 'swallow', strike());
		set(O, strikeAt(H), strikeAt(H), idle(), idle());
		const scripts = [
			['move 1', 'move 1', 'move 2'], ['move 1', 'move 1', 'move 1', 'move 3'], ['move 2', 'move 3', 'move 1', 'move 3', 'move 2'], ['move 1', 'move 3', 'move 1', 'move 1', 'move 3'],
			['move 1', 'move 1', 'move 1', 'move 1', 'move 2', 'move 3'], ['move 1', 'move 2', 'move 1', 'move 1', 'move 2', 'move 3'],
		];
		scenario.choices = [full(), ...scripts[v].map((m, k) => hc(m, `move ${1 + (k % 2)}`)), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
		if (v === 5) item(H, 'sitrusberry');
	} else if (kind === 'hp') {
		const v = int(4);
		if (v === 3) {
			// Last Respects: H leads at level 5 and faints, its bench member (party order after the faint) uses the move
			duel(true, 100, 100);
			H.level = 5;
			const b1 = benchH(1);
			steady(b1, 100, 0);
			set(H, strike(), idle(), idle(), idle());
			set(b1, 'lastrespects', strike(), idle(), idle());
			set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', null), ...Array.from({ length: 8 }, (_, k) => hc('move 1', `move ${1 + (k % 3)}`))];
		} else {
			duel(int(2) === 0, 100, 100);
			set(H, v === 2 ? 'waterspout' : 'reversal', v === 2 ? 'reversal' : 'waterspout', strike(), idle());
			set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
			item(O, pick(itemsOnly(['', 'lifeorb', 'choiceband', 'choicespecs'])));
			O.level = 100;
			scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 2)}`, `move ${1 + (k % 3)}`))];
		}
	} else if (kind === 'metalburst') {
		const v = int(4);
		duel(v >= 2); // H is slower for v < 2: the foe hits first and Metal Burst answers; faster, it fails (nothing hit it yet)
		set(H, 'metalburst', strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		if (v === 3) set(O, strikeAt(H), idle(), idle(), idle());
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(k % 4 === 3 ? 'move 2' : 'move 1', `move ${1 + (k % 3)}`))];
	} else if (kind === 'charge') {
		const v = int(5);
		duel(int(2) === 0);
		item(H, v === 1 ? 'powerherb' : '');
		set(H, choose(['shadowforce', 'skyattack', 'shadowforce', 'skyattack']), choose(['skyattack', 'shadowforce']), strike(), idle());
		set(O, has('protect') ? 'protect' : idle(), has('substitute') ? 'substitute' : idle(), strikeAt(H), strikeAt(H));
		if (v === 2) set(O, strikeAt(H), strikeAt(H), idle(), has('protect') ? 'protect' : idle());
		if (v === 3) { item(O, 'focussash'); set(O, strikeAt(H), strikeAt(H), has('substitute') ? 'substitute' : idle(), idle()); }
		scenario.choices = [full(), hc('move 1', 'move 3'), hc('move 1', 'move 1'), hc('move 2', 'move 4'), hc('move 2', 'move 2'), ...cycle(8, [1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'misc') {
		const group = only(['pollenpuff', 'quash', 'ragepowder', 'snipeshot', 'orderup', 'triattack', 'triplekick', 'watershuriken', 'waterpledge', 'topsyturvy', 'spite', 'snore']);
		const v = int(4);
		duel(int(2) === 0);
		const a = [...group].sort(() => rnd() - 0.5).slice(0, 4);
		set(H, ...a);
		set(O, strikeAt(H), strikeAt(H), idle(), idle());
		if (v === 0) item(O, 'focussash');
		if (v === 1 && has('substitute')) set(O, strikeAt(H), 'substitute', strikeAt(H), idle());
		scenario.choices = [full(), ...cycle(11, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'wind') {
		const v = int(3);
		duel(int(2) === 0);
		set(H, choose(['wildboltstorm', 'sandsearstorm']), choose(['sandsearstorm', 'wildboltstorm']), has('raindance') ? 'raindance' : idle(), strike());
		set(O, strikeAt(H), has('raindance') ? 'raindance' : idle(), strikeAt(H), idle());
		if (v === 1) ab(H, 'drizzle');
		scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 3'), ...cycle(8, [1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'terrain') {
		const v = int(3);
		duel(int(2) === 0);
		const tm = choose(['electricterrain', 'grassyterrain', 'mistyterrain', 'psychicterrain']);
		set(H, 'steelroller', strike(), idle(), has('substitute') && v === 2 ? 'substitute' : idle());
		set(O, strikeAt(H), strikeAt(H), has('substitute') ? 'substitute' : idle(), tm);
		if (v === 2) scenario.choices = [full(), hc('move 1', 'move 4'), hc('move 1', 'move 3'), ...cycle(9, [1, 2, 4], [1, 2, 3, 4])];
		else scenario.choices = [full(), hc('move 1', 'move 4'), hc('move 1', 'move 1'), ...cycle(9, [1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'shell') {
		const v = int(4);
		duel(int(2) === 0);
		if (v < 2) {
			// equal Attack and Special Attack against equal Defense and Special Defense: Mew against Mew, the tie draws randomChance(1, 2)
			species(H, 'mew'); species(O, 'mew');
			for (const s of [H, O]) { s.nature = 'Hardy'; s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe: s === H ? 128 : 0 }; s.level = 100; }
			set(H, 'shellsidearm', has('swordsdance') ? 'swordsdance' : strike(), has('nastyplot') ? 'nastyplot' : strike(), 'revelationdance');
			set(O, strikeAt(H), strikeAt(H), idle(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 3', 'move 2'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3])];
		} else {
			set(H, 'revelationdance', has('roost') ? 'roost' : idle(), 'shellsidearm', strike());
			set(O, strikeAt(H), strikeAt(H), idle(), idle());
			scenario.choices = [full(), ...Array.from({ length: 4 }, (_, k) => hc(v === 3 && k === 1 ? 'move 2 terastallize' : 'move 1', `move ${1 + (k % 3)}`)), ...cycle(7, [1, 2, 3], [1, 2, 3])];
		}
	} else if (kind === 'spite') {
		duel(int(2) === 0);
		set(H, 'spite', strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), ...Array.from({ length: 4 }, (_, k) => hc('move 1', `move ${1 + (k % 2)}`)), ...cycle(8, [1, 2, 4], [1, 2, 3])];
	}
	noteMoves();
	return scenario;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	const t = { used: {}, ok: {}, failed: {}, sp: {} };
	for (const m of MINE.concat(WITH10J)) { t.used[m] = 0; t.ok[m] = 0; t.failed[m] = 0; }
	for (const k of ['sleepApplied', 'sleepImmune', 'snoreAsleep', 'snoreAwake', 'confusionApplied', 'swaggerAtPlus6', 'toxicThreadStatusFailed', 'toxicThreadOk', 'bound', 'ignoredBreakable',
		'photonPhysical', 'photonSpecial', 'powerSwapBoosted', 'powerSwapZero', 'psychUpFocus', 'topsyBoosted', 'topsyZero', 'spitUp1', 'spitUp2', 'spitUp3', 'swallow1', 'swallow2',
		'swallow3', 'swallowNone', 'reversalLow', 'reversalHigh', 'lastRespectsFainted', 'metalBurstHit', 'metalBurstFail', 'chargeTurn', 'chargeHit', 'chargeVsProtect', 'chargeVsSub',
		'terrainCleared', 'terrainNone', 'steelRollerOnSub', 'shellPhysical', 'shellSpecial', 'shellTie', 'revelationTera', 'spiteDeducted', 'spiteFailed', 'triAttackBrn',
		'triAttackPar', 'triAttackFrz', 'windInRain', 'tripleKickHit3', 'metalBurstOnSub']) t.sp[k] = 0;
	return t;
}

function install() {
	const c = () => tally;
	const bump = (k) => { if (tally) tally.sp[k]++; };
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const foe = pokemon.side && pokemon.side.foe && pokemon.side.foe.active[0];
		if (t && id in t.used) {
			t.used[id]++;
			if (id === 'snore') bump(pokemon.status === 'slp' ? 'snoreAsleep' : 'snoreAwake');
			if (id === 'swagger' && foe && foe.boosts.atk >= 5) bump('swaggerAtPlus6');
			if (id === 'toxicthread' && foe && (foe.status || foe.hasType('Steel') || foe.hasType('Poison'))) bump('toxicThreadStatusFailed');
			if (['moongeistbeam', 'sunsteelstrike', 'photongeyser'].includes(id) && foe && foe.getAbility().flags.breakable) bump('ignoredBreakable');
			if (id === 'photongeyser') {
				const atk = pokemon.getStat('atk', false, true), spa = pokemon.getStat('spa', false, true);
				bump(atk > spa ? 'photonPhysical' : 'photonSpecial');
			}
			if (id === 'powerswap' && foe) bump(foe.boosts.atk || foe.boosts.spa || pokemon.boosts.atk || pokemon.boosts.spa ? 'powerSwapBoosted' : 'powerSwapZero');
			if (id === 'psychup' && foe && foe.volatiles.focusenergy) bump('psychUpFocus');
			if (id === 'topsyturvy' && foe) bump(Object.values(foe.boosts).some(x => x) ? 'topsyBoosted' : 'topsyZero');
			if (id === 'spitup' && pokemon.volatiles.stockpile) bump(`spitUp${pokemon.volatiles.stockpile.layers}`);
			if (id === 'swallow') bump(pokemon.volatiles.stockpile ? `swallow${pokemon.volatiles.stockpile.layers}` : 'swallowNone');
			if (id === 'reversal') bump(pokemon.hp * 3 <= pokemon.maxhp ? 'reversalLow' : 'reversalHigh');
			if (id === 'lastrespects' && pokemon.side.totalFainted > 0) bump('lastRespectsFainted');
			if (id === 'steelroller') bump(this.battle.field.terrain ? 'terrainCleared' : 'terrainNone');
			if (id === 'steelroller' && foe && foe.volatiles.substitute && this.battle.field.terrain) bump('steelRollerOnSub');
			if (id === 'revelationdance' && pokemon.terastallized) bump('revelationTera');
			if (id === 'metalburst' && foe && foe.volatiles.substitute) bump('metalBurstOnSub');
			if ((id === 'wildboltstorm' || id === 'sandsearstorm') && foe && ['raindance', 'primordialsea'].includes(foe.effectiveWeather())) bump('windInRain');
			if (id === 'spite' && foe && foe.lastMove) {
				const slot = foe.getMoveData(foe.lastMove.id);
				bump(slot && slot.pp > 0 ? 'spiteDeducted' : 'spiteFailed');
			}
		}
		const r = useMove.call(this, move, pokemon, options);
		if (t && id in t.used) {
			if (r) t.ok[id]++; else t.failed[id]++;
			if (id === 'metalburst') bump(r ? 'metalBurstHit' : 'metalBurstFail');
			if (id === 'shellsidearm') bump(this.battle.activeMove && this.battle.activeMove.category === 'Physical' ? 'shellPhysical' : 'shellSpecial');
		}
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id, t = c(), fx = sourceEffect || this.battle.effect;
		const r = addVolatile.call(this, status, source, sourceEffect, ...rest);
		if (t && r && fx) {
			if (id === 'confusion' && ['supersonic', 'sweetkiss', 'teeterdance', 'swagger', 'confuseray', 'flatter'].includes(fx.id)) bump('confusionApplied');
			if (id === 'partiallytrapped' && ['sandtomb', 'thundercage', 'wrap'].includes(fx.id)) bump('bound');
		}
		return r;
	};
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const t = c(), id = status && (status.id || status), fx = sourceEffect || this.battle.effect;
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		if (t && id === 'slp' && fx && ['spore', 'sleeppowder', 'sing', 'hypnosis'].includes(fx.id)) bump(r ? 'sleepApplied' : 'sleepImmune');
		if (t && fx && fx.id === 'toxicthread' && r) bump('toxicThreadOk');
		const tri = { brn: 'triAttackBrn', par: 'triAttackPar', frz: 'triAttackFrz' }[this.status];
		if (t && r && tri && !sourceEffect && this.battle.activeMove && this.battle.activeMove.id === 'triattack') bump(tri);
		return r;
	};
	const runImmunity = Pokemon.prototype.runStatusImmunity;
	Pokemon.prototype.runStatusImmunity = function (type, message) {
		const r = runImmunity.call(this, type, message);
		const am = this.battle.activeMove;
		if (tally && !r && am && ['spore', 'sleeppowder', 'sing', 'hypnosis'].includes(am.id)) bump('sleepImmune');
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t) {
			const [kind, who, what] = args;
			if (kind === '-prepare' && ['Shadow Force', 'Sky Attack'].includes(args[2])) bump('chargeTurn');
			if (kind === '-activate' && args[2] === 'move: Spite') { /* counted at the call */ }
			if (kind === '-fieldend' && String(what).includes('Terrain') && this.activeMove && this.activeMove.id === 'steelroller') { /* counted at the call */ }
			void who;
		}
		return add.apply(this, args);
	};
	const getDamage = BattleActions.prototype.getDamage;
	BattleActions.prototype.getDamage = function (source, target, move, suppressMessages) {
		const r = getDamage.call(this, source, target, move, suppressMessages);
		const id = typeof move === 'string' ? move : move.id;
		if (tally && r && target) {
			if (['shadowforce', 'skyattack'].includes(id)) { bump('chargeHit'); if (target.volatiles.substitute) bump('chargeVsSub'); }
			if (id === 'triplekick' && move.hit === 3) bump('tripleKickHit3');
		}
		return r;
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const tgt = Array.isArray(target) ? target[0] : target;
		if (tally && eventid === 'TryHit' && tgt && tgt.volatiles.protect && sourceEffect && ['shadowforce', 'skyattack'].includes(sourceEffect.id)) bump('chargeVsProtect');
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const randomChance = Battle.prototype.randomChance;
	Battle.prototype.randomChance = function (numerator, denominator) {
		if (tally && this.activeMove && this.activeMove.id === 'shellsidearm' && numerator === 1 && denominator === 2) bump('shellTie');
		return randomChance.call(this, numerator, denominator);
	};
}

// A scripted choice that Showdown rejects (a move disabled, a locked move that only accepts move 1, a request for a switch after a faint) is repaired
// rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no candidate left ends the script
// (the random policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step that is being rejected.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

// Metal Burst on a Substitute subtracts a float (1.5 times an odd damage), which leaves half a point of HP on the Substitute: a trace's `hp` is an integer and the
// engine's state holds one, so such a battle is recorded again with another policy seed (and, failing that, without the move)
function fractionalSubstitute(trace) {
	return /"substitute":\{[^}]*"hp":\d+\.\d/.test(JSON.stringify(trace));
}

function recordScenario(scenario, rnd) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		try {
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			if (fractionalSubstitute(trace)) throw new Error('fractional substitute');
			// Showdown takes `move 1 terastallize` for a Pokemon locked into a charge move although its request does not offer it, and the trace's choices must be legal:
			// a scripted choice that is not in the step's legal list loses its `terastallize` and the battle is recorded again
			let fixed = false;
			if (choices) {
				trace.steps.forEach((st, i) => {
					[0, 1].forEach(side => {
						const ch = st.chosen[side];
						if (ch && st.legal[side] && !st.legal[side].includes(ch) && i < choices.length && / terastallize$/.test(choices[i][side])) {
							choices[i][side] = choices[i][side].replace(/ terastallize$/, '');
							fixed = true;
						}
					});
				});
			}
			if (fixed) { tally = JSON.parse(before); continue; }
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10K_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
			void rnd;
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10k.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10k-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0;
	let policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		// the random policy can pick a switch that record.js's legal list offers and Showdown then refuses (a script's own rejection is repaired inside), and Metal Burst
		// can meet a Substitute: the battle is recorded again with another policy seed, and from the fourth attempt without Metal Burst
		for (let attempt = 0; ; attempt++) {
			try { result = recordScenario(scenario, null); break; } catch (e) {
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				if (process.env.SLICE10K_VERBOSE || e.message !== 'fractional substitute') console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
				if (attempt >= 3) {
					scenario = JSON.parse(JSON.stringify(scenario));
					for (const team of scenario.teams) for (const s of team) s.moves = s.moves.map(m => m === 'metalburst' ? 'tackle' : m);
				}
			}
		}
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10k-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10k seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const missing = MINE.concat(WITH10J).filter(m => !teamMoves.has(m) && pool.moves.includes(m));
	console.error(missing.length ? `ON NO TEAM: ${missing.join(', ')}` : 'every move of the phase is on some team');
	const notUsed = MINE.filter(m => pool.moves.includes(m) && !tally.used[m]);
	console.error(notUsed.length ? `NEVER USED: ${notUsed.join(', ')}` : 'every move of the phase was used');
	const neverOk = MINE.filter(m => pool.moves.includes(m) && tally.used[m] && !tally.ok[m]);
	console.error(neverOk.length ? `never succeeded (expected for Quash and Rage Powder, which fail in singles): ${neverOk.join(', ')}` : 'every move of the phase succeeded at least once');
	console.error(`  used: ${JSON.stringify(tally.used)}`);
	console.error(`  ok: ${JSON.stringify(tally.ok)}`);
	console.error(`  failed: ${JSON.stringify(tally.failed)}`);
	console.error(`  triggers: ${JSON.stringify(tally.sp)}`);
	const zeros = Object.entries(tally.sp).filter(([, v]) => v === 0).map(([k]) => k);
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
