#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10i" (formes with stats, and the boost, faint and switch-in abilities) and records each on Showdown.
//
// Slice 10i accepts 32 abilities, 2 moves (Aura Wheel, Relic Song) and one species (Shaymin-Sky, through its freeze):
//   forme changes   Shields Down, Zero to Hero, Tera Shift, Tera Shell, Teraform Zero, Ice Face, Hunger Switch, Gulp Missile, Relic Song, Aura Wheel, Shaymin-Sky's freeze
//   boosts          Angerpoint, Competitive, Steadfast, Download, Intrepid Sword, Supersweet Syrup, Battle Bond, Soul-Heart, Chilling Neigh, Grim Neigh, As One (both)
//   switch-in       Anticipation, Forewarn, Frisk, Costar, Curious Medicine, Fullmetal Body
//   other           Shed Skin, Slow Start, Stall, Truant, Sticky Hold, Flower Veil
// About 30% of the battles are plain random play with the entries sprinkled on the sets; the rest are scripted openings of one kind each (a pair of choices per
// decision point; the random policy takes over when the script ends, and a rejected script step is repaired, as 9j does):
//   shields     Minior (every colour) with Shields Down against hits, a heal, statuses and a switch
//   hero        Palafin with Zero to Hero, switched out and in
//   terapagos   Terapagos (Tera Shift, Tera Shell, Teraform Zero): multi-hit and weak hits at full HP, a weather or terrain, Terastallization, hazards, a faint
//   iceface     Eiscue (Ice Face) against Physical and Special hits, crits, a multi-hit move, Substitute and snow
//   morpeko     Morpeko (Hunger Switch) with Aura Wheel, switches and Terastallization
//   gulp        Cramorant (Gulp Missile) with Surf above and below half HP, hit back
//   meloetta    Meloetta with Relic Song
//   bond        Greninja-Bond (Battle Bond) KOing weak foes
//   sword       Zacian (Intrepid Sword), switched out and in
//   syrup       Hydrapple (Supersweet Syrup) switched in against a Substitute and not
//   asone       Calyrex-Ice and Calyrex-Shadow (As One) against berry holders, with KOs
//   neigh       Glastrier, Spectrier, Soul-Heart and Competitive holders with KOs by a move and by other damage
//   switchin    Download, Forewarn, Anticipation, Frisk, Costar and Curious Medicine switched in against varied foes
//   truant      Truant against a recharge move, flinches and a pivot; Slow Start; Stall against priority and Quick Claw
//   statuses    Shed Skin, Sticky Hold (Knock Off, Trick, Thief), Flower Veil (a Tera Grass holder), Full Metal Body, Anger Point (crits), Steadfast (flinches)
//   shaymin     Shaymin-Sky Terastallized to Water against Ice moves, until it freezes
//
// Usage: node gen-slice10i.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10i-<seed>.json and slice10i-{moves,species,abilities,items}.json (copies of the pool). A tally of each entry's trigger is printed to
// stderr, read from Showdown's own log (and, where the log has no line, by wrapping its methods: observation only).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

let lastKind = 'random';
const teamMoves = new Set();

// the abilities of this slice that any Pokemon can hold (the others are tied to a species)
const FREE = ['angerpoint', 'anticipation', 'competitive', 'costar', 'curiousmedicine', 'download', 'flowerveil', 'forewarn', 'frisk', 'fullmetalbody', 'intrepidsword',
	'shedskin', 'slowstart', 'soulheart', 'stall', 'steadfast', 'stickyhold', 'supersweetsyrup', 'truant', 'chillingneigh', 'grimneigh', 'asoneglastrier', 'asonespectrier'];
// the abilities of this slice's formes, with the species that hold them
const FORMES = {
	shieldsdown: ['minior', 'miniorblue', 'miniorgreen', 'miniorindigo', 'miniororange', 'miniorviolet', 'minioryellow'],
	zerotohero: ['palafin'], terashift: ['terapagos'], iceface: ['eiscue'], hungerswitch: ['morpeko'], gulpmissile: ['cramorant'], battlebond: ['greninjabond'],
};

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
	const speciesName = (id) => dex.species.get(id).name;
	const only = (ids) => ids.filter(has);
	const itemsOnly = (ids) => ids.filter(hasIt);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const physical = attacks.filter(id => mv(id).category === 'Physical');
	const special = attacks.filter(id => mv(id).category === 'Special');
	const flinchers = pool.moves.filter(id => mv(id).category !== 'Status' && (mv(id).secondaries || []).some(x => x.volatileStatus === 'flinch') && mv(id).priority === 0 && !mv(id).flags.charge && !mv(id).flags.recharge);
	const multiHit = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.multihit && m.priority === 0 && !m.selfdestruct && !m.flags.charge; });
	const inertPool = pool.moves.filter(id => inert(id) && mv(id).category === 'Status' ? quiet.includes(id) : inert(id));
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet.length ? quiet : inertPool); if (!s.moves.includes(m)) s.moves.push(m); }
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
	const species = (s, id) => { if (hasSp(id)) s.species = speciesName(id); };
	const tera = (s, t) => { s.teraType = t; };

	// every battle: the entries sprinkled on the sets, with the moves and items they meet
	const KIT = only(['frostbreath', 'focusenergy', 'knockoff', 'trick', 'thief', 'willowisp', 'toxic', 'thunderwave', 'hyperbeam', 'gigaimpact', 'explosion', 'selfdestruct',
		'memento', 'snowscape', 'sunnyday', 'stealthrock', 'substitute', 'populationbomb', 'icebeam', 'roar', 'uturn', 'bugbite', 'fling', 'leechseed', 'swordsdance', 'bellydrum',
		'taunt', 'protect', 'electricterrain', 'grassyterrain', 'flowertrick', 'aurawheel', 'relicsong', 'surf', 'confuseray', 'recover', 'rest']).concat(flinchers.slice(0, 40).filter(() => int(5) === 0));
	const SPRINKLE = itemsOnly(['sitrusberry', 'lumberry', 'quickclaw', 'stickybarb', 'leftovers', 'flameorb', 'toxicorb', 'lifeorb', 'focussash', 'mentalherb', 'boosterenergy', 'airballoon', 'chestoberry']);
	const freePool = FREE.filter(hasAb);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 30) ab(s, pick(freePool));
		if (int(100) < 50) put(s, pick(KIT));
		if (int(100) < 25) put(s, pick(KIT));
		if (int(100) < 35) item(s, pick(SPRINKLE));
		// a holder of a forme ability sits on a species that can use it
		if (int(100) < 7) { const k = pick(Object.keys(FORMES).filter(a => hasAb(a))); const sp = pick(FORMES[k].filter(hasSp)); if (sp) { species(s, sp); ab(s, k); } }
	}
	const kinds = [
		['random', 30], ['shields', 6], ['hero', 3], ['terapagos', 7], ['iceface', 5], ['morpeko', 4], ['gulp', 4], ['meloetta', 3], ['bond', 4], ['sword', 2], ['syrup', 2],
		['asone', 4], ['neigh', 4], ['switchin', 6], ['truant', 5], ['statuses', 12], ['shaymin', 4],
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
	const teraMaybe = (m) => (int(100) < 15 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves, tera) => Array.from({ length: n }, () => hc((tera ? teraMaybe : (x) => x)(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const foeSpecies = (s) => species(s, pick(pool.species.filter(id => id !== 'shedinja')));
	// the holder is bulky and the foe weaker, so that a script of 9 turns mostly ends before a faint
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		foeSpecies(O);
	};
	const strong = (s) => { const l = attacks.filter(id => mv(id).basePower >= 90 && hits(id, s)); return pick(l.length ? l : attacks); };

	if (kind === 'shields') {
		duel(int(2) === 0, 100, 80);
		species(H, pick(FORMES.shieldsdown));
		ab(H, 'shieldsdown');
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'lifeorb'])));
		const heal = only(['recover', 'roost', 'synthesis']);
		const st = only(['willowisp', 'toxic', 'thunderwave', 'confuseray']);
		set(H, heal.length ? pick(heal) : idle(), strike(), 'substitute', pick(only(['rest', 'swordsdance', 'bellydrum']).concat([idle()])));
		set(O, strikeAt(H), strong(H), pick(st.length ? st : [idle()]), pick(st.length ? st : [idle()]));
		if (int(3) === 0) tera(H, pick(['Rock', 'Flying', 'Steel', 'Water']));
		const b1 = benchH(1);
		if (int(2) === 0) { species(b1, pick(FORMES.shieldsdown)); ab(b1, 'shieldsdown'); }
		scenario.choices = [full(), ...cycle(4, [1, 2, 3, 4], [1, 2, 3, 4], true), hc('switch 2', 'move 1'), ...cycle(3, [1, 2, 3, 4], [1, 2, 3, 4]), hc('switch 2', 'move 2'), ...cycle(4, [1, 2, 3, 4], [1, 2, 3, 4], true)];
	} else if (kind === 'hero') {
		duel(int(2) === 0, 100, 80);
		species(H, 'palafin'); ab(H, 'zerotohero');
		item(H, pick(itemsOnly(['', 'leftovers', 'lifeorb', 'sitrusberry'])));
		set(H, strike(), strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		if (int(2) === 0) { species(b1, 'palafin'); ab(b1, 'zerotohero'); }
		scenario.choices = [full(), ...cycle(2, [1, 2, 3, 4], [1, 2, 3]), hc('switch 2', 'move 1'), ...cycle(2, [1, 2, 3, 4], [1, 2, 3]), hc('switch 2', 'move 2'), ...cycle(3, [1, 2, 3, 4], [1, 2, 3], true),
			hc('switch 2', 'move 3'), hc('switch 2', 'move 1'), ...cycle(3, [1, 2, 4], [1, 2, 3])];
	} else if (kind === 'terapagos') {
		duel(int(2) === 0, 100, 85);
		species(H, 'terapagos'); ab(H, int(8) === 0 ? 'noability' : 'terashift');
		tera(H, pick(['Stellar', 'Stellar', 'Normal', 'Fire', 'Water']));
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'lifeorb', 'focussash'])));
		const multi = multiHit.length ? pick(multiHit) : strike();
		const setters = only(['sunnyday', 'raindance', 'snowscape', 'electricterrain', 'grassyterrain', 'psychicterrain', 'mistyterrain']);
		set(H, strike(), strike(), strong(H), idle());
		set(O, pick(setters.length ? setters : [idle()]), multi, strikeAt(H), pick(only(['stealthrock', 'willowisp', 'toxic']).concat([idle()])));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		if (int(2) === 0) { species(b1, 'terapagos'); ab(b1, 'terashift'); }
		const order = int(3);
		scenario.choices = order === 0
			? [full(), hc('move 1', 'move 1'), hc('move 2 terastallize', 'move 2'), ...cycle(3, [1, 2, 3], [2, 3, 4], true), hc('switch 2', 'move 2'), hc('switch 2', 'move 3'), ...cycle(5, [1, 2, 3], [1, 2, 3, 4], true)]
			: order === 1
				? [full(), hc('move 1', 'move 2'), hc('move 3', 'move 2'), hc('move 2', 'move 3'), hc('move 1 terastallize', 'move 1'), ...cycle(7, [1, 2, 3], [1, 2, 3, 4])]
				: [full(), hc('switch 2', 'move 4'), hc('switch 2', 'move 1'), ...cycle(2, [1, 2, 3], [2, 3]), hc('move 2 terastallize', 'move 3'), ...cycle(6, [1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'iceface') {
		duel(int(2) === 0, 100, 80);
		species(H, 'eiscue'); ab(H, 'iceface');
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'focussash', 'lifeorb'])));
		const crit = only(['frostbreath', 'flowertrick', 'focusenergy']);
		set(H, pick(only(['snowscape', 'substitute']).concat([idle()])), has('substitute') ? 'substitute' : idle(), strike(), pick(only(['snowscape']).concat([idle()])));
		set(O, pick(physical.length ? physical : attacks), multiHit.length ? pick(multiHit) : strike(), pick(special.length ? special : attacks), pick(crit.length ? crit : [idle()]));
		if (int(3) === 0) put(O, pick(only(['snowscape', 'sunnyday'])));
		if (int(3) === 0) tera(H, pick(['Ice', 'Water', 'Steel']));
		scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4], true)];
	} else if (kind === 'morpeko') {
		duel(int(2) === 0, 100, 80);
		species(H, 'morpeko'); ab(H, 'hungerswitch');
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'lifeorb'])));
		set(H, 'aurawheel', 'aurawheel', strike(), idle());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		if (int(2) === 0) { species(b1, 'morpeko'); ab(b1, 'hungerswitch'); set(b1, 'aurawheel', strike(), idle(), strike()); }
		if (int(3) === 0) { species(O, 'morpeko'); ab(O, 'hungerswitch'); put(O, 'aurawheel'); }
		scenario.choices = [full(), ...cycle(3, [1, 2, 3, 4], [1, 2, 3]), hc('switch 2', 'move 1'), ...cycle(2, [1, 2, 3, 4], [1, 2, 3]), hc('switch 2', 'move 2'), ...cycle(3, [1, 1, 2, 3, 4], [1, 2, 3], true),
			...cycle(4, [1, 1, 2, 3], [1, 2, 3])];
	} else if (kind === 'gulp') {
		duel(int(2) === 0, 100, 85);
		species(H, 'cramorant'); ab(H, 'gulpmissile');
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'lifeorb', 'focussash'])));
		set(H, 'surf', 'surf', strike(), idle());
		const st = only(['willowisp', 'toxic', 'thunderwave', 'substitute', 'protect']);
		set(O, strikeAt(H), multiHit.length ? pick(multiHit) : strike(), pick(st.length ? st : [idle()]), strong(H));
		if (int(3) === 0) { species(benchO(1), 'cramorant'); }
		scenario.choices = [full(), ...cycle(10, [1, 1, 2, 3], [1, 2, 3, 4], true)];
	} else if (kind === 'meloetta') {
		duel(int(2) === 0, 100, 85);
		species(H, 'meloetta');
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry', 'lifeorb'])));
		set(H, 'relicsong', 'relicsong', strike(), idle());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (int(3) === 0) put(O, 'substitute');
		const b1 = benchH(1);
		steady(b1, 100, 0);
		scenario.choices = [full(), ...cycle(4, [1, 1, 2, 3, 4], [1, 2, 3, 4]), hc('switch 2', 'move 1'), ...cycle(2, [1, 2, 3, 4], [1, 2, 3, 4]), hc('switch 2', 'move 2'), ...cycle(5, [1, 1, 2], [1, 2, 3, 4], true)];
	} else if (kind === 'bond') {
		duel(true, 100, 25 + int(30));
		species(H, 'greninjabond'); ab(H, 'battlebond');
		item(H, pick(itemsOnly(['', 'leftovers', 'lifeorb', 'choicescarf', 'focussash'])));
		set(H, strong(O), strong(O), strikeAt(O), strong(O));
		set(O, strikeAt(H), idle(), idle(), idle());
		for (let i = 1; i < 6; i++) { const b = benchO(i); b.level = 20 + int(25); b.evs = { hp: 0, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; }
		const nFoes = 1 + int(6);
		scenario.choices = [full(), ...Array.from({ length: 12 }, (_, k) => hc(`move ${1 + (k % 4)}`, k < nFoes * 2 ? 'move 1' : 'move 1'))];
	} else if (kind === 'sword') {
		duel(int(2) === 0, 100, 80);
		species(H, 'zacian'); ab(H, 'intrepidsword');
		item(H, pick(itemsOnly(['', 'leftovers', 'lifeorb'])));
		set(H, strike(), strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		if (int(2) === 0) { species(b1, 'zacian'); ab(b1, 'intrepidsword'); }
		scenario.choices = [full(), ...cycle(2, [1, 2, 3], [1, 2, 3]), hc('switch 2', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'), ...cycle(3, [1, 2, 3], [1, 2, 3]), hc('switch 2', 'move 2'), ...cycle(2, [1, 2], [1, 2, 3])];
	} else if (kind === 'syrup') {
		duel(int(2) === 0, 100, 80);
		species(H, 'hydrapple'); ab(H, 'supersweetsyrup');
		item(H, pick(itemsOnly(['', 'leftovers'])));
		set(H, strike(), strike(), idle(), strike());
		set(O, 'substitute', strikeAt(H), idle(), strikeAt(H));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		species(b1, 'hydrapple'); ab(b1, 'supersweetsyrup');
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('move 1', 'move 3'), hc('switch 2', 'move 1'), ...cycle(4, [1, 2, 3], [1, 2, 3])];
	} else if (kind === 'asone') {
		duel(true, 100, 40 + int(30));
		species(H, pick(['calyrexice', 'calyrexshadow'])); ab(H, H.species === 'Calyrex-Ice' ? 'asoneglastrier' : 'asonespectrier');
		item(H, pick(itemsOnly(['', 'leftovers'])));
		set(H, strong(O), strong(O), strikeAt(O), strong(O));
		set(O, strikeAt(H), pick(only(['bellydrum', 'swordsdance']).concat([idle()])), idle(), idle());
		for (let i = 0; i < 6; i++) {
			const b = scenario.teams[1 - hIdx][i];
			item(b, pick(itemsOnly(['sitrusberry', 'sitrusberry', 'lumberry', 'chestoberry', 'focussash', ''])));
			if (i > 0) { b.level = 25 + int(30); b.evs = { hp: 0, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; }
			if (int(2) === 0) put(b, 'bugbite');
		}
		scenario.choices = [full(), ...Array.from({ length: 14 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 3)}`))];
	} else if (kind === 'neigh') {
		duel(true, 100, 40 + int(30));
		const which = int(4);
		if (which < 2) { species(H, which === 0 ? 'glastrier' : 'spectrier'); ab(H, which === 0 ? 'chillingneigh' : 'grimneigh'); }
		else if (which === 2) { species(H, 'magearna'); ab(H, 'soulheart'); } else { ab(H, 'competitive'); }
		item(H, pick(itemsOnly(['', 'leftovers', 'lifeorb'])));
		const dmgOther = only(['explosion', 'selfdestruct', 'memento', 'leechseed', 'willowisp', 'toxic']);
		set(H, strong(O), strong(O), pick(dmgOther.length ? dmgOther : [idle()]), strikeAt(O));
		const intimidators = only(['icywind', 'snarl', 'growl', 'tailwhip', 'leer', 'screech', 'charm', 'captivate']);
		set(O, strikeAt(H), pick(intimidators.length ? intimidators : [idle()]), pick(dmgOther.length ? dmgOther : [idle()]), strikeAt(H));
		for (let i = 1; i < 6; i++) { const b = benchO(i); b.level = 25 + int(30); b.evs = { hp: 0, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; if (int(2) === 0) ab(b, 'soulheart'); }
		if (int(2) === 0) ab(O, 'soulheart');
		scenario.choices = [full(), ...Array.from({ length: 12 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'switchin') {
		const holders = ['download', 'forewarn', 'anticipation', 'frisk', 'costar', 'curiousmedicine'].filter(hasAb);
		duel(int(2) === 0, 100, 80);
		for (let i = 0; i < 6; i++) { if (int(100) < 60) ab(scenario.teams[hIdx][i], pick(holders)); if (int(100) < 40) item(scenario.teams[1 - hIdx][i], pick(itemsOnly(['sitrusberry', 'lumberry', 'leftovers', 'lifeorb', 'flameorb']))); }
		set(H, strike(), strike(), idle(), strike());
		set(O, strikeAt(H), strong(H), pick(only(['explosion', 'toxic', 'willowisp']).concat([idle()])), strikeAt(H));
		const t = [];
		for (let i = 0; i < 4; i++) t.push(hc(`switch ${2 + int(3)}`, `move ${1 + int(3)}`));
		scenario.choices = [full(), ...cycle(1, [1, 2], [1, 2, 3]), ...t, ...cycle(2, [1, 2], [1, 2, 3])];
	} else if (kind === 'truant') {
		duel(int(2) === 0, 100, 85);
		const v = int(4);
		if (v === 0) { species(H, 'slaking'); ab(H, 'truant'); } else if (v === 1) { species(H, 'regigigas'); ab(H, 'slowstart'); }
		else if (v === 2) { ab(H, 'stall'); item(H, pick(itemsOnly(['quickclaw', '']))); } else { species(H, 'regigigas'); ab(H, 'truant'); item(H, pick(itemsOnly(['', 'quickclaw']))); }
		const rech = only(['hyperbeam', 'gigaimpact']);
		set(H, strike(), strong(O), pick(rech.length ? rech : [strike()]), pick(PIVOTS.filter(has).concat([idle()])));
		const prio = pool.moves.filter(id => mv(id).priority > 0 && mv(id).category !== 'Status' && inert(id));
		set(O, pick(flinchers.length ? flinchers : [strikeAt(H)]), pick(prio.length ? prio : [strikeAt(H)]), strikeAt(H), idle());
		if (int(3) === 0) item(O, pick(itemsOnly(['quickclaw', 'leftovers'])));
		if (int(3) === 0) { const s = benchH(1); steady(s, 100, 0); if (int(2) === 0) ab(s, 'truant'); }
		scenario.choices = [full(), ...cycle(5, [1, 2, 3, 3, 4], [1, 2, 3]), hc('switch 2', 'move 1'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3])];
	} else if (kind === 'statuses') {
		const v = int(6);
		duel(v === 5 ? false : int(2) === 0, 100, 85); // Steadfast needs the foe to move first
		const st = only(['willowisp', 'toxic', 'thunderwave']);
		if (v === 0) {
			ab(H, 'shedskin'); put(H, 'rest');
			set(O, pick(st.length ? st : [idle()]), pick(st.length ? st : [idle()]), strikeAt(H), idle());
		} else if (v === 1) {
			ab(H, 'stickyhold'); item(H, pick(itemsOnly(['sitrusberry', 'leftovers', 'lifeorb', 'stickybarb'])));
			set(O, pick(only(['knockoff', 'trick', 'thief', 'switcheroo', 'bugbite']).concat([strikeAt(H)])), pick(only(['knockoff', 'trick', 'thief', 'switcheroo']).concat([strikeAt(H)])), strikeAt(H), idle());
			item(O, pick(itemsOnly(['leftovers', 'lifeorb', 'stickybarb', 'sitrusberry', ''])));
		} else if (v === 2) {
			ab(H, 'flowerveil'); tera(H, 'Grass');
			if (int(2) === 0) species(H, pick(['florges', 'comfey'].filter(hasSp)));
			const drops = only(['icywind', 'snarl', 'growl', 'screech', 'charm', 'leer', 'tailwhip']);
			set(H, 'swordsdance', strike(), idle(), strike());
			set(O, pick(st.length ? st : [idle()]), pick(drops.length ? drops : [idle()]), pick(drops.length ? drops : [strikeAt(H)]), strikeAt(H));
		} else if (v === 3) {
			ab(H, 'fullmetalbody');
			const drops = only(['icywind', 'snarl', 'growl', 'screech', 'charm', 'leer', 'tailwhip', 'electroweb', 'bulldoze']);
			set(O, pick(drops.length ? drops : [idle()]), pick(drops.length ? drops : [idle()]), strikeAt(H), idle());
		} else if (v === 4) {
			ab(H, 'angerpoint');
			const crit = only(['frostbreath', 'flowertrick', 'focusenergy']);
			set(O, pick(crit.length ? crit : [strikeAt(H)]), pick(crit.length ? crit : [strikeAt(H)]), strikeAt(H), idle());
			set(H, strike(), strike(), idle(), strike());
		} else {
			ab(H, 'steadfast'); set(H, strike(), strike(), idle(), strike());
			set(O, pick(flinchers.length ? flinchers : [strikeAt(H)]), pick(flinchers.length ? flinchers : [strikeAt(H)]), strikeAt(H), idle());
			if (int(2) === 0) ab(O, 'competitive');
		}
		scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4], true)];
	} else if (kind === 'shaymin') {
		duel(false, 100, 85);
		species(H, 'shayminsky'); ab(H, pick(['noability', 'noability', 'naturalcure']));
		tera(H, pick(['Water', 'Steel', 'Fire']));
		item(H, pick(itemsOnly(['', 'leftovers', 'sitrusberry'])));
		const ice = only(['powdersnow', 'icebeam', 'blizzard', 'freezingglare']);
		set(H, has('synthesis') ? 'synthesis' : idle(), has('recover') ? 'recover' : idle(), 'substitute', strike());
		set(O, pick(ice.length ? ice : [strikeAt(H)]), pick(ice.length ? ice : [strikeAt(H)]), pick(ice.length ? ice : [strikeAt(H)]), pick(ice.length ? ice : [strikeAt(H)]));
		O.level = 60; O.evs.spa = 0;
		const b1 = benchH(1);
		steady(b1, 100, 0);
		scenario.choices = [full(), hc('move 1 terastallize', 'move 1'), ...Array.from({ length: 22 }, (_, k) => hc(`move ${k % 3 === 2 ? 2 : 1}`, `move ${1 + (k % 4)}`)), hc('switch 2', 'move 1'), hc('switch 2', 'move 1')];
	}
	noteMoves();
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally: each entry's trigger, from Showdown's log.

const LOG = [
	['angerpoint', /^\|-setboost\|.*\|\[from\] ability: Anger Point/],
	['anticipation', /^\|-ability\|[^|]*\|Anticipation/],
	['asone', /^\|-ability\|[^|]*\|As One/],
	['battlebond', /ability: Battle Bond/],
	['chillingneigh', /^\|-ability\|[^|]*\|Chilling Neigh\|boost/],
	['grimneigh', /^\|-ability\|[^|]*\|Grim Neigh\|boost/],
	['competitive', /^\|-ability\|[^|]*\|Competitive\|boost/],
	['download', /^\|-ability\|[^|]*\|Download\|boost/],
	['flowerveil', /ability: Flower Veil/],
	['forewarn', /ability: Forewarn/],
	['frisk', /\[from\] ability: Frisk/],
	['fullmetalbody', /\[from\] ability: Full Metal Body/],
	['gulpmissile.spit', /^\|-damage\|.*\[from\] ability: Gulp Missile/],
	['gulpmissile.forme', /^\|-formechange\|[^|]*\|Cramorant-G/],
	['hungerswitch', /^\|-formechange\|[^|]*\|Morpeko(-Hangry)?\|.*ability: Hunger Switch/],
	['iceface.break', /^\|-activate\|[^|]*\|ability: Ice Face/],
	['iceface.restore', /^\|detailschange\|[^|]*\|Eiscue(, |$)/],
	['intrepidsword', /^\|-ability\|[^|]*\|Intrepid Sword\|boost/],
	['shedskin', /ability: Shed Skin/],
	['shieldsdown.meteor', /^\|-formechange\|[^|]*\|Minior-Meteor\|/],
	['shieldsdown.core', /^\|-formechange\|[^|]*\|Minior(-[A-Za-z]+)?\|(?!.*Meteor)/],
	['slowstart', /^\|-start\|[^|]*\|ability: Slow Start/],
	['soulheart', /^\|-ability\|[^|]*\|Soul-Heart\|boost/],
	['steadfast', /^\|-ability\|[^|]*\|Steadfast\|boost/],
	['stickyhold', /ability: Sticky Hold/],
	['supersweetsyrup', /^\|-ability\|[^|]*\|Supersweet Syrup/],
	['teraformzero', /^\|-ability\|[^|]*\|Teraform Zero/],
	['terashell', /ability: Tera Shell/],
	['terashift', /ability: Tera Shift/],
	['truant', /^\|cant\|[^|]*\|ability: Truant/],
	['zerotohero', /ability: Zero to Hero/],
	['relicsong.forme', /^\|-formechange\|[^|]*\|Meloetta(-Pirouette)?\|/],
	['aurawheel', /^\|move\|[^|]*\|Aura Wheel\|/],
	['shaymin.freeze', /^\|-formechange\|[^|]*\|Shaymin\|/],
];
let tally = {};
const tallyLog = (battle) => {
	for (const line of battle.log) for (const [k, re] of LOG) if (re.test(line)) tally[k] = (tally[k] || 0) + 1;
};
const extra = { stall: 0, unnerveBlocked: 0, costarOrCuriousHolder: 0 };
function installObservers() {
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
		if (eventid === 'FractionalPriority' && r === -0.1) extra.stall++;
		if (eventid === 'TryEatItem' && r === false && target && target.side.foe.active[0] && /^asone/.test(target.side.foe.active[0].ability)) extra.unnerveBlocked++;
		return r;
	};
}

let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

// A scripted choice that Showdown rejects is repaired rather than the script cut (as 9j does): the rejected side gets the next candidate, moves then switches, and a
// step with no candidate left ends the script (the random policy takes over there).
function recordScenario(scenario) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally), beforeX = JSON.stringify(extra);
		commits = 0;
		try {
			const trace = record(Object.assign({}, scenario, { choices }), { onEnd: tallyLog }); // (a cut script leaves choices undefined: the policy plays)
			// A scripted choice is not checked against the legal list, and Showdown accepts `move N terastallize` for a locked or recharging move (side.ts chooseMove returns for
			// a lock before the Terastallization test), though the request offers none. The trace contract is that every choice taken is in `legal`: the script step is repaired
			// to its plain move, and the battle recorded again.
			let bad = null;
			if (choices) {
				for (let k = 0; k < choices.length && k < trace.steps.length && !bad; k++) {
					for (let sd = 0; sd < 2; sd++) {
						const ch = trace.steps[k].chosen[sd];
						// (team preview: `legal` is ['team'] and the choice `team 123456`)
						if (ch !== null && trace.steps[k].legal[sd][0] !== 'team' && !trace.steps[k].legal[sd].includes(ch)) { bad = [k, sd, ch]; break; }
					}
				}
			}
			if (bad) {
				tally = JSON.parse(before); Object.assign(extra, JSON.parse(beforeX));
				const [k, sd, ch] = bad;
				const plain = ch.replace(/ terastallize$/, '');
				if (plain === ch || !trace.steps[k].legal[sd].includes(plain)) { choices = choices.slice(0, k); if (choices.length === 0) choices = undefined; } else choices[k][sd] = plain;
				repairs++;
				continue;
			}
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length, repairs };
		} catch (e) {
			tally = JSON.parse(before); Object.assign(extra, JSON.parse(beforeX));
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
		console.error('usage: node gen-slice10i.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10i-${k}.json`), JSON.stringify(pool[k]));
	}
	installObservers();
	installCounters();
	const kindCount = {};
	let cutCount = 0, policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	const abilitiesOnTeams = new Set(), speciesOnTeams = new Set();
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		for (const t of scenario.teams) for (const s of t) { abilitiesOnTeams.add(dex.abilities.get(s.ability).id); speciesOnTeams.add(dex.species.get(s.species).id); }
		let result;
		for (let attempt = 0; ; attempt++) {
			try { result = recordScenario(scenario); break; } catch (e) {
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
			}
		}
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) cutCount++;
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10i-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10i seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed; ${cutCount} scripts cut short`);
	console.error(`  trigger tally (log lines): ${JSON.stringify(tally)}`);
	console.error(`  observers: ${JSON.stringify(extra)}`);
	const mine = [...FREE, ...Object.keys(FORMES), 'teraformzero', 'terashell'].filter(a => pool.abilities.includes(a));
	console.error(`  entries on no team: ${mine.filter(a => !abilitiesOnTeams.has(a)).join(', ') || 'none'}`);
	const never = LOG.map(([k]) => k).filter(k => !tally[k]);
	console.error(never.length ? `NEVER TRIGGERED (by the log): ${never.join(', ')}` : 'every log trigger fired');
	console.error(speciesOnTeams.has('shayminsky') ? 'Shaymin-Sky is on some team' : 'SHAYMIN-SKY ON NO TEAM');
}

module.exports = { assign };
