#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10, phase g" (trapping, side guards, rooms, weather suppression, the wind abilities) and records each on Showdown.
//
// The phase adds 27 entries: the abilities Air Lock, Cloud Nine, Dry Skin, Klutz, Shadow Tag, Arena Trap, Magnet Pull, Wind Power and Wind Rider, and the
// moves Mean Look, Spirit Shackle, No Retreat, Perish Song, Yawn, Torment, Uproar, Rollout, Syrup Bomb, Tar Shot, Silk Trap, Mist, Safeguard, Quick Guard,
// Wide Guard, Magnetic Flux, Magic Room and Wonder Room. About a fifth of the battles are plain random play with the entries sprinkled on the sets; the rest
// are scripted openings of one kind each (a pair of choices per decision point; the random policy takes over when the script ends, and a script Showdown
// rejects is repaired, then cut to its longest accepted prefix):
//   trap       Shadow Tag, Arena Trap or Magnet Pull on one side against a grounded, flying, steel, ghost, Levitate or Air Balloon foe, with a bench
//   link       Mean Look, Spirit Shackle and No Retreat, then the trapper or the trapped switching out or fainting (the links go), a Ghost target
//   perish     Perish Song with a trapper, with Soundproof and Good as Gold, and with switches that reset it
//   yawn       Yawn with Safeguard, Electric Terrain, Misty Terrain, Insomnia, Uproar and a switch before it lands
//   uproar     Uproar against a sleeper, Rest, Throat Chop, Sleep Talk and a Struggle
//   rollout    Rollout to the end of its chain, over a miss, a faint of the foe, sleep (Rest and Sleep Talk) and Struggle
//   guards     Quick Guard and Wide Guard against priority and spread moves, Feint and Hyperspace Fury; Silk Trap against contact
//   mist       Mist and Safeguard against stat drops, statuses, confusion, Yawn, Toxic Spikes and Synchronize
//   rooms      Magic Room with items, Klutz and Fling; Wonder Room with Psyshock, Body Press and the plain attacks
//   weather    Air Lock and Cloud Nine with the weather setters, Dry Skin with rain, sun, Water and Fire moves
//   wind       Wind Rider with Tailwind (set before the switch-in and after) and the wind moves; Tailwind and the wind moves never meet Wind Power
//   torment    Torment with Taunt, Struggle, a Choice item and a pivot
//   tarshot    Tar Shot and Syrup Bomb with Fire moves, Terastallization, switches and a faint of the user
//   flux       Magnetic Flux with and without a Plus or Minus user
//
// Wind Power is on the teams of the random battles but never meets a wind move or Tailwind: its handler adds the charge volatile, whose bodies are phase 10f's, so a
// trigger could not match here. (LATENT(10f): the stacked set 10z records it.)
//
// Usage: node gen-slice10g.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10g-<seed>.json and slice10g-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is
// computed by wrapping Showdown's own methods and reading its log lines (observation only).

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

let lastKind = 'random';
const teamMoves = new Set();
const teamAbilities = new Set();

const ENTRY_MOVES = ['magicroom', 'magneticflux', 'meanlook', 'mist', 'noretreat', 'perishsong', 'quickguard', 'rollout', 'safeguard', 'silktrap', 'spiritshackle',
	'syrupbomb', 'tarshot', 'torment', 'uproar', 'wideguard', 'wonderroom', 'yawn'];
const ENTRY_ABILITIES = ['airlock', 'arenatrap', 'cloudnine', 'dryskin', 'klutz', 'magnetpull', 'shadowtag', 'windpower', 'windrider'];

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100007);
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
	const WINDY = (id) => !!mv(id).flags.wind || id === 'tailwind';
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	// status moves that change nothing the phase's entries read
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !mv(id).pseudoWeather && !ENTRY_MOVES.includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !m.flags.wind && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination', 'rollout', 'uproar'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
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
	const species = (s, id) => { s.species = speciesName(id); };
	const types = (s) => dex.species.get(s.species).types;
	const typesOf = (id) => dex.species.get(id).types;

	// the Wind Power rule: a team with a Wind Power holder meets no wind move and no Tailwind (see the header)
	const noWind = (sc) => {
		if (!sc.teams.some(t => t.some(s => s.ability === 'Wind Power'))) return;
		for (const t of sc.teams) for (const s of t) {
			s.moves = s.moves.map(id => WINDY(id) ? pick(quiet.length ? quiet : inertPool) : id);
			s.moves = [...new Set(s.moves)];
			while (s.moves.length < 4) { const m = pick(quiet.length ? quiet : inertPool); if (!s.moves.includes(m)) s.moves.push(m); }
		}
	};

	// the entries, sprinkled on every set
	const MOVES = only(ENTRY_MOVES);
	const ABS = ENTRY_ABILITIES.filter(hasAb);
	const SUPPORT = only(['rest', 'sleeptalk', 'taunt', 'encore', 'toxic', 'thunderwave', 'willowisp', 'protect', 'substitute', 'tailwind', 'sunnyday', 'raindance', 'sandstorm',
		'snowscape', 'electricterrain', 'mistyterrain', 'stealthrock', 'toxicspikes', 'icywind', 'growl', 'closecombat', 'dracometeor', 'psyshock', 'bodypress', 'hurricane',
		'earthquake', 'rockslide', 'suckerpunch', 'extremespeed', 'aquajet', 'machpunch', 'flamethrower', 'surf', 'uturn', 'roar', 'trickroom', 'feint']);
	const SPRINKLE = itemsOnly(['leftovers', 'lumberry', 'chestoberry', 'sitrusberry', 'choiceband', 'choicescarf', 'airballoon', 'lifeorb', 'focussash', 'mentalherb', 'blacksludge']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 55) put(s, pick(MOVES));
		if (int(100) < 30) put(s, pick(MOVES));
		if (int(100) < 40) put(s, pick(SUPPORT));
		if (int(100) < 45) ab(s, pick(ABS));
		if (int(100) < 30) item(s, pick(SPRINKLE));
	}
	const kinds = [
		['random', 18], ['trap', 11], ['link', 10], ['perish', 6], ['yawn', 6], ['uproar', 5], ['rollout', 6], ['guards', 8], ['mist', 7], ['rooms', 7], ['weather', 6],
		['wind', 6], ['torment', 4], ['tarshot', 5], ['flux', 2],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const noteTeams = () => {
		noWind(scenario);
		for (const side of [0, 1]) for (const s of scenario.teams[side]) { for (const m of s.moves) teamMoves.add(m); teamAbilities.add(s.ability); }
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
	// H is faster when hFast; the holder is the bulky one so that a script of 9 turns mostly ends before a faint
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 10 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	// a species of the pool with a property
	const speciesWhere = (pred) => { const xs = real.filter(pred); return xs.length ? pick(xs) : pick(real); };
	const grounded = (id) => !typesOf(id).includes('Flying') && !typesOf(id).includes('Ghost') && dex.species.get(id).abilities[0] !== 'Levitate';
	const spreadHits = pool.moves.filter(id => ['allAdjacent', 'allAdjacentFoes'].includes(mv(id).target) && mv(id).category !== 'Status' && inert(id) && !mv(id).flags.wind);
	const priorityHits = pool.moves.filter(id => mv(id).priority > 0 && mv(id).category !== 'Status' && inert(id) && (mv(id).accuracy === true || mv(id).accuracy >= 90));
	const contactHits = mild.filter(id => mv(id).flags.contact);
	const winds = pool.moves.filter(id => mv(id).flags.wind && mv(id).category !== 'Status' && (mv(id).accuracy === true || mv(id).accuracy >= 85) && inert(id));
	const dropMoves = only(['icywind', 'snarl', 'growl', 'charm', 'screech', 'tailwhip', 'leer', 'bubblebeam', 'metalsound', 'fakeout', 'closecombat', 'superpower', 'partingshot']);
	const pivotsHere = only(['uturn', 'flipturn', 'voltswitch']);
	const lockMoves = only(['outrage', 'thrash', 'petaldance']);

	if (kind === 'trap') {
		const v = int(6);
		duel(int(2) === 0);
		const trapper = [['shadowtag'], ['arenatrap'], ['magnetpull'], ['shadowtag', 'arenatrap', 'magnetpull']][v < 3 ? v : 3];
		const t = pick(trapper.filter(hasAb).length ? trapper.filter(hasAb) : ['shadowtag']);
		ab(H, t);
		// the foe the trap meets
		if (t === 'magnetpull') species(O, speciesWhere(s => typesOf(s).includes('Steel') || int(3) === 0));
		else if (t === 'arenatrap') {
			species(O, speciesWhere(s => (v === 4 ? typesOf(s).includes('Flying') : grounded(s))));
			if (v === 5) item(O, 'airballoon');
		} else species(O, speciesWhere(s => (v === 4 ? typesOf(s).includes('Ghost') : true)));
		if (v === 3 && int(2) === 0) ab(O, pick(['shadowtag', 'arenatrap', 'magnetpull']));
		set(H, strike(), strike(), idle(), pick(pivotsHere.concat(['protect'].filter(has))));
		set(O, strikeAt(H), idle(), pick(pivotsHere.concat(strike())), strike());
		// the foe has a bench to switch to; its policy would switch if it could
		const choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 3)}`, k % 2 === 0 ? 'switch 2' : `move ${1 + (k % 4)}`))];
		scenario.choices = choices;
	} else if (kind === 'link') {
		const v = int(6);
		duel(int(2) === 0);
		const linkMove = pick(only(['meanlook', 'spiritshackle', 'noretreat']));
		set(H, linkMove, strike(), idle(), pick(pivotsHere.concat(strike())));
		set(O, strikeAt(H), idle(), strike(), pick(pivotsHere.concat(strikeAt(H))));
		if (v === 1) species(O, speciesWhere(s => typesOf(s).includes('Ghost')));
		if (v === 2) { set(O, pick(only(['meanlook', 'spiritshackle', 'noretreat'])), strikeAt(H), idle(), strike()); }
		if (v === 3) item(H, 'ejectbutton');
		if (v === 4) { steady(O, 5 + int(10), 0); set(O, strikeAt(H), idle(), strike(), strike()); }
		if (v === 5) { set(H, linkMove, strike(), has('perishsong') ? 'perishsong' : idle(), pick(pivotsHere.concat(strike()))); }
		// the trapper acts first, then the trapped tries to switch (every second turn), the trapper pivots out, the trapped faints (v === 4)
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), hc('move 2', 'move 1'), hc('move 4', 'switch 2'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'),
			hc('move 1', 'switch 2'), hc('move 2', 'move 3'), hc('switch 2', 'move 1'), hc('move 1', 'move 1')];
	} else if (kind === 'perish') {
		const v = int(6);
		duel(int(2) === 0);
		set(H, 'perishsong', strike(), pick(only(['meanlook', 'shadowtag'].filter(id => id === 'meanlook'))), pick(pivotsHere.concat(idle())));
		if (v === 0) ab(H, 'shadowtag');
		set(O, strikeAt(H), idle(), strike(), pick(pivotsHere.concat(strike())));
		if (v === 1) ab(O, pick(['soundproof', 'goodasgold']));
		if (v === 2) { set(O, 'perishsong', strikeAt(H), idle(), strike()); }
		if (v === 3) item(O, 'ejectbutton');
		// three more turns after the song: the countdown, a switch that resets it, the end
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 1'), hc(v === 5 ? 'move 4' : 'move 2', v === 4 ? 'switch 2' : 'move 2'), hc('move 2', 'move 3'),
			hc('move 2', 'move 1'), hc('move 2', 'move 1'), hc('move 2', 'move 1'), hc('move 1', 'move 1')];
	} else if (kind === 'yawn') {
		const v = int(8);
		duel(int(2) === 0);
		set(H, 'yawn', strike(), idle(), has('uproar') && v === 6 ? 'uproar' : strike());
		set(O, strikeAt(H), idle(), pick(pivotsHere.concat(strike())), has('rest') ? 'rest' : idle());
		if (v === 0 || v === 7) put(O, has('safeguard') ? 'safeguard' : 'protect');
		if (v === 1) put(H, has('electricterrain') ? 'electricterrain' : idle());
		if (v === 2) put(H, has('mistyterrain') ? 'mistyterrain' : idle());
		if (v === 3) ab(O, 'insomnia');
		if (v === 4) item(O, pick(itemsOnly(['lumberry', 'chestoberry', 'sitrusberry'].concat(['']))));
		if (v === 5) { put(O, has('uproar') ? 'uproar' : 'protect'); }
		const k = (hmv, omv) => hc(`move ${hmv}`, `move ${omv}`);
		scenario.choices = [full(), k(1, 2), k(2, 3), k(2, 1), k(3, 1), k(2, 4), k(1, 1), k(2, 1), k(2, 2), hc('move 2', v === 7 ? 'switch 2' : 'move 3')];
	} else if (kind === 'uproar') {
		const v = int(6);
		duel(int(2) === 0);
		set(H, 'uproar', strike(), idle(), strike());
		set(O, strikeAt(H), has('rest') ? 'rest' : idle(), has('sleeptalk') ? 'sleeptalk' : idle(), has('throatchop') ? 'throatchop' : strike());
		if (v === 1) put(O, has('spore') ? 'spore' : 'rest');
		if (v === 2) put(H, has('rest') ? 'rest' : idle());
		if (v === 3) { steady(H, 100, 0); set(H, 'uproar', has('substitute') ? 'substitute' : idle(), idle(), idle()); }
		if (v === 4) put(O, has('yawn') ? 'yawn' : 'rest');
		scenario.choices = [full(), hc('move 1', 'move 2'), hc('move 1', 'move 3'), hc('move 1', 'move 1'), hc('move 1', 'move 4'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), hc('move 1', 'move 2')];
	} else if (kind === 'rollout') {
		const v = int(6);
		duel(int(2) === 0, 100, 60);
		set(H, 'rollout', has('rest') ? 'rest' : strike(), has('sleeptalk') ? 'sleeptalk' : idle(), strike());
		set(O, strikeAt(H), idle(), strike(), has('protect') ? 'protect' : idle());
		if (v === 0) species(O, speciesWhere(s => typesOf(s).includes('Ghost') || typesOf(s).includes('Steel') || typesOf(s).includes('Fighting')));
		if (v === 1) { steady(O, 20, 0); species(O, pick(real)); }
		if (v === 2) { item(H, pick(itemsOnly(['choiceband', 'leftovers', 'lumberry']))); }
		if (v === 3) { set(O, 'protect', has('substitute') ? 'substitute' : idle(), strike(), idle()); }
		if (v === 4) item(H, '');
		const body = Array.from({ length: 8 }, (_, k) => hc('move 1', v === 3 ? `move ${1 + (k % 2)}` : `move ${2 + (k % 3)}`));
		scenario.choices = v === 5 ? [full(), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 1'), ...body] : [full(), ...body];
	} else if (kind === 'guards') {
		const v = int(8);
		duel(false);
		const guard = v < 4 ? 'quickguard' : v < 6 ? 'wideguard' : 'silktrap';
		set(H, guard, has('protect') ? 'protect' : idle(), strike(), idle());
		if (guard === 'quickguard') {
			const pr = priorityHits.length ? pick(priorityHits) : strike();
			set(O, pr, has('suckerpunch') ? 'suckerpunch' : strikeAt(H), strikeAt(H), has('feint') && v === 3 ? 'feint' : idle());
			if (v === 2) { ab(O, 'prankster'); put(O, has('thunderwave') ? 'thunderwave' : idle()); }
		} else if (guard === 'wideguard') {
			set(O, spreadHits.length ? pick(spreadHits) : strike(), spreadHits.length ? pick(spreadHits) : strike(), strikeAt(H), v === 5 && has('feint') ? 'feint' : strike());
		} else {
			set(O, contactHits.length ? pick(contactHits) : strike(), strikeAt(H), idle(), has('feint') ? 'feint' : strike());
			if (v === 6) species(O, pick(real));
			if (v === 7) set(O, pick(lockMoves.length ? lockMoves : mild), strikeAt(H), idle(), strike());
		}
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 3', 'move 1'), hc('move 1', 'move 3'), hc('move 1', 'move 1'),
			hc('move 1', 'move 2'), hc('move 4', 'move 1')];
	} else if (kind === 'mist') {
		const v = int(8);
		duel(int(2) === 0);
		const guard = v < 4 ? 'mist' : 'safeguard';
		set(H, guard, strike(), idle(), strike());
		const drops = dropMoves.length ? dropMoves : [strikeAt(H)];
		if (guard === 'mist') {
			set(O, pick(drops), pick(drops), has('partingshot') ? 'partingshot' : strikeAt(H), idle());
			if (v === 1) ab(O, 'infiltrator');
			if (v === 2) { ab(H, 'contrary'); set(O, pick(drops), pick(drops), strikeAt(H), idle()); }
			if (v === 3) { ab(O, 'intimidate'); item(O, pick(itemsOnly(['', 'choicescarf']))); }
		} else {
			const st = only(['toxic', 'willowisp', 'thunderwave', 'confuseray', 'yawn', 'swagger', 'glare', 'supersonic']);
			set(O, pick(st.length ? st : [strikeAt(H)]), pick(st.length ? st : [strikeAt(H)]), strikeAt(H), pick(st.length ? st : [idle()]));
			if (v === 5) ab(O, 'infiltrator');
			if (v === 6) { ab(H, pick(['synchronize', 'static', 'flamebody'])); }
			if (v === 7) { put(H, has('toxicspikes') ? 'toxicspikes' : idle()); put(O, has('toxicspikes') ? 'toxicspikes' : idle()); }
		}
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 2', 'move 3'),
			hc('move 2', 'move 1'), hc('move 3', 'move 4')];
	} else if (kind === 'rooms') {
		const v = int(8);
		duel(int(2) === 0);
		const rm = v < 4 ? 'magicroom' : 'wonderroom';
		set(H, rm, strike(), idle(), strike());
		if (rm === 'magicroom') {
			item(H, pick(itemsOnly(['leftovers', 'sitrusberry', 'lifeorb', 'choicescarf', 'blacksludge', 'lumberry', 'airballoon'])));
			item(O, pick(itemsOnly(['leftovers', 'sitrusberry', 'lifeorb', 'choiceband', 'airballoon', 'focussash', 'mentalherb'])));
			set(O, strikeAt(H), strikeAt(H), has('fling') ? 'fling' : idle(), has('trick') ? 'trick' : idle());
			if (v === 1) ab(O, 'klutz');
			if (v === 2) put(H, has('trick') ? 'trick' : idle());
		} else {
			const odd = only(['psyshock', 'psystrike', 'bodypress', 'secretsword', 'foulplay', 'closecombat', 'earthquake', 'flamethrower']);
			set(O, pick(odd.length ? odd : [strikeAt(H)]), pick(odd.length ? odd : [strikeAt(H)]), strikeAt(H), idle());
			set(H, 'wonderroom', pick(odd.length ? odd : [strike()]), strike(), has('curse') ? 'curse' : idle());
			if (v === 5) ab(O, pick(itemsOnly(['protosynthesis']).length ? ['protosynthesis'] : ['moldbreaker']));
			if (v === 6) item(O, 'assaultvest');
			if (v === 7) item(O, 'airballoon');
		}
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 4'),
			hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3')];
	} else if (kind === 'weather') {
		const v = int(8);
		duel(int(2) === 0);
		const setters = only(['sunnyday', 'raindance', 'sandstorm', 'snowscape']);
		const lock = v < 2 ? 'airlock' : v < 4 ? 'cloudnine' : 'dryskin';
		ab(H, lock);
		if (lock === 'dryskin') {
			const fire = only(['flamethrower', 'fireblast', 'overheat', 'firepunch', 'ember', 'heatwave'].filter(id => !mv(id).flags.wind));
			const water = only(['surf', 'hydropump', 'waterfall', 'scald', 'aquajet', 'liquidation']);
			set(H, pick(setters.length ? setters : [idle()]), strike(), idle(), strike());
			set(O, pick(fire.length ? fire : [strikeAt(H)]), pick(water.length ? water : [strikeAt(H)]), pick(setters.length ? setters : [idle()]), strikeAt(H));
			if (v === 6) ab(O, pick(['drought', 'drizzle', 'sandstream', 'snowwarning'].filter(hasAb).length ? ['drought', 'drizzle'].filter(hasAb) : ['moldbreaker']));
			if (v === 7) ab(O, 'moldbreaker'); // Mold Breaker against Dry Skin's TryHit (breakable)
		} else {
			ab(O, pick(['drought', 'drizzle', 'sandstream', 'snowwarning'].filter(hasAb)));
			set(H, strike(), strike(), idle(), pick(pivotsHere.concat(strike())));
			set(O, pick(setters.length ? setters : [idle()]), pick(setters.length ? setters : [idle()]), strikeAt(H), only(['solarbeam', 'thunder', 'blizzard', 'hurricane'])[0] || strike());
			if (v === 5) put(O, has('weatherball') ? 'weatherball' : strike());
			if (v === 7) ab(H, pick(['swiftswim', 'chlorophyll', 'sandrush', 'slushrush'].filter(hasAb).concat(['airlock'])));
		}
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 3', 'move 4'), hc('move 1', 'move 1'),
			hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 1')];
	} else if (kind === 'wind') {
		const v = int(6);
		duel(int(2) === 0);
		ab(H, 'windrider');
		const wm = winds.length ? pick(winds) : strike();
		const tailwind = has('tailwind') ? 'tailwind' : idle();
		set(H, tailwind, strike(), pick(pivotsHere.concat(idle())), strike());
		set(O, wm, strikeAt(H), tailwind, pick(winds.length ? winds : [strikeAt(H)]));
		if (v === 1) { item(H, 'ejectbutton'); }
		if (v === 2) { ab(O, 'windrider'); }
		if (v === 3) { ab(O, 'moldbreaker'); } // Mold Breaker against Wind Rider's TryHit (breakable)
		if (v === 4) { set(H, tailwind, has('substitute') ? 'substitute' : idle(), strike(), strike()); }
		// Tailwind before the Wind Rider switches in (the bench Pokemon holds it, v === 5) and after
		if (v === 5) { const b1 = benchH(1); ab(b1, 'windrider'); set(b1, strike(), strike(), idle(), strike()); }
		scenario.choices = v === 5
			? [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('move 1', 'move 1'), hc('move 2', 'move 3'), hc('move 1', 'move 1'), hc('move 3', 'move 1'), hc('move 1', 'move 4')]
			: [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 3', 'move 1'), hc('move 1', 'move 4'), hc('move 2', 'move 1'), hc('move 4', 'move 2')];
	} else if (kind === 'torment') {
		const v = int(5);
		duel(int(2) === 0);
		set(H, 'torment', strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), has('taunt') ? 'taunt' : idle(), pick(pivotsHere.concat(strikeAt(H))));
		if (v === 1) { item(O, pick(itemsOnly(['choiceband', 'choicescarf']))); }
		if (v === 2) { put(H, has('taunt') ? 'taunt' : idle()); set(O, strikeAt(H), idle(), idle(), idle()); }
		if (v === 3) { set(O, strikeAt(H), idle(), idle(), idle()); }
		if (v === 4) { set(O, strikeAt(H), idle(), idle(), idle()); H.moves = ['torment', ...H.moves.slice(1)]; }
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), hc('move 2', 'move 3'), hc('move 2', 'move 4'),
			hc('move 3', 'move 1'), hc('move 2', 'move 1')];
	} else if (kind === 'tarshot') {
		const v = int(7);
		duel(int(2) === 0);
		const fire = only(['flamethrower', 'fireblast', 'overheat', 'firepunch', 'ember', 'flareblitz', 'heatwave', 'firelash', 'lavaplume']);
		if (v < 4) {
			set(H, 'tarshot', 'syrupbomb', strike(), idle());
			set(O, strikeAt(H), idle(), idle(), strike());
			// the Fire user is the holder's bench or the holder itself
			set(H, 'tarshot', pick(fire.length ? fire : [strike()]), strike(), 'syrupbomb');
			if (v === 1) { H.teraType = 'Fire'; }
			if (v === 2) { species(O, speciesWhere(s => typesOf(s).includes('Water') || typesOf(s).includes('Steel') || typesOf(s).includes('Rock'))); }
		} else {
			set(H, 'syrupbomb', strike(), idle(), pick(pivotsHere.concat(strike())));
			set(O, strikeAt(H), idle(), pick(pivotsHere.concat(strike())), strike());
			if (v === 5) { steady(H, 100, 0); item(O, 'ejectbutton'); }
			if (v === 6) { steady(O, 100, 0); item(H, 'ejectbutton'); }
		}
		scenario.choices = [full(), hc('move 1', v === 2 || v === 3 ? 'move 1 terastallize' : 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), hc('move 2', 'move 3'), hc('move 4', 'move 1'),
			hc(v === 5 ? 'switch 2' : 'move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), hc('move 2', 'move 3')];
	} else if (kind === 'flux') {
		const v = int(3);
		duel(int(2) === 0);
		set(H, 'magneticflux', strike(), idle(), strike());
		if (v < 2) ab(H, pick(['plus', 'minus'].filter(hasAb)));
		if (v === 0) species(H, speciesWhere(s => ['Plusle', 'Minun', 'Ampharos', 'Toxtricity-Low-Key', 'Toxtricity'].includes(dex.species.get(s).name)));
		set(O, strikeAt(H), idle(), strike(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 3'), hc('move 2', 'move 1')];
	}
	noteTeams();
	return scenario;
}

let tally = {};
const newTally = () => ({
	trap: { shadowtag: 0, arenatrap: 0, magnetpull: 0 },
	link: { trappedLinkedMeanLook: 0, trappedLinkedSpiritShackle: 0, noRetreat: 0, linkRemoved: 0, ghostImmune: 0 },
	perish: { started: 0, countdown: 0, fainted: 0, blockedByAbility: 0 },
	yawn: { started: 0, slept: 0, blockedBySafeguard: 0, blockedByTerrain: 0 },
	torment: { started: 0, disabled: 0, struggleUnderTorment: 0 },
	uproar: { started: 0, sleepBlocked: 0, sleeperWoken: 0, ended: 0 },
	rollout: { started: 0, hit3: 0, hit5: 0 },
	guards: { quickGuardBlocked: 0, wideGuardBlocked: 0, silkTrapSpeedDrop: 0, feintBroke: 0 },
	mist: { blockedDrop: 0, safeguardBlocked: 0, mistUp: 0, safeguardUp: 0 },
	rooms: { magicRoom: 0, wonderRoom: 0, itemsSuppressedTurns: 0, bodyPressHint: 0, specialOnWonderRoom: 0 },
	weather: { airLockOn: 0, cloudNineOn: 0, suppressedResidual: 0, drySkinHeal: 0, drySkinDamage: 0, drySkinFireHit: 0 },
	wind: { riderBoostTailwind: 0, riderBoostWindMove: 0, riderImmuneNoBoost: 0, tailwindOnRiderSide: 0 },
	tarshot: { started: 0, fireBoosted: 0, refusedTera: 0, syrupStarted: 0, syrupDrop: 0 },
	flux: { used: 0, failed: 0 },
	klutz: { holderTurns: 0 },
});

let current = null;
const c = () => current;
function install() {
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t) {
			const line = args.map(a => (typeof a === 'string' ? a : String(a))).join('|');
			const count = (re, f) => { if (re.test(line)) f(); };
			if (/^-immune\|/.test(line) && this.activeMove && this.activeMove.id === 'meanlook') t.link.ghostImmune++;
			count(/^-start\|.*\|perish0$/, () => { t.perish.fainted++; });
			count(/^-start\|.*\|perish[123]$/, () => { t.perish.countdown++; });
			count(/^-start\|.*\|move: Yawn/, () => { t.yawn.started++; });
			count(/^-end\|.*\|move: Yawn\|\[silent\]/, () => { t.yawn.slept++; });
			count(/^-start\|.*\|Torment$/, () => { t.torment.started++; });
			count(/^-start\|.*\|Uproar$/, () => { t.uproar.started++; });
			count(/^-end\|.*\|Uproar$/, () => { t.uproar.ended++; });
			count(/^-fail\|.*\|slp\|\[from\] Uproar/, () => { t.uproar.sleepBlocked++; });
			count(/^-activate\|.*\|move: Safeguard$/, () => { t.mist.safeguardBlocked++; });
			count(/^-activate\|.*\|move: Mist$/, () => { t.mist.blockedDrop++; });
			count(/^-sidestart\|.*\|Mist$/, () => { t.mist.mistUp++; });
			count(/^-sidestart\|.*\|Safeguard/, () => { t.mist.safeguardUp++; });
			count(/^-activate\|.*\|move: Quick Guard$/, () => { t.guards.quickGuardBlocked++; });
			count(/^-activate\|.*\|move: Wide Guard$/, () => { t.guards.wideGuardBlocked++; });
			count(/^-fieldstart\|move: Magic Room/, () => { t.rooms.magicRoom++; });
			count(/^-fieldstart\|move: Wonder Room/, () => { t.rooms.wonderRoom++; });
			count(/^-ability\|.*\|Air Lock/, () => { t.weather.airLockOn++; });
			count(/^-ability\|.*\|Cloud Nine/, () => { t.weather.cloudNineOn++; });
			count(/^-heal\|.*\[from\] ability: Dry Skin/, () => { t.weather.drySkinHeal++; });
			count(/^-damage\|.*\[from\] ability: Dry Skin/, () => { t.weather.drySkinDamage++; });
			if (/^-ability\|.*\|Wind Rider\|boost/.test(line)) {
				const am = this.activeMove;
				if (am && am.id !== 'tailwind' && am.flags && am.flags.wind) t.wind.riderBoostWindMove++; else t.wind.riderBoostTailwind++;
			}
			count(/^-start\|.*\|Tar Shot$/, () => { t.tarshot.started++; });
			count(/^-start\|.*\|Syrup Bomb$/, () => { t.tarshot.syrupStarted++; });
			count(/^-hint\|Body Press uses/, () => { t.rooms.bodyPressHint++; });
			count(/^-immune\|.*\[from\] ability: Wind Rider/, () => { t.wind.riderImmuneNoBoost++; });
		}
		return add.apply(this, args);
	};
	const tryTrap = Pokemon.prototype.tryTrap;
	Pokemon.prototype.tryTrap = function (isHidden, ...rest) {
		const t = c(), fx = this.battle.effect;
		const r = tryTrap.call(this, isHidden, ...rest);
		if (t && r && isHidden && fx && t.trap[fx.id] !== undefined) t.trap[fx.id]++;
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linkedStatus, ...rest) {
		const id = typeof status === 'string' ? status : status.id, t = c(), fx = sourceEffect || this.battle.effect;
		const ghost = this.hasType && this.hasType('Ghost');
		const r = addVolatile.call(this, status, source, sourceEffect, linkedStatus, ...rest);
		if (t && r) {
			if (id === 'trapped' && linkedStatus && fx) {
				if (fx.id === 'meanlook') t.link.trappedLinkedMeanLook++;
				if (fx.id === 'spiritshackle') t.link.trappedLinkedSpiritShackle++;
			}
			if (id === 'trapped' && !linkedStatus && fx && fx.id === 'noretreat') t.link.noRetreat++;
			if (id === 'perishsong') t.perish.started++;
			if (id === 'rollout') t.rollout.started++;
			if (id === 'torment') { /* the log line counts it */ }
		}
		if (t && !r && id === 'tarshot' && this.terastallized) t.tarshot.refusedTera++;
		void ghost;
		return r;
	};
	const remLinked = Pokemon.prototype.removeLinkedVolatiles;
	Pokemon.prototype.removeLinkedVolatiles = function (linkedStatus, linkedPokemon, ...rest) {
		const t = c();
		if (t && linkedPokemon && linkedPokemon.length) t.link.linkRemoved++;
		return remLinked.call(this, linkedStatus, linkedPokemon, ...rest);
	};
	const disableMove = Pokemon.prototype.disableMove;
	Pokemon.prototype.disableMove = function (moveid, isHidden, sourceEffect, ...rest) {
		const t = c(), fx = sourceEffect || this.battle.effect;
		if (t && fx && fx.id === 'torment') t.torment.disabled++;
		return disableMove.call(this, moveid, isHidden, sourceEffect, ...rest);
	};
	const cureStatus = Pokemon.prototype.cureStatus;
	Pokemon.prototype.cureStatus = function (...args) {
		const t = c(), slp = this.status === 'slp', am = this.battle.activeMove;
		const r = cureStatus.apply(this, args);
		if (t && r && slp && am && am.id === 'uproar') t.uproar.sleeperWoken++;
		return r;
	};
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const t = c();
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		void t;
		return r;
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const t = c();
		const r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
		if (t && !Array.isArray(target) && target && target.volatiles && r === null) {
			if (eventid === 'TryHit' && sourceEffect && sourceEffect.id === 'perishsong') t.perish.blockedByAbility++;
		}
		if (t && eventid === 'TryAddVolatile' && !r && relayVar && relayVar.id === 'yawn') {
			const sg = target.side.sideConditions.safeguard, et = this.field.terrain;
			if (sg) t.yawn.blockedBySafeguard++;
			if (et === 'electricterrain' || et === 'mistyterrain') t.yawn.blockedByTerrain++;
		}
		return r;
	};
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (boosts, target, source, effect, ...rest) {
		const t = c(), fx = effect || this.effect;
		const r = boost.call(this, boosts, target, source, effect, ...rest);
		if (t && fx) {
			if (fx.id === 'silktrap') t.guards.silkTrapSpeedDrop++;
			if (fx.id === 'syrupbomb') t.tarshot.syrupDrop++;
		}
		return r;
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c(), id = typeof move === 'string' ? move : move.id;
		if (t) {
			const wr = !!this.battle.field.pseudoWeather.wonderroom;
			if (wr && ['psyshock', 'psystrike', 'secretsword', 'bodypress', 'foulplay'].includes(id)) t.rooms.specialOnWonderRoom++;
			if (id === 'magneticflux') { t.flux.used++; if (!pokemon.hasAbility(['plus', 'minus'])) t.flux.failed++; }
			if (id === 'rollout' && pokemon.volatiles.rollout) {
				if (pokemon.volatiles.rollout.hitCount >= 2) t.rollout.hit3++;
				if (pokemon.volatiles.rollout.hitCount >= 4) t.rollout.hit5++;
			}
			if (id === 'feint') t.guards.feintBroke++;
			if (id === 'struggle' && pokemon.volatiles.torment) t.torment.struggleUnderTorment++;
			if (id === 'tarshot') { /* the log line counts it */ }
		}
		return useMove.call(this, move, pokemon, options);
	};
	const getDamage = BattleActions.prototype.getDamage;
	BattleActions.prototype.getDamage = function (source, target, move, suppressMessages) {
		const t = c();
		if (t && target && target.volatiles && target.volatiles.tarshot && move && move.type === 'Fire') t.tarshot.fireBoosted++;
		if (t && target && target.ability === 'dryskin' && move && move.type === 'Fire') t.weather.drySkinFireHit++;
		return getDamage.call(this, source, target, move, suppressMessages);
	};
	const endTurn = Battle.prototype.endTurn;
	Battle.prototype.endTurn = function (...args) {
		const t = c();
		if (t) {
			for (const side of this.sides) for (const p of side.active) {
				if (!p || p.fainted) continue;
				if (p.ability === 'klutz' && p.item) t.klutz.holderTurns++;
				if (this.field.pseudoWeather.magicroom && p.item) t.rooms.itemsSuppressedTurns++;
				if (p.ability === 'windrider' && p.side.sideConditions.tailwind) t.wind.tailwindOnRiderSide++;
			}
		}
		return endTurn.apply(this, args);
	};
	const eachEvent = Battle.prototype.eachEvent;
	Battle.prototype.eachEvent = function (eventid, effect, ...rest) {
		const t = c();
		if (t && eventid === 'Weather' && this.field.weather && this.field.suppressingWeather()) t.weather.suppressedResidual++;
		return eachEvent.call(this, eventid, effect, ...rest);
	};
}

// A scripted choice that Showdown rejects (a switch while trapped, a move disabled by Torment, a locked move that only accepts move 1, a request for a switch after a faint)
// is repaired rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no candidate left ends the
// script (the random policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step that is being rejected.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

function recordScenario(scenario, rnd) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const saved = JSON.stringify(tally);
		commits = 0;
		current = JSON.parse(saved);
		try {
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			tally = current;
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10G_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
			const idx = commits, side = m[1] === 'p1' ? 0 : 1;
			if (idx >= choices.length) throw e;
			const key = `${idx}/${side}`;
			const done = tried.get(key) || new Set([m[2]]);
			tried.set(key, done);
			const noTera = m[2].replace(/ terastallize$/, '');
			const cands = /terastallize$/.test(m[2]) && !done.has(noTera) ? [noTera] :
				/switch response/.test(m[3]) ? ['switch 2', 'switch 3', 'switch 4', 'switch 5', 'switch 6'] :
				['move 1', 'move 2', 'move 3', 'move 4', 'switch 2', 'switch 3'];
			const next = cands.find(x => !done.has(x));
			if (next === undefined) { choices = choices.slice(0, idx); if (choices.length === 0) choices = undefined; continue; }
			done.add(next);
			choices[idx][side] = next;
			repairs++;
			void rnd;
		} finally {
			current = null;
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10g.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10g-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0, policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		// the random policy can pick a switch that record.js's legal list offers and Showdown then refuses (a script's own rejection is repaired inside):
		// the battle is recorded again with another policy seed
		for (let attempt = 0; ; attempt++) {
			try { result = recordScenario(scenario, null); break; } catch (e) {
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
			}
		}
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10g-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10g seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const missingMoves = ENTRY_MOVES.filter(m => !teamMoves.has(m)), missingAbilities = ENTRY_ABILITIES.filter(a => !teamAbilities.has(abilityName(a)));
	console.error(missingMoves.length || missingAbilities.length ? `ON NO TEAM: ${missingMoves.concat(missingAbilities).join(', ')}` : 'every entry is on some team');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
