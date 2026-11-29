#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10a" (the modifier abilities) and records each on Showdown.
//
// Slice 10a accepts 76 abilities (docs/handlers.md, "10a findings"). The teams are slice 5's (gen-slice5.js `assign`) with the 10a abilities sprinkled on the sets;
// about a quarter of the battles are plain random play over those, the rest are scripted openings of one kind each (a pair of choices per decision point; the random
// policy takes over when the script ends, and a script Showdown rejects is repaired, or cut to its longest accepted prefix). Each kind has a holder, whose ability is
// drawn from the kind's list, a foe built to meet it, and a script of ten turns of moves (with a Terastallization now and then):
//   hitboost   Stamina, Water Compaction, Steam Engine, Thermal Exchange, Seed Sower, Tangling Hair hit by Water, Fire, Electric and contact moves
//   absorb     Volt Absorb, Storm Drain, Well-Baked Body against Electric, Water and Fire moves (below full HP, and at full HP)
//   power      Iron Fist, Mega Launcher, Tough Claws, Punk Rock, Reckless, Rivalry, Sand Force, Flare Boost, Toxic Boost, Analytic, Solar Power, Steely Spirit,
//              Dragon's Maw, Rocky Payload, Adaptability, Stakeout, Hustle, Hadron Engine, Orichalcum Pulse, Long Reach with their moves
//   bulk       Fluffy, Ice Scales, Shadow Shield, Punk Rock, Thick Fat, Marvel Scale, Fur Coat, Grass Pelt against the moves they weaken
//   accuracy   Compound Eyes, Hustle, Sand Veil, Snow Cloak, Tangled Feet, Wonder Skin with inaccurate moves on either side
//   speed      Quick Feet (paralysed), Surge Surfer, Gale Wings, Triage, Quick Draw, Mycelium Might (with Quick Claw and Custap Berry) in a speed or priority contest
//   crit       Merciless (a poisoned foe), Super Luck, Battle Armor against the moves that crit
//   boost      Simple, Hyper Cutter, White Smoke, Illuminate against Intimidate and the stage-lowering moves
//   status     Vital Spirit (Rest), Water Veil and Thermal Exchange against Will-O-Wisp and Flame Orb
//   dragout    Suction Cups against Roar, Whirlwind, Dragon Tail and Circle Throw
//   weight     Heavy Metal and Light Metal against Low Kick, Grass Knot and Heavy Slam, on both sides
//   ruin       Beads, Sword and Tablets of Ruin (on one side or both) with Physical and Special moves, Body Press and Foul Play
//   priority   Armor Tail and Dazzling against priority moves (and Prankster status moves)
//   ignore     Teravolt and Turboblaze against Levitate, Sap Sipper, Water Absorb and the other breakable abilities; Mycelium Might against Good as Gold
//   noop       the singles no-ops (Commander, Minus, Plus, Power Spot, Propeller Tail, Stalwart, Symbiosis, Telepathy, Honey Gather, Run Away) with plain moves and berries
//
// Usage: node gen-slice10a.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10a-<seed>.json and slice10a-{moves,species,abilities,items}.json (copies of the pool). A tally is printed to stderr: for each ability of
// the phase, how many times Showdown ran one of its handlers and in how many of those it acted (it returned a value, wrote to the log or chained a modifier). The tally is computed by
// wrapping the ability objects' callbacks (observation only).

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

const MINE = ['adaptability', 'analytic', 'armortail', 'battlearmor', 'beadsofruin', 'commander', 'compoundeyes', 'dazzling', 'dragonsmaw', 'flareboost', 'fluffy',
	'furcoat', 'galewings', 'grasspelt', 'hadronengine', 'heavymetal', 'honeygather', 'hustle', 'hypercutter', 'icescales', 'illuminate', 'ironfist', 'lightmetal',
	'longreach', 'marvelscale', 'megalauncher', 'merciless', 'minus', 'myceliummight', 'orichalcumpulse', 'plus', 'powerspot', 'propellertail', 'punkrock', 'quickdraw',
	'quickfeet', 'reckless', 'rivalry', 'rockypayload', 'runaway', 'sandforce', 'sandveil', 'seedsower', 'shadowshield', 'simple', 'snowcloak', 'solarpower', 'stakeout',
	'stalwart', 'stamina', 'steamengine', 'steelyspirit', 'stormdrain', 'suctioncups', 'superluck', 'surgesurfer', 'swordofruin', 'symbiosis', 'tabletsofruin',
	'tangledfeet', 'tanglinghair', 'telepathy', 'teravolt', 'thermalexchange', 'thickfat', 'toughclaws', 'toxicboost', 'triage', 'turboblaze', 'vitalspirit', 'voltabsorb',
	'watercompaction', 'waterveil', 'wellbakedbody', 'whitesmoke', 'wonderskin'];

const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

let lastKind = 'random';
const teamAbilities = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100101);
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
	const mine = MINE.filter(hasAb);
	const itemsOnly = (ids) => ids.filter(hasIt);

	// the sprinkle: a 10a ability on many sets, and the items that meet them, so that unscripted play meets them too
	const SPRINKLE_ITEMS = itemsOnly(['flameorb', 'toxicorb', 'quickclaw', 'custapberry', 'sitrusberry', 'lumberry', 'rockyhelmet', 'lifeorb', 'focussash', 'leftovers']);
	const KIT = only(['sandstorm', 'sunnyday', 'snowscape', 'electricterrain', 'grassyterrain', 'thunderwave', 'willowisp', 'toxic', 'confuseray', 'growl', 'roar', 'swordsdance',
		'lowkick', 'grassknot', 'heavyslam', 'bodypress', 'foulplay', 'quickattack', 'suckerpunch', 'extremespeed', 'rest', 'recover', 'drainpunch', 'gigadrain', 'closecombat']);
	const put = (s, id) => {
		if (!id || !has(id) || s.moves.includes(id)) return;
		s.moves[int(4)] = id;
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 55) s.ability = abilityName(pick(mine));
		if (int(100) < 25) s.item = itemName(pick(SPRINKLE_ITEMS));
		if (int(100) < 35) put(s, pick(KIT));
	}
	const noteTeams = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) teamAbilities.add(s.ability); };

	const kinds = [
		['random', 24], ['hitboost', 8], ['absorb', 5], ['power', 14], ['bulk', 7], ['accuracy', 6], ['speed', 7], ['crit', 3], ['boost', 4], ['status', 3], ['dragout', 2],
		['weight', 3], ['ruin', 4], ['priority', 3], ['ignore', 3], ['noop', 6],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	if (kind === 'random') { noteTeams(); return scenario; }

	// ---- the duel
	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
	const hIdx = hIsA ? aIdx : bIdx;
	const duoRaw = (a, b) => { const p = [null, null]; p[aIdx] = a; p[bIdx] = b; return p; };
	const hc = (h, o) => (hIsA ? duoRaw(h, o) : duoRaw(o, h));
	const full = () => { const p = [null, null]; p[aIdx] = 'team 123456'; p[bIdx] = 'team 123456'; return p; };
	void hIdx;
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const species = (s, id) => { s.species = speciesName(id); };
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
	const attacks = pool.moves.filter(id => plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const quiet = only(['recover', 'roost', 'calmmind', 'swordsdance', 'protect', 'substitute', 'bulkup', 'nastyplot', 'agility']);
	const idle = () => pick(quiet.length ? quiet : only(['swordsdance', 'recover']));
	const strikeAt = (s, list) => { const ok = (list || mild).filter(id => hits(id, s)); return pick(ok.length ? ok : (list || mild)); };
	const ofType = (t, cat) => attacks.filter(id => mv(id).type === t && (!cat || mv(id).category === cat));
	const withFlag = (f, extra) => attacks.filter(id => mv(id).flags[f] && (!extra || extra(mv(id))));
	const setMoves = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = idle(); if (!s.moves.includes(m)) s.moves.push(m); else s.moves.push(pick(pool.moves.filter(x => !s.moves.includes(x)))); }
		s.moves = [...new Set(s.moves)];
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const teraMaybe = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const duel = (hFast, levelH, levelO) => {
		const lh = levelH || 100, lo = levelO || 70;
		const fastSide = hFast ? H : O;
		steady(H, lh, fastSide === H ? 252 : 0);
		steady(O, lo, fastSide === O ? 252 : 0);
		H.evs.def = 128; H.evs.spd = 128; H.evs.hp = 252;
		for (let k = 0; k < 400; k++) {
			const a = pick(real), b = pick(real);
			const sa = speStat(a, lh, fastSide === H ? 252 : 0), sb = speStat(b, lo, fastSide === O ? 252 : 0);
			if (hFast ? sa > sb + 10 : sb > sa + 10) { species(H, a); species(O, b); return; }
		}
		species(H, pick(real)); species(O, pick(real));
	};
	const slots = (s) => s.moves.map((m, i) => [m, i + 1]);
	const slotOf = (s, id) => s.moves.indexOf(id) + 1;
	void slots; void slotOf;
	// a script is a list of move ids for each side; the slot numbers are found from the sets after they are written
	const play = (n, hMoves, oMoves) => {
		const hs = hMoves.filter(id => H.moves.includes(id)).map(id => H.moves.indexOf(id) + 1);
		const os = oMoves.filter(id => O.moves.includes(id)).map(id => O.moves.indexOf(id) + 1);
		const hList = hs.length ? hs : [1], oList = os.length ? os : [1];
		scenario.choices = [full(), ...Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hList)}`), `move ${pick(oList)}`))];
	};
	const pickEx = (xs, fallback) => (xs.length ? pick(xs) : fallback);

	if (kind === 'hitboost') {
		const hA = pick(['stamina', 'watercompaction', 'steamengine', 'thermalexchange', 'seedsower', 'tanglinghair', 'stamina']);
		duel(int(2) === 0);
		ab(H, hA);
		const foeMoves = [pickEx(ofType('Water'), null), pickEx(ofType('Fire'), null), pickEx(ofType('Electric'), null), pickEx(withFlag('contact'), null), pickEx(withFlag('contact'), null), strikeAt(H)];
		if (hA === 'seedsower') item(H, pick(itemsOnly(['terrainextender', ''])));
		setMoves(H, idle(), strikeAt(O), 'recover', 'roost');
		setMoves(O, ...foeMoves.filter(Boolean).slice(0, 4));
		if (int(3) === 0) put(O, pick(only(['multiattack', 'tripleaxel', 'populationbomb', 'bulletseed', 'iciclespear'])));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'absorb') {
		const hA = pick(['voltabsorb', 'stormdrain', 'wellbakedbody']);
		duel(int(2) === 0);
		ab(H, hA);
		const t = hA === 'voltabsorb' ? 'Electric' : hA === 'stormdrain' ? 'Water' : 'Fire';
		setMoves(H, strikeAt(O), pick(only(['bellydrum', 'substitute', 'swordsdance', 'recover'])), 'protect', 'roost');
		setMoves(O, pickEx(ofType(t), 'tackle'), pickEx(ofType(t, 'Special'), 'tackle'), pickEx(ofType(t, 'Physical'), 'tackle'), strikeAt(H));
		if (int(2) === 0) item(H, pick(itemsOnly(['sitrusberry', 'lifeorb', 'leftovers', 'airballoon'])));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'power') {
		const hA = pick(['ironfist', 'megalauncher', 'toughclaws', 'punkrock', 'reckless', 'rivalry', 'sandforce', 'flareboost', 'toxicboost', 'analytic', 'solarpower', 'steelyspirit',
			'dragonsmaw', 'rockypayload', 'adaptability', 'adaptability', 'stakeout', 'hustle', 'hadronengine', 'orichalcumpulse', 'longreach', 'rivalry', 'toxicboost', 'toxicboost', 'flareboost']);
		duel(hA === 'analytic' ? false : int(2) === 0, 100, 80);
		ab(H, hA);
		const gendered = real.filter(id => { const g = dex.species.get(id).gender; return g === ''; });
		if (hA === 'rivalry') { species(H, pick(gendered)); species(O, pick(gendered)); H.gender = pick(['M', 'F']); O.gender = pick(['M', 'F']); }
		let hm, extra = [];
		switch (hA) {
		case 'ironfist': hm = withFlag('punch'); break;
		case 'megalauncher': hm = withFlag('pulse'); break;
		case 'toughclaws': case 'longreach': hm = withFlag('contact'); break;
		case 'punkrock': hm = withFlag('sound'); break;
		case 'reckless': hm = pool.moves.filter(id => { const m = mv(id); return (m.recoil || m.hasCrashDamage || ['highjumpkick', 'jumpkick', 'axekick', 'supercellslam'].includes(id)) && m.category !== 'Status'; }); break;
		case 'sandforce': hm = [...ofType('Rock'), ...ofType('Ground'), ...ofType('Steel')]; extra = only(['sandstorm']); break;
		case 'flareboost': hm = attacks.filter(id => mv(id).category === 'Special'); item(H, 'flameorb'); break;
		case 'toxicboost': hm = attacks.filter(id => mv(id).category === 'Physical'); item(H, 'toxicorb'); break;
		case 'solarpower': hm = attacks.filter(id => mv(id).category === 'Special'); extra = only(['sunnyday']); break;
		case 'steelyspirit': hm = ofType('Steel'); break;
		case 'dragonsmaw': hm = ofType('Dragon'); break;
		case 'rockypayload': hm = ofType('Rock'); break;
		case 'hadronengine': hm = [...ofType('Electric', 'Special'), ...attacks.filter(id => mv(id).category === 'Special')]; extra = only(['electricterrain']); break;
		case 'orichalcumpulse': hm = attacks.filter(id => mv(id).category === 'Physical'); break;
		case 'adaptability': hm = attacks.filter(id => types(H).includes(mv(id).type)); if (int(2) === 0) H.teraType = pick(dex.types.names().filter(t => t !== 'Stellar')); break;
		default: hm = attacks;
		}
		if (!hm.length) hm = attacks;
		const m1 = pick(hm), m2 = pick(hm), m3 = pick(hm);
		setMoves(H, m1, m2, ...(extra.length ? extra : [m3]), idle());
		if (hA === 'stakeout') { H.moves = [m1, m2, m3, idle()].filter(Boolean); setMoves(H, ...H.moves); }
		setMoves(O, strikeAt(H), strikeAt(H), idle(), ...(hA === 'sandforce' ? [] : [pick(mild)]));
		if (hA === 'toxicboost' || hA === 'flareboost') O.item = '';
		if (hA === 'stakeout') {
			// the foe switches in at turn 2 and 4: its `activeTurns` is 0 when the holder attacks the newcomer
			scenario.choices = [full(), hc(`move ${H.moves.indexOf(m1) + 1}`, 'move 1'), hc(`move ${H.moves.indexOf(m1) + 1}`, 'switch 2'), hc(`move ${H.moves.indexOf(m2) + 1}`, 'move 1'),
				hc(`move ${H.moves.indexOf(m2) + 1}`, 'switch 3'), hc(`move ${H.moves.indexOf(m1) + 1}`, 'move 1'), hc(`move ${H.moves.indexOf(m2) + 1}`, 'move 2'), hc('move 1', 'move 1')];
		} else {
			play(10, [...H.moves], [...O.moves]);
		}
	} else if (kind === 'bulk') {
		const hA = pick(['fluffy', 'icescales', 'shadowshield', 'punkrock', 'thickfat', 'marvelscale', 'furcoat', 'grasspelt', 'fluffy', 'shadowshield']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		let om;
		switch (hA) {
		case 'fluffy': om = [...withFlag('contact'), ...ofType('Fire'), ...ofType('Fire', 'Physical').filter(id => mv(id).flags.contact)]; break;
		case 'icescales': om = attacks.filter(id => mv(id).category === 'Special'); break;
		case 'punkrock': om = withFlag('sound'); break;
		case 'thickfat': om = [...ofType('Ice'), ...ofType('Fire')]; break;
		case 'furcoat': om = attacks.filter(id => mv(id).category === 'Physical'); break;
		default: om = attacks;
		}
		if (!om.length) om = attacks;
		setMoves(H, strikeAt(O), 'recover', pick(only(['grassyterrain', 'willowisp', 'toxic', 'thunderwave', 'roost'])), idle());
		setMoves(O, strikeAt(H, om), strikeAt(H, om), pick(only(['willowisp', 'toxic', 'thunderwave'])), strikeAt(H));
		if (hA === 'marvelscale') { put(O, pick(only(['willowisp', 'toxic', 'thunderwave']))); item(H, pick(itemsOnly(['flameorb', 'toxicorb', '']))); }
		if (hA === 'punkrock' && has('hypervoice')) put(H, 'hypervoice');
		if (hA === 'thickfat' && has('flamethrower')) put(O, pick(only(['flamethrower', 'icebeam', 'icepunch', 'firepunch'])));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'accuracy') {
		const hA = pick(['compoundeyes', 'hustle', 'sandveil', 'snowcloak', 'tangledfeet', 'tangledfeet', 'wonderskin']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		const loose = attacks.filter(id => typeof mv(id).accuracy === 'number' && mv(id).accuracy < 100);
		const looseStatus = pool.moves.filter(id => mv(id).category === 'Status' && typeof mv(id).accuracy === 'number' && mv(id).accuracy < 100 && mv(id).target === 'normal' && !mv(id).flags.charge &&
			!mv(id).volatileStatus || ['toxic', 'willowisp', 'thunderwave'].includes(id));
		void loose;
		const looseAtk = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && typeof m.accuracy === 'number' && m.accuracy >= 60 && m.accuracy < 100 && m.priority === 0 && !m.multihit && !m.selfSwitch && !m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.ohko && !m.self; });
		const hm = hA === 'hustle' ? looseAtk.filter(id => mv(id).category === 'Physical') : looseAtk;
		const first = hA === 'sandveil' ? 'sandstorm' : hA === 'snowcloak' ? 'snowscape' : null;
		setMoves(H, pickEx(hm, 'tackle'), strikeAt(O), idle(), 'recover');
		const om = first ? [...looseAtk] : looseAtk;
		setMoves(O, ...(first ? [first] : []), pickEx(hA === 'tangledfeet' ? only(['dynamicpunch', 'psybeam', 'confusion', 'waterpulse', 'hurricane', 'strangesteam']) : [], null), pickEx(hA === 'tangledfeet' ? only(['dynamicpunch', 'psybeam', 'confusion']) : [], null), pickEx(om, 'tackle'), pickEx(om, 'tackle'), pick(only(['toxic', 'willowisp', 'thunderwave', 'confuseray', 'leechseed'])));
		if (hA === 'wonderskin') setMoves(O, ...only(['toxic', 'willowisp', 'thunderwave', 'leechseed']).slice(0, 3), pick(mild));
		if (hA === 'sandveil' || hA === 'snowcloak') { O.item = ''; if (hA === 'sandveil') { species(H, pick(real.filter(id => !types({ species: speciesName(id) }).some(t => ['Rock', 'Ground', 'Steel'].includes(t))))); } }
		void looseStatus;
		play(12, [...H.moves], [...O.moves]);
	} else if (kind === 'speed') {
		const hA = pick(['quickfeet', 'surgesurfer', 'galewings', 'triage', 'quickdraw', 'myceliummight', 'quickdraw', 'quickfeet']);
		duel(hA === 'quickdraw' ? false : int(2) === 0, 100, 90);
		ab(H, hA);
		const drain = pool.moves.filter(id => mv(id).flags.heal && mv(id).category !== 'Status' || (mv(id).drain && mv(id).category !== 'Status'));
		const heals = pool.moves.filter(id => mv(id).flags.heal);
		switch (hA) {
		case 'quickfeet': setMoves(H, strikeAt(O), strikeAt(O), idle(), 'recover'); setMoves(O, 'thunderwave', strikeAt(H), strikeAt(H), 'thunderwave'); if (int(2) === 0) { H.item = ''; item(H, pick(itemsOnly(['toxicorb', 'flameorb']))); } break;
		case 'surgesurfer': setMoves(H, 'electricterrain', strikeAt(O), idle(), 'recover'); setMoves(O, strikeAt(H), strikeAt(H), idle(), pick(only(['electricterrain', 'grassyterrain']))); break;
		case 'galewings': { const fly = ofType('Flying'); setMoves(H, pickEx(fly, 'tackle'), pickEx(fly, 'tackle'), strikeAt(O), 'roost'); setMoves(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H)); break; }
		case 'triage': setMoves(H, pickEx(heals, 'recover'), pickEx(drain, 'recover'), strikeAt(O), 'recover'); setMoves(O, pick(only(['quickattack', 'extremespeed', 'aquajet'])), strikeAt(H), strikeAt(H), idle()); break;
		case 'quickdraw': setMoves(H, strikeAt(O), strikeAt(O), strikeAt(O), idle()); setMoves(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H)); if (int(3) === 0) item(H, 'quickclaw'); break;
		default: {
			const tgtAb = pick(['goodasgold', 'magicbounce', 'levitate', 'sturdy', 'soundproof', 'noability']);
			setMoves(H, pick(only(['toxic', 'willowisp', 'thunderwave', 'leechseed', 'taunt'])), pick(only(['toxic', 'willowisp', 'thunderwave'])), idle(), strikeAt(O));
			setMoves(O, strikeAt(H), idle(), strikeAt(H), 'recover'); ab(O, tgtAb);
			item(H, pick(itemsOnly(['quickclaw', 'custapberry', 'quickclaw'])));
			if (H.item === itemName('custapberry')) { H.evs.hp = 0; H.level = 55; }
		}
		}
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'crit') {
		const hA = pick(['merciless', 'superluck', 'battlearmor', 'battlearmor']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		const crits = attacks.filter(id => mv(id).critRatio >= 2 || mv(id).willCrit);
		if (hA === 'battlearmor') {
			setMoves(H, idle(), 'recover', 'protect', strikeAt(O));
			setMoves(O, pickEx(crits, 'tackle'), pickEx(crits, 'tackle'), pick(only(['focusenergy', 'swordsdance'])), strikeAt(H));
			if (int(2) === 0) item(O, 'scopelens');
		} else {
			setMoves(H, pick(only(['toxic', 'toxic'])), pickEx(crits, 'tackle'), strikeAt(O), pickEx(crits, 'tackle'));
			setMoves(O, idle(), 'recover', strikeAt(H), idle());
			if (hA === 'superluck') { setMoves(H, pickEx(crits, 'tackle'), pickEx(crits, 'tackle'), strikeAt(O), idle()); if (int(2) === 0) item(H, 'scopelens'); }
		}
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'boost') {
		const hA = pick(['simple', 'hypercutter', 'whitesmoke', 'illuminate', 'simple']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		setMoves(H, pick(only(['swordsdance', 'nastyplot', 'bulkup', 'calmmind'])), pick(only(['swordsdance', 'dragondance', 'agility'])), strikeAt(O), strikeAt(O));
		setMoves(O, pick(only(['growl', 'charm', 'screech', 'sandattack', 'tickle', 'metalsound'])), pick(only(['growl', 'screech', 'leer', 'sandattack', 'smokescreen', 'tickle'])), strikeAt(H), pick(only(['closecombat', 'superpower', 'overheat', 'dracometeor', 'leafstorm'])));
		if (int(2) === 0) ab(O, 'intimidate');
		if (int(2) === 0) { put(H, pick(only(['tackle', 'uturn']))); }
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'status') {
		const hA = pick(['vitalspirit', 'waterveil', 'thermalexchange', 'waterveil', 'thermalexchange']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		if (hA === 'vitalspirit') {
			if (int(2) === 0) {
				// a foe that sleeps (Rest, after the holder's first hit: Rest fails at full HP) is given Vital Spirit by Skill Swap: its Update cures the sleep
				setMoves(H, 'skillswap', strikeAt(O), idle(), 'recover'); setMoves(O, 'rest', strikeAt(H), idle(), 'recover');
				scenario.choices = [full(), hc('move 2', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 2'), hc('move 2', 'move 2'), hc('move 1', 'move 1')];
			} else {
				setMoves(H, 'rest', strikeAt(O), idle(), 'recover'); setMoves(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H)); if (int(2) === 0) item(H, 'chestoberry');
			}
		}
		else {
			setMoves(H, strikeAt(O), pickEx(ofType('Fire'), 'tackle'), idle(), 'recover');
			setMoves(O, 'willowisp', pickEx(only(['flamethrower', 'scald', 'firepunch', 'flareblitz', 'sacredfire', 'fireblast', 'lavaplume']), 'tackle'), strikeAt(H), 'willowisp');
			if (int(2) === 0) { item(H, 'flameorb'); }
		}
		if (!scenario.choices) play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'dragout') {
		duel(int(2) === 0, 100, 90);
		ab(H, 'suctioncups');
		setMoves(H, strikeAt(O), idle(), 'recover', strikeAt(O));
		setMoves(O, ...only(['roar', 'whirlwind', 'dragontail', 'circlethrow']).sort(() => rnd() - 0.5).slice(0, 3), strikeAt(H));
		scenario.teams[hIsA ? bIdx : aIdx].forEach(() => {});
		play(8, [...H.moves], [...O.moves]);
	} else if (kind === 'weight') {
		const hA = pick(['heavymetal', 'lightmetal']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		const wm = only(['lowkick', 'grassknot', 'heavyslam']);
		setMoves(H, ...wm, idle());
		setMoves(O, ...wm.sort(() => rnd() - 0.5), idle());
		if (int(2) === 0) ab(O, pick(['heavymetal', 'lightmetal']));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'ruin') {
		const ruins = ['beadsofruin', 'swordofruin', 'tabletsofruin'];
		duel(int(2) === 0, 100, 90);
		const hA = pick(ruins);
		ab(H, hA);
		if (int(3) === 0) ab(O, pick(ruins));
		const phys = attacks.filter(id => mv(id).category === 'Physical'), spec = attacks.filter(id => mv(id).category === 'Special');
		setMoves(H, pick(phys), pick(spec), pick(only(['bodypress', 'foulplay'])), idle());
		setMoves(O, pick(phys), pick(spec), pick(only(['bodypress', 'foulplay', 'psyshock', 'psystrike'])), pick(only(['bodypress', 'foulplay'])));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'priority') {
		const hA = pick(['armortail', 'dazzling']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		const prio = attacks.concat(pool.moves.filter(id => mv(id).category !== 'Status' && mv(id).priority > 0 && mv(id).basePower > 0 && !mv(id).flags.charge)).filter(id => mv(id).priority > 0);
		const prioStatus = pool.moves.filter(id => mv(id).category === 'Status' && mv(id).priority > 0 && mv(id).target !== 'all' && !['protect', 'detect', 'spikyshield', 'kingsshield', 'banefulbunker', 'obstruct', 'silktrap', 'burningbulwark', 'endure', 'quickguard', 'wideguard', 'maxguard'].includes(id));
		setMoves(H, pickEx(prio, 'quickattack'), strikeAt(O), idle(), 'recover');
		setMoves(O, pickEx(prio, 'quickattack'), pickEx(prio, 'suckerpunch'), pickEx(prioStatus, 'protect'), strikeAt(H));
		if (int(2) === 0) ab(O, 'prankster');
		if (has('grassyglide') && int(3) === 0) put(O, 'grassyglide');
		if (has('grassyterrain') && int(3) === 0) put(H, 'grassyterrain');
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'ignore') {
		const hA = pick(['teravolt', 'turboblaze', 'myceliummight']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		const tgt = hA === 'myceliummight' ? 'goodasgold' : pick(['levitate', 'sapsipper', 'waterabsorb', 'sturdy', 'multiscale', 'flashfire', 'bulletproof', 'soundproof', 'goodasgold']);
		ab(O, tgt);
		const hm = hA === 'myceliummight' ? [...only(['toxic', 'willowisp', 'thunderwave', 'leechseed']), strikeAt(O)] :
			[pickEx(ofType('Ground'), 'tackle'), pickEx(ofType('Grass'), 'tackle'), pickEx(ofType('Water'), 'tackle'), pickEx(ofType('Fire'), 'tackle')];
		setMoves(H, ...hm.slice(0, 4));
		setMoves(O, strikeAt(H), idle(), 'recover', strikeAt(H));
		play(10, [...H.moves], [...O.moves]);
	} else if (kind === 'noop') {
		const hA = pick(['commander', 'minus', 'plus', 'powerspot', 'propellertail', 'stalwart', 'symbiosis', 'telepathy', 'honeygather', 'runaway', 'symbiosis', 'symbiosis', 'symbiosis', 'symbiosis']);
		duel(int(2) === 0, 100, 90);
		ab(H, hA);
		setMoves(H, strikeAt(O), strikeAt(O), idle(), 'recover');
		setMoves(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (hA === 'symbiosis') { item(H, pick(itemsOnly(['sitrusberry', 'sitrusberry', 'lumberry', 'chestoberry']))); put(O, pick(only(['willowisp', 'toxic', 'thunderwave']))); H.level = 40; H.evs.hp = 0; }
		if (hA === 'minus' || hA === 'plus' || hA === 'powerspot') for (const s of scenario.teams[hIdx]) if (int(2) === 0) ab(s, pick(['minus', 'plus', 'powerspot']));
		play(8, [...H.moves], [...O.moves]);
	}
	noteTeams();
	void cycle;
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally: each handler of the phase's abilities is wrapped (the Ability objects are frozen: a copy goes into the dex's cache). A call counts; it acted when it
// returned a value or the battle log grew while it ran.
let tally = null;
function newTally() {
	const t = {};
	for (const id of MINE) t[id] = { calls: 0, acted: 0 };
	return t;
}
function installTally() {
	let activeBattle = null;
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (...args) {
		const prev = activeBattle;
		activeBattle = this;
		try { return runEvent.apply(this, args); } finally { activeBattle = prev; }
	};
	// Battle Armor's `onCriticalHit: false` is no function: the event run on its holder is counted
	const runEvent2 = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, ...rest) {
		if (tally && eventid === 'CriticalHit' && target && target.ability === 'battlearmor') { tally.battlearmor.calls++; tally.battlearmor.acted++; }
		return runEvent2.call(this, eventid, target, ...rest);
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (...args) {
		const prev = activeBattle;
		activeBattle = this;
		try { return singleEvent.apply(this, args); } finally { activeBattle = prev; }
	};
	for (const id of MINE) {
		const orig = dex.abilities.get(id);
		const copy = Object.assign(Object.create(Object.getPrototypeOf(orig)), orig);
		for (const key of Object.keys(orig)) {
			if (typeof orig[key] !== 'function' || !/^on[A-Z]/.test(key)) continue;
			const f = orig[key];
			copy[key] = function (...args) {
				const b = activeBattle || this;
				const before = b && b.log ? b.log.length : 0;
				const mod = b && b.event ? b.event.modifier : undefined;
				// a handler that edits its argument in place: the boost table of ChangeBoost and TryBoost, the flags and the ignore fields of ModifyMove
				const snap = () => (key === 'onChangeBoost' || key === 'onTryBoost') ? JSON.stringify(args[0]) :
					key === 'onModifyMove' ? JSON.stringify([args[0].flags, args[0].ignoreAbility, args[0].ignoreEvasion, args[0].tracksTarget]) : '';
				const seen = snap();
				const r = f.apply(this, args);
				if (tally) {
					tally[id].calls++;
					if (r !== undefined || (b && b.log && b.log.length > before) || (b && b.event && b.event.modifier !== mod) || snap() !== seen) tally[id].acted++;
				}
				return r;
			};
		}
		dex.abilities.abilityCache.set(id, copy);
	}
}

// A scripted choice that Showdown rejects is repaired: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no
// candidate left ends the script (the random policy takes over there).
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
			return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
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
		console.error('usage: node gen-slice10a.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	for (const id of MINE) if (!pool.abilities.includes(id)) throw new Error(`the pool has no ${id}`);
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10a-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	installTally();
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0, policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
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
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10a-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10a seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ${pool.moves.length} moves, ${pool.species.length} species, ` +
		`${pool.abilities.length} abilities, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const never = MINE.filter(id => tally[id].acted === 0);
	const noTeam = MINE.filter(id => !teamAbilities.has(abilityName(id)));
	console.error('  ability: calls/acted');
	console.error('  ' + MINE.map(id => `${id} ${tally[id].calls}/${tally[id].acted}`).join(', '));
	console.error(never.length ? `NEVER ACTED: ${never.join(', ')}` : 'every ability acted');
	console.error(noTeam.length ? `ON NO TEAM: ${noTeam.join(', ')}` : 'every ability is on a team');
}

module.exports = { assign };
