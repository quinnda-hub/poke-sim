#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10f" (charge, two-turn, accuracy, grounding, OHKO and volatile moves) and records each on Showdown.
//
// Slice 10f adds 28 moves (Ally Switch, Aqua Ring, Beak Blast, Bounce, Burning Bulwark, Charge, Defense Curl, Detect, Dig, Disable, Dive, Echoed Voice, Electro Shot,
// Fissure, Fly, Focus Punch, Follow Me, Freeze Shock, Fury Cutter, Glaive Rush, Grav Apple, Gravity, Guillotine, Horn Drill, Ice Burn, Ingrain, Lock-On, Minimize) and
// the ability No Guard. About 15% of the battles are plain random play with the new moves (and No Guard) sprinkled on the sets; the rest are scripted openings of one
// kind each (a pair of choices per decision point; the random policy takes over when the script ends, and a choice Showdown rejects is repaired with the next candidate):
//   twoturn     a charge move (Fly, Bounce, Dig, Dive, Freeze Shock, Ice Burn, Electro Shot) against the moves that reach it and the moves that miss it; Power Herb
//   rain        Electro Shot in rain (no charge turn) and with Power Herb
//   lockon      Lock-On then a low-accuracy move, against a Pokemon in the semi-invulnerable turn of a charge move
//   noguard     No Guard on either side against low-accuracy moves, OHKO moves and charge moves
//   gravity     Gravity against Fly, Bounce, Magnet Rise, Smack Down, High Jump Kick, Grav Apple and an Air Balloon holder, and accuracy under it
//   smackdown   Smack Down against Fly and Bounce (the queued move is cancelled)
//   ohko        Fissure, Guillotine and Horn Drill at levels around the target's, against Sturdy, Focus Sash, Substitute and a charge move
//   minimize    Minimize (twice) against the moves that always hit it
//   glaive      Glaive Rush against the moves that hit its user afterwards
//   protect     Detect and Burning Bulwark against contact moves and Outrage
//   focus       Focus Punch and Beak Blast against a faster attacker, with Substitute and Burn
//   charge      Charge against Electric moves and other moves, and Charge twice
//   ring        Aqua Ring and Ingrain with Leftovers and Big Root, Roar and Dragon Tail, Magnet Rise and Smack Down
//   curl        Defense Curl used twice, Disable against a last move, a Struggle and nothing
//   furycutter  Fury Cutter in a chain, with a miss and a switch
//   echoed      Echoed Voice by both sides
//   allyswitch  Ally Switch used back to back, and Follow Me
//   struggle    Taunt on a Pokemon with only status moves, so that it uses Struggle, and Disable after it
//
// Usage: node gen-slice10f.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10f-<seed>.json and slice10f-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is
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

// the moves of this slice, for the tally and the coverage line
const NEW_MOVES = ['allyswitch', 'aquaring', 'beakblast', 'bounce', 'burningbulwark', 'charge', 'defensecurl', 'detect', 'dig', 'disable', 'dive', 'echoedvoice', 'electroshot',
	'fissure', 'fly', 'focuspunch', 'followme', 'freezeshock', 'furycutter', 'glaiverush', 'gravapple', 'gravity', 'guillotine', 'horndrill', 'iceburn', 'ingrain', 'lockon', 'minimize', 'sheercold'];
const CHARGERS = ['fly', 'bounce', 'dig', 'dive', 'freezeshock', 'iceburn', 'electroshot'];
const OHKOS = ['fissure', 'guillotine', 'horndrill', 'sheercold'];

let lastKind = 'random';
const teamMoves = new Set();
const teamAbilities = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100061);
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
	scenario.teraChance = Math.round((0.05 + 0.1 * int(4)) * 10) / 10;
	const mv = (id) => dex.moves.get(id);
	const speciesName = (id) => dex.species.get(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const only = (ids) => ids.filter(has);
	const itemsOnly = (ids) => ids.filter(hasIt);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'trick' && id !== 'switcheroo' && id !== 'healingwish' && id !== 'lunardance' && !NEW_MOVES.includes(id) && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !m.ohko && !NEW_MOVES.includes(m.id) && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const inertPool = pool.moves.filter(id => inert(id) && mv(id).category === 'Status' ? quiet.includes(id) : inert(id));
	const contact = attacks.filter(id => mv(id).flags.contact);
	const lowAcc = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && typeof m.accuracy === 'number' && m.accuracy <= 80 && !m.ohko && !m.multihit && !m.flags.charge && !m.selfdestruct && !m.self && !m.callsMove && !NEW_MOVES.includes(id) && inert(id); });
	const minimizers = pool.moves.filter(id => mv(id).flags.minimize && mv(id).category !== 'Status' && !mv(id).flags.charge && !NEW_MOVES.includes(id));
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

	// the new moves are on a good share of random sets; a pass also puts each of them on the first set of a side now and then, so that every one is on some team
	const KIT = only(NEW_MOVES);
	const SPRINKLE = itemsOnly(['powerherb', 'leftovers', 'focussash', 'airballoon', 'bigroot', 'lumberry', 'sitrusberry', 'lightclay', 'widelens', 'zoomlens']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 40) item(s, pick(SPRINKLE));
		if (int(100) < 55) put(s, pick(KIT));
		if (int(100) < 30) put(s, pick(KIT));
		if (int(100) < 10) ab(s, 'noguard');
	}
	const kinds = [
		['random', 12], ['twoturn', 9], ['rain', 3], ['lockon', 6], ['noguard', 5], ['gravity', 9], ['smackdown', 3], ['ohko', 12], ['struggle', 2], ['minimize', 4], ['glaive', 4], ['protect', 5],
		['focus', 7], ['charge', 4], ['ring', 6], ['curl', 6], ['furycutter', 3], ['echoed', 3], ['allyswitch', 4],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const noteTeams = () => { for (const side of [0, 1]) for (const s of scenario.teams[side]) { for (const m of s.moves) teamMoves.add(m); teamAbilities.add(s.ability); } };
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
		species(A, pick(real)); species(B, pick(real)); // no pair with that speed order at these levels: any two
	};
	// H is faster when hFast; both are bulky
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 100;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		for (const s of [A, B]) { s.evs.def = 128; s.evs.spd = 128; s.evs.hp = 252; }
		speciesPair(aFaster, A.level, B.level);
	};
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild.length ? mild : attacks);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	// (no scripted Terastallization: Showdown accepts `move 1 terastallize` for a locked Pokemon, which its legal list does not offer; the random policy that takes over after the script can)
	const teraMaybe = (m) => m;
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const charger = () => pick(only(CHARGERS));
	// the moves that reach a Pokemon in each semi-invulnerable turn (data/moves.ts condition.onInvulnerability), and some that do not
	const reachers = only(['gust', 'twister', 'skyuppercut', 'thunder', 'hurricane', 'smackdown', 'thousandarrows', 'earthquake', 'magnitude', 'surf', 'whirlpool']);
	const nonReachers = () => pick(attacks);
	const coarse = (n, hMoves, oMoves) => cycle(n, hMoves, oMoves);

	if (kind === 'twoturn') {
		const v = int(7);
		duel(int(2) === 0);
		const ch = only(CHARGERS)[v % only(CHARGERS).length] || charger();
		item(H, pick(itemsOnly(['', '', 'powerherb', 'leftovers', 'airballoon'])));
		set(H, ch, strike(), charger(), idle());
		set(O, pick(reachers.length ? reachers : attacks), strikeAt(H), nonReachers(), pick(reachers.length ? reachers : attacks));
		scenario.choices = [full(), ...coarse(10, [1, 1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'rain') {
		duel(int(2) === 0);
		item(H, pick(itemsOnly(['', 'powerherb', 'powerherb'])));
		set(H, 'electroshot', strike(), idle(), strike());
		set(O, has('raindance') ? 'raindance' : idle(), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), ...coarse(9, [1, 1, 2], [2, 3, 4])];
	} else if (kind === 'lockon') {
		const v = int(4);
		duel(int(2) === 0);
		const ch = charger();
		set(H, ch, strike(), idle(), strike());
		set(O, 'lockon', pick(lowAcc.length ? lowAcc : attacks), pick(lowAcc.length ? lowAcc : attacks), v === 3 ? pick(only(OHKOS)) : strikeAt(H));
		if (v === 2) set(H, pick(only(['minimize', 'defensecurl'])) , ch, strike(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), ...coarse(9, [1, 1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'noguard') {
		const v = int(4);
		duel(int(2) === 0, 100, v === 3 ? 60 + int(40) : 100);
		if (v < 2) ab(H, 'noguard'); else ab(O, 'noguard');
		set(H, pick(only(CHARGERS.concat(OHKOS))), pick(lowAcc.length ? lowAcc : attacks), charger(), strike());
		set(O, pick(only(CHARGERS)), pick(lowAcc.length ? lowAcc : attacks), pick(only(OHKOS)), pick(reachers.length ? reachers : attacks));
		scenario.choices = [full(), ...coarse(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'gravity') {
		const v = int(6);
		duel(int(2) === 0);
		const gh = pick(only(['fly', 'bounce', 'magnetrise', 'smackdown', 'highjumpkick', 'gravapple', 'jumpkick', 'splash']));
		if (v === 3) item(H, 'airballoon');
		set(H, gh, v < 3 ? pick(only(['fly', 'bounce'])) : strike(), has('magnetrise') ? 'magnetrise' : idle(), pick(only(['gravapple', 'earthquake', 'thunder', 'focusblast'])));
		set(O, 'gravity', pick(lowAcc.length ? lowAcc : attacks), strikeAt(H), pick(only(['earthquake', 'smackdown', 'highjumpkick'])));
		item(O, v === 4 ? 'airballoon' : pick(itemsOnly(['', 'leftovers'])));
		scenario.choices = [full(), hc(`move ${1 + (v % 2)}`, 'move 1'), ...coarse(10, [1, 2, 3, 4], [1, 1, 2, 3, 4])];
	} else if (kind === 'smackdown') {
		duel(int(2) === 0);
		set(H, pick(only(['fly', 'bounce'])), strike(), idle(), strike());
		set(O, has('smackdown') ? 'smackdown' : strike(), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...coarse(9, [1, 1, 2], [1, 1, 2])];
	} else if (kind === 'ohko') {
		const v = pick([0, 0, 1, 1, 1, 2, 2, 2, 3, 4, 5, 6]);
		const lvH = pick([100, 100, 50, 30]), lvO = v === 6 ? 100 : pick([100, 100, 50, 30, 60]);
		duel(int(2) === 0, lvH, lvO);
		const ok = only(OHKOS);
		const rot = int(ok.length), o = (i) => ok[(i + rot) % ok.length];
		set(H, o(0), o(1), o(2), v === 5 ? charger() : 'lockon');
		if (v === 0) ab(O, 'sturdy');
		if (v === 1) item(O, 'focussash');
		if (v === 2 && has('substitute')) set(O, 'substitute', strikeAt(H), idle(), strikeAt(H));
		else if (v === 5) set(O, charger(), charger(), strikeAt(H), idle());
		else set(O, strikeAt(H), strikeAt(H), idle(), idle());
		if (v === 3) species(O, 'shedinja');
		scenario.choices = [full(), ...(v === 2 ? [hc('move 4', 'move 1')] : []), ...coarse(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'minimize') {
		duel(int(2) === 0);
		set(H, 'minimize', 'minimize', strike(), idle());
		set(O, pick(minimizers.length ? minimizers : attacks), pick(minimizers.length ? minimizers : attacks), pick(lowAcc.length ? lowAcc : attacks), strikeAt(H));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), ...coarse(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'glaive') {
		duel(int(2) === 0);
		set(H, 'glaiverush', strike(), pick(lowAcc.length ? lowAcc : attacks), idle());
		set(O, pick(lowAcc.length ? lowAcc : attacks), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), ...coarse(9, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'protect') {
		const v = int(3);
		duel(int(2) === 0);
		set(H, v === 1 ? 'burningbulwark' : 'detect', v === 1 ? 'burningbulwark' : 'detect', strike(), idle());
		if (v === 2) set(H, 'burningbulwark', 'detect', strike(), idle());
		set(O, pick(contact.length ? contact : attacks), pick(contact.length ? contact : attacks), pick(only(['outrage', 'thrash', 'petaldance'])), strikeAt(H));
		scenario.choices = [full(), ...coarse(10, [1, 1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'focus') {
		const v = int(4);
		duel(v < 2);
		const mine = v === 3 ? 'beakblast' : v === 2 ? pick(only(['focuspunch', 'beakblast'])) : 'focuspunch';
		set(H, mine, 'focuspunch', has('substitute') ? 'substitute' : strike(), strike());
		if (v === 3) set(H, 'beakblast', 'beakblast', strike(), idle());
		set(O, pick(contact.length ? contact : attacks), has('willowisp') ? 'willowisp' : strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), ...coarse(10, [1, 1, 3, 2], [1, 2, 3, 4])];
	} else if (kind === 'charge') {
		duel(int(2) === 0);
		const electric = pool.moves.filter(id => mv(id).type === 'Electric' && mv(id).category !== 'Status' && mv(id).priority === 0 && !mv(id).flags.charge && !NEW_MOVES.includes(id));
		set(H, 'charge', pick(electric.length ? electric : attacks), strike(), pick(electric.length ? electric : attacks));
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 1'), ...coarse(7, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'ring') {
		const v = int(4);
		duel(int(2) === 0);
		item(H, pick(itemsOnly(['leftovers', 'bigroot', ''])));
		set(H, v < 2 ? 'ingrain' : 'aquaring', v < 2 ? 'aquaring' : 'ingrain', strike(), pick(only(['magnetrise', 'leechseed', 'drainpunch'])));
		set(O, pick(only(['roar', 'dragontail', 'whirlwind', 'circlethrow'])), pick(only(['smackdown', 'earthquake'])), strikeAt(H), pick(only(['magnetrise', 'leechseed'])));
		if (v === 3) set(O, 'smackdown', has('magnetrise') ? 'magnetrise' : idle(), pick(only(['roar', 'dragontail'])), strikeAt(H));
		if (v === 2) set(H, 'ingrain', 'aquaring', strike(), has('magnetrise') ? 'magnetrise' : idle());
		scenario.choices = [full(), hc('move 1', 'move 2'), ...(v === 2 ? [hc('move 4', 'move 3'), hc('move 4', 'move 3')] : []), ...coarse(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'curl') {
		const v = int(3);
		duel(int(2) === 0);
		set(H, 'defensecurl', 'defensecurl', strike(), 'disable');
		if (v === 1) set(H, 'disable', strike(), idle(), 'defensecurl');
		set(O, 'disable', strikeAt(H), strikeAt(H), idle());
		item(O, v === 2 ? 'lumberry' : '');
		scenario.choices = [full(), hc('move 4', 'move 1'), hc('move 1', 'move 2'), ...coarse(9, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'furycutter') {
		duel(int(2) === 0);
		set(H, 'furycutter', 'furycutter', strike(), idle());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(k === 6 ? 'move 3' : 'move 1', `move ${1 + (k % 4)}`))];
	} else if (kind === 'echoed') {
		duel(int(2) === 0);
		set(H, 'echoedvoice', 'echoedvoice', strike(), idle());
		set(O, 'echoedvoice', strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(k % 5 === 4 ? 'move 3' : 'move 1', k % 4 === 3 ? 'move 2' : 'move 1'))];
	} else if (kind === 'struggle') {
		// O is faster and has only status moves; H slower: Taunt on turn 1 (after O moved), then O must use Struggle and Disable follows it
		duel(false);
		set(H, 'taunt', 'disable', strike(), idle());
		set(O, idle(), idle(), idle(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 2', 'move 1'), ...coarse(7, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'allyswitch') {
		duel(int(2) === 0);
		set(H, pick(['allyswitch', 'followme']), 'allyswitch', 'followme', strike());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(k % 4 === 3 ? 'move 4' : `move ${1 + (k % 3 === 2 ? 2 : 0)}`, `move ${1 + (k % 3)}`))];
	}
	noteTeams();
	return scenario;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	const used = {};
	for (const m of NEW_MOVES) used[m] = 0;
	return {
		used,
		semi: { flyBlocked: 0, bounceBlocked: 0, digBlocked: 0, diveBlocked: 0, reached: 0, doubledGust: 0, lockOnBypass: 0, noGuardBypass: 0, secondTurnHit: 0, gravityCancelled: 0, smackDownCancelled: 0 },
		charge: { powerHerb: 0, electroShotRain: 0, electroShotBoost: 0, chargedElectric: 0, chargeKept: 0 },
		gravity: { started: 0, blockedMove: 0, grounded: 0, magnetRiseEnded: 0, gravAppleBoost: 0, accuracyLowered: 0, airBalloonUnder: 0 },
		ohko: { hit: 0, immuneLevel: 0, missed: 0, sturdy: 0, sashSurvives: 0, vsSemi: 0, withLockOn: 0, withNoGuard: 0, vsSubstitute: 0 },
		accuracy: { lockOnLowAcc: 0, noGuardLowAcc: 0, minimizeAlwaysHit: 0, glaiveAlwaysHit: 0 },
		glaive: { setUp: 0, removedByMove: 0 },
		protect: { detectBlock: 0, bulwarkBlock: 0, bulwarkBurn: 0, bulwarkOutrage: 0 },
		focus: { executed: 0, lostFocus: 0, beakBurn: 0, beakNoBurn: 0 },
		ring: { aquaHeal: 0, ingrainHeal: 0, ingrainDrag: 0, ingrainTrap: 0, magnetRiseFailed: 0 },
		curl: { second: 0, minimizeSecond: 0 },
		disable: { started: 0, blocked: 0, failedNoMove: 0, onStruggle: 0 },
		furycutter: { x2: 0, x4: 0, reset: 0 },
		echoed: { x2: 0, x3: 0, bothSides: 0 },
		ally: { failed: 0, second: 0, followMe: 0 },
		noguard: { holder: 0 },
	};
}

function install() {
	const c = () => tally;
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t) {
			const [kind, a1, a2, a3] = args;
			const am = this.activeMove;
			if (kind === '-fieldstart' && a1 === 'move: Gravity') {
				t.gravity.started++;
				for (const p of this.getAllActive()) {
					if (p.volatiles.magnetrise) t.gravity.magnetRiseEnded++;
					if (p.item === 'airballoon') t.gravity.airBalloonUnder++;
				}
			}
			if (kind === 'cant' && a2 === 'move: Gravity') t.gravity.blockedMove++;
			if (kind === '-activate' && a2 === 'move: Gravity') t.gravity.grounded++;
			if (kind === '-ohko') t.ohko.hit++;
			if (kind === '-immune' && args.includes('[ohko]')) t.ohko.immuneLevel++;
			if (kind === '-immune' && args.includes('[from] ability: Sturdy')) t.ohko.sturdy++;
			if (kind === '-enditem' && a2 && (a2 === 'Focus Sash' || a2.name === 'Focus Sash') && am && am.ohko) t.ohko.sashSurvives++; // (the log argument is the Item object)
			if (kind === '-miss' && am && am.ohko) t.ohko.missed++;
			if (kind === '-start' && a2 === 'Disable') t.disable.started++;
			if (kind === 'cant' && a2 === 'Disable') t.disable.blocked++;
			if (kind === 'cant' && a2 === 'Focus Punch') t.focus.lostFocus++;
			if (kind === '-activate' && a2 === 'move: Ingrain') t.ring.ingrainDrag++;
			if (kind === '-activate' && a2 === 'move: Protect' && a1 && a1.volatiles) {
				if (a1.volatiles.burningbulwark) t.protect.bulwarkBlock++;
				else if (a1.volatiles.protect && a1.detectTurn === this.turn) t.protect.detectBlock++;
			}
		}
		return add.apply(this, args);
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id, t = c();
		const had = !!this.volatiles[id];
		const mult = id === 'furycutter' && this.volatiles.furycutter ? this.volatiles.furycutter.multiplier : 0;
		const r = addVolatile.call(this, status, source, sourceEffect, ...rest);
		if (t) {
			if (id === 'furycutter' && had) { if (this.volatiles.furycutter && this.volatiles.furycutter.multiplier === 2 && mult === 1) t.furycutter.x2++; if (this.volatiles.furycutter && this.volatiles.furycutter.multiplier === 4 && mult === 2) t.furycutter.x4++; }
			if (id === 'defensecurl' && had) t.curl.second++;
			if (id === 'minimize' && had) t.curl.minimizeSecond++;
			if (id === 'allyswitch' && had) t.ally.second++;
		}
		return r;
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const id = typeof status === 'string' ? status : status.id, t = c();
		const had = !!this.volatiles[id];
		const r = removeVolatile.call(this, status);
		if (t && had) {
			const fx = this.battle.effect;
			if ((id === 'fly' || id === 'bounce') && fx && fx.id === 'gravity') t.semi.gravityCancelled++;
			if ((id === 'fly' || id === 'bounce') && fx && fx.id === 'smackdown') t.semi.smackDownCancelled++;
			if (id === 'glaiverush' && fx && fx.id === 'glaiverush') t.glaive.removedByMove++;
		}
		return r;
	};
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const t = c();
		const fx = sourceEffect || this.battle.effect;
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		if (t && r && fx) {
			if (fx.id === 'burningbulwark') t.protect.bulwarkBurn++;
			if (fx.id === 'beakblast') t.focus.beakBurn++;
		}
		return r;
	};
	const heal = Battle.prototype.heal;
	Battle.prototype.heal = function (damage, target, source, effect) {
		const t = c();
		const fx = effect || this.effect;
		const r = heal.call(this, damage, target, source, effect);
		if (t && r && fx) {
			if (fx.id === 'aquaring') t.ring.aquaHeal++;
			if (fx.id === 'ingrain') t.ring.ingrainHeal++;
		}
		return r;
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const m = dex.moves.get(id);
		if (t) {
			if (id in t.used) t.used[id]++;
			const foe = pokemon.side && pokemon.side.foe && pokemon.side.foe.active[0];
			if (id === 'detect') pokemon.detectTurn = this.battle.turn;
			if (m.type === 'Electric' && id !== 'charge' && m.category !== 'Status' && pokemon.volatiles.charge) t.charge.chargedElectric++;
			if (m.type !== 'Electric' && m.category !== 'Status' && pokemon.volatiles.charge) t.charge.chargeKept++;
			if (id === 'electroshot' && !pokemon.volatiles.electroshot) {
				t.charge.electroShotBoost++;
				if (['raindance', 'primordialsea'].includes(pokemon.effectiveWeather())) t.charge.electroShotRain++;
			}
			if (id === 'disable' && foe) { if (!foe.lastMove) t.disable.failedNoMove++; else if (foe.lastMove.id === 'struggle') t.disable.onStruggle++; }
			if (id === 'magnetrise' && (pokemon.volatiles.ingrain || pokemon.volatiles.smackdown)) t.ring.magnetRiseFailed++;
			if (id === 'allyswitch') t.ally.failed++;
			if (id === 'followme') t.ally.followMe++;
			if (id === 'glaiverush') t.glaive.setUp++;
			if (id === 'furycutter' && !pokemon.volatiles.furycutter) t.furycutter.reset++;
			if (id === 'echoedvoice') {
				const ev = this.battle.field.pseudoWeather.echoedvoice;
				if (ev && ev.multiplier === 2) t.echoed.x2++;
				if (ev && ev.multiplier >= 3) t.echoed.x3++;
				if (ev && ev.source && ev.source !== pokemon) t.echoed.bothSides++;
			}
			if (pokemon.ability === 'noguard') t.noguard.holder++;
			if (foe && foe.volatiles.burningbulwark && m.flags.contact && ['outrage', 'thrash', 'petaldance'].includes(id)) t.protect.bulwarkOutrage++;
		}
		return useMove.call(this, move, pokemon, options);
	};
	const inv = BattleActions.prototype.hitStepInvulnerabilityEvent;
	BattleActions.prototype.hitStepInvulnerabilityEvent = function (targets, pokemon, move) {
		const t = c();
		const r = inv.call(this, targets, pokemon, move);
		if (t) {
			targets.forEach((tg, i) => {
				if (!tg) return;
				for (const v of ['fly', 'bounce', 'dig', 'dive']) {
					if (!tg.volatiles[v]) continue;
					if (r[i] === false) t.semi[`${v}Blocked`]++;
					else {
						t.semi.reached++;
						if (pokemon.volatiles.lockon) t.semi.lockOnBypass++;
						if (pokemon.ability === 'noguard' || tg.ability === 'noguard') t.semi.noGuardBypass++;
						if (['gust', 'twister'].includes(move.id) && ['fly', 'bounce'].includes(v)) t.semi.doubledGust++;
					}
				}
				if (move.ohko && (tg.volatiles.fly || tg.volatiles.bounce || tg.volatiles.dig || tg.volatiles.dive) && r[i] !== false) t.ohko.vsSemi++;
			});
		}
		return r;
	};
	const acc = BattleActions.prototype.hitStepAccuracy;
	BattleActions.prototype.hitStepAccuracy = function (targets, pokemon, move) {
		const t = c();
		if (t) {
			const tg = targets[0];
			if (tg) {
				if (move.ohko) {
					if (pokemon.volatiles.lockon) t.ohko.withLockOn++;
					if (pokemon.ability === 'noguard' || tg.ability === 'noguard') t.ohko.withNoGuard++;
					if (tg.volatiles.substitute) t.ohko.vsSubstitute++;
				}
				if (typeof move.accuracy === 'number' && move.target !== 'self') {
					if (pokemon.volatiles.lockon) t.accuracy.lockOnLowAcc++;
					if (pokemon.ability === 'noguard' || tg.ability === 'noguard') t.accuracy.noGuardLowAcc++;
					if (tg.volatiles.minimize && move.flags.minimize) t.accuracy.minimizeAlwaysHit++;
					if (tg.volatiles.glaiverush) t.accuracy.glaiveAlwaysHit++;
					if (this.battle.field.pseudoWeather.gravity) t.gravity.accuracyLowered++;
				}
				if (move.id === 'gravapple' && this.battle.field.pseudoWeather.gravity) t.gravity.gravAppleBoost++;
				if (tg.volatiles.glaiverush && pokemon.volatiles.glaiverush === undefined && move.id) { /* counted above */ }
			}
		}
		return acc.call(this, targets, pokemon, move);
	};
	const hitLoop = BattleActions.prototype.hitStepMoveHitLoop;
	BattleActions.prototype.hitStepMoveHitLoop = function (targets, pokemon, move) {
		const t = c();
		if (t) {
			if (move.id === 'focuspunch') t.focus.executed++;
			if (move.id === 'beakblast' && targets[0] && !targets[0].status) t.focus.beakNoBurn++;
			if (['fly', 'bounce', 'dig', 'dive', 'freezeshock', 'iceburn', 'electroshot'].includes(move.id) && !pokemon.volatiles.twoturnmove) t.semi.secondTurnHit++;
		}
		return hitLoop.call(this, targets, pokemon, move);
	};
	const tryTrap = Pokemon.prototype.tryTrap;
	Pokemon.prototype.tryTrap = function (...args) {
		const t = c();
		if (t && this.volatiles.ingrain) t.ring.ingrainTrap++;
		return tryTrap.apply(this, args);
	};
	const useItem = Pokemon.prototype.useItem;
	Pokemon.prototype.useItem = function (...args) {
		const t = c();
		const id = this.item;
		const am = this.battle.activeMove;
		const r = useItem.apply(this, args);
		if (t && r && id === 'powerherb' && am && am.flags.charge) t.charge.powerHerb++;
		return r;
	};
}

// A scripted choice that Showdown rejects (a disabled move, a locked move that only accepts move 1, a request for a switch after a faint) is repaired rather than the
// script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no candidate left ends the script (the random
// policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step that is being rejected.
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
			if (process.env.SLICE10F_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10f.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10f-${k}.json`), JSON.stringify(pool[k]));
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
		// the random policy can pick a switch that record.js's legal list offers and Showdown then refuses (a script's own rejection is repaired inside):
		// the battle is recorded again with another policy seed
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
		fs.writeFileSync(path.join(outDir, `slice10f-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10f seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const missing = NEW_MOVES.filter(m => !teamMoves.has(m));
	console.error(missing.length ? `ON NO TEAM: ${missing.join(', ')}` : 'every move of the slice is on some team');
	console.error(teamAbilities.has('No Guard') ? 'No Guard is on some team' : 'NO GUARD ON NO TEAM');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
