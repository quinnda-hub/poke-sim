#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10c" (berries and eating) and records each on Showdown.
//
// Slice 10c lets in 56 entries:
//   items      the 12 other resist berries (Babiri, Charti, Coba, Haban, Kasib, Kebia, Occa, Passho, Payapa, Rindo, Wacan, Yache), Chilan (any Normal move),
//              Cheri, Aspear, Rawst, Pecha, Persim (a status or confusion), Ganlon, Liechi, Petaya, Apicot (a pinch, +1 Def, Atk, SpA, SpD), Starf (a pinch,
//              a sampled stat +2), Micle (Residual, then a volatile for the next move's accuracy), Oran (heals 10), Aguav, Figy, Iapapa, Mago, Wiki (heal a
//              third and confuse the nature that dislikes them), Leppa (PP), Enigma (a super effective hit), Jaboca and Rowap (the attacker is hurt, at 0 HP
//              too), Maranga (a Special move), and the six Eat-less berries Grepa, Hondew, Kelpsy, Pomeg, Qualot, Tamato (Bug Bite, Pluck and Fling only)
//   abilities  Gluttony (the pinch at half HP), Ripen, Cheek Pouch, Cud Chew, Harvest, Unnerve, Anger Shell, and the doubles-only Battery, Friend Guard, Healer
//   moves      Pluck, Incinerate, Belch, Stuff Cheeks, Teatime
//
// The teams are slice 6's (gen-slice6.js `assign`) with the slice's entries on about a third of the sets. About a fifth of the battles are plain random
// play over those teams; the rest are scripted openings. A script is a program, not a list: at every decision point it reads the battle (through
// the Showdown Battle that `record` plays) and gives each side's choice from the state, then the random policy takes over. The kinds:
//   pinch      Ganlon, Liechi, Petaya, Apicot, Starf, Micle, Aguav, Figy, Iapapa, Mago, Wiki, Lansat, Salac and Custap at a quarter of the HP (with a
//              Gluttony holder: at half), the confusion berries with their nature and a neutral one, Micle with a move that can miss
//   status     Cheri, Aspear, Rawst, Pecha and Persim against the status or confusion that they cure
//   oran       Oran Berry at half HP (a Ripen holder: 20), with Heal Block-free hits
//   leppa      Leppa Berry with a 5 PP move used up (and Pressure), and fed by Bug Bite, Pluck and Fling to a Pokemon with a spent move
//   resist     the twelve resist berries (and the five of 9h) against a super effective hit, Chilan against a Normal one, behind a Substitute, a multi-hit
//   enigma     Enigma Berry against a super effective hit
//   recoil     Jaboca and Rowap Berry against a Physical and a Special hit, with the holder knocked out, a Ripen holder, a Magic Guard attacker
//   maranga    Maranga and Kee Berry against Special and Physical hits
//   evberry    Bug Bite, Pluck and Fling with the six Eat-less berries, and Pluck and Bug Bite against the other berries
//   unnerve    an Unnerve holder facing a berry holder (it never eats until the Unnerve holder leaves), and Stuff Cheeks and Teatime against it
//   cudchew    a Cud Chew holder whose berry comes back, whose Fling and Stuff Cheeks and Teatime count, and whose Bug Bite does not
//   cheekpouch a Cheek Pouch holder that eats (Update, Stuff Cheeks, Teatime, Bug Bite)
//   harvest    a Harvest holder (with and without sun) after its berry is eaten
//   ripen      a Ripen holder with each kind of berry (heal, boost, Leppa, resist, Jaboca, Starf)
//   gluttony   a Gluttony holder with every pinch berry, and with a Neutralizing Gas foe that leaves
//   angershell an Anger Shell holder across half HP by single hits and multi-hit moves, with a healing berry
//   belch      Belch before and after a berry was eaten, and with Stuff Cheeks, Fling and Teatime
//   stuff      Stuff Cheeks with and without a berry, at +6 Defense
//   teatime    Teatime with one, two and no berry holders, with Unnerve, Ripen and Cud Chew
//   incinerate Incinerate against berry and other items, and Pluck against berry holders
//
// Usage:
//   node gen-slice10c.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice10c-<seed>.json, plus slice10c-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches is printed to
// stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result through).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { record } = require('./record.js');
const { makeScenario } = require('./gen-slice1.js');
const { assign: assign6 } = require('./gen-slice6.js');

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

// the resist berries: the five of 9h and the twelve of 10c
const RESIST_OLD = { shucaberry: 'Ground', colburberry: 'Dark', tangaberry: 'Bug', chopleberry: 'Fighting', roseliberry: 'Fairy' };
const RESIST_NEW = {
	babiriberry: 'Steel', chartiberry: 'Rock', cobaberry: 'Flying', habanberry: 'Dragon', kasibberry: 'Ghost', kebiaberry: 'Poison',
	occaberry: 'Fire', passhoberry: 'Water', payapaberry: 'Psychic', rindoberry: 'Grass', wacanberry: 'Electric', yacheberry: 'Ice',
};
const RESIST = Object.assign({}, RESIST_OLD, RESIST_NEW);
const PINCH_BOOST = ['ganlonberry', 'liechiberry', 'petayaberry', 'apicotberry'];
const HEALERS = { aguavberry: 'Naughty', figyberry: 'Bold', iapapaberry: 'Lonely', magoberry: 'Brave', wikiberry: 'Adamant' }; // the nature that lowers spd, atk, def, spe, spa
const EV_BERRIES = ['grepaberry', 'hondewberry', 'kelpsyberry', 'pomegberry', 'qualotberry', 'tamatoberry'];
const STATUS_BERRIES = ['cheriberry', 'aspearberry', 'rawstberry', 'pechaberry'];
const NEW_ITEMS = [
	...Object.keys(RESIST_NEW), 'chilanberry', ...STATUS_BERRIES, 'persimberry', ...PINCH_BOOST, 'starfberry', 'micleberry', 'oranberry', ...Object.keys(HEALERS),
	'leppaberry', 'enigmaberry', 'jabocaberry', 'rowapberry', 'marangaberry', ...EV_BERRIES,
];
const OLD_BERRIES = ['sitrusberry', 'lumberry', 'chestoberry', 'custapberry', 'keeberry', 'lansatberry', 'salacberry', ...Object.keys(RESIST_OLD)];
const NEW_ABILITIES = ['gluttony', 'ripen', 'cheekpouch', 'cudchew', 'harvest', 'unnerve', 'angershell', 'battery', 'friendguard', 'healer'];
const NEW_MOVES = ['pluck', 'incinerate', 'belch', 'stuffcheeks', 'teatime'];
const CHOICE = ['choiceband', 'choicespecs', 'choicescarf'];
const RECOVERY = ['recover', 'roost', 'slackoff', 'softboiled', 'milkdrink', 'moonlight', 'synthesis', 'shoreup'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

// the Battle that `record` is playing (record builds its own; the scripts read it)
let currentBattle = null;

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 2654435761);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasItem = (id) => pool.items.includes(id);
	for (const id of [...NEW_ITEMS, 'sitrusberry', 'lumberry']) if (!hasItem(id)) throw new Error(`the pool has no item ${id}`);
	for (const id of NEW_MOVES) if (!has(id)) throw new Error(`the pool has no move ${id}`);
	for (const id of NEW_ABILITIES) if (!pool.abilities.includes(id)) throw new Error(`the pool has no ability ${id}`);
	for (const id of ['toxic', 'willowisp', 'thunderwave', 'bugbite', 'fling', 'recycle', 'knockoff', 'thief', 'trick', 'substitute', 'recover', 'uturn', 'sunnyday',
		'irondefense', 'icebeam', 'protect']) {
		if (!has(id)) throw new Error(`the pool has no ${id}`);
	}
	let scenario = assign6(scenario0, pool, seed);
	const short = (sc) => sc.teams[0].length !== 6 || sc.teams[1].length !== 6;
	for (let k = 1; short(scenario) && k < 30; k++) {
		const s2 = seed + 1000003 * k;
		scenario = assign6(makeScenario(s2, 'gen9ou', pool), pool, s2);
	}
	delete scenario.choices;
	scenario.tera = true;
	scenario.teraChance = Math.round((0.1 + 0.1 * int(5)) * 10) / 10;
	const mv = (id) => dex.moves.get(id);
	const sp = (id) => dex.species.get(id);
	const speciesName = (id) => sp(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAbility = (s, id) => { s.ability = abilityName(id); };

	// the sprinkle: this slice's items and abilities on about a third of the sets (the bench and the leads of the random battles), with the moves that meet them
	const moveKit = ['bugbite', 'fling', 'recycle', 'knockoff', 'thief', 'trick', 'toxic', 'willowisp', 'thunderwave', 'uturn', 'substitute', 'earthquake', 'closecombat',
		'darkpulse', 'bugbuzz', 'moonblast', 'doublehit', 'bulletseed', 'poltergeist', 'pluck', 'incinerate', 'belch', 'stuffcheeks', 'teatime', 'sunnyday'].filter(has);
	const abilityKit = [...NEW_ABILITIES, 'berserk', 'magicguard', 'unburden', 'sturdy', 'pressure', 'neutralizinggas', 'drought'].filter(a => pool.abilities.includes(a));
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 36) setItem(s, int(4) === 0 ? pick(OLD_BERRIES) : pick(NEW_ITEMS));
		if (int(100) < 36) put(s, pick(moveKit));
		if (int(100) < 22) setAbility(s, pick(abilityKit));
	}
	const kinds = [
		['random', 16], ['pinch', 9], ['status', 5], ['oran', 3], ['leppa', 4], ['resist', 8], ['enigma', 3], ['recoil', 5], ['maranga', 3], ['evberry', 5],
		['unnerve', 5], ['cudchew', 5], ['cheekpouch', 3], ['harvest', 4], ['ripen', 5], ['gluttony', 4], ['angershell', 3], ['belch', 3], ['stuff', 3],
		['teatime', 4], ['incinerate', 3],
	];
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	const roll = int(total);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const ctrl = { A: aIdx, B: bIdx, program: [[], []], turns: 0 };

	// ---- move catalogues (every move is in the pool)
	const plain = (id) => { const m = mv(id); return m.category !== 'Status' && m.priority === 0 && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain && !m.ohko && m.flags.protect && (m.accuracy === true || m.accuracy === 100); };
	const attacks = pool.moves.filter(id => plain(id) && mv(id).basePower >= 35 && mv(id).basePower <= 80 && !mv(id).multihit && !(mv(id).secondaries || []).length);
	const strong = pool.moves.filter(id => plain(id) && mv(id).basePower >= 85 && !mv(id).multihit);
	const multiAll = pool.moves.filter(id => plain(id) && mv(id).multihit);
	const loose = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.priority === 0 && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.flags.charge && !m.flags.recharge && !m.ohko && typeof m.accuracy === 'number' && m.accuracy >= 50 && m.accuracy <= 90 && m.basePower >= 40; });
	const lowpp = pool.moves.filter(id => plain(id) && mv(id).pp <= 5 && mv(id).basePower >= 35);
	const phys = (xs) => xs.filter(id => mv(id).category === 'Physical');
	const spec = (xs) => xs.filter(id => mv(id).category === 'Special');
	const ofType = (xs, t) => xs.filter(id => mv(id).type === t);
	const types = (s) => sp(s.species.toLowerCase().replace(/[^a-z0-9]/g, '')).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const effOf = (type, id) => dex.getEffectiveness(type, sp(id).types);
	const weakTo = (type) => real.filter(id => dex.getImmunity(type, sp(id).types) && effOf(type, id) > 0);
	const resistTo = (type) => real.filter(id => dex.getImmunity(type, sp(id).types) && effOf(type, id) < 0);
	const withSecondary = (pred) => pool.moves.filter(id => plain(id) !== undefined && mv(id).category !== 'Status' && mv(id).priority === 0 && !mv(id).selfSwitch && !mv(id).flags.charge && !mv(id).flags.recharge && !mv(id).ohko && !mv(id).self && !mv(id).selfdestruct && (mv(id).secondaries || []).some(pred));
	const freezers = withSecondary(x => x.status === 'frz').filter(id => mv(id).secondaries.length === 1);
	const confusers = withSecondary(x => x.volatileStatus === 'confusion').filter(id => mv(id).secondaries.length === 1);

	const steady = (s, spe) => {
		s.level = 100; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.item === 'Assault Vest' || s.item === 'Heavy-Duty Boots') s.item = '';
	};
	const speeds = (aFaster) => {
		steady(A, aFaster ? 252 : 0); steady(B, 0);
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, 100, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, 100, 0) + 10 : speStat(b, 100, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const bulky = (s) => { s.nature = 'Bold'; s.evs = Object.assign({}, s.evs, { hp: 252, def: 252, spd: 4 }); };
	// a holder that a few strong hits take through half and a quarter of its HP
	const frail = (s) => { s.level = 40 + int(35); s.nature = 'Hardy'; s.evs = Object.assign({}, s.evs, { hp: 4 * int(40), def: 0, spd: 0 }); };
	const setSpecies = (s, id) => { s.species = speciesName(id); };
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const clean = (s) => { s.item = ''; s.ability = 'No Ability'; };
	clean(A); clean(B);
	const aFaster = int(2) === 0;
	const turns = (n) => { ctrl.turns = n; };
	const prog = (who, f) => { ctrl.program[who === 'A' ? aIdx : bIdx] = f; };
	const always = (...ids) => () => ids;
	const hpFrac = (p) => p.hp / p.maxhp;
	const mine = (b, sideIdx) => b.sides[sideIdx].active[0];
	const rec = () => pick(RECOVERY.filter(has)) || 'recover';
	const needB = () => { if (!ctrl.program[bIdx].length && typeof ctrl.program[bIdx] !== 'function') { moves(B, 'recover'); prog('B', always('recover')); } };
	const hit = () => pickFor(int(3) === 0 ? attacks : strong, B);
	const anyBerry = () => pick([...NEW_ITEMS, ...OLD_BERRIES]);
	// a foe that the holder's Defence and HP let survive: a bulky foe idles, the holder is frail, the hit strong
	const duel = (berry, ability) => {
		speeds(aFaster); bulky(B); frail(B); setItem(B, berry); if (ability) setAbility(B, ability);
		const m = hit();
		moves(A, m); moves(B, rec());
		prog('A', always(m)); prog('B', always(B.moves[0]));
		return m;
	};

	if (kind === 'pinch') {
		const v = int(10);
		const berry = pick([...PINCH_BOOST, 'starfberry', 'micleberry', ...Object.keys(HEALERS), ...Object.keys(HEALERS), 'lansatberry', 'salacberry', 'custapberry']);
		if (berry === 'micleberry') {
			// Micle Berry: eaten at the Residual when the holder is at a quarter, then its next move's accuracy rises
			speeds(aFaster); bulky(B); frail(B); setItem(B, berry);
			const m = pickFor(strong, B), lo = loose.length ? pickFor(loose, A) : m;
			moves(A, m); moves(B, lo);
			prog('A', always(m)); prog('B', always(lo));
		} else {
			duel(berry, v < 3 ? 'gluttony' : null);
			if (v >= 3 && v < 5) { setAbility(A, 'unnerve'); }
			if (HEALERS[berry]) B.nature = v % 2 ? HEALERS[berry] : 'Hardy'; // the nature that lowers its stat confuses; a neutral one does not
			if (v === 9) { setAbility(B, 'ripen'); }
			if (v === 8) { setAbility(B, 'unburden'); }
			if (v < 3) { // Gluttony: weaker hits, so the holder stays in the window between a quarter and a half
				const m = pickFor(attacks, B); moves(A, m); prog('A', always(m));
			}
		}
		if (int(4) === 0) setAbility(B, 'gluttony');
		turns(10);
	} else if (kind === 'status') {
		const v = int(8);
		const berry = pick([...STATUS_BERRIES, 'persimberry', 'persimberry']);
		speeds(aFaster); bulky(B); setItem(B, berry);
		const m = { cheriberry: pick(['thunderwave', 'glare', 'stunspore'].filter(has)), aspearberry: freezers.length ? pickFor(freezers, B) : 'icebeam',
			rawstberry: 'willowisp', pechaberry: pick(['toxic', 'poisonpowder', 'poisongas'].filter(has)),
			persimberry: confusers.length ? pickFor(confusers, B) : 'hurricane' }[berry];
		moves(A, m, pickFor(attacks, B)); moves(B, rec());
		prog('A', always(m)); prog('B', always('recover'));
		if (v === 1) setAbility(B, 'synchronize');
		if (v === 2) setAbility(B, 'unnerve'), setAbility(A, 'unnerve');
		if (v === 3) { setItem(A, pick(['flameorb', 'toxicorb'])); }
		if (v === 4) { setAbility(B, 'cheekpouch'); }
		if (v === 5) { setAbility(B, 'cudchew'); }
		if (v === 6) { setAbility(A, 'unnerve'); }
		turns(berry === 'aspearberry' || berry === 'persimberry' ? 30 : 8);
	} else if (kind === 'oran') {
		const v = int(5);
		duel('oranberry', v === 1 ? 'ripen' : v === 2 ? 'cheekpouch' : v === 3 ? 'cudchew' : null);
		if (v === 4) setAbility(B, 'harvest');
		turns(12);
	} else if (kind === 'leppa') {
		const v = int(5);
		speeds(aFaster); bulky(B); setItem(B, 'leppaberry');
		const lo = lowpp.length ? pick(lowpp) : 'tackle';
		B.level = 10 + int(10);
		moves(A, rec()); A.level = 100;
		moves(B, lo); setAbility(B, pick(['ripen', 'noability', 'noability', 'cheekpouch']));
		prog('A', always(A.moves[0])); prog('B', always(lo));
		if (v === 1) { setAbility(A, 'pressure'); }
		else if (v === 2) { setItem(B, ''); setItem(A, 'leppaberry'); moves(A, 'bugbite', rec()); prog('A', (b, s, t) => t >= 3 ? ['bugbite'] : [rec()]); setItem(B, 'leppaberry'); }
		else if (v === 3) { setItem(B, ''); setItem(A, 'leppaberry'); moves(A, 'fling', rec()); prog('A', (b, s, t) => t >= 3 ? ['fling'] : [rec()]); }
		else if (v === 4) { setItem(B, 'leppaberry'); moves(A, 'pluck', rec()); prog('A', (b, s, t) => t >= 3 ? ['pluck'] : [rec()]); }
		turns(14);
	} else if (kind === 'resist') {
		const berry = pick([...Object.keys(RESIST_NEW), ...Object.keys(RESIST_NEW), 'chilanberry', 'chilanberry', ...Object.keys(RESIST_OLD)]);
		const chilan = berry === 'chilanberry';
		const ty = chilan ? 'Normal' : RESIST[berry];
		const v = int(9);
		speeds(aFaster); setItem(B, berry);
		const cands = [...attacks, ...strong].filter(id => mv(id).type === ty);
		const atk = cands.length ? pick(cands) : pickFor(attacks, B);
		const weak = weakTo(ty);
		if (!chilan && weak.length) { setSpecies(B, pick(weak)); steady(B, 0); }
		bulky(B); B.level = 100;
		moves(A, atk); moves(B, rec());
		prog('A', always(atk)); prog('B', always(B.moves[0]));
		if (v === 0 && !chilan && resistTo(ty).length) { setSpecies(B, pick(resistTo(ty))); }                       // not very effective: no eat
		else if (v === 1) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); } // behind a Substitute
		else if (v === 2 && multiAll.length) { const m = pick(multiAll); moves(A, m, atk); prog('A', (b, s, t) => t === 1 ? [m] : [atk]); }
		else if (v === 3) { const other = pick(attacks.filter(id => mv(id).type !== ty)); moves(A, other, atk); prog('A', (b, s, t) => t === 1 ? [other] : [atk]); }
		else if (v === 4) { setAbility(B, 'ripen'); }
		else if (v === 5) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		else if (v === 6) { setAbility(B, 'ripen'); moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		else if (v === 7) { setAbility(B, 'harvest'); }
		turns(9);
	} else if (kind === 'enigma') {
		const v = int(5);
		const ty = pick(['Fire', 'Water', 'Electric', 'Ground', 'Fighting', 'Ice', 'Rock']);
		speeds(aFaster); setItem(B, 'enigmaberry');
		const cands = [...attacks, ...strong].filter(id => mv(id).type === ty);
		const atk = cands.length ? pick(cands) : pickFor(attacks, B);
		const weak = weakTo(mv(atk).type);
		if (weak.length) { setSpecies(B, pick(weak)); steady(B, 0); }
		bulky(B); B.level = 100;
		moves(A, atk); moves(B, rec());
		prog('A', always(atk)); prog('B', always(B.moves[0]));
		if (v === 1) { setAbility(B, 'ripen'); frail(B); }
		else if (v === 2) { frail(B); }
		else if (v === 3) { setAbility(B, 'berserk'); frail(B); }
		else if (v === 4) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		turns(9);
	} else if (kind === 'recoil') {
		const v = int(7);
		const berry = pick(['jabocaberry', 'rowapberry']);
		const wantPhys = berry === 'jabocaberry';
		speeds(aFaster); setItem(B, berry); bulky(B);
		const pool1 = [...attacks, ...strong];
		const m = pickFor((wantPhys ? phys(pool1) : spec(pool1)).length ? (wantPhys ? phys(pool1) : spec(pool1)) : pool1, B);
		const wrong = pickFor((wantPhys ? spec(pool1) : phys(pool1)).length ? (wantPhys ? spec(pool1) : phys(pool1)) : pool1, B);
		moves(A, m); moves(B, rec());
		prog('A', always(m)); prog('B', always(B.moves[0]));
		if (v === 0) { frail(B); }                                  // the holder is knocked out by the hit: eaten at 0 HP
		else if (v === 1) { setAbility(B, 'ripen'); }
		else if (v === 2) { setAbility(A, 'magicguard'); }
		else if (v === 3) { moves(A, wrong, m); prog('A', (b, s, t) => t === 1 ? [wrong] : [m]); }  // the other category first
		else if (v === 4 && multiAll.length) { const mm = pick(multiAll); moves(A, mm); prog('A', always(mm)); frail(B); }
		else if (v === 5) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		else if (v === 6) { frail(B); B.level = 5 + int(10); setAbility(B, 'ripen'); }
		turns(8);
	} else if (kind === 'maranga') {
		const v = int(5);
		const berry = pick(['marangaberry', 'marangaberry', 'keeberry']);
		const pool1 = [...attacks, ...strong];
		speeds(aFaster); setItem(B, berry); bulky(B);
		const m = pickFor((berry === 'marangaberry' ? spec(pool1) : phys(pool1)).length ? (berry === 'marangaberry' ? spec(pool1) : phys(pool1)) : pool1, B);
		const other = pickFor((berry === 'marangaberry' ? phys(pool1) : spec(pool1)).length ? (berry === 'marangaberry' ? phys(pool1) : spec(pool1)) : pool1, B);
		moves(A, m, other); moves(B, rec());
		prog('A', (b, s, t) => v === 0 && t === 1 ? [other] : [m]); prog('B', always(B.moves[0]));
		if (v === 1) { setAbility(B, 'ripen'); }
		else if (v === 2) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		else if (v === 3 && multiAll.length) { const mm = pick(multiAll); moves(A, mm); prog('A', always(mm)); }
		else if (v === 4) { setAbility(B, 'cheekpouch'); }
		turns(7);
	} else if (kind === 'evberry') {
		const v = int(8);
		speeds(aFaster); bulky(B);
		const berry = pick(v < 6 ? EV_BERRIES : [...NEW_ITEMS, ...OLD_BERRIES]);
		const m = pickFor(attacks, B);
		const biter = pick(['bugbite', 'pluck', 'fling']);
		if (biter === 'fling') { setItem(A, berry); setItem(B, v % 2 ? anyBerry() : ''); }
		else { setItem(B, berry); setItem(A, v === 0 ? anyBerry() : ''); }
		moves(A, biter, m); moves(B, rec());
		prog('A', always(biter)); prog('B', always(B.moves[0]));
		if (v === 1) { setAbility(A, 'cheekpouch'); }
		else if (v === 2) { setAbility(A, 'cudchew'); }
		else if (v === 3) { setAbility(A, 'ripen'); }
		else if (v === 4) { setAbility(B, 'unnerve'); }
		else if (v === 5) { A.level = 100; B.level = 8 + int(10); }
		else if (v === 6) { setAbility(B, 'harvest'); setItem(B, pick(['sitrusberry', 'oranberry', 'leppaberry'])); }
		else if (v === 7) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		turns(8);
	} else if (kind === 'unnerve') {
		const v = int(7);
		const berry = pick(['sitrusberry', 'oranberry', 'lumberry', 'salacberry', 'liechiberry', 'aguavberry', 'persimberry', 'leppaberry', 'keeberry']);
		speeds(aFaster); frail(B); bulky(B); setItem(B, berry); setAbility(A, 'unnerve');
		const m = hit();
		moves(A, m); moves(B, rec());
		prog('A', always(m)); prog('B', always(B.moves[0]));
		if (v === 1) { prog('A', (b, s, t) => t >= 3 ? ['switch 2'] : [m]); }                       // the Unnerve holder leaves: the berry is eaten at the next Update
		else if (v === 2) { setItem(B, anyBerry()); moves(B, 'stuffcheeks', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? ['stuffcheeks'] : [rec()]); }  // forced: no TryEatItem
		else if (v === 3) { setItem(B, anyBerry()); moves(B, 'teatime', rec()); prog('B', (b, s, t) => t === 2 ? ['teatime'] : [rec()]); }
		else if (v === 4) { setAbility(B, 'unnerve'); setItem(A, anyBerry()); }
		else if (v === 5) { setItem(A, ''); moves(A, 'bugbite', m); prog('A', always('bugbite')); }
		else if (v === 6) { setAbility(B, 'cheekpouch'); prog('A', (b, s, t) => t >= 4 ? ['switch 2'] : [m]); }
		turns(9);
	} else if (kind === 'cudchew') {
		const v = int(8);
		const berry = pick(['sitrusberry', 'oranberry', 'salacberry', 'liechiberry', 'aguavberry', 'lumberry', 'leppaberry', 'keeberry', 'persimberry']);
		const m = duel(berry, 'cudchew');
		if (v === 1) { setItem(B, anyBerry()); moves(B, 'fling', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? ['fling'] : [rec()]); }
		else if (v === 2) { setItem(B, ''); setItem(A, anyBerry()); moves(B, 'bugbite', rec()); prog('B', always('bugbite')); }
		else if (v === 3) { setItem(B, anyBerry()); moves(B, 'stuffcheeks', rec()); prog('B', (b, s, t) => t === 1 ? ['stuffcheeks'] : [rec()]); }
		else if (v === 4) { setItem(B, anyBerry()); moves(B, 'teatime', rec()); prog('B', (b, s, t) => t === 1 ? ['teatime'] : [rec()]); }
		else if (v === 5) { setItem(B, 'sitrusberry'); moves(B, 'recycle', rec()); prog('B', (b, s, t) => t === 1 ? [rec()] : ['recycle', rec()]); }
		else if (v === 6) { setItem(B, anyBerry()); moves(B, 'pluck', rec()); setItem(A, anyBerry()); prog('B', always('pluck')); }
		else if (v === 7) { moves(A, m); prog('A', (b, s, t) => t >= 4 ? ['switch 2'] : [m]); }
		turns(12);
	} else if (kind === 'cheekpouch') {
		const v = int(6);
		const berry = pick(['sitrusberry', 'oranberry', 'salacberry', 'liechiberry', 'aguavberry', 'lumberry', 'leppaberry', 'keeberry', 'persimberry', ...NEW_ITEMS]);
		duel(berry, 'cheekpouch');
		if (v === 1) { setItem(B, anyBerry()); moves(B, 'stuffcheeks', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? ['stuffcheeks'] : [rec()]); }
		else if (v === 2) { setItem(B, anyBerry()); moves(B, 'teatime', rec()); prog('B', (b, s, t) => t === 1 ? ['teatime'] : [rec()]); }
		else if (v === 3) { setItem(B, ''); setItem(A, anyBerry()); moves(B, 'bugbite', rec()); prog('B', always('bugbite')); }
		else if (v === 4) { setItem(B, 'sitrusberry'); setAbility(A, 'unnerve'); }
		turns(10);
	} else if (kind === 'harvest') {
		const v = int(6);
		const berry = pick(['sitrusberry', 'oranberry', 'salacberry', 'liechiberry', 'aguavberry', 'lumberry', 'leppaberry', 'keeberry', 'persimberry', 'starfberry']);
		duel(berry, 'harvest');
		if (v === 1) { moves(B, 'sunnyday', rec()); prog('B', (b, s, t) => t === 1 ? ['sunnyday'] : [rec()]); }
		else if (v === 2) { setAbility(B, 'harvest'); moves(B, 'raindance', rec()); prog('B', (b, s, t) => t === 1 ? ['raindance'] : [rec()]); }
		else if (v === 3) { setItem(B, ''); setItem(A, anyBerry()); moves(B, 'bugbite', rec()); prog('B', always('bugbite')); }  // Bug Bite sets no lastItem: nothing to harvest
		else if (v === 4) { setItem(B, anyBerry()); moves(B, 'fling', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? ['fling'] : [rec()]); }
		else if (v === 5) { setAbility(A, 'drought'); }
		turns(12);
	} else if (kind === 'ripen') {
		const v = int(8);
		const berry = pick(['sitrusberry', 'oranberry', 'aguavberry', 'figyberry', 'salacberry', 'liechiberry', 'ganlonberry', 'starfberry', 'leppaberry', 'jabocaberry', 'rowapberry',
			'enigmaberry', 'keeberry', 'marangaberry', 'lansatberry', ...Object.keys(RESIST), 'chilanberry']);
		duel(berry, 'ripen');
		const ty = RESIST[berry] || (berry === 'chilanberry' ? 'Normal' : null);
		if (ty) { const weak = ty === 'Normal' ? [] : weakTo(ty); if (weak.length) { setSpecies(B, pick(weak)); steady(B, 0); bulky(B); B.level = 100; }
			const atk = pickFor(ofType([...attacks, ...strong], ty).concat(attacks), B); moves(A, atk); prog('A', always(atk)); }
		if (HEALERS[berry]) B.nature = v % 2 ? HEALERS[berry] : 'Hardy';
		if (berry === 'leppaberry') { B.level = 10 + int(10); const lo = lowpp.length ? pick(lowpp) : 'tackle'; moves(B, lo); prog('B', always(lo)); A.level = 100; moves(A, rec()); prog('A', always(A.moves[0])); }
		if (v === 1) { moves(B, 'stuffcheeks', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? ['stuffcheeks'] : [rec()]); }
		else if (v === 2) { moves(B, 'teatime', rec()); prog('B', (b, s, t) => t === 2 ? ['teatime'] : [rec()]); }
		else if (v === 3) { setItem(B, ''); setItem(A, berry); moves(B, 'bugbite', rec()); prog('B', always('bugbite')); }
		else if (v === 4) { moves(A, 'pluck', rec()); setItem(A, ''); prog('A', always('pluck')); }
		turns(10);
	} else if (kind === 'gluttony') {
		const v = int(6);
		const berry = pick([...PINCH_BOOST, 'starfberry', 'micleberry', ...Object.keys(HEALERS), 'lansatberry', 'salacberry', 'custapberry', 'sitrusberry']);
		duel(berry, 'gluttony');
		const m = pickFor(attacks, B); moves(A, m); prog('A', always(m));   // weaker hits: the holder rests between a quarter and a half
		if (HEALERS[berry]) B.nature = v % 2 ? HEALERS[berry] : 'Hardy';
		if (berry === 'micleberry') { const lo = loose.length ? pickFor(loose, A) : m; moves(B, lo); prog('B', always(lo)); }
		if (v === 1) { setAbility(A, 'neutralizinggas'); prog('A', (b, s, t) => t >= 3 ? ['switch 2'] : [m]); }   // Neutralizing Gas ends: Gluttony's flag is reset
		else if (v === 2) { setAbility(A, 'neutralizinggas'); }
		else if (v === 3) { setItem(B, berry); moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		else if (v === 4) { moves(B, 'uturn', rec()); prog('B', (b, s, t) => t === 2 ? ['uturn'] : [rec()]); }  // out and back in: Start sets the flag again
		turns(10);
	} else if (kind === 'angershell') {
		const v = int(6);
		const berry = pick(['sitrusberry', 'oranberry', 'aguavberry', 'wikiberry', 'enigmaberry', '', 'lumberry']);
		duel(berry, 'angershell');
		if (v === 1 && multiAll.length) { const mm = pick(multiAll); moves(A, mm); prog('A', always(mm)); }
		else if (v === 2) { const m = pickFor(attacks, B); moves(A, m); prog('A', always(m)); }
		else if (v === 3) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		else if (v === 4) { setAbility(A, 'moldbreaker'); }
		if (HEALERS[berry]) B.nature = 'Hardy';
		turns(10);
	} else if (kind === 'belch') {
		const v = int(6);
		speeds(aFaster); bulky(B);
		const berry = pick(['sitrusberry', 'oranberry', 'salacberry', 'liechiberry', 'lumberry', 'keeberry', 'aguavberry', 'persimberry', ...NEW_ITEMS]);
		const m = pickFor(strong, A);
		setItem(A, berry); frail(A);
		moves(A, 'belch', m); moves(B, m);
		prog('A', always('belch', ...A.moves)); prog('B', always(B.moves[0]));
		if (v === 1) { setItem(A, anyBerry()); moves(A, 'belch', 'stuffcheeks'); prog('A', always('stuffcheeks', 'belch')); }
		else if (v === 2) { setItem(A, anyBerry()); moves(A, 'belch', 'fling'); prog('A', always('fling', 'belch')); }
		else if (v === 3) { moves(A, 'belch', 'teatime'); prog('A', always('teatime', 'belch')); }
		else if (v === 4) { setItem(A, ''); setItem(B, anyBerry()); moves(A, 'belch', 'bugbite'); prog('A', always('bugbite', 'belch')); }
		else if (v === 5) { setItem(A, ''); setAbility(A, 'cudchew'); }
		turns(8);
	} else if (kind === 'stuff') {
		const v = int(6);
		speeds(aFaster); bulky(B);
		const berry = pick(['sitrusberry', 'oranberry', 'salacberry', 'liechiberry', 'lumberry', 'keeberry', 'aguavberry', 'persimberry', 'leppaberry', 'starfberry', ...NEW_ITEMS]);
		setItem(A, v === 0 ? '' : berry);
		const m = pickFor(attacks, A);
		moves(A, 'stuffcheeks', 'irondefense', m); moves(B, m);
		prog('A', v === 1 ? ((b, s, t) => t <= 3 ? ['irondefense'] : ['stuffcheeks']) : always('stuffcheeks', m)); prog('B', always(B.moves[0]));
		if (v === 2) { setAbility(A, 'cheekpouch'); frail(A); }
		else if (v === 3) { setAbility(A, 'ripen'); }
		else if (v === 4) { setAbility(B, 'unnerve'); }
		else if (v === 5) { setAbility(A, 'cudchew'); }
		turns(8);
	} else if (kind === 'teatime') {
		const v = int(8);
		speeds(aFaster); bulky(B);
		setItem(A, v === 0 ? '' : anyBerry()); setItem(B, v === 1 ? '' : anyBerry());
		const m = pickFor(attacks, B);
		moves(A, 'teatime', m); moves(B, rec());
		prog('A', (b, s, t) => t % 2 === 1 ? ['teatime'] : [m]); prog('B', always(B.moves[0]));
		if (v === 2) { setItem(A, ''); setItem(B, ''); }
		else if (v === 3) { setAbility(B, 'unnerve'); }
		else if (v === 4) { setAbility(A, 'ripen'); }
		else if (v === 5) { setAbility(B, 'cudchew'); setAbility(A, 'cheekpouch'); }
		else if (v === 6) { setItem(A, 'sitrusberry'); setItem(B, 'sitrusberry'); frail(A); frail(B); }
		else if (v === 7) { moves(B, 'protect', rec()); prog('B', always('protect')); }
		turns(8);
	} else if (kind === 'incinerate') {
		const v = int(8);
		speeds(aFaster); bulky(B);
		const held = v < 5 ? anyBerry() : pick(['leftovers', 'lifeorb', 'rockyhelmet', 'choicescarf', 'focussash', 'weaknesspolicy', ''].filter(i => i === '' || hasItem(i)));
		setItem(B, held);
		const m = pickFor(attacks, B);
		const burner = v === 7 || v === 4 ? 'pluck' : 'incinerate';
		moves(A, burner, m); moves(B, rec());
		prog('A', always(burner)); prog('B', always(B.moves[0]));
		if (v === 1) { setAbility(B, 'harvest'); }
		else if (v === 2) { setAbility(B, 'cudchew'); }
		else if (v === 3) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		else if (v === 4) { setItem(B, 'leppaberry'); }
		turns(7);
	}
	needB();
	// the doubles-only abilities (Battery, Friend Guard, Healer) ride on the sprinkle; this puts one on the foe of a scripted battle too
	if (int(5) === 0) setAbility(pick([A, B]), pick(['battery', 'friendguard', 'healer']));
	scenario.ctrl = ctrl;
	return scenario;
}

// ---------------------------------------------------------------------------
// The scripts: an object `record` takes for `choices` (it calls `.slice()` and then `.shift()` at every decision point).

function chooser(ctrl, rnd) {
	const FULL = 'team 123456';
	const switchesOf = (side) => {
		const req = side.activeRequest;
		if (!req || !req.side) return [];
		return req.side.pokemon.map((p, i) => (p.active || p.condition.endsWith(' fnt')) ? null : `switch ${i + 1}`).filter(Boolean);
	};
	const choose = (sideIdx) => {
		const b = currentBattle;
		const side = b.sides[sideIdx];
		const req = side.activeRequest;
		if (!req || req.wait) return null;
		if (req.teamPreview) return FULL;
		if (req.forceSwitch) {
			const sw = switchesOf(side);
			return sw.length ? sw[Math.floor(rnd() * sw.length)] : null;
		}
		const t = b.turn;
		if (t > ctrl.turns) return undefined; // the random policy takes over
		const program = ctrl.program[sideIdx];
		if (typeof program !== 'function') return undefined;
		const want = program(b, side, t);
		const ms = req.active[0].moves;
		for (const id of want) {
			if (id.startsWith('switch')) { if (switchesOf(side).includes(id)) return id; continue; }
			const i = ms.findIndex(m => m.id === id && !m.disabled && !(m.pp !== undefined && m.pp <= 0));
			if (i >= 0) return `move ${i + 1}`;
		}
		return undefined;
	};
	return { slice: () => ({ shift: () => [choose(0), choose(1)] }) };
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

const ENTRY_ITEMS = NEW_ITEMS;
const PINCH_ITEMS = ['ganlonberry', 'liechiberry', 'petayaberry', 'apicotberry', 'starfberry', 'micleberry', 'aguavberry', 'figyberry', 'iapapaberry', 'magoberry', 'wikiberry', 'lansatberry', 'salacberry', 'custapberry'];
const DISLIKE = { aguavberry: 'spd', figyberry: 'atk', iapapaberry: 'def', magoberry: 'spe', wikiberry: 'spa' };
function newTally() {
	const eaten = {};
	for (const id of ENTRY_ITEMS) eaten[id] = 0;
	return {
		eatenBy: eaten, // an item of the slice eaten: by eatItem, or by the Eat event of Bug Bite, Pluck, Fling or Cud Chew
		eatPath: { update: 0, residual: 0, damage: 0, hit: 0, afterMove: 0, move: 0, refused: 0, force: 0 },
		pinch: { quarter: 0, gluttonyHalf: 0 },
		healers: { confused: 0, neutralNature: 0 },
		ripen: { healUnderRipen: 0, boostUnderRipen: 0, leppaUnderRipen: 0, extraHalving: 0, jabocaUnderRipen: 0 },
		resist: { berry: 0, chilan: 0, behindSubstitute: 0 },
		micle: { volatile: 0, accuracyUsed: 0 },
		starf: { sampled: 0 },
		leppa: { restored: 0, byPP0: 0, byFed: 0 },
		jaboca: { recoil: 0, atZeroHp: 0 },
		cudchew: { remembered: 0, ate: 0, refusedBug: 0, byFling: 0 },
		cheekpouch: { healed: 0 },
		harvest: { restored: 0, sun: 0 },
		unnerve: { blocked: 0 },
		angershell: { boosted: 0 },
		gluttony: { flagSetInPlay: 0, resetByGas: 0 },
		doubles: { battery: 0, friendguard: 0, healer: 0 },
		moves: { pluck: 0, pluckAte: 0, incinerate: 0, incinerateBerry: 0, incinerateOther: 0, belch: 0, belchFailed: 0, stuffcheeks: 0, stuffcheeksBoostFailed: 0, teatime: 0, teatimeAte: 0, teatimeNoTarget: 0 },
		evBerry: { bitten: 0, flung: 0 },
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const setPlayer = Battle.prototype.setPlayer;
	Battle.prototype.setPlayer = function (...args) { currentBattle = this; return setPlayer.apply(this, args); };

	// eatItem: by item and by the event it runs under
	const eatItem = Pokemon.prototype.eatItem;
	Pokemon.prototype.eatItem = function (...args) {
		const c = t();
		const item = this.item;
		const evId = this.battle.event && this.battle.event.id;
		const eff = args[2] || this.battle.effect;
		const hpBefore = this.hp, maxhp = this.maxhp;
		const slots = this.moveSlots.map(s => ({ pp: s.pp, max: s.maxpp }));
		const ripen = this.hasAbility('ripen');
		const r = eatItem.apply(this, args);
		if (c && item) {
			if (!r) { c.eatPath.refused++; return r; }
			if (c.eatenBy[item] !== undefined) c.eatenBy[item]++;
			if (args[0]) c.eatPath.force++;
			if (evId === 'Update') c.eatPath.update++;
			if (evId === 'Residual') c.eatPath.residual++;
			if (evId === 'ModifyDamage') c.eatPath.damage++;
			if (evId === 'DamagingHit') c.eatPath.damage++;
			if (evId === 'Hit') c.eatPath.hit++;
			if (evId === 'AfterMoveSecondary') c.eatPath.afterMove++;
			if (eff && eff.effectType === 'Move') c.eatPath.move++;
			if (eff && eff.id === 'teatime') c.moves.teatimeAte++;
			if (hpBefore * 4 <= maxhp && PINCH_ITEMS.includes(item)) c.pinch.quarter++;
			if (hpBefore * 4 > maxhp && hpBefore * 2 <= maxhp && this.hasAbility('gluttony') && PINCH_ITEMS.includes(item)) c.pinch.gluttonyHalf++;
			if (item === 'leppaberry') {
				if (slots.some(x => x.pp === 0)) c.leppa.byPP0++;
				if (ripen) c.ripen.leppaUnderRipen++;
			}
			if (RESIST[item]) c.resist.berry++;
			if (item === 'chilanberry') c.resist.chilan++;
			if (item === 'jabocaberry' || item === 'rowapberry') { if (hpBefore === 0) c.jaboca.atZeroHp++; if (ripen) c.ripen.jabocaUnderRipen++; }
			if (DISLIKE[item]) { if (this.getNature().minus === DISLIKE[item]) c.healers.confused++; else c.healers.neutralNature++; }
			if (item === 'starfberry') c.starf.sampled++;
			if (ripen && this.abilityState.berryWeaken === true) c.ripen.extraHalving++;
		}
		return r;
	};
	// the boosts, heals and damage by the effect that runs them
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (boost_, target, source, effect, ...rest) {
		const c = t();
		const eff = effect || this.effect;
		const who = target || (this.event && this.event.target);
		if (c && eff) {
			if (eff.id === 'angershell') c.angershell.boosted++;
			if (who && who.hasAbility && who.hasAbility('ripen') && eff.effectType === 'Item' && eff.isBerry) c.ripen.boostUnderRipen++;
		}
		return boost.call(this, boost_, target, source, effect, ...rest);
	};
	const heal = Battle.prototype.heal;
	Battle.prototype.heal = function (damage, target, source, effect) {
		const c = t();
		const eff = effect || this.effect;
		const who = target || (this.event && this.event.target);
		const r = heal.call(this, damage, target, source, effect);
		if (c && eff && r) {
			if (eff.id === 'cheekpouch') c.cheekpouch.healed++;
			if (eff.effectType === 'Item' && eff.isBerry && who && who.hasAbility && who.hasAbility('ripen')) c.ripen.healUnderRipen++;
		}
		return r;
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		const c = t();
		const eff = effect || this.effect;
		if (c && eff && (eff.id === 'jabocaberry' || eff.id === 'rowapberry')) c.jaboca.recoil++;
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'ModifyDamage' && source && source.item && (RESIST[source.item] || source.item === 'chilanberry')) {
			const mvu = sourceEffect;
			if (mvu && source.volatiles['substitute'] && !mvu.flags.bypasssub && (RESIST[source.item] === mvu.type || (source.item === 'chilanberry' && mvu.type === 'Normal'))) c.resist.behindSubstitute++;
		}
		if (c && eventid === 'EatItem' && target && target.hasAbility && target.hasAbility('cudchew') && sourceEffect && (sourceEffect.id === 'bugbite' || sourceEffect.id === 'pluck')) c.cudchew.refusedBug++;
		const r = runEvent.call(this, eventid, target, source, sourceEffect, ...rest);
		if (c && eventid === 'TryEatItem' && r === false && target) {
			const foes = target.foes ? target.foes() : [];
			if (foes.some(f => f.hasAbility('unnerve'))) c.unnerve.blocked++;
		}
		return r;
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'Eat' && effect && effect.isBerry) {
			const id = effect.id;
			const viaMove = sourceEffect && (sourceEffect.id === 'bugbite' || sourceEffect.id === 'pluck' || sourceEffect.id === 'fling');
			const viaCud = !sourceEffect && target && target.abilityState && target.abilityState.berry;
			if (viaMove || viaCud) { if (c.eatenBy[id] !== undefined) c.eatenBy[id]++; }
			if (viaCud) c.cudchew.ate++;
			if (viaMove && sourceEffect.id === 'fling' && EV_BERRIES.includes(id)) c.evBerry.flung++;
			if (viaMove && sourceEffect.id !== 'fling' && EV_BERRIES.includes(id)) c.evBerry.bitten++;
			if (id === 'leppaberry' && viaMove) c.leppa.byFed++;
		}
		if (c && eventid === 'EatItem' && effect && effect.id === 'cudchew' && effect.effectType === 'Ability') c.cudchew.byFling++;
		if (c && eventid === 'End' && effect && effect.id === 'neutralizinggas' && this.getAllActive().some(p => p.ability === 'gluttony')) c.gluttony.resetByGas++;
		const r = singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
		if (c && eventid === 'Try' && effect && effect.id === 'belch' && r === false) c.moves.belchFailed++;
		if (c && eventid === 'Hit' && effect && effect.id === 'stuffcheeks' && r === null) c.moves.stuffcheeksBoostFailed++;
		if (c && eventid === 'HitField' && effect && effect.id === 'teatime' && r === this.NOT_FAIL) c.moves.teatimeNoTarget++;
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, ...rest) {
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		const r = addVolatile.call(this, status, ...rest);
		if (c && r && id === 'micleberry') c.micle.volatile++;
		return r;
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const c = t();
		const id = typeof status === 'string' ? status : status.id;
		const had = !!this.volatiles[id];
		const r = removeVolatile.call(this, status);
		if (c && had && id === 'micleberry' && this.battle.event && this.battle.event.id === 'Accuracy') c.micle.accuracyUsed++;
		return r;
	};
	// the moves, by the lines that announce them
	const addMove = Battle.prototype.addMove;
	Battle.prototype.addMove = function (...args) {
		const c = t();
		if (c && args[0] === 'move') {
			const nm = String(args[2]);
			if (nm === 'Pluck') c.moves.pluck++;
			if (nm === 'Incinerate') c.moves.incinerate++;
			if (nm === 'Belch') c.moves.belch++;
			if (nm === 'Stuff Cheeks') c.moves.stuffcheeks++;
			if (nm === 'Teatime') c.moves.teatime++;
		}
		return addMove.call(this, ...args);
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const c = t();
		if (c) {
			const text = args.map(String).join(' ');
			if (args[0] === '-enditem' && text.includes('Incinerate')) { if (dex.items.get(args[2]).isBerry) c.moves.incinerateBerry++; else c.moves.incinerateOther++; }
			if (args[0] === '-enditem' && text.includes('stealeat') && text.includes('Pluck')) c.moves.pluckAte++;
			if (args[0] === '-activate' && text.includes('Cud Chew')) c.cudchew.remembered++;
			if (args[0] === '-item' && text.includes('Harvest')) { c.harvest.restored++; const w = this.field.effectiveWeather(); if (w === 'sunnyday' || w === 'desolateland') c.harvest.sun++; }
			if (args[0] === '-activate' && text.includes('Leppa Berry')) c.leppa.restored++;
		}
		return add.call(this, ...args);
	};
	// the doubles-only abilities and Gluttony, observed at every move action of a Pokemon in play
	const runAction = Battle.prototype.runAction;
	Battle.prototype.runAction = function (action) {
		const c = t();
		if (c && action && action.choice === 'move') {
			for (const s of this.sides) for (const p of s.active) if (p) {
				if (p.hasAbility('battery')) c.doubles.battery++;
				if (p.hasAbility('friendguard')) c.doubles.friendguard++;
				if (p.hasAbility('healer')) c.doubles.healer++;
				if (p.hasAbility('gluttony') && p.abilityState.gluttony) c.gluttony.flagSetInPlay++;
			}
		}
		return runAction.call(this, action);
	};
}

// counters that cannot be hit by construction (the statistics that are only observed for completeness)
// - eatPath.refused: every refusal is a Berserk, Anger Shell, Heal Block or Unnerve check, which the tally counts under its own name;
// - moves.belchFailed: Belch's onTry fails only for a Belch that was offered while disabled, and the disable (onDisableMove, run before every request) keeps it away
//   from every request until the Pokemon has eaten a berry (Belch has the nosleeptalk, noassist, failcopycat, failmimic and failinstruct flags, no metronome flag);
// - moves.incinerateOther: Incinerate burns a gem too, and the gems are 10e's items.
const STRUCTURAL_ZERO = ['eatPath.refused', 'moves.belchFailed', 'moves.incinerateOther'];

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10c.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	for (const id of pool.moves) if (!dex.moves.get(id).exists) throw new Error(`unknown move ${id}`);
	for (const id of pool.species) if (!dex.species.get(id).exists) throw new Error(`unknown species ${id}`);
	for (const id of pool.abilities) if (id !== 'noability' && !dex.abilities.get(id).exists) throw new Error(`unknown ability ${id}`);
	for (const id of pool.items) if (id !== '' && !dex.items.get(id).exists) throw new Error(`unknown item ${id}`);
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10c-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	const kindCount = {};
	const teamHolds = { items: {}, abilities: {}, moves: {} };
	for (const id of NEW_ITEMS) teamHolds.items[id] = 0;
	for (const id of NEW_ABILITIES) teamHolds.abilities[id] = 0;
	for (const id of NEW_MOVES) teamHolds.moves[id] = 0;
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		kindCount[scenario.kind] = (kindCount[scenario.kind] || 0) + 1;
		for (const team of scenario.teams) for (const s of team) {
			const it = dex.items.get(s.item).id, ab = dex.abilities.get(s.ability).id;
			if (teamHolds.items[it] !== undefined) teamHolds.items[it]++;
			if (teamHolds.abilities[ab] !== undefined) teamHolds.abilities[ab]++;
			for (const m of s.moves) if (teamHolds.moves[dex.moves.get(m).id] !== undefined) teamHolds.moves[dex.moves.get(m).id]++;
		}
		if (scenario.ctrl) {
			scenario.choices = chooser(scenario.ctrl, mulberry32(seed * 2654435761 + 40503));
			scripted++;
		}
		delete scenario.ctrl;
		let trace;
		try { trace = record(scenario, process.env.SLICE10C_LOG ? { onEnd: (b) => console.error(b.log.join('\n')) } : undefined); } catch (e) { console.error(`seed ${seed} (${scenario.kind}): ${e.message}`); throw e; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10c-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10c seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kindCount)}`);
	console.error(`sets holding each entry: ${JSON.stringify(teamHolds)}`);
	const unheld = Object.entries(teamHolds).flatMap(([k, o]) => Object.entries(o).filter(([, n]) => n === 0).map(([id]) => `${k}:${id}`));
	if (unheld.length) console.error(`NOT HELD BY ANY TEAM: ${unheld.join(', ')}`);
	console.error('tally (from Showdown\'s own events):');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(activeTally)) {
		console.error(`  ${k}: ${JSON.stringify(v)}`);
		walk(k, v);
	}
	if (zeros.length) console.error(`ZERO COUNTERS (not structural): ${zeros.join(', ')}`);
	else console.error('no counter is zero except the structural ones');
}

module.exports = { assign };
