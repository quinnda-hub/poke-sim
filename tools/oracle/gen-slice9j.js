#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9j" (the combined set for slice 9) and records each on Showdown.
//
// Slice 9 added 67 moves, 3 abilities, 34 items and 14 species in nine phases (9a to 9i), each with a set of its own. This set is recorded from the
// stacked engine's pool and aims at the interactions between the phases (docs/handlers.md, "The rest of the whitelist (slice 9)", "Interactions",
// and every LATENT(9x) note in src/). About 15% of the battles are plain random play with the interacting items and moves sprinkled on the sets;
// the rest are scripted openings of one kind each (a pair of choices per decision point; the random policy takes over when the script ends, and a
// script Showdown rejects is cut to its longest accepted prefix):
//   sleepitems   Rest with a Lum or Chesto Berry (the berry cures at AfterSetStatus or Update), Sleep Talk, and the moves that confuse
//   sleepcure    a sleeper switched out and cured by Healing Wish, Lunar Dance or Heal Bell on the bench; Take Heart (called by Sleep Talk)
//   restreplace  Rest on a Pokemon with a burn, poison or paralysis, and with a confusion (Rest replaces the status, confusion stays)
//   outrage      Outrage and kin to the end of the lock (the fatigue confusion), with a Lum Berry and with a foe that hits
//   sleeptalk    Sleep Talk with Outrage, Hyper Beam, Counter, Mirror Coat, a charge move and Sparkling Aria on the user
//   healblock    Heal Block (Psychic Noise) against Wish, Rest, Leech Seed, Sitrus Berry, a draining move and Leftovers
//   sash         Focus Sash against Disguise, a multi-hit move, Loaded Dice, and confusion damage on a one-HP Shedinja
//   dice         Loaded Dice against Population Bomb, Triple Axel and the 2-5 hit moves, and Wide Lens on the same moves
//   phantom      Phantom Force against Hurricane, Smack Down and an Air Balloon holder
//   boost        Mirror Herb and Weakness Policy against Belly Drum, Clangorous Soul, Take Heart and the other boost moves (and an intact Disguise)
//   throat       Throat Chop against Throat Spray and the sound moves (also called by Sleep Talk)
//   swap         Skill Swap and Worry Seed against Disguise, Neutralizing Gas, Insomnia, a sleeper and Rest
//   fling        Fling, Bug Bite and Recycle with every item of the pool, and berries on the target
//   destiny      Destiny Bond against Explosion, Memento, Future Sight and a plain hit
//   binding      the binding moves and Fairy Lock against a locked, charging or recharging foe
//   counter      Counter and Mirror Coat against Future Sight's hit and confusion's self-hit
//   axekick      Axe Kick (a miss, a Protect, a Substitute, a Ghost) with the confusion secondary
//   redcard      Red Card against Explosion (the user at 0 HP) and Future Sight's delayed hit
//   ruin         a Future Sight or Doom Desire hit landing on a Vessel of Ruin holder while its user is benched, with a second holder on the foe's side
//                (both active Pokemon hold it: the ability lowers the special attack once, from the first holder in the handler order) and with the defender alone
//   residual     Belly Drum, Clangorous Soul and Substitute under Leech Seed, Salt Cure, Curse and a binding move; Curse at low HP
//
// Usage: node gen-slice9j.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice9j-<seed>.json and slice9j-{moves,species,abilities,items}.json (copies of the pool). A tally of each interaction is printed
// to stderr; it is computed by wrapping Showdown's own methods (observation only).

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

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 70001);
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
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id);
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

	const KIT = only(['rest', 'sleeptalk', 'psychicnoise', 'leechseed', 'wish', 'drainpunch', 'gigadrain', 'outrage', 'hyperbeam', 'counter', 'mirrorcoat', 'futuresight',
		'populationbomb', 'tripleaxel', 'bellydrum', 'clangoroussoul', 'takeheart', 'throatchop', 'skillswap', 'worryseed', 'fling', 'bugbite', 'recycle', 'destinybond',
		'fairylock', 'whirlpool', 'infestation', 'axekick', 'explosion', 'memento', 'healbell', 'curse', 'saltcure', 'phantomforce', 'hurricane', 'smackdown', 'sparklingaria',
		'confuseray', 'swagger', 'substitute', 'solarbeam', 'meteorbeam']);
	const SPRINKLE = itemsOnly(['lumberry', 'chestoberry', 'sitrusberry', 'focussash', 'loadeddice', 'widelens', 'mirrorherb', 'weaknesspolicy', 'throatspray', 'redcard',
		'leftovers', 'airballoon', 'mentalherb', 'powerherb', 'lightball', 'earthplate', 'stickybarb', 'metronome']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) item(s, pick(SPRINKLE));
		if (int(100) < 50) put(s, pick(KIT));
		if (int(100) < 30) put(s, pick(KIT));
		if (int(100) < 6) ab(s, pick(['insomnia', 'neutralizinggas', 'disguise']));
	}
	const kinds = [
		['random', 15], ['sleepitems', 7], ['sleepcure', 7], ['restreplace', 4], ['outrage', 5], ['sleeptalk', 9], ['healblock', 6], ['sash', 9], ['dice', 6],
		['phantom', 4], ['boost', 6], ['throat', 4], ['swap', 6], ['fling', 6], ['destiny', 4], ['binding', 4], ['counter', 4], ['axekick', 3], ['redcard', 4], ['residual', 3], ['ruin', 4],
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
		species(A, pick(real)); species(B, pick(real)); // no pair with that speed order at these levels: any two
	};
	const aFast = int(2) === 0;
	// H is faster when hFast
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		// the holder is the bulky one (the foe is weaker), so that a script of 9 turns mostly ends before a faint
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	void aFast;
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 12 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const confusers = only(['confuseray', 'supersonic', 'swagger', 'flatter', 'hurricane', 'strangesteam', 'alluringvoice', 'teeterdance', 'dynamicpunch']);
	const sounds = pool.moves.filter(id => mv(id).flags.sound && mv(id).category !== 'Status' && mv(id).priority === 0 && (mv(id).accuracy === true || mv(id).accuracy >= 90));
	const lockers = only(['outrage', 'thrash', 'petaldance', 'ragingfury', 'lashout'].filter(id => mv(id).self && mv(id).self.volatileStatus === 'lockedmove'));
	const rechargers = pool.moves.filter(id => mv(id).flags.recharge && mv(id).category !== 'Status');
	const chargers = pool.moves.filter(id => mv(id).flags.charge && mv(id).category !== 'Status');
	const multi25 = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && Array.isArray(m.multihit) && (m.accuracy === true || m.accuracy >= 85) && m.priority === 0; });
	const multi = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.multihit && (m.accuracy === true || m.accuracy >= 85) && m.priority === 0 && !m.selfdestruct; });
	const multiAcc = only(['populationbomb', 'tripleaxel']);
	const strong = (s) => { const l = attacks.filter(id => mv(id).basePower >= 90 && hits(id, s)); return pick(l.length ? l : attacks); };
	const boosters = pool.moves.filter(id => { const m = mv(id); return m.category === 'Status' && m.target === 'self' && m.boosts && Object.values(m.boosts).some(v => v > 0) && inert(id); });
	const boostKit = only(['bellydrum', 'clangoroussoul', 'takeheart', 'swordsdance', 'nastyplot', 'growth', 'shellsmash', 'dragondance']);

	if (kind === 'sleepitems') {
		const v = int(4);
		duel(int(2) === 0);
		item(H, v < 2 ? 'lumberry' : v === 2 ? 'chestoberry' : pick(itemsOnly(['lumberry', 'chestoberry', 'sitrusberry', 'leftovers'])));
		if (v === 3) ab(H, 'earlybird');
		set(H, 'rest', 'sleeptalk', strike(), pick(confusers.length ? confusers : [idle()]));
		set(O, strikeAt(H), pick(confusers.length ? confusers : [idle()]), strike(), idle());
		scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 3'), ...cycle(9, [1, 2, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'sleepcure') {
		const v = int(4);
		duel(true);
		const b1 = benchH(1);
		steady(b1, 100, 0);
		item(H, v === 3 ? '' : pick(itemsOnly(['leftovers', 'sitrusberry', ''])));
		set(H, 'rest', 'sleeptalk', strike(), idle());
		set(O, strikeAt(H), strikeAt(H), strike(), idle());
		if (v === 0) set(b1, has('healingwish') ? 'healingwish' : idle(), strike(), idle(), strike());
		else if (v === 1) set(b1, has('lunardance') ? 'lunardance' : idle(), strike(), idle(), strike());
		else if (v === 2) set(b1, has('healbell') ? 'healbell' : idle(), strike(), idle(), strike());
		else { set(H, 'rest', 'sleeptalk', has('takeheart') ? 'takeheart' : idle(), strike()); }
		if (v < 2) {
			// H hurts, rests, goes out; the bench Pokemon uses Healing Wish / Lunar Dance and faints; H comes back (party order [b1, H, ...])
			scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', null), hc('move 2', 'move 1'), hc('move 2', 'move 1')];
		} else if (v === 2) {
			scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 1'), hc('move 2', 'move 1')];
		} else {
			scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 2'), ...cycle(8, [2, 2, 3], [1, 2, 3])];
		}
	} else if (kind === 'restreplace') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, pick(itemsOnly(['', 'lumberry', 'chestoberry', 'sitrusberry'])));
		set(H, 'rest', 'sleeptalk', strike(), pick(confusers.length ? confusers : [idle()]));
		const st = pick(only(['willowisp', 'toxic', 'thunderwave']));
		set(O, st, strikeAt(H), pick(confusers.length ? confusers : [idle()]), strikeAt(H));
		void v;
		scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 3', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 4'), ...cycle(8, [1, 2, 2, 3, 4], [2, 3, 4])];
	} else if (kind === 'outrage') {
		const v = int(4);
		duel(int(2) === 0);
		const lk = pick(lockers.length ? lockers : only(['outrage']));
		item(H, v === 0 ? 'lumberry' : v === 1 ? pick(itemsOnly(['mentalherb', 'chestoberry', 'powerherb'])) : '');
		set(H, lk, strike(), idle(), strike());
		set(O, strikeAt(H), pick(confusers.length ? confusers : [idle()]), strikeAt(H), idle());
		if (v === 3) set(O, has('counter') ? 'counter' : idle(), strikeAt(H), pick(confusers), idle());
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc('move 1', `move ${1 + (k % 3)}`))];
	} else if (kind === 'sleeptalk') {
		const v = int(6);
		duel(int(2) === 0);
		item(H, pick(itemsOnly(['', 'leftovers', 'lumberry', 'metronome', 'metronome', 'powerherb'])));
		const called = [only(['outrage']), only(['hyperbeam', 'gigaimpact']), only(['counter']), only(['mirrorcoat']), chargers, only(['sparklingaria'])][v];
		const m1 = called.length ? pick(called) : strike();
		set(H, 'rest', 'sleeptalk', m1, v === 4 ? pick(multiAcc.concat(['outrage'].filter(has))) : strike());
		set(O, strikeAt(H), strikeAt(H), strike(), has('futuresight') ? 'futuresight' : idle());
		scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 2'), ...Array.from({ length: 9 }, (_, k) => hc(k % 4 === 3 ? 'move 4' : 'move 2', `move ${1 + (k % 4)}`))];
	} else if (kind === 'healblock') {
		const v = int(6);
		duel(false);
		const it = [['leftovers'], ['sitrusberry'], ['mentalherb'], ['leftovers'], ['sitrusberry'], ['mentalherb']][v];
		item(H, it[0]);
		const drain = pick(only(['drainpunch', 'gigadrain', 'hornleech', 'hornleech', 'drainingkiss', 'paraboliccharge', 'leechlife']));
		set(H, 'rest', has('wish') ? 'wish' : idle(), drain, has('leechseed') ? 'leechseed' : idle());
		set(O, has('psychicnoise') ? 'psychicnoise' : idle(), has('leechseed') ? 'leechseed' : strike(), strikeAt(H), has('wish') ? 'wish' : idle());
		scenario.choices = [full(), hc('move 4', 'move 1'), hc('move 3', 'move 3'), hc('move 2', 'move 3'), hc('move 1', 'move 3'), hc('move 3', 'move 2'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'sash') {
		const v = pick([0, 0, 1, 2, 2, 3, 3, 4]);
		duel(int(2) === 0, v === 3 ? 5 : (v === 1 ? 25 + int(25) : v === 2 ? 8 + int(6) : 100));
		item(H, 'focussash');
		if (v === 0) { species(H, 'mimikyu'); ab(H, 'disguise'); }
		if (v === 3) { species(H, 'shedinja'); ab(H, 'wonderguard'); H.level = 5; }
		const hit = () => strong(H);
		const mh = pick(multi);
		if (v === 2) { item(O, 'loadeddice'); set(O, pick(multi25.concat(multiAcc)), mh, hit(), idle()); }
		else if (v === 3) { set(O, idle(), idle(), idle(), idle()); } // Shedinja confuses itself with the fatigue of its own Outrage
		else set(O, v === 1 ? mh : hit(), mh, hit(), idle());
		if (v === 3) set(H, pick(lockers.length ? lockers : ['outrage']), strike(), idle(), strike()); else set(H, strike(), idle(), strike(), idle());
		scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(v === 3 ? 'move 1' : `move ${1 + (k % 3)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'dice') {
		const v = int(5);
		duel(int(2) === 0);
		item(H, v < 2 ? 'loadeddice' : v < 4 ? 'widelens' : pick(itemsOnly(['loadeddice', 'widelens'])));
		if (v === 4) { hasAb('skilllink') && ab(H, 'skilllink'); }
		set(H, ...[pick(multiAcc.length ? multiAcc : multi25), pick(multiAcc.length ? multiAcc : multi25), pick(multi25), pick(multi)]);
		set(O, v === 1 && has('substitute') ? 'substitute' : idle(), has('doubleteam') ? 'doubleteam' : idle(), strike(), idle());
		if (v === 2) item(O, 'focussash');
		steady(O, 100, 0); O.evs.hp = 252; O.evs.def = 252; O.evs.spd = 252;
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`))];
	} else if (kind === 'phantom') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, v === 1 ? 'airballoon' : '');
		set(H, has('phantomforce') ? 'phantomforce' : strike(), strike(), idle(), strike());
		set(O, pick(only(['hurricane', 'smackdown', 'thunder', 'earthquake'])), has('smackdown') ? 'smackdown' : strike(), has('hurricane') ? 'hurricane' : strike(), strikeAt(H));
		if (v === 2) { item(O, 'airballoon'); set(O, has('phantomforce') ? 'phantomforce' : strike(), strike(), idle(), strike()); set(H, has('smackdown') ? 'smackdown' : strike(), has('hurricane') ? 'hurricane' : strike(), strike(), idle()); }
		scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(v === 2 ? `move ${1 + (k % 3)}` : `move ${k % 2 === 0 ? 1 : 2}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'boost') {
		const v = int(5);
		duel(int(2) === 0);
		const bk = boostKit.length ? boostKit : boosters;
		if (v < 2) { item(H, 'mirrorherb'); set(O, ...bk.slice(0, 3), strike()); set(H, strike(), idle(), strike(), idle()); }
		else if (v < 4) { item(H, 'weaknesspolicy'); set(H, pick(bk), pick(bk), strike(), idle()); set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle()); if (v === 3) { species(H, 'mimikyu'); ab(H, 'disguise'); } }
		else { item(H, 'mirrorherb'); item(O, 'mirrorherb'); set(H, pick(bk), pick(bk), strike(), idle()); set(O, pick(bk), pick(bk), strike(), idle()); }
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(teraMaybe(`move ${1 + (k % 3)}`), `move ${1 + ((k + 1) % 3)}`))];
	} else if (kind === 'throat') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, v === 0 ? 'throatspray' : '');
		set(H, ...[pick(sounds), pick(sounds), 'rest', 'sleeptalk']);
		item(O, v === 1 ? 'throatspray' : '');
		set(O, has('throatchop') ? 'throatchop' : strike(), strikeAt(H), pick(sounds), idle());
		if (v === 1) set(H, has('throatchop') ? 'throatchop' : strike(), 'rest', 'sleeptalk', strike());
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + ((k + 2) % 3)}`))];
	} else if (kind === 'swap') {
		const v = int(6);
		duel(int(2) === 0);
		if (v === 0) { species(H, 'mimikyu'); ab(H, 'disguise'); }
		if (v === 1) { ab(H, 'neutralizinggas'); }
		if (v === 2) { ab(O, 'neutralizinggas'); }
		if (v === 3) { ab(H, 'insomnia'); }
		set(H, 'rest', 'sleeptalk', strike(), has('worryseed') ? 'worryseed' : idle());
		set(O, has('skillswap') ? 'skillswap' : idle(), has('worryseed') ? 'worryseed' : idle(), strikeAt(H), strikeAt(H));
		if (v === 4) set(O, strikeAt(H), has('worryseed') ? 'worryseed' : idle(), has('skillswap') ? 'skillswap' : idle(), strikeAt(H));
		scenario.choices = [full(), hc('move 3', 'move 3'), hc('move 1', 'move 3'), hc('move 2', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'fling') {
		duel(int(2) === 0);
		const items = pool.items.filter(id => id !== '');
		const mh = int(5) === 0 && has('taunt');
		item(H, mh ? 'mentalherb' : pick(items));
		item(O, pick(int(2) === 0 ? itemsOnly(['sitrusberry', 'lumberry', 'chestoberry', 'custapberry', 'salacberry', 'lansatberry', 'keeberry', 'shucaberry', 'colburberry', 'tangaberry', 'chopleberry', 'roseliberry']) : items));
		if (mh) set(H, 'taunt', 'fling', has('encore') ? 'encore' : idle(), strike()); else set(H, 'fling', 'bugbite', 'recycle', strike());
		set(O, strikeAt(H), strikeAt(H), pick(confusers.length ? confusers : [idle()]), has('trick') ? 'trick' : idle());
		scenario.choices = mh ? [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 1'), hc('move 2', 'move 1'), ...cycle(6, [1, 2, 3, 2], [1, 2, 3, 4])] : [full(), hc('move 4', 'move 1'), ...cycle(10, [1, 2, 3, 3, 1], [1, 2, 3, 4])];
	} else if (kind === 'destiny') {
		const v = int(4);
		duel(true, 25, 100);
		set(H, has('destinybond') ? 'destinybond' : idle(), strike(), idle(), strike());
		const killer = [only(['explosion', 'mistyexplosion', 'selfdestruct']), only(['memento']), only(['futuresight']), attacks][v];
		if (v === 2) set(O, 'futuresight', idle(), idle(), idle()); else set(O, pick(killer.length ? killer : attacks), strikeAt(H), has('futuresight') ? 'futuresight' : strikeAt(H), idle());
		scenario.choices = v === 2 ? [full(), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 2'), hc('move 2', 'move 2'), hc('move 1', 'move 2'), hc('move 2', 'move 1')] : [full(), hc('move 1', 'move 1'), hc('move 1', 'move 3'), hc('move 2', 'move 2'), ...Array.from({ length: 6 }, (_, k) => hc(k % 3 === 2 ? 'move 2' : 'move 1', `move ${1 + (k % 3)}`))];
	} else if (kind === 'binding') {
		const v = int(4);
		duel(true);
		const bind = pick(only(['whirlpool', 'firespin', 'infestation', 'magmastorm']));
		set(H, bind, has('fairylock') ? 'fairylock' : idle(), strike(), idle());
		const lk = [lockers, rechargers, chargers, lockers][v];
		set(O, pick(lk.length ? lk : attacks), strikeAt(H), idle(), idle());
		scenario.choices = [full(), hc('move 3', 'move 1'), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + ((k + 1) % 2)}`, 'move 1'))];
	} else if (kind === 'counter') {
		const v = int(3);
		duel(int(2) === 0);
		set(H, has('counter') ? 'counter' : strike(), has('mirrorcoat') ? 'mirrorcoat' : strike(), strike(), idle());
		item(H, pick(itemsOnly(['', 'leftovers', 'lumberry'])));
		set(O, has('futuresight') ? 'futuresight' : strike(), v === 1 && confusers.length ? pick(confusers) : strikeAt(H), idle(), strikeAt(H));
		if (v === 2) set(H, 'counter', 'mirrorcoat', confusers.length ? pick(confusers) : idle(), idle());
		if (v === 2) set(O, strikeAt(H), confusers.length ? pick(confusers) : idle(), has('futuresight') ? 'futuresight' : strikeAt(H), idle());
		scenario.choices = [full(), hc('move 3', 'move 1'), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'axekick') {
		const v = int(4);
		duel(int(2) === 0);
		set(H, has('axekick') ? 'axekick' : strike(), strike(), idle(), idle());
		item(H, v === 3 ? 'focussash' : pick(itemsOnly(['', 'lumberry', 'sitrusberry'])));
		set(O, has('protect') ? 'protect' : idle(), has('substitute') ? 'substitute' : idle(), strikeAt(H), idle());
		if (v === 1) species(O, pick(real.filter(id => dex.species.get(id).types.includes('Ghost'))));
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc('move 1', `move ${1 + (k % 3)}`))];
	} else if (kind === 'redcard') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, 'redcard');
		set(H, strike(), idle(), strike(), idle());
		set(O, v === 0 ? pick(only(['explosion', 'mistyexplosion', 'selfdestruct'])) : (has('futuresight') ? 'futuresight' : strike()), strikeAt(H), strikeAt(H), idle());
		steady(benchO(1), 100, 0); steady(benchH(1), 100, 0);
		if (v === 2) {
			// Future Sight set on turn 1 lands at the end of turn 3 on the Red Card holder, while its user is still in play: the drag happens after the Residual
			set(O, 'futuresight', idle(), idle(), idle());
			set(H, idle(), idle(), idle(), idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 2'), hc('move 3', 'move 3')];
		} else
		scenario.choices = [full(), ...Array.from({ length: 6 }, (_, k) => hc(`move ${1 + (k % 3)}`, v === 0 ? 'move 1' : `move ${1 + (k % 2)}`))];
	} else if (kind === 'ruin') {
		// the future move is set on turn 1 and lands at the end of turn 3; its user switches out on turn 2, so the attacker is benched when it hits and
		// Vessel of Ruin's `source.hasAbility` is false for it. v 0, 1: the replacement holds Vessel of Ruin too (both holders in play); v 2, 3: the defender alone
		const v = int(4);
		duel(int(2) === 0);
		const fm = v % 2 === 1 && has('doomdesire') ? 'doomdesire' : 'futuresight';
		ab(H, 'vesselofruin');
		steady(benchO(1), 100, 0);
		if (v < 2) ab(benchO(1), 'vesselofruin');
		set(O, fm, idle(), idle(), idle());
		set(H, idle(), idle(), idle(), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'switch 2'), hc('move 3', 'move 3'), hc('move 1', 'move 4'), hc('move 2', 'move 2')];
	} else if (kind === 'residual') {
		const v = int(5);
		duel(int(2) === 0);
		item(H, pick(itemsOnly(['', 'sitrusberry', 'leftovers', 'stickybarb', 'throatspray', 'salacberry'])));
		set(H, has('bellydrum') ? 'bellydrum' : idle(), has('clangoroussoul') ? 'clangoroussoul' : idle(), has('substitute') ? 'substitute' : idle(), v === 4 && has('curse') ? 'curse' : strike());
		set(O, has('leechseed') ? 'leechseed' : strike(), has('saltcure') ? 'saltcure' : strike(), pick(only(['infestation', 'whirlpool', 'firespin'])), strikeAt(H));
		if (v === 4) { const gh = real.filter(id => dex.species.get(id).types.includes('Ghost')); if (gh.length) species(H, pick(gh)); H.level = 20; }
		scenario.choices = [full(), hc('move 4', 'move 1'), hc('move 4', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	}
	noteMoves();
	return scenario;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return {
		sleepCure: { lumSleep: 0, lumConfusion: 0, chestoSleep: 0, healingWishSleep: 0, lunarDanceSleep: 0, healBellSleep: 0, takeHeartCure: 0, restReplaced: 0, restThenLum: 0, restOnConfused: 0 },
		outrage: { fatigueConfusion: 0, fatigueWithLum: 0 },
		sleepTalk: { metronomeItemCaller: 0, called: 0, outrage: 0, hyperBeam: 0, counter: 0, mirrorCoat: 0, sparklingAria: 0, takeHeart: 0, knowsChargeMove: 0 },
		healBlock: { mentalHerbCure: 0, total: 0, wish: 0, restBlocked: 0, leechSeed: 0, sitrus: 0, drain: 0, leftovers: 0 },
		sash: { disguise: 0, multiHit: 0, loadedDice: 0, confusion: 0 },
		dice: { populationBomb: 0, tripleAxel: 0, diceOnBomb: 0, diceOnAxel: 0, wideOnBomb: 0, wideOnAxel: 0, wideOnLaterHit: 0 },
		phantom: { hurricane: 0, smackDown: 0, balloonHolder: 0 },
		boost: { mirrorHerbOnBellyDrum: 0, mirrorHerbOnClangorous: 0, mirrorHerbOnTakeHeart: 0, mirrorHerbOther: 0, policyAt6: 0, policyOnDisguise: 0 },
		throat: { chopOnSpray: 0, soundBlocked: 0, soundBlockedAsleep: 0 },
		swap: { skillSwapDisguise: 0, skillSwapGas: 0, worryDisguise: 0, worryGas: 0, worryGivesInsomnia: 0, worryOnSleeper: 0, restByInsomnia: 0, insomniaCured: 0 },
		fling: { flung: 0, bugBite: 0, recycled: 0, itemsFlung: 0, itemsRecycled: 0, mentalHerbOnVolatile: 0 },
		destiny: { explosion: 0, futureSight: 0, plainHit: 0 },
		binding: { onLocked: 0, onCharging: 0, onRecharging: 0, fairyLockVsLocked: 0, fairyLockVsRecharging: 0 },
		counter: { counter: 0, mirrorCoat: 0, confusionSelfHit: 0 },
		axeKick: { used: 0, missed: 0, confused: 0 },
		redCard: { vsExplosion: 0, vsExplosionUserAt0: 0, vsFutureSight: 0 },
		residual: { bellyDrumUnderResidual: 0, soulUnderResidual: 0, substituteUnderResidual: 0, ghostCurseAtHalf: 0 },
	};
}
const FLUNG = new Set(), RECYCLED = new Set();
const fatigued = new WeakSet();

function install() {
	const c = () => tally;
	const eatItem = Pokemon.prototype.eatItem;
	Pokemon.prototype.eatItem = function (...args) {
		const id = this.item, slp = this.status === 'slp', conf = !!this.volatiles.confusion;
		const fx = this.battle.effect;
		const r = eatItem.apply(this, args);
		const t = c();
		if (t && r) {
			if (id === 'lumberry') { if (slp) t.sleepCure.lumSleep++; if (conf) t.sleepCure.lumConfusion++; if (conf && fatigued.has(this)) t.outrage.fatigueWithLum++; }
			if (id === 'chestoberry' && slp) t.sleepCure.chestoSleep++;
		}
		return r;
	};
	const clearStatus = Pokemon.prototype.clearStatus;
	Pokemon.prototype.clearStatus = function (...args) {
		const slp = this.status === 'slp', fx = this.battle.effect, t = c();
		if (t && slp && fx) {
			if (fx.id === 'healingwish') t.sleepCure.healingWishSleep++;
			if (fx.id === 'lunardance') t.sleepCure.lunarDanceSleep++;
		}
		return clearStatus.apply(this, args);
	};
	const cureStatus = Pokemon.prototype.cureStatus;
	Pokemon.prototype.cureStatus = function (...args) {
		const slp = this.status === 'slp', t = c(), am = this.battle.activeMove;
		const r = cureStatus.apply(this, args);
		if (t && r) {
			if (slp && am && am.id === 'healbell') t.sleepCure.healBellSleep++;
			if (am && am.id === 'takeheart') t.sleepCure.takeHeartCure++;
			if (slp && this.ability === 'insomnia' && !(am && am.id === 'healbell')) t.swap.insomniaCured++;
		}
		return r;
	};
	const setStatus = Pokemon.prototype.setStatus;
	Pokemon.prototype.setStatus = function (status, source, sourceEffect, ...rest) {
		const prev = this.status, conf = !!this.volatiles.confusion, t = c();
		const isRest = status && (status.id === 'slp' || status === 'slp') && sourceEffect && sourceEffect.id === 'rest';
		const r = setStatus.call(this, status, source, sourceEffect, ...rest);
		if (t && isRest) {
			if (prev && prev !== 'slp' && this.status === 'slp') t.sleepCure.restReplaced++;
			if (conf) t.sleepCure.restOnConfused++;
			if (this.status !== 'slp') {
				if (this.ability === 'insomnia') t.swap.restBlockedInsomnia++;
				else t.sleepCure.restThenLum++;
			}
		}
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id, t = c(), fx = sourceEffect || this.battle.effect;
		const r = addVolatile.call(this, status, source, sourceEffect, ...rest);
		if (t && r) {
			if (id === 'confusion' && fx && fx.id === 'lockedmove') { t.outrage.fatigueConfusion++; fatigued.add(this); }
			if (id === 'throatchop' && this.item === 'throatspray') t.throat.chopOnSpray++;
			if (id === 'confusion' && fx && fx.id === 'axekick') t.axeKick.confused++;
			if (id === 'partiallytrapped') {
				if (this.volatiles.lockedmove) t.binding.onLocked++;
				if (this.volatiles.twoturnmove) t.binding.onCharging++;
				if (this.volatiles.mustrecharge) t.binding.onRecharging++;
			}
			if (id === 'destinybond') { /* the faint is counted below */ }
		}
		return r;
	};
	const setAbility = Pokemon.prototype.setAbility;
	Pokemon.prototype.setAbility = function (ability, source, sourceEffect, ...rest) {
		const t = c(), isWorry = sourceEffect && sourceEffect.id === 'worryseed';
		const dis = this.ability === 'disguise';
		const r = setAbility.call(this, ability, source, sourceEffect, ...rest);
		if (t && (isWorry || (this.battle.activeMove && this.battle.activeMove.id === 'worryseed'))) {
			if (dis && !r) t.swap.worryDisguise++;
			if (r && this.ability === 'insomnia') t.swap.worryGivesInsomnia++;
		}
		return r;
	};
	const skillSwap = Battle.prototype.skillSwap;
	Battle.prototype.skillSwap = function (source, target) {
		const t = c();
		if (t) {
			const dis = source.ability === 'disguise' || target.ability === 'disguise';
			const gas = source.ability === 'neutralizinggas' || target.ability === 'neutralizinggas';
			if (dis) t.swap.skillSwapDisguise++;
			if (gas) t.swap.skillSwapGas++;
		}
		return skillSwap.call(this, source, target);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const t = c();
		const tgt = Array.isArray(target) ? target[0] : target;
		let r;
		if (t && tgt) {
			if (eventid === 'Damage' && tgt.item === 'focussash' && tgt.hp === tgt.maxhp && typeof relayVar === 'number' && relayVar >= tgt.hp && sourceEffect && sourceEffect.effectType === 'Move') {
				if (tgt.ability === 'disguise') t.sash.disguise++;
				const am = this.activeMove;
				if (am && am.multihit) t.sash.multiHit++;
				if (source && source.item === 'loadeddice') t.sash.loadedDice++;
				if (sourceEffect.id === 'confused') t.sash.confusion++;
			}
			if (eventid === 'AfterMoveSecondary' && tgt.item === 'redcard' && source && sourceEffect) {
				if (sourceEffect.selfdestruct) { t.redCard.vsExplosion++; if (source.hp <= 0) t.redCard.vsExplosionUserAt0++; }
				if (sourceEffect.id === 'futuresight') t.redCard.vsFutureSight++;
			}
			if (eventid === 'Faint' && tgt.volatiles.destinybond && source && source !== tgt && sourceEffect) {
				if (sourceEffect.selfdestruct) t.destiny.explosion++;
				else if (sourceEffect.id === 'futuresight' || sourceEffect.id === 'futuremove') t.destiny.futureSight++;
				else t.destiny.plainHit++;
			}
			if (eventid === 'ModifyAccuracy' && source && source.item === 'widelens' && typeof relayVar === 'number' && sourceEffect) {
				if (sourceEffect.id === 'populationbomb') t.dice.wideOnBomb++;
				if (sourceEffect.id === 'tripleaxel') t.dice.wideOnAxel++;
				if (sourceEffect.multiaccuracy && sourceEffect.hit > 1) t.dice.wideOnLaterHit++;
			}
		}
		r = runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
		if (t && tgt && eventid === 'TryHeal' && tgt.volatiles.healblock && !r) {
			const fx = sourceEffect || this.effect;
			t.healBlock.total++;
			if (fx) {
				if (fx.id === 'wish') t.healBlock.wish++;
				if (fx.id === 'leechseed') t.healBlock.leechSeed++;
				if (fx.id === 'sitrusberry') t.healBlock.sitrus++;
				if (fx.id === 'leftovers') t.healBlock.leftovers++;
				if (fx.id === 'drain') t.healBlock.drain++;
			}
		}
		return r;
	};
	const useItem = Pokemon.prototype.useItem;
	Pokemon.prototype.useItem = function (...args) {
		const id = this.item, t = c(), am = this.battle.activeMove;
		const r = useItem.apply(this, args);
		if (t && r) {
			if (id === 'mirrorherb' && am) {
				if (am.id === 'bellydrum') t.boost.mirrorHerbOnBellyDrum++;
				else if (am.id === 'clangoroussoul') t.boost.mirrorHerbOnClangorous++;
				else if (am.id === 'takeheart') t.boost.mirrorHerbOnTakeHeart++;
				else t.boost.mirrorHerbOther++;
			}
			if (id === 'weaknesspolicy') {
				if (this.boosts.atk >= 4 || this.boosts.spa >= 4) t.boost.policyAt6++;
				if (this.species.id === 'mimikyubusted') t.boost.policyOnDisguise++;
			}
			if (id === 'mentalherb' && this.volatiles.healblock) t.healBlock.mentalHerbCure++;
			if (id === 'focussash') {
				if (this.ability === 'disguise' || this.species.id === 'mimikyubusted') t.sash.disguise++;
				if (am && am.multihit) t.sash.multiHit++;
			}
		}
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t) {
			const [kind, , what, from] = args;
			if (kind === '-enditem' && typeof from === 'string' && from === '[from] move: Fling') {
				t.fling.flung++; FLUNG.add(what);
			}
			if (kind === '-enditem' && args.some(a => a === '[from] stealeat')) t.fling.bugBite++;
			if (kind === '-activate' && args[2] === 'confusion') t.counter.confusionSelfHit++;
			if (kind === '-item' && args.some(a => a === '[from] move: Recycle')) { t.fling.recycled++; RECYCLED.add(what); }
			if (kind === 'cant' && args[2] === 'move: Throat Chop') {
				t.throat.soundBlocked++;
				if (args[1] && args[1].status === 'slp') t.throat.soundBlockedAsleep++;
			}
		}
		return add.apply(this, args);
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const m = dex.moves.get(id);
		const am = this.battle.activeMove;
		const viaSleepTalk = am && am.id === 'sleeptalk' && id !== 'sleeptalk';
		if (t) {
			if (viaSleepTalk) {
				t.sleepTalk.called++;
				if (['outrage', 'thrash', 'petaldance', 'ragingfury'].includes(id)) t.sleepTalk.outrage++;
				if (['hyperbeam', 'gigaimpact', 'blastburn', 'frenzyplant', 'hydrocannon', 'roaroftime', 'rockwrecker', 'prismaticlaser', 'eternabeam'].includes(id)) t.sleepTalk.hyperBeam++;
				if (id === 'counter') t.sleepTalk.counter++;
				if (id === 'mirrorcoat') t.sleepTalk.mirrorCoat++;
				if (id === 'sparklingaria') t.sleepTalk.sparklingAria++;
				if (id === 'takeheart') t.sleepTalk.takeHeart++;
				if (pokemon.item === 'metronome') t.sleepTalk.metronomeItemCaller++;
			}
			if (id === 'sleeptalk' && pokemon.moveSlots.some(s => dex.moves.get(s.id).flags.charge)) t.sleepTalk.knowsChargeMove++;
			if (id === 'axekick') t.axeKick.used++;
			const foe = pokemon.side && pokemon.side.foe && pokemon.side.foe.active[0];
			if (id === 'worryseed' && foe) {
				if (foe.ability === 'disguise') t.swap.worryDisguise++;
				if (foe.ability === 'neutralizinggas' || pokemon.ability === 'neutralizinggas') t.swap.worryGas++;
				if (foe.status === 'slp') t.swap.worryOnSleeper++;
			}
			if (id === 'rest' && (pokemon.ability === 'insomnia' || pokemon.ability === 'vitalspirit')) t.swap.restByInsomnia++;
			if (id === 'rest' && pokemon.volatiles.healblock) t.healBlock.restBlocked++;
			if (id === 'fling' && pokemon.item === 'mentalherb' && foe && ['attract', 'taunt', 'encore', 'healblock'].some(v => foe.volatiles[v])) t.fling.mentalHerbOnVolatile++;
			if (id === 'fairylock' && foe) {
				if (foe.volatiles.lockedmove || foe.volatiles.twoturnmove) t.binding.fairyLockVsLocked++;
				if (foe.volatiles.mustrecharge) t.binding.fairyLockVsRecharging++;
			}
			if (id === 'counter' || id === 'mirrorcoat') {
				if (id === 'counter') t.counter.counter++; else t.counter.mirrorCoat++;
			}
			if (m.id === 'bellydrum' && ['leechseed', 'saltcure', 'curse', 'partiallytrapped'].some(v => pokemon.volatiles[v])) t.residual.bellyDrumUnderResidual++;
			if (m.id === 'clangoroussoul' && ['leechseed', 'saltcure', 'curse', 'partiallytrapped'].some(v => pokemon.volatiles[v])) t.residual.soulUnderResidual++;
			if (m.id === 'substitute' && ['leechseed', 'saltcure', 'curse', 'partiallytrapped'].some(v => pokemon.volatiles[v])) t.residual.substituteUnderResidual++;
			if (m.id === 'curse' && pokemon.hasType('Ghost') && pokemon.hp * 2 <= pokemon.maxhp) t.residual.ghostCurseAtHalf++;
		}
		return useMove.call(this, move, pokemon, options);
	};
	const hitLoop = BattleActions.prototype.hitStepMoveHitLoop;
	BattleActions.prototype.hitStepMoveHitLoop = function (targets, pokemon, move) {
		const t = c();
		if (t) {
			if (move.id === 'populationbomb') { t.dice.populationBomb++; if (pokemon.item === 'loadeddice') t.dice.diceOnBomb++; }
			if (move.id === 'tripleaxel') { t.dice.tripleAxel++; if (pokemon.item === 'loadeddice') t.dice.diceOnAxel++; }
		}
		return hitLoop.call(this, targets, pokemon, move);
	};
	const inv = BattleActions.prototype.hitStepInvulnerabilityEvent;
	BattleActions.prototype.hitStepInvulnerabilityEvent = function (targets, pokemon, move) {
		const t = c();
		if (t) {
			for (const tg of targets) {
				const tt = tg && tg.volatiles.twoturnmove;
				if (tt && tg.volatiles.phantomforce) {
					if (move.id === 'hurricane') t.phantom.hurricane++;
					if (move.id === 'smackdown') t.phantom.smackDown++;
					if (tg.item === 'airballoon') t.phantom.balloonHolder++;
				}
			}
		}
		return inv.call(this, targets, pokemon, move);
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		const t = c();
		if (t && effect && effect.id === 'axekick') t.axeKick.missed++;
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
}

// A scripted choice that Showdown rejects (a move disabled by Heal Block, a locked move that only accepts move 1, a request for a switch after a faint) is repaired
// rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a step with no candidate left ends the script
// (the random policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step that is being rejected.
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
		const before = JSON.stringify(tally), beforeF = [...FLUNG], beforeR = [...RECYCLED];
		commits = 0;
		try {
			return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before); FLUNG.clear(); RECYCLED.clear(); beforeF.forEach(x => FLUNG.add(x)); beforeR.forEach(x => RECYCLED.add(x));
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE9J_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		console.error('usage: node gen-slice9j.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9j-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	installCounters();
	const kindCount = {}, kindDropped = {}, kindCut = {};
	let cutCount = 0;
	let policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, dropped = 0;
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
		if (false) {
			dropped++; kindDropped[kind] = (kindDropped[kind] || 0) + 1;
			if (process.env.SLICE9J_VERBOSE) console.error(`seed ${seed} (${kind}): script dropped: ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9j-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9j seeds, ${written} traces written (${scripted} scripted, ${dropped} scripts dropped), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	console.error(`  dropped by kind: ${JSON.stringify(kindDropped)}`);
	console.error(teamMoves.has('axekick') ? 'Axe Kick is on some team' : 'AXE KICK ON NO TEAM');
	tally.fling.itemsFlung = FLUNG.size;
	tally.fling.itemsRecycled = RECYCLED.size;
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
	console.error(`  items flung: ${[...FLUNG].sort().join(', ')}`);
}

module.exports = { assign };
