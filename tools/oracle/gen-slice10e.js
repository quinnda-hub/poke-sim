#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10e" (move edits, type changers, triggered and consumed items) and records each on Showdown.
//
// Slice 10e adds ten abilities (Sheer Force, Serene Grace, Stench, Skill Link, Scrappy, Mind's Eye, Unseen Fist, Strong Jaw, Galvanize, Pixilate) and
// seventeen items (King's Rock, Razor Fang, Absorb Bulb, Cell Battery, Luminous Moss, Snowball, Adrenaline Orb, Blunder Policy, Room Service, White Herb,
// Normal Gem, Focus Band, Big Root, Shell Bell, Destiny Knot, Binding Band, Grip Claw). About 12% of the battles are plain random play with the entries
// sprinkled on the sets; the rest are scripted openings of one kind each (a pair of choices per decision point; the random policy takes over when the script
// ends, and a rejected choice is repaired to the next candidate):
//   sheer       Sheer Force over every kind of secondary (status, drop, flinch, confusion, volatile, self boost) and the five moves that read hasSheerForce, against
//               Eject Button, Red Card, Kee Berry, Berserk, Pickpocket and Magician, with Life Orb and Throat Spray
//   flinch      King's Rock, Razor Fang and Stench (an added 10% flinch) with Serene Grace and Sheer Force, and Fling of the two items
//   skilllink   Skill Link against the 2-5 moves, Triple Axel and Population Bomb, with Loaded Dice and a Substitute
//   scrappy     Scrappy and Mind's Eye against Ghost targets (Mimikyu's Disguise too), Intimidate, evasion and accuracy drops
//   orb         Adrenaline Orb against Intimidate, Clear Body, Inner Focus, Scrappy, Contrary, and an Attack at -6 or a Speed at +6
//   unseen      Unseen Fist (with Punching Glove) against Protect, Spiky Shield and Baneful Bunker
//   jaw         Strong Jaw with the biting moves
//   typechange  Galvanize and Pixilate with Normal moves (Weather Ball, Terrain Pulse, status moves) and Normal Gem
//   typeitems   Absorb Bulb, Luminous Moss, Cell Battery and Snowball against moves of their type (Recycle, Substitute, Contrary)
//   blunder     Blunder Policy with the inaccurate moves, against evasion, with Contrary
//   roomservice Room Service with Trick Room up before the switch-in, set after it, and set by the holder
//   whiteherb   White Herb against Intimidate, self-lowering moves, Shell Smash, Charm and Screech, Fling and Trick
//   gem         Normal Gem with Normal moves, Explosion (the user at 0 HP), a multi-hit move, a Ghost, Protect and Substitute
//   band        Focus Band at low levels against multi-hit moves, burns, poison, Leech Seed and sandstorm
//   bigroot     Big Root with draining moves, Leech Seed and Strength Sap
//   shellbell   Shell Bell with attacks, multi-hit moves, drains and a pivot, against Red Card and Eject Button
//   knot        Destiny Knot against Attract and Cute Charm, between opposite genders and not
//   binding     Binding Band and Grip Claw with the binding moves
//
// Usage: node gen-slice10e.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10e-<seed>.json and slice10e-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed
// to stderr; it is computed by wrapping Showdown's own methods (observation only), and every trigger that stays at 0 is named.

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
	const rnd = mulberry32(seed * 2654435761 + 100501);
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

	const KIT = only(['bodyslam', 'crunch', 'closecombat', 'superpower', 'shellsmash', 'dracometeor', 'trickroom', 'recycle', 'trick', 'switcheroo', 'fling', 'drainpunch', 'gigadrain',
		'leechseed', 'strengthsap', 'whirlpool', 'firespin', 'infestation', 'magmastorm', 'attract', 'charm', 'screech', 'doubleteam', 'protect', 'spikyshield', 'banefulbunker',
		'thunderbolt', 'surf', 'icebeam', 'flamethrower', 'airslash', 'ironhead', 'tripleaxel', 'populationbomb', 'doublekick', 'hurricane', 'focusblast', 'explosion', 'uturn',
		'sparklingaria', 'ceaselessedge', 'stoneaxe', 'mortalspin', 'rapidspin', 'thief', 'toxic', 'substitute']);
	const SPRINKLE = itemsOnly(['absorbbulb', 'adrenalineorb', 'bigroot', 'bindingband', 'blunderpolicy', 'cellbattery', 'destinyknot', 'focusband', 'gripclaw', 'kingsrock', 'luminousmoss',
		'normalgem', 'razorfang', 'roomservice', 'shellbell', 'snowball', 'whiteherb', 'lifeorb', 'throatspray', 'ejectbutton', 'redcard', 'keeberry', 'punchingglove', 'loadeddice',
		'leftovers', 'sitrusberry']);
	const ABILITIES = ['galvanize', 'mindseye', 'pixilate', 'scrappy', 'serenegrace', 'sheerforce', 'skilllink', 'stench', 'strongjaw', 'unseenfist'].filter(hasAb);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) item(s, pick(SPRINKLE));
		if (int(100) < 45) ab(s, pick(ABILITIES));
		if (int(100) < 50) put(s, pick(KIT));
		if (int(100) < 30) put(s, pick(KIT));
	}
	const kinds = [
		['random', 12], ['sheer', 16], ['flinch', 12], ['skilllink', 5], ['scrappy', 8], ['orb', 7], ['unseen', 6], ['jaw', 3], ['typechange', 8],
		['typeitems', 8], ['blunder', 4], ['roomservice', 5], ['whiteherb', 8], ['gem', 6], ['band', 7], ['bigroot', 4], ['shellbell', 4], ['knot', 4], ['binding', 6],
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

	// slice 10e helper lists
	const secOf = (m) => m.secondaries || (m.secondary ? [m.secondary] : []);
	const okAcc = (m) => m.accuracy === true || m.accuracy >= 85;
	const withSec = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && secOf(m).length && inert(id) && okAcc(m) && m.priority === 0 && !m.callsMove; });
	const fiveMoves = only(['ceaselessedge', 'stoneaxe', 'rapidspin', 'mortalspin', 'sparklingaria']);
	const flinchers = withSec.filter(id => secOf(mv(id)).some(s => s.volatileStatus === 'flinch'));
	const physSec = withSec.filter(id => mv(id).category === 'Physical');
	const contactSec = physSec.filter(id => mv(id).flags.contact);
	const soundSec = withSec.filter(id => mv(id).flags.sound);
	const ghosts = real.filter(id => dex.species.get(id).types.includes('Ghost') && id !== 'mimikyu');
	const typeAttacks = (t) => pool.moves.filter(id => { const m = mv(id); return m.type === t && m.category !== 'Status' && okAcc(m) && inert(id) && m.priority === 0 && !m.callsMove; });
	const normalAttacks = pool.moves.filter(id => { const m = mv(id); return m.type === 'Normal' && m.category !== 'Status' && okAcc(m) && inert(id) && !m.callsMove; });
	const normalStatus = pool.moves.filter(id => { const m = mv(id); return m.type === 'Normal' && m.category === 'Status' && inert(id) && m.target !== 'self' && m.target !== 'allySide'; });
	const fightingAttacks = typeAttacks('Fighting');
	const biteMoves = pool.moves.filter(id => mv(id).flags.bite && mv(id).category !== 'Status' && okAcc(mv(id)));
	const contactAttacks = attacks.filter(id => mv(id).flags.contact);
	const punches = pool.moves.filter(id => mv(id).flags.punch && mv(id).category !== 'Status' && okAcc(mv(id)));
	const protects = only(['protect', 'spikyshield', 'banefulbunker']);
	const drains = only(['drainpunch', 'gigadrain', 'hornleech', 'drainingkiss', 'paraboliccharge', 'megadrain', 'absorb', 'leechlife']);
	const binders = only(['whirlpool', 'firespin', 'infestation', 'magmastorm']);
	const selfDrop = only(['closecombat', 'superpower', 'overheat', 'dracometeor', 'leafstorm', 'hammerarm', 'iciclecrash']);
	const lowAcc = pool.moves.filter(id => { const m = mv(id); return m.category !== 'Status' && m.accuracy !== true && m.accuracy <= 85 && m.accuracy >= 50 && inert(id) && m.priority === 0 && !m.callsMove; });
	const dtypes = (s) => dex.species.get(s.species).types;
	const script = (...steps) => { scenario.choices = [full(), ...steps]; };

	if (kind === 'sheer') {
		const v = int(10);
		duel(int(2) === 0);
		ab(H, 'sheerforce');
		const sm = () => pick(withSec.length ? withSec : attacks);
		const sf = () => (fiveMoves.length && int(3) === 0 ? pick(fiveMoves) : sm());
		set(H, sf(), sf(), sf(), sf());
		item(H, pick(itemsOnly(['', 'lifeorb', 'leftovers', 'shellbell'])));
		set(O, strikeAt(H), strike(), idle(), idle());
		if (v === 1) { item(O, 'ejectbutton'); put(H, pick(physSec.concat(withSec))); }
		else if (v === 2) { item(O, 'redcard'); }
		else if (v === 3) { item(O, 'keeberry'); put(H, pick(physSec.length ? physSec : withSec)); put(H, pick(physSec.length ? physSec : withSec)); }
		else if (v === 4) { ab(O, 'berserk'); item(O, ''); O.level = 25 + int(25); }
		else if (v === 5) { ab(O, 'pickpocket'); item(O, ''); item(H, pick(itemsOnly(['lifeorb', 'leftovers', 'shellbell']))); put(H, pick(contactSec.length ? contactSec : withSec)); put(H, pick(contactSec.length ? contactSec : withSec)); }
		else if (v === 6) { item(H, 'lifeorb'); }
		else if (v === 7) { item(H, 'throatspray'); put(H, pick(soundSec.length ? soundSec : sounds)); put(H, pick(soundSec.length ? soundSec : sounds)); }
		else if (v === 8) { ab(O, 'magician'); item(O, ''); item(H, pick(itemsOnly(['lifeorb', 'leftovers', 'shellbell']))); }
		else if (v === 9) { set(H, ...fiveMoves.concat([sm(), sm(), sm()]).slice(0, 4)); }
		script(...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'flinch') {
		const v = int(9);
		duel(int(2) === 0);
		const fl = () => (flinchers.length && int(2) === 0 ? pick(flinchers) : pick(withSec.concat(multi)));
		set(H, fl(), fl(), pick(multi), strike());
		const kr = pick(itemsOnly(['kingsrock', 'razorfang']));
		if (v === 0) ab(H, 'stench');
		else if (v === 1) item(H, kr);
		else if (v === 2) { ab(H, 'serenegrace'); item(H, kr); }
		else if (v === 3) { ab(H, 'sheerforce'); item(H, kr); }
		else if (v === 4) { ab(H, 'stench'); item(H, kr); }
		else if (v === 5) { ab(H, 'serenegrace'); }
		else if (v === 6) { ab(H, 'sheerforce'); item(H, 'razorfang'); }
		else if (v === 7) { ab(H, pick(['serenegrace', 'sheerforce'])); item(H, kr); put(H, 'fling'); }
		else { ab(H, 'stench'); put(H, 'fling'); item(H, kr); }
		set(O, strikeAt(H), strikeAt(H), idle(), idle());
		script(...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'skilllink') {
		const v = int(4);
		duel(int(2) === 0);
		ab(H, 'skilllink');
		if (v === 1) item(H, 'loadeddice');
		set(H, pick(multi25), pick(multiAcc.length ? multiAcc : multi25), pick(multi), pick(multi25));
		set(O, v === 2 && has('substitute') ? 'substitute' : idle(), idle(), strike(), idle());
		if (v === 3) item(O, 'focussash');
		steady(O, 100, 0); O.evs.hp = 252; O.evs.def = 252; O.evs.spd = 252;
		script(...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'scrappy') {
		const v = int(8);
		duel(int(2) === 0);
		ab(H, v < 4 ? 'scrappy' : 'mindseye');
		if (ghosts.length) species(O, pick(ghosts));
		if (v === 3 || v === 7) { species(O, 'mimikyu'); ab(O, 'disguise'); }
		const nf = normalAttacks.concat(fightingAttacks);
		set(H, pick(nf), pick(nf), pick(nf), v >= 4 ? pick(only(['sandattack', 'smokescreen', 'mudslap'])) || strike() : strike());
		set(O, strikeAt(H), v >= 4 ? pick(only(['sandattack', 'smokescreen', 'doubleteam', 'mudslap'])) || idle() : idle(), has('doubleteam') ? 'doubleteam' : idle(), strikeAt(H));
		if (v === 2) { ab(O, 'intimidate'); }
		if (v === 6) { ab(O, 'intimidate'); }
		script(...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 4)}`)));
	} else if (kind === 'orb') {
		const v = int(8);
		duel(int(2) === 0);
		item(H, 'adrenalineorb');
		set(H, strike(), idle(), strike(), idle());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		const b1 = benchO(1);
		steady(b1, 100, 0);
		set(b1, strike(), idle(), strike(), idle());
		if (v === 0) ab(O, 'intimidate');
		else if (v === 1) { ab(O, 'intimidate'); ab(H, 'clearbody'); }
		else if (v === 2) { ab(O, 'intimidate'); ab(H, pick(['innerfocus', 'scrappy'])); }
		else if (v === 3 || v === 5) {
			// Attack to -6 first (an Intimidate on a holder at -6 leaves boost.atk at 0), or Speed to +6; then the Intimidate comes in
			ab(b1, 'intimidate');
			set(O, has('charm') ? 'charm' : idle(), idle(), strike(), idle());
			if (v === 5) set(H, has('agility') ? 'agility' : idle(), has('rockpolish') ? 'rockpolish' : idle(), strike(), idle());
			script(hc(v === 5 ? 'move 1' : 'move 2', 'move 1'), hc(v === 5 ? 'move 2' : 'move 2', 'move 1'), hc(v === 5 ? 'move 1' : 'move 2', 'move 1'), hc('move 2', 'switch 2'), ...Array.from({ length: 5 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${1 + (k % 3)}`)));
			noteMoves();
			return scenario;
		}
		else if (v === 4) { ab(O, 'intimidate'); ab(H, 'contrary'); }
		else if (v === 6) { ab(b1, 'intimidate'); script(hc('move 2', 'move 1'), hc('move 2', 'switch 2'), hc('move 3', 'move 2'), hc('move 1', 'switch 2'), hc('move 3', 'move 1'), hc('move 1', 'move 1')); noteMoves(); return scenario; }
		else { ab(O, 'intimidate'); ab(H, 'mindseye'); }
		script(...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 3)}`)));
	} else if (kind === 'unseen') {
		const v = int(4);
		duel(int(2) === 0);
		ab(H, 'unseenfist');
		if (v === 1) item(H, 'punchingglove');
		const cm = contactAttacks.concat(punches);
		set(H, pick(cm), pick(cm), pick(v === 1 && punches.length ? punches : cm), strike());
		set(O, protects.length ? pick(protects) : idle(), protects.length ? pick(protects) : idle(), strikeAt(H), idle());
		script(...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${k % 3 === 2 ? 3 : 1 + (k % 2)}`)));
	} else if (kind === 'jaw') {
		duel(int(2) === 0);
		ab(H, 'strongjaw');
		set(H, pick(biteMoves.length ? biteMoves : attacks), pick(biteMoves.length ? biteMoves : attacks), pick(biteMoves.length ? biteMoves : attacks), strike());
		set(O, strikeAt(H), idle(), strike(), idle());
		script(...cycle(9, [1, 2, 3, 4], [1, 2, 3]));
	} else if (kind === 'typechange') {
		const v = int(8);
		duel(int(2) === 0);
		const which = v % 2 === 0 ? 'galvanize' : 'pixilate';
		ab(H, which);
		if (v === 1 || v === 4) item(H, 'normalgem');
		const weather = only(['raindance', 'sunnyday', 'sandstorm', 'snowscape', 'electricterrain', 'grassyterrain', 'mistyterrain', 'psychicterrain']);
		set(H, pick(normalAttacks), pick(normalAttacks), v >= 5 ? pick(only(['weatherball', 'terrainpulse'])) || pick(normalAttacks) : pick(normalStatus.length ? normalStatus : normalAttacks), pick(normalAttacks));
		if (v >= 5) put(H, weather.length ? pick(weather) : idle());
		set(O, strikeAt(H), strikeAt(H), idle(), idle());
		script(...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'typeitems') {
		const v = int(6);
		duel(int(2) === 0);
		const it = pick(itemsOnly(['absorbbulb', 'luminousmoss', 'cellbattery', 'snowball']));
		item(H, it || 'absorbbulb');
		const t = { absorbbulb: 'Water', luminousmoss: 'Water', cellbattery: 'Electric', snowball: 'Ice' }[it || 'absorbbulb'];
		const ta = typeAttacks(t);
		set(O, pick(ta.length ? ta : attacks), pick(ta.length ? ta : attacks), pick(ta.length ? ta : attacks), strikeAt(H));
		set(H, v === 1 && has('recycle') ? 'recycle' : idle(), has('fling') && v === 2 ? 'fling' : idle(), strike(), idle());
		if (v === 3) { ab(H, 'contrary'); }
		if (v === 4 && has('substitute')) set(H, 'substitute', idle(), strike(), idle());
		if (v === 5) { put(H, 'recycle'); }
		script(...Array.from({ length: 9 }, (_, k) => hc(`move ${k % 3 === 0 ? 1 : 2}`, `move ${1 + (k % 3)}`)));
	} else if (kind === 'blunder') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, 'blunderpolicy');
		if (v === 2) ab(H, 'contrary');
		set(H, pick(lowAcc.length ? lowAcc : attacks), pick(lowAcc.length ? lowAcc : attacks), pick(lowAcc.length ? lowAcc : attacks), pick(lowAcc.length ? lowAcc : attacks));
		set(O, has('doubleteam') ? 'doubleteam' : idle(), has('sandattack') ? 'sandattack' : idle(), strikeAt(H), idle());
		steady(O, 100, 0); O.evs.hp = 252; O.evs.def = 252; O.evs.spd = 252;
		script(hc('move 1', 'move 1'), ...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${k < 3 ? 1 : 1 + (k % 3)}`)));
	} else if (kind === 'roomservice') {
		const v = int(5);
		duel(int(2) === 0);
		item(H, 'roomservice');
		const tr = has('trickroom') ? 'trickroom' : idle();
		const b1 = benchH(1);
		steady(b1, 100, 0);
		if (v === 0) { set(H, strike(), idle(), strike(), idle()); set(O, tr, strikeAt(H), idle(), tr); script(hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 4'), ...cycle(6, [1, 2, 3], [1, 2, 3])); }
		else if (v === 1) { item(b1, 'roomservice'); item(H, ''); set(H, tr, strike(), idle(), strike()); set(b1, strike(), idle(), strike(), idle()); set(O, strikeAt(H), idle(), strikeAt(H), idle()); script(hc('move 1', 'move 2'), hc('switch 2', 'move 1'), ...cycle(8, [1, 2, 3], [1, 2, 3])); }
		else if (v === 2) { set(H, tr, strike(), idle(), strike()); set(O, strikeAt(H), idle(), strikeAt(H), idle()); script(hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 1', 'move 1'), ...cycle(7, [1, 2, 3], [1, 2, 3])); }
		else if (v === 3) { item(O, 'roomservice'); set(H, tr, strike(), idle(), strike()); set(O, strikeAt(H), idle(), strikeAt(H), idle()); script(hc('move 1', 'move 1'), hc('move 2', 'move 2'), ...cycle(8, [1, 2, 3], [1, 2, 3])); }
		else { set(H, strike(), idle(), strike(), idle()); set(O, tr, has('gravity') ? 'gravity' : idle(), strikeAt(H), tr); item(O, ''); script(hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 1', 'move 4'), hc('move 1', 'move 4'), ...cycle(6, [1, 2, 3], [1, 2, 3])); }
	} else if (kind === 'whiteherb') {
		const v = int(8);
		duel(int(2) === 0);
		item(H, 'whiteherb');
		const sd = pick(selfDrop.length ? selfDrop : attacks);
		set(H, v === 2 && has('shellsmash') ? 'shellsmash' : sd, strike(), has('trick') ? 'trick' : idle(), idle());
		set(O, strikeAt(H), has('charm') ? 'charm' : idle(), has('screech') ? 'screech' : idle(), has('growl') ? 'growl' : idle());
		const b1 = benchO(1);
		steady(b1, 100, 0);
		if (v === 0) { ab(O, 'intimidate'); ab(b1, 'intimidate'); set(b1, strike(), idle(), strike(), idle()); script(hc('move 2', 'move 1'), hc('move 2', 'switch 2'), hc('move 2', 'move 1'), hc('move 2', 'switch 2'), ...cycle(5, [1, 2], [1, 2, 3])); }
		else if (v === 1) { script(...cycle(9, [1, 1, 2], [1, 2, 3, 4])); }
		else if (v === 3) { script(hc('move 3', 'move 2'), hc('move 3', 'move 3'), hc('move 3', 'move 4'), ...cycle(6, [1, 2], [1, 2, 3, 4])); }
		else if (v === 4) { item(O, 'whiteherb'); item(H, ''); set(H, has('fling') ? 'fling' : idle(), strike(), idle(), idle()); set(O, has('fling') ? 'fling' : idle(), has('charm') ? 'charm' : idle(), has('screech') ? 'screech' : idle(), strikeAt(H)); script(hc('move 3', 'move 2'), hc('move 3', 'move 3'), hc('move 1', 'move 1'), hc('move 2', 'move 1'), ...cycle(6, [1, 2], [1, 2, 3, 4])); }
		else if (v === 5) { item(O, 'mirrorherb'); script(...cycle(9, [1, 1, 2], [1, 2, 3, 4])); }
		else if (v === 6) { item(H, ''); item(O, 'whiteherb'); set(H, has('trick') ? 'trick' : idle(), sd, strike(), idle()); script(hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), ...cycle(6, [1, 2, 3], [1, 2, 3, 4])); }
		else if (v === 7) { item(O, 'whiteherb'); script(...cycle(9, [1, 2], [1, 2, 3, 4])); }
		else { script(...cycle(9, [1, 2], [1, 2, 3, 4])); }
	} else if (kind === 'gem') {
		const v = int(6);
		duel(int(2) === 0);
		item(H, 'normalgem');
		set(H, pick(normalAttacks), pick(normalAttacks), v >= 4 ? pick(only(['explosion', 'selfdestruct'])) || strike() : pick(multi.concat(normalAttacks)), has('thief') ? 'thief' : strike());
		if (v === 1 && ghosts.length) species(O, pick(ghosts));
		set(O, v === 2 && has('protect') ? 'protect' : strikeAt(H), v === 3 && has('substitute') ? 'substitute' : idle(), strikeAt(H), idle());
		script(...Array.from({ length: 6 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'band') {
		const v = int(4);
		duel(int(2) === 0);
		item(H, 'focusband');
		H.level = 30 + int(30);
		set(H, strike(), has('doubleedge') ? 'doubleedge' : strike(), has('leechseed') ? 'leechseed' : idle(), has('substitute') ? 'substitute' : idle());
		set(O, pick(multi), strikeAt(H), v === 1 && has('toxic') ? 'toxic' : v === 2 && has('willowisp') ? 'willowisp' : has('leechseed') ? 'leechseed' : idle(), has('sandstorm') && v === 3 ? 'sandstorm' : idle());
		script(...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 4)}`)));
	} else if (kind === 'bigroot') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, 'bigroot');
		set(H, drains.length ? pick(drains) : strike(), has('leechseed') ? 'leechseed' : idle(), has('strengthsap') ? 'strengthsap' : idle(), drains.length ? pick(drains) : strike());
		set(O, strikeAt(H), v === 1 && has('leechseed') ? 'leechseed' : idle(), strikeAt(H), idle());
		script(hc('move 2', 'move 1'), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 3)}`)));
	} else if (kind === 'shellbell') {
		const v = int(4);
		duel(int(2) === 0);
		item(H, 'shellbell');
		set(H, pick(attacks), pick(multi), pick(drains.length ? drains : attacks), has('uturn') ? 'uturn' : strike());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		if (v === 1) item(O, 'redcard'); else if (v === 2) item(O, 'ejectbutton'); else if (v === 3) { item(O, 'sitrusberry'); }
		script(...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + (k % 2)}`)));
	} else if (kind === 'knot') {
		const v = int(4);
		duel(int(2) === 0);
		H.gender = 'M'; O.gender = v === 3 ? 'M' : 'F';
		item(H, 'destinyknot');
		if (v === 1) item(O, 'destinyknot');
		if (v === 2) { ab(O, 'cutecharm'); item(O, ''); }
		set(H, strike(), idle(), strike(), idle());
		if (v === 2) set(H, pick(contactAttacks), pick(contactAttacks), strike(), idle());
		set(O, has('attract') ? 'attract' : idle(), strikeAt(H), idle(), strikeAt(H));
		script(...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${k === 0 ? 1 : 1 + (k % 4)}`)));
	} else if (kind === 'binding') {
		const v = int(4);
		duel(true);
		item(H, v === 0 ? 'bindingband' : v === 1 ? 'gripclaw' : v === 2 ? pick(['bindingband', 'gripclaw']) : '');
		item(O, v === 3 ? pick(['bindingband', 'gripclaw']) : '');
		set(H, pick(binders), pick(binders), strike(), idle());
		set(O, pick(binders), strikeAt(H), idle(), idle());
		script(hc('move 1', 'move 1'), ...Array.from({ length: 10 }, (_, k) => hc(`move ${1 + ((k + 1) % 3)}`, `move ${1 + (k % 2)}`)));
	}
	noteMoves();
	return scenario;
}


// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
const bump = (k) => { if (tally) tally[k] = (tally[k] || 0) + 1; };
// every trigger the set must reach (docs/handlers.md, "10e findings"): a key that stays at 0 is named at the end
const REQUIRED = [
	'sheerforce.negated', 'sheerforce.lifeorb', 'sheerforce.throatspray', 'sheerforce.vsEjectButton', 'sheerforce.vsRedCard', 'sheerforce.vsKeeBerry', 'sheerforce.vsBerserk',
	'sheerforce.vsPickpocket', 'sheerforce.vsMagician', 'sheerforce.ceaselessedge', 'sheerforce.stoneaxe', 'sheerforce.rapidspin', 'sheerforce.mortalspin', 'sheerforce.sparklingaria',
	'sheerforce.withFlinchItem', 'sheerforce.flinchAfterDelete', 'serenegrace.doubled', 'serenegrace.withFlinchItem', 'serenegrace.flinchDoubled',
	'skilllink.fixed', 'skilllink.tripleaxel', 'skilllink.populationbomb', 'skilllink.loadeddice',
	'stench.added', 'stench.existingFlinch', 'kingsrock.added', 'razorfang.added', 'kingsrock.fling', 'razorfang.fling',
	'scrappy.vsGhost', 'scrappy.intimidateBlocked', 'scrappy.vsDisguise', 'mindseye.vsGhost', 'mindseye.evasionIgnored', 'mindseye.accuracyBlocked', 'mindseye.vsDisguise',
	'unseenfist.vsProtect', 'unseenfist.vsSpikyShield', 'unseenfist.vsBanefulBunker', 'unseenfist.withGlove', 'strongjaw.bite',
	'galvanize.boosted', 'pixilate.boosted', 'galvanize.weatherballExcluded', 'pixilate.weatherballExcluded', 'galvanize.status', 'normalgem.excludedByTypeChange',
	'use.absorbbulb', 'use.luminousmoss', 'use.cellbattery', 'use.snowball', 'use.adrenalineorb', 'orb.atkAtMinus6', 'orb.deletedAtk', 'orb.spe6', 'use.blunderpolicy',
	'use.roomservice', 'roomservice.SwitchIn', 'roomservice.PseudoWeatherChange', 'use.whiteherb', 'whiteherb.SwitchIn', 'whiteherb.AfterMove', 'whiteherb.fling', 'whiteherb.flingEffect', 'whiteherb.trick',
	'use.normalgem', 'gem.explosion', 'gem.multiHit',
	'focusband.rolls', 'focusband.lethalRolls', 'focusband.saved', 'focusband.residualRolls',
	'bigroot.drain', 'bigroot.leechseed', 'bigroot.strengthsap', 'shellbell.heal', 'shellbell.flagBlocked', 'shellbell.multiHit',
	'destinyknot.reflected', 'bindingband.bound', 'gripclaw.bound',
];

function install() {
	const useItem = Pokemon.prototype.useItem;
	Pokemon.prototype.useItem = function (...args) {
		const id = this.item, ev = this.battle.event && this.battle.event.id, am = this.battle.activeMove;
		const lowered = Object.values(this.boosts).some(v => v < 0);
		const r = useItem.apply(this, args);
		if (tally && r) {
			bump(`use.${id}`);
			if (id === 'roomservice' && ev) bump(`roomservice.${ev}`);
			if (id === 'whiteherb' && ev && lowered) bump(`whiteherb.${ev}`);
			if (id === 'whiteherb' && am && am.id === 'trick') bump('whiteherb.trick');
			if (id === 'normalgem' && am) {
				if (am.selfdestruct) bump('gem.explosion');
				if (am.multihit) bump('gem.multiHit');
			}
		}
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, ...rest) {
		const id = typeof status === 'string' ? status : status.id, fx = sourceEffect || this.battle.effect;
		const r = addVolatile.call(this, status, source, sourceEffect, ...rest);
		if (tally && r) {
			if (id === 'attract' && fx && fx.id === 'destinyknot') bump('destinyknot.reflected');
			if (id === 'partiallytrapped' && source) {
				if (source.item === 'bindingband') bump('bindingband.bound');
				if (source.item === 'gripclaw') bump('gripclaw.bound');
			}
		}
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		if (tally) {
			const [kind, , what, from] = args;
			if (kind === '-activate' && what === 'item: Focus Band') bump('focusband.saved');
			if (kind === '-heal' && typeof from === 'string' && from.includes('item: Shell Bell')) bump('shellbell.heal');
			if (kind === '-enditem' && typeof from === 'string' && from === '[from] move: Fling' && what === 'White Herb') bump('whiteherb.fling');
			if (kind === '-clearnegativeboost' && this.activeMove && this.activeMove.id === 'fling') bump('whiteherb.flingEffect');
		}
		return add.apply(this, args);
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		const tgt = Array.isArray(target) ? target[0] : target;
		if (tally && tgt) {
			if (eventid === 'Damage' && tgt.item === 'focusband') {
				bump('focusband.rolls');
				if (typeof relayVar === 'number' && relayVar >= tgt.hp && sourceEffect && sourceEffect.effectType === 'Move') bump('focusband.lethalRolls');
				if (sourceEffect && sourceEffect.effectType !== 'Move') bump('focusband.residualRolls');
			}
			if (eventid === 'TryHeal' && tgt.item === 'bigroot' && sourceEffect && ['drain', 'leechseed', 'strengthsap'].includes(sourceEffect.id)) bump(`bigroot.${sourceEffect.id}`);
			if (eventid === 'AfterMoveSecondarySelf' && tgt.item === 'shellbell' && tgt.forceSwitchFlag && sourceEffect && sourceEffect.totalDamage) bump('shellbell.flagBlocked');
			if (eventid === 'AfterBoost' && tgt.item === 'adrenalineorb' && sourceEffect && sourceEffect.name === 'Intimidate' && relayVar) {
				if (relayVar.atk === 0) bump('orb.atkAtMinus6');
				else if (relayVar.atk === undefined) bump('orb.deletedAtk');
				if (tgt.boosts.spe === 6) bump('orb.spe6');
			}
			if (eventid === 'TryBoost' && sourceEffect && sourceEffect.name === 'Intimidate' && tgt.ability === 'scrappy' && relayVar && relayVar.atk) bump('scrappy.intimidateBlocked');
			if (eventid === 'TryBoost' && tgt.ability === 'mindseye' && relayVar && relayVar.accuracy < 0 && source !== tgt) bump('mindseye.accuracyBlocked');
			if (eventid === 'BasePower' && sourceEffect && sourceEffect.typeChangerBoosted) {
				if (tgt.ability === 'galvanize') { bump('galvanize.boosted'); if (sourceEffect.id === 'weatherball') bump('galvanize.weatherball'); }
				if (tgt.ability === 'pixilate') { bump('pixilate.boosted'); if (sourceEffect.id === 'weatherball') bump('pixilate.weatherball'); }
			}
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const hitLoop = BattleActions.prototype.hitStepMoveHitLoop;
	BattleActions.prototype.hitStepMoveHitLoop = function (targets, pokemon, move) {
		if (tally) {
			const tg = targets[0];
			const dexMove = dex.moves.get(move.id);
			const dexFlinch = (dexMove.secondaries || []).some(s => s.volatileStatus === 'flinch');
			const ab = pokemon.ability, it = pokemon.item;
			if (move.hasSheerForce && ab === 'sheerforce') {
				bump('sheerforce.negated');
				if (it === 'lifeorb') bump('sheerforce.lifeorb');
				if (it === 'throatspray' && move.flags.sound) bump('sheerforce.throatspray');
				if (['ceaselessedge', 'stoneaxe', 'rapidspin', 'mortalspin', 'sparklingaria'].includes(move.id)) bump(`sheerforce.${move.id}`);
				if (tg) {
					if (tg.item === 'ejectbutton') bump('sheerforce.vsEjectButton');
					if (tg.item === 'redcard') bump('sheerforce.vsRedCard');
					if (tg.item === 'keeberry') bump('sheerforce.vsKeeBerry');
					if (tg.ability === 'berserk') bump('sheerforce.vsBerserk');
					if (tg.ability === 'pickpocket' && move.flags.contact) bump('sheerforce.vsPickpocket');
					if (tg.ability === 'magician') bump('sheerforce.vsMagician');
				}
			}
			// Sheer Force deletes the move's secondaries, and a Stench or King's Rock flinch is added after it (priority -1 against 0)
			if (ab === 'sheerforce' && (it === 'kingsrock' || it === 'razorfang') && dexMove.category !== 'Status') bump('sheerforce.withFlinchItem');
			if (ab === 'sheerforce' && move.hasSheerForce && move.secondaries && move.secondaries.some(s => s.volatileStatus === 'flinch')) bump('sheerforce.flinchAfterDelete');
			if (ab === 'serenegrace' && move.secondaries && dexMove.category !== 'Status') {
				bump('serenegrace.doubled');
				if (it === 'kingsrock' || it === 'razorfang') bump('serenegrace.withFlinchItem');
				if (move.secondaries.some(s => s.volatileStatus === 'flinch' && s.chance === 20)) bump('serenegrace.flinchDoubled');
			}
			if (ab === 'skilllink' && Array.isArray(dexMove.multihit) && typeof move.multihit === 'number') bump('skilllink.fixed');
			if (ab === 'skilllink' && move.id === 'tripleaxel' && !move.multiaccuracy) bump('skilllink.tripleaxel');
			if (ab === 'skilllink' && move.id === 'populationbomb' && !move.multiaccuracy) bump('skilllink.populationbomb');
			if (ab === 'skilllink' && it === 'loadeddice' && typeof move.multihit === 'number') bump('skilllink.loadeddice');
			if (ab === 'stench' && dexMove.category !== 'Status') bump(dexFlinch ? 'stench.existingFlinch' : 'stench.added');
			if (it === 'kingsrock' && dexMove.category !== 'Status' && ab !== 'stench') bump('kingsrock.added');
			if (it === 'razorfang' && dexMove.category !== 'Status' && ab !== 'stench') bump('razorfang.added');
			if (move.id === 'fling' && move.secondaries && move.secondaries.some(s => s.volatileStatus === 'flinch')) bump(`${it === 'razorfang' ? 'razorfang' : 'kingsrock'}.fling`);
			if ((ab === 'scrappy' || ab === 'mindseye') && tg && typeof move.ignoreImmunity === 'object' && ['Normal', 'Fighting'].includes(move.type) && tg.hasType('Ghost')) {
				bump(`${ab}.vsGhost`);
			}
			if ((ab === 'scrappy' || ab === 'mindseye') && tg && typeof move.ignoreImmunity === 'object' && ['Normal', 'Fighting'].includes(move.type) && tg.species.id.startsWith('mimikyu')) bump(`${ab}.vsDisguise`);
			if (ab === 'mindseye' && tg && tg.boosts.evasion > 0 && move.accuracy !== true) bump('mindseye.evasionIgnored');
			if (ab === 'strongjaw' && move.flags.bite) bump('strongjaw.bite');
			if (it === 'normalgem' && (ab === 'galvanize' || ab === 'pixilate') && dexMove.type === 'Normal' && move.typeChangerBoosted) bump('normalgem.excludedByTypeChange');
			if (it === 'shellbell' && dexMove.multihit) bump('shellbell.multiHit');
			// Weather Ball and Terrain Pulse are on the type changers' exclusion list: a Normal one keeps its type
			if ((ab === 'galvanize' || ab === 'pixilate') && ['weatherball', 'terrainpulse'].includes(move.id) && move.type === 'Normal' && !move.typeChangerBoosted) bump(`${ab}.weatherballExcluded`);
		}
		return hitLoop.call(this, targets, pokemon, move);
	};
	const tryHit = BattleActions.prototype.hitStepTryHitEvent;
	BattleActions.prototype.hitStepTryHitEvent = function (targets, pokemon, move) {
		if (tally && pokemon.ability === 'unseenfist' && pokemon.item === 'punchingglove' && dex.moves.get(move.id).flags.punch && move.flags.protect) {
			// the glove (priority 1) took the contact flag first, so Unseen Fist has nothing to remove and the protect flag stays
			const tg = targets[0];
			if (tg && (tg.volatiles.protect || tg.volatiles.spikyshield || tg.volatiles.banefulbunker)) bump('unseenfist.withGlove');
		}
		if (tally && pokemon.ability === 'unseenfist' && move.flags.contact && !move.flags.protect) {
			const tg = targets[0];
			if (tg && tg.volatiles.protect) bump('unseenfist.vsProtect');
			if (tg && tg.volatiles.spikyshield) bump('unseenfist.vsSpikyShield');
			if (tg && tg.volatiles.banefulbunker) bump('unseenfist.vsBanefulBunker');
		}
		return tryHit.call(this, targets, pokemon, move);
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		if (tally) {
			const id = typeof move === 'string' ? move : move.id;
			const dexMove = dex.moves.get(id);
			if ((pokemon.ability === 'galvanize' || pokemon.ability === 'pixilate') && dexMove.type === 'Normal' && dexMove.category === 'Status') bump(`${pokemon.ability}.status`);
		}
		return useMove.call(this, move, pokemon, options);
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
		const before = JSON.stringify(tally);
		commits = 0;
		try {
			return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10E_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		console.error('usage: node gen-slice10e.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10e-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = {};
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
			if (process.env.SLICE10E_VERBOSE) console.error(`seed ${seed} (${kind}): script dropped: ${result.dropped}`);
		}
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10e-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10e seeds, ${written} traces written (${scripted} scripted, ${dropped} scripts dropped), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	console.error(`  dropped by kind: ${JSON.stringify(kindDropped)}`);
	const keys = Object.keys(tally).sort();
	console.error(`  tally: ${keys.map(k => `${k}=${tally[k]}`).join(' ')}`);
	const zeros = REQUIRED.filter(k => !tally[k]);
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
