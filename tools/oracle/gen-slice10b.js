#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10b" (items, the 20 species and Multitype) and records each on Showdown.
//
// Slice 10b adds 112 items, the ability Multitype and 19 species (the Arceus formes, the Origin formes, Ogerpon-Hearthflame; Shaymin-Sky is 10i's). About 12% of the
// battles are plain random play with the new items sprinkled on the sets; the rest are scripted openings of one kind each (a pair of choices per decision point; the
// random policy takes over when the script ends; a choice Showdown rejects is repaired, as in gen-slice9j.js):
//   plates      every plate on a holder that uses a move of its type, with Trick, Knock Off, Thief and Fling on it (an Arceus refuses to lose or take one)
//   arceus      an Arceus forme with Multitype, with its own plate, another plate, none and a Normal or another ability; Roost, Terastallization, foes of every type
//   origin      Dialga, Palkia and Giratina (base and Origin formes) with each orb and crystal and with none; Trick, Knock Off and Thief on them
//   mask        Ogerpon-Hearthflame with its mask (and the Tera forme)
//   rusted      Zacian and Zamazenta with the Rusted Sword and Shield (the forme change at the start of the battle), with and without Iron Head
//   speed       the six power items and Lagging Tail against Trick Room, priority moves and a speed tie
//   bulk        Eviolite on a species that can evolve, Muscle Band, Razor Claw, Bright Powder, Zoom Lens
//   ironball    Iron Ball and Ring Target on Flying, Ghost and Levitate holders against Ground, Normal and Fighting moves, and Smack Down; Disguise under Ring Target
//   weight      Float Stone against Low Kick, Grass Knot and Heavy Slam
//   umbrella    Utility Umbrella with sun and rain (moves and abilities), Protosynthesis, Solar Beam, Trick and Knock Off on the umbrella
//   pads        Protective Pads against Rocky Helmet, Rough Skin, Static, Flame Body, Gooey, Cute Charm, Sticky Barb and Spiky Shield
//   goggles     Safety Goggles against sandstorm and the powder moves, next to Overcoat
//   shell       Shed Shell under the binding moves, with a switch chosen while bound
//   shield      Ability Shield against Skill Swap, Worry Seed, Neutralizing Gas and Mold Breaker moves
//   fling       Fling, Knock Off, Thief and Trick with the data items (and Flower Sweet's power 0)
//
// Usage: node gen-slice10b.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10b-<seed>.json and slice10b-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr;
// it is computed by wrapping Showdown's own methods and item handlers (observation only).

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

// The entries this phase accepts
const PLATES = ['dracoplate', 'dreadplate', 'fistplate', 'flameplate', 'icicleplate', 'insectplate', 'ironplate', 'meadowplate', 'mindplate', 'pixieplate', 'skyplate',
	'spookyplate', 'stoneplate', 'toxicplate', 'zapplate'];
const OLD_PLATES = ['earthplate', 'splashplate'];
const ORBS = ['adamantorb', 'lustrousorb', 'griseousorb', 'adamantcrystal', 'lustrousglobe', 'griseouscore'];
const POWER = ['poweranklet', 'powerband', 'powerbelt', 'powerbracer', 'powerlens', 'powerweight'];
const DATA = ['auspiciousarmor', 'maliciousarmor', 'galaricacuff', 'galaricawreath', 'bottlecap', 'goldbottlecap', 'bignugget', 'rarebone', 'prettyfeather', 'chippedpot',
	'crackedpot', 'masterpieceteacup', 'unremarkableteacup', 'dawnstone', 'duskstone', 'shinystone', 'ovalstone', 'firestone', 'icestone', 'leafstone', 'moonstone',
	'sunstone', 'thunderstone', 'waterstone', 'dragonscale', 'dubiousdisc', 'electirizer', 'magmarizer', 'protector', 'reapercloth', 'upgrade', 'prismscale', 'sweetapple',
	'syrupyapple', 'tartapple', 'berrysweet', 'cloversweet', 'lovesweet', 'ribbonsweet', 'starsweet', 'strawberrysweet', 'flowersweet', 'metalalloy',
	'beastball', 'diveball', 'dreamball', 'duskball', 'fastball', 'friendball', 'greatball', 'healball', 'heavyball', 'levelball', 'loveball', 'lureball', 'luxuryball',
	'masterball', 'moonball', 'nestball', 'netball', 'pokeball', 'premierball', 'quickball', 'repeatball', 'safariball', 'sportball', 'timerball', 'ultraball'];
const MISC = ['abilityshield', 'brightpowder', 'eviolite', 'floatstone', 'hearthflamemask', 'ironball', 'laggingtail', 'muscleband', 'protectivepads', 'razorclaw',
	'ringtarget', 'rustedshield', 'rustedsword', 'safetygoggles', 'shedshell', 'utilityumbrella', 'zoomlens'];
const NEW_ITEMS = [...PLATES, ...ORBS, ...POWER, ...DATA, ...MISC];

let lastKind = 'random';
const ZACIAN = process.env.SLICE10B_ZACIAN === '1';
const teamItems = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100002);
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
	const ofType = (t, list) => (list || attacks).filter(id => mv(id).type === t);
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
	const typesOf = (id) => dex.species.get(id).types;

	// every team gets some of the new items; one per team is chosen so that the 1500 seeds cover the whole list
	const newItems = itemsOnly(NEW_ITEMS);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 35) item(s, pick(newItems));
	}
	scenario.teams[int(2)][int(6)].item = itemName(newItems[seed % newItems.length]);
	const KIT = only(['trick', 'knockoff', 'thief', 'fling', 'bugbite', 'smackdown', 'roost', 'whirlpool', 'firespin', 'sandstorm', 'sunnyday', 'raindance', 'stunspore',
		'poisonpowder', 'skillswap', 'worryseed', 'lowkick', 'grassknot', 'heavyslam', 'trickroom', 'quickattack', 'earthquake', 'recycle', 'substitute', 'protect']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 40) put(s, pick(KIT));
	}
	const kinds = [
		['random', 12], ['plates', 9], ['arceus', 14], ['origin', 8], ['mask', 3], ['rusted', 6], ['speed', 6], ['bulk', 6], ['ironball', 7], ['weight', 3], ['umbrella', 6],
		['pads', 5], ['goggles', 4], ['shell', 3], ['shield', 5], ['fling', 8],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	const noteItems = () => {
		for (const side of [0, 1]) for (const s of scenario.teams[side]) {
			if (!ZACIAN && s.species === 'Zacian' && s.item === 'Rusted Sword') s.item = '';
			// the forme change turns Iron Head into the Behemoth move: a set that already has it would hold the slot twice (team acceptance refuses duplicates)
			if (['Zacian', 'Zamazenta'].includes(s.species) && ['Rusted Sword', 'Rusted Shield'].includes(s.item) && s.moves.some(m => m.startsWith('behemoth'))) {
				s.moves = s.moves.map(m => m.startsWith('behemoth') ? (has('tackle') ? 'tackle' : 'protect') : m);
				s.moves = [...new Set(s.moves)];
				while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m) && !m.startsWith('behemoth')) s.moves.push(m); }
			}
			teamItems.add(s.item);
		}
	};
	if (kind === 'random') { noteItems(); return scenario; }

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
	// H is faster when hFast
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const strike = () => pick(mild);
	const hits = (id, s) => dex.getImmunity(mv(id).type, typesOf(dex.species.get(s.species).id));
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 10 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const script = (n, lead) => [full(), ...(lead || []), ...cycle(n, [1, 2, 3, 4], [1, 2, 3, 4])];
	const taker = () => pick(only(['trick', 'knockoff', 'thief', 'switcheroo']));
	const exact = (s, id) => { const sid = dex.species.get(id).id; if (hasSp(sid)) s.species = dex.species.get(id).name; };

	if (kind === 'plates') {
		const v = int(4);
		const plate = pick(itemsOnly(PLATES.concat(OLD_PLATES)));
		const t = dex.items.get(plate).onPlate;
		duel(int(2) === 0);
		item(H, plate);
		const m1 = ofType(t);
		set(H, m1.length ? pick(m1) : strike(), strike(), idle(), strike());
		if (v === 0) set(O, taker(), strikeAt(H), taker(), strikeAt(H));
		else if (v === 1) { item(O, ''); set(O, has('fling') ? 'fling' : strike(), strikeAt(H), taker(), strikeAt(H)); item(O, plate === 'earthplate' ? 'splashplate' : pick(itemsOnly(PLATES))); }
		else set(O, strikeAt(H), strikeAt(H), taker(), idle());
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 2)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'arceus') {
		const v = int(8);
		duel(int(2) === 0);
		const forms = ['arceus', 'arceusbug', 'arceusdark', 'arceusdragon', 'arceuselectric', 'arceusfairy', 'arceusfighting', 'arceusfire', 'arceusflying', 'arceusghost',
			'arceusgrass', 'arceusground', 'arceusice', 'arceuspoison', 'arceuspsychic', 'arceusrock', 'arceussteel', 'arceuswater'];
		const f = forms[(seed + int(3)) % forms.length];
		const t = f === 'arceus' ? 'Normal' : dex.species.get(f).types[0];
		const own = PLATES.concat(OLD_PLATES).find(p => dex.items.get(p).onPlate === t);
		exact(H, f);
		ab(H, 'multitype');
		if (v === 0 || v === 1 || v === 2) item(H, own || '');
		else if (v === 3) item(H, pick(itemsOnly(PLATES.concat(OLD_PLATES))));
		else if (v === 4) item(H, '');
		else if (v === 5) { item(H, own || ''); ab(H, pick(['pressure', 'noability', 'levitate'])); } // another ability: the pokedex type stands
		else if (v === 6) { item(H, pick(itemsOnly(PLATES))); species(H, pick(real.filter(id => !id.startsWith('arceus')))); ab(H, 'multitype'); } // Multitype on a non-Arceus
		else item(H, pick(itemsOnly(PLATES.concat(OLD_PLATES))));
		const plateT = H.item ? dex.items.get(H.item).onPlate : undefined;
		const stab = ofType(plateT || 'Normal');
		set(H, stab.length ? pick(stab) : strike(), has('roost') ? 'roost' : strike(), stab.length ? pick(stab) : strike(), strike());
		if (v === 2) set(O, taker(), taker(), strikeAt(H), strikeAt(H));
		else set(O, strikeAt(H), strikeAt(H), strikeAt(H), strikeAt(H));
		// every attacking type against the holder, so that its typing (a plate's type, or Normal) is read
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(teraMaybe(`move ${1 + (k % 4)}`), `move ${1 + (k % 4)}`))];
	} else if (kind === 'origin') {
		const v = int(6);
		duel(int(2) === 0);
		const [base, origin, orb, crystal] = pick([
			['dialga', 'dialgaorigin', 'adamantorb', 'adamantcrystal'], ['palkia', 'palkiaorigin', 'lustrousorb', 'lustrousglobe'], ['giratina', 'giratinaorigin', 'griseousorb', 'griseouscore']]);
		const types = { dialga: ['Steel', 'Dragon'], palkia: ['Water', 'Dragon'], giratina: ['Ghost', 'Dragon'] }[base];
		if (v === 0) { exact(H, base); item(H, orb); }
		else if (v === 1) { exact(H, origin); item(H, crystal); }
		else if (v === 2) { exact(H, base); item(H, crystal); }
		else if (v === 3) { exact(H, origin); item(H, orb); }
		else if (v === 4) { exact(H, origin); item(H, ''); }
		else { exact(H, base); item(H, orb); }
		ab(H, pick(['pressure', 'noability', 'levitate']));
		const boosted = types.flatMap(t => ofType(t));
		set(H, boosted.length ? pick(boosted) : strike(), boosted.length ? pick(boosted) : strike(), strike(), idle());
		if (v >= 2) set(O, taker(), strikeAt(H), taker(), strikeAt(H)); else set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		if (v === 5) { item(O, pick([orb, crystal])); exact(O, pick(real.filter(id => !['dialga', 'palkia', 'giratina'].some(p => id.startsWith(p))))); set(O, taker(), taker(), strike(), idle()); }
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'mask') {
		duel(int(2) === 0);
		exact(H, 'ogerponhearthflame');
		item(H, 'hearthflamemask');
		ab(H, pick(['moldbreaker', 'embodyaspecthearthflame', 'noability']));
		set(H, has('ivycudgel') ? 'ivycudgel' : strike(), strike(), pick(only(['knockoff', 'trick', 'fling'])), strike());
		set(O, taker(), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(teraMaybe(`move ${1 + (k % 4)}`), `move ${1 + (k % 3)}`))];
	} else if (kind === 'rusted') {
		const v = int(6);
		duel(int(2) === 0);
		// Zamazenta's crowned forme has Dauntless Shield (accepted). Zacian's Intrepid Sword is 10i's: a Zacian holding the Rusted Sword is exact only once that ability
		// exists (its Start boost), so such a team is built only with SLICE10B_ZACIAN=1; the sword otherwise goes on a Pokemon of another species (no forme change)
		const zacian = ZACIAN && v % 2 === 0;
		if (v < 4 || zacian) {
			exact(H, zacian ? 'zacian' : 'zamazenta');
			item(H, zacian ? 'rustedsword' : 'rustedshield');
		} else {
			item(H, v === 4 ? 'rustedsword' : 'rustedshield');
			exact(H, v === 4 ? 'zamazenta' : 'zacian');
		}
		const ih = has('ironhead') && v !== 1;
		set(H, ih ? 'ironhead' : strike(), strike(), idle(), strike());
		if (v === 3 || v === 5) set(O, taker(), taker(), strikeAt(H), idle()); else set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (v === 2) { const s2 = benchH(1); exact(s2, 'zamazenta'); item(s2, 'rustedshield'); set(s2, has('ironhead') ? 'ironhead' : strike(), strike(), idle(), strike()); }
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'speed') {
		const v = int(4);
		duel(int(2) === 0);
		const it = v === 3 ? 'laggingtail' : pick(POWER);
		item(H, it);
		if (v === 2) { item(O, pick(POWER)); species(O, H.species); O.level = H.level; Object.assign(O, { evs: H.evs, ivs: H.ivs, nature: H.nature }); } // a tie, then a drawn order
		set(H, strike(), has('quickattack') ? 'quickattack' : strike(), has('trickroom') ? 'trickroom' : idle(), strike());
		set(O, strikeAt(H), has('quickattack') ? 'quickattack' : strikeAt(H), has('trickroom') ? 'trickroom' : idle(), has('extremespeed') ? 'extremespeed' : strikeAt(H));
		scenario.choices = script(9);
	} else if (kind === 'bulk') {
		const v = int(6);
		duel(int(2) === 0);
		const nfe = real.filter(id => dex.species.get(id).nfe);
		const it = ['eviolite', 'muscleband', 'razorclaw', 'brightpowder', 'zoomlens', 'eviolite'][v];
		item(H, it);
		if (v === 0 || v === 5) exact(H, pick(nfe));
		if (v === 3) { item(O, ''); set(O, strikeAt(H), strikeAt(H), strikeAt(H), strikeAt(H)); }
		const inacc = pool.moves.filter(id => mv(id).category !== 'Status' && typeof mv(id).accuracy === 'number' && mv(id).accuracy < 100 && mv(id).accuracy >= 70 && plainAttack({ ...mv(id), accuracy: 100 }) && inert(id));
		set(H, v === 4 || v === 3 ? pick(inacc.length ? inacc : attacks) : strike(), pick(inacc.length ? inacc : attacks), strike(), idle());
		set(O, v === 3 ? pick(inacc.length ? inacc : attacks) : strikeAt(H), pick(inacc.length ? inacc : attacks), strikeAt(H), idle());
		scenario.choices = script(10);
	} else if (kind === 'ironball') {
		const v = int(8);
		duel(int(2) === 0);
		const flyers = real.filter(id => typesOf(id).includes('Flying'));
		const flyElec = real.filter(id => typesOf(id).includes('Flying') && (typesOf(id).includes('Electric') || typesOf(id).includes('Grass') || typesOf(id).includes('Rock') || typesOf(id).includes('Fire')));
		const ghosts = real.filter(id => typesOf(id).includes('Ghost'));
		const ground = ['earthquake', 'earthpower', 'bulldoze', 'drillrun', 'highhorsepower', 'headlongrush', 'stompingtantrum', 'scorchingsands'].filter(has);
		if (v <= 2) { item(H, 'ironball'); exact(H, pick(v === 2 && flyElec.length ? flyElec : flyers)); }
		else if (v === 3) { item(H, 'ironball'); ab(H, 'levitate'); }
		else if (v === 4) { item(H, 'ringtarget'); exact(H, pick(flyers)); }
		else if (v === 5) { item(H, 'ringtarget'); exact(H, pick(ghosts)); }
		else if (v === 6) { item(H, 'ringtarget'); species(H, 'mimikyu'); ab(H, 'disguise'); }
		else { item(H, 'ringtarget'); species(H, 'dunsparce'); ab(H, 'noability'); }
		const normal = ofType('Normal').concat(ofType('Fighting'));
		set(H, strike(), idle(), strike(), has('roost') ? 'roost' : idle());
		set(O, ground.length ? pick(ground) : strikeAt(H), v >= 5 && normal.length ? pick(normal) : (has('smackdown') ? 'smackdown' : strike()), ground.length ? pick(ground) : strike(), v >= 4 && normal.length ? pick(normal) : strike());
		if (v === 1 || v === 3) { set(O, ground.length ? pick(ground) : strike(), has('smackdown') ? 'smackdown' : strike(), ground.length ? pick(ground) : strike(), strike()); }
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${1 + (k % 2)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'weight') {
		duel(int(2) === 0);
		item(H, 'floatstone');
		set(H, strike(), idle(), strike(), idle());
		set(O, pick(only(['lowkick', 'grassknot', 'heavyslam'])), pick(only(['lowkick', 'grassknot', 'heavyslam'])), pick(only(['lowkick', 'grassknot', 'heavyslam'])), strike());
		if (int(2) === 0) { item(O, ''); item(H, 'floatstone'); }
		const heavy = real.filter(id => dex.species.get(id).weightkg >= 100);
		if (int(2) === 0 && heavy.length) exact(H, pick(heavy));
		scenario.choices = script(8);
	} else if (kind === 'umbrella') {
		const v = int(6);
		duel(int(2) === 0);
		item(H, 'utilityumbrella');
		const sun = ['sunnyday'].filter(has), rain = ['raindance'].filter(has);
		if (v === 0) { set(O, pick(sun.length ? sun : [idle()]), strikeAt(H), strikeAt(H), idle()); set(H, strike(), pick(only(['flamethrower', 'surf', 'solarbeam'])), strike(), idle()); }
		else if (v === 1) { ab(O, pick(['drought', 'drizzle'])); set(H, pick(only(['flamethrower', 'surf', 'hydropump', 'solarbeam'])), strike(), idle(), strike()); set(O, strikeAt(H), strikeAt(H), idle(), idle()); }
		else if (v === 2) { ab(H, 'protosynthesis'); exact(H, pick(['greattusk', 'screamtail', 'fluttermane', 'roaringmoon'].filter(hasSp).concat(['fluttermane']))); set(O, pick(sun.length ? sun : [idle()]), strikeAt(H), has('raindance') ? 'raindance' : idle(), strikeAt(H)); set(H, strike(), strike(), strike(), idle()); }
		else if (v === 3) { set(O, pick(sun.length ? sun : [idle()]), taker(), strikeAt(H), strikeAt(H)); set(H, pick(only(['flamethrower', 'surf', 'solarbeam'])), strike(), strike(), idle()); }
		else if (v === 4) { ab(H, pick(['swiftswim', 'chlorophyll', 'sandrush', 'slushrush', 'solarpower'].filter(hasAb))); set(O, pick(rain.concat(sun).length ? rain.concat(sun) : [idle()]), pick(rain.concat(sun).length ? rain.concat(sun) : [idle()]), strikeAt(H), strikeAt(H)); set(H, strike(), strike(), strike(), idle()); }
		else { ab(O, pick(['drought', 'drizzle', 'sandstream', 'snowwarning'])); ab(H, pick(['hydration', 'waterabsorb', 'leafguard', 'flashfire'].filter(hasAb))); set(H, strike(), strike(), idle(), idle()); set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle()); }
		scenario.choices = script(9, [hc('move 2', 'move 1')]);
	} else if (kind === 'pads') {
		const v = int(7);
		duel(int(2) === 0);
		item(H, 'protectivepads');
		const contact = pool.moves.filter(id => mv(id).flags.contact && mv(id).category !== 'Status' && plainAttack(mv(id)));
		const reactor = ['rockyhelmet', 'rockyhelmet', 'stickybarb', 'rockyhelmet', 'rockyhelmet', 'rockyhelmet', 'rockyhelmet'][v];
		if (v < 3) item(O, reactor); else item(O, '');
		if (v === 3) ab(O, 'roughskin'); else if (v === 4) ab(O, 'static'); else if (v === 5) ab(O, pick(['flamebody', 'gooey', 'cutecharm'].filter(hasAb))); else if (v === 6) ab(O, 'roughskin');
		set(H, pick(contact.length ? contact : attacks), pick(contact.length ? contact : attacks), pick(contact.length ? contact : attacks), strike());
		set(O, has('spikyshield') ? 'spikyshield' : has('protect') ? 'protect' : idle(), strikeAt(H), strikeAt(H), idle());
		if (v === 6) item(O, '');
		scenario.choices = script(9, [hc('move 1', 'move 1')]);
	} else if (kind === 'goggles') {
		const v = int(4);
		duel(int(2) === 0);
		item(H, 'safetygoggles');
		const powder = only(['stunspore', 'poisonpowder']);
		if (v === 0) { ab(O, 'sandstream'); set(O, strikeAt(H), idle(), strikeAt(H), idle()); }
		else if (v === 1) set(O, powder.length ? pick(powder) : idle(), powder.length ? pick(powder) : idle(), strikeAt(H), idle());
		else if (v === 2) { item(H, ''); ab(H, 'overcoat'); set(O, has('sandstorm') ? 'sandstorm' : idle(), powder.length ? pick(powder) : idle(), strikeAt(H), idle()); item(O, 'safetygoggles'); }
		else set(O, has('sandstorm') ? 'sandstorm' : idle(), powder.length ? pick(powder) : idle(), strikeAt(H), strikeAt(H));
		if (v !== 2) set(H, strike(), strike(), idle(), strike());
		else set(H, strike(), powder.length ? pick(powder) : strike(), strike(), idle());
		scenario.choices = script(9);
	} else if (kind === 'shell') {
		const v = int(3);
		duel(int(2) === 0);
		item(H, 'shedshell');
		const bind = pick(only(['whirlpool', 'firespin', 'infestation', 'magmastorm']));
		set(O, bind, strikeAt(H), idle(), strikeAt(H));
		set(H, strike(), idle(), strike(), idle());
		if (v === 0) scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('move 1', 'move 2'), hc('switch 2', 'move 2'), ...cycle(5, [1, 2], [1, 2, 3])];
		else if (v === 1) { item(H, ''); scenario.choices = [full(), hc('move 1', 'move 1'), hc('switch 2', 'move 2'), hc('move 1', 'move 2'), ...cycle(5, [1, 2], [1, 2, 3])]; }
		else scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('switch 2', 'move 2'), hc('switch 2', 'move 3'), ...cycle(5, [1, 2], [1, 2, 3])];
	} else if (kind === 'shield') {
		const v = int(5);
		duel(int(2) === 0);
		item(H, 'abilityshield');
		if (v === 0) { ab(O, 'neutralizinggas'); ab(H, pick(['levitate', 'disguise', 'sturdy', 'multiscale', 'intimidate'].filter(hasAb))); set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H)); }
		else if (v === 1) { ab(H, pick(['levitate', 'sturdy', 'multiscale', 'sapsipper', 'waterabsorb'].filter(hasAb))); set(O, has('skillswap') ? 'skillswap' : idle(), has('worryseed') ? 'worryseed' : idle(), strikeAt(H), strikeAt(H)); }
		else if (v === 2) { ab(O, 'moldbreaker'); ab(H, pick(['levitate', 'sturdy', 'multiscale', 'sapsipper', 'waterabsorb'].filter(hasAb))); set(O, pick(only(['earthquake', 'surf', 'thunderbolt'])), pick(only(['earthquake', 'surf', 'thunderbolt'])), strikeAt(H), strikeAt(H)); }
		else if (v === 3) { ab(H, 'neutralizinggas'); set(H, strike(), idle(), strike(), idle()); set(O, strikeAt(H), has('skillswap') ? 'skillswap' : idle(), strikeAt(H), idle()); }
		else { item(O, 'abilityshield'); ab(O, 'neutralizinggas'); ab(H, 'levitate'); set(O, strikeAt(H), idle(), strikeAt(H), idle()); }
		if (v !== 3) set(H, strike(), has('skillswap') ? 'skillswap' : idle(), strike(), idle());
		scenario.choices = script(9, [hc('move 2', 'move 1')]);
	} else if (kind === 'fling') {
		const v = int(4);
		duel(int(2) === 0);
		const it = v === 3 ? 'flowersweet' : pick(itemsOnly(DATA.concat(MISC, POWER, ORBS, PLATES)));
		item(H, it);
		item(O, pick(itemsOnly(DATA.concat(MISC))));
		set(H, 'fling', strike(), idle(), strike());
		set(O, taker(), strikeAt(H), taker(), idle());
		scenario.choices = script(9, [hc('move 1', 'move 1')]);
	}
	noteItems();
	return scenario;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods and item handlers (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return { items: {}, multitype: { typed: 0, plateless: 0, mismatch: 0, otherAbility: 0, nonArceus: 0 }, rusted: { crowned: 0, ironHeadSwapped: 0 },
		ironBall: { effectiveness0: 0, grounded: 0, smackDown: 0 }, ringTarget: { negated: 0, disguiseGuard: 0 }, takeRefused: { plateOrCrystal: 0, rusted: 0 },
		umbrella: { weatherIgnored: 0, event: 0 }, pads: { contactDenied: 0 }, shell: { unbound: 0, switchWhileBound: 0 },
		shield: { setAbilityBlocked: 0, gasProtected: 0, moldBreakerBlocked: 0 }, floatStone: { weightHalved: 0 }, lagging: { fractional: 0 }, fling: { flung: 0, noData: 0 } };
}
const HANDLERS = ['onBasePower', 'onModifyDef', 'onModifySpD', 'onModifySpe', 'onModifyCritRatio', 'onModifyAccuracy', 'onSourceModifyAccuracy', 'onModifyWeight', 'onTakeItem',
	'onSetAbility', 'onImmunity', 'onTryHit', 'onTrapPokemon', 'onStart', 'onUpdate', 'onEnd', 'onEffectiveness'];
const count = (k) => { if (tally) tally.items[k] = (tally.items[k] || 0) + 1; };

function install() {
	const c = () => tally;
	// each item handler of this phase: counted when it returns a value (it did something). The items are frozen, so the callback is wrapped where Showdown reads it.
	const NEW = new Set(NEW_ITEMS);
	const getCallback = Battle.prototype.getCallback;
	Battle.prototype.getCallback = function (target, effect, callbackName) {
		const cb = getCallback.call(this, target, effect, callbackName);
		if (typeof cb !== 'function' || !effect || effect.effectType !== 'Item' || !NEW.has(effect.id)) return cb;
		const h = callbackName, id = effect.id;
		return function (...args) {
			const before = h === 'onTrapPokemon' && args[0] && args[0].trapped;
			const r = cb.apply(this, args);
			if (r !== undefined && !(h === 'onTakeItem' && r === true)) count(`${id}.${h}`);
			else if (h === 'onStart' || h === 'onUpdate' || h === 'onEnd') count(`${id}.${h}.run`);
			if (h === 'onTrapPokemon' && args[0] && args[0].trapped === false && before) { count(`${id}.${h}`); if (tally) tally.shell.unbound++; }
			return r;
		};
	};
	// chainModify returns nothing: a handler that calls it did something
	const chainModify = Battle.prototype.chainModify;
	Battle.prototype.chainModify = function (...args) {
		const e = this.effect;
		if (e && e.effectType === 'Item' && NEW.has(e.id)) count(`${e.id}.chain`);
		return chainModify.apply(this, args);
	};
	const getTypes = Pokemon.prototype.getTypes;
	Pokemon.prototype.getTypes = function (...args) {
		const r = getTypes.apply(this, args), t = c();
		if (t && !this.terastallized && !this.transformed && this.baseSpecies.baseSpecies === 'Arceus') {
			if (this.ability === 'multitype') {
				const plate = this.getItem().onPlate;
				if (plate) { if (plate === this.species.types[0]) t.multitype.typed++; else t.multitype.mismatch++; } else t.multitype.plateless++;
			} else t.multitype.otherAbility++;
		} else if (t && this.ability === 'multitype' && this.baseSpecies.baseSpecies !== 'Arceus') t.multitype.nonArceus++;
		return r;
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, ...rest) {
		const r = runEvent.call(this, eventid, target, ...rest), t = c();
		if (t && target && target.item) {
			if (eventid === 'NegateImmunity' && target.item === 'ringtarget' && r === false) t.ringTarget.negated++;
			if (eventid === 'FractionalPriority' && target.item === 'laggingtail' && r !== undefined && r !== 0) t.lagging.fractional++;
			if (eventid === 'SetAbility' && target.item === 'abilityshield' && !r) t.shield.setAbilityBlocked++;
			if (eventid === 'Effectiveness' && target.item === 'ironball' && r === 0) t.ironBall.effectiveness0++;
			if (eventid === 'ModifyWeight' && target.item === 'floatstone') t.floatStone.weightHalved++;
		}
		if (t && eventid === 'WeatherChange' && rest[1] && rest[1].id === 'utilityumbrella') t.umbrella.event++;
		return r;
	};
	const ignoringAbility = Pokemon.prototype.ignoringAbility;
	Pokemon.prototype.ignoringAbility = function (...args) {
		const r = ignoringAbility.apply(this, args), t = c();
		if (t && this.item === 'abilityshield' && !r && this.battle.getAllActive().some(p => p !== this && p.ability === 'neutralizinggas')) t.shield.gasProtected++;
		return r;
	};
	const suppressingAbility = Battle.prototype.suppressingAbility;
	Battle.prototype.suppressingAbility = function (target, ...rest) {
		const r = suppressingAbility.call(this, target, ...rest), t = c();
		if (t && target && target.item === 'abilityshield' && this.activeMove && this.activeMove.ignoreAbility && !r) t.shield.moldBreakerBlocked++;
		return r;
	};
	const runImmunity = Pokemon.prototype.runImmunity;
	Pokemon.prototype.runImmunity = function (source, ...rest) {
		const r = runImmunity.call(this, source, ...rest), t = c();
		if (t && this.item === 'ringtarget' && this.ability === 'disguise' && typeof source !== 'string' && source && ['Normal', 'Fighting'].includes(source.type) && r) t.ringTarget.disguiseGuard++;
		return r;
	};
	const takeItem = Pokemon.prototype.takeItem;
	Pokemon.prototype.takeItem = function (...args) {
		const held = this.item, t = c();
		const r = takeItem.apply(this, args);
		if (t && held && !r) {
			if (held === 'rustedsword' || held === 'rustedshield') t.takeRefused.rusted++;
			else if (held.endsWith('plate') || ['adamantcrystal', 'lustrousglobe', 'griseouscore'].includes(held)) t.takeRefused.plateOrCrystal++;
		}
		return r;
	};
	const switchIn = BattleActions.prototype.switchIn;
	BattleActions.prototype.switchIn = function (pokemon, pos, ...rest) {
		const old = pokemon.side.active[pos], t = c();
		if (t && old && old !== pokemon && old.item === 'shedshell' && old.volatiles.partiallytrapped && !old.fainted) t.shell.switchWhileBound++;
		return switchIn.call(this, pokemon, pos, ...rest);
	};
	const isGrounded = Pokemon.prototype.isGrounded;
	Pokemon.prototype.isGrounded = function (...args) {
		const r = isGrounded.apply(this, args), t = c();
		if (t && this.item === 'ironball' && r === true && this.hasType('Flying')) t.ironBall.grounded++;
		return r;
	};
	const checkContact = Battle.prototype.checkMoveMakesContact;
	Battle.prototype.checkMoveMakesContact = function (move, attacker, ...rest) {
		const r = checkContact.call(this, move, attacker, ...rest), t = c();
		if (t && attacker && attacker.item === 'protectivepads' && move.flags.contact && !r) t.pads.contactDenied++;
		return r;
	};
	const effectiveWeather = Pokemon.prototype.effectiveWeather;
	Pokemon.prototype.effectiveWeather = function (...args) {
		const r = effectiveWeather.apply(this, args), t = c();
		if (t && this.item === 'utilityumbrella' && ['sunnyday', 'raindance', 'desolateland', 'primordialsea'].includes(this.battle.field.effectiveWeather()) && r === '') t.umbrella.weatherIgnored++;
		return r;
	};
	const setSpecies = Pokemon.prototype.setSpecies;
	Pokemon.prototype.setSpecies = function (species, ...rest) {
		const t = c();
		if (t && species && (species.name === 'Zacian-Crowned' || species.name === 'Zamazenta-Crowned') && this.battle.turn === 0) {
			t.rusted.crowned++;
			if (this.baseMoves.includes('ironhead')) t.rusted.ironHeadSwapped++;
		}
		return setSpecies.call(this, species, ...rest);
	};
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c(), m = typeof move === 'string' ? dex.moves.get(move) : move;
		if (t && m) {
			if (m.id === 'fling' && pokemon.item) { if (dex.items.get(pokemon.item).fling) t.fling.flung++; else t.fling.noData++; }
			if (m.id === 'smackdown' && pokemon.side.foe.active[0] && pokemon.side.foe.active[0].item === 'ironball') t.ironBall.smackDown++;
			if (m.id === 'whirlpool' || m.id === 'firespin' || m.id === 'infestation' || m.id === 'magmastorm') { /* counted by the binding below */ }
		}
		return useMove.call(this, move, pokemon, options);
	};
}

// A scripted choice that Showdown rejects is repaired rather than the script cut: see gen-slice9j.js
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
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			// Showdown ignores `terastallize` on a locked move (side.ts chooseMove returns at the lock before the flag), so a scripted choice with it is accepted
			// although the request does not offer it; the trace's list of legal choices would not hold it. The step is recorded again without the flag.
			let patched = false;
			if (choices) trace.steps.forEach((st, k) => {
				for (const side of [0, 1]) {
					const ch = st.chosen[side];
					if (ch && /terastallize$/.test(ch) && st.legal[side] && !st.legal[side].includes(ch) && k < choices.length && choices[k][side] === ch) {
						choices[k][side] = ch.replace(/ terastallize$/, ''); patched = true;
					}
				}
			});
			if (patched) { tally = JSON.parse(before); continue; }
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10B_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10b.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const countN = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10b-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	installCounters();
	const kindCount = {};
	let cutCount = 0;
	let policyRetries = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + countN; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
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
		if (result.cut) cutCount++;
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10b-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${countN} slice10b seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed; ${cutCount} scripts cut short`);
	const missing = NEW_ITEMS.filter(id => pool.items.includes(id) && !teamItems.has(itemName(id)));
	console.error(missing.length ? `ITEMS ON NO TEAM: ${missing.join(', ')}` : 'every new item is on some team');
	for (const [k, v] of Object.entries(tally)) if (k !== 'items') console.error(`  ${k}: ${JSON.stringify(v)}`);
	const itemKeys = Object.keys(tally.items).sort();
	console.error(`  item handlers that did something: ${itemKeys.map(k => `${k}=${tally.items[k]}`).join(' ')}`);
	const never = [];
	for (const id of NEW_ITEMS) {
		const it = dex.items.get(id);
		const hs = HANDLERS.filter(h => typeof it[h] === 'function' && h !== 'onStart' && h !== 'onUpdate' && h !== 'onEnd' && h !== 'onTryHit' && h !== 'onImmunity');
		if (hs.length && !hs.some(h => tally.items[`${id}.${h}`]) && !tally.items[`${id}.chain`]) never.push(id);
	}
	console.error(never.length ? `ITEMS WHOSE HANDLER NEVER DID ANYTHING: ${never.join(', ')}` : 'every handler of the new items did something');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) if (k !== 'items') walk(k, v);
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
