#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9a" (formes) and records each on Showdown.
//
// Slice 9a drops the species gate's `forme` clause (every non-battle-only forme with a supported `requiredItem` is a team member: Showdown's
// own filter, `!s.battleOnly && s.num > 0 && !s.isNonstandard`, applied by the engine through the pool file) and adds the mechanics the whitelist's
// formes bring: Ogerpon's masks (Wellspring Mask, Cornerstone Mask: `onBasePower`, `onTakeItem`) and its Tera into the masked formes (the forme change
// and the Embody Aspect abilities), Disguise (`formeChange` to Busted, the `busted` key, the Damage, CriticalHit, Effectiveness and Update handlers),
// Hyperspace Fury (Hoopa-Unbound only; breaksProtect, which Feint and Hyperspace Hole share), Earth Plate, Splash Plate, Soul Dew and Light Ball,
// and the moves that read the species (Ivy Cudgel, Raging Bull). Shaymin-Sky is the one forme the engine rejects (see docs/handlers.md, 9a findings),
// so this generator and the engine's gate agree through the pool.
//
// The teams are slice 6's (gen-slice6.js `assign`), with the formes, the items and abilities of the slice, and the moves that meet them sprinkled
// on the sets. Two slots of each team (5 and 6) carry a species from a cycle through the whole pool, so that every accepted species is on some team.
// About 30% of the battles are plain random play over those teams; the rest are scripted openings (a pair of choices per decision point; the
// random policy takes over when the script ends, and a script that Showdown rejects is cut back to its longest accepted prefix):
//   disguise     an intact Mimikyu (Disguise) hit by single hits, a multi-hit move, a critical-hit move, a fixed-damage move, a status move, a
//                Mold Breaker user's move, behind a Substitute, switching out busted and back in, with a Rocky Helmet, a second Mimikyu on the bench
//   ogerpon      Ogerpon-Wellspring / -Cornerstone / Teal with its mask: Ivy Cudgel's type, the mask's boost, Terastallizing on turn 1 or later (the Tera
//                forme, Embody Aspect, the Tera types that are refused), Knock Off, Thief, Trick and Switcheroo against the mask
//   plate        Arceus-Ground and -Water with their plates, and a non-Arceus with a plate, against Knock Off, Thief and Trick (and Trick onto an Arceus)
//   dewball      Latios and Latias with Soul Dew against Pikachu formes with Light Ball (and the same items on others)
//   hyperspace   a Hoopa-Unbound, Hoopa or another Pokemon with Hyperspace Fury, Hyperspace Hole or Feint, against Protect, Spiky Shield and Baneful
//                Bunker (the stall counter after the break) and a Substitute
//   bull         Tauros-Paldea formes with Raging Bull against screens
//   formes       two teams of formes (Rotom, Landorus-Therian, Deoxys-Speed, ...) at random, Tera on
//
// Usage:
//   node gen-slice9a.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9a-<seed>.json, plus slice9a-{moves,species,abilities,items}.json (copies of the pool). A tally of what happened (counted
// from Showdown's own log, observation only) is printed to stderr.

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const SINGLE_PHYS = ['shadowclaw', 'playrough', 'earthquake', 'rockslide', 'closecombat', 'knockoff', 'icepunch', 'bodyslam', 'brickbreak', 'drainpunch'];
const SINGLE_SPEC = ['thunderbolt', 'flamethrower', 'surf', 'energyball', 'earthpower', 'moonblast', 'scald', 'dracometeor'];
const MULTI = ['bulletseed', 'iciclespear', 'rockblast', 'tailslap', 'pinmissile', 'armthrust', 'doublekick', 'bonerush'];
const CRITTY = ['stoneedge', 'crabhammer', 'slash', 'leafblade', 'nightslash', 'psychocut', 'aerialace', 'sacredsword'];
const FIXED = ['seismictoss', 'nightshade', 'superfang'];
const STATUSERS = ['willowisp', 'thunderwave', 'toxic'];
const PIVOTS = ['uturn', 'flipturn', 'voltswitch'];
const PROTECTS = ['protect', 'spikyshield', 'banefulbunker'];
const BREAKERS = ['hyperspacefury', 'hyperspacehole', 'feint'];
const ITEM_TAKERS = ['knockoff', 'thief', 'trick', 'switcheroo'];
const FORME_ITEMS = ['earthplate', 'splashplate', 'souldew', 'lightball', 'wellspringmask', 'cornerstonemask'];
const ABILITIES = ['disguise', 'embodyaspectwellspring', 'embodyaspectcornerstone', 'embodyaspecthearthflame', 'embodyaspectteal'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const speciesName = (id) => dex.species.get(id).name;

// The engine's gate, as Showdown's data states it: the pool must be exactly the species this filter keeps (minus Shaymin-Sky, and the formes whose
// required item the engine does not support). A species the engine accepts that the filter rejects is a mistake in the gate.
function checkPool(pool) {
	for (const id of pool.species) {
		const s = dex.species.get(id);
		if (id === 'shedinja') continue; // (the gate special-cases it for its fixed HP)
		if (!(s.num > 0) || s.isNonstandard || s.battleOnly) throw new Error(`the pool has ${id}, which the slice 9a gate rejects`);
	}
}

function assign(scenario0, pool, seed, forcedSpecies) {
	const rnd = mulberry32(seed * 2147483647 + 40503);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const inPool = (id) => pool.species.includes(id);
	for (const id of [...BREAKERS, 'ivycudgel', 'ragingbull', 'substitute', 'knockoff', 'trick', 'uturn']) if (!has(id)) throw new Error(`the pool has no ${id}`);
	for (const id of FORME_ITEMS) if (!pool.items.includes(id)) throw new Error(`the pool has no item ${id}`);
	for (const id of ABILITIES) if (!pool.abilities.includes(id)) throw new Error(`the pool has no ability ${id}`);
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
	const present = (ids) => ids.filter(has);
	const real = pool.species.filter(id => id !== 'shedinja');
	const FORMES = pool.species.filter(id => dex.species.get(id).forme);
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAb = (s, id) => { s.ability = id === '' || id === 'noability' ? 'No Ability' : dex.abilities.get(id).name; };
	const setSp = (s, id) => { s.species = speciesName(id); };
	const types = (s) => dex.species.get(s.species).types;

	// the sprinkle: formes on 30% of the sets, the slice's items and abilities, and the moves that meet them
	const kit = [...BREAKERS, 'ivycudgel', 'ragingbull', ...ITEM_TAKERS, 'substitute', ...PROTECTS, ...PIVOTS].filter(has);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 30) setSp(s, pick(FORMES));
		if (int(100) < 14) setItem(s, pick(FORME_ITEMS));
		if (int(100) < 12) setAb(s, pick(ABILITIES));
		if (int(100) < 10) { setSp(s, 'mimikyu'); setAb(s, 'disguise'); }
		if (int(100) < 30) put(s, pick(kit));
		if (int(100) < 8) put(s, pick(BREAKERS));
	}
	// every accepted species on some team: two slots of each team follow a cycle through the pool (the lead and the slots the scripts use are left alone)
	for (const side of [0, 1]) {
		const t = scenario.teams[side];
		setSp(t[4], forcedSpecies[(4 * (seed - 1) + side * 2) % forcedSpecies.length]);
		setSp(t[5], forcedSpecies[(2 * (seed - 1) * 2 + side * 2 + 1) % forcedSpecies.length]);
	}

	const kinds = [['random', 28], ['disguise', 20], ['ogerpon', 16], ['plate', 6], ['dewball', 5], ['hyperspace', 12], ['bull', 4], ['formes', 9]];
	const roll = int(100);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const A2 = scenario.teams[aIdx][1], B2 = scenario.teams[bIdx][1];
	const duoC = (a, b) => { const pair = [null, null]; pair[aIdx] = a; pair[bIdx] = b; return pair; };
	const full = [`team ${[1, 2, 3, 4, 5, 6].join('')}`, `team ${[1, 2, 3, 4, 5, 6].join('')}`];
	const cycle = (n, f) => Array.from({ length: n }, (_, i) => f(i));
	const tm = (m, pct = 15) => (int(100) < pct ? `${m} terastallize` : m);
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const plain = (s, spe = 0) => {
		s.level = 100; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		s.ability = 'No Ability'; s.item = ''; delete s.gender;
	};
	const idx = (s, id) => s.moves.indexOf(id) + 1;
	const run = (a, b) => duoC(a, b);
	const teraTypeOf = (s, t) => { s.teraType = t; };

	if (kind === 'disguise') {
		// M (Mimikyu, Disguise) against A's hits: intact, then busted. v picks what A throws.
		const v = int(9);
		plain(A); plain(B); plain(A2); plain(B2);
		setSp(B, 'mimikyu'); setAb(B, 'disguise'); B.nature = pick(['Jolly', 'Adamant', 'Bold', 'Timid']);
		if (int(100) < 50) { setSp(B2, 'mimikyu'); setAb(B2, 'disguise'); }
		const pickFor = (ids) => { const ok = ids.filter(id => dex.getImmunity(mv(id).type, types(B))); return pick(ok.length ? ok : ids); };
		let hits;
		if (v === 0) hits = cycle(3, () => pickFor(present(SINGLE_PHYS)));
		else if (v === 1) hits = cycle(3, () => pickFor(present(SINGLE_SPEC)));
		else if (v === 2) hits = cycle(3, () => pickFor(present(MULTI)));
		else if (v === 3) hits = cycle(3, () => pickFor(present(CRITTY)));
		else if (v === 4) hits = cycle(3, () => pickFor(present(FIXED)));
		else if (v === 5) hits = [pick(present(STATUSERS)), pickFor(present(SINGLE_PHYS)), pickFor(present(MULTI))];
		else if (v === 6) { hits = cycle(3, () => pickFor(present([...SINGLE_PHYS, ...MULTI]))); setAb(A, 'moldbreaker'); }
		else if (v === 7) hits = [pickFor(present(PIVOTS)), pickFor(present(SINGLE_PHYS)), pickFor(present(MULTI))];
		else hits = [pickFor(present(MULTI)), pickFor(present(CRITTY)), pickFor(present(SINGLE_SPEC))];
		moves(A, ...hits);
		const useSub = v === 4 || int(100) < 25;
		moves(B, 'shadowclaw', useSub ? 'substitute' : 'swordsdance', 'recover', 'playrough');
		B.moves = [...new Set(B.moves)].slice(0, 4);
		if (int(100) < 30) setItem(B, 'rockyhelmet'); else if (int(100) < 20) setItem(B, 'leftovers');
		if (int(100) < 25) { A.item = ''; setItem(A, pick(['lifeorb', 'choicescarf', 'heavydutyboots'].filter(id => pool.items.includes(id)))); }
		const subSlot = idx(B, 'substitute');
		const swapSlot = idx(B, 'recover');
		scenario.choices = [
			full,
			run(tm('move 1', 0), subSlot && int(2) ? `move ${subSlot}` : `move ${swapSlot}`),
			run('move 2', 'move 1'),
			run(`move ${1 + int(3)}`, 'move 1'),
			run('move 1', 'switch 2'),
			run(`move ${1 + int(3)}`, 'switch 2'),
			run('move 1', 'move 1'),
			run('move 2', tm('move 1', 30)),
		];
	} else if (kind === 'ogerpon') {
		// O (Ogerpon with its mask) and a foe that meets the mask, the Tera forme and Ivy Cudgel
		const form = pick(['ogerponwellspring', 'ogerponcornerstone', 'ogerpon', 'ogerponwellspring', 'ogerponcornerstone'].filter(inPool));
		plain(A); plain(B); plain(A2); plain(B2);
		setSp(A, form);
		setItem(A, form === 'ogerponwellspring' ? 'wellspringmask' : form === 'ogerponcornerstone' ? 'cornerstonemask' : pick(['lifeorb', 'leftovers', 'choicescarf', '']));
		if (int(100) < 10) setItem(A, pick(FORME_ITEMS));
		A.ability = form === 'ogerponwellspring' ? 'Water Absorb' : form === 'ogerponcornerstone' ? 'Sturdy' : 'Defiant';
		if (int(100) < 25) setAb(A, pick(ABILITIES));
		if (int(100) < 20) setAb(A, 'noability');
		// Tera types: the four Ogerpon can take (Grass is Teal's), and others that Showdown refuses
		teraTypeOf(A, pick(['Water', 'Rock', 'Grass', 'Fire', 'Water', 'Rock', 'Steel', 'Fairy']));
		moves(A, 'ivycudgel', pick(present(['powerwhip', 'hornleech', 'knockoff', 'suckerpunch', 'playrough', 'closecombat'])), pick(present(['swordsdance', 'substitute', 'uturn', 'drainpunch'])), 'recover');
		A.moves = [...new Set(A.moves)].slice(0, 4);
		const takers = present(ITEM_TAKERS);
		moves(B, pick(takers), pick(takers), pick(present(SINGLE_PHYS)), pick(present(SINGLE_SPEC)));
		if (int(100) < 40) setAb(B, pick(['pickpocket', 'magician', 'noability'].filter(id => pool.abilities.includes(id))));
		if (int(100) < 20) { setSp(A2, pick(['ogerponwellspring', 'ogerponcornerstone'].filter(inPool))); setItem(A2, 'wellspringmask'); }
		// a second Ogerpon on the bench, also with a mask
		if (int(100) < 50) { setSp(A2, 'ogerponcornerstone'); setItem(A2, 'cornerstonemask'); A2.ability = 'Sturdy'; teraTypeOf(A2, 'Rock'); moves(A2, 'ivycudgel', 'swordsdance', 'knockoff', 'recover'); }
		const tkSlot = (i) => `move ${1 + (i % 2)}`;
		const t0 = int(3);
		scenario.choices = [
			full,
			run(t0 === 0 ? 'move 1 terastallize' : 'move 1', tkSlot(0)),
			run(t0 === 1 ? 'move 1 terastallize' : `move ${1 + int(2)}`, tkSlot(1)),
			run(t0 === 2 ? 'move 1 terastallize' : 'move 1', tkSlot(0)),
			run('move 1', tkSlot(1)),
			run('switch 2', 'move 3'),
			run('switch 2', 'move 4'),
			run('move 1', 'move 3'),
		];
	} else if (kind === 'plate') {
		const water = int(2) === 0;
		plain(A); plain(B); plain(A2); plain(B2);
		const arceusId = water ? 'arceuswater' : 'arceusground';
		setSp(A, inPool(arceusId) ? arceusId : 'arceus');
		setItem(A, water ? 'splashplate' : 'earthplate');
		if (int(100) < 40) setSp(A, 'arceus');
		moves(A, water ? 'surf' : 'earthquake', pick(present(['swordsdance', 'recover', 'calmmind'])), 'recover', pick(present(SINGLE_PHYS)));
		A.moves = [...new Set(A.moves)].slice(0, 4);
		const takers = present(ITEM_TAKERS);
		moves(B, pick(takers), pick(takers), pick(present(SINGLE_SPEC)), pick(takers));
		// the plate on a non-Arceus, and Trick onto an Arceus
		if (int(100) < 50) { A2.item = itemName(water ? 'splashplate' : 'earthplate'); setSp(A2, pick(real.filter(id => !id.startsWith('arceus')))); moves(A2, water ? 'surf' : 'earthquake', 'recover', 'calmmind', 'swordsdance'); }
		if (int(100) < 40) { setItem(B, water ? 'earthplate' : 'splashplate'); }
		scenario.choices = [
			full,
			run('move 1', 'move 1'),
			run('move 4', `move ${1 + int(3)}`),
			run('move 1', 'move 2'),
			run('switch 2', 'move 4'),
			run('move 1', 'move 1'),
			run('move 1', 'switch 2'),
			run('move 1', 'move 3'),
		];
	} else if (kind === 'dewball') {
		plain(A); plain(B); plain(A2); plain(B2);
		const latio = pick(['latios', 'latias']);
		setSp(A, latio); setItem(A, 'souldew');
		const pikas = pool.species.filter(id => dex.species.get(id).baseSpecies === 'Pikachu');
		setSp(B, pick(pikas)); setItem(B, 'lightball');
		moves(A, pick(present(['psychic', 'psyshock', 'dracometeor', 'dragonpulse', 'dragonclaw', 'psychicfangs'])), pick(present(['dracometeor', 'dragonpulse', 'psychic', 'shadowball'])), pick(present(['thunderbolt', 'surf', 'earthpower'])), 'recover');
		moves(B, pick(present(['thunderbolt', 'voltswitch', 'surf'])), pick(present(['knockoff', 'playrough', 'closecombat', 'icepunch', 'volttackle', 'irontail'])), 'substitute', pick(present(['feint', 'protect', 'nastyplot'])));
		A.moves = [...new Set(A.moves)].slice(0, 4); B.moves = [...new Set(B.moves)].slice(0, 4);
		// the same items on others, and a second holder on the bench
		if (int(100) < 50) { setSp(A2, pick(['latios', 'latias'])); setItem(A2, 'souldew'); }
		if (int(100) < 50) { setSp(B2, pick(pikas)); setItem(B2, 'lightball'); }
		if (int(100) < 20) setItem(A2, 'lightball');
		scenario.choices = [
			full,
			run('move 1', 'move 1'),
			run('move 2', 'move 2'),
			run('move 3', `move ${1 + int(2)}`),
			run('switch 2', 'move 1'),
			run('move 1', 'switch 2'),
			run('move 1', 'move 1'),
		];
	} else if (kind === 'hyperspace') {
		plain(A); plain(B); plain(A2); plain(B2);
		const who = pick(['hoopaunbound', 'hoopaunbound', 'hoopa', 'hoopaunbound', 'other']);
		const hoopa = who === 'other' ? pick(real.filter(id => id !== 'hoopaunbound')) : who;
		setSp(A, hoopa);
		const breaker = pick(['hyperspacefury', 'hyperspacefury', 'hyperspacehole', 'feint']);
		moves(A, breaker, pick(present(BREAKERS)), pick(present(SINGLE_PHYS)), pick(present(['substitute', 'recover'])));
		A.moves = [...new Set(A.moves)].slice(0, 4);
		if (int(100) < 30) setAb(A, 'moldbreaker');
		const prot = pick(PROTECTS.filter(has));
		moves(B, prot, pick(PROTECTS.filter(has)), pick(present(SINGLE_PHYS)), pick(present(['substitute', 'recover'])));
		B.moves = [...new Set(B.moves)].slice(0, 4);
		if (int(100) < 30) put(B, 'endure');
		// the foe protects on turns 1, 2 and 3 (the second protect after a break has a full chance), or substitutes first
		const bProt = idx(B, prot) || 1;
		const sub = idx(B, 'substitute');
		const useSub = sub && int(100) < 25;
		scenario.choices = [
			full,
			run('move 1', useSub ? `move ${sub}` : `move ${bProt}`),
			run('move 1', `move ${bProt}`),
			run(`move ${1 + int(2)}`, `move ${bProt}`),
			run('move 1', `move ${1 + int(B.moves.length)}`),
			run(`move ${1 + int(3)}`, `move ${bProt}`),
			run('move 1', 'move 3'),
			run('move 1', `move ${bProt}`),
		];
	} else if (kind === 'bull') {
		plain(A); plain(B); plain(A2); plain(B2);
		const bulls = pool.species.filter(id => id.startsWith('taurospaldea'));
		setSp(A, pick(bulls));
		moves(A, 'ragingbull', pick(present(SINGLE_PHYS)), 'swordsdance', 'substitute');
		A.moves = [...new Set(A.moves)].slice(0, 4);
		moves(B, pick(present(['reflect', 'lightscreen', 'auroraveil'])), pick(present(['reflect', 'lightscreen'])), pick(present(SINGLE_PHYS)), pick(present(SINGLE_SPEC)));
		B.moves = [...new Set(B.moves)].slice(0, 4);
		scenario.choices = [
			full,
			run('move 1', 'move 1'),
			run('move 1', 'move 2'),
			run(tm('move 1', 40), 'move 3'),
			run('move 1', 'move 4'),
		];
	} else if (kind === 'formes') {
		// both leads are formes; the random policy plays, with Tera on
		setSp(A, pick(FORMES)); setSp(B, pick(FORMES));
		scenario.choices = [full];
	}
	return scenario;
}

// A script that Showdown rejects is cut back to the longest prefix it accepts; the random policy plays on from there. A failed attempt is
// recorded again with the policy's next seed when the recorder's own "can only switch in once" trips.
function recordWithPolicy(scenario, hooks) {
	for (let k = 0; ; k++) {
		const attempt = k === 0 ? scenario : Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 * k });
		try { return record(attempt, hooks); } catch (e) {
			if (k >= 30 || !/can only switch in once/.test(e.message)) throw e;
		}
	}
}

function recordScenario(scenario, hooks) {
	const choices = scenario.choices;
	for (let n = choices ? choices.length : 0; ; n--) {
		const attempt = Object.assign({}, scenario);
		if (choices) { if (n >= 1) attempt.choices = choices.slice(0, n); else delete attempt.choices; }
		try {
			const trace = recordWithPolicy(attempt, hooks);
			return { trace, scripted: !!attempt.choices, cut: choices && attempt.choices && attempt.choices.length < choices.length };
		} catch (e) {
			if (!attempt.choices) throw e;
		}
	}
}

// What happened, counted from Showdown's own log and from wrappers on its methods (observation only: each wrapper passes every argument and
// result through).
function newTally() {
	return {
		disguiseBusted: 0, disguiseBustedMultiHit: 0, formeChangeBusted: 0, disguiseCritRolled: 0, disguiseCritBlocked: 0,
		teraOgerpon: { wellspring: 0, cornerstone: 0, teal: 0 },
		embodyBoost: 0, takeItemRefused: { mask: 0, plate: 0 }, maskPowerHits: 0,
		hyperspaceFury: { used: 0, failed: 0, ok: 0 }, breakProtect: 0,
		lightBallHit: 0, soulDewHit: 0,
	};
}
let activeTally = null;
function install() {
	const { Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, effect, relayVar, onEffect, fastExit) {
		const r = runEvent.call(this, eventid, target, source, effect, relayVar, onEffect, fastExit);
		const t = activeTally;
		if (t && eventid === 'CriticalHit' && target && target.ability === 'disguise' && ['mimikyu', 'mimikyutotem'].includes(target.species.id)) {
			t.disguiseCritRolled++;
			if (r === false) t.disguiseCritBlocked++;
		}
		if (t && eventid === 'BasePower' && source !== undefined && target && effect && effect.category !== 'Status') {
			const user = target;
			if (user.item === 'wellspringmask' || user.item === 'cornerstonemask') {
				if (user.baseSpecies.name.startsWith(user.item === 'wellspringmask' ? 'Ogerpon-Wellspring' : 'Ogerpon-Cornerstone')) t.maskPowerHits++;
			}
			if (user.item === 'lightball' && user.baseSpecies.baseSpecies === 'Pikachu') t.lightBallHit++;
			if (user.item === 'souldew' && [380, 381].includes(user.baseSpecies.num) && ['Psychic', 'Dragon'].includes(effect.type)) t.soulDewHit++;
		}
		return r;
	};
	const takeItem = Pokemon.prototype.takeItem;
	Pokemon.prototype.takeItem = function (source) {
		const item = this.item;
		const r = takeItem.call(this, source);
		const t = activeTally;
		if (t && r === false && item) {
			if (/mask$/.test(item)) t.takeItemRefused.mask++;
			else if (/plate$/.test(item)) t.takeItemRefused.plate++;
		}
		return r;
	};
}
function tallyLog(tally, log) {
	let lastMove = null;
	for (const line of log) {
		const p = line.split('|');
		if (p[1] === 'move') lastMove = p[3];
		if (p[1] === '-activate' && /ability: Disguise/.test(p[3] || '')) {
			tally.disguiseBusted++;
			if (/Bullet Seed|Icicle Spear|Rock Blast|Tail Slap|Pin Missile|Arm Thrust|Double Kick|Bone Rush/.test(lastMove || '')) tally.disguiseBustedMultiHit++;
		}
		if (p[1] === 'detailschange' && /^Mimikyu-Busted/.test(p[3] || '')) tally.formeChangeBusted++;
		if (p[1] === 'detailschange' && /^Ogerpon-Wellspring-Tera/.test(p[3] || '')) tally.teraOgerpon.wellspring++;
		if (p[1] === 'detailschange' && /^Ogerpon-Cornerstone-Tera/.test(p[3] || '')) tally.teraOgerpon.cornerstone++;
		if (p[1] === 'detailschange' && /^Ogerpon-Teal-Tera/.test(p[3] || '')) tally.teraOgerpon.teal++;
		if (p[1] === '-ability' && /Embody Aspect/.test(line) && p[4] === 'boost') tally.embodyBoost++;
		if (p[1] === 'move' && /Hyperspace Fury/.test(p[3] || '')) tally.hyperspaceFury.used++;
		if (p[1] === '-fail' && /Hyperspace Fury/.test(line)) tally.hyperspaceFury.failed++;
		if (p[1] === '-activate' && (/\[broken\]/.test(line) || /Feint/.test(line))) tally.breakProtect++;
	}
	tally.hyperspaceFury.ok = tally.hyperspaceFury.used - tally.hyperspaceFury.failed;
}
function mergeTally(a, b) {
	for (const [k, v] of Object.entries(b)) {
		if (typeof v === 'number') a[k] += v;
		else for (const [k2, v2] of Object.entries(v)) a[k][k2] = (a[k][k2] || 0) + v2;
	}
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9a.js <outDir> <count> <poolFile> [firstSeed=1]');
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
	checkPool(pool);
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9a-${k}.json`), JSON.stringify(pool[k]));
	}
	install();
	const forced = pool.species.filter(id => id !== 'shedinja');
	let turns = 0, draws = 0, truncated = 0, written = 0, scriptedCount = 0, cutCount = 0;
	const tally = newTally();
	const seen = { species: new Set(), moves: new Set(), abilities: new Set(), items: new Set() };
	const kindCount = {};
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed, forced);
		kindCount[scenario.kind] = (kindCount[scenario.kind] || 0) + 1;
		for (const side of scenario.teams) for (const s of side) {
			seen.species.add(dex.species.get(s.species).id);
			seen.abilities.add(dex.abilities.get(s.ability).id || 'noability');
			seen.items.add(s.item ? dex.items.get(s.item).id : '');
			for (const m of s.moves) seen.moves.add(dex.moves.get(m).id);
		}
		let result;
		const local = newTally();
		activeTally = local;
		const hooks = { onEnd: (battle) => tallyLog(local, battle.log) };
		try { result = recordScenario(scenario, hooks); } catch (e) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
		// (a script cut back re-records: only the accepted attempt's log is the last one counted, so tally the final one)
		mergeTally(tally, local);
		const trace = result.trace;
		if (result.scripted) scriptedCount++;
		if (result.cut) cutCount++;
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9a-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9a seeds, ${written} traces written (${scriptedCount} scripted, ${cutCount} of them cut short), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kindCount)}`);
	for (const k of ['species', 'moves', 'abilities', 'items']) {
		const missing = pool[k].filter(id => !seen[k].has(id));
		console.error(missing.length ? `${k.toUpperCase()} NOT IN ANY TEAM (${missing.length}): ${missing.slice(0, 40).join(', ')}` : `every pool ${k.slice(0, -1)} is in some team`);
	}
	console.error(`tally (from Showdown's own log; a re-recorded script counts each attempt's log): ${JSON.stringify(tally)}`);
}

module.exports = { assign };
