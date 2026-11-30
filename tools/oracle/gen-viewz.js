#!/usr/bin/env node
'use strict';
// The set `viewz` (the per-player view slice, lane v-g: the integration set): about 10,000 campaign-style battles (gen-campaign.js: random teams across the
// whole Gen 9 dex, Tera choices, a random policy) recorded with the battle log, the players' requests and a rejected choice with probability 0.2 where the
// request offers one, whose teams are weighted two ways.
//
// Coverage. The logged sets together must put every move, species, ability and item that the engine accepts in some trace's teams (the parity test's logged
// coverage check), so that every site that emits a line for one of them is compared. A random campaign leaves a few out (666 of 688 moves in 2,000 battles), so
// every seed that is not a themed one (below) puts four targets into its teams, one each of a move, a species, an ability and an item, each taken in turn from the
// pool file (`j`, the number of such seeds before this one, indexes each list modulo its length): the target replaces a random slot of a random team with a set
// built for it. A set the validator accepts, built from a species that can have the target (a move it learns, an ability it has), when there is one; otherwise the
// target is written into a campaign set as it is (the sets of `slice10z` did this for Cut, Hold Back, Burn Up and Corrosive Gas, which no species learns in Gen 9; Showdown's
// `Battle` does not validate teams). 6,000 such seeds reach every entry of every list several times (a species 6 times, a move 9).
//
// Themes. Three seeds in ten draw one of the groups below, each a pair of lists that meet in play, and replace every slot of both teams with a set built from an entry of its
// side's list (as gen-viewe.js does), for the lines that no other set held yet:
//   - the `cantusetwice` hint (battle-actions.ts 323-326, 370-372): Blood Moon or Gigaton Hammer used twice in a row, which Encore or Instruct forces. Encore needs the
//     user to have moved already, so the user's side is built fast (Speed EVs and a Speed nature) and the other side slow;
//   - Pickup (abilities.ts 3263-3277) holding nothing, against the items a foe uses up in the turn; and Pickup holding a berry that is eaten, which it picks up again;
//   - Hyperspace Fury (moves.ts 9176-9189): Hoopa, which fails with `[forme]`; Hoopa-Unbound, which uses it; and any other species with the move written in, which fails
//     without the tag;
//   - Shaymin-Sky frozen (conditions.ts 92-94: the `-formechange` back to Shaymin on freezing): Ice Beam, Blizzard and the other freezing moves, Serene Grace behind them;
//   - Dancer holding a recharge move (Hydro Cannon, Hyper Beam, ...) against the dance moves: the copy runs BeforeMove first and ends the recharge, so the Pokemon's own
//     recharge action pays no PP and says `cant nopp recharge` (a thirtieth of the set; the other four groups are drawn as before).
//
// Debugging switch: VIEWZ_GROUP=<index> makes every themed seed draw that one group (and the Dancer group's seeds too), to try a group out. It is never for the recorded
// set, and the script refuses it when the output directory is under local/record.
//
// Usage: node gen-viewz.js <outDir> <count> <poolFile> [firstSeed=30001]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewz-pool.json`. The set is seeds 30001 to 40000 (not the seeds of the other sets, whose random
//   teams the campaign's seeds also draw), recorded in shards of 1,000 (`firstSeed` 30001 + 1000 k), which
//   the rotation of the coverage targets (counted from seed 30001) allows.
// Output: <outDir>/viewz-<seed>.json and viewz-{moves,species,abilities,items}.json.

const fs = require('fs');
const path = require('path');

const campaign = require('./gen-campaign.js');
const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, toID } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { TeamValidator } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'team-validator'));

const dex = Dex.mod('gen9');
const validator = TeamValidator.get('gen9anythinggoes');
const STATS = ['hp', 'atk', 'def', 'spa', 'spd', 'spe'];
const NATURES = dex.natures.all().map(n => n.name);
const TYPES = ['Normal', 'Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Fighting', 'Poison', 'Ground', 'Flying', 'Psychic', 'Bug', 'Rock',
	'Ghost', 'Dragon', 'Dark', 'Steel', 'Fairy'];

if (process.env.VIEWZ_GROUP && /local[\\/]record/.test(path.resolve(process.argv[2] || '.'))) throw new Error('VIEWZ_GROUP is a debugging switch: not for the recorded set under local/record');

// the pool file: the engine's accepted ids (campaign.main reads the same file; the generator needs it to choose its targets)
const poolFile = process.argv[4];
const pool = poolFile ? JSON.parse(fs.readFileSync(poolFile, 'utf8')) : { moves: [], species: [], abilities: [], items: [] };
// the set's first seed: the rotation of the coverage targets counts from it, whatever the shard's own first seed is
const SET_FIRST_SEED = 30001;

// ---------------------------------------------------------------------------
// Learnsets and candidates, as gen-viewe.js

const learnCache = new Map();
function learnable(species) {
	let r = learnCache.get(species.id);
	if (r) return r;
	if (species.isCosmeticForme && species.baseSpecies !== species.name) {
		r = learnable(dex.species.get(species.baseSpecies));
		learnCache.set(species.id, r);
		return r;
	}
	const out = new Set();
	for (let s = species; s && s.exists; s = s.prevo ? dex.species.get(s.prevo) : null) {
		const l = dex.species.getLearnsetData(s.id).learnset || {};
		for (const mv of Object.keys(l)) if (l[mv].some(src => src[0] === '9')) out.add(mv);
	}
	if (out.size === 0 && species.baseSpecies !== species.name) for (const mv of learnable(dex.species.get(species.baseSpecies))) out.add(mv);
	r = [...out].sort();
	learnCache.set(species.id, r);
	return r;
}

const SPECIES = dex.species.all().filter(s => s.exists && !s.isNonstandard && !s.battleOnly && !s.isCosmeticForme);
const ITEMS = dex.items.all().filter(i => i.exists && !i.isNonstandard);

// the species that can have the entry: the named one, or those with an ability of the entry's and every move in the learnset
const candidateCache = new Map();
function candidates(entry) {
	const key = JSON.stringify(entry);
	let r = candidateCache.get(key);
	if (r) return r;
	r = SPECIES.filter(s => {
		if (entry.species && s.id !== entry.species) return false;
		if (entry.ability && !Object.values(s.abilities).map(toID).includes(entry.ability)) return false;
		const l = new Set(learnable(s));
		return (entry.moves || []).every(mv => l.has(mv));
	});
	candidateCache.set(key, r);
	return r;
}

const tally = { cover: { moves: 0, species: 0, abilities: 0, items: 0 }, coverValidated: 0, coverWritten: 0, noCandidates: {}, themeRejects: 0, themeGaveUp: {}, groups: [0, 0, 0, 0, 0], replaced: 0 };

// A set for an entry: { species, ability, item, moves, teraType, speed: 'fast' | 'slow', free }. The campaign's own fields otherwise (random nature, EVs, IVs 31, level 100).
// An entry that is `free` keeps its moves whatever the species learns and skips the validator (Showdown's `Battle` does not validate).
function themedSet(rnd, entry) {
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	let cands = entry.free ? (entry.species ? candidates({ species: entry.species }) : SPECIES) : candidates(entry);
	let moves = entry.moves || [];
	if (!cands.length) {
		// no species has every move: keep the first moves that some species has with the ability, and fill the rest from the learnset
		for (let k = moves.length - 1; k >= 0 && !cands.length; k--) {
			moves = (entry.moves || []).slice(0, k);
			cands = candidates({ species: entry.species, ability: entry.ability, moves });
		}
		if (!cands.length) { tally.noCandidates[JSON.stringify(entry)] = (tally.noCandidates[JSON.stringify(entry)] || 0) + 1; return null; }
	}
	for (let attempt = 0; attempt < 12; attempt++) {
		const species = pick(cands);
		const set = { name: '', species: species.name };
		const abilities = [...new Set(Object.values(species.abilities))];
		set.ability = entry.ability ? abilities.find(a => toID(a) === entry.ability) : pick(abilities);
		const chosen = new Set(moves);
		if (species.requiredMove) chosen.add(toID(species.requiredMove));
		const known = learnable(species);
		while (chosen.size < Math.min(4, Math.max(known.length, chosen.size))) chosen.add(pick(known));
		set.moves = [...chosen].slice(0, Math.max(4, moves.length));
		const required = species.requiredItems && species.requiredItems.map(n => dex.items.get(n)).filter(i => !i.isNonstandard);
		set.item = required && required.length ? pick(required).name : entry.item !== undefined ? (entry.item ? dex.items.get(entry.item).name : '') : pick(ITEMS).name;
		set.nature = entry.speed === 'fast' ? pick(['Jolly', 'Timid', 'Hasty', 'Naive']) : entry.speed === 'slow' ? pick(['Brave', 'Quiet', 'Relaxed', 'Sassy']) : pick(NATURES);
		const evs = {};
		let left = 510;
		// a fast set has its 252 Speed EVs first, a slow one none; the other stats take what is left
		const order = STATS.slice().sort(() => rnd() - 0.5).filter(s => !entry.speed || s !== 'spe');
		if (entry.speed) { evs.spe = entry.speed === 'fast' ? 252 : 0; left -= evs.spe; }
		for (const s of order) { const ev = Math.min(Math.min(252, left), int(64) * 4); evs[s] = ev; left -= ev; }
		if (STATS.every(s => evs[s] === 0)) evs[pick(STATS)] = 4;
		set.evs = evs;
		const ivs = {};
		for (const s of STATS) ivs[s] = 31;
		if (entry.speed === 'slow') ivs.spe = 0;
		set.ivs = ivs;
		set.level = 100;
		set.teraType = species.requiredTeraType || entry.teraType || pick(TYPES);
		if (species.gender) { if (int(2) === 0) set.gender = species.gender; } else { const g = int(3); if (g < 2) set.gender = g === 0 ? 'M' : 'F'; }
		if (entry.free) return set;
		let problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {});
		const tt = problems && problems.map(p => /Terastal type needs to be (\w+)/.exec(p)).find(Boolean);
		if (tt) { set.teraType = tt[1]; problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {}); }
		if (problems && problems.some(p => /perfect IVs/.test(p))) {
			for (const s of STATS.slice().sort(() => rnd() - 0.5).slice(0, 3)) set.ivs[s] = 31;
			problems = validator.validateSet(JSON.parse(JSON.stringify(set)), {});
		}
		if (!problems) return set;
		tally.themeRejects++;
	}
	tally.themeGaveUp[JSON.stringify(entry)] = (tally.themeGaveUp[JSON.stringify(entry)] || 0) + 1;
	return null;
}

// ---------------------------------------------------------------------------
// The groups: [side A's entries, side B's entries]

const m = (...moves) => ({ moves });
const ab = (ability, ...moves) => ({ ability, moves });
const it = (item, ...moves) => ({ item, moves });
const sp = (species, ...moves) => ({ species, moves });
const fast = (e) => Object.assign({}, e, { speed: 'fast' });
const slow = (e) => Object.assign({}, e, { speed: 'slow' });
const free = (e) => Object.assign({}, e, { free: true });
const holding = (e, item) => Object.assign({}, e, { item });

const STRIKES = ['tackle', 'quickattack', 'bodyslam', 'doubleedge', 'extremespeed'];
const GROUPS = [
	// Blood Moon and Gigaton Hammer, then Encore or Instruct on the other side (the user moved before, so it is the faster)
	[[fast(sp('ursalunabloodmoon', 'bloodmoon', 'protect')), fast(sp('ursalunabloodmoon', 'bloodmoon', 'earthquake', 'protect')), fast(m('bloodmoon', 'protect')), fast(m('gigatonhammer', 'protect')),
		fast(sp('tinkaton', 'gigatonhammer', 'protect', 'swordsdance')), fast(sp('annihilape', 'gigatonhammer', 'closecombat')), fast(free(m('bloodmoon', 'gigatonhammer', 'protect')))],
		[slow(m('encore', 'protect', 'recover')), slow(m('encore', 'tackle', 'splash')), slow(m('instruct', 'recover', 'protect')), slow(sp('oranguru', 'instruct', 'psychic')), slow(sp('indeedee', 'instruct', 'psychicnoise')),
			slow(sp('indeedeef', 'instruct', 'encore')), slow(m('encore', 'instruct', 'protect')), slow(free(m('instruct', 'encore', 'splash')))]],
	// Pickup with nothing held against the items a foe uses up this turn (berries, a Sash, a Gem, a balloon), and with a berry of its own that it eats and picks up again
	[[ab('pickup', 'protect', 'splash'), holding(ab('pickup', 'protect', 'recover'), ''), holding(ab('pickup', ...STRIKES.slice(0, 2)), ''), holding(ab('pickup', 'protect'), ''), holding(ab('pickup', 'protect', 'tackle'), 'sitrusberry'),
		holding(ab('pickup', 'protect'), 'oranberry'), holding(ab('pickup', 'protect'), 'lumberry')],
		[it('sitrusberry', 'protect', 'recover'), it('leppaberry'), it('lumberry', 'toxic', 'willowisp'), it('oranberry', ...STRIKES.slice(0, 2)), it('focussash', ...STRIKES.slice(0, 2)), it('normalgem', 'tackle'), it('airballoon', 'protect', 'recover'),
			it('redcard'), it('ejectbutton'), it('whiteherb', 'swordsdance'), it('weaknesspolicy', 'protect'), it('chilanberry'), it('occaberry'), it('boosterenergy'), m('earthquake', 'closecombat', 'thunderbolt', 'icebeam')]],
	// Hyperspace Fury: Hoopa fails with `[forme]`, Hoopa-Unbound uses it, another species fails without it
	[[free(sp('hoopa', 'hyperspacefury', 'psychic', 'nastyplot')), free(sp('hoopa', 'hyperspacefury')), sp('hoopaunbound', 'hyperspacefury', 'psychic'), sp('hoopaunbound', 'hyperspacefury', 'protect', 'nastyplot'), free(m('hyperspacefury', 'protect')),
		free(m('hyperspacefury', 'earthquake', 'recover')), free(sp('zoroark', 'hyperspacefury', 'nastyplot'))],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('protect', 'recover', 'toxic', 'substitute'), m('uturn', 'voltswitch', 'flipturn', 'partingshot'), ab('intimidate', 'tackle')]],
	// Shaymin-Sky against the freezing moves, with Serene Grace behind them (twice the chance) and snow for Blizzard
	[[sp('shayminsky', 'airslash', 'seedflare', 'protect'), sp('shayminsky', 'airslash', 'substitute', 'earthpower'), sp('shayminsky', 'leechseed', 'protect', 'recover'), sp('shayminsky', 'airslash')],
		[m('icebeam', 'blizzard', 'snowscape', 'protect'), m('icebeam', 'icepunch', 'protect', 'recover'), m('freezedry', 'icefang', 'protect', 'recover'), m('powdersnow', 'blizzard', 'protect'), ab('serenegrace', 'icepunch', 'protect', 'recover'),
			ab('serenegrace', 'icebeam', 'protect', 'recover'), ab('serenegrace', 'freezedry'), sp('jirachi', 'icepunch', 'protect', 'wish'), m('triattack', 'icebeam', 'protect')]],
	// Dancer copying a dance move while it must recharge (battle-actions.ts 329-342): the copy runs BeforeMove first and ends the recharge, so the Pokemon's own recharge
	// action then pays no PP and says `cant nopp recharge`; found by a property of the long tier, not by any set before
	[[free(sp('oricorio', 'hydrocannon', 'protect')), free(sp('oricorio', 'hyperbeam')), free(sp('oricorio', 'gigaimpact', 'protect')), free(sp('oricorio', 'frenzyplant')), free(sp('oricorio', 'blastburn', 'roost')),
		free(sp('oricorio', 'rockwrecker'))],
		[m('swordsdance', 'tackle'), m('dragondance', 'protect'), m('quiverdance', 'protect'), m('featherdance'), m('fierydance'), m('petaldance'), m('revelationdance'), m('victorydance'), m('aquastep'), m('teeterdance'),
			m('swordsdance', 'dragondance', 'quiverdance', 'protect')]],
];

// ---------------------------------------------------------------------------
// The coverage targets

// A campaign set with the target written in, for a target no species learns or has (and for a species the generator's lists leave out): the validator is not asked.
function writeInto(rnd, set, kind, id) {
	const int = (n) => Math.floor(rnd() * n);
	if (kind === 'moves') {
		set.moves = [id, ...set.moves.filter(x => toID(x) !== id)].slice(0, 4);
	} else if (kind === 'abilities') {
		set.ability = id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
	} else if (kind === 'items') {
		set.item = id ? dex.items.get(id).name : '';
	} else {
		const species = dex.species.get(id);
		set.species = species.name;
		const abilities = [...new Set(Object.values(species.abilities))];
		set.ability = abilities[int(abilities.length)];
		const required = species.requiredItems && species.requiredItems.map(n => dex.items.get(n));
		if (required && required.length) set.item = required[int(required.length)].name;
		if (species.requiredMove) set.moves = [toID(species.requiredMove), ...set.moves.filter(x => toID(x) !== toID(species.requiredMove))].slice(0, 4);
		set.teraType = species.requiredTeraType || set.teraType;
		set.gender = species.gender || set.gender;
		set.name = '';
	}
	return set;
}

// the set that carries the target: validated when a species can have it
function coverSet(rnd, slotSet, kind, id) {
	let entry;
	if (kind === 'moves') entry = m(id);
	else if (kind === 'abilities') entry = id === 'noability' ? null : ab(id);
	else if (kind === 'items') entry = it(id);
	else entry = sp(id);
	const set = entry ? themedSet(rnd, entry) : null;
	// a species the whole-dex list leaves out (a forme, or one that the validator turns down) is written in; so is anything no species has
	if (set && (kind !== 'moves' || set.moves.map(toID).includes(id)) && (kind !== 'species' || toID(set.species) === id) && (kind !== 'abilities' || toID(set.ability) === id) &&
		(kind !== 'items' || toID(set.item) === id)) { tally.coverValidated++; return set; }
	tally.coverWritten++;
	return writeInto(rnd, JSON.parse(JSON.stringify(slotSet)), kind, id);
}

// An ability the engine does not accept (Shedinja's Wonder Guard: the species is accepted, the ability is not) is replaced by one it does, as slice 3's Shedinja sets
// were. A set that already has an accepted one is left as it is, and the draw is made only then, so that the other seeds do not change.
const poolAbilities = new Set(pool.abilities);
function acceptedAbility(rnd, set) {
	if (!poolAbilities.size || poolAbilities.has(toID(set.ability) || 'noability')) return set;
	const list = pool.abilities.filter(a => a !== 'noability');
	set.ability = dex.abilities.get(list[Math.floor(rnd() * list.length)]).name;
	return set;
}

// seeds in ten: the first three are themed
const THEMED = 3;
const isThemed = (i) => i % 10 < THEMED;
const themedBefore = (i) => THEMED * Math.floor(i / 10) + Math.min(i % 10, THEMED);

function transform(scenario, seed) {
	const rnd = campaign.mulberry32(seed * 2654435761 + 535353);
	const i = seed - SET_FIRST_SEED;
	if (i < 0) throw new Error(`seed ${seed} is below the set's first seed ${SET_FIRST_SEED}`);
	if (isThemed(i)) {
		// (the Dancer group takes the themed seeds with i % 10 === 2 and an i divided by ten that is a multiple of three: a thirtieth of the set; the other four are drawn
		// as before the Dancer group was added, so that the traces they gave are the same)
		const dancer = i % 10 === 2 && Math.floor(i / 10) % 3 === 0;
		const gi = process.env.VIEWZ_GROUP ? parseInt(process.env.VIEWZ_GROUP, 10) : dancer ? GROUPS.length - 1 : Math.floor(rnd() * (GROUPS.length - 1));
		tally.groups[gi]++;
		const flip = rnd() < 0.5;
		const lists = flip ? [GROUPS[gi][1], GROUPS[gi][0]] : GROUPS[gi];
		for (let side = 0; side < 2; side++) {
			const team = scenario.teams[side];
			for (let slot = 0; slot < team.length; slot++) {
				const entry = lists[side][Math.floor(rnd() * lists[side].length)];
				const set = themedSet(rnd, entry);
				if (set) { team[slot] = acceptedAbility(rnd, set); tally.replaced++; }
			}
		}
		return;
	}
	const j = i - themedBefore(i);
	const targets = [['moves', pool.moves], ['species', pool.species], ['abilities', pool.abilities], ['items', pool.items]];
	// four distinct slots of the twelve
	const slots = [];
	while (slots.length < targets.length) { const s = Math.floor(rnd() * 12); if (!slots.includes(s)) slots.push(s); }
	targets.forEach(([kind, list], k) => {
		if (!list.length) return;
		const id = list[j % list.length];
		const side = slots[k] < 6 ? 0 : 1, slot = slots[k] % 6;
		scenario.teams[side][slot] = acceptedAbility(rnd, coverSet(rnd, scenario.teams[side][slot], kind, id));
		tally.cover[kind]++;
	});
}

// the entries must name things Showdown knows
for (const g of GROUPS) for (const list of g) for (const e of list) {
	for (const mv of e.moves || []) if (!dex.moves.get(mv).exists) throw new Error(`unknown move ${mv}`);
	if (e.ability && !dex.abilities.get(e.ability).exists) throw new Error(`unknown ability ${e.ability}`);
	if (e.item && !dex.items.get(e.item).exists) throw new Error(`unknown item ${e.item}`);
	if (e.species && !dex.species.get(e.species).exists) throw new Error(`unknown species ${e.species}`);
}

campaign.config.set = 'viewz';
campaign.config.rejectRate = 0.2;
campaign.config.transform = transform;
// (the first seed defaults to the set's own, not to gen-campaign.js's 1, which the transform refuses; one below it is refused here, before anything is recorded)
if (process.argv[5] === undefined) process.argv[5] = String(SET_FIRST_SEED);
if (!(parseInt(process.argv[5], 10) >= SET_FIRST_SEED)) throw new Error(`firstSeed ${process.argv[5]} is below the set's first seed ${SET_FIRST_SEED}`);
process.on('exit', () => console.error(`VIEWZ_TALLY ${JSON.stringify(tally)}`));
campaign.main();
