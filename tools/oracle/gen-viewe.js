#!/usr/bin/env node
'use strict';
// The set `viewe` (the per-player view slice, lane v-e: items, abilities, formes and text): up to 1,000 campaign-style battles (gen-campaign.js) in which the
// teams are weighted towards the rare sites of the lines of `-item`, `-enditem`, `-ability`, `-endability`, `-transform`, `-formechange`, `detailschange`,
// `replace`, `-terastallize`, `-hint` and `-message`: the items that change hands or are used up, the abilities that announce themselves or are taken, the
// formes that change, Illusion and its breaking, Transform and Imposter, each paired with what makes it happen.
//
// Each seed draws one group below (a list of sets for side A and one for side B that meet in play). Each slot of each team is then, with probability
// 1/2 (1 for the groups marked full below), replaced by a set built from a random entry of its side's list: a species that the validator accepts with the entry's ability, item and moves
// (the rest of its moves from its learnset), the other fields as the campaign chooses them. The sides are assigned to A and B at random. The rest of
// the team is the campaign's own. Recorded with the battle log and the players' requests, as view0 and viewa.
//
// Two seeds in a thousand (`seed % 499 === 0`) are the turn limit's battle instead: both teams are Pokemon that only use Splash, so that no damage is
// dealt and nobody becomes stale, and the battle runs on to turn 1001, where Showdown ties it (the `bigerror` warnings from turn 500 and the `message` line).
//
// Usage: node gen-viewe.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewe-pool.json`. Set with firstSeed 15001 (not the seeds of the other view sets).
// Output: <outDir>/viewe-<seed>.json and viewe-{moves,species,abilities,items}.json.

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

const m = (...moves) => ({ moves });
const ab = (ability, ...moves) => ({ ability, moves });
const it = (item, ...moves) => ({ item, moves });
const sp = (species, ...moves) => ({ species, moves });
// `tera`: a Tera type the set gets
const tera = (entry, teraType) => Object.assign({}, entry, { teraType });

// The groups: [side A's entries, side B's entries]
const GROUPS = [
	// Illusion (the disguise's ident, `replace` and `-end` when it breaks) against what breaks it: damage, Neutralizing Gas, a Terastallization; and a Pokemon whose Illusion hides Ogerpon or Terapagos
	[[ab('illusion'), ab('illusion', 'knockoff', 'uturn'), ab('illusion', 'trick'), sp('zoroark', 'flamethrower', 'nastyplot'), sp('zoroarkhisui', 'bittermalice', 'shadowball')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), ab('neutralizinggas', 'toxic'), m('knockoff', 'thief', 'trick', 'switcheroo'), ab('moldbreaker', 'earthquake', 'closecombat'), ab('magicbounce', 'taunt'), sp('ogerpon', 'ivycudgel', 'swordsdance'), sp('terapagos', 'tackle')]],
	// Imposter and Transform: the Focus Energy volatile that is copied (`[silent]` `-start`), then `-transform`, also against a Terastallized target and Illusion
	[[ab('imposter'), sp('ditto', 'transform'), sp('mew', 'transform', 'focusenergy'), m('transform', 'protect')],
		[m('focusenergy', 'tackle', 'protect', 'recover'), m('focusenergy', 'closecombat', 'swordsdance', 'roost'), sp('ogerpon', 'ivycudgel'), sp('mimikyu', 'shadowclaw'), ab('illusion'), m('swordsdance', 'calmmind', 'recover')]],
	// abilities taken, given and swapped: the `-ability` line with the old ability and `[from]`, Ability Shield's `-ability` before its `-block`, Gastro Acid's `-endability`
	[[m('skillswap', 'protect', 'recover'), m('roleplay', 'protect', 'recover'), m('entrainment', 'protect', 'recover'), m('worryseed', 'protect', 'recover'), m('simplebeam', 'protect', 'recover'), m('doodle', 'protect', 'recover'),
		m('gastroacid', 'protect', 'recover'), ab('trace'), ab('trace', 'protect'), ab('lingeringaroma'), ab('moldbreaker', 'skillswap', 'gastroacid')],
		[it('abilityshield', 'recover', 'protect'), it('abilityshield'), ab('intimidate'), ab('pressure'), ab('moxie'), ab('levitate'), ab('sturdy'), ab('lingeringaroma'), ab('trace'), ab('neutralizinggas')]],
	// the abilities that announce themselves when the Pokemon comes in (`-ability`), against each other and Skill Swap
	[[ab('intimidate'), ab('pressure'), ab('moldbreaker'), ab('teravolt'), ab('turboblaze'), ab('comatose'), ab('asoneglastrier'), ab('asonespectrier'), ab('unnerve'), ab('airlock'), ab('cloudnine'), ab('neutralizinggas'),
		ab('swordofruin'), ab('tabletsofruin'), ab('vesselofruin'), ab('beadsofruin'), ab('supersweetsyrup'), ab('anticipation'), ab('frisk'), ab('forewarn')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('fissure', 'earthquake', 'tackle'), m('closecombat', 'knockoff', 'thief', 'trick'), ab('intimidate'), ab('trace'), ab('unnerve'), m('skillswap', 'recover', 'protect'), m('uturn', 'voltswitch', 'flipturn', 'partingshot')]],
	// the abilities that boost or lower a stage when a thing happens (the first boost line names the ability: `-ability` `boost`), also against Contrary and Mirror Armor
	[[ab('moody'), ab('weakarmor'), ab('stamina'), ab('speedboost'), ab('defiant'), ab('competitive'), ab('justified'), ab('moxie'), ab('download'), ab('lightningrod'), ab('sapsipper'), ab('stormdrain'), ab('rattled'), ab('soulheart'), ab('angerpoint'),
		ab('steamengine'), ab('windrider'), ab('motordrive'), ab('berserk'), ab('angershell'), ab('mirrorarmor'), ab('guarddog'), ab('wellbakedbody'), ab('thermalexchange'), ab('opportunist'), ab('intrepidsword'), ab('dauntlessshield')],
		[ab('intimidate'), m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('dragondance', 'swordsdance', 'quiverdance'), ab('contrary'), ab('simple'), m('dragonpulse', 'darkpulse', 'tackle'), ab('moldbreaker', 'earthquake', 'closecombat')]],
	// Gooey, Tangling Hair, Sturdy, Mirror Armor, Anger Point (the setboost branch: no `-ability` line), Cotton-like contact abilities
	[[ab('gooey'), ab('tanglinghair'), ab('sturdy'), ab('mirrorarmor'), ab('angerpoint'), ab('roughskin')],
		[m('closecombat', 'ironhead', 'uturn', 'flareblitz'), m('earthquake', 'bulldoze', 'tackle', 'extremespeed'), m('fissure', 'earthquake', 'tackle'), m('stoneedge', 'closecombat', 'frostbreath', 'stormthrow'), ab('intimidate'), m('icywind', 'electroweb', 'growl', 'confide')]],
	// items that change hands or are used up by a move: Trick, Switcheroo, Thief, Covet, Knock Off, Fling, Bug Bite, Pluck, Incinerate, Corrosive Gas, Recycle
	[[m('trick', 'protect', 'recover'), m('switcheroo', 'protect', 'recover'), m('thief', 'protect', 'recover'), m('covet', 'protect', 'recover'), m('knockoff', 'protect'), m('fling', 'protect'), m('bugbite', 'protect'), m('pluck', 'protect'),
		m('incinerate', 'protect'), m('corrosivegas', 'protect'), m('recycle', 'protect', 'recover'), ab('magician', 'tackle'), ab('pickpocket'), ab('harvest'), ab('pickup'), ab('cudchew')],
		[it('sitrusberry', 'recover', 'protect'), it('lumberry', 'recover'), it('leppaberry', 'protect', 'recover'), it('chilanberry'), it('occaberry'), it('normalgem'), it('airballoon'), it('redcard'), it('ejectbutton'), it('whiteherb'), it('boosterenergy'),
			it('choicescarf'), it('leftovers'), it('lifeorb'), ab('stickyhold'), ab('frisk'), ab('pickpocket'), ab('magician', 'tackle')]],
	// berries and the abilities and moves that eat them again (Harvest, Recycle, Cud Chew, Pickup against a foe that used its item), and the resist berries
	[[ab('harvest', 'protect', 'recover'), ab('pickup', 'protect'), ab('cudchew', 'protect', 'recover'), m('recycle', 'protect', 'recover'), it('sitrusberry'), it('lumberry'), it('leppaberry'), it('micleberry', 'closecombat'), it('custapberry'), it('jabocaberry'), it('rowapberry'),
		it('enigmaberry'), it('kebiaberry'), it('chilanberry'), it('babiriberry'), it('colburberry'), it('habanberry'), it('passhoberry'), it('payapaberry'), it('rindoberry'), it('shucaberry'), it('tangaberry'), it('wacanberry'), it('yacheberry')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('bugbite', 'pluck', 'fling', 'knockoff'), m('tackle', 'quickattack', 'bodyslam', 'doubleedge'), m('stealthrock', 'spikes', 'toxicspikes', 'stickyweb'), m('toxic', 'willowisp', 'thunderwave')]],
	// Air Balloon (`-item` when it comes in, `-enditem` when it pops), under Gravity and against Klutz
	[[it('airballoon'), it('airballoon', 'protect', 'recover'), tera(it('airballoon'), 'Flying')], [m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('gravity', 'earthquake'), m('knockoff', 'thief', 'trick'), ab('klutz'), m('bulldoze', 'rockslide', 'surf', 'electroweb')]],
	// Frisk, Anticipation and Forewarn against the items and moves they read
	[[ab('frisk'), ab('anticipation'), ab('forewarn')], [it('leftovers', 'earthquake', 'icebeam'), it('sitrusberry', 'fissure'), it('choicescarf', 'closecombat', 'earthquake'), it('lifeorb', 'knockoff', 'thunderbolt'), m('fissure', 'guillotine', 'horndrill'), m('closecombat', 'earthquake', 'iceshard', 'bodyslam')]],
	// forme changes: Mimikyu's Disguise, Minior's Shields Down, Eiscue, Morpeko, Palafin, Cramorant (Surf and Dive, then a hit), Shaymin frozen, Meloetta's Relic Song
	[[sp('mimikyu', 'shadowclaw', 'woodhammer'), sp('minior', 'shellsmash', 'acrobatics'), sp('eiscue', 'iciclecrash', 'liquidation'), sp('morpeko', 'aurawheel', 'protect'), sp('palafin', 'jetpunch', 'closecombat'), sp('cramorant', 'surf', 'dive', 'bravebird'),
		sp('cramorant', 'surf'), sp('shayminsky', 'airslash', 'seedflare'), sp('meloetta', 'relicsong', 'closecombat'), sp('mimikyu', 'trick'), sp('minior', 'earthquake')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('willowisp', 'thunderwave', 'toxic', 'icebeam'), m('hail', 'snowscape', 'blizzard', 'icebeam'), m('icebeam', 'blizzard', 'freezedry', 'iceshard'), m('tackle', 'quickattack', 'extremespeed', 'bodyslam'), ab('intimidate')]],
	[[sp('cramorant', 'surf', 'dive')], [m('tackle', 'quickattack', 'bodyslam', 'icebeam'), m('thunderbolt', 'icebeam', 'surf'), ab('roughskin')]],
	// the Tera formes: Ogerpon (any Tera type, the Fire, Grass, Rock and Water ones change it, the others give a hint), Terapagos (Stellar), Zacian and Zamazenta's crowns, Illusion over them
	[[tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Dark'), tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Water'), tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Fire'), tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Rock'),
		tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Grass'), tera(sp('ogerpon', 'ivycudgel', 'swordsdance'), 'Normal'), tera(sp('terapagos', 'tackle', 'earthpower'), 'Stellar'), sp('zacian'), sp('zamazenta'),
		sp('zoroark', 'flamethrower', 'nastyplot'), sp('darkrai', 'darkvoid', 'nastyplot'), sp('hoopaunbound', 'hyperspacefury', 'psychic')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('sunnyday', 'raindance', 'sandstorm', 'snowscape'), m('electricterrain', 'psychicterrain', 'grassyterrain', 'mistyterrain'), m('stealthrock', 'spikes', 'toxicspikes', 'stickyweb')]],
	// Terastallization of every type, Roost by a Terastallized Flying type, Tera Blast
	[[tera(m('roost', 'airslash', 'tackle'), 'Flying'), tera(m('roost', 'protect'), 'Normal'), tera(m('terablast', 'recover'), 'Stellar'), tera(m('terablast', 'recover'), 'Fire'), m('tackle', 'quickattack'), m('psychic', 'calmmind', 'recover')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('tackle', 'quickattack', 'bodyslam', 'doubleedge')]],
	// the hints: Fake Out and First Impression after the first turn, Prankster against a Dark type (also a disguised one), Aura Wheel and Dark Void and Hyperspace Fury called by a Pokemon that cannot use them (Metronome, Copycat, Sleep Talk, Mimic, Sketch, Doodle)
	[[m('fakeout', 'protect', 'recover'), m('firstimpression', 'protect', 'recover'), ab('prankster', 'taunt', 'thunderwave', 'willowisp'), ab('prankster', 'toxic', 'swagger', 'encore'), m('metronome', 'protect', 'recover'), m('metronome'),
		m('copycat', 'protect'), m('sleeptalk', 'rest', 'protect')],
		[sp('morpeko', 'aurawheel', 'protect'), sp('darkrai', 'darkvoid', 'protect'), ab('prankster', 'taunt'), ab('illusion'), sp('bisharp', 'knockoff'), sp('sneasel', 'knockoff'), m('metronome', 'protect'), m('doodle', 'sketch', 'mimic', 'recover')]],
	// Shell Side Arm (the category hint), Psychic Terrain against priority and an airborne target, Rising Voltage in Electric Terrain, Body Press under Wonder Room
	[[m('shellsidearm', 'recover', 'protect'), m('psychicterrain', 'quickattack', 'extremespeed', 'protect'), m('electricterrain', 'risingvoltage', 'protect'), m('wonderroom', 'bodypress', 'protect'), m('bodypress', 'ironhead', 'recover')],
		[m('earthquake', 'closecombat', 'thunderbolt', 'icebeam'), m('quickattack', 'extremespeed', 'aquajet', 'suckerpunch'), m('electricterrain', 'risingvoltage', 'thunderbolt'), m('substitute', 'protect', 'recover'), ab('levitate', 'protect')]],
	// Future Sight, Doom Desire and Wish, with Pokemon that fall to them
	[[m('futuresight', 'doomdesire', 'protect', 'recover'), m('wish', 'protect', 'recover'), m('wish', 'futuresight', 'protect'), m('futuresight', 'wish', 'recover')], [m('protect', 'recover', 'toxic', 'substitute'), m('earthquake', 'closecombat', 'protect'), m('uturn', 'voltswitch', 'flipturn', 'partingshot')]],
	// stalling teams that go on for hundreds of turns, with the moves whose slot conditions or items matter on turn 255 (Wish, Future Sight)
	[[m('wish', 'protect', 'recover', 'toxic'), m('futuresight', 'protect', 'recover', 'toxic'), m('wish', 'futuresight', 'doomdesire', 'protect'), m('recover', 'protect', 'wish', 'splash')],
		[m('recover', 'protect', 'toxic', 'wish'), m('futuresight', 'recover', 'protect', 'splash'), m('protect', 'recover', 'splash', 'wish')]],
];

// the group of the Tera formes: Terastallization is chosen nearly whenever it is offered, so that an Ogerpon whose Tera type gives the hint, and a Terapagos, take it
for (const g of GROUPS) if (/ogerpon/.test(JSON.stringify(g)) && /terapagos/.test(JSON.stringify(g)) && /zacian/.test(JSON.stringify(g))) g.teraChance = 0.9;
// the groups whose lines need the pair to meet (what is taken against what takes it, a stalling pair) fill every slot of both teams
for (const g of GROUPS) if (/skillswap|abilityshield|illusion|imposter|sitrus|airballoon|aurawheel|cramorant|ogerpon/.test(JSON.stringify(g))) g.full = true;
// the stalling group runs long: more of them
GROUPS.push(GROUPS[GROUPS.length - 1], GROUPS[GROUPS.length - 1]);
// the item and ability groups are the commonest sites
GROUPS.push(GROUPS[6], GROUPS[3], GROUPS[4], GROUPS[0]);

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

// the species that can have the entry (named, or with an ability of its own and every move in its learnset)
const candidateCache = new Map();
function candidates(entry) {
	const key = JSON.stringify(entry);
	let r = candidateCache.get(key);
	if (r) return r;
	r = SPECIES.filter(s => {
		if (entry.species && s.id !== entry.species) return false;
		if (entry.ability && !Object.values(s.abilities).map(toID).includes(entry.ability)) return false;
		const l = new Set(learnable(s));
		return entry.moves.every(mv => l.has(mv));
	});
	candidateCache.set(key, r);
	return r;
}

function themedSet(rnd, entry, tally) {
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	let cands = candidates(entry);
	let moves = entry.moves;
	if (!cands.length) {
		// no species has every move: keep the first moves that some species has with the ability, and fill the rest from the learnset
		for (let k = entry.moves.length - 1; k >= 0 && !cands.length; k--) {
			moves = entry.moves.slice(0, k);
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
		const pool = learnable(species);
		while (chosen.size < Math.min(4, Math.max(pool.length, chosen.size))) chosen.add(pick(pool));
		set.moves = [...chosen];
		const required = species.requiredItems && species.requiredItems.map(n => dex.items.get(n)).filter(i => !i.isNonstandard);
		set.item = required && required.length ? pick(required).name : entry.item ? dex.items.get(entry.item).name : pick(ITEMS).name;
		set.nature = pick(NATURES);
		const evs = {};
		let left = 510;
		for (const s of STATS.slice().sort(() => rnd() - 0.5)) { const ev = Math.min(Math.min(252, left), int(64) * 4); evs[s] = ev; left -= ev; }
		if (STATS.every(s => evs[s] === 0)) evs[pick(STATS)] = 4;
		set.evs = evs;
		const ivs = {};
		for (const s of STATS) ivs[s] = 31;
		set.ivs = ivs;
		set.level = 100;
		set.teraType = species.requiredTeraType || entry.teraType || pick(TYPES);
		if (species.gender) { if (int(2) === 0) set.gender = species.gender; } else { const g = int(3); if (g < 2) set.gender = g === 0 ? 'M' : 'F'; }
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

const themeTally = { replaced: 0, noCandidates: {}, themeRejects: 0, themeGaveUp: {}, groups: GROUPS.map(() => 0), limitBattles: 0 };

// the turn limit's battle: six different Pokemon a side that only use Splash (no damage, no staleness), run to turn 1001
function limitBattle(scenario) {
	const splasher = (speciesName) => {
		const species = dex.species.get(speciesName);
		return { name: '', species: species.name, ability: Object.values(species.abilities)[0], moves: ['splash'], item: '', nature: 'Hardy', evs: { hp: 4 },
			ivs: { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 }, level: 100, teraType: species.types[0] };
	};
	scenario.teams = [['Magikarp', 'Feebas', 'Luvdisc', 'Clefairy', 'Marill', 'Hoppip'], ['Horsea', 'Poliwag', 'Spoink', 'Delibird', 'Azurill', 'Cleffa']].map(names => names.map(splasher));
	scenario.maxTurns = 1010;
	scenario.tera = false;
}

function transform(scenario, seed) {
	const rnd = campaign.mulberry32(seed * 2654435761 + 535353);
	if (seed % 499 === 0) { themeTally.limitBattles++; limitBattle(scenario); return; }
	// (VIEWE_GROUP=<index> draws that one group only, for trying a group out)
	const gi = process.env.VIEWE_GROUP ? parseInt(process.env.VIEWE_GROUP, 10) : Math.floor(rnd() * GROUPS.length);
	themeTally.groups[gi]++;
	if (GROUPS[gi].teraChance) scenario.teraChance = GROUPS[gi].teraChance;
	const flip = rnd() < 0.5;
	const lists = flip ? [GROUPS[gi][1], GROUPS[gi][0]] : GROUPS[gi];
	for (let side = 0; side < 2; side++) {
		const team = scenario.teams[side];
		for (let slot = 0; slot < team.length; slot++) {
			if (rnd() >= (GROUPS[gi].full ? 1 : 0.5)) continue;
			const entry = lists[side][Math.floor(rnd() * lists[side].length)];
			const set = themedSet(rnd, entry, themeTally);
			if (set) { team[slot] = set; themeTally.replaced++; }
		}
	}
}

// the entries must name things Showdown knows
for (const g of GROUPS) for (const list of g) for (const e of list) {
	for (const mv of e.moves || []) if (!dex.moves.get(mv).exists) throw new Error(`unknown move ${mv}`);
	if (e.ability && !dex.abilities.get(e.ability).exists) throw new Error(`unknown ability ${e.ability}`);
	if (e.item && !dex.items.get(e.item).exists) throw new Error(`unknown item ${e.item}`);
	if (e.species && !dex.species.get(e.species).exists) throw new Error(`unknown species ${e.species}`);
}

campaign.config.set = 'viewe';
campaign.config.transform = transform;
process.on('exit', () => console.error(`VIEWE_THEMES ${JSON.stringify(themeTally)}`));
campaign.main();
