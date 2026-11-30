#!/usr/bin/env node
'use strict';
// The set `viewd` (the per-player view slice, lane v-d: field and activations): up to 1,000 campaign-style battles (gen-campaign.js) in which the
// teams are weighted towards the rare sites of the field and activation lines (`-activate`, `-sidestart`, `-sideend`, `-fieldstart`, `-weather`,
// `-singleturn`, ...): the abilities, items and moves that act in a way a line tells (an ability that cures a status it was given, Magic Guard against
// an ability's damage, Protective Pads, Feint against Protect, the sweeps of the hazards, Skill Swap, ...), each paired with what makes it act.
//
// Each seed draws one group below (a list of sets for side A and one for side B that meet in play). Each slot of each team is then, with probability
// 1/2 (1 for the groups marked full below), replaced by a set built from a random entry of its side's list: a species that the validator accepts with the entry's ability, item and moves
// (the rest of its moves from its learnset), the other fields as the campaign chooses them. The sides are assigned to A and B at random. The rest of
// the team is the campaign's own. Recorded with the battle log and the players' requests, as view0 and viewa.
//
// Usage: node gen-viewd.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewd-pool.json`. Set with firstSeed 13001 (not the seeds of the other view sets).
// Output: <outDir>/viewd-<seed>.json and viewd-{moves,species,abilities,items}.json.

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
// `tera`: a Tera type the set gets (Flower Veil protects Grass types: a Florges that Terastallizes into one)
const tera = (entry, teraType) => Object.assign({}, entry, { teraType });

// The groups: [side A's entries, side B's entries]
const GROUPS = [
	// the abilities that cure a status or a volatile when the Pokemon has it (Update): it gets the status past the ability (Mold Breaker, Teravolt, Turboblaze), or gets the
	// ability after it (Skill Swap, Role Play, Entrainment, Worry Seed, Simple Beam, Doodle), or under Neutralizing Gas
	[[ab('immunity'), ab('limber'), ab('insomnia'), ab('vitalspirit'), ab('waterveil'), ab('waterbubble'), ab('thermalexchange'), ab('magmaarmor')],
		[ab('moldbreaker', 'thunderwave'), ab('moldbreaker', 'toxic'), ab('moldbreaker', 'willowisp'), ab('moldbreaker', 'spore'), ab('moldbreaker', 'sleeppowder'), ab('moldbreaker', 'glare'), ab('moldbreaker', 'hypnosis'),
			ab('teravolt', 'toxic'), ab('teravolt', 'thunderwave'), ab('turboblaze', 'willowisp'), ab('turboblaze', 'toxic'), ab('neutralizinggas', 'toxic'), ab('neutralizinggas', 'willowisp'), ab('neutralizinggas', 'thunderwave'), ab('neutralizinggas', 'spore'),
			ab('moldbreaker', 'icebeam'), ab('moldbreaker', 'blizzard'), ab('moldbreaker', 'icepunch'), ab('moldbreaker', 'freezedry'), ab('neutralizinggas', 'icebeam'), ab('neutralizinggas', 'blizzard'),
			m('toxic', 'willowisp', 'thunderwave', 'skillswap'), m('toxic', 'spore', 'roleplay', 'entrainment')]],
	[[ab('owntempo'), ab('oblivious')], [ab('moldbreaker', 'confuseray'), ab('moldbreaker', 'attract'), ab('moldbreaker', 'taunt'), ab('moldbreaker', 'swagger'), ab('moldbreaker', 'supersonic'), ab('teravolt', 'attract'), ab('teravolt', 'taunt'), ab('turboblaze', 'attract'), ab('turboblaze', 'confuseray'),
			ab('neutralizinggas', 'confuseray'), ab('neutralizinggas', 'attract'), ab('neutralizinggas', 'taunt')]],
	[[m('toxic', 'willowisp', 'spore', 'confuseray'), m('thunderwave', 'sleeppowder', 'attract', 'taunt')], [m('skillswap', 'protect'), ab('insomnia', 'worryseed'), m('roleplay', 'entrainment', 'simplebeam', 'doodle'), ab('trace'), ab('immunity', 'skillswap'), ab('limber', 'skillswap')]],
	// Magic Guard against the damage that an ability does (Rough Skin, Iron Barbs, Liquid Ooze, Aftermath) and Protective Pads against the contact abilities
	[[ab('magicguard', 'knockoff'), ab('magicguard', 'doubleedge'), ab('magicguard', 'icepunch'), ab('magicguard', 'bodyslam'), ab('magicguard', 'firepunch'), it('protectivepads', 'closecombat', 'ironhead', 'uturn'), it('protectivepads', 'flareblitz', 'woodhammer', 'dragonclaw')],
		[ab('roughskin'), ab('ironbarbs'), ab('gooey'), ab('tanglinghair'), ab('aftermath', 'explosion', 'protect'), ab('liquidooze', 'gigadrain', 'leechseed', 'drainpunch'), ab('lingeringaroma')]],
	[[m('closecombat', 'ironhead', 'uturn', 'flareblitz'), m('drainpunch', 'gigadrain', 'leechseed', 'tackle'), ab('moldbreaker', 'closecombat', 'woodhammer', 'knockoff')],
		[ab('roughskin', 'protect', 'recover'), ab('ironbarbs', 'protect', 'recover'), ab('gooey'), ab('tanglinghair'), ab('aftermath'), ab('liquidooze'), ab('lingeringaroma'), ab('magicguard', 'leechseed', 'toxic')]],
	// Safety Goggles and powder moves
	[[it('safetygoggles'), it('safetygoggles', 'protect', 'recover'), ab('overcoat', 'recover')], [m('spore', 'sleeppowder', 'stunspore', 'poisonpowder'), m('ragepowder', 'spore', 'protect'), ab('moldbreaker', 'spore', 'stunspore')]],
	// Feint and the other moves that break Protect, against the moves that protect
	[[m('feint', 'phantomforce', 'shadowforce', 'hyperspacefury'), m('feint', 'quickattack', 'extremespeed', 'earthquake'), m('feint', 'protect', 'substitute'), m('hyperspacehole', 'shadowforce', 'feint')],
		[m('protect', 'spikyshield', 'banefulbunker', 'burningbulwark'), m('quickguard', 'wideguard', 'protect', 'silktrap'), m('wideguard', 'protect', 'recover'), m('quickguard', 'protect', 'substitute'), m('endure', 'protect', 'recover')]],
	// Quick Guard and Wide Guard against priority and spread moves
	[[m('quickguard', 'wideguard', 'protect', 'recover'), m('quickguard', 'protect', 'endure'), m('wideguard', 'protect', 'endure')],
		[m('quickattack', 'extremespeed', 'aquajet', 'suckerpunch'), m('earthquake', 'surf', 'rockslide', 'bulldoze'), m('shadowsneak', 'machpunch', 'earthquake', 'discharge'), m('feint', 'earthquake', 'icywind', 'electroweb')]],
	// Eerie Spell, Spite and Speed Swap, with the moves they reach
	[[m('eeriespell', 'spite', 'speedswap', 'protect'), m('spite', 'psychic', 'recover', 'calmmind'), m('speedswap', 'trickroom', 'psychic', 'protect'), m('eeriespell', 'psychicnoise', 'calmmind')],
		[m('hyperbeam', 'recover', 'protect', 'tackle'), m('swordsdance', 'recover', 'rest', 'earthquake'), m('stealthrock', 'spikes', 'rapidspin', 'toxicspikes'), m('quickattack', 'closecombat', 'uturn')]],
	// Sketch and Skill Swap and Mummy, Lingering Aroma
	[[m('sketch'), m('sketch', 'protect', 'recover'), m('skillswap', 'recover', 'protect')], [m('closecombat', 'flareblitz', 'protect', 'recover'), m('earthquake', 'swordsdance', 'rest'), ab('lingeringaroma'), ab('levitate', 'skillswap', 'psychic')]],
	// forced switches against the abilities and moves that refuse them
	[[m('roar', 'whirlwind', 'dragontail', 'circlethrow'), m('roar', 'protect', 'recover'), m('whirlwind', 'substitute', 'recover')], [m('ingrain', 'recover', 'protect'), ab('guarddog'), ab('suctioncups'), m('ingrain', 'leechseed', 'synthesis'), ab('suctioncups', 'recover')]],
	// Destiny Bond and Instruct and Glaive Rush
	[[m('destinybond', 'shadowball', 'protect', 'recover'), m('destinybond', 'closecombat', 'tackle'), m('instruct', 'protect', 'recover', 'psychic'), m('glaiverush', 'protect', 'recover')],
		[m('earthquake', 'closecombat', 'hyperbeam', 'protect'), m('shadowball', 'swordsdance', 'protect'), m('futuresight', 'doomdesire', 'recover'), m('instruct', 'recover', 'protect')]],
	// Cud Chew and Ripen with the berries and Leftovers, Custap Berry, Leppa Berry, Focus Band
	[[ab('cudchew'), ab('ripen'), it('sitrusberry', 'recover', 'protect'), it('leppaberry', 'recover', 'protect'), it('custapberry', 'closecombat', 'recover'), it('focusband', 'protect', 'substitute')],
		[m('earthquake', 'closecombat', 'stealthrock', 'recover'), m('hyperbeam', 'icebeam', 'thunderbolt', 'flamethrower'), m('knockoff', 'thief', 'trick', 'switcheroo'), m('bugbite', 'pluck', 'fling', 'teatime')]],
	[[ab('ripen', 'recover', 'protect'), ab('cudchew', 'recover', 'protect'), it('leftovers', 'protect', 'recover'), it('berryjuice', 'protect', 'recover'), it('lumberry', 'toxic'), it('salacberry', 'recover')],
		[m('teatime', 'bugbite', 'pluck', 'fling'), m('stuffcheeks', 'earthquake', 'recover'), m('knockoff', 'thief', 'earthquake', 'closecombat')]],
	// the sweeps of the hazards and screens, Court Change, Fairy Lock, Tidy Up, Mortal Spin
	[[m('stealthrock', 'spikes', 'toxicspikes', 'stickyweb'), m('reflect', 'lightscreen', 'auroraveil', 'stealthrock'), m('mist', 'safeguard', 'tailwind', 'stealthrock'), m('courtchange', 'stealthrock', 'spikes', 'reflect')],
		[m('defog', 'rapidspin', 'mortalspin', 'tidyup'), m('courtchange', 'stealthrock', 'spikes', 'reflect'), m('rapidspin', 'protect', 'recover'), m('defog', 'protect', 'substitute'), m('brickbreak', 'psychicfangs', 'ragingbull', 'protect')]],
	[[m('fairylock', 'protect', 'recover', 'substitute'), m('fairylock', 'stealthrock', 'spikes'), m('trickroom', 'wonderroom', 'magicroom', 'gravity'), m('trickroom', 'protect', 'recover')],
		[m('fairylock', 'uturn', 'voltswitch', 'teleport'), m('tidyup', 'substitute', 'stealthrock'), m('mortalspin', 'stealthrock', 'spikes', 'toxicspikes'), m('magicroom', 'wonderroom', 'trickroom', 'protect')]],
	// Disguise, Ice Face, Battle Bond, Forewarn, Supreme Overlord
	[[ab('disguise'), ab('iceface'), ab('battlebond'), ab('forewarn'), ab('supremeoverlord'), ab('dancer', 'swordsdance', 'quiverdance')], [m('earthquake', 'closecombat', 'tackle', 'recover'), m('swordsdance', 'quiverdance', 'dragondance', 'fierydance'), ab('toxicdebris'), ab('synchronize')]],
	// Toxic Debris and Synchronize, Shed Skin, Hydration, Quick Draw, Quick Claw
	[[ab('toxicdebris', 'protect', 'recover'), ab('synchronize', 'protect', 'recover'), ab('shedskin', 'protect'), ab('hydration', 'raindance', 'protect'), ab('quickdraw'), it('quickclaw')],
		[m('earthquake', 'closecombat', 'toxic', 'willowisp'), m('thunderwave', 'toxic', 'raindance', 'protect'), m('hyperbeam', 'protect', 'recover')]],
];

// the cures by Update are the rarest lines: their groups are drawn twice as often
GROUPS.push(GROUPS[0], GROUPS[1], GROUPS[2]);
// the groups whose lines need the pair to meet (an ability that cures what a Mold Breaker user gave it, Magic Guard against Rough Skin, ...) fill every slot of both teams
for (const g of GROUPS) if (/immunity|owntempo|magicguard|cudchew|ripen|safetygoggles/.test(JSON.stringify(g))) g.full = true;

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

// the species that can have the entry (an ability of its own and every move in its learnset)
const candidateCache = new Map();
function candidates(entry) {
	const key = JSON.stringify(entry);
	let r = candidateCache.get(key);
	if (r) return r;
	r = SPECIES.filter(s => {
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
		// no species has every move: keep the first move that some species has with the ability, and fill the rest from the learnset
		for (let k = entry.moves.length - 1; k >= 1 && !cands.length; k--) {
			moves = entry.moves.slice(0, k);
			cands = candidates({ ability: entry.ability, moves });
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

const themeTally = { replaced: 0, noCandidates: {}, themeRejects: 0, themeGaveUp: {}, groups: GROUPS.map(() => 0) };

function transform(scenario, seed) {
	const rnd = campaign.mulberry32(seed * 2654435761 + 424243);
	const gi = Math.floor(rnd() * GROUPS.length);
	themeTally.groups[gi]++;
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
}

campaign.config.set = 'viewd';
campaign.config.transform = transform;
process.on('exit', () => console.error(`VIEWD_THEMES ${JSON.stringify(themeTally)}`));
campaign.main();
