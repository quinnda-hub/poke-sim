#!/usr/bin/env node
'use strict';
// The set `viewc` (the per-player view slice, lane v-c: stages and conditions): up to 1,000 campaign-style battles (gen-campaign.js) in which
// the teams are weighted towards the rare sites of the stage, status and condition lines (`-boost` and its family, `-status`, `-curestatus`,
// `-start`, `-end`): the moves, abilities and items that change stat stages, inflict and cure statuses, add and remove volatile conditions and
// change types, each paired with what meets them (a stat at its limit, a cure, a Substitute, a trap, a disguise).
//
// Each seed draws one group below (a list of sets for side A and one for side B that meet in play). Each slot of each team is then, with
// probability 1/2, replaced by a set built from a random entry of its side's list: a species that the validator accepts with the entry's
// ability, item and moves (the rest of its moves from its learnset), the other fields as the campaign chooses them. The sides are assigned to
// A and B at random. The rest of the team is the campaign's own. Recorded with the battle log and the players' requests, as view0 and viewa.
// The machinery (`themedSet`, `transform`) is gen-viewb.js's.
//
// Usage: node gen-viewc.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewc-pool.json`. Set with firstSeed 9001 (not the seeds of view0, viewa, viewb).
// Output: <outDir>/viewc-<seed>.json and viewc-{moves,species,abilities,items}.json.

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
// `tera`: a Tera type the set gets
const tera = (entry, teraType) => Object.assign({}, entry, { teraType });

// The groups: [side A's entries, side B's entries]
const GROUPS = [
	// stat boosters repeated until the stage caps (the zero change line), and what drops or inverts them
	[[m('swordsdance', 'bellydrum', 'dragondance', 'nastyplot'), m('shellsmash', 'coil', 'honeclaws', 'quiverdance'), m('shiftgear', 'workup', 'calmmind', 'bulkup'), m('curse', 'cosmicpower', 'acupressure', 'agility')],
		[m('haze', 'clearsmog', 'topsyturvy', 'psychup'), m('guardswap', 'powerswap', 'heartswap', 'psychup'), m('growl', 'screech', 'leer', 'charm'), m('partingshot', 'strengthsap', 'fakeout', 'closecombat')]],
	// Intimidate and its answers, abilities that react to a drop
	[[ab('intimidate', 'uturn'), ab('intimidate', 'partingshot'), ab('intimidate', 'voltswitch')],
		[ab('defiant'), ab('competitive'), ab('contrary'), ab('simple'), ab('clearbody'), ab('mirrorarmor'), ab('guarddog'), ab('whitesmoke'), it('whiteherb', 'closecombat', 'superpower', 'dracometeor', 'overheat'), it('mirrorherb', 'swordsdance')]],
	// Belly Drum, Anger Point, Shell Smash at the stage limits
	[[ab('angerpoint', 'bellydrum'), m('bellydrum', 'substitute', 'recover')], [m('frostbreath', 'stormthrow', 'wickedblow', 'surgingstrikes'), m('willowisp', 'toxic', 'swordsdance'), ab('intimidate', 'growl')]],
	// stat changes from the foe's hit: Weak Armor, Stamina, Steam Engine, Berserk, Justified, Competitive, Gooey, Tangling Hair, Wind Rider, Well-Baked Body
	[[ab('weakarmor'), ab('stamina'), ab('steamengine'), ab('berserk'), ab('justified'), ab('gooey'), ab('tanglinghair'), ab('windrider'), ab('wellbakedbody'), ab('thermalexchange')],
		[m('bodyslam', 'icywind', 'darkpulse', 'tailwind'), m('flamethrower', 'surf', 'electroweb', 'earthquake'), m('stoneedge', 'knockoff', 'closecombat', 'hurricane')]],
	// a held item that boosts or restores stages (Adrenaline Orb, Weakness Policy, White Herb, Eject Pack, Throat Spray, the berries), against what triggers it
	[[it('adrenalineorb'), it('weaknesspolicy', 'protect'), it('whiteherb', 'shellsmash', 'closecombat', 'dracometeor'), it('ejectpack', 'uturn'), it('throatspray', 'hypervoice', 'boomburst'), it('salacberry', 'substitute'),
		it('ganlonberry'), it('liechiberry'), it('petayaberry'), it('apicotberry'), it('starfberry'), it('keeberry'), it('marangaberry'), it('boosterenergy')],
		[m('earthquake', 'surf', 'closecombat', 'flamethrower'), m('tackle', 'growl', 'screech', 'icywind'), ab('intimidate', 'uturn')]],
	// Rest, Sleep Talk and what wakes or stops sleep, sleep-curing berries
	[[m('rest', 'sleeptalk', 'recover'), it('chestoberry', 'rest', 'sleeptalk'), it('lumberry', 'rest', 'toxic'), ab('naturalcure', 'rest'), ab('shedskin', 'rest'), ab('hydration', 'rest', 'raindance')],
		[m('spore', 'yawn', 'toxic', 'willowisp'), m('thunderwave', 'sleeppowder', 'hypnosis', 'glare'), m('uproar', 'nightmare', 'wakeupslap', 'protect')]],
	// statuses from abilities, items and moves, and the cures: Synchronize, Static, Flame Body, Poison Point, Effect Spore, Poison Touch, Flame Orb, Toxic Orb, Corrosion
	[[ab('synchronize'), ab('static'), ab('flamebody'), ab('poisonpoint'), ab('effectspore'), ab('poisontouch'), ab('toxicdebris'), it('flameorb'), it('toxicorb'), ab('guts', 'facade'), ab('poisonheal', 'facade')],
		[m('willowisp', 'toxic', 'thunderwave', 'spore'), m('tackle', 'bodyslam', 'flareblitz', 'crunch'), ab('corrosion', 'toxic', 'poisongas'), m('nuzzle', 'glare', 'stunspore', 'psychoshift')]],
	// the status cures: berries, Lum, Aromatherapy and Heal Bell, Refresh, Healer, Hydration, Shed Skin, Natural Cure, Mental Herb
	[[it('cheriberry'), it('chestoberry'), it('pechaberry'), it('rawstberry'), it('aspearberry'), it('lumberry'), it('persimberry'), it('mentalherb'), ab('naturalcure'), ab('shedskin'), ab('hydration', 'raindance'), m('healbell', 'aromatherapy', 'refresh', 'junglehealing')],
		[m('willowisp', 'toxic', 'thunderwave', 'confuseray'), m('swagger', 'flatter', 'attract', 'taunt'), m('icebeam', 'scald', 'flareblitz', 'tripleaxel'), m('encore', 'torment', 'disable', 'yawn')]],
	// conditions with a start and an end line: Taunt, Torment, Encore, Disable, Imprison, Heal Block, Attract, Cute Charm, Oblivious, Own Tempo, Cursed Body
	[[m('taunt', 'torment', 'encore', 'disable'), m('imprison', 'psychicnoise', 'attract', 'confuseray'), ab('cursedbody'), ab('cutecharm'), ab('oblivious'), ab('owntempo'), it('mentalherb', 'recover'), ab('aromaveil'), ab('innerfocus')],
		[m('recover', 'protect', 'substitute', 'swordsdance'), m('roar', 'whirlwind', 'uturn', 'voltswitch'), m('earthquake', 'tackle', 'bodyslam', 'protect')]],
	// Substitute, trapping moves, Rapid Spin, Mortal Spin, Leech Seed, Ingrain, Aqua Ring, Salt Cure, Syrup Bomb, Tar Shot
	[[m('substitute', 'protect', 'recover'), m('rapidspin', 'mortalspin', 'leechseed'), m('ingrain', 'aquaring', 'wish'), m('saltcure', 'syrupbomb', 'tarshot', 'flamethrower')],
		[m('whirlpool', 'firespin', 'sandtomb', 'magmastorm'), m('infestation', 'wrap', 'bind', 'thundercage'), m('leechseed', 'substitute', 'toxic'), it('bindingband', 'whirlpool', 'firespin', 'infestation'), it('gripclaw', 'wrap', 'sandtomb', 'magmastorm')]],
	// Stockpile, Swallow, Spit Up, Yawn, Perish Song, Curse, Focus Energy, Charge, No Retreat, Magnet Rise, Power Trick, Smack Down
	[[m('stockpile', 'swallow', 'spitup', 'recover'), m('yawn', 'perishsong', 'curse', 'protect'), m('focusenergy', 'charge', 'noretreat', 'laserfocus'), m('magnetrise', 'powertrick', 'smackdown', 'gravity')],
		[m('stockpile', 'swallow', 'recover'), m('earthquake', 'thunderbolt', 'gust', 'fly'), m('smackdown', 'thousandarrows', 'psychic', 'protect')]],
	// Electromorphosis, Wind Power, Charge, Protosynthesis, Quark Drive, Booster Energy, weather and terrain setters
	[[ab('electromorphosis'), ab('windpower'), ab('protosynthesis'), ab('quarkdrive'), it('boosterenergy', 'earthquake', 'protect'), ab('supremeoverlord'), ab('slowstart'), ab('flashfire'), ab('illusion'), ab('neutralizinggas')],
		[m('thunderbolt', 'icywind', 'hurricane', 'sunnyday'), m('electricterrain', 'raindance', 'sandstorm', 'tailwind'), m('flamethrower', 'protect', 'closecombat', 'knockoff'), m('endeavor', 'finalgambit', 'memento', 'explosion')]],
	// type changes: Conversion, Conversion 2, Soak, Magic Powder, Reflect Type, Mimic, Transform, Protean, Libero, Imposter (each move alone: few species have more than one)
	[[m('conversion'), m('conversion2'), m('soak'), m('magicpowder'), m('reflecttype'), m('mimic'), m('transform'), m('sketch'), ab('protean'), ab('libero'), ab('imposter')],
		[m('flamethrower', 'thunderbolt', 'icebeam', 'surf'), m('earthquake', 'psychic', 'shadowball', 'closecombat'), m('swordsdance', 'bellydrum', 'recover'), m('substitute', 'curse', 'protect')]],
	// the moves that change the user's types after a hit, and Forest's Curse (Burn Up needs a Fire type, Double Shock an Electric one)
	[[m('burnup'), m('doubleshock'), m('forestscurse'), m('burnup', 'flareblitz'), m('doubleshock', 'voltswitch')],
		[m('flamethrower', 'thunderbolt', 'icebeam', 'surf'), m('earthquake', 'psychic', 'shadowball', 'closecombat'), m('substitute', 'curse', 'protect')]],
	// Topsy-Turvy and the boosters it inverts, Haze and Clear Smog, the swaps
	[[m('topsyturvy'), m('topsyturvy', 'protect'), m('haze', 'clearsmog'), m('guardswap', 'powerswap'), m('heartswap', 'psychup')],
		[m('swordsdance', 'nastyplot', 'dragondance', 'calmmind'), m('shellsmash', 'bellydrum', 'coil', 'honeclaws'), m('curse', 'cosmicpower', 'bulkup', 'agility')]],
	// Mortal Spin and Rapid Spin against Leech Seed and the traps, Mental Herb against the conditions it cures
	[[m('mortalspin'), m('rapidspin'), m('mortalspin', 'substitute'), it('mentalherb', 'recover'), it('mentalherb', 'protect')],
		[m('leechseed', 'substitute', 'toxic'), m('whirlpool', 'firespin', 'sandtomb', 'magmastorm'), m('taunt', 'torment', 'encore', 'disable'), m('attract', 'taunt', 'encore', 'torment'), m('infestation', 'wrap', 'bind', 'thundercage')]],
	// abilities that remove a condition when they are gained: Oblivious and Own Tempo by Skill Swap, Role Play, Entrainment, Doodle, Worry Seed
	[[ab('oblivious'), ab('owntempo'), ab('insomnia'), ab('vitalspirit')],
		[m('skillswap', 'attract', 'taunt', 'confuseray'), m('entrainment', 'swagger', 'flatter', 'taunt'), m('roleplay', 'attract', 'taunt', 'confuseray'), m('worryseed', 'yawn', 'spore', 'attract'), m('doodle', 'attract', 'taunt', 'confuseray')]],
	// confusion: Confuse Ray, Swagger, Flatter, Outrage and the other locked moves, confusion berries, Persim, Lum, Own Tempo, Misty Terrain
	[[m('outrage', 'thrash', 'petaldance', 'rollout'), m('swagger', 'flatter', 'confuseray', 'supersonic'), it('figyberry', 'protect'), it('wikiberry', 'protect'), it('lumberry', 'outrage')],
		[m('substitute', 'protect', 'recover'), m('mistyterrain', 'protect', 'recover'), ab('owntempo', 'outrage'), it('persimberry', 'protect'), m('psychicterrain', 'protect', 'recover')]],
	// Future Sight and Doom Desire, Perish Song, Wish, Healing Wish, Lunar Dance (slot conditions with start and end lines)
	[[m('futuresight', 'doomdesire', 'protect', 'recover'), m('perishsong', 'protect', 'substitute', 'recover'), m('wish', 'healingwish', 'lunardance', 'protect')],
		[m('futuresight', 'doomdesire', 'uturn', 'recover'), m('partingshot', 'uturn', 'voltswitch', 'flipturn'), m('roar', 'whirlwind', 'dragontail', 'circlethrow')]],
	// Gastro Acid, Skill Swap, Worry Seed, Simple Beam, Entrainment against abilities with start and end lines
	[[m('gastroacid', 'skillswap', 'worryseed', 'simplebeam'), m('entrainment', 'roleplay', 'doodle', 'transform')],
		[ab('protosynthesis'), ab('quarkdrive'), ab('slowstart'), ab('flashfire'), ab('supremeoverlord'), ab('illusion'), ab('neutralizinggas'), ab('naturalcure')]],
];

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
	const rnd = campaign.mulberry32(seed * 2654435761 + 434343);
	const gi = Math.floor(rnd() * GROUPS.length);
	themeTally.groups[gi]++;
	const flip = rnd() < 0.5;
	const lists = flip ? [GROUPS[gi][1], GROUPS[gi][0]] : GROUPS[gi];
	for (let side = 0; side < 2; side++) {
		const team = scenario.teams[side];
		for (let slot = 0; slot < team.length; slot++) {
			if (rnd() >= 0.5) continue;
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

// the entries must name things Showdown knows
for (const g of GROUPS) for (const list of g) for (const e of list) {
	for (const mv of e.moves || []) if (!dex.moves.get(mv).exists) throw new Error(`unknown move ${mv}`);
	if (e.ability && !dex.abilities.get(e.ability).exists) throw new Error(`unknown ability ${e.ability}`);
	if (e.item && !dex.items.get(e.item).exists) throw new Error(`unknown item ${e.item}`);
}

campaign.config.set = 'viewc';
campaign.config.rejectRate = 0.2;
campaign.config.transform = transform;
process.on('exit', () => console.error(`VIEWC_THEMES ${JSON.stringify(themeTally)}`));
campaign.main();
