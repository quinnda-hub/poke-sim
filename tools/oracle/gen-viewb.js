#!/usr/bin/env node
'use strict';
// The set `viewb` (the per-player view slice, lane v-b: move outcomes): up to 1,000 campaign-style battles (gen-campaign.js) in which the
// teams are weighted towards the rare sites of the outcome lines (`cant`, `-fail`, `-immune`, `-block`, `-prepare`, ...): the abilities, items
// and moves that make a move fail, miss, be blocked or be stopped, each paired with what it stops.
//
// Each seed draws one group below (a list of sets for side A and one for side B that meet in play: Gravity with the moves it stops, Armor Tail
// with priority moves, Flower Veil with status moves, ...). Each slot of each team is then, with probability 1/2, replaced by a set built from a
// random entry of its side's list: a species that the validator accepts with the entry's ability, item and moves (the rest of its moves
// from its learnset), the other fields as the campaign chooses them. The sides are assigned to A and B at random. The rest of the team is the
// campaign's own. Recorded with the battle log and the players' requests, as view0 and viewa.
//
// Usage: node gen-viewb.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewb-pool.json`. Set with firstSeed 5001 (not the seeds of view0, viewa).
// Output: <outDir>/viewb-<seed>.json and viewb-{moves,species,abilities,items}.json.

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
	// Gravity stops its flagged moves (cant), Splash under it fails
	[[m('gravity', 'fly', 'highjumpkick', 'splash'), m('gravity', 'bounce', 'magnetrise', 'jumpkick'), m('gravity', 'flyingpress', 'splash', 'celebrate')],
		[m('fly', 'highjumpkick', 'splash', 'bounce'), m('magnetrise', 'jumpkick', 'splash', 'flyingpress'), m('gravity', 'fly', 'splash')]],
	// Imprison and Taunt, Disable, Encore, Throat Chop, Heal Block
	[[m('imprison', 'protect', 'recover', 'roost'), m('imprison', 'substitute', 'calmmind', 'swordsdance'), m('taunt', 'disable', 'encore', 'throatchop')],
		[m('protect', 'recover', 'roost', 'substitute'), m('hypervoice', 'recover', 'swordsdance', 'calmmind'), m('psychicnoise', 'recover', 'roost', 'softboiled')]],
	// the abilities that stop priority moves (Armor Tail, Dazzling, Queenly Majesty)
	[[ab('armortail'), ab('dazzling'), ab('queenlymajesty')],
		[m('quickattack', 'extremespeed', 'aquajet', 'suckerpunch'), m('shadowsneak', 'machpunch', 'bulletpunch', 'fakeout'), m('iceshard', 'accelerock', 'vacuumwave', 'jetpunch'), m('gravity', 'quickattack', 'protect')]],
	// Damp against the exploding moves
	[[ab('damp')], [m('explosion', 'selfdestruct', 'mistyexplosion', 'mindblown'), m('explosion', 'protect', 'substitute')]],
	// the veils against status moves, volatiles and stat drops
	[[tera(ab('flowerveil'), 'Grass'), ab('sweetveil'), ab('aromaveil'), tera(ab('flowerveil', 'protect'), 'Grass')],
		[m('willowisp', 'toxic', 'thunderwave', 'spore'), m('yawn', 'growl', 'screech', 'sleeppowder'), m('taunt', 'encore', 'attract', 'disable'), m('sweetscent', 'leer', 'tickle', 'charm')]],
	// Ability Shield against the ability moves and abilities
	[[it('abilityshield'), it('abilityshield', 'protect', 'recover')],
		[ab('neutralizinggas'), ab('trace'), m('gastroacid', 'skillswap', 'worryseed', 'entrainment'), m('roleplay', 'simplebeam', 'doodle', 'protect')]],
	// moves that call moves, which reach the other failing moves
	[[m('metronome', 'recover'), m('metronome', 'protect', 'substitute'), m('copycat', 'sleeptalk', 'rest', 'instruct'), it('metronome', 'metronome', 'sleeptalk', 'rest')],
		[m('metronome', 'sleeptalk', 'rest'), m('copycat', 'instruct', 'encore', 'taunt')]],
	// moves that fail by themselves
	[[m('burnup'), m('doubleshock'), m('aurawheel'), m('darkvoid'), m('hyperspacefury'), m('shedtail', 'substitute'), m('batonpass'), m('healingwish'), m('lunardance')],
		[m('teatime'), m('futuresight', 'doomdesire'), m('allyswitch'), m('perishsong', 'protect'), m('batonpass', 'uturn'), m('shedtail', 'protect')]],
	// Rest and what stops it
	[[ab('insomnia', 'rest', 'sleeptalk'), ab('vitalspirit', 'rest', 'sleeptalk'), ab('comatose', 'rest', 'sleeptalk')], [m('rest', 'sleeptalk', 'recover'), m('yawn', 'spore', 'toxic')]],
	// the moves that name their failure
	[[m('corrosivegas', 'soak', 'doodle'), m('floralhealing', 'healpulse', 'swallow', 'stockpile'), m('moonlight', 'synthesis', 'morningsun', 'shoreup')],
		[m('soak', 'recover', 'roost'), m('stockpile', 'swallow', 'spitup'), m('healpulse', 'floralhealing', 'recover')]],
	// the abilities that absorb a type or a kind of move, and what they absorb
	[[ab('sapsipper'), ab('lightningrod'), ab('motordrive'), ab('stormdrain')],
		[m('energyball', 'gigadrain', 'leafstorm', 'woodhammer'), m('thunderbolt', 'voltswitch', 'thunderwave', 'wildcharge'), m('surf', 'hydropump', 'waterfall', 'scald'), m('growl', 'toxic', 'swordsdance')]],
	[[ab('windrider'), ab('voltabsorb'), ab('waterabsorb'), ab('dryskin'), ab('flashfire'), ab('eartheater'), ab('wellbakedbody')],
		[m('hurricane', 'heatwave', 'blizzard', 'tailwind'), m('thunderbolt', 'wildcharge'), m('surf', 'waterfall'), m('flamethrower', 'fireblast', 'willowisp', 'flareblitz'), m('earthquake', 'earthpower', 'bulldoze', 'stompingtantrum')]],
	[[ab('sturdy'), ab('soundproof'), ab('bulletproof'), ab('overcoat'), ab('goodasgold'), ab('levitate')],
		[m('hypervoice', 'bugbuzz', 'boomburst', 'snarl'), m('shadowball', 'aurasphere', 'sludgebomb', 'focusblast'), m('sleeppowder', 'spore', 'stunspore', 'strengthsap'), m('fissure', 'guillotine', 'horndrill', 'sheercold'),
			m('earthquake', 'toxic', 'swordsdance', 'recover')]],
	// the abilities that stop a status or a volatile
	[[ab('immunity'), ab('limber'), ab('insomnia'), ab('vitalspirit')], [m('toxic', 'willowisp', 'thunderwave', 'spore'), m('yawn', 'sleeppowder', 'glare', 'sunnyday'), m('toxic', 'poisongas', 'nuzzle', 'hypnosis')]],
	[[ab('waterveil'), ab('waterbubble'), ab('thermalexchange'), ab('leafguard'), ab('purifyingsalt'), ab('comatose'), ab('shieldsdown'), ab('magmaarmor')],
		[m('toxic', 'willowisp', 'thunderwave', 'spore'), m('yawn', 'sleeppowder', 'glare', 'sunnyday'), m('confuseray', 'supersonic', 'swagger', 'flatter'), m('attract', 'taunt', 'sweetkiss', 'teeterdance')]],
	[[ab('owntempo'), ab('oblivious')], [m('confuseray', 'supersonic', 'swagger', 'flatter'), m('attract', 'taunt', 'sweetkiss', 'teeterdance'), ab('intimidate')]],
	// the abilities and items that stop a stat drop, against the moves and abilities that cause one
	[[ab('clearbody'), ab('whitesmoke'), ab('fullmetalbody'), it('clearamulet')],
		[ab('intimidate', 'growl', 'screech'), m('sandattack', 'sweetscent', 'leer', 'tickle'), m('charm', 'confuseray', 'swagger', 'flatter'), m('shadowball', 'psychic', 'mysticalfire', 'moonblast')]],
	[[ab('hypercutter'), ab('bigpecks'), ab('keeneye'), ab('illuminate'), ab('mindseye')],
		[ab('intimidate', 'growl', 'screech'), m('sandattack', 'sweetscent', 'leer', 'tickle'), m('charm', 'screech', 'growl', 'flatter'), m('mudslap', 'psychic', 'mysticalfire', 'moonblast')]],
	[[ab('innerfocus'), ab('oblivious'), ab('owntempo'), ab('scrappy')], [ab('intimidate', 'growl', 'screech'), ab('intimidate', 'uturn', 'voltswitch'), ab('intimidate', 'protect')]],
	// Intimidate and Supersweet Syrup against a Substitute
	[[m('substitute', 'protect', 'recover'), m('substitute', 'swordsdance', 'calmmind')], [ab('intimidate'), ab('supersweetsyrup'), ab('intimidate', 'uturn', 'voltswitch')]],
	// Heal Bell and the abilities that refuse it
	[[m('healbell', 'toxic', 'willowisp'), m('healbell', 'spore', 'protect')], [ab('soundproof'), ab('goodasgold'), m('toxic', 'willowisp', 'thunderwave')]],
	// two-turn and recharge moves, Truant, flinching
	[[m('solarbeam', 'fly', 'dig', 'bounce'), m('dive', 'phantomforce', 'shadowforce', 'skyattack'), m('electroshot', 'meteorbeam', 'freezeshock', 'iceburn'), m('solarblade', 'sunnyday', 'raindance')],
		[m('hyperbeam', 'gigaimpact', 'blastburn', 'frenzyplant'), ab('truant'), m('fakeout', 'airslash', 'ironhead', 'extrasensory'), it('powerherb', 'solarbeam', 'skyattack', 'meteorbeam')]],
	// multi-hit moves and Dragon Darts
	[[m('dragondarts'), m('bulletseed', 'rockblast', 'iciclespear', 'tailslap'), m('populationbomb', 'tripleaxel', 'surgingstrikes', 'watershuriken'), it('loadeddice', 'bulletseed', 'tailslap', 'populationbomb')],
		[m('substitute', 'protect', 'recover'), ab('sturdy'), m('bonemerang', 'doublekick', 'dualwingbeat', 'scaleshot')]],
	// OHKO moves, Substitute, Sturdy
	[[m('fissure', 'guillotine', 'horndrill', 'sheercold')], [m('substitute', 'protect', 'recover'), ab('sturdy'), m('fissure', 'protect', 'substitute')]],
	// Attract, Focus Punch, Taunt
	[[m('attract', 'taunt', 'confuseray', 'protect'), m('focuspunch', 'substitute', 'protect')], [ab('cutecharm'), m('tackle', 'recover', 'protect'), m('focuspunch', 'swordsdance', 'substitute')]],
	// Splash, Celebrate, Perish Song, Teatime
	[[m('splash', 'celebrate', 'protect'), m('perishsong', 'teatime', 'fly')], [m('dig', 'fly', 'protect'), it('sitrusberry', 'teatime', 'splash'), m('teatime', 'protect')]],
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
	const rnd = campaign.mulberry32(seed * 2654435761 + 424243);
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

campaign.config.set = 'viewb';
campaign.config.transform = transform;
process.on('exit', () => console.error(`VIEWB_THEMES ${JSON.stringify(themeTally)}`));
campaign.main();
