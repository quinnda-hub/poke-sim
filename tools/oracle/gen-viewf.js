#!/usr/bin/env node
'use strict';
// The set `viewf` (the per-player view slice, lane v-f): battles whose teams are weighted toward what the requests read, recorded with the
// battle log, the players' requests and, with probability 0.5 where a request offers one, a rejected choice (record.js, trace format v3):
//   - the three trapping abilities' holders (Magnet Pull, Arena Trap, Shadow Tag) and the species that can hold them, with the ability or one of the
//     species' others, against Steel, Ghost, Flying and Levitate victims, Shed Shell and the Choice items, Air Balloon and Iron Ball (the grounding
//     that Arena Trap reads);
//   - Imprison, with moves that the foe shares (a small kit, so that the sets overlap), Taunt, Encore, Disable, Torment, the locking moves (Outrage,
//     Thrash, Petal Dance, Hyper Beam, Solar Beam, Fly, Dig, Bounce, Giga Impact), Struggle's causes (Rest, Sleep Talk, Splash, a last PP), Curse, Pollen Puff;
//   - Ditto and Mew with Transform, Reflect Type (the type a request's `maybeTrapped` reads while it is unknown), Zoroark and Zoroark-Hisui (Illusion
//     shows the mask's species to the trapper loop), Terapagos with Tera Starstorm (its Stellar forme's target), Revival Blessing.
//
// Usage: node gen-viewf.js <outDir> <count> <poolFile> [firstSeed=1]
//   Build the pool with `cabal run -v0 engine-pool > local/traces/viewf-pool.json`. Everything a team uses is taken from the pool, so the engine accepts it.
// Output: <outDir>/viewf-<seed>.json and viewf-{moves,species,abilities,items}.json. Each seed is independent.

const fs = require('fs');
const path = require('path');
const campaign = require('./gen-campaign.js');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR || path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, toID } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const dex = Dex.mod('gen9');

const poolFile = process.argv[4];
const pool = poolFile ? JSON.parse(fs.readFileSync(poolFile, 'utf8')) : { moves: [], species: [], abilities: [], items: [] };
const has = (k, id) => pool[k].includes(id);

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

const TYPES = ['Normal', 'Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Fighting', 'Poison', 'Ground', 'Flying', 'Psychic', 'Bug', 'Rock',
	'Ghost', 'Dragon', 'Dark', 'Steel', 'Fairy'];
const TRAPPERS = ['magnetpull', 'arenatrap', 'shadowtag'];
const species = (names) => names.map(n => dex.species.get(n)).filter(s => s.exists && has('species', s.id));
const trapperSpecies = dex.species.all().filter(s => s.exists && !s.isNonstandard && has('species', s.id) && Object.values(s.abilities).some(a => TRAPPERS.includes(toID(a))));
const victims = species(['Skarmory', 'Corviknight', 'Ferrothorn', 'Klefki', 'Excadrill', 'Gengar', 'Gliscor', 'Dragapult', 'Rotom-Wash', 'Hydreigon', 'Weavile',
	'Magnezone', 'Heatran', 'Dragonite', 'Landorus-Therian', 'Toxapex', 'Garchomp', 'Gholdengo', 'Kingambit', 'Iron Valiant', 'Clefable']);
const specials = species(['Ditto', 'Mew', 'Zoroark', 'Zoroark-Hisui', 'Terapagos', 'Smeargle', 'Pincurchin']);
const KIT = ['imprison', 'imprison', 'protect', 'splash', 'tackle', 'swordsdance', 'recover', 'outrage', 'thrash', 'petaldance', 'hyperbeam', 'solarbeam', 'fly', 'dig', 'bounce',
	'gigaimpact', 'rest', 'sleeptalk', 'substitute', 'encore', 'taunt', 'disable', 'torment', 'curse', 'pollenpuff', 'uturn', 'voltswitch', 'partingshot', 'painsplit', 'haze',
	'toxic', 'willowisp', 'thunderwave', 'earthquake', 'closecombat', 'knockoff', 'terablast', 'revivalblessing', 'bellydrum', 'wish', 'roar', 'dragontail', 'stealthrock'].filter(m => has('moves', m));
const ITEMS = ['shedshell', 'shedshell', 'choicescarf', 'choiceband', 'choicespecs', 'airballoon', 'ironball', 'leftovers', 'focussash', 'lifeorb', 'assaultvest', 'rockyhelmet', '']
	.filter(i => i === '' || has('items', i));

function set(rnd, sp, forced) {
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const abilities = [...new Set(Object.values(sp.abilities).map(toID))].filter(a => has('abilities', a));
	const trap = abilities.filter(a => TRAPPERS.includes(a));
	const ability = trap.length && rnd() < 0.7 ? pick(trap) : pick(abilities.length ? abilities : pool.abilities);
	const want = 1 + int(4);
	const moves = new Set(forced.filter(m => has('moves', m)));
	let guard = 0;
	while (moves.size < Math.max(want, moves.size) && guard++ < 40) moves.add(pick(KIT));
	const item = rnd() < 0.55 ? pick(ITEMS) : pick(pool.items);
	const evs = { hp: 0, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 };
	const stats = ['atk', 'def', 'spa', 'spd', 'spe'];
	const main = pick(stats);
	evs.hp = 252; evs[main] = 252; evs[pick(stats.filter(x => x !== main))] = 4;
	return {
		name: '', species: sp.name, ability, moves: [...moves].slice(0, 4), item, nature: 'Hardy', evs, level: 100,
		teraType: sp.id === 'terapagos' ? 'Stellar' : pick(TYPES),
	};
}

function forcedMoves(sp) {
	switch (sp.id) {
	case 'ditto': return ['transform'];
	case 'mew': return ['transform', 'reflecttype'];
	case 'smeargle': return ['reflecttype'];
	case 'terapagos': return ['terastarstorm'];
	case 'pincurchin': return ['revivalblessing'];
	default: return [];
	}
}

function team(rnd, tally) {
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const n = 3 + int(4);
	const sps = [];
	// the first slot (the lead) is a trapper or a victim about as often as a special, so that the active ones meet
	for (let i = 0; i < n; i++) {
		const u = rnd();
		sps.push(u < 0.35 ? pick(trapperSpecies) : u < 0.65 ? pick(victims) : pick(specials));
	}
	tally.setsValid += n;
	return sps.map(sp => set(rnd, sp, forcedMoves(sp)));
}

campaign.config.set = 'viewf';
campaign.config.rejectRate = 0.5;
campaign.config.makeScenario = (seed, tally) => {
	const rnd = mulberry32(seed * 2654435761 + 100003);
	const hex = (n) => n.toString(16).padStart(4, '0');
	const battleSeed = `gen5,${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}${hex(Math.floor(rnd() * 65536))}`;
	tally.sources.whole += 2;
	return {
		format: 'gen9ou', seed: battleSeed, policySeed: seed, tera: true, teraChance: 0.1 + rnd() * 0.4, maxTurns: 300, rejectRate: campaign.config.rejectRate,
		teams: [team(rnd, tally), team(rnd, tally)], sources: ['viewf', 'viewf'],
	};
};
campaign.main();
