#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10z" (slice 10's integration phase: the last entries and the interactions between the phases) and records each on Showdown.
//
// The last entries are the moves Baton Pass, Shed Tail, Block, Jaw Lock, Splash, Present, Round and Metronome, the four Unobtainable moves that Metronome can call (Burn Up,
// Corrosive Gas, Cut and Hold Back) and the ability Dancer. About a tenth of the battles are plain random play with the entries sprinkled on the sets; the rest are scripted
// openings of one kind each (a pair of choices per decision point, null for a side that is not asked; the random policy takes over when the script ends, a script Showdown
// rejects is repaired with the next candidate or cut to its longest accepted prefix):
//   splash      Splash alone, with Gravity up (it fails: `cant`), and in a Baton Pass chain
//   round       both sides Round (the second user's action is moved up and doubles), one Round user, a Round after a faint, sleep, Encore, Taunt and a Substitute
//   present     Present into a Substitute, a full-HP target (the heal fails), a damaged one, a Heal Block, and every power
//   block       Block on a foe that then tries to switch (the switch is refused), Ghost foes (immune), a foe already trapped, the user switching out or fainting
//   jawlock     Jaw Lock between the leads (both trapped), Ghost users and foes, a foe that is trapped already, either one fainting
//   batonpass   Baton Pass after every volatile and boost that slices 7 to 10 add (the user's own set-up moves and the foe's), chains, a Substitute, a bench of one
//   shedtail    Shed Tail at full HP, at half HP or less (it fails), with a Substitute already and with a bench of one; the Substitute handed on, and broken
//   dancer      an Oricorio with Dancer against each dance move, paralysed, asleep, confused, flinched, Taunted, Choice-locked, KO'd by the dance, semi-invulnerable
//   metronome   Metronome on both leads for many turns (every move it can call, the nested call's source effect, the Metronome item)
//   imprisondisable  a move of the foe's that Imprison covers (a hidden disable) and Disable disables, whichever handler runs first
//   chargeate    Charge, then a Normal move that Galvanize (or another -ate ability) makes Electric: it ends the Charge, as does the one Metronome calls
//   magiciangem  Magician with a Normal Gem: the gem volatile keeps it from taking the foe's item
//   calledcharge  a charge move called by Metronome after the foe's Explosion fainted it (twoturnmove samples the foes)
//   calledignore  Sleep Talk or Copycat calling a move with its own `ignoreAbility`, and a Mycelium Might user's Sleep Talk calling one without it
//   conversion2type  Conversion 2 after a move that changed its own type (Pixilate, Liquid Voice, Weather Ball, Normalize)
//   unobtainable  Cut, Hold Back, Burn Up (a Fire user and not) and Corrosive Gas (a target with an item and without)
// and the interactions of the phases that the stacked engine has not met yet:
//   charge      Cursed Body, Electromorphosis and Wind Power with Disable and Charge: a hit that triggers each (Disable on the attacker, Charge on the holder)
//   zacian      Zacian with the Rusted Sword and Zamazenta with the Rusted Shield (the forme change at the start of the battle, Intrepid Sword, Dauntless Shield)
//   flux        Magnetic Flux with a Plus and a Minus user, and a user with neither
//   judgment    Judgment with every plate, on an Arceus with its own plate and a Pokemon that holds another
//   breaker     Mold Breaker, Teravolt, Turboblaze and Mycelium Might against each breakable ability, Neutralizing Gas against each suppressible one, Mind's Eye against Mold Breaker
//   sheerforce  Sheer Force with Electro Shot and Order Up
//   transformed a Ditto that transformed into a foe with Mimic, Sketch, Shields Down, Battle Bond, Relic Song, a Hangry Morpeko Terastallizing or Multitype
//   mimikyu     Disguise Mimikyu, Terastallized into a type weak to the move, holding the Shuca, Chople or Passho Berry
//   wonderroom  Confusion's self-hit under Wonder Room, with Gravity up before it (two pseudo-weathers with a ModifyMove handler)
//   latent      the notes left in src/ by the phases: a Cramorant with Gulp Missile using Dive, Serene Grace with Diamond Storm, Incinerate on a Normal Gem, Shell Side Arm under Wonder Room,
//               Tri Attack and Dire Claw from an Infiltrator into Safeguard
//
// Usage: node gen-slice10z.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10z-<seed>.json and slice10z-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is computed
// by wrapping Showdown's own methods (observation only), and the run ends with a line saying whether a counter is zero.
//
// A Metal Burst or Comeuppance hit into a Substitute that would leave fractional HP (the owner's recorded exception: neither the trace format nor the engine holds half a
// point) is recorded again with another policy seed, and a battle that cannot be recorded without one is skipped here; the parity test never skips a battle.

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
const { BattleActions } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-actions'));
const { BattleQueue } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim', 'battle-queue'));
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

// the entries of the phase
const ENTRY_MOVES = ['batonpass', 'shedtail', 'block', 'jawlock', 'splash', 'present', 'round', 'metronome', 'burnup', 'corrosivegas', 'cut', 'holdback'];
const DANCE_MOVES = ['swordsdance', 'dragondance', 'quiverdance', 'clangoroussoul', 'victorydance', 'fierydance', 'featherdance', 'revelationdance', 'aquastep', 'teeterdance',
	'petaldance', 'lunardance'];
const ORICORIO = ['oricorio', 'oricoriopompom', 'oricoriopau', 'oricoriosensu'];
const PLATES = ['dracoplate', 'dreadplate', 'earthplate', 'fistplate', 'flameplate', 'icicleplate', 'insectplate', 'ironplate', 'meadowplate', 'mindplate', 'pixieplate',
	'skyplate', 'splashplate', 'spookyplate', 'stoneplate', 'toxicplate', 'zapplate'];
// what the passer of a Baton Pass holds that the phases added: the user's own set-up moves and the foe's moves that put a volatile on the passer
const BP_SELF = ['swordsdance', 'nastyplot', 'dragondance', 'calmmind', 'bulkup', 'quiverdance', 'shellsmash', 'coil', 'agility', 'curse', 'aquaring', 'ingrain', 'magnetrise',
	'focusenergy', 'substitute', 'powertrick', 'stockpile', 'defensecurl', 'minimize', 'charge', 'noretreat', 'destinybond', 'perishsong', 'lockon', 'tarshot', 'syrupbomb',
	'acupressure', 'growth', 'workup', 'tailglow'];
const BP_FOE = ['leechseed', 'confuseray', 'swagger', 'flatter', 'gastroacid', 'torment', 'taunt', 'healblock', 'attract', 'saltcure', 'syrupbomb', 'tarshot', 'yawn', 'disable',
	'encore', 'spore', 'willowisp', 'toxic', 'thunderwave', 'embargo', 'imprison', 'screech', 'growl', 'sandattack', 'charm'];
// the volatiles and boosts a Baton Pass is checked to carry (every condition of slice 10 that is not noCopy and that a move adds to the user or to the foe)
// (Embargo is a Past move, so no battle holds it)
const BP_ALL = ['aquaring', 'ingrain', 'magnetrise', 'focusenergy', 'substitute', 'leechseed', 'confusion', 'powertrick', 'gastroacid', 'stockpile', 'defensecurl',
	'minimize', 'charge', 'noretreat', 'curse', 'healblock', 'attract', 'torment', 'perishsong', 'tarshot', 'syrupbomb', 'saltcure', 'lockon'];
const BP_VOLATILES = BP_ALL.filter(v => !dex.conditions.get(v).noCopy); // carried by Baton Pass
const BP_NOCOPY = BP_ALL.filter(v => dex.conditions.get(v).noCopy); // held by the passer and not carried (noCopy)

let lastKind = 'random';
const teamMoves = new Set(), teamAbilities = new Set(), teamSpecies = new Set(), teamItems = new Set();

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100001);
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
		id !== 'trick' && id !== 'switcheroo' && id !== 'thief' && id !== 'knockoff' && id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge &&
		!ENTRY_MOVES.includes(id) && !mv(id).flags.dance;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !['transform', 'copycat', 'revivalblessing', 'imprison', 'instruct'].includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination', 'fusionbolt', 'fusionflare', 'comeuppance', 'present',
			'round'].includes(m.id) && !m.flags.dance;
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
	const species = (s, id) => { if (hasSp(id)) s.species = speciesName(id); };
	// every forme with its item and ability (team acceptance is the recorder's: unvalidated, but a forme without its item is not what Showdown would play)
	const forme = (s, id) => {
		if (!hasSp(id)) return;
		species(s, id);
		const sp = dex.species.get(id);
		if (sp.requiredItem && hasIt(dex.items.get(sp.requiredItem).id)) item(s, dex.items.get(sp.requiredItem).id);
		else if (sp.requiredItems) item(s, dex.items.get(sp.requiredItems[0]).id);
		if (sp.abilities && sp.abilities['0'] && hasAb(dex.abilities.get(sp.abilities['0']).id)) ab(s, dex.abilities.get(sp.abilities['0']).id);
	};

	// the entries, sprinkled on every set
	const MINE = only(ENTRY_MOVES);
	const KIT = only(['substitute', 'protect', 'swordsdance', 'nastyplot', 'recover', 'roost', 'thunderwave', 'taunt', 'encore', 'leechseed', 'confuseray', 'gravity', 'rest',
		'sleeptalk', 'healblock', 'wonderroom', 'trickroom', 'earthquake', 'flamethrower', 'surf', 'closecombat']);
	const SPRINKLE = itemsOnly(['leftovers', 'lumberry', 'sitrusberry', 'choicescarf', 'lifeorb', 'focussash', 'mentalherb', 'airballoon', 'quickclaw']);
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 45) put(s, pick(MINE));
		if (int(100) < 20) put(s, pick(MINE));
		if (int(100) < 25) put(s, pick(KIT));
		if (int(100) < 6) { species(s, pick(ORICORIO)); ab(s, 'dancer'); if (int(100) < 60) put(s, pick(only(DANCE_MOVES))); }
		if (int(100) < 30) item(s, pick(SPRINKLE));
	}
	const kinds = [
		['random', 10], ['splash', 2], ['round', 5], ['present', 5], ['block', 3], ['jawlock', 3], ['batonpass', 14], ['shedtail', 4], ['dancer', 7], ['metronome', 6],
		['unobtainable', 3], ['imprisondisable', 5], ['chargeate', 4], ['magiciangem', 4], ['calledignore', 6], ['calledcharge', 6], ['conversion2type', 5], ['charge', 6], ['zacian', 3], ['flux', 2], ['judgment', 3], ['breaker', 12], ['sheerforce', 2], ['transformed', 6], ['mimikyu', 3], ['wonderroom', 2], ['latent', 4],
	];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const forced = process.env.SLICE10Z_KIND;
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (forced) kind = forced;
	lastKind = kind;
	const noteTeams = () => {
		for (const side of [0, 1]) for (const s of scenario.teams[side]) {
			for (const m of s.moves) teamMoves.add(m);
			teamAbilities.add(dex.abilities.get(s.ability).id);
			teamSpecies.add(dex.species.get(s.species).id);
			teamItems.add(dex.items.get(s.item).id);
		}
	};
	if (kind === 'random') { noteTeams(); return scenario; }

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
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strike = () => pick(mild);
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const teraMaybe = (m) => (int(100) < 10 ? `${m} terastallize` : m);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(teraMaybe(`move ${pick(hMoves)}`), `move ${pick(oMoves)}`));
	const exact = (s, id) => { const sid = dex.species.get(id).id; if (hasSp(sid)) s.species = dex.species.get(id).name; };
	const weak = (s, level) => { steady(s, level, 0); s.evs.hp = 0; s.evs.def = 0; s.evs.spd = 0; };
	const slotOf = (s, id) => s.moves.indexOf(id) + 1;
	const sets = (s, ...ids) => set(s, ...ids);

	if (kind === 'splash') {
		const v = int(3);
		duel(v === 1 ? false : int(2) === 0, 100, 100);
		set(H, 'splash', strike(), idle(), idle());
		set(O, strikeAt(H), 'splash', has('gravity') && v === 1 ? 'gravity' : idle(), strike());
		// v 1: the faster foe puts Gravity up in the turn in which the user chose Splash (the move is disabled for the next choice, but not for this one): `cant`
		scenario.choices = v === 1 ? [full(), hc('move 1', 'move 3'), ...Array.from({ length: 7 }, (_, k) => hc(`move ${1 + (k % 2) * 1}`, `move ${1 + (k % 3)}`))]
			: [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 3)}`, `move ${1 + ((k + v) % 3)}`))];
	} else if (kind === 'round') {
		const v = int(6);
		duel(int(2) === 0, 100, 100);
		set(H, 'round', strike(), idle(), strike());
		set(O, 'round', strikeAt(H), idle(), strikeAt(H));
		if (v === 1) set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (v === 2) { H.level = 100; O.level = 20; set(H, 'round', strike(), idle(), strike()); set(O, 'round', has('substitute') ? 'substitute' : idle(), strikeAt(H), idle()); }
		if (v === 3) { weak(benchH(1), 5); set(O, 'round', has('taunt') ? 'taunt' : idle(), has('encore') ? 'encore' : idle(), strikeAt(H)); }
		if (v === 4) { item(O, 'choicescarf'); item(H, 'choicescarf'); }
		if (v === 5 && has('spore')) set(O, 'round', 'spore', strikeAt(H), idle());
		scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4]).map((p, k) => (k % 2 === 0 ? hc('move 1', 'move 1') : p))];
	} else if (kind === 'present') {
		const v = int(5);
		duel(int(2) === 0, 100, 100);
		set(H, 'present', strike(), 'present', idle());
		set(O, 'present', strikeAt(H), idle(), 'present');
		if (v === 1 && has('substitute')) set(O, 'substitute', 'present', strikeAt(H), idle());
		if (v === 2 && has('healblock')) set(O, has('healblock') ? 'healblock' : idle(), 'present', strikeAt(H), idle());
		if (v === 3) { H.level = 100; O.level = 30; }
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(`move ${k % 2 === 0 ? 1 : 3}`, `move ${k % 3 === 0 ? 2 : 1}`))];
	} else if (kind === 'block' || kind === 'jawlock') {
		const move = kind === 'block' ? 'block' : 'jawlock';
		const v = int(6);
		duel(int(2) === 0, 100, 100);
		set(H, move, strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), has('meanlook') ? 'meanlook' : idle(), strike());
		if (v === 1) species(O, pick(real.filter(id => dex.species.get(id).types.includes('Ghost')))); // immune (gen >= 6)
		if (v === 2) { species(H, pick(real.filter(id => dex.species.get(id).types.includes('Ghost')))); }
		if (v === 3 && has('meanlook')) set(O, has('meanlook') ? 'meanlook' : idle(), strikeAt(H), idle(), strike()); // already trapped
		if (v === 4) { weak(O, 5); }
		steady(benchH(1), 100, 0); steady(benchO(1), 100, 0);
		scenario.choices = [full(), hc('move 1', 'move 2'), hc('switch 2', 'move 1'), hc('move 1', 'switch 2'), hc('move 2', 'move 1'), hc('switch 2', 'switch 2'), hc('move 2', 'move 2'), hc('move 1', 'move 3')];
	} else if (kind === 'batonpass') {
		const v = (r => (process.env.SLICE10Z_V ? +process.env.SLICE10Z_V : r))(int(11)); // 8 to 10 are Heal Block again (the foe's volatile that a Baton Pass carries, the rarest of the counters)
		duel(int(2) === 0, 100, 100);
		const selfs = only(BP_SELF), foes = only(BP_FOE);
		const s1 = pick(selfs), s2 = pick(selfs), f1 = pick(foes);
		set(H, s1, s2, 'batonpass', strike());
		set(O, f1, strikeAt(H), idle(), strikeAt(H));
		if (v === 1) { set(H, s1, 'batonpass', strike(), idle()); set(O, pick(foes), pick(foes), strikeAt(H), idle()); }
		const b1 = benchH(1);
		steady(b1, 100, 0);
		set(b1, pick(only(['batonpass', 'swordsdance'])), strike(), strike(), idle());
		if (v === 2) set(b1, 'batonpass', strike(), idle(), strike()); // a chain
		// the foe's Curse (a Ghost foe pays half its HP) and Heal Block on the passer: the volatiles that only a foe's move gives
		if (v === 4 && has('curse')) { species(O, pick(real.filter(id => dex.species.get(id).types.includes('Ghost')))); set(O, 'curse', strikeAt(H), idle(), strikeAt(H)); set(H, s1, 'batonpass', strike(), idle()); }
		// Heal Block is a Past move: Psychic Noise's 100% secondary gives the volatile (2 turns), so the pass is in the turn after it (`healBlockTurn`)
		const healBlockTurn = (v === 5 || v >= 8) && has('psychicnoise');
		if (healBlockTurn) { set(O, 'psychicnoise', strikeAt(H), idle(), strikeAt(H)); set(H, s1, 'batonpass', strike(), idle()); }
		if (v === 3) { set(H, s1, 'batonpass', strike(), idle()); weak(benchH(2), 5); weak(benchH(3), 5); weak(benchH(4), 5); weak(benchH(5), 5); }
		const bp = slotOf(H, 'batonpass');
		const first = (v === 4 || healBlockTurn) ? 1 : slotOf(H, s1) || 1;
		scenario.choices = healBlockTurn
			? [full(), hc(`move ${first}`, 'move 1'), hc(`move ${bp}`, 'move 2'), hc('switch 2', null), ...cycle(7, [1, 2, 3, 4], [1, 2, 3, 4])]
			: [full(), hc(`move ${first}`, 'move 1'), hc(`move ${slotOf(H, s2) || 4}`, 'move 2'), hc(`move ${bp}`, 'move 2'), hc('switch 2', null),
				...cycle(7, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'shedtail') {
		const v = int(5);
		duel(int(2) === 0, 100, 100);
		set(H, 'shedtail', strike(), has('substitute') ? 'substitute' : idle(), 'batonpass');
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		const b1 = benchH(1);
		steady(b1, 100, 0);
		set(b1, has('batonpass') ? 'batonpass' : strike(), strike(), strike(), idle());
		let script;
		if (v === 0) script = [full(), hc('move 1', 'move 1'), hc('switch 2', null), ...cycle(7, [1, 2, 3], [1, 2, 3])];
		else if (v === 1) { H.evs.hp = 0; H.level = 40; script = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), hc('switch 2', null), ...cycle(5, [1, 2, 3], [1, 2, 3])]; }
		else if (v === 2) script = [full(), hc('move 3', 'move 3'), hc('move 1', 'move 3'), hc('switch 2', null), ...cycle(6, [1, 2, 3], [1, 2, 3])];
		else if (v === 3) script = [full(), hc('move 1', 'move 3'), hc('switch 2', null), hc('move 4', 'move 1'), hc('move 4', 'move 1'), hc('switch 3', null), ...cycle(5, [1, 2, 3], [1, 2, 3])];
		else { weak(benchH(2), 5); weak(benchH(3), 5); weak(benchH(4), 5); weak(benchH(5), 5); weak(b1, 5); script = [full(), hc('move 1', 'move 1'), ...cycle(7, [1, 2, 3], [1, 2, 3])]; }
		scenario.choices = script;
	} else if (kind === 'dancer') {
		const v = int(10);
		duel(int(2) === 0, 100, 100);
		species(H, pick(ORICORIO)); ab(H, 'dancer');
		const dance = only(DANCE_MOVES);
		const dm = pick(dance), dm2 = pick(dance);
		set(H, strikeAt(O), strikeAt(O), dm2, idle());
		set(O, dm, dm2, strikeAt(H), idle());
		item(H, v === 2 ? 'choicescarf' : pick(itemsOnly(['', 'leftovers', 'focussash', 'lumberry', 'quickclaw'])));
		let script;
		if (v === 1) { set(O, has('thunderwave') ? 'thunderwave' : idle(), dm, dm2, strikeAt(H)); script = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 3) { H.level = 12; H.evs.hp = 0; set(O, has('fierydance') ? 'fierydance' : dm, has('revelationdance') ? 'revelationdance' : dm, has('aquastep') ? 'aquastep' : dm, strikeAt(H)); script = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3])]; }
		else if (v === 4) { set(H, has('fly') ? 'fly' : strikeAt(O), strikeAt(O), dm2, idle()); species(H, pick(ORICORIO)); ab(H, 'dancer'); script = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 5) { ab(O, 'neutralizinggas'); script = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 6) { species(O, pick(ORICORIO)); ab(O, 'dancer'); set(O, dm, dm2, strikeAt(H), idle()); script = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 7) { set(O, has('taunt') ? 'taunt' : idle(), dm, dm2, strikeAt(H)); script = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 8) { set(O, has('confuseray') ? 'confuseray' : idle(), dm, dm2, strikeAt(H)); script = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])]; }
		else if (v === 9) {
			// the dancer is recharging (Hyper Beam or Giga Impact) when the foe dances: its external run meets `mustrecharge` in BeforeMove (priority 11, which logs `cant`, removes
			// the volatile and returns null) before its own recharge turn
			set(H, has('hyperbeam') ? 'hyperbeam' : has('gigaimpact') ? 'gigaimpact' : strikeAt(O), strikeAt(O), dm2, idle());
			set(O, dm, dm2, strikeAt(H), idle());
			script = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), ...cycle(5, [1, 2, 3, 4], [1, 2, 3])];
		}
		else script = [full(), ...cycle(9, [1, 2, 3, 4], [1, 2, 3])];
		scenario.choices = script;
	} else if (kind === 'metronome') {
		const v = int(4);
		duel(int(2) === 0, 100, 100);
		set(H, 'metronome', 'metronome', strike(), idle());
		set(O, 'metronome', strikeAt(H), 'metronome', idle());
		if (v === 1) { item(H, 'metronome'); item(O, 'metronome'); }
		if (v === 2) { H.level = 100; O.level = 100; H.evs.hp = 252; }
		scenario.choices = [full(), ...Array.from({ length: 14 }, (_, k) => hc(`move ${k % 2 === 0 ? 1 : 2}`, `move ${k % 2 === 0 ? 1 : 3}`))];
	} else if (kind === 'imprisondisable') {
		// a move of O's that is Disabled (visibly) and covered by H's Imprison (a hidden disable), and every other slot Encored away: `disableMove` overwrites a hidden mark
		// (pokemon.ts 1654), whichever of the handlers runs first, so every slot is visibly disabled and the request is Struggle's alone (`move 1`). An engine that kept the hidden mark
		// offers Tackle's slot as enabled. v 0: H is faster, so Imprison's handler (the faster holder's) runs first and Disable's second; v 1: O is faster, so the other way round
		const v = int(2);
		duel(v === 0, 100, 100);
		const shared = 'tackle';
		const zs = [];
		for (let k = 0; k < 200 && zs.length < 3; k++) { const z = idle(); if (z !== shared && !zs.includes(z) && !['imprison', 'disable', 'encore'].includes(z)) zs.push(z); }
		for (const z of ['splash', 'harden', 'growl', 'sing']) if (zs.length < 3 && !zs.includes(z) && has(z)) zs.push(z);
		set(H, 'disable', 'encore', 'imprison', shared);
		set(O, shared, zs[0], zs[1], zs[2]);
		scenario.choices = [full(), hc('move 4', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 2'), hc('move 3', 'move 2'),
			...Array.from({ length: 6 }, (_, k) => hc(`move ${[4, 1, 4][k % 3]}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'chargeate') {
		// Charge ends at the AfterMove of the active move, whose type the ModifyType events changed: a Galvanize (or other -ate) user's Normal move is Electric then, and it
		// is the move Metronome called too (`move = this.battle.activeMove`, battle-actions.ts 367; moves.ts 2304)
		const v = int(4);
		duel(int(2) === 0, 100, 100);
		ab(H, ['galvanize', 'pixilate', 'refrigerate', 'aerilate', 'normalize'][v === 3 ? 4 : int(4)]);
		set(H, 'charge', has('scratch') ? 'scratch' : 'tackle', 'metronome', v === 1 && has('thunderbolt') ? 'thunderbolt' : idle());
		set(O, idle(), idle(), strikeAt(H), idle());
		scenario.choices = [full(), ...Array.from({ length: 10 }, (_, k) => hc(`move ${[1, 2, 1, 3, 3, 1, 2, 3, 4, 3][k]}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'magiciangem') {
		// Magician returns when `source.volatiles['gem']` is up (abilities.ts magician): a Normal Gem is used up by the Normal move, its volatile stays until the turn's end,
		// so the item of the foe is not taken (the engine took it: the 10z review)
		duel(int(2) === 0, 100, 100);
		exact(H, pick(['delphox', 'klefki', 'hoopa']));
		ab(H, 'magician'); item(H, 'normalgem');
		const normals = pool.moves.filter(id => mv(id).type === 'Normal' && mv(id).category !== 'Status' && mv(id).basePower > 0 && mv(id).basePower <= 80 && !mv(id).selfdestruct && !mv(id).flags.charge);
		set(H, pick(normals), pick(normals), idle(), idle());
		set(O, idle(), idle(), idle(), idle());
		item(O, pick(['leftovers', 'sitrusberry', 'lifeorb', 'choicescarf', 'focussash']));
		scenario.choices = [full(), ...Array.from({ length: 6 }, (_, k) => hc(`move ${1 + (k % 2)}`, `move ${1 + (k % 4)}`))];
	} else if (kind === 'calledcharge') {
		// a charge move called by Metronome after the foe fainted in the turn (the faster foe's Explosion): twoturnmove.onStart samples `attacker.foes(true)` (conditions.ts 299-308).
		// The user is a Ghost (Explosion cannot hit it) and the foe has a team of Explosion users, one more chance each turn
		duel(false, 100, 100);
		species(H, pick(real.filter(id => dex.species.get(id).types.includes('Ghost'))));
		set(H, 'metronome', idle(), idle(), idle());
		for (let i = 0; i < 6; i++) { const m = i === 0 ? O : benchO(i); exact(m, 'electrode'); steady(m, 100, 252); set(m, 'explosion', idle(), idle(), idle()); }
		scenario.choices = [full(), ...[0, 1, 2, 3, 4].flatMap(r => [hc('move 1', 'move 1'), hc(null, `switch ${r + 2}`)]), hc('move 1', 'move 1')];
	} else if (kind === 'conversion2type') {
		// Conversion 2 reads `target.lastMoveUsed.type`, the type the move ended with (battle-actions.ts 455, 494): Pixilate, Galvanize, Liquid Voice, Weather Ball in sun
		const v = int(4);
		duel(int(2) === 0, 100, 100);
		if (v === 0) { ab(H, pick(['pixilate', 'galvanize', 'refrigerate', 'aerilate'])); set(H, has('hypervoice') ? 'hypervoice' : 'tackle', idle(), idle(), idle()); }
		if (v === 1) { ab(H, 'liquidvoice'); set(H, has('hypervoice') ? 'hypervoice' : 'tackle', idle(), idle(), idle()); }
		if (v === 2) { ab(H, 'drought'); set(H, 'weatherball', idle(), idle(), idle()); }
		if (v === 3) { ab(H, 'normalize'); set(H, pick(mild), idle(), idle(), idle()); }
		set(O, 'conversion2', idle(), idle(), idle());
		scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc('move 1', `move ${k % 2 === 0 ? 2 : 1}`))];
	} else if (kind === 'calledignore') {
		// a called move takes `move.ignoreAbility` from its caller (battle-actions.ts 486-489), not its own: Sleep Talk or Copycat calling Moongeist Beam, Sunsteel Strike or Photon
		// Geyser into Multiscale or Shadow Shield (the called move loses its own flag), and a Mycelium Might user's Sleep Talk (a Status move: its ModifyMove sets the flag) calling
		// Earth Power into Levitate (the called move gets the flag)
		const v = int(3);
		duel(int(2) === 0, 100, 100);
		const ignorers = ['moongeistbeam', 'sunsteelstrike', 'photongeyser'].filter(has);
		if (v === 0) {
			// Copycat copies the foe's Moongeist Beam (turn 1) into a full-HP Multiscale or Shadow Shield holder
			set(H, 'copycat', idle(), idle(), idle());
			set(O, pick(ignorers), idle(), idle(), idle());
			ab(O, pick(['multiscale', 'shadowshield']));
			scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 2'), ...Array.from({ length: 6 }, (_, k) => hc(`move ${1 + (k % 2)}`, `move ${2 + (k % 3)}`))];
		} else {
			// the foe puts the user to sleep (Spore), then Sleep Talk calls one of the other moves
			const callee = v === 1 ? ignorers.slice() : ['earthpower'].filter(has);
			while (callee.length < 3) { const z = idle(); if (!callee.includes(z) && z !== 'sleeptalk' && z !== 'spore') callee.push(z); }
			set(H, 'sleeptalk', ...callee.slice(0, 3));
			if (v === 2) { species(H, 'toedscruel'); ab(H, 'myceliummight'); } else ab(O, pick(['multiscale', 'shadowshield']));
			set(O, has('spore') ? 'spore' : 'sleeppowder', idle(), idle(), idle());
			if (v === 2) ab(O, 'levitate');
			scenario.choices = [full(), hc('move 4', 'move 1'), ...Array.from({ length: 8 }, (_, k) => hc('move 1', `move ${2 + (k % 3)}`))];
		}
	} else if (kind === 'unobtainable') {
		const v = int(5);
		duel(int(2) === 0, 100, 100);
		set(H, 'cut', 'holdback', 'burnup', 'corrosivegas');
		set(O, 'corrosivegas', 'cut', 'holdback', 'burnup');
		if (v === 1) { species(H, pick(real.filter(id => dex.species.get(id).types.includes('Fire')))); }
		if (v === 2) { item(H, ''); item(O, 'leftovers'); }
		if (v === 3) { item(H, 'sitrusberry'); item(O, 'lifeorb'); H.level = 60; }
		if (v === 4) {
			// a Fire user that has used Burn Up has the type `???` first, which Revelation Dance takes as its own (`move.type = types[0]`)
			species(H, pick(real.filter(id => dex.species.get(id).types.includes('Fire'))));
			set(H, 'burnup', has('revelationdance') ? 'revelationdance' : strike(), 'cut', has('roost') ? 'roost' : idle());
			scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 3'), hc('move 3', 'move 1'), hc('move 2', 'move 4'), ...cycle(5, [1, 2, 3, 4], [1, 2, 3, 4])];
			noteTeams();
			return scenario;
		}
		scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${1 + (k % 4)}`, `move ${1 + ((k + v) % 4)}`))];
	} else {
		moreKinds(kind);
	}
	// the kinds that the interactions add are set up by 'moreKinds' below (assigned in the second half of this file)
	function moreKinds(k) { if (kinds10z[k]) kinds10z[k]({ scenario, H, O, benchH, benchO, hc, full, duel, set, put, steady, ab, item, species, exact, forme, weak, strike, strikeAt, idle, cycle, only, has, hasAb, hasIt, hasSp, int, pick, real, mv, hIsA, aIdx, bIdx, hIdx, itemsOnly, teraMaybe, types, dex, pool }); }
	noteTeams();
	return scenario;
}


// The kinds of the interactions (the second half), filled in below
const kinds10z = {};
let kindCounter = {};
const nextOf = (k) => { kindCounter[k] = (kindCounter[k] || 0); return kindCounter[k]++; };
// the abilities that slice 10 added to the engine (the pool against the slice 9j pool), when that pool is at hand
let NEW_ABILITIES = [];
try {
	const p9 = JSON.parse(fs.readFileSync(path.resolve(__dirname, '..', '..', 'local', 'traces', 'slice9j-pool.json'), 'utf8'));
	const pool = JSON.parse(fs.readFileSync(path.resolve(__dirname, '..', '..', 'local', 'traces', 'slice10z-pool.json'), 'utf8'));
	NEW_ABILITIES = pool.abilities.filter(a => !p9.abilities.includes(a) && a !== 'noability');
} catch (e) { NEW_ABILITIES = []; }
const flagOf = (a, f) => !!dex.abilities.get(a).flags[f];
const NEW_BREAKABLE = NEW_ABILITIES.filter(a => flagOf(a, 'breakable'));
const NEW_SUPPRESSIBLE = NEW_ABILITIES.filter(a => !flagOf(a, 'cantsuppress'));
const BREAKERS = ['moldbreaker', 'teravolt', 'turboblaze', 'myceliummight'];

kinds10z.charge = (c) => {
	const v = nextOf('charge') % 4;
	const { H, O, duel, set, ab, species, strike, strikeAt, idle, cycle, only, has, hc, full, scenario, item, pick, int, mv, pool } = c;
	duel(int(2) === 0, 100, 100);
	const wind = pool.moves.filter(id => mv(id).flags.wind && mv(id).category !== 'Status' && mv(id).accuracy !== true || id === 'hurricane').filter(has);
	const electric = pool.moves.filter(id => mv(id).type === 'Electric' && mv(id).category !== 'Status' && mv(id).basePower >= 40 && mv(id).basePower <= 95 && !mv(id).flags.charge && !mv(id).secondary).filter(has);
	const electricMove = electric.length ? pick(electric) : strike();
	if (v === 0) {
		ab(H, 'cursedbody');
		set(H, strike(), idle(), strike(), has('disable') ? 'disable' : idle());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), strikeAt(H));
		H.evs.hp = 252; H.evs.def = 252; H.evs.spd = 252;
		scenario.choices = [full(), ...Array.from({ length: 12 }, (_, k) => hc('move 1', `move ${1 + (k % 4)}`))];
	} else if (v === 1) {
		ab(H, 'electromorphosis');
		set(H, electricMove, strike(), idle(), has('charge') ? 'charge' : idle());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), has('disable') ? 'disable' : idle());
		scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 4'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (v === 2) {
		ab(H, 'windpower');
		const w = wind.length ? pick(wind) : strikeAt(H);
		set(H, electricMove, strike(), idle(), has('charge') ? 'charge' : idle());
		set(O, w, wind.length ? pick(wind) : strikeAt(H), strikeAt(H), has('tailwind') ? 'tailwind' : idle());
		scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 1'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else {
		// Charge and Disable together: Charge, then the Electric move twice; the faster foe disables it between the two uses, so that the second `cant`s
		duel(false, 100, 100);
		ab(H, pick(['electromorphosis', 'windpower', 'cursedbody']));
		set(H, has('charge') ? 'charge' : idle(), electricMove, strike(), idle());
		set(O, strikeAt(H), has('disable') ? 'disable' : idle(), strikeAt(H), wind.length ? pick(wind) : strikeAt(H));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 2', 'move 1'), hc('move 2', 'move 2'), hc('move 2', 'move 1'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	}
};

kinds10z.zacian = (c) => {
	const v = nextOf('zacian') % 4;
	const { H, O, duel, set, ab, item, exact, strike, strikeAt, idle, cycle, has, hc, full, scenario, benchH, int } = c;
	duel(int(2) === 0, 100, 100);
	if (v === 0 || v === 2) { exact(H, 'zacian'); item(H, 'rustedsword'); ab(H, 'intrepidsword'); } else { exact(H, 'zamazenta'); item(H, 'rustedshield'); ab(H, 'dauntlessshield'); }
	set(H, has('ironhead') ? 'ironhead' : strike(), strike(), idle(), strike());
	set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
	if (v >= 2) {
		// the other one on the bench, and the foe's lead the opposite crowned
		const b1 = benchH(1);
		exact(b1, v === 2 ? 'zamazenta' : 'zacian'); item(b1, v === 2 ? 'rustedshield' : 'rustedsword'); ab(b1, v === 2 ? 'dauntlessshield' : 'intrepidsword');
		set(b1, has('ironhead') ? 'ironhead' : strike(), strike(), idle(), strike());
		exact(O, v === 2 ? 'zacian' : 'zamazenta'); item(O, v === 2 ? 'rustedsword' : 'rustedshield'); ab(O, v === 2 ? 'intrepidsword' : 'dauntlessshield');
		set(O, has('ironhead') ? 'ironhead' : strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...cycle(3, [1, 2, 3], [1, 2, 3]), hc('switch 2', 'move 2'), ...cycle(6, [1, 2, 3], [1, 2, 3])];
	} else scenario.choices = [full(), ...cycle(9, [1, 2, 3], [1, 2, 3, 4])];
};

kinds10z.flux = (c) => {
	const v = nextOf('flux') % 3;
	const { H, O, duel, set, ab, strike, strikeAt, idle, cycle, has, full, scenario, int } = c;
	duel(int(2) === 0, 100, 100);
	if (v === 0) ab(H, 'plus'); else if (v === 1) ab(H, 'minus');
	set(H, 'magneticflux', strike(), idle(), strike());
	set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
	scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	void has;
};

kinds10z.judgment = (c) => {
	const n = nextOf('judgment');
	const { H, O, duel, set, item, exact, species, ab, strike, strikeAt, idle, cycle, full, scenario, int, hasIt, real, pick } = c;
	duel(int(2) === 0, 100, 100);
	const plate = PLATES[n % PLATES.length];
	if (n % 3 === 0) {
		// an Arceus with its own plate and Multitype (the forme: the type of the plate)
		const type = dex.items.get(plate).onPlate;
		exact(H, `arceus${type.toLowerCase()}`); item(H, plate); ab(H, 'multitype');
	} else {
		item(H, plate);
		if (n % 3 === 1) ab(H, pick(['noability', 'multitype']));
	}
	set(H, 'judgment', strike(), idle(), strike());
	set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
	scenario.choices = [full(), ...Array.from({ length: 7 }, (_, k) => c.hc(`move ${k % 3 === 2 ? 2 : 1}`, `move ${1 + (k % 3)}`))];
	void hasIt; void species; void real;
};

kinds10z.breaker = (c) => {
	const n = nextOf('breaker');
	const { H, O, duel, set, ab, strike, idle, cycle, has, hc, full, scenario, int, pick, mv, pool, benchO, species, real, item } = c;
	duel(true, 100, 100);
	const mode = n % 4; // 0, 1: a breaker against the new breakable abilities; 2: Neutralizing Gas against the new suppressible ones; 3: Mind's Eye against Mold Breaker
	// the foe's six, each with its own ability
	const list = mode === 2 ? NEW_SUPPRESSIBLE : NEW_BREAKABLE.concat(['stickyhold', 'flowerveil', 'iceface', 'terashell']).filter((a, i, xs) => xs.indexOf(a) === i);
	const lead = nextOf(mode === 2 ? 'breaker-gas' : 'breaker-mold') * 6;
	for (let i = 0; i < 6; i++) {
		const s = i === 0 ? O : benchO(i);
		ab(s, list[(lead + i) % list.length]);
		if (i > 0) { s.level = 100; s.item = ''; }
		s.moves = s.moves.filter(id => !ENTRY_MOVES.includes(id));
	}
	ab(H, mode === 2 ? 'neutralizinggas' : BREAKERS[n % BREAKERS.length]);
	// diverse moves: two attacks of other types, a status that a breakable ability may stop, a stat drop
	const kinds = ['thunderwave', 'toxic', 'willowisp', 'taunt', 'leechseed', 'confuseray', 'growl', 'screech', 'sandattack', 'sleeppowder', 'spore', 'stunspore', 'swagger', 'attract'].filter(has);
	const types = ['Electric', 'Water', 'Fire', 'Ground', 'Grass', 'Ice', 'Fighting', 'Rock', 'Ghost', 'Fairy', 'Dark', 'Poison', 'Flying', 'Bug'];
	const ofType = (t) => { const xs = pool.moves.filter(id => mv(id).type === t && mv(id).category !== 'Status' && mv(id).basePower >= 40 && mv(id).basePower <= 90 && !mv(id).flags.charge && !mv(id).flags.recharge && !mv(id).multihit && !mv(id).selfdestruct && !mv(id).self && !mv(id).selfSwitch && mv(id).accuracy === 100 && !ENTRY_MOVES.includes(id) && !mv(id).flags.dance && !mv(id).callsMove); return xs.length ? pick(xs) : strike(); };
	// moves that the abilities of the six answer (a weight move, a forced switch, an item thief), so that each meeting has a move that the ability could have stopped
	const HINTS = { heavymetal: ['lowkick', 'heavyslam'], lightmetal: ['grassknot', 'heatcrash'], suctioncups: ['roar', 'dragontail'], stickyhold: ['knockoff', 'trick'], simple: ['growl', 'screech'] };
	const hints = [];
	for (let i = 0; i < 6; i++) { const a = list[(lead + i) % list.length]; for (const m of (HINTS[a] || [])) if (has(m) && !hints.includes(m)) hints.push(m); }
	set(H, ...hints.slice(0, 2), ofType(pick(types)), kinds.length ? pick(kinds) : idle(), ofType(pick(types)), kinds.length ? pick(kinds) : idle());
	set(O, strike(), strike(), idle(), idle());
	if (mode === 3) {
		ab(O, 'mindseye'); ab(H, 'moldbreaker');
		set(H, ...['sandattack', 'smokescreen', 'flash', 'mudslap'].filter(has).slice(0, 3), strike());
		scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		return;
	}
	// two turns for each of the foe's six: the foe switches in, then the user moves twice against it
	const script = [full()];
	for (let i = 0; i < 6; i++) {
		script.push(hc(`move ${1 + (i % 4)}`, i === 0 ? 'move 1' : `switch ${i + 1}`));
		script.push(hc(`move ${1 + ((i + 2) % 4)}`, 'move 2'));
	}
	scenario.choices = script;
	void species; void real; void item; void int;
};

kinds10z.sheerforce = (c) => {
	const { H, O, duel, set, ab, strike, strikeAt, idle, cycle, full, scenario, int } = c;
	duel(int(2) === 0, 100, 100);
	ab(H, 'sheerforce');
	set(H, 'electroshot', 'orderup', strike(), idle());
	set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
	scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
};

kinds10z.transformed = (c) => {
	const n = nextOf('transformed');
	const v = n % 6;
	const { H, O, duel, set, ab, exact, item, hc, full, strike, strikeAt, idle, cycle, has, scenario, int, benchO } = c;
	duel(int(2) === 0, 100, 100);
	exact(H, 'ditto');
	if (n % 2 === 0) { ab(H, 'imposter'); set(H, strike(), idle(), strike(), idle()); } else { ab(H, 'limber'); set(H, has('transform') ? 'transform' : strike(), 'mimic', 'sketch', strike()); }
	let script = [full()];
	if (v === 0) {
		set(O, 'mimic', 'sketch', strikeAt(H), idle());
		script = [full(), ...cycle(2, [1, 2, 3, 4], [1, 2, 3, 4]), ...cycle(7, [1, 2, 3, 4], [1, 2, 3, 4])];
		if (n % 2 === 1) script = [full(), hc('move 1', 'move 3'), hc('move 2', 'move 1'), hc('move 3', 'move 2'), hc('move 2', 'move 3'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (v === 1) {
		exact(O, 'miniormeteor'); ab(O, 'shieldsdown'); set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		item(O, ''); H.level = 100; O.level = 100; H.evs.hp = 0; O.evs.hp = 0; O.evs.def = 0;
		script = [full(), hc('move 1', 'move 1'), ...cycle(9, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (v === 2) {
		exact(O, 'greninjabond'); ab(O, 'battlebond'); set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		item(O, ''); H.level = 100; O.level = 20;
		script = [full(), hc('move 1', 'move 1'), ...cycle(9, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (v === 3) {
		exact(O, 'meloetta'); ab(O, 'serenegrace'); set(O, 'relicsong', strikeAt(H), idle(), idle());
		script = [full(), hc('move 1', 'move 1'), ...cycle(9, [1, 2, 3, 4], [1, 2, 3, 4])];
		if (n % 2 === 1) set(H, has('transform') ? 'transform' : strike(), 'relicsong', strike(), idle());
	} else if (v === 4) {
		exact(O, 'morpeko'); ab(O, 'hungerswitch'); set(O, 'auraWheel'.toLowerCase(), strikeAt(H), idle(), idle());
		O.teraType = 'Electric'; H.teraType = 'Normal';
		script = [full(), hc('move 3', 'move 2'), hc('move 1', 'move 2'), hc('move 2 terastallize', 'move 2'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
		if (n % 2 === 1) script = [full(), hc('move 3', 'move 2'), hc('move 1', 'move 2'), hc('move 2 terastallize', 'move 2'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else {
		const type = ['Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Ghost', 'Dragon', 'Fairy'][Math.floor(n / 6) % 8];
		exact(O, `arceus${type.toLowerCase()}`); item(O, dex.items.get(`${type === 'Fairy' ? 'pixie' : type === 'Fire' ? 'flame' : type === 'Water' ? 'splash' : type === 'Electric' ? 'zap' : type === 'Grass' ? 'meadow' : type === 'Ice' ? 'icicle' : type === 'Ghost' ? 'spooky' : 'draco'}plate`).id); ab(O, 'multitype');
		set(O, strikeAt(H), strikeAt(H), 'judgment', idle());
		script = [full(), hc('move 1', 'move 1'), ...cycle(9, [1, 2, 3, 4], [1, 2, 3, 4])];
	}
	void benchO; void strikeAt;
	scenario.choices = script;
};

kinds10z.mimikyu = (c) => {
	const n = nextOf('mimikyu');
	const v = n % 3;
	const { H, O, duel, set, ab, item, exact, hc, full, strike, strikeAt, idle, cycle, scenario, int, has } = c;
	duel(false, 100, 100);
	exact(O, 'mimikyu'); ab(O, 'disguise');
	const [berry, tera, move] = [['shucaberry', 'Fire', 'earthquake'], ['chopleberry', 'Normal', 'closecombat'], ['passhoberry', 'Fire', 'surf']][v];
	item(O, berry); O.teraType = tera;
	set(O, strike(), strike(), idle(), idle());
	set(H, has(move) ? move : strike(), strike(), idle(), strike());
	scenario.choices = [full(), hc('move 1', 'move 1 terastallize'), hc('move 1', 'move 2'), ...cycle(6, [1, 1, 2], [1, 2, 3])];
	void int;
};


kinds10z.latent = (c) => {
	const n = nextOf('latent');
	const v = n % 6;
	const { H, O, duel, set, ab, item, exact, species, strike, strikeAt, idle, cycle, only, has, hc, full, scenario, int, benchO } = c;
	duel(int(2) === 0, 100, 100);
	if (v === 0) {
		exact(H, 'cramorant'); ab(H, 'gulpmissile');
		set(H, 'dive', has('surf') ? 'surf' : strike(), strike(), idle());
		set(O, strikeAt(H), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 3'), ...cycle(5, [1, 2, 3], [1, 2, 3])];
	} else if (v === 1) {
		ab(H, 'serenegrace');
		set(H, 'diamondstorm', strike(), idle(), strike());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...Array.from({ length: 9 }, (_, k) => hc(`move ${k % 3 === 2 ? 2 : 1}`, `move ${1 + (k % 3)}`))];
	} else if (v === 2) {
		item(O, 'normalgem');
		set(H, 'incinerate', strike(), has('trick') ? 'trick' : idle(), has('covet') ? 'covet' : strike());
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'move 2'), hc('move 4', 'move 1'), ...cycle(6, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (v === 3) {
		// the target has raised its Defense or Special Defense, so that Wonder Room's swap of the stages (pokemon.ts 622-631) shows in which side of Shell Side Arm is larger
		const raise = only(['irondefense', 'amnesia', 'cosmicpower', 'acidarmor', 'calmmind', 'bulkup']);
		set(H, has('wonderroom') ? 'wonderroom' : idle(), raise.length ? int(2) === 0 ? raise[int(raise.length)] : raise[0] : idle(), strike(), idle());
		set(O, 'shellsidearm', has('wonderroom') ? 'wonderroom' : idle(), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 2', 'move 1'), hc('move 1', 'move 1'), hc('move 1', 'move 1'), ...cycle(8, [1, 2, 2, 3], [1, 1, 2, 3])];
	} else if (v === 5) {
		// No Guard on both leads at one speed with Acupressure: its accuracy step runs the Accuracy event (`adjacentAllyOrSelf` is no literal `self`), whose tied handlers draw
		exact(H, 'kingambit'); exact(O, 'kingambit'); ab(H, 'noguard'); ab(O, 'noguard');
		for (const x of [H, O]) { x.level = 100; x.nature = 'Hardy'; x.item = ''; x.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe: 0 }; x.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 }; }
		set(H, 'acupressure', strike(), idle(), strike());
		set(O, 'acupressure', strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...Array.from({ length: 8 }, (_, k) => hc(`move ${k % 3 === 2 ? 2 : 1}`, `move ${k % 4 === 3 ? 2 : 1}`))];
	} else {
		ab(H, 'infiltrator');
		set(H, 'triattack', has('direclaw') ? 'direclaw' : strike(), strike(), idle());
		set(O, has('safeguard') ? 'safeguard' : idle(), strikeAt(H), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), ...cycle(10, [1, 2, 1], [2, 3, 1])];
	}
	void species; void only; void benchO;
};

kinds10z.wonderroom = (c) => {
	const { H, O, duel, set, strike, strikeAt, idle, cycle, full, hc, scenario, int, has } = c;
	duel(int(2) === 0, 100, 100);
	// Gravity first, then Wonder Room (so that Wonder Room has run no callback when Gravity has: the two handlers of ModifyMove are not tied), then the confusion
	set(H, has('wonderroom') ? 'wonderroom' : idle(), has('confuseray') ? 'confuseray' : idle(), has('gravity') ? 'gravity' : idle(), strike());
	set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
	scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 1', 'move 1'), hc('move 2', 'move 2'), ...cycle(10, [4, 4, 1], [1, 2, 4])];
};

// The first step at which a side with a live bench has every move slot disabled and a legal list with no switch (see the main loop), or at which a scripted choice is not
// in the legal list, or -1.
function allDisabledQuirk(trace) {
	for (let k = 0; k < trace.steps.length; k++) {
		const st = trace.steps[k];
		// a scripted choice that is not in the recorded legal list (Showdown ignores `terastallize` for a locked move, which the list leaves out): the parity test replays
		// only legal choices, so such a step is not kept either
		for (let i = 0; i < 2; i++) if (st.chosen[i] !== null && st.legal[i].length > 0 && st.legal[i][0] !== 'team' && !st.legal[i].includes(st.chosen[i])) return k;
		for (let i = 0; i < 2; i++) {
			const side = st.state.sides[i];
			const legal = st.legal[i];
			if (!legal.includes('move 2') || legal.some(c => c.startsWith('switch'))) continue;
			const active = side.pokemon[0];
			const bench = side.pokemon.some(p => !p.active && !p.fainted);
			if (bench && active.moves.length > 1 && active.moves.every(m => m.disabled || m.pp <= 0)) return k;
		}
	}
	return -1;
}

// ---------------------------------------------------------------------------
// Tally, from Showdown's own methods (observation only: every wrapper passes its arguments and result through)

let tally = null;
function newTally() {
	return {
		splash: { used: 0, gravityFail: 0 },
		round: { used: 0, prioritized: 0, doubled: 0 },
		present: { used: 0, heal: 0, healed: 0, healFailed: 0, bp40: 0, bp80: 0, bp120: 0, intoSubstitute: 0 },
		block: { trapped: 0, ghostImmune: 0, alreadyTrapped: 0 },
		jawlock: { both: 0, ghostImmune: 0, alreadyTrapped: 0 },
		batonpass: { passed: 0, boosts: 0, chained: 0, noBench: 0, volatiles: Object.fromEntries(BP_VOLATILES.map(v => [v, 0])), notCarried: Object.fromEntries(BP_NOCOPY.map(v => [v, 0])) },
		shedtail: { passed: 0, failedHp: 0, failedSubstitute: 0, noBench: 0 },
		dancer: { ran: 0, selfMove: 0, targetMove: 0, cant: 0, skippedFainted: 0, skippedSemiInvulnerable: 0, petalDance: 0, byDancerForme: 0 },
		metronome: { calls: 0, distinct: 0, calledPriority: 0 },
		imprisondisable: { hiddenOverwritten: 0 },
		chargeate: { endedByChangedType: 0 },
		magiciangem: { itemKept: 0 },
		calledignore: { flagCleared: 0, flagInherited: 0 },
		calledcharge: { fainted: 0 },
		conversion2type: { changedType: 0 },
		unobtainable: { cut: 0, holdback: 0, burnup: 0, burnupFailed: 0, corrosivegas: 0, corrosivegasNoItem: 0, revelationDanceUnknownType: 0 },
		...moreTally(),
	};
}
const calledByMetronome = new Set();
const calledByMetronome_ = null; void calledByMetronome_;
function moreTally() {
	return {
		charge: { cursedBodyDisabled: 0, electromorphosisCharged: 0, windPowerCharged: 0, chargeBoost: 0, disableStarted: 0, disableCant: 0 },
		zacian: { zacianCrowned: 0, zamazentaCrowned: 0, intrepidSwordBoost: 0, dauntlessShieldBoost: 0, behemoth: 0 },
		flux: { boosted: 0, noEffect: 0 },
		judgment: Object.fromEntries(PLATES.map(pl => [pl, 0])),
		breaker: {
			mold: Object.fromEntries(NEW_BREAKABLE.concat(['stickyhold', 'flowerveil', 'iceface', 'terashell']).filter((a, i, xs) => xs.indexOf(a) === i).map(a => [a, 0])),
			gas: Object.fromEntries(NEW_SUPPRESSIBLE.map(a => [a, 0])),
			mindsEyeBroken: 0,
		},
		sheerforce: { electroshot: 0, orderup: 0 },
		transformed: { mimicFailed: 0, sketchFailed: 0, shieldsDown: 0, battleBond: 0, relicSong: 0, morpekoTera: 0, multitype: 0 },
		mimikyu: { shucaberry: 0, chopleberry: 0, passhoberry: 0 },
		wonderroom: { confusionSelfHit: 0, gravityWonderRoomTied: 0, gravityWonderRoomOrdered: 0 },
		latent: { diveGulp: 0, sereneDiamondStorm: 0, incinerateGem: 0, shellSideArmWonderRoom: 0, shellSideArmStaged: 0, infiltratorSafeguard: 0, acupressureNoGuardTie: 0 },
	};
}

function install() {
	const c = () => tally;
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const effId = this.battle.effect && this.battle.effect.id;
		const pre = t ? {
			sub: !!pokemon.volatiles.substitute, hp: pokemon.hp, maxhp: pokemon.maxhp, canSwitch: this.battle.canSwitch(pokemon.side),
			foe: pokemon.side.foe.active[0], item: pokemon.side.foe.active[0] && pokemon.side.foe.active[0].item, fire: pokemon.hasType('Fire'),
			gravity: !!this.battle.field.getPseudoWeather('Gravity'),
			foeFull: !!(pokemon.side.foe.active[0] && pokemon.side.foe.active[0].hp >= pokemon.side.foe.active[0].maxhp),
			trappedEither: !!(pokemon.volatiles.trapped || (pokemon.side.foe.active[0] && pokemon.side.foe.active[0].volatiles.trapped)),
		} : null;
		const r = useMove.call(this, move, pokemon, options);
		if (t) {
			const am = this.battle.activeMove;
			if (id === 'splash') t.splash.used++;
			// the Magician's skipped steal: a gem volatile on the user, a damaging move and a foe that holds an item (abilities.ts magician)
			if (pokemon.ability === 'magician' && pokemon.volatiles.gem && am && am.category !== 'Status' && pre.item) t.magiciangem.itemKept++;
			// a move called by Sleep Talk or Copycat: `ignoreAbility` is the caller's (battle-actions.ts 489), not the move's own
			if (am && (am.sourceEffect === 'sleeptalk' || am.sourceEffect === 'copycat') && am.id === id) {
				const own = !!dex.moves.get(id).ignoreAbility;
				if (own && !am.ignoreAbility) t.calledignore.flagCleared++;
				if (!own && am.ignoreAbility) t.calledignore.flagInherited++;
			}
			// Conversion 2 after a move that changed its own type
			if (id === 'conversion2') { const f = pokemon.side.foe.active[0]; if (f && f.lastMoveUsed && f.lastMoveUsed.type !== dex.moves.get(f.lastMoveUsed.id).type) t.conversion2type.changedType++; }
			if (id === 'round') t.round.used++;
			if (id === 'present') {
				t.present.used++;
				if (am && am.id === 'present') {
					if (am.heal) t.present.heal++; else if (am.basePower === 40) t.present.bp40++; else if (am.basePower === 80) t.present.bp80++; else if (am.basePower === 120) t.present.bp120++;
					if (pre.foe && pre.foe.volatiles && pre.foe.volatiles.substitute) t.present.intoSubstitute++;
					if (am.heal && pre.foeFull) t.present.healFailed++;
				}
			}
			if (id === 'batonpass' && !pre.canSwitch) t.batonpass.noBench++;
			if (id === 'jawlock' && pre.trappedEither) t.jawlock.alreadyTrapped++;
			if (id === 'shedtail') {
				if (!pre.canSwitch) t.shedtail.noBench++;
				else if (pre.sub) t.shedtail.failedSubstitute++;
				else if (pre.hp <= Math.ceil(pre.maxhp / 2)) t.shedtail.failedHp++;
			}
			if (effId === 'metronome' && id !== 'metronome') {
				t.metronome.calls++;
				calledByMetronome.add(id);
				t.metronome.distinct = calledByMetronome.size;
				if (dex.moves.get(id).priority !== 0) t.metronome.calledPriority++;
			}
			if (id === 'revelationdance' && pokemon.getTypes()[0] === '???') t.unobtainable.revelationDanceUnknownType++;
			if (id === 'cut') t.unobtainable.cut++;
			if (id === 'holdback') t.unobtainable.holdback++;
			if (id === 'burnup') { if (pre.fire) t.unobtainable.burnup++; else t.unobtainable.burnupFailed++; }
			if (id === 'corrosivegas') { if (pre.item) t.unobtainable.corrosivegas++; else t.unobtainable.corrosivegasNoItem++; }
		}
		return r;
	};
	const runMove = BattleActions.prototype.runMove;
	BattleActions.prototype.runMove = function (moveOrMoveName, pokemon, targetLoc, options) {
		const t = c();
		const id = typeof moveOrMoveName === 'string' ? moveOrMoveName : moveOrMoveName.id;
		const r = runMove.call(this, moveOrMoveName, pokemon, targetLoc, options);
		if (t) {
			if (options && options.sourceEffect && options.sourceEffect.id === 'round') t.round.doubled++;
			if (options && options.externalMove) {
				t.dancer.ran++;
				const m = dex.moves.get(id);
				if (['self', 'allySide'].includes(m.target)) t.dancer.selfMove++; else t.dancer.targetMove++;
				if (pokemon.moveThisTurnResult === false || pokemon.moveThisTurnResult === null) t.dancer.cant++;
				if (id === 'petaldance') t.dancer.petalDance++;
				if (pokemon.species.baseSpecies === 'Oricorio') t.dancer.byDancerForme++;
			} else if (dex.moves.get(id).flags.dance && pokemon.moveThisTurnResult === true) {
				const foe = pokemon.side.foe.active[0];
				if (foe && foe.ability === 'dancer') {
					if (foe.fainted) t.dancer.skippedFainted++;
					else if (foe.isSemiInvulnerable()) t.dancer.skippedSemiInvulnerable++;
				}
			}
		}
		return r;
	};
	const prioritizeAction = BattleQueue.prototype.prioritizeAction;
	BattleQueue.prototype.prioritizeAction = function (action, sourceEffect) {
		const t = c();
		if (t && sourceEffect && sourceEffect.id === 'round') t.round.prioritized++;
		return prioritizeAction.call(this, action, sourceEffect);
	};
	const heal = Battle.prototype.heal;
	Battle.prototype.heal = function (damage, target, source, effect) {
		const t = c();
		const r = heal.call(this, damage, target, source, effect);
		if (t && effect && effect.id === 'present') { if (r) t.present.healed++; else t.present.healFailed++; }
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linkedStatus) {
		const t = c();
		const had = t && status === 'trapped' && !!this.volatiles.trapped;
		const r = addVolatile.call(this, status, source, sourceEffect, linkedStatus);
		if (t && status === 'trapped' && sourceEffect && ['block', 'jawlock'].includes(sourceEffect.id)) {
			const k = sourceEffect.id;
			if (r) { if (k === 'block') t.block.trapped++; else if (source && source.volatiles.trapped && this.volatiles.trapped) t.jawlock.both++; }
			else if (had && k === 'block') t[k].alreadyTrapped++;
		}
		return r;
	};
	const runTrappingImmunity = Pokemon.prototype.runTrappingImmunity;
	Pokemon.prototype.runTrappingImmunity = function (message) {
		const t = c();
		const r = runTrappingImmunity.call(this, message);
		const eff = this.battle.effect && this.battle.effect.id;
		if (t && !r && ['block', 'jawlock'].includes(eff)) t[eff].ghostImmune++;
		return r;
	};
	const copyVolatileFrom = Pokemon.prototype.copyVolatileFrom;
	Pokemon.prototype.copyVolatileFrom = function (pokemon, switchCause) {
		const t = c();
		const ids = t ? Object.keys(pokemon.volatiles).filter(i => !this.battle.dex.conditions.getByID(i).noCopy) : [];
		const heldBefore = t ? Object.keys(pokemon.volatiles) : [];
		void heldBefore;
		const boosted = t && Object.values(pokemon.boosts).some(x => x !== 0);
		const passedIn = !!pokemon.passedIn;
		const r = copyVolatileFrom.call(this, pokemon, switchCause);
		if (t) {
			if (switchCause === 'shedtail') { if (ids.includes('substitute')) t.shedtail.passed++; }
			else {
				t.batonpass.passed++;
				if (boosted && Object.values(this.boosts).some(x => x !== 0)) t.batonpass.boosts++;
				if (passedIn) t.batonpass.chained++;
				for (const i of ids) if (i in t.batonpass.volatiles && this.volatiles[i]) t.batonpass.volatiles[i]++;
				for (const i of heldBefore) if (i in t.batonpass.notCarried && !this.volatiles[i]) t.batonpass.notCarried[i]++;
			}
			this.passedIn = true;
		}
		return r;
	};
	// Pokemon that leave the field by a normal switch lose the flag
	const clearVolatile = Pokemon.prototype.clearVolatile;
	Pokemon.prototype.clearVolatile = function (...args) { if (!this.isActive) this.passedIn = false; return clearVolatile.apply(this, args); };
	// the interactions
	const useMove2 = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		if (t) {
			// Mold Breaker and its kin move against a holder; Neutralizing Gas is on the field with a holder that is not its own: the abilities meet
			const foe = pokemon.side.foe.active[0];
			if (BREAKERS.includes(pokemon.ability) && foe && foe.ability in t.breaker.mold) t.breaker.mold[foe.ability]++;
			if (this.battle.getAllActive().some(p => p.ability === 'neutralizinggas')) for (const p of this.battle.getAllActive()) if (p.ability in t.breaker.gas) t.breaker.gas[p.ability]++;
			const m = dex.moves.get(id);
			if (pokemon.volatiles.charge && m.type === 'Electric' && m.category !== 'Status') t.charge.chargeBoost++;
			if (id === 'behemothblade' || id === 'behemothbash') t.zacian.behemoth++;
			if (id === 'dive' && pokemon.ability === 'gulpmissile' && pokemon.species.name === 'Cramorant' && !pokemon.volatiles.dive) t.latent.diveGulp++;
			if (id === 'diamondstorm' && pokemon.ability === 'serenegrace') t.latent.sereneDiamondStorm++;
			if (id === 'incinerate' && pokemon.side.foe.active[0] && pokemon.side.foe.active[0].item === 'normalgem') t.latent.incinerateGem++;
			if (id === 'shellsidearm' && this.battle.field.getPseudoWeather('wonderroom')) {
				t.latent.shellSideArmWonderRoom++;
				const tg = pokemon.side.foe.active[0];
				if (tg && (tg.boosts.def !== 0 || tg.boosts.spd !== 0)) t.latent.shellSideArmStaged++;
			}
			if ((id === 'triattack' || id === 'direclaw') && pokemon.ability === 'infiltrator' && pokemon.side.foe.getSideCondition('safeguard')) t.latent.infiltratorSafeguard++;
			if (id === 'magneticflux' && !['plus', 'minus'].includes(pokemon.ability)) t.flux.noEffect++;
			if (id === 'judgment' && PLATES.includes(pokemon.item)) t.judgment[pokemon.item]++;
			if (pokemon.ability === 'sheerforce' && (id === 'electroshot' || id === 'orderup')) t.sheerforce[id]++;
			if (pokemon.transformed) {
				if (id === 'mimic') t.transformed.mimicFailed++;
				if (id === 'sketch') t.transformed.sketchFailed++;
				if (id === 'relicsong') t.transformed.relicSong++;
				if (pokemon.ability === 'multitype' && pokemon.species.baseSpecies === 'Arceus') t.transformed.multitype++;
			}
		}
		const r = useMove2.call(this, move, pokemon, options);
		if (t) {
			if (pokemon.transformed && pokemon.ability === 'battlebond' && pokemon.side.foe.active[0] && pokemon.side.foe.active[0].hp === 0 && r) t.transformed.battleBond++;
			for (const side of this.battle.sides) for (const p of side.active) if (p && p.transformed && p.ability === 'shieldsdown' && p.hp * 2 <= p.maxhp && p.hp > 0) t.transformed.shieldsDown++;
		}
		return r;
	};
	const addVolatile2 = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linkedStatus) {
		const t = c();
		const eff = (sourceEffect && sourceEffect.id) || (this.battle.effect && this.battle.effect.id);
		const r = addVolatile2.call(this, status, source, sourceEffect, linkedStatus);
		if (t && r) {
			if (status === 'disable') { t.charge.disableStarted++; if (eff === 'cursedbody') t.charge.cursedBodyDisabled++; }
			if (status === 'charge') { if (eff === 'electromorphosis') t.charge.electromorphosisCharged++; if (eff === 'windpower') t.charge.windPowerCharged++; }
		}
		return r;
	};
	const add2 = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const t = c();
		if (t && args[0] === 'cant' && args[2] === 'Disable') t.charge.disableCant++;
		if (t && args[0] === 'cant' && args[2] === 'move: Gravity' && args[3] && (args[3].id === 'splash' || args[3] === 'Splash')) t.splash.gravityFail++;
		return add2.apply(this, args);
	};
	const removeVolatile = Pokemon.prototype.removeVolatile;
	Pokemon.prototype.removeVolatile = function (status) {
		const t = c();
		const am = this.battle.activeMove;
		if (t && String(status && status.id || status).toLowerCase() === 'charge' && this.volatiles.charge && am && am.type === 'Electric' && am.id !== 'charge' && dex.moves.get(am.id).type !== 'Electric') t.chargeate.endedByChangedType++;
		return removeVolatile.call(this, status);
	};
	const sampleOf = Battle.prototype.sample;
	Battle.prototype.sample = function (items) {
		const t = c();
		if (t && this.effect && this.effect.id === 'twoturnmove') t.calledcharge.fainted++;
		return sampleOf.call(this, items);
	};
	const disableMove = Pokemon.prototype.disableMove;
	Pokemon.prototype.disableMove = function (moveid, isHidden, sourceEffect) {
		const t = c();
		if (t && !isHidden && this.moveSlots.some(ms => ms.id === String(moveid).toLowerCase().replace(/[^a-z0-9]/g, '') && ms.disabled === 'hidden')) t.imprisondisable.hiddenOverwritten++;
		return disableMove.call(this, moveid, isHidden, sourceEffect);
	};
	const setSpecies = Pokemon.prototype.setSpecies;
	Pokemon.prototype.setSpecies = function (rawSpecies, ...rest) {
		const t = c();
		const r = setSpecies.call(this, rawSpecies, ...rest);
		if (t && r) {
			const name = typeof rawSpecies === 'string' ? rawSpecies : rawSpecies.name;
			if (name === 'Zacian-Crowned') t.zacian.zacianCrowned++;
			if (name === 'Zamazenta-Crowned') t.zacian.zamazentaCrowned++;
		}
		return r;
	};
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (boost_, target, source, effect, isSecondary, isSelf) {
		const t = c();
		const r = boost.call(this, boost_, target, source, effect, isSecondary, isSelf);
		const eid = (effect && effect.id) || (this.effect && this.effect.id);
		if (t && r) {
			if (eid === 'intrepidsword') t.zacian.intrepidSwordBoost++;
			if (eid === 'dauntlessshield') t.zacian.dauntlessShieldBoost++;
			if (eid === 'magneticflux') t.flux.boosted++;
		}
		return r;
	};
	const suppressingAbility = Battle.prototype.suppressingAbility;
	Battle.prototype.suppressingAbility = function (target) {
		const t = c();
		const r = suppressingAbility.call(this, target);
		if (t && r && target && target.ability in t.breaker.mold) {
			if (target.ability === 'mindseye' && this.activeMove && this.activeMove.boosts && this.activeMove.boosts.accuracy < 0 && this.activePokemon && this.activePokemon.ability === 'moldbreaker') t.breaker.mindsEyeBroken++;
		}
		return r;
	};
	const ignoringAbility = Pokemon.prototype.ignoringAbility;
	Pokemon.prototype.ignoringAbility = function () {
		const t = c();
		const r = ignoringAbility.call(this);
		return r;
	};
	const terastallize = BattleActions.prototype.terastallize;
	BattleActions.prototype.terastallize = function (pokemon) {
		const t = c();
		if (t && pokemon.transformed && pokemon.species.baseSpecies === 'Morpeko') t.transformed.morpekoTera++;
		return terastallize.call(this, pokemon);
	};
	const eatItem = Pokemon.prototype.eatItem;
	Pokemon.prototype.eatItem = function (force, source, sourceEffect) {
		const t = c();
		const id = this.item;
		const r = eatItem.call(this, force, source, sourceEffect);
		if (t && r && this.species.baseSpecies === 'Mimikyu' && id in t.mimikyu) t.mimikyu[id]++;
		return r;
	};
	// two pseudo-weathers with a handler for one event: tied when both have the fallback subOrder (both have run a callback, or neither), ordered when one is new
	const speedSort = Battle.prototype.speedSort;
	Battle.prototype.speedSort = function (list, comparator) {
		const t = c();
		if (t && list.length >= 2) {
			const ng = list.filter(h => h.effect && h.effect.id === 'noguard');
			if (ng.length === 2 && ng[0].speed === ng[1].speed && this.activeMove && this.activeMove.id === 'acupressure') t.latent.acupressureNoGuardTie++;
			const g = list.find(h => h.effect && h.effect.id === 'gravity'), w = list.find(h => h.effect && h.effect.id === 'wonderroom');
			if (g && w && g.order === w.order && g.priority === w.priority) { if (g.subOrder === w.subOrder) t.wonderroom.gravityWonderRoomTied++; else t.wonderroom.gravityWonderRoomOrdered++; }
		}
		return speedSort.call(this, list, comparator);
	};
	const getConfusionDamage = BattleActions.prototype.getConfusionDamage;
	BattleActions.prototype.getConfusionDamage = function (pokemon, basePower) {
		const t = c();
		if (t && this.battle.field.getPseudoWeather('wonderroom')) t.wonderroom.confusionSelfHit++;
		return getConfusionDamage.call(this, pokemon, basePower);
	};
}

// A scripted choice that Showdown rejects is repaired rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a
// step with no candidate left ends the script (the random policy takes over there). 'commits' counts the decision points Showdown has committed, which is the script step
// that is being rejected.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

// A Metal Burst or Comeuppance hit into a Substitute that leaves fractional HP (the owner's recorded exception): Showdown subtracts a float from the Substitute's HP
let fractional = false;
function installFractionalGuard() {
	const hpOf = (p) => p && p.volatiles && p.volatiles.substitute && p.volatiles.substitute.hp;
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const r = useMove.call(this, move, pokemon, options);
		for (const side of this.battle.sides) for (const p of side.pokemon) { const h = hpOf(p); if (typeof h === 'number' && !Number.isInteger(h)) fractional = true; }
		return r;
	};
}

function recordScenario(scenario, rnd) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		fractional = false;
		try {
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			if (fractional) { const e = new Error('fractional Substitute HP'); e.fractional = true; throw e; }
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			if (e.fractional) throw e;
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10Z_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		console.error('usage: node gen-slice10z.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10z-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.SLICE10Z_NOHOOK) install(); // (the hooks only observe: a recording with them off must be the same, which the nohook check compares)
	installCounters();
	installFractionalGuard();
	const kindCount = {}, kindCut = {};
	let cutCount = 0;
	let policyRetries = 0, quirkRetries = 0, fractionalRetries = 0, skipped = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		// the random policy can pick a switch that record.js's legal list offers and Showdown then refuses (a script's own rejection is repaired inside): the battle is
		// recorded again with another policy seed
		const snapshotTally = JSON.stringify(tally);
		for (let attempt = 0; ; attempt++) {
			try {
				result = recordScenario(scenario, null);
				// record.js lists no switch when every move slot is disabled (its early `return out` in the all-disabled branch), though chooseSwitch accepts one: the trace
				// would hold a legal list that is not the set of accepted choices (reported to the lead). Such a battle is recorded again, its script cut before the step, or
				// with another policy seed after it.
				const q = allDisabledQuirk(result.trace);
				if (q < 0) break;
				quirkRetries++;
				if (process.env.SLICE10Z_VERBOSE) { const st = result.trace.steps[q]; console.error(`quirk (${kind}) step ${q} of ${result.trace.steps.length}: ${JSON.stringify(st.legal)} script ${scenario.choices ? scenario.choices.length : 0}`); }
				tally = JSON.parse(snapshotTally);
				if (attempt >= 14) { result = null; break; }
				const sc = scenario.choices;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 }, sc && q < sc.length ? { choices: sc.slice(0, Math.max(0, q - 1)) } : {});
			} catch (e) {
				tally = JSON.parse(snapshotTally);
				if (e.fractional) {
					fractionalRetries++;
					if (attempt >= 14) { result = null; break; }
					scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
					continue;
				}
				if (attempt >= 8) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				console.error(`seed ${seed} (${kind}): ${e.message}; policy seed ${(scenario.policySeed || 1) + 7919}`);
				policyRetries++;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
			}
		}
		if (!result) { skipped++; continue; }
		const trace = result.trace;
		if (result.scripted) scripted++;
		if (result.cut) { cutCount++; kindCut[kind] = (kindCut[kind] || 0) + 1; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10z-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10z seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed, ${quirkRetries} for a state with every move disabled and a bench, ` +
		`${fractionalRetries} for a Substitute left with fractional HP (${skipped} seeds skipped)`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	for (const id of ENTRY_MOVES) console.error(teamMoves.has(id) ? `${id} is on some team` : `${id.toUpperCase()} ON NO TEAM`);
	console.error(teamAbilities.has('dancer') ? 'dancer is on some team' : 'DANCER ON NO TEAM');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
