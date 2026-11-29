#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10fix" (the four divergences that a review of the slice 10 stack found) and records each on Showdown.
//
// About a tenth of the battles are plain random play; the rest are scripted openings of one kind each (a pair of choices per decision point, null for a side that is not
// asked; the random policy takes over when the script ends, a script Showdown rejects is repaired with the next candidate or cut to its longest accepted prefix):
//   enigma       an Enigma Berry holder that a fixed-damage move hits (Seismic Toss, Night Shade, Super Fang, Dragon Rage, Final Gambit, Counter, Mirror Coat, ...: no typeMod is
//                recorded, `getDamage` returns before `modifyDamage`) with a type chart that says super effective, a genuine super-effective hit (the control), a Disguise
//                Mimikyu hit super effectively (the hit's typeMod is 0 while Disguise is intact, whatever the busted forme's chart says) and an Ice Face Eiscue
//   iceface      an Eiscue-Noice in snow while an Air Lock or Cloud Nine holder is out, whose suppression ends by a switch, a faint, Gastro Acid, Worry Seed or Simple Beam; the
//                control is snow that starts fresh (the forme returns)
//   toxicthread  Toxic Thread (and Swagger, Flatter: a boost and a volatile) into Safeguard, from an Infiltrator user and from one without it
//   transform    Transform or Imposter into an Arceus whose plate is not its forme's type (and every other shape of the Arceus condition), a roosting target and a Terastallized one
// The tally (from Showdown's own methods, observation only) counts the cases each kind reaches, and the run ends with a line saying whether a counter is zero.
// The scaffolding is gen-slice10z.js's (a script Showdown rejects is repaired, the fractional-Substitute guard is not needed: no kind here makes one).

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

const PLATES = ['dracoplate', 'dreadplate', 'earthplate', 'fistplate', 'flameplate', 'icicleplate', 'insectplate', 'ironplate', 'meadowplate', 'mindplate', 'pixieplate',
	'skyplate', 'splashplate', 'spookyplate', 'stoneplate', 'toxicplate', 'zapplate'];
const FIXED = ['seismictoss', 'nightshade', 'superfang', 'dragonrage', 'sonicboom', 'endeavor', 'finalgambit', 'naturesmadness', 'ruination', 'counter', 'mirrorcoat', 'metalburst'];

// whether the type chart says the move's type is super effective against the species (the sum over its types, 0 for an immunity)
const chartMod = (type, speciesId) => {
	const types = dex.species.get(speciesId).types;
	if (!dex.getImmunity(type, types)) return -9;
	return types.reduce((n, t) => n + dex.getEffectiveness(type, t), 0);
};

const teamMoves = new Set(), teamAbilities = new Set(), teamSpecies = new Set(), teamItems = new Set();
let lastKind = 'random';
const counters = {};
const nextOf = (k) => { counters[k] = (counters[k] || 0); return counters[k]++; };

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100003);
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
	const real = pool.species.filter(id => id !== 'shedinja');
	const inert = (id) => !['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail', 'roar', 'whirlwind', 'dragontail', 'circlethrow',
		'memento', 'explosion', 'mistyexplosion', 'selfdestruct', 'trick', 'switcheroo', 'thief', 'knockoff', 'healingwish', 'lunardance', 'transform', 'copycat', 'metronome',
		'sleeptalk', 'mimic', 'sketch', 'safeguard', 'roost', 'snowscape', 'gastroacid', 'worryseed', 'simplebeam'].includes(id) && !mv(id).flags.charge && !mv(id).flags.recharge &&
		!mv(id).flags.dance;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status && !['revivalblessing', 'imprison', 'instruct'].includes(id));
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !m.damage && !m.damageCallback && !m.flags.dance && !['present', 'round', 'fling', 'beatup'].includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const exact = (s, id) => { const sid = dex.species.get(id).id; if (hasSp(sid)) s.species = dex.species.get(id).name; };
	const species = exact;
	const weak = (s, level) => { steady(s, level, 0); s.evs.hp = 0; s.evs.def = 0; s.evs.spd = 0; };

	const kinds = [['random', 10], ['enigma', 40], ['iceface', 20], ['toxicthread', 14], ['transform', 28]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	if (process.env.SLICE10FIX_KIND) kind = process.env.SLICE10FIX_KIND;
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
	// H is faster when hFast (the species are drawn, so the callers that name a species set it after, and keep the order by the levels and the EVs)
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 70;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		const hMon = hIsA ? A : B;
		hMon.evs.def = 128; hMon.evs.spd = 128; hMon.evs.hp = 252; hMon.evs.spe = aFaster === hIsA ? 128 : 0;
		speciesPair(aFaster, A.level, B.level);
	};
	const strike = (cat) => pick(mild.filter(id => !cat || mv(id).category === cat));
	const idle = () => pick(quiet);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(`move ${pick(hMoves)}`, `move ${pick(oMoves)}`));
	const ofType = (types, cat) => attacks.filter(id => types.includes(mv(id).type) && (!cat || mv(id).category === cat));
	const nSpeedUp = (s, base) => { s.evs.spe = 252; s.level = base; };
	void nSpeedUp;

	if (kind === 'enigma') {
		const n = nextOf('enigma');
		const v = n % 9;
		duel(false, 100, 100);
		item(H, 'enigmaberry');
		if (v <= 5) {
			// a fixed-damage move on a holder whose type chart says super effective against it: no typeMod is recorded, so the berry stays. v 5 is Counter or Mirror Coat after a hit of the holder's own
			const cand = FIXED.filter(id => has(id) && (v === 5 ? ['counter', 'mirrorcoat'].includes(id) : !['counter', 'mirrorcoat'].includes(id)));
			const fixed = cand.length ? pick(cand) : 'seismictoss';
			const holders = real.filter(id => chartMod(mv(fixed).type, id) > 0);
			species(H, holders.length ? pick(holders) : pick(real));
			species(O, pick(real.filter(id => id !== 'ditto')));
			set(H, fixed === 'counter' ? strike('Physical') : fixed === 'mirrorcoat' ? strike('Special') : idle(), idle(), idle(), idle());
			set(O, fixed, strike(), idle(), idle());
			// Counter and Mirror Coat answer a hit of the holder's: the holder is faster there
			if (v === 5) {
				const aFaster = hIsA;
				void aFaster;
				H.evs.spe = 252; O.evs.spe = 0;
				species(H, pick(real.filter(id => chartMod(mv(fixed).type, id) > 0 && speStat(id, 100, 252) > 150)));
				species(O, pick(real.filter(id => speStat(id, 100, 0) < 120)));
				set(H, fixed === 'counter' ? strike('Physical') : strike('Special'), idle(), idle(), idle());
				if (!H.moves[0]) set(H, strike(), idle(), idle(), idle());
			}
			scenario.choices = [full(), ...Array.from({ length: 6 }, (_, k) => hc(v === 5 ? 'move 1' : `move ${1 + (k % 2)}`, 'move 1'))];
		} else if (v === 6) {
			// the control: a genuine super-effective hit
			const hs = pick(real);
			species(H, hs);
			const se = attacks.filter(id => mild.includes(id) && chartMod(mv(id).type, hs) > 0);
			set(O, se.length ? pick(se) : strike(), idle(), idle(), idle());
			set(H, idle(), idle(), idle(), idle());
			scenario.choices = [full(), ...Array.from({ length: 4 }, () => hc('move 1', 'move 1'))];
		} else if (v === 7) {
			// a Disguise Mimikyu (Ghost and Fairy) hit by a Ghost, Steel or Poison move, physical or special: the hit that breaks Disguise records typeMod 0
			exact(H, 'mimikyu'); ab(H, 'disguise');
			const strikes = ofType(['Ghost', 'Steel', 'Poison']);
			set(O, strikes.length ? pick(strikes) : strike(), strikes.length ? pick(strikes) : strike(), idle(), idle());
			set(H, idle(), idle(), idle(), idle());
			scenario.choices = [full(), ...Array.from({ length: 5 }, (_, k) => hc('move 1', `move ${1 + (k % 2)}`))];
		} else {
			// an Ice Face Eiscue hit by a physical move that is super effective against Ice (the face absorbs it: typeMod 0) or a special one (it does not)
			exact(H, 'eiscue'); ab(H, 'iceface');
			const phys = n % 2 === 0;
			const strikes = ofType(['Fire', 'Fighting', 'Rock', 'Steel'], phys ? 'Physical' : 'Special');
			set(O, strikes.length ? pick(strikes) : strike(), strikes.length ? pick(strikes) : strike(), idle(), idle());
			set(H, idle(), idle(), idle(), idle());
			scenario.choices = [full(), ...Array.from({ length: 5 }, (_, k) => hc('move 1', `move ${1 + (k % 2)}`))];
		}
	} else if (kind === 'iceface') {
		const n = nextOf('iceface');
		const v = n % 6; // 0 switch out, 1 faint, 2 Gastro Acid, 3 Worry Seed or Simple Beam, 4 the control (no suppressor), 5 the suppressor stays
		const eiscueFast = false;
		duel(eiscueFast, 100, 100);
		exact(H, 'eiscue'); ab(H, 'iceface');
		exact(O, pick(real.filter(id => dex.species.get(id).types.every(t => t !== 'Ice') && !['eiscue'].includes(id))));
		if (v === 1) weak(O, 5); // (steady resets the ability, so before it is set)
		if (v !== 4) ab(O, pick(['airlock', 'cloudnine']));
		const phys = strike('Physical');
		const foeAbility = pick(['worryseed', 'simplebeam'].filter(has));
		set(H, 'snowscape', v === 1 ? strike() : idle(), has('gastroacid') ? 'gastroacid' : idle(), foeAbility || idle());
		set(O, phys, idle(), idle(), idle());
		steady(benchO(1), 100, 0);
		const second = v === 0 || v === 4 || v === 5 ? hc('move 2', v === 0 ? 'switch 2' : 'move 2')
			: v === 1 ? hc('move 2', 'move 2')
			: v === 2 ? hc('move 3', 'move 2')
			: hc('move 4', 'move 2');
		scenario.choices = [full(), hc('move 1', 'move 1'), second, ...(v === 1 ? [hc(null, 'switch 2')] : []), ...Array.from({ length: 5 }, () => hc('move 1', 'move 2'))];
	} else if (kind === 'toxicthread') {
		const n = nextOf('toxicthread');
		const infiltrates = n % 2 === 0;
		const shape = Math.floor(n / 2) % 3; // 0 Toxic Thread (a boost and a status), 1 Swagger, 2 Flatter (a boost and a volatile)
		duel(false, 100, 100);
		ab(H, infiltrates ? 'infiltrator' : 'noability');
		set(H, 'toxicthread', has('swagger') ? 'swagger' : idle(), has('flatter') ? 'flatter' : idle(), idle());
		set(O, 'safeguard', idle(), idle(), idle());
		void shape;
		const order = shape === 0 ? [1, 2, 3, 1] : shape === 1 ? [2, 1, 3, 2] : [3, 1, 2, 3];
		scenario.choices = [full(), hc('move 4', 'move 1'), ...order.map(m => hc(`move ${m}`, 'move 2')), ...Array.from({ length: 3 }, (_, k) => hc(`move ${1 + (k % 3)}`, 'move 3'))];
	} else {
		const n = nextOf('transform');
		const v = n % 10;
		duel(false, 100, 100);
		exact(H, 'ditto');
		const viaImposter = v <= 4 && n % 2 === 0;
		if (viaImposter) { ab(H, 'imposter'); set(H, strike(), idle(), strike(), idle()); } else { ab(H, 'limber'); set(H, 'transform', strike(), idle(), strike()); }
		const typeNames = ['Fire', 'Water', 'Electric', 'Grass', 'Ice', 'Ghost', 'Dragon', 'Fairy', 'Fighting', 'Ground', 'Rock', 'Steel', 'Psychic', 'Dark', 'Bug', 'Poison', 'Flying'];
		const plateOf = (type) => PLATES.find(p => dex.items.get(p).onPlate === type);
		const arceus = (type) => { exact(O, type ? `arceus${type.toLowerCase()}` : 'arceus'); };
		const t1 = typeNames[(Math.floor(n / 10) * 3 + v) % typeNames.length], t2 = typeNames[(Math.floor(n / 10) * 3 + v + 5) % typeNames.length];
		let script;
		if (v <= 4) {
			// the Arceus condition (conditions.ts 856-870): v 0 plate of another type on the base forme, 1 its own plate, 2 a non-plate item on a typed forme, 3 a plate and no Multitype,
			// 4 a plate on a typed forme with a plate of another type
			if (v === 0) { arceus(null); item(O, plateOf(t1)); ab(O, 'multitype'); }
			if (v === 1) { arceus(t1); item(O, plateOf(t1)); ab(O, 'multitype'); }
			if (v === 2) { arceus(t1); item(O, pick(['leftovers', 'sitrusberry', 'lifeorb', ''])); ab(O, 'multitype'); }
			if (v === 3) { arceus(null); item(O, plateOf(t1)); ab(O, 'noability'); }
			if (v === 4) { arceus(t1); item(O, plateOf(t2)); ab(O, 'multitype'); }
			set(O, strike(), strike(), strike(), idle());
			script = viaImposter ? [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3])] : [full(), hc('move 1', 'move 1'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3])];
		} else if (v <= 7) {
			// a roosting target (the foe is faster and roosts first; Ditto's Transform follows): a Flying type, or an Arceus-Flying with Sky Plate or a plate of another type
			if (v === 7) { arceus(v === 7 && n % 2 === 0 ? 'Flying' : null); item(O, v === 7 && n % 2 === 0 ? 'skyplate' : plateOf(t1)); ab(O, 'multitype'); }
			else exact(O, pick(real.filter(id => dex.species.get(id).types.includes('Flying') && id !== 'ditto')));
			if (v === 6) exact(O, pick(real.filter(id => dex.species.get(id).types.includes('Flying') && dex.species.get(id).types.length === 2 && id !== 'ditto')));
			// Roost fails at full HP (no volatile): the first turn is a hit of Ditto's, the second the Roost and the Transform
			const oTypes = dex.species.get(O.species).types;
			const hits = mild.filter(id => dex.getImmunity(mv(id).type, oTypes));
			set(O, 'roost', pick(hits), strike(), idle());
			set(H, 'transform', pick(hits), idle(), strike());
			O.evs.spe = 252; H.evs.spe = 0; O.level = 100;
			script = [full(), hc('move 2', 'move 2'), hc('move 1', 'move 1'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
		} else {
			// a Terastallized target (Terastallization comes before the moves of the turn): its own types, or an Arceus's, are what Transform copies
			if (v === 9) { arceus(null); item(O, plateOf(t1)); ab(O, 'multitype'); }
			set(O, strike(), strike(), strike(), idle());
			O.teraType = pick(typeNames.filter(t => t !== t1));
			O.evs.spe = 252; H.evs.spe = 0;
			script = [full(), hc('move 1', 'move 1 terastallize'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3])];
		}
		H.moves = H.moves.slice();
		scenario.choices = script;
	}
	noteTeams();
	return scenario;
}

// The first step at which a scripted choice is not in the recorded legal list, or at which a side with a live bench has every move slot disabled with no switch in the
// legal list (record.js's early return), or -1.
function allDisabledQuirk(trace) {
	for (let k = 0; k < trace.steps.length; k++) {
		const st = trace.steps[k];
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
		enigma: { fixedChartSuper: 0, fixedChartSuperKept: 0, fixedSeismicToss: 0, fixedNightShade: 0, fixedSuperFang: 0, genuineEaten: 0, disguiseSuper: 0, disguiseSuperKept: 0, iceFacePhysSuper: 0, iceFaceSpecialSuperEaten: 0 },
		iceface: { suppressEndInSnow: 0, restoredByFreshSnow: 0, switchedOut: 0, fainted: 0, gastroAcid: 0, abilityChanged: 0, suppressedBroken: 0 },
		toxicthread: { infiltrator: 0, plain: 0, infiltratorPoisoned: 0, plainBlocked: 0, swagger: 0, flatter: 0, boostConfuseInfiltrated: 0 },
		transform: { arceusPlateMismatch: 0, arceusPlateMatch: 0, arceusNoMultitype: 0, arceusNonPlate: 0, roosting: 0, roostingArceus: 0, terastallized: 0, terastallizedArceus: 0, imposter: 0, move: 0 },
	};
}

function install() {
	const c = () => tally;
	const getDamage = BattleActions.prototype.getDamage;
	BattleActions.prototype.getDamage = function (source, target, move, suppressMessages) {
		const t = c();
		if (t && target && target.item === 'enigmaberry' && move && typeof move === 'object' && move.type) {
			const moveObj = move;
			const chart = chartMod(moveObj.type, target.species.id);
			const eaten0 = target.item === 'enigmaberry';
			const fixed = !!(moveObj.damage || moveObj.damageCallback);
			const hpBefore = target.hp;
			const r = getDamage.call(this, source, target, move, suppressMessages);
			void eaten0; void hpBefore;
			if (fixed && chart > 0 && r) {
				t.enigma.fixedChartSuper++;
				if (moveObj.id === 'seismictoss') t.enigma.fixedSeismicToss++;
				if (moveObj.id === 'nightshade') t.enigma.fixedNightShade++;
			}
			if (fixed && moveObj.id === 'superfang' && r) t.enigma.fixedSuperFang++;
			if (!fixed && target.species.baseSpecies === 'Mimikyu' && target.ability === 'disguise' && target.species.id === 'mimikyu' && chartMod(moveObj.type, 'mimikyubusted') > 0) t.enigma.disguiseSuper++;
			if (!fixed && target.species.id === 'eiscue' && target.ability === 'iceface' && moveObj.category === 'Physical' && chartMod(moveObj.type, 'eiscue') > 0) t.enigma.iceFacePhysSuper++;
			return r;
		}
		return getDamage.call(this, source, target, move, suppressMessages);
	};
	// a berry eaten by Enigma Berry's own Hit, and a berry that stayed: counted after the move
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const t = c();
		const id = typeof move === 'string' ? move : move.id;
		const foe = pokemon.side.foe.active[0];
		const pre = t && foe ? { item: foe.item, safeguard: !!foe.side.sideConditions.safeguard, status: foe.status, conf: !!foe.volatiles.confusion, ability: pokemon.ability, hp: foe.hp, sp: foe.species.id, disguise: foe.species.id === 'mimikyu' && foe.ability === 'disguise', face: foe.species.id === 'eiscue' && foe.ability === 'iceface' } : null;
		const r = useMove.call(this, move, pokemon, options);
		if (t && pre && foe) {
			const m = dex.moves.get(id);
			if (pre.item === 'enigmaberry') {
				const eaten = foe.item !== 'enigmaberry';
				const fixed = !!(m.damage || m.damageCallback);
				if (fixed && chartMod(m.type, pre.sp) > 0 && pre.hp > 0 && foe.hp > 0 && !eaten) t.enigma.fixedChartSuperKept++;
				if (!fixed && m.category !== 'Status' && eaten && !pre.disguise && !(pre.face && m.category === 'Physical') && chartMod(m.type, pre.sp) > 0) t.enigma.genuineEaten++;
				if (pre.face && m.category === 'Special' && eaten && chartMod(m.type, 'eiscue') > 0) t.enigma.iceFaceSpecialSuperEaten++;
				if (pre.disguise && !fixed && m.category !== 'Status' && !eaten && chartMod(m.type, 'mimikyubusted') > 0) t.enigma.disguiseSuperKept++;
			}
			if (['toxicthread', 'swagger', 'flatter'].includes(id) && pre.safeguard) {
				const inf = pre.ability === 'infiltrator';
				if (id === 'toxicthread') {
					if (inf) { t.toxicthread.infiltrator++; if (foe.status === 'psn' && !pre.status) t.toxicthread.infiltratorPoisoned++; } else { t.toxicthread.plain++; if (!foe.status) t.toxicthread.plainBlocked++; }
				} else {
					t.toxicthread[id]++;
					if (inf && foe.volatiles.confusion && !pre.conf) t.toxicthread.boostConfuseInfiltrated++;
				}
			}
		}
		return r;
	};
	const transformInto = Pokemon.prototype.transformInto;
	Pokemon.prototype.transformInto = function (pokemon, effect) {
		const t = c();
		if (t && pokemon) {
			const arceus = pokemon.species.baseSpecies === 'Arceus';
			const plate = pokemon.getItem().onPlate;
			if (effect && effect.id === 'imposter') t.transform.imposter++; else t.transform.move++;
			if (arceus) {
				if (pokemon.ability !== 'multitype') t.transform.arceusNoMultitype++;
				else if (!plate) t.transform.arceusNonPlate++;
				else if (pokemon.species.types[0] !== plate) t.transform.arceusPlateMismatch++;
				else t.transform.arceusPlateMatch++;
			}
			if (pokemon.volatiles.roost) { t.transform.roosting++; if (arceus) t.transform.roostingArceus++; }
			if (pokemon.terastallized) { t.transform.terastallized++; if (arceus) t.transform.terastallizedArceus++; }
		}
		return transformInto.call(this, pokemon, effect);
	};
	const eachEvent = Battle.prototype.eachEvent;
	Battle.prototype.eachEvent = function (eventid, effect, relayVar) {
		const t = c();
		if (t && eventid === 'WeatherChange') {
			const e = effect || this.effect;
			const noice = [].concat(...this.sides.map(s => s.active)).some(p => p && p.hp && p.species.id === 'eiscuenoice');
			const snow = ['snowscape', 'hail'].includes(this.field.weather);
			if (e && e.suppressWeather && noice && snow && this.effectState && this.effectState.ending) {
				t.iceface.suppressEndInSnow++;
				if (this.effectState.target && this.effectState.target.hp === 0) t.iceface.fainted++;
			}
		}
		return eachEvent.call(this, eventid, effect, relayVar);
	};
	const formeChange = Pokemon.prototype.formeChange;
	Pokemon.prototype.formeChange = function (speciesId, source, isPermanent, abilitySlot, message) {
		const t = c();
		const was = this.species.id;
		const r = formeChange.call(this, speciesId, source, isPermanent, abilitySlot, message);
		if (t && was === 'eiscuenoice' && this.species.id === 'eiscue' && source && source.id === 'iceface') t.iceface.restoredByFreshSnow++;
		return r;
	};
	const setAbility = Pokemon.prototype.setAbility;
	Pokemon.prototype.setAbility = function (ability, source, sourceEffect, isFromFormeChange, isTransform) {
		const t = c();
		const sup = ['airlock', 'cloudnine'].includes(this.ability) && this.side.foe.active[0] && this.side.foe.active[0].species.id === 'eiscuenoice' && ['snowscape', 'hail'].includes(this.battle.field.weather);
		const r = setAbility.call(this, ability, source, sourceEffect, isFromFormeChange, isTransform);
		if (t && sup && r && !isTransform) t.iceface.abilityChanged++;
		return r;
	};
	const addVolatile = Pokemon.prototype.addVolatile;
	Pokemon.prototype.addVolatile = function (status, source, sourceEffect, linkedStatus) {
		const t = c();
		const sup = t && (status === 'gastroacid' || (typeof status === 'object' && status.id === 'gastroacid')) && ['airlock', 'cloudnine'].includes(this.ability) &&
			this.side.foe.active[0] && this.side.foe.active[0].species.id === 'eiscuenoice' && ['snowscape', 'hail'].includes(this.battle.field.weather);
		const r = addVolatile.call(this, status, source, sourceEffect, linkedStatus);
		if (sup && r) t.iceface.gastroAcid++;
		return r;
	};
	const runSwitch = Pokemon.prototype.clearVolatile;
	Pokemon.prototype.clearVolatile = function (...args) {
		const t = c();
		if (t && this.isActive && ['airlock', 'cloudnine'].includes(this.ability) && ['snowscape', 'hail'].includes(this.battle.field.weather) && this.hp > 0 &&
			this.side.foe.active[0] && this.side.foe.active[0].species.id === 'eiscuenoice') t.iceface.switchedOut++;
		return runSwitch.apply(this, args);
	};
	// a decision point with the suppressor in, Eiscue-Noice and snow (the suppression holds: the forme is still broken)
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) {
		const t = c();
		if (t) {
			for (const s of this.sides) {
				const p = s.active[0], f = s.foe.active[0];
				if (p && f && f.species.id === 'eiscuenoice' && ['airlock', 'cloudnine'].includes(p.ability) && !p.volatiles.gastroacid && ['snowscape', 'hail'].includes(this.field.weather)) t.iceface.suppressedBroken++;
			}
		}
		return commit.apply(this, args);
	};
}

// A scripted choice that Showdown rejects is repaired rather than the script cut: the step's rejected side gets the next candidate, in the order moves then switches, and a
// step with no candidate left ends the script (the random policy takes over there). 'commits' counts the decision points Showdown has committed.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

function recordScenario(scenario) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	let repairs = 0;
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		try {
			const trace = record(Object.assign({}, scenario, choices ? { choices } : {}));
			return { trace, scripted: !!choices, cut: choices && choices.length < scenario.choices.length ? scenario.choices.length - choices.length : 0, repairs };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
			if (process.env.SLICE10FIX_VERBOSE) console.error(`repair (${lastKind}) step ${commits}: ${e.message}`);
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
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10fix.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10fix-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	if (!process.env.SLICE10FIX_NOHOOK) install(); // (the hooks only observe)
	installCounters();
	const kindCount = {}, kindCut = {};
	let cutCount = 0, policyRetries = 0, quirkRetries = 0, skipped = 0, turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result;
		const snapshotTally = JSON.stringify(tally);
		for (let attempt = 0; ; attempt++) {
			try {
				result = recordScenario(scenario);
				const q = allDisabledQuirk(result.trace);
				if (q < 0) break;
				quirkRetries++;
				tally = JSON.parse(snapshotTally);
				if (attempt >= 14) { result = null; break; }
				const sc = scenario.choices;
				scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 }, sc && q < sc.length ? { choices: sc.slice(0, Math.max(0, q - 1)) } : {});
			} catch (e) {
				tally = JSON.parse(snapshotTally);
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
		fs.writeFileSync(path.join(outDir, `slice10fix-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10fix seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again with another policy seed, ${quirkRetries} for a state with every move disabled and a bench (${skipped} seeds skipped)`);
	console.error(`  ${cutCount} scripts cut short at an unexpected request, by kind: ${JSON.stringify(kindCut)}`);
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(tally)) { console.error(`  ${k}: ${JSON.stringify(v)}`); walk(k, v); }
	console.error(zeros.length ? `ZERO COUNTERS: ${zeros.join(', ')}` : 'no counter is zero');
}

module.exports = { assign };
