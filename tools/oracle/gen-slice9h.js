#!/usr/bin/env node
'use strict';
// Generates battles for "slice 9h" (berries and eating) and records each on Showdown.
//
// Slice 9h lets in thirteen items and three moves:
//   Sitrus Berry          onUpdate at half HP, onTryEatItem (TryHeal; Berserk refuses a healing berry after a single-hit move), onEat heals a quarter
//   Lum Berry             onAfterSetStatus and onUpdate: a status (or confusion) eats it, onEat cures it
//   Chesto Berry          onUpdate asleep, onEat cures (no sleep exists yet: it is held and inert)
//   Shuca, Colburn,       onSourceModifyDamage: a super effective hit of the berry's type (not on a Substitute) eats it and is halved
//   Tanga, Chople, Roseli
//   Custap Berry          onFractionalPriority: at a quarter of the HP or less it is eaten for +0.1 priority, when the queue is built
//   Quick Claw            onFractionalPriority: randomChance(1, 5) for +0.1, drawn for every queued move action
//   Kee Berry             onAfterMoveSecondary: a Physical move eats it (+1 Defense)
//   Lansat, Salac Berry   onUpdate at a quarter of the HP (focusenergy; +1 Speed)
//   Bug Bite              the user eats the target's berry (takeItem, Eat, EatItem; no TryEatItem)
//   Fling                 power and effect from the item (a berry is eaten by the target, an orb adds its status); the item goes at the next Update
//   Recycle               restores lastItem
// and the eat path under them: Unburden, Knock Off, Trick, Switcheroo, Thief, Magician, Pickpocket, Poltergeist, the staleness of a restorative berry.
//
// The teams are slice 6's (gen-slice6.js `assign`) with the slice's items on about a third of the sets. About 35% of the battles are plain random
// play over those teams; the rest are scripted openings. A script is a program, not a list: at every decision point it reads the battle (through
// the Showdown Battle that `record` plays) and gives each side's choice from the state, then the random policy takes over. The kinds:
//   sitrus     Sitrus Berry at half HP: plain hits, a Berserk holder (single-hit and multi-hit moves: checkedBerserk), Unburden, a Substitute, Recycle
//              after the eat, the holder knocked out in the same hit, a holder that Knock Off, Thief or Trick takes it from first
//   pinch      Lansat, Salac, Kee and Custap Berry at a quarter of the HP or less, with a frail holder and strong hits (Kee against Physical and
//              Special moves), and a holder that recovers back above the line
//   custap     Custap Berry against a faster foe (the eat while the queue is built, then the order), and with a Quick Claw foe
//   resist     each resist berry against a super effective hit of its type (and a not very effective, a neutral, another type), behind a
//              Substitute, and against a multi-hit move
//   quickclaw  a Quick Claw holder on either side, many turns (a draw for each move action, the order it changes), with switches
//   lum        Lum Berry against Toxic, Will-O-Wisp, Thunder Wave and secondaries, Toxic Spikes on a switch-in, Synchronize, Flame Orb and Toxic Orb
//   bugbite    Bug Bite against a berry holder (each berry, Sitrus above and below the heal), against none, behind a Substitute, a knockout
//   fling      Fling with a berry, an orb, a plain item, a high-power item, no item, Unburden, into a Substitute, and into a Pickpocket or Magician
//   recycle    Recycle after a berry was eaten, after Fling, after Knock Off (no restore), twice, and with a held item
//   items      Knock Off, Trick, Switcheroo, Thief, Magician, Pickpocket and Poltergeist against berry holders
//   unburden   Unburden holders whose berry is eaten (the speed doubles; the speed order of the next turn)
//
// Usage:
//   node gen-slice9h.js <outDir> <count> <poolFile> [firstSeed=1]
//
// <poolFile> is JSON {"moves", "species", "abilities", "items"} (ids).
//
// Output: <outDir>/slice9h-<seed>.json, plus slice9h-{moves,species,abilities,items}.json (copies of the pool). A tally of the branches is printed to
// stderr; it is computed by wrapping Showdown's own methods (observation only: the wrappers pass every argument and result through).

const fs = require('fs');
const path = require('path');

const SHOWDOWN_DIR = process.env.SHOWDOWN_DIR ||
	path.resolve(__dirname, '..', '..', 'local', 'showdown');
const { Dex, Battle, Pokemon } = require(path.join(SHOWDOWN_DIR, 'dist', 'sim'));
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

const RESIST = { shucaberry: 'Ground', colburberry: 'Dark', tangaberry: 'Bug', chopleberry: 'Fighting', roseliberry: 'Fairy' };
const BERRIES = ['sitrusberry', 'lumberry', 'chestoberry', 'custapberry', 'keeberry', 'lansatberry', 'salacberry', ...Object.keys(RESIST)];
const NEW_ITEMS = [...BERRIES, 'quickclaw'];
const NEW_MOVES = ['bugbite', 'fling', 'recycle'];
const CHOICE = ['choiceband', 'choicespecs', 'choicescarf'];
const RECOVERY = ['recover', 'roost', 'slackoff', 'softboiled', 'milkdrink', 'moonlight', 'synthesis', 'shoreup'];
const IDLE = ['recover', 'swordsdance', 'calmmind', 'roost'];
const STATUS_MOVES = ['toxic', 'willowisp', 'thunderwave', 'glare', 'stunspore', 'poisonpowder', 'poisongas'];
const itemName = (id) => id === '' ? '' : dex.items.get(id).name;
const abilityName = (id) => id === 'noability' ? 'No Ability' : dex.abilities.get(id).name;
const speStat = (id, level, ev) => Math.floor(Math.floor((2 * dex.species.get(id).baseStats.spe + 31 + Math.floor(ev / 4)) * level / 100) + 5);

// the Battle that `record` is playing (record builds its own; the scripts read it)
let currentBattle = null;

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2246822519 + 2654435761);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasItem = (id) => pool.items.includes(id);
	for (const id of NEW_ITEMS) if (!hasItem(id)) throw new Error(`the pool has no item ${id}`);
	for (const id of NEW_MOVES) if (!has(id)) throw new Error(`the pool has no move ${id}`);
	for (const id of ['toxic', 'willowisp', 'thunderwave', 'knockoff', 'thief', 'trick', 'switcheroo', 'toxicspikes', 'recover', 'uturn', 'substitute']) {
		if (!has(id)) throw new Error(`the pool has no ${id}`);
	}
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
	const sp = (id) => dex.species.get(id);
	const speciesName = (id) => sp(id).name;
	const real = pool.species.filter(id => id !== 'shedinja');
	const byType = (t) => real.filter(id => sp(id).types.includes(t));
	const put = (s, id) => {
		if (s.moves.includes(id)) return;
		s.moves.splice(int(4), 1, id);
		s.moves = [...new Set(s.moves)].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(pool.moves); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const setItem = (s, id) => { s.item = itemName(id); };
	const setAbility = (s, id) => { s.ability = abilityName(id); };

	// the sprinkle: this slice's items on about a third of the sets (the bench and the leads of the random battles), with the moves that meet them
	const moveKit = ['bugbite', 'fling', 'recycle', 'knockoff', 'thief', 'trick', 'switcheroo', 'toxic', 'willowisp', 'thunderwave', 'toxicspikes', 'uturn',
		'substitute', 'earthquake', 'closecombat', 'darkpulse', 'bugbuzz', 'moonblast', 'doublehit', 'bulletseed', 'poltergeist'].filter(has);
	const abilityKit = ['unburden', 'berserk', 'magician', 'pickpocket', 'synchronize', 'sturdy', 'magicbounce'].filter(a => pool.abilities.includes(a));
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		if (int(100) < 36) setItem(s, pick(NEW_ITEMS));
		if (int(100) < 34) put(s, pick(moveKit));
		if (int(100) < 14) setAbility(s, pick(abilityKit));
	}
	const kinds = [
		['random', 35], ['sitrus', 9], ['pinch', 8], ['custap', 5], ['resist', 9], ['quickclaw', 4], ['lum', 5], ['bugbite', 6], ['fling', 8],
		['recycle', 4], ['items', 5], ['unburden', 2],
	];
	const roll = int(100);
	let kind = 'random', acc = 0;
	for (const [k, w] of kinds) { acc += w; if (roll < acc) { kind = k; break; } }
	scenario.kind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const ctrl = { A: aIdx, B: bIdx, program: [[], []], turns: 0 };

	// ---- move catalogues (every move is in the pool)
	const plain = (id) => { const m = mv(id); return m.category !== 'Status' && m.priority === 0 && !m.selfSwitch && !m.forceSwitch && !m.selfdestruct && !m.mindBlownRecoil && !m.flags.charge && !m.flags.recharge && !m.self && !m.recoil && !m.drain && !m.ohko && m.flags.protect && (m.accuracy === true || m.accuracy === 100); };
	const attacks = pool.moves.filter(id => plain(id) && mv(id).basePower >= 35 && mv(id).basePower <= 80 && !mv(id).multihit && !(mv(id).secondaries || []).length);
	const strong = pool.moves.filter(id => plain(id) && mv(id).basePower >= 85 && !mv(id).multihit);
	const multiAll = pool.moves.filter(id => plain(id) && mv(id).multihit);
	const phys = (xs) => xs.filter(id => mv(id).category === 'Physical');
	const spec = (xs) => xs.filter(id => mv(id).category === 'Special');
	const ofType = (xs, t) => xs.filter(id => mv(id).type === t);
	const types = (s) => sp(s.species.toLowerCase().replace(/[^a-z0-9]/g, '')).types;
	const canHit = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const pickFor = (ids, s) => { const ok = ids.filter(id => canHit(id, s)); return pick(ok.length ? ok : ids); };
	const statusUsable = STATUS_MOVES.filter(has);
	const effOf = (type, id) => dex.getEffectiveness(type, sp(id).types);
	const weakTo = (type) => real.filter(id => dex.getImmunity(type, sp(id).types) && effOf(type, id) > 0);
	const resistTo = (type) => real.filter(id => dex.getImmunity(type, sp(id).types) && effOf(type, id) < 0);

	const steady = (s, spe) => {
		s.level = 100; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
		if (s.item === 'Assault Vest' || s.item === 'Heavy-Duty Boots') s.item = '';
	};
	const speeds = (aFaster) => {
		steady(A, aFaster ? 252 : 0); steady(B, 0);
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, 100, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, 100, 0) + 10 : speStat(b, 100, 0) > sa + 10));
			if (bs.length) { A.species = speciesName(a); B.species = speciesName(pick(bs)); return; }
		}
		throw new Error('no speed pair');
	};
	const bulky = (s) => { s.nature = 'Bold'; s.evs = Object.assign({}, s.evs, { hp: 252, def: 252, spd: 4 }); };
	// a holder that a few strong hits take through half and a quarter of its HP
	const frail = (s) => { s.level = 40 + int(35); s.nature = 'Hardy'; s.evs = Object.assign({}, s.evs, { hp: 4 * int(40), def: 0, spd: 0 }); };
	const setSpecies = (s, id) => { s.species = speciesName(id); };
	const moves = (s, ...ids) => { s.moves = [...new Set([...ids, ...IDLE])].slice(0, 4); };
	const clean = (s) => { s.item = ''; s.ability = 'No Ability'; };
	clean(A); clean(B);
	const aFaster = int(2) === 0;
	const turns = (n) => { ctrl.turns = n; };
	const prog = (who, f) => { ctrl.program[who === 'A' ? aIdx : bIdx] = f; };
	const always = (...ids) => () => ids;
	const hpFrac = (p) => p.hp / p.maxhp;
	const mine = (b, sideIdx) => b.sides[sideIdx].active[0];
	const rec = () => pick(RECOVERY.filter(has)) || 'recover';
	const berryOf = (...xs) => pick(xs);
	const needB = () => { if (!ctrl.program[bIdx].length && typeof ctrl.program[bIdx] !== 'function') { moves(B, 'recover'); prog('B', always('recover')); } };

	if (kind === 'sitrus') {
		const v = int(10);
		speeds(aFaster); bulky(B); setItem(B, 'sitrusberry');
		const hit = pickFor(int(3) === 0 ? attacks : strong, B);
		moves(A, hit); moves(B, rec());
		prog('A', always(hit)); prog('B', always(B.moves[0]));
		if (v === 0) { frail(B); }
		else if (v === 1) { setAbility(B, 'berserk'); frail(B); }
		else if (v === 2) { setAbility(B, 'berserk'); frail(B); const m = multiAll.length ? pickFor(multiAll, B) : hit; moves(A, m); prog('A', always(m)); }
		else if (v === 3) { setAbility(B, 'unburden'); frail(B); }
		else if (v === 4) { moves(B, 'substitute', 'recycle', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : ['recycle', rec()]); frail(B); }
		else if (v === 5) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); frail(B); }
		else if (v === 6) { moves(A, 'knockoff', hit); prog('A', (b, s, t) => t === 1 ? ['knockoff'] : [hit]); frail(B); }
		else if (v === 7) { moves(A, 'thief', hit); setItem(A, ''); prog('A', (b, s, t) => t === 1 ? ['thief'] : [hit]); frail(B); }
		else if (v === 8) { setItem(A, 'sitrusberry'); moves(A, 'trick', hit); prog('A', (b, s, t) => t === 1 ? ['trick'] : [hit]); frail(A); frail(B); }
		else { B.level = 100; setAbility(B, 'sturdy'); }
		turns(10);
	} else if (kind === 'pinch') {
		const v = int(8);
		speeds(aFaster); bulky(B); frail(B);
		const berry = pick(['lansatberry', 'salacberry', 'keeberry', 'keeberry', 'custapberry']);
		setItem(B, berry);
		const m = v < 3 ? pickFor(phys(strong).length ? phys(strong) : strong, B) : v < 5 ? pickFor(spec(strong).length ? spec(strong) : strong, B) : pickFor(strong, B);
		moves(A, m); moves(B, rec());
		prog('A', always(m));
		if (v === 6) prog('B', (b, s, t) => hpFrac(mine(b, bIdx)) < 0.3 ? [rec()] : [...IDLE]);
		else prog('B', always(B.moves[0]));
		if (v === 7) { setAbility(B, 'berserk'); }
		turns(10);
	} else if (kind === 'custap') {
		const v = int(5);
		speeds(true); frail(B); setItem(B, 'custapberry');
		const m = pickFor(strong, B);
		moves(A, m); moves(B, pickFor(attacks, A));
		prog('A', always(m)); prog('B', always(B.moves[0]));
		if (v === 1) { setItem(A, 'quickclaw'); }
		else if (v === 2) { setItem(A, 'custapberry'); frail(A); }
		else if (v === 3) { setAbility(B, 'unburden'); }
		else if (v === 4) { moves(B, 'recycle', pickFor(attacks, A)); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [pickFor(attacks, A)] : ['recycle']); }
		turns(10);
	} else if (kind === 'resist') {
		const berry = pick(Object.keys(RESIST));
		const ty = RESIST[berry];
		const v = int(8);
		speeds(aFaster); setItem(B, berry);
		const cands = [...attacks, ...strong].filter(id => mv(id).type === ty);
		const atk = cands.length ? pick(cands) : pickFor(attacks, B);
		const weak = weakTo(ty);
		if (weak.length) { setSpecies(B, pick(weak)); steady(B, 0); }
		bulky(B); B.level = 100;
		moves(A, atk); moves(B, rec());
		prog('A', always(atk)); prog('B', always(B.moves[0]));
		if (v === 0 && resistTo(ty).length) { setSpecies(B, pick(resistTo(ty))); }                       // not very effective: no eat
		else if (v === 1) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); } // behind a Substitute
		else if (v === 2 && multiAll.length) { const m = pick(multiAll); moves(A, m, atk); prog('A', (b, s, t) => t === 1 ? [m] : [atk]); }
		else if (v === 3) { const other = pick(attacks.filter(id => mv(id).type !== ty)); moves(A, other, atk); prog('A', (b, s, t) => t === 1 ? [other] : [atk]); }
		else if (v === 4) { setItem(A, 'quickclaw'); }
		else if (v === 5) { moves(B, 'recycle', rec()); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		else if (v === 6) { setAbility(B, 'unburden'); }
		turns(9);
	} else if (kind === 'quickclaw') {
		speeds(aFaster); setItem(int(2) ? B : A, 'quickclaw');
		const m = pickFor(attacks, B); moves(A, m); moves(B, pickFor(attacks, A));
		if (int(3) === 0) { setItem(A, 'quickclaw'); setItem(B, 'quickclaw'); }
		prog('A', always(m)); prog('B', always(B.moves[0]));
		if (int(3) === 0) prog('B', (b, s, t) => t % 3 === 0 ? ['switch 2'] : [B.moves[0]]);
		turns(14);
	} else if (kind === 'lum') {
		const v = int(8);
		speeds(aFaster); bulky(B); setItem(B, int(4) === 0 ? 'chestoberry' : 'lumberry');
		const st = pick(statusUsable);
		moves(A, st, pickFor(attacks, B)); moves(B, rec());
		prog('A', (b, s, t) => t % 2 === 1 ? [st] : [pickFor(attacks, B)]); prog('B', always('recover'));
		if (v === 1) { setAbility(A, 'synchronize'); setAbility(B, 'synchronize'); }
		else if (v === 2) { setAbility(B, 'synchronize'); }
		else if (v === 3) { setItem(A, pick(['flameorb', 'toxicorb'])); setItem(B, 'lumberry'); }
		else if (v === 4) {
			// Toxic Spikes, then the Lum holder switches in
			clean(scenario.teams[bIdx][0]); setItem(scenario.teams[bIdx][1], 'lumberry');
			moves(A, 'toxicspikes', pickFor(attacks, B)); prog('A', always('toxicspikes'));
			prog('B', (b, s, t) => t === 2 ? ['switch 2'] : ['recover']);
		}
		else if (v === 5) { const m = pickFor(attacks.filter(id => (mv(id).secondaries || []).some(x => x.status)).concat(attacks), B); moves(A, m); prog('A', always(m)); }
		else if (v === 6) { setAbility(B, 'unburden'); }
		turns(9);
	} else if (kind === 'bugbite') {
		const v = int(8);
		speeds(aFaster); bulky(B);
		const berry = pick(BERRIES);
		setItem(B, berry); setItem(A, v === 0 ? pick(NEW_ITEMS) : '');
		const m = pickFor(attacks, B);
		moves(A, 'bugbite', m); moves(B, rec());
		prog('A', always('bugbite')); prog('B', always(B.moves[0]));
		if (v === 1) { setItem(B, ''); }
		else if (v === 2) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		else if (v === 3) { A.level = 100; B.level = 8 + int(10); }
		else if (v === 4) { setItem(B, 'sitrusberry'); frail(A); A.level = 50 + int(30); prog('A', (b, s, t) => t === 1 ? [m] : ['bugbite']); } // the user is damaged first: the heal
		else if (v === 5) { setAbility(A, 'unburden'); }
		else if (v === 6) { setAbility(B, 'unburden'); }
		else if (v === 7) { setItem(B, pick(['leftovers', 'lifeorb', 'rockyhelmet'].filter(hasItem))); }
		turns(8);
	} else if (kind === 'fling') {
		const v = int(13);
		speeds(aFaster); bulky(B);
		const paradox = real.filter(id => (sp(id).tags || []).includes('Paradox'));
		const flung = [
			pick(BERRIES), pick(['flameorb', 'toxicorb']), pick(['rockyhelmet', 'leftovers', 'lifeorb', 'quickclaw', 'expertbelt', 'choiceband']), 'sitrusberry',
			'', 'lumberry', 'flameorb', pick(['heavydutyboots', 'assaultvest']), pick(BERRIES), pick(['redcard', 'ejectbutton']), 'toxicorb', 'quickclaw', 'boosterenergy',
		][v];
		setItem(A, hasItem(flung) || flung === '' ? flung : ''); setItem(B, v === 4 ? pick(BERRIES) : int(2) ? pick(BERRIES) : '');
		const m = pickFor(attacks, B);
		moves(A, 'fling', m); moves(B, rec());
		prog('A', (b, s, t) => t % 2 === 1 ? ['fling'] : [m]); prog('B', always(B.moves[0]));
		if (v === 5) { setAbility(A, 'unburden'); }
		else if (v === 6) { moves(B, 'substitute', rec()); prog('B', (b, s, t) => t === 1 ? ['substitute'] : [rec()]); }
		else if (v === 7) { setAbility(B, pick(['pickpocket', 'magician'].filter(a => pool.abilities.includes(a)))); }
		else if (v === 8) { setAbility(A, 'magician'); setItem(B, pick(BERRIES)); }
		else if (v === 9) { frail(B); setItem(B, 'sitrusberry'); setItem(A, 'sitrusberry'); frail(A); }
		else if (v === 10) { setSpecies(B, pick(byType('Poison'))); }
		else if (v === 11) { setItem(B, ''); setAbility(B, 'synchronize'); setItem(A, 'toxicorb'); }
		else if (v === 12 && paradox.length && hasItem('boosterenergy')) { setSpecies(A, pick(paradox)); steady(A, aFaster ? 252 : 0); moves(A, 'fling', m); }   // Booster Energy refuses a Paradox holder's Fling (TakeItem)
		prog('A', v === 3 ? always('fling') : (b, s, t) => t % 2 === 1 ? ['fling'] : [m]);
		turns(9);
	} else if (kind === 'recycle') {
		const v = int(6);
		speeds(aFaster); bulky(B);
		const berry = pick(BERRIES);
		const m = pickFor(attacks, B);
		setItem(B, berry); frail(B);
		moves(B, 'recycle', rec()); moves(A, int(2) ? pickFor(strong, B) : m);
		prog('A', always(A.moves[0])); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec(), ...IDLE] : ['recycle', rec()]);
		if (v === 1) { moves(A, 'knockoff', A.moves[0]); prog('A', (b, s, t) => t === 1 ? ['knockoff'] : [A.moves[0]]); }       // Knock Off: lastItem stays empty
		else if (v === 2) { moves(B, 'fling', 'recycle', rec()); setItem(B, pick(['leftovers', 'lifeorb', 'rockyhelmet', 'sitrusberry'])); prog('B', (b, s, t) => t === 1 ? ['fling'] : ['recycle', rec()]); }
		else if (v === 3) { setAbility(B, 'unburden'); }
		else if (v === 4) { setItem(B, pick(['ejectbutton', 'redcard', 'weaknesspolicy', 'boosterenergy', 'electricseed'].filter(hasItem))); }
		else if (v === 5) { moves(B, 'recycle', 'thief', rec()); setItem(B, berry); prog('B', (b, s, t) => b.sides[bIdx].active[0].item ? [rec()] : ['recycle', rec()]); }
		turns(10);
	} else if (kind === 'items') {
		const v = int(9);
		speeds(aFaster); bulky(B);
		setItem(B, pick(BERRIES)); setItem(A, int(3) === 0 ? pick(BERRIES) : '');
		const m = pickFor(attacks, B);
		moves(B, rec());
		if (v === 0) { moves(A, 'knockoff'); prog('A', always('knockoff')); }
		else if (v === 1) { moves(A, 'trick', m); setItem(A, pick(BERRIES)); prog('A', (b, s, t) => t === 1 ? ['trick'] : [m]); }
		else if (v === 2) { moves(A, 'switcheroo', m); setItem(A, pick([...BERRIES, 'leftovers'])); prog('A', (b, s, t) => t === 1 ? ['switcheroo'] : [m]); }
		else if (v === 3) { moves(A, 'thief'); setItem(A, ''); prog('A', always('thief')); }
		else if (v === 4) { setAbility(A, 'magician'); setItem(A, ''); moves(A, m); prog('A', always(m)); }
		else if (v === 5) { setAbility(B, 'pickpocket'); setItem(B, ''); setItem(A, pick(BERRIES)); const c = pick(attacks.filter(id => mv(id).flags.contact).concat([m])); moves(A, c); prog('A', always(c)); }
		else if (v === 6) { moves(A, 'poltergeist', m); prog('A', always('poltergeist')); }
		else if (v === 7) { setAbility(B, 'unburden'); moves(A, 'knockoff'); prog('A', always('knockoff')); }
		else { setItem(A, 'sitrusberry'); frail(A); moves(A, 'trick', m); setItem(B, ''); prog('A', (b, s, t) => t === 1 ? ['trick'] : [m]); }
		prog('B', always(B.moves[0]));
		turns(8);
	} else if (kind === 'unburden') {
		const v = int(3);
		speeds(true); frail(B); setAbility(B, 'unburden'); setItem(B, pick(['sitrusberry', 'lumberry', 'custapberry', 'lansatberry', 'salacberry', 'keeberry']));
		if (v === 0) { setAbility(A, 'unburden'); setItem(A, pick(BERRIES)); frail(A); }
		const m = pickFor(strong, B); moves(A, m); moves(B, pickFor(attacks, A));
		prog('A', always(m)); prog('B', always(B.moves[0]));
		turns(10);
	}
	needB();
	scenario.ctrl = ctrl;
	return scenario;
}

// ---------------------------------------------------------------------------
// The scripts: an object `record` takes for `choices` (it calls `.slice()` and then `.shift()` at every decision point).

function chooser(ctrl, rnd) {
	const FULL = 'team 123456';
	const switchesOf = (side) => {
		const req = side.activeRequest;
		if (!req || !req.side) return [];
		return req.side.pokemon.map((p, i) => (p.active || p.condition.endsWith(' fnt')) ? null : `switch ${i + 1}`).filter(Boolean);
	};
	const choose = (sideIdx) => {
		const b = currentBattle;
		const side = b.sides[sideIdx];
		const req = side.activeRequest;
		if (!req || req.wait) return null;
		if (req.teamPreview) return FULL;
		if (req.forceSwitch) {
			const sw = switchesOf(side);
			return sw.length ? sw[Math.floor(rnd() * sw.length)] : null;
		}
		const t = b.turn;
		if (t > ctrl.turns) return undefined; // the random policy takes over
		const program = ctrl.program[sideIdx];
		if (typeof program !== 'function') return undefined;
		const want = program(b, side, t);
		const ms = req.active[0].moves;
		for (const id of want) {
			if (id.startsWith('switch')) { if (switchesOf(side).includes(id)) return id; continue; }
			const i = ms.findIndex(m => m.id === id && !m.disabled && !(m.pp !== undefined && m.pp <= 0));
			if (i >= 0) return `move ${i + 1}`;
		}
		return undefined;
	};
	return { slice: () => ({ shift: () => [choose(0), choose(1)] }) };
}

// ---------------------------------------------------------------------------
// The tally. Every wrapper passes its arguments and result through.

function newTally() {
	return {
		eat: { total: 0, byUpdate: 0, byDamage: 0, byPriority: 0, bySetStatus: 0, byAfterMove: 0, refused: 0, bySitrus: 0, byLum: 0, byChesto: 0, byKee: 0, byLansat: 0, bySalac: 0, byCustap: 0, byResist: 0 },
		resist: { shuca: 0, colburn: 0, tanga: 0, chople: 0, roseli: 0, behindSubstitute: 0, notSuperEffective: 0 },
		sitrus: { healed: 0, berserkRefused: 0, heldWithBerserk: 0 },
		quickclaw: { draws: 0, activated: 0, bothHold: 0 },
		custap: { activated: 0, notLowEnough: 0 },
		bugbite: { ate: 0, noBerry: 0, nonBerry: 0 },
		fling: { berry: 0, status: 0, plain: 0, failedNoItem: 0, flungSitrus: 0, intoSubstitute: 0 },
		recycle: { restored: 0, failed: 0 },
		unburden: { afterBerry: 0 },
		staleness: { promoted: 0 },
		lastItem: { setByEat: 0 },
	};
}
let activeTally = null;
const t = () => activeTally;

function install() {
	const setPlayer = Battle.prototype.setPlayer;
	Battle.prototype.setPlayer = function (...args) { currentBattle = this; return setPlayer.apply(this, args); };

	// eatItem: by item and by the event it runs under
	const eatItem = Pokemon.prototype.eatItem;
	Pokemon.prototype.eatItem = function (...args) {
		const c = t();
		const item = this.item;
		const evId = this.battle.event && this.battle.event.id;
		const effId = this.battle.effect && this.battle.effect.id;
		const hpBefore = this.hp, maxhp = this.maxhp, pending = this.pendingStaleness, staleBefore = this.staleness;
		const r = eatItem.apply(this, args);
		if (c && item) {
			if (!r) { c.eat.refused++; if (item === 'sitrusberry' && this.hasAbility('berserk')) c.sitrus.berserkRefused++; return r; }
			c.eat.total++;
			if (evId === 'Update') c.eat.byUpdate++;
			if (evId === 'ModifyDamage') c.eat.byDamage++;
			if (evId === 'FractionalPriority') c.eat.byPriority++;
			if (evId === 'AfterSetStatus') c.eat.bySetStatus++;
			if (evId === 'AfterMoveSecondary') c.eat.byAfterMove++;
			const k = { sitrusberry: 'bySitrus', lumberry: 'byLum', chestoberry: 'byChesto', keeberry: 'byKee', lansatberry: 'byLansat', salacberry: 'bySalac', custapberry: 'byCustap' }[item];
			if (k) c.eat[k]++;
			if (RESIST[item]) { c.eat.byResist++; c.resist[{ shucaberry: 'shuca', colburberry: 'colburn', tangaberry: 'tanga', chopleberry: 'chople', roseliberry: 'roseli' }[item]]++; }
			if (item === 'sitrusberry') { c.sitrus.healed++; if (this.hasAbility('berserk')) c.sitrus.heldWithBerserk++; }
			if (item === 'custapberry') c.custap.activated++;
			if (this.usedItemThisTurn) c.lastItem.setByEat++;
			if (this.hasAbility('unburden')) c.unburden.afterBerry++;
			if (item === 'sitrusberry' && pending && staleBefore !== this.staleness) c.staleness.promoted++;
			void effId; void hpBefore; void maxhp;
		}
		return r;
	};
	// Quick Claw's draw
	const randomChance = Battle.prototype.randomChance;
	Battle.prototype.randomChance = function (...args) {
		const c = t();
		const id = c && this.effect && this.effect.id;
		const r = randomChance.apply(this, args);
		if (c && id === 'quickclaw') { c.quickclaw.draws++; if (r) c.quickclaw.activated++; if (this.sides.every(s => s.active[0] && s.active[0].item === 'quickclaw')) c.quickclaw.bothHold++; }
		return r;
	};
	// the moves
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'TryHit' && sourceEffect && sourceEffect.id === 'fling') { /* counted at PrepareHit */ }
		if (c && eventid === 'ModifyDamage' && source && source.item && RESIST[source.item]) {
			const mvu = sourceEffect;
			if (mvu && mvu.type !== RESIST[source.item]) { /* another type */ } else if (mvu && source.volatiles['substitute'] && !mvu.flags.bypasssub) c.resist.behindSubstitute++;
			else if (mvu && source.getMoveHitData && source.getMoveHitData(mvu).typeMod <= 0) c.resist.notSuperEffective++;
		}
		return runEvent.call(this, eventid, target, source, sourceEffect, ...rest);
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		const c = t();
		if (c && args[0] === '-enditem') {
			const text = args.map(String).join(' ');
			if (text.includes('[from] stealeat')) c.bugbite.ate++;
			if (text.includes('[from] move: Fling')) {
				const it = dex.items.get(args[2]);
				c.fling.plain++;
				if (it.id === 'sitrusberry') c.fling.flungSitrus++;
			}
		}
		if (c && args[0] === '-item' && args.map(String).join(' ').includes('[from] move: Recycle')) c.recycle.restored++;
		if (c && args[0] === '-fail' && this.activeMove) {
			if (this.activeMove.id === 'fling') c.fling.failedNoItem++;
			if (this.activeMove.id === 'recycle') c.recycle.failed++;
		}
		return add.call(this, ...args);
	};
	const singleEvent = Battle.prototype.singleEvent;
	Battle.prototype.singleEvent = function (eventid, effect, state, target, source, sourceEffect, ...rest) {
		const c = t();
		if (c && eventid === 'PrepareHit' && effect && effect.id === 'fling' && source && source.item) {
			const it = source.getItem();
			if (it.isBerry) c.fling.berry++;
			else if (it.fling && it.fling.status) c.fling.status++;
			if (target && target.volatiles['substitute']) c.fling.intoSubstitute++;
		}
		if (c && eventid === 'Hit' && effect && effect.id === 'bugbite' && source && target) {
			if (!target.item) c.bugbite.noBerry++;
			else if (!target.getItem().isBerry) c.bugbite.nonBerry++;
		}
		return singleEvent.call(this, eventid, effect, state, target, source, sourceEffect, ...rest);
	};
}

// counters that cannot be hit by construction
const STRUCTURAL_ZERO = ['eat.byChesto', 'eat.refused'];

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice9h.js <outDir> <count> <poolFile> [firstSeed=1]');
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
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice9h-${k}.json`), JSON.stringify(pool[k]));
	}
	activeTally = newTally();
	install();
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0;
	const kindCount = {};
	for (let seed = first; seed < first + count; seed++) {
		const scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		kindCount[scenario.kind] = (kindCount[scenario.kind] || 0) + 1;
		if (scenario.ctrl) {
			scenario.choices = chooser(scenario.ctrl, mulberry32(seed * 2654435761 + 40503));
			scripted++;
		}
		delete scenario.ctrl;
		let trace;
		try { trace = record(scenario, process.env.SLICE9H_LOG ? { onEnd: (b) => console.error(b.log.join('\n')) } : undefined); } catch (e) { console.error(`seed ${seed} (${scenario.kind}): ${e.message}`); throw e; }
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice9h-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice9h seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated at the turn limit, ` +
		`${pool.moves.length} moves, ${pool.species.length} species, ${pool.abilities.length} abilities, ${pool.items.length} items, ${turns} turns, ${draws} draws`);
	console.error(`kinds: ${JSON.stringify(kindCount)}`);
	console.error('tally (from Showdown\'s own events):');
	const zeros = [];
	const walk = (prefix, v) => {
		if (typeof v === 'number') { if (v === 0 && !STRUCTURAL_ZERO.includes(prefix)) zeros.push(prefix); return; }
		for (const [k, x] of Object.entries(v)) walk(prefix ? `${prefix}.${k}` : k, x);
	};
	for (const [k, v] of Object.entries(activeTally)) {
		console.error(`  ${k}: ${JSON.stringify(v)}`);
		walk(k, v);
	}
	if (zeros.length) console.error(`ZERO COUNTERS (not structural): ${zeros.join(', ')}`);
	else console.error('no counter is zero except the structural ones');
}

module.exports = { assign };
