#!/usr/bin/env node
'use strict';
// Generates battles for "slice 10j" (the one-off move bodies, first half) and records each on Showdown.
//
// Slice 10j adds 41 moves (local/research/slice10/assignment.tsv, third column 10j): the base power and damage callbacks (Assurance, Crush Grip, Hard Press, Flail,
// Gyro Ball, Heat Crash, Dragon Energy, Infernal Parade, Collision Course, Electro Drift, Lash Out, Comeuppance, Final Gambit, False Swipe), the one-off bodies (After You,
// Celebrate, Dark Void, Dream Eater, Eerie Spell, Dire Claw, Fake Out, Fell Stinger, Fillet Away, Floral Healing, Heal Pulse, Judgment, Covet, Doom Desire), the keys (Bind,
// Confuse Ray, Flatter, Hypnosis, Chloroblast, Diamond Storm) and the moves that fail with no target in singles (Aromatic Mist, Coaching, Dragon Cheer, Helping Hand, Happy
// Hour, the pledges). About 40% of the battles are plain random play with the new moves sprinkled on the sets; the rest are scripted openings of one kind each (a pair of
// choices per decision point; the random policy takes over when the script ends, and a rejected script step is repaired):
//   hurt      Assurance against a target hurt earlier in the turn (Life Orb, recoil, Stealth Rock on the switch-in) and against one that was not
//   sleep     Hypnosis, then Dream Eater (and Dark Void by a Darkrai)
//   bounce    Dark Void, Confuse Ray, Flatter and Hypnosis against a Magic Bounce holder (a non-Darkrai Dark Void goes through when bounced)
//   revenge   Comeuppance after the foe's hit, and against a Substitute (a battle whose Substitute would hold a half HP is dropped: see taint())
//   heal      Floral Healing and Heal Pulse against a foe below its maximum HP, in Grassy Terrain and outside it
//   lowered   Lash Out after the foe lowered the user's stats (Intimidate, Growl, Snarl)
//   weak      False Swipe, Fell Stinger and Final Gambit against a low-level foe, and Flail, Crush Grip, Hard Press at low HP
//   eerie     Eerie Spell after the foe moved
//   doom      Doom Desire (and Future Sight) with the target switching out
//   fakeout   Fake Out on the first turn out and on the second
//
// Usage: node gen-slice10j.js <outDir> <count> <poolFile> [firstSeed=1]
// Output: <outDir>/slice10j-<seed>.json and slice10j-{moves,species,abilities,items}.json (copies of the pool). A tally of each trigger is printed to stderr; it is
// computed by wrapping Showdown's own methods (observation only).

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

const MINE = ['afteryou', 'aromaticmist', 'assurance', 'bind', 'celebrate', 'chloroblast', 'coaching', 'collisioncourse', 'comeuppance', 'confuseray', 'covet', 'crushgrip',
	'darkvoid', 'diamondstorm', 'direclaw', 'doomdesire', 'dragoncheer', 'dragonenergy', 'dreameater', 'eeriespell', 'electrodrift', 'fakeout', 'falseswipe', 'fellstinger',
	'filletaway', 'finalgambit', 'firepledge', 'flail', 'flatter', 'floralhealing', 'grasspledge', 'gyroball', 'happyhour', 'hardpress', 'healpulse', 'heatcrash',
	'helpinghand', 'hypnosis', 'infernalparade', 'judgment', 'lashout'];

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

let lastKind = 'random';

function assign(scenario0, pool, seed) {
	const rnd = mulberry32(seed * 2654435761 + 100011);
	const int = (n) => Math.floor(rnd() * n);
	const pick = (xs) => xs[int(xs.length)];
	const has = (id) => pool.moves.includes(id);
	const hasAb = (id) => pool.abilities.includes(id);
	const hasIt = (id) => pool.items.includes(id);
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
	const mine = only(MINE);
	const PIVOTS = ['uturn', 'flipturn', 'voltswitch', 'teleport', 'partingshot', 'chillyreception', 'batonpass', 'shedtail'];
	const FORCERS = ['roar', 'whirlwind', 'dragontail', 'circlethrow'];
	const inert = (id) => !PIVOTS.includes(id) && !FORCERS.includes(id) && id !== 'memento' && id !== 'explosion' && id !== 'mistyexplosion' && id !== 'selfdestruct' &&
		id !== 'healingwish' && id !== 'lunardance' && !mv(id).flags.charge && !mv(id).flags.recharge;
	const statuses = pool.moves.filter(id => mv(id).category === 'Status' && inert(id));
	const quiet = statuses.filter(id => ['self', 'allySide'].includes(mv(id).target) && !mv(id).weather && !mv(id).sideCondition && !mv(id).terrain && !mv(id).boosts &&
		!mv(id).heal && !mv(id).volatileStatus && !mv(id).slotCondition && !mv(id).status);
	const plainAttack = (m) => m.category !== 'Status' && m.basePower >= 40 && (m.accuracy === true || m.accuracy >= 90) && m.priority === 0 &&
		!m.flags.charge && !m.flags.recharge && !m.selfdestruct && !m.mindBlownRecoil && !m.multihit && !m.selfSwitch && !m.forceSwitch && !m.flags.futuremove &&
		!m.self && !m.callsMove && !['counter', 'mirrorcoat', 'metalburst', 'endeavor', 'superfang', 'naturesmadness', 'ruination'].includes(m.id) && !MINE.includes(m.id);
	const attacks = pool.moves.filter(id => inert(id) && plainAttack(mv(id)));
	const mild = attacks.filter(id => mv(id).basePower <= 80);
	const set = (s, ...ids) => {
		s.moves = [...new Set(ids.filter(id => id && has(id)))].slice(0, 4);
		while (s.moves.length < 4) { const m = pick(quiet.length ? quiet : statuses); if (!s.moves.includes(m)) s.moves.push(m); }
	};
	const steady = (s, level, spe) => {
		s.level = level; s.item = ''; s.ability = 'No Ability'; s.nature = 'Hardy';
		s.evs = { hp: 252, atk: 0, def: 0, spa: 0, spd: 0, spe };
		s.ivs = { hp: 31, atk: 31, def: 31, spa: 31, spd: 31, spe: 31 };
	};
	const ab = (s, id) => { if (hasAb(id)) s.ability = abilityName(id); };
	const item = (s, id) => { if (id === '' || hasIt(id)) s.item = itemName(id); };
	const species = (s, id) => { s.species = speciesName(id); };

	// sprinkle: the new moves on about half the Pokemon, on every kind
	for (const side of [0, 1]) for (const s of scenario.teams[side]) {
		for (let k = 0; k < 2; k++) if (int(100) < 38 && mine.length) {
			const m = pick(mine);
			if (!s.moves.includes(m)) s.moves[int(4)] = m;
			s.moves = [...new Set(s.moves)];
			while (s.moves.length < 4) { const x = pick(pool.moves); if (!s.moves.includes(x)) s.moves.push(x); }
		}
		if (int(100) < 10) item(s, pick(itemsOnly(['lifeorb', 'leftovers', 'sitrusberry', 'rockyhelmet', 'focussash', 'choicescarf', 'lumberry'])));
	}
	const kinds = [['random', 40], ['hurt', 6], ['sleep', 7], ['bounce', 6], ['revenge', 7], ['heal', 5], ['lowered', 4], ['weak', 8], ['eerie', 3], ['doom', 5], ['fakeout', 4]];
	let kind = 'random', acc = 0;
	const roll = int(100);
	const total = kinds.reduce((n, [, w]) => n + w, 0);
	for (const [k, w] of kinds) { acc += w * 100 / total; if (roll < acc) { kind = k; break; } }
	lastKind = kind;
	if (kind === 'random') return scenario;

	const aIdx = int(2), bIdx = 1 - aIdx;
	const A = scenario.teams[aIdx][0], B = scenario.teams[bIdx][0];
	const hIsA = int(2) === 0;
	const [H, O] = hIsA ? [A, B] : [B, A];
	const hIdx = hIsA ? aIdx : bIdx;
	const duoRaw = (a, b) => { const p = [null, null]; p[aIdx] = a; p[bIdx] = b; return p; };
	const hc = (h, o) => (hIsA ? duoRaw(h, o) : duoRaw(o, h));
	const full = () => { const p = [null, null]; p[aIdx] = 'team 123456'; p[bIdx] = 'team 123456'; return p; };
	void hIdx;
	const speciesPair = (aFaster, levelA, levelB, fixedH) => {
		for (let k = 0; k < 400; k++) {
			const a = pick(real);
			const sa = speStat(a, levelA, aFaster ? 252 : 0);
			const bs = real.filter(b => (aFaster ? sa > speStat(b, levelB, 0) + 10 : speStat(b, levelB, 0) > sa + 10));
			if (bs.length) { species(A, a); species(B, pick(bs)); return; }
		}
		species(A, pick(real)); species(B, pick(real));
		void fixedH;
	};
	// H is faster when hFast
	const duel = (hFast, levelH, levelO) => {
		const aFaster = hIsA ? hFast : !hFast;
		const lh = levelH || 100, lo = levelO || 100;
		steady(A, hIsA ? lh : lo, aFaster ? 252 : 0);
		steady(B, hIsA ? lo : lh, 0);
		speciesPair(aFaster, A.level, B.level);
	};
	const types = (s) => dex.species.get(s.species).types;
	const hits = (id, s) => dex.getImmunity(mv(id).type, types(s));
	const strikeAt = (s) => { const ok = mild.filter(id => hits(id, s)); return pick(ok.length ? ok : mild); };
	const idle = () => pick(quiet.length ? quiet : statuses);
	const cycle = (n, hMoves, oMoves) => Array.from({ length: n }, () => hc(`move ${pick(hMoves)}`, `move ${pick(oMoves)}`));
	const dmgMine = only(['assurance', 'chloroblast', 'collisioncourse', 'crushgrip', 'diamondstorm', 'direclaw', 'dragonenergy', 'electrodrift', 'fakeout', 'falseswipe', 'fellstinger',
		'flail', 'gyroball', 'hardpress', 'heatcrash', 'infernalparade', 'judgment', 'lashout', 'bind', 'covet']);

	if (kind === 'hurt') {
		const v = int(3);
		duel(false);
		set(H, 'assurance', has('stealthrock') ? 'stealthrock' : idle(), strikeAt(O), pick(dmgMine));
		item(O, v === 0 ? 'lifeorb' : '');
		set(O, v === 1 && has('doubleedge') ? 'doubleedge' : strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		if (v === 2) scenario.choices = [full(), hc('move 2', 'move 1'), hc('move 1', 'switch 2'), ...cycle(8, [1, 1, 2, 3, 4], [1, 2, 3, 4])];
		else scenario.choices = [full(), ...cycle(10, [1, 1, 2, 3, 4], [1, 1, 2, 3, 4])];
	} else if (kind === 'sleep') {
		const v = int(3);
		duel(int(2) === 0);
		if (v === 2 && has('darkrai') === false && !pool.species.includes('darkrai')) { /* no Darkrai: Hypnosis only */ }
		if (v === 2 && pool.species.includes('darkrai')) species(H, 'darkrai');
		set(H, v === 2 ? 'darkvoid' : 'hypnosis', 'dreameater', pick(dmgMine), strikeAt(O));
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), ...cycle(10, [1, 2, 2, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'bounce') {
		duel(int(2) === 0);
		const bouncers = ['espeon', 'hatterene', 'sableye', 'xatu', 'natu', 'mimikyu'].filter(id => pool.species.includes(id));
		if (bouncers.length) species(O, pick(bouncers));
		ab(O, 'magicbounce');
		// a Darkrai's Dark Void sent back by a Magic Bounce holder: the bouncer is no Darkrai, and `move.hasBounced` lets it use the move
		const darkrai = pool.species.includes('darkrai') && int(2) === 0;
		if (darkrai) species(H, 'darkrai');
		set(H, darkrai ? 'darkvoid' : pick(only(['confuseray', 'flatter', 'hypnosis'])), pick(only(['darkvoid', 'confuseray', 'flatter', 'hypnosis'])), strikeAt(O), idle());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'revenge') {
		const v = int(3);
		duel(false);
		set(H, 'comeuppance', strikeAt(O), has('substitute') ? 'substitute' : idle(), pick(dmgMine));
		set(O, v === 0 && has('substitute') ? 'substitute' : strikeAt(H), strikeAt(H), strikeAt(H), idle());
		if (v === 0) scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), hc('move 1', 'move 3'), ...cycle(8, [1, 1, 1, 2, 4], [1, 2, 3])];
		else scenario.choices = [full(), hc('move 1', 'move 1'), ...cycle(10, [1, 1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'heal') {
		const v = int(3);
		duel(int(2) === 0);
		const terrain = has('grassyterrain') ? 'grassyterrain' : idle();
		set(H, 'floralhealing', 'healpulse', v === 2 ? terrain : strikeAt(O), strikeAt(O));
		set(O, strikeAt(H), v === 1 ? terrain : strikeAt(H), idle(), strikeAt(H));
		if (v === 1) ab(O, 'grassysurge');
		item(O, v === 0 ? 'lifeorb' : '');
		scenario.choices = [full(), hc('move 3', 'move 1'), hc('move 4', 'move 1'), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'lowered') {
		duel(false);
		const v = int(2);
		if (v === 0) ab(O, 'intimidate');
		set(H, 'lashout', strikeAt(O), idle(), strikeAt(O));
		set(O, v === 1 && has('snarl') ? 'snarl' : strikeAt(H), has('growl') ? 'growl' : idle(), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 2'), ...cycle(8, [1, 1, 2, 3], [1, 2, 3, 4])];
	} else if (kind === 'weak') {
		const v = int(4);
		duel(int(2) === 0, 100, v === 3 ? 100 : 5 + int(20));
		const ms = [['falseswipe', 'fellstinger'], ['finalgambit', 'falseswipe'], ['fellstinger', 'filletaway'], ['flail', 'crushgrip', 'hardpress']][v];
		set(H, ...ms, ...only(['gyroball', 'heatcrash', 'dragonenergy']), strikeAt(O));
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), ...cycle(10, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'eerie') {
		duel(int(2) === 0);
		set(H, 'eeriespell', strikeAt(O), idle(), strikeAt(O));
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), hc('move 2', 'move 1'), ...cycle(10, [1, 1, 2, 4], [1, 2, 3, 4])];
	} else if (kind === 'doom') {
		duel(int(2) === 0);
		set(H, 'doomdesire', has('futuresight') ? 'futuresight' : idle(), strikeAt(O), idle());
		set(O, strikeAt(H), idle(), strikeAt(H), idle());
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 3', 'switch 2'), hc('move 2', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	} else if (kind === 'fakeout') {
		duel(int(2) === 0);
		set(H, 'fakeout', strikeAt(O), has('covet') ? 'covet' : idle(), strikeAt(O));
		item(H, int(2) === 0 ? '' : 'leftovers');
		item(O, 'sitrusberry');
		set(O, strikeAt(H), strikeAt(H), idle(), strikeAt(H));
		scenario.choices = [full(), hc('move 1', 'move 1'), hc('move 1', 'move 1'), hc('move 3', 'move 2'), ...cycle(8, [1, 2, 3, 4], [1, 2, 3, 4])];
	}
	return scenario;
}

// ---------------------------------------------------------------------------
// The tally: observation only, by wrapping Showdown's own methods.
let tally = null;
let tainted = false;
const newTally = () => {
	const t = { used: {}, c: {} };
	for (const m of MINE) t.used[m] = 0;
	return t;
};
const bump = (k) => { if (tally) tally.c[k] = (tally.c[k] || 0) + 1; };

function install() {
	const useMove = BattleActions.prototype.useMove;
	BattleActions.prototype.useMove = function (move, pokemon, options) {
		const id = typeof move === 'string' ? move : move.id;
		const am = this.battle.activeMove;
		if (tally && MINE.includes(id) && !(am && am.id === 'sleeptalk')) {
			tally.used[id]++;
			const foe = pokemon.side && pokemon.side.foe && pokemon.side.foe.active[0];
			const bounced = typeof move === 'object' && move.hasBounced;
			if (bounced) bump(`bounced.${id}`);
			if (id === 'assurance' && foe) bump(foe.hurtThisTurn ? 'assurance.hurt' : 'assurance.notHurt');
			if (id === 'comeuppance' && foe) {
				const ld = pokemon.getLastDamagedBy(true);
				bump(ld && ld.thisTurn ? 'comeuppance.hit' : 'comeuppance.noHit');
				if (ld && ld.thisTurn && foe.volatiles.substitute) {
					bump('comeuppance.sub');
					if ((ld.damage * 1.5) % 1 !== 0) { tainted = true; bump('comeuppance.subHalf'); }
				}
			}
			if (id === 'fakeout') bump(pokemon.activeMoveActions > 1 ? 'fakeout.later' : 'fakeout.first');
			if (id === 'covet' && foe) bump(`covet.${pokemon.item ? 'userHasItem' : foe.item ? 'takes' : 'foeNoItem'}`);
			if (id === 'dreameater' && foe) bump(foe.status === 'slp' ? 'dreameater.asleep' : 'dreameater.awake');
			if (id === 'darkvoid') bump(pokemon.species.baseSpecies === 'Darkrai' ? 'darkvoid.darkrai' : bounced ? 'darkvoid.bouncedUser' : 'darkvoid.fails');
			if ((id === 'flatter' || id === 'confuseray') && foe && foe.volatiles.confusion) bump(`${id}.alreadyConfused`);
			if (id === 'floralhealing' && foe) bump(`floralhealing.${this.battle.field.isTerrain('grassyterrain') ? 'grassy' : 'plain'}.${foe.hp < foe.maxhp ? 'hurt' : 'full'}`);
			if (id === 'healpulse' && foe) bump(`healpulse.${foe.hp < foe.maxhp ? 'hurt' : 'full'}`);
			if (id === 'lashout') bump(pokemon.statsLoweredThisTurn ? 'lashout.lowered' : 'lashout.notLowered');
			if (id === 'infernalparade' && foe) bump(foe.status ? 'infernalparade.statused' : 'infernalparade.healthy');
			if (id === 'eeriespell' && foe) bump(foe.lastMove && foe.lastMove.id !== 'struggle' ? 'eeriespell.hasLast' : 'eeriespell.noLast');
			if (id === 'collisioncourse' || id === 'electrodrift') {
				if (foe) bump(`${id}.${foe.runEffectiveness(dex.getActiveMove(id)) > 0 ? 'superEffective' : 'other'}`);
			}
			if (id === 'flail') bump(`flail.band${Math.max(Math.floor(pokemon.hp * 48 / pokemon.maxhp), 1) < 2 ? 'Last' : 'Other'}`);
			if (id === 'filletaway') bump(pokemon.hp * 2 <= pokemon.maxhp ? 'filletaway.fails' : 'filletaway.works');
			if (id === 'doomdesire' && foe) bump(foe.side.slotConditions[foe.position].futuremove ? 'doomdesire.alreadySet' : 'doomdesire.set');
			if (id === 'judgment') bump(pokemon.item ? 'judgment.withItem' : 'judgment.noItem');
		}
		return useMove.call(this, move, pokemon, options);
	};
	const boost = Battle.prototype.boost;
	Battle.prototype.boost = function (boosts, target, source, effect, ...rest) {
		const r = boost.call(this, boosts, target, source, effect, ...rest);
		const e = effect || this.effect;
		if (tally && e && e.id === 'fellstinger' && boosts.atk === 3) bump('fellstinger.killed');
		if (tally && e && e.id === 'diamondstorm') bump('diamondstorm.selfBoost');
		return r;
	};
	const runEvent = Battle.prototype.runEvent;
	Battle.prototype.runEvent = function (eventid, target, source, sourceEffect, relayVar, ...rest) {
		if (tally && eventid === 'Damage' && sourceEffect && sourceEffect.id === 'falseswipe' && target && typeof relayVar === 'number' && relayVar >= target.hp) bump('falseswipe.clamped');
		return runEvent.call(this, eventid, target, source, sourceEffect, relayVar, ...rest);
	};
	const damage = Battle.prototype.damage;
	Battle.prototype.damage = function (dmg, target, source, effect, ...rest) {
		const am = this.activeMove;
		if (tally && effect && (effect === 'recoil' || effect.id === 'recoil') && am && am.id === 'chloroblast') bump('chloroblast.recoil');
		return damage.call(this, dmg, target, source, effect, ...rest);
	};
	const trySetStatus = Pokemon.prototype.trySetStatus;
	Pokemon.prototype.trySetStatus = function (status, source, sourceEffect) {
		const r = trySetStatus.call(this, status, source, sourceEffect);
		const am = this.battle.activeMove;
		if (tally && am && r) {
			const id = typeof status === 'string' ? status : status.id;
			if (am.id === 'direclaw') bump(`direclaw.${id}`);
			if (am.id === 'hypnosis' || am.id === 'darkvoid') bump(`${am.id}.slept`);
		}
		return r;
	};
	const add = Battle.prototype.add;
	Battle.prototype.add = function (...args) {
		if (tally) {
			const [kind, , what] = args;
			if (kind === '-end' && what === 'move: Doom Desire') bump('doomdesire.landed');
			if (kind === '-end' && what === 'move: Future Sight') bump('futuresight.landed');
			if (kind === '-activate' && typeof what === 'string' && what === 'move: Bind') bump('bind.trapped');
			if (kind === '-fail' && args.length === 2 && this.activeMove) bump(`fail.${this.activeMove.id}`);
			if (kind === '-combine') bump('pledge.combined');
			if (kind === '-activate' && what === 'move: Eerie Spell') bump('eeriespell.ppDeducted');
		}
		return add.apply(this, args);
	};
}

// A scripted choice that Showdown rejects is repaired (the next candidate for the step's rejected side) rather than the script cut; a step with no candidate left ends the
// script (the random policy takes over there). 'commits' counts the decision points Showdown has committed.
let commits = 0;
function installCounters() {
	const commit = Battle.prototype.commitChoices;
	Battle.prototype.commitChoices = function (...args) { commits++; return commit.apply(this, args); };
}

function recordScenario(scenario) {
	let choices = scenario.choices ? scenario.choices.map(p => p.slice()) : undefined;
	const tried = new Map();
	for (let guard = 0; guard < 120; guard++) {
		const before = JSON.stringify(tally);
		commits = 0;
		tainted = false;
		try {
			return { trace: record(Object.assign({}, scenario, choices ? { choices } : {})), scripted: !!choices, tainted };
		} catch (e) {
			tally = JSON.parse(before);
			const m = /rejected (p[12]) "([^"]*)": (.*)/.exec(e.message);
			if (!choices || !m) throw e;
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
		}
	}
	throw new Error('too many repairs');
}

if (require.main === module) {
	const [outDir, countArg, poolFile, firstArg] = process.argv.slice(2);
	if (!outDir || !countArg || !poolFile) {
		console.error('usage: node gen-slice10j.js <outDir> <count> <poolFile> [firstSeed=1]');
		process.exit(2);
	}
	const count = parseInt(countArg, 10), first = parseInt(firstArg || '1', 10);
	const pool = JSON.parse(fs.readFileSync(poolFile, 'utf8'));
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		if (!Array.isArray(pool[k])) throw new Error(`bad pool file ${poolFile}: no ${k}`);
	}
	fs.mkdirSync(outDir, { recursive: true });
	for (const k of ['moves', 'species', 'abilities', 'items']) {
		fs.writeFileSync(path.join(outDir, `slice10j-${k}.json`), JSON.stringify(pool[k]));
	}
	tally = newTally();
	install();
	installCounters();
	const kindCount = {};
	let turns = 0, draws = 0, truncated = 0, written = 0, scripted = 0, droppedTaint = 0, policyRetries = 0;
	for (let seed = first; seed < first + count; seed++) {
		let scenario = assign(makeScenario(seed, 'gen9ou', pool), pool, seed);
		const kind = lastKind;
		kindCount[kind] = (kindCount[kind] || 0) + 1;
		let result, skip = false;
		// A battle in which Comeuppance's half-integer damage reached a Substitute leaves it a half-integer HP, which neither the trace format nor the engine's state holds
		// (docs/handlers.md, 10j findings): it is recorded again with another policy seed, and its tally is not kept.
		for (let attempt = 0; ; attempt++) {
			const before = JSON.stringify(tally);
			try {
				result = recordScenario(scenario);
				if (!result.tainted) break;
				droppedTaint++;
				tally = JSON.parse(before);
				if (attempt >= 8) { skip = true; break; } // the seed is left out: every other policy seed met the same half-integer Substitute
			} catch (e) {
				tally = JSON.parse(before);
				if (attempt >= 12) { console.error(`seed ${seed}: ${e.message}`, JSON.stringify(scenario.choices)); throw e; }
				policyRetries++;
			}
			scenario = Object.assign({}, scenario, { policySeed: (scenario.policySeed || 1) + 7919 });
		}
		if (skip) continue;
		const trace = result.trace;
		if (result.scripted) scripted++;
		turns += trace.final.turn;
		draws += trace.steps.reduce((n, s) => n + s.draws.length, 0) + trace.finalDraws.length;
		if (trace.truncated) truncated++;
		fs.writeFileSync(path.join(outDir, `slice10j-${seed}.json`), JSON.stringify(trace));
		written++;
	}
	console.error(`${count} slice10j seeds, ${written} traces written (${scripted} scripted), ${truncated} truncated, ${pool.moves.length} moves, ${pool.species.length} species, ` +
		`${turns} turns, ${draws} draws`);
	console.error(`  kinds: ${JSON.stringify(kindCount)}; ${policyRetries} battles recorded again after a rejected policy choice, ${droppedTaint} dropped for a half-integer Substitute`);
	console.error(`  uses: ${JSON.stringify(tally.used)}`);
	console.error(`  triggers: ${JSON.stringify(tally.c, Object.keys(tally.c).sort())}`);
	const unused = MINE.filter(m => !tally.used[m]);
	console.error(unused.length ? `UNUSED MOVES: ${unused.join(', ')}` : 'every move is used');
}

module.exports = { assign };
