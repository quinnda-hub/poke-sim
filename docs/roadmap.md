# Roadmap

The goal is an agent that plays Smogon 6v6 Gen 9 OU at the highest level. The
order of work is fixed: an exactly correct, fast simulator first, and no bot
work until it exists.

Last updated 2026-11-30.

## Status

Slices 0 to 9 are merged (PRs #1 to #47), and slice 10 (#50 to #63 and #65) completes
Gen 9 singles (below). The random-team campaign (#67) found no engine divergence, and
Gen 9 singles parity is declared (2026-11-29), and released as `v0.1.0.0` (#68).
The speed pass (#70 to #78) and the per-player view (#83 to #90 and its integration) followed.
The engine accepts 912 species, 688 moves,
274 abilities and 250 items, everything legal in Gen 9 singles. Everything on
the Gen 9 OU usage whitelist is among them: species 102/102, moves 300/300,
abilities 85/85, items 71/71, Tera types 19/19.

- **Corpus:** 92,570 recorded battles in 56 sets, 16,501 of them with the battle log, requests and
  rejected choices. The long tier checks 7,795,075 decision points and 14,763,841 draws, all identical
  to Showdown's, and every line of every channel of the logged ones. On `banana`
  the long tier takes about 260 to 310 s and the fast tier about 110 s (8 parity
  threads, pinned to P-cores 0-7).
- **Speed (after the speed pass):** about 1,470 battles/s and 99,800 decision
  steps/s on one P-core of `banana` (frozen set: campaign teams, 100 team pairs),
  and about 1,710 battles/s and 116,100 steps/s with the opt-in LLVM build. That
  is 2.1 times the speed at `v0.1.0.0` natively and 2.4 times with LLVM, with
  draws and state unchanged. Eight processes on P-cores 0-7 run about 9,000
  battles/s natively (benchmark log, "The speed pass").
- **Damage query (2026-11-30):** `damageQuery` (`Engine.DamageQuery`, `ps_damage`, `Battle.damage`) answers what a move slot would deal at a
  decision point, for all 16 damage rolls with and without a critical hit, with no draw and no change to the battle. It runs the engine's own
  `getDamage` on a copy under a chance monad that answers only the crit and roll draws; a property checks it against a real hit (`docs/ffi.md`, "The damage query").
- **Damage batch (2026-12-01):** `damageBatch` (`Engine.DamageQuery`, `ps_damage_batch`, `Battle.damage_batch`, ABI version 4) answers many what-if damage cells at once, for
  Pokemon on the field or not (a Pokemon not on the field comes in by the engine's own switch on a copy, with no draw) and optionally with a side's sets replaced, at every request
  but the end of the battle; it has no referee, and the properties tie it to real switches and hits (`docs/ffi.md`, "The damage batch"; speed in `docs/profiling.md`).
- **Battle from a view (2026-12-06):** `parseView` and `buildBattle` (`Engine.World`, `ps_battle_from_view`, `Battle.from_view`, ABI version 5) build a battle at a move decision point from a client's
  description of both sides' sets and the public state, with no draw; it answers queries (`damageBatch` above all). A round-trip property and the `world-snapshot` suite
  (built battles against Showdown's recorded state) check it (`docs/ffi.md`, "A battle from a view").
- **Playing a view forward (2026-12-10):** `ps_battle_from_view_seeded` (ABI version 6, `Battle.from_view(dex, spec, seed=...)`) makes the same battle with a seeded generator, so that it steps, forks and reseeds; a request
  with a move still pending is refused, the gaps of the description are listed (`docs/ffi.md`, "Playing a view forward"), and two properties play built battles to their ends and compare their first step with the real battle's.
- **Battle snapshot (2026-12-18):** `Engine.Snapshot` (`writeSnapshot`, `snapshot`, `dexTables`, `dexName`; `ps_snapshot_words`, `ps_battle_snapshot`, `ps_dex_table`, `ps_dex_name`, `Battle.snapshot()`, `Dex.table`, `Dex.name`, ABI version 7) exports the battle as a flat int32 image (layout version 1, 1,552 words, `include/pokesim_snapshot.h`) and the static dex tables its ids index, with nothing in the engine changed; properties check every word against the requests (`docs/ffi.md`, "The snapshot").
- **Protocol parser export (2026-11-30):** `parseMsg` through the C ABI (`ps_parser_*`, ABI version 3) and Python (`pokesim.Parser`): Showdown's text lines from outside
  the engine as the same typed messages the engine's log gives, per channel, with each side's team given or learned from the log (`docs/ffi.md`, "The protocol parser").
- **Scope (owner decision 2026-11-27):** full Gen 9 singles, meaning everything
  legal in Showdown's Gen 9 dex (`isNonstandard` empty), Ubers and OU bans
  included. The usage whitelist was the first 80%. Gap at the end of slice 9, which
  slice 10 closed: 20
  species, 213 abilities (37 of them have no legal Gen 9 holder and stay
  rejected), 170 items and 178 moves. Doubles is out of scope.
- **Slice 10 (#50 to #63 and #65):** the rest of the dex is built. The engine
  accepts 896 species, 688 moves, 274 abilities and 250 items. Counting slice 10's
  14 sets, the corpus is 55,669 battles; the long tier checks 5,057,427 decision
  points and 9,514,459 draws. The top of the stack is about 14% slower than slice
  9 (41,300 decision steps/s on slice 9 teams).
- **Random-team campaign (#67): Gen 9 singles parity declared.** 20,000 battles
  from random legal teams across the whole dex (whole-dex random sets that pass
  Showdown's `[Gen 9] Anything Goes` validator, event-only species built from their
  events, Showdown's own Random Battle and Battle Factory teams), recorded and
  replayed. It found no engine divergence. It found two gaps in reading teams: a
  set with no nature (Random Battle's) is now neutral, as Showdown's empty nature
  is, along with Showdown's other set defaults, and 68 cosmetic formes that
  `species.all()` omits are now exported (16 of them legal, so the engine accepts
  912 species). The corpus is 75,669 battles in 45 sets; the long tier checks
  6,415,206 decision points and 12,180,179 draws.
- **Known exception:** Metal Burst or Comeuppance into a Substitute can leave it
  at a fractional HP in Showdown. The trace format and the engine use integers, so
  generators re-record those seeds instead of checking them.

| Slice | What it added | PRs | Traces in its set(s) |
|---|---|---|---|
| 0 | Engine core, parity test, usage whitelist | #1 | 800 |
| 1 | Rule vocabulary, stat stages, status conditions | #2 | 600 |
| 2 | Event dispatcher, the first abilities and items | #3 | 900 |
| 3 | Field state: hazards, screens, Trick Room, weather, terrain | #4 | 1,500 |
| 4 | A move's own handlers, healing, field-state removal, Knock Off | #5 to #8 | 1,500 |
| 5 | Terastallization, Stellar | #9, #10 | 1,200 |
| 6 | Pivot moves, forced switches, switch-out abilities, Eject Pack | #11, #13, #14, #16 | 2,500 |
| 7 | Volatile conditions (7a to 7f) | #18 to #24 | 6,600 |
| 8 | Abilities (8a to 8g) | #29 to #36 | 8,200 |
| 9 | The rest of the whitelist (9a to 9j) | #37 to #47 | 13,400 |
| 10 | The rest of Gen 9 singles (10a to 10k, 10x, 10z, 10fix) | #50 to #63 and #65 | 18,469 |

Outside the slices: the first speed pass (#12, #15), research notes (#17), retiring the legacy
simulator (#25), compiler warnings (#26), trace format v2 (#27), a property
fix (#28), the docs refresh (#64), the speed-pass plan (#66), the random-team
campaign (#67), the `v0.1.0.0` changelog (#68), the recorder's EV cap (#69) and
the speed pass (#70 to #78).

Order of work: slice 10, then a broad random-team campaign (20,000 battles from
random legal sets across the whole dex: Gen 9 singles parity is declared), then
a speed pass. All three are done, and so is the per-player view (item 6 of
"Next" below). Next is the bot, with its remaining simulator prerequisite,
Showdown seed compatibility (item 7).

## Done

- **Reference pinned.** Pokémon Showdown 0.11.11 at commit `c7fa6f1`, format
  `gen9ou`.
- **Oracle tooling.** A trace recorder, a random battle generator for slice 0,
  and a data export, all under `tools/oracle/`. Battles replay deterministically
  with every draw recorded.
- **Data exported** to `data/gen9/` from the pinned build.
- **800 slice-0 battles recorded:** 500 random battles and 300 built to run
  out of PP, so that Struggle, recoil and double knockouts occur.
- **Slice 0 of the new engine core** under `src/Engine/`: team preview, plain
  damaging moves, Struggle and its recoil, switching, fainting, forced
  replacement and win detection. All 800 recorded battles replay with identical
  draws and identical state at 43,933 decision points (101,496 draws).
- **The test was tested.** Thirteen kinds of deliberate corruption of a trace
  are each caught, including a state value, a draw range, a draw result, a
  legal choice, an extra draw, the winner, a malformed draw, a missing side and
  a non-default value in a field the engine does not model.
- **Independent review** of slice 0. Its one blocking finding (Struggle was
  offered as a legal choice but crashed) is fixed, and a second pass found
  nothing blocking.
- **Usage whitelist** for October 2026, from Smogon's `gen9ou` stats at the
  1695 rating cutoff. A species is included at 0.5% weighted usage or more,
  and a move, item, ability or Tera type when it is on at least 1% of a
  whitelisted species' sets. Anything the pinned Showdown's `gen9ou` bans is
  excluded. The result is 102 species, 300 moves, 71 items, 85 abilities and
  19 Tera types. Roaring Moon is excluded as Uber. `whitelist-report` shows
  the engine covers 88 of the species and 25 of the moves, and no abilities,
  items or Terastallization. The 14 uncovered species are all alternate
  formes, which slice 0 leaves out.
- **Slice 1: rule vocabulary, stat stages and status.**
  - `src/Engine/Rule.hs` describes each move as a closed, function-free
    `MoveRule`, organised by Showdown's move pipeline slots. Translation from
    the exported data is total and conservative. Every field is translated or
    listed as inert with a reason, and anything else, including any handler
    code, rejects the move.
  - Effects:
    - drain, recoil, healing, multi-hit (fixed and 2 to 5 hits), and spread
      moves, which reach one foe in singles;
    - stat stages, with crits ignoring them where Showdown does, accuracy and
      evasion stages, and boosted speed;
    - burn, paralysis, poison, Toxic and freeze, flinch, thawing, and the
      `BeforeMove` and `Residual` events.
  - Coverage: the engine accepts 313 moves, 148 of the 300 whitelisted ones,
    or 51% by usage. Sleep is not in the slice, because no move the rules
    accept causes it.
- **Trace pools come from the engine.** `engine-pool` prints what the engine
  accepts, and `gen-slice1.js` records battles from that list, with a coverage
  tally from Showdown's log. Each trace set's pool must be accepted by the
  engine, and together the sets must cover everything it accepts. 600 slice-1
  battles are recorded. Parity checks 1,400 traces, 85,053 decision points and
  223,786 draws.
- **Slice 2a: the event dispatcher.** A generic `runEvent`, `singleEvent`,
  `fieldEvent` and `eachEvent` follow Showdown's handler collection, priority
  keys and speed sort (docs/handlers.md). Statuses and flinch moved onto it
  as conditions, with scaled priority and speed keys and `bSpeedOrder`. No
  behaviour changed: all 1,400 traces replay with no re-recording.
- **Slice 2b: the first abilities and items.**
  - Items: the 18 plain type-boosting items, Wise Glasses, Expert Belt, Life
    Orb, Leftovers, Black Sludge, Rocky Helmet, Flame Orb, Toxic Orb and
    Assault Vest.
  - Abilities: Blaze, Overgrow, Torrent, Swarm, Technician, Huge Power, Pure
    Power, Filter, Solid Rock and Prism Armor.
  - Events: `BasePower`, the four stat events, `ModifyDamage` with its
    `onSource` handlers, `AfterMoveSecondarySelf`, `DisableMove` at the end of
    the turn, and `DamagingHit` for Rocky Helmet.
  - Damage modifiers now chain with Showdown's 4096-unit rounding. The `contact`
    flag is translated, Struggle's included.
  - The handler rule vocabulary has one rule kind (`chainModify`) and two
    condition kinds (move type, holder HP at or below a fraction), each with at
    least three whitelisted users. The justifying table is in
    `src/Engine/Effects.hs`. Everything else is one of 11 native handlers.
  - Some supported effects are off the whitelist: Swarm, Pure Power, Filter,
    Solid Rock, Prism Armor, and six of the type items. They reuse existing
    rules and natives and count toward no rule kind.
  - 900 slice-2 battles are recorded: 600 random and 300 Struggle battles,
    with abilities and items drawn from the engine's pool. Parity checks
    2,300 traces, 135,341 decision points and 354,664 draws. Every accepted
    ability and item appears in some trace's teams.
  - Whitelist coverage: 21 of 71 items (37.1% by weight) and 5 of 85
    abilities (2.4%).
  - The independent review found one blocking defect. Struggle lost its
    contact flag, so Rocky Helmet never triggered on it, and no trace had
    Struggle with items. It is fixed, and the Struggle profile was added to
    cover it.
  - The parity test's long tier had been keeping every decoded trace alive,
    about 10 GB for 2,000 traces, and was killed by the OOM killer on the
    15 GB laptop. It now peaks at about 80 MB.
- **Slice 3: field state**, in five phases (design in docs/handlers.md,
  "Field state (slice 3)").
  - 3a: side and field holders, `effectOrder` (Showdown's `initEffectState`
    counter), and the entry hazards: Stealth Rock, Spikes, Toxic Spikes,
    Sticky Web, Heavy-Duty Boots and Toxic Debris. Side- and field-targeted
    moves take Showdown's `tryMoveHit` path.
  - 3b: durations and their countdown (`durationCallback`, `SideEnd`,
    `FieldEnd`), Reflect, Light Screen, Light Clay, Tailwind and Trick Room.
    Two screens on one side tie in `ModifyDamage` and are shuffled.
  - 3c: sun, rain, sand and snow, set by move or ability; an ability's or
    item's `onStart` runs as its `SwitchIn` handler. The rocks, sand chip and
    its immunities, the weather damage step, the sand and snow stat boosts,
    and the weather speed abilities and Hydration.
  - 3d: the four terrains, the surges and Terrain Extender, grounding, and
    the new `TryHit`, `SetStatus` and `TryAddVolatile` event points, with
    Overcoat, Leaf Guard and the powder flag.
  - 3e: item use (`useItem`), Protosynthesis, Quark Drive, Booster Energy,
    the seeds and Unburden; ability and item `End` at switch-out and faint.
  - 1,500 slice-3 battles are recorded, rebalanced and re-recorded in each
    phase, with a tally from Showdown's own events in which every counter is
    non-zero. Parity checks 3,800 traces, 263,530 decision points and
    579,496 draws. Each phase's deliberate mutations were caught, or shown to
    be unobservable with a reason.
  - The parity test now accepts a trace cut off at the recorder's turn limit:
    it is checked up to the cut, and an empty step must be refused for the
    missing choice. Before, the three such battles would have been skipped.
  - Implemented but unverified, because nothing accepted reaches them: the
    field-state target bit (docs/handlers.md), and Electric and Misty
    Terrain's sleep, Yawn and confusion blocks.
  - Whitelist coverage: 162 of 300 moves (56.7% by weight), 22 of 85
    abilities (30.0%) and 31 of 71 items (68.2%).
  - Independent reviews of 3a and of 3b-3e found nothing blocking. Their
    should-fix findings are fixed: a move-acceptance hole for weather moves
    with unrelated `condition` blocks, and weak trace coverage of switch-in
    priority (now caught by 154 traces, from 2).
- **Slice 4a: a move's own handlers** (design in docs/handlers.md, "A move's
  own handlers (slice 4)").
  - Moves are effects with bodies, on the same support rule as abilities and
    items. Showdown's three call forms are mirrored: `singleEvent` on the
    move, `runEvent` with `onEffect` for `BasePower`, and the direct
    `basePowerCallback` and `damageCallback`. A per-use copy of the move
    carries what `ModifyType` and `ModifyMove` change, and never enters the
    battle state.
  - New event points: `ModifyType`, `ModifyMove` (its result now counts),
    `PrepareHit` on the Pokémon-target path, the move's own `TryHit` per hit,
    `Effectiveness` and `ModifyPriority`. Species weights are loaded.
  - 26 more moves accepted (358 in all): Low Kick, Grass Knot, Heavy Slam,
    Hex, Stored Power, Power Trip, Acrobatics, Rising Voltage, Facade,
    Psyblade, Expanding Force, Fickle Beam, Thunder, Blizzard, Bleakwind
    Storm, Weather Ball, Terrain Pulse, Ivy Cudgel, Freeze-Dry, Flying Press,
    Grassy Glide, Ruination, Super Fang, Venoshock, Barb Barrage and Brine.
    Hurricane waits for confusion, and Misty Explosion for `selfdestruct`.
  - 600 slice-4 battles are recorded. Parity checks 4,400 traces, 311,612
    decision points and 681,577 draws.
- **Slice 4b: healing, Roost and the stat overrides.**
  - Healing moves' own `onHit`: Moonlight, Synthesis, Morning Sun, Shore Up,
    Strength Sap, Pain Split, Jungle Healing and Lunar Blessing. A heal that
    returns `NOT_FAIL` at full HP still counts as a hit, unlike the `heal`
    key.
  - Roost and the `Type` event. Types are computed per read, as Showdown's
    `getTypes` does (pokemon.ts 2160-2168), and every type read goes through
    that one function. The parity test compares it with the recorded
    `getTypes()`; before, it compared the stored types, which was right only
    while nothing changed them.
  - New move-rule fields: offensive and defensive stat overrides, the
    offensive Pokémon override, `ignoreDefensive`, `ignoreEvasion`,
    `selfBoost` (once, after the hit loop) and fixed or level damage.
  - 22 more moves (380 in all), Howl and Life Dew among them through the
    `allies` target. The slice-4 set is re-recorded at 900 battles. Parity
    checks 4,700 traces, 351,543 decision points and 768,002 draws.
- **Slice 4c: removing and moving field state.**
  - Hazard removal: Rapid Spin, Mortal Spin and Ice Spinner (`onAfterHit`,
    gated on the user's HP after `DamagingHit`), Defog and Tidy Up.
  - Court Change (side conditions swap sides as the same states: layers,
    durations and effect order kept), Haze and Clear Smog.
  - Ceaseless Edge and Stone Axe (hazards from an attack), Aurora Veil (needs
    snow; steps aside for Reflect or Light Screen of the move's category),
    Brick Break, Psychic Fangs and Raging Bull (screens break before the
    damage).
  - New event points: `Try`, `AfterHit` and `HitField`, plus a damaging
    move's own `onHit`. 14 more moves (394 in all). The slice-4 set is
    re-recorded at 1,200 battles. Parity checks 5,000 traces, 361,128
    decision points and 737,441 draws.
- **Slice 4d: Knock Off and item removal.**
  - `takeItem` and `setItem` as Showdown runs them, with the `TakeItem`
    event (pokemon.ts 1873-1913). Booster Energy refuses to leave or reach a
    species with the `Paradox` tag, now exported from Showdown's `tags`.
    Unburden activates on every `TakeItem`, even a refused one.
  - Knock Off (its boost asks only the item's own `TakeItem`, and nothing is
    taken if Rocky Helmet has just fainted the user), Trick, Switcheroo,
    Thief and Poltergeist (its `onTry`, at battle-actions.ts 656).
  - New event points: `TakeItem`, `TryImmunity`, and the move's `Try` on
    Pokémon-targeted moves. 5 more moves (399 in all). The slice-4 set is
    re-recorded at 1,500 battles. Parity checks 5,300 traces, 391,683
    decision points and 785,342 draws.
- **Slice 5a: Terastallization without Stellar.**
  - The `MoveTera` choice, legal until the side has terastallized and never
    while locked into a move (Struggle included); its action runs at order
    106, after switches and before every move, and two of them sort by speed.
  - Types become the Tera type, STAB counts the original types too (2x when
    the Tera type is one of them), the 60 base-power floor, Roost failing,
    and Tera cleared on faint but kept through switches.
  - Ogerpon's Tera forme change to Ogerpon-Teal-Tera with Embody Aspect
    (Teal), which re-boosts on every switch-in, and its reversion on faint.
    The state gains `monBaseAbility` and `monSetAbility` for it.
  - The trace contract: a `tera: true` flag, `teraType` and `terastallized`
    compared everywhere, and `teraChance` in the recorder. A Stellar Tera type
    is rejected until 5b.
  - A new set, slice 5, of 1,000 battles with Tera offered. Parity checks
    6,300 traces, 476,038 decision points and 942,236 draws.
- **Slice 5b: Stellar.** A Stellar Pokémon keeps its types; its STAB is 2x
  for an original type and 1.2x for any other, once per type and for every
  hit of that move, and the floor applies to any type not yet boosted. The
  boosted types are never cleared. Slice 5 is re-recorded at 1,200 battles
  with about a quarter of sets Stellar. Parity checks 6,500 traces, 492,063
  decision points and 983,270 draws.
- **Slice 6a: moves that switch the user out.** U-turn, Flip Turn, Volt
  Switch, Teleport, Parting Shot and Chilly Reception (405 moves accepted).
  A move's `selfSwitch` sets a three-way switch flag; the turn pauses for a
  switch request and resumes with the saved queue. New: the `SwitchOut`
  event point and the priority-charge action. A new set, slice 6, of 1,000
  battles. Parity checks 7,500 traces, 594,043 decision points and
  1,147,453 draws.
- **Slice 6b: forced switches.** Roar, Whirlwind, Dragon Tail and Circle
  Throw (409 moves accepted). The target's own force-switch flag, the
  `DragOut` event points, and the phazing step of the action tail, which
  draws one replacement uniformly from the bench (even from one) and
  switches it in at once. Slice 6 is re-recorded at 1,500 battles. Parity
  checks 8,000 traces, 630,135 decision points and 1,198,145 draws.
- **Slice 6c: switch-out abilities and switching items.** Regenerator,
  Natural Cure, Eject Button and Red Card (33 abilities, 42 items). No new
  state or event points: native bodies on `SwitchOut` and
  `AfterMoveSecondary`. Every switch-out now clears both switch flags, as
  `clearVolatile` does, and Life Orb skips its recoil for an attacker that
  Red Card forces out. Slice 6 is re-recorded at 2,000 battles. Parity
  checks 8,500 traces, 688,609 decision points and 1,295,923 draws.
- **Slice 6d: Eject Pack.** Three new event points at Showdown's positions:
  `AfterBoost` (in `boostMon`, now the full `battle.boost` with the capped
  table), the item's `Use` (in `useItem`) and `AfterMove` (after `useMove`).
  The pack's `eject` flag is the item state's `esA`. Step 3 is done. Slice 6
  is re-recorded at 2,500 battles. Parity checks 9,000 traces, 734,495
  decision points and 1,377,962 draws.
- **Slice 7: volatile conditions** (7a to 7f, built in parallel; design and
  findings in docs/handlers.md, "Volatile conditions (slice 7)"). The protect
  family and its stall counter, Substitute (the first escape hatch), Encore and
  Taunt, Sucker Punch and Thunderclap, and the Choice items. 7f's set of 2,000
  battles crossed the five phases and found no divergence.
- **Slice 8: abilities** (8a to 8g; handlers.md, "Abilities (slice 8)"). 58
  abilities in six phases built in parallel, plus an integration set of 2,000
  battles, and a 128-event mask in place of the 64-bit one.
- **Slice 9: the rest of the whitelist** (9a to 9j; handlers.md, "The rest of the
  whitelist (slice 9)"). 14 species, 67 moves, 3 abilities and 34 items in nine
  phases built in parallel: formes, sleep, confusion and attraction, volatile
  moves, locked and charging moves, slot conditions, power and damage callbacks,
  one-off moves, berries, held items. 9j's integration set of 2,500 battles found
  engine divergences (handlers.md, "9j findings"), which it fixed. After it the whole
  whitelist is accepted (`whitelist-report`).
- **Test tiers.** The fast tier (`POKESIM_TIER=fast`) replays every 10th trace
  and runs the hedgehog properties at 100 tests each, in 22 to 33 s on
  `banana` with the corpus at slice 9. The long tier, which gates merges into main, replays everything and runs the
  properties at 2000 tests each.

### Benchmark log

Single core, random playouts, `cabal bench`. Numbers are only comparable on the
same machine.

| Date | Slice | Machine | Battles/s | Decision steps/s |
|---|---|---|---|---|
| 2026-11-25 | 0, first working version, not optimised | Core i7-10710U laptop, on battery | 4,001 | 245,865 |
| 2026-11-25 | 0, with Struggle and a fully strict state, not optimised | Core i7-10710U laptop | 3,748 | about 230,000 |

The second row is slower because the state moved from lazy lists to strict
vectors that are copied on update. That was done for correctness of the state
rules, not speed; choosing faster structures is the first optimisation task.

Slice 1 phases 1 and 2 measured 3,648 and 3,569 battles/s on the same laptop.
The benchmark still plays slice-0 teams, so these rows measure overhead added
to the plain path, not the cost of the new mechanics. After phase 3 the laptop
was too thermally noisy to read: the same binary ranged from 1,700 to 2,800
battles/s. Two things are open: a run on the workstation, and benchmark teams
that use the slice-1 pool.

Slice 2a measured about 5% slower than slice 1 (3,377 against 3,552 battles/s,
alternated runs).

**Slice 2b costs about 38% on the plain path.** On 2026-11-25 the laptop was
throttling: one binary ranged from 476 to 787 battles/s. So 2a (`5799461`) and
2b ran concurrently on two pinned cores, swapping cores between runs, on
slice-0 teams. Over four runs, 2b's throughput was 0.616-0.626 of 2a's. On
slice-2 teams 2b played about 250 battles/s in the same throttled state.

The likely cause is the new event points: `BasePower`, `ModifyAtk`/`SpA`/`Def`/`SpD`,
`ModifyDamage`, `AfterMoveSecondarySelf` and `DisableMove`. They collect and
sort handlers on every hit and every turn, even when nothing is attached. Every
Pokémon now also has an ability, so the early exit in handler collection is
gone.

The event points must stay, since Showdown runs them. The owner decided to
optimise later, as its own step: draws and state unchanged, numbers before and
after, measured on the workstation. The per-Pokémon bitmask of handled events
(docs/handlers.md section 4) is the first candidate.

**Slice 3a costs about another 13%.** This was measured on 2026-11-25 the
same way, concurrently on two pinned cores with slice-0 teams, `main`
(`d378a2b`) against 3a. The ratio over four runs was 0.870-0.876. The laptop
was still throttled, at about 220 battles/s for `main`.

The cause is the same: every event now also collects side and field holders,
even when none are attached. Cumulatively, 3a runs at about 0.54 of slice
2a's throughput. The same optimisation step covers it.

Slices 3b-3e were not benchmarked on the laptop. Measure slice 3 as a whole
against `main` on the workstation at the start of the optimisation step.

**Slice 4a costs about 9%** with slice-3 teams: 161.5 battles/s on `main`
(`2fcedaf`) against 146.9 and 146.4 on 4a, run one after the other on the
laptop rather than concurrently on pinned cores. The cost is `runEvent`s that
no supported effect can listen to: `ModifyPriority` on every queue refresh,
and `ModifyType`, `ModifyMove` and `PrepareHit` on every move use. An exact
skip, for an event with no listener anywhere in the Dex, is a candidate for
the optimisation step: an event with no handlers sorts and draws nothing.

**Showdown's own throughput, as the reference.** Measured on 2026-11-26 with
`tools/bench/showdown-bench.js` against `cabal bench` on slice 4b, on the same
teams (the first 20 traces of a set), alternating runs on one pinned laptop
core:

| Teams | Engine steps/s | Showdown steps/s | Engine battles/s | Showdown battles/s |
|---|---|---|---|---|
| slice 3 | 9,200-11,000 | 800-990 | 118-139 | 9.9-12.4 |
| slice 4 | 11,400-11,600 | 1,110-1,120 | 115-117 | 10.6-10.7 |

On 2026-11-26, after slice 5b (Terastallization done), the same method gave:

| Teams | Engine steps/s | Showdown steps/s | Engine battles/s | Showdown battles/s |
|---|---|---|---|---|
| slice 3 | 11,200-11,400 | 1,080 | 147-149 | 13.8 |
| slice 5 | 11,400-11,800 | 860 | 150-156 | 11.2 |

After slice 6a, specialising the engine to its two chance monads and skipping
events no effect in play listens to (no change to draws or state) gave, on
the same core with the 6a build interleaved:

| Teams | 6a steps/s | Now steps/s | 6a battles/s | Now battles/s |
|---|---|---|---|---|
| slice 3 | 10,900 | 31,400-31,700 | 143 | 408-411 |
| slice 5 | 10,300-11,400 | 27,600-32,200 | 136-150 | 371-434 |
| slice 6 | 9,700-9,900 | 27,600-28,800 | 93-94 | 269-281 |

That clears the 12,000 floor; the 50,000 target is still ahead. The profile
puts most of what is left in collecting event handlers (about 65% of the
allocation) and in the engine monad's binds.

After slice 6c, collecting handlers strictly, back to front, and skipping an
effect with no entry for the event and prefix (a mask per prefix) cut the
allocation per decision step by about 31%. Measured with the 6c build
interleaved, on one core:

| Teams | 6c steps/s | Now steps/s | 6c kB/step | Now kB/step | Ratio |
|---|---|---|---|---|---|
| slice 3 | 24,300-30,400 | 28,000-31,600 | 122-123 | 85 | 1.04-1.15 |
| slice 5 | 26,300-26,600 | 29,000-29,700 | 123 | 84-85 | 1.10-1.12 |
| slice 6 | 28,700-33,900 | 31,800-37,400 | 113-114 | 79-80 | 1.10-1.13 |

The handler order is unchanged. The parity test cannot see two reorderings
of it (status and volatiles on one Pokémon, and the two sides' conditions),
because no supported pair of those effects ties in sort order.

**First workstation numbers** (2026-11-27, `banana`, Core Ultra 7 265K, one
P-core pinned, at `e7dd587`, slice 6c with the handler change). The three
rounds per set agree within 1%, where the laptop varies by up to 30%, so
compare builds here from now on.

| Teams | Engine steps/s | Engine battles/s | Showdown steps/s | Multiple |
|---|---|---|---|---|
| slice 3 | 78,100-78,600 | 1,014-1,020 | 3,804 | about 21x |
| slice 5 | 82,100-82,300 | 1,106-1,108 | 3,490 | about 24x |

That clears the 50,000 target on the machine it is defined for. GC takes
3.5% of the time. `perf stat` counts 11.1-11.9 M user instructions per
battle (150-155 k per decision step, including start-up), at 2.2
instructions per cycle. pikapro, a Rust engine with the same parity
contract, publishes 1.58 M per gen9ou battle, about 7x fewer (see
`local/research/pikapro/REPORT.md`). Showdown gains more from the faster
core than the engine does, so the multiple over it is lower than the
laptop's 30x.

At slice 5b the engine was about 10-12 times faster per step than Showdown;
it is now about 30 times faster. Showdown builds a battle in
about 0.9 ms, so its time goes into the turns, at about 1 ms per decision
step: it runs its full event system, logging and request building on every
turn.

**Slice 7** (2026-11-27, `banana`, one P-core pinned, three interleaved
rounds of 5 s per set; the rounds agree within 0.5%). Main at `3188c9f`
(slice 6d) against the top of the slice 7 stack (`7d9c46e`):

| Teams | Main steps/s | Slice 7 steps/s | Ratio |
|---|---|---|---|
| slice 5 | 80,600-80,800 | 77,200-77,500 | 0.96 |
| slice 6 | 89,800-89,900 | 85,950-86,200 | 0.96 |
| slice 7b | (cannot load) | 88,100-88,300 | |
| slice 7f | (cannot load) | 76,400-76,700 | |

The 4% on old teams is the new event points that Showdown runs on every
move or hit:
- `OverrideAction` on each move;
- `PrepareHit` on each self-targeted move;
- `TryPrimaryHit` and `Damage` on each hit.

Slice 7f battles are longer (about 117 steps, against 86 on slice 6 teams),
because Protect, Substitute and Encore stall.

**Slice 9** (2026-11-28, `banana`, `taskset -c 2`, `cabal bench` on slice 9
teams): about 615 battles/s and 48,000 decision steps/s. Against the slice 8
tip that is about 20% slower, because Showdown's event points now have
listeners (docs/handlers.md, "9j findings", has the per-set comparison of main
against the top of the stack). The 50,000 steps/s target of the table below is
no longer cleared on these teams, and 600 battles/s is. A speed pass is
planned after the catalog (see "Next").

**The speed pass** (2026-11-29, `banana`, PRs #70 to #77). Frozen set: campaign teams,
`POKESIM_BENCH_TEAMS=100`; instructions are `perf stat` over `POKESIM_BENCH_BATTLES=3600`
minus the N=0 run; steps/s on one P-core (`taskset -c 3`), three 5 s rounds. Draws and
state are unchanged: the long tier at the top of the stack replays all 75,669 traces
with the same 6,415,206 decision points and 12,180,179 draws.

| Point | Instructions/step | Allocated/step | Steps/s | Battles/s |
|---|---|---|---|---|
| main at v0.1.0.0, GHC 9.4.8 | 226,900 | 157.4 kB | 47,800 | about 700 |
| #70 GHC 9.10.3 | 217,400 | 127.4 kB | | |
| #75 dispatcher | 155,509 | 52.2 kB | about 87,600 | |
| #77 stored event masks, native | 125,448 | 54.0 kB | 99,800 | 1,469 |
| #77 with `-f llvm` | 108,364 | 54.0 kB | 116,100 | 1,708 |

Eight processes at once on P-cores 0-7 (frozen set, 10 s): 8,991 battles/s native and
10,393 with LLVM, about 76% of the one-core rate each (shared cache and all-core clocks).

Per set, steps/s with 20 trace team pairs (the default), main at v0.1.0.0 against the top:

| Teams | main (9.4.8) | #77 native | #77 LLVM |
|---|---|---|---|
| slice 6 | 46,600 | 101,000 (2.17x) | 116,900 (2.51x) |
| slice 8g | 43,900 | 95,400 (2.17x) | 110,700 (2.52x) |
| slice 10z | 42,100 | 92,200 (2.19x) | 106,700 (2.53x) |
| campaign | 47,900 | 98,500 (2.06x) | 114,600 (2.39x) |

What paid, in order of size: the dispatcher's unheard path and allocation-free
collectors (#75, -19% instructions, -40% allocation), the stored event masks (#77, -19%),
LLVM (#76, -13%), the one-shot engine monad (#73, -25% allocation), names resolved to
ids at dex load (#72, -4%) and GHC 9.10.3 (#70). Measured and dropped: a sort over an
ST array (-0.2%), per-prefix event masks (-0.6% for +4% allocation), larger nurseries
(22-40% slower), every other build flag (under 3%), and a compact region for the dex.

**The view slice** (2026-11-30, `banana`, P-core 3, same session; the frozen set with 3,600 fixed battles, 244,446
steps, instructions are `perf stat` `cpu_core/instructions/u` of the whole run, two runs each agreeing within 0.01%).
The gate: plain `Sample` within 1% of main at `12a5cb3` in instructions and allocation; `Logged Sample` is reported.

| Build | Instructions | Allocated | Steps/s | Battles/s |
|---|---|---|---|---|
| main at `12a5cb3`, plain `Sample` | 54,374.5 M | 13,206,157,960 B | 99,700 | 1,469 |
| view stack and speed lane (`e24e4a1`), plain `Sample` | 54,398.4 M (+0.04%) | 12,952,740,568 B (-1.92%) | | |
| v-g (the stack's top), plain `Sample` | 54,424.0 M (+0.09%) | 12,952,589,320 B (-1.92%) | 98,500 | 1,451 |
| v-g, `Logged Sample` | 56,716.7 M (+4.3%) | 14,142,667,368 B (+7.1%) | 86,700 | 1,277 |

Each lane alone measured under +1% (A4 +0.26% instructions, v-f +0.83%); stacked they added to +0.78% / +0.84%, and the
speed lane brought them back to +0.04% / -1.92%, with one change: `endTurn`'s `activeTurns++` joined the update
before the trap events (one copy of the Pokemon less per side per turn), and `monShiny` became a bit of
`monFormeFlags` (no new `Mon` word). The LLVM build of `bench:playouts` builds under a 16 GB cap (13 min 54 s wall, the largest process 8.4 GB resident).

## Known gaps in slice 0

- **The 1000-turn tie is implemented but never exercised.** No recorded battle
  runs that long.
- **A true tie is never exercised.** When both sides faint at once Showdown
  still names a winner, and the 46 recorded double knockouts all do.
- **The speed cap of 10,000 is implemented but cannot be reached** at levels up
  to 100.
- **Knockout damage beyond remaining HP is not observable**, so the exact damage
  of a knockout hit is checked only through its draws.
- **Optimised, not tuned to the limit.** Three speed passes have landed (#12, #15
  and #70 to #77, benchmark log). The state is still immutable and copied on update,
  which the search wants; an engine that mutates in place (pikapro, in Rust) runs
  5 to 6x faster (measured on `banana`, 2026-11-29).

## Latent differences from Showdown

An independent review of slice 0 found places where the engine was correct for
slice 0 but would be wrong once later mechanics arrived. Each is marked in the
code with a `-- LATENT:` comment and was to be resolved in the slice that made it
live. Status at slice 10:

| Difference | Status |
|---|---|
| `SwitchIn` and `RedirectTarget` ties by `effectOrder` | Resolved in 3a (`bEffectOrder`). The ability-state tie-break of `compareRedirectOrder` is still LATENT (`Engine.Event`). |
| Speeds through `ModifySpe` | Resolved: Tailwind and Trick Room in 3b, weather speed abilities in 3c, Choice Scarf in 7e. |
| Residual handlers on the field and sides | Resolved in 3b and 3c. |
| `BeforeMove` handlers beyond freeze, flinch and paralysis | Resolved: Protect in 7a, Taunt in 7c, sleep and confusion in 9b. |
| Status immunity by type only | Resolved: Misty and Electric Terrain's blocks and Sweet Veil in 9b, Overcoat and Leaf Guard in 3d, Safeguard and Corrosion's skip of the immunity step (`setStatusFx`) in slice 10. |
| Multi-accuracy moves with a floating-point table | Resolved in 9f (Triple Axel, Population Bomb, `multiaccuracy`). Loaded Dice's ten-hit case of Population Bomb in 9j and its `multiaccuracy` deletion (`NLoadedDiceModifyMove`) later. |
| Types and grounding from the species' types | Resolved. Types in 4b (`getTypes`) and 5 (Tera); grounding with Air Balloon in 9i, and Gravity, Ingrain, Iron Ball and Telekinesis in slice 10 (10f, `isGroundedWith`). |
| Move priority is the base priority only | Resolved: `ModifyPriority` in 4a, Prankster in 8e, `FractionalPriority` in 9h. |
| A move's own callbacks not run | Resolved in 4a. |
| An ability's or item's `onStart` not run as `SwitchIn` | Resolved in 3c. |
| `End` handlers of an inactive holder | Resolved: `End` events at switch-out and faint in 3e, and the inactive-holder checks in `Engine.Dispatch`. |
| `fieldEvent` compares an effect by id, Showdown compares the state object | Not resolved for a Pokémon's effects and the field. No Gen 9 handler removes and re-adds an effect during `Residual` or `SwitchIn` (`Engine.Dispatch`, `fieldEventWith`). |
| Forced switches skip a step voluntary switches run | Resolved in 6b. |
| A faint that causes another faint while faints are resolved | Resolved: the faint queue in 8d, with Destiny Bond exercised by 9j's set. |
| The battle state has no ordering or hash | Not resolved. The first search code needs it. |
| Unverified implementation: the field-state target bit (`esHasTarget`) | Implemented, but no trace can observe it. |

Slice 10 adds its own LATENT notes where it widens a mechanic (grep `LATENT` in
`src/Engine/`); all but the recorded Substitute exception are marked unreachable
in singles. Further differences recorded in the code are listed in
docs/handlers.md under each slice's "LATENT" paragraphs.

## Next: the simulator

Each step is gated by the parity test. See
[oracle-testing.md](oracle-testing.md).

**Order of work (2026-11-28).**

1. **Slice 10: the rest of Gen 9 singles.** Every move, ability, item and species
   legal in Showdown's Gen 9 dex that slice 9 left out: 20 species, 213 abilities
   (37 have no legal Gen 9 holder and stay rejected), 170 items and 178 moves.
   Done (#50 to #63 and #65): a base and twelve phases in parallel, stacked,
   and the integration set 10z of 3,000 battles (see "Full Gen 9: done" below).
2. **A broad random-team campaign.** 10,000 to 20,000 battles from random legal
   sets across the whole dex, recorded and replayed, before Gen 9 singles parity
   is declared. The slice sets so far were built from the engine's own pool with
   the generators weighted toward the mechanics of each slice; this run tests
   the combination nobody designed.
   Done (#67, 2026-11-29): 20,000 battles (`tools/oracle/gen-campaign.js`, set `campaign`), each side's
   team drawn from one of three sources: whole-dex random sets that pass `[Gen 9] Anything Goes`
   validation (about 60%; an event-only species is built from one of its events), Showdown's Gen 9
   Random Battle teams (25%) and Battle Factory teams (15%), recorded under `gen9ou` with Tera on.
   No engine divergence. Two gaps in reading teams were fixed: a set with no nature is neutral and
   the other optional set fields take Showdown's defaults (pokemon.ts 351-473, 1987-1989), and the
   cosmetic formes Showdown builds in `species.get` are exported (16 legal ones: Alcremie-Salted-Cream
   and the Flabebe, Floette, Florges and Sawsbuck formes). **Gen 9 singles parity is declared.**
3. **A speed pass.** Done (#70 to #77, 2026-11-29): exact optimisation, draws and
   state unchanged, 2.1x steps/s native and 2.4x with the opt-in LLVM build on the
   frozen set (benchmark log).
4. **The bot** ("Later: the bot", below). No bot work until the simulator is
   exact and fast.

Scope, as decided by the owner on 2026-11-27: full Gen 9 singles, Ubers and OU
bans included. Doubles is out of scope.

**How the mechanics so far came in.** The order below was decided on 2026-11-26.
Each step got real Gen 9 OU battles simulated sooner and made the later ones
cheaper. Steps 1 to 5 are done.

1. **Finish slice 4: 4d, Knock Off and item removal.** Done 2026-11-26.
2. **Terastallization.** Done 2026-11-26 (slices 5a and 5b). Before it, no
   real OU battle could be simulated. It changed `getTypes`, STAB and the
   request, and added the Tera choice to `legalChoices`.
3. **Moves that switch mid-turn.** Done 2026-11-27 (slices 6a-6d). U-turn (0.73 of usage), Flip Turn,
   Volt Switch, Chilly Reception, and the forced switches of Roar, Whirlwind
   and Dragon Tail. They need a switch request inside the turn, which is a
   change to the turn loop (lead-owned).
4. **Volatile conditions.** Done 2026-11-27 (slices 7a-7f, built in parallel;
   see handlers.md, "Volatile conditions (slice 7)").
   - Protect, Spiky Shield, Baneful Bunker and Endure, with the stall
     counter's draw.
   - Substitute, the first escape hatch.
   - Encore and Taunt.
   - Sucker Punch and Thunderclap, which read the target's queued action.
   - The Choice items with `choicelock`, with Knock Off, Trick, Switcheroo
     and Thief against them.
   7f's combined set of 2,000 battles crossed the five phases and found no
   divergence. The event mask used 59 of its 64 bits, so slice 8 widened it to
   128.
5. **Full support for the catalog.** Originally every move, ability, item and
   species legal in Gen 9 OU, and in practice the usage whitelist, which slice 10
   now extends to the whole Gen 9 dex: abilities first (30% of their usage is supported),
   then the remaining items and moves. Transform, Illusion and the forme
   changes are escape hatches. **Step 5 is done (2026-11-27, slice 9j): the
   whitelist is accepted in full** (`whitelist-report`): 300 of 300 moves, 85
   of 85 abilities, 71 of 71 items, 102 of 102 species and 19 of 19 Tera
   types, 100% by usage in each.

   **Abilities: done 2026-11-27** (slices 8a-8g, six phases built in parallel
   and an integration set; see handlers.md, "Abilities (slice 8)"). 82 of the
   whitelist's 85 abilities are accepted (24 before, 58 added). The other
   three wait for a mechanic the engine lacks: Poison Puppeteer (confusion),
   Cute Charm (Attract) and Disguise (a forme change). 8g's combined set of
   2,000 battles crossed the six phases and found no divergence.

   **The rest of the whitelist: done 2026-11-27** (slices 9a-9j: nine phases
   built in parallel, stacked, and 9j's integration set of 2,500 battles; see
   handlers.md, "The rest of the whitelist (slice 9)"). The remaining 14
   species, 67 moves, 3 abilities and 34 items are accepted. 9j's set crossed
   the nine phases and found engine divergences, which it fixed (handlers.md,
   "9j findings").

   **Full Gen 9: done 2026-11-28** (slice 10: 15 phases built in parallel, stacked, and 10z's
   integration set of 3,000 battles; see handlers.md, "Full Gen 9 (slice 10)"). The engine
   accepts every species and item and every move and ability that a legal Gen 9 Pokemon can
   have, Ubers and OU bans included: 896 team-selectable species (912 with the 16 legal cosmetic formes the campaign added), 250 items, 688 moves (the four
   Unobtainable moves that Metronome can call among them) and 274 abilities. The 37 abilities no
   legal Pokemon can hold stay rejected. 10z added Baton Pass, Shed Tail, Dancer, Block, Jaw Lock,
   Splash, Present, Round and Metronome, and found sixteen engine divergences in the combined set,
   which it fixed (handlers.md, "10z findings"). One inexactness is recorded: a Metal Burst or
   Comeuppance hit into a Substitute that would leave it fractional HP, which neither the trace
   format nor the engine can hold; the generators re-record such a battle.

   Beyond the catalog, Gen 9 OU also needs the format's own rules, wherever
   no trace has exercised them yet (its clauses, such as Sleep Clause Mod and
   the Endless Battle Clause). Other singles tiers (Ubers, UU and below) then
   differ mostly in bans. Doubles is a separate body of work (spread moves,
   ally targeting, redirection, Commander) and out of scope.
   **Timeline** (estimated 2026-11-26, from the velocity so far). The new
   engine's first commit was 2026-11-25 12:42. Slices 0 to 4c, about 16
   phases, landed within 25 hours, about one phase per 1.5 hours with an
   implementer running overnight. The work left in steps 1-5 is about 55-75
   phases:

   | Work | Phases |
   |---|---|
   | 4d | 1 |
   | Terastallization | 2-3 |
   | Moves that switch mid-turn | 2-3 |
   | Volatile conditions | 3-4 |
   | Abilities (about 280 left) | 20-25 |
   | Moves (about 290 left that need code) | 15-20 |
   | Items (about 200 left, many with no battle effect) | 5-8 |
   | Transform, Illusion, forme changes, format clauses | 4-6 |
   | Test infrastructure (delta snapshots, a faster long tier) | 2-3 |

   That is 5-6 days at the current pace. The milestones assume the pace
   drops: the long tier and the traces grow with every phase, each commit
   waits for approval, and steps 3-5 change the turn loop and the hit path.

   | Milestone | After | Estimate |
   |---|---|---|
   | Real Gen 9 OU battles end to end | Steps 1-4 | 2026-11-29 to 2026-12-01 |
   | The whole whitelist accepted | Part of step 5 | about 2026-12-03 |
   | Full Gen 9 singles | Step 5 | 2026-12-10 to 2026-12-17 (late December at worst) |

   Compare progress against this table at the end of each slice, and record
   the slip or gain beside it.

   | Date | Done | Against the estimate |
   |---|---|---|
   | 2026-11-26 | Slice 4c | Baseline |
   | 2026-11-26 | Slice 4d | On pace: step 1 done the day it was estimated |
   | 2026-11-26 | Slice 5a | Ahead: most of step 2 done the same day |
   | 2026-11-26 | Slice 5b | Ahead: step 2 done, about 3 days before its milestone window |
   | 2026-11-26 | Slice 6a | Ahead: first of step 3's three phases done the same day |
   | 2026-11-26 | Slice 6b | Ahead: two of step 3's three phases done the same day |
   | 2026-11-26 | Slice 6c | Ahead: step 3 all but Eject Pack (6d) |
   | 2026-11-27 | Slice 6d | Ahead: step 3 done, about 2-4 days before the steps 1-4 milestone window |
   | 2026-11-27 | Slices 7a-7f | Ahead: step 4 done the same day, with five phases built in parallel, so steps 1-4 are done 2-4 days before their milestone window. Real OU teams still need step 5's abilities and items. |
   | 2026-11-27 | Slices 8a-8g | Ahead: step 5's abilities (the largest part of its estimate, 20-25 phases) done the same day as step 4, with six phases built in parallel. Real OU teams still need step 5's items and moves. |
   | 2026-11-27 | Slices 9a-9j | Ahead: step 5 done (the whitelist accepted in full) the same day as steps 4 and the abilities, with nine phases built in parallel. Left of the original plan: the format clauses nobody has traced, Transform, Illusion and the test infrastructure (steps 6 and 7 follow). |

6. **Per-player view** (bot prerequisite, after the order above). What each side can observe, as a first-class value.
   Done (#83 to #90 and the integration lane, 2026-11-30): the typed protocol lines of each player's channel
   (`Msg`, `renderMsg`, `parseMsg`, `projectChannel`, `MonadLog` and `Logged`), the request each player is sent
   (`requestView`, `offeredChoices`) and the `ChoiceRejected` outcome, all checked by the parity test against
   what Showdown streamed: every line of every channel, every request and every rejected choice of the 16,501
   traces with logs (trace format v3). Plain `Sample` playouts pay nothing for it (benchmark log, "The view slice").
7. **Showdown seed compatibility** (bot prerequisite). Implement Showdown's own generators so a
   battle can be reproduced from its seed alone.

**The speed pass** (item 3 of the order of work; done 2026-11-29, #70 to #78). The event points cost speed
at every slice (slice 2b about 38% on the plain path, 3a about another 13%, slice
9 about 20%; see the benchmark log). Optimise with draws and state unchanged,
measured on the workstation.

Throughput is counted in decision steps per second per core (one `step`
resolving a turn or a forced switch), since that is what search and
training consume. Battles per second follow at about 80 steps per battle
with slice-3 teams. Slice 4a runs at about 11,500 steps/s (146 battles/s)
on one laptop core.

| | Steps/s per core | Battles/s per core | Purpose |
|---|---|---|---|
| Floor | 12,000 | 150 | Do not fall below as coverage grows |
| Target | 50,000 | 600 | Comfortable search on one machine |
| Stretch | 100,000 | 1,200 | Deeper search and more sampled worlds |

- **Why these numbers** (the first estimate; the playout budget below works
  it out in full). Self-play training needs little: about a billion
  steps a week is under 2,000 steps/s in all, and a batched network on the
  GPU is the tighter limit, at about 5,000 steps/s per core across the
  workstation's 20 cores. Test-time search sets the bar. A search of
  10⁶ simulated steps in 5 s on 20 cores needs 10,000 steps/s per core,
  and deeper search, more sampled worlds or a shorter budget multiply that.
- **How to measure.** On the workstation, concurrently on pinned cores
  against a baseline (the benchmark log's method), with teams that use the
  engine's full coverage. Per-step cost rises as mechanics are added, so
  simplified teams flatter it.
- **Reference.** Showdown's own throughput on the same recorded scenarios,
  so that the engine's speed is also stated as a multiple of the
  reference's.

At slice 9 the engine ran about 48,000 steps/s and 615 battles/s on
`banana`, above the floor and the 600 battles/s target, a little below the
50,000 steps/s target. After the speed pass it runs 99,800 steps/s and 1,469
battles/s natively on the frozen set, and 116,100 steps/s with LLVM: the target
is cleared, and the stretch is reached with LLVM.

**Playout budget** (worked out by the lead on 2026-11-28, at slice 9's speed; the
speed pass about doubled what the engine supplies, and the conclusions stand). It asks how many
engine steps the bot can use, for the candidate method of
[research.md](research.md): a transformer trained by self-play, with
network-guided search at test time. The reference scale is Jaxcalibur's
published one. The engine is taken at 47,000 steps/s per P-core (slice 9j
teams, measured) and 376,000 across eight P-cores, which assumes the per-core
figure holds with every core busy. That is not measured.

| Use | Engine steps needed | What the engine supplies at slice 9 | The limit |
|---|---|---|---|
| Search with the network, at the reference scale (20,480 rollouts to depth 4) | 41,000 to 82,000 per move | 3.8 M in a 10 s move on eight cores, 46 to 92 times the need | The GPU |
| Self-play training, at the reference scale (100 M games in a week) | About 13,000 per second, at 78 steps per game | 47,000 per second on one core, 3.6 times the need | The GPU |
| Search with no network (the cheap baseline) | As many as there are | 3.8 M per 10 s move: 376,000 rollouts of ten steps, or 94,000 playouts to the end of the game | The engine |

- **Time per move.** Showdown's ladder timer (`server/room-battle.ts` at the
  pin) gives a 150 s bank and adds 10 s per turn, up to 150 s. That sustains
  about 10 s per decision, or 13 to 17 s if the bank is spent evenly over a
  game of 20 to 50 turns.
- **Search with the network.** The reference search takes about a second of
  one core. Its network evaluations are what took Jaxcalibur "a few seconds
  on a GPU".
- **Training.** The engine alone could play 100 M games in under six hours on
  eight cores. Jaxcalibur took a week on an H100 because the network was the
  limit, and this project's card is slower. If it sustains a quarter of that
  rate, the same run takes four weeks and uses 7% of one core for simulation.
- **Search with no network** is the one use the speed pass helps directly: the
  estimate was 1.5 to 1.8 times more rollouts per move, and the pass measured 2.1
  times (2.4 with LLVM).

The engine becomes the limit in three cases, none of them the candidate
method on this hardware:

- Search inside training. At 800 simulations per move, 100 M games need about
  300 days of eight cores, and the network evaluations are out of reach of one
  card long before that.
- Rented GPU capacity. Eight cores can feed about 30 times Jaxcalibur's
  training rate, so the engine binds at around 30 H100s.
- A change of method to rollout-heavy search with no network.

Not known:

- The GPU's throughput, which sets the real budget. Whether PyTorch or JAX
  runs on this card at all is unverified ([research.md](research.md), "Not
  verified"). Measuring batched inference for a transformer of about 8.5 M
  parameters is the first thing to do on the bot side.
- Game length under trained play. The 78 steps per game are from random play
  and are probably too many.
- The costs around the engine: building the network's input for each
  decision, constructing sampled worlds, hashing states.
- How many games OU needs. Ten times Random Battles' count still leaves the
  engine with room.

(What slice 10 cost in steps/s is now known: about 14% against slice 9.)

What this means for the speed pass, recommended by the lead and agreed by the
owner on 2026-11-28 (decision 5 of the plan below): do the compiler upgrade
and phase 1, which are cheap; treat phases 2 and 4 as optional; do not start
phase 5 for the bot's sake.

**Plan for the speed pass** (drafted by the lead and approved by the owner on
2026-11-28; done 2026-11-29). The plan is kept as written, with each phase's
outcome in the table below and the measurements in the benchmark log, "The
speed pass".

*Outcome.* Phases 0, 0b and 1 were done, and so was the first step of the
optional phase 2, under the owner's leave (2026-11-29) to finish the pass
autonomously and to take up the optional phases if measurement favoured them. 1d (the sort over an `ST`
array) and phase 2's second step (stored per-prefix masks) were measured and
dropped. Against `v0.1.0.0` on the frozen set: 2.1 times the steps/s natively
and 2.4 times with the opt-in LLVM build, against the estimate of 1.25 to 1.45
times for the planned phases. Draws and state are unchanged.

The gains below are the lead's estimates from first profiles at
the top of slice 9 (by symbol, by source line and of allocation, taken on
`banana` on 2026-11-28), one spike, and a research round on high-performance
Haskell. Phase 0 measures again, properly, at the top of slice 10. The
implementers' brief is [speed-pass-brief.md](speed-pass-brief.md). The
profiles, the spike and the three research reports are in
`local/research/speed/`.

*The reference.* pikapro is a Rust engine with the same parity contract
(`local/research/pikapro/REPORT.md`). It publishes about 9,780 Gen 9 singles
battles/s on one Apple M4 Pro core and 1.58 M instructions per gen9ou battle.
Those are its own figures; when this was written the clone here had never been
built. It has since been measured on `banana` (`local/research/pikapro-bench/`,
and "Known gaps in slice 0" above). The report put
it at 7 to 10 times this engine per core per step at slice 6, after a hardware
normalisation it marks unverified. Throughput on slice 6 teams has since fallen
from 89,800 to 55,000 steps/s, so by the same estimate the gap is about 11 to
16 times at slice 9, and slice 10 adds to it.

*What to expect.* Matching pikapro is not the goal. It mutates an 8 kB flat
state in place, allocates nothing per step and gains 14 to 39% from
profile-guided optimisation, which GHC does not have. This engine allocated 80
to 85 kB per step at slice 6c and allocates 151 kB at slice 9.

| | Against main at the top of slice 9 | Depends on |
|---|---|---|
| Planned | 1.25 to 1.45 times: 59,000 to 68,000 steps/s on slice 9j teams, before slice 10's cost | The compiler and phase 1. Of this, 1.11 is measured |
| With the optional phases | 1.5 to 1.8 times: 70,000 to 86,000 steps/s | Phases 2 and 4, not scheduled |
| Not planned | 4 to 5 times was the earlier aim; nothing measured supports it | Phase 5 |
| pikapro | 11 to 16 times or more | Not planned |

The first draft of this plan committed to 2 times. The playout budget above
replaced that: the candidate bot method cannot use the extra speed on this
hardware, so the owner scoped the pass to its cheap parts (decision 5).

*Where the time goes* (slice 9j teams, main `2ddc128`, one P-core): 230,000
instructions and 151 kB per decision step, 17.9 M instructions per battle
against pikapro's published 1.58 M. There are 65 event points and 8 handler
runs per step.

- No function dominates. The `eventHeard` scan is about 14% of the time and
  handler collection about 13%; `Text` comparisons about 2.5%; sorting 1.4%.
- Of the bytes allocated, 43% are thunks (two thirds of them never entered),
  27% function closures and 31% data. Copying the state is therefore not the
  main cost.
- Half of all allocation is in two functions: `runEventFullMove` allocates
  about 825 bytes per event point whether or not anything listens, and
  `runNative` about 3,100 bytes per handler run before it picks a branch.
- The first of those is the state monad's arity: GHC cannot see that the
  chance monad's lambda is applied once, so it allocates a closure where work
  sits between two binds. Marking `Sample`'s lambdas `oneShot` (ten lines,
  not merged) measured 8.3% more steps/s and 16% less allocation.
- GHC 9.10.3 in place of 9.4.8, with no source change, measured 7 to 9% more
  steps/s and 18% less allocation, and the fast tier passes on it. The two
  gains overlap: on 9.10.3 the `oneShot` patch adds 2.5 to 4%, and both
  together are 11 to 12%.

*What is already done.* Part of the report's first technique is in the engine:
the battle-wide test of whether anything listens to an event (`eventHeard`),
the mask per prefix, and the sort shortcuts for up to two handlers. What is
left of it is memoising that test, which today rescans the status, every
volatile, the ability, the item, the slot, both sides and the field at each
event point, and running a lone handler without a sort.

*What the research round found* (2026-11-28; reports under
`local/research/speed/hs-monad`, `hs-alloc` and `hs-practice`):

- The one-shot change is what GHC does for its own state monads, and
  `transformers` has no such variant. It cannot change what a program
  computes. Its hazard is redoing work when one action value is run more than
  once, which a standalone probe reproduced for a one-shot `Eng`.
- GHC 9.4.8 can leave a function unspecialised under this build's flags (GHC
  issue 21286, fixed in 9.6.1). The allocation profile shows four engine
  functions affected, of which only `checkWin` is hot; the cost today is
  under 1% of allocation.
- GHC moves a `let` into a `case` branch only when one branch alone uses it,
  which is why `runNative` allocates its shared helpers on every call.
  Top-level helpers with explicit arguments avoid it.
- No published measurement shows a large gain for code like this from a newer
  GHC, the LLVM back end or a runtime flag: a few percent each at most.
- Haskell interpreters and virtual machines that published performance work
  ended with mutable unboxed state inside `ST` or `IO` and fixed laziness and
  closures first. Haskell chess engines keep an immutable position and copy
  it. Nobody has published a flat state copied per step under search in
  Haskell, so phase 5 remains an extrapolation.
- Careful authors report about 2 times C for branchy Haskell with mutable
  unboxed state. For this engine that suggests an end point of 2 to 4 times
  pikapro's cost, against about 11 times today. That is an inference from
  other workloads, not a measurement.
- A later reading (2026-11-29, `local/research/speed/hs-blog-0xd34df00d`) of
  one author's measured write-ups, all on GHC 8.6 to 9.8.2 and on loops over
  bytes and arrays, changed no decision. It gave the specialisation audit a
  way to see why a function was not inlined, and added one build experiment:
  making the specialisations in `Engine.Dispatch`, where the functions are
  defined, in place of the use site in `Engine.Turn`.

*Phases.* One PR per phase, or per item of phase 1. Phases 0, 0b and 1 are
planned. Phases 2 and 4 are written up in the brief and not scheduled; phase 3
and phase 5 are not planned (decision 5).

| Phase | Status | Work | Kind of change | Estimate for the phase alone |
|---|---|---|---|---|
| 0. Measure | Done: #71 (harness, frozen set, `docs/profiling.md`), #76 (opt-in LLVM build) | Below. No change to engine behaviour | Benchmark and tools | |
| 0b. GHC 9.10.3 | Done first: #70 | Owner's decision, 2026-11-28. The toolchain moves from 9.4.8 before anything else, and the profiles are taken again on it | Toolchain | 1.07 to 1.09 times, measured |
| 1. Cheap wins | Done: #72, #73, #74, #75; 1d dropped | Below | Fits the current design | 1.03 times measured on 9.10.3 for part of the first item; 1.15 to 1.35 times for all of it |
| 2. Stored event masks | Step 1 done: #77 (-19% instructions); step 2 (per prefix) dropped | Each Pokémon, side and the field stores the mask of events its effects listen to, kept up to date where effects are added and removed | State layout | Up to 1.15 times |
| 3. Volatile bitset | Not planned | A presence bitset beside the ordered volatile list, so a membership test is one bit test | State layout | Not measured |
| 4. Handler lookup and collection | Optional, not started (#75 made collection allocation-free) | One pass per Pokémon instead of one per prefix, and no list walk to find a handler. Compiling rules at load is an option, to be weighed against the polymorphic monad | Localised redesign | About 1.08 times |
| 5. State representation | Not planned | A flat or mutable state inside one step. Copying the state is not the main cost today, and the bot does not need the speed | Deep rewrite | Not estimated |

Phase 0, measurement:

- **Benchmark harness.** A fixed-work mode (a set number of battles from a fixed
  seed), so that `perf stat` gives exact instructions per step, with start-up
  counted apart. Allocation per step and the GC share. A frozen team set that
  uses the engine's full coverage, drawn from the campaign's corpus.
- **Profile.** Instructions by function and allocation by closure. A census
  of event points (how many run per step and how many have zero, one, or two
  or more handlers) sizes phases 2 and 4 and waits for them.
- **Specialisation audit.** Whether `Engine.Dispatch` (5,098 lines, two
  `INLINABLE` pragmas, no `SPECIALIZE`) runs through `MonadChance` dictionaries
  anywhere on the hot path.
- **pikapro on the workstation.** Build it and count its instructions per
  decision step on gen9ou, so that the reference is a figure from the same
  machine and per step, not per battle. Done: on slice 9j teams pikapro runs 21,100
  instructions per step against this engine's 230,000 at slice 9, 10.9 times
  fewer (`local/research/pikapro-bench/`).
- **Scaling across cores.** Eight pinned playout processes at once. At this
  allocation rate the per-core figure may fall when every core runs, and search
  will use every core.
- **Build experiments**, measured and not adopted without a gain of 3%: a
  short list of optimisation flags, the nursery size, a GHC later than
  9.10.3, and `-fllvm` last (it needs an LLVM older than the workstation's,
  or GHC 9.14.2). Done: GHC 9.10.3 accepts LLVM 22 with a warning, and
  `-fllvm` became the opt-in `llvm` flag (#76); nothing else reached 3%.

Phase 1, cheap wins, largest first:

- **One-shot chance monads** (decided): `oneShot` on `Sample` and `Replay`,
  applied through a pattern synonym so that no instance can miss it.
- **One-shot `Eng`** (an experiment): the engine's own newtype in place of
  `StateT`, in the `Engine.Monad` module that section 9 of
  [architecture.md](architecture.md) designed. That section's experiment kept
  `StateT` over two other candidates; neither used `oneShot`. It is kept only
  if it beats the item above beyond noise, after an audit for actions that
  are run more than once. The chance monad stays a parameter.
- **The dispatcher's entry allocation.** `runNative` allocates nothing before
  it picks its branch; an event point that nobody listens to allocates
  nothing. Strictness is added at named sites, not by turning `Strict` on for
  a module.
- `INLINABLE` on the functions the specialisation audit finds.
- Text off the hot path (about 2.5% of the time): ability, item and condition
  ids resolved once into the dex, and a move's index on its dex record in
  place of about ten `Map Text Int` lookups per move.
- `endTurn` (2.8%) rebuilds each active Pokémon's move slots and attacker list
  every turn whether or not they change.
- The speed sort for three or more handlers works on lists with `!!` and
  rebuilds the list at each swap (sorting is 1.4% in all).
- `step` and `legalChoices` (about 2%).

*Gates for every phase.* The long tier passes with the same draw counts. The
benchmark is run interleaved against the base on a pinned workstation core,
three rounds, with instructions per step beside steps/s. A phase that stores
derived data adds a hedgehog property that the stored value equals the
recomputed one.

*Decisions* (owner, 2026-11-28):

1. Derived fields in the battle state are allowed for phases 2 and 3. Each
   comes with the property above and a debug build that checks it at every
   event point.
2. Dense move ids are reopened only as an index on the dex's move record, not
   in the battle state.
3. The chance monad stays a parameter through phase 4. Phase 5 is where it
   meets in-place mutation; the fallback of section 9 of
   [architecture.md](architecture.md) (a fused monad and prefix replay) is
   decided then.
4. No draws are skipped. That stays a separate, labelled mode outside this
   pass.
5. The pass is scoped by the playout budget. Phases 0, 0b and 1 are planned.
   Phases 2 and 4 are optional: they stay written up in the brief and start
   only on the owner's word. The case the lead expects to raise them is a
   use the engine limits, of which search with no network is the known one.
   Phase 5 is not started for the bot's sake. Decisions 1 and 3 apply to the
   optional phases if they are taken up.

*Order.* The pass follows slice 10 and the campaign: the campaign's corpus is
the safety net for rewriting `Engine.Dispatch` and supplies the benchmark
teams. Two parts of phase 0 depend on neither and can start earlier, the
harness changes (`bench/Main.hs` only) and the pikapro measurement.

Alongside:

- **Monthly whitelist refresh.** Regenerate the whitelist when each month's
  stats appear and rerun `whitelist-report`. With scope now the whole Gen 9
  dex the whitelist no longer gates teams; the report shows whether newly
  popular entries are covered.
- **Scenario generation from rules.** For each rule, generate battles that
  exercise it with each random outcome forced both ways, and report coverage
  per rule.
- **Trace size.** Done 2026-11-27: trace format v2 (`docs/oracle-testing.md`).
  The 15,600 battles went from 11 GB of JSON to 163 MB packed, and the long
  tier on banana from 77 s to 31 s. On one thread, slice 7f's parity run went
  from 54 s to 19 s; what remains is mostly the engine.
- **Benchmark tracking.** Record throughput at each slice so slowdowns are
  measured when they appear.
- **Retire the legacy simulator.** Done 2026-11-27: `src/Pokemon/`,
  `src/MyLib.hs`, `app/`, its data files under `data/` and the `poke-sim`
  executable are removed. They remain in git history.

## Later: the bot

Not started, and not to be started before the simulator is correct. The
reasoning and sources are in [research.md](research.md).

1. **Open-team search.** Both teams visible; regret matching at each turn; a
   hand-written evaluation. A playable baseline that needs no training.
2. **Belief model.** A prior over opponent sets from usage statistics, updated
   from what the battle reveals.
3. **Self-play policy.** Regularised policy-gradient self-play, sized to one
   workstation.
4. **Test-time search** over worlds sampled from the belief model.
5. **Evaluation** against existing bots, and on the Showdown ladder under its
   bot registration policy.

## Open questions

- How fast the Haskell engine is after the speed pass: answered. About 1,470
  battles/s on one workstation core native and 1,710 with LLVM (frozen set), and
  about 9,000 and 10,400 over eight processes (benchmark log).
- How much of the mechanics list the rule vocabulary covers before escape
  hatches dominate.
- Whether the reduced-scale training budget is enough for a policy worth
  searching on top of.
- How long Gen 9 OU remains the current metagame.
