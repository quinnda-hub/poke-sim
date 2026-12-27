# Changelog

Revision history for poke-sim, newest first. Each release is a git tag (`vA.B.C.D`,
following the [Haskell PVP](https://pvp.haskell.org/)); within a release, each entry
is a slice of the engine, merged into main by pull request. Every slice
passes the long test tier, which replays every recorded Showdown battle with
identical draws and state. PR numbers are those of
[quinnda-hub/poke-sim](https://github.com/quinnda-hub/poke-sim). Design notes for
each slice are in [docs/handlers.md](docs/handlers.md).

## Unreleased

### A battle as one player can suppose it

`supposeTeam` (`Engine`, no change to the C ABI) gives a battle with the sets of one side replaced, which can be played on. The damage batch's replaced sets keep everything else of the battle, and so some of
what only the real sets explain; here that is worked out again from the supposed ones for the side's active Pokemon: the lock of a Choice item (into the move it used last since it came in), the disabled moves, the trapping,
the speed, and the volatiles that no line of the log shows; at a move request also what the supposed sets do to the other side (Magnet Pull, Imprison) and what its request says of it. A team of another size than the side gives
`Nothing`. At a switch request in the middle of a turn the move that the other side has chosen and not made yet is not known in the supposed battle: `queuedMoves` lists those that it may be, from the battle at the turn's start (supposed
too) and what the player chose there, and `queueMove` puts one in, with what the move prepares (the hit that Counter remembers, the charge of Focus Punch); `queuedMove` says which one waits, and `step` refuses (`MissingChoice`) to play on while it is not known, in a battle built from a description too; `setTurnsLeft` sets how long a weather, a terrain, a screen or a binding move lasts, which the item of the Pokemon that set it decided. Properties: with the sets that a side really has the battle
stays as it is; the moves that may be waiting are those that the priorities at the turn's start allow, among them the one that was chosen, which put back gives the battle again, and every other that waits when the turn is played with it; what comes out does not depend on the items, abilities, Tera types and queued move that the side really has; and a battle supposed with some sets is the battle that was played with them.

### The battle snapshot

A new public module `Engine.Snapshot` and C ABI 7: a flat, versioned, read-only image of a battle as 1,552 int32 words (`snapshot`, `writeSnapshot`: the header, then each side's fields and six Pokemon blocks, with the engine's own ids), and the static dex tables that its ids index (`dexTables`: counts, species, moves with flag bits, the type chart, items, abilities; `dexName`: the `toID` name of an entry). The C functions are `ps_snapshot_words`, `ps_battle_snapshot`, `ps_dex_table` and `ps_dex_name`; the layout is `include/pokesim_snapshot.h`, described in `docs/ffi.md` (*The snapshot*), and Python has `Battle.snapshot()`, `Dex.table(kind)` and `Dex.name(kind, id)`. Nothing in the engine changes: a snapshot reads the battle and draws nothing. `bench/Snapshot.hs` times the writer. Properties check every word at the decision points of random playouts and of battles built from a view, against the requests the players are sent.

### Fixes

- A description of a battle (`buildBattle`, `ps_battle_from_view`) whose volatile points at a Pokemon, a side or a move that is not there (a `partiallytrapped` of a Pokemon outside the foe's team) is refused with the reason. It was built before, and playing it on crashed.

The damage batch's replaced sets (`as_p1`, `as_p2`) no longer bring a Pokemon that has lost HP to full HP. The HP kept as the same fraction of the new maximum was rounded up, so a Pokemon one HP below full whose replacement set has a lower maximum answered at full HP, and Multiscale, Shadow Shield, Tera Shell, Sturdy, Focus Sash and the other checks of a full HP applied to a state the battle does not have. A Pokemon below full now stays below the new maximum (at least 1 while alive); one at full stays at full. The property that compares replaced spreads with Pokemon built fresh states the new rounding. No C ABI change.

The damage query of a charge move (Electro Shot) now runs the `AfterMove` events of the charge turn, as a real use does, before it reads the second turn's hit: a user that had used Charge was
answered with the hit doubled by a Charge that the charge turn had already ended. A hedgehog property checks the query against the real hit from that state. The playout checks of every step no
longer ask a revived member that a drag brought in during the step (Dragon Tail, Roar, ...) to be statusless or alive: its own Flame Orb or Toxic Orb acts at the Residual
and hazards act on entry, as on Showdown, and a revived member left on the bench keeps the full check; a second property drives a battle down that path.

The damage batch's replaced sets (`as_p1`, `as_p2`) now start a new Booster Energy on an active Pokemon that is alive (issue #115): the replaced Pokemon had a fresh, unstarted item state, so a guessed set that newly held the item did not activate it when a Neutralizing Gas holder left or the weather or terrain ended, as the same Pokemon built from a description does since issue #113 (PR #116). The state is set by the one function that the build's default uses (`startedItem`); no start event runs, an unchanged item keeps its state, and a benched Pokemon's new item stays unstarted. A hedgehog property compares the replaced battle's item state and the batch's answers with the battle described with the new items, over Neutralizing Gas holders against Protosynthesis and Quark Drive holders, with a coverage statement for a cell that answers differently when the holder has not started it.

A battle built from a view no longer loses state that changes a damage answer (issue #113). An active Pokemon holding Booster Energy now has the item started by default, as Showdown's switch-in Start leaves it (it was unset, and
the item then did not activate when a Neutralizing Gas holder left or the weather or terrain ended); `item_state` has a named key `started` for it (`started: false` for a holder whose item a failed Trick or Switcheroo took and put back, which clears the state: it never uses the item until it comes in again).
The durations are listed with the keys that change an answer at a request in the middle of a turn (`residual_pending`): the Residual still to run counts them down (a weather with one turn left is gone in the turn read after it, and
Echoed Voice's duration is 2 after a use that turn, where a second use does not raise the multiplier), which the defaults do not say; the docs said a duration could always be left out. The `move` of Encore and of a Choice lock is listed too (the default, the last move, is Struggle's once the Pokemon has run out of PP), and a Locked move's `true_duration` (it decides whether a locked user's charge-move cell is unsupported or a stand-in row, and its default is a best guess). The guard property now keeps these keys, and the durations for such a description. The `move` of a Metronome volatile now takes `struggle` as the engine keeps it (-2) instead of Struggle's dex index, which made a described Struggle read as another move to the Metronome item's count (a raw `b` equal to Struggle's dex index is read as Struggle there too). `docs/ffi.md` lists the key and the defaults; no C ABI change, and every description accepted before is still accepted.

### Playing a view forward

`ps_battle_from_view_seeded` (ABI version 6; Python `Battle.from_view(dex, spec, seed=...)`) builds the same battle as `ps_battle_from_view` from the same description and seeds its generator as `ps_battle_new` does, and the
handle steps, forks and reseeds as any battle's. The read-only call is unchanged. The seeded call refuses `move_pending` (the move that the request leaves queued is not in the description, so the queue holds a stand-in
that must not run) with `PS_ERR_PARSE`; a request in the middle of a turn with `residual_pending` and none pending, and the replacement request after a faint, step through the engine's own queue. The build now derives
what stepping reads of a Pokemon's history and the description does not carry: `lastMoveUsed` and its type from `last_move`, `activeMoveActions` (Fake Out, First Impression), `ateBerry` from a Belch
that is not disabled, the used slot of the last move (Last Resort), `faintQueued`, `heroMessageDisplayed` and `formeRegression` for the formes that set it; what it cannot derive is listed in `docs/ffi.md` ("Playing a view forward") with the Showdown
source of each. `steppableRefusal` (`Engine`) says whether a description is refused. Two properties play generated battles built from descriptions to their ends and compare the first step with the real battle's.

### Mid-turn switch requests in a battle from a view

`parseView` and `buildBattle` (`Engine`; `Engine.World`) also describe a switch request in the middle of a turn: a pivot's (U-turn, Volt Switch, Flip Turn, Parting Shot, Teleport, Baton Pass,
Chilly Reception, Shed Tail), an Eject Button's, Eject Pack's, Revival Blessing's (Emergency Exit's and Wimp Out's would be `forced` too: the engine does not implement them yet). The new keys are optional and absent means what it meant before (JSON version stays 1), with one exception: a `revivalblessing` slot condition at a switch request with no `switch_flag` is refused now, since Showdown cannot produce it: a side's `switch_flag` (`forced`, `move` with `switch_move`, or `revive`) is the switch flag of its living active Pokemon,
`move_pending` says its move of the turn is still to run (the engine queues a stand-in move action that is never run), and the top level's `residual_pending` says the turn's residual is. A
description Showdown cannot produce (a flag on a fainted Pokemon, a `move_pending` or `residual_pending` with no flagged side, a pending move without the residual, a flag that needs a bench
Pokemon on a side that has none, Revival Blessing without its slot condition or a fainted teammate, two flags that moves set) is refused with the reason. `damageBatch` of the built battle reads
the same turn and the same next turn as the real battle's (`docs/ffi.md`). `residual_pending`, `move_pending` and the flags a move sets are refused at turn 0. `bLastSuccessfulMoveThisTurn` is always -1 in a built battle (a limit, which nothing in the engine can reach in a request). A fainted active Pokemon is asked for only when nothing is queued behind the request, as Showdown's `checkFainted` does, and a switch request at turn 0 is accepted. No C ABI change. The `world-snapshot` suite builds every
switch request of the corpus, the mid-turn ones included (the flags and the queue from the engine's battle replayed from the trace, checked against the snapshot first), compares each with
Showdown's recorded state and legal choices, and a hedgehog property compares the damage batch with the real battle's for generated battles.

### A battle from a view

`parseView` and `buildBattle` (`Engine`; `Engine.World`) build a `Battle` at a move decision point, or at the replacement switch request after a faint, from a description (JSON, version 1) that a
client which holds one side's view of a battle fills: both sides' sets (its own real ones; for the other side, sets it supplies, such as guesses) and the public state as a Showdown client
reads it (turn, field, conditions, HP exact or as a fraction, status, forme, item and ability as known, boosts and volatiles, move PP, what the active Pokemon were last hit by). Nothing is
drawn: the build runs under a chance monad that allows no draw, and the stats, the cached speeds, the effect orders and the heard caches are derived, not taken. The built battle answers
`damageBatch` and the other reads as the original would wherever the description carries what the answer depends on; a description that cannot be taken (an unknown id or key, a
transformed Pokemon, a Pokemon under Illusion, a fainted active Pokemon at a move request) is refused with the reason. The C ABI gains `ps_battle_from_view` and `PS_ERR_READ_ONLY`
(`PS_ABI_VERSION` is 5): such a handle refuses to step, and so does its fork. Python gains `Battle.from_view`. Verification: a hedgehog property (round trip against the original battle) and a
`world-snapshot` test suite that compares built battles with Showdown's recorded state at every decision point of the traces, with the parity test's own comparison (`docs/ffi.md`, "A battle from a view").
The states a description leaves out take what the engine's own start of that state leaves (Spikes' first layer, Echoed Voice's multiplier, Supreme Overlord's count of fallen allies, Slow Start's counter, ...), and a guard property checks that every key of every state but the ones the documents list as changing a damage answer can be left out. `Engine.Dispatch` and `Engine.Team` gain exports only.

### The damage batch

`damageBatch` (`Engine`; `Engine.DamageQuery`) answers many damage questions at once: each a move of one side's Pokemon against a Pokemon of the other, both named by their
team index, on the field or not, for the highest and the lowest roll, valid at every request but the end of the battle, and with either side's sets optionally replaced (nature,
EVs, IVs, level, ability, item, Tera type, moves; what the battle has made public stays). A Pokemon that is not on the field comes in by the engine's own switch on a copy,
under a chance monad that allows no draw, so a foe's Intimidate, a weather setter or a hazard counts; a switch that would draw leaves the Pokemon placed in the active slots with
no event run, and the row says so (`PS_DAMAGE_OK_STANDIN`). The C ABI gains `ps_damage_batch` and `PS_DAMAGE_OK_STANDIN` (`PS_ABI_VERSION` is 4), Python `Battle.damage_batch`
over numpy arrays without copies. `Engine.Turn` gains exports only. Properties check the cells against a real switch followed by the foe's move, against the damage range and against
a battle built from the replacement teams (`docs/ffi.md`, "The damage batch"); `bench:damage` has a `batch` mode (`docs/profiling.md`).

### The protocol parser export

`parseMsg` is exported through the C ABI and Python, so that a program can turn Showdown's text lines (a live battle stream, a saved log) into the typed messages the
engine's own log gives. The C ABI gains `ps_parser_new`, `ps_parser_feed`, `ps_parser_fork` and `ps_parser_free` (`PS_ABI_VERSION` is 3), Python `pokesim.Parser`, and
`Engine` exports `mkSideRoster` (the roster of one side whose team is known, which `mkRoster` now builds both sides from). A side's team is given or learned from the log; a feed is
all or nothing (`docs/ffi.md`, "The protocol parser").

### Damage query

`damageQuery` (`Engine`; `Engine.DamageQuery`) answers what a move slot of a player's active Pokemon would deal to the foe's at a decision point, for all 16
values of the damage roll with and without a critical hit, with no draw and no change to the battle: the engine's own `getDamage` on a copy, under a chance monad that
answers only the crit and roll draws, so a move whose path draws anything else (Present, Fickle Beam) is `DamageUnsupported`. The C ABI gains `ps_damage` and the
`PS_DAMAGE_*` statuses, Python `Battle.damage`. `Engine.Turn.useMoveInner`'s `ModifyType` and `ModifyMove` steps moved into `prepareMoveInUse`, which the query shares; nothing
else in the turn loop changed. A property checks the answer against a real hit with the same crit and roll draws (`docs/ffi.md`, "The damage query").

### Per-player view: integration

The view slice (#83 to #90) gave `Engine` the typed lines of each player's channel (`Msg`, `renderMsg`, `parseMsg`,
`projectChannel`, `canonicalMsg`), the log effect (`MonadLog`, `Logged`, `runLogged`) and the request each player is sent
(`requestView`, `offeredChoices`, `renderRequest`, `renderChoiceError`, and the `ChoiceRejected` outcome of `step` for an offered
choice that Showdown refuses). This integration lane checks all of it on every line: the parity test compares every line of
every channel of every trace with a log, whatever its kind (the list of kinds the lanes claimed one by one is gone), and a
long-tier check requires the logged traces' teams to cover every move, species, ability and item the engine accepts. The new set
`viewz` (10,000 battles, `gen-viewz.js`) does that alone and adds the pairs no set held: the `cantusetwice` hint, Pickup, Hyperspace
Fury, Shaymin-Sky's thaw and Dancer on a recharge turn. The corpus is now 92,370 traces, 7,775,638 decision points and
14,732,155 draws in the long tier, 16,301 traces with logs.

Three engine differences found on the way, fixed: Instruct on a Pokemon whose last move is Counter, Mirror Coat or a
priority-charge move queues the move's callback and not the move (also on main); Natural Cure's switch-out with no status
clears nothing; and the recharge placeholder move is named `recharge` in `cant nopp` and `|move|` lines. The plain `Sample`
benchmark of the stack's top is +0.09% instructions and -1.92% allocation against main at `12a5cb3`; `Logged Sample` is +4.3%
and +7.1%.

### C ABI v0 and Python bindings

`libpokesim.so` (`foreign-library pokesim`, over the public `poke-sim:ffi` library, whose `PokeSim.FFI` is the API as plain Haskell
functions) and the Python package `python/pokesim` (cffi in ABI mode). Create, step, fork, reseed and batch battles; a fixed action space
of 14 (`Move 1..4`, `MoveTera 1..4`, `Switch 1..6`) with two masks, what the player's request offers and what the engine accepts; a step
that the request offers but Showdown rejects returns `PS_REJECTED_P1` or `PS_REJECTED_P2`; per-handle logging, with the player's
channel as Showdown's text and as a generic binary encoding of `Msg` derived with `GHC.Generics`, described by `ps_msg_schema`; the
request as Showdown's JSON. The only engine-side change is `deriving Generic` on `Msg` and the types it uses. Engine behaviour and
the plain `Sample` benchmark are unchanged. See [docs/ffi.md](docs/ffi.md).

### Public API boundary (version 0.2.0.0)

Only `Engine` is the public library now. Every other module (`Engine.Chance`, `Engine.Choice`, `Engine.Damage`,
`Engine.Dex`, `Engine.Dispatch`, `Engine.Effects`, `Engine.Event`, `Engine.Format`, `Engine.Heard`,
`Engine.Modifier`, `Engine.Monad`, `Engine.Queue`, `Engine.Rule`, `Engine.State`, `Engine.Stats`, `Engine.Team`,
`Engine.Turn`) moved to the private sublibrary `poke-sim:internal`, with the same names and source in `src/`; the
package's tests, benchmark and tools depend on it. `Engine` moved to `api/` and gained `Sample` (abstract) and
`runSample`. Engine behaviour is unchanged: the long tier replays the same 6,415,206 decision points and 12,180,179
draws.

### Speed pass (2026-11-29)

Exact optimisation: the long tier replays all 75,669 traces with the same
6,415,206 decision points and 12,180,179 draws. On the frozen benchmark set
(`banana`, one core) steps/s go from 47,800 to 99,800 native and 116,100 with the
opt-in LLVM build, and instructions per step from 226,900 to 125,448 (108,364
with LLVM). Figures are in docs/roadmap.md, "Benchmark log".

- #70 GHC 9.10.3 (`with-compiler` in cabal.project).
- #71 Benchmark fixed-work mode (`POKESIM_BENCH_BATTLES`, `POKESIM_BENCH_TEAMS`),
  allocation output, profiling recipes (docs/profiling.md).
- #72 Effect, move and type names resolved to ids once, at dex load.
- #73 One-shot chance monads and a one-shot engine monad (`Engine.Monad`).
- #74 End-of-turn rebuilds skipped when nothing changes; small list costs.
- #75 The dispatcher's unheard path, allocation-free collection and handler runs.
- #76 Opt-in LLVM build: `cabal build -f llvm`.
- #77 Stored event masks on each Pokémon, side and the field (`Engine.Heard`),
  checked by a property and by the `checkmemo` debug flag.

### Recorder

- #69 The recorder refuses teams over 510 EVs.

## 0.1.0.0 (2026-11-29): Gen 9 singles parity

The first tagged release, `v0.1.0.0`. The engine accepts everything legal in Gen 9
singles (912 species, 688 moves, 274 abilities and 250 items, Ubers and OU bans
included) and replays 75,669 recorded battles of Pokémon Showdown 0.11.11
(commit `c7fa6f1`, format `gen9ou`) with identical draws, in the same order, and
identical state at every decision point: 6,415,206 decision points and
12,180,179 draws. One inexactness is recorded: a Metal Burst or Comeuppance hit
into a Substitute can leave it at a fractional HP in Showdown, which neither the
trace format nor the engine holds. The interface is a 0.x one: the bot will
likely change it. It contains every entry below, from slice 0 on.

### Random-team campaign: Gen 9 singles parity declared (2026-11-29)

- #67 Random-team campaign: 20,000 battles from random legal teams across the
  whole dex, each side's team drawn from whole-dex random sets that pass
  Showdown's `[Gen 9] Anything Goes` validator (event-only species built from
  their events), Showdown's Gen 9 Random Battle teams or its Battle Factory
  teams (`tools/oracle/gen-campaign.js`). No engine divergence. Fixed two gaps
  in reading teams: a set with no nature is neutral and the other optional set
  fields take Showdown's defaults (a new property checks it), and the cosmetic
  formes Showdown builds on request are exported to `data/gen9` (16 legal ones,
  so the engine accepts 912 species). The long tier checks 75,669 battles,
  6,415,206 decision points and 12,180,179 draws.

### Slice 10: the rest of Gen 9 singles (2026-11-28 to 2026-11-29)

Everything legal in Showdown's Gen 9 dex that slice 9 left out (20 species, 213
abilities, 170 items and 178 moves at the end of slice 9; 37 of those abilities
have no legal Gen 9 holder and stay rejected). A base and twelve phases (10a to
10k, 10x) were built in parallel and stacked, then the integration phase 10z
added Baton Pass, Shed Tail, Dancer, Block, Jaw Lock, Splash, Present, Round and
Metronome (with the four Unobtainable moves it can call) and found and fixed
sixteen engine divergences. The 14 new sets hold 18,469 traces; the long tier
checks 55,669 battles, 5,057,427 decision points and 9,514,459 draws. The
engine accepts 896 species, 688 moves, 274 abilities and 250 items.

- #65 Slice 10 codex fixes: Enigma Berry, Ice Face, Toxic Thread, Transform (400 battles).
- #63 Slice 10z: Baton Pass, Shed Tail, Dancer, Metronome, the combined set (3,000 battles), docs.
- #62 Slice 10x: Transform, Imposter, Illusion, Revival Blessing, Imprison, Copycat.
- #61 Slice 10k: one-off move bodies, second half.
- #60 Slice 10j: one-off move bodies, first half.
- #59 Slice 10i: formes with stats, boost, faint and switch-in abilities.
- #58 Slice 10h: type, ability, stat and move-slot rewrites.
- #57 Slice 10g: trapping, side guards, rooms and weather suppression.
- #56 Slice 10f: charge, two-turn, accuracy, grounding and OHKO moves.
- #55 Slice 10e: move edits, type changers and triggered items.
- #54 Slice 10d: status guards, on-hit reactions, absorbs and residual abilities.
- #53 Slice 10c: berries and eating.
- #52 Slice 10b: items for power, stats and formes, Multitype and the Arceus formes.
- #51 Slice 10a: modifier abilities.
- #50 Slice 10 base: design, state, event points, rule translation, the trace contract.

### Slice 9: the rest of the whitelist (2026-11-28)

Everything on the Gen 9 OU usage whitelist is now accepted: 102 of 102 species,
300 of 300 moves, 85 of 85 abilities, 71 of 71 items and 19 of 19 Tera types. The
long tier then checked 37,200 battles, 3,427,331 decision points and 6,145,760
draws.

- #47 Slice 9j: the combined set (2,500 battles), cross-phase fixes, Fling data.
- #46 Slice 9i: held items.
- #45 Slice 9h: berries and eating.
- #44 Slice 9g: one-off moves.
- #43 Slice 9f: power and damage callbacks.
- #42 Slice 9e: slot conditions.
- #41 Slice 9d: locked and charging moves.
- #40 Slice 9c: volatile moves.
- #39 Slice 9b: sleep, confusion and attraction.
- #38 Slice 9a: formes.
- #37 Slice 9 base: design, locks, trapping, one heal path, per-turn state.

### Slice 8: abilities (2026-11-28)

- #36 Slice 8g: the combined set (2,000 battles), statistical coverage checks.
- #35 Slice 8f: Mold Breaker, Neutralizing Gas, Magic Bounce.
- #34 Slice 8e: the move pipeline (Pressure, Prankster, Libero, Protean, Liquid
  Voice, Infiltrator).
- #33 Slice 8d: on-hit and after-move abilities.
- #32 Slice 8c: immunities and damage guards.
- #31 Slice 8b: damage and stat abilities.
- #30 Slice 8a: stat stages and switch-in abilities.
- #29 Slice 8 base: design, boost and damage paths, the move in use, a 128-event
  mask.

### Infrastructure (2026-11-27 to 2026-11-28)

- #28 Property fix: 0 HP and not fainted is a fault only while the battle goes on.
- #27 Trace format v2: packed lossless traces and a typed parity comparison. The
  corpus went from 11 GB of JSON to 163 MB packed (at 15,600 battles).
- #26 GHC warnings, and `-funbox-small-strict-fields` in the common stanza.
- #25 Retired the legacy simulator.
- #17 Research notes: Jaxcalibur and PokeRus.

### Slice 7: volatile conditions (2026-11-27)

- #24 Slice 7f: the combined set (2,000 battles), and the slice 7 docs.
- #23 Slice 7b: Substitute, the first escape hatch.
- #22 Slice 7c: Encore and Taunt.
- #21 Slice 7e: the Choice items and `choicelock`.
- #20 Slice 7d: Sucker Punch and Thunderclap.
- #19 Slice 7a: the protect family.
- #18 Slice 7 base: design, queue helpers, volatile state in parity.

### Slice 6: switching (2026-11-27)

- #16 Slice 6d: Eject Pack.
- #15 Collect event handlers strictly and skip effects by prefix.
- #14 Slice 6c: switch-out abilities and switching items.
- #13 Slice 6b: moves that force the target out.
- #12 Speed up the engine 2.9x and the parity test 2.7x.
- #11 Slice 6a: moves that switch the user out.

### Slice 5: Terastallization (2026-11-26 to 2026-11-27)

- #10 Slice 5b: the Stellar Tera type.
- #9 Slice 5a: Terastallization without Stellar.

### Slice 4: a move's own handlers (2026-11-26)

- #8 Slice 4d: Knock Off and item removal.
- #7 Slice 4c: removing and moving field state.
- #6 Slice 4b: healing, Roost and the stat overrides.
- #5 Slice 4a: a move's own handlers.

### Slice 3: field state (2026-11-26)

- #4 Hazards, screens, Trick Room, weather and terrain.

### Slices 0 to 2 (2026-11-25)

- #3 Slice 2: the event dispatcher, the first abilities and items.
- #2 Slice 1: the rule vocabulary, stat stages and status conditions.
- #1 Slice 0: the engine core, the Showdown parity test and the usage whitelist.
