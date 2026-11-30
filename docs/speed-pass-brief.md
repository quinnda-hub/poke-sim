# Speed pass: implementer brief

**Status: complete (2026-11-29, PRs #70 to #78).** This brief is kept as a
record and is not rewritten. Work packages 0b, 0 (with the opt-in LLVM build,
0c) and 1 were done, and so was the first step of work package 2 (stored event
masks); 1d and work package 2's second step were measured and dropped. On the
frozen set the engine went from 47,800 to 99,800 steps/s natively and 116,100
with LLVM, with draws and state unchanged. The results are in
[roadmap.md](roadmap.md), "Benchmark log" ("The speed pass"), and each phase's
outcome is in the roadmap's "Plan for the speed pass". Work package 0's
measurement recipes are now in `docs/profiling.md`.

Written by the lead on 2026-11-28 from a read of the engine at main `2ddc128`
(top of slice 9), three first profiles on banana (by symbol, by source line,
and of allocation), one spike, and a research round on high-performance
Haskell. The plan this brief serves is in [roadmap.md](roadmap.md), "Plan for
the speed pass".

The supporting files are not in the repository. They are on banana under
`local/research/speed/`, which is gitignored, and every file named below
without a directory is there:

- the profile outputs (`profile-symbols-2ddc128.txt`,
  `profile-lines-2ddc128.txt`, `ticky-2ddc128.txt`) and the scripts that
  aggregate them (`agg.py`, `lines.py`, `ticky.py`);
- the spike (`oneshot-sample-spike.patch`);
- the three research reports, each with its source excerpts and probe
  programs: `hs-monad/REPORT.md` (the monad and specialisation),
  `hs-alloc/REPORT.md` (allocation, flags, compiler versions, the runtime)
  and `hs-practice/REPORT.md` (comparable projects);
- a later reading (2026-11-29) of one author's measured optimisation
  write-ups, `hs-blog-0xd34df00d/REPORT.md`, with the text of the posts. Its
  figures are from GHC 8.6 to 9.8.2 on tight loops over bytes and arrays, so
  it supplies methods and experiments here, not expectations.

The work starts after slice 10 and the random-team campaign have merged. Slice
10 grows `Engine.Dispatch` from 5,098 to about 8,000 lines, so every line
number here will be stale. Find code by the function names given. The
structures this brief relies on (`eventHeard`, `Handler`, `Eng`, `EvMask`, the
state records) were checked on `slice10x-stacked` on 2026-11-28 and are
unchanged there.

Sections 1 to 4 apply to every work package. Section 5 is the measured
baseline. Sections 6 to 10 are the work packages, one implementer each.

## 1. What this pass is

poke-sim is a Haskell Pokémon battle engine that must match Pokémon Showdown
0.11.11 (`c7fa6f1`, format `gen9ou`) draw for draw: the same random draws in
the same order, and the same state at every decision point. The speed pass
makes it faster and changes nothing else. Every work package ends with the
same draws and the same states as it started with.

The measure is decision steps per second on one core (one `step` resolves a
turn or a forced switch), and beside it instructions per step and bytes
allocated per step, which do not depend on how busy the machine is.

The reference is pikapro, a Rust engine with the same contract
(`local/research/pikapro/REPORT.md`). The owner does not expect to match it.

Scope (owner, 2026-11-28). The roadmap's playout budget shows that the
candidate bot method cannot use more engine speed on this hardware: the GPU
is its limit. So the pass is its cheap parts:

| Work package | Status |
|---|---|
| 0, measurement | Planned, except its event census (item 6), which waits for work package 2. Done: #71, #76 |
| 0b, GHC 9.10.3 | Planned, first. Done: #70 |
| 1, cheap wins | Planned. Done: #72 to #75; 1d dropped |
| 2, stored event masks | Optional: written up below, not scheduled, started only on the owner's word. Step 1 done (#77), step 2 dropped |
| 4, handler lookup and collection | Optional, the same. Not started |
| 3, volatile bits | Not planned |
| 5, state representation | Not planned |

The lead's estimate for the planned packages is 1.25 to 1.45 times main, of
which 1.11 is measured. The optional ones would bring it to 1.5 to 1.8.

## 2. Rules

- **The parity test is the acceptance test.** Do not modify `test/parity`,
  `test/trace`, `tools/trace-pack`, `tools/oracle`, `data/gen9` or any
  recorded trace. If you think one of them is wrong, stop and report it with
  evidence.
- **No draw moves.** `roll` is called with the same ranges in the same order.
  A sort that Showdown performs at an event point with nothing attached still
  happens (it draws on ties). Do not skip a draw because its outcome cannot
  matter.
- **No event point is added, removed or reordered.** The turn loop keeps
  Showdown's structure, function by function.
- **No public interface change:** `newBattle`, `request`, `legalChoices`,
  `step`, `MonadChance` and the exports of `Engine`.
- **The chance monad stays a parameter.** Engine code keeps its
  `MonadChance m =>` types; `Eng m` stays `StateT Battle m`.
- **State:** only the fields a work package below names. The state stays plain
  strict data with no functions, `Text`, `Map` or lazy fields, and derives
  `Eq` and `Show` (`.claude/rules/engine.md`).
- **Keep the Showdown comments.** Each event point and non-obvious step cites
  the Showdown file and lines it mirrors. A rewritten function keeps its
  citations.
- **A number before and after every change** (section 4). A change that does
  not measure faster is dropped, however plausible.
- **No new rule kind, no new escape hatch,** and no change to which mechanic is
  a rule and which is hand-written.

Anything that needs one of these broken goes to the lead with the reason and
the Showdown file and line, and you stop.

## 3. Where things are

Read first: `CLAUDE.md`, `.claude/rules/engine.md`, `docs/architecture.md`
(sections 5 and 9), `local/research/pikapro/REPORT.md`, and the code named in
your work package.

How the engine is put together, from the speed point of view:

- **State** (`Engine.State`): `Battle` holds two `Side`s, a `Field`, the queue
  and a few scalars. A `Side` holds `sMons`, a strict boxed vector of six
  `Mon`. A `Mon` has about 33 strict fields, three `EffectState` records
  (status, ability, item), `monVolatiles` (a strict boxed vector of
  `Volatile id EffectState`, in insertion order) and `monTurn` (the
  rarely-read per-turn fields, kept apart so hot updates copy less).
- **Every update copies.** `modifyMon` rebuilds the `Mon`, the six-element
  vector (`SV.// [(o, m)]`), the `Side` and the `Battle`: about 70 words for
  one changed field. There are about 150 `modify'` sites in `Engine.Dispatch`
  and `Engine.Turn`.
- **The monad:** `Eng m = StateT Battle m` over a chance monad. The benchmark
  runs `Sample` (an unboxed-tuple state monad over SplitMix), the parity test
  runs `Replay`. `Engine.Turn` has `SPECIALIZE` pragmas on `newBattle` and
  `step` for both, with `-fspecialise-aggressively`, and `Engine.Dispatch` and
  `Engine.Queue` expose all unfoldings, so the whole engine is compiled once
  per chance monad inside `Engine.Turn`. In a profile the specialised copies
  appear under `Engine.Turn_$s...` names that do not match source names.
- **Dispatch** (`Engine.Dispatch`): `runEventFullMove` is the one
  implementation of Showdown's `runEvent`; `runEvent`, `runEventCrit`,
  `runEventOnEffect`, `runEventEff` and `runEventMove` are wrappers.
  It does, in order:
  1. `eventHeard`: is any effect in reach listening to this event, under any
     prefix? It scans the target, the source, each side's active Pokémon and
     conditions, and the field, testing each effect's `cnEvents` mask. If
     nothing listens, the relay value is returned.
  2. `findEventHandlers`: builds a list of `Handler` records by calling
     `pokemonHandlersOnto`, `sideHandlersOnto` and `fieldHandlersOnto` once per
     prefix that applies (own, ally, foe, any, source), each scanning the same
     effects again with the per-prefix mask (`hasEntry`), then `condSpec`.
  3. `sortHandlers`: `speedSortWith` (the sort that draws on ties) or a plain
     `sortBy`, by the event's kind.
  4. The run loop: per handler `get`, `skipped` (the call-time gates), then
     `runBody`, which interprets a `BRule`, returns a `BConst`, or enters
     `runNative`, one large `case` over `NativeId`.
  `singleEvent` runs one effect's own handler. `eachEvent` speed-sorts the
  active Pokémon and runs an event on each. `fieldEventWith` is `Residual` and
  `SwitchIn`.
- **Static data** (`Engine.Dex`): boxed vectors of records indexed by integer
  id. A `Condition` (a status, volatile, ability, item, or field condition)
  has `cnHandlers`, a list of `(Prefix, EventId, HandlerSpec)`, with
  `cnEvents` (a 128-bit mask of events under any prefix) and `cnEventsBy` (one
  mask per prefix). `condSpec` tests the mask, then scans the list. Names are
  `Text`, with `Map Text Int` indexes (`dxMoveIx`, `dxAbilityIx`, `dxItemIx`,
  `dxFieldIx`, `dxSpeciesIx`). The dex is passed as `dx`; it is not in the
  state.
- **Event ids** (`Engine.Event`): `EventId` is an enum of 64 constructors at
  main and 101 at the top of slice 10. `EvMask` holds 128 bits. `CondId` has
  57 constructors at the top of slice 10.
- **No log is built.** Handlers that only log are `NLogOnly` and do nothing.
- **The benchmark** (`bench/Main.hs`): random playouts with uniformly random
  legal choices under `Sample`, over the first 20 team pairs of a trace set,
  for `POKESIM_BENCH_SECONDS` CPU seconds (default 5). It prints battles/s and
  steps/s. It has no fixed-work mode and reports no allocation.

What one damaging hit costs in event points, as an example of the hot path
(`Engine.Turn`, `hitMove`, `hitTarget`, `getDamage`): `TryPrimaryHit`,
`ModifyCritRatio`, `CriticalHit` after a crit, `BasePower`, `ModifyBoost`
twice, `ModifyAtk` or `ModifySpA`, `ModifyDef` or `ModifySpD`,
`WeatherModifyDamage`, `ModifyDamage`, `Damage`, `Hit`, and then
`eachEvent Update`. The hit steps before it and the action tail after it
(`afterAction`: faints, `Update`, switch requests, `updateSpeedAll`, then
`actionSpeedOf` for every queued action and a queue sort) add as many again.
`getActionSpeed` alone runs two events (`ModifyBoost`, `ModifySpe`) and is
called for each active Pokémon and each queued action after every action.

## 4. How to measure

All on banana (check `hostname`). Other jobs share it: pin to P-cores 0 to 7
and run under `nice` when building.

- **Throughput:** `POKESIM_TRACES=local/traces/<set> POKESIM_BENCH_SECONDS=5
  taskset -c 2 cabal bench`, three rounds, your build and the base build
  interleaved (base, yours, base, yours, ...). Build the base in a scratch
  worktree. Report the range of each.
- **Instructions per step:** until work package 0 lands its fixed-work mode,
  run the benchmark binary under
  `perf stat -x, -e cpu_core/instructions/u` for 2 and for 4 seconds and
  divide the difference in instructions by the difference in steps. Start-up
  (loading the dex) is 3.28 G instructions and cancels out.
- **Allocation per step:** the benchmark has no `-rtsopts`. Until work package
  0 adds it, build with `cabal build bench:playouts --ghc-options=-rtsopts`
  in a separate `--builddir` and run with `+RTS -s`. Subtract the start-up
  allocation (0.77 GB at main) before dividing by steps.
- **Team sets:** `slice6`, `slice8g` and the newest full-coverage set (at main
  that is `slice9j`; after the campaign, the frozen set work package 0
  defines).
- **Parity:** the fast tier while developing, the long tier before you report.
  The draw counts must equal the base's, which the lead gives you.
- **A profile by function:** `perf record -e cpu_core/cycles/u` on the
  benchmark, then `local/research/speed/agg.py` for symbols or `lines.py` for
  source lines (the second needs a `-g` build; see section 5).

A full build of the library and benchmark takes about 3 minutes on banana,
most of it in `Engine.Dispatch` and in `Engine.Turn`, where the engine is
specialised twice. Plan edit-test cycles around that. cabal builds both static and dynamic objects of each module;
whether `shared: False` in a `cabal.project.local` shortens it is untested.

## 5. Baseline at main (measured 2026-11-28)

banana, one P-core, main `2ddc128`, GHC 9.4.8 `-O2`, native code generator.
The machine was not quiet (slice 10 jobs, load average about 1.6), so steps/s
is indicative; instructions and allocation are not affected.

| Teams | Steps/s | Instructions per step | Allocated per step | Steps per battle |
|---|---|---|---|---|
| slice9j | 45,400 (48,100 on a quiet machine, per docs/handlers.md) | 230,000 | 151 kB | 77.7 |
| slice8g | not timed | 215,000 | 142 kB | 79.2 |
| slice6 | not timed | 208,000 | 135 kB | 85.7 |

On slice9j: 17.9 M instructions per battle against pikapro's published 1.58 M
per gen9ou battle, about 11 times (battle lengths are not known to match). 2.03
instructions per cycle. 1,100 branch misses per step. GC is 5.1% of the time.
Allocation runs at 7.0 GB/s. The dex and teams are 99 MB of live data, copied
at each major collection (9 in 5 s, 0.10 s).

At slice 6c the same measurements were 150,000 to 155,000 instructions and 80
to 85 kB per step: slices 7 to 9 added about half again to both.

**Profile by symbol** (`profile-symbols-2ddc128.txt`; percent
of all samples, 82.5% attributed):

| Share | Where |
|---|---|
| 64.7% | Engine code |
| 13.4% | Runtime system: collection (`evacuate`, `scavenge_block`) 3.7%; thunk updates (`stg_upd_frame`, `stg_BLACKHOLE`) 3.1%; heap-check returns (`stg_gc_noregs`, `__stg_gc_fun`) 2.4%; unknown calls (`stg_ap_p`, `stg_ap_pp`) 1.0%; array allocation and copy 0.9% |
| 2.0% | libc: `memcmp` 1.3% (this is `Text` equality), `memmove` 0.4% |
| 1.4% | List functions from `base` (`elem`, `length`, `++`) |

Inside the engine:

| Share | Symbol | What it is |
|---|---|---|
| 15.6% | `Engine.Turn_$s$wfutureSightTry3` | 630 kB of code up to the next exported symbol: the specialised `runEventFullMove`, `runNative`, what GHC inlined into them, and their local closures. Local closures get no symbol of their own unless the build has `-fexpose-internal-symbols` (which `-g` implies), so a symbol profile of a plain build cannot split this and its size says nothing about any one function |
| 8.0% | `Engine.Turn_$s$wfutureSightTry20` | Another member of the same group, 37 kB |
| 8.2% | `$wpokemonHandlersOnto` 5.5%, `$wsideHandlersOnto` 1.5%, `$wfieldHandlersOnto` 1.2% | Handler collection, the pure collectors |
| 3.0% | `$w$sturnLoop` | |
| 3.0% | `$srunBody` | |
| 2.9% | `fieldEventWith` (two symbols) | Residual and switch-in |
| 1.5% | `$w$srunMovePrio` | |
| 1.3% | `$w$safterAction` | |
| 1.3% | `request`, `legalChoices`, `hardLocked` | The choice functions, partly the benchmark's own use |
| 1.4% | `speedSortWith`, `insertChoice`, `sortQueue`, `sortHandlers` | Sorting |

What this says:

- **No single hot spot.** The cost is spread over the dispatcher and the
  functions inlined into it. The largest named item is handler collection at
  8%, and it runs only for events that passed `eventHeard`.
- **`Text` comparison is on the hot path,** as the code suggested: 1.3% in
  `memcmp` alone, before the `Map` traversals around it.
- **Laziness costs about 3%** in thunk updates, and the 630 kB region has
  231 thunk-update sites.
- **The allocation is the larger story.** 151 kB per step is about 19,000
  words. GC itself is only 5%, but writing that memory is part of every other
  line of the profile.

**Profile by source line** (`profile-lines-2ddc128.txt`; a `-g` build, which
ran the same 17.9 M instructions per battle as the plain build; 21,018
samples). Inlined code is counted at the line it was written on, so this
splits the 630 kB region. Shares are of all samples:

| Share | Where | Detail |
|---|---|---|
| about 14% | The `eventHeard` scan | Its own lines 6.3%; loading each effect's `cnEvents` (Dex.hs:187) 3.0%; and its part of `evMaskHas` 3.0%, `sideOf` 3.4%, `activeOrig` 1.5% and the item and status tests 2.6%, which it shares with the collectors. The split of the shared lines is the lead's guess: the scan is between 9% and 17% |
| about 13% | Handler collection | `pokemonHandlersOnto` 5.4%, `findEventHandlers` 2.0%, `sideHandlersOnto` 1.5%, `fieldHandlersOnto` 1.2%, `slotHandlersOnto` 0.5%, `condSpec` 2.4% (of which the walk down the `cnHandlers` list is 2.2%) |
| 5.0% | Running handlers | `runBody` 4.0% (2.9% on its entry line), `runNative` 0.9% |
| 3.5% | `runEventFullMove`'s own lines | |
| 2.8% | `endTurn` | The per-side block: `monMoves` rebuilt twice with `SV.map` and `mtAttackedBy` rebuilt through a list, every turn, whether or not anything changes |
| 2.4% | The `Sample` monad | `>>=` and `pure` (Chance.hs 176-184): binds that were not inlined |
| 2.4% | `legalChoices` 1.5%, `step` 0.9% | |
| 2.1%, 1.8%, 1.2% | `runMovePrio`, `switchIn`, `afterAction` | |
| 0.6% | `switchCandidates` | List comprehensions over the queue with `elem` |
| about 14% | No source line | Runtime assembly and libc: thunk updates, heap checks, generic apply, `memcmp` |
| about 4% | GC (`Evac.c`, `Scav.c`, `Storage.c`) | |

What the two profiles together say about the plan:

- **The `eventHeard` scan is the largest single item,** so work package 2
  (stored masks) comes first after the measurements. It can remove most of
  about 14%.
- **Collection is next,** about 13%, which makes work package 4's two items
  (one pass per Pokémon, no list walk in `condSpec`) worth doing, not just an
  option.
- **The cheap wins are small.** `Text` about 2.5% in all, `endTurn` about 2%,
  sorting at most 1.4%, the choice functions at most 2%.
- **Together that is roughly 1.3 to 1.4 times, not 2.** The lead's estimate of
  the three is 25 to 30% of the time. The rest is spread thin over the
  dispatcher and the runtime, and what that spread has in common is
  allocation, which the next profile takes apart.

**Allocation by closure** (`ticky-2ddc128.txt`; a `-ticky` build, 118,330
steps; `ticky.py` beside it parses the table). Of the bytes allocated:

| Share | Kind |
|---|---|
| 43% | Thunks: about 1,820 allocated per step, of which about 595 are ever entered |
| 27% | Function closures |
| 29% | Constructors (the state records, `Handler`s, lists, relay values) |
| 2% | Arrays (the vectors) |

So state copying is at most 31% of allocation. Seven tenths is laziness and
closures. By function (calls per step are exact for top-level functions):

| Bytes per step | Share | Calls per step | Function |
|---|---|---|---|
| 53,300 | 36% | 64.6 | `runEventFullMove` and its local closures: about 825 bytes per event point, heard or not |
| 23,700 | 16% | 7.7 | `runBody` with `runNative` inlined: about 3,100 bytes per handler run |
| 11,900 | 8% | 36.7 | `pokemonHandlersOnto` |
| 4,100 | 3% | 1.0 | `turnLoop` |
| 2,800 | 2% | 1.7 | `fieldEventWith` |
| 2,800 | 2% | 13.1 | `fieldHandlersOnto` |
| 2,400 | 2% | 31.6 | `sideHandlersOnto` |
| 2,400 | 2% | 10.8 | `getActionSpeed` |
| 2,100 | 1% | 11.5 | `getAllActive` |
| 2,100 | 1% | 3.8 | `legalChoices` |
| 1,300 | 1% | 12.6 | `modifyBoost` |

Three things follow.

- **An event point allocates 825 bytes before it knows whether anyone
  listens.** `runEventFullMove` takes the battle as its tenth argument and
  then allocates a 160-byte closure (19 free variables) for the rest of its
  body, which the lead reads as the `Sample` layer's `\gen -> ...`: GHC will
  not move that lambda above the `let`s and the `eventHeard` test, because it
  cannot know the lambda is applied only once. The `let`s (`own`, `finish`,
  `go`) become thunks and closures beside it. Confirm this in the STG
  (`-ddump-stg-final`) before building on it.
- **A handler run allocates 3 kB before it picks its branch.** `runNative`
  has a preamble of `let`s and a `where` block of about 150 lines of helpers
  shared by its branches. Each is allocated as a closure or thunk on every
  call, and a branch uses a few of them.
- **There are 65 event points and 8 handler runs per step,** fewer than a
  reading of the turn loop suggests. The scan's 14% of the time is therefore
  about 500 instructions per event point.

**A spike on the first point** (`oneshot-sample-spike.patch`, not applied
anywhere): wrapping the lambdas of `Sample`'s `Functor`, `Applicative`,
`Monad` and `roll` in `GHC.Exts.oneShot`. Three interleaved rounds of 4 s on
slice9j teams, core 2:

| | Steps/s | Instructions per step | Allocated per step |
|---|---|---|---|
| main | 47,140 to 47,290 | 230,400 | 151.4 kB |
| with the patch | 51,080 to 51,170 | 220,500 | 127.2 kB |
| change | +8.3% | -4.3% | -16% |

The parity test was not run on the spike. `oneShot` changes what GHC may
inline, not what the program computes, but work package 1a runs the long tier
before anything is claimed.

**A newer compiler** (measured by the lead, 2026-11-28). Main builds unchanged
with GHC 9.10.3 (`-w ghc-9.10.3 --allow-newer=base`; three new unused-import
warnings), and the fast tier of the parity test passes on it. Per-step figures
are exact (the difference of a 2 s and a 4 s run); steps/s are three
interleaved rounds on core 2 of a busy machine, so read the ratios:

| Build | Instructions per step | Allocated per step | Steps/s against 9.4.8 |
|---|---|---|---|
| GHC 9.4.8, main | 230,500 | 151.6 kB | 1 |
| GHC 9.10.3, main | 223,800 (-2.9%) | 124.8 kB (-18%) | 1.07 to 1.09 |
| GHC 9.10.3, with the one-shot patch | 222,000 (-3.7%) | 122.5 kB (-19%) | 1.11 to 1.12 |

The two gains overlap. On 9.4.8 the patch was worth 8.3%; on 9.10.3 it is
worth 2.5 to 4%, because the newer compiler already avoids most of the
closures the patch removes. So the compiler comes first (work package 0b),
and every profile in this section is to be taken again on it: the tables
above describe 9.4.8's code.

A caution on reading ticky output from GHC 9.4.8 with `-ticky-allocd`: the
`Alloc'd` column is zero throughout and the `Entries` of closures allocated at
run time are far too large. This is a compiler bug: 9.4.8 adds the allocated
bytes to the entry counter (`bumpTickyAllocd` in `GHC/StgToCmm/Ticky.hs`;
fixed in 9.10, the excerpt is in `hs-alloc/excerpts/ticky-allocd-bug.txt`).
Entry counts of top-level functions are right. On 9.4.8 use plain `-ticky`.

**What all of this says about the plan:**

- First the compiler (work package 0b): 7 to 9% measured, and it changes
  what the other items are worth.
- Then the dispatcher's entry allocation (1b) and the one-shot monads (1a):
  half of all allocation is in two functions.
- The lead's estimate for those, compiler included, is 1.25 to 1.45 times
  main on 9.4.8: on slice 9j teams, 59,000 to 68,000 steps/s against 47,000
  to 48,000. Of that, 1.11 is measured (the compiler with the one-shot
  patch).
- The stored masks (work package 2, about 14% of the time) and collection
  (work package 4, about 13%) are optional. With them the estimate is 1.5 to
  1.8 times, 70,000 to 86,000 steps/s.

## 6. Work package 0: measurement

Tier: standard. Owns `bench/Main.hs`, the `benchmark` stanza of
`poke-sim.cabal`, a new cabal flag, and `local/research/speed/`. Changes no
engine behaviour. It can start before slice 10 merges; its numbers are taken
again at the top of slice 10 and the campaign.

Deliver:

1. **Fixed-work mode.** `POKESIM_BENCH_BATTLES=N` plays exactly N battles from
   the fixed seed (the timed mode stays the default). With N fixed the run is
   deterministic, so `perf stat` on N and 2N battles gives exact instructions
   per step. Print steps and battles as now.
2. **Allocation and GC.** Add `-rtsopts "-with-rtsopts=-T"` to the benchmark
   and print bytes allocated per step and the GC share of CPU time from
   `GHC.Stats`, measured around the loop so start-up is excluded.
3. **More teams.** `POKESIM_BENCH_TEAMS=K` (default 20) so a wider set can be
   used. Define the frozen full-coverage set (which trace set, which K) and
   record it in `CLAUDE.md`'s benchmark line.
4. **Line-level profile, repeatable.** A documented recipe (a `-g` build in
   its own `--builddir`, `perf record`, `lines.py`). Check first that `-g`
   leaves instructions per step unchanged; if it does not, say by how much.
   For a profile by symbol, build with `-fexpose-internal-symbols` so that
   local closures have names.
5. **Allocation by closure.** A `-ticky` build in its own `--builddir`
   (without `-ticky-allocd`; see the caution in section 5), run with
   `+RTS -r`, and the top 40 allocators with their share of bytes per step
   and bytes per call. Section 5 has a first run at main; repeat it at the top
   of slice 10 and after each item of work package 1. That table says which
   function allocates. To learn which thunk or closure is allocated, add
   `-ticky-allocd -ticky-dyn-thunk` once work package 0b is in (the flag
   works from 9.10), and name the closures from `-ddump-stg-final`.
6. **Event census** (not now: it sizes work packages 2 and 4, which are
   optional, and is done as the first step of work package 2 if that is
   taken up). A cabal flag `census`, off by default, under which the
   dispatcher counts, per `EventId`: calls of `runEventFullMove`, how many
   passed `eventHeard`, and the number of handlers collected (0, 1, 2, 3 or
   more) and run. Also counts of `singleEvent`, `eachEvent`, `fieldEventWith`,
   `modifyMon` and `modifySide` per step. Counters may use `unsafePerformIO`
   behind the flag only. With the flag off the build must be unchanged: same
   instructions per step as before the change. Report the table per team set.
   This sizes work packages 2 and 4: the share of event points that are heard
   but collect nothing is the number to look for.
7. **Specialisation audit.** List the engine functions that still run
   unspecialised in the `Sample` build. GHC 9.4.8 has a known cliff here
   (GHC issue 21286, fixed in 9.6.1): worker/wrapper unboxes a class
   dictionary into its methods, and a function that is exposed only through
   `-fexpose-all-unfoldings` is then never specialised. Its binds become
   unknown calls. The first ticky run already shows four: `checkWin` (4.5
   calls and 0.6 kB per step), `tryTrap`, `win` and `restoreItem` run as
   `Engine.Dispatch.$w...` with two method arguments, and `Sample`'s `>>=` and
   `pure` are entered out of line exactly as often as `checkWin` needs. So the
   cost today is small. Three ways to look, use all three:
   - ticky: rows outside `Engine.Turn` whose argument kinds contain `.`, `>`
     or `+` and whose entry count is not zero;
   - `-Wall-missed-specialisations` on `Engine.Turn`;
   - in `Engine.Turn`'s `-ddump-simpl`, `$fMonadSample...`,
     `$fMonadChanceSample...` or `$fMonadStateT...` passed as arguments.

   When one of these shows a function still called out of line with a
   dictionary, `-ddump-verbose-inlinings` on the calling module says why.
   The plain `-ddump-inlinings` is not enough: it can print `Inlining done`
   for a function's wrapper while the `$w` worker that holds the body is
   never inlined and is missing from the list. In the verbose dump, find
   `Considering inlining: $w...` for that worker: `ANSWER = NO` comes with
   the size and the discounts that decided it
   (`hs-blog-0xd34df00d/REPORT.md`, A2 and A6). The dump is large (about
   17,100 lines for one small module in that source), so add
   `-ddump-to-file`.

   GHC 9.6 and later no longer unbox the dictionary, so work package 0b
   should clear these; where one remains, the fix is `INLINABLE` on the
   function. 18 engine functions are constrained by `Monad m` alone; check
   those first. Repeat the audit after 0b and after 1a.
8. **Scaling.** Eight benchmark processes at once, pinned to cores 0 to 7,
   against one alone: steps/s per core for both. One process per core is the
   model to measure: in one threaded runtime every minor collection stops
   every core. Then the same with the nursery at `-A1m`, `-A2m`, `-A3m`,
   `-A4m` (the default), `-A16m` and `-A64m`. A P-core has 3 MB of L2 and the
   cores share 30 MB of L3, so eight default nurseries (32 MB) do not fit in
   it. The published evidence on nursery size points both ways; only this
   measurement decides.
9. **Build experiments,** each measured and none adopted here. The outside
   evidence (`hs-alloc/REPORT.md`) predicts a few percent at most from any of
   them; drop one that gives under 3%.
   - A later GHC than work package 0b's 9.10.3 (9.12, if ghcup offers a
     recommended release): one scratch build and the same table as section
     5's. No published measurement shows a large gain between versions for
     code like this; the 9.10.3 figure in section 5 is this project's own.
   - Flags on the library, one at a time: `-fstg-lift-lams-non-rec-args-any`
     (lifts local helpers that have many free variables),
     `-fworker-wrapper-cbv`, `-flate-dmd-anal`, `-flate-specialise`,
     `-fspec-constr-count`, and 9.10's `-fdo-clever-arg-eta-expansion`. Not
     `-fdicts-strict` or `-fstg-lift-lams`: both are already on at `-O2`.
   - Where the specialisation is made. Today it is made at the use site:
     `Engine.Turn` specialises `newBattle` and `step`, and
     `-fspecialise-aggressively` makes the copies of everything they reach
     there. The alternative is explicit `SPECIALIZE` pragmas for `Sample` and
     `Replay` on `runEventFullMove` and `runNative` in `Engine.Dispatch`,
     which defines them and already imports `Engine.Chance`, so that each is
     specialised and optimised in its own module and `Engine.Turn` calls the
     result. One published measurement (GHC 9.8.2, one small benchmark:
     `hs-blog-0xd34df00d/REPORT.md`, A4) has the pragma in the defining
     module at 215 ms against 260 ms in the calling module, and its author
     has no explanation for the gap. So this is a measurement to take, not a
     gain to expect. Report steps/s and instructions per step, the build time
     and the object sizes of both modules, and run item 7's audit on the
     result: what those two functions call must still be specialised.
   - `-fllvm`: GHC 9.10.3 needs LLVM 13 to 15 and banana has LLVM 22, which
     only GHC 9.14.2 and later accept. The one
     published figure is 4.5% on nofib in 2019. Last in line; report what
     would be needed.
     Note, 2026-11-29: wrong. GHC 9.10.3 accepts LLVM 22 with a warning on
     every module ("unsupported version of LLVM ... We will try though";
     `-Wno-unsupported-llvm-version` silences it) and the build works. Measured
     on the stack at `speed-1b` (work package 0c): -12.1% instructions per step
     (155.5k to 136.7k on the frozen set), bytes per step unchanged, +12.5%
     steps/s, build 2.7x slower. Available as `cabal build -f llvm`; see
     `CLAUDE.md`.
   - The 99 MB of dex copied at each major collection: try `+RTS -F4` first.
     Then a compact region (`GHC.Compact`), which only works if the dex holds
     no functions, thunks, or pinned or mutable arrays; report if it does.
     Major collections are about 2% of the time, so that is the ceiling.
   - `-msse4.2 -mbmi2` once the engine uses `popCount` or a leading-zero
     count (it uses neither today; work package 3's bitset may). Without
     `-msse4.2`, 9.4.8 compiles `popCount` to a C call.
10. **pikapro on banana** (can be a separate researcher: it touches nothing in
   the repository). Install a Rust toolchain for the user, build
   `local/research/pikapro/repo`, run its gen9ou random playouts on one pinned
   P-core, and report battles/s, decision steps per battle, and instructions
   per battle and per step from `perf stat` (valgrind is not installed). Its
   baseline file is `benches/insns-baseline.txt`.

Acceptance: both tiers pass unchanged; the default benchmark output keeps its
two existing lines (other tools read them); a results file
`local/research/speed/phase0-results.md` with every table above; a paragraph
for the roadmap's benchmark log. The lead reorders work packages 1 to 4 from
it.

## 6b. Work package 0b: move to GHC 9.10.3

Owner's decision, 2026-11-28: the pass uses a newer GHC. Tier: standard. It
changes no engine source beyond what the compiler requires. It goes first,
before work package 1 and before work package 0's profiles are taken for
planning, so that everything is measured on the compiler that ships.

Why 9.10.3: it is installed on banana and is ghcup's recommended version; it
is measured (section 5: 7 to 9% more steps/s, 18% less allocation, fast tier
passing); it has the fix for the specialisation cliff of work package 0 item
7 (in 9.6.1 and later) and a working `-ticky-allocd`.

Do:

1. `poke-sim.cabal`: every component's `base ^>=4.17.2.1` becomes the bound
   for base 4.20. Build all components without `--allow-newer`. Raise any
   other bound the solver needs and list each in the report.
2. Fix the new warnings (unused `Data.List` imports in `Engine.Chance`,
   `Engine.Dex` and `Engine.Dispatch`, since `foldl'` is now in the Prelude).
   The build stays warning-free under the existing flags.
3. `CLAUDE.md` and `README.md`: the toolchain line. `CLAUDE.md`'s timing
   table: measure the fast and long tiers on banana again. The laptop
   (`blueberry`) needs the compiler installed before it can build; say so in
   the PR, and mark its timing row as measured on 9.4.8.
4. Check every flag the cabal file passes still means the same
   (`-fspecialise-aggressively`, `-fexpose-all-unfoldings`), and try
   `-fexpose-overloaded-unfoldings` only if a later compiler is ever used
   (it arrives in 9.12).
5. Run the specialisation audit of work package 0 item 7 on the new build
   and report whether `checkWin` and the other three are now specialised.

Acceptance:

- The long tier passes with the same draw counts on every set as on 9.4.8,
  and the hedgehog properties pass at the long count. The compiler must not
  change one draw: if it does, stop and report, and do not adjust a test.
- The benchmark on the three team sets, 9.4.8 against 9.10.3, three
  interleaved rounds on a quiet machine, with instructions and allocation
  per step. Expect about what section 5 shows.
- The trace tools (`trace-pack`, `engine-pool`, `whitelist-report`) build
  and `engine-pool`'s output is byte-identical to the 9.4.8 build's.

Not in this package: GHC 9.12 or later (work package 0 item 9 may compare
one), the LLVM back end, any new flag.

## 7. Work package 1: cheap wins

Tier: hard for 1a (the engine monad is the lead's) and 1d (it touches the
sort that draws), standard for the rest. Each lettered item is its own commit
with its before and after. Drop any item that does not measure. None changes
the state. 1a and 1b come first. On GHC 9.10.3, 1a's first step is small
and already measured; 1b is where the allocation is, and its size has to be
measured again on that compiler before the work is planned.

**1a. One-shot engine monad.** GHC's own source calls this the one-shot state
monad trick (the Note of that name in `GHC.Utils.Monad`): a state monad
written as a newtype over a function allocates a closure wherever work sits
between two binds, unless the lambda is marked `oneShot`.

The outside evidence is in `hs-monad/REPORT.md` (read it before starting):
this is what GHC does for its own monads, `transformers` has no such variant
in any version, and `oneShot` cannot change what a program computes. Its one
documented hazard is lost sharing: work that sat outside the lambda is done
again each time the same action value is run.

- Step 1, decided: `Sample` and `Replay`. On GHC 9.10.3 the `Sample` half
  measured 2.5 to 4%, not the 8.3% it gave on 9.4.8 (section 5).
  - A pattern synonym whose builder applies `oneShot`, as in GHC's
    `GHC.Utils.Monad.State.Strict`. The raw constructor is not exported and
    is not used outside the instances. No stock-derived instances: they use
    the raw constructor and lose the mark.
  - `INLINE` on every method, `>>=` above all, so that the default `>>`
    carries the mark too.
  - `Replay` is today a newtype over `StateT ReplayState (Either
    Divergence)` with no `INLINE`. Make it a newtype over
    `ReplayState -> Either Divergence (a, ReplayState)` with the same
    builder. Its behaviour, including what a `Divergence` reports, must not
    change. This is for the parity test's run time.
  - Lost sharing is unlikely here: neither the benchmark nor the parity
    runner keeps a `Sample` or `Replay` action and runs it twice.
- Step 2, an experiment under section 9's decision rule: `Eng` as the
  engine's own newtype with the same treatment, in the module
  `docs/architecture.md` section 9 designed for it (`Engine.Monad`: `Eng`,
  `runEng`, `execEng`, `evalEng`, `get`, `gets`, `put`, `modify'`, the
  `MonadChance` instance, every method `INLINE`; engine modules change only
  their imports). Section 9 tried a strict-result and a continuation-passing
  `Eng` on 2026-11-26 and kept `StateT`; neither used `oneShot`. Keep this
  one only if it beats step 1 beyond noise.
  - What the researcher's probe showed (a standalone program, STG only, no
    timings): with step 1 alone a specialised function stops at the battle
    argument when work that needs only its arguments sits before the first
    bind; with a one-shot `Eng` it takes the battle and the generator too,
    and the module had 11 thunks in place of 18. The price: that work is
    then redone on every run of the same action value.
  - So audit first for `Eng` actions that are run more than once: bound by
    a `let` or `where` and run per hit or per target, passed to
    `replicateM_` or a loop, or stored in a record. Where the work before
    the first bind is not trivial, keep it shared (bind it outside the
    action and pass it in, or a `multiShot` helper as in GHC's Note).
  - Detect duplicated work by instructions per step against step 1 and by
    ticky entry counts of helpers that take no state (dex lookups).
- `m` stays a parameter and no public type changes.
- Check that the mark arrives: in `Engine.Turn`'s `-ddump-simpl` without
  `-dsuppress-idinfo`, the lambda binders show `OS=OneShot` and the `$s`
  functions' `Arity=` rose; in `-ddump-stg-final`, `runEventFullMove`'s
  closure for the rest of its body is gone. The reading in section 5 of what
  that closure is has not been confirmed, and the probe did not reproduce
  that exact shape, so look before and after.
- Acceptance: the long tier with the base's draw counts; ticky's bytes per
  call of `runEventFullMove` before and after; the three team sets; the
  object size of `Engine.Turn` and the build time, before and after.

**1b. The dispatcher's entry allocation** (section 5's second table).

- `runNative`: nothing is allocated before the `case n of` picks a branch.
  - Why it allocates (`hs-alloc/REPORT.md`, question 1, with probes on
    9.4.8): GHC moves a `let` into a `case` branch only when exactly one
    branch uses it. A `where` value used by two or more branches is a thunk
    allocated on every call, and a `where` function too large to inline is a
    closure over all its free variables. GHC's late lambda lifting does not
    rescue a helper that would need more than five arguments or that is
    passed to something (a bind, a `mapM_`).
  - First classify what is allocated: in `Engine.Turn`'s `-ddump-stg-final`,
    list each `let` above the dispatching `case` of the specialised
    `runNative` with its kind (`\u []` is a thunk, `\r` a function closure,
    `let-no-escape` is free) and its free variables. If little is allocated
    there, stop and report: the 3,100 bytes are then elsewhere.
  - Then move the shared `let`s and `where` helpers to top-level functions
    that take what they read as arguments, or into the one branch that uses
    them. A helper that is a tail call in every use can stay local: it
    becomes a join point and costs nothing.
  - Keep every Showdown citation with the code it describes.
  - Target: bytes per call of `runBody` from about 3,100 to a few hundred.
    Drop a helper's change if its bytes per call do not fall.
- `runEventFullMove`: after 1a, measure its bytes per call again. What is
  left when nothing listens should be zero: the unheard exit must come before
  any `let` that allocates (`own`, `finish`, `go`). This is item 1e seen from
  the allocation side; do them together.
- Then the next rows of the table (`getActionSpeed`, `getAllActive`,
  `modifyBoost`, `turnLoop`), each only while it still measures.
- A `forM_` or `mapM_` on a hot path whose body ticky shows as an allocated
  closure: write it as a local tail-recursive function. The one measurement
  found (`hs-blog-0xd34df00d/REPORT.md`, D2: 4.1 s against 1.7 s) is GHC 8.6
  in `ST` over an index range, not a list of one or two Pokémon in `StateT`
  as here, so keep the change only where the closure goes and the number
  moves.
- Strictness goes on at named sites, not by module: a bang on a `let` that
  every branch uses; the value forced before `pure` and the new state before
  `put` on a hot path; an unboxed tuple for a small internal helper's result.
  Do not turn on `Strict` for a module: it would evaluate every `where`
  value, including those only some branches use. The one measurement found
  of it (`hs-blog-0xd34df00d/REPORT.md`, B1: at best 4.3 s to 1.7 s, on GHC
  8.6) is an edit-distance loop over arrays, and its author then has to mark
  with `~` each place that relied on laziness. `Strict` could not move a
  draw, since evaluating an `Eng` action does not run it. Its cost here
  would be work done on branches that do not need it, and a value forced on
  a branch where it is not defined. Drop a site where ticky shows no fewer
  thunks.

**1c. Names resolved once.** At main there are about 58 `Text` comparisons
and 17 `Map Text` lookups in engine code outside `Engine.Team` and the dex
loader, and slice 10 adds more. The ones known to be per-action or per-hit:

- `getActionSpeed`: `M.lookup "trickroom" (dxFieldIx dx)` on every call.
- `hasAbility dx b a "prankster"` in `Engine.Queue.actionSpeedOf`, and
  `hasAbility ... "guts"` in `getDamage`.
- `ignoringAbility` (Neutralizing Gas, Ability Shield) and
  `suppressingAbility` (Ability Shield): called by `skipped` for every ability
  handler that runs, and by every `hasAbility`.
- `hasItemNamed dx "loadeddice"` in `hitLoop`; `"heavydutyboots"` in
  `runNative`'s preamble (lazy, so only where used).
- The move index: about ten sites do
  `M.findWithDefault (-1) (mvId mv) (dxMoveIx dx)` (`setActiveMove`,
  `afterHits`'s attacker entry, the lock and Encore natives).

Do it this way:

- A strict record of well-known ids in the `Dex`, filled once in `loadDex`
  (an id that the dex lacks is -1). `hasAbility`, `hasItemNamed` and their
  kin stay the one gate for ability and item tests, as the slice 10 brief
  requires; they take an id, or gain id-taking variants.
- `mvIx :: !Int` on `MoveData`, set at load. This is the owner's decision 2: an
  index on the dex record, nothing in the battle state. Check every place a
  `MoveData` is built or its `mvId` is changed: at main two sites make a copy
  with another id (`"recharge"` in `Engine.Turn.runMovePrio` and `"confused"`
  in the confusion native), and both must get the index the `Map` lookup gave
  before (-1).
- Field-condition, type and species names used in engine code get the same
  treatment where the census or profile shows them.

Acceptance: `memcmp` and `Data.Map` leave the top of the profile; a list in
your report of every `Text` comparison still reachable from `step`, with why
it stays.

**1d. The sort that draws.** `Engine.Chance.speedSortWith` handles zero, one
and two elements directly. For three or more it works on a list: `!!` to read,
`swapAt` rebuilding the whole list per swap, `acc ++ [i]` to gather ties.
`shuffleRange` does the same. `Engine.Queue.sortQueue` converts a vector to a
list and back, and `insertChoice` zips and splits a list.

- Rewrite the three-or-more path over a small array, keeping the exact swap
  sequence: the order in which later ties are met feeds the shuffles, so the
  result must be the same permutation after the same draws, not just a sorted
  one.
- A hedgehog property compares the new sort with the old list version, kept in
  the test tree as the reference, under a scripted `MonadChance`: same result,
  same draws, same ranges, for random keys with many ties. The lead allows
  this model property here because the old version is a transcription of
  Showdown's `speedSort`.
- `sortQueue` and `insertChoice` only if the profile after the first change
  still shows them.

Sorting is 1.4% of the time at main, so this is worth at most that.

**1e. The unheard path of an event.** When nothing listens, an event should
cost the test and nothing else. At main it also pays for:

- `runEventFull` being `fst <$> runEventFullMove`, which builds a pair per
  event unless GHC removes it. Give the unheard exit its own small wrapper
  that returns the relay directly and calls the worker only when heard.
- `modifyBoost` building `RBoosts [(s, stage)]` and reading it back with
  `lookup`, for every stat calculation and accuracy check. Test `eventHeard`
  first and return the stage. The same for any other caller that builds a
  relay value only to get it back.
- `eventHeard` scanning the same Pokémon up to three times (as the target, as
  the source, and as its side's active Pokémon). Work package 2 would
  replace the scan, but it is optional and not scheduled, so do this.

**1f. Allocation in collection.** `Handler` holds a boxed `SortKey` of five
`Int`s: add `{-# UNPACK #-}`. When exactly one handler is collected, no sort
kind reorders it and the key is never read; work package 0's census says how
often that is. If it is common, collect a count first and run a lone handler
without building its key.

**1g. Small things seen while reading** (each trivial; measure together):

- `effectState` and `ownerState` look a volatile or condition up through
  `SV.toList` and a list comprehension: use `SV.find`.
- `fieldEventWith`'s `endEffect` finds a `CondId` by scanning every
  constructor (`[c | c <- [minBound .. maxBound], fromEnum c == i]`).
- `endTurn` (2.8% of the time): for each side, every turn, it rebuilds
  `monMoves` twice with `SV.map` (clearing `msDisabled`, then the
  `cantusetwice` test with a dex lookup per slot) and rebuilds `mtAttackedBy`
  through a list, in four separate `modifyMon` calls. Skip each rebuild when
  it would change nothing, and merge the updates that have no event between
  them. The `DisableMove` and `TrapPokemon` events stay where they are.
- `switchCandidates` (0.6%) builds the queued-switch list with `elem` for
  every candidate; `canSwitch` is asked several times per move.
- `getAllActive` and `eachEvent` build lists for at most two Pokémon.

**1h. The choice functions.** `step` calls `request`, then `isLegal`, which
builds `legalChoices` and searches it; the benchmark calls `request` and
`legalChoices` itself. Together about 1.3%. Only change what is inside the
functions; their types are the public interface.

## 8. Work package 2: stored event masks

Optional (section 1): not scheduled. Do not start it without the owner's
word. If it is taken up, work package 0's event census comes first.

Tier: hard, with a reviewer briefed on stale masks. This adds derived fields
to the state, which the owner approved on 2026-11-28 (decision 1) on the
conditions below.

**Now.** `eventHeard` answers "does anything in reach listen to this event"
by loading, for each effect of up to four Pokémon scans, two sides and the
field, its `Condition` from a boxed vector and testing `cnEvents`. It runs at
every event point.

**Change.** Store the union of the masks where the effects are stored:

- `monHeard` on `Mon`: the union of `cnEvents` over its status condition, its
  volatiles, its ability and its item.
- On `Side`: one mask for `sConds` and one for `sSlotConds` (the scan reads
  slot conditions only through the Pokémon standing in the slot).
- On `Field`: the union over the pseudo-weathers, the weather and the terrain.

Each is `{-# UNPACK #-} !EvMask` (two words; `-funbox-small-strict-fields`
does not unpack it by itself). `eventHeard` becomes an OR of at most seven
masks and one test. Keep the scan as `eventHeardScan`: the property and the
debug build compare against it.

**Maintaining it.** A mask changes exactly when the set of effects changes:
writes of `monVolatiles`, `monStatus`, `monAbility`, `monItem`, `sConds`,
`sSlotConds`, `fPseudo`, `fWeather` and `fTerrain`. At main those are 8, 5, 7,
7, 7, 5, 4, 3 and 3 sites in `Engine.Dispatch`, `Engine.Turn` and
`Engine.Team`; count them again at your base. The mask needs the dex, so the
update is a function `refreshMonHeard :: Dex -> Mon -> Mon` (and the side and
field equivalents) that recomputes from scratch for that holder. A removal
cannot subtract from a union, and a holder has few effects. Changing an
effect's `EffectState` (a duration, a counter) does not change the mask.
`Engine.Team` sets the masks when it builds a Pokémon.

**Conditions (the owner's):**

- A hedgehog property, in both tiers: over random playouts, at every decision
  point, each stored mask equals the recomputed one.
- A cabal flag (reuse `census` or add `checkmemo`), off by default, under
  which `runEventFullMove` asserts that the stored answer equals
  `eventHeardScan` at every event point. Run the whole long tier once with it
  on before you report. A missed write site shows up at the first event where
  it matters.

**Things to check.**

- `Battle` derives `Eq`. The masks are a function of the rest of the state,
  so equality is unchanged as long as the invariant holds. Confirm that the
  parity test's comparison does not need the new fields, without editing it.
- A mask that is wrongly empty skips handlers and diverges. A mask that is
  wrongly full only costs time. When unsure at a write site, refresh.
- The scan's exact reach must be kept: an inactive side contributes nothing,
  the item counts only when `monItem /= noItem`, slot conditions count only
  for the Pokémon whose orig is the side's active one.

**Second level, only if the census asks for it.** `eventHeard` is true when
any effect listens under any prefix, so an event can be heard and still
collect nothing (a foe's `onSource...` handler when the foe is not the source,
for example). Storing the mask per prefix on each holder (five for a Pokémon)
would make the test exact, at ten words per Pokémon. Do it only if work
package 0 shows a large heard-but-empty share.

Acceptance: the two conditions above; long tier with the base's draw counts;
benchmark and instructions per step before and after on all three team sets.

## 9. Work packages 3 and 4

Work package 4 is optional and work package 3 is not planned (section 1):
neither is scheduled, and neither starts without the owner's word.

Each is hard tier. Work package 4 is justified by the baseline profile
(collection is about 13% of the time). Work package 3 is not: it would also
need a number from a later profile.

**3. Volatile presence bits.** `monVolBits`, 64 bits by `CondId` (57
constructors at the top of slice 10; a property must check the bound), beside
`monVolatiles`, so that "has this volatile" is one bit test where it is now a
vector scan (`effectState` for a volatile, `hardLocked`, `isSemiInvulnerable`,
`monSubstituteHp`, `hasVolatileId`). The ordered vector stays: insertion order
is observable. It is maintained at the same write sites as work package 2's
`monHeard`, under the same property and debug check, so if both are wanted
they are one change.

**4. Handler lookup and collection.**

- `condSpec` scans `cnHandlers`, a list, after the mask test: 2.2% of the
  time at main. A sorted unboxed key vector (`prefix * 128 + event`) beside a
  vector of specs would replace the list walk. A dense table per condition is
  too large (7 prefixes by 101 events).
- `findEventHandlers` calls the per-Pokémon collector once per applicable
  prefix: up to six passes over the same effects for one event, each loading
  the effect's `Condition` again. The collectors are about 10% of the time.
  One pass per Pokémon that tests all its applicable prefixes would do the
  same work, if the result is the same list in the same order. The order is
  Showdown's (`findEventHandlers`, battle.ts 1049-1116) and feeds the sort's
  tie groups, so it must not change.
- With work package 2's masks stored per prefix (its second level), a
  collector can skip a Pokémon with one test and never load its effects.
- Compiling `BRule` bodies to closures at load is not on the table without the
  lead: a closure stored in the dex must work for every chance monad, which
  brings the dictionary back.

## 10. Work package 5: state representation (lead only)

Not planned (section 1). The notes below are kept for the day the question
is reopened. Not for delegation until the lead and owner decide. The question
is whether copying the state dominates what is left after work packages 1 to
4. At main
it does not: constructors and arrays together are 31% of allocation, and that
includes handlers, lists and relay values. Work package 0's census gives the
inputs to ask again later: `modifyMon` and `modifySide` calls per step, and
the share of allocation that is `Mon`, `Side`, `Battle` and six-element
arrays. The options, least invasive first: a hot and cold split
of `Mon` (as `monTurn` already does for per-turn fields); fewer, batched
updates; a mutable or flat state inside one `step`, which meets the chance
monad and reopens `docs/architecture.md` section 9.

A smaller option in the same area, also a state-layout change: the
six-element vectors as `SmallArray`s (no card table, and no separate vector
header when unpacked), about 8 words per update in place of about 14
(`hs-alloc/REPORT.md`, question 7). The `SV.// [(o, m)]` in `modifyMon`
already compiles to one copy and one write.

The owner's preference (2026-11-28, stated as a preference and not a rule):
keep the state immutable, for the ergonomics of search; mutable state is
workable. So any option here keeps `step` a pure function from one immutable
battle value to the next, and confines mutation, if there is any, to the
inside of one `step`. Options that hand search a mutable state come last.

What comparable projects did (`hs-practice/REPORT.md`):

- Haskell interpreters and virtual machines that published performance work
  (the Plutus CEK machine, hevm, the Unison interpreter, a SAT solver) moved
  their hot state into `ST` or `IO` with unboxed arrays. All of them fixed
  laziness and closure allocation first.
- Haskell chess engines keep the position an immutable record of about 17
  words and copy it per move. A battle state is more than ten times larger.
- The design those two point to: the battle at a decision point is one
  immutable flat array; `step` copies it once into a mutable buffer, runs the
  turn in `ST`, and freezes it. Search forks by keeping the value. Undo logs
  (make and unmake) are not worth their risk.
- Nobody has published that design for a Haskell program under search, nor a
  polymorphic chance class over an `ST` step. It is an extrapolation.
- The ceiling careful authors report for branchy Haskell with mutable unboxed
  state is about 2 times C (a SAT solver against MiniSat).

## 11. Order and staffing (for the lead)

- Work package 0b (the compiler) first, then work package 0 on that
  compiler, one implementer. Work package 0's harness items (1 to 3) do not
  depend on the compiler and can go either side of it. Its pikapro item can
  run beside it as a researcher: no shared paths.
- Then work package 1: 1a and 1b first (the monad and the entry allocation),
  then the rest by measured share, unless work package 0's numbers at the top
  of slice 10 say otherwise.
- 1a changes every engine module's imports in its second step, so it runs
  alone and first. 1b follows it.
- The pass ends there. Work packages 2 and 4 are optional (section 1). If
  the owner takes them up: work package 2 takes one implementer and a
  reviewer, and work package 4 edits the same functions and follows it, with
  the same implementer if possible.
- In the rest of work package 1: 1c touches many lines across
  `Engine.Dispatch` and `Engine.Turn`, so it runs alone. 1d owns
  `Engine.Chance`, `Engine.Queue` and a test file and can run beside anything
  once 1a's first step is in. 1e to 1h edit the dispatcher's core and belong
  to one implementer. 1e's `eventHeard` item stays in scope while work
  package 2 is not scheduled.
- One PR per work package, with 1a, 1b, 1c and 1d each their own.
- Parallel implementers need the owner's approval for that split, with
  worktrees, as in slices 8 to 10.
- The PRs are stacked, with one long-tier run at the top.

## 12. What to report

For each item: what changed, the base and new steps/s (three interleaved
rounds), instructions per step and allocation per step on each team set, the
long tier's result and draw counts, and anything you found that this brief got
wrong. Say plainly when a change did not help.
