@.claude/delegation.md

# poke-sim

A Pokémon battle simulator in Haskell, built to sit under search and self-play
for an agent that plays Smogon Gen 9 OU. The order of work is fixed: an exactly
correct, fast simulator first, and no bot work until it exists.

## Commands

- Build: `cabal build all`
- Fast tests, for normal development:
  `POKESIM_TIER=fast cabal test --test-show-details=direct`. It replays every
  10th trace of each set, checks the trace pools in full, and runs the
  hedgehog properties at 100 tests each (the ones with coverage thresholds
  run on until those are decided, see `statistical` in `test/props/Main.hs`).
- Long tests, before a PR merges into main: `cabal test --test-show-details=direct`.
  It replays every trace and runs the properties at 2000 tests each. With
  `POKESIM_TIER` unset the tier is long, so the default is never the
  weaker run. Parity checks traces on several threads, by default half the
  processors and at most 8; set `POKESIM_JOBS` to change that (each thread
  takes about 150 MB).
- Test timings, wall clock after a build (measured 2026-11-27). Check
  `hostname` before you compare a run against them:

  | Machine | CPU | Traces | Parity threads | Fast | Long |
  | --- | --- | --- | --- | --- | --- |
  | `banana` (workstation) | Core Ultra 7 265K, pinned to P-cores 0-7 under `nice` | 37,200 packed | 8 | about 9 s (the parity test alone; the coverage checks stop when decided) | about 83 s |
  | `blueberry` (laptop) | i7-10710U, 12 threads | 9,000 JSON (before trace format v2) | 6 | about 10 s | about 190 s |
- Parity test only: `cabal test parity --test-show-details=direct`. It honours
  `POKESIM_TIER`.
- Benchmark: `cabal bench` (teams from `POKESIM_TRACES`, default
  `local/traces/slice0`). Showdown's own throughput on the same teams:
  `node tools/bench/showdown-bench.js . local/traces/slice3`.
- Record traces (generators write JSON to `local/record/<set>`; pack each set
  into `local/traces` afterwards, below): `node tools/oracle/gen-slice0.js local/record/slice0 500`,
  then `node tools/oracle/gen-slice0.js local/record/slice0 300 1 gen9ou struggle`,
  then `cabal run -v0 engine-pool > local/traces/slice1-pool.json` and
  `node tools/oracle/gen-slice1.js local/record/slice1 600 local/traces/slice1-pool.json`,
  then `cabal run -v0 engine-pool > local/traces/slice2-pool.json`,
  `node tools/oracle/gen-slice2.js local/record/slice2 600 local/traces/slice2-pool.json`
  and `node tools/oracle/gen-slice2.js local/record/slice2 300 local/traces/slice2-pool.json 1 struggle`,
  then `cabal run -v0 engine-pool > local/traces/slice3-pool.json` and
  `node tools/oracle/gen-slice3.js local/record/slice3 1500 local/traces/slice3-pool.json`,
  then `cabal run -v0 engine-pool > local/traces/slice4-pool.json` and
  `node tools/oracle/gen-slice4.js local/record/slice4 1500 local/traces/slice4-pool.json`,
  then `cabal run -v0 engine-pool > local/traces/slice5-pool.json` and
  `node tools/oracle/gen-slice5.js local/record/slice5 1200 local/traces/slice5-pool.json`,
  then `cabal run -v0 engine-pool > local/traces/slice6-pool.json` and
  `node tools/oracle/gen-slice6.js local/record/slice6 2500 local/traces/slice6-pool.json`,
  then for slice 7 (step 4), each phase from a fresh pool:
  `cabal run -v0 engine-pool > local/traces/slice7X-pool.json` and
  `node tools/oracle/gen-slice7X.js local/record/slice7X N local/traces/slice7X-pool.json`
  for X = a, b, c, e with N = 1000, d with 600 and f with 2000. Sets 7a to 7e
  were each recorded from the pool of their own phase branch, built in
  parallel. 7f was recorded from the stacked engine and covers their
  interactions.
  Then for slice 8 (the abilities), the same way:
  `cabal run -v0 engine-pool > local/traces/slice8X-pool.json` and
  `node tools/oracle/gen-slice8X.js local/record/slice8X N local/traces/slice8X-pool.json`
  for X = a, c, d, e, f with N = 1000, b with 1200 and g with 2000. Sets 8a
  to 8f were each recorded from the pool of their own phase branch, built in
  parallel. 8g was recorded from the stacked engine and covers their
  interactions.
  Then for slice 9 (the rest of the whitelist), the same way:
  `cabal run -v0 engine-pool > local/traces/slice9X-pool.json` and
  `node tools/oracle/gen-slice9X.js local/record/slice9X N local/traces/slice9X-pool.json`
  for X = a, b, d, f, g, h, i with N = 1200, c with 1500, e with 1000 and j
  with 2500. Sets 9a to 9i were each recorded from the pool of their own
  phase branch, built in parallel. 9j was recorded from the stacked engine and
  covers their interactions; its generator repairs a scripted choice that
  Showdown rejects instead of cutting the script.
  Then for slice 10 (full Gen 9), the same way:
  `cabal run -v0 engine-pool > local/traces/slice10X-pool.json` and
  `node tools/oracle/gen-slice10X.js local/record/slice10X N local/traces/slice10X-pool.json`
  for X = a, b, e with N = 1500, c, d, f, g, h, i, j, k with N = 1200, x with 1000 and z with 3000. Sets 10a to 10k and 10x were each recorded from the pool of their own phase branch,
  built in parallel. 10z was recorded from the stacked engine and covers their interactions (and
  holds Baton Pass, Shed Tail, Dancer, Metronome and the last moves); its generator re-records a
  battle that would leave a Substitute with fractional HP (the owner's recorded exception) and
  repairs a scripted choice that Showdown rejects instead of cutting the script.
  The parity test can read a JSON set directly
  (`POKESIM_TRACES=local/record`) while it is being debugged. Once it passes,
  pack it: `cabal run -v0 trace-pack -- pack local/record/<set> local/traces/<set>`
  (see `docs/oracle-testing.md`, "Trace format v2"), and delete its JSON.
  When the engine accepts more moves, abilities or items, re-record only the
  newest slice's set, from a fresh pool. Earlier sets stay as recorded: their
  pools are still accepted, and the long tier's coverage check needs every
  accepted move, species, ability and item in some trace's teams, which the
  newest set supplies.
- Re-export game data: `node tools/oracle/export-dex.js`
- Regenerate the usage whitelist: `node tools/usage/gen-whitelist.js YYYY-MM`.
  It caches the stats under `local/usage/`.
- Whitelist coverage report: `cabal run whitelist-report`

Toolchain: GHC 9.4.8, cabal 3.14, Node 22.18 or newer.

The parity test needs the pinned Showdown checkout and recorded traces, both
under `local/`. If either is missing, set them up from `docs/oracle-testing.md`.

## How correctness is defined

Pokémon Showdown is the referee: version 0.11.11, commit `c7fa6f1`, format
`gen9ou`. Given the same teams, choices and random draws, the engine must make
the same draws in the same order and reach the same state at every decision
point. A change to engine behaviour is verified by the parity test passing, and
by nothing else.

- When a trace diverges, read the Showdown source under `local/showdown/sim/`
  to learn what it does. Do not guess from game knowledge; Showdown differs
  from the cartridge games and from intuition.
- Never loosen the parity test to make it pass: no skipped traces, no ignored
  fields, no tolerance on draw counts.
- Use `gen9ou`, not `gen9customgame`, as the reference format. Custom Game uses
  different number truncation.

## Tests and merging

- Write Haskell tests with hedgehog, in `test/props/`. Properties check
  invariants, never expected values written by hand or taken from the engine.
  Expected battle results come only from Showdown traces.
- Run the fast tier while developing. The long tier gates every merge into
  main.
- Every merge into main is a PR. A stack of PRs needs one long-tier run, at the
  top of the stack. If it fails, find the PR in the stack that broke it and fix
  that PR.
- A new test goes in both tiers, with a smaller count or sample in fast. Within
  a trace or property, the fast tier never skips a check that the long tier
  makes, it only runs fewer cases. The one exception is a check over the whole
  corpus, which a sample cannot make. That check runs in the long tier only.
  Today that is the requirement that every accepted move and species appears
  in some trace's teams.
- `cabal.project` sets `tests: True`. Without it the solver cannot fit hedgehog
  into the plan.

## Things that are not obvious from the code

- `data/gen9/` is generated from the pinned Showdown by
  `tools/oracle/export-dex.js`; regenerate it, never edit it by hand.
  `data/usage/gen9ou.json` is the usage whitelist, generated by
  `tools/usage/gen-whitelist.js`; regenerate it, never edit it by hand.
- `local/` is gitignored. It holds the Showdown checkout (`local/showdown`,
  read-only), the packed trace corpus and the pool files (`local/traces`,
  about 255 MB for the current 23,800 battles), and JSON sets being recorded
  (`local/record`). Write throwaway scripts elsewhere.
- Scope is everything legal in Gen 9 (Showdown's gen9 dex, Ubers and OU bans
  included). Do not implement mechanics for other generations or build a
  generation-agnostic framework.

## Further reading

Read these when the task touches them; they are not loaded automatically.

- `docs/architecture.md`: the engine's design decisions and the reasons.
- `docs/oracle-testing.md`: setting up Showdown, recording traces, the trace
  format, debugging a divergence.
- `docs/roadmap.md`: what is done, in progress and next.
- `docs/research.md`: prior work and the planned method for the bot, with
  sources.

## Project delegation notes

- Keep in the lead (unresolved judgment specific to this project):
  - The parity contract: what the parity test checks, the trace format, and the
    tools under `tools/oracle/`. An implementer who thinks the test or a trace
    is wrong reports it with evidence and does not change it.
  - The reference pin: Showdown version, commit and format, and re-exporting
    `data/gen9/`.
  - The engine's public interface and state layout: `newBattle`, `request`,
    `legalChoices`, `step`, the `MonadChance` class, and what the battle state
    may contain.
  - The turn loop's structure: adding, removing or reordering event points, and
    any change to where sorts and draws happen that is not forced by a specific
    Showdown code path.
  - The rule vocabulary: adding a rule kind, and choosing between a rule and a
    hand-written escape hatch for a mechanic.
  - Scope: what a slice covers, and what the usage whitelist includes.
  - Any trade of exactness for speed, such as skipping draws that cannot affect
    the outcome.

  Delegate freely once these are settled for the task: implementing a mechanic
  against recorded traces, tracking down a divergence, and benchmark-backed
  optimisation that leaves draws and state unchanged.
