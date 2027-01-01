# Profiling and measuring the engine

Recipes written for the speed pass (done 2026-11-29), kept for measuring any
later change. All of them run the benchmark (`bench/Main.hs`) in
its fixed-work mode, so two runs do exactly the same work and instruction and
allocation counts are exact. Check `hostname` and pin to one core. Other jobs
make steps/s noisy; instructions and bytes per step are not.

State the back end with every number: native code generator (the default) or LLVM (`cabal build -f llvm --builddir dist-llvm`,
needs `llc` and `opt` on the path). LLVM cuts instructions per step by 12 to 14% and leaves bytes per step unchanged, so figures from the two
are not comparable. Compare a change against a base built the same way.

## The fixed-work run

The frozen set is `local/traces/campaign` (20,000 random legal teams), with 100
team pairs. Environment:

| Variable | Meaning |
| --- | --- |
| `POKESIM_TRACES` | trace set whose teams are used (default `local/traces/slice0`) |
| `POKESIM_BENCH_TEAMS` | how many team pairs, taken in trace-name order (default 20) |
| `POKESIM_BENCH_BATTLES` | play exactly this many battles from the fixed seed; without it the run is timed (`POKESIM_BENCH_SECONDS`, default 5) |

```
export POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100
B=$(cabal list-bin bench:playouts)
POKESIM_BENCH_BATTLES=3600 taskset -c 1 $B
```

3600 battles (36 passes over the 100 teams, 244,446 steps) take about 4.3 s of
wall clock on one P-core of banana at main `475553e`, native build: about 1.8 s
of start-up and 2.5 s of playouts. Output: the two lines every tool reads (`battles: ...`,
`battles/s: ...`), then bytes allocated per step and the GC share of CPU time
around the playout loop only (from `GHC.Stats`; the benchmark is built with
`-T`), then an `exact:` line with battles, steps and allocated bytes, which two
runs with the same N must repeat to the digit.

### Instructions per step

Start-up (loading the dex and teams) costs a fixed number of instructions
(23.7 G on the frozen set at `475553e`). Run with N = 0 as well and subtract, or use two
values of N:

```
for N in 0 3600; do
  perf stat -x, -e cpu_core/instructions/u -o /tmp/ps$N.txt env POKESIM_BENCH_BATTLES=$N taskset -c 1 $B
done
```

Instructions per step = (instructions at 3600 - instructions at 0) / steps at
3600 (the `exact:` line). `cpu_core/` is the P-core PMU of the 265K; on another
CPU use `perf list` for the name.

Stability of the numbers on the frozen set (main `475553e`, native, 2026-11-29):
instructions per step were 125.5k for N = 1000 to 2000, 125.2k for 2000 to 4000,
125.4k for 0 to 3600 (spread 0.3%, mostly the start-up difference); bytes per step
54.0k all three times; steps per battle 66.7 to 69.5 in blocks of 1000 battles.
(At #70, before the rest of the pass, the same runs gave 217.3k to 217.4k
instructions and 127.1k to 127.5k bytes per step.)
The steps per battle depend on N because the random seed is fixed and the draws
continue; compare runs at the same N.

## The damage query benchmark

`bench:damage` (`bench/Damage.hs`) plays seeded random battles on the same teams and, at every move decision point (both players
choose a move), asks `damageQuery` for every move slot of both players, and for its Tera variant where the request offers one. It
is fixed work too: `POKESIM_BENCH_BATTLES` (default 1000) battles from the fixed seed, and `POKESIM_BENCH_MODE`: `off` (play and
build the cells, ask nothing), `full` (`damageQuery`, the default) or `range` (`damageRange`, the internal function that answers the
greatest and the least of the 16 rolls; the `range checksum` of the `exact:` line is the same in `full` and in `range`). The queries do not touch the generator, so every mode plays the
same battles. The playout and the cells of a battle are made outside the timed region; the timed region is the queries alone, and
the benchmark prints its seconds, queries/s, microseconds and bytes allocated per query (`GHC.Stats`), the queries by outcome, and
the `exact:` line (counts, a checksum of every number returned, bytes) that two runs of the same N and mode repeat to the digit and
that must not change under an optimisation of the query.

```
export POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100
D=$(cabal list-bin bench:damage)
for M in off full range; do
  perf stat -x, -e cpu_core/instructions/u -o /tmp/pd_$M.txt env POKESIM_BENCH_MODE=$M taskset -c 2 $D
done
```

Instructions per query = (instructions of `full` - instructions of `off`) / queries (the `queries` count on the `exact:` line). The
`off` run holds the start-up and the playouts, which the subtraction removes exactly.

Baseline at main `847600c`, native build, banana, N = 1000: 60,097 decision points, 465,813 queries (281,226 with rolls, 170,247
none, 14,146 immune, 194 unsupported), 232.3 G instructions over `off`, so 498.7k instructions per query, 319 kB allocated per
query, 29.4 microseconds per query (an average over the outcomes: a status move leaves before any engine code, a damaging one costs
about 50).

After the optimisation of the query's path (native build, N = 1000, same 465,813 queries and the same `exact:` line):

| | `full` (`damageQuery`) | `range` (`damageRange`) |
| --- | --- | --- |
| baseline `847600c` | 498.7k instructions, 319 kB, 29.4 microseconds | (the function did not exist) |
| `-fspecialise-aggressively` in `Engine.DamageQuery` | 299.1k, 84.0 kB, 13.6 | 23.7k, 6.9 kB, 1.35 (41.8k, 24.0 kB, 2.80 before) |
| a chance monad that returns an unboxed sum | 287.3k, 72.7 kB, 12.9 | 22.9k, 6.1 kB, 1.32 |
| the roll draw forks (the prefix of `getDamage` runs once for the 16 rolls), the preparation in direct style | 124.6k, 73.6 kB, 7.3 | 19.8k, 9.4 kB, 1.29 |

The playout benchmark does not move (125.7k instructions and 53.0 kB per step, the same `exact:` line, before and after). The
remaining query time, by symbol with the `off` run subtracted: event dispatch (the `eventHeardMasks` scan, the handler lookups and the
specialised dispatch code) about half of `range` and 55 to 60% of `full`, the damage arithmetic 7 to 14%, the garbage collector 8 to 10%.

## The damage batch benchmark

`POKESIM_BENCH_MODE=batch` of `bench:damage` plays the same seeded battles and asks `damageBatch` for a full view at every decision point of every request
kind (team preview and switch requests included): every move of every Pokemon not fainted, of each side, against every foe Pokemon not fainted (288 cells at
most). It asks twice, with the sides as they are and with each side's own sets with the nature and EVs of every set, the item of every set and the ability of a
third of them changed by a rule of the pair and the member (`replaceTeam` in the benchmark), and it times the engine's switch (`hypotheticalSwitch`) alone for
every pair of entering Pokemon a view has. The playouts, the cells and the replacement teams are made outside the timed regions. It prints microseconds and
bytes per view and per cell, the switch states per view (the states `damageBatch` builds: one for each distinct pair of entering Pokemon, from `viewSwitches`), the
number of those that drew (stand-ins), microseconds per switch, the outcomes, and an `exact:` line with the counts and a checksum of every row that two runs of the
same N repeat to the digit.

```
export POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100
POKESIM_BENCH_MODE=batch taskset -c 2 $(cabal list-bin bench:damage)
```

Native code generator, banana, N = 1000 (69,527 views: 10,233,889 cells, 147.2 per view on average because Pokemon faint and teams are not always of six):

| | real sets | replaced sets |
| --- | --- | --- |
| microseconds per full view | 353.5 | 369.1 |
| microseconds per cell | 2.40 | 2.51 |
| bytes allocated per view | 2.49 MB | 2.56 MB |
| outcomes (cells) | ok 6,165,164, stand-in 78,361, none 3,594,884, immune 292,714, unsupported 4,520, invalid 98,246 | ok 6,099,513, stand-in 127,797, none 3,575,657, immune 323,308, unsupported 14,616, invalid 92,998 |

(Other runs on this machine, partly loaded by other jobs, gave 339 and 350 microseconds before the turn-finishing path was moved out of the specialised module; the figures move by several
percent with the load, the counts do not.)

The engine's switch on a copy under `Prep` (the switch actions sorted as a turn sorts them, each with its tail, the queued `runSwitch`, and the engine's end of turn where the hit is read in the
next turn): 25.3 switch states per view (1,757,159 in all: a pair with one Pokemon coming in at a move request has a state for each direction, and an active Pokemon that the request replaces has none), of which 1,312,367 ran the end of turn,
10,603 of those the residual phase as well (a slow pivot's request, finished by the engine's own turn loop, which runs through the monad's dictionary), 10,675 (0.6%) were left at a switch request of
their own by the entry (their cells are invalid) and 21,985 drew (1.2%; the cells of those are the stand-in). A switch alone costs 4.77 microseconds on average (3.04 before the actions were
queued and sorted, and the slow pivot's residual phase was run), so the switches are about 120 microseconds of a view's 354. The rest is the cells, about 1.6 microseconds each over all outcomes,
which is `damageRange`'s cost (1.29 microseconds per query in `range` mode on the move decision points) on cells that are mostly damaging. The replaced sets cost 15 microseconds a view:
`replaceSets` and the check of each Pokemon's stored stats run once per call.

The target is 150 microseconds per full view. A view of the average 147 cells is 355, 2.4 times that; a view of six Pokemon against six (288 cells, about 36 switch states with their end of turn)
would be about 700, 4.7 times over. Where the time goes, a `-g` build (`--builddir=dist-g`, `cabal build bench:damage ... --ghc-options="-g -fexpose-internal-symbols"`) of the run at N = 300 under
`perf record` and `tools/profile/agg.py`, taken before the end of turn was added: 74.6% engine code, 18.6% the runtime system (the garbage collector: `evacuate` 7.8%, `scavenge_block` 2.7%,
`stg_gc_noregs` 2.1%), the rest libc and containers. By symbol: `Engine.Heard.eventHeardMasks` (the scan that decides whether an event has a handler on the field) 14.2%, handler collection
(`pokemonHandlersOnto` 5.6%, `sideHandlersOnto` 1.3%, `activeHandlersOnto` 0.7%, `monHandler` 0.7%, `fieldHandlersOnto` 0.7%, `findEventHandlers` 0.7%) about 9.7%, `prepareQuery` 3.1%,
`moveTryHit` 2.5%, the batch's own `damageBatch` 2.4% (the grouping and the rows). The damage arithmetic (`Engine.Damage`: `typeMod`, `baseDamage`, `hitTypeMod`, `monTypes` and the like)
is under 4% together. That is the event dispatch of the turn loop's structure, as the `range` profile above found: further gains need the dispatch itself, since the work of a cell (its
attacker, defender and move) is not shared with another cell's, which is not part of the batch.

### The field mode

`POKESIM_BENCH_MODE=field` measures the call of a caller that asks only for the pairs in which the attacker or the defender is on the field (is its side's active
Pokemon), not the pairs of two benched Pokemon. At team preview, where nothing is active yet, each side's lead stands for its active Pokemon (the Pokemon its slot order
brings in first, which is the one `damageBatch` brings in at preview). The cells are those of the full view that qualify (every move of the attacker, both directions of each pair,
without Terastallization, as in `batch`), and there are two `damageBatch` calls per decision point, with the sides as they are and with the replaced sets of `batch`. The figures are
per call: cells per call, microseconds per call and per cell, bytes allocated per call, the switch states per call (the states those cells reach) and microseconds per switch, the outcomes and
an `exact:` line built as `batch`'s. Outside the timed regions the benchmark also asks the full view and checks that each row of a call is the full view's row of the same cell (it prints
the number of rows that differ, and stops with an error unless it is 0). The modes `batch`, `full` and `range` are unchanged.

```
export POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100
POKESIM_BENCH_MODE=field taskset -c 2 $(cabal list-bin bench:damage)
```

## Line-level profile

A `-g` build in its own build directory (never mix it into `dist-newstyle`;
`/dist-*/` is gitignored). `-fexpose-internal-symbols` gives local closures their
own symbols, so a profile by symbol can split `Engine.Turn`'s specialised
dispatcher:

```
cabal build bench:playouts --builddir=dist-g --ghc-options="-g -fexpose-internal-symbols"
G=$(cabal list-bin bench:playouts --builddir=dist-g)
taskset -c 1 perf record -q -e cpu_core/cycles/u -F 5000 -o /tmp/perf.data env POKESIM_BENCH_BATTLES=3600 $G
```

Run it from the repository root (the benchmark reads `local/traces` by relative
path). Then:

```
# by source line and by top-level function (needs llvm-addr2line)
python3 -I tools/profile/lines.py /tmp/perf.data $G .
# by symbol, grouped into engine, rts, libc, base
perf report -i /tmp/perf.data --no-children --sort sym --stdio > /tmp/flat.txt
python3 -I tools/profile/agg.py /tmp/flat.txt
```

`lines.py` maps instruction addresses to `file:line` through the DWARF info, and
puts each line under the last `name ::` signature above it in `src/Engine/<file>`.
Time spent in the runtime system and in code without line info is under `??`
(about 37% on the frozen set at #70, mostly `evacuate` and `scavenge_block`). The
start-up (dex load) is in the profile too, a few percent at N = 3600.

Does `-g` change the work? Fixed-work mode answers it exactly. On the frozen set at
N = 3600, at #70 (before the rest of the speed pass), the plain build runs 217,397 instructions per step and the build with
`-g -fexpose-internal-symbols` 214,935, 1.1% fewer; allocated bytes are identical
to within 0.003% (31,129,231,360 against 31,128,475,984). So the profile is of
the same program, to about a percent, but compare instruction counts only
between builds with the same flags.

## Allocation by closure (ticky)

```
cabal build bench:playouts --builddir=dist-ticky --ghc-options="-ticky -ticky-allocd -ticky-dyn-thunk"
T=$(cabal list-bin bench:playouts --builddir=dist-ticky)
for N in 1000 3600; do POKESIM_BENCH_BATTLES=$N taskset -c 1 $T +RTS -r/tmp/t$N.ticky; done
python3 -I tools/profile/ticky.py /tmp/t3600.ticky <steps at 3600> /tmp/t1000.ticky <steps at 1000> -n 40
```

The steps are on each run's `exact:` line. Two runs and a subtraction cancel the
start-up allocation exactly; with one run, give only the first two arguments
(start-up is then included in the bytes). Ticky does not change the allocation
(`exact:` bytes are the same as in the plain build).

`ticky.py` prints two tables: one row per closure, and the closures summed under
their enclosing top-level binding. Columns: share of all ticky-counted bytes,
bytes per step, entries per step, bytes per call (allocation of the closure's own
code divided by its entries), and bytes per step of that closure itself allocated
by someone else (`-ticky-allocd`; this is how a thunk or a lambda is charged to
its allocator). Names are the specialised ones (`Engine.Turn.$s$wfutureSightTry...`
is the specialised `runEventFullMove` group); the ids in braces match
`-ddump-stg-final`. Ticky counts about 5% fewer bytes than the RTS (array
primitives are not attributed), so its kB/step is a little below the benchmark's.

## Timed throughput

```
POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100 taskset -c 1 $B
```

Three rounds, base and change interleaved; report the range. Put `uptime`
beside steps/s.

## The stored event masks and the `checkmemo` flag

`eventHeard` (`src/Engine/Heard.hs`) answers "does anything in reach listen to this event" from masks stored on each
Pokemon (`monHeard`), side (`sCondsHeard`, `sSlotHeard`) and the field (`fHeard`). Every write of a Pokemon's
status, volatiles, ability or item, of a side's conditions or slot conditions and of the field's weather, terrain or
pseudo-weathers recomputes the holder's mask (`refreshMonHeard` and its kin). A property checks every stored mask at every
decision point of the random playouts (`checkBattle`). The `checkmemo` cabal flag (off by default, and then not compiled)
also makes every event point compare the stored answer with the scan's (`eventHeardScan`). A change that writes one of
those fields has to refresh the mask, and one whole long-tier run with the flag on shows whether it did:

```
cabal test --flags=checkmemo --builddir=dist-checkmemo --test-show-details=direct
```

Hand-written tests build states by writing those fields directly; they refresh the masks with `refreshHeard`
(`test/props/Main.hs`: `runEng`, `evalEng` and `execEng` do it on entry, and a test that compares a state with the one the
engine returns refreshes the state it compares against).
