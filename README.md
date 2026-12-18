# poke-sim

A Pokémon battle simulator in Haskell that reproduces
[Pokémon Showdown](https://github.com/smogon/pokemon-showdown)'s Gen 9 singles
draw for draw, and is built to run fast enough for game-tree search and
self-play.

The long-term goal is an agent that plays Smogon 6v6 Gen 9 OU at the highest
level. The simulator comes first: no bot work starts until it is exact and fast.

## Status

The engine covers all of Gen 9 singles: every species, move and item legal in
Showdown's Gen 9 dex, and every ability a legal Pokémon can have. Gen 9 singles
parity is declared: a campaign of 20,000 battles from random legal teams found no
engine divergence.

- **Coverage:** the engine accepts 912 species, 688 moves, 274 abilities and
  250 items: everything legal in Showdown's Gen 9 dex (Ubers and OU bans
  included), and every ability a legal Pokémon can have. That includes the whole
  Gen 9 OU usage whitelist (102 species, 300 moves, 85 abilities, 71 items, 19
  Tera types).
- **Correctness:** the engine replays 92,570 recorded Showdown battles in 56
  trace sets, among them the random-team campaign's 20,000 (validated random
  sets, Showdown's Random Battle and Battle Factory teams). The long test tier
  checks 7,795,075 decision points and 14,763,841 random draws, all identical
  to Showdown's. Released as `v0.1.0.0`.
- **Per-player view:** for each player the engine produces the typed lines of
  that player's channel and the request that player is sent (`Msg`, `renderMsg`,
  `parseMsg`, `projectChannel`, `Logged`, `requestView`, `offeredChoices`, the
  `ChoiceRejected` outcome of `step`), so a bot's encoder sees the same
  messages in self-play and, parsed from Showdown's text, in live play. The
  parity test compares every line of every channel, every request and every
  rejected choice of 16,501 of those battles. Plain playouts pay nothing for
  it; `Logged Sample`, which builds the messages, is 4.3% more instructions.
- **Speed:** about 1,470 battles/s and 99,800 decision steps/s on one P-core of
  the workstation (Core Ultra 7 265K), and about 1,710 battles/s and 116,100
  steps/s with the opt-in LLVM build (`cabal bench`, frozen set: campaign
  teams, 100 team pairs). Eight processes on eight P-cores run about 9,000
  battles/s natively. The speed pass (#70 to #78) took the engine to 2.1 times
  its speed at `v0.1.0.0` (2.4 times with LLVM), with draws and state unchanged.
- **Scope:** full Gen 9 singles, meaning everything legal in Showdown's Gen 9
  dex, Ubers and OU bans included. Doubles is out of scope.
- **Not started:** the bot.

Order of work: slice 10, a broad random-team campaign, a speed pass and the
per-player view are done. Next is the bot, starting with its remaining simulator prerequisite
(Showdown seed compatibility; the per-player view is done). How each slice got here is in the
[changelog](CHANGELOG.md).

One recorded exception to the parity test: Metal Burst or Comeuppance into a
Substitute can leave it at a fractional HP in Showdown. The trace format and the
engine use integers, so the generators re-record those seeds instead of checking
them.

See [docs/roadmap.md](docs/roadmap.md).

## How correctness is defined and tested

Showdown 0.11.11 (commit `c7fa6f1`, format `gen9ou`) is the referee. Given the
same teams, the same choices and the same random draws, the engine must make the
same draws in the same order as Showdown and reach the same state at every
decision point.

Battles are recorded on a pinned Showdown build with every draw captured, then
replayed through the engine. Any difference in a draw range, a draw result, a
legal choice or a state field is a failure. The test is never loosened to make
it pass.

Tests come in two tiers. The fast tier replays every 10th trace of each set and
runs the property tests at 100 cases each. The long tier replays every trace and
runs the properties at 2,000 cases each. On the workstation the fast tier takes
about 81 s and the long tier about 228 s, with 8 parity threads.

See [docs/oracle-testing.md](docs/oracle-testing.md).

## Getting started

Requirements: GHC 9.10.3, cabal 3.14, and Node 22.18 or newer for the reference
tooling.

```sh
cabal build all
```

The parity test needs two things under `local/`, which is not committed:

1. **The pinned Showdown checkout** (`local/showdown`). The commands are in
   [docs/oracle-testing.md](docs/oracle-testing.md), "Setting it up".
2. **The trace corpus** (`local/traces`), about 1.2 GB on disk once packed. It is not
   distributed. Record it with the generators, one set at a time, following the
   table in [docs/oracle-testing.md](docs/oracle-testing.md), "Recording
   traces", then pack each set with `trace-pack`.

Then:

```sh
# fast tier, for development
POKESIM_TIER=fast cabal test --test-show-details=direct

# long tier (the default when POKESIM_TIER is unset), before merging into main
cabal test --test-show-details=direct

# the parity test alone
cabal test parity --test-show-details=direct

# one-core playout benchmark; teams from POKESIM_TRACES, default local/traces/slice0
POKESIM_TRACES=local/traces/slice9j cabal bench

# the frozen set's fixed-work run (exact instruction and allocation counts)
POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100 \
  POKESIM_BENCH_BATTLES=3600 taskset -c 1 $(cabal list-bin bench:playouts)
```

The opt-in LLVM build (`cabal build -f llvm --builddir dist-llvm`, about 12%
faster, about 2.7 times slower to build, needs `llc` and `opt`; its own
builddir keeps the default build valid) and the profiling recipes are in
[docs/profiling.md](docs/profiling.md).

Parity checks traces on several threads, by default half the processors and at
most 8. Set `POKESIM_JOBS` to change that; each thread takes about 150 MB.
Showdown's own throughput on the same teams:
`node tools/bench/showdown-bench.js . local/traces/slice9j`.

## C API and Python

`libpokesim.so` (`cabal build flib:pokesim`) is a small C API over the public `Engine` and `Engine.Snapshot` modules, and `python/pokesim` a Python package over
it (cffi, no compiler step): create, step, fork and batch battles, and play one as a player would, with the actions its request offers,
its channel of the log (Showdown's text and typed messages) and its request. The header is `include/pokesim.h`; the description, with
the action space, the two masks (what the request offers, what the engine accepts), the binary message encoding and threading, is
[docs/ffi.md](docs/ffi.md).

```sh
cabal build flib:pokesim
python3 -m unittest discover python/tests      # the library is found through `cabal list-bin`; or set POKESIM_LIB
taskset -c 1 python3 python/bench_random.py
```

## Layout

| Path | Contents |
|---|---|
| `api/` | The public library: the `Engine` module, and `Engine.Snapshot` (a flat numeric export of the battle state and the static dex tables). |
| `src/Engine/` | The internal library (`poke-sim:internal`): state, turn loop, event dispatcher, rule vocabulary, damage, data tables. Tests, benchmark and tools use it; nothing outside the package can. |
| `test/parity/` | The parity test against recorded Showdown traces. |
| `test/props/` | Hedgehog property tests of engine invariants. |
| `test/trace/` | The typed trace model and its packed binary format (trace format v2). |
| `bench/` | The playout benchmark. |
| `ffi/`, `ffi-export/`, `cbits/`, `include/`, `python/` | The C ABI (`poke-sim:ffi`, `libpokesim.so`, `pokesim.h`) and the Python bindings. |
| `tools/oracle/` | Node scripts that record Showdown battles, generate trace sets and export its data. |
| `tools/engine-pool/`, `tools/trace-pack/`, `tools/whitelist-report/` | Haskell tools: the list of what the engine accepts, trace packing, whitelist coverage. |
| `tools/usage/`, `tools/bench/` | The usage whitelist generator and the Showdown throughput benchmark. |
| `tools/profile/` | Scripts that aggregate `perf` and ticky profiles of the benchmark. |
| `data/gen9/` | Game data exported from the pinned Showdown build. |
| `data/usage/` | The Gen 9 OU usage whitelist. |
| `docs/` | Design, testing, roadmap and research notes. |
| `local/` | Not committed: the Showdown checkout, recorded battles and packed traces. |

## Documentation

- [Architecture](docs/architecture.md): the engine's design decisions.
- [Testing against Showdown](docs/oracle-testing.md): setup, tools, the corpus
  recipe, trace format, debugging.
- [Handler design log](docs/handlers.md): how abilities, items, moves and
  conditions run on the event dispatcher, slice by slice.
- [C ABI and Python](docs/ffi.md): the shared library, its header, the message encoding, the Python API.
- [Roadmap](docs/roadmap.md): done, in progress, next.
- [Profiling](docs/profiling.md): measuring and profiling the engine.
- [Speed-pass brief](docs/speed-pass-brief.md): the implementers' brief for the
  speed pass, kept as a record.
- [Changelog](CHANGELOG.md): what each merged slice added.
- [Research notes](docs/research.md): prior work and the planned method for the
  bot.

## Licence

BSD-3-Clause. See [LICENSE](LICENSE).

Game data under `data/` is exported from Pokémon Showdown, and the engine ports
the mechanics of Showdown's simulator. Showdown is MIT licensed; its copyright
and permission notice is reproduced in [LICENSE](LICENSE). Pokémon is a trademark of Nintendo, Creatures Inc. and GAME FREAK
inc.; this project is not affiliated with them.
