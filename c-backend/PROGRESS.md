# Progress of the C backend

Machine: `blueberry` (Core i7-10710U), one pinned core, governor `powersave` (`balance_performance`). Design: `DESIGN.md`. Every number here comes from a run.

## Scoreboard

| | Haskell | C | |
| --- | --- | --- | --- |
| Decision steps/s, one core (median of 5) | 39,007 | 648,620 | 16.6 times |
| Battles/s (median of 5) | 574 | 9,539 | 16.6 times |
| Instructions per step (valgrind) | 117,180 | 12,017 | 9.8 times fewer |
| Instructions per battle | 8.04 M | 0.82 M | 9.8 times fewer |
| Bytes allocated per step | 53.9 kB | 0 | |
| Cloning a battle | | 152 ns | |
| `sizeof(ps_battle)` | | 6,208 bytes | |
| Damage query, active pair: 16 queries a position (median of 5) | 124.9 us | 4.29 us | 29.1 times |
| Damage batch, full matrix: 296 cells a position (median of 5) | 806.2 us | 54.2 us | 14.9 times |

2026-12-31, the runs of the two engines in turn on core 5 with the machine otherwise idle. All runs, steps/s: Haskell 39,036, 38,884, 38,931, 39,007, 39,120
(3,600 battles each); C 649,682, 648,620, 648,386, 650,744, 547,825 (36,000 battles each; the last one was disturbed).

Both play the same battles: the 100 first team pairs of `local/traces/campaign`, the same generator, seed and way of choosing. 3,600 battles are 244,446 steps in
both. The Haskell side is `bench:playouts`; the C side is `bench_playouts`, built with `gcc -O3 -march=native -flto` (now `make bench NATIVE=1 LTO=1`; the library's
default is a portable `-O3`, which has not been timed). The times were taken before the changes of "After an audit" below, with a battle of 6,192 bytes. Instructions are the difference between 400
battles (27,429 steps) and none. The rate depends on the load and the clock: with other work running, nearly final builds gave 300,000 to 560,000 steps/s.

What tuning did, in instructions per step: 18,920 as ported; 17,877 with link-time optimisation; 13,375 with one inline test of all masks before an event; 12,009
with the active Pokemon's masks by prefix. In time, side by side, the tuned engine was 1.4 times as fast as the ported one. Profile-guided optimisation gained
nothing and is not used.

### The damage query

2026-12-31, core 5, the engines in turn with pauses so that the clock did not drop. `c-oracle damage-bench` and `bench_damage` play the same battles (the team pairs above,
uniformly random choices, seed 20240601), ask the same questions at every decision point where both players choose a move, and print the same checksum of every number answered.

| Workload | Haskell, us a position | C, us a position | | Haskell, instructions | C, instructions | |
| --- | --- | --- | --- | --- | --- | --- |
| Active pair, `damageQuery`: 4 slots, 2 players, without and with Terastallization | 124.9 | 4.29 | 29.1 times | 54,948 a query | 2,293 a query | 24.0 times |
| The same questions, `damageRange` | 21.5 | 2.46 | 8.7 times | 11,029 a query | 1,016 a query | 10.9 times |
| Full matrix, `damageBatch`: 288 cells and the active pair's 8 with Terastallization | 806.2 | 54.2 | 14.9 times | 14,751 a cell | 1,710 a cell | 8.6 times |

Time is over 5,990 positions (1,311 for the matrix), instructions over 602 (valgrind, less those of a run that asks nothing). All runs, us: active 124.2, 124.8, 124.9, 125.5, 125.7
against 4.26, 4.27, 4.29, 4.30, 4.31; matrix 805.0, 805.0, 806.2, 806.3, 816.0 against 53.97, 54.07, 54.18, 54.20, 54.31. Many of these questions are answered at once: of 190,160
queries at 11,885 positions 91,801 are legal, the others mostly Terastallize a Pokemon that cannot. By legal query C takes 0.56 us and Haskell 16. The project's own `bench:damage` gives the same
for Haskell (18 us a legal query on a warm machine).

A step costs what it did. The query's draws take the path of the recorded tape, which a seeded step does not enter, and `ps_battle` grew by 64 bytes (`ps_spread.rest`). The engine before the
damage query and with it, in turn: 646,160 and 651,883 steps/s (medians of 5), 12,016 instructions a step.

## Parity

On the tuned engine. No battle differs and none stops at a missing handler. With the damage query in place the recorded sets ran again in full, and 3,000 new random battles
(`wild` 7301, `mixed` 7302): all agree.

| Check | Build | Battles | Decision points | Draws |
| --- | --- | --- | --- | --- |
| Recorded, `slice0`, all | gcc | 800 | 44,630 | 99,221 |
| Recorded, `campaign`, all | clang | 20,000 | 1,377,779 | 2,614,640 |
| Random: `ou` 3001, `wild` 3002, `mixed` 3003, `uniform` 3004 | gcc, clang | 12,000 | 583,507 | 1,571,998 |
| Random, to the turn limit: `wild` 3005 `--long` | gcc | 300 | 257,241 | 42,716 |
| Random, sanitizers: `wild` 3006, `ou` 3007, `uniform` 3008, `mixed` 3009 `--long` | clang ASan, UBSan, implicit conversion | 4,540 | 259,349 | 624,634 |
| Random, masks checked at every event: `wild` 3010, focused 3021 to 3024 | `COVERAGE=1` | 4,600 | 230,682 | 681,130 |
| **Random, sum** | | **21,440** | **1,330,779** | **2,920,478** |

(The focused seeds are of the generator as it was then. Since, the first Pokemon of every team has what a focused run is about, and each Pokemon one or two of its moves.)

Each decision point compares the whole canonical state, the request, the legal choices, every draw's range, value and place, and the engine's own masks with
what they are made from. The harness was checked by breaking the engine on purpose in five places (a draw's range, a PP cost, a flag, a legal choice, a mask that
is not refreshed); each was reported.

What random battles found: Mirror Herb and Opportunist gather boosts in a word that is 64 bits wide in the reference and was 32 in C, so accuracy and evasion
boosts were lost. Fixed (`stored_boosts`); the seeds that showed it agree now.

Coverage: all 594 handlers with a body ran in the last row's battles (`tools/coverage.py`). The rarest ran three times there, so rare interactions of rare effects are
less tested than common ones.

`make check-api` tests what these checks do not reach: refused teams and choices, error codes, clones, tapes that run out or give a value out of range, integer arguments at
their ends (64 team pairs, 80,359 steps), and damage queries: refusals, replaced teams that do not fit, a side's own sets in place of themselves, four threads on one battle.
`make check-dex` gives the loader cut and changed files: 2,776 are refused, and 1,863 of 4,000 random changes are accepted and then played (343,342 steps).
`make check-alloc` passes. The allocator is called 17 times, all in the loader, for no battle and for 40 (valgrind, no errors); a run of `bench_damage`
adds one, its own list of positions.

### The damage query

At a sample of the decision points every answer is compared with `Engine.DamageQuery`: all 16 rolls, all 16 of a critical hit, the odds, the status with its reason, the ends of the
range, every cell of two batches a point (one with replaced sets), the state after a replacement and after at most eight of the switches that a batch makes (a switch that
draws by the draw's range only). No answer differs.

| Check | Build | Points asked | At a move for both | Queries | Batch cells | Built states |
| --- | --- | --- | --- | --- | --- | --- |
| Recorded, `campaign`, every 16th battle | gcc | 16,931 | 14,350 | 346,981 | 9,989,290 | 249,480 |
| Random: `wild` 6001, `ou` 6002 | gcc, clang | 18,857 | 14,566 | 353,875 | 10,496,094 | 261,700 |
| Random, sanitizers: `wild` 6003, `mixed` 6004 | clang ASan, UBSan, implicit conversion | 9,268 | 7,310 | 177,398 | 5,110,840 | 128,830 |
| Random, each roll as a hit of its own too: `uniform` 6005, `mixed` 6006 about charge moves, explosions and pivots | `COVERAGE=1` | 9,389 | 7,425 | 180,164 | 5,211,654 | 131,042 |
| Random, about moves that ignore abilities (6007) and about changed stats, copies and forced switches (6008) | gcc, clang | 16,164 | 13,076 | 316,912 | 8,879,768 | 227,468 |
| **Sum** | | **70,609** | **56,727** | **1,375,330** | **39,687,646** | **998,520** |

The queries count the slots and Terastallizations that must be refused; about a quarter deal damage. The sanitizer build reported nothing.

`make check-scenarios`: 91 situations, 182 battles, among them Supreme Overlord, Protosynthesis and Quark Drive with each source, the four Ruin abilities, Sharpness, Purifying Salt,
Terastallization (a type it has, a new one, Stellar once and always), the four terrains, sun, rain, sand and snow, the screens and the moves that end them, Unaware on both sides, Mold Breaker,
certain critical hits, Body Press, Foul Play, Psyshock, Loaded Dice and other moves of several hits, damage by level and by fraction, and immunities.

The check was tried on 17 broken engines, one fault each. 16 are caught: 14 by random battles, 2 (the end of the charge turn before Electro Shot's hit, the HP of a user that explodes) only by
battles about those moves, which the table therefore has. The 17th, a stand-in that leaves the other Pokemon marked active, changes no answer.

Not exercised: a replaced set whose speed refresh would draw (the old speeds are then put back). It takes two tied Speed handlers on one Pokemon, and breaking it on purpose changes no answer.

An independent review read the port against the Haskell line by line and ran 1,880 battles of its own on fresh seeds (7101 to 7127, gcc, `COVERAGE=1` and sanitizers) and 207 recorded ones. None
differs. It also asked random nonsense (players, slots, cells, teams) under the sanitizers and ran the threads of `ps_api` under ThreadSanitizer: no report.

A move asked about while its user is locked into another one is answered as if it could be chosen: `pokesim_c.h` and `Engine.DamageQuery` say so, and the property below now leaves that case out (a locked use of that move does not exist).

### The Haskell tests on this branch

Fast tier, before the changes of "After an audit", when this branch had changed no Haskell source outside `c-backend/oracle`.

- `parity` (2,080 of 2,080 traces), `trace-props`, `world-snapshot`: pass.
- `view-lines`: fails on this clone for want of its fixture logs (`local/view-fixtures/logs`, not in the repository). Its three property checks pass.
- `poke-sim-test`: with the damage query in place all 178 properties pass. The cases are random: an earlier run failed one, `the damage query agrees with a real hit`, after 1,174 cases,
  and nothing that this case tests has changed since:
  `recheckAt (Seed 8327908829188054424 618052522961198251) "1174:dG2rB4cHe2LhIh4Ek2E4hCw2EcHa"`. The case asks the damage query for Moongeist Beam against Shell Armor
  while the user is locked into the second turn of Electro Shot. A locked use loses the move's `ignoreAbility` (`battle-actions.ts` 488, `Turn.hs` 1079), so the real
  hit is no critical hit; the query answers as if it could be one. The engine is right, and so is the query, whose question is the move as if it could be chosen: the property
  compared it with a use that no turn makes, and now leaves it out (`lockedElsewhere`; the case itself is the test `lockedQuestion`).

## After an audit

The loader, the replay tape, integer arguments, the harness's readers, the canonical state (now with each set's spread) and the build changed, and `ps_side` can give
back what an end of turn forgot of `attackedBy`. These runs are on another machine than the ones above (20 threads), with gcc 16.2.1 and clang 22.1.8; `ASKS=8` throughout.
Nothing differs, and the sanitizers report nothing.

| Check | Build | Battles | Decision points | Draws | Forgotten entries compared |
| --- | --- | --- | --- | --- | --- |
| Recorded, `slice0`, all | gcc | 800 | 44,733 | 101,496 | 4,159 |
| Recorded, `campaign`, every 10th | gcc | 2,000 | 138,426 | 268,318 | 6,654 |
| Random: `wild` 9601, `ou` 9602, `mixed` 9603, `uniform` 9604 | gcc | 4,000 | 201,749 | 551,954 | 30,221 |
| Random: the same profiles, 9611 to 9614 | clang ASan, UBSan, implicit conversion | 2,000 | 99,767 | 273,222 | 14,548 |
| Random: the same profiles, 9621 to 9624 | `COVERAGE=1` | 2,000 | 100,563 | 275,045 | 14,575 |

`make check-alloc check-api check-scenarios check-dex` passes with gcc, with clang and with the clang sanitizers; `check-api` with `COVERAGE=1` under ThreadSanitizer reports nothing.

The damage query changed in both engines. A Haskell source that the turn loop runs (`Turn.hs`, the end of `hitDamage`) changed with it: no number of a real hit, as the parity test checks.

- A damage of 65,536 or more keeps its low 16 bits, and a product of more than 32 bits is cut before it is divided, so the first and the last roll need not be the ends of the range. Both engines run all sixteen
  rolls where a bound does not exclude that (`steadyFrom` of `Turn.hs`; `hit_rolls`).
- Endeavor against a target with one HP less than the user gave the number that stood for "no damage".
- A cell answered by a stand-in knows what hit a revived Pokemon before it fainted (Metal Burst). Only C forgot it.

Each has a situation in `Scenarios.hs` and the first two a property in `test/props/DamageQuery.hs`. Put back one at a time, the first roll and the last alone (in either engine), the old Endeavor and the old
stand-in fail a check; C without its bound on the base damage, with the one on the result kept, fails none: no situation here has a product past 32 bits that the second bound lets through. The fast tier passes: `parity` 9,259 of 9,259 traces,
`trace-props`, `world-snapshot`, `view-lines`, and all properties of `poke-sim-test`.

### The stack

`PS_STACK_BYTES` (256 KiB) is what `pokesim_c.h` asks of a thread; `ps_api` runs the library on threads of that size (eight times that under a sanitizer).
The most that was used, in bytes, by a painted stack over 5,500 replayed battles and `ps_api` (gcc `-O3`):

| Call | Default build | `COVERAGE=1` |
| --- | --- | --- |
| `ps_battle_init` | 2,184 | 2,184 |
| `ps_step` | 18,728 | 22,520 |
| `ps_damage_query` | 23,064 | 55,040 |
| `ps_damage_range` | 16,888 | 36,288 |
| `ps_damage_batch` | 33,944 | 49,296 |

The largest frames (`-fstack-usage`): `ps_damage_batch` 12,992; `query_in` 6,656; `ps_replace_sets` 6,480; `ps_damage_query` 6,400; `range_of` 6,368; `masks_follow` 6,336
(coverage only); `field_event` 4,000; and for each event inside an event about 4.4 kB (`run_heard` 3,232, `run_sorted` 1,120). The deepest chain seen of `ps_damage_batch`:
`ps_damage_batch`, `range_of`, `range_in`, `pass`, `hit_rolls`, an event (a resist berry), `eat_item`, an event (Unburden), `add_volatile`, an event; with `COVERAGE=1` the same through
`hit_damage`, ending in `masks_follow`. The chain of `ps_step` was not recorded. Events nest as deep as the handlers call each other, which no analysis here bounds: the figures are
what was seen, and the constant leaves more than four times the largest.

## Handlers

848 native handlers: 594 have a body in `src/ps_native_*.c`, 254 are written off with `KEEPS` because they only log or are run where the move, turn or state code calls them.
None is left to port.

## Milestones

- **M0** Baseline and design: done.
- **M1** Oracle and harness: done.
- **M2** Core skeleton: done.
- **M3** Native handlers: done.
- **M4** High-volume fuzzing and tuning: done.
- **M5** The damage query: done.
