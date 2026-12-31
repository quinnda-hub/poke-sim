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
| `sizeof(ps_battle)` | | 6,128 bytes | |

2026-12-31, the runs of the two engines in turn on core 5 with the machine otherwise idle. All runs, steps/s: Haskell 39,036, 38,884, 38,931, 39,007, 39,120
(3,600 battles each); C 649,682, 648,620, 648,386, 650,744, 547,825 (36,000 battles each; the last one was disturbed).

Both play the same battles: the 100 first team pairs of `local/traces/campaign`, the same generator, seed and way of choosing. 3,600 battles are 244,446 steps in
both. The Haskell side is `bench:playouts`; the C side is `bench_playouts`, built with `gcc -O3 -march=native -flto`. Instructions are the difference between 400
battles (27,429 steps) and none. The rate depends on the load and the clock: with other work running, nearly final builds gave 300,000 to 560,000 steps/s.

What tuning did, in instructions per step: 18,920 as ported; 17,877 with link-time optimisation; 13,375 with one inline test of all masks before an event; 12,009
with the active Pokemon's masks by prefix. In time, side by side, the tuned engine was 1.4 times as fast as the ported one. Profile-guided optimisation gained
nothing and is not used.

## Parity

On the tuned engine. No battle differs and none stops at a missing handler.

| Check | Build | Battles | Decision points | Draws |
| --- | --- | --- | --- | --- |
| Recorded, `slice0`, all | gcc | 800 | 44,630 | 99,221 |
| Recorded, `campaign`, all | clang | 20,000 | 1,377,779 | 2,614,640 |
| Random: `ou` 3001, `wild` 3002, `mixed` 3003, `uniform` 3004 | gcc, clang | 12,000 | 583,507 | 1,571,998 |
| Random, to the turn limit: `wild` 3005 `--long` | gcc | 300 | 257,241 | 42,716 |
| Random, sanitizers: `wild` 3006, `ou` 3007, `uniform` 3008, `mixed` 3009 `--long` | clang ASan, UBSan, implicit conversion | 4,540 | 259,349 | 624,634 |
| Random, masks checked at every event: `wild` 3010, focused 3021 to 3024 | `COVERAGE=1` | 4,600 | 230,682 | 681,130 |
| **Random, sum** | | **21,440** | **1,330,779** | **2,920,478** |

Each decision point compares the whole canonical state, the request, the legal choices, every draw's range, value and place, and the engine's own masks with
what they are made from. The harness was checked by breaking the engine on purpose in five places (a draw's range, a PP cost, a flag, a legal choice, a mask that
is not refreshed); each was reported.

What random battles found: Mirror Herb and Opportunist gather boosts in a word that is 64 bits wide in the reference and was 32 in C, so accuracy and evasion
boosts were lost. Fixed (`stored_boosts`); the seeds that showed it agree now.

Coverage: all 594 handlers with a body ran in the last row's battles (`tools/coverage.py`). The rarest ran three times there, so rare interactions of rare effects are
less tested than common ones.

`make check-api` tests what these checks do not reach: refused teams and choices, error codes, clones, an exhausted tape (64 team pairs, 80,412 steps).
`make check-alloc` passes. The allocator is called 17 times, all in the loader, for no battle and for 40 (valgrind, no errors).

### The Haskell tests on this branch

Fast tier. This branch changes no Haskell source outside `c-backend/oracle`.

- `parity` (2,080 of 2,080 traces), `trace-props`, `world-snapshot`: pass.
- `view-lines`: fails on this clone for want of its fixture logs (`local/view-fixtures/logs`, not in the repository). Its three property checks pass.
- `poke-sim-test`: 177 of 178 properties pass and one fails, `the damage query agrees with a real hit`, after 1,174 cases:
  `recheckAt (Seed 8327908829188054424 618052522961198251) "1174:dG2rB4cHe2LhIh4Ek2E4hCw2EcHa"`. The case asks the damage query for Moongeist Beam against Shell Armor
  while the user is locked into the second turn of Electro Shot. A locked use loses the move's `ignoreAbility` (`battle-actions.ts` 488, `Turn.hs` 1079), so the real
  hit is no critical hit; the query answers as if it could be one. By reading, the engine is right and the query or the property's exclusions are not. It is in
  code that `main` has too, and it is left for the owner.

## Handlers

848 native handlers: 594 have a body in `src/ps_native_*.c`, 254 are written off with `KEEPS` because they only log or are run where the move, turn or state code calls them.
None is left to port.

## Milestones

- **M0** Baseline and design: done.
- **M1** Oracle and harness: done.
- **M2** Core skeleton: done.
- **M3** Native handlers: done.
- **M4** High-volume fuzzing and tuning: done.
