# Progress of the C backend

Machine: `blueberry` (Core i7-10710U), one pinned core, governor `powersave`. Design: `DESIGN.md`. Every number here comes from a run.

## Scoreboard

| | Haskell | C |
| --- | --- | --- |
| Decision steps/s, one core | 38,500 (three timed runs: 39,244, 38,533, 34,028) | not measured on a quiet machine yet |
| Battles/s | 569 (579, 569, 501) | not measured on a quiet machine yet |
| Instructions per step (valgrind) | 117,180 | 18,920 |
| Instructions per battle | 8.04 M | 1.30 M |
| Bytes allocated per step | 53.9 kB | 0 |
| `sizeof(ps_battle)` | | 5,560 bytes |

The Haskell run is `bench:playouts` on `local/traces/campaign` with 100 team pairs, `POKESIM_BENCH_SECONDS=5`; the C run is `bench_playouts` with the same
teams, generator, seed and way of choosing. Fixed work: 3,600 battles are 244,446 steps in both engines. Instructions are the difference between 400 battles
(27,429 steps) and none. No allocation: 17 calls of the allocator, all in the loader, for no battle and for 40; `make check-alloc` checks that no other
object of the library names an allocator.

## Parity

| Check | Battles | Differ | Decision points | Draws |
| --- | --- | --- | --- | --- |
| Recorded, `slice0`, all | 800 | 0 | 44,630 | 99,221 |
| Recorded, `campaign`, all | 20,000 | 0 | 1,377,779 | 2,614,640 |
| Random, `wild` 1101, `uniform` 1102, `mixed` 1104, Destiny Knot 1103 | 4,800 | 0 | 246,707 | 667,577 |

No recorded trace and no battle stops at a missing handler. Each decision point compares the whole canonical state, the request, the legal choices, and every
draw's range, value and place. The harness was checked by breaking the engine on purpose in four places (a draw's range, a PP cost, a flag, a legal choice);
each was reported with the field or the draw.

What random battles found: Mirror Herb and Opportunist gather boosts in a word that is 64 bits wide in the reference and was 32 in C, so accuracy and evasion
boosts were lost. Fixed (`stored_boosts`); the seeds that showed it agree now.

Coverage: all 594 handlers with a body ran in the compared battles above and the `campaign` sample (`tools/coverage.py`).

Haskell tests on this branch, fast tier: `parity` (2,080 of 2,080 traces), `trace-props` and `world-snapshot` pass. `view-lines` fails on this clone for want of
its fixture logs (`local/view-fixtures/logs`, which are not in the repository); its three property checks pass. No Haskell source is changed by this branch.

## Handlers

848 native handlers: 594 have a body in `src/ps_native_*.c`, 254 are written off with `KEEPS` because they only log or are run where the move, turn or state code calls them.
None is left to port.

## Milestones

- **M0** Baseline and design: done.
- **M1** Oracle and harness: done.
- **M2** Core skeleton: done.
- **M3** Native handlers: done.
- **M4** High-volume fuzzing and tuning: under way.
