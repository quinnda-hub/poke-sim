# Progress of the C backend

Machine: `blueberry` (Core i7-10710U), one pinned core, governor `powersave`. Design: `DESIGN.md`. Every number here comes from a run.

## Scoreboard

| | Haskell | C |
| --- | --- | --- |
| Decision steps/s, one core | 38,500 (three timed runs: 39,244, 38,533, 34,028) | not measured yet |
| Battles/s | 569 (579, 569, 501) | not measured yet |
| Bytes allocated per step | 53.9 kB | 0 by construction, not measured yet |
| `sizeof(ps_battle)` | | 5,560 bytes |

The Haskell run is `bench:playouts` on `local/traces/campaign` with 100 team pairs, `POKESIM_BENCH_SECONDS=5`. Fixed work: 3,600 battles, 244,446 steps.

## Parity

| Check | Battles | Agree | Differ | Stop at a handler not ported |
| --- | --- | --- | --- | --- |
| Recorded, `slice0` | 800 | 800 | 0 | 0 |
| Random, `fuzz ou 1 200` | 200 | 0 | 0 | 200 |
| Random, `fuzz wild 1 200` | 200 | 0 | 0 | 200 |

`slice0` is 44,630 decision points and 99,221 draws. The harness was checked by breaking the engine on purpose in four places (a draw's range, a PP
cost, a flag, a legal choice); each was reported with the field or the draw.

## Handlers

848 native handlers: 323 ported (or written off as log-only or run at a call site of the turn), 525 to go.

## Milestones

- **M0** Baseline and design: done, except instructions per step.
- **M1** Oracle and harness: done.
- **M2** Core skeleton: done. `slice0` (moves without effects of their own, switches, statuses, faints) has no divergence.
- **M3** Native handlers: under way.
- **M4** High-volume fuzzing and tuning: not started.
