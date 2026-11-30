#!/usr/bin/env python3
"""Random-vs-random playouts on the frozen campaign teams, through the Python bindings, in one process: decision steps per second for
`Battle` one at a time and for `BattleBatch` of 64, with logging off and on. Both sides choose uniformly from the engine's legal mask
(the choice `cabal bench` makes), and a step is counted as `cabal bench` counts it: team preview's step included.

  POKESIM_LIB=... taskset -c 13 python3 python/bench_random.py [--seconds 5] [--teams 100] [--batch 64]

Compare with `cabal bench` on the same teams (POKESIM_TRACES=local/traces/campaign POKESIM_BENCH_TEAMS=100). The time is the wall clock
of the process: pin it to one core and keep the machine quiet. Logging on means the step logs (the pending messages build up and are
dropped when the battle is replaced); nothing is read from the log."""
import argparse
import os
import platform
import sys
import time

import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(HERE, "tests"))

import pokesim  # noqa: E402
import support  # noqa: E402

IDENTITY = [1, 2, 3, 4, 5, 6]


def pick(mask, rng):
    idx = np.flatnonzero(mask)
    return int(idx[rng.integers(len(idx))])


def fresh(dex, teams, k, log):
    """Battle number k, stepped past team preview (identity orders)."""
    (t1, n1), (t2, n2) = teams[k % len(teams)]
    b = pokesim.Battle(dex, t1, t2, k + 1, log=log)
    b.step_team(IDENTITY[:n1], IDENTITY[:n2])
    return b


def run_single(dex, teams, seconds, log):
    rng = np.random.default_rng(1)
    steps = battles = 0
    start = time.perf_counter()
    while time.perf_counter() - start < seconds:
        b = fresh(dex, teams, battles, log)
        steps += 1  # the preview step
        while True:
            req = b.request()
            if req.kind == "finished":
                break
            a1 = pick(b.legal_mask(1), rng) if req.p1_asked else None
            a2 = pick(b.legal_mask(2), rng) if req.p2_asked else None
            b.step(a1, a2)
            steps += 1
        battles += 1
    return steps, battles, time.perf_counter() - start


def run_batch(dex, teams, seconds, log, size):
    rng = np.random.default_rng(1)
    made = size
    batch = pokesim.BattleBatch([fresh(dex, teams, k, log) for k in range(size)])
    steps = size  # the preview steps
    battles = 0
    start = time.perf_counter()
    while time.perf_counter() - start < seconds:
        for i in np.flatnonzero(batch.requests()[:, 0] == 3):
            batch.replace(int(i), fresh(dex, teams, made, log))
            made += 1
            steps += 1
            battles += 1
        acts = []
        for player in (1, 2):
            m = batch.legal_masks(player)
            scores = rng.random(m.shape) * m
            acts.append(np.where(m.any(axis=1), scores.argmax(axis=1), -1).astype(np.int32))
        status = batch.step(acts[0], acts[1])
        steps += int((status >= 0).sum())
    return steps, battles, time.perf_counter() - start


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--seconds", type=float, default=5)
    ap.add_argument("--teams", type=int, default=100)
    ap.add_argument("--batch", type=int, default=64)
    args = ap.parse_args()
    dex = support.start("-A64m")
    pairs = support.team_pairs(args.teams)
    teams = [((pokesim.Team(dex, a), len(a)), (pokesim.Team(dex, b), len(b))) for a, b in pairs]
    print("machine %s, python %s, %d team pairs, %.0fs per measurement" % (platform.node(), platform.python_version(), len(teams), args.seconds))
    for log in (False, True):
        for name, run in (("Battle", lambda: run_single(dex, teams, args.seconds, log)),
                          ("BattleBatch(%d)" % args.batch, lambda: run_batch(dex, teams, args.seconds, log, args.batch))):
            steps, battles, secs = run()
            print("%-16s logging %-3s: %9.0f decision-steps/s  %7.1f battles/s  (%d steps, %d battles, %.1fs)"
                  % (name, "on" if log else "off", steps / secs, battles / secs, steps, battles, secs))


if __name__ == "__main__":
    main()
