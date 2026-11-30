"""Shared by the tests and the benchmark: where the data and the teams are, and random play from a mask."""
import json
import os
import random
from pathlib import Path

import numpy as np

import pokesim

ROOT = Path(__file__).resolve().parents[2]
DEX_DIR = Path(os.environ.get("POKESIM_DEX", ROOT / "data" / "gen9"))
TRACES = Path(os.environ.get("POKESIM_TRACES", ROOT / "local" / "traces" / "campaign"))

_pairs = None


def team_pairs(k):
    """The teams of the first k entries of the campaign set's teams.json, as lists of two lists of sets (as bench/Main.hs reads them)."""
    global _pairs
    if _pairs is None or len(_pairs) < k:
        with open(TRACES / "teams.json", encoding="utf-8") as f:
            _pairs = [e["teams"] for e in json.load(f)[:max(k, 100)]]
    return _pairs[:k]


def start(rts_opts="-A32m -M3g"):
    pokesim.init(rts_opts)
    return pokesim.Dex(DEX_DIR)


def pick(mask, rng):
    """A uniformly random set index of a mask, or None."""
    idx = np.flatnonzero(mask)
    return int(idx[rng.randrange(len(idx))]) if idx.size else None


def preview_order(battle, rng, player=1):
    """A random order of the given player's own team (its size is what the player's request lists)."""
    n = len(battle.request_json(player)["side"]["pokemon"])
    order = list(range(1, n + 1))
    rng.shuffle(order)
    return order


def play(battle, rng, max_steps=5000, on_step=None, stop_after=None):
    """Play to the end choosing at random from each side's offered mask, choosing again when a step is rejected. Returns the number
    of steps (rejections included). With `stop_after`, stop after that many steps instead if the battle is still on."""
    steps = 0
    while True:
        req = battle.request()
        if req.kind == "finished" or (stop_after is not None and steps >= stop_after):
            return steps
        if steps >= max_steps:
            raise AssertionError("the battle did not end")
        if req.kind == "preview":
            status = battle.step_team(preview_order(battle, rng, 1), preview_order(battle, rng, 2))
        else:
            a = [pick(battle.offered_mask(p), rng) if asked else None for p, asked in ((1, req.p1_asked), (2, req.p2_asked))]
            status = battle.step(a[0], a[1])
        steps += 1
        if on_step is not None:
            on_step(battle, status)
