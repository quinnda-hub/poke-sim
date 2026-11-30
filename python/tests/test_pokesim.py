"""Python tests of libpokesim.so (run: python3 -m unittest discover python/tests, with POKESIM_LIB or a built flib:pokesim)."""
import os
import random
import re
import sys
import unittest
from collections import Counter

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import pokesim  # noqa: E402
from pokesim import Battle, BattleBatch, EngineError, Team  # noqa: E402
import support  # noqa: E402

DEX = None
PAIRS = None


def setUpModule():
    global DEX, PAIRS
    DEX = support.start()
    PAIRS = support.team_pairs(100)


def make(i, seed=1, log=False, names=None):
    a, b = PAIRS[i % len(PAIRS)]
    return Battle(DEX, Team(DEX, a), Team(DEX, b), seed, names=names, log=log)


class Playouts(unittest.TestCase):
    def test_battle_playouts_finish(self):
        for i in range(30):
            b = make(i, seed=i)
            support.play(b, random.Random(i))
            self.assertIn(b.request().winner, (1, 2, 3))

    def test_batch_playouts_finish(self):
        rng = np.random.default_rng(7)
        battles = [make(i, seed=100 + i) for i in range(64)]
        pyrng = random.Random(3)
        for b in battles:  # team preview is a call of its own
            b.step_team(support.preview_order(b, pyrng, 1), support.preview_order(b, pyrng, 2))
        batch = BattleBatch(battles)
        for _ in range(5000):
            req = batch.requests()
            if (req[:, 0] == 3).all():
                break
            a = []
            for player, col in ((1, 1), (2, 2)):
                m = batch.offered_masks(player)
                scores = rng.random(m.shape) * m
                choice = np.where(m.any(axis=1), scores.argmax(axis=1), -1).astype(np.int32)
                a.append(choice)
            status = batch.step(a[0], a[1])
            finished = req[:, 0] == 3
            self.assertTrue(((status == 0) | (status == 1) | (status == 2) | (finished & (status == -2))).all(), status)
            # a finished battle is asked nothing and stays finished
            self.assertTrue((status[finished] == -2).all())
        else:
            self.fail("the batch did not end")
        self.assertTrue((batch.requests()[:, 3] > 0).all())
        # the batch agrees with the single-battle calls
        for j, b in enumerate(battles[:8]):
            self.assertEqual(tuple(batch.requests()[j]), (3, 0, 0, b.request().winner))
            self.assertEqual(list(batch.offered_masks(1)[j]), list(b.offered_mask(1)))
            self.assertEqual(list(batch.legal_masks(2)[j]), list(b.legal_mask(2)))

    def test_masks_batch_equal_single_midway(self):
        battles = [make(i, seed=i) for i in range(16)]
        rng = random.Random(9)
        for b in battles:
            b.step_team(support.preview_order(b, rng, 1), support.preview_order(b, rng, 2))
        batch = BattleBatch(battles)
        for _ in range(6):
            for p in (1, 2):
                for j, b in enumerate(battles):
                    self.assertEqual(list(batch.offered_masks(p)[j]), list(b.offered_mask(p)))
                    self.assertEqual(list(batch.legal_masks(p)[j]), list(b.legal_mask(p)))
            a1 = np.array([support.pick(b.offered_mask(1), rng) if b.request().p1_asked else -1 for b in battles], np.int32)
            a2 = np.array([support.pick(b.offered_mask(2), rng) if b.request().p2_asked else -1 for b in battles], np.int32)
            status = batch.step(a1, a2)
            self.assertTrue((status >= 0).all(), status)


class Determinism(unittest.TestCase):
    def test_same_seed_same_actions_same_state(self):
        a, b = make(3, seed=42), make(3, seed=42)
        self.assertEqual(a.debug(), b.debug())
        support.play(a, random.Random(5))
        support.play(b, random.Random(5))
        self.assertEqual(a.debug(), b.debug())
        c = make(3, seed=43)
        support.play(c, random.Random(5))
        self.assertNotEqual(a.debug(), c.debug())

    def test_fork_is_independent_and_equal_under_same_actions(self):
        a = make(5, seed=11)
        rng = random.Random(1)
        support.play(a, rng, stop_after=3)  # into the battle
        f = a.fork()
        self.assertEqual(a.debug(), f.debug())
        before = f.debug()
        r1, r2 = random.Random(2), random.Random(2)
        support.play(a, r1)
        self.assertEqual(f.debug(), before)  # the fork did not move with the original
        support.play(f, r2)
        self.assertEqual(a.debug(), f.debug())  # the same actions from the same generator
        self.assertEqual(a.request(), f.request())

    def test_reseed_diverges_but_both_end(self):
        a = make(8, seed=5)
        support.play(a, random.Random(1), stop_after=4)
        f = a.fork()
        f.reseed(999)
        support.play(a, random.Random(3))
        support.play(f, random.Random(3))
        self.assertIn(a.request().winner, (1, 2, 3))
        self.assertIn(f.request().winner, (1, 2, 3))


class Actions(unittest.TestCase):
    def into_battle(self, i=2):
        b = make(i, seed=i)
        rng = random.Random(i)
        b.step_team(support.preview_order(b, rng, 1), support.preview_order(b, rng, 2))
        return b

    def test_unoffered_action_raises_and_changes_nothing(self):
        b = self.into_battle()
        req = b.request()
        self.assertEqual(req.kind, "move")
        off, leg = b.offered_mask(1), b.legal_mask(1)
        bad = [i for i in range(pokesim.NUM_ACTIONS) if not off[i] and not leg[i]]
        self.assertTrue(bad)
        before, text = b.debug(), None
        ok2 = support.pick(b.offered_mask(2), random.Random(0))
        with self.assertRaises(EngineError) as cm:
            b.step(bad[0], ok2)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_ILLEGAL)
        self.assertEqual(b.debug(), before)
        with self.assertRaises(EngineError) as cm:
            b.step(pokesim.NUM_ACTIONS, ok2)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_ARG)
        with self.assertRaises(EngineError) as cm:
            b.step(None, ok2)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_MISSING)
        self.assertEqual(b.debug(), before)

    def test_unexpected_and_finished(self):
        b = self.into_battle()
        support.play(b, random.Random(0))
        with self.assertRaises(EngineError) as cm:
            b.step(0, 0)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_FINISHED)
        self.assertEqual(b.request_json(1), None)
        self.assertFalse(b.offered_mask(1).any() or b.legal_mask(2).any())

    def test_rejection_is_reported_with_the_side_and_logged(self):
        # a team that is trapped by a hidden Shadow Tag foe: the switch is offered, and rejected
        base = {"level": 100, "nature": "Hardy", "evs": {"hp": 0, "atk": 0, "def": 0, "spa": 0, "spd": 0, "spe": 0}}
        gengar = dict(base, species="gengar", ability="shadowtag", moves=["splash"], item="", teraType="Ghost")
        mew = dict(base, species="mew", ability="synchronize", moves=["splash"], item="", teraType="Psychic")
        ditto = dict(base, species="ditto", ability="imposter", moves=["splash"], item="", teraType="Normal")
        b = Battle(DEX, Team(DEX, [mew, ditto]), Team(DEX, [gengar, ditto]), 1, log=True)
        b.step_team([1, 2], [1, 2])
        off, leg = b.offered_mask(1), b.legal_mask(1)
        switches = [i for i in range(8, 14) if off[i]]
        self.assertTrue(switches)  # offered: the request only says maybeTrapped
        self.assertFalse(any(leg[i] for i in switches))  # not accepted: the engine knows the trap
        self.assertEqual(b.step(switches[0], 0), "rejected_p1")
        self.assertIn("|error|[Unavailable choice] Can't switch: The active Pok\u00e9mon is trapped", b.log_text("p1"))
        self.assertIn("|error|[Unavailable choice] Can't switch: The active Pok\u00e9mon is trapped", b.log_text("omniscient"))
        self.assertFalse(any("|error|" in line for line in b.log_text("p2")))
        self.assertFalse(any("|error|" in line for line in b.log_text("spectator")))
        rq = b.request_json(1)
        self.assertTrue(rq.get("update"))
        self.assertTrue(rq["active"][0]["trapped"])  # the request now shows the trap
        self.assertFalse(b.offered_mask(1)[switches[0]])  # and no longer offers the switch
        self.assertEqual(b.step(0, 0), "ok")


class Logs(unittest.TestCase):
    @staticmethod
    def health(line):
        """(player, health text) of a line that shows a Pokemon's HP, else None."""
        parts = line.split("|")
        if len(parts) > 3 and parts[1] in ("switch", "drag", "-damage", "-heal", "-sethp"):
            field = parts[4] if parts[1] in ("switch", "drag") else parts[3]
            return parts[2][:2], field.split(" ")[0]
        return None

    def test_creation_messages_and_logging_modes(self):
        off = make(0)
        self.assertEqual(off.log_text(0), [])  # Battle(log=False) drops the creation messages
        on = make(0, log=True, names=("Ash", "Gary"))
        head = on.log_text("omniscient")
        self.assertEqual(head[0:2], ["|t:|0", "|gametype|singles"])  # the creation messages are pending
        self.assertTrue(any(line.startswith("|player|p1|Ash|") for line in head))
        self.assertTrue(any(line.startswith("|player|p2|Gary|") for line in head))
        self.assertEqual(make(0, log=False).log_text(0), [])
        # off steps log nothing; on logs from the next step; clear drops
        rng = random.Random(1)
        off.step_team(support.preview_order(off, rng, 1), support.preview_order(off, rng, 2))
        self.assertEqual(off.log_text(0), [])
        off.set_logging(True)
        off.set_time(1234)
        support.play(off, rng, stop_after=2)
        lines = off.log_text(0)
        self.assertTrue(lines)
        self.assertTrue(all(not line.startswith("|t:|") or line == "|t:|1234" for line in lines))
        off.clear_log()
        self.assertEqual(off.log_text(0), [])

    def test_p1_channel_never_shows_p2_exact_hp(self):
        saw = 0
        for i in range(12):
            b = make(i, seed=i, log=True)
            support.play(b, random.Random(i))
            for ch, foe in (("p1", "p2"), ("p2", "p1"), ("spectator", "p1"), ("spectator", "p2")):
                for line in b.log_text(ch):
                    m = self.health(line)
                    if m and (m[0] == foe or ch == "spectator"):
                        hp = m[1]
                        saw += 1
                        self.assertTrue(re.fullmatch(r"(\d+/100|0)", hp), "%s channel shows %s" % (ch, line))
                    if line.startswith("|request|"):
                        self.fail("a request line in the log")
            # the omniscient channel has the exact HP (not every line, but some)
            self.assertTrue(any(re.search(r"\|\d+/\d+", ln) and "/100" not in ln for ln in b.log_text(0) if ln.startswith("|switch|")))
        self.assertGreater(saw, 50)
        # the typed messages agree: no HpExact of the foe in a channel
        b = make(1, seed=1, log=True)
        support.play(b, random.Random(1))
        for m in b.messages("p1"):
            if hasattr(m, "f0") and type(m.f0).__name__ == "Ident" and getattr(m.f0, "idPlayer", None).__class__.__name__ == "P2":
                for field in ("f1",):
                    h = getattr(m, field, None)
                    if h is not None and type(h).__name__ == "Health":
                        self.assertNotEqual(type(h.f0).__name__, "HpExact", m)

    def test_messages_round_trip_the_schema(self):
        sch = pokesim.schema()
        seen = Counter()
        for i in range(250):
            b = make(i, seed=i, log=True)
            support.play(b, random.Random(i))
            for ch in (0, 1, 2, 3):
                raw = b.log_binary(ch)
                msgs = sch.decode(raw)
                self.assertEqual(sch.encode(msgs), raw)  # decode then encode gives the bytes back
                self.assertEqual(len(msgs), len(b.log_text(ch)))  # one rendered line per message
                if ch == 0:
                    seen.update(type(m).hs_constructor for m in msgs)
        total = len(sch.types[sch.root])
        self.assertGreater(len(seen), total // 2, "only %d of %d message constructors appeared" % (len(seen), total))
        # every constructor has a class with its name, and the schema's types are all reachable decoders
        for tname, cons in sch.types.items():
            self.assertEqual(len(cons), len(sch.classes[tname]))

    def test_request_json(self):
        b = make(0)
        self.assertTrue(b.request_json(1)["teamPreview"])
        rng = random.Random(0)
        b.step_team(support.preview_order(b, rng, 1), support.preview_order(b, rng, 2))
        rq = b.request_json(1)
        self.assertIn("active", rq)
        self.assertEqual(rq["side"]["id"], "p1")
        self.assertEqual(b.request(), pokesim.Request("move", True, True, 0))


class Freeing(unittest.TestCase):
    @staticmethod
    def rss_mb():
        with open("/proc/self/statm") as f:
            return int(f.read().split()[1]) * os.sysconf("SC_PAGE_SIZE") / 1e6

    def test_freeing_is_safe_and_memory_bounded(self):
        import gc
        rng = random.Random(0)
        for i in range(300):  # warm up the runtime's heap
            make(i).step_team(list(range(1, len(PAIRS[i % 100][0]) + 1)), list(range(1, len(PAIRS[i % 100][1]) + 1)))
        gc.collect()
        before = self.rss_mb()
        for i in range(3000):
            b = make(i, seed=i, log=(i % 2 == 0))
            f = b.fork()
            f.step_team(list(range(1, len(PAIRS[i % 100][0]) + 1)), list(range(1, len(PAIRS[i % 100][1]) + 1)))
            if i % 500 == 0:
                b.close()
                with self.assertRaises(Exception):
                    b.debug()
        gc.collect()
        after = self.rss_mb()
        self.assertLess(after - before, 300, "RSS grew from %.0f to %.0f MB over 3000 freed battles" % (before, after))

    def test_bad_handles_and_arguments(self):
        with self.assertRaises(EngineError) as cm:
            pokesim.Dex("/nonexistent/dex")
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_ARG)
        with self.assertRaises(EngineError) as cm:
            Team(DEX, "not json")
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
        with self.assertRaises(EngineError) as cm:
            Team(DEX, [{"species": "notapokemon"}])
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
        with self.assertRaises(EngineError):
            make(0).offered_mask(3)


class Boundaries(unittest.TestCase):
    def test_entry_points_before_init_start_the_runtime(self):
        # a Haskell export called before the runtime is up kills the process: in a fresh process, ask for the schema and the last error first
        import subprocess
        pydir = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        for code in ("import pokesim; print(repr(pokesim.last_error()))",
                     "import pokesim; print(len(pokesim.schema().types))",
                     "import pokesim; pokesim.schema(); pokesim.last_error()"):
            done = subprocess.run([sys.executable, "-c", code], env=dict(os.environ, PYTHONPATH=pydir), capture_output=True, text=True, timeout=120)
            self.assertEqual(done.returncode, 0, "%s: %s" % (code, done.stderr))

    def test_batch_edges(self):
        empty = BattleBatch([])
        self.assertEqual(empty.step([], []).shape, (0,))
        self.assertEqual(empty.requests().shape, (0, 4))
        self.assertEqual(empty.offered_masks(1).shape, (0, pokesim.NUM_ACTIONS))
        self.assertEqual(empty.legal_masks(2).shape, (0, pokesim.NUM_ACTIONS))
        battles = [make(i, seed=i) for i in range(3)]
        batch = BattleBatch(battles)
        battles[1].close()
        for call in (lambda: batch.requests(), lambda: batch.step([-1] * 3, [-1] * 3), lambda: batch.legal_masks(1)):
            with self.assertRaises(ValueError):
                call()
        batch.replace(1, make(1, seed=1))
        self.assertEqual(batch.requests().shape, (3, 4))
        # a negative index counts from the end in the Python list and the native array alike
        last = make(2, seed=7)
        batch.replace(-1, last)
        self.assertIs(batch.battles[2], last)
        self.assertEqual(batch._ptrs[2], last._p)
        # an index out of range, or into an empty batch, changes neither
        before = (list(batch.battles), [batch._ptrs[k] for k in range(3)])
        for k in (3, -4):
            with self.assertRaises(IndexError):
                batch.replace(k, make(0, seed=8))
        self.assertEqual((list(batch.battles), [batch._ptrs[k] for k in range(3)]), before)
        with self.assertRaises(IndexError):
            empty.replace(0, make(0, seed=9))
        self.assertEqual(batch.requests().shape, (3, 4))


if __name__ == "__main__":
    unittest.main()
