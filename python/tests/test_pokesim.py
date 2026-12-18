"""Python tests of libpokesim.so (run: python3 -m unittest discover python/tests, with POKESIM_LIB or a built flib:pokesim)."""
import json
import os
import random
import re
import sys
import unicodedata
import unittest
from collections import Counter

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import pokesim  # noqa: E402
from pokesim._lib import CONSTS  # noqa: E402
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


class ProtocolParser(unittest.TestCase):
    @staticmethod
    def played(i=0, seed=3):
        b = make(i, seed=seed, log=True)
        support.play(b, random.Random(seed))
        return b

    def test_abi_version(self):
        self.assertEqual(pokesim.PS_ABI_VERSION, 7)
        # the built library reports the header's version (a stale cbits/init.c object would not)
        self.assertEqual(pokesim.core._raw_lib().ps_abi_version(), pokesim.PS_ABI_VERSION)

    def test_a_channel_text_parses_to_the_channel_messages(self):
        for i in range(3):
            b = self.played(i, seed=i + 1)
            a, c = PAIRS[i]
            t1, t2 = Team(DEX, a), Team(DEX, c)
            for ch, known in (("p1", (t1, None)), ("p2", (None, t2)), ("p1", (t1, t2)), ("omniscient", (None, None)), ("spectator", (t1, t2))):
                text = "\n".join(b.log_text(ch))
                p = pokesim.Parser(DEX, ch, *known)
                self.assertEqual(p.feed(text), b.messages(ch), (i, ch))
                p.close()

    def test_chunks_bytes_and_line_endings(self):
        b = self.played()
        lines = b.log_text("p1")
        want = b.messages("p1")
        t1 = Team(DEX, PAIRS[0][0])
        p = pokesim.Parser(DEX, 2, t1)
        got = []
        for k in range(0, len(lines), 7):
            got += p.feed(("\r\n".join(lines[k:k + 7]) + "\r\n\n").encode("utf-8"))
        self.assertEqual(got, want)
        self.assertEqual(p.feed(""), [])

    def test_malformed_line_raises_and_changes_nothing(self):
        b = self.played()
        lines = b.log_text("p1")
        t1 = Team(DEX, PAIRS[0][0])
        j = next(i for i, l in enumerate(lines) if l.startswith("|turn|"))
        bad = lines[:j] + ["|turn|x"] + lines[j + 1:]
        p = pokesim.Parser(DEX, "p1", t1)
        ref = p.fork()
        with self.assertRaises(EngineError) as cm:
            p.feed("\n".join(bad))
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
        self.assertIn("line %d: " % (j + 1), cm.exception.message)
        self.assertIn("|turn|x", cm.exception.message)
        self.assertEqual(p.feed("\n".join(lines)), ref.feed("\n".join(lines)))
        # an unknown kind is a message, not an error
        unk = p.feed("|nosuchkind|1|2")
        self.assertEqual(len(unk), 1)
        self.assertEqual(type(unk[0]).__name__, "MUnknown")

    def test_fork_is_independent(self):
        b = self.played()
        lines = b.log_text("omniscient")
        half = len(lines) // 2
        p = pokesim.Parser(DEX, "omniscient")
        p.feed("\n".join(lines[:half]))
        f = p.fork()
        # the fork is fed another text first; the original still gives what a parser that never had a fork gives
        other = self.played(1, seed=2).log_text("omniscient")
        try:
            f.feed("\n".join(other[len(other) // 2:]))
        except EngineError:
            pass  # a text of another battle may not parse after this one's lines; the fork must stay unchanged either way
        f.feed("\n".join(lines[half:]))
        ref = pokesim.Parser(DEX, "omniscient")
        ref.feed("\n".join(lines[:half]))
        rest = p.feed("\n".join(lines[half:]))
        self.assertEqual(rest, ref.feed("\n".join(lines[half:])))
        self.assertEqual(rest, b.messages("omniscient")[half:])
        p.close()
        self.assertEqual(f.feed(""), [])

    def test_bad_arguments(self):
        with self.assertRaises(ValueError):
            pokesim.Parser(DEX, "nobody")
        with self.assertRaises(EngineError) as cm:
            pokesim.Parser(DEX, 4)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_ARG)
        p = pokesim.Parser(DEX, 0)
        p.close()
        with self.assertRaises(ValueError):
            p.feed("|turn|1")
        with self.assertRaises(ValueError):
            p.fork()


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


def present_vs_tackle_teams():
    """Two one-Pokemon teams: a Pikachu with Present (a move that draws besides the crit and the roll), Tackle, Growl and Thunder Wave; a Ghost that Tackle cannot hurt."""
    def mon(species, moves, tera):
        return {"name": species, "species": species, "item": "", "ability": "", "moves": moves, "nature": "Hardy", "gender": "", "level": 100,
                "evs": {"hp": 85, "atk": 85, "def": 85, "spa": 85, "spd": 85, "spe": 85}, "ivs": {}, "teraType": tera}
    return [mon("Pikachu", ["present", "tackle", "growl", "thunderwave"], "Electric")], [mon("Gengar", ["shadowball", "tackle", "sludgebomb", "hex"], "Ghost")]


class DamageQuery(unittest.TestCase):
    def at_move_point(self, i, seed=1, steps=0):
        b = make(i, seed=seed)
        rng = random.Random(i)
        support.play(b, rng, stop_after=1 + steps)  # past team preview, then some turns
        return b

    def snapshot(self, b):
        return (b.request(), [b.offered_mask(p).tolist() for p in (1, 2)], [b.legal_mask(p).tolist() for p in (1, 2)], b.debug())

    def check_shape(self, d):
        if d.status == "ok":
            self.assertEqual(len(d.rolls), 16)
            self.assertEqual(d.rolls, sorted(d.rolls, reverse=True))  # the engine's roll order runs from the highest damage to the lowest
            n, den = d.crit_chance
            if d.crit_rolls is None:
                self.assertEqual(d.crit_chance, (0, 1))
            else:
                self.assertEqual(len(d.crit_rolls), 16)
                self.assertEqual(d.crit_rolls, sorted(d.crit_rolls, reverse=True))
                self.assertEqual(n, 1)
                self.assertIn(den, (1, 2, 8, 24))
                self.assertTrue(all(c >= r for c, r in zip(d.crit_rolls, d.rolls)) or d.crit_chance == (1, 1))
            self.assertTrue(all(r >= 0 for r in d.rolls))
            self.assertEqual(d.reason, "")
        else:
            self.assertIn(d.status, ("none", "immune", "unsupported", "invalid"))
            self.assertEqual((d.rolls, d.crit_rolls, d.crit_chance), ([], None, (0, 1)))
            self.assertEqual(bool(d.reason), d.status in ("unsupported", "invalid"))

    def test_answers_leave_the_battle_and_its_future_alone(self):
        seen = Counter()
        for i in range(25):
            b = self.at_move_point(i, seed=i, steps=i % 4)
            if b.request().kind != "move":
                continue
            before = self.snapshot(b)
            twin = b.fork()
            for player in (1, 2):
                for slot in range(4):
                    for tera in (False, True):
                        d = b.damage(player, slot, tera=tera)
                        self.check_shape(d)
                        seen[d.status] += 1
                        self.assertEqual(self.snapshot(b), before)
            # the generator is untouched: the same turn from the same state gives the same battle as on the fork that was never asked
            rng1, rng2 = random.Random(i), random.Random(i)
            support.play(b, rng1, stop_after=2)
            support.play(twin, rng2, stop_after=2)
            self.assertEqual(b.debug(), twin.debug())
        self.assertGreater(seen["ok"], 20)
        self.assertGreater(seen["none"], 5)  # the status moves

    def test_invalid_outside_the_conditions(self):
        b = make(0, seed=3)
        d = b.damage(1, 0)  # team preview
        self.assertEqual(d.status, "invalid")
        self.assertIn("decision point", d.reason)
        support.play(b, random.Random(1), stop_after=1)
        self.assertEqual(b.request().kind, "move")
        self.assertIn(b.damage(1, 0).status, ("ok", "none", "immune", "unsupported"))
        # a tera that cannot happen: the side that has Terastallized cannot again
        used = next(a for a in range(4, 8) if b.legal_mask(1)[a])
        self.assertIn(b.damage(1, used - 4, tera=True).status, ("ok", "none", "immune", "unsupported"))
        a2 = next(a for a in range(0, 4) if b.legal_mask(2)[a])
        b.step(used, a2)
        if b.request().kind == "move":
            d = b.damage(1, 0, tera=True)
            self.assertEqual((d.status, "Terastallize" in d.reason), ("invalid", True))
        # a finished battle has no decision point
        support.play(b, random.Random(2))
        self.assertEqual(b.request().kind, "finished")
        self.assertEqual(b.damage(1, 0).status, "invalid")

    def test_bad_arguments_are_errors(self):
        b = self.at_move_point(1)
        for args in ((3, 0), (0, 0), (1, 4), (1, -1)):
            with self.assertRaises(EngineError) as cm:
                b.damage(*args)
            self.assertEqual(cm.exception.code, CONSTS["PS_ERR_ARG"])

    def test_immune_none_unsupported_and_tera_on_a_two_pokemon_battle(self):
        t1, t2 = present_vs_tackle_teams()
        b = Battle(DEX, Team(DEX, t1), Team(DEX, t2), 5)
        b.step_team([1], [1])
        self.assertEqual(b.request().kind, "move")
        names = [m["id"] for m in b.request_json(1)["active"][0]["moves"]]
        self.assertEqual(names, ["present", "tackle", "growl", "thunderwave"])
        self.assertEqual(b.damage(1, 0).status, "unsupported")  # Present's power is a draw
        self.assertIn("random draw", b.damage(1, 0).reason)
        self.assertEqual(b.damage(1, 1).status, "immune")  # Tackle against a Ghost
        self.assertEqual(b.damage(1, 2).status, "none")  # Growl
        d = b.damage(2, 0)  # Shadow Ball against an Electric type
        self.assertEqual(d.status, "ok")
        self.assertEqual(d.crit_chance, (1, 24))
        self.assertTrue(all(c > r for c, r in zip(d.crit_rolls, d.rolls)))
        self.assertGreater(d.rolls[0], d.rolls[15])
        # Terastallizing into Ghost raises the Ghost's own STAB (an original type: 2x instead of 1.5x), so Hex and Shadow Ball rise
        t = b.damage(2, 0, tera=True)
        self.assertEqual(t.status, "ok")
        self.assertGreater(t.rolls[0], d.rolls[0])


class DamageBatch(unittest.TestCase):
    """`Battle.damage_batch` over numpy arrays: shapes, errors, `out=`, and agreement with `Battle.damage` on the active pair."""

    STATUS = {"ok": CONSTS["PS_OK"], "none": CONSTS["PS_DAMAGE_NONE"], "immune": CONSTS["PS_DAMAGE_IMMUNE"],
              "unsupported": CONSTS["PS_DAMAGE_UNSUPPORTED"], "invalid": CONSTS["PS_DAMAGE_INVALID"]}

    @staticmethod
    def turn_one(i, seed=1):
        """A battle at the first move request with both teams in their own order (so the active Pokemon are team index 0)."""
        b = make(i, seed=seed)
        n1, n2 = len(PAIRS[i % len(PAIRS)][0]), len(PAIRS[i % len(PAIRS)][1])
        b.step_team(list(range(1, n1 + 1)), list(range(1, n2 + 1)))
        assert b.request().kind == "move"
        return b, n1, n2

    @staticmethod
    def all_cells(n1, n2):
        return np.array([[p, a, s, 0, d] for p, na, nd in ((1, n1, n2), (2, n2, n1)) for a in range(na) for s in range(4) for d in range(nd)], np.int32)

    def snapshot(self, b):
        return (b.request(), [b.offered_mask(p).tolist() for p in (1, 2)], [b.legal_mask(p).tolist() for p in (1, 2)], b.debug())

    def test_constants_and_shapes(self):
        self.assertEqual(pokesim.PS_DAMAGE_OK_STANDIN, 7)
        b, n1, n2 = self.turn_one(0)
        cells = self.all_cells(n1, n2)
        out = b.damage_batch(cells)
        self.assertEqual((out.dtype, out.shape), (np.int32, (len(cells), 3)))
        statuses = set(out[:, 0].tolist())
        self.assertTrue(statuses <= {0, 3, 4, 5, 6, 7}, statuses)
        ok = out[out[:, 0] == 0]
        self.assertTrue((ok[:, 1] >= ok[:, 2]).all() and (ok[:, 2] >= 0).all())
        self.assertTrue((out[~np.isin(out[:, 0], (0, 7))][:, 1:] == 0).all())
        empty = b.damage_batch(np.zeros((0, 5), np.int32))
        self.assertEqual((empty.dtype, empty.shape), (np.int32, (0, 3)))

    def test_active_cells_are_the_single_query(self):
        seen = Counter()
        for i in range(12):
            b, n1, n2 = self.turn_one(i, seed=i)
            before = self.snapshot(b)
            cells = np.array([[p, 0, s, t, 0] for p in (1, 2) for s in range(4) for t in (0, 1)], np.int32)
            out = b.damage_batch(cells)
            for (p, _, s, t, _), row in zip(cells.tolist(), out.tolist()):
                d = b.damage(p, s, tera=bool(t))
                seen[d.status] += 1
                self.assertEqual(row[0], self.STATUS[d.status])
                if d.status == "ok":
                    self.assertEqual(row[1:], [d.rolls[0], d.rolls[15]])
                else:
                    self.assertEqual(row[1:], [0, 0])
            self.assertEqual(self.snapshot(b), before)  # the battle is as it was
        self.assertGreater(seen["ok"], 20)

    def test_bench_cells_and_a_team_of_its_own_sets(self):
        for i in range(6):
            b, n1, n2 = self.turn_one(i, seed=i)
            cells = self.all_cells(n1, n2)
            plain = b.damage_batch(cells)
            # a replacement that is the side's own team changes nothing at the first request
            t1, t2 = (Team(DEX, PAIRS[i % len(PAIRS)][0]), Team(DEX, PAIRS[i % len(PAIRS)][1]))
            self.assertTrue((b.damage_batch(cells, as_p1=t1, as_p2=t2) == plain).all())
            # the rows are the cells asked one at a time
            for k in range(0, len(cells), 7):
                self.assertTrue((b.damage_batch(cells[k:k + 1]) == plain[k:k + 1]).all())

    def test_bad_cells_are_invalid_rows_and_bad_arguments_are_errors(self):
        b, n1, n2 = self.turn_one(1)
        good = [1, 0, 0, 0, 0]
        bad = [[0, 0, 0, 0, 0], [3, 0, 0, 0, 0], [1, 6, 0, 0, 0], [1, -1, 0, 0, 0], [1, 0, 4, 0, 0], [1, 0, -1, 0, 0], [1, 0, 0, 2, 0], [1, 0, 0, 0, 6], [1, 0, 0, 0, -1]]
        out = b.damage_batch(np.array([good] + bad + [good], np.int32))
        self.assertTrue((out[1:-1] == [CONSTS["PS_DAMAGE_INVALID"], 0, 0]).all())
        self.assertTrue((out[0] == out[-1]).all() and out[0][0] != CONSTS["PS_DAMAGE_INVALID"])
        # a team with another number of sets than the side has Pokemon is an argument error that writes nothing
        a1, a2 = PAIRS[1]
        resized = lambda a: a[:-1] if len(a) > 1 else a + a[:1]  # one set fewer, or one more for a team of one
        wrong = [("as_p1", Team(DEX, resized(a1))), ("as_p2", Team(DEX, resized(a2)))]
        for name, team in wrong:
            sentinel = np.full((1, 3), 4242, np.int32)
            with self.assertRaises(EngineError) as cm:
                b.damage_batch(np.array([good], np.int32), out=sentinel, **{name: team})
            self.assertEqual(cm.exception.code, CONSTS["PS_ERR_ARG"])
            self.assertTrue((sentinel == 4242).all())

    def test_dtype_shape_and_out_errors(self):
        b, n1, n2 = self.turn_one(0)
        cells = self.all_cells(n1, n2)
        with self.assertRaises(TypeError):
            b.damage_batch(cells.astype(np.int64))
        with self.assertRaises(TypeError):
            b.damage_batch(cells.tolist())
        with self.assertRaises(ValueError):
            b.damage_batch(cells[:, :4])
        with self.assertRaises(ValueError):
            b.damage_batch(np.asfortranarray(cells))
        n = len(cells)
        for bad in (np.zeros((n, 3), np.int64), np.zeros((n - 1, 3), np.int32), np.zeros((n, 2), np.int32), np.zeros((3, n), np.int32).T):
            with self.assertRaises((TypeError, ValueError)):
                b.damage_batch(cells, out=bad)
        readonly = np.zeros((n, 3), np.int32)
        readonly.flags.writeable = False
        with self.assertRaises(ValueError):
            b.damage_batch(cells, out=readonly)

    def test_out_is_filled_in_place_and_reused(self):
        b, n1, n2 = self.turn_one(2)
        cells = self.all_cells(n1, n2)
        expected = b.damage_batch(cells)
        out = np.full((len(cells), 3), 12345, np.int32)
        returned = b.damage_batch(cells, out=out)
        self.assertIs(returned, out)
        self.assertTrue((out == expected).all())
        out[:] = -7
        b.damage_batch(cells, out=out)
        self.assertTrue((out == expected).all())

    def test_a_finished_battle_has_only_invalid_rows(self):
        b = make(0, seed=4)
        support.play(b, random.Random(4))
        self.assertEqual(b.request().kind, "finished")
        out = b.damage_batch(np.array([[1, 0, 0, 0, 0], [2, 0, 1, 0, 0]], np.int32))
        self.assertTrue((out == [CONSTS["PS_DAMAGE_INVALID"], 0, 0]).all())

    def test_every_request_kind_answers(self):
        b = make(3, seed=3)
        n1, n2 = len(PAIRS[3][0]), len(PAIRS[3][1])
        cells = self.all_cells(n1, n2)
        kinds = set()
        rng = random.Random(3)
        while b.request().kind != "finished":
            kinds.add(b.request().kind)
            out = b.damage_batch(cells)
            self.assertEqual(out.shape, (len(cells), 3))
            support.play(b, rng, stop_after=1)
        self.assertTrue({"preview", "move"} <= kinds)


class FromView(unittest.TestCase):
    """`Battle.from_view`: a battle built from a description of both sides' sets and the public state answers reads as the battle it describes and cannot be stepped."""

    @staticmethod
    def description(i, **extra):
        a, b = PAIRS[i % len(PAIRS)]
        d = {"version": 1, "turn": 1, "sides": [{"team": a, "active": 0}, {"team": b, "active": 0}]}
        d.update(extra)
        return d

    def test_a_fresh_description_answers_as_the_battle_it_describes(self):
        # The first eight pairs of the campaign teams have no lead with a switch-in effect (Intimidate, a weather or terrain setter, a Paradox ability, ...): a described battle starts
        # after the switch-ins that a real one runs, so a lead with one would differ from the real battle in what that effect did, and the description would have to carry it
        # (boosts, the field). The comparison below is only valid for pairs like these.
        for i in range(8):
            real, n1, n2 = DamageBatch.turn_one(i)
            built = Battle.from_view(DEX, self.description(i))
            self.assertEqual(built.request(), real.request())
            for p in (1, 2):
                self.assertEqual(built.offered_mask(p).tolist(), real.offered_mask(p).tolist())
                self.assertEqual(built.legal_mask(p).tolist(), real.legal_mask(p).tolist())
            cells = DamageBatch.all_cells(n1, n2)
            self.assertEqual(built.damage_batch(cells).tolist(), real.damage_batch(cells).tolist())
            for slot in range(4):
                self.assertEqual(built.damage(1, slot), real.damage(1, slot))
            # the description may be given as a JSON string or as bytes
            as_text = Battle.from_view(DEX, json.dumps(self.description(i)))
            self.assertEqual(as_text.damage_batch(cells).tolist(), real.damage_batch(cells).tolist())
            self.assertEqual(Battle.from_view(DEX, json.dumps(self.description(i)).encode()).request(), real.request())

    def test_replaced_sides_are_answered_as_on_the_original(self):
        real, n1, n2 = DamageBatch.turn_one(3)
        built = Battle.from_view(DEX, self.description(3))
        a, b = PAIRS[3]
        cells = DamageBatch.all_cells(n1, n2)
        other = PAIRS[4][1][:n2] if len(PAIRS[4][1]) >= n2 else b
        t = Team(DEX, other + b[len(other):n2])
        self.assertEqual(built.damage_batch(cells, as_p2=t).tolist(), real.damage_batch(cells, as_p2=t).tolist())

    def test_the_state_it_carries_changes_the_answers(self):
        real, n1, n2 = DamageBatch.turn_one(2)
        cells = DamageBatch.all_cells(n1, n2)
        plain = Battle.from_view(DEX, self.description(2))
        boosted = self.description(2)
        boosted["sides"][0]["pokemon"] = [{"boosts": {"atk": 6, "spa": 6}}] + [{}] * (n1 - 1)
        up = Battle.from_view(DEX, boosted)
        a, b = plain.damage_batch(cells), up.damage_batch(cells)
        self.assertEqual(a.shape, b.shape)
        self.assertTrue((b[:, 1] >= a[:, 1]).all() and (b[:, 1] > a[:, 1]).any())

    def test_stepping_is_refused_and_a_fork_stays_read_only(self):
        built = Battle.from_view(DEX, self.description(1))
        before = (built.request(), built.debug())
        for b in (built, built.fork()):
            with self.assertRaises(EngineError) as cm:
                b.step(0, 0)
            self.assertEqual(cm.exception.code, CONSTS["PS_ERR_READ_ONLY"])
            with self.assertRaises(EngineError) as cm:
                b.step_team([1], [1])
            self.assertEqual(cm.exception.code, CONSTS["PS_ERR_READ_ONLY"])
        self.assertEqual((built.request(), built.debug()), before)

    def test_a_description_that_cannot_be_taken_is_a_parse_error_with_the_reason(self):
        bad = [("not json", "not JSON"), ({"version": 2, "turn": 1, "sides": []}, "version"),
               (self.description(0, turn=0), "turn"), (self.description(0, colour="red"), "colour")]
        fainted = self.description(0)
        fainted["sides"][0]["pokemon"] = [{"hp": 0}] + [{}] * (len(PAIRS[0][0]) - 1)
        bad.append((fainted, "fainted"))
        for spec, word in bad:
            with self.assertRaises(EngineError) as cm:
                Battle.from_view(DEX, spec)
            self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
            self.assertIn(word, cm.exception.message)


class SeededFromView(unittest.TestCase):
    """`Battle.from_view(dex, spec, seed=...)`: the described battle played forward from a seeded generator. `seed=None` stays the read-only battle."""

    description = staticmethod(FromView.description)

    def test_a_seeded_view_steps_forks_reseeds_and_plays_to_the_end(self):
        built = Battle.from_view(DEX, self.description(1), seed=123)
        self.assertEqual(built.request().kind, "move")
        before = built.debug()
        # a fork keeps the generator: the same actions reach the same state; a reseeded one is its own
        fork = built.fork()
        a1, a2 = support.pick(built.offered_mask(1), random.Random(1)), support.pick(built.offered_mask(2), random.Random(2))
        self.assertEqual(built.step(a1, a2), "ok")
        self.assertEqual(fork.step(a1, a2), "ok")
        self.assertNotEqual(built.debug(), before)
        self.assertEqual(built.debug(), fork.debug())
        again = Battle.from_view(DEX, self.description(1), seed=123)
        self.assertEqual(again.step(a1, a2), "ok")
        self.assertEqual(again.debug(), built.debug())
        # a reseed is the new generator: two copies reseeded alike agree, whatever their history
        left, right = Battle.from_view(DEX, self.description(1), seed=1), Battle.from_view(DEX, self.description(1), seed=2)
        left.reseed(77)
        right.reseed(77)
        support.play(left, random.Random(4))
        support.play(right, random.Random(4))
        self.assertEqual(left.debug(), right.debug())
        self.assertIn(left.request().winner, (1, 2, 3))
        self.assertIn(fork.fork().request().kind, ("move", "switch", "finished"))

    def test_seeded_views_play_to_completion_in_a_batch(self):
        battles = [Battle.from_view(DEX, self.description(i), seed=1000 + i) for i in range(16)]
        batch = BattleBatch(battles)
        rng = np.random.default_rng(11)
        for _ in range(5000):
            req = batch.requests()
            if (req[:, 0] == 3).all():
                break
            a = []
            for player in (1, 2):
                m = batch.offered_masks(player)
                choice = np.where(m.any(axis=1), (rng.random(m.shape) * m).argmax(axis=1), -1).astype(np.int32)
                a.append(choice)
            status = batch.step(a[0], a[1])
            finished = req[:, 0] == 3
            self.assertTrue(((status >= 0) | (finished & (status == -2))).all(), status)
        else:
            self.fail("the batch did not end")
        self.assertTrue((batch.requests()[:, 3] > 0).all())

    def test_no_seed_is_still_read_only(self):
        built = Battle.from_view(DEX, self.description(1), seed=None)
        for b in (built, built.fork()):
            with self.assertRaises(EngineError) as cm:
                b.step(0, 0)
            self.assertEqual(cm.exception.code, CONSTS["PS_ERR_READ_ONLY"])
        seeded = Battle.from_view(DEX, self.description(1), seed=0)
        self.assertEqual(seeded.step(support.pick(seeded.offered_mask(1), random.Random(1)), support.pick(seeded.offered_mask(2), random.Random(2))), "ok")

    def test_a_description_that_cannot_be_taken_is_a_parse_error_with_the_seed_too(self):
        with self.assertRaises(EngineError) as cm:
            Battle.from_view(DEX, self.description(0, turn=0), seed=5)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
        self.assertIn("turn", cm.exception.message)

    def test_a_seed_outside_the_64_bits_or_not_an_integer_is_a_value_error(self):
        for bad in (-1, 2**64, True, 1.5, "3"):
            with self.assertRaises(ValueError, msg=repr(bad)):
                Battle.from_view(DEX, self.description(1), seed=bad)
        Battle.from_view(DEX, self.description(1), seed=2**64 - 1)


class MidTurnFromView(unittest.TestCase):
    """`Battle.from_view` at a switch request in the middle of a turn: a pivot's and an Eject Button's. The built battle asks the sides the real battle asks, offers and accepts the same
    choices, and answers `damage_batch` as the real battle does; a description that Showdown cannot produce is a parse error with the reason."""

    BASE = {"level": 100, "nature": "Hardy", "evs": {"hp": 0, "atk": 0, "def": 0, "spa": 0, "spd": 0, "spe": 0}, "ivs": {"hp": 31, "atk": 31, "def": 31, "spa": 31, "spd": 31, "spe": 31}}

    def mon(self, species, moves, ability="noability", item="", gender="M", **extra):
        return dict(self.BASE, species=species, moves=moves, ability=ability, item=item, gender=gender, teraType="Normal", **extra)

    def teams(self, p2_item=""):
        # Scizor (65 base Speed) moves before Snorlax (30), and both have a bench Pokemon
        p1 = [self.mon("scizor", ["uturn", "tackle"], ability="technician"), self.mon("garchomp", ["earthquake", "tackle"], ability="roughskin")]
        p2 = [self.mon("snorlax", ["tackle", "bodyslam"], ability="immunity", item=p2_item), self.mon("blissey", ["tackle", "softboiled"], ability="naturalcure")]
        return p1, p2

    def real(self, a1, a2, p2_item=""):
        p1, p2 = self.teams(p2_item)
        b = Battle(DEX, Team(DEX, p1), Team(DEX, p2), 1)
        b.step_team([1, 2], [1, 2])
        self.assertEqual(b.step(a1, a2), "ok")
        return b, p1, p2

    @staticmethod
    def hp(b, player):
        """A side's HP by team index, from its own request (the sides' orders are the teams': nothing has switched)."""
        pokemon = (b.request_json(player) or {}).get("side", {}).get("pokemon", [])
        return [[int(x) for x in p["condition"].split()[0].split("/")] for p in pokemon]

    def view(self, b, p1, p2, side1=None, side2=None, residual_pending=None):
        """The description of the battle at its switch request: both sets, each side's HP, and the mid-turn keys given for each side (`side1`, `side2`), `residual_pending` at the top."""
        d = {"version": 1, "turn": 1, "request": "switch", "sides": []}
        extra = {1: dict(side1 or {}), 2: dict(side2 or {})}
        if residual_pending is not None:
            d["residual_pending"] = residual_pending
        for player, team in ((1, p1), (2, p2)):
            d["sides"].append(dict(team=team, active=0, pokemon=[{"hp": hp[0]} for hp in self.hp(b, player)], **extra[player]))
        return d

    def assert_same(self, real, built):
        self.assertEqual(built.request(), real.request())
        for p in (1, 2):
            self.assertEqual(built.offered_mask(p).tolist(), real.offered_mask(p).tolist())
            self.assertEqual(built.legal_mask(p).tolist(), real.legal_mask(p).tolist())
        cells = DamageBatch.all_cells(2, 2)
        a, b = real.damage_batch(cells), built.damage_batch(cells)
        self.assertEqual(b.tolist(), a.tolist())
        return a

    def test_a_pivot_with_the_foes_move_still_queued(self):
        real, p1, p2 = self.real(0, 0)  # U-turn, Tackle: Scizor moves first and flags itself
        self.assertEqual((real.request().kind, real.request().p1_asked, real.request().p2_asked), ("switch", True, False))
        built = Battle.from_view(DEX, self.view(real, p1, p2, side1={"switch_flag": "move", "switch_move": "uturn"}, side2={"move_pending": True}, residual_pending=True))
        rows = self.assert_same(real, built)
        self.assertTrue((rows[:, 0] == CONSTS["PS_OK"]).any())  # the answers are damage, not only invalid rows
        # the battle is read-only, as every battle from a view
        with self.assertRaises(EngineError) as cm:
            built.step(8, None)
        self.assertEqual(cm.exception.code, CONSTS["PS_ERR_READ_ONLY"])

    def test_a_pivot_after_the_foe_has_moved_leaves_only_the_residual(self):
        # Snorlax moves second: with the roles swapped Scizor is the slow one, so Snorlax's Tackle comes first and Scizor's U-turn leaves the residual alone
        p1 = [self.mon("scizor", ["uturn", "tackle"], ability="technician", evs={"hp": 0, "atk": 0, "def": 0, "spa": 0, "spd": 0, "spe": 0}), self.mon("garchomp", ["earthquake", "tackle"], ability="roughskin")]
        p2 = [self.mon("jolteon", ["tackle", "bodyslam"], ability="voltabsorb"), self.mon("blissey", ["tackle", "softboiled"], ability="naturalcure")]
        real = Battle(DEX, Team(DEX, p1), Team(DEX, p2), 1)
        real.step_team([1, 2], [1, 2])
        self.assertEqual(real.step(0, 0), "ok")
        self.assertEqual((real.request().kind, real.request().p1_asked, real.request().p2_asked), ("switch", True, False))
        built = Battle.from_view(DEX, self.view(real, p1, p2, side1={"switch_flag": "move", "switch_move": "uturn"}, residual_pending=True))
        self.assert_same(real, built)

    def test_a_seeded_pivot_view_steps_through_the_residual_and_refuses_the_pending_move(self):
        real, p1, p2 = self.real(0, 0)
        pending = self.view(real, p1, p2, side1={"switch_flag": "move", "switch_move": "uturn"}, side2={"move_pending": True}, residual_pending=True)
        # the queued move of the foe is not in the description: the seeded battle is refused, the read-only one is still built
        with self.assertRaises(EngineError) as cm:
            Battle.from_view(DEX, pending, seed=1)
        self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
        self.assertIn("move_pending", cm.exception.message)
        Battle.from_view(DEX, pending)
        # the residual alone is played on: the switch, the residual, and the next turn's request
        p1 = [self.mon("scizor", ["uturn", "tackle"], ability="technician"), self.mon("garchomp", ["earthquake", "tackle"], ability="roughskin")]
        p2 = [self.mon("jolteon", ["tackle", "bodyslam"], ability="voltabsorb"), self.mon("blissey", ["tackle", "softboiled"], ability="naturalcure")]
        slow = Battle(DEX, Team(DEX, p1), Team(DEX, p2), 1)
        slow.step_team([1, 2], [1, 2])
        self.assertEqual(slow.step(0, 0), "ok")
        view = self.view(slow, p1, p2, side1={"switch_flag": "move", "switch_move": "uturn"}, residual_pending=True)
        built = Battle.from_view(DEX, view, seed=9)
        self.assertEqual((built.request().kind, built.request().p1_asked, built.request().p2_asked), ("switch", True, False))
        self.assertEqual(built.step(support.pick(built.offered_mask(1), random.Random(3)), None), "ok")
        self.assertEqual(built.request().kind, "move")
        support.play(built, random.Random(5))
        self.assertIn(built.request().winner, (1, 2, 3))

    def test_an_eject_button_holder_that_was_hit_before_it_moved(self):
        real, p1, p2 = self.real(1, 0, p2_item="ejectbutton")  # Scizor's Tackle hits Snorlax, which has not moved: its Eject Button forces it out
        self.assertEqual((real.request().kind, real.request().p1_asked, real.request().p2_asked), ("switch", False, True))
        view = self.view(real, p1, p2, side2={"switch_flag": "forced"}, residual_pending=True)
        view["sides"][1]["pokemon"][0]["item"] = ""  # the button is used
        built = Battle.from_view(DEX, view)
        self.assert_same(real, built)

    def test_a_refused_combination_is_a_parse_error_with_the_reason(self):
        # the refusals themselves are the hedgehog property's (`midTurnRefusals`); this is the C ABI's error path for two of them
        real, p1, p2 = self.real(0, 0)
        good = dict(side1={"switch_flag": "move", "switch_move": "uturn"}, side2={"move_pending": True}, residual_pending=True)
        Battle.from_view(DEX, self.view(real, p1, p2, **good))  # (the description itself is fine)
        no_move = dict(good, side1={"switch_flag": "move"})
        move_request = self.view(real, p1, p2, **good)
        move_request["request"] = "move"
        for spec, word in ((self.view(real, p1, p2, **no_move), "switch_move"), (move_request, "belongs to a switch request")):
            with self.assertRaises(EngineError) as cm:
                Battle.from_view(DEX, spec)
            self.assertEqual(cm.exception.code, pokesim.PS_ERR_PARSE)
            self.assertIn(word, cm.exception.message)

    def test_a_description_without_the_keys_is_what_it_was(self):
        # a replacement request after a faint, as before: the fainted Pokemon is asked, nothing is queued, and a client that writes the keys as false or null gets the same battle
        real, p1, p2 = self.real(0, 0)
        plain = self.view(real, p1, p2)
        plain["sides"][1]["pokemon"][0]["hp"] = 0
        a = Battle.from_view(DEX, plain)
        self.assertEqual((a.request().kind, a.request().p1_asked, a.request().p2_asked), ("switch", False, True))
        explicit = self.view(real, p1, p2, side1={"move_pending": False, "switch_flag": None}, side2={"move_pending": False}, residual_pending=False)
        explicit["sides"][1]["pokemon"][0]["hp"] = 0
        b = Battle.from_view(DEX, explicit)
        cells = DamageBatch.all_cells(2, 2)
        self.assertEqual(b.damage_batch(cells).tolist(), a.damage_batch(cells).tolist())
        self.assertEqual((b.offered_mask(1).tolist(), b.offered_mask(2).tolist()), (a.offered_mask(1).tolist(), a.offered_mask(2).tolist()))


class Snapshot(unittest.TestCase):
    """The flat battle image and the static dex tables (include/pokesim_snapshot.h)."""

    C = CONSTS

    def mon(self, snap, side, orig):
        base = self.C["PS_SNAP_SIDE1"] + side * self.C["PS_SNAP_SIDE_WORDS"] + self.C["PS_SNAP_S_MONS"] + orig * self.C["PS_SNAP_MON_WORDS"]
        return snap[base:base + self.C["PS_SNAP_MON_WORDS"]]

    def side(self, snap, side):
        base = self.C["PS_SNAP_SIDE1"] + side * self.C["PS_SNAP_SIDE_WORDS"]
        return snap[base:base + self.C["PS_SNAP_S_MONS"]]

    def test_sizes_agree(self):
        n = pokesim.core._raw_lib().ps_snapshot_words()
        self.assertEqual(n, self.C["PS_SNAP_WORDS"])
        self.assertEqual(n, pokesim.SNAPSHOT_WORDS)
        self.assertEqual(n, self.C["PS_SNAP_HEADER_WORDS"] + 2 * self.C["PS_SNAP_SIDE_WORDS"])
        self.assertEqual(self.C["PS_SNAP_SIDE_WORDS"], self.C["PS_SNAP_S_MONS"] + 6 * self.C["PS_SNAP_MON_WORDS"])
        snap = make(0).snapshot()
        self.assertEqual((snap.dtype, snap.shape), (np.int32, (n,)))
        self.assertEqual(snap[self.C["PS_SNAP_H_VERSION"]], self.C["PS_SNAP_VERSION"])

    def test_a_playout_keeps_the_image_consistent_with_the_requests(self):
        C = self.C
        for i in range(6):
            b = make(i, seed=i)
            rng = random.Random(i)
            buf = np.full(C["PS_SNAP_WORDS"], 12345, np.int32)  # a dirty buffer: every word is written
            steps = 0
            while True:
                req = b.request()
                snap = b.snapshot(out=buf)
                self.assertIs(snap, buf)
                self.assertTrue(np.array_equal(snap, b.snapshot()))
                self.assertEqual(snap[C["PS_SNAP_H_REQUEST"]], {"preview": 1, "move": 2, "switch": 3, "finished": 0}[req.kind])
                self.assertEqual(snap[C["PS_SNAP_H_RESULT"]], req.winner)
                self.assertEqual(bool(snap[C["PS_SNAP_H_ASKED_P1"]]), req.p1_asked)
                self.assertEqual(bool(snap[C["PS_SNAP_H_ASKED_P2"]]), req.p2_asked)
                for side in (0, 1):
                    pokemon = b.request_json(side + 1)["side"]["pokemon"] if req.kind != "finished" else []
                    sd = self.side(snap, side)
                    slots = list(sd[C["PS_SNAP_S_SLOTS"]:C["PS_SNAP_S_SLOTS"] + 6])
                    self.assertEqual(sorted(slots), list(range(6)))
                    for slot, mon_json in enumerate(pokemon):
                        m = self.mon(snap, side, slots[slot])
                        cond = mon_json["condition"].split()
                        hp, _, max_hp = cond[0].partition("/")
                        self.assertEqual(int(hp), m[C["PS_SNAP_M_HP"]])
                        if max_hp:  # a fainted Pokemon's condition is "0 fnt"
                            self.assertEqual(int(max_hp), m[C["PS_SNAP_M_MAX_HP"]])
                        status = {"": 0, "brn": 1, "par": 2, "psn": 3, "tox": 4, "frz": 5, "slp": 6, "fnt": 0}[cond[1] if len(cond) > 1 else ""]
                        self.assertEqual(status, m[C["PS_SNAP_M_STATUS"]])
                        self.assertLessEqual(m[C["PS_SNAP_M_HP"]], m[C["PS_SNAP_M_MAX_HP"]])
                        self.assertEqual(m[C["PS_SNAP_M_HP"]] == 0, bool(m[C["PS_SNAP_M_FAINTED"]]))
                        self.assertEqual(re.sub(r"[^a-z0-9]", "", unicodedata.normalize("NFKD", mon_json["details"].split(",")[0]).encode("ascii", "ignore").decode().lower()),
                                         DEX.name(C["PS_DEXNAME_SPECIES"], int(m[C["PS_SNAP_M_BASE_SPECIES"]])))
                        self.assertEqual(DEX.name(C["PS_DEXNAME_ITEMS"], int(m[C["PS_SNAP_M_ITEM"]])) if m[C["PS_SNAP_M_ITEM"]] >= 0 else "", mon_json["item"])
                        self.assertEqual(DEX.name(C["PS_DEXNAME_ABILITIES"], int(m[C["PS_SNAP_M_BASE_ABILITY"]])), mon_json["baseAbility"])
                if req.kind == "finished" or steps > 400:
                    break
                steps += 1
                if req.kind == "preview":
                    b.step_team(support.preview_order(b, rng, 1), support.preview_order(b, rng, 2))
                else:
                    a = [support.pick(b.offered_mask(p), rng) if asked else None for p, asked in ((1, req.p1_asked), (2, req.p2_asked))]
                    b.step(a[0], a[1])

    def test_a_fork_and_a_stepped_fork(self):
        b = make(1, seed=5)
        b.step_team(list(range(1, len(b.request_json(1)["side"]["pokemon"]) + 1)), list(range(1, len(b.request_json(2)["side"]["pokemon"]) + 1)))
        before = b.snapshot()
        f = b.fork()
        self.assertTrue(np.array_equal(f.snapshot(), before))
        f.step(0, 0)
        self.assertTrue(np.array_equal(b.snapshot(), before), "stepping a fork changed the original's image")
        self.assertFalse(np.array_equal(f.snapshot(), before), "a step changed nothing in the image")
        # the same step on the original reaches the same image (a fork keeps the generator)
        b.step(0, 0)
        self.assertTrue(np.array_equal(b.snapshot(), f.snapshot()))
        f.close()

    def test_a_buffer_that_is_too_small_is_refused(self):
        b = make(0)
        out = pokesim._lib.ffi.new("int32_t[]", pokesim.SNAPSHOT_WORDS)
        raw = pokesim.core._raw_lib()
        self.assertEqual(raw.ps_battle_snapshot(b._p, out, pokesim.SNAPSHOT_WORDS - 1), CONSTS["PS_ERR_ARG"])
        self.assertEqual(raw.ps_battle_snapshot(b._p, pokesim._lib.ffi.NULL, pokesim.SNAPSHOT_WORDS), CONSTS["PS_ERR_ARG"])
        self.assertEqual(raw.ps_battle_snapshot(b._p, out, pokesim.SNAPSHOT_WORDS), CONSTS["PS_OK"])
        with self.assertRaises(TypeError):
            b.snapshot(out=np.zeros(pokesim.SNAPSHOT_WORDS, np.int64))

    def test_dex_tables_and_names(self):
        C = self.C
        counts = DEX.table(C["PS_DEX_COUNTS"])
        self.assertEqual(counts.shape, (1, C["PS_DEX_COUNTS_COLS"]))
        n_species, n_moves, n_items, n_abilities, n_types, n_conds, n_fields, n_natures = (int(x) for x in counts[0])
        self.assertEqual(DEX.table(C["PS_DEX_SPECIES"]).shape, (n_species, C["PS_DEX_SPECIES_COLS"]))
        self.assertEqual(DEX.table(C["PS_DEX_MOVES"]).shape, (n_moves, C["PS_DEX_MOVES_COLS"]))
        self.assertEqual(DEX.table(C["PS_DEX_TYPE_CHART"]).shape, (n_types, n_types))
        self.assertEqual(DEX.table(C["PS_DEX_ITEMS"]).shape, (n_items, C["PS_DEX_ITEMS_COLS"]))
        self.assertEqual(DEX.table(C["PS_DEX_ABILITIES"]).shape, (n_abilities, C["PS_DEX_ABILITIES_COLS"]))
        chart = DEX.table(C["PS_DEX_TYPE_CHART"])
        self.assertTrue(((chart >= 0) & (chart <= 3)).all())
        species = DEX.table(C["PS_DEX_SPECIES"])
        base = species[:, C["PS_DEX_SPECIES_BASE_SPECIES"]]
        self.assertTrue(((base >= 0) & (base < n_species)).all())
        self.assertTrue((counts[0, [C["PS_DEX_COUNT_SPECIES"], C["PS_DEX_COUNT_MOVES"]]] == [n_species, n_moves]).all())
        for kind, count in ((C["PS_DEXNAME_SPECIES"], n_species), (C["PS_DEXNAME_MOVES"], n_moves), (C["PS_DEXNAME_ITEMS"], n_items), (C["PS_DEXNAME_ABILITIES"], n_abilities),
                            (C["PS_DEXNAME_TYPES"], n_types), (C["PS_DEXNAME_CONDS"], n_conds), (C["PS_DEXNAME_FIELD_CONDS"], n_fields), (C["PS_DEXNAME_NATURES"], n_natures)):
            for i in (0, count - 1):
                self.assertTrue(re.fullmatch(r"[a-z0-9]+", DEX.name(kind, i)), (kind, i))
            with self.assertRaises(EngineError):
                DEX.name(kind, count)
        self.assertEqual(DEX.name(C["PS_DEXNAME_MOVES"], int(np.flatnonzero([DEX.name(C["PS_DEXNAME_MOVES"], i) == "tackle" for i in range(n_moves)])[0])), "tackle")
        with self.assertRaises(EngineError):
            DEX.table(99)
        with self.assertRaises(EngineError):
            DEX.name(99, 0)

    def test_the_ids_of_a_snapshot_are_inside_the_tables(self):
        C = self.C
        counts = [int(x) for x in DEX.table(C["PS_DEX_COUNTS"])[0]]
        b = make(2, seed=9)
        rng = random.Random(2)
        for _ in range(60):
            req = b.request()
            if req.kind == "finished":
                break
            snap = b.snapshot()
            for side in (0, 1):
                for orig in range(6):
                    m = self.mon(snap, side, orig)
                    self.assertTrue(0 <= m[C["PS_SNAP_M_SPECIES"]] < counts[0])
                    self.assertTrue(-1 <= m[C["PS_SNAP_M_ITEM"]] < counts[2])
                    self.assertTrue(0 <= m[C["PS_SNAP_M_ABILITY"]] < counts[3])
                    for t in m[C["PS_SNAP_M_TYPES"]:C["PS_SNAP_M_TYPES"] + 3]:
                        self.assertTrue(-2 <= t < counts[4])
                    for k in range(m[C["PS_SNAP_M_VOLATILE_COUNT"]]):
                        if k < C["PS_SNAP_M_VOLATILE_CAP"]:
                            self.assertTrue(0 <= m[C["PS_SNAP_M_VOLATILES"] + 4 * k] < counts[5])
            if req.kind == "preview":
                b.step_team(support.preview_order(b, rng, 1), support.preview_order(b, rng, 2))
            else:
                a = [support.pick(b.offered_mask(p), rng) if asked else None for p, asked in ((1, req.p1_asked), (2, req.p2_asked))]
                b.step(a[0], a[1])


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
