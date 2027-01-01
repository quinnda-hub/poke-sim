"""Dex, Team, Battle and BattleBatch over libpokesim.so (include/pokesim.h; docs/ffi.md)."""
import atexit
import json
import numbers
import operator
import weakref
from collections import namedtuple

import numpy as np

from ._lib import CONSTS, ffi, lib as _raw_lib
from .messages import Schema

NUM_ACTIONS = CONSTS["PS_NUM_ACTIONS"]
NO_ACTION = CONSTS["PS_NO_ACTION"]
_OK, _R1, _R2 = CONSTS["PS_OK"], CONSTS["PS_REJECTED_P1"], CONSTS["PS_REJECTED_P2"]
_ERR_ARG = CONSTS["PS_ERR_ARG"]
_CHANNELS = {"omniscient": 0, "spectator": 1, "p1": 2, "p2": 3}
_KINDS = ("preview", "move", "switch", "finished")
_STATUS_NAMES = {_OK: "ok", _R1: "rejected_p1", _R2: "rejected_p2"}
_DAMAGE_STATUSES = {CONSTS["PS_DAMAGE_NONE"]: "none", CONSTS["PS_DAMAGE_IMMUNE"]: "immune",
                    CONSTS["PS_DAMAGE_UNSUPPORTED"]: "unsupported", CONSTS["PS_DAMAGE_INVALID"]: "invalid"}

SNAPSHOT_WORDS = CONSTS["PS_SNAP_WORDS"]
# the columns of each table kind (include/pokesim_snapshot.h); the type chart is square, so its columns are its rows
_DEX_TABLE_COLS = {
    CONSTS["PS_DEX_COUNTS"]: CONSTS["PS_DEX_COUNTS_COLS"],
    CONSTS["PS_DEX_SPECIES"]: CONSTS["PS_DEX_SPECIES_COLS"],
    CONSTS["PS_DEX_MOVES"]: CONSTS["PS_DEX_MOVES_COLS"],
    CONSTS["PS_DEX_TYPE_CHART"]: None,
    CONSTS["PS_DEX_ITEMS"]: CONSTS["PS_DEX_ITEMS_COLS"],
    CONSTS["PS_DEX_ABILITIES"]: CONSTS["PS_DEX_ABILITIES_COLS"],
}

Request = namedtuple("Request", "kind p1_asked p2_asked winner")
"""`kind` is "preview", "move", "switch" or "finished"; `winner` is 0 (none yet), 1, 2 or 3 (tie)."""

Damage = namedtuple("Damage", "status rolls crit_rolls crit_chance reason")
"""The answer of `Battle.damage`. `status` is "ok" (the others are empty), "none" (no damage: a status move, a move that fails before the hit), "immune",
"unsupported" or "invalid" (`reason` says why). With "ok": `rolls` is 16 ints, the damage for the roll draw 0..15 in the engine's own order (highest
first, as long as it is below 65,536, where Showdown keeps the low 16 bits, and no product of the formula passes 32 bits); `crit_rolls` the same for a critical hit, or None when no critical hit can happen; `crit_chance` is (numerator, denominator),
(1, 1) when the hit is certain to crit (then `rolls` are the critical hit's), (0, 1) for none."""


class EngineError(Exception):
    """A negative status of the C API, with its code and the library's last error message."""

    def __init__(self, code, message):
        super().__init__("%s (code %d)" % (message, code))
        self.code = code
        self.message = message


_inited = False
_shut = False


def lib():
    """The loaded library, with the runtime started (with the defaults if `init` was not called): every entry point goes through here,
    since a Haskell export called before the runtime is up kills the process."""
    if not _inited:
        init()
    return _raw_lib()


def init(rts_opts="-A64m"):
    """Start the Haskell runtime (once per process; later calls do nothing, and ignore their options). Any other entry point calls it with
    the defaults if you have not. The runtime is shut down when the interpreter exits (an `atexit` hook), after which no handle is freed.

    Two ways the process can still die, which no exception reports: an invalid RTS option (or a bad GHCRTS environment variable) makes the
    runtime print its usage and exit the process, and heap exhaustion under a `-M` limit makes it exit ("Heap exhausted"). Use options you
    have tried, and give `-M` room."""
    global _inited
    if _inited:
        return
    code = _raw_lib().ps_init(rts_opts.encode() if rts_opts is not None else ffi.NULL)
    if code < 0:  # the runtime is not up, so there is no last_error to read
        raise EngineError(code, "ps_init failed")
    _inited = True
    atexit.register(_shutdown)


def _shutdown():
    """Stop the runtime before the interpreter unloads the library (its timer thread must not outlive the code it runs)."""
    global _shut
    if _inited and not _shut:
        _shut = True
        _raw_lib().ps_exit()


def _free(name, ptr):
    """Free a handle, unless the runtime is already shut down (finalizers that run during interpreter teardown)."""
    if not _shut:
        getattr(_raw_lib(), name)(ptr)


def last_error():
    buf = ffi.new("char[]", 4096)
    lib().ps_last_error(buf, 4096)
    return ffi.string(buf).decode("utf-8", "replace")


def _check(code):
    """Raise EngineError for a negative status; a positive one (a rejection) is returned."""
    if code < 0:
        raise EngineError(code, last_error())
    return code


def _action(a):
    return NO_ACTION if a is None else int(a)


def _channel(c):
    if isinstance(c, str):
        try:
            return _CHANNELS[c]
        except KeyError:
            raise ValueError("channel must be one of %s or 0..3" % ", ".join(_CHANNELS)) from None
    return int(c)


class Dex:
    """The game data, loaded from the engine's data/gen9 directory."""

    def __init__(self, path):
        init()
        out = ffi.new("ps_dex **")
        _check(lib().ps_dex_load(str(path).encode(), out))
        self._p = out[0]
        self._fin = weakref.finalize(self, _free, "ps_dex_free", self._p)
        self._fin.atexit = False

    def table(self, kind):
        """A static table of the dex as an int32 array of shape (rows, columns): `kind` is a `PS_DEX_*` (counts, species, moves, type chart, items,
        abilities; the columns are in include/pokesim_snapshot.h and docs/ffi.md). The ids in a snapshot index these tables. Built again by each call."""
        n = _check(lib().ps_dex_table(self._p, kind, ffi.NULL, 0))
        arr = np.zeros(n, np.int32)
        if n:
            _check(lib().ps_dex_table(self._p, kind, ffi.from_buffer("int32_t[]", arr, require_writable=True), n))
        cols = _DEX_TABLE_COLS[kind] or int(round(n ** 0.5))
        return arr.reshape(n // cols if cols else 0, cols)

    def name(self, kind, ident):
        """The `toID` name of an entry: `kind` is a `PS_DEXNAME_*` (species, moves, items, abilities, types, conditions, field conditions, natures)."""
        n = _check(lib().ps_dex_name(self._p, kind, ident, ffi.NULL, 0))
        buf = ffi.new("char[]", n + 1)
        _check(lib().ps_dex_name(self._p, kind, ident, buf, n + 1))
        return ffi.string(buf, n).decode("ascii")


class Team:
    """A team: a Showdown PokemonSet JSON array (text, bytes, or a list of dicts)."""

    def __init__(self, dex, sets):
        if isinstance(sets, str):
            data = sets.encode("utf-8")
        elif isinstance(sets, (bytes, bytearray)):
            data = bytes(sets)
        else:
            data = json.dumps(sets).encode("utf-8")
        out = ffi.new("ps_team **")
        _check(lib().ps_team_parse(dex._p, data, len(data), out))
        self._p = out[0]
        self._fin = weakref.finalize(self, _free, "ps_team_free", self._p)
        self._fin.atexit = False


_schema = None


def schema():
    """The message schema of the library (decoded once), as a `messages.Schema`."""
    global _schema
    if _schema is None:
        _schema = Schema(json.loads(_read_text(lib().ps_msg_schema)))
    return _schema


def _read_bytes(fn, *args, nul):
    """Call a `buf, len, needed` function, sizing the buffer by what the first call reports."""
    cap = 1 << 14
    needed = ffi.new("size_t *")
    while True:
        buf = ffi.new("char[]", cap)
        rc = fn(*args, buf, cap, needed)
        if rc == _ERR_ARG and needed[0] + (1 if nul else 0) > cap:
            cap = needed[0] + 1
            continue
        _check(rc)
        return ffi.buffer(buf, needed[0])[:]


def _read_text(fn, *args):
    return _read_bytes(fn, *args, nul=True).decode("utf-8")


class Battle:
    """One battle. The handle is a mutable cell over immutable values: `fork` copies it in O(1)."""

    def __init__(self, dex, team1, team2, seed, names=None, log=False, _ptr=None):
        self._dex = dex
        if _ptr is None:
            n1, n2 = (None, None) if names is None else names
            out = ffi.new("ps_battle **")
            _check(lib().ps_battle_new(dex._p, team1._p, team2._p, seed,
                                       ffi.NULL if n1 is None else n1.encode("utf-8"),
                                       ffi.NULL if n2 is None else n2.encode("utf-8"), out))
            _ptr = out[0]
            self._adopt(_ptr)
            if log:
                self.set_logging(True)
            else:
                self.clear_log()
        else:
            self._adopt(_ptr)

    @classmethod
    def from_view(cls, dex, spec, seed=None):
        """A battle at a move decision point built from the description of one side's view (docs/ffi.md, "A battle from a view"): `spec` is a dict, a JSON string or UTF-8 bytes,
        version 1, with both sides' sets and the public state as a Showdown client sees it. It answers every read (`request_json`, the masks, `damage`, `damage_batch`, the log).
        With `seed` None (the default) it is `ps_battle_from_view`: the battle cannot be stepped, `step` and `step_team` raise `EngineError` (code `PS_ERR_READ_ONLY`), and neither can its
        forks. With an integer `seed` it is `ps_battle_from_view_seeded`: the battle is played forward as any other, from a generator seeded with `seed` (`fork`, `reseed`, `step`
        and `BattleBatch` work), and a description whose turn cannot be played on (a request in the middle of a turn with `move_pending`, whose queued move the description does not
        name) is refused. A description that cannot be taken raises `EngineError` (code `PS_ERR_PARSE`) with the reason."""
        if isinstance(spec, str):
            data = spec.encode("utf-8")
        elif isinstance(spec, (bytes, bytearray)):
            data = bytes(spec)
        else:
            data = json.dumps(spec).encode("utf-8")
        out = ffi.new("ps_battle **")
        if seed is None:
            _check(lib().ps_battle_from_view(dex._p, data, len(data), out))
        else:
            if isinstance(seed, bool) or not isinstance(seed, numbers.Integral) or not 0 <= int(seed) < 2**64:
                raise ValueError("seed must be an integer from 0 to 2**64 - 1 or None")
            _check(lib().ps_battle_from_view_seeded(dex._p, data, len(data), int(seed), out))
        return cls(dex, None, None, 0, _ptr=out[0])

    def _adopt(self, ptr):
        self._p = ptr
        self._fin = weakref.finalize(self, _free, "ps_battle_free", ptr)
        self._fin.atexit = False

    def close(self):
        """Free the handle now (it is otherwise freed with the object). The object cannot be used afterwards."""
        self._fin()
        self._p = ffi.NULL

    def fork(self):
        """A copy that evolves independently (same generator, log mode and pending messages)."""
        out = ffi.new("ps_battle **")
        _check(lib().ps_battle_fork(self._p, out))
        return Battle(self._dex, None, None, 0, _ptr=out[0])

    def reseed(self, seed):
        _check(lib().ps_battle_reseed(self._p, seed))

    def set_logging(self, on):
        _check(lib().ps_battle_set_logging(self._p, 1 if on else 0))

    def set_time(self, t):
        _check(lib().ps_battle_set_time(self._p, int(t)))

    def request(self):
        """The decision point: a Request(kind, p1_asked, p2_asked, winner)."""
        out = ffi.new("int32_t[4]")
        _check(lib().ps_request(self._p, out))
        return Request(_KINDS[out[0]], bool(out[1]), bool(out[2]), out[3])

    def request_json(self, player):
        """The player's (1 or 2) request as Showdown's JSON, as a dict (None once the battle is over)."""
        return json.loads(_read_text(lib().ps_request_json, self._p, player))

    def offered_mask(self, player):
        """What the player's request offers (numpy uint8, PS_NUM_ACTIONS): the mask to choose from under hidden information."""
        arr = np.zeros(NUM_ACTIONS, np.uint8)
        _check(lib().ps_offered_mask(self._p, player, ffi.from_buffer("uint8_t[]", arr)))
        return arr

    def legal_mask(self, player):
        """What the engine accepts (omniscient; for self-play and search over known states)."""
        arr = np.zeros(NUM_ACTIONS, np.uint8)
        _check(lib().ps_legal_mask(self._p, player, ffi.from_buffer("uint8_t[]", arr)))
        return arr

    def damage(self, player, slot, tera=False):
        """The damage that `player`'s (1 or 2) active Pokemon's move in move slot `slot` (0 to 3) would deal to the foe's active Pokemon if that hit
        happened now, as the first hit of the move, for each damage roll, with and without a critical hit (a `Damage`). With `tera` the attacker
        Terastallizes first. It draws nothing and leaves the battle as it was. Valid at a move decision point with both active Pokemon present; the
        damage is `getDamage`'s, before accuracy, Protect, a Substitute or Focus Sash and before the cap at the target's HP (see docs/ffi.md)."""
        out = ffi.new("int32_t[34]")
        code = _check(lib().ps_damage(self._p, player, slot, 1 if tera else 0, out))
        if code == _OK:
            crit = list(out[16:32])
            return Damage("ok", list(out[0:16]), None if crit[0] < 0 else crit, (out[32], out[33]), "")
        reason = last_error() if _DAMAGE_STATUSES[code] in ("unsupported", "invalid") else ""
        return Damage(_DAMAGE_STATUSES[code], [], None, (0, 1), reason)

    def damage_batch(self, cells, as_p1=None, as_p2=None, out=None):
        """The damage of many moves at once (`ps_damage_batch`): `cells` is an int32 array of shape (n, 5), one row for each question: the attacker's player (1 or 2), its team
        index on its side (0 to 5, in the order of the team it was built from, on the field or not), the move slot (0 to 3), tera (0 or 1) and the defender's team index on
        the other side. Returns an int32 array of shape (n, 3): the status (`PS_OK`, `PS_DAMAGE_OK_STANDIN`, `PS_DAMAGE_NONE`, `PS_DAMAGE_IMMUNE`, `PS_DAMAGE_UNSUPPORTED`
        or `PS_DAMAGE_INVALID`), then the greatest and the least damage of the 16 rolls without a critical hit (0 unless the status is `PS_OK` or `PS_DAMAGE_OK_STANDIN`).
        A bad row is an invalid row and the others are as they would be alone. `as_p1` and `as_p2` are a `Team` with as many sets as the side has Pokemon, whose set i replaces
        the set of the side's Pokemon i, or None for the side as it is. Pokemon that are not on the field come in by the engine's own switch on a copy. Nothing is copied: `cells`
        must be a C-contiguous int32 array (a TypeError or ValueError otherwise), and a given `out` an int32 array of shape (n, 3) that is C-contiguous and writable, which is filled and
        returned. The battle is as it was. See docs/ffi.md."""
        if not isinstance(cells, np.ndarray) or cells.dtype != np.int32:
            raise TypeError("cells must be a numpy array of dtype int32")
        if cells.ndim != 2 or cells.shape[1] != 5:
            raise ValueError("cells must have shape (n, 5)")
        if not cells.flags["C_CONTIGUOUS"]:
            raise ValueError("cells must be C-contiguous")
        n = cells.shape[0]
        if out is None:
            out = np.zeros((n, 3), np.int32)
        else:
            if not isinstance(out, np.ndarray) or out.dtype != np.int32:
                raise TypeError("out must be a numpy array of dtype int32")
            if out.shape != (n, 3):
                raise ValueError("out must have shape (%d, 3)" % n)
            if not out.flags["C_CONTIGUOUS"] or not out.flags["WRITEABLE"]:
                raise ValueError("out must be C-contiguous and writable")
        cp = ffi.from_buffer("int32_t[]", cells) if n else ffi.NULL
        op = ffi.from_buffer("int32_t[]", out, require_writable=True) if n else ffi.NULL
        _check(lib().ps_damage_batch(self._p, ffi.NULL if as_p1 is None else as_p1._p, ffi.NULL if as_p2 is None else as_p2._p, n, cp, op))
        return out

    def snapshot(self, out=None):
        """The flat int32 image of the battle (`PS_SNAP_WORDS` words; the layout is in include/pokesim_snapshot.h and docs/ffi.md). With `out`, a writable
        C-contiguous int32 array of at least that many words, it is filled and returned (no allocation per call); else a new array. Reads the battle only."""
        if out is None:
            out = np.zeros(SNAPSHOT_WORDS, np.int32)
        elif not isinstance(out, np.ndarray) or out.dtype != np.int32 or not out.flags["C_CONTIGUOUS"] or not out.flags["WRITEABLE"]:
            raise TypeError("out must be a writable C-contiguous numpy array of dtype int32")
        _check(lib().ps_battle_snapshot(self._p, ffi.from_buffer("int32_t[]", out, require_writable=True), out.size))
        return out

    def step(self, a1, a2):
        """One decision: the action of each side (None for a side that is not asked). Returns "ok", or "rejected_p1" / "rejected_p2"
        when that side's action was offered but not accepted (it must choose again; send both actions again). Raises EngineError
        for an action that is not offered, a missing or unexpected action, a finished battle, or a battle made by `from_view` (code `PS_ERR_READ_ONLY`)."""
        return _STATUS_NAMES[_check(lib().ps_step(self._dex._p, self._p, _action(a1), _action(a2)))]

    def step_team(self, order1, order2):
        """The team preview decision: each side's order, 1-based (a permutation of 1..n). Returns what `step` returns."""
        o1 = ffi.new("int32_t[]", list(order1))
        o2 = ffi.new("int32_t[]", list(order2))
        return _STATUS_NAMES[_check(lib().ps_step_team(self._dex._p, self._p, o1, len(o1), o2, len(o2)))]

    def log_text(self, channel=0):
        """The pending messages as a channel sees them, as Showdown's lines (a list of str). Channel: 0-3 or
        "omniscient", "spectator", "p1", "p2"."""
        text = _read_text(lib().ps_log_text, self._p, _channel(channel))
        return text.split("\n") if text else []

    def log_binary(self, channel=0):
        """The same messages in the binary encoding of `ps_log_binary` (bytes; `schema().decode` reads it)."""
        return _read_bytes(lib().ps_log_binary, self._p, _channel(channel), nul=False)

    def messages(self, channel=0):
        """The same messages, typed: one frozen dataclass per constructor of the engine's Msg (see `schema()`)."""
        return schema().decode(self.log_binary(channel))

    def clear_log(self):
        """Drop the pending messages (read every channel you want first)."""
        _check(lib().ps_log_clear(self._p))

    def debug(self):
        """`show` of the battle state: full information, for debugging and tests."""
        return _read_text(lib().ps_battle_debug, self._p)


class Parser:
    """A parser of one channel's Showdown lines (`ps_parser_new`): text from outside the engine, such as a live battle stream, as the same typed
    messages that `Battle.messages` gives. `channel` is as for `Battle.messages` (0-3 or "omniscient", "spectator", "p1", "p2"). `p1` and `p2`
    are the `Team` of a side whose team is known (its team order is the order of the team indices in the messages), or None for a side learned from
    the log (team preview's |poke| lines, then nicknames at first switch-in)."""

    def __init__(self, dex, channel, p1=None, p2=None, _ptr=None):
        self._dex = dex
        if _ptr is None:
            out = ffi.new("ps_parser **")
            _check(lib().ps_parser_new(dex._p, _channel(channel), ffi.NULL if p1 is None else p1._p, ffi.NULL if p2 is None else p2._p, out))
            _ptr = out[0]
        self._p = _ptr
        self._fin = weakref.finalize(self, _free, "ps_parser_free", _ptr)
        self._fin.atexit = False

    def close(self):
        """Free the handle now (it is otherwise freed with the object). The object cannot be used afterwards."""
        self._fin()
        self._p = ffi.NULL

    def feed(self, text):
        """Parse one or more lines (str or UTF-8 bytes, separated by newlines; a trailing carriage return and empty lines are ignored) and return
        the messages, typed. All or nothing: a line of a known kind that does not parse raises EngineError (code PS_ERR_PARSE, the line number,
        the line and the reason in the message) and the parser is as it was. A line of an unknown kind comes back as the `MUnknown` message."""
        if self._p == ffi.NULL:
            raise ValueError("the parser is closed")
        data = text.encode("utf-8") if isinstance(text, str) else bytes(text)
        return schema().decode(_read_bytes(lib().ps_parser_feed, self._p, data, len(data), nul=False))

    def fork(self):
        """A copy that evolves independently."""
        if self._p == ffi.NULL:
            raise ValueError("the parser is closed")
        out = ffi.new("ps_parser **")
        _check(lib().ps_parser_fork(self._p, out))
        return Parser(self._dex, None, _ptr=out[0])


class BattleBatch:
    """A list of battles stepped and read with one C call each, over numpy arrays (an empty batch gives empty arrays). A member that has been
    closed makes every call raise ValueError, before anything reaches the library."""

    def __init__(self, battles):
        self.battles = list(battles)
        self.n = len(self.battles)
        self._dex = self.battles[0]._dex if self.battles else None
        self._ptrs = ffi.new("ps_battle *[]", [b._p for b in self.battles])

    def _open(self):
        for i, b in enumerate(self.battles):
            if b._p == ffi.NULL:
                raise ValueError("battle %d of the batch is closed" % i)

    def replace(self, i, battle):
        """Put another battle in slot i (a finished one's replacement). A negative i counts from the end, as for a list. Both checks
        come before anything changes, so a refused replacement leaves the batch as it was."""
        i = operator.index(i)
        if not -self.n <= i < self.n:
            raise IndexError("batch index %d out of range for %d battles" % (i, self.n))
        if battle._p == ffi.NULL:
            raise ValueError("the replacement battle is closed")
        i %= self.n
        self.battles[i] = battle
        self._ptrs[i] = battle._p

    def step(self, a1, a2):
        """Step every battle with its two actions (int32 arrays, -1 for none); returns the int32 status of each (0 ok, 1 or 2 a
        rejection by that side, negative an error that changed nothing)."""
        x = np.ascontiguousarray(a1, np.int32)
        y = np.ascontiguousarray(a2, np.int32)
        if x.shape != (self.n,) or y.shape != (self.n,):
            raise ValueError("actions must have shape (%d,)" % self.n)
        status = np.zeros(self.n, np.int32)
        if self.n == 0:
            return status
        self._open()
        _check(lib().ps_step_many(self._dex._p, self._ptrs, ffi.from_buffer("int32_t[]", x), ffi.from_buffer("int32_t[]", y),
                                  ffi.from_buffer("int32_t[]", status), self.n))
        return status

    def requests(self):
        """An (n, 4) int32 array: kind (0 preview, 1 move, 2 switch, 3 finished), p1 asked, p2 asked, winner."""
        out = np.zeros((self.n, 4), np.int32)
        if self.n:
            self._open()
            _check(lib().ps_request_many(self._ptrs, ffi.from_buffer("int32_t[]", out), self.n))
        return out

    def offered_masks(self, player):
        """An (n, PS_NUM_ACTIONS) uint8 array of the offered actions of one player."""
        out = np.zeros((self.n, NUM_ACTIONS), np.uint8)
        if self.n:
            self._open()
            _check(lib().ps_offered_mask_many(self._ptrs, player, ffi.from_buffer("uint8_t[]", out), self.n))
        return out

    def legal_masks(self, player):
        """An (n, PS_NUM_ACTIONS) uint8 array of the actions the engine accepts for one player."""
        out = np.zeros((self.n, NUM_ACTIONS), np.uint8)
        if self.n:
            self._open()
            _check(lib().ps_legal_mask_many(self._ptrs, player, ffi.from_buffer("uint8_t[]", out), self.n))
        return out
