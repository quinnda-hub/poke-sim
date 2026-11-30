# The C ABI and the Python bindings

`libpokesim.so` is a small C API over the engine's public `Engine` module, and `python/pokesim` is a Python package over it. Together
they let a Python program create, step, fork and batch battles, and play one as a player would: the actions its request offers, the
player's channel of the log (as Showdown's text and as typed messages), and its request. The header `include/pokesim.h` is the one
contract; this document explains it.

Nothing here changes the engine's behaviour. The ABI is built only on `Engine` (the library `poke-sim`, not `poke-sim:internal`).

## Build

```
cabal build flib:pokesim            # the shared library
# the library: libpokesim.so.0.0.0 in the directory `cabal list-bin flib:pokesim` names (that command prints the path of a
# `libpokesim.so` that cabal does not create)
LIB=$(dirname $(cabal list-bin flib:pokesim))/libpokesim.so.0.0.0
nm -D --defined-only $LIB | grep ' T ps_'   # the exports
```

Cabal builds only `libpokesim.so.0.0.0` (soname `libpokesim.so.0`), with no symlinks: to link a C program against it, make `libpokesim.so` and
`libpokesim.so.0` point at it. The library depends on GHC's shared libraries (found through the rpath GHC writes). Run it from the same machine and GHC
installation that built it; it is not packaged as a wheel.

Layout:

| Path | What |
| --- | --- |
| `include/pokesim.h` | the C API: the contract for C and for Python's cffi `cdef` |
| `ffi/PokeSim/FFI.hs` | the library `poke-sim:ffi` (public): the API as plain Haskell functions over handles |
| `ffi/PokeSim/FFI/Wire.hs` | the binary log encoding and its schema, derived from `GHC.Generics` |
| `ffi-export/PokeSim/Export.hs` | the `foreign-library pokesim`'s one module: only `foreign export` declarations, each a call into `PokeSim.FFI` |
| `cbits/init.c` | `ps_abi_version`, `ps_init` and `ps_exit`, in C, because the runtime must be running before any Haskell runs |
| `python/pokesim/` | the Python package (cffi in ABI mode: `ffi.dlopen`, no compiler step) |

The exports are in a `foreign-library` of their own, not in the library, because a static archive drops object files that nothing
references, so exports kept in a library can vanish from the `.so`. The split also lets another package link `PokeSim.FFI` into its own
shared object with exports of its own, and keep one Haskell runtime per process.

## Threading and the runtime

* The `.so` carries one Haskell runtime (`-threaded`), started by `ps_init(rts_opts)` once per process (a second call does nothing).
  `rts_opts` are GHC RTS options such as `"-A64m"`; the runtime is told not to take the process's signal handlers (so Ctrl-C still
  reaches Python). After `ps_exit` it cannot be started again.
* **Two ways the host process can still die**, which no status reports: an invalid RTS option in `rts_opts` (or a bad `GHCRTS` environment
  variable) makes `ps_init` print the runtime's usage and exit the process; and heap exhaustion under a `-M` limit makes the runtime exit the
  process ("Heap exhausted"): it is not a Haskell exception, so nothing catches it. Pass options you have tried, and size `-M` with room
  (`pokesim.init("-A64m -M4g")`).
* A handle is not thread-safe: one thread at a time per handle. Different handles may be used from different OS threads, but the
  runtime has one heap and one set of capabilities, so more threads do not make it faster by themselves. **Prefer one process per
  actor** (multiprocessing, one Haskell runtime in each) over threads in one process.
* `ps_last_error` is one message per process, not per thread.
* `-A64m` (the Python default) gives each process a 64 MB allocation area, which is what keeps GC off the hot path; with many processes
  lower it (`-A8m`).

## The API

All functions return an `int32_t` status (the `*_free` functions and `ps_exit` return nothing). A call that returns an error other than
`PS_ERR_INTERNAL` leaves the battle, its generator and its pending log unchanged.

| Status | Value | Meaning |
| --- | --- | --- |
| `PS_OK` | 0 | |
| `PS_REJECTED_P1`, `PS_REJECTED_P2` | 1, 2 | not an error: that side's action was offered but not accepted, see below |
| `PS_DAMAGE_NONE`, `PS_DAMAGE_IMMUNE`, `PS_DAMAGE_UNSUPPORTED`, `PS_DAMAGE_INVALID` | 3, 4, 5, 6 | `ps_damage` only, not errors: see *The damage query* |
| `PS_ERR_ILLEGAL` | -1 | an action that is not offered and not accepted |
| `PS_ERR_FINISHED` | -2 | the battle is over |
| `PS_ERR_MISSING` | -3 | a side that must choose was given no action |
| `PS_ERR_UNEXPECTED` | -4 | a side that is not asked was given an action |
| `PS_ERR_ARG` | -5 | bad index, NULL, bad length, buffer too small |
| `PS_ERR_PARSE` | -6 | a team that is not JSON, or that the engine does not accept (the message is `parseTeam`'s) |
| `PS_ERR_INTERNAL` | -100 | a Haskell exception: an engine bug. Every export catches every exception, keeps its message for `ps_last_error`, and returns this |

Handles are opaque pointers (`StablePtr`s): `ps_dex` and `ps_team` point at immutable values, `ps_battle` at a mutable cell holding the
battle, its generator, its log mode, its pending messages, and the dex it was made with. Every `*_free` frees its pointer; freeing NULL is
a no-op. A `ps_battle` keeps what it needs of the dex and teams, so they may be freed first. (`ps_step`'s `dex` argument is only checked
for NULL: a battle always steps, renders and reads with the dex it was created with.)

* `ps_abi_version` (returns `PS_ABI_VERSION`, 2 since version 2 added `ps_damage`; a version changes whenever a function or constant is added or changed; plain C, so it can be asked before the runtime starts), `ps_init`, `ps_exit` (also C), `ps_last_error`.
* `ps_dex_load(dir, &dex)` loads `data/gen9`. `ps_team_parse(dex, json, len, &team)` reads a Showdown PokemonSet JSON array.
* `ps_battle_new(dex, p1, p2, seed, name1, name2, &battle)` makes a battle at team preview. The roster (player names, nicknames from the
  teams) is fixed here; NULL names are `P1` and `P2`, avatars and ratings are empty (as the recorder writes them). The randomness is the
  `Sample` interpreter seeded with `mkSMGen seed`; there is no compatibility with Showdown's seeds.
* `ps_battle_fork` copies the cell in O(1): the two evolve independently, and a fork stepped with the same actions reaches the same state
  (it keeps the generator). `ps_battle_reseed(b, seed)` replaces the generator, for search branches that must diverge.
* `ps_battle_set_logging(b, on)`, `ps_battle_set_time(b, t)`: see *The log*.
* `ps_request(b, out[4])`: kind (0 preview, 1 move, 2 switch, 3 finished), p1 asked, p2 asked, winner (0 none, 1 p1, 2 p2, 3 tie).
  `ps_request_json(b, player, ...)`: the player's request as Showdown's JSON (`renderRequest` of `requestView`).
* `ps_offered_mask`, `ps_legal_mask`: see *Actions*.
* `ps_step(dex, b, a1, a2)`, `ps_step_team(dex, b, order1, n1, order2, n2)`, `ps_step_many(dex, bs, a1, a2, status, n)`, and
  `ps_request_many`, `ps_offered_mask_many`, `ps_legal_mask_many` over `n` handles into caller arrays (row-major, masks `n x 14`).
* `ps_damage(b, player, slot, tera, out)`: see *The damage query*.
* `ps_log_text`, `ps_log_binary`, `ps_log_clear`, `ps_msg_schema`; `ps_battle_debug` (`show` of the `Battle`, full information, for tests).

Every call with `char *buf, size_t len, size_t *needed` writes `needed` (bytes, without the NUL of a text) and writes the bytes only if
`len` is large enough (a text needs `needed + 1`, for the NUL); otherwise it returns `PS_ERR_ARG` and writes nothing else. Size once with
`len = 0`, then call again.

## Actions

The action space of singles is fixed, `PS_NUM_ACTIONS = 14`:

| Index | Choice |
| --- | --- |
| 0-3 | `Move 1..4` |
| 4-7 | `MoveTera 1..4` (the move with Terastallization) |
| 8-13 | `Switch 1..6` (a slot of the side's team in the order its request lists it) |

each exactly as `Engine.Choice` defines it. `-1` is no choice: what a side that is not asked is given. Team preview has its own call, taking
each side's order (1-based, a permutation of the team, the first is the lead). `testfight`, the client's probe of a possibly locked
Pokemon, is not an action: it is a protocol detail, not a decision.

Two masks, and the difference is the hidden-information contract:

* **`ps_offered_mask`**: what the player's request offers (`offeredChoices` of `requestView`): what a player sees, and what a bot that
  plays under hidden information must choose from. An offered action can be rejected (a trap the request hides, Imprison).
* **`ps_legal_mask`**: what the engine accepts (`legalChoices`). Omniscient: for self-play and for search over known states, never for a
  bot's decision under hidden information, because it leaks what the request hides.

Both are all zero at team preview and for a side that is not asked.

### Steps and rejections

`ps_step(dex, b, a1, a2)` applies one decision. A step whose action is offered but not accepted returns `PS_REJECTED_P1` or
`PS_REJECTED_P2` (positive: not an error), naming the side that must choose again. It does what the engine's rejected-choice outcome
(`ChoiceRejected`) does: no draws; the battle unchanged except for that side's request (which now has `"update": true` and shows the trap or
the disabled move, see `ps_request_json`); and, with logging on, the `|error|[Unavailable choice] ...` line in that player's channel (and the
omniscient one, never the spectator's or the foe's). The other side's action is not applied and is not stored: send the pair again, with a
new action for the rejected side. When both sides' actions are offered but not accepted, the status names p1; p2's action may be rejected
on the next step.

An action that is not offered (and not accepted) is `PS_ERR_ILLEGAL`; an index outside `-1..13` is `PS_ERR_ARG`; both change nothing.

## The log

Per handle, logging is **off** by default. Off, `ps_step` runs under the plain `Sample` interpreter (the fast path for search and
self-play). On, it runs under `Logged Sample` and appends the step's omniscient messages to the handle's pending list; logging never changes
the battle or the draws. Turning it on mid-battle logs from the next step. A fork copies the mode and the pending list.

The messages of battle creation (the `|t:|`, `|gametype|`, `|player|`, team size, `|poke|` and preview lines) are pending right after
`ps_battle_new` whatever the mode, so `ps_battle_set_logging(b, 1)` right after creation gives a log from the first line.
`ps_battle_set_logging(b, 0)` and `ps_log_clear(b)` drop the pending messages (Python's `Battle(log=False)` clears them for you).

Reading does not remove anything: take every channel you want, then `ps_log_clear`. Channels: 0 omniscient (exact HP), 1 spectator, 2 p1,
3 p2 (exact HP for the player's own Pokemon, a percentage for the foe's, and the player's own `|error|` and `|-hint|` lines).

* `ps_log_text(b, channel, buf, len, &needed)`: the messages projected to the channel (`projectChannel`) and rendered (`renderMsg`):
  Showdown's lines byte for byte, joined with `\n`, UTF-8.
* `ps_log_binary(b, channel, buf, len, &needed)`: the same messages, typed. No NUL.
* `ps_msg_schema(buf, len, &needed)`: a JSON description of every type of the binary encoding.
* The `|t:|` value of logged steps is the handle's clock value, `ps_battle_set_time` (default 0), so the library reads no clock.

The `|error|` line is an `MServer "error" [...]` message (the typed decoder sees it as `MServer`); it exists only in the pending list.

### The binary encoding

Generic, derived with `GHC.Generics` from the types in `Engine.View.Msg` (they derive `Generic`, as do the engine types they use), all
little-endian:

* a message list: a `u32` count, then each message;
* a value of a sum type: its constructor's index (`u16`, declaration order), then its fields in order. A type with one constructor is
  written the same way, with index 0;
* `Int` is an `i64`, `Bool` a `u8`, `Text` a `u32` byte length and its UTF-8; a list is a `u32` count and its elements; `Maybe` is a `u8`
  tag (0 for `Nothing`, 1 for `Just`) and the value.

An index into a table of names (a move, species, ability or item) is a dex index and is not negative, with one exception: the move of a
`MMove` message can be **-1**, `rechargeMoveIx`, the placeholder move of a recharge turn that a Dancer ended (Showdown writes it
`recharge`; `renderMsg` and the text of `ps_log_text` do the same). A reader that looks a move up by index must check for it. Python's
decoded `Msg` classes carry the integer unchanged.

`ps_msg_schema` returns, as JSON, `{"root": "Msg", "types": [{"name": ..., "constructors": [{"name": ..., "fields": [{"name":
<record selector or null>, "type": T}]}]}]}`, where `T` is `"int"`, `"bool"`, `"text"`, `{"list": T}`, `{"maybe": T}` or `{"named": <type
name>}`. It is built from the same `Generic` instances as the encoder, so a decoder written once from the schema (the Python one is) can
never drift from `Msg`: add a constructor to `Msg` and the schema, the encoding and the Python classes follow.

## The damage query

`ps_damage(b, player, slot, tera, out)` (Haskell: `damageQuery dex battle player slot tera`, Python: `Battle.damage(player, slot, tera=False)`)
answers: what damage would `player`'s active Pokemon's move in move slot `slot` (0 to 3) deal to the foe's active Pokemon if that hit happened
now, as the first hit of the move, with nothing else happening first, for each of the 16 values of the damage roll, with and without a critical
hit. With `tera` the attacker Terastallizes first. It draws nothing, logs nothing and changes nothing: it runs on a copy of the battle that is
dropped (so Tera Shell, a Stellar boost, an item used in a handler cannot leak), and the handle's generator is not touched.

It is valid only at a move decision point (`ps_request` kind `PS_KIND_MOVE`), with both active Pokemon present and not fainted, `slot` a move
slot of the attacker (a slot with no PP left or a disabled move counts: the query says what the move would do, not whether it can be chosen) and,
with `tera`, only while the attacker can Terastallize (the request would offer it). Otherwise the answer is `PS_DAMAGE_INVALID`, with the
reason in `ps_last_error`. A player other than 1 or 2, a slot outside 0 to 3 and a NULL `out` are `PS_ERR_ARG`.

Statuses. `PS_OK` writes 34 `int32_t`s to `out`: `out[0..15]` the damage for the roll draw 0 to 15, `out[16..31]` the same for a critical hit
(each -1 when no critical hit can happen), `out[32]` and `out[33]` the chance of a critical hit as numerator and denominator. The others write
nothing: `PS_DAMAGE_NONE` (a status move, a move with no power in this use such as Fling with an item of no power, a move that fails before the hit
such as Fling without an item), `PS_DAMAGE_IMMUNE` (the target is immune to the move's type: the engine's own type immunity test, which covers type
charts, Levitate and the other grounding effects, Ring Target, and `ignoreImmunity`), `PS_DAMAGE_UNSUPPORTED` (the hit makes a random draw besides the
critical hit and the damage roll: Present, Fickle Beam, a speed tie between two handlers; the reason names the draw) and `PS_DAMAGE_INVALID`.

The numbers. They are `getDamage`'s value, so:

* **Roll order.** Entry `i` is the damage when the draw `random(16)` is `i`, which scales the damage by `(100 - i) / 100`: entry 0 is the highest
  roll and the list never increases. A fixed-damage move, a level
  damage and a damage callback have 16 equal entries.
* **Critical hit.** The chance is read from the crit draw's own range: 1/24, 1/8, 1/2, or 1/1 for a hit that is certain (`willCrit`, or a crit
  stage that makes the draw `random(1)`); then `out[0..15]` already are the critical hit's damage, and equal `out[16..31]`. 0/1 with `-1`s means the
  crit cannot happen: the move has no crit draw (a fixed damage), or the target cancels it (Shell Armor, Battle Armor). A critical hit's damage is
  at least the plain one's, roll for roll.
* **Raw damage.** Before it is capped at the target's HP and before the effects of applying it: Focus Sash, Sturdy, Endure, Disguise and Ice Face,
  a Substitute, the total of a multi-hit move, Parental Bond, Gem boosts (`TryPrimaryHit`).
* **Not run**, because they decide whether the hit lands or happen at all: `BeforeMove`, PP and Pressure, the move's
  `onTry` and `onTryImmunity` (so Sucker Punch and Fake Out are answered as if the hit happened), the powder and Prankster immunities, semi-invulnerability, accuracy, Protect and the other `TryHit` handlers of the
  target's side (the absorbing abilities such as Water Absorb, Flash Fire and Soundproof, Psychic Terrain), `TryPrimaryHit`, the level and Ice-type
  tests of an OHKO move (which then reports the target's maximum HP), and the number of hits. The query sees the decision point's battle, whose turn queue is
  empty: Bolt Beak and Fishious Rend do not double (unless the target switched in this turn), Payback always doubles (the target has not moved), Avalanche,
  Revenge and Assurance read the turn as it stands, and Future Sight and Doom Desire are answered as an immediate hit.
* **Run**, because they decide what the hit is: the move as the engine builds it for a use (`ModifyType` and `ModifyMove`, so Tera Blast, the -ate
  abilities, Weather Ball and the like have their real type and power), the `TryMove` events (Echoed Voice's chain, the
  Metronome item's count; a move that fails there, Double Shock without an Electric user, is `PS_DAMAGE_NONE`; a charge move answers the hit after its charge: the
  charge turn runs, with Meteor Beam's and Electro Shot's Special Attack boost and Power Herb, then the second turn's `TryMove`; a move of `selfdestruct: always` then takes the user's HP, as the use does before its hit steps), Fling's `PrepareHit` (its power from the item) and the `PrepareHit` events
  (Protean and Libero change the user's type, which decides STAB), the type immunity test, the move's own `TryHit` (Brick Break and kin break the
  target's screens before the damage is read), and `getDamage` with `move.hit = 1`.

The property `the damage query agrees with a real hit` (`test/props/DamageQuery.hs`) checks the answer against the engine's own hit with the same crit
and roll draws; the parity test checks that hit against Showdown.

## Python

```python
import pokesim
pokesim.init("-A64m")                       # optional: the first Dex starts the runtime with these defaults
dex = pokesim.Dex("data/gen9")
t1, t2 = pokesim.Team(dex, sets1), pokesim.Team(dex, sets2)   # Showdown PokemonSet JSON: text, bytes or a list of dicts
b = pokesim.Battle(dex, t1, t2, seed=1, names=("Ash", "Gary"), log=True)
b.step_team([1, 2, 3, 4, 5, 6], [1, 2, 3, 4, 5, 6])
req = b.request()                           # Request(kind, p1_asked, p2_asked, winner)
mask = b.offered_mask(1)                    # numpy uint8, 14 long
status = b.step(0, 8)                       # "ok", "rejected_p1" or "rejected_p2"
b.log_text("p1")                            # list of Showdown lines
b.messages("p1")                            # typed: one frozen dataclass per Msg constructor
```

Paths: the library is `POKESIM_LIB`, or the `libpokesim.so*` in the directory `cabal list-bin flib:pokesim` names (run from the source
tree; Python builds nothing). Any entry point starts the runtime with the defaults if `init` was not called.
`POKESIM_HEADER` overrides the header the declarations are read from.

* `Dex(path)`, `Team(dex, json_or_list)`, `Battle(dex, team1, team2, seed, names=None, log=False)`.
* `Battle`: `.request()`, `.request_json(player)` (a dict; `None` once over), `.offered_mask(player)` and `.legal_mask(player)` (numpy `uint8`),
  `.step(a1, a2)` (`None` for a side that is not asked), `.step_team(order1, order2)`, `.fork()`, `.reseed(seed)`, `.set_logging(on)`,
  `.set_time(t)`, `.damage(player, slot, tera=False)` (a `Damage(status, rolls, crit_rolls, crit_chance, reason)`; `status` is `"ok"`, `"none"`,
  `"immune"`, `"unsupported"` or `"invalid"`), `.log_text(channel)`, `.messages(channel)`, `.log_binary(channel)`, `.clear_log()`, `.debug()`, `.close()`. Channels are `0..3`
  or `"omniscient"`, `"spectator"`, `"p1"`, `"p2"`.
* `BattleBatch(battles)`: `.step(a1, a2)` over int32 arrays returns the int32 status of each battle (the codes above); `.requests()` (`n x 4`),
  `.offered_masks(player)` and `.legal_masks(player)` (`n x 14`), `.replace(i, battle)`. One C call each. Do not close a member battle
  while the batch is in use.
* Errors raise `pokesim.EngineError` (`.code`, `.message` from `ps_last_error`); `BattleBatch.step` returns per-battle codes instead.
  A rejection is not an error: `step` returns `"rejected_p1"` or `"rejected_p2"`.
* `pokesim.schema()` is the decoded schema: `.classes[type][i]` the dataclass of constructor `i`, `.decode(bytes)`, `.encode(messages)`.
  A constructor with fields named by a record selector has those names; the others have `f0`, `f1`, ... Lists are tuples, `Nothing` is `None`.
  A `'` in a constructor's name is `_prime` (`MStart'` is `MStart_prime`).
* Handles are freed by `weakref.finalize`. The runtime is shut down by an `atexit` hook (`ps_exit`), so that its timer thread does not outlive the
  library when the interpreter unloads it; handles collected after that are not freed (the process is ending).

Run the tests with `python3 -m unittest discover python/tests` and the benchmark with `python3 python/bench_random.py` (both need
`flib:pokesim` built). To cap their memory, wrap them in `systemd-run --user --scope -q -p MemoryMax=8G -p MemorySwapMax=0`.

## What this is not (yet)

Hashing, building a world from a view (determinization), and wheels or packaging beyond the source tree are for later slices.
