# The C ABI and the Python bindings

`libpokesim.so` is a small C API over the engine's public `Engine` module, and `python/pokesim` is a Python package over it. Together
they let a Python program create, step, fork and batch battles, and play one as a player would: the actions its request offers, the
player's channel of the log (as Showdown's text and as typed messages), and its request. The header `include/pokesim.h` is the one
contract; this document explains it.

Nothing here changes the engine's behaviour. The ABI is built only on the public modules `Engine` and `Engine.Snapshot` (the library `poke-sim`, not `poke-sim:internal`).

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
| `include/pokesim_snapshot.h` | the layout of the battle snapshot and the codes of the dex tables, every offset a `#define` (see *The snapshot*) |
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
| `PS_DAMAGE_NONE`, `PS_DAMAGE_IMMUNE`, `PS_DAMAGE_UNSUPPORTED`, `PS_DAMAGE_INVALID` | 3, 4, 5, 6 | `ps_damage` and the rows of `ps_damage_batch`, not errors: see *The damage query* |
| `PS_DAMAGE_OK_STANDIN` | 7 | a row of `ps_damage_batch` with damage, read on the stand-in state: see *The damage batch* |
| `PS_ERR_ILLEGAL` | -1 | an action that is not offered and not accepted |
| `PS_ERR_FINISHED` | -2 | the battle is over |
| `PS_ERR_MISSING` | -3 | a side that must choose was given no action |
| `PS_ERR_UNEXPECTED` | -4 | a side that is not asked was given an action |
| `PS_ERR_ARG` | -5 | bad index, NULL, bad length, buffer too small |
| `PS_ERR_PARSE` | -6 | a team that is not JSON, or that the engine does not accept (the message is `parseTeam`'s); a line of a known kind that `ps_parser_feed` cannot parse (the message has the line number, the line and the reason); a description that `ps_battle_from_view` or `ps_battle_from_view_seeded` refuses (the message is the reason) |
| `PS_ERR_READ_ONLY` | -7 | `ps_step`, `ps_step_team` or `ps_step_many` (as that battle's status) on a battle made by `ps_battle_from_view` (not `ps_battle_from_view_seeded`): it answers reads and does not step; nothing changed |
| `PS_ERR_INTERNAL` | -100 | a Haskell exception: an engine bug. Every export catches every exception, keeps its message for `ps_last_error`, and returns this |

Handles are opaque pointers (`StablePtr`s): `ps_dex` and `ps_team` point at immutable values, `ps_parser` at a mutable cell holding the parse state and the dex, `ps_battle` at a mutable cell holding the
battle, its generator, its log mode, its pending messages, and the dex it was made with. Every `*_free` frees its pointer; freeing NULL is
a no-op. A `ps_battle` keeps what it needs of the dex and teams, so they may be freed first. (`ps_step`'s `dex` argument is only checked
for NULL: a battle always steps, renders and reads with the dex it was created with.)

* `ps_abi_version` (returns `PS_ABI_VERSION`, 7 since version 7 added the snapshot and the dex tables, 6 since version 6 added `ps_battle_from_view_seeded`, 5 since version 5 added `ps_battle_from_view` and `PS_ERR_READ_ONLY`, 4 since version 4 added `ps_damage_batch`, 3 since version 3 added the parser, 2 since version 2 added `ps_damage`; a version changes whenever a function or constant is added or changed, and `cbits/init.c` asserts the number (`_Static_assert`), so that a bump edits that file too: cabal does not rebuild it when only the header changes; plain C, so it can be asked before the runtime starts), `ps_init`, `ps_exit` (also C), `ps_last_error`.
* `ps_dex_load(dir, &dex)` loads `data/gen9`. `ps_team_parse(dex, json, len, &team)` reads a Showdown PokemonSet JSON array.
* `ps_battle_new(dex, p1, p2, seed, name1, name2, &battle)` makes a battle at team preview. The roster (player names, nicknames from the
  teams) is fixed here; NULL names are `P1` and `P2`, avatars and ratings are empty (as the recorder writes them). The randomness is the
  `Sample` interpreter seeded with `mkSMGen seed`; there is no compatibility with Showdown's seeds.
* `ps_battle_from_view(dex, json, len, &battle)` and `ps_battle_from_view_seeded(dex, json, len, seed, &battle)` make a battle from a description: see *A battle from a view*.
* `ps_battle_fork` copies the cell in O(1): the two evolve independently, and a fork stepped with the same actions reaches the same state
  (it keeps the generator). `ps_battle_reseed(b, seed)` replaces the generator, for search branches that must diverge.
* `ps_battle_set_logging(b, on)`, `ps_battle_set_time(b, t)`: see *The log*.
* `ps_request(b, out[4])`: kind (0 preview, 1 move, 2 switch, 3 finished), p1 asked, p2 asked, winner (0 none, 1 p1, 2 p2, 3 tie).
  `ps_request_json(b, player, ...)`: the player's request as Showdown's JSON (`renderRequest` of `requestView`).
* `ps_offered_mask`, `ps_legal_mask`: see *Actions*.
* `ps_step(dex, b, a1, a2)`, `ps_step_team(dex, b, order1, n1, order2, n2)`, `ps_step_many(dex, bs, a1, a2, status, n)`, and
  `ps_request_many`, `ps_offered_mask_many`, `ps_legal_mask_many` over `n` handles into caller arrays (row-major, masks `n x 14`).
* `ps_damage(b, player, slot, tera, out)`: see *The damage query*. `ps_damage_batch(b, as_p1, as_p2, n, cells, out)`: see *The damage batch*.
* `ps_snapshot_words()`, `ps_battle_snapshot(b, out, n)`, `ps_dex_table(dex, kind, out, n)`, `ps_dex_name(dex, kind, id, buf, n)`: see *The snapshot*.
* `ps_parser_new`, `ps_parser_feed`, `ps_parser_fork`, `ps_parser_free`: see *The protocol parser*.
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

## The protocol parser

The parser turns Showdown's lines that did not come from the engine, such as a live battle stream or a saved log, into the typed messages that
`ps_log_binary` gives (`parseMsg` of `Engine`, the inverse of `renderMsg`).

* `ps_parser_new(dex, channel, p1, p2, &parser)`: a parser of one channel's lines (`PS_CHANNEL_*`). The channel decides how HP is read: exact
  (`hp/maxhp`) on the omniscient channel and for the channel owner's own Pokemon, a percentage elsewhere, as `ps_log_text` writes it. The format is `gen9ou`.
* The roster says which team index a Pokemon of a line has. A side given as a `ps_team` is known: its team order is the order of the team indices in the
  messages, as for `ps_battle_new`. A side given as NULL is learned from the log: team preview's `|poke|` lines give its Pokemon in order, and the nickname
  of each is bound to its entry by species at its first switch-in. One line can name a Pokemon of such a side before it has appeared: when an Illusion user
  faints while disguised, the illusion ends with no `|replace|` line and the next line that names it uses its own name (`|move|p2a: X|Memento|p1: Zorua|[notarget]`).
  Such a name, on a side learned from the log and in a line that gives no species, resolves to the one unbound entry whose species can have Illusion (by the
  dex's ability slots, not a list of names), else to the one unbound entry whose species is the name, or failing that whose base species is the name (a set without a nickname is named by its base species); if neither is unique the line comes back as the `MUnknown`
  message (never an error, so a live stream does not stop). The roster is not changed by this: the name resolves to that entry again on each line that names it. On a learned
  side a line whose Pokemon cannot be resolved parses as the unknown message as a whole, so its other fields are not checked. A known side keeps the strict rule: a name that is not in its team is `PS_ERR_PARSE`. So for the live case, give the team of the channel's owner and NULL for the foe.
  The player names, avatars and ratings come from the `|player|` lines (empty before them).
* `ps_parser_feed(parser, text, text_len, buf, len, &needed)`: `text` is UTF-8, one or more lines separated by `\n` (a trailing `\r` and empty lines are
  ignored); the result is the messages in `ps_log_binary`'s encoding, under the buffer rule. Lines may be fed in chunks of any size at line boundaries:
  the messages are those of one call with all the text. The call is all or nothing: the parser's state advances only when the messages are written, so a
  buffer that is too small (`PS_ERR_ARG`, `needed` set) leaves it as it was and the same text can be fed again with room.
* A line of a kind that Showdown writes in `gen9ou` singles but that does not fit its shape is `PS_ERR_PARSE`: `ps_last_error` has the 1-based line number
  in the text (empty lines count), the line and the reason, and the parser is unchanged. A line of any other kind (and a line that does not start with `|`)
  comes back as the `MUnknown` message carrying the line.
* `ps_parser_fork` copies the parser in O(1); the two evolve independently. `ps_parser_free` frees it (NULL is a no-op). A parser keeps what it needs of the
  dex and teams, so they may be freed first.

Python: `pokesim.Parser(dex, channel, p1=None, p2=None)` with `.feed(text)` (a `str` or UTF-8 `bytes`; returns the list of typed messages that
`Battle.messages` returns, and raises `EngineError` with the code `PS_ERR_PARSE` for a line that does not parse), `.fork()` and `.close()`.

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
  roll and the list does not increase, as long as the damage is below 65,536. From there on Showdown keeps the low 16 bits, so that a roll can be followed
  by a greater one (the strongest hits on a Pokemon of a low level; from some hundred thousand on a product of the formula is cut to 32 bits too, and the rolls are in no order). A damage callback that gives less than 0 (Endeavor against a target with less HP than
  the user, which then fails) is damage of 0. A fixed-damage move, a level
  damage and a damage callback have 16 equal entries.
* **Critical hit.** The chance is read from the crit draw's own range: 1/24, 1/8, 1/2, or 1/1 for a hit that is certain (`willCrit`, or a crit
  stage that makes the draw `random(1)`); then `out[0..15]` already are the critical hit's damage, and equal `out[16..31]`. 0/1 with `-1`s means the
  crit cannot happen: the move has no crit draw (a fixed damage), or the target cancels it (Shell Armor, Battle Armor). A critical hit's damage is
  at least the plain one's, roll for roll, as long as neither is cut to 16 or 32 bits (see "Roll order").
* **Raw damage.** Before it is capped at the target's HP and before the effects of applying it: Focus Sash, Sturdy, Endure, Disguise and Ice Face,
  a Substitute, the total of a multi-hit move, Parental Bond, Gem boosts (`TryPrimaryHit`).
* **Not run**, because they decide whether the hit lands or happen at all: `BeforeMove`, PP and Pressure, the move's
  `onTry` and `onTryImmunity` (so Sucker Punch and Fake Out are answered as if the hit happened), the powder and Prankster immunities, semi-invulnerability, accuracy, Protect and the other `TryHit` handlers of the
  target's side (the absorbing abilities such as Water Absorb, Flash Fire and Soundproof, Psychic Terrain), `TryPrimaryHit`, the level and Ice-type
  tests of an OHKO move (which then reports the target's maximum HP), and the number of hits. The query sees the decision point's battle, whose turn queue is
  empty: Bolt Beak and Fishious Rend do not double (unless the target switched in this turn), Payback always doubles (the target has not moved), Avalanche,
  Revenge and Assurance read the turn as it stands, and Future Sight and Doom Desire are answered as an immediate hit.
* **A lock.** A move of a Pokemon that is locked into another one (Outrage, the second turn of a charge move, a recharge) is answered as the hit it would
  make if it were chosen, in the state that the lock leaves. What a use under a lock takes from the move of the lock it does not take from this one:
  Moongeist Beam still ignores the target's ability.
* **Run**, because they decide what the hit is: the move as the engine builds it for a use (`ModifyType` and `ModifyMove`, so Tera Blast, the -ate
  abilities, Weather Ball and the like have their real type and power), the `TryMove` events (Echoed Voice's chain, the
  Metronome item's count; a move that fails there, Double Shock without an Electric user, is `PS_DAMAGE_NONE`; a charge move answers the hit after its charge: the
  charge turn runs, with Meteor Beam's and Electro Shot's Special Attack boost and Power Herb and the `AfterMove` events of the turn that only charged (Charge's volatile ends there after Electro Shot), then the second turn's `TryMove`; a move of `selfdestruct: always` then takes the user's HP, as the use does before its hit steps), Fling's `PrepareHit` (its power from the item) and the `PrepareHit` events
  (Protean and Libero change the user's type, which decides STAB), the type immunity test, the move's own `TryHit` (Brick Break and kin break the
  target's screens before the damage is read), and `getDamage` with `move.hit = 1`.

The property `the damage query agrees with a real hit` (`test/props/DamageQuery.hs`) checks the answer against the engine's own hit with the same crit
and roll draws; the parity test checks that hit against Showdown.

## The damage batch

`ps_damage_batch(b, as_p1, as_p2, n, cells, out)` (Haskell: `damageBatch dex battle replaced1 replaced2 cells`, Python:
`Battle.damage_batch(cells, as_p1=None, as_p2=None, out=None)`) answers many what-if damage questions in one call, for Pokemon that are on the field or
not, and optionally with a side's sets replaced. It is the damage query's formula, asked for the greatest and the least of the 16 rolls only, over a state that the
engine builds from the battle as this section states.

**Cells and rows.** `cells` is `n` rows of 5 `int32_t`: the attacker's player (1 or 2), its team index on its side (0 to 5: its place in the team the
battle was made from, whatever the order on the field), the move slot (0 to 3), `tera` (0 or 1: the attacker Terastallizes first, as for `ps_damage`)
and the defender's team index on the other side. `out` is `n` rows of 3 `int32_t`: a status, the greatest and the least damage of the 16 rolls,
each without a critical hit (the damage of a hit that is certain to crit is the critical hit's: the greatest and the least of `ps_damage`'s `out[0..15]`).
The damage is 0 unless the status is `PS_OK` or `PS_DAMAGE_OK_STANDIN`. The statuses are `ps_damage`'s (`PS_OK`, `PS_DAMAGE_NONE`,
`PS_DAMAGE_IMMUNE`, `PS_DAMAGE_UNSUPPORTED`, `PS_DAMAGE_INVALID`, with the same meanings; no reason text is kept for a row) and
`PS_DAMAGE_OK_STANDIN`. A bad cell (a player, team index, slot or tera flag out of range, a Pokemon that has fainted, a Terastallization that cannot
happen, a battle that is over) is a `PS_DAMAGE_INVALID` row; each row is the answer to its cell alone, so a bad cell changes no other row and the
rows of a batch are the rows of the same cells asked one at a time. A `NULL` `cells` or `out` with `n` above 0, a negative `n` and a team of the wrong size are
`PS_ERR_ARG` (nothing is written); `n` of 0 writes nothing. The call draws nothing and changes nothing, as `ps_damage` does. It is valid at every request but
the end of the battle: at team preview and at a switch request too.

**A Pokemon that is not on the field comes in by the engine's own switch**, on a copy of the battle, before its cells are read, so that what a switch-in does
to the damage counts: the foe's Intimidate, a weather or terrain setter, an entry hazard, a berry or a cure that acts on entry, Download, Supreme Overlord's
count, Protosynthesis or Quark Drive with Booster Energy, the Seeds, and what stays on the field while it stands there (the Ruin abilities, the auras). The switches are made
as a turn makes them: the cached speeds are refreshed, each entering side gets the action its choice makes (a chosen switch, or a replacement when its active Pokemon has fainted
or its switch flag is a forced one or a move's: a Baton Pass or Shed Tail user passes on what the move passes; a Revival Blessing user's flag is not one), the actions are
resolved and sorted as the engine sorts a turn's choices, and they run in the queue's order, each as the turn loop runs a switch action: the engine's `switchIn`, then the action's tail (the
faints, and the `Update` event with the new Pokemon in the slot, where a Sitrus Berry is eaten before the hazards hit), then the `runSwitch` the switch queued (the entry hazards, the
abilities and items that start) and its tail:

* one side's Pokemon on the bench and the other's active: the bench Pokemon replaces its side's active one, with the leaving Pokemon's end effects, the hazards and the entering
  Pokemon's ability and item start;
* both Pokemon of a cell on the bench: both sides switch. At a move request these are two chosen switches, which the queue orders by the speed of the Pokemon that leaves, and
  the first one's `runSwitch` runs before the second switch: the first entrant's Intimidate acts on the Pokemon that is leaving, not on the second entrant. At a replacement request
  (both active Pokemon fainted) they are two replacements, which come in together because that is what the queue does with them;
* at team preview both Pokemon are leads (the order of each side puts the cell's Pokemon first), and the battle's start runs.

**Which turn the hit is in.** The answer is the hit as the first of its move in a turn.
* Same turn: where the defender alone comes in at a move request (its side switches as the other side attacks), and at a switch request with a move of the other side still queued behind
  it (a pivot's), the turn is the one as it stands, and only the switches and what they queue run. A queued move of a Pokemon that the request replaces is not such a move (an Eject
  Button's holder that was hit before it moved: its switch cancels the move), so that request is a next-turn one. At that pivot's request the entering Pokemon's own attacking cells are read in the
  same turn too, although its hit would come in the next turn: an approximation, as the foe's move is still to come.
* Next turn: at team preview, at a switch request with no move of the other side queued, and at a move request where the attacker comes in (so when both do). At a move request the
  engine's own end of turn runs after the switches, with no residual phase, since what the other side does is not known; at a switch request everything still queued is known, so the
  engine finishes the turn as it does (a slow pivot's residual phase runs, a replacement that ends a turn has nothing left), and the cell is the damage range at the next move request.
  The per-turn state (a Pokemon newly switched in, its active turns, the stats raised or lowered this turn, the Pokemon fainted this turn) is then the next turn's: Stakeout does not
  double for a Pokemon that has been in a turn, Lash Out does not double for a stat that was lowered on entry. A weather or status damage of the residual phase, Leftovers and the like
  are not applied where no residual phase runs. A switch of the side that is not asked, still queued (its slower chosen switch, behind a faster Pokemon's entry that set off an Eject Pack), runs
  as the rest of the turn does (`commitChoices` keeps the old queue): the Pokemon it takes out has no cell at the next move request (`BatchInvalid`), and the one it brings in does.

At a switch request, a Pokemon of the side that was not asked to switch comes in as a chosen switch in the turn that is being finished (after the replacement and its entry effects, by
the queue's order), not at the start of the next turn as a real choice would bring it in: an approximation that shows where its turns on the field are read (Stakeout).

A pair with one Pokemon entering at a move request therefore has two states, one for each direction. An active Pokemon that the request replaces (it has fainted, or a pivoting move,
an Eject Button, an Eject Pack or an Emergency Exit has flagged it to switch out; not a Revival Blessing user, which stays) leaves before any hit, and every cell it takes part in is
`PS_DAMAGE_INVALID`. A cell is also `PS_DAMAGE_INVALID` if an entering Pokemon faints on entry, if the battle
ends, or if the switches leave the battle at a switch request of their own (an Eject Pack or an Emergency Exit set off by the entry, a Pokemon that fainted in the residual phase of a slow
pivot's turn): the hit that was assumed cannot happen, and the end of turn is not run over a pending request. The state is made once for each pair of entering Pokemon (and turn) in a call,
and every cell and move of that pair reads it.

**The stand-in.** The hypothetical switch makes no random draw. A switch that would (a speed tie between the two entering Pokemon's handlers, a draw anywhere in the
end of turn, or any other tie that the engine sorts by a draw) is not run: the Pokemon that come in are placed in the active slots as they are on the bench, with no switch
event and no end of turn run, and the cells of that pair read that state. Their `PS_OK` is `PS_DAMAGE_OK_STANDIN`, so that a reader can tell the numbers do not include the
switch-in effects (the other statuses stay as they are). A draw whose range has one value (Trace choosing among one foe) is that value, not a draw.

**Replaced sets.** `as_p1` and `as_p2` are `NULL` for a side as it is, or a team (`ps_team_parse`) with as many sets as the side has Pokemon (otherwise
`PS_ERR_ARG`), whose set `i` replaces the set of the side's Pokemon `i`, applied before any switch, to every Pokemon of the side. From the set: its
nature, EVs, IVs and level (so the stats, as the engine computes them for the Pokemon's current species, and the maximum HP, with the HP kept as the same
fraction of the new maximum, rounded up and at least 1 for a Pokemon that is alive, and below the new maximum for one below full, so that a Pokemon that has lost HP does not
answer as one at full HP, which Multiscale, Shadow Shield, Tera Shell, Sturdy and Focus Sash read), its ability and item (the set's own: a set with no item gives a
Pokemon with none, held or not before), its Tera type (unless the Pokemon has Terastallized) and its moves, in the set's order (a move the Pokemon has keeps
its PP and flags, another starts at full PP; the cell's move slot indexes the replaced moves). What the battle has made public stays: the species and forme,
the types, status, stat stages, volatiles, Terastallization, gender, fainted, the field. An ability that the battle changed (Skill Swap, Mummy, ...)
stays as it is, and the set's ability is the base one; an ability or item that the set leaves as it was keeps its state, a new one starts fresh, and no start
event runs for an active Pokemon's new ability or item (a new Booster Energy on an active Pokemon that is alive has the state that a battle built from a description gives it, started, as the Start of a switch-in leaves it, so it activates when a Neutralizing Gas holder leaves or the weather or terrain ends; a benched Pokemon's is not started, its Start runs when it comes in; a guess that the battle shows could not still be held unused, Booster Energy on a Protosynthesis or Quark Drive holder in play with no sun or Electric Terrain, no Neutralizing Gas and its ability active, is used at the first Update of a cell that brings a Pokemon in, as in a battle built from a description with it). The stats are recomputed for the Pokemon's current species and, where it holds Power Trick, swapped again. A Pokemon
that has transformed, on a replaced side, gives `PS_DAMAGE_UNSUPPORTED` (the transformation has no set to replace), and so does one whose spread is replaced while the stats
it stores are not what its old spread gives for its current species (Power Split, Guard Split and Speed Swap rewrite them; a Pokemon that held Power Trick and then changed forme reads so too, as the forme change recomputes the stats without the swap while the volatile stays). A side whose own sets are given as its replacement
(as the battle holds them now) answers as it did.

**What is exact.** Nothing here has a referee: Showdown has no such question, and these states are not ones a battle reaches (a bench Pokemon that is hit by a
move before it has come in, a side whose set differs from what it brought). What is guaranteed is that a cell is the engine's own formula and handlers on a
state that the engine's own switch builds from the replaced battle, as stated above; the properties (`test/props/DamageQuery.hs`) check that

* a cell of the two active Pokemon, with nothing replaced, is the damage range (and the first and last entries of `ps_damage`'s rolls);
* a Pokemon that a side really switches to, in a `step`, and that the foe's move then hits, loses the damage of the cell (the draws of the turn pinned to
  the hit the cell assumes), at a move request and at a pivot's switch request (and a cell with no damage to give is checked against the real turn too, with its reason: the target
  fainted on entry, or the turn ended at a switch request);
* at a switch request with no move of the foe queued, the cells of the Pokemon that really switch in are the damage range at the next move request exactly (a slow pivot's residual
  phase included); both sides really switching at a move request give the damage range at the next move request where the turn changed nothing the formula reads;
* a bench attacker's cell is the damage range of the next move request after a real switch, where the turn changed nothing the formula reads (the per-turn state
  included); at team preview the cell of leads (i, j) is the damage range at the turn-1 request of a real battle started with those leads, where the start made no draw;
  the residual phase is the one thing a next-turn cell does not run, and is not checked;
* at team preview, replaced sets answer as a battle built from the replacement teams would; a replaced spread in the middle of a battle gives the stats and maximum HP of
  a Pokemon the engine builds fresh from the replacement set, with Power Trick's swap kept;
* the side's own sets as the replacement change no cell, at every request kind, and the other invariants above hold at every request kind;
* `ps_damage_batch` writes exactly what `damageBatch` returns.

Python: `Battle.damage_batch(cells, as_p1=None, as_p2=None, out=None)` takes an `(n, 5)` C-contiguous `int32` numpy array and returns an `(n, 3)` `int32`
array (or fills `out`, which must be that shape, dtype and layout, and writable, and returns it), with `ffi.from_buffer` and no copy; another dtype,
shape or layout is a `TypeError` or `ValueError` before the library is called. `as_p1` and `as_p2` are `Team`s or `None`. Microseconds per full view are in
`docs/profiling.md` ("The damage batch benchmark").

## A battle from a view

`ps_battle_from_view(dex, json, len, &battle)` builds a battle from the description of what one side of a battle shows: a client that holds one side's view of a battle at a decision
point (its own sets as they are; for the other side, any sets it supplies, such as guesses; and the public state as a Showdown client reads it) gets a `ps_battle` that answers
the reads and queries, above all `ps_damage_batch` and `ps_damage`, as the battle itself would wherever the description carries what the answer depends on. It makes no random draw.
The description is structured JSON that the client fills from what it has read; the engine does not fold a protocol log. `ps_battle_from_view` makes a handle to read; `ps_battle_from_view_seeded` makes one that can also be played forward (*Playing a view forward*).

* **What it is.** The battle is at a move request (both sides asked, both active Pokemon in play) of the turn given, or, with `"request": "switch"`, at a request to switch: the
  replacement of a fainted Pokemon at the end of a turn, or a request in the middle of a turn (a pivot's, an Eject Button's or Pack's, Revival Blessing's),
  which the keys `switch_flag`, `switch_move`, `move_pending` and `residual_pending` describe (see *A switch request in the middle of a turn*). Stepping is refused
  with `PS_ERR_READ_ONLY` (the refusal is a flag of the handle, not of the engine's `Battle`), and a fork of the handle is read-only too; `ps_battle_from_view_seeded` makes the handle that steps (*Playing a view forward*). `ps_request`, `ps_request_json`, the masks,
  `ps_damage`, `ps_damage_batch`, `ps_battle_debug` and the log reads work. The roster names are `P1` and `P2`; the log is empty.
* **Derived, never taken.** Stats and maximum HP (from the set, the forme and `base_species`), the number of Pokemon left, the set's item, ability and spreads, the cached speeds and
  the speed order, the effect orders, the heard caches (`refreshHeard`). A Pokemon's speed is derived fresh, a tie goes to P1 (Showdown draws; no query reads the order at a decision point).
* **Refused** (`PS_ERR_PARSE`, with the reason in `ps_last_error`; nothing is built): a text that is not JSON of this shape; a version other than 1; a format other than `gen9ou`; a key it
  does not know, anywhere; an unknown or unsupported id (species, move, item, ability, type, status, condition); a `turn` below 1; a `pokemon` list of another length than its team, an
  `active` outside the team; a fainted active Pokemon at a move request; a switch request that has neither a fainted active Pokemon nor a `switch_flag`; a combination of the mid-turn keys that Showdown cannot produce (below); a Pokemon that has transformed or is under Illusion
  (the volatiles `transform` and `illusion`, and a Pokemon's keys `transformed` and `illusion`, are refused by name: what the Pokemon is is then not what its entry says); boosts or volatiles on a Pokemon that is not in
  play, or stats, types or an added type on one (a Pokemon that left the field has its own back); `this_turn_result` at a move request; an `attacked_by` entry that is not valid (a source
  outside the foe's team; at a move request one that is not the foe's active Pokemon, or that is of this turn); a negative count (`total_fainted`, `active_turns`, `times_attacked`, `pp`);
  a condition or volatile listed twice; a volatile that points at a Pokemon that is not in the foe's team (`partiallytrapped`, `attract`, `yawn`, `syrupbomb`, `lockon`, `trapped`, `trapper`), at no side (`leechseed`) or not the foe's (`counter`, `mirrorcoat`) or at no
  move (`encore`, `disable`, `choicelock`, `twoturnmove`, `lockedmove`, `metronome`); `layers` (or any named key) on a condition that has none, or out of range (Spikes 1 to 3, Toxic Spikes 1 to 2, an Echoed Voice multiplier 1 to 5);
  a contradiction: the status `fnt` with HP left, `fainted` with HP left (or false with HP 0), a status but `fnt` on a Pokemon with no HP, boosts or volatiles on a fainted Pokemon,
  `tera_used` false with a Terastallized Pokemon, two Terastallized Pokemon on a side, an `ability_state` key that is not one of the Pokemon's ability; a Tera type or a Stellar-boosted
  type that is `???`. A battle that is over cannot be described (its request is not a decision).
* **A pivot that knocked out the foe.** A pivot move (U-turn, Volt Switch, Flip Turn, Parting Shot) that also knocks out the foe's Pokemon leaves two switch requests, the pivot's
  first (the fainted Pokemon is flagged by `checkFainted` only when the turn's queue is empty, and the residual is still queued behind the pivot's request). A description with
  the pivot's `switch_flag`, `residual_pending` and a fainted foe active is that state: the engine asks the pivot's side alone, the fainted Pokemon is not flagged, and the foe's replacement
  is asked after the residual. Without `switch_flag` and `residual_pending` the same Pokemon are the replacement of two fainted ones after a turn's end.

### The description (version 1)

    {"version": 1, "format": "gen9ou", "turn": 7, "request": "move", "last_move": "protect",
     "field": {"weather": "raindance", "weather_turns": 3, "terrain": "", "terrain_turns": null,
               "pseudo": {"trickroom": {"turns": 2}}},
     "sides": [
       {"team": [ ...Showdown PokemonSet JSON, as ps_team_parse takes, in team order... ],
        "active": 0,                           // team index of the active Pokemon
        "slots": [0, 2, 1, 3, 4, 5],           // the order the side's Pokemon sit in (the active one first); default: active, then the rest in team order
        "conditions": {"spikes": {"layers": 2}, "reflect": {"turns": 4}},
        "slot_conditions": {"wish": {"amount": 150, "source": 0, "used_turn": 6}},
        "tera_used": false, "total_fainted": 1, "fainted_last_turn": -1,
        "pokemon": [                           // one entry per team member, in team order; {} for a member that shows nothing
          {"species": "palafinhero", "hp": [57, 100], "status": "par", "terastallized": "",
           "item": "", "ability": "...", "boosts": {"atk": 1},
           "volatiles": [{"id": "substitute", "hp": 80}, {"id": "confusion", "time": 2}],
           "moves": [{"id": "closecombat", "pp": 3, "max_pp": 8, "disabled": false}]} ] },
       {...the other side...}]}

Names are Showdown's (ids are compared as `toID`). The two parts are plain JSON: nothing is order sensitive but the lists that say so.

* **Top level.** `version` (1, required), `format` (`gen9ou` or left out), `turn` (the turn whose move request this is; at least 1, required; 0 at a switch request is the battle's start: a
  lead's Intimidate can leave an Eject Pack's request there; an Eject Button needs a move's hit, so it never does), `request` (`"move"`, the default, or
  `"switch"`), `last_move` (`battle.lastMove`, the id of the last move used, for Copycat's sake; default none), `residual_pending` (a switch request only: see *A switch request in the middle of
  a turn*), `field`, and `sides` (exactly two, P1 then P2; the foe's team is the sets the
  client gives, guesses included).
* **`field`.** `weather` and `terrain` (an id, `""` or null for none) with `weather_turns` and `terrain_turns` (the turns *remaining*; default the condition's own duration), and
  `pseudo`, the pseudo-weathers (`trickroom`, `gravity`, `magicroom`, `wonderroom`, `mudsport`, `watersport`, `iondeluge`, `fairylock`, `echoedvoice`).
* **A side.** `team` and `active` (required), `slots`, `conditions` (side conditions: spikes with `layers`, reflect, tailwind, ...), `slot_conditions` (`wish` with `amount`, `source` and `used_turn`; `futuremove` with `used_turn`, `source` and `move`, `futuresight` or `doomdesire`; `healingwish`, `lunardance`, `revivalblessing`), `tera_used` (always send it: the default, any Pokemon of the side is Terastallized, is wrong when the Pokemon that Terastallized has fainted, since a fainted Pokemon loses its Terastallized state), `total_fainted` (default: the Pokemon of the side that are fainted),
  `fainted_last_turn` (a team index or -1, the default; Retaliate and Last Respects read it), `switch_flag`, `switch_move` and `move_pending` (a switch request only: see *A switch request in the
  middle of a turn*), `pokemon`. A list of conditions is an array of `{"id": ..., ...state}` in the order the effects
  started (the effect orders follow it), or an object from id to state (its keys are taken in sorted order, JSON objects having none).
* **A state** (a condition's, a volatile's, an ability's, an item's or a status's) has `turns` (the *remaining* duration), the engine's raw slots `a` and `b`, and the named keys of the
  effect (a state of a condition has only the keys its condition has: `layers` for Spikes and Toxic Spikes, `multiplier` for Echoed Voice, `amount`, `source` and `used_turn` for Wish,
  `used_turn`, `source` and `move` for a future move; an ability's state has `fallen` (Supreme Overlord), `used` (Protean, Libero), `counter` (Slow Start) or `gluttony`; an item's state has `started` (Booster Energy)): `layers` (Stockpile), `hp` (Substitute), `time` (Confusion, sleep), `counter` (Protect-like `stall`, Ally Switch), `move` (Encore, Disable, Choice lock, two-turn moves,
  Locked move, Metronome; a Metronome volatile's `move` may be `struggle`, which the engine keeps there as -2; a raw `b` that is Struggle's dex index is read as Struggle too, and every other raw `b` is taken as it is, so -2 is Struggle), `stat` (Protosynthesis and Quark Drive: `atk`, `def`, `spa`, `spd`, `spe`), `stage` (toxic), `start_time` (sleep), `hit_count` and `contact_hit_count` (Rollout), `count`
  (the Metronome item), `multiplier` (Fury Cutter), `true_duration` (Locked move). A name and the raw slot it stands for may not both be given.
* **A Pokemon** (every key optional): `species` (the current forme, default the set's), `base_species` (Showdown's `baseSpecies`: the species the Pokemon is when no temporary forme change is on it, which is the one its maximum HP comes from and the one a temporary change goes back to; it differs from `species` while a temporary forme change (Zen Mode, for one) is on, and after a permanent change both are the new one; default the set's),
  `hp` (an exact number, or `[numerator, denominator]`: exact when the denominator is the maximum HP; `[n, 100]` is a percentage as Showdown shows a foe's HP, ceil(100 * hp / maxhp) with 99 at most
  for a Pokemon below full HP, and gives the largest HP that shows as n (100 is full HP, 0 is fainted, below 100 the HP is at least 1 and at most max - 1); any other fraction is rounded to the
  nearest HP, at least 1 unless the numerator is 0), `fainted`, `status` (`brn`, `par`, `psn`, `tox`, `frz`, `slp`, `fnt`, or `""`) with `status_state`, `terastallized`
  (the Tera type once Terastallized, else `""`), `item` and `ability` (the one now held; absent is the set's, `""` is none), `base_ability`, `item_state`, `ability_state`, `boosts` (`atk`,
  `def`, `spa`, `spd`, `spe`, `accuracy`, `evasion`; active only), `volatiles` (active only), `moves` (below), `types` and `added_type` (a Pokemon whose types changed: Soak, Roost's `???`,
  Forest's Curse), `stats` (a stat that is not the one the set gives: Power Split, Guard Split, Speed Swap), `gender`, `active_turns` (turns in play, default 1), `trapped`,
  `last_move` (that Pokemon's last move), `stellar_boosted` (the types Stellar has boosted), `last_turn_result` and `this_turn_result` (`"true"`, `"false"` or `"null"`: whether its last move
  succeeded; Stomping Tantrum reads the former, a Metronome item the latter), `triggered` (abilities that fire once a battle: `dauntlessshield`, `intrepidsword`, `battlebond`,
  `supersweetsyrup`), `attacked_by` (who hit the active Pokemon this turn or before: `{"source": team index of the foe's Pokemon, "move": id, "this_turn": bool, "damage": n}`,
  with `damage` left out when the hit was not numeric; Counter and Mirror Coat read it, and whether a Tera Blast, a Tera Starstorm, a Photon Geyser or a Shell Side Arm of this turn was physical is taken from the hit that a `counter` or a `mirrorcoat` volatile remembers, else from the stats as they are now), `times_attacked` (hits taken, which Rage Fist counts), `stats_lowered_this_turn` (a stat of this Pokemon was lowered this turn, which Lash Out reads; at a move request that is turn 1's, when
  an Intimidate lowered it; default false).
* **A move slot** has `id` (default the set's move of that index), `pp` (remaining; default full), `max_pp` and `disabled`. `moves` lists the slots in order, one to four; absent, each
  move of the set has full PP (`max_pp` is the set's PP with PP Ups, 8/5 of the base, but a slot that Mimic or Sketch filled has the move's own base PP, and the description says so
  with `max_pp`).
  On a battle that is played forward a Belch that is not disabled (and one that `moves` leaves out) means that the Pokemon has eaten a berry: Belch is disabled at the start of each turn when none was
  (*Playing a view forward*).

### A switch request in the middle of a turn

`"request": "switch"` describes the request to replace a fainted Pokemon when the turn's queue is empty (the keys below left out: what this document has always meant by it), and, with
the keys below, the request Showdown makes in the middle of a turn, when a Pokemon has been flagged to switch out (`pokemon.switchFlag`) and the queue still holds the rest of the turn:
a pivot's (U-turn, Volt Switch, Flip Turn, Parting Shot, Teleport, Baton Pass, Chilly Reception, Shed Tail), an Eject Button's or Eject Pack's, Revival
Blessing's (an Emergency Exit's or Wimp Out's would be `forced` too; the engine does not implement those abilities yet, and a team that has one is refused). Every key is optional and an absent key means what it meant before the keys existed (a description that has none of them builds the same battle as before, with one exception: a `revivalblessing` slot condition at a switch request with no `switch_flag` is now refused, since Showdown cannot produce it), and a client states what it read from its
log: that the Pokemon used a move that switches, that an Eject Button was used, which side has yet to move.

* **`switch_flag`** (a side): the switch flag of that side's active Pokemon, which is alive: `"forced"` (an Eject Button's or an Eject Pack's, and an Emergency Exit's or a Wimp Out's once the engine has them: Showdown's
  `true`), `"move"` (a move set it: the move's id is Showdown's flag, and `switch_move` names it) or `"revive"` (Revival Blessing's flag, `revivalblessing`). The engine sets
  `monSwitchFlag` of the active Pokemon to `SwitchForced`, `SwitchMove` or `SwitchRevive`. A fainted active Pokemon is flagged without a key (as it was), but only when nothing is queued behind
  the request: a request with `residual_pending` or `move_pending` leaves it unflagged and not asked, as Showdown's `checkFainted` runs only when the queue is empty (a pivot that knocked out the foe asks
  its own side first, and the foe's replacement after the residual).
* **`switch_move`** (a side; with `"move"`, and refused otherwise): the id of the move that set the flag, which decides what the switch copies (Baton Pass and Shed Tail pass state on) and so
  what the entering Pokemon has. A move with `selfSwitch` in Showdown's data; Revival Blessing is `"revive"`. It need not be one of the Pokemon's own moves (Metronome and the like call moves).
* **`move_pending`** (a side): this side's move of the turn is still to run: its Pokemon has not moved yet (and is not itself flagged: a flagged Pokemon's own move is cancelled by its
  switch, and a fainted one's by its faint, so they are left out). The engine puts a *stand-in* `KMove` action for the side's active Pokemon in `bQueue`, never run: the battle is read-only and
  `step` refuses it. It has the fields the engine's own move actions have (order 200, priority 0, the Pokemon's speed, the Pokemon as `acActor`, no source) and names no move: its slot is
  -9999, `unknownMove`, which is the slot of no move of the dex and not a recharge's either, and `Engine.step` refuses to play on with it (`MissingChoice`). A describer does not know which move the side chose (the foe's is hidden, and a client's own is not in the log yet), and it
  must not matter: no damage query reads the identity, the priority or the speed of a queued move (the query never runs `onTry`, where Sucker Punch, Thunderclap, Upper Hand and Round look
  at the queue), and the only readers of the queue that a query reaches read whether a move of a Pokemon is queued (Payback, Analytic, Zoom Lens, Cud Chew's empty-queue test, and the
  gen-8+ re-sort of the queue, which is deterministic), which the stand-in answers exactly as the real move does.
* **`residual_pending`** (top level): the turn's residual action is still to run. The engine appends the residual action to `bQueue`, after the pending move. Every move of the turn comes before it
  (order 300 against 200), so a pending move implies it, and it is the one thing queued behind a request that follows the last move of the turn. It also changes two defaults: the
  state a client cannot see takes the value of a move request's (Slow Start's counter, a Wish's and a future move's turn: the residual has not run) instead of the replacement request's, and a
  fainted active Pokemon has the status it has (none, by default) and not `fnt`, which `checkFainted` writes only when the queue is empty. Showdown has queued no residual at turn 0 (the battle's start), so
  at turn 0 `residual_pending`, `move_pending` and the flags that a move sets are refused.

What Showdown cannot produce is refused, with the reason (`runAction`, `checkFainted`, `makeRequest` of `battle.ts`; `runMoveEffects` of `battle-actions.ts`; `side.ts`):

* the three keys at a move request (`residual_pending` false and `move_pending` false are the same as left out);
* a switch request with no side whose active Pokemon has fainted or has a `switch_flag`; and `residual_pending` or `move_pending` with no side that has a `switch_flag` (a request is made for a flagged
  side only, and a fainted Pokemon is flagged only when the queue is empty);
* a `switch_flag` on a fainted active Pokemon (a flagged one is alive: a Pokemon that faints loses its flag);
* `"forced"` or `"move"` on a side with no Pokemon to switch to (`canSwitch`: Showdown clears the flag and makes no request); `"revive"` without the slot condition `revivalblessing` on the side, or with no
  fainted teammate (Revival Blessing fails without one), and the slot condition `revivalblessing` at a switch request without that flag;
* `switch_move` with a flag other than `"move"`, `"move"` without it, a move that sets no flag (no `selfSwitch`), Revival Blessing as a move's flag;
* a flag that a move set (`"move"`, `"revive"`) with no `residual_pending` (a move runs while the residual is queued), and flags that moves set on both sides (the request follows the move at once);
* `move_pending` on a side that has a `switch_flag` or whose active Pokemon has fainted, and `move_pending` without `residual_pending`.

At such a request the engine's own answers are those of the real battle, and `damageBatch` reads it as the real battle: the same-turn or next-turn cells of *Which turn the hit is in*
(`movePending` finds the stand-in), the entering Pokemon's `switch_move` source, a fainted foe leaving before any hit. `ps_request`, the masks and the legal choices are the real
battle's (a side is asked exactly when it is flagged, a Revival Blessing user chooses among its fainted teammates). What the answers do not have is what the description does not carry: `bLastSuccessfulMoveThisTurn`, which Fusion Flare and Fusion Bolt read, is always -1 in a built battle (the real battle holds the move
that the flagged Pokemon just used when a move is pending). Only an ability that switches its holder out after the hit (Emergency Exit, Wimp Out, Cotton Down) could reach that in a request,
and the engine has none, so it is a limit with no key. A description of the turn's other history (the foe's `attacked_by` this turn, `this_turn_result`,
`stats_lowered_this_turn`, a Pokemon's `active_turns`) carries what a client read; nothing else is derived from it.

### Defaults, for what a client cannot see

A key that is left out takes the value the engine's own start of that state would give a Pokemon in that place. Where a default matters to an answer, the client gives the key.

* PP is full; HP is full; a Pokemon with no status has none (a fainted Pokemon in the active slot at a switch request has `fnt`, except with `residual_pending`, where it has none yet; a fainted one that was replaced has none, as in the engine); boosts are 0; `gender` is the set's, else the species' fixed one (female, genderless), else male (only Rivalry reads it).
* A status: toxic is at stage 1, sleep has `time` 2 and `start_time` 3. A volatile's `turns` is the condition's duration (1 for a two-turn move, a Locked move or a recharge); the slots are as
  the engine starts that volatile with the foe's active Pokemon as the other party: Substitute has a quarter of the maximum HP, Confusion has 3 turns, Leech Seed, Attract, Yawn and the
  trapping moves point at the foe, Stockpile has 1 layer, Protosynthesis and Quark Drive boost the best stat (as the engine would choose it now), Encore, Disable, a Choice
  lock and a two-turn move take the Pokemon's `last_move` or else its first move, Rollout, Metronome (volatile) count 0, Fury Cutter 1, Stall and Ally Switch 3.
* An ability's state, for the active Pokemon when none is given: Supreme Overlord's `fallen` is the side's `total_fainted` capped at 5 (as it was when the Pokemon came in; give `fallen` if an ally
  has fainted since); Protean's and Libero's `used` is true when the Pokemon's `types` are no longer its species' (the type change they make), else false; Slow Start's `counter` is 6 minus
  `active_turns` at a move request and 5 minus it at a replacement request (the end of turn has run and `active_turns` has not gone up yet), from 0 to 5; Gluttony's flag is set (a best guess like
  the others: the ability's start sets it, and the berries that it lets the Pokemon eat at half its HP read it); Unnerve's and As One's flag is set (the foe's berries are kept from it only then), and Trace is still looking for an ability (a Pokemon that has Trace has found
  none that it can copy; not with an Ability Shield nor opposite a Pokemon with No Ability, which one described without its ability has), neither for a Pokemon that came in under a Neutralizing Gas that is still there. Other abilities' states are empty.
* An item's state, for the active Pokemon when none is given: Booster Energy's `started` is true (Showdown runs the item's start at every switch-in and whenever the item is given, and it sets the flag, `data/items.ts` 641-653; an ignored item (Magic Room, Klutz) starts too,
  `sim/battle.ts` 614 and 881). Give `started: false` for a holder whose item was taken and put back by a Trick or Switcheroo that then failed (taking an item clears its state, and the plain assignment that
  puts it back does not start it): it does not use the item, whatever the weather or terrain, until it comes in again.
  A holder on the bench has `started` unset, and it does not matter there: Showdown deletes the flag at switch-out (`clearVolatile`, `sim/pokemon.ts` 1578-1579), nothing reads it on the bench, and the start runs when
  the holder comes in. Other items' states are empty.
* A condition: Spikes and Toxic Spikes have 1 layer and Echoed Voice a multiplier of 1; Wish heals half the wisher's maximum HP, the wisher the side's active Pokemon, used on the turn
  before (on this turn at a replacement request); a future move was used the turn before (this turn at a replacement request) by the foe's active Pokemon, and is Future Sight.
* A condition's duration is its own; the effect orders (which sort the switch-in events and tell states apart) follow the lists in the order they are given, the sides' conditions first and then the
  active Pokemon's states, then P1, then P2.
* The state a client cannot know and no key carries: the order the volatiles were added in beyond the list order given, Substitute's HP (give `hp`), Stockpile's layers (`layers`), Perish Song's
  count, Encore's move (`move`), Protosynthesis's stat (`stat`), a Choice lock from an item the foe has not shown, `unburden`'s history, a `lockedmove`'s `true_duration` (best guess above), anything the log shows only to the owner.
* **What changes a damage answer.** *Of a state's keys* the client gives every one that it knows. Those that matter most often: the `stat` and `from_booster` of Protosynthesis and Quark Drive (a Booster Energy's boost is not
  ended by a weather change), Booster Energy's `started` (an active holder that has not started it does not use the item when the sun or the terrain goes, or when Neutralizing Gas leaves; only a failed Trick leaves a holder so), Rollout's `hit_count`, Fury Cutter's `multiplier`, Stockpile's `layers` (Spit Up's power), Ripen's raw `a` (1 when the Pokemon has eaten a berry that weakens a hit before there was one, as Teatime makes it: the next hit is weakened), the `move` of Encore and of a Choice lock (the default, the Pokemon's last move, is Struggle's after it has run out of PP: give the encored or locked move), a Locked move's `true_duration` (it never changes a damage; it decides whether the cell of a locked user's charge move is `BatchUnsupported`, the lock ending with a confusion that draws, or a stand-in row at a slow pivot's request.
  Showdown draws it from 2 to 3 when the lock starts and the Residual counts it down, so between turns it is 1 after two uses of the move and 1 or 2 after one, which the client cannot know: the default, 2, is right after one use only when the draw was 3; give it where the client knows), the Metronome item's `count` and `move`, the `layers` of Spikes and Toxic Spikes (a Pokemon that comes in takes
  their damage first), Echoed Voice's `multiplier`, Slow Start's `counter`, and Protean's and Libero's `used` (the default, that `types` differ from the species', is a best guess that is wrong for a Pokemon that has not used
  the ability but has had its type changed by Soak, Magic Powder, Burn Up and the like: give `used` there), and the raw slots of Counter and Mirror Coat (a move still to be made at a request in the middle of a turn: `a` is the
  damage it gives back, twice what the Pokemon has taken, `b` the index of the side that it goes to). More rarely: Disable's `move`, Gluttony's `gluttony` (false after a Neutralizing Gas has left, until the Pokemon is next damaged), Trace's raw `a` (0 when it has stopped looking for an ability), the boosts that
  Mirror Herb and Opportunist have yet to copy (raw `a` and `b`). At a request between turns these can be left out without changing an answer (this is checked, see "Checks"): every duration (`turns`, `weather_turns`, `terrain_turns`), the `fallen` of a Supreme Overlord in play but for one that came in under Neutralizing Gas, whose count is 0, the status's `stage`
  and `time`, Substitute's `hp`, and a Wish's and a future move's keys. *At a request in the middle of a turn* (`residual_pending`) any key of any state can change an answer, and the client gives all that it knows, the durations (`turns` of every
  state, `weather_turns`, `terrain_turns`) among them: the Residual that is still to run counts every duration down, and the cells read in the next turn see what has ended (a weather with one turn left is gone), and Echoed Voice's duration is 2 after a use that turn, where a second use in the same turn does not raise its multiplier (the default, 1, is its duration between turns). A Wish or a future move may come true in that Residual (`used_turn`), and what it takes of the HP or gives back is there for the hit that reads the HP: Toxic's `stage`, a binding move's share under a Binding Band, the berry that Cud Chew remembers (the raw slots `a` and `b` of its state). *Of the other keys*: a Pokemon's `hp`, `status`, `boosts`, `item`, `ability`,
  `species`, `base_species`, `terastallized`, `types`, `added_type`, `stats`, `stellar_boosted`, `triggered` (the once-a-battle boosts), `times_attacked` (Rage Fist), `last_turn_result`
  (Stomping Tantrum), `stats_lowered_this_turn` (Lash Out), `last_move`, `attacked_by`, `active_turns`; a side's `tera_used` (a Terastallization that has been spent cannot happen again),
  `total_fainted` (Supreme Overlord, Last Respects) and `fainted_last_turn` (Retaliate); and the top level's `turn`, `last_move` and `field`. A stand-in row (`PS_DAMAGE_OK_STANDIN`) reads the ability
  state of a Pokemon that is not on the field, which is left over from its last turn in play and which the description has where the client knows it and gives it (a Supreme Overlord's `fallen`); its damage is as approximate as that row says.
* A description of a Pokemon whose moves it has used (`attacked_by`, `last_move`) does not describe the turn's queue: the queue is the mid-turn keys' (a pending move, the residual), and the rest
  of the turn's history is what the client read and wrote (`attacked_by`, `this_turn_result`, `active_turns`, a lowered stat's flag). A queue that holds anything but a move and the residual
  (a Terastallization or a switch still to run, a queued `priorityChargeMove`: the charge of Focus Punch, Shell Trap or Beak Blast) is not described: a request that Showdown makes after a Pokemon's switch-in effect while the turn's switches or
  Terastallizations are still queued is out of the format.

### Playing a view forward

`ps_battle_from_view_seeded(dex, json, len, seed, &battle)` reads the same version-1 description, builds the same battle, and seeds its generator as `ps_battle_new` does (`mkSMGen seed`). The
handle steps (`ps_step`, `ps_step_team`, `ps_step_many`, `BattleBatch`), forks (a fork keeps the handle's flag) and reseeds (`ps_battle_reseed`) as any battle does. `ps_battle_from_view` is
unchanged: its handle is read-only, and so are its forks. The two calls differ in the flag of the handle and in one refusal, nothing else.

**Refused on the seeded path** (`PS_ERR_PARSE`, message `ps_battle_from_view_seeded: ...`; the read-only call still accepts it):

* `move_pending`, a request in the middle of a turn at which a side's chosen move is still queued. The queue of such a battle holds a stand-in for that move (it is never run: the answers read it
  only for its place in the order), and its real content, the move and the target, is not in the description. Stepping would run the stand-in. The key `pending_action` that would carry it is not
  in this slice. A mid-turn switch request with `residual_pending` and no `move_pending` (a pivot after the foe's move, an Eject Button, a forced switch, a Revival Blessing user), and the
  replacement request at the end of a turn, do step: the queue that the build gives them is the real one (the replacement and the residual), and stepping runs it.

**Derived** (in the build, so the read-only battle has them too; what stepping reads of the history of a Pokemon that the description does not give, taken from what it does give):

* `lastMoveUsed` from `last_move`, and its type as the move would have it if it were used now (Pixilate and Weather Ball change it; Struggle's is `???`, its `onModifyType`): Conversion 2 reads both (`sim/battle-actions.ts` 455, `data/moves.ts` 2827-2831).
* `activeMoveActions` of the active Pokemon (Fake Out and First Impression read whether it is 0; `sim/battle-actions.ts` 274, `data/moves.ts` 5103, 5489): 1 if it has run a move since it came in, else
  0. It has when `last_move` is set, when `active_turns` is 2 or more (`active_turns` counts the turn ends since it came in, a lead having been through the end of turn 0, and a Pokemon has no move in
  the turn it comes in, so one with 2 had a whole turn to move; a prevented move counts as run), or, at a request in the middle of a turn, when `this_turn_result` is given (its move of this turn has run).
* `ateBerry` (Belch, `data/moves.ts` 1207-1210) of the active Pokemon from the Belch slot: Belch is disabled at the start of each turn when no berry was eaten, so a Belch that is **not disabled means
  that the Pokemon has eaten a berry** (a description that leaves out `moves` or the slot's `disabled` says so too). A disabled Belch is read as no berry. The flag of a Pokemon that came in this turn is the one its slot had before, not disabled where it has not been in play yet: such a Belch is read as if it had eaten a berry (a gap, below).
* `moveSlot.used` (Last Resort, `data/moves.ts` 10073-10090) of the slot of the active Pokemon's `last_move`: it is set by every deduction of PP and reset at the switch-in, as `last_move` is.
* `faintQueued` of a fainted Pokemon; `heroMessageDisplayed` of a Palafin in the Hero forme that is in play or fainted in it (`data/abilities.ts` 5631-5642); and `formeRegression`
  (`sim/pokemon.ts` 1471-1473, 1490; `data/abilities.ts` 3394; `sim/battle-actions.ts` 2018-2021), which puts the base species back when the Pokemon faints, for what sets it: a `base_species` of
  Zygarde-Complete (Power Construct), and, for a Terastallized Pokemon, a `base_species` that is a Tera forme of Ogerpon, Terapagos-Stellar, or a Morpeko form that is not the set's. A forme that an ability or
  a status gave (Disguise's, Ice Face's, Zero to Hero's, Terapagos's Tera Shift, Shaymin's thaw) sets none.

**Documented gaps.** What a built battle does not have, because no key carries it and it cannot be derived. Each is read by one mechanic or by none that a request which stepping accepts reaches; a
client that needs it exact plays from a state that it described at the start of a turn, where these are the engine's own. A damage query asks of moves that the battle itself would not run from there, so it can read a gap that
stepping does not reach. The cells known to differ from the answers of the battle described: at a request in the middle of a turn, Assurance against a Pokemon hurt earlier in the turn (`hurtThisTurn`: 60 for 120), Payback against one
that came in earlier in the turn (`newlySwitched`: 100 for 50), Retaliate where a teammate fainted this turn and its replacement is asked to leave at once (70 for 140), Fusion Bolt and Fusion Flare in a stand-in row after the other of the two (`bLastSuccessfulMoveThisTurn`: 100 for 200), and Knock Off against a Harvest holder that gets its berry back in the
Residual still to run (`lastItem`); at any request, whether a Pokemon that comes in, or came in this turn, with Belch alone may Terastallize (`ateBerry`), Metal Burst and Comeuppance of a revived Pokemon (`attackedBy`), and after turn 100 a cell that the Endless Battle
Clause makes invalid, the battle ending as the Pokemon comes in (the staleness counters). A move that a Pokemon copies as it comes in (Imposter) reads them as its own would. The list is what is known, not a proof that there is no other.

* `lastItem` (`sim/pokemon.ts`; Harvest, Recycle, Pickup): the last item used up or eaten.
* The count of `activeMoveActions` above 1, and a Pokemon that was prevented from moving (flinch, sleep) in an earlier turn with no `last_move`: it is read as one that did not.
* `lastMoveUsed` of a Pokemon whose last move called another (Metronome, Sleep Talk, Copycat, Me First), was reflected (Magic Bounce) or was copied (Dancer): it is that move and not the one `last_move` names.
* The type of `lastMoveUsed` where the move changed its own type (the ActiveMove's type after ModifyType: Tera Blast of a Terastallized user, Weather Ball, Ivy Cudgel, Raging Bull, Revelation Dance,
  Judgment, Terrain Pulse, Aura Wheel, the -ate abilities, Normalize, Liquid Voice): the dex type is taken. Conversion 2 is the one reader of both.
* `moveSlot.used` of the slots that are not the last move's (Last Resort needs every other slot used): a described Pokemon with Last Resort fails it where the real one may hit.
* `ateBerry` of a Pokemon on the bench (a Belch user that comes in after eating a berry has Belch disabled for its first turn), of one without Belch (Metronome can call it), and of the active one at a
  request in the middle of a turn at which Belch is disabled but a berry was eaten in that turn (the disabled flags are recomputed at the turn's end, `sim/battle.ts` 1707-1711).
* `heroMessageDisplayed` of a Palafin in the Hero forme on the bench: true if it was the Hero already at its switch-out, false if it became the Hero then (`data/abilities.ts` 5631-5636); it is read as false.
* The effect orders of states of different kinds relative to each other (a status, an ability and an item against the volatiles): the order of each list is the list's. Showdown's counter
  (`sim/battle.ts` 3381-3392) has its own absolute value, which is not read. `battle.speedOrder` is written by every switch-in before it is read (`sim/battle-actions.ts` 236, `sim/battle.ts` 1019).
* `esHasTarget` of the weather, terrain and pseudo-weathers (`sim/battle.ts` 908-909, 548-561): only the tie-break between two pseudo-weathers that have no `subOrder` of their own reads it.
* `bLastSuccessfulMoveThisTurn` at a request in the middle of a turn (Fusion Flare, Fusion Bolt): -1, as the section on that request says. No move runs before the turn ends at a request that
  stepping accepts.
* `statsRaisedThisTurn`, `usedItemThisTurn` and `hurtThisTurn` (Burning Jealousy, Pickup, Assurance): what the turn's moves left at a request in the middle of a turn (set until the turn ends, `sim/battle.ts`
  1693-1699, so a replacement of a Pokemon that fainted in the Residual comes first), and in a battle described in turn 1 what the end of turn 0 kept. No move runs before the reset in the first case.
* The staleness counters of the Endless Battle Clause (`sim/battle.ts` 1683-1790): the clause acts after turn 100, and a battle described later counts from its own start.
* `attackedBy` of a Pokemon on the bench that a Revival Blessing has revived: it still has the hit that knocked it out, and keeps it when it comes in while the Pokemon that made the hit is still in play. A damage query of its Metal Burst or
  Comeuppance as it comes in reads that hit; the built battle has none, and answers 0.
* `newlySwitched` of the Pokemon that came in earlier in the turn at a switch request (Payback reads it; no move runs after the request).
* A Mimic'd slot's original move (`mtBaseMoves`, `mtMimicMask`): the slot does not revert at the switch-out.
* The apparent type of a Terastallized Pokemon (`sim/battle-actions.ts` 2009): read only by the endTurn compare, which skips a Terastallized Pokemon (`sim/battle.ts` 1729), and of a fainted one.
* The request's hints `maybeDisabled`, `maybeTrapped` and the hidden trap (`sim/pokemon.ts` 1129-1160), which only `ps_request_json` shows and the turn's start recomputes.
* That a move disabled by Imprison is disabled in secret (the request shows it as enabled). Where Imprison disables every move that a Pokemon has left, the battle described accepts each of those slots as Struggle, with its Terastallized form, and
  the built battle accepts `move 1` alone.

A Pokemon that is not in play has, in the built battle, what Showdown's `clearVolatile` leaves (`attackedBy` empty, `newlySwitched`, both move results undefined). The engine's own battle keeps what a
Pokemon that fainted or left the field had in these fields until it comes in again; nothing reads them in between, but for a revived Pokemon's `attackedBy` (the gap above).

### Checks

Two tests stand in for a referee, since Showdown cannot build a state from a description. A hedgehog property describes generated battles at move requests and replacement switch requests
(with exact HP, every key the format has), builds them, and requires `damageBatch` over every generated cell, with and without the sides replaced, `legalChoices` and the heard caches to
equal the original's, and the built battle to satisfy every invariant of a decision point (the documented gaps that single cells and choices reach are not set aside: a generated battle reaches one very rarely, and a failure on one names a limit of the format, not a fault of the engine); battles holding what the format refuses (a transformed Pokemon, a Pokemon under Illusion, a
switch request whose queue holds an action that is not a move or the residual) or what it cannot carry for the whole battle (a revived Pokemon on the bench that remembers a hit) are set aside by name and counted. Switch requests are generated too, in the middle of a turn as well (a pivot, a
slow pivot, an Eject Button, a forced switch, a Revival Blessing user), and described from the engine's flags and queue. A second property is the guard of what may be left out above: it takes the same descriptions at requests between turns, leaves out every duration and the keys of a Wish, a future move, a Substitute, a status and a Supreme Overlord's default count,
builds, and requires the same answers as from the full description (a stand-in row, whose entering Pokemon has an ability with a state or is a Neutralizing Gas holder (it keeps its `ending` flag from its last turn in play), by its status alone). Teams for it carry Supreme Overlord, Protean, Libero, Slow Start, Protosynthesis, Quark Drive, the hazards, Echoed Voice, Rollout,
Fury Cutter and the Metronome item, and in a third property the states of which everything is left out, and they count how often each is in play. A key that they find to matter is taken off that list. The `world-snapshot` suite takes Showdown's recorded state at every decision point of the traces (every 10th
trace in the fast tier, all in the long), turns it into a description, builds, and compares the built battle with the recorded state using the parity test's own comparison
(`test/parity/Compare.hs`, unchanged), leaving out the cached speed and the status state of a Pokemon whose status is none but that keeps one. It gives what a client has: the sets, the
public state, `tera_used` from the trace's recorded choices (a side has used it once one of its choices terastallized), `base_species` where a Pokemon's species is not its set's, `max_pp` for a slot whose move is not its set's, and the stats of the Pokemon in
play from the first decision point after a recorded choice of a move that alters them (Power Split, Guard Split, Speed Swap) or of one that calls it (Metronome and the like, this suite having no log; Power Trick's swap is derived from its volatile); any other difference between the built battle and the snapshot is a failure. At a switch request the flags and the queued actions are described from the engine's battle replayed from the
trace's recorded draws and choices (checked against the snapshot first, as every point of this suite is), the built battle's flags and queue are required to be the described ones, and its
`legalChoices` to be the choices Showdown recorded as legal; the damage batch of the built battle against the original's is the property's work (a snapshot lacks the history that the
engine's own state holds).

Two more properties cover the seeded call. One builds a generated battle at a move request, at a replacement or in the middle of a turn, plays it forward with random legal choices and a seed until it
ends, and requires every request to offer legal choices and no step to give `PS_ERR_INTERNAL`. The other steps the generated battle and the battle built from its description with the same choice and the
same generator, and requires the same draws, the same messages and the same state at the next decision point, apart from the fields above (each set equal in both before the comparison, with the
reason written beside it in `test/props/Seeded.hs`) and from the order between the effect lists, for which it compares the order within each list. It also compares the two battles before the step (what the
build derives: `activeMoveActions` as 0 or more, `ateBerry`, bit 0 and 1 of `monFormeFlags`, `faintQueued`, `lastMoveUsed` and its type, the used slot), and sets aside by name, and counts, the snapshots with a gap
that changes what a turn draws (Last Resort with a used slot that no key carries, Conversion 2 against a `lastMoveUsed` that the build cannot derive, a Belch user's berry on the bench or eaten after the
turn's start, a Palafin that left as the Hero). Its snapshots include teams with those moves, berries and the species that change forme. The handle's own property (`ffi`) checks that the seeded
handle's battle is the built one, that its generator is the seed's, that a fork and a reseed behave as for any handle, and that the read-only call still refuses.

Python: `Battle.from_view(dex, spec, seed=None)` takes a dict, a JSON string or bytes. Without a seed it returns a `Battle` that raises `EngineError` (`PS_ERR_READ_ONLY`) from `step` and `step_team`;
with an integer seed it calls `ps_battle_from_view_seeded` and returns a `Battle` that steps, forks, reseeds and goes into a `BattleBatch`.

## The snapshot

A flat, versioned, read-only image of a battle as 32-bit integers, and the static tables that its ids index, for a reader that wants numbers rather than the request and the log. It is the engine's own state with the engine's own ids (the
species, move, item, ability, type, condition and field-condition tables of the dex), with nothing derived beyond what the engine itself computes: the current types, the speed the turn order sorts by, and whether the active Pokemon is trapped
as its request would say. The Haskell side is the public module `Engine.Snapshot` (`snapshotVersion`, `snapshotWords`, `writeSnapshot dex battle ptr`, `snapshot dex battle`, `dexTables`, `dexName`, `snapshotLayout`), the C side four functions.
`writeSnapshot` changes nothing in the battle and draws nothing; it needs the `Dex` because the current types are read through `Engine.Damage.monTypes` (Arceus's plate, the Stellar test).

* `ps_snapshot_words()` returns the number of words (`PS_SNAP_WORDS`, 1552 in layout version 1). It is plain C and needs no runtime.
* `ps_battle_snapshot(b, out, n)` writes the snapshot to `out[0..n)`; `n` below `ps_snapshot_words()` (or a NULL `out`) is `PS_ERR_ARG` and nothing is written. It works on a battle made by `ps_battle_from_view` too. Every word is written, whatever `out` held.
* `ps_dex_table(dex, kind, out, n)` returns the number of words of table `kind` (a `PS_DEX_*`) and writes them, row-major, only when `n` is at least that: ask with `out` NULL and `n` 0. An unknown kind is `PS_ERR_ARG`. Each call builds the table again, so ask once and keep it.
* `ps_dex_name(dex, kind, id, buf, n)` returns the byte length of the `toID` name of entry `id` of a `PS_DEXNAME_*` kind and writes the name and a NUL only when `n` is at least the length plus 1. An unknown kind or an id outside the table is `PS_ERR_ARG`.

`include/pokesim_snapshot.h` has every offset as a `#define` (`PS_SNAP_*`), and a test checks them against `snapshotLayout`. Layout version 1 (all int32; -1 is none unless a word says otherwise; a list has a fixed capacity, keeps the engine's insertion order, drops
what does not fit, and its count word is the true count; a list entry is four words: id, duration, `esA`, `esB`, the effect's state; unused entries have id -1 and zeros; reserved words are 0):

| Header word | Field |
| --- | --- |
| 0 | the layout version (1) |
| 1, 2 | the turn; 0/1 a decision in the middle of a turn |
| 3 | the request: 0 none (finished), 1 team preview, 2 move, 3 switch |
| 4, 5 | 0/1 side 1, side 2 is asked to choose |
| 6 | the result: 0 ongoing, 1 side 1 won, 2 side 2 won, 3 tie |
| 7, 8 / 9, 10 | the weather's field-condition id and duration / the terrain's |
| 11 | the true number of pseudo-weathers; 12 to 15 reserved |
| 16 to 47 | 8 pseudo-weather entries |

Side 1 follows at `PS_SNAP_SIDE1` (48), side 2 at `PS_SNAP_SIDE2` (800), each `PS_SNAP_SIDE_WORDS` (752) words:

| Side word | Field |
| --- | --- |
| 0 | the team index of the active Pokemon (slot 0), -1 before the lead is out |
| 1 to 6 | the team index in each slot (a permutation of the team), -1 past the team |
| 7, 8, 9 | Pokemon left, Terastallization used (0/1), Pokemon fainted so far |
| 10 | the team index that fainted last turn, -1 none |
| 11, 12 | the true number of side conditions, of slot conditions (Wish, Healing Wish, Future Sight) |
| 16 to 63 | 12 side-condition entries (field-condition ids; `esA` is the layers of a hazard) |
| 64 to 79 | 4 slot-condition entries |
| 80 to 751 | 6 Pokemon blocks of `PS_SNAP_MON_WORDS` (112) words, in team (original) order |

| Pokemon word | Field |
| --- | --- |
| 0, 1, 2, 3 | species, base species, level, gender (0 none, 1 male, 2 female) |
| 4, 5 | hp, max hp |
| 6 | status: 0 none, 1 brn, 2 par, 3 psn, 4 tox, 5 frz, 6 slp (a fainted Pokemon: 0, see word 10) |
| 7, 8, 9 | the status state: duration, `esA` (the toxic stage, the sleep turns), `esB`; 0 without a status |
| 10, 11, 12 | fainted, on the field (0/1), turns on the field |
| 13 | 0/1 trapped as the active Pokemon's request would say it (see below); 0 for the others |
| 14, 15 | Terastallized (0/1), the Tera type |
| 16, 17, 18 | the current types (type ids; -1 none; -2 the `???` type) |
| 19, 20, 21 | item (-1 none), ability, base ability |
| 22, 23 | the move last used (-1 none); the item state's `esA` |
| 24 to 28 | atk, def, spa, spd, spe, unboosted |
| 29 | the cached speed that the turn order sorts by |
| 30 to 36 | stages: atk, def, spa, spd, spe, accuracy, evasion |
| 37 | the number of move slots |
| 38 to 57 | 4 move slots of 5 words: move id, pp, max pp, disabled (0/1), used (0/1); unused: -1, 0, 0, 0, 0 |
| 58, 59 | the true number of volatiles; the Substitute's hp (0 if none) |
| 64 to 111 | 12 volatile entries (the id is the index of the dex's condition table) |

*Trapped* is computed with the move request's formula at every decision point (a hard lock, a visible trap while a member behind the Pokemon can still switch in, or a rejected switch), for the Pokemon in slot 0 that is on the field; it is 0 for the others. At a move request it equals the request's `trapped` (`avTrapped`; a property checks it);
at other decision points (a switch request, team preview) it is only that formula's value, and no request carries `trapped` there. It reads the volatiles for the lock rather than running the `LockMove` event, as `Engine.Choice.legalChoices` does.
A fainted Pokemon has status 0 and a zero status state, whatever the engine's record holds (the last Pokemon to faint in a finished battle keeps its major status there).

`ps_dex_table` kinds (`PS_DEX_*`), int32, row-major (the number of columns of each kind is `PS_DEX_<KIND>_COLS` and each column has a `#define`, such as `PS_DEX_SPECIES_BASE_HP` and `PS_DEX_MOVE_FLAGS`, in `include/pokesim_snapshot.h`):

| Kind | Rows | Columns |
| --- | --- | --- |
| 0 counts | 1 | species, moves, items, abilities, types, conditions (the `CondId` table volatiles index), field conditions, natures |
| 1 species | species | base hp, atk, def, spa, spd, spe, type 1, type 2 (-1 none), weight (tenths of a kilogram), base species id, supported (0/1) |
| 2 moves | moves | power, accuracy (-1 never misses), priority, category (0 physical, 1 special, 2 status), type, pp, critical-hit ratio, flags, target code, drain numerator and denominator, recoil numerator and denominator (0 0 for none), fewest and most hits, supported |
| 3 type chart | types x types | the engine's code for (defender row, attacker column): 0 neutral, 1 super effective, 2 resisted, 3 immune |
| 4 items | items | supported, fling power (0 if the item cannot be flung) |
| 5 abilities | abilities | supported |

Move flag bits (`PS_MOVE_FLAG_*`, from the move's `MoveRule`): 0 contact, 1 protect, 2 sound, 3 bullet, 4 slicing, 5 powder, 6 self-switch, 7 force-switch, 8 heals (drain or a heal effect), 9 sets a side condition, 10 sets weather, 11 sets terrain,
12 self-boost, 13 breaks protect, 14 bypasses a Substitute, 15 reflectable. Target codes index Showdown's `target`: normal, self, allAdjacentFoes, adjacentFoe, any, all, allAdjacent, allySide, randomNormal, adjacentAlly, scripted, allies, foeSide,
allyTeam, adjacentAllyOrSelf. An unsupported move's row has the data the dex has for it and flags from a plain rule, and `supported` 0. `ps_dex_name` kinds (`PS_DEXNAME_*`): 1 species, 2 moves, 3 items, 4 abilities, 5 types, 6 conditions,
7 field conditions, 8 natures.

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
`POKESIM_HEADER` overrides the header the declarations are read from; `pokesim_snapshot.h` (the layout constants) is read from the same directory, so it must sit beside the overridden header.

* `Dex(path)`, `Team(dex, json_or_list)`, `Battle(dex, team1, team2, seed, names=None, log=False)`.
* `Battle`: `.request()`, `.request_json(player)` (a dict; `None` once over), `.offered_mask(player)` and `.legal_mask(player)` (numpy `uint8`),
  `.step(a1, a2)` (`None` for a side that is not asked), `.step_team(order1, order2)`, `.fork()`, `.reseed(seed)`, `.set_logging(on)`,
  `.set_time(t)`, `.damage(player, slot, tera=False)` (a `Damage(status, rolls, crit_rolls, crit_chance, reason)`; `status` is `"ok"`, `"none"`,
  `"immune"`, `"unsupported"` or `"invalid"`), `.log_text(channel)`, `.messages(channel)`, `.log_binary(channel)`, `.clear_log()`, `.debug()`, `.close()`. Channels are `0..3`
  or `"omniscient"`, `"spectator"`, `"p1"`, `"p2"`.
* `Parser(dex, channel, p1=None, p2=None)`: see *The protocol parser*. `.feed(text)`, `.fork()`, `.close()`.
* `Battle.damage_batch(cells, as_p1=None, as_p2=None, out=None)`: see *The damage batch*.
* `Battle.snapshot(out=None)` (an int32 array of `pokesim.SNAPSHOT_WORDS`; with `out`, that array is filled), `Dex.table(kind)` (an int32 array of shape `(rows, columns)`), `Dex.name(kind, id)`: see *The snapshot*. The `PS_SNAP_*`, `PS_DEX_*`, `PS_DEXNAME_*` and `PS_MOVE_FLAG_*` constants of `include/pokesim_snapshot.h` are attributes of `pokesim`.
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

Hashing, a battle described in the middle of a turn with a move still pending (`move_pending`; the seeded call refuses it), a battle described in the middle of a turn that holds a queued switch or Terastallization, and wheels or packaging beyond the source tree are for later slices.
