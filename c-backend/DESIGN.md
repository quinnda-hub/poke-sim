# The C backend

A C11 port of the engine that plays the same battle as `src/Engine`, draw for draw, without allocating. The Haskell engine is the reference:
where the two differ, the C code is wrong. `PROGRESS.md` holds the current numbers.

## Files

| File | Holds | Ports |
| --- | --- | --- |
| `include/pokesim_c.h` | the public structs and calls | `Engine.State`, `api/Engine.hs` |
| `src/ps_internal.h` | dex types, relays, contexts, every shared prototype | |
| `src/ps_rng.h`, `src/ps_sort.h` | the generator, the tie-shuffling sort | `Engine.Chance` |
| `src/ps_dex.c` | the loader of `ps_dex.bin` | `Engine.Dex` |
| `src/ps_event.c` | finding, sorting and running handlers; the rule interpreter | `Engine.Event`, `Engine.Dispatch` |
| `src/ps_damage.c` | types, immunity, effectiveness, the damage formula | `Engine.Damage`, `Engine.Modifier`, `Engine.Stats` |
| `src/ps_state.c` | what handlers and the turn do to the state: damage, healing, statuses, volatiles, items, abilities, formes, weather | `Engine.Dispatch` |
| `src/ps_queue.c` | the action queue | `Engine.Queue` |
| `src/ps_move.c` | the callbacks that a move runs at the turn's own call sites | `Engine.Dispatch` |
| `src/ps_turn.c` | the turn loop, the use of a move, choices, team set-up, the public calls | `Engine.Turn`, `Engine.Choice`, `Engine.Team` |
| `src/ps_native_*.c` | the native handlers | `runNative` and its continuations |
| `src/ps_canon.c` | the canonical state | `oracle/Canon.hs` |
| `oracle/` | the reference side, a Haskell executable (`c-oracle`) | |
| `test/ps_replay.c` | the differential check | |

## State

`ps_battle` is one flat struct without pointers, so a clone is a `memcpy`. Every list is an inline array with a fixed capacity. An array that would
overflow stops the battle with `PS_ERR_LIMIT`; nothing is ever dropped silently.

Three facts about singles keep it small:

- Only the active Pokemon has volatiles, so a side has one volatile array and `vol_owner` says whose it is. `volatile_ids` has a bit for each, which
  makes "has this volatile" one test.
- Only the active Pokemon collects `attackedBy` entries, so a side has one array and `att_owner`. The reference's list grows for as long as the Pokemon
  stays in. Of earlier turns no reader sees more than the last entry and the last one with a number, so only those are kept. A Pokemon that fainted
  keeps the entry made after its faint (`killer`).
- Statuses, abilities, items, volatiles and field conditions share one 16-byte state, `ps_effect_state`: `a`, `b`, `order`, `duration`, `id`,
  `has_target`. What `a` and `b` mean depends on the effect and follows the reference's `EffectState`.

An actor is `player * 8 + original position`. An owner is an actor, a side (16, 17), a slot (18, 19) or the field (20). An effect key is
`kind << 16 | id`.

Each Pokemon, side, slot and the field stores the set of events it listens to, as 128-bit masks (`heard`). An event that nobody hears returns at once.
The masks are part of the canonical state, so a stale one is found where it goes stale.

## `ps_dex.bin`

`c-oracle dex` writes the loaded `Dex` as tables of little-endian 32-bit integers, and `ps_ids.h` with every id as a constant. Both depend only on the
data. The C code never sees JSON.

- Header: `"PSDX"`, version (u32), hash (u64), number of tables (u32), 0 (u32).
- Table: name (16 bytes, zero-padded), rows (u32), columns (u32), then the rows.
- Tables: `species`, `moves` (Struggle's own row is the last), `natures`, `typechart`, `typeimmune`, `typesyms`, `effects`, `handlers`, `ruleconds`,
  `moveeffects`, `secondaries`, `platetype`, `metronome`, `umbrella`, and one table of names a kind (`n_moves`, `n_natives` and so on, for messages only).
- `effects` holds conditions, abilities, items, field conditions and move effects in one numbering. Each row points at a run of `handlers`.
- A handler row is `HandlerSpec`: prefix, event, order, priority, sub-order, body and conditions. A body is a constant relay (`BConst`), a rule
  (`RChainModify` with its fraction, or `RUseItem`) or a native handler (`BNative`, by its `N_` id). A condition is one of `CMoveType`,
  `CHolderHpAtMost`, `CWeather` and `CTerrain`. `run_body` in `ps_event.c` interprets them.
- Text that the engine compares at run time (the text relays, the immunity keys) becomes a symbol, an index into one table (`SYM_`).

The ids of `ps_ids.h` are compiled in. The loader refuses a `ps_dex.bin` with another hash.

## Chance

`roll(E, lo, hi)` is the only source of chance. `ps_rng` has two modes.

- **Seeded.** SplitMix64 as `System.Random.SplitMix` has it: `seed += gamma`, `w = mix64(seed)`, and the draw is
  `lo + (((w >> 32) * (hi - lo)) >> 32)`. One draw is one step of the generator, whatever its range.
- **Tape.** The recorded draws. A call with another range than the recording's, or past its end, stops the battle with `PS_ERR_TAPE`.

A draw is never skipped because its result cannot matter, and an event point stays where Showdown has it even when nothing listens.

## Failure

A step runs inside a `setjmp`. A full array, a handler that is not ported, or a draw that is not on the tape ends the call with an error code, and
`ps_error_detail()` says which. The battle is then unusable. A refused choice is different: it is found before anything changes.

## The differential check

`c-oracle` plays battles with the reference and writes a `PSCO` stream; `ps_replay` plays the same battles in C and compares. At every decision point it
compares the whole canonical state (17 sections, every field of the reference's `Battle`), the request and both players' legal choices, and on the way
the range, value and number of draws of every step. For a seeded battle it also checks that the C generator gives the same draws.

- **Mode A, recorded battles:** `c-oracle traces PATH.. | ps_replay build/ps_dex.bin`. The teams, choices and draws come from Showdown traces.
- **Mode B, random battles:** `c-oracle fuzz PROFILE SEED COUNT | ps_replay build/ps_dex.bin`. Profiles: `ou` draws sets from usage, `wild` draws species with
  moves, abilities and items of their own mixed with usage, `mixed` both, `uniform` anything that is supported. `--moves`, `--abilities`, `--items` and
  `--species` make a run about some names.

The first difference of each battle is printed with the name of the battle, the decision, the choices before it, the draws and the fields that differ. A
fuzz battle's name is its profile, seed and number, which is all it takes to play it again (`fuzz PROFILE SEED 1 NUMBER`).

`Canon.hs` and `ps_canon.c` are the contract of the comparison. Do not change one without the other, and do not make either say less.

## Native handlers

`runNative` in `src/Engine/Dispatch.hs` has one alternative a `NativeId`. Each becomes `NATIVE(Name) { ... }` in a `ps_native_*.c` file;
`tools/natives.py` finds them and writes the table. A handler that only writes to the log becomes `KEEPS(Name)`. One that has neither stops the battle
that needs it.

    NATIVE(RockyHelmet) {
      if (c->mv && c->source >= 0 && check_contact(E, c->mv, c->source)) damage_mon(E, c->source, c->holder, NULL, c->key, ...);
      return KEEP;
    }

| Reference | C |
| --- | --- |
| `cHolder`, `cSource`, `cTarget`, `cOwner`, `cKey`, `cEffect`, `cCrit` | `c->holder`, `c->source` (-1 for none), `c->target`, `c->owner`, `c->key`, `c->effect` (`KEY_NONE`), `c->crit` |
| `cMove c` | `c->mv` (NULL for none), read-only |
| `cMod c` | `c->mod`, changed in place |
| `keep`, `Res Keep (cMod c)` | `return KEEP` |
| `chained (n, d)` | `return chained(c, n, d)`, or `chain_if(c, cond, n, d)` |
| `returning stop`, `returning (Replace x)` | `return STOP`, `return RBOOL(..)`, `RINT(..)`, `RTEXT(SYM_..)`, `RNULL` |
| `RMoveEdits`, `RSecondaries` | `r.p` is the `ps_mv` to edit in place; then `return KEEP`, or `return r` where the reference replaces the relay |
| `RBoosts` | `r.p` is the `ps_boosts` to edit in place |
| `ownerState b (cOwner c) (cKey c)` | `own_state(E, c)`: a pointer, NULL when the effect is gone |
| `effectState m (EffectKey EffVolatile i)` | `vol_state(E, actor, C_..)`: the same |
| `emit`, `activateOwn`, `immuneFrom`, `veilBlock`, `attrLastMove` | nothing: the log is not ported |

Rules that the compiler does not check:

1. **Snapshots.** The reference binds `b0`, `m` and the like before it acts, and reads the old values afterwards. A `ps_mon *` shows the new ones. Copy
   what is read after an effect into a local first.
2. **Effects remove things.** A pointer into the volatiles, conditions or attackers is dead after any call that can add or remove one.
3. **Order.** Same calls in the same order, `&&` and `||` included when the right side draws or acts.
4. **After a change** of what a Pokemon, a side, a slot or the field holds, its mask must follow. The shared functions do that. Code that writes `item`,
   `ability`, `status` or a list itself calls `heard_mon`, `heard_side`, `heard_slot` or `heard_field`.
5. **Integers.** `quot` is C's `/`. Chain, modify and the 32-bit truncations are in `ps_internal.h`.

## The order of the port

By weight in OU usage (a handler's weight is the usage of what carries it):

1. Switch-ins, items and hazards: Protosynthesis, Quark Drive, Booster Energy, Knock Off, hazards, Choice items, Leftovers, Rocky Helmet, Air Balloon.
2. Moves with callbacks of their own: protection, recovery, set-up, pivots, Substitute, Encore, Taunt, phazing. These run at call sites in `ps_move.c`.
3. The signature abilities, weather and terrain setters, absorbing abilities, multi-hit moves, Future Sight.
4. Everything else, by family, until no `NativeId` is missing.
