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
| `src/ps_query.c` | the damage query, its range and its batch | `Engine.DamageQuery` |
| `src/ps_native_*.c` | the native handlers | `runNative` and its continuations |
| `src/ps_canon.c` | the canonical state | `oracle/Canon.hs` |
| `oracle/` | the reference side, a Haskell executable (`c-oracle`): battles, damage questions (`Ask`), named situations (`Scenarios`), its half of `bench_damage` | |
| `test/ps_replay.c`, `test/asks.h`, `test/psco.h` | the differential check, its damage questions, and the reader of its stream | |
| `test/ps_api.c` | the public calls: refusals, error codes, clones, tapes, integer arguments, queries from several threads (`make check-api`) | |
| `test/ps_dex_test.c` | the loader against cut, damaged and changed files (`make check-dex`) | |
| `bench/bench_playouts.c` | random playouts on one core | `bench/Main.hs` |
| `bench/bench_damage.c` | the damage query on one core | `oracle/BenchDamage.hs` |
| `tools/check.sh` | the differential check over several processes, with sums | |
| `tools/coverage.py`, `tools/carriers.py` | which handlers never ran; what carries a handler | |

## State

`ps_battle` is one flat struct without pointers, so a clone is a `memcpy`. Every list is an inline array with a fixed capacity. An array that would
overflow stops the battle with `PS_ERR_LIMIT`; nothing is ever dropped silently.

Three facts about singles keep it small:

- Only the active Pokemon has volatiles, so a side has one volatile array and `vol_owner` says whose it is. `volatile_ids` has a bit for each, which
  makes "has this volatile" one test.
- Only the active Pokemon collects `attackedBy` entries, so a side has one array and `att_owner`. The reference's list grows for as long as the Pokemon
  stays in. Of earlier turns no reader sees more than the last entry and the last one with a number, so only those are kept. A Pokemon that fainted
  keeps the entry made after its faint (`killer`). For a caller that wants the reference's list (to compare two outcomes of one step, say), what an end of turn
  takes out stays readable behind the kept entries until the next step: `n_forgotten` and `forgotten_before` (the comment on `ps_side`). An entry that an
  earlier step dropped is gone.
- Statuses, abilities, items, volatiles and field conditions share one 16-byte state, `ps_effect_state`: `a`, `b`, `order`, `duration`, `id`,
  `has_target`. What `a` and `b` mean depends on the effect and follows the reference's `EffectState`.

An actor is `player * 8 + original position`. An owner is an actor, a side (16, 17), a slot (18, 19) or the field (20). An effect key is
`kind << 16 | id`.

Each Pokemon, side, slot and the field stores the set of events it listens to, as 128-bit masks (`heard`). An event that nobody hears returns at once.
The masks are part of the canonical state, so a stale one is found where it goes stale.

The battle keeps three more, which are not part of the reference and follow from the others in `heard_reach` and `heard_field`: `heard`, the union of both
sides' reach and the field's; `in_play`, which Pokemon are in play; and `active_by`, the active Pokemon's events by the handler's prefix. A step runs about 50
events and only 4 have a handler to run, so `event_heard` is one inline test of `heard`, and the collector walks a Pokemon's effects only where `active_by`
says that there is a handler. `masks_follow` makes every mask again from the state and compares: `ps_replay` at each decision point, a build with `COVERAGE=1` at each event,
where it also compares each `event_heard` test with the definition (`heard_away`).

A `ps_battle` is 6,208 bytes, more than the 4,096 that was hoped for. Twelve Pokemon of 240 bytes are 2,880 of them. The volatiles are 1,280: forty a side,
where six is the most that any compared battle had. A Baton Pass chain with both players helping could get far beyond six; two counts by hand put the most that
the rules allow a little under forty, which is an estimate and not a proof. The other capacities are well above what the rules allow. A clone takes about a tenth
of the time of a step (`PROGRESS.md`). Packing the flags into bits would save some hundred bytes and make every read of one dearer, so the fields stay whole.

`ps_battle` has padding, so two equal battles need not be equal bytes: compare with `ps_canon`, not `memcmp`, unless one is a clone of the other.

An ability's or an item's state leaves `id` and `has_target` unused. Mirror Herb and Opportunist gather seven boosts of six bits there, of which `a` holds five
(`stored_boosts`, `store_boosts`); `ps_canon.c` puts the reference's 64-bit value together again.

## `ps_dex.bin`

`c-oracle dex` writes the loaded `Dex` as tables of little-endian 32-bit integers, and `ps_ids.h` with every id as a constant. Both depend only on the
data. The C code never sees JSON.

- Header, eight words: `"PSDX"`, version 2, the hash (u64), number of tables, bytes of the body, FNV-1a-64 of the body (u64). The body is the tables.
  The hash is of the tables, the constants of `ps_ids.h` and the loaded `Dex` as it is, texts included (the tables hold less: an index where the engine compares a name): it
  says which data a build was made for, and a Haskell program can ask it of its own `Dex` (`dexHash` of `oracle/Export.hs`). The checksum says that the file is whole.
- Table: name (16 bytes, zero-padded), rows (u32), columns (u32), then the rows.
- Tables: `species`, `moves` (Struggle's own row is the last), `natures`, `typechart`, `typeimmune`, `typesyms`, `effects`, `handlers`, `ruleconds`,
  `moveeffects`, `secondaries`, `platetype`, `metronome`, `umbrella`, and one table of names a kind (`n_moves`, `n_natives` and so on, for messages only).
- `effects` holds conditions, abilities, items, field conditions and move effects in one numbering. Each row points at a run of `handlers`.
- A handler row is `HandlerSpec`: prefix, event, order, priority, sub-order, body and conditions. A body is a constant relay (`BConst`), a rule
  (`RChainModify` with its fraction, or `RUseItem`) or a native handler (`BNative`, by its `N_` id). A condition is one of `CMoveType`,
  `CHolderHpAtMost`, `CWeather` and `CTerrain`. `run_body` in `ps_event.c` interprets them.
- Text that the engine compares at run time (the text relays, the immunity keys) becomes a symbol, an index into one table (`SYM_`).

The ids of `ps_ids.h` are compiled in. The loader refuses a `ps_dex.bin` with another hash, another size or another checksum, and does not trust the
rest either: before it narrows or indexes, it checks that every table ends inside the file and nothing follows the last, and every count, span, id and number that goes
into a product or a division (a validator a table in `ps_dex.c`). A native handler is accepted only on an event that the data binds it to (`PS_NATIVE_EVENTS` of
`ps_ids.h`), since a handler reads a relay of that event's kind. A file that passes is safe to use, not right: a changed number plays another game.

## Chance

`roll(E, lo, hi)` is the only source of chance. `ps_rng` has two modes.

- **Seeded.** SplitMix64 as `System.Random.SplitMix` has it: `seed += gamma`, `w = mix64(seed)`, and the draw is
  `lo + (((w >> 32) * (hi - lo)) >> 32)`. One draw is one step of the generator, whatever its range.
- **Tape.** The recorded draws. A call with another range than the recording's, or past its end, or an entry whose value is outside its range, stops the battle with
  `PS_ERR_TAPE` before anything uses it.

A draw is never skipped because its result cannot matter, and an event point stays where Showdown has it even when nothing listens.

## The damage query

`ps_damage_query`, `ps_damage_range` and `ps_damage_batch` are `damageQuery`, `damageRange` and `damageBatch` of `Engine.DamageQuery`, whose module comment says what
the numbers mean. They take a `const ps_battle *`, copy it to the stack, and run the engine's own code on the copy: there is no second damage formula.

- **Draws.** `ps_env.ask` is set, and the generator has a tape, so every `roll` goes to `ps_tape_roll`, the path that a step under a seeded generator never takes. `ask_roll`
  answers there. Before the hit a draw with one outcome is that outcome and any other fails (`Prep`). In the hit the critical hit's draw and the damage roll are answered,
  each once, and any other fails (`Script`). A failure is `PS_ERR_DRAW` inside and `PS_DAMAGE_UNEXPECTED_DRAW` outside.
- **Sixteen rolls from one hit.** The reference forks at the damage roll and runs the rest sixteen times. Here `getDamage` is in two halves, `before_roll` and `after_roll`, and
  `hit_rolls` runs each once. That is exact because no handler of `ModifyDamage` reads the damage or acts by it: each only chains a modifier. So the event runs once on 4096 and gives
  the modifier for all sixteen. **A new `ModifyDamage` handler that reads the damage would break this.** A build with `COVERAGE=1` runs every roll as a hit of its own too, and compares
  damage, critical hit and state. The step itself runs `get_damage`, made of the same two halves.
- **Replaced sets.** `replaceMember` compares whole spreads, and two spreads can give the same stats. `ps_spread.rest` keeps what `points` loses (the IVs, and the EVs modulo 4).
- **The states of a batch.** A cell's state depends on who comes in on each side and whether the hit is read in the next turn, at most 2 * 7 * 7 of them. The cells of each state
  are linked through the output array, each state is built once, and nothing is allocated. The reference memoises them lazily.
- **Stand-ins.** A side has room for one Pokemon's volatiles. Where a switch would draw, the reference puts the Pokemon in the slot and leaves the other's volatiles on it; here
  they go, because nothing reads the volatiles of a Pokemon that is not active.

A query has about 13 kB of battles on the stack, a batch about 20. `PS_STACK_BYTES` is the stack that a calling thread needs.

## Failure

A step runs inside a `setjmp`, in functions of its own that are kept out of line, so that no variable lives across it. A full array, a handler that is not
ported, or a draw that is not on the tape ends the call with an error code, and `ps_error_detail()` says which. The battle is then unusable.

A refused choice and a refused team are different: they are found before anything changes. Where the reference tells the player what a refusal teaches (a
switch that something hidden forbids: `ChoiceRejected`), this engine only refuses.

## The differential check

`c-oracle` plays battles with the reference and writes a `PSCO` stream; `ps_replay` plays the same battles in C and compares. At every decision point of a
battle it compares the whole canonical state (17 sections, every field of the reference's `Battle`; of each set what a replaced set is compared with: species, level,
spread and whether it has Recycle), the request and both players' legal choices, whether each player's `testfight` is taken (the one choice that the list leaves out) and each Pokemon must Struggle, whether the battle is over and who won, and on the way the range, value and number of draws of every step. At
a battle's last point, which may be a request that the battle asked for does not answer, it compares the same. For a seeded battle it also checks that `ps_rng_seed` makes the same generator of the seed and that the C generator gives the same draws, and plays the battle a second time from the seed itself (the first time it is fed the reference's draws): the same battle byte for byte, the same place in the generator, the same count of draws. Where the chooser drew from the battle's generator (the profile `uniform`), its draws are compared too, and that each names the choice that was played. After a step that ended a turn it also
puts `attackedBy` together from the kept and the forgotten entries and compares it with what the reference kept of the list from before the step and added to it.

The harness fails rather than compare less: on a stream that is cut (the last record of a whole one has the number of its battles), has a number out of its range or no battle, on a recording with draws or choices left over at the
battle's end, on more input files than it takes, and when asked for coverage that the build does not have. The oracle fails when it has not written every battle, scenario or trace asked for.

- **Mode A, recorded battles:** `c-oracle traces PATH.. | ps_replay build/ps_dex.bin`. The teams, choices and draws come from Showdown traces.
- **Mode B, random battles:** `c-oracle fuzz PROFILE SEED COUNT | ps_replay build/ps_dex.bin`. Profiles: `ou` draws sets from usage, `wild` draws species with
  moves, abilities and items of their own mixed with usage, `mixed` both, `uniform` anything that is supported. `--moves`, `--abilities`, `--items` and
  `--species` make a run about some names. `--long` makes battles of nearly nothing but switches, most of which reach the limit of 1,000 turns; without it a
  battle stops after 400 decisions. A Pokemon that is locked into a move, or can only Struggle, is sometimes given the unlisted choice `testfight`.

With `--asks N` either mode also puts the reference's answers to damage questions at every N-th decision point (`Ask.hs`), and `ps_replay` asks the same and compares (`asks.h`):

- `ps_damage_query` and `ps_damage_range` for both players, slots -1 to 4, with and without Terastallization: status, reason, the unexpected draw's range, odds, all 32 rolls;
- `ps_damage_batch` for every cell of the two teams, the active pair with Terastallization and some cells that are out of range; and again with one or both sides' sets
  replaced by changed ones, a quarter of the cells with Terastallization;
- a checksum of the canonical state after the replacement and after a sample of at most eight of the switches that each batch makes, so a wrong state is found where no
  damage shows it (a switch that draws is compared by the draw's range; the stand-in state that follows it only by its cells' answers);
- that the battle asked about is unchanged.

`make check-scenarios` does this for the situations of `Scenarios.hs`, one mechanic each. A scenario is two battles that differ in the mechanic alone, and the oracle refuses one in
which the reference's own answer does not move as the mechanic says. No damage is written down.

`tools/check.sh fuzz PROFILE SEED COUNT ..` and `tools/check.sh traces EVERY DIR` run either mode over several processes and add up (`ASKS=N` for the damage questions). The oracle stops at a set
that the reference refuses (an unsupported name in the focus, for example); the script then
fails, as it does when any of its processes does or when another number of battles was played than was asked for.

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
