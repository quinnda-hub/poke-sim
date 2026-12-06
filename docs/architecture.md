# Engine architecture

This describes the engine core under `src/Engine/` and the decisions behind
it.

Status: slices 0 to 10 are built. The engine accepts
everything legal in Gen 9 singles and replays 92,570 recorded Showdown battles
with identical draws and state (decision 8). Every decision below is implemented
except the Enumerate interpreter (decision 2), which waits for search; the per-player
view (decision 5) is built (the log and the request, below). See [roadmap.md](roadmap.md).

## Goals, in order

1. **Correctness.** Identical behaviour to Pokémon Showdown's `gen9ou` format,
   proven by replaying recorded battles. See
   [oracle-testing.md](oracle-testing.md).
2. **Speed.** The engine exists to sit under game-tree search and self-play,
   which need millions of steps.

## Decisions

### 1. Draw-for-draw parity

The engine makes the same random draws, with the same ranges, in the same order
as Showdown. This is stricter than matching outcomes, and it is what makes
"100% accurate" a test that can pass or fail. A mismatched draw identifies the
exact step that diverged.

### 2. One chance primitive

All randomness goes through one operation:

```haskell
class Monad m => MonadChance m where
  roll :: Int -> Int -> m Int   -- uniform in [lo, hi)
```

Engine code is written once against this class. The interpreter decides what a
roll means:

| Interpreter | Use |
|---|---|
| Replay | Feed recorded results and check each requested range. Used by the parity test. |
| Sample | Draw from a fast seeded generator. Used by playouts and self-play. |
| Enumerate (later) | Branch on every outcome with its probability. Used by search. |

### 3. State is plain data

The battle state has no functions, no text, no maps, no lazy fields and no IO.
Species, moves and types are small integer ids that index immutable tables in a
separate `Dex` value. The state derives `Eq` and `Show`.

A few fields are derived: the masks of events each Pokémon, side and the field
listens to (`monHeard`, `sCondsHeard`, `sSlotHeard`, `fHeard`, decision 5),
and `sReach`, the union of a side's masks that the event-heard test reads (its
conditions and, once it has an active Pokémon, that Pokémon's mask and the slot
conditions), recomputed by `modifySide` and `modifyMon`. The
owner allowed derived fields for the speed pass on two conditions, which they
meet: a property checks that each stored value equals the recomputed one at
every decision point, and a debug build (the `checkmemo` flag) checks it at
every event point. Every write of a field they derive from refreshes them.

This is what makes a position cheap to copy for search, and possible to hash,
compare and serialise.

### 4. A pure step function

```haskell
newBattle    :: MonadChance m => Dex -> Format -> Team -> Team -> m Battle
request      :: Battle -> Request
legalChoices :: Battle -> Player -> [Choice]
step         :: MonadChance m => Dex -> Battle -> (Maybe Choice, Maybe Choice)
             -> m (Either StepError Battle)
```

`newBattle` stops at team preview. `step` applies both sides' choices and runs
to the next decision point or the end. A side that is not being asked passes
`Nothing`. Players, strategies and logging live outside the engine.

The battle carries its `Format`, and its pending action queue, because Showdown
can stop for a forced replacement in the middle of a turn and resume the same
queue afterwards.

`step` returns an error, makes no draws and changes nothing when the battle is
already over, a side that must choose gives no choice, a choice is not legal, or
a side that is not being asked gives one. A silent no-op would let a search loop
forever on the same position. One kind of refusal carries a battle: a choice the
side's request offers that Showdown does not accept (see "The request" below) is
`Left (ChoiceRejected rejection)`, and the `Rejection` holds the battle with that
side's request updated. It is still no draw, no message and no state change but
the request.

Teams can only be built through `parseTeam`, which rejects anything the engine
cannot simulate exactly: moves, species, abilities and items outside the tested
pool, and levels outside 1 to 100. A set the engine accepts is a set it matches
Showdown on. The pool is whatever the engine's tables mark as supported
(`engine-pool` prints it); the usage whitelist does not gate it.

### 5. Showdown's ordering, not Showdown's machinery

To match Showdown's draws, the turn loop has to perform the same sorts at the
same points. Speed ties cost a draw wherever Showdown sorts, including event
points that have nothing attached. So the engine keeps an action queue with
Showdown's sort key and named event points (`Update`, `BeforeTurn`, `SwitchIn`,
`Residual`, and the many more that moves, abilities and items listen to), each
commented with the Showdown function it mirrors.

What it does not copy is how Showdown dispatches: looking up handler functions
by string name across the Pokémon, its status, ability, item, side and field,
then building and sorting a list. Parity needs the same order, not the same
mechanism. Handlers are resolved to integer-indexed tables when the `Dex` is
built. Each effect carries a mask of the events it handles, one 128-bit mask
(two `Word64` words, `EvMask`) overall and one per handler prefix. The
dispatcher skips an effect with no entry for the event, and skips an event no
effect in play listens to, because an event with no handlers sorts and draws
nothing. Whether anything listens is read from masks stored in the state, the
union of the masks of each Pokémon's, side's and the field's effects
(`Engine.Heard`, since the speed pass), so that test is a few word operations
instead of a scan of every effect in play. `docs/profiling.md` describes the
`checkmemo` flag that checks them. The speed sort in `eachEvent` is kept even then, because exact speed
ties draw. `EventId` has fewer than 128 constructors, and a property checks it.

Showdown also makes draws that cannot affect the outcome, such as the accuracy
roll for a 100%-accurate move. They cost nanoseconds when sampling. Search that
enumerates outcomes will need them labelled so it can collapse them.
Skipping them would break draw-for-draw parity. If search needs that speed,
it comes as a separate, labelled fast mode outside the parity contract, never
as a change to the exact engine, and only by the owner's decision.

The engine knows nothing about search: no algorithm, evaluation, policy,
belief or opponent model. It provides what any search needs: cheap copies
of a pure state, controllable chance, legal choices and steps to the next
decision, a per-player view of what each side has seen, equality and
hashing, and speed. Bot code lives in its own module tree and uses only that
interface.

### 6. Rules as data

Moves, abilities and items are described by values of a closed rule type
(trigger, condition, effect) that the engine interprets, plus named Haskell
handlers where a rule does not fit. Rules contain no functions, so they can be
listed, compared and counted.

- A rule kind is added only when at least three effects need it. At slice 10, as at
  slice 9, the handler rule vocabulary is `RChainModify` and `RUseItem`, with the conditions
  `CMoveType`, `CHolderHpAtMost`, `CWeather` and `CTerrain`
  (`src/Engine/Event.hs`; the justifying table is in `src/Engine/Effects.hs`).
- Everything else is a named handler, a `NativeId` constructor with its body in
  `Engine.Dispatch`. There were about 420 of them at slice 9 and are about 810 at
  slice 10. Their number shows
  how far the rule vocabulary reaches: most of Showdown's effects are one-off.
- Rule data generates test scenarios, never expected results. Showdown supplies
  the expected result. Generating both from one source would let a wrong rule
  agree with itself.

Moves are described by a `MoveRule` since slice 1 (`src/Engine/Rule.hs`), organised
by the slot of Showdown's move pipeline each part runs in:

- the hit count;
- the target;
- `runMoveEffects` on the target (heal, stages, status);
- `selfDrops`;
- `secondaries`, each with its chance;
- drain;
- recoil;
- freezing and thawing.

Its slots are what the architecture calls triggers, for moves. A move's own
handlers (`onHit`, `basePowerCallback` and the rest) are effects with bodies, on
the same support rule as abilities and items.

A move is accepted only when its whole exported entry is accounted for. Every
field is translated or listed as inert with a reason. Any other field, and any
handler without a body, rejects the move. An ability or item is accepted only
when the export lists no handler for it without a body. `executable` separates
what the vocabulary can describe from what the engine can run yet.

The trace generator takes its pool from the engine (`engine-pool`). That is the
"rule data generates test scenarios" half. The expected results still come only
from Showdown.

Showdown dispatches abilities, items, statuses, volatiles, side and slot
conditions, weather, terrain and the move's own callbacks through sorted events,
so the engine uses one generic dispatcher that mirrors Showdown's collection and
sort, including the draws its tie shuffles make. The design and its history, slice
by slice, are in [handlers.md](handlers.md).

### 7. Format differences are parameters

`Format` carries what differs between formats, starting with the truncation
rule. Only `gen9ou` exists. Other generations would be further instances, with
their own data tables, damage formula and ordering rules. There is no
generation-agnostic framework and none is planned until a second generation is
actually needed.

### 8. Scope: the whole of Gen 9 singles

The owner's decision (2026-11-27) is full Gen 9 singles: everything legal in
Showdown's Gen 9 dex, meaning `isNonstandard` is empty, with Ubers and the OU
bans included. Inside the scope, zero divergences are tolerated. Outside it,
teams are rejected. Doubles is out of scope: doubles-only effects run their
singles behaviour, which is often nothing. The reference stays Showdown 0.11.11,
commit `c7fa6f1`, format `gen9ou`.

**Why a whitelist came first.** The first plan bounded the work by the monthly
Gen 9 OU usage statistics, so that the effort went where real battles are. The
whitelist is `data/usage/gen9ou.json`, generated by `tools/usage/gen-whitelist.js`
from Smogon's chaos statistics for `gen9ou` at the 1695 rating cutoff:

- A species is included at a weighted usage of 0.5% or more.
- A move, item, ability or Tera type is included when it is on at least 1% of a
  whitelisted species' sets.
- Anything the pinned Showdown's `gen9ou` rule table bans is moved to an
  `excluded` section, because the stats can include species that were banned
  partway through the month. Only single-entity bans are checked.
- The file covers the latest month only. Regenerating it prints what was added
  and dropped, and git keeps the earlier months.

It is 102 species, 300 moves, 85 abilities, 71 items and 19 Tera types, and it
was the first 80% of the work, finished with slice 9. The engine accepts all of it
(`whitelist-report`: 102/102 species, 300/300 moves, 85/85 abilities, 71/71 items,
19/19 Tera types), and in all 507 moves, 876 species, 98 abilities and 80 items.

**The rest of the dex.** At the end of slice 9 the gap to the full dex was 20
species, 213 abilities (37 of them have no legal Gen 9 holder and stay
rejected), 170 items and 178 moves. Slice 10 closed it: the engine accepts 912
species (896 at slice 10's top, and 16 cosmetic formes from the campaign), 688 moves, 274 abilities and 250 items. That is every legal move except
Struggle (always available), plus the four Unobtainable moves Metronome can call
(Burn Up, Corrosive Gas, Cut, Hold Back), because Showdown's Metronome filter
lets it call them. The 37 abilities no legal Pokémon can hold stay rejected. One
inexactness is recorded: a Metal Burst or Comeuppance hit into a Substitute can
leave it at a fractional HP in Showdown, which neither the trace format nor the
engine holds; generators re-record those seeds. A campaign of 20,000 battles from
random legal teams across the whole dex (#67) found no engine divergence, and Gen 9
singles parity is declared.

`whitelist-report` lists the whitelist's gaps in usage order with Showdown's
handler names; with the whitelist covered it is now a monthly check. Teams are
not rejected for being outside the whitelist: the supported pool is the gate.

### 9. The engine monad

Designed 2026-11-26; the representation was chosen by benchmark (below), and
changed in the speed pass on 2026-11-29 (the last result below).

Engine code runs in `Eng m`, a state monad over the battle on top of a chance
monad `m`. Since the speed pass it is a newtype in `Engine.Monad`,
`Eng m a = Eng (Battle -> m (a, Battle))`, the strict `StateT Battle m` of
transformers written by hand so that its lambda is marked one-shot (below).
Until then it was `type Eng m = StateT Battle m` in `Engine.Dispatch`.

**Constraint.** `m` stays a parameter. Decision 2 needs an Enumerate
interpreter for search that branches on every outcome, and a monad fused
with one generator (`Battle -> SMGen -> (# a, Battle, SMGen #)`) cannot
branch. The public interface does not change: `newBattle` and `step` keep
their `MonadChance m =>` types, and `MonadChance` keeps its one method.

This constraint is cheap insurance, not a hard requirement. Exact
enumeration may rarely be practical (one damage calculation has 16 damage
rolls, a crit roll, an accuracy roll and secondaries), and enumeration can
also be done by re-running `step` with a forced prefix of draws and
branching where it asks for the next one, which works with any deterministic
interpreter. If keeping `m` a parameter turns out to cost real speed, the
fallback is a fused monad plus prefix-replay enumeration. That narrows this
document's promise, so it is the owner's decision when it arises.

**Shape (built 2026-11-29).** `Engine.Monad` owns `Eng` and exports `Eng`,
`runEng`, `execEng` and `evalEng`, the state operations under the names the
engine used with `StateT` (`get`, `gets`, `put`, `modify'`), and
`instance MonadChance m => MonadChance (Eng m)`. Every method is `INLINE`, and
`Eng` is a newtype whose raw constructor is not exported, so nothing outside
the module depends on its representation.

**Candidates**, both able to branch over `m`:
1. Strict result: `newtype Eng m a = Eng (Battle -> m (Res a))` with
   `data Res a = Res a !Battle`. This is `StateT` without the lazy pair: the
   battle is forced at every bind, and `a` stays lazy, as now.
2. Continuation-passing:
   `newtype Eng m a = Eng (forall r. Battle -> (a -> Battle -> m r) -> m r)`.
   With the engine specialised, binds become known calls and no pair is
   built. It costs a continuation closure where a bind is not inlined.

**Decision rule.** Build both on the same base, interleave them with the base
on one core over the slice 3, slice 5 and slice 6 teams, and compare
steps/s, allocation per step and build memory. Keep the faster candidate if it
beats `StateT` beyond noise. Otherwise keep `StateT`, and record the numbers
here. Either way the long-tier parity run must pass: the representation
changes no draw and no state.

**Result (2026-11-26): `StateT` stays.** Both candidates were built on main
after the specialisation work (c16bcbd) and passed the long-tier parity run
with identical draw counts. Interleaved on one core of blueberry:

| Teams | Candidate | Steps/s against `StateT` | Bytes allocated per step |
|---|---|---|---|
| slice 3 | `StateT` | 1 | 121-125k |
| slice 3 | strict result | 0.76-0.92 | 134-135k |
| slice 3 | continuation-passing | 0.82-1.01 (a tie) | 118-121k |
| slice 5 | `StateT` | 1 | 121-125k |
| slice 5 | strict result | 0.67-0.91 | 133-138k |
| slice 5 | continuation-passing | 0.92-1.05 (a tie) | 117-123k |

Once the engine is specialised, GHC already compiles `StateT`'s binds well,
so the representation is not where the time goes. It also means keeping `m`
a parameter costs no measurable speed here, so the fallback above is not
needed. Handler collection, about 65% of allocation then, was the next target;
it was cut by about 31% in a later change (roadmap, benchmark log).

**Result (2026-11-29, speed pass work package 1a): a one-shot `Eng`.** The
third candidate is `StateT`'s own shape with its lambda marked `oneShot`
through a pattern synonym's builder, as GHC does for its own state monads
(Note [The one-shot state monad trick] in `GHC.Utils.Monad`), and the same for
`Sample` and `Replay` in `Engine.Chance`. `m` stays a parameter. On GHC 9.10.3
(banana, exact counts per step), against `StateT`:

| Teams | Instructions per step | Bytes allocated per step | Steps/s |
|---|---|---|---|
| slice 6 | -5.3% | -24.9% | +13% |
| slice 10z | -6.2% | -28.3% | +15% |
| campaign | -5.2% | -22.9% | +13% |

The one-shot `Sample` and `Replay` alone gave under 1% of the instructions.
The gain is that GHC now unboxes the `(a, Battle)` pair into the chance
monad's unboxed result (the specialised `runEventFullMove` returns
`(# Relay, Maybe MoveData, Battle, SMGen #)`), so a bind allocates no pair; a
handler run fell from about 4,800 to about 500 bytes. The mark's one hazard is
lost sharing (work before the first bind is redone each time the same action
value is run); an audit found no action run more than once with such work, and
ticky entry counts per step are unchanged. The long-tier parity run passed
with identical draw counts. So keeping `m` a parameter still costs nothing
measurable, and the fused fallback above is still not needed.

**The log (view slice, 2026-11-29): `MonadLog`, a class of its own.** The engine
writes the protocol messages of `Engine.View.Msg` through
`class Monad m => MonadLog m` (`Engine.Log`), whose `emit :: Msg -> m ()` is its
one message method and whose other two, `attrLastMove :: [Tag] -> m ()` and
`retargetLastMove :: Ident -> m ()`, are the edits Showdown makes to the last
`|move|` line (battle.ts 3182-3205: a later event marks the line `[still]`,
`[miss]`, `[notarget]` or `[anim]`, blanks its target, or drops a `|-anim|` line).
`emitMsgs :: [Msg] -> m ()` (lane v-c) is `mapM_ emit` for a list that a function of the state
computes (the lines of a volatile's start and end): `Sample` and `Replay` drop the list
unevaluated, where `mapM_ emit` would build it to find nothing to do with it.
`MonadChance` keeps its one method. Engine functions take both through the
synonym `type MonadEngine m = (MonadChance m, MonadLog m)`, which replaced
`MonadChance m =>` in every engine signature (`newBattle` and `step` included).
`Sample` and `Replay` have `pure ()` for all three, `INLINE`, so a plain playout
carries no trace of them. `Logged m`, a one-shot state function over a reversed
message list on top of a chance monad (built like `Eng`), keeps the messages; its
`emit` evaluates the message completely (its fields are strict, but a list field is
strict in its first cell only, and a tag built from the battle state would keep
that state alive until the log is read), and the two edits search the list for the
newest move line (a dropped `|-anim|` line leaves a marker, so that a later edit
does nothing, as Showdown's `lastMoveLine = -1`). `runLogged clock` gives the
messages in emission order and stamps each `MTime` with the clock's value (a pure
function of the message's position). `decisionPoint :: m ()` (the third edit-side
method: free under `Sample` and `Replay`, a tombstone in `Logged`) says the players
have been sent everything emitted so far: the recorded logs are the stream Showdown
sends and never resends, while Showdown's `lastMoveLine` is never reset, so an
edit made later to a move line behind the point is in no log. `step` calls it where
it commits the choices (not at its start: a refused choice changes nothing, and a
decision point is where the battle is about to go on), and the edits stop at the
tombstone whatever the scope of the `runLogged` (a property checks that one
`runLogged` over a playout and one per `step` give the same messages). The
recorder's side of the contract is in `docs/oracle-testing.md` ("Trace format v3":
`log` is the stream, `lateEdits` lists the late edits); an engine edit behind one of
Showdown's own mid-step flushes (over 500 unsent lines) has no counterpart there and
would fail parity loudly. `Engine.Turn` specialises `newBattle` and
`step` for `Sample`, `Logged Sample` and `Logged Replay`; the parity test runs the
engine under `Logged Replay`.

**The request (view slice, lane v-f).** `requestView :: Dex -> Battle -> Player ->
RequestView` is Showdown's `side.activeRequest` as a typed value (`Engine.Request`;
sim/side.ts `getRequestData`, sim/pokemon.ts `getMoveRequestData` and `getMoves`,
sim/battle.ts `getRequests`): a function of the battle that the engine computes on
demand, so a plain playout pays nothing, and `renderRequest roster dex` writes
Showdown's JSON (equal as a value to the recorded one; `parseRequest` reads it back).
There is no `rqid`: the simulator does not write one, the server adds it. Like a
`Msg`, a `RequestView` holds no names (a Pokemon is its team index, a move its dex
index; the roster gives the nickname). It takes a `Dex` where `legalChoices` does
not, because it needs the lock event, the display names of the moves' targets and
the species' ability lists. `offeredChoices :: RequestView -> [Choice]` is what a
request offers a client, a function of the request alone (so the same function
serves a request parsed from a live server): the moves it shows enabled, each with a
Tera variant while `canTerastallize` holds, the switches unless `trapped`, and the
probe `TestFight` while `maybeLocked`. `legalChoices` stays what Showdown accepts;
it is a subset of the offered ones except for the probe and for the moves of a Pokemon
that must Struggle (Showdown then takes every `move N` as Struggle, whatever the request
shows: say a visibly disabled slot and the rest hidden-disabled by Imprison, so that the
request offers only the hidden ones), and a property checks the difference is exactly
the three kinds of rejection below.

The state the request needs beyond the battle's own: request bits of a Pokemon's
`mtHidden` (from bit 8, `reqOf`; they sit beside the hidden-disabled slots because one
more word in `MonTurn`, which every update of a Pokemon's rarely-read state copies, was
0.3% of a playout's allocation): `pokemon.maybeDisabled`, `pokemon.maybeTrapped`,
whether `pokemon.trapped` is `'hidden'`, and `pokemon.knownType === false`, written where
Showdown writes them (Imprison's `onFoeDisableMove`, the three trapping abilities'
`onFoeTrapPokemon` and `onFoeMaybeTrapPokemon`, Shed Shell, the loop over the foe
species' abilities at the end of `endTurn`, Transform, Reflect Type and every type
change); and, higher up, what rejected choices have changed in `side.activeRequest` (the
`update` flag, `trapped`, `maybeLocked` gone, a move marked disabled). Those are in the
active Pokemon, not in the `Side`, whose copies every update of a Pokemon makes: one
more word there cost 1.2% of a playout's allocation. `step` clears them where it commits
the choices, as a new request is a new object. A status move that hits adds an
`attackedBy` entry (Showdown's `gotAttacked` does for every hit, and `endTurn` reads
`getLastAttackedBy()` for `knownType`) only for a Pokemon whose type is unknown or that
knows a move that can make it so, which keeps the entry off the hot path.
`maybeLocked` is derived: `getMoveRequestData` sets it to `maybeDisabled` and nothing
else sets it in Gen 9.

**Hidden information.** A player's request and offered choices may depend only on what
Showdown puts in that player's request, which is the player's own side, the public
facts that `endTurn` reads before the request is made (a visible Imprison; the foe's
*displayed* species, an Illusion mask included, for `maybeTrapped`), and nothing of the
foe's moves, item, ability, stats, Tera type or bench. `requestView` reads the foe only
for its displayed species and Illusion (public, for the species loop of `maybeTrapped`,
`speciesMaybeTrap`, which Showdown runs after Shed Shell's handler so that it is
OR-ed with the bit the event set, and whose inputs do not change between `endTurn` and
the request); the other flags are computed at `endTurn` by Showdown's own rules. One
Showdown quirk is mirrored, not hidden: gen9ou bans Arena Trap and Shadow Tag, and the
loop over the foe species' abilities skips banned abilities, so a banned trapper that
is across shows itself through `maybeTrapped` (no format-legal team holds one; Magnet
Pull, which is allowed, is covered by its species and shows nothing). The properties
in `test/props/Request.hs` check the rule in two ways: the foe's hidden fields are
replaced at a decision point and the view must not change; and two battles that differ
in the foe's hidden ability and item are played in lockstep, and the view must agree
at every point where the player's channel has shown the same lines.

**Rejected choices.** `step` answers a choice that the side's request offers and Showdown
does not accept with `Left (ChoiceRejected (Rejection player choice err battle))`
(side.ts `emitChoiceError` with an update, and the `testfight` path): a switch out of a
trap the request hides (`|error|[Unavailable choice] Can't switch: The active Pokémon is
trapped`; the request then says `trapped`), a move that Imprison disables behind a
request that shows it enabled (`Can't move: <name>'s <move> is disabled`; that slot
marked disabled, with an empty `disabledSource`, and `maybeLocked` gone), and
`TestFight` (a `Choice` constructor, offered only while the request says `maybeLocked`,
never in `legalChoices`; no error line, `maybeLocked` gone, `update: true`). The error
is typed (`ChoiceError`; `renderChoiceError roster dex` writes the line with the
nickname), the battle in the `Rejection` differs only in those bits of the active Pokemon, and
the side chooses again. A choice that the request does not offer is an
`IllegalChoice` as before. `chooseMove` recomputes `maybeLocked` at every call, so
`TestFight` is answered again after a rejection that already took `maybeLocked` out of
the request, and a Pokemon that is hard-locked or must Struggle takes it as a move.

*Emission sites.* The engine emits a message where Showdown adds its line, the
comment at the site citing the Showdown file and function; the messages are
canonical (`Engine.View.Canon`), the property `a playout under Logged Sample ...`
checks it and that every message parses back from its own line. `Engine.Emit`
holds what the sites share (a Pokemon's `Ident` under Illusion, its `Health`,
`Details`, an effect's name). The frame's kinds are emitted: the header and team
preview (`newBattle`), the turn structure (`turnLoop`, `endTurn`, the residual
action, `win`), switches and drags (`switchInWith`), moves (`useMoveInner`) with
every edit Showdown makes to them (about thirty sites in `Engine.Turn` and
`Engine.Dispatch`, at the places the move fails or is marked: the `[still]` of a
`false` result is told from the `null` that explains itself), and the HP
changes (`damageMon`, `directDamage`, `battleHeal`, Pain Split, Healing Wish,
Revival Blessing, Wish) and faints. Three bits of Showdown state that only the
log reads are packed into existing fields (`monShiny` is a new `Mon` field, lead-approved):
Wish's wisher in the high bits of `esA`, a binding trap's move above the divisor
in `esB`, and Crash's move in the id of the effect key.
Measured on banana (campaign set, 3,600 battles, one core, instructions of
`cpu_core`): plain `Sample` playouts are 54,347.2 M instructions and 54.0 kB per step
on main (12a5cb3), and 54,487.8 M (+0.26%) and 54.4 kB per step (+0.65%) with the
emission sites; `Logged Sample`, which now builds the messages, is 56,006.9 M
(+2.8% over plain `Sample`) and 57.0 kB per step. Forcing the message in `emit`
beat the lazy cons of the first version (same engine, the figures of an earlier
commit of the lane): lazy 58,903 M and 57.2 kB with 10% of the time in the
collector, forced to the head 56,377 M and 56.9 kB (3.9% GC), forced through the
tags 55,983 M and 56.9 kB (2.5% GC).
*Items, abilities, formes and text (lane v-e).* `-item` and `-enditem` come from
`eatItem` (`[eat]`) and `useItem` (`[of]` for Red Card, `[from] gem` and `[move]` for a gem),
from the items' own handlers (the resist berries' `[weaken]`, Air Balloon, Micle Berry) and from the moves
and abilities that move items (Trick and Switcheroo, Thief and Covet, Knock Off, Fling,
Bug Bite and Pluck, Incinerate, Corrosive Gas, Recycle, Harvest, Pickup, Magician,
Pickpocket, Frisk, Cud Chew). `-ability` is the announcement of an ability that names
itself when it starts (`announceMsgs`, from the `NLogOnly` start handlers, and the natives with
more to do), the first boost line of an ability's stat change (`boostMonFlags`), and the
change of one ability for another (`setAbilityR`, with Ability Shield's line before its
`-block`); `-endability` is Gastro Acid's. `formeChange` says `-formechange` or
`detailschange` (and the `-formechange` of Shaymin's thaw), `transformInto` says `-transform`
after the volatiles it copies, Illusion's end says `replace` then `-end`, and `terastallize` says
`-terastallize`. Hints and the turn limit's `message` and `bigerror` lines, and the Endless Battle
Clause's berry-cycling `-message`, are emitted where Showdown adds them. The vocabulary gained
two constructors: `MHintTo` (`battle.hint(text, false, side)`: a line of that side's channel and
the omniscient one only, which `project` drops elsewhere) and `MBerryCycling` (the clause's line
names a team by its player's name). One engine difference found on the way: the hit of a Future Sight whose
user has left the field is boosted by an active Power Spot or Battery holder of that side
(`alliesAndSelf` of a benched attacker, abilities.ts 3415, 344); main ran those handlers as no-ops.
The LLVM build of `Engine.Turn` compiles the engine once per specialisation and
is at the edge of an 8 GB memory cap with two (main: it finished at the cap);
with three or four it was killed at 8 GB on banana, so that build needs a higher
cap from here on (16 GB).

*The view slice, as it stands (lane v-g, 2026-11-30).* For each player the engine produces what
Showdown's protocol tells that player: the typed lines of the player's channel (`Msg`, emitted once with
full information and projected with `projectChannel`; `renderMsg` and `parseMsg` are inverses on the
engine's own messages) and the request that player is sent (`requestView`, `offeredChoices`, the
`ChoiceRejected` outcome of `step`). The parity test checks both on every decision point of every
trace that has a log, for all four channels (omniscient, spectator, player 1, player 2): every line of
every kind is compared with what Showdown streamed, every request as a JSON value, every rejected choice
with its `|error|` line and updated request (`docs/oracle-testing.md`, "The parity test and the view
fields"). That is 16,501 traces, 1,333,771 decision points and 47,944,630 lines; the logged coverage
check requires them to put every move, species, ability and item the engine accepts in their teams. The
log costs plain `Sample` playouts nothing measurable (`emit` and its siblings are no-ops there, and the
dead emission arguments are not built): the fixed-work benchmark of the stack's top is +0.09% in
instructions and -1.92% in allocation against main at 12a5cb3, with the same 244,446 steps; `Logged Sample`,
which builds every message, costs +4.3% instructions and +7.1% allocation over that plain run.
Messages are a closed vocabulary with no names in them; the room's lines (timer, chat) are in it, parsed and
rendered, and never emitted. The turn loop's event points are unchanged; the behaviour the slice changed is where
Showdown's own code differed from what the engine did, listed in the oracle document ("What the
integration found").

## Data

`data/gen9/` is exported from the pinned Showdown build by
`tools/oracle/export-dex.js`. The engine's tables and the test's referee share
one source.
