# Handler system design

Status: **accepted**, 2026-11-25. These were decided with the owner:

- dispatch is generic;
- handler bodies are hybrid: data rules where they fit, named Haskell handlers
  where they don't;
- effect state is one generic record;
- a new rule kind needs at least three whitelisted users;
- slice 2 starts with a port that changes no behaviour (2a).

Built: every slice from 2 to 10 (2a the dispatcher, with statuses and flinch
ported onto it; 2b the first abilities and items; then field state, a move's own
handlers, Terastallization, mid-turn switching, volatile conditions, abilities,
the rest of the whitelist and the rest of the Gen 9 dex). The random-team
campaign and the speed pass that followed have no section here: the campaign
changed only how teams are read (CHANGELOG, #67), and the speed pass changed no
draw or state (architecture.md, decisions 3, 5 and 9; roadmap.md, "Plan for the
speed pass"). Sections 1 to 9 below are the original design; the
sections after them are a log of each slice's design, decisions and findings, and
are not rewritten when later slices change a detail. Where the log and the code
disagree, the code and the parity test win. Line numbers are in the pinned
Showdown under `local/showdown/`.

The code sketches in sections 1 to 9 are the design's, and the names in the code
have since moved on. The main differences, as of 2026-11-29: `EffectKind`'s
constructors are `EffStatus`, `EffVolatile`, ..., with more kinds added for
effects such as recoil; `Prefix` also has `PSide` and `PField`; `hsOrder` is 0
when absent (read as 4294967296 in the comparison), `hsPriority` is scaled by
`priorityScale`, `hsBody` is a `Maybe Body` (none for a duration-only `Residual`
handler) and `HandlerSpec` gained `hsSubDefault`; `Relay` has more constructors (`RText`, `RBoosts`,
`RMoveEdits` and others), and a body returns an `Outcome` (`Keep`, `Replace`,
`KeepMarked`); `runEvent` and its variants take the `Dex` and the event's move.
All of these are in `Engine.Event` and `Engine.Dispatch`.

| Section | Topic |
|---|---|
| 1 to 9 | The original design: events, effects, bodies, the dispatcher, modifier arithmetic, priority and speed keys, state, testing |
| Proposed first slice (slice 2) | The plan for 2a and 2b |
| Field state (slice 3) | Hazards, screens, weather, terrain, Trick Room, item use |
| A move's own handlers (slice 4) | Move callbacks, healing, field-state removal, Knock Off |
| Terastallization (slice 5) | Tera types, STAB, Stellar |
| Mid-turn switching (slice 6) | Pivot moves, forced switches, switch-out abilities, Eject Pack |
| Volatile conditions (slice 7) | Protect family, Substitute, Encore, Taunt, Sucker Punch, Choice items |
| Abilities (slice 8) | 58 abilities in six phases and an integration set |
| The rest of the whitelist (slice 9) | Formes, sleep, confusion, volatile, locked and charging moves, slot conditions, callbacks, one-off moves, berries, held items |
| Full Gen 9 (slice 10) | The rest of the dex: modifier abilities, items and formes, berries, guards and reactions, move edits, charge and OHKO moves, trapping and rooms, rewrites, formes with stats, one-off moves, Transform and Revival Blessing, Baton Pass, Dancer, Metronome; the 10z findings |

## Why it matters for parity

Showdown runs abilities, items, statuses, volatiles, side and slot conditions,
weather, terrain and the move's own callbacks through one event system. Before
it runs the handlers of an event it sorts them, and a tie in the sort is
shuffled with random draws (`sim/battle.ts` `speedSort`, 434-466). So the
engine has to collect the same handlers, compute the same sort keys and sort
them the same way. A handler that is missed, or a key that is wrong, does more
than change one effect: it moves every draw after it.

Slice 1 placed the `BeforeMove` and `Residual` handlers by hand. That works for
three statuses and does not scale.

## 1. Events

`EventId` is a closed enumeration of the Showdown event names the engine uses,
such as `BasePower`, `ModifyAtk`, `ModifyDamage`, `Residual`, `SwitchIn`,
`Start`, `End`, `DamagingHit`, `BeforeMove` and `TryHit`. An event is added only
when a whitelisted mechanic needs it, like a rule kind.

Each event has a static description, taken from `sim/battle.ts`:

- **Sort kind.**
  - `SpeedSort`: shuffles ties and draws. This is the default.
  - `LeftToRight`: `Invulnerability`, `TryHit`, `DamagingHit` and
    `EntryHazard` use `compareLeftToRightOrder` and never draw (797-803).
  - `Redirect`: `priorityEvent` (`fastExit`) uses `compareRedirectOrder`, a
    stable sort that never draws.
- **Prefixed handlers.** Whether `onAlly`, `onFoe`, `onAny` and `onSource`
  handlers take part. They don't for `BeforeTurn`, `Update`, `Weather`,
  `WeatherChange` and `TerrainChange` (1055).
- **Relay type.** The type of the value threaded through the handlers (see
  section 4).

## 2. Effects and their metadata

An effect is a kind plus an integer id:

```haskell
data EffectKind = EStatus | EVolatile | EAbility | EItem | ESideCond | ESlotCond
                | EWeather | ETerrain | EPseudoWeather | EMove
data EffectKey = EffectKey !EffectKind !Int
```

The static table is in the `Dex` and is built when it loads. For each effect,
each `(Prefix, EventId)` it handles maps to:

```haskell
data HandlerSpec = HandlerSpec
  { hsOrder    :: !Int    -- on<Event>Order, or maxBound when absent ("|| 4294967296")
  , hsPriority :: !Int    -- on<Event>Priority, default 0
  , hsSubOrder :: !Int    -- on<Event>SubOrder, else the effectTypeOrder fallback (973-1011)
  , hsBody     :: !Body
  }
data Prefix = POwn | PAlly | PFoe | PSource | PAny
```

- **Where the metadata comes from.** `Order`, `Priority` and `SubOrder` come
  from the exported `data/gen9/*.json`, which already carries them (for
  example `onResidualOrder: 5` on Leftovers and `onModifyAtkPriority: 1` on
  Choice Band). Only the bodies are written by hand.
- **Which handlers an effect has.** Also from the export (`handlers`). A
  constant-valued handler like Lagging Tail's `onFractionalPriority: -0.1`
  becomes a constant body.
- **Support rule.** An effect is supported only when every handler the export
  lists for it has a body. This is the same total, conservative rule moves
  follow.

## 3. Bodies: data rules or named handlers

```haskell
data Body = BRule !HandlerRule     -- interpreted; plain data
          | BNative !NativeId      -- a named Haskell function, chosen from a closed enumeration
          | BConst !Relay          -- a constant (Lagging Tail)
```

`NativeId` is a closed enumeration, and its functions live in an engine table.
The state never holds a function.

- **The rule vocabulary for handlers** covers the patterns most whitelist
  usage depends on:
  - Modifiers. `chainModify n d` of a stat, base power or damage, under a
    condition:
    - move type, category or flag;
    - user or target status;
    - holder HP at or below a fraction;
    - super-effective;
    - holder is the user or the target.

    Examples: type-boosting items, Choice Band and Specs, Life Orb's damage,
    Expert Belt, the pinch abilities, Technician, Huge Power, Assault Vest's
    SpD.
  - Residual heal or damage by a fraction of max HP, with a type condition
    (Leftovers, Black Sludge).
  - Damage to an attacker that makes contact (Rocky Helmet).
  - Inflicting a status on the holder (the status orbs).
  - Setting weather or terrain on start, which runs the field's own rules.
- **Choosing between a rule and a native handler.** A body is a rule when the
  existing vocabulary expresses Showdown's handler exactly. A new rule kind is
  added only when at least three whitelisted effects need it. Anything else is
  a native handler. The count of native handlers is the measure of whether the
  vocabulary works (architecture decision 6). This criterion is what
  implementers follow without asking.

## 4. The dispatcher

```haskell
runEvent    :: EventId -> Target -> Maybe Actor -> SourceEffect -> Relay -> Eng m Relay
singleEvent :: EventId -> EffectKey -> Holder -> ... -> Eng m Relay
fieldEvent  :: EventId -> Eng m ()          -- Residual, SwitchIn
eachEvent   :: EventId -> Eng m ()          -- Update
```

Each mirrors its Showdown function step by step:

1. **Collect** in `findEventHandlers` order (1049-1116).
   - The target's own handlers come first: status, then volatiles in
     insertion order, then ability, item, species and slot conditions (1111).
     JavaScript objects keep insertion order, so the state must keep volatiles
     and side conditions in the order they were added.
   - Then ally and foe prefixed handlers, the source's `onSource`, the side,
     the field, and the format.
   - An inactive target with no active source contributes nothing (1070).
   - `runEvent` with `onEffect` puts the source effect's own callback first
     (787-795). A move's callbacks run this way.
2. **Keys**, as `resolvePriority` sets them (957-1032):
   - order, priority and subOrder from the spec;
   - speed is the holder's `speed`, and 0 for side and field holders;
   - `effectOrder` only for `SwitchIn` and `RedirectTarget`;
   - for `SwitchIn`, the fractional speed-order adjustment (see section 6).
3. **Sort** by the event's sort kind. Under `SpeedSort` the selection sort
   draws n-1 times for each tie run of length n, and never for fewer than two
   handlers.
4. **Run.** The gates are checked when a handler runs, not when it is
   collected:
   - a status that is no longer the holder's;
   - `ignoringAbility` (Neutralizing Gas, Gastro Acid);
   - `ignoringItem` (Klutz, Embargo, Magic Room);
   - Mold Breaker suppression;
   - Air Lock.

   The relay value is threaded through. A falsy return stops the event. For
   an integer relay, the accumulated modifier is applied at the end (919-922).

`Relay` is a small closed sum: `RInt !Int | RBool !Bool | RNone`, plus
constructors that later events need, such as a type or a move id. Bodies
return `Continue | Replace Relay | Stop`.

**Performance.** Collecting from at most about 20 holders, each a table index,
is cheap. If benchmarks show it matters, a per-Pokémon bitmask of the events
its effects handle can skip whole holders later. That would change no draw.
(Built in the speed pass: each Pokémon, side and the field stores that mask,
and `Engine.Heard.eventHeard` reads it.)

## 5. Modifier arithmetic

Modifiers are integers in units of 1/4096, as Showdown computes them
(2321-2356):

- `chain a b = (a * b + 2048) shiftR 12`
- `chainModify (n, d)`: the next factor is `trunc(n * 4096 / d)`
- `modify v m = trunc((trunc(v * m) + 2047) / 4096)`
- `finalModify` applies the accumulated modifier, then resets it to 1.

Rules write their fractions as integer pairs, for example 1.3 as (13, 10). A
hedgehog property checks the integer versions against the JavaScript
expressions. This resolves the latent "modifiers applied singly" difference.

## 6. Priority and speed keys

Keys are scaled integers, so the arithmetic stays exact:

- **Priority × 10.** Fractional priority is ±0.1 (Quick Claw, Custap Berry,
  Lagging Tail, Stall, Mycelium Might; `battle-queue.ts` 249,
  `battle.ts` ~2701).
- **Speed × 2.** At switch-in, `speed -= speedOrder.indexOf(pos) / 2` in
  singles (1027-1030).
- **`bSpeedOrder` joins the state.** It is set in `runSwitch` (Showdown
  `battle-actions.ts` 236).

This resolves the latent "switch-in speed order computed and discarded" and
"integer priority" differences.

## 7. State additions

All plain strict data:

- **Per Pokémon:**
  - an ability id and an `EffectState`;
  - an item id and an `EffectState`;
  - the existing status, plus a status `EffectState`;
  - volatiles as a small ordered vector of `(id, EffectState)`;
  - `lastItem` and `usedItemThisTurn`.
- **Per side:** side conditions as an ordered vector of `(id, EffectState)`,
  and slot conditions.
- **Field:** weather, terrain and pseudo-weathers, each with its state.
- **Battle:** `bEffectOrder`, the counter of `initEffectState` (3381-3392).
  Ability and item states created at switch-in take a value from it, because
  `isActive` is already set (`battle-actions.ts` 155, 185-186).

```haskell
data EffectState = EffectState
  { esOrder    :: !Int   -- effectOrder
  , esDuration :: !Int   -- 0 = none
  , esA, esB   :: !Int   -- effect-specific slots (layers, counter, stage, chosen stat, locked move, ...)
  }
```

One generic record with named accessors per effect keeps the state flat,
comparable and hashable. This was chosen over a sum type with one constructor
per effect, which would be more typed but would grow with every effect.
`monFlinch` and `monStatusStage` from slice 1 fold into this record.

## 8. What moves onto the dispatcher

- **Slice 1's hand-placed handlers.** Statuses become conditions with
  `BeforeMove`, `Residual`, `ModifySpe`, `SwitchIn` and damage handlers. Flinch
  becomes a volatile. The `fieldEvent` and `beforeMove` code in `Turn.hs`
  becomes generic calls.
- **Moves' own callbacks** (`onTry`, `onHit`, `onAfterHit`,
  `basePowerCallback`, `onModifyMove`, `condition.*`) become handlers of the
  `EMove` effect, run with `onEffect`. The `MoveRule` pipeline slots stay as
  they are.

## 9. Testing

- `engine-pool` also prints abilities and items. The slice generator draws
  them from the pool, where today every set has "No Ability" and no item.
- The parity pool check extends to abilities and items, with the same subset
  and union rule.
- The parity test compares the new state fields (ability, item, volatiles,
  side conditions, field). It stops checking that they hold defaults.
- Format rules that act during battle, such as gen9ou's Sleep Clause Mod and
  the endless battle clause, become live once their triggers exist. The
  generator does not validate sets, so legality is not in question, only
  battle-time rules.

## Proposed first slice (slice 2)

1. **2a, the dispatcher with no change in behaviour.** Build the dispatcher,
   then port slice 1's statuses and flinch onto it, plus the scaled priority
   and speed keys and `bSpeedOrder`. Parity must stay at 1400/1400 with no
   re-recording. That makes it a strong check of the dispatcher itself.
   `bEffectOrder` waits for the field-state slice. Before entry hazards no
   trace can observe it, and untested ordering code is worse than none.
2. **2b, the first data rules.** Add the modifier and residual items and
   abilities that need no field state: the type-boosting items, Life Orb,
   Expert Belt, Leftovers, Black Sludge, Rocky Helmet, the status orbs,
   Assault Vest, the pinch abilities, Technician and Huge Power. Record new
   traces with abilities and items.

   As built, 2b also covers these:
   - Wise Glasses, Pure Power, Swarm, Filter, Solid Rock and Prism Armor;
   - the six type items that are off the whitelist.

   Those that are off the whitelist reuse existing rules and natives and
   count toward no rule kind. The rule-bar table is in
   `src/Engine/Effects.hs`.
3. **Then the field-state slice** (weather, terrain, hazards, screens), which
   makes `effectOrder` live for hazards. Choice items wait for the choice-lock
   volatile, and Heavy-Duty Boots waits for hazards. See "Field state (slice
   3)" below.

## Field state (slice 3)

Decided 2026-11-25. In scope: weather, terrain, entry hazards, screens,
Tailwind and Trick Room. Removing hazards needs moves' own handler code
(`onAfterHit`, `onHit`), which comes in the next slice. That slice also takes
Aurora Veil (its move has an `onTry`), the screen breakers, and the moves that
depend on weather through `onModifyMove`.

Line numbers are in the pinned `local/showdown/sim/`.

### Holders and their sort keys

`resolvePriority` (battle.ts 957-1018) gives each holder its keys as follows:

| Holder | State | `effectOrder` (initEffectState, 3381-3392) | subOrder fallback | Speed |
|---|---|---|---|---|
| Side condition | `side.sideConditions[id]`, created with `target: side` (side.ts 428) | taken from the counter | 4 | 0, or the custom holder's speed |
| Weather | `field.weatherState`, no target (field.ts 70) | 0 | 5 (effect type Weather) | 0, or the custom holder's |
| Terrain | `field.terrainState`, no target (field.ts 141) | 0 | **0**: Terrain is not in the table | 0, or the custom holder's |
| Pseudo-weather | `field.pseudoWeather[id]`, no target (field.ts 200) | 0 | **2** while the state has no target, **5** once it has one (see below) | 0, or the custom holder's |

- **Custom holder.** `fieldEvent` collects side and field handlers a second
  time for each active Pokémon with that Pokémon as `customHolder`, with
  `on<Event>`, no duration key and no `end` (battle.ts 506-508). Those
  handlers sort at the Pokémon's speed, including the `SwitchIn` adjustment.
  That is how hazards run: gen 9 has no `EntryHazard` event (battle-actions.ts
  195), so each hazard is a side condition with `onSwitchIn`.
- **Owned callbacks.** `fieldEvent` also collects the holders' own
  `onSide<Event>` and `onField<Event>` callbacks, with the duration key for
  `Residual` and with `end` (battle.ts 495-498). That is where durations count
  down.
- **Through `runEvent`.** `findEventHandlers` collects side handlers as `on`,
  `onFoe` and `onAny` for the target's own side and the others, then field
  handlers as `on` (battle.ts 1083-1108), all at speed 0.

### A field state gains a target

`runEvent` sets `this.effectState.target = effectHolder` on every callback it
runs (battle.ts 908-909). For a field state the holder is the Field. So after
a weather's, terrain's or pseudo-weather's first callback through `runEvent`,
its state has a Field target, and that changes two things:

- **Sort key.** A pseudo-weather's subOrder fallback becomes 5 (resolvePriority
  995-998). Weather (always 5) and terrain (always 0) are not affected.
- **In-place check.** `fieldEvent` starts checking that the state is still in
  place before running its handler (battle.ts 548-561). Until then, no check is
  made.

Side conditions are unaffected, because their `runEvent` holder is the side,
which is already their target.

The state therefore needs one more bit per field state: whether it has a
target yet. Slice 3's only pseudo-weather, Trick Room, has no `runEvent`
handler, so the sort-key half cannot happen in slice 3. Weather and terrain do
have `runEvent` handlers (Sandstorm's `onModifySpD`, Snowscape's
`onModifyDef`, `WeatherModifyDamage`, the terrains' `onBasePower`, `onSetStatus`
and `onTryHit`). Phases 3c and 3d model the bit: it is set where `runEvent`
would set it, and it gates the in-place check.

**The bit is implemented but unverified.** No slice 3 trace changes when the
engine never sets it. The in-place check can only differ when a weather or
terrain state is replaced while one of its handlers is still queued in the
same `fieldEvent`. No weather or terrain has a `SwitchIn` handler, and nothing
supported sets weather or terrain during `Residual`. A slice that adds either
(a weather or terrain set at end of turn, a field state with a `SwitchIn`
handler) or a pseudo-weather with a `runEvent` handler, which makes the
sort-key half live, must record a case for it.

### Handler argument names

A handler's parameters are named for its own effect, not for the event.
`runEvent(eventid, target, source, ...)` calls each handler as
`(relayVar, target, source, effect)`. `modifyDamage` runs
`runEvent('ModifyDamage', attacker, defender, move, damage)`, so in a screen's
`onAnyModifyDamage(damage, source, target, move)` the parameter called `source`
is the attacker (the event's target), and `target` is the defender (the
event's source). Native handlers map them by position, as Showdown does, not
by name.

### Priority events stop at the first value

`priorityEvent` is `runEvent` with `fastExit` (battle.ts 950-953, 798,
921): the first handler that returns anything other than `undefined` ends the
event, and its value is the result. `WeatherModifyDamage`
(battle-actions.ts 1804) is one. A handler on a priority event therefore
returns a value only when it means to stop the event; `chainModify` returns
`undefined`, so the weathers' damage modifiers all run.

### Effect order

`bEffectOrder` joins the battle state. It increments exactly where
`initEffectState` increments its counter: for a state with an id and a
target, when the target is not a Pokémon or is an active one. That covers:

- side conditions;
- statuses (pokemon.ts 1754);
- volatiles (2021);
- ability and item states at switch-in (battle-actions.ts 185-186) and on
  `setAbility` and `setItem`.

Every site counts, even where only side conditions can observe the value
today (hazards on one side), so later uses such as Lightning Rod's
`RedirectTarget` inherit a correct counter.

### State

These follow section 7:

- **Per side:** an ordered vector of `(condition id, EffectState)` in
  insertion order. Layers go in `esA`.
- **Per field:** the weather id and its state, the terrain id and its state,
  and an ordered vector of pseudo-weathers.
- **Ids** index one table of field conditions, loaded from two sources:
  `conditions.json` (the weathers) and the `condition` blocks of moves that
  carry `sideCondition`, `terrain` or `pseudoWeather`. The handler lists and
  their metadata come from the export.

The parity test compares everything the trace records:
- `field.weather`, `weatherDuration`, `terrain`, `terrainDuration` and
  `pseudoWeather` (duration);
- each side's `sideConditions` (duration and layers).

It stops requiring them to be empty. Slot conditions are not recorded by the
trace format and are out of scope.

### Moves

- **Pipeline keys.** `sideCondition`, `weather`, `terrain` and
  `pseudoWeather` become `MoveRule` fields. They are applied in `moveHit` at
  battle-actions.ts ~1300-1320.
- **Side and field targets.** Moves with target `foeSide`, `allySide` or
  `all` take `tryMoveHit` (battle-actions.ts 573, 883-919): `Try`,
  `PrepareHit`, `TryHitSide` or `TryHitField`, then `moveHit`, with no
  accuracy or crit draw.
- **Condition handlers.** A move's `condition.*` handlers belong to the
  condition, not to the move. The move is supported when the condition is
  supported, meaning every listed handler has a body. Its other handlers
  (`onTry`, `onHit`, ...) still reject it.

### Phases

Each phase passes the full parity run before the next begins, and records
the traces that make its mechanics happen.

1. **3a: holders, effect order, hazards.**
   - the state, the condition table, collection and keys as above;
   - the move keys and the side-target path;
   - Stealth Rock, Spikes, Toxic Spikes, Sticky Web, Heavy-Duty Boots and
     Toxic Debris.
2. **3b: durations.**
   - Reflect, Light Screen, Light Clay, Tailwind and Trick Room: side and field
     residual countdown, `SideEnd` and `FieldEnd`, `durationCallback`, `onAny`;
   - Trick Room's speed in `getActionSpeed`.
3. **3c: weather.**
   - Sun, rain, sand and snow;
   - the setter moves, and the setter abilities, by running an ability's or
     item's `onStart` as its `SwitchIn` handler (getCallback 1025-1036);
   - the rocks, the `Weather` event and its chip damage, `WeatherModifyDamage`,
     the sand SpD and snow Def boosts, and the weather immunities;
   - Swift Swim, Chlorophyll, Sand Rush and Hydration.
4. **3d: terrain.**
   - The four terrains, their setter moves, the surge abilities and Terrain
     Extender;
   - grounding, the status and volatile blocks, Psychic Terrain's `TryHit`,
     Grassy Terrain's heal and base power;
   - Overcoat and Leaf Guard, which need the `TryHit`, `SetStatus` and
     `TryAddVolatile` event points that the terrains add.
   - Unverified until a source exists: Electric Terrain's sleep block and the
     yawn and confusion blocks are implemented, but no accepted move sets sleep,
     yawn or confusion, so no trace reaches them. A slice that accepts one
     must record it against these terrains.
5. **3e: weather- and terrain-driven boosts.**
   - Protosynthesis, Quark Drive, Booster Energy and the seeds;
   - `WeatherChange` and `TerrainChange`, `End`, and item use.

## A move's own handlers (slice 4)

Until slice 4 the rule translation rejects any move whose export lists handler
code, except a move's `condition.*` handlers when the move defines the field
condition. Slice 4 lets a move's own handlers in, on the same terms as an
ability's or item's: the move is an effect, its handlers have bodies in
`src/Engine/Effects.hs`, and a move is accepted only when every handler the
export lists for it has a body and every other key is translated.

### How Showdown calls them

There are three forms, and each call site is mirrored exactly.

- **`singleEvent` on the move.** Most of a move's handlers are called this
  way, with the move as the effect and no sort:
  - in useMove: `ModifyType` and `ModifyMove` (battle-actions.ts 494-495,
    each followed by its `runEvent` at 497-498; 459-467 are the Z-Move and Max
    Move paths), `TryMove` (554), `MoveFail` (595), `AfterMoveSecondarySelf`
    (606), `AfterMoveSecondary` (878) and `AfterMove` (368);
  - in the hit steps: `Try` and `PrepareHit` (656-657, 889-890),
    `TryImmunity` (739), `TryHit`, `TryHitSide` and `TryHitField`
    (1101-1105), `Hit`, `HitSide` and `HitField` (1328-1338), and `AfterHit`
    (1186). The move's own `TryHit` is not paired with the `runEvent` of the
    same name. `runEvent('TryHit')` is step 1 of trySpreadMoveHit (709),
    before accuracy. The move's `singleEvent('TryHit')` runs at the start of
    each `spreadMoveHit`, after accuracy and once per hit;
  - elsewhere: `Effectiveness` (pokemon.ts 2237), inside the type-effectiveness
    calculation, and `ModifyPriority` (battle.ts 2699), where an action's
    priority is computed.

  Most of these are followed by a `runEvent` of the same name for the other
  effects. A `singleEvent` has no sort and draws only if its body does, so a
  site with no supported move handler can be added when the first one needs
  it.
- **`runEvent` with `onEffect`.** `BasePower` (battle-actions.ts 1708),
  `ModifyTarget` (480) and `Damage` (battle.ts 2138) pass `onEffect`. The
  effect's own `on<Event>` callback is added to the collected handlers
  (battle.ts 785-795), and then the whole list is sorted as usual. Its sort
  keys come from resolvePriority:
  - order, priority and subOrder from the move's own
    `on<Event>Order`, `on<Event>Priority` and `on<Event>SubOrder`;
  - a subOrder fallback of 0, since `Move` is not in effectTypeOrder;
  - the speed of the event target, which is its effect holder;
  - effectOrder 0, because `initEffectState({})` has no id and does not
    advance the counter (battle.ts 3381-3391);
  - no `end`.

  For every supported effect the move's handler sorts strictly last. It has
  priority 0 and no order, and every other supported `BasePower` handler has
  an explicit order or a positive priority, so it ties with nothing. The
  property `moveBasePowerSortsLast` checks this. A future effect that breaks
  it makes the sort keys above observable.
- **Direct calls.** `basePowerCallback` (battle-actions.ts 1676),
  `damageCallback` (1665) and `beforeMoveCallback` (329) are plain function
  calls, outside the event system. They parse as `(POwn, Ev...Callback)`
  handlers, as `durationCallback` does, and run at their call site. A
  `damageCallback` returns from getDamage before the crit roll, `BasePower`,
  the random factor and every modifier, so Ruination and Super Fang make no
  draw in getDamage.

### The move in use

Showdown's handlers mutate an `ActiveMove`, a copy made when the move is used,
and later steps read the copy: `move.type`, `move.accuracy`,
`move.basePower`, `move.category`, `move.target` and others. The engine makes
the same copy: a per-use `MoveData` value created when the move is used,
changed only by the handlers Showdown lets change it, and read by every later
step of that use instead of the Dex's. It is never stored in `Battle`, since it
does not survive a decision point, so the state layout is unchanged.

### Data

Low Kick, Grass Knot and Heavy Slam read weights. `species.json` already
exports `weighthg`, so the Dex loads it. `getWeight` is
`max(1, runEvent('ModifyWeight', weighthg))` (pokemon.ts 706-709).

A Pokémon's types are computed when read, as `getTypes` does (pokemon.ts
2160-2168): the Tera type if terastallized, else the `Type` event over the
stored types, then Normal if none are left, then any added type. Every type
read in the engine (STAB, effectiveness, immunity, grounding, `hasType`) goes
through one function, `Engine.Damage.monTypes`, and the stored types are never
rewritten by an effect that only changes the reported types (Roost). The
recorder snapshots `getTypes()`, so the parity test compares `monTypes`.

Bodies that read per-turn history (Payback's `newlySwitched` and
`queue.willMove`, `hurtThisTurn`, `lastDamage`, `attackedBy`) need state the
engine does not hold, and wait for a phase that adds it.

### Phases

1. **4a: the mechanism, and the moves it unlocks on its own.**
   - Base-power callbacks: Low Kick, Grass Knot, Heavy Slam, Hex, Stored
     Power, Acrobatics and Rising Voltage.
   - `onBasePower`: Facade, Psyblade, Expanding Force, Misty Explosion and
     Fickle Beam (its `randomChance` is a draw inside `BasePower`).
   - Accuracy and type: Hurricane, Thunder, Blizzard and Bleakwind Storm
     (accuracy by weather), Weather Ball, Terrain Pulse and Ivy Cudgel (type
     changes), and Freeze-Dry (`Effectiveness`).
   - Grassy Glide (`ModifyPriority`) and Ruination (`damageCallback`).
2. **4b: healing and the stat overrides.** Moonlight, Synthesis, Morning Sun,
   Strength Sap, Pain Split and Roost (its type-changing volatile); Body
   Press, Psyshock, Foul Play, Sacred Sword, Scale Shot and level-based
   damage.
3. **4c: removing and moving field state.** Rapid Spin, Mortal Spin, Ice
   Spinner, Defog, Court Change, Haze, Ceaseless Edge and Stone Axe; Aurora
   Veil; the screen breakers.
   Found while building it:
   - `AfterHit` (battle-actions.ts 1184-1186) runs per hit, after
     `DamagingHit`, only while the user has HP: a Rocky Helmet or Rough Skin
     that has just brought it to 0 stops Rapid Spin's hazard removal.
   - `secondary: {}` (Ceaseless Edge, Stone Axe) is a secondary with no
     effect: it still draws `random(100)` (battle-actions.ts 1403).
   - `side.addSideCondition` with no source takes `battle.event.target`
     (side.ts 418), so a hazard set by an attack has the defender as source.
   - Court Change moves the state objects (data/moves.ts 3070-3093). A side's
     effect orders stay increasing only while every side condition the engine
     has is in its list; a side condition outside the list (none today) would
     stay behind, ahead of arrivals of lower order, and the playout invariant
     would need revisiting.
4. **4d: Knock Off and item removal** (`takeItem`, the `TakeItem` event, which
   makes Booster Energy's and Unburden's `onTakeItem` reachable).
   Found while building it:
   - `singleEvent('TakeItem', item, ...)` in Trick, Switcheroo and Thief
     passes the Pokémon that would receive the item as the handler's
     `source`, so Booster Energy also refuses a Paradox receiver.
   - A failed Trick or Thief restores only the item id
     (`target.item = yourItem.id`): the restored item's state stays cleared.
   - The `Paradox` tag comes from Showdown's species `tags`. In the pinned
     version Gouging Fire, Raging Bolt, Iron Boulder and Iron Crown have no
     tag, so Booster Energy can be taken from them and given to them.
   - The order of Trick's two takes and two sets changes only effect-order
     values that no trace observes; the property `itemMoves` checks it.

Each phase is its own PR, stacked on the one before.

## Terastallization (slice 5)

Designed 2026-11-26 from Showdown 0.11.11. gen9ou allows Terastallization
(its Standard ruleset has no Terastal Clause) and bans Tera Blast, so no
Stellar-type move can appear.

### The choice and the action

- The choice is `MoveTera n` (`move n terastallize`, side.ts 1268-1287). It is
  legal when the active Pokémon's `canTerastallize` is set: its Tera type,
  until any member of its side terastallizes (battle-actions.ts 1982-1988,
  2004-2006). The state keeps that as `sTeraUsed`, not per Pokémon. No gen9ou
  Pokémon holds a Z-crystal or can Mega Evolve, the other two null cases.
- `legalChoices` lists each move's Tera variant right after the move, as
  record.js does (`move 1`, `move 1 terastallize`, `move 2`, ...). A Pokémon
  locked into a move has none, and that includes Struggle: with no usable
  move the request sets `lockedMove = 'struggle'` (pokemon.ts 1124-1126), and
  `canTerastallize` is written only without a locked move (1158-1168).
- The move action brings a `KTerastallize` action, queued before it only
  when the Pokémon is not already terastallized (battle-queue.ts 230-236), at
  order 106 (battle-queue.ts 188): after switches, before every move whatever
  its priority. Two Tera actions sort by speed, and a tie draws.
- `terastallize()` (battle-actions.ts 1990-2026) draws nothing. It sets
  `terastallized`, clears the side's `canTerastallize`, and runs
  `AfterTerastallization`. Then the shared action tail runs, as after every
  action (its `Update` and faint checks).
- A fainted Pokémon loses `terastallized` (battle.ts 2617). A switch keeps it.

### What terastallized changes

- `getTypes` returns `[teraType]` before the `Type` event (pokemon.ts
  2161-2163), so Roost's type change no longer applies. Every type read goes
  through `monTypes` already (slice 4b), so effectiveness, immunities,
  grounding, hazards and status immunities follow.
- STAB (battle-actions.ts 1820-1850) reads both: the current types
  (`hasType`) and the types before Terastallization (`getTypes(false, true)`,
  the stored types with the `Type` event). A Tera type that is also an
  original type gives 2x. `ModifySTAB` runs after (Adaptability, LATENT if
  not supported).
- The 60 base-power floor (battle-actions.ts 1717-1726): a terastallized
  user's move of its Tera type with base power under 60, priority 0 or less,
  not multi-hit and not variable-power, is raised to 60.
- Roost's volatile fails on a terastallized Pokémon (data/moves.ts
  15449-15453). Setting or adding a type also fails (pokemon.ts 2140-2155);
  no supported move does either.
- Ogerpon's Tera changes its forme (battle-actions.ts 2010-2014): Ogerpon
  becomes Ogerpon-Teal-Tera, whose ability is Embody Aspect (Teal). An
  Ogerpon whose Tera type is not Fire, Grass, Rock or Water does not
  terastallize at all; the choice is accepted and nothing happens
  (1991-1995). Morpeko's and Terapagos's branches need forme changes that
  are not supported; base Terapagos terastallizes like any other Pokémon.
  The forme change is a permanent `formeChange` (pokemon.ts 1449-1518): the
  species becomes Ogerpon-Teal-Tera, `setAbility` runs (the old ability's
  `End`, a fresh state, Embody Aspect's `Start`) unless the current ability
  is `cantsuppress` (no supported ability is, so that branch is LATENT), and
  `baseAbility` becomes Embody Aspect either way. A
  fainting Ogerpon reverts to its set's species and ability (battle.ts
  2607-2611). The state keeps `monBaseAbility` and `monSetAbility` for this.

### The trace contract

- A trace recorded with Tera choices offered carries `tera: true`. Without
  it, the parity test compares the recorded legal lists with the engine's
  minus its `MoveTera` choices: the policy was never offered them, though
  Showdown allowed them.
- Every Pokémon's `teraType` and `terastallized` are compared at every
  decision point, in every trace.
- record.js takes an optional `teraChance`: the policy picks among the other
  choices, then takes a move's Tera variant with that probability, so Tera
  happens at varied turns. Without it, scenarios behave exactly as before.

### Phases

1. **5a: Terastallization without Stellar.** Everything above. A team whose
   Tera type is Stellar is rejected at `parseTeam`, as an unsupported input,
   until 5b.
2. **5b: Stellar.** `getTypes` keeps the original types; STAB is 2x for an
   original type and 1.2x (4915/4096) for any other, once per type
   (`stellarBoostedTypes`, kept as `monStellarBoosted`); the 60 floor
   applies to any type not yet boosted. A Stellar-type move against a
   terastallized target (typeMod 1) cannot occur in gen9ou.
   Found while building it:
   - `stellarBoostedTypes` is never cleared: only the constructor sets it
     (pokemon.ts 504), so a switch, a faint and a forme change keep it.
   - `move.stellarBoosted` lives on the move in use, so every hit of a
     multi-hit move keeps the boost. The engine carries it on the per-use
     `MoveData` copy (`mvStellarBoosted`), not in the battle state.
   - Struggle's type `???` is never boosted (the STAB block skips it), so a
     Stellar Pokémon's Struggle always gets the 60 floor.

## Mid-turn switching (slice 6)

Designed 2026-11-26 from Showdown 0.11.11. Baton Pass and Shed Tail are
banned in gen9ou, and Pursuit is a Past move.

### What already works

A request in the middle of a turn needs no new structure. `turnLoop` stops
when an action's tail makes a request and keeps the rest of the queue in
`bQueue`. `commitChoices` sorts only the new choices and puts them before the
saved queue, as Showdown does ("the rest of the turn is saved (and not
re-sorted)", battle.ts commitChoices). A switch chosen at a switch request is
an `instaswitch` (order 3), so it and the `runSwitch` it queues (101) run
before the rest of the turn. record.js and the parity test already handle a
decision point whose turn has not advanced and whose request is `switch`.
What is missing is anything that sets the switch flag from a move.

### Self-switch (6a)

- `selfSwitch: true` becomes a rule field. It has 6 whitelisted users:
  U-turn, Flip Turn, Volt Switch, Teleport, Parting Shot and Chilly Reception.
- `runMoveEffects` (battle-actions.ts 1349-1353) counts the move as having
  done something when the side can switch. At the end of the hits
  (1369-1372), if the move did anything, the user has HP and its side can
  switch, the flag is set. So a user that a Rocky Helmet or Rough Skin has
  just fainted never switches, and a move that fails (Volt Switch into a
  Ground type) sets nothing. Strictly, the flag is set before Rocky Helmet's
  `DamagingHit`, and the faint clears it (`faint()` sets `switchFlag =
  false`, pokemon.ts 1607); the outcome is the same.
- `switchFlag` holds the move id after a self-switch and `true` after a
  faint or an item. Eject Button, Eject Pack and Emergency Exit test
  `=== true`, so the state's flag tells the two apart (`SwitchFlag`).
- Every switch-out runs `runEvent('SwitchOut')` (battle-actions.ts 100). No
  supported effect listens until Regenerator and Natural Cure (6c), but the
  event point goes in now.
- When the flag turns into a request, the action tail runs
  `runPursuitActivation` for each flagged Pokémon with HP (battle.ts
  2954-2958): one `eachEvent('Update')`, which can draw, before the request.
  It sets `skipPursuit`, so the instaswitch's `switchIn` does not run it
  again. The engine derives this from the action kind: a plain switch runs
  it, an instaswitch whose outgoing Pokémon has HP does not. 6b's drags skip
  it too, and 6c's Eject Button and Emergency Exit must keep this true.
- The switched-out Pokémon's queued actions are cancelled
  (`queue.cancelAction`, battle-actions.ts 124-127).
- Own handler code:
  - Teleport's `onTry` fails it when the side cannot switch.
  - Parting Shot's `onHit` deletes `selfSwitch` from the move in use when
    neither drop happened (data/moves.ts 13182). That is a field of the
    per-use `MoveData` copy. With no switch target it still succeeds: an
    `onHit` that returns nothing gives `singleEvent` its relay value `true`
    (battle.ts 658), so the drops stay and the move does not fail.
  - Chilly Reception's `priorityChargeCallback` queues a
    `priorityChargeMove` action at order 107 (battle-queue.ts 189), which
    adds its volatile. The volatile's `onBeforeMove` only logs; its
    `duration: 1` lets the Residual remove it, so it is still in the state
    at a mid-turn switch request. That is a new action kind,
    `KPriorityChargeMove`.
- A fainted Pokémon in the active slot is not `isActive` (battle.ts 2615)
  but carries the faint's flag, so the invariants speak of the active slot.

### Forced switch (6b)

- `forceSwitch: true` becomes a rule field. It has 3 whitelisted users,
  Roar, Whirlwind and Dragon Tail (all priority -6), plus Circle Throw,
  which the dex has and the engine will accept with them.
- The flag is Showdown's `forceSwitchFlag`, a Bool of its own beside
  `switchFlag` (`monForceSwitchFlag`). Red Card (6c) sets it on the attacker,
  and Life Orb reads it there (items.ts 3432); Eject
  Button and Emergency Exit read it.
- In `runMoveEffects` (battle-actions.ts 1319-1322) a forceSwitch move did
  something only if the target's side can switch, so Roar or Whirlwind with
  no switch target fails.
- Step 6 of `spreadMoveHit` (1165), after the self drops and secondaries,
  is `forceSwitch` (1413-1428): for each target with HP, if the user has HP
  and the target's side can switch, `runEvent('DragOut', target, source,
  move)`. A truthy result sets the flag. `false` on a Status move fails it.
  No supported effect listens to `DragOut` (Suction Cups, Guard Dog and
  Ingrain are not supported), but the event point goes in.
- The action tail (battle.ts 2866-2873), after the residual branch and
  before faints are resolved: for each side in order, an active Pokémon with
  the flag is dragged out if it still has HP, and the flag is cleared either
  way.
- `dragIn` (battle-actions.ts 216-227):
  1. `getRandomSwitchable`: `possibleSwitches` (battle.ts 1589-1602) lists
     the benched Pokémon that are not fainted and not already queued to
     switch in, in roster order, and `sample` draws `random(n)` over it.
     The draw happens even when n is 1. With no candidate there is no draw
     and no drag.
  2. Only after the draw: no drag if the old active has no HP, then a
     second `runEvent('DragOut', oldActive)`, with no source or move.
  3. `switchIn(pokemon, pos, null, isDrag = true)`: it skips
     `runPursuitActivation` (no Update), and it runs `runSwitch` at once
     instead of queueing it (battle-actions.ts 208-212). That `runSwitch`
     also takes any `runSwitch` actions at the head of the queue.
- The dragged-out Pokémon's queued actions are cancelled, as for any
  switch-out, so a slower Roar user dragged out by a faster Roar loses its
  move.
- Found while building it:
  - The phazing step does not check `battle.ended`: a Dragon Tail user that a
    Rocky Helmet has just knocked out as its side's last Pokémon still drags
    the target in before the faint ends the battle.
  - The HP check inside `dragIn` is redundant, because the phazing step has
    just checked the same HP.
  - A drag never calls `insertChoice`, which is where a queued switch-in
    refreshes its cached speed (battle-queue.ts 385). The dragged-in Pokémon
    keeps its old cached speed for `runSwitch`'s speed sort.
  - Phazing before or after faint resolution, a flag set with no candidate,
    and not cancelling the dragged-out Pokémon's actions cannot be told
    apart by any 6b trace. The engine follows Showdown's code for each.

### Items and abilities (6c and 6d)

Emergency Exit and Wimp Out are not whitelisted. Eject Pack (0.008 of usage)
needs three event points the engine lacks (`AfterBoost`, the item's `Use`
and `AnyAfterMove`) and state of its own, so it is phase 6d. 6c uses only
the existing event points `SwitchOut`, `AfterMoveSecondary` and `DragOut`.

**6c: Regenerator (0.34), Natural Cure (0.03), Red Card (0.069), Eject
Button (0.036).**

- `SwitchOut` runs only for an unfainted outgoing Pokémon (`unfaintedActive`,
  battle-actions.ts 90-100), on every kind of switch: a choice, an
  instaswitch after a pivot or an item, and a drag. A faint is not a
  switch-out, so neither ability acts on one.
- Regenerator (abilities.ts 3834-3843): `pokemon.heal(baseMaxhp / 3)`. This
  is `Pokemon.heal` (pokemon.ts 1662-1672), not `battle.heal`: no `TryHeal`
  or `Heal` event. It truncates the amount and does nothing at full HP.
- Natural Cure (abilities.ts 2812-2890): `onSwitchOut` clears any status
  with `clearStatus()`. Follow `clearStatus` and `setStatus('')` for any
  `End` events they run. `onCheckShow` returns at once in singles
  (`side.active.length === 1`), and its `showCure` is log-only.
- `AfterMoveSecondary` runs after the hit loop (battle-actions.ts 1069), so
  the U-turn flag (1370) and the Dragon Tail flag (1165) are already set
  when these items look.
- Eject Button (items.ts 1692-1716), `onAfterMoveSecondary` at priority 2,
  on the holder (the target):
  - It needs a source other than the holder, the holder's HP, and a move
    that is not Status and not a future move. The source's HP is not
    checked.
  - It does nothing if the holder's side cannot switch, the holder has
    `forceSwitchFlag` (Dragon Tail on the same hit) or is being called
    back, or any active Pokémon has `switchFlag === true`. A U-turn's move-id
    flag does not block it.
  - It sets the holder's `switchFlag = true` (`SwitchForced`) and calls
    `useItem()`. On success it clears the source's `switchFlag`, so a
    U-turn into an Eject Button switches the holder, not the U-turn user.
    On failure it clears the holder's flag.
  - The flag then takes the 6a path: Pursuit activation, which can draw,
    then the switch request.
- Red Card (items.ts 5170-5188), `onAfterMoveSecondary` at default
  priority:
  - It needs a source other than the holder, both with HP, a move that is
    not Status, an active source whose side can switch, and neither
    Pokémon with `forceSwitchFlag`.
  - It calls `target.useItem(source)`, then `runEvent('DragOut', source,
    target, move)` on the attacker, and on a truthy result sets the
    attacker's `forceSwitchFlag`. 6b's phazing step drags it out.
  - Dragon Tail into Red Card keeps the card, because the holder is
    flagged.
- Combinations the traces must cover: U-turn into Eject Button, U-turn into
  Red Card (both flags at the tail), Dragon Tail into either item, a KO
  (no holder HP), no switch target on either side, and Regenerator and
  Natural Cure through each kind of switch.
- Found while building it:
  - Every switch-out clears both of the outgoing Pokémon's flags
    (`clearVolatile(includeSwitchFlags = true)`, pokemon.ts 1530,
    1558-1561). For U-turn into Red Card, the drag at the action tail
    clears the U-turn user's own flag, so no switch request follows.
  - Life Orb's recoil skips an attacker with `forceSwitchFlag` (items.ts
    3432), which Red Card now sets. A Life Orb attacker forced out by Red
    Card takes no recoil.
  - Natural Cure's `onCheckShow` is log-only in singles, and the engine
    drops that handler.
  - Natural Cure never meets sleep: no supported move causes it.
  - Not observable in any trace, with the code following Showdown anyway:
    Regenerator through `battle.heal` (nothing listens to `TryHeal`),
    `SwitchOut` on a fainted holder (every body gates on HP), Red Card's
    flag before `useItem` (`useItem` cannot fail for an active holder), and
    the two items' handler order (a holder has one item).

**6d: Eject Pack** (0.008 of usage; items.ts 1717-1769). It completes
step 3. It adds three event points at Showdown's positions, and no state
field.

- **New event points** (lead decision; nothing accepted listens to them
  yet, checked against data/gen9):
  - `AfterBoost`: `battle.boost` (battle.ts 2037-2100) runs
    `runEvent('AfterBoost', target, source, effect, boost)` after the
    per-stat loop. It runs whenever the boost gets past the early returns
    (no HP, not active, no foe Pokémon left), even if no stage changed.
    `boost` is the capped table (`getCappedBoost`, pokemon.ts 1231-1240,
    after `ChangeBoost`, before `TryBoost`), so a drop at -6 is 0 and not a
    drop. `ChangeBoost`, `TryBoost` and `AfterEachBoost` have no accepted
    listener and stay out.
  - `Use`: in `useItem` (pokemon.ts 1833-1871), `singleEvent('Use', item,
    itemState, this, source, sourceEffect)` after `item.boosts` and before
    the item and its state are cleared.
  - `AfterMove`: in `runMove` (battle-actions.ts 366-368), after
    `useMove`: `singleEvent('AfterMove', move, ...)` then
    `runEvent('AfterMove', pokemon, target, move)`. A move stopped before
    `useMove` (sleep, paralysis, flinch, the early returns at 309-341)
    does not reach it.
- **`boostMon`** becomes the full `battle.boost` and takes the dex, the
  source and the active move, so it can run `AfterBoost`. Its callers say
  what Showdown's `activeMove` is. Eject Pack reads only whether it is Parting
  Shot, which is true only while Parting Shot runs. A drag at the action
  tail runs before `clearActiveMove` (battle.ts 2863-2875), but Parting Shot
  is a Status move, so it never triggers a Red Card. Every switch-in after
  Parting Shot comes after that clear, or after `runPursuitActivation`'s
  (battle-actions.ts 65).
- **The `eject` flag** is `esA` of the holder's item state. `useItem`
  clears it with the state (`clearEffectState`), and the item's `onEnd`
  (on switch-out and faint) deletes it.
- **Handlers:**
  - `onAfterBoost` returns if `eject` is set or the active move is Parting
    Shot. Otherwise it sets `eject` on any negative capped stage.
  - `onAnySwitchIn` (priority -4), `onAnyAfterMove` and `onResidual`
    (order 29) each, if `eject` is set, call `useItem` on the holder and
    then delete `eject` whether or not the item was used.
  - `onUseItem` returns false if the holder's side cannot switch or any
    active Pokémon has `switchFlag === true`. So a second Eject Pack,
    triggered by the same move, is not used but loses its `eject`.
  - `onUse` sets the holder's `switchFlag = true` (`SwitchForced`).
  - `onAnyAfterMega` never fires in Gen 9.
- **Sources of a drop in the pool:**
  - self-drops (Close Combat, Draco Meteor, Overheat, Leaf Storm);
  - secondary drops on the foe (Moonblast and the like);
  - Sticky Web on switch-in (the item is used at once, by `onAnySwitchIn`
    in the same `SwitchIn` event);
  - Parting Shot (excepted);
  - Defog's evasion drop;
  - Strength Sap's attack drop.

  Intimidate is not accepted.
- Found while building it:
  - The capped table reaches Eject Pack as a relay value (`RBoosts`). The
    active move travels as the event's move argument, so the Parting Shot
    test needs no new context field.
  - `AfterMove` passes the chosen move, not the `ActiveMove` after
    `useMove`'s changes. No handler of it reads the difference.
  - `eject` never survives to a decision point: the `AfterMove` or
    `SwitchIn` of the same action uses or deletes it, so the item's
    `onResidual` never fires in a trace. Its entry still joins the
    `Residual` sort, and the parity test catches its removal through the
    tie draws.
  - A holder can use its pack and still end the step active and unflagged.
    In that case a Red Card drags it out, which clears both flags, and a
    later Roar drags it back in. A trace kind (`eback`) records it.
  - `onAnyAfterMega` is dropped: Gen 9 has no Mega Evolution.
  - The `-4` priority of `onAnySwitchIn` makes no observable difference in
    singles. Sticky Web still sorts first on the same Pokémon, and a second
    pack is refused either way.

## Volatile conditions (slice 7)

Roadmap step 4, designed 2026-11-27. Five phases are built in parallel,
each in its own worktree from `slice7-base`, then stacked in the order they
finished (7a, 7d, 7e, 7c, 7b) and followed by an integration phase, 7f. The whitelist decides the scope
(`data/usage/gen9ou.json`, 2026-10):

| Phase | Moves | Items | Usage weight |
|---|---|---|---|
| 7a | Protect, Spiky Shield, Baneful Bunker, Endure (and the `stall` condition) | | 0.251, 0.0018, 0.0094, 0.0157 |
| 7b | Substitute | | 0.196 |
| 7c | Encore, Taunt | | 0.276, 0.237 |
| 7d | Sucker Punch, Thunderclap | | 0.430, 0.181 |
| 7e | (Knock Off, Trick, Switcheroo and Thief against them) | Choice Band, Choice Specs, Choice Scarf | 0.184, 0.271, 0.274 |

Detect, King's Shield, Silk Trap, Burning Bulwark and Shed Tail are not on
the whitelist and stay rejected.

### Decisions shared by every phase

- **State.** A step-4 volatile is a `Volatile` entry like flinch and roost.
  Its data lives in the generic `EffectState`, with these meanings:

  | Volatile | `esDuration` | `esA` | `esB` |
  |---|---|---|---|
  | `stall` | 2 | `counter` | |
  | `protect`, `spikyshield`, `banefulbunker`, `endure` | 1 | | |
  | `substitute` | | the substitute's HP | |
  | `encore` | 3, or 4 | the encored move (a `Dex` move index) | |
  | `taunt` | 3, or 4 | | |
  | `choicelock` | | the locked move (a `Dex` move index) | |

  Two `Mon` fields may be added, by 7c only: `monLastMove :: !Int`
  (`pokemon.lastMove`, a `Dex` move index or -1 for null) and, if no
  equivalent exists, `monActiveTurns :: !Int` (`pokemon.activeTurns`). Any
  other change to the state is the lead's: report it with the Showdown code
  that needs it, and do not make it.
- **Queue.** `willAct` and `willMove` in `Engine.State` are
  `queue.willAct()` and `queue.willMove(pokemon)`. The running action has
  already left `bQueue`, as in Showdown. Use them and do not write others.
- **Events.** A phase may add an `EventId` and an event point only where
  Showdown runs that event, at the same call site in the same order, with a
  comment naming the file and function. Expected additions: `StallMove`
  (7a), `Damage` if it does not run yet (7a, Endure), `TryPrimaryHit` and
  `AfterSubDamage` (7b), `OverrideAction` (7c). Any other change to where
  sorts or draws happen goes to the lead first.
- **Bodies.** Every step-4 body is native (`BNative`) unless an existing
  rule kind already fits. No rule kind is added in step 4. One move-rule
  effect was added instead: `EOwnVolatile`, a move's top-level
  `volatileStatus` that names its own id, added in `runMoveEffects`. Roost's
  `ERoost` is the precedent. It has seven users (Protect, Spiky Shield,
  Baneful Bunker, Endure, Substitute, Encore and Taunt), well past the three a
  new kind needs, and it replaced the per-phase versions 7b and 7c first wrote.
- **The event mask.** After step 4, 59 of the mask's 64 bits are used. Step 5
  needs a wider mask (two words, or a bitset), and that is the lead's
  decision.
- **The escape hatch.** Substitute is the first one. Its `TryPrimaryHit`
  body and the `HIT_SUBSTITUTE` outcome in the hit path are hand-written
  and marked `-- ESCAPE HATCH: substitute`.
- **Flags.** The inert-flag list in `Rule.hs` has `protect`, `failencore`
  and `bypasssub`, each with a reason that names a mechanic not yet built.
  The phase that builds the mechanic makes the flag live and drops it from
  the inert list: `protect` in 7a, `bypasssub` in 7b and `failencore`
  in 7c.
- **Interactions.** Each phase must be exact against everything already on
  main, which its own pool supplies (U-turn, the forced switches, Knock Off,
  Trick, Rocky Helmet, Red Card, Eject Button, Eject Pack, Tera and so on).
  Interactions between two step-4 phases are 7f's. Where a phase can see
  one coming, it leaves a `-- LATENT(7x):` comment, with `7x` the other
  phase.
- **Parallel work.** Each phase keeps its additions to the shared lists (the
  `CondId`, `NativeId` and `EventId` enums, `moveBodies`, `itemBodies`, the
  native dispatch, the inert-flag list, the property and cover lists) in one
  block per list, headed `-- slice 7x`. It does not reorder or reformat
  existing code, and it writes its findings only in its own subsection
  below.
- **Traces.** Each phase has its own generator, `tools/oracle/gen-slice7x.js`
  in the shape of `gen-slice6.js`, and its own set, `local/traces/slice7x`,
  recorded from its own branch's `engine-pool`. Its teams are biased toward
  its mechanics, and every newly accepted move or item appears in some
  team. The sets of the other phases stay valid when they are stacked,
  because the engine only accepts more. 7f records one combined set from the
  stacked engine's pool.

### Showdown pointers (read the source; these are leads, not facts)

- **7a.** All four moves: priority 4, `stallingMove`; `onPrepareHit` is
  `!!this.queue.willAct() && this.runEvent('StallMove', pokemon)`; `onHit`
  adds `stall` (data/moves.ts: protect 13966, spikyshield 17539,
  banefulbunker 985, endure 4811).
  - `stall` (data/conditions.ts 443-466): `onStart` sets `counter = 3`;
    `onStallMove` is `randomChance(1, counter)`, removing itself on a
    failure; `onRestart` triples the counter to at most 729 and resets the
    duration to 2. There is no draw when the user moves last or has no
    `stall`.
  - The blocking volatile: `onTryHitPriority` 3, `checkMoveBypassesProtect`
    (sim/battle.ts 1314-1324), and the result `NOT_FAIL`. The contact
    punishments are Spiky Shield's `baseMaxhp / 8` and Baneful Bunker's
    poison, skipped with Protective Pads (battle.ts 1303).
  - Endure: `onDamage` at priority -10.
  - `hitStepBreakProtect` (battle-actions.ts 821-845) matters only if a
    protect-breaking move is in the pool.
- **7b.** data/moves.ts 18311-18401, battle-actions.ts `tryPrimaryHitEvent`
  and the `HIT_SUBSTITUTE` handling in `spreadMoveHit` (about 1118-1160).
  The items and abilities that test `volatiles['substitute']` are listed by
  grep at data/items.ts and data/abilities.ts. Resolve the LATENT comments
  at Dispatch.hs 1302, 2005 and 2017. Status moves without `bypasssub`
  fail against a substitute through `getDamage` returning undefined.
- **7c.** Encore (data/moves.ts 4730-4789): `onStart` fails without
  `lastMove` and in the other listed cases, and adds 1 to the duration if
  `!queue.willMove(target)`; `onOverrideAction` swaps in the encored move;
  residual order 16 with the 0-PP check; `onDisableMove`.
  - Taunt (18981-19010): +1 duration if `activeTurns && !willMove`;
    `onBeforeMovePriority` 5; residual order 15.
  - `lastMove` is set by `pokemon.moveUsed` (pokemon.ts 920-935) and
    cleared by `clearVolatile`.
  - `DisableMove` runs only at `endTurn` (battle.ts 1700-1712), which the
    engine already does (Turn.hs 188-189).
  - Check the LATENT at Turn.hs 528 (`BeforeMove` after the PP check).
- **7d.** `onTry` (data/moves.ts 18403 and 19504) reads
  `queue.willMove(target)`; the move fails if there is no move action, if
  that move is a status move other than Me First, or if the target has
  `mustrecharge`. If no recharge move is accepted, leave a LATENT.
- **7e.** data/items.ts 971-1040; `choicelock` at data/conditions.ts 324-362.
  - The items' `onModifyMove` adds `choicelock`, which records the active
    move. `choicelock` has no `onRestart`, so the lock is never updated
    while present. Their `onStart` removes it.
  - `onBeforeMove` and `onDisableMove` drop the lock once the item is not a
    Choice item.
  - Knock Off and Thief leave the lock to be dropped lazily. Trick and
    Switcheroo's `setItem` runs the new item's `Start`.
  - A Choice Scarf arriving mid-turn is picked up by the gen 8+ resort in
    `runAction` (battle.ts 2975-2985).
  - Tera and the lock: not yet read.

### 7a findings

Protect, Spiky Shield, Baneful Bunker and Endure are accepted, with the `stall` condition and the four volatiles.

- **The move.** The top-level `volatileStatus` (the move's own id) is the effect `EOwnVolatile`. `runMoveEffects` adds it before the move's own `onHit`, which adds `stall`. `stallingMove` is read by nothing in `sim/`, so it is an inert key.
- **PrepareHit.** `movePrepareHit` is `singleEvent('PrepareHit')` for a move on the user. The body is `!!queue.willAct() && runEvent('StallMove')`. A move that goes last fails with no draw. Without a `stall` volatile there is no draw either. The new event `StallMove` is run only here.
- **The stall draw.** `randomChance(1, counter)` is `random(counter) < 1`: one draw of range `[0, counter)`. It sits in `PrepareHit`, after `Try` and before any hit step. A failure deletes `stall`. The counter is `esA`; `onRestart` triples it below 729 and sets the duration to 2.
- **Restart.** `addVolatile` on a volatile that is already there now runs `Restart` when the condition has a handler for it, as `pokemon.addVolatile` does. A condition without one still fails. Only `stall` has one.
- **The block.** `TryHit` (priority 3) blocks a move with the `protect` flag and returns `NOT_FAIL`, a falsy value that is not `false`. The flag is live: `mrProtect`, and Struggle has it. The block runs once per move, before accuracy, so a multi-hit move is blocked whole and a pivot never sets its flag. Spiky Shield's damage is `baseMaxhp / 8` and Baneful Bunker's poison goes through `trySetStatus`, both only for a contact move.
- **Endure.** The `Damage` event is new. It runs in `hitMove`, after the clamp to 1 and before the damage is dealt, with the move as the effect. Endure returns `hp - 1`, which is 0 for a holder at 1 HP: no damage, and the hit loop goes on. Other `battle.damage` calls (residuals, recoil, Rocky Helmet, Spiky Shield) do not run it: Endure acts only on a Move effect.
- **Mid-turn state.** A protect volatile lasts to the turn's Residual. A decision point can still see one in a mid-turn switch request (a pivot hit an Endure holder) and when the battle has just ended (Spiky Shield killed the attacker). The property allows exactly those.
- **LATENT.** Protective Pads, Unseen Fist, `breaksProtect` moves (Feint, Phantom Force, Shadow Force, Hyperspace Hole and Fury) and Outrage's `lockedmove` reset are not accepted, so they are not built. The hit steps of a self-targeted move are skipped; nothing could act on them.
- **The set.** `slice7a` has 1,000 battles. Ghost teams with a protect move and a low-PP move run to Struggle, which Protect blocks. The stall counter reaches 81 in the set; 243 and 729 need 5 and 6 straight successes (odds 1 in 3^10 and worse), and a seed search did not find one.

### 7b findings

Substitute is accepted. Its set is `local/traces/slice7b` (1000 battles).

What the code does, in Showdown's order:

- `spreadMoveHit` step 0 (battle-actions.ts 1115-1119) runs
  `runEvent('TryPrimaryHit')` for a hit that is not secondary and not on the
  user. The engine runs it in `hitMove` (damaging moves) and `statusMoveHit`
  (status moves on the foe). `EvTryPrimaryHit` is the new event; only the
  Substitute volatile listens.
- The volatile's HP is the state's `esA`. `onStart` sets it to
  `floor(maxhp / 4)`. A Substitute has no duration.
- The test is `NSubstituteTryPrimaryHit` (Dispatch.hs). It lets the move
  through when the target is the user or the move has `bypasssub`
  (`mrBypassSub`, now live and off the inert list). `infiltrates` is
  LATENT: no accepted ability or move sets it (Infiltrator, Pollen Puff
  and Present are not accepted).
- The damage is `hitSubstitute` (Turn.hs), because `getDamage` lives there:
  `getDamage` as usual (crit and random draws), capped at the Substitute's
  HP, taken off it. At 0 the volatile goes.
- Recoil is `max 1 (round (damage * n / d))` of the capped damage, taken at
  once. Struggle's is a quarter of max HP. Drain heals
  `ceil (damage * n / d)`: the Substitute path rounds up, where
  `spreadDamage` rounds.
- The hit loop's total counts only hits on the Pokemon, so each hit on a
  Substitute has its own recoil, and a Struggle whose last hit was on a
  Substitute takes no second recoil.
- A status move on the foe finds `getDamage` undefined and fails (`-fail`).
  Its result is `null`, not `false`, so the hit loop still counts the hit:
  the Update events run and the move counts as succeeded.
- The cost: `substitute.onTryHit` fails with a Substitute already, with
  `hp <= maxhp / 4` (`4 * hp <= maxhp`), or with a max HP of 1. Then
  `runMoveEffects` adds the volatile before `onHit` pays
  `directDamage(maxhp / 4)`: floor, at least 1, no Damage event. Both are
  in `NSubstituteHit`.

What a hit on a Substitute skips, and what it keeps (spreadMoveHit leaves
a null target after `HIT_SUBSTITUTE`):

- Skipped: the target's damage (spreadDamage gives 0), every
  `runMoveEffects` step on the target (onHit, status, boosts, items taken),
  the force switch (`target &&`), `DamagingHit` (Rocky Helmet, frz),
  `onAfterHit` (Knock Off, Thief, Rapid Spin's own), `EmergencyExit`, and
  `AfterMoveSecondary` when the last hit was on a Substitute (the target
  array is empty: Eject Button and Red Card do not act).
- Kept: `onAfterSubDamage` (Rapid Spin, Mortal Spin, Ice Spinner,
  Ceaseless Edge, Stone Axe: their `onAfterHit` body behind `source.hp`),
  the `selfSwitch` flag (U-turn, Volt Switch and Flip Turn still switch:
  the damage is 0, a number, so the hit "did something"), the self drops
  (the `random(100)` and the drop), and the secondaries: the roll is
  drawn, the effect on the target is lost, a `secondary.self` still
  applies.
- Defog's evasion drop needs no Substitute on the target. Tidy Up removes
  every active Substitute and counts it as a success. Brick Break's screen
  shatter runs before the Substitute (the `TryHit` of the move comes first).
- Moves with `bypasssub` (sound moves, Defog, Roar, Whirlwind, Parting
  Shot, Confide, Growl, Haze ...) act on a Substitute holder as usual.
- No accepted item or ability tests `volatiles['substitute']` (the berries,
  Disguise, Ice Face, Intimidate, Air Balloon are not accepted), so none
  has code.

Properties (test/props): every Substitute has an active holder with HP, no
duration and HP in 1..floor(maxhp / 4) (`checkBattle`); `substituteCost`
(a use in isolation costs exactly a quarter and leaves a Substitute of that
size, a failed one changes nothing; the foe switches so that nothing else
hits the user, and the case is dropped when a status, an item, weather or
terrain could change its HP); the pivot-heavy playouts now carry Substitute,
and must make and hit Substitutes often (`cover`). A step-level "HP drops by
exactly a quarter" is not stated for ordinary playouts: the user's HP also
moves with residuals, drain, recoil and other hits in the same step.

What the escape hatch does that no rule could:

- It answers a hit with a different target: the later steps of the hit read
  a null target (`HIT_SUBSTITUTE`), which no rule slot expresses.
- It runs `getDamage` (with its draws) from inside an event handler and
  caps the result at state held by the target's volatile.
- It computes recoil and drain from that capped damage, and a different
  rounding for drain, outside the hit loop's total.
- It keeps some later steps (self drops, selfSwitch flag, secondary draws)
  and drops others (force switch, `DamagingHit`, `onAfterHit`,
  `AfterMoveSecondary`).
- It makes a status move fail through `getDamage`'s undefined, with a hit
  that still counts.
- One volatile start adds a volatile and pays HP in a fixed order.

The escape hatch is in two places: the test (a `NativeId` body, so the
event is real) and the damage (`hitSubstitute`, in Turn.hs, because
`getDamage` is there and Dispatch cannot import it).

Interactions with the other step-4 phases (checked against the stacked
sets; no new traces):

- 7a: Protect, Spiky Shield and Baneful Bunker block in the hit steps
  (`TryHit`, priority 3), before the first `spreadMoveHit`, so before
  `TryPrimaryHit`: a blocked move never reaches a Substitute. Endure's
  `Damage` event runs only in `hitTarget`: a hit on a Substitute is not
  `spreadDamage`, so Endure does not act on it.
- 7c: Encore and Taunt are `bypasssub`; they reach a Substitute holder.
- 7d: Sucker Punch and Thunderclap are damaging moves; their `onTry` runs
  before the hit, and a hit on a Substitute is as any other.
- 7e: a Choice-locked attacker locks on the move in use whatever it hits;
  Trick and Thief on a Substitute fail or are skipped as above.
- Substitute is `[EOwnVolatile, EOwnHit]` on the user, like the protect
  family: the volatile is added, then `onHit` pays the cost; `onTryHit`
  (`moveStatusTryHit`) runs first, after `PrepareHit`.

### 7c findings

Encore and Taunt are accepted. Both are `volatileStatus` moves, and their volatiles are `CEncore` and `CTaunt`, read from the
`condition` block of the move (as Roost's is).

- **How the volatile is added.** `volatileStatus` is the move's own id, so it is 7a's `EOwnVolatile` (encore and taunt are in
  `ownVolatileMoves`), the whole of the move's `mrOnHit`. `statusMove` calls `addVolatile` (`condByName` of the move id), and the move
  fails (no Update events) exactly when it returns false (battle-actions.ts 1305-1308).
- **`failencore` is live.** `mrFailEncore` is the flag, translated like `contact` and `powder`; the inert entry is gone. Only Encore
  and Struggle have it among moves that can be a last move here.
- **State.** `monLastMove` (a Dex move index, -1 for null) and `monActiveTurns`. `lastMove` is set in `runMove` after `BeforeMove` and
  the PP check (battle-actions.ts 339-354, `pokemon.moveUsed`), so a flinch, a full paralysis or Taunt leaves it alone. Struggle sets
  it too (Struggle is a Dex move; Encore then fails: no slot and `failencore`). A Tera move sets it like any move. `clearVolatile`
  clears it: the switch-out in `switchIn` and the faint in `resolveFaints`. `activeTurns` is 0 at switch-in and +1 in `endTurn`
  for each active Pokemon that has not fainted (battle.ts 1782; it is in `endTurn`, not in the residual).
- **OverrideAction.** `runEvent('OverrideAction', pokemon, target, baseMove)` is the first thing in `runMove` (battle-actions.ts
  277-287), skipped for Struggle. Encore's handler returns the encored move's id when the chosen move differs. `runMove` then uses
  the encored move: its `BeforeMove`, its slot's PP, its target. The queue is not re-sorted, and the move in use keeps the chosen
  move's priority (`baseMove.priority = priority`): an Encored Bullet Punch used in place of Taunt is not blocked by Psychic Terrain
  (seed 704 of the set found this).
- **PP check order (the old LATENT).** `runMove` now runs `BeforeMove` first and then the PP check, as Showdown does
  (a move with no PP left returns before `useMove`, no `lastMove`, no `AfterMove`). The override can name a move whose PP ran
  out this turn, so the path can be reached.
- **Encore start (`onStart`).** Fails with no `lastMove`, a `failencore` last move, no slot for it, or a slot with 0 PP. Then
  `effectState.move` is the move (`esA`) and the duration (3) gets +1 if `willMove target` is Nothing: the target already moved
  this turn. A second Encore fails in `addVolatile` (no `onRestart`).
- **Encore end.** Residual order 16: the duration counts down first, and at 0 the volatile goes; otherwise it goes when the encored
  move has no PP. `onDisableMove` disables every other slot. Struggle comes from the generic rule: all slots disabled or empty.
- **Taunt.** Duration 3, +1 if `activeTurns > 0` and `willMove target` is Nothing (so never on the turn it came in or its
  first turn: `activeTurns` is 0 until the first `endTurn`). `onBeforeMove` (priority 5, between flinch 8 and paralysis 1) blocks a
  Status move other than Me First and returns false: no PP, no `lastMove`. `onDisableMove` disables Status moves (the helper
  of Assault Vest). Residual order 15.
- **Request and trace.** A disabled move shows `disabled: true` in the request and the trace; the record's legal choices leave it
  out, as `legalChoices` does. A Pokemon with every move disabled is offered `move 1` (Struggle) alone, with no Tera.
- **Parity.** The trace records `encore`'s `move`; the parity test compares it from `esA` (the lead's change).
- **LATENT.** Oblivious, Aroma Veil and Mental Herb are not accepted, so nothing refuses or clears the volatiles; Magic Bounce and
  Magic Coat (`reflectable`) are not accepted; Substitute (7b) does not stop either move (`bypasssub`).
- **Interactions with the stack** (checked only by the four step-4 sets, no new traces). Protect (7a): its `protect` flag is live and
  Encore and Taunt carry it, so a protecting target blocks them in `TryHit` after `PrepareHit`; Taunt in turn blocks Protect (a Status
  move) in `BeforeMove`, before `PrepareHit` and its stall draw. Choice items (7e): the override runs before `BeforeMove`, so a Choice
  holder locked into another move that Encore swaps in meets choicelock's `-fail` for the encored move (no PP lost), as 7e's
  LATENT(7c) says; Showdown's order is the same, and Encore's `DisableMove` and choicelock's both run at `endTurn`. Sucker Punch (7d):
  its `onTry` reads the queued action (`willMove`), which Encore's override does not change, as in Showdown (the override happens in
  `runMove`).
- **Properties** (both tiers, in `Playout.checkBattle`): an encored Pokemon whose encored move can be used is offered no other
  move; a taunted Pokemon is offered no Status move other than Me First (unless it must Struggle); a Pokemon that is not active has
  no last move, no encore and no taunt; encore and taunt durations and the encored move are in bounds. `pivotPlayouts` covers
  both volatiles at move requests, and `genPivotTeams` carries Encore and Taunt.
- **Set.** `slice7c`, 1000 battles from `gen-slice7c.js` (about 59% scripted). Its tally shows each Encore fail reason, the +1 turn, the
  override, the 0-PP end, Taunt's +1 and its block, Struggle with everything disabled, and a switch while encored or taunted.

### 7d findings

Sucker Punch and Thunderclap have priority 1 and one handler, `onTry`
(data/moves.ts 18412 and 19513). Both bodies are `NSuckerPunchTry`, run by
`moveTry`. It reads `queue.willMove(target)` and fails the move unless
the target has a queued move action whose move is not a Status move (Me
First aside) and has no `mustrecharge`.

- **Where Try runs.** In `trySpreadMoveHit` (battle-actions.ts 656), before
  `PrepareHit`, `TryHit`, the immunity checks and the accuracy roll. A
  failed move therefore makes no accuracy, crit or damage draw. PP is
  already spent, and the speed-tie shuffles of the events before Try
  (BeforeMove and the like) still happen.
- **No move action.** The target moved already (its action left the queue),
  is switching (a `switch` action is not a `move` action), has fainted
  (`willMove` returns null). All of these fail.
- **Struggle.** The queued action is a move action for Struggle, whose
  category is Physical, so the move works.
- **Tera.** The Tera action is a separate queue entry. The move action is
  still there, so Tera does not change the result.
- **Category.** `action.move` is `getActiveMove` of the chosen move
  (battle-queue.ts 261), so the category is the base one. Showdown changes a
  move's category only later, in `onModifyMove`, for moves like Shell Side
  Arm. None of them changes what the queue holds.
- **Status.** Me First is not accepted, so every queued status move fails
  the move.
- **Order.** Priority 1 is the generic action priority. Two priority-1 moves
  tie on speed and draw, as any tie does. A switch has a lower order
  number than any move, so it always runs first.
- The engine's slot lookup is inlined in `moveTry`, because `Engine.Queue`
  imports `Engine.Dispatch`.
- `runMove` is now exported from `Engine.Turn`, for the property.
- LATENT: no recharge move is accepted, so `mustrecharge` never holds.
- Encore swaps the move at `runMove` (`onOverrideAction`), not in the queue,
  so the queued move stays the one chosen. Slice 7f shows it cannot matter in
  singles (see 7f findings).
- Property: whatever else is in the queue, `moveTry` gives the result that
  the target's own move actions alone give, and a failed move makes no accuracy,
  crit or damage draw and changes no HP.
- Set: `slice7d`, 600 battles.

### 7e findings

Choice Band, Choice Specs and Choice Scarf are accepted, with the `choicelock` volatile.
Knock Off, Trick, Switcheroo and Thief are unchanged: they already did the
right thing, and this phase records them against Choice items for the first
time.

- **The lock is added in `ModifyMove`.** `useMoveInner` runs
  `runEvent('ModifyMove')` (battle-actions.ts 495-503) after `BeforeMove` and
  after PP is deducted. So the lock is added even if the move then misses or
  fails, and by Struggle. The item's `onModifyMove` calls
  `addVolatile('choicelock')`, and the volatile's `onStart` records
  `activeMove.id`. The engine records the move in the item's handler, right
  after `addVolatile` succeeds, because `Start` has no move to read.
- **No `onRestart`.** A holder that is already locked fails `addVolatile`, so
  the lock never moves. `esA` is the locked move's `Dex` index. A lock made by
  Struggle has `esA = -1` (Struggle is no `Dex` move). `hasMove('struggle')` is
  false, so `DisableMove` removes it at the next `endTurn`.
- **Stat boosts.** `onModifyAtk`, `onModifySpA` and `onModifySpe` are
  `chainModify(1.5)`, a plain `RChainModify 3 2`. The Dynamax test is moot.
- **The item's `onStart` removes the lock.** `setItem` runs it, so a Choice
  item that arrives by Trick, Switcheroo or Thief starts with no lock.
- **Stale locks go lazily.** Nothing removes a lock when the Choice item
  leaves (Knock Off, Thief, Trick). The volatile drops itself the next time
  its `onBeforeMove` or `onDisableMove` runs and the holder has no Choice item
  (or, for `onDisableMove`, the locked move is not among its slots). A Trick
  user locks itself into Trick before the swap, so after it gives its Choice
  item away it keeps the lock until the next `endTurn`.
  `onBeforeMove` removes the lock and lets the move go on (it returns
  nothing, not false).
- **`DisableMove` runs only in `endTurn`.** It disables every slot but the
  locked one (`disableMove(id, false)`). A locked move with no PP counts as
  disabled through the request's PP test, so `mustStruggle` already gives
  Struggle. The existing `legalChoices` needed no change.
- **The request.** The locked-out slots appear with `disabled: true`; the
  legal list drops them (record.js). The Tera variant of the locked move stays
  offered: `getMoveRequestData` (pokemon.ts 1133-1169) only drops
  `canTerastallize` for `getLockedMove()`, which is a different thing from
  `choicelock`. A Pokemon that must Struggle is offered `move 1` alone.
- **The trace.** The volatile appears as `choicelock` with `move`, the locked
  move's id (record.js keeps `effectState.move`).
  **The parity test needed one change** to compare it: `diffMon` writes only
  `duration` for a volatile, so any volatile with a `move`, `hp` or `counter`
  key fails. This phase adds the `move` key for `choicelock` (a separate
  commit; the other phases will meet the same gap for their volatiles).
- **Switch-out.** `clearVolatile` removes the lock, with every other volatile.
- **`BeforeMove` `-fail`.** The engine has the path (a move other than the
  locked move and Struggle fails with no PP lost) but no trace reaches it:
  the request offers only the locked move. It becomes reachable with Encore
  (`-- LATENT(7c)`).
- **Scarf mid-turn.** The gen 8+ re-sort in `runAction` already exists
  (`afterAction`). In singles it cannot change the order of two move actions,
  so it shows only in the cached `speed` the trace compares. A Scarf that
  moves by Trick is picked up there.
- **The set.** `local/traces/slice7e`, 1000 battles from `gen-slice7e.js`.
  About 57% are scripted openings (lock, trick, knock, thief, scarf, pivot,
  pp, tera, pair); the rest are random play over slice 6's teams with
  Choice items and the item moves added. The tally counts, from Showdown's
  own events, locks added per item, removals by the item's `onStart`, by
  `DisableMove` and by `BeforeMove`, locked requests (including one for a
  locked move with no PP), Struggle by a locked holder, Knock Off and Thief
  on a Choice item, Trick in each direction, a Scarf speed tie, Tera while
  locked, and a locked pivot.
- **Properties.** At a move request a live lock (1) is on a Pokemon with a
  Choice item and the locked move is in its slots, and (2) leaves no other
  move in `legalChoices` (Struggle when the move has no PP). The pivot
  playouts' teams hold Choice items and the item moves.

### 7f findings

The combined set `slice7f` (2000 battles, `tools/oracle/gen-slice7f.js`) records the crossings between the five phases. About 61% are
scripted (1227; 175 more scripts were dropped because a faint asked for a switch, and were recorded as random play). It passed on the
first full run: no engine divergence was found. The only failures were seven traces whose generator wrote a team with a duplicate move
(a generator bug, fixed; the engine rejects such a team and Showdown does not).

The scripts keep any Pokemon that Encore, Taunt or a Choice item may constrain on one move (the same slot every turn, or all-status
moves, whose slot 1 is Struggle once taunted), because a script cannot branch on the state. The tally is read from Showdown's own
events. Every counter is above zero. The kinds, with what they reach:

- **punchprot**, **punchsub**, **punchstate**: Sucker Punch and Thunderclap into a protect move or Endure, a Substitute, and an
  encored, taunted or Choice-locked target. A protect move (priority 4) always moves before a punch (priority 1), so the target has no
  move action left and `onTry` fails before any block. No punch is ever blocked by `TryHit`. A punch works on a Substitute 163 times.
- **protsub**, **protchoice**, **protencore**, **prottaunt**: a protect move before and after a Substitute (never in one turn: Protect
  is priority 4 and Substitute 0, so one Pokemon cannot hold both volatiles at a decision point), Spiky Shield and Baneful Bunker
  against a Choice-locked contact attacker, and Encore into Protect (the override runs the protect move: the stall draw fails 2 times
  in 3). Taunt cannot block a protect move in `BeforeMove`: Protect goes before any Taunt that could land. It does block a queued
  Substitute (192 times).
- **subbypass**, **itemsub**: Encore and Taunt on a Substitute holder (`bypasssub`), Substitute under Taunt and under Encore at low
  HP, Trick, Switcheroo, Knock Off, Thief and a Choice-locked U-turn into a Substitute.
- **encchoice**, **duo**: Encore on a Choice-locked target, a Choice item handed by Trick to an encored (24) or taunted (26) Pokemon,
  Encore and Taunt on one Pokemon with Struggle (82).
- **endure**, **scarf**: Endure against a multi-hit move that breaks a Substitute (47 breaks, 41 saves) and a Choice Scarf against
  priority 1 and 4 (the Scarf holder's speed is in the cached `speed` the trace compares).

What the interactions turned out to be:

- **Choice-lock `-fail` with Encore (the old LATENT(7c)) cannot be reached.** The lock is added in `ModifyMove`, the same step that sets
  `lastMove`. Encore names `lastMove`, so the encored move is the locked move. The engine keeps the path, as Showdown has it
  (`onOverrideAction` before `BeforeMove`), but no trace can reach it.
- **The queued punch cannot be overridden.** A punch (priority 1) moves before the Encore (priority 0) that could replace it. A target
  that is encored while it has a queued move is encored by a Pokemon that is not using a punch that turn. A puncher that is encored
  after its punch is encored into the punch.
- **Encore into Protect** climbs the stall counter as any use does; the roll at a counter of 9 or more under Encore happens 3 times.
- Counters with no trace by construction: a Substitute while protected, an override over a queued punch, a Choice-lock `-fail`, and
  Taunt's block of a protect move.

Properties (both tiers):

- `disableRules` in `checkBattle`: at a move request, the move slots in `legalChoices` are exactly the slots that every disabling effect
  allows together (an encore, a taunt, a live choicelock and an Assault Vest, each by its Showdown rule, and PP), or move 1 (Struggle)
  when there are none. This checks both directions, so a missed effect and a double-applied one both fail. It does not read `msDisabled`.
  A `cover` on `pivotPlayouts` requires a request with a Pokemon under two of the four (about 15% of playouts; threshold 7%).
- The heavy-team generator draws a move from every kit at once, and Assault Vest joins the pivot-heavy item mix, so the kits meet
  on one set.

LATENT comments: `LATENT(7c)` in `Dispatch.hs` (two) are resolved and now say why. The two `LATENT(7a)` in `Turn.hs` stay as plain
`LATENT` (Dancer and Instruct; Sturdy, Magic Guard and Focus Sash), since the mechanics are still unsupported.


## Abilities (slice 8)

Roadmap step 5, first part, designed 2026-11-27. Before slice 8, 24 of the
whitelist's 85 abilities are supported (36.4% by usage). Slice 8 adds 58 more,
in six phases built in parallel from `slice8-base`, then an integration phase,
8g. That brings abilities to about 98% by usage. The weights below are usage
weights from `data/usage/gen9ou.json` (2026-10), as `whitelist-report` prints
them.

| Phase | Abilities | Weight |
|---|---|---|
| 8a, stat stages and switch-in | Intimidate, Dauntless Shield, Defiant, Contrary, Clear Body, Guard Dog, Inner Focus, Big Pecks, Mirror Armor, Keen Eye, Weak Armor, Justified, Gooey, Speed Boost | 0.639 |
| 8b, damage and stats | Multiscale, Sharpness, Tinted Lens, Guts, Transistor, Sniper, Heatproof, Purifying Salt, Water Bubble, Flash Fire, Supreme Overlord, Vessel of Ruin, Unaware | 1.005 |
| 8c, immunities and damage guards | Good as Gold, Water Absorb, Levitate, Sturdy, Magic Guard, Poison Heal, Sap Sipper, Soundproof, Bulletproof, Sweet Veil, Shell Armor | 0.827 |
| 8d, on-hit and after-move | Flame Body, Static, Rough Skin, Toxic Chain, Bad Dreams, Synchronize, Magician, Pickpocket, Berserk, Moxie, Shield Dust | 0.384 |
| 8e, the move pipeline | Pressure, Prankster, Libero, Protean, Liquid Voice, Infiltrator | 0.521 |
| 8f, suppression and reflection | Mold Breaker, Neutralizing Gas, Magic Bounce | 0.192 |

Three abilities wait for a mechanic the engine lacks:
- **Poison Puppeteer** (0.083) confuses the Pokémon it poisons, and confusion
  is not modelled.
- **Cute Charm** (0.008) needs Attract.
- **Disguise** (0.006) needs a forme change.

They come with those mechanics. Sleep is not modelled either. Bad Dreams and
Sweet Veil act only on sleep (and Yawn), which nothing can inflict yet, so
their handlers are written exactly but cannot fire. Each carries
`-- LATENT(sleep)`, and the slice that adds sleep traces them.

### Base (`slice8-base`, built before the phases)

The phases share four paths through the engine. Each is built once, in the
base, so that no two phases write it. The base changes no behaviour on the
existing corpus: parity must pass with the same draws.

1. **A wider event mask.** `cnEvents` and `cnEventsBy` become a two-word
   mask (`EvMask !Word64 !Word64`, 128 events), so that phases can add
   events. The property that checks the bound changes from 64 to 128.
2. **The boost path.** `boostMon` follows `battle.boost` (battle.ts 2037-2100)
   step for step:
   - the early returns;
   - `runEvent('ChangeBoost')`, then the cap;
   - `runEvent('TryBoost')`;
   - each stat applied, then `runEvent('AfterEachBoost')` when something
     changed;
   - `runEvent('AfterBoost')`.

   `ChangeBoost`, `TryBoost` and `AfterEachBoost` are new events. The boost
   events carry the effect that caused the boost, as Showdown's `effect`
   argument does: a move, an ability, an item, or a condition. When the
   argument is null, Showdown uses the running effect, and this is how
   Intimidate's boost is recognised (`effect.name === 'Intimidate'`).
   `statsRaisedThisTurn` and `statsLoweredThisTurn` stay LATENT: no
   whitelisted reader is supported.
3. **Damage through one path.** Every place Showdown damages through
   `battle.damage` or `spreadDamage` (battle.ts) runs the `Damage` event with
   the damaging effect, through one function. That covers residual damage,
   hazards, recoil, Struggle, Rocky Helmet, weather and items, as well as the
   hit path, where 7a's call site moves into it. Magic Guard
   (`effect.effectType !== 'Move'`), Poison Heal (`psn`, `tox`), Heatproof
   (`brn`) and Sturdy all read the effect. With no listener, the event does
   nothing and draws nothing.
4. **The move in use.**
   - A transient battle field, `bActiveMove`, holds the user and the move's
     `ignoreAbility`, which `suppressingAbility` reads (battle.ts 366-369). It
     is set where `useMoveInner` calls `setActiveMove`, restored after a
     nested `useMove` (battle-actions.ts 363, 416), and cleared where
     Showdown clears it. At every decision point it is empty; a property
     checks this.
   - Flags Showdown writes on the `ActiveMove` travel on the move-in-use copy
     of `MoveData`, as Parting Shot's change already does. The fields are in
     the state table below.

The base also adds:
- **`hasAbility`,** the one helper for every direct ability test outside the
  dispatcher (Levitate in `isGrounded`, a body's "does the target have X").
  It is `pokemon.hasAbility`, which consults `ignoringAbility`.
- **The Tera fix in `whitelist-report`:** it counts Tera types as supported,
  as they have been since slice 5.

### Decisions shared by every phase

- **State.** These additions are allowed. Anything else goes to the lead.

  | Where | Field | Meaning | Phase |
  |---|---|---|---|
  | `Mon` | `monShieldBoost :: !Bool` | `pokemon.shieldBoost`: Dauntless Shield fires once per battle per Pokémon, so this is never reset | 8a |
  | `Side` | `sTotalFainted :: !Int` | `side.totalFainted` (battle.ts 2601, side.ts 263) | 8b |
  | ability state `esA` | `fallen` | Supreme Overlord's count at its start, capped at 5 | 8b |
  | ability state `esA` | `libero` / `protean` | 1 once the type has changed this switch-in | 8e |
  | ability state `esA` | `checkedBerserk` | Berserk | 8d |
  | ability state `esA` | `ending` | Neutralizing Gas | 8f |
  | volatile | `flashfire` | Flash Fire's boost, a `Volatile` like the step-4 ones | 8b |
  | move in use | `mvIgnoreEvasion` | Keen Eye | 8a |
  | move in use | `mvRuinedSpA :: !Int` | `move.ruinedSpA`: the Ruin holder's slot, or -1 | 8b |
  | move in use | `mvInfiltrates`, `mvPranksterBoosted` | Infiltrator, Prankster | 8e |
  | move in use | `mvIgnoreAbility`, `mvHasBounced` | Mold Breaker, Magic Bounce | 8f |

  The ability state is reset on switch-in, as Showdown does
  (battle-actions.ts 185). The engine already does so at `Turn.hs` 467.
  Check it at each use.
- **Events.** A phase may add an event only where Showdown runs it, at the
  same call site and in the same order, with a comment naming the file and
  function. Expected:
  - 8b: `ModifyBoost` (pokemon.ts 602 and 639; battle-actions.ts accuracy),
    and `onAny` stat modifiers for Vessel of Ruin. The prefix already exists.
  - 8c: `CriticalHit` (battle-actions.ts 1704).
  - 8d: `AfterSetStatus` (pokemon.ts 1768), `AfterFaint` (battle.ts 2655),
    `ModifySecondaries` (battle-actions.ts 1401). Berserk's `onTryEatItem`
    has no reachable caller while berries are unsupported, so it stays
    LATENT.
  - 8e: `DeductPP` (battle-actions.ts 541-551, once per
    `pressureTargets`), and the holder's halves of `ModifyPriority`
    (battle.ts 2700) and `ModifyType` (battle-actions.ts 497), which today
    run only the move's own handler.

  Any other change to where sorts or draws happen goes to the lead first.
- **Bodies.** Native (`BNative`) unless an existing rule kind fits exactly.
  No rule kind is added in a phase. A pattern with three or more users
  across phases (Water Absorb and Sap Sipper's absorb, say) is reported to
  the lead for 8g to decide.
- **Suppression.** `breakable` is already parsed from the data. A phase
  writes its abilities as ordinary handlers reached through `runEvent`, and
  any other ability test goes through `hasAbility`. Then 8f's gates, in the
  handler loop (battle.ts ~843-896) and `ignoringAbility` (pokemon.ts
  879-895), cover every ability at once. A phase must not test an ability by
  reading `monAbility` directly.
- **The escape hatch.** Magic Bounce is the second one. It reflects a move by
  calling `useMove` again with a fresh move (abilities.ts 2438-2465), which
  re-enters the move pipeline. It is marked `-- ESCAPE HATCH: magicbounce`.
- **Interactions.** Each phase must be exact against everything on main,
  which its own pool supplies. Interactions between phases belong to 8g.
  Where a phase can see one coming, it leaves a `-- LATENT(8x):` comment.
  Expected ones:
  - Unaware against the boosts of 8a (8b × 8a);
  - Magic Guard against Rough Skin, Rocky Helmet and recoil (8c × 8d);
  - Sturdy against multi-hit moves and Substitute;
  - Magic Bounce against Prankster (8f × 8e);
  - Infiltrator against Substitute and the screens;
  - Pressure against Encore and Choice lock;
  - Mold Breaker against every breakable ability (8f × all).
- **Parallel work.** As in slice 7:
  - each phase keeps its additions to the shared lists in one block per list,
    headed `-- slice 8x`;
  - it does not reorder or reformat existing code;
  - it writes its findings only in its own subsection below.
- **Traces.** Each phase has `tools/oracle/gen-slice8x.js` and its own set,
  recorded from its own branch's `engine-pool`, with teams biased toward its
  abilities. Every newly accepted ability appears in some team. JSON is
  recorded to `local/record/slice8x` and packed into `local/traces/slice8x`
  (trace format v2) once it passes. 8g records one combined set from the
  stacked engine, with Mold Breaker and Neutralizing Gas facing every
  breakable ability.

### Showdown pointers (read the source; these are leads, not facts)

- The handler loop's suppression is in `runEvent` (battle.ts ~843-896). It
  skips a `breakable` Ability when `suppressingAbility(holder)` holds, and any
  Ability when `holder.ignoringAbility()` holds (except `End`).
  `runEvent`'s early exit for `SwitchIn` is at 609-622.
- `suppressingAbility` is at battle.ts 366-369. It holds only while
  `activePokemon` is active and is not the target. Mold Breaker, Teravolt and
  Turboblaze set `move.ignoreAbility` in `onModifyMove`, which runs at
  battle-actions.ts 503, after `setActiveMove`.
- `ignoringAbility` is pokemon.ts 879-895:
  - not active;
  - `cantsuppress`;
  - Gastro Acid;
  - Ability Shield;
  - an active Neutralizing Gas that is not `ending`.
- `cantsuppress` abilities include Disguise, Zen Mode, Commander and Tera
  Shift.
- Pressure's extra PP is at battle-actions.ts 540-551. Its targets come from
  `getMoveTargets` (`pressureTargets`: none for `foeSide`, all foes for
  `mustpressure`). The usual deduction is in `runMove` (battle-actions.ts
  339).
- `abilityState` is reset at battle-actions.ts 185 and pokemon.ts 1947.
  `shieldBoost` is set only in the constructor (pokemon.ts 501-502) and
  Dauntless Shield (abilities.ts 855-856).
- Switch-in starts run as `fieldEvent('SwitchIn')`, which substitutes an
  ability's or item's `onStart` (battle.ts 1028-1036). Both sides are sorted
  together, at battle start too (battle.ts 2724-2751, battle-actions.ts
  228-251).

### 8-base findings

What the base built, and where it differs from the design above. The corpus
replays with the same draws as main: the decisions were checked against
Showdown at 0.11.11 (`c7fa6f1`).

**The event mask.** `cnEvents` is an `EvMask !Word64 !Word64`. `cnEventsBy`
holds the same mask per prefix, flat, as two unboxed words each (`prefixMask`
reads one back as an `EvMask`). `EventId` has room for 128 events; the
property checks the bound (`fromEnum maxBound < 128`) and that each mask is
exactly the handler list's events.

The test is branch-free. `evBit i` is the one-bit query mask, built without a
branch, and `evMaskHas mask query` is `(lo .&. qlo) .|. (hi .&. qhi) /= 0`.
`eventHeard` builds the query once per event. A first version that chose the
word by `if i < 64` cost 8% of the benchmark, because `eventHeard` tests a mask
for every effect in reach of every `runEvent`. A boxed `Vector EvMask` for
`cnEventsBy` cost another 3%. Keep both in mind when a phase touches
`condSpec`, `hasEntry` or `eventHeard`.

**The boost effect.** It travels as two of `runEvent`'s existing arguments, not
in the relay value:
- `boostMon dx source active cause target changes` takes the cause as a
  `Maybe EffectKey`. `runEventEff` is `runEvent` with that cause, which a
  handler reads as `cEffect` (the field `singleEvent` already used for
  Booster Energy).
- A move's boost is `moveCause`, `EffectKey EffMove 0`; the move itself is
  `cMove`, as before (Eject Pack reads it as Showdown's `activeMove`, which is
  not always the effect: a Weak Armor boost during a move has an Ability
  effect and that move in use). An ability, item, side condition or other
  condition passes its own key.
- Showdown's null `effect` (`effect ||= this.effect`) is resolved by the
  caller: Embody Aspect passes the ability, Sticky Web its side condition,
  the seeds the item. **Intimidate passes the ability key**, so
  `effect.name === 'Intimidate'` is `cEffect == Just (EffectKey EffAbility
  intimidate)`.
- `isSecondary` and `isSelf` are not passed. In `battle.boost` they only
  choose log lines (the `-ability` line and which unchanged stats are
  logged); no event receives them.
- The relay of `ChangeBoost` and `TryBoost` is `RBoosts`: a handler returns
  the table that replaces it. Any other result leaves no stat (`for...in` over
  `false`). `AfterEachBoost`'s relay is the single stat as given, uncapped.
- Showdown's detail kept: the capped table keeps a stat whose change the limit
  cancelled, as 0 (`boostBy` returns 0 for it, so no `AfterEachBoost` and no
  success); `boostBy` caps again against the stage as it stands, so a stat
  moved by an earlier handler is capped afresh. The return value is whether
  any stat changed.
- `EffectKey EffMove` was already used for a move's `onEffect` handlers; the
  new `EffRecoil` kind (below) is the only addition to `EffectKind`.

**Damage.** `damageMon dx target source mv cause amount` is `spreadDamage` for
one target, and the path of every damage that Showdown deals through `damage`:
clamp to 1, the weather-immunity check for a Weather cause
(`runStatusImmunity`, moved here from the sandstorm handler), `runEvent('Damage',
..., true)`, the second clamp, `Pokemon.damage`. It returns `Nothing` where
Showdown returns `false` or the event fails. The drain heal stays in the hit
path, right after it. The causes, which handlers read as `cEffect`:

| Site | Path | Effect |
|---|---|---|
| move hit (`hitTarget`) | `damageMon` | the move (`moveCause`, `cMove` set) |
| brn, psn, tox residual | `damageMon` | the status |
| Black Sludge, Stealth Rock, Spikes, sandstorm | `damageMon` | the item, side condition, weather |
| Rocky Helmet, Spiky Shield | `damageMon` | the item, the volatile; source is the holder |
| Life Orb | `damageMon` | the item; target and source are the user |
| recoil (both hit paths) | `damageMon` | `EffRecoil`; target and source are the user |
| Struggle recoil (both hit paths) | `applyDamage`, no event | `directDamage` |
| Substitute's cost | `applyDamage`, no event | `directDamage` |
| a hit on a Substitute | `Substitute.hp -=`, no event | (no damage call) |

Struggle's recoil and the Substitute's cost are `directDamage`, which runs no
`Damage` event; a hit on a Substitute is no `spreadDamage` at all. Recoil's
effect is Showdown's `Recoil` condition (`effectType: 'Recoil'`), so it is
`EffRecoil`; Magic Guard blocks it because it is not a Move. `mv` is the move
only for a Move cause. Endure now tests `cEffect` for `EffMove` instead of
`cMove`.
- LATENT: `onEffect` (the `true` argument of `runEvent('Damage')`) also runs
  the damaging effect's own `onDamage`. Only a move is looked up, and no move
  has one. Sturdy and Focus Sash are holders, not effects.
- LATENT: a hit whose `Damage` event fails deals nothing but is not failed
  (`false` in the damage array); no supported handler returns false for a
  Move. 8c reads this when Sturdy and Magic Guard arrive.
- `pokemon.hurtThisTurn` and `source.lastDamage` are not in the state.

**The move in use.** `bActiveMove :: Maybe MoveInUse` (user, `ignoreAbility`);
`MoveData` has the six flags, all defaulted. `suppressingAbility` reads it,
with the Ability Shield test (battle.ts 366-369), and is False until a phase
sets `ignoreAbility`.
- Set (`setActiveMove`): `runMove` before `BeforeMove` (battle-actions.ts 302),
  `useMove` before `ModifyType` (492), `sideMove` (887).
- Cleared (`clearActiveMove`): `runMove` after a `BeforeMove` stop (309) and
  after the PP failure (341); every action tail after the phazing and before
  the faints (battle.ts 2875); the residual action (2854); the pursuit
  activation points (battle-actions.ts 65): a plain switch-out and a flagged
  Pokemon's request.
- **Restore: there is none in Gen 9.** The design says to restore after a
  nested `useMove` (battle-actions.ts 363, 416). Line 416 sits inside `if
  (this.battle.gen <= 4)`, so in Gen 9 the nested move stays active after it
  returns, and `runMove` reads it (`if (this.battle.activeMove) move =
  this.battle.activeMove`, 367, for `AfterMove`). Nothing nests today; Magic
  Bounce (8f) must not restore either.
- Showdown's `ActiveMove` is one object that `onModifyMove` mutates, but
  `MoveInUse` is a copy of one flag, so `useMove` sets it again from the
  changed move after the `ModifyMove` events: this is where Mold Breaker's
  `ignoreAbility` reaches it. `trySpreadMoveHit`'s `notActive` set (654) has no
  caller here.
- The invariant `bActiveMove == Nothing` is in `checkBattle`; removing the
  tail's `clearActiveMove` makes it fail at once.

**`hasAbility`.** `Engine.Damage` now holds `ignoringAbility` (the not-in-play
clause of pokemon.ts 879; the Gastro Acid, Neutralizing Gas and Ability Shield
clauses stay LATENT for 8f), `suppressingAbility` and `hasAbility dx battle
actor id`. The dispatcher's ability gates (`skipped`, `singleBodyFx`) now call
`ignoringAbility` and `suppressingAbility`. The direct tests replaced:
Protosynthesis and Quark Drive's `paradox` check, and the Sticky Hold check of
`takeItem`. `isGrounded` and `isImmune` now take the battle and the actor
instead of a `Mon`, so that Levitate, through `hasAbility` and
`suppressingAbility`, can ground-check; its callers (terrain handlers, hazards,
Terrain Pulse, Grassy Glide, Rising Voltage, the Ground-immunity step) were
updated. The remaining `monAbility` reads are the dispatcher's own handler
collection and state lookup, the ability's `End` and `Start` calls, and
`clearVolatile`.

**Surprises.**
- The design's restore after a nested `useMove` does not exist in Gen 9 (above).
- `isSecondary` and `isSelf` do not reach any event (above).
- A move's damage event had been called without `onEffect`; since no move has
  an `onDamage`, passing it changes nothing.
- The dispatcher's ability gate had no `eventid !== 'End'` exception
  (`runEvent` has one at battle.ts 884), unlike `singleEvent`'s; it is left
  as it was, since `End` runs through `singleEvent`.

Lead review (2026-11-27):
- `boostMon` keeps the table entries whose change caps to 0, as Showdown's `getCappedBoost` does (pokemon.ts 1236-1237), and
  `TryBoost` and `AfterBoost` see them. A handler that tests a stat's truthiness (`boost.atk`) must therefore test the value, not
  the key: Guard Dog (data/abilities.ts 1736) acts only on a non-zero Attack entry, so a holder at -6 gains nothing from Intimidate.
- The base is 4.5% slower than main on slice 6 teams (86.2k against 82.4k
  decision steps/s, banana, one P-core). That is the cost of running the events
  Showdown runs on every boost and every damage. It is accepted: speed work is
  for a dedicated optimisation pass after the catalog.

### 8a findings

Fourteen abilities, all as native handlers on events that already exist (no new event, rule kind or state beyond
`monShieldBoost`). Set: `slice8a`, 1,000 battles (706 scripted, 256 of those cut short where a faint asked for a switch), generated
by `tools/oracle/gen-slice8a.js`.

- **The boost abilities.** A handler reads the boost's effect as `cEffect` and its source as `cSource`; each `this.boost(...)` it makes
  passes the arguments Showdown fills from `this.event`.
  - Intimidate passes its own ability key. Guard Dog and Inner Focus recognise it by `abilityId` (`effect.name === 'Intimidate'`).
    A foe with a Substitute is skipped before `boost` runs (`-immune`). The foe is the opposing active Pokemon with HP (`side.foes()`).
  - Defiant (`onAfterEachBoost`): acts only when the source is on the other side. A self-drop (source = target) and a drop with no
    source do nothing. Its +2 is a self boost, so it runs the same events (Contrary flips it).
  - Contrary (`onChangeBoost`) negates every entry. Clear Body, Big Pecks and Keen Eye delete negative entries (Big Pecks only Defense,
    Keen Eye only accuracy) unless `source === target`. Inner Focus and Guard Dog act on an Attack drop whose effect is Intimidate.
    Guard Dog then boosts Attack +1 (source = target, effect = Guard Dog, priority 2 so it runs first).
  - Mirror Armor walks the table in order. A negative entry is deleted, and reflected at once onto the source if that Pokemon has HP
    (effect = Mirror Armor, so a reflected drop is not bounced back). An entry for a stat at -6 is left in the table.
    The reflected drop meets the source's own TryBoost (Clear Body), and its Defiant sees the Mirror Armor holder as the source.
  - Weak Armor (Physical hit) boosts Defense -1 and Speed +2 in one call. Justified boosts Attack +1 with the attacker as source.
    Gooey boosts the attacker's Speed -1 with the holder as source. All three pass the hit's move as the active move.
  - Dauntless Shield sets `monShieldBoost` before it boosts. Speed Boost needs `monActiveTurns > 0`: the first residual after a switch-in
    does nothing, the next boosts.
- **Parting Shot with a Mirror Armor target.** `partingshot.onHit` keeps `selfSwitch` when `target.hasAbility('mirrorarmor')`. The slice 6a
  LATENT said it always held. The first 150 traces found it (the engine ended the turn where Showdown asked for a switch). It now reads
  `hasAbility`.
- **Keen Eye's `ignoreEvasion`.** Its `onModifyMove` uses the base's move-edit channel: it returns `RMoveEdits (es ++ [MEIgnoreEvasion])`,
  `es` being the edits so far, and `useMove` applies the result to the move in use. The accuracy step reads
  `mrIgnoreEvasion rule || mvIgnoreEvasion mv`.
- **Guard Dog's `onDragOut`** returns null. The call sites match Showdown: `forceSwitch` (battle-actions.ts 1418), `dragIn` (223, after
  the `getRandomSwitchable` draw and the HP check) and Red Card (the attacker's ability). A falsy result sets no flag. Showdown fails a
  Status move only for `false`, which null is not, so Roar against Guard Dog is silent. The engine never implemented that failure (LATENT in
  `forceSwitchStep`), so nothing differs.
- **A property changed.** The Red Card invariant of `checkStep` (slice 6c: the attacker is forced out) now excepts a Guard Dog attacker. The
  card is still used up.
- **Tests.**
  - New property `statPlayouts` (pivot-heavy teams with a third of the sets on the 14 abilities and the stage-changing moves, from
    `genStatTeams`): the invariants of `checkBattle` and `checkStep`, with covers that the abilities fire. It is a separate generator so that the
    pivot teams' own shares do not thin out.
  - New invariants in every playout: a set `monShieldBoost` implies Dauntless Shield as the set ability, and the flag is never reset.
- **Traces.** The recorder's random policy sometimes picks a switch that Showdown lists and rejects ("can only switch in once": a mid-turn
  request for a Pokemon that has just switched in, whose slot the same side chose for the turn). The generator records such a battle again
  with the policy's next seed.
- **Not covered.**
  - No Dark multi-hit move is supported (Beat Up is not in the pool), so Justified against one is not tested.
  - A Dark hit on a Substitute is not a hit for Justified (`DamagingHit` does not run). Substitute and Justified meet in random play only.
  - `-6` and `+6` floors are reached in scripted play (Weak Armor, Mirror Armor, Contrary all have counts in the tally).
  - Protective Pads (Gooey, `checkMoveMakesContact`) is not on the whitelist.
- **Interactions left to later phases.** `LATENT(8b)`: Unaware. `LATENT(8f)`: Mold Breaker against the breakable abilities, including the drag-in
  after Roar (the Roar is still the active move), and Magic Bounce against Parting Shot. Magic Bounce never meets Intimidate (an ability effect, not a move).

### 8b findings

Thirteen abilities: Multiscale, Sharpness, Tinted Lens, Guts, Transistor, Sniper, Heatproof, Purifying Salt, Water Bubble, Flash Fire, Supreme
Overlord, Vessel of Ruin and Unaware. Their bodies are in `abilityBodies`. Transistor, and the Atk and SpA halving or doubling of Heatproof, Purifying
Salt and Water Bubble, are `RChainModify` rules with a `CMoveType` condition; the rest are natives. Parity passes on the new set (1,200 traces).

**What was added.**
- `sTotalFainted` on `Side` (side.ts 263, battle.ts 2601): +1 at each faint while below 100, in `resolveFaints` beside `sLeft`. A property checks
  that it equals the number of fainted members.
- `CFlashFire`, the volatile of the ability's `condition` block (no duration). The ability's `onEnd` removes it, and the faint and switch-out
  `End` events reach that handler, as they do for Unburden.
- `EvModifyBoost` (`runEvent('ModifyBoost', ...)`), run at the three places Showdown reads a stage: `calculateStat` for the attack and the defense
  stat of `getDamage` (pokemon.ts 602, on the stat user, which is the move's user for the attack even with Foul Play), `getStat('spe')`
  (pokemon.ts 639, in `getActionSpeed`) and the accuracy step (battle-actions.ts 782, 786). `modifyBoost` reads one stage through it.
- `cTarget` in `Ctx`: the event's target. An `onAny` handler needs it (`pokemon` of Unaware, `source` of Vessel of Ruin). It is the holder for
  `singleEvent`.
- `mrSlicing` in `MoveRule` (`flags.slicing`), taken out of `inertFlags`. A flag field, as `mrBypassSub` is: no rule kind.
- Guts: `modifyDamage` takes `hasAbility('guts')` of the user as a Bool and skips the burn's halving then (battle-actions.ts 1874).
- `Engine.Turn` exports `getDamage`, for the property.

**Things that were not as the design had them.**
- Heatproof's `onDamage` returns `damage / 2`, which is not an integer for an odd burn damage. `spreadDamage` floors it and raises it to 1
  (`clampIntRange`, battle.ts 2145), so a burn of 1 HP still deals 1. The handler returns `max 1 (d / 2)`.
- Unaware reads `activePokemon` and `activeTarget`. `activeTarget` is set in `hitStepAccuracy` (battle-actions.ts 748), and the state has only the
  user. In singles it is the foe of the user for every move that reaches a stage read here, so the handler derives it. The handler zeroes a stage in
  the table of the one stat read; Showdown zeroes keys of a larger table that nothing reads.
- Unaware never changes Speed, so the `getStat('spe')` event is run but cannot change a stage. It still sorts its handlers, and two Unaware
  holders of equal speed draw there. The parity set has such battles (mirror teams).
- The accuracy events run for every move with an accuracy (`accuracy !== true`, battle-actions.ts 779), Toxic by a Poison type included: `accuracy =
  true` comes after them (797). The engine ran no event for that Toxic; it now does, for the draws a tie in them makes.
- Vessel of Ruin writes `move.ruinedSpA` the first time it runs and later holders compare against it (abilities.ts 5271). In singles the attacker
  is never a holder when the defender's handler lowers, so the only possible holder is the defender and the mark is unobservable. The handler reads
  `mvRuinedSpA` (the slot) and never writes it. A handler cannot change the move in use. Two holders of equal speed tie in the sort and draw, as in
  Showdown; the set has 117 such hits.
- Water Bubble's and Purifying Salt's `onSetStatus` return false for any cause (Showdown logs `-immune` only for a move). Purifying Salt's
  `onTryAddVolatile` acts on `yawn`, which is not supported, so it never fires.
- Flash Fire sets `move.accuracy = true` before `return null`. The hit is over by then, so the engine does not write it.
- Supreme Overlord's `fallen` is the ability state's `esA` (-1 when absent). The ability state is new at each switch-in, so the count is read
  again. The count is at most 5 for a side of six, since the holder cannot be one of the faints it enters after.
- `findEventHandlers` (battle.ts 1049-1110) lists the target's own handlers, then each ally's (the target included) `onAlly` and `onAny`, then each
  foe's `onFoe` and `onAny`, then the source's, then the sides' and the field's. The engine's collection is in that order; the `onAny` stat handlers need no
  change.

**Properties.** One property, `damageAbilities`, through `getDamage` on a state from a random playout. The Pokemon in play lose abilities, items,
statuses and volatiles, get random stages and use a random damaging move with the same draws in every variant. Each ability joins one Pokemon:
- the damage rises (Sharpness on a slicing move, Tinted Lens on a resisted hit, Transistor on Electric, Sniper, Water Bubble on Water, Flash Fire's
  volatile on Fire, Supreme Overlord at counts 1 to 5, Guts on a Physical hit with a status) or falls (Multiscale at full HP, Heatproof and Water Bubble
  on Fire, Purifying Salt on Ghost, Vessel of Ruin on a Special hit) or stays the same for the hits it does not name, with Multiscale below full HP the same;
- Supreme Overlord's damage does not fall as the count rises;
- two Vessel of Ruin holders, or one attacking, change nothing (when the speeds differ: a tie draws);
- Unaware on the target equals the damage with the user's Attack, Defense and Special Attack stages at 0 (and the target's Attack for Foul Play), and on
  the user equals the damage with the target's Defense and Special Defense at 0.
  Moves with a base-power callback are left out of the Unaware equalities: Stored Power reads the stages itself, and Unaware does not zero those.

`checkBattle` also checks `sTotalFainted`, a Supreme Overlord holder's count, and the `flashfire` volatile (no duration, held only by a holder of the
ability). The pivot-heavy teams carry the thirteen abilities.

**The set.** `tools/oracle/gen-slice8b.js`, 1,200 battles: 30% random play, the rest scripted (a script that Showdown rejects, because a Pokemon
fainted early, is dropped and the battle recorded as random play). Every branch of every ability has a nonzero count in the tally. Showdown has no
move in this pool that always crits, so Sniper's crits come from the raised crit stage of the high-crit moves, repeated over many turns.

**LATENT.**
- 8a: Unaware ignores stages only where stats and accuracy are read. The boost events (Intimidate, Defiant, Contrary) see the real stages.
- 8f: Multiscale, Heatproof, Purifying Salt, Water Bubble, Flash Fire and Unaware are `breakable`: the dispatcher already skips them under
  `suppressingAbility`, so Mold Breaker needs nothing more here. Water Bubble's `onUpdate` cures a burn that Mold Breaker's Will-O-Wisp puts past `onSetStatus`.
- 8c: Flash Fire's `TryHit` runs left to right with the other `TryHit` handlers and before the type-immunity step. 8c's immunities (Volt Absorb, Water
  Absorb, Levitate) must keep that order.
- Vessel of Ruin does not write `ruinedSpA` (needs more than one foe in play).

### 8c findings

Eleven abilities: Good as Gold, Water Absorb, Levitate, Sturdy, Magic Guard, Poison Heal, Sap Sipper, Soundproof, Bulletproof,
Sweet Veil and Shell Armor. Each body is in `Engine.Effects` (`abilityBodies`) and `Engine.Dispatch` (`runNative`), with its
Showdown line in the comment.

**What each one is.**
- The `onTryHit` abilities (Good as Gold, Water Absorb, Sap Sipper, Soundproof, Bulletproof) run in the existing `TryHit`
  step of `useMoveWith`. They stop the move before the type check and the accuracy roll, so they draw nothing. A hazard is a
  `foeSide` move: it goes through `TryHitSide`, not `TryHit`, and Good as Gold does not stop it. A move on the user never
  runs `TryHit`, so `target !== source` is never false there.
- Water Absorb heals `max 1 (maxhp / 4)` and Sap Sipper calls `boostMon` with the ability as the cause, the foe as the source
  and the move in use as `active`. Both return null whether or not the heal or boost worked.
- Levitate has no handler. `isGrounded` and `isImmune` already read it through `hasAbility` and `suppressingAbility` (the base).
  I read `pokemon.ts` `isGrounded` (2170) and `runImmunity` (2258) against them. They agree for everything the engine models:
  the Flying clause, then Levitate (`null`, not grounded), and the Ground branch of `runImmunity`. The clauses before Levitate
  (Gravity, Ingrain, Smack Down, Iron Ball) and after it (Magnet Rise, Telekinesis, Air Balloon) have no state yet and keep
  their LATENT note in `Engine.Damage`.
- Sturdy's `onDamage` (priority -30) runs after Endure's (-10). `onTryHit` for OHKO moves is a no-op: no OHKO move is accepted.
- Magic Guard's `onDamage` returns false for every `damageMon` cause that is not a Move. Every site passes its cause (statuses,
  Black Sludge, Life Orb, Rocky Helmet, Spiky Shield, Stealth Rock, Spikes, sandstorm, `EffRecoil`). Struggle's recoil and
  Substitute's cost are `directDamage` and are not blocked; the traces show both.
- Poison Heal's `onDamage` (priority 1) heals `max 1 (maxhp / 8)` and returns false when the effect is psn or tox. A burn still
  damages it. It runs before Magic Guard's would.
- Shell Armor is `onCriticalHit: false`, a constant, not a function. The export does not list it under `handlers`, so
  `effectFor` adds the name `onCriticalHit` for an ability that has the key. The body is `BConst (RBool False)`.
- Sweet Veil's two handlers are `PAlly` `SetStatus` (slp) and `TryAddVolatile` (yawn). Neither can happen: LATENT(sleep).
  Sap Sipper's and Soundproof's `onAllyTryHitSide` are registered because the export lists them; in singles the holder's only
  ally is itself, so they never act.

**New.**
- `EvCriticalHit`: `runEvent('CriticalHit', target, null, move)` in `getDamage` (battle-actions.ts 1704), after the roll's
  draw. Only a successful roll runs it.
- `mrSound` and `mrBullet` in `MoveRule`, from the flags. They were inert flags.
- 13 `NativeId`s, all under `-- slice 8c`.

**The failed Damage event (resolved).** The base left it LATENT. In `spreadDamage` (battle.ts 2138-2143) a falsy `Damage` event
leaves the damage entry `false`; `spreadMoveHit` then drops the target from the rest of the hit (no drain, `onHit`, self
drops, secondaries, `DamagingHit`), and the hit loop breaks before its `Update` (battle-actions.ts 1019). At the first hit,
`if (hit === 1) return damage.fill(false)` (1037) fails the whole move: no faint resolution, no recoil, and `useMoveInner`
skips the self boost and `AfterMoveSecondarySelf`. `hitTarget` now returns `Nothing` for it and `hitLoop` returns whether the
move worked. No supported handler returns false for a Move (Magic Guard and Poison Heal are keyed to non-Move effects, Sturdy
and Endure return a damage), so no trace reaches it. I wrote it exactly anyway, since the base asked for it.

**Surprises.**
- A first version of the property for Shell Armor compared draws in all cases. A multi-hit move that the critical hit would
  have fainted the target with makes fewer draws, so the comparison holds only when neither target faints.

**Properties.** Hedgehog, both tiers (400 cases for the three with `cover`, in the fast tier).
- `damageGuards`: for a random damage cause (a Move, burn, poison, toxic, recoil, Life Orb, Rocky Helmet, Black Sludge, Stealth
  Rock, Spikes, sandstorm, Spiky Shield), amount and HP, a holder of Magic Guard, Sturdy or Poison Heal takes what a holder with
  no ability takes, except where Showdown's handler acts: Magic Guard takes no non-Move damage, Sturdy leaves 1 HP from a full-HP
  Move hit, Poison Heal never loses HP to psn or tox and gains some below full.
- `immunityAbilities`: a move each of the six blocking abilities stops (a status move, Water, Grass, sound, bullet, Ground) changes
  nothing in the target but its HP (Water Absorb: not lower) and Attack (Sap Sipper: up by at most 1), costs the user no HP and
  makes no accuracy, crit or damage draw.
- `shellArmor`: a damaging move deals no more to a Shell Armor holder than to one with no ability, whatever the crit roll, and
  draws the same unless a target faints.
- `guardPlayouts`: playouts over `genGuardTeams` (the abilities, the orbs, Black Sludge, Life Orb, Rocky Helmet, Leftovers and the
  moves they meet on a share of the sets) with the usual state and step checks, and a cover on a Magic Guard holder going through
  a statused step and on a Water Absorb holder gaining HP. `genTeamsWith` gained a flag; its other uses draw as before.
- `effectsSupported` and `eventMasksExact` cover the new bodies and the new event.

**Traces.** `tools/oracle/gen-slice8c.js`, 1000 battles (seeds 1-1000), about 30% random and the rest scripted openings
(gold, absorb, levground, levhazard, levterr, sturdy, mgstatus, mghazard, mgweather, mgitem, mgdirect, pheal, sap, sound, bullet,
shell), 59 scripts dropped by Showdown (a faint ended the script). The 8c abilities are sprinkled on random sets. The tally
(from Showdown's own events) has no zero counter: for 1000 battles it counts, for example, 898 Good as Gold blocks (377 hazards
and 150 Haze or Defog let through), 301 Water Absorb blocks at full HP and 173 heals, Levitate against Ground moves (579), Spikes
(974), Toxic Spikes (650), Sticky Web (945) and terrains (577), 78 Sturdy saves (5 inside a multi-hit move, 29 hits on a Substitute
holder), every Magic Guard source (brn, psn, tox, Life Orb, Rocky Helmet, Black Sludge, recoil, Stealth Rock, Spikes,
sandstorm) and 125 Struggle recoils and 62 Substitute costs that it does not block, 913 toxic and 684 poison heals and 574 burn
damages for Poison Heal, 392 Sap Sipper boosts and 93 capped blocks, 511 Soundproof (190 behind a Substitute) and 236
Bulletproof blocks, 107 cancelled critical hits. The fast tier does not always catch a wrong Magic Guard recoil (13 of the 1000
traces do); the long tier does.

**LATENT.**
- LATENT(8d): Magic Guard against Rough Skin and Iron Barbs, whose effect is the ability (it logs `-activate` and blocks).
- LATENT(8f): Mold Breaker against the nine breakable ones; Magic Bounce's reflected moves against Good as Gold.
- LATENT(sleep): Sweet Veil. LATENT(ohko): Sturdy's `onTryHit`. LATENT(doubles): the ally handlers.

### 8d findings

Built: Flame Body, Static, Rough Skin, Toxic Chain, Bad Dreams, Synchronize, Magician, Pickpocket, Berserk, Moxie and Shield Dust. All are
native handlers in `Engine.Effects` and `Engine.Dispatch`.

**New events**, each at Showdown's call site:
- `AfterSetStatus` (pokemon.ts 1768), run by `trySetStatusFx` after the status and its `Start` are in place. The relay is the status id.
- `AfterFaint` (battle.ts 2654-2656), run by `resolveFaints` after the win check and only if a faint was processed. The relay is the
  length of the faint queue.
- `ModifySecondaries` (battle-actions.ts 1401), run in `hitEffects` once per hit before the secondary draws. The relay is the secondary
  list, a new `Relay` constructor `RSecondaries`. Shield Dust keeps only the secondaries with a `self` effect, so it removes their draws.
  A hit on a Substitute has a null target in Showdown and no Shield Dust handler is collected, so the event is skipped there.

**Changes outside the ability bodies:**
- `trySetStatusFx dx a status source effect` is `trySetStatus` with the source and the effect that `setStatus` hands to `SetStatus` and
  `AfterSetStatus`. Moves and secondaries pass the user and `moveCause`; Baneful Bunker, the orbs and Toxic Spikes pass their own.
  Synchronize reads the source and refuses Toxic Spikes (`effect.id === 'toxicspikes'`).
- `AfterMoveSecondary` now carries `move.totalDamage` as its relay value (`RInt`). Showdown's event has no relay value and no other handler
  reads it. Berserk needs the total, and for a single hit it equals `getLastAttackedBy().damage`.
- `Dex.effectFor` skips Berserk's `onTryEatItem`, as it does Natural Cure's `onCheckShow`: no berry is supported, so it has no caller.

**The faint queue holds the source and effect (lead decision).** `bFaintQueue` is a vector of `FaintEntry {feTarget, feSource, feEffect}`,
as Showdown's `{target, source, effect}` (battle.ts 137-142), pushed by `applyDamage target source effect` (`pokemon.faint(source, effect)`,
pokemon.ts 1603) with Showdown's dedupe. `damageMon` passes its source and cause; the Struggle recoil passes the user and `EffRecoil`; the
Substitute's cost the user and the move. `resolveFaints` runs `AfterFaint` with the last entry's target, source and effect, and the length
of the queue. A first version inferred the source from `bActiveMove` and was wrong (seed 182: a Dragon Tail drags in a Pokemon that Spikes
faints inside the move). `checkBattle` checks that the queue is empty at every decision point.

**Surprises, from the Showdown source:**
- Flame Body, Static and Toxic Chain draw `randomChance(3, 10)` for every qualifying hit, whatever the attacker's state. Only the
  `trySetStatus` is conditional. A Shield Dust or Covert Cloak target stops Toxic Chain before the draw, so it draws nothing.
- `runEvent('DamagingHit')` and `runEvent('AfterMoveSecondary')` take the target as an array (battle-actions.ts 1170-1180, 877-880). In
  singles it is the same as one target, and `onSource` handlers get the defender as `target`.
- Toxic Chain is an `onSource` handler, so its holder is the attacker; the defender is the foe's active Pokemon.
- Magician and Pickpocket take an item through a Substitute (the Substitute hit is in `hitTargets`, battle-actions.ts 680), and from a
  fainted target (Showdown's `takeItem` does not test `isActive`).
- Moxie does not fire when a Rocky Helmet or Rough Skin faints the user after the knockout: the last queue entry is the user. A residual
  or hazard knockout has no move effect.
- Berserk's `onDamage` runs for every damage the holder takes and stores `checkedBerserk` in `esA` (-1 before the first, then 0 or 1).
  Nothing reads it while berries are unsupported.
- Baneful Bunker's effect is the move (`getActiveMove('Baneful Bunker')`); only the id matters to Synchronize, so the volatile's key is passed.

**LATENT comments left:** `LATENT(sleep)` on Bad Dreams (sleep is not modelled, so only Comatose could satisfy it);
`LATENT(8c)` Magic Guard against Rough Skin, and Sturdy against Berserk; `LATENT(8f)` Mold Breaker against Shield Dust (a breakable
handler, which the dispatcher's gate already skips) and Toxic Chain's `hasAbility('shielddust')` (not changed by Mold Breaker, as in
Showdown); Berserk's `onTryEatItem`; Sheer Force's `suppressingSecondaries`; Protective Pads and gems in the contact and Magician checks.

**Traces:** `tools/oracle/gen-slice8d.js`, 1000 battles (about 27% random play, 4% two same-speed mirrors with Bad Dreams, the rest scripted).
A script is a program that reads the Showdown battle at each decision point (it also answers the forced switches after a knockout), so
a script that ends in knockouts stays a script. The kinds are listed at the top of the file. The tally at the end of the run counts each
branch from Showdown's own events, and no counter was zero.

**Properties:**
- `abilityPlayouts` (both tiers; 400 cases fast, 2000 long): playouts over small teams weighted toward these abilities and the moves and
  items they meet. It checks `checkBattle` and `checkStep` at every state and step, with Berserk's flag (`esA` in -1..1) and "no step
  creates an item" (an item held after a step was held before it by the Pokemon or by the other side). Covers keep the generator
  reaching a Moxie boost after a knockout, an item taken into an empty hand by Magician or Pickpocket, and a Berserk boost.
- The 6c check that an Eject Button, Red Card or Eject Pack that is gone was used now counts Magician and Pickpocket as item takers, on
  either team (a pivot's replacement can come in during the step).


### 8e findings

The move pipeline: Pressure, Prankster, Libero, Protean, Liquid Voice, Infiltrator. Set `slice8e`, 1000 battles.

**Pressure.**
- `DeductPP` is a new event (`EvDeductPP`). `useMove` runs it once per Pressure target, after the `ModifyType` and `ModifyMove` events and before `TryMove` (battle-actions.ts 540-551). It sums the numbers and takes them from the slot of the move.
- The Pressure targets follow `getMoveTargets` (pokemon.ts 812-873):
  - A move on one foe: the foe, unless it has fainted (then the move has no targets).
  - A move on itself or the user's side: the user. The handler returns nothing for an ally, so this costs nothing.
  - A move on the field (`all`): the user and the foe, a fainted foe too.
  - A move on the foe's side: none. Exception: a move with `mustpressure` (Spikes, Stealth Rock, Toxic Spikes) has the foe, whatever its target.
- `mrMustPressure` and `mrSound` are two new flags of `MoveRule`. They were inert flags.
- The extra PP does nothing when the slot is at 0 already, and stops at 0. Every maximum PP is a multiple of 8, so the one extra PP always finds PP left after the move's own: the tally cannot show a wasted extra.
- Struggle has no slot, so nothing is taken.

**Prankster.**
- `movePriorityEvent` already ran the move's own handler, then the holder's. The ability adds 1 to a Status move.
- The flag `pranksterBoosted` is written on the `ActiveMove` in Showdown, and that object becomes the move in use. Here it is `acPranksterBoosted` on the `Action`, set by `actionSpeedOf` whenever the priority event runs for a Prankster holder's Status move. Nothing clears it (Showdown never does), so a later re-sort keeps it. `runMovePrio` carries it into `mvPranksterBoosted`.
- `runAction` now gives `runMove` the priority of the queued action (`runMovePrio`). Showdown writes it into `action.move.priority` (battle.ts 2702) and `runMove` reads it back, so the move in use has priority 1. Psychic Terrain's `onTryHit` reads it: a Prankster move into a grounded target under Psychic Terrain is blocked. This was the LATENT note of `movePriorityEvent`.
- The Dark immunity is `hitStepTryImmunity` (battle-actions.ts 742), after the move's own `TryImmunity`: the flag, the user has Prankster, the target is a foe, and `getImmunity('prankster', target)` (Dark, read from `getTypes`, so a Terastallized Dark type counts). Moves on the user, its side or the field never reach it.
- Ties: the queue sort is unchanged. The priority is part of the key, so a Prankster move ties with a priority 1 move, and two Pranksters tie on speed (the tally counts both).

**Liquid Voice and Infiltrator: how a handler changes the move.**
- The base channel `RMoveEdits` carries the edits. Liquid Voice appends `MESetType Water` for a sound move (`mrSound`; priority -1 comes from the export). Infiltrator appends `MEInfiltrates`.

**Infiltrator.** The LATENT `infiltrates` sites are resolved: the Substitute's `onTryPrimaryHit` test, Reflect, Light Screen (`screenDamage`) and Aurora Veil, and Defog's evasion drop. A status move goes through a Substitute too. Mist and Safeguard are not supported, so their `infiltrates` clause stays out.

**Libero and Protean.**
- `onPrepareHit` runs on the user in all three hit paths. The flag is the ability state's `esA` (1), new at every switch-in.
- The conditions, in Showdown's order: the flag is not set, the move is not bounced (`mvHasBounced`), the move's type is not `???`, the user's types are not exactly that one type, `setType` succeeds. `setType` refuses Stellar, a Terastallized Pokemon, Arceus and Silvally, and then the flag stays unset. It overwrites both types (`monType1`, `monType2`).
- `futuremove`, `snatch` and `callsMove` need moves the engine does not accept.
- The type is undone at switch-out and at faint (`clearVolatile`'s `setSpecies(baseSpecies)`): both sites now reset the types.
- Accuracy reads the user's types after `PrepareHit`: Toxic from a Libero user that became a Poison type never misses (battle-actions.ts 797). The check had read the user from before the event.

**Surprises.**
- Toxic's no-miss check (above) was the one stale read of the user.
- `acPranksterBoosted` is the one change to the `Action` (approved by the lead).
- `moveEventsOnlyOfMoves` listed `ModifyPriority` and `ModifyType` as events only moves listen to. Abilities listen now, so they left that list.
- A Pokemon's drop of PP in one step is at most 2 (`checkStep`), and 2 needs a Pressure holder on the other side.

**Properties.** `checkStep` (every playout): no move slot gains PP or loses more than 2 in a step, and a loss of 2 needs a Pressure holder on the other side. `checkBattle` (every state): stored types are the species' own, except an active Libero or Protean holder that has used the ability, whose single stored type is what `getTypes` reports. The pivot playouts carry the six abilities and their kit (`pipelineKit`) and cover a 2-PP move and a type change.

**LATENT.**
- `LATENT(8f)`: Magic Bounce: a bounced move is not prankster-boosted (battle-actions.ts 476).
- `LATENT(8f)`: Libero against a bounced move (`mvHasBounced` is always False until Magic Bounce).
- 8c adds a Soundproof reader of `mrSound`; the flag exists already.

### 8f findings

Built: Mold Breaker, Neutralizing Gas, Magic Bounce. No event was added. Whitelist abilities: 27 of 85.

**Suppression.**
- `ignoringAbility` now takes the dex: `ignoringAbility dx b a`. It reads `cantsuppress` from the data (`cnCantSuppress` in `Condition`)
  and the gas from the Pokemon in play. Its clauses are in pokemon.ts order, in the comment. Transform and Gastro Acid stay LATENT.
  A phase that calls it passes `dx`.
- `skipped` (the `runEvent` loop) got the `eventid !== 'End'` exception, as battle.ts 884 has it.
  `singleEvent` got the `SwitchIn` clause for a breakable ability while `suppressingAbility` holds (609-612).
- `suppressingAbility` from the base was already exact. Outside `runEvent` Showdown asks it in `isGrounded` (Levitate, done),
  Tera Shell, Heal Bell, Aromatherapy and six abilities' own handlers; those are LATENT(8g) in `Engine.Damage`.
- Protosynthesis, Quark Drive and Unburden's volatile modifiers now test `ignoringAbility`, as Showdown does.

**Mold Breaker.** `onModifyMove` returns `MEIgnoreAbility` through `RMoveEdits`. `useMove` applies it and sets the active move
again, so `suppressingAbility` sees it for every later step. The user is never its own target (`activePokemon !== target`, gen 8+),
so no handler of the user's ability is skipped. Prism Armor is not `breakable`; Filter, Solid Rock, Leaf Guard, Overcoat and Magic Bounce are.

**Neutralizing Gas.**
- `onSwitchIn` (priority 2) logs and sets `ending = false` ('esA' 0). Its Illusion, Slow Start, Commander, Ability Shield and strong-weather
  steps have nothing to act on yet (LATENT in the body).
- `onEnd` runs from `endAbilityAndItem` at a switch-out and at a faint, while the holder is still in play. Another gas in play keeps
  the suppression (return, no restart). Otherwise it sets `ending` ('esA' 1) and speed-sorts the Pokemon in play, the holder included.
  **The sort draws on a speed tie**, as `eachEvent` does. It then runs `singleEvent('Start')` on each other ability, which
  restarts weather and terrain setters and Protosynthesis and Quark Drive.
- A Pokemon that switches in under the gas starts with its ability suppressed; the gas leaving restarts it.
- The state is reset at the holder's next switch-in, so `ending` never outlives its holder in play. A property checks it at every decision point.

**Magic Bounce (ESCAPE HATCH: magicbounce).**
- One body for `onTryHit` and `onAllyTryHitSide` (in singles the aimed-at Pokemon is the holder). It tests
  `reflectable` (`mrReflectable`, a new `MoveRule` field read from the data), `hasBounced` and the target, and returns the relay
  `RBounce` (falsy, so the event stops as for `null`). `Turn.useMove` and `sideMove` then run `bounceMove`, the nested
  `useMove`, after the event returns. That changes nothing observable: the handlers after a falsy result do not run.
- The fresh move is the dex's move with `mvHasBounced`, no `mvPranksterBoosted`, and the first use's priority (battle-actions.ts 475).
  Nothing of the first use carries over (not `mvIgnoreAbility`).
- `sourceEffect` is the ability (battle.effect), which has no `pp`: **no `DeductPP`**, so Pressure never drains a bounced move
  (LATENT(8e) in `bounceMove`). Nothing restores the active move afterwards in Gen 9.
- **Surprise:** Choice lock's `onStart` returns false for a `hasBounced` move (conditions.ts 329), so a bounced move does not lock its user.
  `NChoiceItemModifyMove` skips the add for it; slice 7e had left this LATENT.
- Parting Shot bounced makes the bouncer switch out; Defog bounced clears the bouncer's side too. Both match Showdown in the traces.

**Tests.**
- Playouts check, at every decision point, that `ignoringAbility` is exactly the clause list (gas, `cantsuppress`, Ability Shield, not in play)
  and that no active gas is `ending`.
- `magicBounceHolds`: a reflectable status move with no self effect, used into an unsuppressed holder, leaves the holder and its side
  as they were, and changes the user in a good share of cases.
- Coverage statements: gas in play, a gas leaving, a reflectable move into Magic Bounce, a Mold Breaker user against a breakable ability.
- The Regenerator and Natural Cure invariants of `checkStep` now hold only in a step with no gas in play at either end.

**Traces.** `tools/oracle/gen-slice8f.js`, 1000 battles (about 30% random, the rest scripted by kind; scripts Showdown rejects are dropped).
Every branch has a tally and none is zero except the structural one. Mutation checks: skipping the gas's sort, and the Protosynthesis
`ignoringAbility` test, each fail traces.

**LATENT left.** (8a) Intimidate and the other `onStart` abilities restart at the gas's end; (8e) Pressure and `AfterMove` after a bounce;
(8g) every other breakable ability, and abilities that call `suppressingAbility` themselves.

### 8g findings

Built: the combined set (`tools/oracle/gen-slice8g.js`, 2,000 battles recorded from the stacked engine) and a statistical
coverage check for the properties. **No engine behaviour changed**: the set passed parity on the first run, and a further
6,000 battles from other seeds (not kept) passed as well. The only engine edits are comments (the LATENT notes below).
Whitelist abilities: 82 of 85.

**The set.** 28.8% plain random play over teams with the 58 abilities sprinkled on the sets (every one is on some team), and
scripted openings, each with a pair of choices per decision point. A script that meets an unexpected request (a faint, a pivot)
is cut to its longest prefix that Showdown accepts, and the random policy plays on, so no script is dropped (350 are cut).
Kinds and what each reached, from Showdown's own events:
- `breaker` (269): Mold Breaker against all 22 breakable abilities a move can meet, and Sweet Veil. Each was suppressed at least
  6 times (Shell Armor 6, Shield Dust 26, Sweet Veil 11, the rest 27 to 178).
- `gasenter`, `gasfaint`, `gastwo`, `gasintim` (438): the gas entering on the lead and from the bench, leaving by a switch and by a
  faint (612 ends at a faint, 115 with a speed tie, 311 with two gases in play). Ignored under the gas: Intimidate, Dauntless
  Shield, Supreme Overlord, Magic Guard, Multiscale, Speed Boost, Poison Heal, Pressure (1,000 to 4,000 times each).
- `bounce` (225): Magic Bounce against Pressure users with a move both know (242), Prankster (57 into a Dark type, 141 into another),
  Libero and Protean (89), Mirror Armor (215), Synchronize (171), Good as Gold (255), Parting Shot (45), and Mold Breaker (117).
- `guarddog` (77): Intimidate at Attack -6 (102), at -5 (4) and elsewhere (540). `unaware` (81): Unaware against Intimidate (128),
  Defiant, Contrary, Speed Boost and Weak Armor stages, on both sides. `guardhit`: Magic Guard against Rough Skin (141), Rocky Helmet
  (272) and Life Orb. `sturdy`: multi-hit moves (333), a full-HP save (106), Berserk crossing half HP (88, 21 by a multi-hit move).
  `flashfire`: Protect (157) and Substitute (242). `moxie`: Moxie boosts (147), Supreme Overlord with fallen allies (877).
  `contrary`: drops reversed (1,244), Defiant triggered (770).
- `faintend` (48): see below.

**What the scripts showed about Neutralizing Gas and Intimidate.**
- A restarted Intimidate meets the gas holder that is leaving, not the foe's new Pokemon: `switchIn` runs `End` on the old active
  before it hands the slot over (battle-actions.ts 120), so the restart hits the gas holder (533 times) and the incoming Pokemon is
  not hit. So an Intimidate "into Contrary, Defiant, Mirror Armor or Guard Dog under the gas" cannot happen in singles: with the
  gas in play Intimidate is ignored, and when the gas has left it is no longer under it. The set counts instead Intimidate into those
  four after a gas has been in the battle (45 to 117 each), which match.

**The faint at the end of a battle.** `resolveFaints` returns at once when the battle has ended (battle.ts 2563) but the phazing loop
still drags a Pokemon in (2866-2873), so a Shedinja dragged onto Stealth Rock or Spikes after the last foe fainted ends at 0 HP and not
fainted (44 traces). The property that said otherwise is `checkBattle`'s "hp 0 but not fainted", which now holds only while the battle
goes on (cherry-picked into this stack from `faint-bug`).

**The coverage statements** are decided statistically. `statistical` in `test/props/Main.hs` wraps each property that has a `cover`:
hedgehog's `verifiedTermination` runs it until every cover's interval (confidence one in a million) lies above its threshold
(confirmed) or one lies below (the property fails), so a rate near a threshold no longer passes or fails by chance. No threshold
changed and no cover was dropped. A cover whose true rate sits on its threshold would never be decided and the run would not end.
Two facts about hedgehog 1.7 shaped it:
- `wilsonBounds` divides the offset by the denominator twice, so its interval is too narrow, and at few cases it confirms a rare
  cover with no hit (0 of 100 gives a lower bound of 1.9%). So the run needs a floor of cases: an always-true cover whose threshold
  is the lowest percentage confirmed after exactly 400 cases. The same narrow interval limits the floor to about 600 cases.
- An early-terminating run ignores `withTests` and stops at 100 cases once decided. So the long tier's 2000 cases are run again
  beside it (`withoutCovers`: the same property with its coverage logs removed, "every case of: ..."), as the long tier ran them before.
The fast tier's properties with covers now run 400 cases or more (more while a cover is undecided).

**LATENT notes resolved.** Built and checked by the set, now plain comments: Mold Breaker against every breakable ability of 8a to 8d
(Effects.hs, Dispatch.hs), Magic Bounce reaching Good as Gold, Prankster and Libero (8f), Magic Guard against Rough Skin and Rocky
Helmet (the two stale notes at Dispatch.hs `NMagicGuardDamage` and `NRoughSkinDamagingHit`), the TryHit order of Flash Fire against
Protect and Substitute, Unaware against the boost events, and Sturdy and Berserk. Vessel of Ruin's `onStart` asks `suppressingAbility`
(abilities.ts 5289) only to decide whether to log, so it changes no state.
**Kept as LATENT, with the reason:** the other `suppressingAbility` callers outside `runEvent` (Tera Shell, the three other Ruin abilities,
Dark Aura, Fairy Aura, Heal Bell, Aromatherapy: not accepted); a drag-in Intimidate after a Mold Breaker Roar (it can only meet the Roar
user, which is never its own target); Toxic Chain against Shield Dust under Mold Breaker (the attacker would need both abilities); 8e's
`AfterMove` after a bounce (no handler reads a field that differs).

## The rest of the whitelist (slice 9)

Roadmap step 5, second part, designed 2026-11-27. After slice 8 the engine
supports 88 of the whitelist's 102 species, 233 of 300 moves, 82 of 85
abilities and 37 of 71 items. Slice 9 adds the rest: 14 species, 67 moves, 3
abilities and 34 items. It is built as a base, `slice9-base`, then nine phases
in parallel, then an integration phase, 9j. The weights are usage weights from
`data/usage/gen9ou.json` (2026-10), as `whitelist-report` prints them.

| Phase | What | Weight |
|---|---|---|
| 9a, formes | the species gate; Ogerpon-Wellspring and -Cornerstone with their masks and Tera formes; Samurott-Hisui, Slowking-Galar, Landorus-Therian, Deoxys-Speed, Weezing-Galar, Tornadus-Therian, Hoopa-Unbound, Ninetales-Alola, Moltres-Galar, Zapdos-Galar, Goodra-Hisui, Rotom-Wash; Earth Plate, Splash Plate, Soul Dew, Light Ball; Hyperspace Fury; Disguise | 1.100 |
| 9b, sleep, confusion and attraction | the `slp` status, Rest, Sleep Talk; the `confusion` volatile, Hurricane, Strange Steam, Alluring Voice, Poison Puppeteer; the `attract` volatile, Cute Charm; Bad Dreams and Sweet Veil's LATENT(sleep) paths | 0.376 |
| 9c, volatile moves | Psychic Noise (Heal Block), Curse, Salt Cure, Destiny Bond, the binding moves (Infestation, Whirlpool, Fire Spin, Magma Storm), Leech Seed, Magnet Rise, Smack Down, Throat Chop, Focus Energy, Stockpile, Fairy Lock, Heal Bell, Skill Swap, Worry Seed | 0.439 |
| 9d, locked and charging moves | Outrage (`lockedmove`), Hyper Beam (`mustrecharge`), Meteor Beam, Solar Beam, Solar Blade, Phantom Force (`twoturnmove`), Power Herb | 0.124 |
| 9e, slot conditions | Wish, Healing Wish, Lunar Dance, Future Sight | 0.305 |
| 9f, power and damage callbacks | Counter, Mirror Coat, Endeavor, Triple Axel and Population Bomb (`multiaccuracy`), Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption, Electro Ball, Beat Up | 0.184 |
| 9g, one-off moves | Dragon Darts, Gigaton Hammer, Flower Trick, First Impression, Upper Hand, High Jump Kick, Axe Kick, Supercell Slam, Steel Beam, Explosion, Memento, Misty Explosion, Belly Drum, Clangorous Soul, Take Heart, Sparkling Aria, Growth, Burning Jealousy | 0.217 |
| 9h, berries and eating | the eat path; Sitrus, Lum, Chesto, the resist berries (Shuca, Colbur, Tanga, Chople, Roseli), Custap, Kee, Lansat, Salac; Quick Claw; Bug Bite, Fling, Recycle | 0.153 |
| 9i, held items | Air Balloon, Focus Sash, Loaded Dice, Covert Cloak, Weakness Policy, Mental Herb, Mirror Herb, Throat Spray, Wide Lens, Scope Lens, Sticky Barb, Clear Amulet, Punching Glove, the Metronome item | 0.557 |

Population Bomb is in 9f with Triple Axel, because both are
`multiaccuracy`.

### Base (`slice9-base`, built before the phases)

The base builds the paths that more than one phase needs, and the paths that
change the engine's public behaviour or the turn loop. It adds no move, item,
ability or species, and changes no behaviour on the existing corpus: parity
must pass with the same draws and the same decision points.

1. **Locked moves and the request** (pokemon.ts 965-1010, 1104-1170;
   side.ts 683-698; battle-actions.ts 337-352).
   - `getLockedMove` is `priorityEvent('LockMove', pokemon)`. A new event,
     `LockMove`, with no listener in the base.
   - `legalChoices`: a hard-locked Pokemon is offered `move 1` only, with no
     Tera and no switch (`trapped`), as `getMoveRequestData` and record.js's
     `legalChoices` give. Struggle becomes the same path's last case, as in
     Showdown.
   - The choice `move 1` of a locked Pokemon queues the locked move, found by
     id, whatever the slot (side.ts 683-698). `acArg` gains `-2`, Recharge:
     the lock `recharge` names no slot (pokemon.ts 988-993). The `Choice`
     type does not change.
   - `runMove` asks `getLockedMove` again when the move runs, and a locked
     move deducts no PP (battle-actions.ts 337-352). Read the lines for the
     exact conditions.
   - SemiLockMove has no gen 9 listener on the whitelist, so it is not added.
     A comment says so.
2. **Trapping** (battle.ts 1742-1790; pokemon.ts `tryTrap`).
   - `monTrapped :: !Bool`, reset and recomputed at `endTurn` by
     `runEvent('TrapPokemon')`, a new event with no listener in the base. A
     hard lock sets it too, as `getMoveRequestData` does.
   - `legalChoices` offers no switch to a trapped Pokemon, as record.js does
     (`if (!active.trapped)`). A forced switch is not affected.
   - `tryTrap`, with the `trapped` immunity (Ghost), as a helper for 9c.
   - `MaybeTrapPokemon` and `FoeMaybeTrapPokemon` have no whitelisted
     listener (Shadow Tag, Arena Trap, Magnet Pull and Shed Shell are not on
     it), and `maybeTrapped` is not in the request record.js reads. They are
     not added. A comment says so.
3. **Healing through one path.** As the damage path in slice 8: every place
   Showdown heals through `battle.heal` (battle.ts 2277-2319) goes through one
   function that runs `TryHeal` before and `Heal` after, with the healing
   effect. Places that call `pokemon.heal` or `sethp` directly stay direct.
   `TryHeal` and `Heal` are new events. Heal Block (9c) is the only listener
   in slice 9. Report the list of sites and which path each takes.
4. **`ModifyCritRatio`**, a new event at its call site in `getMoveHitData`
   (battle-actions.ts ~1694), with no listener in the base. Focus Energy (9c)
   and Scope Lens (9i) listen.
5. **Per-turn Pokemon state**, written everywhere Showdown writes it, read by
   no handler in the base. See the State table. A reader comes in a phase.
6. **Staleness and the Endless Battle Clause** (pokemon.ts 41-44, 1808-1820,
   1882, 1890-1900; battle.ts 1353-1354, 1780, 1820-1900). gen9ou's
   `Standard` includes `Standard AG`, which has `Endless Battle Clause`
   (rulesets.ts 16). The base adds the staleness state,
   sets `pendingStaleness` in `setItem` and clears it in `takeItem`, and
   makes `endTurn` run the clause's staleness check exactly. Today only the
   turn limit is checked (`Turn.hs` 207). Skill Swap (9c), Worry Seed (9c)
   and the restorative berries (Sitrus, 9h) set it. Nothing sets it in the
   base.
7. **Pre-added enum and record entries,** so that no two phases edit the same
   lines:
   - `MonStatus` gains `StatusSlp`. `Rule.hs`'s `StatusId` does not: 9b adds
     `Slp` with the condition, so no sleep move is accepted before it works.
     A cure (Lum, Heal Bell) cures any status by its id.
   - `CondId` gains one constructor for each new volatile, in a
     `-- slice 9` block with a comment naming its phase:
     `CConfusion`, `CAttract` (9b); `CHealBlock`, `CLeechSeed`, `CSaltCure`,
     `CCurse`, `CDestinyBond`, `CThroatChop`, `CSmackDown`, `CMagnetRise`,
     `CFocusEnergy`, `CStockpile`, `CPartiallyTrapped` (9c); `CLockedMove`,
     `CMustRecharge`, `CTwoTurnMove`, `CMeteorBeam`, `CSolarBeam`,
     `CSolarBlade`, `CPhantomForce` (9d); `CCounter`, `CMirrorCoat` (9f).
     Each phase writes its bodies. A constructor no phase uses is removed
     in 9j.
   - The State table's fields, defaulted.

### Decisions shared by every phase

- **State.** These additions are allowed. Anything else goes to the lead.

  | Where | Field | Meaning | Written by | Read by |
  |---|---|---|---|---|
  | `Mon` | `monTrapped :: !Bool` | `pokemon.trapped` | base | base (legal choices), 9c |
  | `Mon` | `monMoveThisTurnResult`, `monMoveLastTurnResult :: !MoveResult` | `moveThisTurnResult` and `moveLastTurnResult`: `undefined`, `null`, `false` or `true`, a four-valued type (battle-actions.ts 319-682; battle.ts 1691-1692; pokemon.ts 1567-1568) | base | 9c (Heal Block), 9f (Stomping Tantrum, Temper Flare), 9i (Metronome) |
  | `Mon` | `monNewlySwitched :: !Bool` | pokemon.ts 479, 1573; battle.ts 1690 | base | 9f (Payback) |
  | `Mon` | `monAttackedBy :: !(SV.Vector Attacker)` | `attackedBy`: source, damage, `thisTurn`, move, slot (pokemon.ts 941-960; battle.ts 1720-1727) | base | 9f (Avalanche); Berserk's `getLastAttackedBy` moves onto it |
  | `Mon` | `monStatsRaisedThisTurn`, `monStatsLoweredThisTurn :: !Bool` | battle.ts 2102-2103, 1695-1696; battle-actions.ts 141-142; pokemon.ts 487-488 | base (`boostMon`) | 9b (Alluring Voice), 9g (Burning Jealousy) |
  | `Mon` | `monActiveMoveActions :: !Int` | battle-actions.ts 158, 274; pokemon.ts 496 | base | 9g (First Impression) |
  | `Mon` | `monUsedItemThisTurn :: !Bool` | `usedItemThisTurn`, set in `useItem` and `eatItem`, reset at `endTurn` (battle.ts 1694) | base, 9h (`eatItem`) | 9h (Fling) |
  | `Mon` | `monStaleness`, `monPendingStaleness`, `monVolatileStaleness` | the three staleness fields (pokemon.ts 308-313) | base, 9c, 9h | base (`endTurn`) |
  | `Mon` | `monLastItem :: !Int`, `monAteBerry :: !Bool` | `lastItem`, `ateBerry` (pokemon.ts; set in `useItem`, `eatItem`) | 9h | 9h (Recycle) |
  | `Mon` | `monSpecies` changes | `formeChange` / `setSpecies` (pokemon.ts 1380-1470): species, types, stats, and an ability only where Showdown changes it | 9a | 9a |
  | `Side` | `sSlotConds :: !(SV.Vector CondEntry)` | `side.slotConditions[0]` (side.ts 466-512), field-condition ids | 9e | 9e |
  | status state | `slp`'s `time`, `startTime` in `esA`, `esB` | conditions.ts 47-82 | 9b | 9b, 9h (Chesto, Lum) |
  | volatile state `esA` / `esB` | each new volatile's keys (`time`, `trueDuration`, `layers`, `source`, `damage`, `slot`, `boundDivisor`, ...) | the condition's `effectState` | its phase | its phase |
  | ability state | Disguise's `busted` | abilities.ts | 9a | 9a |
  | item state | the Metronome item's `numConsecutive` and `lastMove` | items.ts | 9i | 9i |

  `hurtThisTurn` and `source.lastDamage` stay LATENT: their only readers
  (Assurance; Substitute's Gen 1 path) are not in scope. The keys an effect
  keeps in `esA` and `esB` are named in a comment at its body. A body that
  needs a third key goes to the lead.
- **Events.** A phase may add an event only where Showdown runs it, at the
  same call site and in the same order, with a comment naming the file and
  function. Expected:
  - 9a: `TakeItem` already exists. Disguise uses `Damage`, `CriticalHit`,
    `Effectiveness` and `Update`, which exist.
  - 9b: `BeforeMove` exists. `AnyAfterSetStatus` uses 8d's prefix.
  - 9c: `TryHeal` and `TrapPokemon` (base) listeners; `SetAbility`
    (pokemon.ts `setAbility`), if Worry Seed or Skill Swap reach it.
  - 9d: `Invulnerability` (battle-actions.ts `hitStepInvulnerabilityEvent`),
    `ChargeMove` (Power Herb), `LockMove` (base) listeners.
  - 9e: `Swap` (battle.ts 1609-1622, and `singleEvent('Swap')` from the
    conditions' `onSwitchIn`).
  - 9f: `RedirectTarget`, if Counter's or Mirror Coat's `onRedirectTarget`
    can change a target in singles. Report it if it cannot.
  - 9g: `MoveFail` (the move's own `onMoveFail`).
  - 9h: `TryEatItem`, `Eat`, `EatItem` (pokemon.ts 1790-1831),
    `FractionalPriority` (battle.ts ~2701; Queue.hs 77's LATENT note), and
    `SourceModifyDamage` for the resist berries if it does not exist.
    Berserk's `onTryEatItem` (Dex.hs 583-585) is restored.
  - 9i: `SourceModifyAccuracy` (Wide Lens), `ModifyCritRatio` (base) and
    the multi-hit count for Loaded Dice.

  Any other change to where sorts or draws happen goes to the lead first.
- **Request and turn loop.** Only the base changes `request`,
  `legalChoices`, the `Choice` type or `endTurn`'s structure. A phase that
  finds it needs another change there stops and reports it. 9d's locks use
  the base's `LockMove` path. Its `mustrecharge` runs Showdown's `recharge`
  move (moves.ts, num 0) from `acArg = -2`.
- **Bodies.** Native (`BNative`) unless an existing rule kind fits exactly.
  No rule kind is added in a phase. A pattern with three or more users
  across phases (the resist berries are within one phase) is reported to the
  lead for 9j.
- **Escape hatches.** Sleep Talk (9b) calls `useMove` on a random move of the
  user's, as Magic Bounce does on the reflected move. It is the third escape
  hatch, marked `-- ESCAPE HATCH: sleeptalk`. Future Sight's delayed hit (9e)
  runs `trySpreadMoveHit` from a slot condition's `onEnd`. If it cannot be
  written as an ordinary handler, it is the fourth, and the phase says so.
- **Ability and item tests.** As in slice 8: abilities through `hasAbility`,
  items through the dispatcher or one item helper. A phase must not read
  `monAbility` or `monItem` to decide behaviour.
- **Interactions.** Each phase must be exact against everything on main and
  slice 8, which its own pool supplies. Interactions between slice 9 phases
  belong to 9j. Where a phase can see one coming, it leaves a
  `-- LATENT(9x):` comment. Expected ones:
  - Lum and Chesto curing sleep and confusion (9h × 9b);
  - Sleep Talk calling a charge, locked or recharge move (9b × 9d);
  - Outrage's fatigue confusion (9d × 9b);
  - Heal Block against Wish, Rest, Leech Seed and Sitrus (9c × 9e, 9b, 9h);
  - Focus Sash against Disguise, multi-hit moves, Loaded Dice and confusion
    damage (9i × 9a, 9b, 9f);
  - Loaded Dice against Population Bomb and Triple Axel (9i × 9f);
  - Phantom Force against Hurricane, Smack Down and Air Balloon (9d × 9b, 9c,
    9i);
  - Power Herb against the charge moves (in 9d), and Mirror Herb or Weakness
    Policy against the boost moves (9i × 9g);
  - Throat Chop and Throat Spray against the sound moves (9c × 9i);
  - Skill Swap and Worry Seed against Disguise and Neutralizing Gas (9c × 9a,
    8f);
  - Fling, Bug Bite and Recycle against every new item (9h × 9i, 9a);
  - Destiny Bond and the self-destructing moves against the faint queue
    (9c × 9g);
  - the binding moves and Fairy Lock against a locked or charging move
    (9c × 9d).
- **Parallel work.** As in slices 7 and 8:
  - each phase keeps its additions to the shared lists in one block per list,
    headed `-- slice 9x`;
  - it does not reorder or reformat existing code;
  - it writes its findings only in its own subsection below.
- **Traces.** Each phase has `tools/oracle/gen-slice9x.js` and its own set,
  recorded from its own branch's `engine-pool`, with teams biased toward its
  mechanics, and every newly accepted species, move, ability and item on some
  team. JSON is recorded to `local/record/slice9x` and packed into
  `local/traces/slice9x` once it passes. 9j records one combined set from the
  stacked engine, aimed at the interactions above.

### Scope decisions

- **Formes.** The species gate (`Dex.hs` 654-657, and the same filter in
  `gen-slice0.js` 73) rejects every non-base forme. 9a drops the `forme`
  clause and keeps the rest: a battle-only forme is still not a team member.
  It also requires that a forme's `requiredItem` is supported. That accepts
  more formes than the whitelist's 14. 9a lists every newly accepted forme
  and reports any that needs a mechanic the engine lacks, before it accepts
  it. The old generators stay as recorded.
- **Sleep.** gen9ou has `Sleep Moves Clause` and `!Sleep Clause Mod`
  (config/formats.ts 75-76). The moves the clause bans (rulesets.ts
  1001-1008: Spore, Sleep Powder, Hypnosis, Yawn and the rest) stay rejected,
  so only Rest and Sleep Talk reach sleep, besides an item or ability.
- **Off-whitelist items with the same machinery.** 41 legal berries are off
  the whitelist. They cost only their bodies once the eat path exists, and
  each changes the pool. They are left out of slice 9. A later slice can take
  them.

### Showdown pointers (read the source; these are leads, not facts)

- Locks: pokemon.ts 965-1010 (`getLockedMove`, `getMoves`), 1104-1170
  (`getMoveRequestData`); side.ts 683-698 (`chooseMove`); battle-actions.ts
  337-352 (`runMove`); conditions.ts 253-285 (`lockedmove`), 287-330
  (`twoturnmove`), 364-377 (`mustrecharge`).
- Trapping and `endTurn`: battle.ts 1682-1790. Staleness and the clause:
  battle.ts 1820-1900.
- `slp`: conditions.ts 47-82. `confusion`: conditions.ts 162-197, with
  `getConfusionDamage` in battle-actions.ts. `partiallytrapped`:
  conditions.ts 222-250.
- Most new volatiles are the `condition` block of their move in
  data/moves.ts, not entries in conditions.ts: attract 706, healblock 8279,
  leechseed 10209, saltcure 15636, curse 3269, destinybond 3485, throatchop
  19396, smackdown 16958, magnetrise 10860, focusenergy 5977, stockpile
  17967, fairylock 5056 (a pseudo-weather), phantomforce 13312.
- Slot conditions: side.ts 466-512; battle.ts 518 (a fainted holder still
  runs them at `Residual`), 982-986, 1152-1168, 1609-1622. `futuremove`:
  conditions.ts 379-420. Wish 20922, Healing Wish 8354, Lunar Dance 10570,
  Future Sight 6397.
- Healing: battle.ts 2277-2319. Eating: pokemon.ts 1790-1831. Items:
  pokemon.ts 1860-1910 (`takeItem`, `setItem`).
- Per-turn state: battle-actions.ts 141-158, 274, 319-455, 575, 682, 1057;
  battle.ts 1690-1727, 2102-2103; pokemon.ts 479-496, 941-960, 1565-1576.

### 9-base findings

**Locks and the request.** `LockMove` is a priority event, and the engine already ran one: `Engine.Event.eventSort` and `eventFastExit` name the
events that sort with `compareRedirectOrder` and stop at the first returned value (`WeatherModifyDamage` was the only one). `EvLockMove` joined
both lists, so no new helper was needed: `Engine.Dispatch.getLockedMove` is `runEvent` on it, with no value (`RNone`, Showdown's `true`) read as
no lock and an `RText` id as the lock. It runs where Showdown asks: when the request is made (`endTurn`, below), when a move choice is queued
(`step`, for a legal choice only, so bad input still runs nothing) and in `runMove` after `BeforeMove`, where a lock skips the PP check and PP
deduction and `useMove` gets `fromPPless` (no Pressure PP: the source effect is `lockedmove`, which has no `pp`). `legalChoices` is pure and has
no `Dex`, so it cannot run the event: `Engine.Choice.hardLocked` reads whether the active Pokemon holds one of `Engine.Event.lockVolatiles`
(`CLockedMove`, `CTwoTurnMove`, `CMustRecharge`), which are exactly `LockMove`'s listeners. `getLockedMove` uses the same list to skip the event
for a Pokemon that holds none (exact: the event draws nothing; a property reads the dex's handler lists and fails if any other effect listens).
A new listener must be added to the list. A hard lock offers `move 1` alone,
no Tera and no switch; Struggle is the next case of the same guard (`mustStruggle`). `choiceActions` queues the locked move by id (slot found in
`monMoves`) or `acArg = -2` for `recharge`, which `runMovePrio` does not run: its `case` ignores any slot below -1, so -2 falls through to
`pure ()` (9d decides what `recharge` does; `Queue.moveInSlot` and Sucker Punch's `onTry` no longer read -2 as Struggle). A locked move that is
in no slot (Sleep Talk calling Outrage) has no slot to name and the choice is refused: LATENT(9d x 9b). Surprise: Showdown's `useMoveInner` also
sets `move.ignoreAbility = sourceEffect.ignoreAbility` for a locked use (battle-actions.ts 470-471), which would clear a move's own flag; noted
at `runMovePrio`.

**Trapping.** `monTrapped` is reset and `EvTrapPokemon` run for each active Pokemon in `endTurn`, at battle.ts 1742-1744's place (after the
attackedBy pruning, before the `fainted` skip), and a hard lock sets it at request time, where `getMoveRequestData` does (`endTurn` runs
`getLockedMove` for each active Pokemon after the clause). `legalChoices` offers no switch to a trapped Pokemon at a move request; a forced
switch is unaffected. `MaybeTrapPokemon` and the `FoeMaybeTrapPokemon` loop are not run (comment at `endTurn`): nothing on the whitelist listens
to them, `maybeTrapped` is not read by record.js's choices, and neither draws. `tryTrap` follows Showdown, which differs from the design's wording:
pokemon.ts 1630 calls `runTrappingImmunity()` (a Ghost type, gen >= 6), not `runStatusImmunity('trapped')`. No `hidden` value (no
`MaybeTrapPokemon` ability is on the whitelist).

**Heal sites.** All go through `battleHeal` (`TryHeal`, the early returns in battle.ts order, `Heal` after the HP is restored), with the target,
source and effect Showdown's `heal` defaults to: a move's `heal` (Recover and kin, `statusMoveHit`: a falsy result fails the move, with no
selfDrops); the weather heals, Shore Up, Jungle Healing, Lunar Blessing, Strength Sap (`moveOwnHitResult`); the drain heal of a damaging hit
(`hitTargetRest`) and of a hit on a Substitute (`hitSubstitute`: effect `EffDrain`, new, as `EffRecoil` is); Leftovers; Black Sludge on a Poison
type; Grassy Terrain's residual heal; Water Absorb; Poison Heal. Direct, as Showdown: Regenerator (`pokemon.heal`) and Pain Split (`sethp`).
There is no Shell Bell, Heal Block listener or other heal on the engine yet. `battleHeal` returns a Bool where Showdown returns the amount;
the one difference is a `TryHeal` result of exactly 0, which `runMoveEffects` counts as a success (no handler returns it).

**Per-turn state.** Written where Showdown writes it: `moveThisTurnResult` in `runMovePrio` (a BeforeMove stop and a PP failure write false;
LATENT(9d): a handler that returns null has no relay value yet), in `useMove` (undefined first, then the move's result unless the use wrote
null itself: battle-actions.ts 434-438; a nested use such as Magic Bounce's rewrites the bouncer's), and at the two nulls the engine models
(a Protect-style `TryHit` that returns NOT_FAIL, `RText ""`, and a side or field move that returns NOT_FAIL); `useMoveWith`, `sideMove`,
`statusMove` and `moveHitSide` now return the move's result for that (`moveHitSide` combines its effects' results as `combineResults` does).
`moveLastTurnResult` and `newlySwitched` at `endTurn`; both and `attackedBy` and `volatileStaleness` again in `clearVolatileTurnState`, which the
switch-out and the faint use (a Pokemon starts with `newlySwitched` true: the constructor calls `clearVolatile`). `attackedBy` is pushed after
the hit loop, where `gotAttacked` is called (battle-actions.ts 1055-1062), with the last hit's damage (`hitLoop` now returns it); `endTurn`
clears `thisTurn` and drops the entries of attackers no longer active (1720-1727). `statsRaisedThisTurn` and `statsLoweredThisTurn`: `boostMon`
after `AfterBoost`, from the capped table; `usedItemThisTurn`: `useItem`; all three reset at `endTurn` (not at turn 1) and when the Pokemon
leaves the field (battle-actions.ts 140-142); `activeMoveActions`: `runMovePrio`, and 0 at switch-in. Berserk's `getLastAttackedBy` now reads
`monAttackedBy` (same results: for a single-hit move the last hit's damage is the total; the parity corpus confirms it). Sites beyond the
design's, which phases write: `usedItemThisTurn` in Fling (moves.ts 5783) and Natural Gift (12599), `moveThisTurnResult` in Heal Block
(8304, 8344), `activeMoveActions--` in Sky Drop (16754). `pokemon.moveThisTurn` and `hurtThisTurn` are still not in the state.

**Staleness and the clause.** `Staleness` is `StaleNone | StaleInternal | StaleExternal`; `volatileStaleness` is a `Bool` (it is only
`'external'`). `setItem` sets `pendingStaleness` to internal (`RESTORATIVE_BERRIES.has('leppaberry')` is always true; external needs a source that
no call passes: Trick calls `setItem(myItem)` bare), `takeItem` clears it, `clearVolatileTurnState` clears `volatileStaleness`, and the eat path
(9h) promotes the pending one (`-- LATENT(9h)` above `useItem`, where the eat path belongs: pokemon.ts 1810-1819). `endTurn` builds `trappedBySide` and
`stalenessBySide` per side in battle.ts's order and runs `endlessBattleClause`: nothing through turn 100, the turn limit past 1000, then every
side stale with one external, then the switch test, then the berry-cycling losers (battle.ts 1820-1918), which it ends with a win for the foe of
the one loser or a tie. Details that are easy to get wrong: a trapped side breaks the `canSwitch` loop and leaves later entries unset, but
`every` skips holes and the broken entry is already false, so any trapped side makes the test fail; the loser test reassigns `berry` for each
Pokemon and only accumulates `cycle`, so it is "some Pokemon holds a berry and it or an earlier one cycles", in team order (`sSlots`). The loser test reads
`pokemon.set.item`, the item the Pokemon started with, from `sSetItems` on the `Side` (by orig, filled at team creation).

**Pre-added entries.** `StatusSlp` is in `MonStatus` (the parity snapshot's status-name case needed one line for it:
`test/parity/Compare.hs`). The 22 new `CondId`s need data for the table to build: fourteen are move `condition` blocks (`moveOf'` in `Engine.Dex`) and five are `conditions.json`
entries, `CMeteorBeam`, `CSolarBeam` and `CSolarBlade` have none in Showdown (`dex.conditions.get` gives `{exists: false}`),
so `Engine.Dex.conditionFor` makes them bare conditions. The property that every `CondId` is supported leaves out `Engine.Event.pendingCondIds`,
which each phase edits (its own line) when it writes its bodies. `nativeBody`'s keys for them are the phases'.

**Other.** The new events are `LockMove`, `TrapPokemon`, `TryHeal`, `Heal` and `ModifyCritRatio` (read in `getDamage` before the crit roll,
with `critDenominator` doing Showdown's clamp to 0..4). Three existing property tests masked a new field because a real change now shows in it:
Magic Bounce's holder (`moveThisTurnResult`), Sap Sipper (`statsRaisedThisTurn`), the item moves (`pendingStaleness`).

**Speed.** Against main the base measures about 8% slower on slice6 and slice8g (794 to 729 and 822 to 754 battles/s, three interleaved rounds,
`taskset -c 2`), over the 5% target. What was tried: the per-turn fields moved into one `MonTurn` record (`monTurn`, readers keep the Showdown
names, updates go through `modTurn`; +1.3%), the lock query guarded by `lockVolatiles` (+1.3%), and the `endTurn` reset and the slot enabling
merged into one update. Stubbing every lock query recovered about 5% before the guard; the ModifyCritRatio event costs nothing measurable.

### 9a findings

**The gate.** `Engine.Dex.speciesOf` drops the `forme` clause: a species is a team member when `num > 0`, it is not nonstandard, it is not
`battleOnly`, and its `requiredItem` is a supported item (Arceus lists `requiredItems`: one supported is enough). Shedinja stays special. The
generator takes the pool, so `gen-slice9a.js` checks it against the same filter in Showdown's data (`checkPool`); `gen-slice0.js` is unchanged. The pool
goes from 734 to 876 species and the whitelist from 88 of 102 to 102 of 102. A property (`speciesGate`) restates the rule from `species.json`.

*Newly accepted (142):* Alcremie's seven creams and swirls; Arcanine-, Avalugg-, Braviary-, Decidueye-, Electrode-, Growlithe-, Lilligant-,
Qwilfish-, Samurott-, Sliggoo-, Sneasel-, Typhlosion-, Voltorb-, Zoroark-, Zorua-, Goodra-Hisui; Articuno-, Moltres-, Zapdos-, Weezing-, Slowbro-,
Slowking-, Slowpoke-Galar; Meowth-Galar, Wooper-Paldea; the Alola formes of Diglett, Dugtrio, Exeggutor, Geodude, Golem, Graveler, Grimer, Meowth, Muk,
Ninetales, Persian, Pikachu, Raichu, Sandshrew, Sandslash, Vulpix; Pikachu-Hoenn, -Kalos, -Original, -Partner, -Sinnoh, -Unova, -World; Arceus-Ground
and -Water; Basculegion-F, Indeedee-F, Meowstic-F, Oinkologne-F; Basculin-Blue-Striped and -White-Striped; Calyrex-Ice and -Shadow; Deerling's three
seasons; Deoxys-Attack, -Defense, -Speed; Dudunsparce-Three-Segment; Enamorus-, Landorus-, Thundurus-, Tornadus-Therian; Gastrodon-East, Shellos-East;
Gimmighoul-Roaming; Greninja-Bond; Hoopa-Unbound; Keldeo-Resolute; Kyurem-Black and -White; Lycanroc-Dusk and -Midnight, Rockruff-Dusk; Magearna-Original;
Maushold-Four; Minior's six colours; Necrozma-Dawn-Wings and -Dusk-Mane; Ogerpon-Cornerstone and -Wellspring; Oricorio-Pa'u, -Pom-Pom, -Sensu;
Poltchageist-Artisan, Polteageist-Antique, Sinistcha-Masterpiece, Sinistea-Antique; Rotom-Fan, -Frost, -Heat, -Mow, -Wash; Squawkabilly's three
colours; Tatsugiri-Droopy and -Stretchy; Tauros-Paldea-Aqua, -Blaze, -Combat; Toxtricity-Low-Key; Ursaluna-Bloodmoon; Urshifu-Rapid-Strike; Vivillon's
nineteen patterns; Zarude-Dada. Each is data: the types, stats, gender and weight of its own species. The abilities that change a forme (Shields Down,
Battle Bond, Zen Mode, ...) are not supported, and the sets name their ability, so nothing else reaches them. The ones with their own code are below.

*Rejected, with the reason:* **Shaymin-Sky** (conditions.ts 92-94: a frozen Shaymin-Sky changes to Shaymin for good, and `setSpecies` recomputes the stats
from the set's EVs, IVs and nature, which a `Mon` does not keep; it needs the spread kept per Pokemon, as `sSetItems` keeps the items. Left for the
lead: add it and the forme is accepted). **Ogerpon-Hearthflame** (its Hearthflame Mask is not a whitelisted item; its Tera forme and Embody Aspect are in).
**Arceus** with any other plate, **Dialga-Origin**, **Palkia-Origin** and **Giratina-Origin** (the plate, orb or core is not supported).

**`formeChange`.** One helper, `Engine.Dispatch.formeChange dx a species source`, for a permanent change (pokemon.ts 1449-1518): the species, the
types of the new species (`setType`), the cached speed; then, unless the source is Disguise or Ice Face, the new species' first ability through
`setAbility(.., true)` (the old ability's End, a fresh state with the next effect order, the new ability's Start; none for a Pokemon with no HP), and
`baseAbility` becomes it. A Tera change (no source) leaves an ability with the `cantsuppress` flag alone (1509: Disguise), though `baseAbility` still
changes. `Engine.Turn.formeChangeTera` now calls it (it did the same by hand). The engine has no change that is not permanent, so `monSpecies` is the
base species too (the faint path's `regressForme` undoes a Tera forme). The stats are not recomputed (LATENT(9a)): every forme changed to here has its
species' own base stats. A change that is not permanent, and one with other stats (Shaymin-Sky), needs a `monBaseSpecies` and the spread.

**Disguise** (abilities.ts 969-1011), four handlers on an intact Mimikyu or Mimikyu-Totem: `onDamage` (priority 1) returns 0 for a Move's damage and sets
`busted` (the ability state's `esA`, 1); the 0 is falsy, so the event stops (no Sturdy or Berserk after it). `onUpdate` makes the formeChange to
Busted (permanent, ability kept, no `formeRegression`: a Busted Mimikyu stays Busted when it switches or faints) and then `damage(baseMaxhp / 8,
pokemon, pokemon, <the species>)` through `damageMon` with no cause (the species is no Move, Ability or Status). `onCriticalHit` returns false and
`onEffectiveness` returns 0, both unless the hit is on a Substitute (`bypasssub`, `infiltrates`) or `runImmunity(move)` fails. The crit handler is an
ordinary native on the event. The type chart is a pure function, so the effectiveness is read, not run: `Engine.Damage.hitTypeMod` is `moveTypeMod`
except against an intact Disguise (`disguiseGuards`, which checks the species, the ability as `hasAbility` and Mold Breaker as `suppressingAbility`),
and `modifyDamage` takes that value; Expert Belt, Solid Rock and Tinted Lens read it too. A property exempts Disguise from "nothing but moves listens to
Effectiveness". Because the hit's damage is then replaced by 0, neither handler changes a draw or a state in slice 9a; they matter to 9i's Weakness
Policy (`typeMod > 0`: no trigger on a Disguise hit) and Focus Sash. Surprise: a Mimikyu that Terastallizes keeps Disguise; and an Ogerpon whose ability
is Disguise (the sets name abilities freely) keeps it through its Tera forme change while `baseAbility` becomes Embody Aspect, so the next switch-in
starts Embody Aspect.

**Ogerpon.** The four formes share their base stats. `terastallize` and `formeChangeTera` pick the id as Showdown does (`battleOnly || id`, then `tealtera`
or `tera`). Embody Aspect (Wellspring, Cornerstone, Hearthflame) is Teal's handler with its own Tera forme and stat (SpD, Def, Atk), once per ability
state. Ivy Cudgel's `onModifyType` reads `species.name`, so Wellspring is Water, Cornerstone Rock, Hearthflame Fire, and Teal and every other Pokemon
keep Grass. Wellspring Mask and Cornerstone Mask: `onBasePower` `[4915, 4096]` when the holder's species id begins with `ogerpon<mask>` (the forme and its
Tera forme), and `onTakeItem(item, source)`, whose `source` is the event's target: an Ogerpon holder refuses, and so does an Ogerpon that would receive it
through Trick or Switcheroo (the single event names the receiver). A Magician or Pickpocket Ogerpon can take a mask from another species; Thief cannot (its second `singleEvent('TakeItem', yourItem, ..., source)`, moves.ts 19326, makes the mask refuse).

**The other items.** Earth Plate and Splash Plate: the type rule (`[4915, 4096]`) and `onTakeItem(item, pokemon, source)`: refused when the holder or
the taker is an Arceus (every forme is `baseSpecies.num` 493). Soul Dew: `onBasePower` for a Latios or Latias user and a Psychic or Dragon move. Light
Ball: `onModifyAtk` and `onModifySpA` (priority 1) doubled for any Pikachu forme (`baseSpecies.baseSpecies === 'Pikachu'`).

**Hyperspace Fury** (moves.ts 9165-9195): `onTry` fails for any user but Hoopa-Unbound (`species.name`), after the PP is paid; the Defense drop is the
plain `self.boosts`. The move has `breaksProtect`, which the engine did not model (the key was "not modelled"). **Added beyond the design:** the hit step
`hitStepBreakProtect` (battle-actions.ts 822-845, step 5, after accuracy and before the hit loop), in `useMoveWith` at that place: the target loses
banefulbunker, protect and spikyshield (the others are unsupported, and none has an `onEnd`) and, when one was there, `stall`; the side conditions of
the step (craftyshield, ...) are unsupported. `Rule.mrBreaksProtect` carries the key. It also lets in **Feint** and **Hyperspace Hole**, which had nothing
else against them: both are in the pool and in the set. 9d's Phantom Force and Shadow Force have the same key: the field, the step and the key in `ruleKeys`
are 9a's, to be reconciled in 9j. Ragingbull's `onModifyType` (Tauros-Paldea-Combat Fighting, -Blaze Fire, -Aqua Water) had been a no-op; it is written now
that the formes are species.

**Event points added beyond the list:** none; the hit step above is the one pipeline step. The state gained nothing.

**LATENT left:** `LATENT(9a)` in `formeChange` (stats not recomputed; 9c's `setAbility` is the general one), in the gate (Shaymin-Sky). Interactions with
later phases: Focus Sash and Weakness Policy against Disguise (9i; `hitTypeMod` is where the policy reads `typeMod`), Skill Swap and Worry Seed against
Disguise (9c: Disguise is `failskillswap`, its `cantsuppress` is read by `hasAbility`), Fling and Bug Bite against the masks, plates, Soul Dew and Light
Ball (9h: their `onTakeItem` and Fling data), Phantom Force and Shadow Force's `breaksProtect` (9d).


### 9b findings

**What it adds.** The `slp` status, Rest and Sleep Talk; the `confusion` volatile and the moves that start it (Hurricane, Strange Steam, Alluring
Voice; the same `volatileStatus: confusion` secondary also lets in Dynamic Punch, Psybeam and Water Pulse, which are off the whitelist); the
`attract` volatile with the Attract move (not on the whitelist; it cost one entry in `ownVolatileMoves`, one `onTryImmunity` body and nothing
else, so it is in), Cute Charm and Poison Puppeteer; and the sleep paths of Bad Dreams and Sweet Veil. Disguise is the only ability left.
Whitelist: 238 of 300 moves (+5), 84 of 85 abilities (+2). The set is `slice9b`, 1200 battles from `tools/oracle/gen-slice9b.js`.

**Sleep.** `Slp` is in `StatusId`, but `statusOf` still rejects the `status: 'slp'` key: the moves it would accept (Spore, Hypnosis, ...) are the
ones `Sleep Moves Clause` bans, and only Rest reaches sleep. The status state keeps `time` in `esA` and `startTime` in `esB` (the keys record.js
writes). `slp.onStart` draws `random(2, 5)`; `onBeforeMove` (priority 10) counts down and wakes at 0 with the move going on, else stops the move unless
it is `sleepUsable` (`mrSleepUsable`). Rest's `onHit` calls `setStatus('slp')`, not `trySetStatus`: it replaces any other status, so
`trySetStatusFx` is now `setStatusFx ... True` and Rest calls `setStatusFx ... False`. The start still draws `random(2, 5)`, and Rest then
overwrites both counters with 3. Rest's `onTry` fails (with no result of its own) when asleep, at full HP, with Comatose, Insomnia or Vital
Spirit; the heal goes through `battleHeal`. Facade no longer doubles for a sleeper (`status !== 'slp'`), and `hasAbility` reads Early Bird in the
counter (not on the whitelist). Bad Dreams reads `StatusSlp`. Sweet Veil blocks Rest (its `onAllySetStatus` sees `slp`), and so do Electric and Misty
Terrain; the set reaches all three, and Bad Dreams with and without Magic Guard.

**Sleep Talk** is ESCAPE HATCH: sleeptalk. Its `onTry` needs a sleeper (or Comatose). Its `onHit` draws `sample` over the slots whose move has no
`nosleeptalk` flag, always one `random(n)` draw (also for one candidate), then `useMove`. The body returns `HitCallMove` to `statusMoveHit`, which runs
the nested use there, where `useMove` lives. Details of the nested use that Showdown does and are easy to miss:
- it is called by a move with `pp`, so `DeductPP` runs for the called move's Pressure targets and the extra PP comes off Sleep Talk's slot
  (`PPSource`, `PPOf`; battle-actions.ts 540-551). Magic Bounce's and a lock's use have no `pp`: `PPNone`;
- the called move takes Sleep Talk's priority and `pranksterBoosted` (474-476): a Prankster Sleep Talk calls a priority-1 move. The Tera 60 floor must
  read `dexMove.priority` (battle-actions.ts 1717), not the move in use's; `teraFloor` (Damage.hs) did read the move in use's, which only mattered
  once a move could carry another's priority. Trace slice9b-437 caught it. Psychic Terrain's `TryHit` does read `move.priority`, and still does;
- Libero and Protean ignore `callsMove` (Sleep Talk itself), not the called move (`mrCallsMove`);
- it sets `moveThisTurnResult` through `useMove`, and the outer use keeps that result. It does not set `lastMove`, deduct the called move's PP or
  run `BeforeMove`.

**Confusion.** `confusion.onStart` draws `random(min, 6)`, `min` 3 when the move that added it is Axe Kick (the Start event now carries the move: 9g's
Axe Kick needs nothing more); the volatile keeps `time` in `esA` (record.js writes it for volatiles too). `onBeforeMove` (priority 3): count down, at 0
the volatile goes and the move goes on; else `randomChance(33, 100)` and a self-hit that ends the move. The self-hit is
`getConfusionDamage` (battle-actions.ts 1908): it rolls (`random(16)`, through `randomizer`), is typeless with base power 40, and uses the 16-bit
base damage. The two `calculateStat` calls run `ModifyBoost` on the Pokemon, and Showdown sets `this.activeTarget = pokemon` first, which makes
Unaware (`onAnyModifyBoost`) leave both stages alone; the engine's Unaware reads the move in use, so the two events run with none in use. The damage goes
through `damageMon` with the move cause and a pseudo-move `confused` (a one-hit Move for Berserk's `multihit` test), so Sturdy, Endure and Magic Guard
all see a Move, as in Showdown. Hurricane's weather `onModifyMove` already existed (Thunder's body). The secondary is `EConfuse`, an `Effect`
constructor like `EFlinch`; `addVolatileSrc` is `addVolatileFx` with the source and the move (`TryAddVolatile` and `Start` get them). Misty Terrain
already blocked it and is exact. Alluring Voice's `secondary.onHit` is `ESecondaryHit` and a new pseudo-event `EvSecondaryHit` ("not an event", as
`durationCallback`), named `secondary.onHit` in the export; `moveSecondaryHit` runs it for the secondary that rolled. Burning Jealousy (9g) and
Throat Chop (9c) can use it: they add a body under `moveBodies` and nothing else. Poison Puppeteer's `onAnyAfterSetStatus` needs a Pecharunt as
the source, the holder as the source, a Move as the effect: Baneful Bunker's contact poison passes the move `getActiveMove('Baneful Bunker')`
(data/moves.ts 1021), so it counts, and `NBanefulBunkerTryHit` now gives the move cause (trace slice9b-487).

**Attraction.** The volatile keeps its source in `esA` as side * 8 + position ('actorCode'). `onStart` fails unless the genders are a man and a woman (the
`Attract` event has no whitelisted listener: Destiny Knot is not on it), `onUpdate` removes it when the source has left play, `onBeforeMove`
(priority 2) draws `randomChance(1, 2)`. The move's `onTryImmunity` is the same gender test and now takes the user (`moveTryImmunity`). Cute Charm
draws on every contact hit (as Static) and adds the volatile with the holder as source. A Magic Bounce holder sends Attract back, which works with no code.

**Events.** Added beyond the design's list: `EvSecondaryHit` (above). `TryAddVolatile` now receives the source and effect `addVolatile` was
given (Showdown passes them); nothing on the whitelist listens by source.

**Parity compare.** `test/parity/Compare.hs` had to learn the new state: `statusState.time` and `startTime` for a sleeper (and for a Pokemon that
faints asleep: faint and the `''` after it leave the state alone, as they leave toxic's stage; only sleep sets `esB`, so it tells the two apart), and
`time` in `volatileKeys` for confusion. `unmodelled` no longer calls those keys unmodelled. Without this no trace of a sleeper or a confused Pokemon can
pass (record.js writes the keys, and the compare called them unknown); the change only adds comparisons. It is on its own commit, `slice9b-compare`,
for the lead to take or replace.

**Latent** (all resolved by 9j, below). Sleep Talk's `charge` flag filter, a called locked or recharge move, and the fatigue
confusion of Outrage (log only). `LATENT(9c)`: Heal Block against Rest. 9h: Lum and Chesto cure sleep by id; Lum's confusion cure is theirs
(`LATENT(9b)` is therefore only a pointer: confusion exists now). 9i: Mental Herb cures attraction through `onUpdate`. 9g: Axe Kick's confusion needs
nothing from 9b. Interactions found: Sleep Talk calling Facade (no doubling), Pressure, Prankster and Libero (all in the set), a Terastallized sleeper
(Tera floor), a Prankster Sleep Talk into a Dark type, Focus Sash against confusion damage (9j: the sash fires, conditions.ts 193 makes the confusion hit's effect a Move).

**Tests.** `sleepPlayouts` (`genSleepTeams`, both tiers): the invariants of `checkBattle` (a sleeper's `time` and `startTime`, a confusion counter of
1 to 5, an attraction's source on the other side with the other gender, no sleep state outside sleep, a faint or a replaced faint) and of `checkStep`
(a sleeper's counter does not go up and it loses PP only in Sleep Talk's slot, except a side that used Rest, which wakes and rests in one move; a confusion
goes down by at most one a step: it can start again after it ends). Covers: asleep, woke, chose Sleep Talk, confused, a confusion ended, attracted.
`movesSupported` drops the export's duplicate `secondaries.0.onHit`. The set's generator tallies each branch (Rest failing at full HP, asleep, under
a terrain or Sweet Veil, replacing a status; Sleep Talk awake and asleep, under Pressure, with Prankster, Facade, Libero; Bad Dreams on a sleeper;
the confusion's draws, self-hit, KO, Magic Guard, Berserk, Misty Terrain, Substitute; Alluring Voice with and without a raised stat; Attract's gender
failure, stopped and free turns, removal by a switch, a bounce, Cute Charm; Poison Puppeteer on Pecharunt and on others).

### 9c findings

**What 9c adds.** Eighteen moves: Psychic Noise, Curse, Salt Cure, Destiny Bond, Infestation, Whirlpool, Fire Spin, Magma Storm, Leech Seed, Magnet Rise, Smack Down,
Throat Chop, Focus Energy, Stockpile, Fairy Lock, Heal Bell, Skill Swap and Worry Seed (233 to 251 moves). The bodies of the eleven volatiles and `partiallytrapped`
are `runNative9c` in `Engine.Dispatch`; the move bodies that run at a call site are in `moveTry`, `moveTryImmunity`, `movePrepareHit`, `moveStatusTryHit`,
`moveOwnHit` and `singleMoveEvent`. Set slice9c: 1500 traces (see the commands at the end).

**Rules.** No rule kind is added. `EOwnVolatile` now also stands for a damaging move's primary volatile (Smack Down, the binding moves: added in `hitTargetRest`, each
hit, before the move's own onHit) and for a secondary's volatile (Psychic Noise, Salt Cure, Throat Chop: `applyEffect`). `Engine.Event.moveVolatile` names the condition: the
move's own id, except the binding moves (`partiallytrapped`) and Psychic Noise (`healblock`). Throat Chop's secondary is `{chance: 100}` plus an `onHit` that is
`target.addVolatile('throatchop')`, so the translation reads it as the same effect and `Engine.Dex.moveOf` leaves its two `secondary.onHit` handler names without a body.
Two vocabulary entries are new and small: the target `TargetAllyTeam` (`allyTeam`, Heal Bell: `tryMoveHit` like a side move, but `runMoveEffects` reaches its own `onHit`,
not `onHitSide`, battle-actions.ts 1332-1342) and the flag field `mrHeal` (`flags.heal`, which Heal Block reads; the drain moves have it too, so Heal Block stops them in
`BeforeMove`). `Condition` gains `cnFailSkillSwap`.

**Volatile state** (only 'esA', 'esB' and the duration): Leech Seed 'esA' is the source's side (`sourceSlot`; singles has one position); `partiallytrapped` 'esA' is the
source (side * 8 + position), its divisor is always 8 (Binding Band and Grip Claw are not on the whitelist); Stockpile 'esA' is the layers and 'esB' is
def * 4 + spd, the counts of the stages that moved (`effectState.def` and `spd`, negated), so it needs no third key. The others keep no state. `volatileKeys` in
test/parity/Compare.hs gets one line for Stockpile's `layers` (record.js keeps it): see "For the lead".

**Plumbing.** `addVolatileSrc` is `addVolatile` with the source, the move and the effect (pokemon.ts 1990-2040): they reach `TryAddVolatile`, `Restart`, `Start` and the new
`durationCallback` step, which can draw (partiallytrapped's `random(5, 7)`, after the state exists and before `Start`). `removeVolatileFx` runs the `End` event (Stockpile's
`onEnd` gives the stages back; nothing reaches it yet: Spit Up and Swallow are not on the whitelist). `setAbility` follows pokemon.ts 1930-1976 (the `cantsuppress` test,
`SetAbility`, the old ability's `End`, a fresh state with the next `effectOrder`, `Start`; `baseAbility` stays, so a switch-out puts the old one back), and `skillSwap` battle.ts
1325-1359 (`failskillswap`, both `SetAbility` events, both `End`s, then the exchange with fresh states, `volatileStaleness`, and the two `Start`s: Intimidate runs for its new
holder). `isGrounded` reads Smack Down (grounded, first) and Magnet Rise (after the Flying type and Levitate). Rapid Spin and Mortal Spin now remove Leech Seed and the trap
from the user (the LATENT of slice 4c).

**Event points added beyond the design's list**, each at Showdown's call site: `SetAbility` (pokemon.ts 1942; battle.ts 1334, 1336), `Faint` (battle.ts 2599: `resolveFaints`
runs it after the faint is counted and before the `End` events, gen >= 5) and `MoveAborted` (battle-actions.ts 307, when `BeforeMove` stops a move). `resolveFaints` now reads
the faint queue as it runs (`while (this.faintQueue.length)`), so a faint queued by a `Faint` handler (Destiny Bond: `source.faint()`) is taken in the same call, forces the win
check (battle.ts 2635-2639), and `AfterFaint` and the win check use the last entry taken. Also: a falsy `ModifyMove` result ends `useMoveInner` (battle-actions.ts 504-506; Heal
Block's and Throat Chop's `onModifyMove`, reachable only by a called move, so only 9b's Sleep Talk), and `moveStatusTryHit` now takes the target and returns the move, because Curse's
`onTryHit` edits it.

**Surprises** (Showdown source):
- Substitute's `onStart` deletes `partiallytrapped` (data/moves.ts 18342-18345), so a Substitute frees the Pokemon; the first recording found it.
- `partiallytrapped.onResidual` ends the trap with no damage when the source has `activeTurns` 0 (conditions.ts 238): a turn-1 lead's Fire Spin ends at the first Residual.
- A non-Ghost Curse is `move.target = 'self'` from `onModifyMove`, and `onTryHit` replaces its volatile and `onHit` with `self.boosts`, which `selfDrops` rolls `random(100)` for
  (battle-actions.ts 1383-1388): a status move with a draw.
- Heal Block stops the drain moves (they carry `flags.heal`) before they run, so `TryHeal` fails a drain only for a called move. A Psychic Noise on a blocked Pokemon neither renews
  nor fails (`onRestart` returns), and Heal Block's `onStart` writes `source.moveThisTurnResult = true`, which `useMove` then keeps (battle-actions.ts 436-438).
- Heal Bell's Soundproof and Good as Gold branch (data/moves.ts 8250-8256) cannot act in singles: the one active ally is the user, which is exempt, and a benched Pokemon has no
  ability in play (`ignoringAbility`). Every benched Pokemon with HP and a status is cured.
- Worry Seed's `onTryHit` (`cantsuppress`) cannot fail for an ability the engine accepts: Disguise is the only whitelisted one. Its `onTryImmunity` reads the raw `ability`.
- `skillSwap` and `setAbility` give the new ability a fresh state with the next `effectOrder`, and a Libero or Protean holder keeps the type it took after the ability is
  swapped away (types stay until the Pokemon leaves the field): the property suite's types and Dauntless Shield invariants allow it when Skill Swap or Worry Seed is in play.

**Interactions with main** (the set meets each): Magic Bounce against Leech Seed and Worry Seed (`reflectable`), Substitute (Leech Seed, Worry Seed and Smack Down are stopped, Skill
Swap, Curse, Throat Chop and Psychic Noise are `bypasssub`), Magic Guard against every residual here and Leech Seed's heal, Leftovers and Black Sludge under Heal Block, Levitate
and Flying types against Smack Down and Magnet Rise (and Spikes, Stealth Rock and Toxic Spikes against a risen Pokemon), Neutralizing Gas and Intimidate through Skill Swap,
Soundproof against the sound moves, Good as Gold against the status moves, and trapped switch requests (the binding moves, Fairy Lock, a Ghost type that is not trapped).

**LATENT comments left:** `LATENT(9a)` Disguise at Worry Seed; `LATENT(9b)` Insomnia's handlers, Rest and Sleep Talk against Heal Block's `onModifyMove`; `LATENT(9d)` a locked or
charging move under a trap, and Phantom Force and Fly against Smack Down; `LATENT(9e)` Wish against Heal Block, and a Future Sight hit against Destiny Bond; `LATENT(9g)` Explosion and
Memento against Destiny Bond; `LATENT(9h)` Sitrus Berry against Heal Block; `LATENT(9i)` Mental Herb (its `conditions` list holds `healblock`), Throat Spray, Air Balloon and Iron Ball
against Smack Down and Magnet Rise. Gravity, Ingrain, Telekinesis, Persistent, Grip Claw, Binding Band and the G-Max trapping are not supported (comments at their clauses).

**For the lead.** (1) test/parity/Compare.hs `volatileKeys` has one new line, `"stockpile" -> [("layers", SInt (esA vs))]`: record.js records `layers` for the volatile, and without the line
every Stockpile trace fails. It makes the compare stricter, not looser; the brief lists test/parity as read-only, so the line is yours to keep or to move. (2) Skill Swap and Worry Seed
use the same `setAbility` that 9a needs for Disguise's forme change; `formeChangeTera` (Turn.hs) still has its own copy of the same steps, which 9a or 9j can replace.
(3) The engine's pool and 9b: Worry Seed makes Insomnia a held ability, which is unsupported and so has no handlers (see LATENT(9b)).

**Commands.** `cabal run -v0 engine-pool > local/traces/slice9c-pool.json`; `node tools/oracle/gen-slice9c.js local/record/slice9c 1500 local/traces/slice9c-pool.json`;
`cabal run -v0 trace-pack -- pack local/record/slice9c local/traces/slice9c --jobs 1`.

### 9d findings

**What it adds.** Six whitelisted moves (Outrage, Hyper Beam, Meteor Beam, Solar Beam, Solar Blade, Phantom Force) and Power Herb: moves 233 to 239 of
300, items 37 to 38 of 71. The rule vocabulary is general, so the engine also accepts twelve moves that are off the whitelist and share the
mechanic: Petal Dance, Thrash and Raging Fury (`lockedmove`), Giga Impact, Blast Burn, Frenzy Plant, Hydro Cannon, Prismatic Laser, Roar of Time and
Rock Wrecker (`mustrecharge`), and Feint and Hyperspace Hole (`breaksProtect`). Their sets of traces pass with the others (the set has all 18).

**The locks.** `lockedmove`, `mustrecharge` and `twoturnmove` listen on the base's `LockMove` and are in `lockVolatiles`. State keys (at most two,
as the design allows): `lockedmove` keeps `trueDuration` in `esA` and the move in `esB`; `twoturnmove` keeps the move in `esA`; `mustrecharge` and the
charge moves' volatiles keep only a duration (phantomforce's is 2; `meteorbeam`, `solarbeam` and `solarblade` have none).
`test/parity/Compare.hs` compares the recorded `move` key for the first two (see "Needs the lead" below).

**Running Recharge** (`acArg = -2`), from `runMove` line by line (battle-actions.ts 269-320). `getActiveMove('recharge')` is the copy of
`{name: 'recharge', exists: false}` (dex-moves.ts 666-669): priority 0, no type, no category, no flags. `runMove` does this with it: `activeMoveActions++`;
`getTarget` (the foe, no draw); `OverrideAction` (Encore returns its move, which changes nothing it reads below: no state, no draw, so the event is not
run); `setActiveMove`; `BeforeMove`, where mustrecharge (priority 11, the first handler of any BeforeMove) logs, removes itself and returns `null`, which
ends the event with nothing else run; `MoveAborted`; `clearActiveMove`; and `moveThisTurnResult = null`. It writes `activeMoveActions` and
`moveThisTurnResult` (null) only: no PP (`deductPP` comes after BeforeMove), no `lastMove` (`moveUsed` comes after it). The queue entry has priority 0
(`Engine.Queue.moveInSlot`: a move with no category or type is read by no ModifyPriority handler). The engine runs the same path with Struggle's data
under the id `recharge` as the placeholder move. A recharge turn whose BeforeMove passes cannot happen: the handler is the one volatile that locks.
Sucker Punch against a recharging target fails (`target.volatiles['mustrecharge']`), as the base wrote it.

**BeforeMove returns null.** Showdown tells `null` from `false` here: `moveThisTurnResult = willTryMove` (battle-actions.ts 319). A new relay value
`RNull` (falsy) carries it; `runMovePrio` writes `MoveNull` for it and `MoveFalse` otherwise, and runs `MoveAborted` first. The `TryMove` result of a
charge turn is `null` the same way (battle-actions.ts 434-438: `useMove` keeps what the use wrote).

**Outrage.** `lockedmove.onStart` draws `random(2, 4)` (`roll 2 4`). The lock ends by the `AfterMove` at `duration === 1`, by the `End` at duration 0
at the Residual (which now runs the volatile's `End` event: `removeVolatileEnd`, pokemon.ts 2057-2068), by sleep at the Residual (a plain delete with no
`End`; no sleep is accepted until 9b) and by Protect's reset (`duration === 2`; moves.ts 1015, 13996, 17569: unreachable in singles, because a lock is
restarted to 2 only by a hit that comes after the TryHit, but written). A miss does no self drop, so there is no restart and the lock ends at the
next `AfterMove`. `onEnd` adds `confusion` when `trueDuration <= 1`.
LATENT(9b): confusion has no body in this branch, so that call runs only when `CConfusion` is supported (`cnSupported`): 9b removes it from
`pendingCondIds` and it goes live, with the lockedmove condition as the source effect (`cEffect`) that confusion's `onStart` reads. Until then a battle
in which a lock ends by itself diverges from Showdown. The generator records such a battle again with the turn limit set just before the turn that made
the confusion (read off the log, because a confused Pokemon that faints in the same turn is never seen confused at a decision point). A third of the
set is cut that way. The lock's end and the confusion are verified by 9j's set.

**The two-turn moves.** `TryMove` (`singleEvent` on the move, then `runEvent`) runs in `useMoveInner` after the Pressure PP and before the target checks
(battle-actions.ts 539-546): a charge move charges against a target that has fainted. The move's `onTryMove`: the second turn finds its own volatile
(`removeVolatile(move.id)`, which ends the charge) and goes on to hit; the first turn raises Special Attack by one for Meteor Beam, goes on to hit at once
for Solar Beam and Solar Blade under sun or desolate land (and no `ChargeMove` event, so no Power Herb), runs `ChargeMove` (Power Herb uses itself and
returns false: the move hits at once), and else adds `twoturnmove` (source the defender, effect the move) and returns null. `twoturnmove.onStart` adds the
move's own volatile, then runs `PrepareHit` (Libero and Protean change type on the charge turn). It ends at the Residual of the second turn (duration 2),
and its `onEnd` removes the move's volatile. `onMoveAborted` ends it when a BeforeMove handler (paralysis, flinch, Taunt, Choice lock) stops the second turn.
Solar Beam's and Solar Blade's `onBasePower` halves them in rain, sand, hail and snow.
LATENT: `volatiles[move].targetLoc` is not in the state (singles has one target); a charge move called by another move (the `effect.sourceEffect` branch)
is LATENT(9b): Sleep Talk lacks the flag only for Meteor Beam.

**Phantom Force.** Its volatile has `onInvulnerability: false`, a constant that the export does not list under `handlers` (like Shell Armor's
`onCriticalHit`), so `Engine.Dex.effectFor` adds the name and `nativeBody` gives `BConst (RBool False)`; so for mustrecharge's `onLockMove: 'recharge'`.
`Invulnerability` is step 0 of `trySpreadMoveHit` (battle-actions.ts 687-706, before TryHit, sorted left to right): a `false` result is a miss with no
accuracy draw. A Poison-type Toxic user skips it. No Guard returns 0, which is no `false` (not supported). `isSemiInvulnerable` now reads the
`phantomforce` volatile, so the terrain handlers, Magic Bounce, and `earthquake` and Dragon-move clauses that ask it are live. `breaksProtect` is a rule
(`mrBreaksProtect`) and `hitStepBreakProtect` (820-846) runs after the accuracy check: it removes `protect`, `spikyshield` and `banefulbunker` (with
their `End`), then deletes `stall` if one broke. Phantom Force has no `protect` flag, so it passes the Protect check by the flag and breaks the volatile
afterwards. LATENT: Crafty Shield, Mat Block, Quick Guard and Wide Guard are not supported, so no side condition is removed.

**Events added.** `Invulnerability`, `ChargeMove` and `LockMove` (base) are the design's. Beyond the design's list: `TryMove` (battle-actions.ts 539-546)
and `MoveAborted` (313-314), each at its call site in order. `EvInvulnerability` sorts left to right.

**Rules and vocabulary.** `Effect` gains `ELockedMove` and `EMustRecharge` (a damaging move's self effect, run by `hitEffects`: no chance draw, as
`self.boosts` has none, and `selfDrops` runs for a hit on a Substitute too); `MoveRule` gains `mrBreaksProtect` (copied from 9a's e68f32f, identical:
the lead merges the one field); `Relay` gains `RNull`. `addVolatileFull` passes a source and a move to `Start` and `Restart`; `removeVolatileEnd` is
`pokemon.removeVolatile` with its `End`. The Residual end of a volatile now uses it for every volatile (the older ones' `End` only logs, so nothing changes).
The flag `recharge` is inert; 9j translated `charge` (`mrCharge`), which Sleep Talk's filter reads (moves.ts 16889): Sleep Talk never calls a charge move.

**Interactions on main.** Encore and Choice lock against a locked move: a hard lock is offered `move 1` alone, so neither disables a slot (the base),
and the playout checks of 7c and 7f skip a hard-locked Pokemon for that reason. The recharge turn writes no PP, so an Encore that outlives it finds the
same PP. A Choice item locks on the charge turn (`ModifyMove` runs) and BeforeMove of the second turn finds the same move.
Left for 9j, and built there: Phantom Force against Hurricane (9b), Smack Down (9c) and Air Balloon (9i); Power Herb is in; Sleep Talk calling a locked or
recharge move (9b; never a charge move); the binding moves and Fairy Lock against a lock (9c); Quick Claw against the recharge action (`FractionalPriority`, 9h).

**Needs the lead.** (1) `test/parity/Compare.hs` is edited, two lines in `volatileKeys` (`lockedmove` and `twoturnmove` compare the recorded `move` key
from `esB` and `esA`), as 7c did for `encore`: record.js keeps `move` for any volatile that has it, so without them every trace with a lock fails. It
only adds a comparison. (2) The twelve extra moves above enter the pool; the long tier's coverage check needs the 9j set or any later one to list them.

**Tests.** `Playout.checkBattle` holds each 9d volatile to its state (durations, the move it names, the pairing of `twoturnmove` with its move's
volatile at a move request, a hard lock that traps) and the offered moves of a hard-locked Pokemon. `lockStepOk` (in `checkStep`): a recharging
Pokemon spends no PP, keeps its last move and has a null move result; a locked move and a charge's second turn cost no PP; a charge is gone at the next
move request. `genLockTeams` and `lockPlayouts` (both tiers; six covers, each with a true rate of 24 to 45 percent against a threshold of 4 to 8).
The base's `trapAndLock` discards a Pokemon that is already trapped or hard-locked (the base had none).

**Set.** `slice9d`, 1200 battles from `gen-slice9d.js`: 15 percent Outrage and kin, 13 recharge, 17 charge, 10 Phantom Force, 8 Choice item, 9 Encore or
Taunt, 8 flinch, 20 random. About 35 percent are cut before a fatigue confusion.

### 9e findings

**What it adds.** Slot conditions, `sSlotConds` on `Side` (singles has one slot, so it is the vector of `slotConditions[0]`), with `EffSlotCond` and
`OwnSlot`, and four moves: Wish, Healing Wish, Lunar Dance and Future Sight. The condition ids share the field-condition table (`dxFieldConds`): the
three moves' `condition` blocks (the key `slotCondition`, whose value `'Wish'` is read as `toID`) and `futuremove` from `conditions.json`. Their
handlers are the plain `on<Event>` ones; `Engine.Dispatch.addSlotCondition` and `removeSlotCondition` follow side.ts 466-512. The new event is `Swap`
(only `singleEvent('Swap')` from `onSwitchIn`: `swapPosition` is doubles). `MoveRule` gained `mrSlotCondition`, `mrSelfdestructIfHit` and
`mrFutureMove` (the `futuremove` flag): fields of the translation, not a rule kind. Report for the lead: 9g's `selfdestruct: 'always'` meets
`mrSelfdestructIfHit` in `Rule.hs` and `statusMoveHit`; the two should become one field when the phases merge.

**Collection.** `slotHandlersOnto` adds a slot's conditions to a Pokemon's own handlers, last (after status, volatiles, ability and item, as battle.ts
1152-1168 has it), for the Pokemon at the head of `sSlots` only: the active one, or the fainted one that has not been replaced. Their sort key is
`resolvePriority`'s: subOrder 3 (battle.ts 984-988, below hazards' 4 and abilities' 7), the holder's speed, and for `SwitchIn` the state's
`effectOrder`, which `addSlotCondition` takes from the counter. `eventHeard` knows them. `fieldEvent` differs for them in two places: a fainted holder's
slot condition still runs (battle.ts 518-520), and there is no in-place check (546: `!handler.state.isSlotCondition`). A slot condition has no duration.

**The state keys** (two slots, so nothing is stored that the engine can derive):
- Wish: `esA` the amount (`source.maxhp / 2`, which `battle.heal` truncates, and makes 1 when it is at most 1: so `max 1 (maxhp quot 2)`), `esB`
  `startingTurn`. The source is only logged, and the slot is the holder's.
- futuremove: `esA` `endingTurn` (`(turn - 1) + 2`, not truncated), `esB` the user (`playerIx * 8 + orig`). `move` is Future Sight (Doom Desire is
  Past), `targetSlot` the holder's slot.

**Turn arithmetic.** `getOverflowedTurnCount()` is `(turn - 1) mod 256`. Wish lands at the first residual where it exceeds `startingTurn`: the turn
after its use, but never for one made on turn 256 (the count wraps to 0). Future Sight's residual returns while the count is below `endingTurn`, which
is not wrapped: from turn 255 it never comes due. The generator's `overflow` kind plays 250 turns of switches to reach this.

**Healing Wish and Lunar Dance.** `onSwitchIn` runs `singleEvent('Swap')`, whose `onSwap` heals a Pokemon that is below its maximum HP or has a
status (Lunar Dance: or has a move short of PP), with `target.heal(maxhp)` (no `TryHeal`, so Heal Block does not stop it: the base's note for 9e) and
`clearStatus()`, and ends the condition; otherwise it waits, for any later switch-in. It runs before hazards and abilities (subOrder), and for a fainted
holder it does nothing. The user faints by `selfdestruct: 'ifHit'`, which `runMoveEffects` (battle-actions.ts 1346) tests with `damage[i]` still
undefined: so the user faints even when the condition could not be added (a second Healing Wish on a slot that waits), and only a failed `onTryHit` (no
one to switch to: NOT_FAIL, handled in `moveStatusTryHit`) saves it.

**Future Sight: the delayed hit is the fourth escape hatch (`-- ESCAPE HATCH: futuremove`).** It cannot be an ordinary handler: `futuremove.onEnd`
runs `trySpreadMoveHit`, which lives in `Engine.Turn`, above the dispatcher. `futuremove.onResidual` returns the relay `RFutureMoveDue`;
`Dispatch.fieldEventWith` sees it and removes the condition with the hit that `Turn.runAction` passes in (`futureHit`), and `futureMoveEnd` does the
rest of `onEnd`: no hit when the holder has fainted (or is the user), the move built as `new Move(data.moveData)` (the dex move with no callbacks,
`bareEffect`, and `ignoreImmunity: false`, so a Dark target is immune), Infiltrator's and Normalize's changes from the user's current ability, the hit
itself (`useMoveWith'`, Showdown's `trySpreadMoveHit` from `Try` on: the user may be benched or fainted), a Life Orb call on the item alone while the user
is in play, then `activeMove = null` and `checkWin`. The setup turn is `futureSightMove`: `onTry` returns NOT_FAIL, so the move succeeds with no
`PrepareHit`, accuracy, damage or `moveThisTurnResult` of null, and a slot that has one fails it. Surprises: `getMoveTargets` keeps a fainted target for a
`futuremove` move (pokemon.ts 859), so Future Sight is set on a slot whose Pokemon has just fainted; `useMoveInner` runs no
`AfterMoveSecondarySelf` for it (battle-actions.ts 604), and the delayed hit is not `useMoveInner` either, so the engine's own call is skipped
for `mrFutureMove` and the Life Orb call is the condition's; Libero, Protean and Eject Button skip the flag (their LATENT notes are resolved).
A Residual that knocks out the holder ends the step at the switch request, before `endTurn`; a hit that ends the battle leaves any faint it queued
(the user's Life Orb) unresolved, as `resolveFaints` returns once the battle has ended (battle.ts 2571).

**Properties.** `slotPlayouts` (over `genSlotTeams`) with the slot invariants of `checkBattle` (an id once, the orders increasing, only the four, the
Wish and future-move state bounds, a waiting Healing Wish only after a faint) and of `checkStep` (a Healing Wish or Lunar Dance goes only when the
Pokemon in the slot changed, a Wish or Future Sight only when the turn went on or the step stopped before `endTurn`); `wishTiming`, `futureTiming` and
`healingWishSwap`, which set the conditions up directly and hold them to the rules above over turns across 255 and 256, a fainted holder, a benched
user and a replacement. Two existing checks needed a reason to give way: Lunar Dance raises a bench member's PP (data/moves.ts 10586-10589), and a
benched Stellar user spends its boost on a Future Sight (battle-actions.ts 1836-1840).

**Set.** `slice9e`, 1000 battles, recorded from the engine-pool of this branch: 30% random play and the rest scripted openings (see the header of
`tools/oracle/gen-slice9e.js`), each Showdown branch counted from Showdown's own events: Wish healing, landing on a replacement, finding a fainted holder
or a full one; Healing Wish and Lunar Dance used up, waiting, failing for lack of a switch, restoring PP and curing a status; Future Sight from an
active, a benched and a fainted user, on a replacement, on a fainted slot, into a Substitute and a Dark type, with a Life Orb recoil, ending the battle,
and the two that never resolve.

**Left for later** (comments `LATENT(9x)` at the code): Heal Block against Wish (9c: `TryHeal` already reaches it), Destiny Bond and Grudge against
`futuremove` (9c: moves.ts 3505, 7906), Counter and Mirror Coat against the delayed hit from a benched or fainted user (9f), Healing Wish curing sleep
and `nightmare` (9b), `selfdestruct: 'always'` (9g), and the hit's interactions with Air Balloon, Focus Sash and Disguise (9i, 9a), which go through
the ordinary hit.

### 9f findings

Twelve moves are in: Counter, Mirror Coat, Endeavor, Triple Axel, Population Bomb, Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption,
Electro Ball and Beat Up. The set `slice9f` has 1,200 battles, and all of them pass.

**The `beforeTurnMove` action.** Counter and Mirror Coat have a `beforeTurnCallback`. `choiceActions` queues a `KBeforeTurnMove` action ahead of
the move, as battle-queue.ts 207-211 does: the order is [priorityChargeMove, terastallize, beforeTurnMove, move], and the action's queue order is 5
(`orderOf`, battle-queue.ts 179), its priority 0 and its speed the Pokemon's action speed. It has no `FractionalPriority` event: only the move action
has one. `runAction` follows battle.ts 2784-2791: it returns at once (no tail) for a Pokemon that is not active or has fainted, finds the target, and
calls `moveBeforeTurn`, which does `pokemon.addVolatile('counter')` (or `'mirrorcoat'`). The tail runs after it. The locked-move and Struggle choices
skip the action, as no lock move or Struggle has a `beforeTurnCallback` (a comment says so).

**`onRedirectTarget` cannot matter in singles.** `priorityEvent('RedirectTarget')` runs only when `activePerHalf > 1` (pokemon.ts 850), so there is no
`RedirectTarget` event in the engine. The volatile's `onRedirectTarget` is filtered out of its handler list in `Engine.Dex.effectFor`, as
`naturalcure.onCheckShow` is, with a comment. The target `scripted` translates to `TargetFoe`: `getTarget` finds nobody at `targetLoc` 0 and
`getRandomTarget` returns the foe (battle.ts 2453-2503). No draw.

**The volatiles.** Duration 1, so they end at the turn's Residual. Their state is `esA` = damage (0 at start) and `esB` = slot (-1 for `null`, else the
attacker's side). `onDamagingHit` needed the hit's damage: `runEvent('DamagingHit')` now carries it as the relay value (`RInt`), as Showdown's
`damagedDamage[i]`; no other handler reads the relay value. It keeps the last hit's damage, so a multi-hit move counts its last hit. `onTry` fails
when there is no volatile or its slot is still null. A hit on a Substitute runs no `DamagingHit`, so the slot stays null and Counter fails.
`damageCallback` gives `damage || 1` and 0 with no volatile. A property reads these (below).

**Callbacks that changed shape.** `damageCallback` and `moveTryImmunity` take the user as well (Counter and Endeavor read it).
`basePowerCallback` returns the power and the move in use, and runs in a chance monad: Electro Ball's `getStat('spe')` runs `ModifyBoost` and
`ModifySpe` (`getStatSpe`: no Trick Room and no 13-bit truncation, only the 10000 cap), and their handler sorts can draw. Beat Up's callback shifts
`move.allies`, so the move in use changes. `getDamage` reads the changed copy.

**Per-hit state on the move.** `MoveData` gains `mvHit` (`move.hit`, set by the hit loop before each hit, 1 in the dex) and `mvAllies` (`move.allies`
as species ids). Triple Axel's power is `20 * move.hit`. Beat Up's `onModifyMove` lists the allies in slot order (the user always, the others when
neither fainted nor statused) and sets the hit count to the list's length, through a changed `mrHits` on the copy in use. Berserk
reads the copy's `mrHits`, as Showdown reads the active move's `multihit`; `teraFloor` reads the dex move's `multihit` (battle-actions.ts 1718-1722), which the copy's `mrHits`
equals except for Beat Up, which its callback excludes from the Tera floor anyway.

**`multiaccuracy`.** `Rule.hs` translates it to `mrMultiAccuracy`. `Engine.Turn.multiAccuracy` is battle-actions.ts 977-994 for each hit after the
first, run after `move.hit = hit`: the user's accuracy stage (through `ModifyBoost`), then the target's evasion stage unless the move ignores it, each
applied by multiplication or division in a `Double` with the table `[1, 4/3, 5/3, 2, 7/3, 8/3, 3]`, then `random(100) < accuracy` (the float is
not truncated, unlike `hitStepAccuracy`). Haskell's `Double` is IEEE like JavaScript's number, and the operations are in the same order, so the
result is the same float. A miss ends the loop with the hits made so far. `ModifyAccuracy` and `Accuracy` have no listener on the whitelist (also
not for the first hit).

**Base-power callbacks.** Payback reads `monNewlySwitched` and `willMove` (the running action is off the queue already). Temper Flare and Stomping
Tantrum read `monMoveLastTurnResult == MoveFalse`. Avalanche reads `monAttackedBy` (numeric damage above 0, this turn, from the target). Eruption is
`floor(150 * hp / maxhp)`: `getDamage`'s `clampIntRange` floors the fraction, and the integer quotient is exact. Electro Ball gives the table
`[40, 60, 80, 120, 150]` at `min(ratio, 4)`, with a target Speed of 0 counted as ratio 0 (`!isFinite`). Endeavor's `onTryImmunity` is
`user.hp < target.hp`, so its damage is positive.

**New names.** Event `EvBeforeTurnCallback` (not an event: the handler name `beforeTurnCallback`, as `priorityChargeCallback`); action kind
`KBeforeTurnMove`; `mrMultiAccuracy`; the `NativeId`s of the bodies. `CCounter` and `CMirrorCoat` are out of `pendingCondIds`.
Counter and Mirror Coat are accepted only when their volatile is (`Engine.Dex`).

**Properties.**
- `callbackMoves`: Endeavor leaves a target it can hit with exactly the user's HP when the user has less and does nothing otherwise; Counter and
  Mirror Coat take the damage a recorded hit set, at most all of the target's HP, and do nothing when none was recorded. None changes the user's HP.
  (A state from a random playout; the Pokemon in play are stripped of status, volatiles, abilities, items and stages.)
- `callbackPlayouts`: random playouts over `genCallbackTeams` (the pivot teams with the 12 moves added to the move mix) keep every invariant, and
  `checkBattle` holds the Counter and Mirror Coat volatiles to their shape (duration 1, none at a move request, a blank state or a recorded hit's even
  damage and the attacker's side, only on a Pokemon that knows the move). Four covers keep the generator reaching a successful use of each group.
- `callbacksRaise` now also lists Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption and Triple Axel: at team preview each gives the
  move's own power.

**Surprises.** None in the traces: the first recording of 1,200 passed. The tally says the cases are reached (counts from Showdown's own events):
Counter 157 and Mirror Coat 157 uses with damage (22 and 4 right after a multi-hit move, and 1,274 and 1,401 tries failing `onTry`), Endeavor 618
hits and 561 immune, 841 Triple Axel or Population Bomb runs stopped by an accuracy roll (272 against an evasion stage, 112 with an accuracy stage),
Payback boosted 400 and not 1,022 times, Temper Flare and Stomping Tantrum 269 and 1,671, Avalanche 410 and 959, Eruption at full HP 250 and less
757, Electro Ball in each band (571, 315, 65, 26, 65), Beat Up 4,281 hits (611 with no ally left).

**LATENT.**
- LATENT(9a): Beat Up reads the species a Pokemon has when `onModifyMove` runs, where Showdown reads `set.species`; the two differ once a forme
  change (Disguise, Tera) exists.
- LATENT(9b): Sleep Talk can call Counter and Mirror Coat (they have no `nosleeptalk` flag). There is no volatile then, and `onTry` fails.
- Left for 9j, and done there: Wide Lens's `onSourceModifyAccuracy` at `multiAccuracy` as well as at the first hit's accuracy step; Focus Sash against a
  multi-hit move, and Loaded Dice against Population Bomb (`targetHits === 10`) and Triple Axel, in the hit loop.
- The slice's generator avoids Focus Sash (9i's) until the pool lists it.

### 9g findings

Phase 9g adds 17 moves on the whitelist (Axe Kick is not one: see below) and 5 more that the same rules let in. Its set is `slice9g`, 1200 battles
(about 103,000 decision points). The moves, with their Showdown lines in data/moves.ts:

- **The crash moves** (High Jump Kick 8904, Supercell Slam 18452, Steel Beam 17883; Axe Kick 931). `useMoveInner` runs the move's `onMoveFail`
  (battle-actions.ts 595) when the move did not succeed. A new event, `MoveFail`, is run there. It is not run when the move had no target (the foe
  has fainted: line 576 returns first). The crash is `this.damage(baseMaxhp / 2, ...)`: the amount is not an integer, and `spreadDamage` floors it
  (`clampIntRange`), so an odd maximum loses the half and a maximum of 1 still loses 1. Steel Beam rounds (`Math.round(maxhp / 2)`).
- **The effect of the crash damage** is `dex.conditions.get('High Jump Kick')`, a `Condition` with `exists: false`. It is no Move, so Magic Guard
  blocks it and Endure and Sturdy do not act on it, and its id is not `recoil`. The engine's `EffectKind` gets `EffCrash` for it.
- **Steel Beam's other half** is `mindBlownRecoil`: `applyRecoilDamage` takes `round(maxhp / 2)` after a hit that dealt damage (the same effect,
  battle-actions.ts 1442, 1451), and the Substitute's `onTryPrimaryHit` takes it for a hit on the Substitute (it calls `applyRecoilDamage` with the
  damage dealt to the Substitute). Both are in the engine's recoil places.
- **Explosion, Misty Explosion** (and Self-Destruct, which the rules let in). `selfdestruct: 'always'`: `useMoveInner` faints the user at line 568,
  before the targets are tested and before any hit step, so the user faints whether the move hits, misses, is blocked or has no target (the foe
  fainted). Its HP is 0 from then on, but it has not fainted: the hit goes on, and the faint is resolved after the hits (the engine's `afterHits`,
  and the action tail). `faintMon` is `pokemon.faint(source, effect)`: the source is the user and the effect the move. Misty Explosion's
  `onBasePower` is 1.5 under Misty Terrain for a grounded user.
- **Memento** is `selfdestruct: 'ifHit'`: `runMoveEffects` (battle-actions.ts 1346) faints the user once the hit reaches a target, after its boosts and
  whether or not they did anything (Clear Body, Mirror Armor, a foe at -6, Contrary). A Substitute or Protect that blocks the move leaves the target
  `false` for that loop, and the user does not faint.
- **First Impression** (5479) reads `activeMoveActions`; **Upper Hand** (20194) reads the target's queued action and `move.priority`, which is the
  priority `getActionSpeed` wrote into the queued move (battle.ts 2702). The engine compares the queued action's own priority (an integer is above
  0.1 when it is at least 1) and its move's category.
- **Gigaton Hammer, Blood Moon** (`cantusetwice`). `endTurn` disables the slot of the move last used, after the `DisableMove` event (battle.ts
  1709-1714): a new line in `endTurn`'s loop. Showdown also adds a volatile named for the move in `runMove` (battle-actions.ts 324-326, 370) when
  it is used twice in a row, "for a hint": that needs a second use in a row, which the disabled slot prevents (Encore, Choice lock and Struggle
  all end in Struggle), so it is not modelled.
- **Flower Trick** (and Wicked Blow, Frost Breath, Surging Strikes): `willCrit` makes the hit critical with no roll (battle-actions.ts 1696-1700);
  `ModifyCritRatio` and `CriticalHit` still run (Shell Armor cancels it).
- **Dragon Darts**: `smartTarget` in singles. `getSmartTargets` finds no ally, sets `move.smartTarget = false` and gives the one target
  (pokemon.ts 777-780); the false value changes only log lines (`typeof smartTarget === 'boolean'`), so the move is a plain two-hit move.
- **Belly Drum, Clangorous Soul, Take Heart, Growth.** Belly Drum fails at `hp <= maxhp / 2`, at Attack +6 or with a maximum of 1, else it pays
  `directDamage(maxhp / 2)` (floor, no Damage event) and boosts by 12. Clangorous Soul's `onTry` fails at 33% or less; its `onTryHit` applies the
  boosts itself and deletes them from the move in use (null, a failure, when none moved), and its `onHit` pays 33%. The engine's
  `moveStatusTryHit` therefore returns the move in use (or nothing). Take Heart boosts, then cures the status, and fails only if neither happened.
  Growth's `onModifyMove` doubles its boosts in sun (`effectiveWeather()` of the user).
- **Sparkling Aria**: its secondary adds a volatile named for the move (a bare condition, `CSparklingAria`), and its `onAfterMove` (run after `useMove`
  in `runMove`) removes the volatile of the target that is still active and cures its burn; a user that has fainted clears it from everyone. Shield
  Dust drops the secondary, so there is no volatile and no cure. **Burning Jealousy**: the secondary `{chance: 100, onHit}` runs `trySetStatus('brn')`
  when the target's `statsRaisedThisTurn` is set. Its export names are `secondary.onHit` and `secondaries.0.onHit`: `Engine.Dex.moveOf` leaves them
  out of the move's own handlers for this move only, and the secondary carries `EOwnHit`, which `applyEffect` runs.

Added beyond the design's list: the event `MoveFail` (battle-actions.ts 595, where the design allowed it), `EffCrash` (`EffectKind`), `CSparklingAria`
(`CondId`), `Rule.SelfDestruct` and five `MoveRule` fields (`mrWillCrit`, `mrCantUseTwice`, `mrCrashDamage`, `mrMindBlownRecoil`, `mrSelfDestruct`),
and the `endTurn` line for `cantusetwice`. No rule kind: a secondary may carry `EOwnVolatile` and `EOwnHit` (only Sparkling Aria's and Burning
Jealousy's), which the translation produces for those two moves alone.

What the rules let in beyond the 17: Self-Destruct (`selfdestruct`), Blood Moon (`cantusetwice`), Wicked Blow, Frost Breath and Surging Strikes
(`willCrit`). They are not on the whitelist, and the set puts each on a team. **Axe Kick stays rejected**: its secondary is `volatileStatus:
'confusion'`, which is 9b's (a note in `Engine.Rule`, since resolved); its `onMoveFail` body is written. Alluring Voice's and Throat Chop's secondaries have
the same export names as Burning Jealousy's, and stay rejected (the filter names the move).

Left for the stack: `LATENT(9c)` Destiny Bond against the faint entries; `LATENT(9i)` Weakness Policy, Mirror Herb and Throat Spray against the boost
moves, and Loaded Dice against Dragon Darts; `LATENT(9b)` above. Showdown's `EmergencyExit` after `MoveFail` and after a recoil has no listener here
(Emergency Exit and Wimp Out are not supported).

Properties: `random playouts over small teams heavy in the one-off moves` (invariants of every state and step, among them that a user of an
exploding move has fainted when the step ends, and that the disabled slots are those the disabling effects give, which now include `cantusetwice`;
four covers) and `Belly Drum and Clangorous Soul` (a use costs the amount Showdown's code gives and raises the stages it gives, or changes nothing
where its checks fail), both with the foe switching so that nothing else touches the user.

### 9h findings

Built: the eat path, twelve berries and Quick Claw, Bug Bite, Fling and Recycle (13 items, 3 moves), and the set `slice9h`
(`tools/oracle/gen-slice9h.js`, 1,200 battles recorded from this branch's engine). The set passed parity on its first full run after
one fix (Fling's table, below), and 3,000 further battles from other seeds (not kept) passed too.

**The eat path** (`Engine.Dispatch.eatItem`, pokemon.ts 1790-1831). Callers give the `source` and `sourceEffect` that Showdown finds from
`battle.event.target` and `battle.effect`: the Pokemon the running event is on, and the running effect (the berry's own handler, or the
move). The order is Showdown's: `UseItem`, then `TryEatItem` unless forced, then the berry's `Eat` on the item alone, then `EatItem`, then
the staleness promotion, then `lastItem`, the cleared item and state, `usedItemThisTurn`, `ateBerry` and `AfterUseItem` (Unburden). It draws
nothing itself. No log line, as nowhere in the engine. `useItem` now sets `lastItem` too.
- New events `TryEatItem`, `Eat`, `EatItem` and `FractionalPriority`, all in the design's list. Berserk's `onTryEatItem` is restored in
  `Effects.hs` and `Dex.hs`: it refuses a healing berry (Sitrus is the only one on the whitelist) while `checkedBerserk` is false, which is
  the state 0 of the ability's `esA` (-1 is Showdown's `undefined`, which lets the eat go on).
- State: `monLastItem` and `monAteBerry` live in `MonTurn` (design: on `Mon`; they are rarely read, and the base put such fields there).
  A switch-out does not clear `lastItem` (`clearVolatile` does not touch it; battle-actions.ts 148 is for gen <= 4). `acFractional` is
  new on `Action` (battle-queue.ts `fractionalPriority`); it is not in the design's State table. `mvFlungItem` is new on the move in
  use, for Fling.
- Sitrus Berry's `onTryEatItem` runs `TryHeal` (Heal Block, 9c), and `onEat` heals through `battleHeal`: two `TryHeal` events per eat.
  LATENT(9c). Lum and Chesto cure by id; the confusion part is LATENT(9b), and no sleep exists, so Chesto is held and inert.
- Bug Bite and a flung berry run the berry's `Eat` for the Pokemon that eats it (`eatEvent`), with no `UseItem` or `TryEatItem`: Berserk
  does not stop a Sitrus eaten by Bug Bite.

**Update-driven berries** (Sitrus at half HP, Lansat and Salac at a quarter, Lum with a status, Chesto asleep) eat in the `Update` events that
the engine already ran. A switch request that ends an action comes before that action's `Update` (battle.ts 2913-2975), so at a switch
request a berry holder can sit at its trigger; the property for it holds at move requests only.

**Resist berries** are `onSourceModifyDamage` (the `PSource` prefix of Filter and Solid Rock). The attacker is the event's target (`cTarget`),
the holder the source. `typeMod > 0` is `moveTypeMod`, the Substitute test is `mrBypassSub` and `mvInfiltrates`, and a berry eats only when
both pass; `chainModify(0.5)` is `(1, 2)`. A multi-hit move eats the berry on its first hit and finds none later.

**Fractional priority** (battle-queue.ts 249, battle.ts 2701). `Queue.resolveAction` runs `FractionalPriority` for each `move` action, after
the Terastallization and priority-charge actions and before `getActionSpeed`, with the relay value 0. Quick Claw draws `randomChance(1, 5)`
there, in the order the actions are resolved (the p1 choice first), for every move action including Struggle and a locked move. Custap Berry
eats there (`hp * 4 <= maxhp`), so a Custap eat happens when the queue is built, before either Pokemon moves. The fraction is kept in the
action (scaled by 10, so 1) and `getActionSpeed` adds it each time it refreshes the action (`actionSpeedOf`). `runMovePrio` is given the
integer priority without the fraction (`move.priority = priority`, battle.ts 2704). Gluttony and Mycelium Might are not on the whitelist.

**Bug Bite** (`NBugBiteHit`): `source.hp && item.isBerry && target.takeItem(source)`, then the user's `Eat` and `EatItem` and `ateBerry`. The
target gets no `lastItem`. A hit on a Substitute never reaches `onHit`. **Recycle** (`NRecycleHit`): fails with an item or no `lastItem`,
else `lastItem` is cleared and `setItem` puts the item back (and sets the pending staleness).

**Fling.** `onPrepareHit` changes the move in use and can fail it, so `Engine.Turn.useMoveWith` runs it first (`flingPrepare`) and the rest
of the use reads the changed move (the old body is now `useMoveHit`). It asks the item's own `TakeItem`, needs the item's fling data, sets
the power, and for a berry makes the move's `onHit` the target's eat (`mrOnHit = [EOwnHit]` and `mvFlungItem`), for a status item (Flame
Orb, Toxic Orb, Light Ball) pushes a secondary with that status (no chance: it draws `random(100)` and always applies), and adds the
`fling` volatile (`CFling`, new: the design's list of ids left it out). The volatile's `onUpdate` takes the item at the first `Update`
of the hit loop, after the first hit: the item is still held during the hit (a Life Orb boosts the Fling), and a Magician user takes
nothing after its own Fling (its body already excludes Fling). `setItem('')` sets the pending staleness, `lastItem` and `usedItemThisTurn`
are set, then `AfterUseItem` (Unburden). No `fling` volatile survives to a decision point (a property).
- The export has no `fling` data, so `flingTable` in `Dispatch.hs` is written from the pinned Showdown for every item the whitelist has and every
  other item the engine accepts (the type items and Icy Rock). A property fails if an accepted item is missing. My first set failed on Icy Rock
  (not on the whitelist but accepted): the Fling had no data and failed. LATENT(9i): Mental Herb's `fling.effect` is not written.
- A Paradox holder's Booster Energy and a mask refuse the `TakeItem` and the Fling fails (the set has Booster Energy on a Paradox Pokemon).

**Lansat Berry and Focus Energy** (deviation, for 9j). `onEat` adds `focusenergy`, whose crit ratio is read at every crit roll, so the set
could not match without it: its two handlers (`onStart` log, `onModifyCritRatio` +2) are in `Event.nativeBody` here. 9c owns Focus Energy;
9j keeps one copy of these two lines. `pendingCondIds` is untouched.

**Staleness.** The promotion is exact (pokemon.ts 1810-1820), but the Endless Battle Clause needs an external staleness to end a battle
(battle.ts 1858), and nothing in 9h gives one (Trick passes no source, Leppa is not on the whitelist; Skill Swap and Worry Seed are 9c's). So a
parity trace cannot show it yet; a property checks the promotion and the invariant that an internally stale Pokemon has eaten a berry. 9j can
record a stalemate with Skill Swap and Sitrus.

**The set.** 33% random play over teams with the 13 items on about a third of the sets, 67% scripted openings. Kinds and what Showdown's
events show for them: `sitrus` (Sitrus eaten 388 times, 18 refused by Berserk, Recycle, Knock Off, Thief and Trick before the eat), `pinch`
(Lansat 217, Salac 221, Kee 213), `custap` (178 eats while the queue is built), `resist` (the five berries 23 to 65 times each, 8 behind a
Substitute, 482 not super effective), `quickclaw` (4,172 draws, 875 activations, 234 with both Pokemon holding one), `lum` (199 eats, 189 by
`AfterSetStatus`), `bugbite` (200 berries eaten, 748 found none), `fling` (113 berries, 38 statuses, 248 plain), `recycle` (149 restores),
`items`, `unburden` (79 Unburden volatiles after an eat). Chesto Berry is on teams but never eats (no sleep). Custap Berry above a quarter
is not counted separately by the script (it is all the random play).

**Properties.** `berryPlayouts` (playouts over `genBerryTeams`; no berry trigger holds at a move request, no fling volatile, an internally
stale Pokemon has eaten a berry, no step creates an item but Recycle, and covers for the events), `eatPath` (eatItem on any berry with random
HP, status, ability, staleness and Berserk state), `recycleAndBugBite`, `fractionalPriority` (Quick Claw's one draw, Custap's eat, nothing
for other items) and `flingCovers`. `itemsNeverCreated` exempts Recycle (the item is the Pokemon's `lastItem`), and the Eject Button, Red Card
and Eject Pack checks exempt a step with a Fling user, whose item goes at the `Update`.

**Existing interactions** that the set meets and that matched: Knock Off, Trick, Switcheroo, Thief, Magician, Pickpocket and Poltergeist against
berries, Unburden after an eat and after a Fling, a Berserk holder with Sitrus after single-hit and multi-hit moves, Magician and Pickpocket
against Fling, Quick Claw with Custap Berry on the other side, Lum Berry against Synchronize, Toxic Spikes and the orbs.

**LATENT left:** 9b (Lum's confusion test and removal), 9c (Heal Block on Sitrus; Focus Energy; external staleness), 9i (Mental Herb's Fling
effect, and Fling, Bug Bite and Recycle against every 9i item through the table).

### 9i findings

**What it adds.** The 14 items of the 9i row: Air Balloon, Focus Sash, Loaded Dice, Covert Cloak, Weakness Policy, Mental Herb, Mirror Herb, Throat
Spray, Wide Lens, Scope Lens, Sticky Barb, Clear Amulet, Punching Glove and the Metronome item. `whitelist-report` lists 20 unsupported items, down from
34; the 20 are 9a's and 9h's. Bodies are in `Engine.Effects.itemBodies` (`-- slice 9i`) and `Engine.Dispatch.runNative`. Two bodies are reused:
Covert Cloak is Shield Dust's `onModifySecondaries`, Clear Amulet is Clear Body's `onTryBoost`.

**Events added at their call sites.** `ModifyAccuracy` (`hitStepAccuracy`, battle-actions.ts 779) for Wide Lens: it runs for every target move that
reaches accuracy, with the hidden `true` for a move that never misses. `TryMove` (`useMoveInner`, 555-559) for the Metronome volatile: after the
Pressure PP, before the hit steps. Two existing events got a call site. `Hit` (`runMoveEffects`, 1340-1342): Sticky Barb's `onHit` runs after the
move's own `onHit` for a damaging hit. `AfterMoveSecondarySelf` now also runs after a status move (and a side or field move) that did something
(`useMoveInner` 609-613). It used to run for damaging moves only, because Life Orb and Magician return for a Status move. Throat Spray acts on
Metal Sound, Roar, Parting Shot and Howl, so it needs the call. `TryMove`, `Hit` on a status move and `ModifyAccuracy` on a move on the user are
not run where no handler could act (comments say where).

**State.** One new volatile id, `CMetronome`: the item's `onStart` adds the `metronome` volatile, whose state is `numConsecutive` (`esA`) and `lastMove`
(`esB`: a dex move index, -1 for `''`, -2 for Struggle). The design's State table put these in the item state; Showdown keeps them in the volatile
(items.ts, the item's `condition` block), and record.js's snapshot lists volatiles by name, so the volatile must exist. Mirror Herb's `boosts`
table is packed into the item state's two integers (`mirrorPack`, `mirrorBoostsOf`): `esB` is -1 for no table, else the count (bits 0-2) and the
stat indices in insertion order (3 bits each); `esA` holds each total in 6 bits. A property checks the round trip, and `checkBattle` that every
Mirror Herb in play holds a table that decodes.

**Things that surprised me.**
- Air Balloon's pop does not call `useItem`: no `UseItem` event, no `lastItem`, no `usedItemThisTurn`, no boost. It runs `AfterUseItem` (Unburden).
- Showdown's `isGrounded` ends with `item !== 'airballoon'`, after the Flying and Levitate returns. `Engine.Damage.isGrounded` reads it, so every
  site that asks (the hazards, the terrains, Earthquake's halving, Ground immunity) sees it.
- Focus Sash (priority -40) comes after Sturdy (-30) and Endure (-10): a holder with Sturdy never uses the sash at full HP. Its `effect?.effectType
  === 'Move'` test excludes confusion, residual and recoil damage.
- Loaded Dice makes a second draw: for a [2, 5] move that rolled 2 or 3 hits, `5 - random(2)` (battle-actions.ts 934-936), after the sample.
- The bounced use of Magic Bounce is the holder's own use: its `TryMove` and `AfterMoveSecondarySelf` run, so a Metronome volatile or a Throat Spray
  on the holder changes. The Magic Bounce property excludes those two holders (comment at the property).
- The Metronome item's `onTryMove` reads `moveLastTurnResult` (base) and `pokemon.volatiles['twoturnmove']` (9d: read by id).

**Not modelled, left as `LATENT`.** `LATENT(9f)`: Loaded Dice's `multiaccuracy` deletion and the `targetHits === 10` case (Population Bomb). `LATENT(9a)`,
`(9b)`, `(9f)`: Focus Sash against Disguise, confusion damage and multi-hit moves. `LATENT(9d)`: Phantom Force against Air Balloon, and the Metronome's
`twoturnmove` branch. `LATENT(9c)`: Throat Chop against Throat Spray, Heal Block's End in Mental Herb. `LATENT(9b)`: Attract's End in Mental Herb, and
`move.callsMove` (Sleep Talk) in the Metronome's `onTryMove`. `LATENT(9g)`: the boost moves against Weakness Policy and Mirror Herb. `LATENT(9h)`:
`useItem` sets `lastItem` (Recycle), and Fling, Bug Bite and Recycle meet every new item. Klutz, Embargo and Magic Room (`ignoringItem`) are not on the
whitelist. `Gravity`'s clause in Air Balloon's `onStart` and `isGrounded` is not modelled (Gravity is rejected).

**Properties.** `itemPlayouts` (random playouts over `genItemTeams`, with the invariants of `checkBattle` and `checkStep`, no item ever created, and
covers on the events); `mirrorTable` (the packed table reads back what was packed). `checkBattle` gained `itemRules`: an Air Balloon holder in play is
never grounded, a Mirror Herb's state decodes to distinct positive totals, and a Metronome holder in play has its volatile. The covers are one on
the items used up together (11%, threshold 4), and three on the commonest items (rates 4 to 5%, 2%; thresholds 1.5, 1.5, 0.5). Two existing properties
changed: `moveEventsOnlyOfMoves` no longer lists `AfterSubDamage` (Air Balloon listens), and the Magic Bounce property skips a Throat Spray or
Metronome holder (above).

**The set.** `slice9i`, 1200 traces from `tools/oracle/gen-slice9i.js`: a quarter plain random play with the items sprinkled on the sets, the rest scripted
openings of 13 kinds (balloon, sash, dice, cloak, policy, throat, mental, mirror, lens, barb, amulet, glove, metronome). Every new item is on a team. The
generator's tally (observation of Showdown's own methods) has no counter at zero.

**Found, not mine.** A property failure that predates this phase and is in `slice9-base`: `pivotPlayouts` can end a playout with "a faint queue at a
decision point" (a Pokemon fainted by Stealth Rock on a switch-in that a pivot or a drag caused; one reproduction: Farigiraf and Crawdaunt against three
Abomasnow with Teleport, Roar, U-turn, Eject Button and Red Card, seed 4848114412711053395). It fails the same on the base, so it is the base's.

### Stacking

The nine phases were replayed in order on `slice9-base` as `slice9a-stacked` to `slice9i-stacked`, one linear chain, one commit per phase (9a to 9c as
cherry-picks of the phase's commits, 9d to 9i as one squashed commit that lists the phase's commits in its message). Every level builds with no warning and
passes parity on every set it has (the fast tier at each level; the long tier at the top).

**Unified** (one definition, the first phase's, every later phase ported to it):

- `breaksProtect`: one `mrBreaksProtect`, one `breakProtect`, one call site (9a's; 9d's copy was identical and merged away).
- `addVolatile`: one `addVolatileSrc` (target, condition, source, move, effect) with 9c's `durationCallback` step; `addVolatile` and `addVolatileFx` are its thin
  callers. 9d's `addVolatileFull` and 9b's own copy are gone. The base's callers that pass no source keep `Nothing`.
- `removeVolatile` with its `End`: one `removeVolatileEnd` (9d's name; 9c's `removeVolatileFx` was the same body). The plain `removeVolatile` stays Showdown's
  `delete`, for the volatiles whose `End` only logs.
- `EvTryMove`: one event, called once in `useMoveInner` after the Pressure PP (battle-actions.ts 553-556: the move's own `onTryMove`, then `runEvent`), in
  `moveTryMove`, with both phases' listeners (9d's charge moves, 9i's Metronome volatile). 9i's second call and enum entry are dropped. The two phases cited
  different line ranges (539-546 and 555-556) for the same two statements; the Showdown lines are 553 and 555.
- `EvMoveAborted`: one event at battle-actions.ts 307-314, with 9c's and 9d's listeners and 9d's null/false result of the aborted move.
- `moveTryImmunity (user, target)` and `moveStatusTryHit` (returning the move): one signature each; 9g's Clangorous Soul handler ported to the pair.
- `selfdestruct`: one `mrSelfDestruct :: SelfDestruct`; 9e's `mrSelfdestructIfHit`, its rule key and its inline faint are gone. Healing Wish and Lunar Dance faint
  through the shared `SelfDestructIfHit` step of `statusMoveHit` (battle-actions.ts 1346), which was the same operation (`faintMon` is `applyDamage` of the whole HP).
- A secondary's own `onHit`: one mechanism, 9b's (`ESecondaryHit`, `EvSecondaryHit`, `moveSecondaryHit`). Throat Chop (`NThroatChopSecondaryHit`) and Burning
  Jealousy (`NBurningJealousySecondaryHit`) are bodies on it; 9g's `EOwnHit`-as-secondary, its `moveSecondaryHit`, `secondaryOnHit`, the move-id filter in
  `Engine.Dex` and the two exemptions in `movesSupported` are deleted. 9c's `EOwnVolatile` secondary stays for Salt Cure and Psychic Noise (a `volatileStatus`,
  not an `onHit`), and 9g's Sparkling Aria uses it too, now with the source and the move, as `runMoveEffects` passes them.
- Focus Energy: 9c's body only; 9h's copy (`NFocusEnergyCritRatio`, its two condition lines, its property case) is deleted. Lansat Berry adds 9c's volatile.
- The faint-queue invariant: one line (`bResult /= Ongoing`).
- `isGrounded`: one function in pokemon.ts 2170-2181's order (Smack Down, Flying, Levitate, Magnet Rise, Air Balloon).
- `actorCode` and `codeActor`: 9b kept attract's source as side * 6 + position, 9c's helper uses side * 8 + position; one pair (9c's) now, and the attract property
  reads it.
- `pendingCondIds` is empty (every condition id of the design has a body).
- `lastItem`: 9h's `useItem` sets it; 9i's note is resolved. `formeChange` calls 9c's `setAbility` in its forme-change form (checked against pokemon.ts 1509-1511
  and 1930-1976: the Tera forme keeps a `cantsuppress` ability, the rest is the same End, fresh state and Start).
- `fieldEventWith` (9e) carries 9d's `removeVolatileEnd`; the status-move `afterSecondarySelf` of 9i also wraps 9c's `allyTeam` branch.
- `Compare.hs`: every phase's `volatileKeys` lines are kept.

**Disagreements between phases, read against Showdown:** none changed behaviour. The `TryMove` line ranges (above) and 9b's and 9c's different state codes for a
Pokemon (6 and 8 per side) were the only two.

**Left for 9j (cross-phase interactions, not unified):**

- Axe Kick: 9g's `onMoveFail` body and 9b's confusion secondary together would accept it, and no trace set has it, so the parity test's check of accepted moves
  without a trace aborts. It stays rejected by one line in `Engine.Dex` (`LATENT(9j)`); delete it with the set that covers the move. `whitelist-report` shows it as
  the one unsupported move.
- Property failures that appear only on the stack, because a phase's generator or invariant did not know a later phase's mechanic (none is a parity failure):
  Sparkling Aria's volatile outlives a step when Sleep Talk calls the move (the 9b teams; `checkBattle`'s volatile invariant has no case for it); a sleep state
  left on a Pokemon that a berry or Healing Wish cured (9b with 9h and 9e); a Sitrus Berry held at half HP under Heal Block (9h with 9c); Red Card "used up but the
  attacker was not forced out" when the attacker is an Explosion user at 0 HP (the pivot and slot teams with 9g); Belly Drum and Clangorous Soul with a Residual
  volatile on the holder (9g with 9c: the property now skips those holders, like it skips Leftovers); `healBlockHolds` and `healPath` add a Heal Block volatile
  that a played battle may already have, so the heal draws a speed tie; a Substitute whose quarter is above the holder's maximum HP. These make the fast and
  long property runs fail intermittently (about one run in four at the top); the lead's 9j should narrow each generator or invariant, not the engine.
- The LATENT(9x) notes between phases stay as they are (Disguise and the resist berries read `moveTypeMod` where `hitTypeMod` is the Showdown hit data, Outrage's
  fatigue confusion now runs because 9b's volatile exists, and the others in the phase findings).

### 9j findings

9j is the last PR of the stack: the property suite made reliable, the combined set, the `LATENT(9x)` notes resolved, Axe Kick and Insomnia accepted, Fling's data
from the export, and the interactions the reviewers of the stack found. After it the whitelist is accepted in full (`whitelist-report`: 102/102 species, 300/300
moves, 85/85 abilities, 71/71 items, 19/19 Tera types).

**The set** (`tools/oracle/gen-slice9j.js`, 2,500 battles from the stacked engine's pool, 2,148 scripted, the rest plain random play with the interacting items and
moves sprinkled on the sets). 20 kinds of scripted opening, one per interaction family; a scripted choice that Showdown rejects (Heal Block disables a heal move, a
locked move accepts `move 1` alone, a faint asks for a switch) is repaired in place with the next candidate instead of cutting the script, so the interaction is
reached rather than lost at the first rejection (the earlier generators cut: 9d's set never reached Outrage's fatigue for that reason). Parity: 2,500 of 2,500
traces, 211,710 decision points, 470,683 draws; the whole long tier 37,200 of 37,200, 3,423,553 decision points, 6,144,029 draws. The set found three engine
divergences (below). Tally from Showdown's own methods (`stderr` of the generator; counts are events, not battles):

| Family | Counts |
|---|---|
| Sleep and confusion cures | Lum cured sleep 87, confusion 57; Chesto 75; Healing Wish 31, Lunar Dance 39, Heal Bell 48 (sleepers); Take Heart cured 260; Rest replaced a status 370, Rest cured at once by Lum 353, Rest on a confused Pokemon 31 |
| Outrage | fatigue confusion 901, with a Lum Berry 35 |
| Sleep Talk | called a move 1,132: Outrage 6, Hyper Beam 3, Counter 24, Mirror Coat 20, Sparkling Aria 22, Take Heart 21; holder of a Metronome item 70; user knew a charge move 237 |
| Heal Block | blocked 777 heals: Wish 13, Leech Seed 314, Sitrus 106, Leftovers 264; Rest never offered (1), a drain move never offered (0: `heal` flag, disabled); Mental Herb cured it 62 |
| Focus Sash | against Disguise 4, a multi-hit move 82, Loaded Dice 31, confusion damage 42 |
| Loaded Dice, Wide Lens | Population Bomb 1,099 (with dice 145, Wide Lens 1,250 rolls), Triple Axel 1,401 (dice 232, Wide Lens 630); Wide Lens on a later hit 1,398 |
| Phantom Force | against Hurricane 70, Smack Down 71, an Air Balloon holder 47 |
| Mirror Herb, Weakness Policy | Mirror Herb on Belly Drum 18, Clangorous Soul 59, Take Heart 26, others 144; Weakness Policy at +4 or more 15, on an intact Disguise 5 |
| Throat Chop | on a Throat Spray holder 32, a sound move blocked 70 (asleep, via Sleep Talk 23) |
| Skill Swap, Worry Seed | Skill Swap with Disguise 71, Neutralizing Gas 63; Worry Seed on Disguise 98, Neutralizing Gas 200, a sleeper 141, gave Insomnia 1,256; Insomnia cured sleep 114; Rest by an Insomnia holder 281 |
| Fling, Bug Bite, Recycle | Fling 532 with 78 different items, Bug Bite 95, Recycle 289 (60 items), a flung Mental Herb into a volatile 22 |
| Destiny Bond | Explosion 22, Future Sight 9, a plain hit 41 |
| Binding moves, Fairy Lock | on a locked Pokemon 21, a charging one 8, a recharging one 2; Fairy Lock against a lock or charge 105, against a recharge 41 |
| Counter, Mirror Coat | used 1,497 and 1,553 times; confusion self-hits 2,097 (a Future Sight hit is never "this turn" at the next Counter) |
| Axe Kick | used 1,031, crashed 218, confused 161 |
| Red Card | against Explosion 52 (the user at 0 HP each time), against Future Sight 9 |
| Belly Drum, Clangorous Soul, Substitute | under a Residual volatile 45, 32 and 28; Ghost Curse at half HP or less 15 |

The one zero counter, a drain move under Heal Block, is unreachable: Heal Block disables every `heal`-flag move at the request (moves.ts 8279), and a called one is stopped
by its `onModifyMove`; the drain's own `TryHeal` is never reached. The generator lists it as zero on purpose.

**Benchmark** (banana, `taskset -c 2`, three interleaved rounds of 5 CPU seconds, `cabal bench`'s random playouts over the first 20 team pairs of each set; main is
4bb66ff in a scratch worktree, top is 9j). Decision steps per second, the same in all three rounds to within 0.3%:

| Teams | main | top | top against main |
|---|---|---|---|
| slice6 | 68,6xx | 55,0xx | -20% |
| slice8g | 65,6xx | 52,0xx | -21% |
| slice9j | main rejects the teams (unsupported moves) | 48,1xx | |

Battles per second: slice6 795 against 636, slice8g 823 against 653, slice9j 602 on top. Nothing was optimised (the brief says to report); the slowdown on teams both
engines accept is the cost of nine phases of handlers on the same hit path, and is the obvious first target of the next benchmark-backed pass.

**Clean-up.** Every `CondId` constructor is used by some phase, so none was removed; `pendingCondIds` was empty and is deleted with its property exemption.

**Engine fixes**, with the phase each belongs to (the lead decides where each lands):

- 9b (with 9g): `runMove`'s tail runs both `AfterMove` events with the last move set as active (battle-actions.ts 363-369: `if (this.battle.activeMove) move =
  this.battle.activeMove`; gen 9 restores none after a nested `useMove`). So after Sleep Talk it is the move Sleep Talk called, and Sparkling Aria called that way
  now loses its volatile (the stacker's first failure; about 20 traces found it). `MoveInUse` carries the dex index of the move set as active (`muMove`, set by
  `setActiveMove`, emptied with `clearActiveMove`), and the tail reads it: exact, at the tail, with no ordering approximation. A Magic Bounce's nested use sets the
  same move, so that path is unchanged.
- 9c (with 9e): Destiny Bond ignores a Future Sight hit (moves.ts 3505, `!effect.flags['futuremove']`): the delayed hit's damage cause is `futureMoveCause` (the
  move kind, index 1), which Destiny Bond's test does not match. Found by the set (10 traces). Curse's own direct damage now carries the move as its effect
  (`directDamage` does `effect ||= this.effect`, battle.ts 2225-2228): a user it knocks out is queued with the move.
- 9i: the Metronome item's `onTryMove` returns at once for a move with `callsMove` (Sleep Talk), leaving the count and the last move alone. Found by the set (4 traces).
- 9f with 9i: Loaded Dice deletes `multiaccuracy` (items.ts 3479-3481: `MENoMultiAccuracy`, an edit of the move in use) and Population Bomb's `targetHits === 10`
  takes `random(7)` off (battle-actions.ts 944); Wide Lens runs `ModifyAccuracy` on every later hit of a `multiaccuracy` move (997). That event applies its chained
  modifier only to a whole-number accuracy (battle.ts 934-940), so a fraction (an accuracy stage that does not divide it) passes unchanged.
- 9i: Weakness Policy reads the hit's stored `typeMod` (`mvHitTypeMod`, set by `getDamage`), not a recomputed one: Disguise has broken by `DamagingHit`, and a recomputed
  value would trigger the policy on the hit Disguise absorbed. The resist berries read `hitTypeMod` (they run inside `modifyDamage`, before the bust).
- 9b with 9c: Insomnia (`onUpdate` cures sleep, `onSetStatus` refuses it, `onTryAddVolatile` refuses Yawn) is accepted, so Worry Seed and Skill Swap hand out an
  ability with its full body. Every other accepted ability is exact by construction (an ability with a handler that has no body is rejected).
- 9g with 9b: Axe Kick is accepted (9g's `onMoveFail`, 9b's confusion secondary, the confusion's minimum of 3).
- 9d with 9b: Sleep Talk never calls a charge move (moves.ts 16889 skips `flags['charge']`): the flag is translated (`mrCharge`) and the filter reads it. Before, a Sleep
  Talk user who knew Meteor Beam sampled from a longer list: a different `random(n)`. The set has 237 such users. `twoturnmove`'s `sourceEffect` branch (a charge move
  called by another) therefore has no caller and is not built.
- 9h: Fling's data comes from the export: `tools/oracle/export-dex.js` writes each item's `fling` (basePower, status, volatileStatus, and whether it has an `effect`
  function, which the export cannot carry); `Engine.Dex` parses it (`cnFling`, `cnIsBerry`); `flingTable` is gone, and a property checks that every accepted item's
  data is the Dex's and that none is a volatile or an effect other than Mental Herb's. A flung Mental Herb now runs its effect (moves.ts 5767-5768) on the target.
  The `data/gen9` diff is `items.json` only, 1,966 added lines and none removed: 490 items gained a `fling` object (4 with a `status`, 2 with a `volatileStatus`
  of `flinch`, 2 with `effect: true`).

**Property failures**, each decided from Showdown's code (none was an engine bug):

| Failure | Verdict |
|---|---|
| Sparkling Aria's volatile after Sleep Talk | Engine (above). |
| Sleep state left after a berry or Healing Wish cure | Test. Healing Wish clears the state (`setStatus('')`). The case is Rest on a Lum Berry holder: `setStatus` runs `AfterSetStatus`, Lum cures at once (items.ts 3563-3566), and only then does `rest.onHit` write `time = 3; startTime = 3` on the fresh state (moves.ts 14988-14994). Showdown leaves it, and the engine matches (353 traces pin it); the invariant now allows exactly that state with Lum as the last item. `Compare.hs` is unchanged. |
| Sitrus held at half HP under Heal Block | Test. `onTryEatItem` runs `TryHeal`, which Heal Block fails (items.ts 5768-5780). |
| Red Card against an Explosion user at 0 HP; "Red Card used up, but the attacker was not forced out" | Test, reproduced later (about 1 in 5,000 playouts): a Future Sight set on the holder's slot lands in the Residual and its source is the Pokemon in the user's slot then, which may have switched in during the step; the Red Card forces that one out (items.ts redcard `onAfterMoveSecondary`, the drag in battle.ts's `runAction` tail) and the drag can bring the start-of-step Pokemon back. The invariant tracks the start-of-step foe, so it now skips the step where a `futuremove` on the holder's side lands (there before the step, gone after it). The set gained a Red Card and Future Sight kind (the user stays in play): 49 Red Card hits by a delayed hit, all matching. |
| `healBlockHolds` / `healPath` and a duplicate Heal Block | Test. `volatiles` is a map: the property replaces the volatile and strips it where it assumes none. |
| A Substitute above a quarter of the maximum HP | Not reproduced; not seen in 40 fast runs. |
| Belly Drum and Clangorous Soul | Test, four causes, each cited in the property: a Sitrus, Salac or Lansat Berry the cost triggers in the same step; a Sticky Barb, Leftovers or a Residual volatile (the step compares the HP after the whole turn; this replaces and justifies the stacker's residual skip); a slot condition on the holder's side (Wish, Healing Wish, Lunar Dance, Future Sight act in the same step); Throat Spray after the sound move Clangorous Soul, modelled as a second Special Attack stage. |
| Sleep counter, in the pivot and ability teams | Test. A Rest in the second half of a turn that a pivot split has no choice of its own in that step, and leaves a fresh state (time and startTime 3, a new order); narrowed to that state. |
| PP in the slot teams | Test. A Pokemon that was active, switched out and was dragged back in by Dragon Tail in the same step has the waiting Lunar Dance restore its PP (moves.ts 10586-10589). |
| Coverage thresholds at 100 tests | Generators, not invariants: the refused-eat case (now 13% of cases), Quick Claw and Custap Berry cases, and Destiny Bond's "took the attacker" (now with a future-move cause) are raised well above their thresholds. |

The fast tier passed 6 of 6 full runs (properties and parity); `POKESIM_ONLY=text` runs only the properties whose name contains the text (a debugging aid). The long tier
passes both suites.

**`LATENT(9x)` notes.** All 59 are resolved. Built, checked by the set and made plain comments (or rewritten where they were stale): Lum, Chesto, Healing Wish and Lunar
Dance, Heal Bell and Take Heart against sleep; Outrage's fatigue; Sleep Talk calling Outrage, Hyper Beam, Counter and Mirror Coat; Heal Block against Wish, Rest, Leech
Seed, Sitrus and Leftovers; Focus Sash against Disguise, multi-hit moves, Loaded Dice and confusion damage; Loaded Dice and Wide Lens against Population Bomb and Triple
Axel; Phantom Force against Hurricane, Smack Down and Air Balloon; Mirror Herb and Weakness Policy against the boost moves; Throat Chop against Throat Spray and the
sound moves; Skill Swap and Worry Seed against Disguise, Neutralizing Gas, Insomnia and a sleeper; Fling, Bug Bite and Recycle against every item; Destiny Bond against
Explosion, Memento and Future Sight; the binding moves and Fairy Lock against a lock, charge or recharge; Counter and Mirror Coat against Future Sight and confusion;
Axe Kick; Red Card against Explosion and Future Sight. **Kept**, rewritten as `LATENT, kept` with the reason: Nightmare (not on the whitelist); `useMoveInner`'s
`ignoreAbility` from a condition (no accepted condition has one); Beat Up's `set.species` and `setSpecies`'s recomputed stats (the state keeps no spread; every accepted
forme has its species' own stats); Shaymin-Sky (in no pool); Shadow Force and Sky Drop in `Damage.hs` (not on the whitelist). Stale and deleted: the `inertFlags` entries
for `nosleeptalk`, `heal` and `charge`; the `pendingCondIds` guard of `NLockedMoveEnd`.

**Not done** (reported, with the reason in each):

- The `getStatSpe` and `futureSightMove` aliases and the `OwnSlot` case of `endEffect`.
- Kept as `LATENT` with the reason in the code: the hit loop's `slp` break (battle-actions.ts 954: nothing accepted puts the user to sleep between two hits), and the
  ModifyType/ModifyMove target re-pick (497-503: no handler reads the event's target, and only a non-Ghost Curse retargets). Worry Seed onto a sleeper is built (141 in the
  set): its `onHit` cures the sleep, and Insomnia's `onUpdate` finds none.
- Done after the first report: the exemptions of `liberoUsed`, the Dauntless Shield check, the Air Balloon invariant (a Smack Down volatile grounds first) and the Sitrus
  invariant (Berserk only with `checkedBerserk` false) are narrowed to the cases Showdown allows, each with its comment; `healBellHolds` has sleepers with a sleep state;
  a property keeps Multitype rejected (with the Arceus `onType` note at the species gate in `Engine.Dex`); `ruinSlot` is `actorCode`.
- The 9j set's benchmark (below) shows the top 20% slower than main on identical teams; nothing was optimised.

## Full Gen 9 (slice 10)

The owner widened the scope on 2026-11-27, in two steps. First: "any non uber mon can be used in OU". Then: "we should still have support for every species, item, ability etc in gen 9, even if those mons are in ubers. Basically just full support."

The target is therefore everything Showdown's Gen 9 dex marks as legal (`isNonstandard` empty), Ubers and entries banned in OU included. The usage whitelist (slices 0 to 9) was the first 80%. At the top of slice 9, these are missing:

| | Legal in Gen 9 | Accepted | Missing |
|---|---|---|---|
| Species (team-selectable) | 895 | 875 | 20 |
| Abilities | 310 | 97 | 213 |
| Items | 249 | 79 | 170 |
| Moves | 685 | 507 | 178 |

Six read-only scouts classed every missing entry from its Showdown body. Their per-entry tables are the phases' starting notes, not facts: verify each claim against the source. The tables give each entry's events, keys and Showdown file:line.

- `local/research/slice10/laneA0.md`, `laneA1.md`, `laneA2.md`: the abilities, and the species in laneA2;
- `laneB-items.md`: the items;
- `laneC0.md`, `laneC1.md`: the moves.

`assignment.tsv`, in the same folder, gives every entry exactly one owner.

### Scope decisions

- **The reference stays gen9ou.** Showdown 0.11.11, c7fa6f1, as before. `record.js` builds `new Battle({formatid})` without team validation, so the OU banlist and its validator clauses (Sleep Moves, OHKO, Evasion) do not stop a trace from holding Ubers, Moody, King's Rock, Baton Pass or Spore. The battle-time rules stay those of gen9ou. Note that gen9ou has `!Sleep Clause Mod`.
- **The 37 abilities no legal Pokémon can hold stay rejected.** Each gets the reason "no legal Gen 9 holder" at the gate:

  aerilate, aurabreak, ballfetch, beastboost, colorchange, cottondown, darkaura, defeatist, deltastream, desolateland, emergencyexit, fairyaura, flowergift, forecast, gorillatactics, innardsout, ironbarbs, mimicry, mummy, neuroforce, normalize, parentalbond, pastelveil, perishbody, powerconstruct, primordialsea, refrigerate, rkssystem, schooling, screencleaner, stancechange, steelworker, victorystar, wanderingspirit, wimpout, wonderguard, zenmode.

  Their holders are all Past, Future or Custom. Trace, Skill Swap, Role Play, Entrainment, Doodle, Receiver, Power of Alchemy, Transform and Imposter copy only abilities already in the battle. Mummy and Lingering Aroma spread only themselves. So no legal battle reaches these, and the coverage check could not be satisfied for them. Shedinja (Past) stays accepted as before; Wonder Guard stays rejected.
- **No team acceptance beyond today's.** Recording is unvalidated, and parity already pins every pairing a trace holds. The `arceus` species condition (conditions.ts 856-869) is applied exactly in the types path, before the Type event: its only rival listener is Roost at a lower priority, so the order cannot tie or draw (10b).
- **Doubles-only handlers.**
  - A handler that Showdown runs in singles is implemented, even when it does nothing there. It still enters the speed sort, which can draw on a tie (battle.ts 795-801).
  - A handler singles never reaches is filtered by name, with the citation, as 9f did for Counter's `onRedirectTarget`. Examples: `onAnyRedirectTarget` (RedirectTarget runs only when `activePerHalf > 1`), the pledges' combination conditions, Happy Hour's `onTryHit`.
- **Metronome** is accepted only once every move it can call is accepted. It samples over the whole Gen 9 dex (moves.ts metronome), not over the accepted moves. It is 10z's, last.

### The trace contract (lead decision)

**A trace's `legal` list is the set of choices Showdown accepts.** Today `record.js` reads it from the request sent to the player, and that request hides two things:
- a hidden trap (`tryTrap(true)`: Shadow Tag, Arena Trap, Magnet Pull) shows only as `maybeTrapped` (pokemon.ts 1149-1153), yet `chooseSwitch` rejects the switch (side.ts 996);
- a hidden disable (Imprison) shows the move as enabled (pokemon.ts 1046-1047), yet `chooseMove` rejects it (side.ts 740-755).

`record.js` therefore reads trapping and disabling from the battle's Pokémon objects, not from the request. Revival Blessing's revive request (choose a fainted Pokémon) is the same kind of case. No accepted entry today makes any of these, so every existing trace's lists are unchanged. The base proves this by re-recording a sample of existing sets byte for byte.

The engine's `legalChoices` already means the accepted choices: it reads the true state.

### Phase table

| Phase | Covers (owned entries: `assignment.tsv`) | N |
|---|---|---|
| base-a | state, formes, the trace contract, the export | 0 |
| base-b | event points, rule translation, move edits, CondIds, shared helpers | 0 |
| 10a | modifier abilities: damage, stat, power, accuracy, crit, STAB, weight; Commander and the other singles no-ops (76) | 1500 |
| 10b | items for power, stats and formes; the 68 data items; plates, orbs, crystals, the mask, the rusted items; Multitype and the 20 species; Utility Umbrella, Protective Pads, Ring Target, Lagging Tail, Safety Goggles, Ability Shield, Shed Shell, Iron Ball, Float Stone (113) | 1500 |
| 10c | berries and eating; Gluttony, Ripen, Cheek Pouch, Cud Chew, Harvest, Unnerve, the As Ones' Unnerve half; Pluck, Incinerate, Teatime, Stuff Cheeks, Belch (56) | 1200 |
| 10d | status and volatile guards, on-hit reactions, absorbs, residual abilities (30) | 1200 |
| 10e | move edits (Sheer Force, Serene Grace, Stench, Skill Link, Scrappy, Mind's Eye, Unseen Fist, Strong Jaw), the type changers (Galvanize, Pixilate), and the triggered and consumed items (27) | 1500 |
| 10f | charge, two-turn, accuracy, grounding and OHKO moves; Gravity; No Guard, Lock-On, Minimize; volatile moves on existing events (29) | 1200 |
| 10g | trapping (Mean Look, Spirit Shackle, No Retreat, Shadow Tag, Arena Trap, Magnet Pull), Perish Song, Yawn, Torment, Uproar, Rollout; side guards and rooms; weather suppression (Air Lock, Cloud Nine), Dry Skin, Klutz, the wind abilities (27) | 1200 |
| 10h | type, ability, stat and move-slot rewrites; the ability copiers (Trace, Receiver, Power of Alchemy, Lingering Aroma) (35) | 1200 |
| 10i | formes with stats (Shields Down, Zero to Hero, Terapagos, Ice Face, Hunger Switch with Aura Wheel, Gulp Missile, Battle Bond, Intrepid Sword with Zacian-Crowned, Relic Song); boost, faint and switch-in abilities (34) | 1200 |
| 10j | one-off move bodies, first half (laneC0's C0e) (41) | 1200 |
| 10k | one-off move bodies and key translations, second half (laneC1's C1-a and the translation-only moves) (42) | 1200 |
| 10x | Transform, Imposter, Illusion, Revival Blessing, Imprison, Copycat, Instruct, Fusion Bolt, Fusion Flare (9) | 1000 |
| 10z | stacking and integration: Baton Pass, Shed Tail, Dancer, Metronome; the combined set; the LATENT notes; the scope docs | 3000 |

`assignment.tsv` is binding: a phase implements exactly its own entries. If an entry needs work outside its phase, the phase leaves a `LATENT(10Y)` comment and reports it.

### Base

The base adds no entry and changes no behaviour. The corpus must replay with exactly the same decision points and draws: 37,200 traces at the top of slice 9, plus the Red Card fix's set changes if any.

It has two parts, built in parallel from the top of slice 9, then stacked with base-b on base-a.

**base-a: state, formes, the trace contract, the export.**
1. **The trace contract** (above), in `tools/oracle/record.js`.
   - `legal` drops a switch when the active Pokémon's `trapped` is truthy, `'hidden'` included.
   - It drops a move whose slot's `disabled` is truthy, `'hidden'` included.
   - During a revive request it lists the fainted party members as switch targets: read side.ts `chooseSwitch` and the `revivalblessing` slot condition, and follow exactly what Showdown accepts.

   **Proof:** re-record at least 100 traces from each of three existing sets, with the same arguments and seeds, and show the JSON is byte-identical to the unpacked originals. If a generator cannot reproduce its own traces byte for byte, report it.
2. **The set's spread on the Side.** `sSetSpreads :: V.Vector SetSpread`: the strict, immutable level, nature, EVs and IVs of each team member, as `sSetItems` (9-base) keeps the items.
3. **`monBaseSpecies` and `monBaseStoredStats` on the Mon.**
   - One `setSpecies` / `formeChange` follows pokemon.ts 1409-1528 exactly: `spreadModify` from the set, `updateMaxHp`, permanent against non-permanent, `baseSpecies`, the ability on a permanent change, and the weight and types.
   - 9a's `formeChange` becomes this function. Disguise and Ogerpon's Tera formes must give identical results, and parity checks that.
   - `clearVolatile` runs `setSpecies(baseSpecies)` (pokemon.ts 1581), taking `baseStoredStats` as a fast path when the species is already the base, and a non-permanent forme reverts.
4. **Per-turn and battle move memory**, each written where Showdown writes it. Nothing reads them yet.
   - `hurtThisTurn` and `timesAttacked` on the Mon;
   - `lastMoveUsed`, distinct from `lastMove`, on the Mon;
   - `battle.lastMove`, `lastSuccessfulMoveThisTurn` and `faintedLastTurn`;
   - `moveSlot.used`;
   - `addedType` and a `???` type.

   Per-turn fields go in `monTurn` (9-base).
5. **The export.** Add `nfe` to species in `tools/oracle/export-dex.js`, plus any other field the base needs. Regenerate `data/gen9`. The diff must be the added fields only: report it.
6. **Docs:**
   - CLAUDE.md's scope line becomes "Scope is everything legal in Gen 9 (Showdown's gen9 dex, Ubers and OU bans included). Do not implement mechanics for other generations or build a generation-agnostic framework.";
   - the trace contract goes in docs/oracle-testing.md.

**base-b: event points, rule translation, move edits, CondIds, shared helpers.**
1. **The new event points,** each at its exact Showdown call site, with no listener yet:

   | Event | Call site |
   |---|---|
   | `Accuracy` | battle-actions.ts 802 and 1000. A `true` relay skips the accuracy draw. |
   | `ModifyWeight` | pokemon.ts 707: `getWeight` becomes monadic. |
   | `MaybeTrapPokemon` | in `endTurn` beside `TrapPokemon` (battle.ts). The foe species' other-ability `singleEvent('FoeMaybeTrapPokemon')` loop (battle.ts 1750-1773) only writes `maybeTrapped`, which is not compared: leave it out, with that citation. |
   | `ModifySTAB` | `modifyDamage`, non-Stellar branch |
   | `NegateImmunity` | pokemon.ts 2271: `isImmune` becomes monadic where it must |
   | `HitSide` | with a side-target handler collector |
   | `SideConditionStart` | |
   | `Flinch` | |
   | `Attract` | |
   | `PseudoWeatherChange` | |
   | the start-of-battle species event | Zacian's and Zamazenta's crowned formes (battle.ts 2733) |

   Phases may not add event points. One that needs another stops and reports.
2. **Rule translation** in Rule.hs and Dex.hs. Every accepted move must keep its translation; prove it with a property comparing the old and new rule of every accepted move.
   - **Flags.** The inert flags whose readers are now in scope (`gravity`, `failcopycat`, `failinstruct`, `charge`, `recharge`, `minimize`, `pulse`, `bite`, `dance`, `metronome`, `nosketch`, `failmimic`, `noparentalbond`, `wind`, `notrace`, `pledgecombo`) become real flags on MoveRule. A bitset is fine.
   - **Singles targets.** `adjacentAlly` gives no target and runs the `!target` fail path (battle-actions.ts 529-532); `adjacentAllyOrSelf` is the user (battle.ts 2518-2519); `adjacentFoe` is the foe.
   - **Keys:** `ohko`, `ignoreAbility`, `status: 'slp'` on a move, a top-level `confusion`, and the executable combinations the lanes list.
   - **One table of the keys that add a volatile,** replacing the hand lists at Rule.hs 568-574, 673-678 and 782-786 and Dex.hs 547-576 and 825-848.
   - **Constant handler values** (`onFractionalPriority: -0.1`, `onNegateImmunity: false`, `onEat: false`, `onCriticalHit: false`, Stall's constant) are translated in `effectFor`. A property rejects any accepted entry whose export holds an untranslated constant: an empty `Just []` must never silently drop one.
   - **Ability subOrder exceptions** (battle.ts 993-997) as data.
3. **MoveEdit constructors:**
   - add a secondary;
   - multiply the secondaries' chances;
   - fix the hit count;
   - delete a flag;
   - a per-type `ignoreImmunity`;
   - `typeChangerBoosted`;
   - the Ruin fields for Def, SpD and Atk beside `mvRuinedSpA`;
   - `hasSheerForce` with its deletion of secondaries and `self`.

   Also the `suppressingSecondaries` gates at battle-actions.ts 604 and 1068, and in every accepted path that reads `hasSheerForce`: Life Orb, Throat Spray, Eject Button, Red Card, Kee Berry, Magician, Pickpocket, Berserk and the five accepted moves. Nothing sets them yet.
4. **CondIds** for every new volatile, side condition, slot condition and pseudo-weather the lanes name, pre-added as 9-base did.
5. **Shared helpers, each the one function its users call:**
   - `ignoringItem` (pokemon.ts 900-907) in every item gate and in `hasItemNamed`;
   - per-Pokémon `effectiveWeather` (pokemon.ts 2212-2228);
   - `checkMoveMakesContact` (battle.ts 1303), replacing the inline contact tests;
   - a real `suppressingWeather`;
   - `isGrounded` with its Iron Ball, Gravity and Ingrain clauses (pokemon.ts 2170-2180);
   - `isSemiInvulnerable`'s list.
6. **Existing-path corrections the scouts found,** neutral on the corpus. Verify each against Showdown first.
   - Bug Bite and Fling set `ateBerry` and run `EatItem` only for a berry with `onEat` (moves.ts 1925-1933, 5755-5766).
   - `eatItem`'s 0-HP refusal exempts Jaboca and Rowap (pokemon.ts 1792).
   - Fling's kinds gain `volatileStatus`, and an `effect` dispatched by item.

**Base acceptance:**
- the long tier passes with the exact counts at the top of slice 9;
- `cabal build all --enable-benchmarks` has 0 warnings;
- the benchmark (banana, `taskset -c 2`, 3 interleaved rounds of 5 s, slice6, slice8g and slice9j teams) is within 5% of the top of slice 9. Report a larger cost with a profile.

### Decisions shared by every phase

- **The Showdown referee rules** of CLAUDE.md, and `.claude/rules/engine.md`.
- **State.** Only the base's state table and per-entry state the lead lists below. A phase that needs more stops and reports.
  - 10g: the `trapped` / `trapper` link (which Pokémon holds the other).
  - 10h: Power Trick's swap flag, Mimic's and Sketch's slot rewrite (the move-slot vector against the base move slots).
  - 10i: `bondTriggered`, Supersweet Syrup's `syrupTriggered`, Intrepid Sword's `swordBoost`.
  - 10x: Transform's copied state, Illusion's disguise, the revive request.

  Each is a strict field with a default, reset where Showdown resets it.
- **Event points.** Only base-b's. A phase never adds, removes or moves an event point or a sort.
- **Escape hatches,** allowed only where named:
  - 10x: Transform, Illusion's mask, Revival Blessing's request, Instruct's queue insertion, Copycat's call;
  - 10z: Dancer's re-entrant `runMove`, Metronome's call, Baton Pass's copy.

  Anything else is a handler.
- **Rule kinds.** A phase may add a `MoveEdit` constructor or an exec shape only from base-b's list. A native with three or more identical users becomes one parametrized native (the absorb family, the priority block, the AfterFaint boost, the Origin items' power). That is not a new rule kind.
- **The public interface** (`newBattle`, `request`, `legalChoices`, `step`, `MonadChance`, `Choice`) changes only for 10x's revive request. 10x proposes its shape in its findings before it builds it.
- **Interactions.** Where a mechanic meets another phase's, leave `-- LATENT(10Y): <what>`. 10z resolves them all. Mold Breaker against each new breakable ability, Neutralizing Gas, Sheer Force, Gluttony, the weather suppressors and Utility Umbrella are the known wide ones.
- **Shared lists.** Keep additions in one block per shared list, headed `-- slice 10X`: the CondId, NativeId and EventId enums, `abilityBodies`, `itemBodies`, the native dispatch, the property and cover lists. Do not reorder existing code.
- **Recording.** Each phase's `gen-slice10X.js` scripts its triggers; the lanes' section 4 lists them.
  - Pair each forme with its item.
  - Unvalidated teams are fine; pair each forme with its item all the same.
  - Teams may hold Ubers and OU-banned entries.

### 10-base-a findings

**What base-a adds.** State, formes, the trace contract, the export and the team check; no entry and no behaviour. The corpus replays with the same decision points and
draws (numbers in the PR).

**Set spreads and formes.**
- `sSetSpreads :: SV.Vector SetSpread` on the `Side` (by orig): level, nature index, EVs and IVs, strict and immutable. `Engine.Team.spreadStats` is `battle.spreadModify`
  (`statModify` for HP too); `buildMon` and the forme code both use it.
- `Mon` gains `monBaseSpecies`, `monBaseStoredStats`, `monLastMoveUsed`, `monAddedType`. `Engine.Dispatch.setSpeciesMon` is `setSpecies` (species, types, `addedType`
  cleared, stats, `baseStoredStats`, cached speed); `updateMaxHpMon` is `updateMaxHp` (it compares with `monMaxHp`, there being no Dynamax); `formeChange dx a ns source
  permanent` is `formeChange`: a non-permanent change stops after `setSpecies`, a permanent one sets `baseSpecies`, runs `updateMaxHp`, then the ability part as
  9a had it. 9a's callers (Disguise, Ogerpon's Tera forme) pass `True` and give the results they gave; the recomputation changes nothing for them because every forme they
  change to has the same base stats.
- `revertForme` is `clearVolatile`'s `setSpecies(baseSpecies)`, used by the switch-out and the faint. **Deviation from the design's wording:** Showdown 0.11.11 does not
  restore `storedStats` from `baseStoredStats` there (pokemon.ts 1581 recomputes from `baseSpecies`; `baseStoredStats` is read only by `getMoveRequestData` and gen 1).
  `revertForme` takes `baseStoredStats` when the species is already the base (the same numbers, no recomputation: the hot path of a switch-out) and recomputes when the
  faint path's `formeRegression` has moved `baseSpecies`. A property keeps `baseStoredStats` equal to the base species' stats from the set at every decision point.
- `regressForme` still reads `formeRegression` from the species (a battle-only Ogerpon forme); no flag was added, as no other forme sets it yet (Terapagos, 10i, will).
  On a regressed faint `updateMaxHp` now runs after `clearVolatile`, as battle.ts 2618-2623 does.

**Move memory** (nothing reads it yet), each written where Showdown writes it:
- `msUsed` on the move slot: every `deductPP`, before the PP test (`runMove`); reset for each slot at switch-in (battle-actions.ts 159-161).
- `monLastMoveUsed` (an `Engine.Dex` move index, -1 for null): the start of `useMoveInner` (battle-actions.ts 455), cleared by both clear-volatile sites.
- `hurtThisTurn` and `timesAttacked` in `MonTurn` (`timesAttacked` is not per turn; it sits there to keep `Mon` small): `hurtThisTurn` is the HP left after `damageMon`
  when the damage dealt is not 0 (battle.ts 2155; the direct damage paths do not write it, as in Showdown), reset at `endTurn` except turn 1 and by `clearVolatile`.
  `timesAttacked` is `hit - 1` of the hit loop's exit, added where `gotAttacked` runs (`hitLoop` now returns the count: a break at the top of hit k leaves k - 1, the
  user fainting after hit k leaves k).
- `bLastMove`: `clearActiveMove` without `failed` stores the move in use; `clearActiveMoveFailed` (new) does not. Four call sites use it as Showdown's `clearActiveMove(true)`
  (the residual action, a `BeforeMove` stop, a PP failure, the stop after `MoveAborted`). -1 is null, and also the `recharge` placeholder, which has no dex index.
- `bLastSuccessfulMoveThisTurn`: after the chosen move's `useMove` (which now returns its `moveResult`), the move in use if it did something, else -1; reset at `endTurn`.
- `faintedThisTurn` and `faintedLastTurn` are fields of the **side** in Showdown (side.ts 192-193), not the battle as the design says: `sFaintedThisTurn` and `sFaintedLastTurn`
  (orig or -1), written in `resolveFaints` (battle.ts 2625) and rotated at the end of each side's pass in `endTurn` (1786-1787).
- The `???` type is `Engine.Dex.noType` (-1), which Struggle and a typeless move already use; no id was added to the type table. `addedType` is `monAddedType` (-1 for none),
  cleared by `setSpecies`; `Engine.Damage.monTypes` (a pair) does not read it, so the phase that sets it must widen that.

**The trace contract.** `record.js` `legalChoices(side, opts)` now takes the `Side`. It drops the switches when the active Pokemon's `trapped` is truthy, drops a move whose
slot is truthy-disabled, lists the fainted members during a Revival Blessing revive request, and lists every move of the request when every slot is disabled or out of PP
(`getMoves()` is empty, so every `move N` is Struggle: side.ts 719-728; the design did not name this case, which Imprison on the last Pokemon produces: without it a side with
no legal choice made the recorder loop forever). Proof: 100 traces from each of slice 0 (`gen-slice0.js local/record/base-a-check/slice0 100`), slice 6 and slice 8g
(`gen-slice6.js ... 100 local/traces/slice6-pool.json`, `gen-slice8g.js ... 100 local/traces/slice8g-pool.json`) match `trace-pack unpack` of the packed originals: 100 of 100
each, compared as JSON with keys sorted (the originals' bytes are gone: `unpack` rebuilds each object through aeson, so a byte comparison could only be made after sorting). A hand-made
scenario shows the three new cases: with a bench the request already shows a trap and a disable (`restrictData` is false), so the hidden forms matter for the last Pokemon, whose
legal list previously showed disabled moves as enabled.

**The export.** `nfe` is out of `DROP` in `export-dex.js`; regenerating `data/gen9` adds one line per species (1518 insertions: 988 `false`, 530 `true`) and nothing else. `spNfe` reads it.

**No team acceptance.** The lead dropped the check (design item 5) after it refused 264 recorded traces (167 of 9a, 97 of 9j) that parity already matches: `checkFormeItem`, its property and `spRequiredItems` / `cnForcedForme` are removed. The `arceus` condition is applied by 10b in the types path.

**Tests.** The base's two property edits: Magic Bounce's holder masks `monLastMoveUsed` (the bounced use is the holder's own); Disguise's property wears its species through
`setSpeciesMon` and `updateMaxHpMon` instead of overwriting `monSpecies`, since a forme change now recomputes the maximum HP from the set. New: the
revert property, and a decision-point invariant on `baseStoredStats`.

**Speed.** Against the top of slice 9 (efb6353, built in a scratch worktree), `taskset -c 2`, 5 s, three interleaved rounds, battles/s: slice6 595 to 579 (-2.6%), slice8g 607
to 591 (-2.6%), slice9j 583 to 569 (-2.4%). The cost is `revertForme` (a record update at each switch-out) and the extra `Mon` and `MoveSlot` fields.

**A flaky property that is not the base's.** "Smack Down grounds whatever the types and ability ..." (`groundedHolds`) fails about 1 run in 25 at 2000 tests on the top of slice 9
too: `someBattle` can reach a Pokemon that Smack Down has already grounded, and the property then expects a Magnet Rise lift. Not touched.

**A second unreproduced long-tier failure.** One long run of "every case of: random playouts over the slot teams" failed at `test/props/Main.hs` 2206 (footnote not kept); 7 later long runs of the props, and 3 of that property alone, passed. Not seen on the fast tier.

### 10-base-b findings

The base adds no entry and changes no behaviour: the long tier replays with the counts of the top of slice 9, a dump of every accepted move's rule, handlers
and ignore-ability flag, of every accepted ability, item and species and of every condition is identical before and after (compared field by field, the new
fields set aside), and the new properties check the rest.

**Event points** (all `EventId`s, none with a listener; each costs one mask test where no effect in reach hears it):
`Accuracy` (`Engine.Turn.useMoveHit`'s accuracy step, battle-actions.ts 802, and `multiAccuracy`, 1000: after the stage step, not for Toxic from a Poison type;
the relay is the staged accuracy or the hidden `true` of a move that never misses, and a `true` result skips the draw; the multi-accuracy relay carries the
floor of a fractional accuracy and only a `true` result counts, as every `Accuracy` handler returns `true` or the accuracy back);
`ModifyWeight` (`Engine.Dispatch.getWeight`, monadic; `basePowerCallback` of Low Kick, Grass Knot, Heavy Slam, Heat Crash asks the target's first, as
moves.ts 8487 does); `MaybeTrapPokemon` (`Engine.Turn.endTurn`, after `TrapPokemon`; the condition `!knownType || getImmunity('trapped', pokemon)` is
always true, the typechart having no `trapped` key; the `FoeMaybeTrapPokemon` loop only writes `maybeTrapped`, which is not compared: left out, with the
citation); `ModifySTAB` (`getDamage`, after the random-factor draw and before `modifyDamage`, which now takes the result: the relay is the multiplier scaled by
4096, 4096, 6144 or 8192, and `stabModifier` computes what Showdown computes before the event); `NegateImmunity` (`Engine.Dispatch.isImmuneEv`, the hit step's
`runImmunity`; Showdown passes the type as the event's source, which an engine event cannot carry, so the type name is the relay and the verdict is read from the
result; `isGroundedWith` takes the `negateImmunity` of the Flying clause. `disguiseGuards`, a pure helper, still asks the plain form: LATENT(10b), Ring Target
meeting Mimikyu); `HitSide` (`moveHitSide`: the move's own `onHitSide`, a new `EOwnHitSide` effect, beside `onHitField`); `SideConditionStart`
(`addSideCondition`, with `findSideEventHandlers` and `runEventSide`, the Side-target collector of battle.ts 1049-1116: the source's handlers, then for each
side the active Pokemon's and the side's conditions, `on` for the target's side and `onFoe` for the other, `onAny` for both, then the field's); `Flinch` (the
volatile's `onBeforeMove`); `Attract` (the volatile's `onStart`, after the gender check, a falsy result fails the volatile); `PseudoWeatherChange`
(`addPseudoWeather`); `BattleStart` (`startAction`, for every Pokemon in `sSlots` order, p1 first; `battleStartSpecies` is the hook, a no-op until 10b: the species
conditions are no effects the engine holds). `runEventFull` now splits into the gate and `runSorted`, which `runEventSide` shares.

**Shared helpers.** `ignoringItem` (pokemon.ts 900-907: not in play, Embargo, Magic Room, Klutz unless the item has `ignoreKlutz`; `ignoringItemFling` for
Fling's own check, now made in `flingPrepare`) is read by `hasItemNamed`, whose signature gained the `Battle` (every call site, and the two item gates of
`runEvent` and `singleEvent`, which also exempt `SetAbility`); the property helpers that read the raw item use `holdsRaw`. `Dex` carries `dxKlutz`, `dxMagicRoom`,
`dxGravity`, `dxUmbrella` and `dxUmbrellaWeathers` so each test is an integer comparison, and `Condition` gained `cnIgnoreKlutz`, `cnSuppressWeather` and
`cnFlags` (an ability's `notrace`, `failroleplay`, ...). `suppressingWeather`, `effectiveWeather` and `effectiveWeatherOf` take the `Dex` (field.ts 106-115: a
holder in play, not fainted, not ignoring its ability, `suppressWeather`, not ending); the per-Pokemon one drops sun and rain for an Utility Umbrella holder, and
the sites that Showdown reads as `field.isWeather` keep the field's. `checkMoveMakesContact` (Protective Pads) replaces the inline tests at the seven sites that
Showdown asks it (Rocky Helmet, Rough Skin, Gooey, Static and Flame Body, Cute Charm, Sticky Barb, the protect family); Pickpocket reads the flag directly, as
Showdown does. `isGroundedWith` has the Gravity, Ingrain, Iron Ball and Telekinesis clauses in Showdown's order (LATENT: the Burn Up `???` clause, which needs the
type base-a adds); `isSemiInvulnerable` has the whole list (LATENT: Sky Drop's foe clause, a Past move).

**Rule translation.** `MoveFlag` and `mrFlags` (a bit set) carry gravity, failcopycat, failinstruct, recharge, minimize, pulse, bite, dance, metronome, nosketch,
failmimic, noparentalbond, wind and pledgecombo; `charge` stays `mrCharge`. Singles targets: `adjacentAlly` is the new `TargetNone`, which `useMoveInner` ends
before Pressure (battle-actions.ts 529-532), `adjacentAllyOrSelf` the user, `adjacentFoe` the foe. `mrOhko`, `mrIgnoreAbility` (the move in use starts with it),
`status: 'slp'` and a top-level `confusion` translate. **Decision for the lead:** none of them, and none of the combinations the lanes list ([EBoost, EConfuse],
[EBoost, EStatus], [EBoost, EOwnVolatile], [EConfuse]), is *executable*: each would make handler-less moves (Moongeist Beam, Fissure, Confuse Ray, Flatter,
Swagger, Toxic Thread, Spore, Coaching) accepted with no trace, so `executable` refuses the ohko, ignore-ability, sleep and no-target rules (a clause each, for the
owning phase to delete) and the combinations are the phases' to add as shapes beside their traces. The closed list a phase may add from: [EBoost, EConfuse], [EBoost, EStatus], [EBoost, EOwnVolatile] (on the foe and on the user) and [EConfuse] (on the foe); likewise the binding-move rows (Sand Tomb, Thunder Cage, Wrap, Bind). For the same reason the binding moves with a supported
condition (Sand Tomb, Thunder Cage, Wrap, Bind) are not in the volatile table. `volatileRows` (Rule.hs) is the one table of the volatiles a move's keys add, and
replaces the hand lists of Rule.hs and Dex.hs: `moveRule` translates a `volatileStatus`, `self.volatileStatus` or secondary's volatile only through a row,
`Engine.Dex` accepts the move only when each condition its rows name is supported (one check for what slices 7a to 9h checked by hand, the same messages), and
`moveVolatile` reads the row. Constant handler values are translated in `effectFor`: a non-function `on<Event>` key that names an engine event is a handler, named
and given `BConst` unless the effect's table has a body (so the old Shell Armor, mustrecharge and Phantom Force special cases are gone); `FractionalPriority` is in
tenths of a bracket. A property reads the export and the handlers of every supported ability and item. `abilitySubOrder` is the data of battle.ts 993-997
(Poison Touch and Perish Body 6, Stall 9). `conditionField` knows Echoed Voice's handler-added pseudo-weather.

**Move edits.** `MEAddSecondary`, `MEMultiplySecondaryChance`, `MEFixHits`, `MEDeleteFlag` and `MENoProtect` (beside `MENoContact`), `MEIgnoreImmunityType`
(`mvIgnoreImmunityTypes`, read by the hit step), `METypeChangerBoosted` (`mvTypeChangerBoosted`: the ability index, compared with the holder's) and `MESheerForce`
(`mvHasSheerForce` and `muHasSheerForce` on `MoveInUse`, the one State change outside the design: it lets `suppressingSecondaries` read the move in use as
`suppressingAbility` does). The Ruin fields for Atk, Def and SpD sit beside `mvRuinedSpA`. `suppressingSecondaries` gates `AfterMoveSecondarySelf` (battle-actions.ts
604, in three places) and `AfterMoveSecondary` (1068), which covers Life Orb, Throat Spray, Magician, Eject Button, Red Card, Kee Berry, Pickpocket; Berserk's
`onDamage` reads it, and Ceaseless Edge, Stone Axe, Rapid Spin, Mortal Spin and Sparkling Aria read `hasSheerForce` as moves.ts does. Nothing sets any of them.

**CondIds.** Forty-four volatiles are pre-added in a `-- slice 10 base` block (the lanes' moves, `trapped`, `trapper`, `gem`, `micleberry`, `leppaberry`, `truant`,
`embargo`, `telekinesis`, `skydrop`, and the bare ones of the charge moves), each with the data of conditions.json, the move's or the item's `condition` block, or none
(`conditionFor` now reads a move's block by name, with no list). `pendingCondIds` returns, in blocks by phase; Embargo, Sky Drop and Telekinesis have no phase (Past
moves; helpers read them) and stay. Side conditions and pseudo-weathers already have field-condition ids (the table is built from every move's key).

**Existing-path corrections.** Bug Bite and Fling run `EatItem` only when `Eat` returned truthy and set `ateBerry` only for a berry with an `onEat` that is not the
constant false (`itemHasOnEat`); `eatItem`'s 0-HP refusal exempts Jaboca and Rowap; Fling's kinds gain `FlingVolatile` (King's Rock, Razor Fang: a no-chance secondary
through the volatile table) and the effect is dispatched by item (`flingEffect`; Mental Herb's is the one with a body).


### 10a findings

**What 10a adds.** 76 abilities, all handlers on events that exist: `abilityBodies` holds them in a block headed `-- slice 10a`, their natives are in `Engine.Event` and
`Engine.Dispatch` under the same heading. The set is `slice10a` (1500 traces, `tools/oracle/gen-slice10a.js`). It passed on the first full run (1500 of 1500); the only
divergence on the way was the one below, in the first 300.

**Shared natives** (one body, several abilities; the parameter types sit in `Engine.Event`):
- `NPriorityBlockTryMove`: Armor Tail and Dazzling; 10d's Queenly Majesty is the same body and only needs the line `(PFoe, EvTryMove, BNative NPriorityBlockTryMove)`.
- `NRuinModify RuinStat`: Tablets (Atk), Sword (Def), Beads (SpD). Vessel's `NVesselOfRuinSpA` is the fourth and was left as it was.
- `NAbsorbTryHit AbsorbKind`: Volt Absorb, Storm Drain, Well-Baked Body. 10d's absorbs may add constructors to `AbsorbKind`.
- `NHitBoostDamagingHit HitBoostKind`: Stamina, Water Compaction, Steam Engine, Thermal Exchange. `NAccuracyModify AccuracyKind`: Sand Veil, Snow Cloak, Tangled Feet,
  Wonder Skin (the holder's), Compound Eyes and Hustle (the user's). `NFlagBasePower PowerFlag`: Iron Fist, Mega Launcher, Tough Claws, Punk Rock. `NSourceDamage
  SourceDamageKind`: Fluffy, Ice Scales, Punk Rock.
- Reused as they were: Keen Eye's pair (Illuminate), Clear Body (White Smoke), Guard Dog's `DragOut` (Suction Cups), Insomnia's three (Vital Spirit), Water Bubble's two (Water
  Veil, Thermal Exchange), Gooey (Tangling Hair), Scope Lens (Super Luck), Multiscale (Shadow Shield, which is not `breakable`), Mold Breaker (Teravolt, Turboblaze), Sand Rush's
  immunity (Sand Force, Sand Veil), Electric Surge and Drought (Hadron Engine, Orichalcum Pulse). Data rules: Dragon's Maw, Rocky Payload, Fur Coat, Grass Pelt, Surge Surfer,
  Steely Spirit, and the stat halves of Hadron Engine, Orichalcum Pulse and Solar Power. Battle Armor is Shell Armor's constant.
- Adaptability (`ModifySTAB`), Heavy Metal and Light Metal (`ModifyWeight`; Light Metal's body is Float Stone's too, for 10b) use the base's events.

**Singles no-ops** (`NSinglesNoOp`: a real body that does nothing, so the handler still enters the speed sort). Each Showdown line, in data/abilities.ts:
- Commander (604): `onStart`, `onUpdate` and `onAnySwitchIn` (priority -2). `onUpdate` returns at `gameType !== 'doubles'`, and the other two only call it. Showdown runs `Start` for
  an ability that has `onAnySwitchIn` only through `singleEvent('Start')` (battle.ts 1030-1037 gives `onStart` as `onSwitchIn` only when there is no `onAnySwitchIn`).
- Minus (2644), Plus (3318): `pokemon.allies()` leaves the Pokemon itself out. Power Spot (3413): `attacker !== this.effectState.target`, and `alliesAndSelf` of the attacker is the
  attacker. Telepathy (4933): `target !== source && target.isAlly(source)`. Symbiosis (4839): the holder's own item use clears the item first (pokemon.ts 1827, 1863-1867), so
  `takeItem()` finds none.
- Propeller Tail (3487) and Stalwart (4504) set `tracksTarget`, read by `getTarget` (battle.ts 2453-2463) and `getMoveTargets` (pokemon.ts 850), which agree with the plain
  choice for the one foe of singles. Storm Drain's `onAnyRedirectTarget` is dropped by name in `Engine.Dex.effectFor`, with the citation pokemon.ts 850 (`activePerHalf > 1`).
- Honey Gather and Run Away have no handler and no test of their id in `sim/`: `Just []`.

**Behaviour that surprised me.**
- Armor Tail and Dazzling do act in singles. `runEvent('TryMove', pokemon, target, move)` has no relay value (battle-actions.ts 554-556), so the handler's `source` is the move's
  target, and in singles that is the holder itself, which is its own ally. Any foe move with priority above 0.1 is refused. For a move on the user, a side or the field the target is
  the user (`getRandomTarget`, battle.ts 2516-2517), so a foe's Recover is not blocked. `moveTryMove` now passes that target; the first 300 traces had one divergence from it.
- `chainModify` returns undefined (battle.ts 2337-2346); Hustle's `onModifyAtk` uses `this.modify`, a replacement of the stat, and Tablets of Ruin tests `!move.ruinedAtk`
  where Beads and Sword test `!move.ruinedX?.hasAbility(...)`: the same in singles.
- Quick Draw's `move.category !== 'Status'` is true for the `recharge` placeholder (a move Showdown does not have: `category` is undefined), so a Quick Draw holder that recharges
  draws `randomChance(3, 10)`. The native does the same for the `Nothing` move.
- Quick Feet is read by name in par's `onModifySpe` (conditions.ts 31-37): `finalModify` still runs, the halving does not. Mycelium Might is read by name in Quick Claw's and
  Custap Berry's `onFractionalPriority` (items.ts 1257, 5016): both natives return first for a Status move.
- A Stellar Terastallized user never runs `ModifySTAB` (battle-actions.ts 1828-1847: the `else` belongs to `terastallized === 'Stellar'`), including for a type it has boosted.
  base-b's gate was `stellarBoosts`; it is `isStellar` now, with the 1.5 or 1 of `isSTAB` in that case (`stabModifier`). Neutral on the corpus; Adaptability is the first listener.
- Adaptability's `hasType` reads the current types, so a Tera user of another type keeps the 1.5 it had for an original type.

**Properties.**
- `modifierPlayouts`: random playouts over `genModifierTeams` keep the invariants; covers for a Ruin holder, a Quick Feet holder with a status and an Armor Tail or Dazzling holder in play.
- `modifierAbilities`: as 8b's `damageAbilities`, the sign of each plain modifier ability against the damage without it, and that every hit it does not name is unchanged. Exemptions: the
  stat-based ones (Hustle, Fur Coat, Marvel Scale, the Ruin abilities) skip a move with `overrideOffensiveStat`, `overrideDefensiveStat` or `overrideOffensivePokemon` (Body Press, Foul
  Play, Psyshock: they read another stat than the category's, battle-actions.ts 1729-1734, 1766-1767).
- `quickFeetSpeed` (a statused holder is at least as fast as with no ability, an unstatused one equal) and `metalWeights` (a heavier target never lowers Low Kick and Grass Knot nor raises
  Heavy Slam, and Heavy Metal is at least as heavy as none, which is at least as heavy as Light Metal).

**LATENT notes left in the source.** `LATENT(doubles)` for Adaptability's `forceSTAB` (Pledge combinations), Storm Drain's redirect, the Ruin marks (more than one foe); Megalauncher's
Heal Pulse and the Plus and Minus readers in Gear Up and Magnetic Flux are other phases' moves, and read the ability by name (moves.ts 8416, 6496, 10844). Simple Beam (10h) gives Simple.
### 10b findings

**What it adds.** 112 items (the 68 data items as `Just []`, the 15 plates, Hearthflame Mask, the six orbs and crystals, the Rusted Sword and Shield, the six power items,
Razor Claw, Muscle Band, Bright Powder, Zoom Lens, Safety Goggles, Eviolite, Iron Ball, Float Stone, Utility Umbrella, Protective Pads, Ability Shield, Ring Target, Lagging
Tail, Shed Shell), the ability Multitype and 19 species (the 15 Arceus formes, the three Origin formes, Ogerpon-Hearthflame). Shaymin-Sky stays out: its freeze and Serene
Grace are 10i's and 10e's, and the phase notes give its rejection to 10i.

**The `arceus` species condition** is `Engine.Damage.monTypesPreTera`. It is not an effect the engine holds. It runs before the volatiles, as its priority 1 comes before Roost's -1:
- the Pokemon is in play (`monActive`: a Pokemon out of play has no handlers for a `runEvent` on itself, battle.ts 1075, so a benched Arceus shows its forme's type, which the
  snapshot reads);
- the raw ability is Multitype (`pokemon.ability`, not `hasAbility`) and the base species is Arceus;
- the type is the item's `onPlate`, or Normal. `dxPlateType` and `dxMultitype` are the two new `Dex` fields it reads, and `dxIronBall` is the third.
Terastallization returns before the event (`monTypes` handles it first). `onlyRoostListensToType` checks that Roost is the one other listener, at priority -1.
Sky Plate with Roost on an Arceus-Flying gives Normal, because the plate's Flying is removed after it is set. Silvally's condition only returns the types it is given
(RKS System has no legal holder), so it is not modelled. LATENT(10x): `pokemon.transformed` returns the types unchanged.

**Rusted Sword and Shield** are `battleStartSpecies` (conditions.ts 886-940), run by base-b's start action for every Pokemon: a Zacian or Zamazenta that holds its item (the raw
item) is set to the Crowned forme with `setSpeciesMon`, `monBaseSpecies` becomes the Crowned forme, the ability is set with 9c's `setAbility` in its forme-change form and becomes
the base ability, and the first Iron Head slot becomes Behemoth Blade or Bash with the PP of 3 PP Ups (8). It is no `formeChange`: Showdown does not call `updateMaxHp` there and
sets the ability whatever it was. The Zamazenta traces pass, with Dauntless Shield's Start run on a Pokemon out of play as Showdown runs it.
**Zacian is not in the set.** Its crowned ability, Intrepid Sword, is 10i's: its Start boost of +1 Attack is missing from the engine, so every Zacian with the sword diverges at
its first switch-in (traces 16, 40 and 44 of a first recording failed on exactly `boosts.atk`, and nothing else). The set puts the sword on a Pokemon of another species, so the
item is on a team but the forme change is only seen for Zamazenta. `SLICE10B_ZACIAN=1 node tools/oracle/gen-slice10b.js ...` builds the Zacian teams; 10z should record them once
10i is in. LATENT(10i) is in `battleStartSpecies`.

**Items.**
- The orbs and crystals are one native, `NOriginPower`, and the crystals, the globe, the core and the two Rusted items share `NSpeciesTakeItem`: each reads the item id and
  compares the base species name (`baseSpecies.num` is the same for every forme of a species). Both use `monBaseSpecies`, so a Transformed Pokemon (10x) will be right. The plates
  use the existing `NPlateTakeItem`; Hearthflame Mask is one line like the other masks.
- Iron Ball's `onEffectiveness` is read in `Engine.Damage.hitTypeMod`, as Disguise's is (the type chart is pure). It returns 0 for **every** type of a Flying holder that a Ground
  move hits (unless Ingrain, Smack Down or Gravity), so a Flying/Electric holder takes neutral damage, not super-effective. `moveEventsOnlyOfMoves` exempts it. Smack Down's
  `onStart` reads Iron Ball. `isGroundedWith` already had the item.
- Ring Target is the constant `onNegateImmunity: false`, translated by base-b. `isImmune`, which the Disguise guard uses, now asks for the holder's item (the one listener in a legal
  battle: Foresight and Miracle Eye are Past moves); that settles base-b's LATENT(10b).
- Eviolite reads `spNfe` of the base species. Float Stone halves `ModifyWeight`. Zoom Lens reads `willMove` of the event's target. Safety Goggles reuses Overcoat's two bodies.
- Utility Umbrella's `onStart`, `onUpdate` and `onEnd` run `WeatherChange` on the holder when the field's effective weather is a sun or rain; `inactive` is `esA` of the item state.
  Protosynthesis is the one listener. LATENT(10g): Magic Room.
- Shed Shell's `onTrapPokemon` clears `monTrapped`, after the trappers (priority -10). Its `onMaybeTrapPokemon` has a body that does nothing (`maybeTrapped` is not in the state);
  Showdown runs it in singles, so it takes part in the sort.
- Ability Shield's `onSetAbility` returns null; the dispatcher already exempts `SetAbility` from `ignoringItem`, and `ignoringAbility`, `suppressingAbility` and Neutralizing Gas
  already read the item. LATENT(10h): Trace and Gastro Acid.
- Protective Pads, Ring Target and Lagging Tail are `Just []`: the pads are read by `checkMoveMakesContact`, the other two are constants that `effectFor` turns into handlers.

**One change outside the items: a hit with no damage number.** Flower Sweet flings at power 0, and `getDamage` returns `undefined` for it before the crit roll
(battle-actions.ts 1678), so Showdown draws neither the crit roll nor the damage roll, skips `spreadDamage`, `DamagingHit`, `AfterHit` and `timesAttacked`, and still runs the
move's own steps and `gotAttacked`. The engine had clamped the power to 1. `getDamage` now returns `noDamageHit` (-1) for Fling with a power of 0 (only Fling can be exactly 0: the engine floors Eruption's and Water Spout's callbacks, which Showdown does not,
so their fraction below 1 reads as 0 here and must still clamp to 1; the first version of this edit broke four traces of 9f and 9j on exactly that); `hitTarget` goes straight to the
rest of the hit, `hitSubstitute` treats it as a failed `onTryPrimaryHit`, and `hitEffects` and `afterHits` read -1 as "not a number". Nothing else has an exact power of 0. This is
a small edit of the hit step in `Engine.Turn`, not a new event point or sort.

**Surprises.**
- `chainModify` returns nothing, so the generator counts an item's modifier by wrapping `chainModify`, not the handler's result.
- Showdown ignores `terastallize` on a locked move although the request does not list it. A scripted choice that carries it is accepted and the trace's own `legal` list would not
  hold it; the generator records that step again without the flag.
- The first snapshot of a battle is taken in team preview, with no Pokemon in play, so every Type event there has no handler: the stored types are shown.

**Existing properties that the items reach**, each changed by the exact case:
- `moveEventsOnlyOfMoves`: Iron Ball's `onEffectiveness` is the second exemption, after Disguise's (items.ts 3062-3075; `hitTypeMod` reads it).
- `effectsSupported`: Ring Target and Lagging Tail list their constant as a body (`BConst`), so that the table names every handler the effect runs.
- `itemMoves` (Knock Off, Thief, Trick): the crystals, globe, core and Rusted items refuse for their species like the plates (`boundItems10b`); the property wears the species as the
  base species too (`monBaseSpecies`), which these items read.
- `groundedHolds` (Smack Down, Magnet Rise): an Iron Ball holder is grounded whatever lifts it, and so is a Pokemon that already has Smack Down (pokemon.ts 2170-2182 asks both
  before Magnet Rise). The second case was the property's known flake.
- `fractionalPriority`: Lagging Tail adds -0.1 (a cover for it; the Custap Berry covers got an even share of HP above and below a quarter, as the cover under it failed about 1 run in 60).

**Failures that are not 10b's.** Two rare ones showed in the fast tier and involve no 10b entry. Neither is settled here.
- `random playouts over the slot teams`: `P2 1: a volatile that breaks its invariant [(19,79,-1,0)]`, a Substitute (id 19) of 79 HP, once in a fast run (59 tests); 40 later runs of the
  long variant ("every case of ...") are in the report. Base-a's findings record an unreproduced failure of this property too.
- `random playouts over teams heavy in self-switch moves ...` (`Main.hs` 322): `P2: Supreme Overlord with fallen 1 and totalFainted 0`, once in 3037 tests. The teams are
  old species. Libero's and Supreme Overlord's states both use `esA` (Libero's "used" is 1, Supreme Overlord's `fallen` is the same field), and Skill Swap moves an ability between
  Pokemon; I think a stale 1 outlives the swap-back, but have not shown it.

**Properties** (`test/props/Main.hs`, `Playout.hs`): `items10bPlayouts` (teams heavy in the new items and species, with `state10b` and `step10b`: a species-bound item stays with its
species and a Pokemon of the species never gains one; a holder of a Rusted item is Crowned with no Iron Head slot once the battle has started; an Arceus in play with Multitype has
its plate's type), `multitypeTypes` (the species condition on a worn species, ability, item and Roost: the order, Tera and a Pokemon out of play), `shedShellTrap` (the TrapPokemon event with and
without the item, a binding volatile and Fairy Lock), `dataItems10b` (the 68 items are
accepted with an empty handler list, and no accepted item with an empty list has an event key in the export). Exemptions added to existing invariants, each exact:
- `checkBattle`'s type invariant: an Arceus in play with Multitype (conditions.ts 856-870), computed from the plate table of items.ts;
- its trapped-flag invariant: a holder of a usable Shed Shell (items.ts 5657-5665);
- its PP invariant: the slot that the crowned formes' battle-start swap turns from Iron Head into Behemoth Blade or Bash (conditions.ts 886-940), only for that move pair;
- its base-ability invariant: the Crowned formes of Zacian and Zamazenta, as Ogerpon's Tera formes are (`pokemon.baseAbility = pokemon.ability`, conditions.ts 886-940).

### 10c findings

Phase 10c accepts 56 entries: 41 berries, the abilities Gluttony, Ripen, Cheek Pouch, Cud Chew, Harvest, Unnerve, Anger Shell, Battery, Friend Guard and Healer, and the moves
Pluck, Incinerate, Belch, Stuff Cheeks and Teatime. Every berry is eaten through `eatItem` (9h) or the Eat event of Bug Bite, Pluck and Fling. `data/gen9` and the rule
vocabulary are unchanged; the new natives sit in one block in `Engine.Dispatch.runNative` (`-- slice 10c`).

**Pinch berries and Gluttony.** `pinchBerryReady` is the one test of `hp <= maxhp / 4 || (hp <= maxhp / 2 && hasAbility('gluttony') && abilityState.gluttony)`. Lansat, Salac
(`NPinchBerryUpdate`), Custap (`NCustapFractionalPriority`), Micle (its Residual), Starf, Ganlon, Liechi, Petaya, Apicot and the five healing berries read it. Gluttony's flag is its
ability state's `esA` (1; -1 is "never written"). Its `onStart` and every Damage event set it. Neutralizing Gas's end resets it (abilities.ts 2960) after the restart. Sitrus and
Oran are no pinch berries (half HP, no Gluttony). The Gluttony half is a cover in `updateTriggers`.

**Healing berries and confusion.** Aguav, Figy, Iapapa, Mago and Wiki are one body keyed on the item. Their `onTryEatItem` asks TryHeal for a third. The heal is `max 1 (maxhp / 3)`. The
confusion comes from the set's nature (`setSpreadOf`, base-a): `natMinus` is spd, atk, def, spe, spa for them. A holder already confused stays so. `addVolatile('confusion')` draws the
duration, so a matching nature costs one draw. Oran heals 10. Starf Berry draws `sample(stats)` even for one candidate, over atk, def, spa, spd and spe below +6.

**Ripen.** `onTryHeal` and `onChangeBoost` double what a berry does, read from the effect (`cEffect`) of the heal or the boost. `onSourceModifyDamage` (priority -1) halves again once, when the
berry just eaten was one of the 18 resist berries (Chilan included): `onEatItem` records that in `esA`, and the halving resets it. Leppa reads Ripen by name (20 PP), Jaboca and Rowap too (a
quarter). `onTryEatItem` (priority -1) only logs, and is a real handler for the sort.

**Resist berries.** The twelve new ones are `resistBerries` and `resistBerryType` entries of `NResistBerry`. Chilan has its own body (`NChilanModifyDamage`: any Normal move, no
`typeMod`).

**Jaboca and Rowap.** `DamagingHit`'s target is an array in Showdown (battle-actions.ts 1182), so the eat has no `source`. The holder may be at 0 HP (`eatItem`, base-b). The damage is
`max 1 (maxhp / 8)` (a quarter with Ripen), to the attacker, from the holder, unless the attacker has Magic Guard or is not in play.

**Enigma and Maranga.** Enigma's `onHit` is the target's `Hit` event: a hit with `typeMod > 0` eats it and heals a quarter with the attacker as the heal's source. Maranga is Kee Berry's two
natives with the category and the stat chosen by the item.

**Micle.** `onResidual` eats it; `onEat` adds the `micleberry` volatile (duration 2). Its `onSourceAccuracy` is `nativeBody CMicleBerry PSource EvAccuracy`: a move that is no OHKO removes the
volatile and, for a numeric accuracy, multiplies by 4915/4096. The item's own `handlers` list carries `condition.onSourceAccuracy`, which `Engine.Dex.effectFor` filters out for the item as it
does for Metronome.

**The six Eat-less berries.** `onEat: false` is a constant handler. The table says `[(POwn, EvEat, BConst (RBool False))]`, as Shell Armor's does, so the base's property that every handler
the export lists has a body holds. Teatime and Stuff Cheeks eat them (`eatItem` ignores the result of Eat); Bug Bite, Pluck and Fling neither run EatItem nor set `ateBerry`.

**Leppa.** The eat gives 10 PP (20 with Ripen) to the first slot at 0 PP, else the first below its maximum. Bug Bite, Pluck (moves.ts 1929, 13459) and Fling (5762) set the former holder's
staleness `external` when a Leppa Berry was eaten. That is new to the state: the invariant on stale Pokemon now allows `external` in a battle that has a Leppa Berry in a set.
`CLeppaBerry` is Mystery Berry's volatile (a Past item): it stays in `pendingCondIds`.

**Unnerve.** `unnerveHandlers` (Effects.hs) is the ability's three handlers: `onStart` (switch-in priority 1) and `onEnd` set `esA`, and `onFoeTryEatItem` returns false while it is 1. `eatItem`
asks TryEatItem unless forced, so Stuff Cheeks and Teatime ignore Unnerve. LATENT(10i): As One (Glastrier) and (Spectrier) are 10i's entries. Their Unnerve half is `unnerveHandlers`, which
10i's table entries append `(PSource, EvAfterFaint, ...)` to. They are not accepted here.

**Cud Chew.** `onEatItem` records the berry (`esA`, an item index) and a counter (`esB`), 2, or 1 when the queue is empty (`!this.queue.peek()`: a berry eaten during the residual action). Bug
Bite and Pluck run EatItem with their move, which the handler tests. Fling's `onPrepareHit` runs the thrower's `EatItem` (moves.ts 5750), so `flingPrepare` does too. `onResidual` (order 28,
subOrder 2) counts down and at 0 runs `singleEvent('Eat')`, `runEvent('EatItem')` and sets `ateBerry`.

**Harvest.** `onResidual` (order 28, subOrder 2): the field's sun skips `randomChance(1, 2)`; then a Pokemon with no item and a berry as `lastItem` gets it back (`setItem`), and `lastItem` is cleared.
Bug Bite and Pluck set no `lastItem` for the eater.

**Anger Shell.** Berserk's three natives, with the boost chosen by the ability. Showdown's `smartTarget` clause is false in singles.

**The doubles-only abilities.** Battery's `onAllyBasePower` is collected for the attacker and its allies (`alliesAndSelf`), so it runs in singles, and `attacker !== holder` fails. Friend Guard's
`onAnyModifyDamage` and Healer's `onResidual` (order 5, subOrder 3: `adjacentAllies()` is empty, no draw) run too. They are `NLogOnly` bodies, in the speed sorts they join.

**The moves.** Pluck is Bug Bite's body (`NBugBiteHit`). Incinerate takes a berry from its target (`takeItem`; LATENT(10e): a gem). Belch's `onTry` is `ateBerry`, and its
`onDisableMove` and Stuff Cheeks' (a berry held) are the move's own: `endTurn` runs them in the same loop as `cantusetwice` (battle.ts 1709-1715, `moveOwnDisable`), so Belch is disabled at every
request until a berry is eaten, the first included, and `onTry` never fails in practice. Stuff Cheeks' `onHit` raises Defense by 2 and then `eatItem(true)`; a failed boost ends the move like
`false` (Showdown returns `null`: only the `-fail` line differs). Teatime's `onHitField` runs `Invulnerability` and `TryHit` on every Pokemon in play first, then each berry holder eats with the user as `source`.

**Tests.** `updateTriggers`: a berry of the `onUpdate` list is eaten by `runEvent('Update')` exactly when its trigger holds and nothing refuses it (Unnerve, Heal Block, Berserk's and Anger Shell's flag).
`eatEffects`: the berries of the phase eaten by `eatItem(true)` do what they do, with Ripen and Cheek Pouch, and draw what Starf Berry and the confusion berries draw. `eatingPlayouts`: random
playouts over `genEatTeams` keep every invariant. The decision-point invariant now has the new berries' triggers (`updateTrigger`), with one exemption for each thing Showdown refuses a berry
for. `slotAllowed` knows Belch's and Stuff Cheeks' own disabling. The stale-Pokemon invariant allows Leppa's external staleness (moves.ts 1929, 5762, 13459). The PP invariant allows a gain of 1 to 20 when
the Pokemon, or its foe in play, held a Leppa Berry at the start of the step. `substituteCost` and `selfCostMoves` skip a user whose Update berry's trigger holds after the cost (the
berry eats in the step). `recycleAndBugBite` leaves the other berries out (their eats draw).

**The set.** `tools/oracle/gen-slice10c.js` records `slice10c`: 1200 traces (1034 scripted, 166 random over teams sprinkled with the entries), 106,218 turns, 222,952 draws. The scripted kinds
are pinch, status, oran, leppa, resist, enigma, recoil (Jaboca and Rowap), maranga, evberry, unnerve, cudchew, cheekpouch, harvest, ripen, gluttony, angershell, belch, stuff, teatime and
incinerate. The tally is read from Showdown's own events: every one of the 41 berries was eaten (13 times at the fewest, Charti Berry; 135 Jaboca); Gluttony ate above a quarter 46 times and
had its flag reset by Neutralizing Gas's end 40 times; Ripen doubled a heal 22 times, a boost 20, Leppa's PP 7, a resist berry's weakening 33 and a Jaboca or Rowap Berry's damage 23; Micle's
volatile was added 58 times and used 20; Cud Chew remembered 44 berries and ate 44 again (11 Bug Bite or Pluck eats were not recorded, 5 Fling throws were); Harvest brought back 146 (19 in sun);
Unnerve refused 711 eats; Anger Shell boosted 86 times; Stuff Cheeks failed its boost 14 times; Teatime had no target 569 times and fed 259; Incinerate burned 143 berries; Pluck ate 157; Bug Bite
or Pluck fed 61 and Fling 24 Eat-less berries. Two counters stay at 0 by construction: Belch's `onTry` never fails (its slot is disabled at every request until a berry is eaten), and Incinerate
never meets a gem (the gems are 10e's). The doubles-only abilities ran at every move action they were in play for.

### 10d findings

**What 10d adds.** Thirty abilities, all as handlers reached through the dispatcher, in a `-- slice 10d` block of `abilityBodies`: Aftermath, Aroma Veil, Comatose,
Corrosion, Cursed Body, Damp, Early Bird, Earth Eater, Effect Spore, Electromorphosis, Hospitality, Ice Body, Immunity, Lightning Rod, Limber, Liquid Ooze, Magma Armor,
Moody, Motor Drive, Oblivious, Opportunist, Own Tempo, Pickup, Poison Point, Poison Touch, Queenly Majesty, Rain Dish, Rattled, Rock Head and Sand Spit. No state, event
point, rule kind or MoveEdit was added. `NativeId` has a block of 36 constructors.

**Edits to existing bodies.**
- Comatose is read as `hasAbility('comatose')` in Rest (`NRestTry`), Sleep Talk (`NSleepTalkTry`) and Bad Dreams (`NBadDreamsResidual`) since 9b and 8d. Only Hex's
  `NHexPower` needed an edit (moves.ts 8618). Dream Eater, Infernal Parade, Nightmare, Snore and Wake-Up Slap (moves.ts 4267, 9553, 12720, 17167, 20476) are not accepted
  yet and read it when they arrive.
- Early Bird is in `NSlpBeforeMove` since 9b (conditions.ts 67-70). It is accepted with `Just []`.
- Corrosion is in `setStatusFx` (pokemon.ts 1731-1732): a source with it skips the whole immunity step (the type table and the `Immunity` event) for psn and tox. The
  `SetStatus` event still runs.
- `eachEventFx` passes an effect to `eachEvent`, as battle.ts 472 does (`effect = this.effect`). The weather's residual hands its key to the `Weather` event, which Rain
  Dish and Ice Body read as `effect.id`. `eachEvent` is `eachEventFx` with no effect.
- `hitLoop` breaks when the user fell asleep between two hits of its own multi-hit move (battle-actions.ts 954). It was a LATENT of 3b, reachable now by Effect Spore (a
  contact hit of Population Bomb or Triple Axel that puts the attacker to sleep). `isSleepUsable` is `move.sleepUsable || sourceEffect.sleepUsable`: a user that was asleep
  when the move began can only be using a sleep-usable move or Sleep Talk's call, so the engine reads "asleep at the start" for the second.
- `Engine.Dex.effectFor` drops two handlers no singles battle runs, with the citation: Lightning Rod's `onAnyRedirectTarget` (pokemon.ts 850-851, `activePerHalf > 1`) and
  Opportunist's `onAnyAfterMega` (Gen 9 has no Mega Evolution, as for Eject Pack).

**Behaviour that is not obvious.**
- Moody draws one `sample` for each candidate list that is not empty: the stats below +6, then the stats above -6 other than the one just picked (abilities.ts 2702-2727).
  The boost goes to the holder with the ability as its effect.
- Pickup draws `random(1)` even with one candidate (prng.ts `sample`), only when the holder has no item and the foe has `lastItem` and `usedItemThisTurn`.
- Poison Touch calls `checkMoveMakesContact(move, target, source)`: the *defender's* Protective Pads count, not the attacker's (abilities.ts 3371-3380). It has subOrder 6.
- Queenly Majesty reads the move's target as the `TryMove` event's source. The engine passes the foe as the target of a self move, so the body takes the user for a
  move on the user's side (`getMoveTargets`, pokemon.ts 812-873: allySide, allyTeam, and a self move through `getRandomTarget`). Without it Protect was blocked.
- Liquid Ooze damages the healer by the heal through `damageMon` (effect the ability, source the holder) and returns 0. The event runs before the full-HP test of
  `battleHeal`, so the healer is hurt at full HP too.
- Opportunist's table is Mirror Herb's, on the ability state: it reuses `NMirrorHerbFoeAfterBoost` and `NMirrorHerbEnd`, and has its own trigger (a `boost` with the
  event's source, no `useItem`).
- Aftermath, Rattled and the contact abilities need no new rule. Poison Point is Static's body (`contactStatus`); Eartheater is Water Absorb's (`absorbHeal`), Lightning Rod
  and Motor Drive are Sap Sipper's (`absorbBoost`), as local helpers beside `contactStatus`.
- Own Tempo and Oblivious reuse Inner Focus's `onTryBoost` body (`NInnerFocusTryBoost`: Intimidate's Attack drop).

**Cursed Body and Electromorphosis.** They add `disable` and `charge`, whose conditions belong to 10f (the Disable and Charge moves). `LATENT(10f)` marks both bodies. The
engine adds the volatile with no handler, so a hit that draws below 3 (Cursed Body) or any damaging hit (Electromorphosis) diverges from Showdown by what the condition does
afterwards. The set is cut before it: `gen-slice10d.js` wraps `Pokemon#addVolatile`, notes the first turn in which either ability tries to add `disable` or `charge`, and
records that battle again with `maxTurns` one less (a battle that would end before turn 1 is dropped). Every draw before that turn is the ability's own, including the
`randomChance(3, 10)` of each damaging hit that did not trigger. 10z's set pins the rest. The playout invariant on volatiles allows a `disable` or `charge` volatile only
beside a holder of the ability that adds it (Playout.hs, the `volatileOk` clauses).

**Entries LATENT on other phases.** Queenly Majesty duplicates 10a's priority block (Armor Tail, Dazzling): `NQueenlyMajestyTryMove` is a candidate for 10a's parametrized
native (`LATENT(10a)`). Hospitality, Aroma Veil's `disable` and `torment`, Comatose with the five missing moves, Mold Breaker against each new breakable ability and Neutralizing
Gas meet other phases in 10z.

**Tests.** `absorbs10d`, `corrosionHolds`, `statusGuards10d`, `liquidOoze10d`, `moveStoppers10d`, `rockHead10d`, `moody10d` and `pickup10d` check each ability against its
rule at one step (no hand-written results: the moves and statuses come from the dex, the control is the same state with no ability). `playouts10d` runs `genTeams10d`
(30 abilities on most sets, the moves and items that meet them) through the decision-point and step invariants, with no cover threshold. Exemptions in the shared invariants:
a `hasCrashDamage` move is outside `absorbs10d` (its `onMoveFail` hurts the user when it is blocked, data/moves.ts 940, 8913, 9855); a Damp holder in play excuses a user of
Explosion that did not faint (abilities.ts 811-818), unless the user has Mold Breaker; a sleeper that woke and was put to sleep again by an Effect Spore holder in the same step
(abilities.ts 1161-1175) keeps a new counter; a Rest user whose Lum Berry was taken by a Pickup foe (abilities.ts 3263-3279) has no `lastItem` for 9b's Rest-then-Lum case.


### 10e findings

**What it adds.** Ten abilities (Sheer Force, Serene Grace, Stench, Skill Link, Scrappy, Mind's Eye, Unseen Fist, Strong Jaw, Galvanize, Pixilate) and seventeen
items (King's Rock, Razor Fang, Absorb Bulb, Cell Battery, Luminous Moss, Snowball, Adrenaline Orb, Blunder Policy, Room Service, White Herb, Normal Gem, Focus Band,
Big Root, Shell Bell, Destiny Knot, Binding Band, Grip Claw). All are handlers through the dispatcher; no event point, rule kind or state was added. The one change outside
the design's lists is a `mvTotalDamage` field on `MoveData` (the copy in use), which Shell Bell reads. It is `move.totalDamage`, set from `hitLoop`'s total.

**Move edits** (all `MoveEdit`s of base-b, returned from `ModifyMove` and `ModifyType` handlers and applied in the order the handlers run, priority first):
- Serene Grace (priority -2) doubles every secondary's chance. Stench, King's Rock and Razor Fang share one native (priority -1): a damaging move with no flinch
  secondary gets one at 10%. Sheer Force (priority 0) runs before both: it deletes the secondaries and `self`, then the flinch is added after the deletion and is rolled.
  Serene Grace then doubles it. `hasSheerForce` is already true, so `AfterMoveSecondary` stays suppressed. The set has 186 of these.
- Sheer Force deletes `self` only when the move has secondaries (abilities.ts 4205): Close Combat keeps its drop. Its `onBasePower` (priority 21) reads `hasSheerForce`.
  `hasSheerForceBoost` (Electro Shot, Order Up) is LATENT(10f) and LATENT(10k).
- Skill Link fixes `[2, 5]` to 5 (no sample draw, no Loaded Dice draw: both are in the array branch, battle-actions.ts 928-936) and deletes `multiaccuracy`.
- Unseen Fist deletes `protect` from a contact move. Punching Glove (priority 1) runs first and has taken `contact` away, so a glove holder's punch keeps `protect`.
- Scrappy and Mind's Eye (priority -5) ignore the Fighting and Normal immunities (`MEIgnoreImmunityType`). Scrappy's `onTryBoost` is Inner Focus's body and Mind's
  Eye's is Keen Eye's. `disguiseGuards` also reads the edit now (`runImmunity(move)`, pokemon.ts 2262): a Scrappy hit on Mimikyu's Disguise.
- Strong Jaw reads `FlBite` (priority 19). Galvanize and Pixilate are one native each for `onModifyType` (priority -1) and `onBasePower` (priority 23, 4915/4096),
  parametrized by the ability. The exclusion list is by move id (judgment, multiattack, naturalgift, revelationdance, technoblast, terrainpulse, weatherball) plus Tera Blast
  of a Terastallized user. A Normal Gem holder with one of them gets no gem: the type has changed by `TryPrimaryHit` (186 in the set).

**Items.**
- Absorb Bulb, Luminous Moss, Cell Battery and Snowball are one native, `NTypeHitUseItem`, with the type read from the item. I did not extend `RUseItem`: its
  `CMoveType` clause is a lead decision (a rule's body reading the move).
- Adrenaline Orb tests `boost.atk === 0` on the capped table: an Intimidate on a holder at -6 leaves 0 and no use; a deleted `atk` (Clear Body, Scrappy) does not stop it.
  **Surprise:** Inner Focus's body (and so Scrappy's) deleted `atk` whenever the key was there, but Showdown tests `boost.atk` as truthy (abilities.ts 2159, as Guard Dog);
  at -6 the 0 stays. It now tests the value (`NInnerFocusTryBoost`).
- Blunder Policy is no handler: the miss branch of the first-hit accuracy step (battle-actions.ts 814-816) in `Engine.Turn.useMoveHit`, not the multi-accuracy miss.
  It uses the item, then `boost({spe: 2})` with no source and no effect.
- Big Root is `onTryHeal` (priority 1) for a drain, Leech Seed, Ingrain, Aqua Ring and Strength Sap (the last three LATENT(10f) as to the volatiles).
- Binding Band stores its divisor (6 or 8) in the `partiallytrapped` state at Start (`esB`). Grip Claw makes the duration 8 without the `random(5, 7)` draw.
- Destiny Knot: the attracter falls for the holder (the item as effect, the holder as source), unless it already has `attract`.
- Focus Band draws `randomChance(1, 10)` first on every Damage event its holder gets, then tests the damage and the Move effect (1167 residual rolls in the set).
- Normal Gem: `TryPrimaryHit` as the source's item, then the `gem` volatile (duration 1). `useItem` and `addVolatileSrc` let a gem work at 0 HP (`isGem`, `affectsFainted`):
  an Explosion user has none left by the hit (4 in the set). Thief's gem test is there too: LATENT(10e), nothing accepted meets it (Thief is Dark, Covet is not accepted).
  LATENT(10c): Incinerate burns a gem.
- Room Service is one native for `onStart` (the SwitchIn at priority -1 and `setItem`'s Start, with its own `ignoringItem` test) and `onAnyPseudoWeatherChange`.
- Shell Bell heals `max 1 (total / 8)` unless `forceSwitchFlag`. **Surprise:** Red Card's `AfterMoveSecondary` runs inside the hit loop, before `AfterMoveSecondarySelf` (battle-actions.ts
  1068 and 604), and sets the user's flag, so a Shell Bell user that hits a Red Card holder is not healed (17 in the set).
- White Herb is one native for `onStart`, `onAnySwitchIn`, `onAnyAfterMove` and `onResidual`, and one for `onUse`. **Surprise:** its `onStart` is not its switch-in handler, because the
  item has `onAnySwitchIn` (battle.ts 1025-1036); the handler-set property knows. Its Fling effect clears negative stages (`flingEffect`). Its `onResidual` has no trigger a trace can
  reach (every drop in singles is followed by an `AfterMove` or `SwitchIn` first), so `whiteherb.Residual` is 0 in the tally.

**Properties.**
- `moveEdits`: Sheer Force removes exactly the draws of the secondaries and the self boosts, never lowers the damage, and leaves a move with none alone. Serene Grace changes
  no draw and no damage. Skill Link makes a `[2, 5]` move hit five times. The flinch edits add one draw to a damaging move with no flinch secondary. The moves and holders
  run through `runMove`, against a holder of nothing, on the same draws.
- `focusBand`: one draw per Damage event whatever the cause, saved exactly when the draw passes and a Move's damage would have fainted. `bigRoot`: the listed heals are
  multiplied by 5324/4096 and no other. `bindingItems`: Grip Claw's 8 turns and no draw, Binding Band's divisor.
- `editPlayouts` over `genEditTeams`: the invariants of every state and step. New decision-point invariants: no active Room Service holder with Trick Room up and no White Herb
  holder with a negative stage at a move request (no exemption: no Klutz, Embargo or Magic Room is accepted). The `gem` volatile (duration 1, never at a move request) and the
  `partiallytrapped` divisor (6 or 8, duration up to 8) joined the volatile invariant.
- Edited: the handler-set property knows an effect with `onAnySwitchIn` has no switch-in `onStart` (battle.ts 1025-1036); the Fling property allows the flinch volatile and
  White Herb's effect. The Magic Bounce property holds a Blunder Policy holder whose item went to the item and the Speed stage alone: the bounced use is the holder's own, and
  its accuracy step can miss (battle-actions.ts 814-816); every other holder is held to no change, as before.
- `moveEdits` compares the draws of Sheer Force only when the target ends the move in the same state with and without it. With 1.3 times the damage the target can faint where the
  plain move leaves it standing, and the closing `Update` then sorts one active Pokemon, which draws no speed tie (battle.ts `eachEvent`, `speedSort`): a difference in draws that
  is not the secondaries'.

**Set.** `slice10e`, 1500 battles (`gen-slice10e.js`, from the pool of this phase): 116,558 decision points, 282,039 draws, all matched. 19 scripted kinds and 10% plain play
with the entries sprinkled. Tally from Showdown's log (every trigger the generator names is non-zero but one): Sheer Force negated 2540 moves (Life Orb 539, Throat Spray 65,
Eject Button 82, Red Card 50, Kee Berry 151, Berserk 59, Pickpocket 41, Magician 54, the five moves 117 to 170 each, a flinch added after it 186); Serene Grace doubled 1252 (the
flinch 324, with King's Rock or Razor Fang 364); Skill Link 365 (Triple Axel 68, Population Bomb 83, Loaded Dice 86); Stench 1806 added and 290 existing, King's Rock 1016, Razor Fang
1141, their Fling 43; Scrappy 177 and Mind's Eye 235 on a Ghost (Disguise 98), Intimidate blocked 41, evasion ignored 161, accuracy drop blocked 52; Unseen Fist against Protect 32,
Spiky Shield 25, Baneful Bunker 40, with Punching Glove 12; Strong Jaw 210; Galvanize 580, Pixilate 815, status moves 767, Weather Ball excluded 82; item uses: Absorb Bulb 70,
Luminous Moss 72, Cell Battery 108, Snowball 83, Adrenaline Orb 89 (at -6: 19 skipped, deleted `atk`: 32, at +6 Speed: 10), Blunder Policy 95, Room Service 186 (switch-in 70,
pseudo-weather 102, Start 14), White Herb 206 (switch-in 60, after a move 131, Start 15, Fling 12, Trick 14), Normal Gem 104 (Explosion 4, multi-hit 24); Focus Band 2418 rolls,
231 lethal, 24 saved; Big Root drain 408, Leech Seed 387, Strength Sap 223; Shell Bell 2718 heals (blocked by a flag 17); Destiny Knot 43; Binding Band 64, Grip Claw 62.

**Left for others.** LATENT(10f): Electro Shot's `hasSheerForceBoost`, Ingrain and Aqua Ring for Big Root. LATENT(10k): Order Up's. LATENT(10c): Incinerate and a gem. LATENT(10i): Shaymin-Sky
needs Serene Grace, now accepted (its rejection is 10i's to remove). LATENT(10z): Mold Breaker against Mind's Eye (its `breakable` flag is read; no trace pairs them) and Neutralizing Gas
against each new ability.


### 10f findings

10f accepts 29 moves and one ability: Ally Switch, Aqua Ring, Beak Blast, Bounce, Burning Bulwark, Charge, Defense Curl, Detect, Dig, Disable, Dive, Echoed Voice,
Electro Shot, Fissure, Fly, Focus Punch, Follow Me, Freeze Shock, Fury Cutter, Glaive Rush, Grav Apple, Gravity, Guillotine, Horn Drill, Ice Burn, Ingrain, Lock-On,
Minimize, No Guard, and Sheer Cold: the OHKO path is 10f's (lead's decision), so the whole `ohko` clause of `executable` is gone and Sheer Cold is in the 10f set (`ohko: 'Ice'`: Ice types are immune; accuracy 20 for a non-Ice user). Electro Shot's `hasSheerForceBoost` is the Bool `mrSheerForceBoost` on `MoveRule`, the name 10k uses.

**The set** (`tools/oracle/gen-slice10f.js`, 1,200 battles from a fresh pool, 1,066 scripted). 19 kinds of scripted opening, one per mechanic or interaction (the
header of the file lists them); the rest is random play with the moves sprinkled on the sets. A choice Showdown rejects is repaired in place, as in 9j. No scripted choice
terastallizes: Showdown accepts `move 1 terastallize` for a locked Pokemon, which its `legal` list does not offer, so the engine rightly refuses it. Parity: 1,200 of 1,200 traces, 104,204 decision points, 205,173 draws.
Tally from Showdown's own methods (`stderr` of the generator, events not battles): every counter is above zero. Moves used: each of the 28 at least 715 times (Glaive Rush 715, Focus Punch 744, Beak Blast 620). Two-turn moves: 914 misses against a semi-invulnerable Pokemon (Fly 257, Bounce 224, Dig 155, Dive 278), 345 hits that reached one, 44 by Lock-On and 208 by No Guard, 12 Gust or Twister doublings, 201 second turns, 119 Power Herb skips, 101 Electro Shot rain skips. Gravity: 630 starts, 18 Fly or Bounce users brought down by it and 58 by Smack Down, 10 Magnet Rises ended, 40 moves blocked, 131 Grav Apple boosts. OHKO: 873 hits, 348 level gate refusals, 871 misses, 238 Sturdy blocks, 34 Focus Sash survivals, 18 against a semi-invulnerable target, 103 behind a Substitute, 103 with Lock-On and 295 with No Guard. Accuracy skips: Lock-On 342, Minimize 134, Glaive Rush 157. Protect-like: Detect 346 blocks, Burning Bulwark 350 blocks and 100 burns, 50 Outrages met it. Focus Punch 681 executed and 181 lost focus; Beak Blast burned 59 attackers. Aqua Ring 2,841 and Ingrain 4,529 heals, 144 drags refused. Disable: 547 starts, 79 blocked moves, 433 failures with no last move, 62 on Struggle. Fury Cutter 114 doublings and 51 at 4x. Echoed Voice 133 uses at 3x or more. Ally Switch 158 repeats.

**What was built.**
- *Two-turn moves.* Bounce, Dig, Dive, Fly, Freeze Shock and Ice Burn use 9d's Phantom Force body (`NPhantomForceTryMove`: the volatile of the move's own id is the
  charge). Electro Shot adds the Special Attack boost before the weather test and skips the charge in rain (`NElectroShotTryMove`, data/moves.ts 4640-4663). Fly, Bounce,
  Dig and Dive hold a volatile with `onInvulnerability` (false for every move but their list) and a Source handler that doubles the moves they let through (Bounce's is
  `onSourceBasePower`, the others' `onSourceModifyDamage`): one parametrized native each (`NSemiInvulnerable`, `NSemiSourceDamage`). Dig and Dive also stop sandstorm and hail
  (`onImmunity`). Dive's Gulp Missile forme change is left: `-- LATENT(10i)`.
- *Gravity* is a pseudo-weather with its own bodies (`fieldCondBodies`): duration 5, `onFieldStart` takes Fly, Bounce (with their End events, `queue.cancelMove` and
  `twoturnmove`) and Magnet Rise from every Pokemon in play, `onModifyAccuracy` is x6840/4096 on a whole number, and `onDisableMove`, `onBeforeMove` and `onModifyMove` act on
  the `gravity` flag. `isGrounded` already read it (base-b). Smack Down's `onStart` and `onRestart` now bring a Fly or Bounce user down as Showdown's do, and Iron Ball, Ingrain
  and Gravity make it not apply; Magnet Rise's `onTry` reads Ingrain. Grav Apple is x1.5 under Gravity.
- *OHKO moves.* `hitStepAccuracy` (battle-actions.ts 760-777): no ModifyAccuracy and no stage step; accuracy 30 (20 for Sheer Cold from a non-Ice user) plus the level gap;
  a target of a higher level is `-immune [ohko]` with no draw; a semi-invulnerable target (reached by Lock-On or No Guard) keeps the move's accuracy. `getDamage` returns the
  target's maximum HP before any damage callback or crit roll. Sturdy's `onTryHit` blocks them. The `ohko` clause of `executable` is gone for `ohko: true`.
- *The Accuracy event's listeners.* No Guard (`onAnyInvulnerability`, priority 1, returns 0; `onAnyAccuracy` returns true), Lock-On (a volatile on the user whose state
  names the locked target, `onSourceInvulnerability` priority 1 returns 0, `onSourceAccuracy` returns true), Minimize (`onAccuracy` true for a `minimize`-flag move,
  `onSourceModifyDamage` x2) and Glaive Rush (`onAccuracy` true for every move, `onSourceModifyDamage` x2, `onBeforeMove` priority 100 removes it). A 0 result stops the event
  and is not `false`, so a Lock-On user hits a Fly user.
- *Focus Punch and Beak Blast.* Both have a `priorityChargeCallback` (9-base's `KPriorityChargeMove` action) that adds a one-turn volatile. Focus Punch's `onHit` records the
  lost focus in the state (`esA`), its `onTryAddVolatile` refuses a flinch, and its `beforeMoveCallback` is a move callback that `runMove` calls after `BeforeMove` and before
  the PP (battle-actions.ts 328-334): the new `EvBeforeMoveCallback`, an `EventId` like `EvBasePowerCallback`, not an event point. Beak Blast's `onHit` burns a contact attacker
  and its `onAfterMove` removes the volatile.
- *Protect-like moves.* Detect is Protect's volatile (`volatileStatus: 'protect'`, a row of `volatileRows`). Burning Bulwark has its own volatile.
- *Disable* remembers the last move (`esA`, a dex index), counts one turn less when the holder has a move queued or is the one moving (Cursed Body), and fails without a last
  move, on Struggle or with the move out of PP. Mental Herb cures it (`mentalHerbCures`).
- *Charge, Aqua Ring, Ingrain, Defense Curl, Minimize, Fury Cutter, Echoed Voice, Ally Switch, Follow Me.* Charge, Defense Curl and Minimize are `[EBoost, EOwnVolatile]` on the
  user (a new `executable` shape, from base-b's list); a capped boost with a volatile that cannot be added again is the failure (`onRestart: () => null`). Aqua Ring and
  Ingrain heal `baseMaxhp / 16` with no source and the volatile as the effect (Big Root reads the id); Ingrain traps, refuses a drag and grounds. Fury Cutter's `basePowerCallback`
  adds the volatile (state: the multiplier in `esA`). Echoed Voice's `onTryMove` adds the pseudo-weather; its multiplier is the state's `esB`, because the compare reads a
  pseudo-weather's `esA` as `layers`. Ally Switch's `onPrepareHit` adds its volatile (a second use draws `randomChance(1, counter)`), its `onHit` is `NOT_FAIL`. Follow Me's `onTry`
  (`activePerHalf > 1`) always fails in singles; its volatile's `onFoeRedirectTarget` is filtered like Counter's (`pokemon.ts` 850).

**Behaviour that surprised.**
- Burning Bulwark does not block a Status move: its `onTryHit` calls `checkMoveBypassesProtect(move, source, target, false)` and `blockStatus` false lets a Status move with the
  `protect` flag through (battle.ts 1314-1316; King's Shield, Obstruct and Silk Trap are the same). Stun Spore and Metal Sound hit a Pokemon behind it. Found by the set.
- Mental Herb's list (items.ts 3910-3926) names Disable; the engine's list left it out while Disable was no volatile.
- Lock-On's `Source` handlers are collected from the event's source, the volatile's holder, and read the locked target from the state; the Pokemon that is hit is
  `cTarget`.

**State and the test table.** No state beyond the per-entry fields the design allows: every state is `esA`, `esB` or `esDuration` of its volatile (Disable's move, Lock-On's
target as `actorCode`, Fury Cutter's and Ally Switch's counters, Focus Punch's lost focus, Echoed Voice's multiplier). `test/parity/Compare.hs` gained two rows of
`volatileKeys` (Ally Switch's `counter`, Disable's `move`), the keys `record.js` already records for them, as 9c and 9d added theirs: the compare stays whole.

**Properties** (`test/props`). `tenFPlayouts` (over `genTenFTeams`) with covers for Gravity, a semi-invulnerable turn, Aqua Ring or Ingrain, Disable, Lock-On, Glaive Rush and
an OHKO choice; `volatileOk` holds each new volatile to its state (the charge volatiles pair with `twoturnmove`, the one-turn volatiles are gone at a move request, Disable
names a move the holder knows, Fury Cutter's multiplier is 1, 2 or 4, Ally Switch's counter is a power of 3 up to 729, ...); no Pokemon is in Fly, Bounce or under Magnet Rise
while Gravity is up; `slotAllowed` adds Gravity's and Disable's disabled slots to the offered-moves check; a trapped Pokemon may be an Ingrain holder; a charge's volatile is
gone after its second turn for the seven new moves too. Exemptions, each narrow and each found by a long run of the suite: an Air Balloon holder is grounded under Gravity
or Ingrain (pokemon.ts 2170-2172), as under Smack Down; `groundedHolds` expects a Gravity or Ingrain Pokemon to be grounded whatever Magnet Rise says (the same lines); a Levitate
holder that Gravity, Ingrain or Smack Down grounds takes a Ground move (`immunityAbilities`; the same lines); Aqua Ring and Ingrain heal at their Residual (moves.ts 480-483,
9627-9629), so the Belly Drum, Clangorous Soul and Substitute properties skip their holders as they skip Leech Seed's; a Red Card does not move an attacker that holds Ingrain
(its `onDragOut` returns null, moves.ts 9634-9637); Bounce's `onSourceBasePower` may have no priority (it has subOrder 2 against the move's own 0, and draws nothing).
Two long-run failures were not about 10f and are settled in the properties: the damage-ability property let a raising ability end below the damage without it when the
product passes 16 bits (`tr(baseDamage, 16)`, battle-actions.ts 1899, 1917: a level-1 target at -6 Defense hit by a boosted Power Whip), and the Knock Off property took
Thief's receiver for Knock Off's (`target.takeItem()`, data/moves.ts 9983, has no source: the holder is its own, pokemon.ts `takeItem`), which mattered for a plate held by a
non-Arceus facing an Arceus. Four more, also not 10f's own: the Substitute property skips a hard-locked user (a charge's second turn runs, not `move 1`), and it and the Belly Drum property skip a confused one (conditions.ts confusion `onBeforeMove`, 33% self-hit); the item-move property sets `monBaseSpecies` with the species (plates and masks read `baseSpecies`); and the new volatiles' invariant accepts a Pokemon at 0 HP in a battle that ended mid-turn (battle.ts 2563).

**LATENT notes left.** LATENT(10e): Echoed Voice's `addPseudoWeather` has a null source in Showdown, which Room Service's `onAnyPseudoWeatherChange` would not hear; the engine
passes the user. LATENT(10e): Electro Shot's `hasSheerForceBoost` is an inert key until Sheer Force is accepted. LATENT(10i): Dive's Cramorant forme change (Gulp Missile),
and Anticipation and Forewarn read `move.ohko`. LATENT(10g): Torment belongs in Mental Herb's list between Encore and Disable. LATENT(10z): Disable's `isExternal` clause
(Dancer, Instruct), Telekinesis and Sky Drop in Gravity and Smack Down.


### 10g findings

10g accepts 27 entries: Air Lock, Cloud Nine, Dry Skin, Klutz, Shadow Tag, Arena Trap, Magnet Pull, Wind Power, Wind Rider, and the moves Mean Look, Spirit Shackle, No Retreat,
Perish Song, Yawn, Torment, Uproar, Rollout, Syrup Bomb, Tar Shot, Silk Trap, Mist, Safeguard, Quick Guard, Wide Guard, Magnetic Flux, Magic Room and Wonder Room. The bodies
are in `Engine.Dispatch.runNative10g` and the call sites it names; the handler tables are in `Engine.Effects` and `Engine.Event.nativeBody`, each under a `slice 10g` comment.

**The set** (`tools/oracle/gen-slice10g.js`, 1,200 battles from the pool of this branch, 986 scripted, the rest plain random play with the entries sprinkled on the sets; 2 reached
the 300-turn cap). 15 kinds of scripted opening; a scripted choice that Showdown rejects (a switch while trapped, a move Torment disables) is repaired in place with the next
candidate, as in 9j. Parity: 1,200 of 1,200 traces, 108,625 decision points, 217,218 draws. Tally from Showdown's own methods and log lines (`stderr` of the generator; events, not
battles):

| Family | Counts |
|---|---|
| Trapping abilities | `tryTrap(true)` by Shadow Tag 7,897, Arena Trap 6,926, Magnet Pull 1,598 |
| Linked trap | Mean Look 674 (49 refused by a Ghost), Spirit Shackle 492, No Retreat's own `trapped` 419, links removed at a switch-out or faint 1,166 |
| Perish Song | started 1,262, counts shown 2,489, faints at 0: 368, blocked by Soundproof or Good as Gold 13 |
| Yawn | started 777, slept 485, blocked by Safeguard 31, by a terrain 64 |
| Torment | started 942, moves disabled 3,073, Struggle under Torment 72 |
| Uproar | started 827, ended 681, sleep refused 68, sleepers woken 41 |
| Rollout | volatile added 841, a third use 1,093, a fifth 263 |
| Guards | Quick Guard blocked 98, Wide Guard 146, Silk Trap's Speed drop 171, Feint 450 |
| Mist, Safeguard | Mist blocked a drop 284, Safeguard blocked a status 87, up 929 and 750 times |
| Rooms | Magic Room 939 (4,561 turns with an item ignored), Wonder Room 869 with 188 Psyshock, Psystrike, Secret Sword, Body Press or Foul Play (32 Body Press hints) |
| Weather | Air Lock 3,372, Cloud Nine 3,272, residual weather suppressed 2,029; Dry Skin healed 862, hurt 904, a Fire move at a holder 296 |
| Wind Rider | boosted by Tailwind 242, by a wind move 141, immune with no boost 5 |
| Tar Shot, Syrup Bomb | Tar Shot 691 (refused by a Terastallized target 210), a Fire move at a Tar Shot target 72; Syrup Bomb 757, Speed drops 1,221 |
| Magnetic Flux, Klutz | Flux used 1,345 (every use failed: Plus and Minus are 10a's); Klutz holder turns with an item 7,876 |

Wind Power is on teams but its trigger never happens (see below), and Magnetic Flux never succeeds. The set found one engine divergence (below).

**The trapped / trapper link.** No new state: the link is the `esB` of the volatile, the `actorCode` of the Pokemon it is linked to (`-1` for none). `addVolatileLinked` is
`addVolatile(status, source, sourceEffect, linkedStatus)` (pokemon.ts 1993-2045): the victim gets `trapped`, the source gets `trapper` unless it has it, each pointing at the
other. `removeLinkedVolatiles` runs where `clearVolatile` runs (the switch-out in `Engine.Turn`, the faint in `resolveFaints`), before the volatiles go: the partner's side of
the link is removed (pokemon.ts 1548-1552, 2070-2081). Showdown keeps a list of linked Pokemon; singles never has two, so one code is exact (the `push` case is left as a
LATENT). No Retreat adds a plain `trapped` (no link). A property checks at every decision point that each linked volatile names a Pokemon in play that links back.

**Trapping abilities.** Shadow Tag, Arena Trap and Magnet Pull listen to `onFoeTrapPokemon` (prefix `PFoe`) and to `onFoeMaybeTrapPokemon`, which only writes
`maybeTrapped`: it has a no-op body, because Showdown runs it in singles and it enters the speed sort. One native, `NFoeTrapPokemon`, reads the ability's id from its key.
`isAdjacent` is "neither has fainted" in singles (pokemon.ts 2050-2054). The trap is hidden (`trapped = 'hidden'`); the state keeps one Boolean, and `record.js` and
`legalChoices` read both values the same way (side.ts 996). `trappedExpected` in the property suite now includes these three and the `trapped` volatile.

**Locks.** Rollout and Uproar have a constant `onLockMove`: both volatiles are in `lockVolatiles`, so `getLockedMove` and `hardLocked` run the event for them. Rollout's
`basePowerCallback` keeps `hitCount` (`esA`) and `contactHitCount` (`esB`) and writes the volatile's duration (2 while the chain goes on); its `onModifyMove` adds the volatile with
the foe as the event's source and the move as the effect, as Showdown's `singleEvent('ModifyMove')` does (so `singleMoveEvent` is monadic over the chance monad now).

**Side guards.** `moveSideHit` has the bodies of `onHitSide`: Quick Guard and Wide Guard add `stall`; Magnetic Flux boosts the user when it has Plus or Minus (no phase accepts
those until 10a, so the set only has its failure). The guards' `onTryHit` blocks with `NOT_FAIL`. Wide Guard reads the move's own target string (`allAdjacent`,
`allAdjacentFoes`), which the rule folds into the one foe: `mrSpreadTarget` keeps it (a datum, not a rule kind: the translation of the target is unchanged). `breakProtect` (Feint,
Hyperspace Fury) removes Silk Trap and the target side's Quick Guard and Wide Guard (battle-actions.ts 822-845). Silk Trap's `checkMoveBypassesProtect` has `blockStatus` false:
a status move passes it.

**Mist and Safeguard.** Mist reads `effect.infiltrates` of the move that drops the stat, so `boostMon`'s move argument is passed on. Safeguard's `onSetStatus` needs the move
too: `trySetStatusFxMv` carries it (the two move sites pass it), and Synchronize now passes its ability as the effect (Showdown passes `{status, id: 'synchronize'}`, whose id
Safeguard tests). Yawn's `onEnd` is `trySetStatus('slp', this.effectState.source)` with the volatile as the effect, which Safeguard lets through by id.

**Rooms.** Magic Room's `onFieldStart` runs `singleEvent('End')` on every item, which `singleEvent` refuses (the room is up, so every item is ignored). Wonder Room swaps Def
and SpD in `getDamage` (`calculateStat` reads the other stored defense, the stage and the `Modify<Stat>` event stay the stat's own) and swaps the `overrideOffensiveStat` of
Body Press; its `onModifyMove` has a no-op body for the sort. Protosynthesis's best stat (`bestStatIx`) follows `getStat(..., unmodified)` (pokemon.ts 627-632).

**Weather suppression.** Air Lock and Cloud Nine set `abilityState.ending` (the ability state's `esA`) at `SwitchIn`, `Start` and `End` and run `eachEvent('WeatherChange')`;
`suppressingWeather` (base-b) reads it. Dry Skin is Water Absorb's `onTryHit` (shared native), a `RChainModify 5 4` on `SourceBasePower`, and `onWeather`.

**What Klutz and Magic Room exposed in older code.**
- Choice lock: `choicelock`'s `onBeforeMove` and `onDisableMove` read `getItem().isChoice` (the item itself), not `hasItem`; the engine now does, and the exceptions
  `pokemon.ignoringItem()` (no failure for another move, no disabling of the other slots) are live.
- Mental Herb: Torment joined the list it cures (items.ts 3913, 3928); Disable (10f) goes between Torment and Heal Block.
- Property suite: the berries' trigger, the Air Balloon's flight and the Metronome volatile are exempt while the item is ignored (each cites pokemon.ts 900-907 and the handler's line).

**Wind Rider, Wind Power.** Both read `SideConditionStart` (base-b), whose handler list is the target side's active Pokemon's. Wind Rider boosts Attack on a Tailwind of its own
side and blocks a wind move (breakable). Wind Power adds the `charge` volatile: LATENT(10f), the volatile's bodies and its countdown are 10f's, so the set never meets a wind
move or Tailwind on a team that holds Wind Power.

**What the set found.** Confusion's self-hit reads `calculateStat('def')`, which Wonder Room swaps: the engine read the stored Defense (a one-point difference in the damage
of a Pokemon hit while confused under Wonder Room; trace 637). The property suite's older invariants found the rest (above): the Choice lock, Mental Herb and the three
exemptions.

**Tar Shot.** The volatile's `onEffectiveness` (priority -2) is read by `moveTypeMod` from the target's volatile, after the move's own handler; the property that no condition
listens to `Effectiveness` exempts it (data/moves.ts 18964).

**LATENT notes left.** 10a: Magnetic Flux's Plus and Minus. 10b: Shed Shell's `onTrapPokemon` clears the traps (priority -10). 10f: Charge's bodies (Wind Power), Defense Curl (Rollout),
Disable (Mental Herb). 10z: Baton Pass skips `trapped` and `trapper`.


### 10h findings

**What 10h adds.** Thirty entries: 26 moves (Acupressure, Conversion, Conversion 2, Doodle, Double Shock, Entrainment, Forest's Curse, Gastro Acid, Guard Split, Guard Swap, Heart
Swap, Last Resort, Magic Powder, Mimic, Power Split, Power Trick, Rage Fist, Reflect Type, Retaliate, Role Play, Simple Beam, Sketch, Soak, Speed Swap, Tera Blast, Tera
Starstorm) and four abilities (Trace, Receiver, Power of Alchemy, Lingering Aroma). The moves' bodies are `moveOwnHit10h` (the `onHit` ones), and the cases added to
`moveStatusTryHit`, `moveTry`, `moveTryMove` and `singleMoveEvent`. The volatiles and the abilities are `runNative10h`. Set slice10h: 1200 traces.

**Entries not built, with the reason.** The owner is away, so these are for the lead.
- **Block and Jawlock.** Both add the linked `trapped` and `trapper` volatiles (pokemon.ts 2037-2046, 2061-2065). 10g owns that link and builds it for Mean Look and Spirit
  Shackle at the same time. Recommendation: 10z adds the two moves on top of 10g's link (Block is Mean Look's body with `reflectable`; Jawlock traps both Pokemon).
- **Sheer Cold.** It needs the `ohko` accuracy branch and the damage of battle-actions.ts 762-775 and 1665, which 10f builds for Fissure, Guillotine and Horn Drill. The `executable`
  clause for `mrOhko` is 10f's to delete. Recommendation: 10z accepts it with 10f's path (`ohko: 'Ice'`: a non-Ice user has accuracy 20, an Ice target is immune).
- **Round.** `onTry` calls `queue.prioritizeAction(action, move)`, which sets `action.sourceEffect` and moves the action first (battle-queue.ts 282-290), and the power callback reads
  `move.sourceEffect === 'round'`. The engine's `Action` has no source effect: a state addition the design does not list. Recommendation: the lead decides whether `Action` gains a
  field (one `Bool` for Round would do) and which phase builds the queue reorder.
- **Present.** In 20% of uses `onModifyMove` makes it `heal: [1, 4]` with base power 0: `getDamage` returns undefined and `runMoveEffects` heals the target (battle-actions.ts 1678,
  1272). No exec shape in base-b's list is a damaging move whose hit heals. Recommendation: the lead adds that shape (a damaging rule with `EHeal`, a power 0 meaning no damage and no
  crit draw) to base-b's list for 10z.

**Mimic and Sketch: the representation (reported as the brief asked, decided by the implementer).** Showdown keeps `moveSlots` and `baseMoveSlots`, which share their slot
objects, so a PP deduction, a disable or `used` on a slot shows in both, and only Mimic (which replaces `moveSlots[i]` with a new object) and Sketch (both arrays) make them
differ. `monMoves` is `moveSlots`. `MonTurn` gains `mtBaseMoves` (empty while the arrays are the same objects) and `mtMimicMask` (a bit per slot Mimic replaced). Mimic saves the
slots in `mtBaseMoves`, with the replaced slot as it was, and sets the bit. Sketch writes `monMoves` and, when `mtBaseMoves` is not empty, the same slot there. `clearVolatileTurnState`
(the switch-out and the faint) puts the saved slot back for each bit and empties both. Slots without a bit keep their live values, which is what the shared objects do. The hot
path (no Mimic) costs one test of two fields. The rest of `MonTurn` and the design's State table are untouched.

**Types.** `Engine.Damage.monTypes` and `monTypesPreTera` return three slots: the two stored types (through Roost's event) and `addedType` in the first free slot, as `getTypes`
appends it (pokemon.ts 2166). A Terastallized Pokemon (not Stellar) returns its Tera type alone. The `???` type of Double Shock (`setType` of a list with `???`: moves.ts 3961)
is `unknownType` (-2) in a slot, because `noType` (-1) is an empty slot and a Pokemon can be `???`/Flying. Every reader that indexes the type table reads a slot through
`slotEffect` or `typeIsNamed`, which treat a negative slot as no table entry (dex.ts `getEffectiveness` returns 0 for a type with no data). `setTypeOf` is `setType` (refused for
Stellar, Arceus and Silvally, and a Terastallized Pokemon; it clears `addedType`). `test/parity/Compare.hs` reads the three slots (`monTypes` returns a triple now, and `???` is
printed): this is the one edit outside the brief's list, a strictly stricter comparison, needed because record.js snapshots `getTypes()` with the added type. The Stellar clause of
`runEffectiveness` (pokemon.ts 2232: `terastallized && move.type === 'Stellar'` is a flat super-effective hit) is now in `typeMod` and `moveTypeMod`.

**Stats.** Power Split, Guard Split, Speed Swap and Power Trick write `monStats`. `revertForme` takes `monBaseStoredStats` back at the switch-out and the faint, as `setSpecies(baseSpecies)`
does (pokemon.ts 1581). Showdown does not refresh `pokemon.speed` after these moves, and neither does the engine: the cached speed follows at the next `updateSpeed`, while the queue's
action speed reads the stored stats at once.

**Abilities.** `setAbility` (9c) is the one path: Role Play, Entrainment, Doodle, Simple Beam, Trace and Lingering Aroma call it with Showdown's source and effect. Gastro Acid's
volatile makes `ignoringAbility` true (pokemon.ts 886), before the Ability Shield and gas clauses, and a gas holder under Gastro Acid no longer counts (891). Its `onStart` runs the
ability's `End` through `singleEvent`, whose own gate skips it, because the volatile is already in place (battle.ts 624-627). Trace's seek flag is the ability state's `esA`; it draws
`random(n)` once for any n (`sample`, even for one foe). Receiver's and Power of Alchemy's `onAllyFaint` is filtered by name: `side.allies()` keeps Pokemon with HP, the fainted target has
none, and singles has no ally. The volatiles' `onCopy` (Power Trick, Gastro Acid) is filtered by name too: only `copyVolatileFrom` (Baton Pass, Shed Tail) runs it, LATENT(10z).

**Surprises** (Showdown source):
- Terastallizing clears `addedType` (battle-actions.ts 2007), which matters for a Stellar Pokemon: its `getTypes()` still appends the added type. The first trace of Forest's Curse then
  Stellar found it. `Engine.Turn` clears it now.
- Tera Blast and Tera Starstorm of a Stellar Pokemon have the type Stellar, and `stellarBoostedTypes.push(type)` (battle-actions.ts 1841) pushes it: the property that bounded the types
  of that list allows the Stellar bit for a Pokemon that knows either move (or may have copied one).
- `clearVolatile` puts `ability` back and leaves `abilityState`. A benched Pokemon that Entrainment or Role Play changed holds the other ability's state (Libero's flag, for one) until its
  next switch-in. The Supreme Overlord property now checks a holder in play only.
- Acupressure's target `adjacentAllyOrSelf` is the user in singles, and the engine's hit steps for a move on the user are skipped (LATENT, as for every such move).
- Conversion 2 reads `lastMoveUsed.type`, the type of the active move at the end of its use. The engine keeps the dex move, so a last move that changed its own type (Weather Ball, Liquid
  Voice, Tera Blast) is read as its base type: LATENT, and the set shows no trace that meets it.
- A Pokemon that Simple Beam gave Simple to cannot match Showdown once it is boosted (Simple is 10a's). The generator skips those battles (51 of the 1251 seeds), LATENT(10a).

**Properties.** `random playouts over small teams heavy in the type, ability, stat and move-slot rewrites` (`rewritePlayouts`, over `genRewriteTeams`, with covers on each kind of rewrite),
and four single-move properties: `typeMovesHold`, `statMovesHold`, `slotMovesHold` and `abilityMovesHold`. Each checks the engine against Showdown's formula, never against its own output:
the type table and the moves' types for the type moves, the floor of the average and the swaps for the stat moves, the slots before and after a switch-out for Mimic and Sketch, and the
checks of each ability move (flags from the export). Exemptions added to existing invariants, each exact:
- stored stats may differ from the set's for a Pokemon in play, only in the stats a move known in the battle writes (moves.ts 13764, 7955, 17434, 13816);
- stored types may differ for a Pokemon in play with HP when some Pokemon knows a type-setting move, and an added type needs Forest's Curse or Reflect Type (moves.ts 17190, 10745, 2798, 2817,
  14888, 3951, 6131); a benched or fainted Pokemon has its species' types (pokemon.ts 1581);
- a slot whose move changed in a step (Mimic, Sketch, the switch-out that undoes Mimic) is left out of the PP comparison (moves.ts 11848, 16557; pokemon.ts 1541);
- `ignoringAbility` is true under Gastro Acid (pokemon.ts 886), a gas holder under it does not count (891), and Regenerator does not heal such a holder at the switch-out (battle.ts 624-627);
- `swapMovesIn` and the Dauntless Shield rule include the moves and abilities that copy an ability (Role Play, Entrainment, Doodle, Simple Beam, Trace, Lingering Aroma);
- the Stellar bit of `stellarBoostedTypes` is allowed for a Pokemon that knows Tera Blast, Tera Starstorm, Mimic or Sketch (battle-actions.ts 1841);
- a Supreme Overlord holder's count is checked for a holder in play only (pokemon.ts 1543);
- the `revertFormeUndoes` property compares the cached speed with the reverted stats, not with the stats the Pokemon had.
- Natural Cure and Regenerator do not act at the switch-out under Gastro Acid (battle.ts 624-627);
- the Skill Swap property skips the end state when Trace is swapped in (Trace's Start copies the foe's ability at once, abilities.ts 5122-5153);
- the immunity property leaves out Ivy Cudgel and Raging Bull for an Ogerpon or Paldean Tauros user (their `onModifyType`: data/moves.ts 9763, 14638), and the Trick property a mask going
  to an Ogerpon (items.ts wellspringmask). Both failed about once in five long runs, before and independently of 10h's moves; the long props passed five runs in a row after.

**LATENT comments left:** `LATENT(10a)` Simple's handlers (Simple Beam); `LATENT(10b)` Ability Shield's null from `setAbility` (Doodle, Entrainment); `LATENT(10x)` `transformed` (Mimic,
Sketch); `LATENT(10i)` Terapagos-Stellar (Tera Starstorm); `LATENT(10z)` the `onCopy` of Power Trick and Gastro Acid (Baton Pass). Also LATENT in place: Conversion 2's move type.

**Commands.** `cabal run -v0 engine-pool > local/traces/slice10h-pool.json`; `node tools/oracle/gen-slice10h.js local/record/slice10h 1200 local/traces/slice10h-pool.json`;
`cabal run -v0 trace-pack -- pack local/record/slice10h local/traces/slice10h --jobs 2`.


### 10i findings

10i accepts 32 abilities, two moves (Aura Wheel, Relic Song) and one species (Shaymin-Sky, through its freeze): the formes with stats (Shields Down, Zero to Hero, Tera
Shift, Tera Shell, Teraform Zero, Ice Face, Hunger Switch, Gulp Missile, Battle Bond's boost), the boost, faint and switch-in abilities (Anger Point, Competitive,
Steadfast, Download, Intrepid Sword, Supersweet Syrup, Soul-Heart, Chilling Neigh, Grim Neigh, As One, Anticipation, Forewarn, Frisk, Costar, Curious Medicine, Full Metal
Body) and Shed Skin, Slow Start, Stall, Truant, Sticky Hold and Flower Veil. The bodies are `runNative10i` (Dispatch.hs), the last link of the chain that 9c's
`runNative9c` ends. Every forme change goes through `formeChange`.

**State beyond the design's list.** Four things, each the smallest that Showdown's code needs.
- `monBondTriggered`, `monSyrupTriggered`, `monSwordBoost` on the Mon: the three flags the lead listed, never reset.
- `monFormeRegression` on the Mon (pokemon.ts 1478-1498, battle.ts 2607-2623). The base read the flag from the species (Ogerpon's Tera formes), which cannot tell
  Terapagos-Stellar (a Tera forme: regresses at a faint) from Terapagos-Terastal (Tera Shift: stays), nor Eiscue-Noice or Palafin-Hero (an ability's permanent change: stay).
  `formeChange` sets it for a permanent change with no source or an Item source, and Morpeko's Terastallization sets it (battle-actions.ts 2018-2023). `regressForme`
  reads it and clears it. 10b's Rusted Sword and Shield go through the same line.
- `spSpecies` in `SetSpread`: `pokemon.set.species`, which no forme change alters. Beat Up reads it for each ally's Attack (moves.ts 1150): a Palafin-Hero ally has
  Palafin's. Shields Down's `formeChange(pokemon.set.species)` reads `monBaseSpecies`, which is the same for a Minior (nothing changes a Minior's base species).
- `mvHitCrit` on the move in use (`getMoveHitData(move).crit`, as 9j's `mvHitTypeMod`): Anger Point's `onHit` reads it. `getDamage` writes it, and `hitTargetRest` carries it
  to the `Hit` event.

**Forme changes.**
- Permanent: Zero to Hero (`onSwitchOut`, before `clearVolatile`, so the Hero stays), Tera Shift (`onSwitchIn` priority 2: Terapagos to Terastal, ability Tera Shell, maximum
  HP 90 to 95 base), the Stellar Tera forme (battle-actions.ts 2015-2016, in `terastallize`: `formeChange` with no source, so Teraform Zero is the ability and the maximum HP
  goes to 160 base), Ice Face (keeps the ability: source `iceface`), Shaymin-Sky (frz's `onStart`, source the status: the ability becomes Natural Cure, the base species
  Shaymin).
- Non-permanent (undone by `revertForme` at the switch-out and the faint): Shields Down, Hunger Switch, Gulp Missile, Relic Song.
- `setSpecies` writes `baseStoredStats` for every change that is no Transform (pokemon.ts 1428), a non-permanent one included. Base-a's property "baseStoredStats is the base
  species' stats" held only without non-permanent formes; it now reads the stats of the current species. (`revertForme` takes `baseStoredStats` only when the species is the base
  species, as before.)
- Terapagos-Stellar does not push onto `stellarBoostedTypes` (battle-actions.ts 1839): every hit of it is boosted. The first parity run found it (the engine pushed).
- A Hangry Morpeko that terastallizes keeps the forme (`baseSpecies = species`, `formeRegression`): `terastallize`.

**Tera Shell** is no handler: `runEffectiveness` (pokemon.ts 2241-2253). `getDamage` runs its state step where Showdown calls `runEffectiveness` (after the STAB step): for a
full-HP Terapagos-Terastal with the ability not suppressed, `move.hit === 1` clears `resisted` (the ability state's `esA` 1), and a damaging move that is not Struggle, to
which the target is not immune and whose effectiveness is not already a resist, sets it. `Engine.Damage.hitTypeMod` (the one function every reader of the hit's `typeMod` calls)
reads -1 once it is set. Ice Face's `onEffectiveness` and `onCriticalHit` are read the same way, through `iceFaceGuards` (Physical moves only, unlike Disguise); a property
exempts the event, as it does Disguise's.

**Surprises.**
- `stall` has the constant `onFractionalPriority: -0.1` and no function: the table says `BConst (RInt (-1))` itself, as Shell Armor's does, since the property that bodies and
  handlers are equal does not know the generated constant. Its sub-order 9 is base-b's data.
- Truant adds its volatile at the first `BeforeMove`, so the move is lost the turn after; `mustrecharge` removes the volatile too (conditions.ts 371). The `truant` volatile
  has no state and no End, so a holder that loses the ability keeps it.
- A scripted `move N terastallize` for a locked or recharging move is accepted by Showdown (side.ts `chooseMove` returns for a lock before the Tera test) though the request
  offers none. The generator repairs a script step that is not in `legal` to the plain move and records again (parity found it: IllegalChoice `MoveTera 1`).
- A secondary's sleep is executable now (Relic Song, the one legal move with it); the clause of `executable` keeps the move's own sleep out (10k).
- Relic Song's `onAfterMoveSecondarySelf` is the move's own handler, run by `singleEvent` before the `runEvent` (battle-actions.ts 605): `moveAfterSecondarySelf`, a new call
  site beside the existing `runEvent`s. No event point is new.

**As One** is one table entry with the neighing half through `NAfterFaintBoost` (moxie's body, now parametrized by the stat and an effect override: moxie, Chilling Neigh,
Grim Neigh, the two As Ones). The Unnerve half (`NAsOneStart`, `NAsOneEnd`, `NAsOneFoeTryEatItem`: `unnerved` is the ability state's `esA`) is written here because 10c runs in
parallel; 10c's Unnerve has the same three bodies, so at integration the As Ones can name 10c's natives and mine go. LATENT(10c).

**Properties** (all in both tiers; the fast tier runs 100 cases).
- `checkBattle` (every playout) gains `tenIRules`: the stored stats are the current species' from the set, the maximum HP the base species' (Shedinja aside), the species of a
  member of the slice's families is one the slice gives (a non-permanent change leaves the base species alone, a permanent one moves it), the base ability is the set's or the
  base species' first, a Meteor Minior, Eiscue-Noice, Palafin-Hero and the Cramorant formes have their cantsuppress ability, the once-only flags have an owner (the holder, its
  set, or a Skill Swap), Tera Shell's `resisted` and Ice Face's `busted` sit on their species, Slow Start's counter is 0 to 5, and the `truant` volatile has no state.
- `tenIPlayouts` over `genTenITeams` (every forme and boost holder on its species, the free abilities, the moves that meet them) with covers on each forme change, the flags,
  the Truant volatile and the boosts.
- Edited, each with its citation: `formeOne` (above); `formeStep` allows a change within a family of the slice; the Playout invariant of the base ability and the volatile
  invariant (Truant); the berry invariant and `eatPath` exempt a foe's As One (abilities.ts 249-272, `onFoeTryEatItem`); `substituteCost` skips a Truant holder with the
  volatile (abilities.ts 5193-5202); Bug Bite's property and the item-removal property skip a Sticky Hold holder (abilities.ts 4623-4636), the latter setting the Knock Off
  move in use as the hit step does; the moves' rule property no longer gates a secondary's sleep; the species gate accepts Shaymin-Sky; the event-listener property exempts
  Ice Face's `onEffectiveness` as Disguise's.

**LATENT.**
- LATENT(10e): Serene Grace (Shaymin-Sky's and Meloetta's own ability): their teams hold another ability in the set, and the freeze gives Natural Cure.
- LATENT(10f): Dive's `onTryMove` makes the same Gulp Missile change as Surf (data/moves.ts 3769).
- LATENT(10g): Air Lock and Cloud Nine as the source effect of `WeatherChange` (Ice Face ignores a `suppressWeather` source), and Yawn in Flower Veil's and Shields Down's
  `TryAddVolatile`.
- LATENT(10x): `transformed` in Shields Down, Battle Bond, Relic Song and Hunger Switch's tests (no Transform yet).
- LATENT(10z): Mold Breaker against Sticky Hold, Flower Veil, Ice Face and Tera Shell (the first three are gated by `breakable`; Tera Shell's `suppressingAbility` test is in
  `teraShellActive`), and Neutralizing Gas against Truant's and Slow Start's restart (the restart runs `Start`, which resets Slow Start's counter).
- Costar and Curious Medicine have no ally to touch in singles: they are bodies that only keep, and their trigger has no log line, so the tally cannot show it.


### 10j findings

Slice 10j accepts 41 moves (the rows of `assignment.tsv` marked 10j) and records them in the set `slice10j` (1187 traces).

**The bodies.** Each is a `NativeId` in the `-- slice 10j` block of Event.hs, a `moveBodies` entry in Effects.hs and a case where the move's own handler is run.
- Base power callbacks (`basePowerCallback`): Assurance (`hurtThisTurn` above 0, which is the HP the target had after its last damage, so a hit that kills gives 0), Crush Grip and Hard Press (one formula, 120 and 100), Flail, Gyro Ball (the target's Speed is read first, both through `getStatSpe`), Heat Crash (Heavy Slam's body), Dragon Energy (Eruption's), Infernal Parade (Hex's, which now also asks for Comatose).
- `onBasePower`: Collision Course and Electro Drift (one native: `hitTypeMod` above 0, `chainModify([5461, 4096])`) and Lash Out.
- `damageCallback`: Comeuppance (`3 * damage / 2`, 1 when the damage was 0) and Final Gambit (the user's HP, and `faintMon` with no source or effect, as `pokemon.faint()` queues it).
- `onDamage` of the move: False Swipe, through the Damage event's `onEffect` (the move's handler is collected first, priority -20).
- `onTry`: Fake Out (First Impression's native), Dark Void (the user's `baseSpecies` is Darkrai, or `move.hasBounced`), Comeuppance, Fillet Away.
- `onHit`: After You (always false in singles, after the hit steps), Fillet Away (Clangorous Soul's `onTryHit` applies the boosts), Floral Healing, Heal Pulse.
- `onTryImmunity`: Dream Eater. `onModifyType`: Judgment. Secondary `onHit`: Dire Claw (one `random(3)`, then `trySetStatus`) and Eerie Spell (`deductPP` of the target's last move, 3).
- `onAfterMoveSecondarySelf` of the move itself: Fell Stinger. This is the move's own `singleEvent` (battle-actions.ts 605), run before the `runEvent` on the Pokemon in play. It is new at the two sites in `Turn.hs`, not a new event point.
- Covet is Thief's body. Doom Desire is Future Sight's `onTry`: the slot state's `esB` holds `playerIx * 8 + orig`, plus 16 for Doom Desire, which says which move comes due (the condition's `data.move`). A property and the two invariants in `Playout.hs` read it.
- Keys and shapes: `bind` has a row in `volatileRows`; `chloroblastRecoil` is `mrChloroblastRecoil`; `self.chance` is `mrSelfChance`; Confuse Ray `[EConfuse]`, Flatter `[EBoost, EConfuse]` (the move did something if either did, battle-actions.ts 1252-1295), Hypnosis and Dark Void `[EStatus Slp]`, Celebrate a self move with no effect, Happy Hour an ally-side move with no effect. `executable` lost its clauses for a sleep status of the move and for `TargetNone`; a sleep secondary stays refused (10i, Relic Song).

**Doubles-only moves.** Aromatic Mist, Coaching, Dragon Cheer and Helping Hand have `adjacentAlly`, which is no target in singles: they spend 1 PP (no Pressure) and fail. Their volatile key and their `condition` block are not translated (nothing can run them). Helping Hand's and Happy Hour's `onTryHit` are filtered by name in `effectFor`, with their `moveBodies` entry `Just []` (Showdown runs neither: `adjacentAlly` fails first, and a move on `allySide` runs `TryHitSide`, battle-actions.ts 1102-1103). Comeuppance's `onModifyTarget` is filtered too: the slot it reads is the foe's, which is the target. The pledges have real bodies for what singles runs (`basePowerCallback` returns `basePower`, `onPrepareHit` finds no ally's pledge in the queue, `onModifyMove` sees no `sourceEffect`) and their `condition` blocks are not translated.

**Things that surprised me.**
- Floral Healing and Heal Pulse set `target.staleness = 'external'` for a foe (moves.ts 5841, 8422). The Endless Battle Clause (`Engine.Turn.endlessBattleClause`) then ended 4 of the first 1187 traces in a tie at turn 100 or later. The engine sets `mtStaleness` for a heal that worked on the foe. A Magic Bounce holder sends both back, and the user's own side is then stale.
- Chloroblast's recoil is `Math.round(maxhp / 2)` with the effect `recoil`, not the move's: `mindBlownRecoil ? conditions.get(move.name) : 'recoil'` (battle-actions.ts 1451). Rock Head blocks it, Magic Guard does not read it as a Move.
- A bounced Dark Void goes through for a non-Darkrai Magic Bounce holder. The set has it (`bounced.darkvoid`).
- Eerie Spell can take 5 PP from one slot in a step (its own use, a Pressure and 3), or hit two slots. `Playout.hs`'s PP invariant allows exactly that for a side whose foe's Eerie Spell lost PP.
- A move's `on<Event>Priority` key (False Swipe's `onDamagePriority: -20`) is the handler's metadata, not a key to translate: `moveRule` leaves it out of `checkKey` when the move has the handler.

**Decision for the lead: Comeuppance and a Substitute.** Comeuppance returns `damage * 1.5`, a half-integer, from `getDamage`. A Substitute subtracts that raw value (moves.ts 18311-18400: `substitute.onTryPrimaryHit`), so its HP can become a half-integer. The state holds the Substitute's HP as an `Int` (`esA`), and `test/parity/Compare.hs` compares it as `SInt`. The engine takes the floor, so it is wrong for such a hit. `gen-slice10j.js` finds the case (it wraps `useMove` and checks the foe's Substitute against `lastDamagedBy.damage * 1.5`), records the battle again with another policy seed, and leaves the seed out after 8 tries (13 of 1200). The set does hold 22 Comeuppance uses against a Substitute with an integer HP. Recommendation: leave it as it is. Nothing a trace can compare is lost, and a fractional `esA` would change the trace format.

**LATENT.**
- `LATENT(10b)`: Judgment's `cnPlate` (an item's `onPlate`, a new field of `Condition`) is read, but no Plate is accepted, so the set has Judgment only as Normal. 10b adds the `arceus` condition's reader of the same field: expect a merge on it.
- `LATENT(10e)`: Serene Grace doubles `move.self.chance` (Diamond Storm), which `MEMultiplySecondaryChance` does not reach.
- `LATENT(10f)`: Heat Crash's `minimize` flag.
- Sheer Force and Diamond Storm's `self`: `mvHasSheerForce` deletes `self` in the base's edit; `mrSelfChance` goes with it.
- `Engine.Dex` keeps Spore, Sleep Powder, Sing, Supersonic, Sweet Kiss, Teeter Dance and Swagger out (`slice 10k records it`): the shapes this phase makes executable would accept them, and no trace of this set holds them. 10k deletes that clause.

**Tests.** New: `tenJPlayouts` (playouts over teams heavy in the phase's moves, with the invariants of `checkBattle` and `checkStep`), `filletAwayCost` (the cost and boosts, or nothing), `noTargetMoves` (one PP, nothing else changes; the volatiles with no duration, minus the Choice lock that `onModifyMove` adds before the failure), `falseSwipeLeaves` (the replacement the foe switches in keeps 1 HP or more). Changed: the Future Sight timing property now also sets Doom Desire and checks which move came due; `sliceTenRules` no longer refuses a sleep status of the move or `TargetNone`; `movesSupported` knows the three filtered handlers. Invariants relaxed, each for exactly its case: the PP loss (Eerie Spell above), the stale Pokemon (Floral Healing and Heal Pulse above), the sleep counter (a sleeper that woke at its move and was put to sleep again later in the step by a foe that knows Hypnosis, Dark Void or Dire Claw), and the futuremove state's user code (below 32 now).


### 10k findings

10k accepts 41 moves: the 14 that only needed a translation, and 27 one-off bodies. Splash is not accepted (see below). Three moves of phase 10j come in with the shared translation:
Hypnosis, Confuse Ray and Flatter. They are in the set too.

**Translation** (`Engine.Rule`):
- Executable shapes, all from base-b's closed list: `[EConfuse]` on the foe (Supersonic, Sweet Kiss, Teeter Dance), `[EBoost, EConfuse]` (Swagger) and
  `[EBoost, EStatus]` (Toxic Thread). `statusMoveHit` runs each effect in Showdown's order and combines the results as `combineResults` does (battle-actions.ts 1255-1294,
  1619). A boost then a status that fails still fails the move, with the boost kept (1278-1284).
- The `executable` clauses for `ignoreAbility` and for a sleep status are deleted. The `sliceTenRules` property loses the same two terms.
- Rows of `volatileRows` for Sand Tomb, Thunder Cage and Wrap. Bind is 10j's.
- `tracksTarget` is an inert key. Only `getTarget` and `getMoveTargets` read it, and in singles the target is the one foe either way.
- `hasSheerForceBoost` is translated to a new field `mrSheerForceBoost` of `MoveRule` (Order Up, and Electro Shot of 10f). Sheer Force's handlers read it (abilities.ts 4205,
  4216): LATENT(10e). This is one Bool field, not a rule kind, but base-b did not list it. 10f needs the same field.
- Water Pledge's `condition` block (onSideStart, onSideResidual, onSideEnd, onModifyMove) is skipped by name. Only the Pledge combination adds that side condition (its
  `onModifyMove` sets `self.sideCondition` for a `sourceEffect` of firepledge), and that needs an ally.

**Bodies** (`Engine.Effects.moveBodies`, `Engine.Dispatch`):
- Power callbacks: Last Respects, Reversal, Spit Up, Triple Kick (new natives); Water Spout reuses Eruption's; Water Shuriken and Water Pledge have a log-only body (their
  clauses need Greninja-Ash and an ally Pledge).
- Metal Burst: `damageCallback` and `onTry` (`getLastDamagedBy(true)`). Its `onModifyTarget` is filtered by name, as Counter's `onRedirectTarget` is: it sets the foe, the
  default target of a `scripted` move.
- `singleMoveEvent` is now `MonadChance`: Shell Side Arm's `onModifyMove` draws `randomChance(1, 2)` on a tie of the two damages. Photon Geyser and Revelation Dance are
  `ModifyMove` and `ModifyType` bodies. The stats are `getStat(stat, false, true)`: staged, with no modifier event.
- Power Swap, Psych Up, Topsy-Turvy, Spite, Swallow, Steel Roller, Quash: `onHit` bodies (Spite takes 4 PP and marks the slot `used` first, as `deductPP` does, pokemon.ts 913).
  Quash fails in singles after the accuracy draw.
- Spit Up and Swallow share one `onTry` (needs the stockpile volatile). Spit Up's `onAfterMove` removes it whether or not the move hit.
- Snore reuses Sleep Talk's `onTry`. Sandsear Storm and Wildbolt Storm reuse Bleakwind Storm's `onModifyMove`. Shadow Force and Sky Attack reuse Phantom Force's `onTryMove`.
- Rage Powder: `onTry` always fails (`activePerHalf > 1`), so the volatile is never added. Its `onFoeRedirectTarget` is filtered by name (pokemon.ts 850, behind
  `activePerHalf > 1`). Order Up, Pollen Puff and Water Pledge have log-only bodies for handlers singles runs and that do nothing there.
- Tri Attack: the secondary's `onHit` draws `random(3)` after the chance draw. `pendingCondIds` loses the 10k block: Rage Powder, Shadow Force and Sky Attack.

**Surprises:**
- Quash returns true 19 times in the set: a Substitute blocks it and the move counts as done (the null result).
- Showdown accepts `move 1 terastallize` for a Pokemon locked into a charge move, though the request does not offer it. The trace's choice must be legal, so the generator
  strips the `terastallize` from a scripted choice that is not in the legal list and records again.
- The playout invariants had to learn the new moves. Each exemption is for a step in which a Pokemon that knows the move lost PP (it used it, or Sleep Talk called it), on
  either side because Magic Bounce sends a reflectable move back (abilities.ts 2441):
  - a sleeper that wakes at its own BeforeMove and is put to sleep again in the same step by a sleep move (a new status state);
  - Spite takes up to 4 PP from the slot of its target's last move (moves.ts 17646-17660): the 2-PP-per-slot bound, a sleeper's PP, a recharging or locked Pokemon's PP;
  - Snore is `sleepUsable` like Sleep Talk, so a sleeper may lose its PP;
  - a confusion that a berry cured can be put on again by a confusion move with a fresh counter, so the "falls by at most one" bound holds only where no such move was used;
  - Substitute's cost is checked only when the step ends at a move request or the end of the battle: the foe's switch-in can make a mid-turn request (Eject Pack after
    Sticky Web) before the Substitute is used. That one is not about the new moves: it is a flake of the old property, found by the long run;
  - the Substitute and Belly Drum cost checks leave out a confused user (it may hit itself before its move, conditions.ts confusion onBeforeMove; Magic Guard does not stop it)
    and, for Substitute, a holder of a berry the cost triggers (Sitrus, Salac, Lansat), as the Belly Drum check already did. The second is also an old hole.

**For the lead:**
- **Splash** is not accepted. It has no effect at all (`onTry` for Gravity, `onTryHit` log) and no `executable` shape covers a status move on the user with no effect. The
  shape is not in base-b's closed list, so I left it. The bodies (`NSplashTry`, `NLogOnly`) are written: the shape is `([], [], TargetSelf, ...) -> True` in `executable`.
  Celebrate and Happy Hour need the same shape (10j).
- **Metal Burst against a Substitute** is inexact for an odd damage. Showdown subtracts the float `1.5 * damage` from the Substitute's HP (moves.ts 18361), which leaves a half
  point. The state holds an integer and so does the trace's `hp`. The engine floors it. The generator records such a battle again with another policy seed, and from the
  fourth attempt without Metal Burst. The set never met it (`metalBurstOnSub` 0). I recommend keeping this as a LATENT unless the trace format gains fractional HP.
- Hypnosis, Confuse Ray and Flatter (10j) are accepted by the shared shapes. Whoever merges 10j with 10k should expect both phases to add the same three clauses to `executable`.
- Reversal's callback is Flail's (10j).

**LATENT notes:** `LATENT(10e)` Sheer Force reads `mrSheerForceBoost`. `LATENT(10g)`: Wonder Room's swap in `getStat` (Photon Geyser, Shell Side Arm), and Safeguard's
`onSetStatus` for Tri Attack's status, which Showdown runs with no move as the effect. `LATENT(10h)`: Revelation Dance's types with an added type or a `???` first type.
`LATENT(10j)`: Psych Up and Dragon Cheer.

**The set** (`tools/oracle/gen-slice10k.js`, 1,200 battles from the stacked engine's pool, 1,014 scripted). 15 kinds: random 186, sleep 78, confuse 124, bind 64, ignore 73,
swapboost 89, stockpile 64, hp 68, metalburst 79, charge 74, misc 137, wind 47, terrain 47, shell 35, spite 35. Every move of the phase is on a team and was used.
Parity: 1,200 of 1,200 traces, 108,392 decision points, 228,701 draws; the whole long tier 38,400 of 38,400, 3,533,092 decision points, 6,372,605 draws. Tally from Showdown's own methods (events, not battles):

| Family | Counts |
|---|---|
| Sleep | applied 1,246 (Spore, Sleep Powder, Sing, Hypnosis), refused 579; Snore asleep 226, awake 1,729 |
| Confusion | applied 3,340; Swagger at +6 or more 31; Toxic Thread: status took 369, refused 718 |
| Binding | Sand Tomb, Thunder Cage, Wrap took hold 885 |
| Ignore ability | against a breakable ability 414; Photon Geyser Physical 236, Special 238 |
| Stages | Power Swap with stages 251, without 477; Psych Up on Focus Energy 149; Topsy-Turvy with stages 325, without 710 |
| Stockpile | Spit Up with 1, 2, 3 layers: 36, 26, 14; Swallow 54, 18, 21, none 753 |
| HP | Reversal at a third of the HP or less 127, above 493; Last Respects after a faint 429 |
| Metal Burst | answered a hit 231, failed 809 |
| Charge | Shadow Force and Sky Attack: charge turn 1,112, hit 919, against Protect 54, against a Substitute 51 |
| Steel Roller | cleared a terrain 200, no terrain 455, on a Substitute 8 |
| Shell Side Arm | Physical 311, Special 211, a tie that drew 58; Revelation Dance Terastallized 99 |
| Others | Spite deducted 590, failed 14; Tri Attack burn 18, paralysis 25, freeze 14; Wildbolt and Sandsear Storm in rain 261; Triple Kick's third hit 493 |

Never succeeded: Rage Powder (it always fails in singles). Never triggered: Metal Burst on a Substitute.


### 10x findings

**Revive request (the lead's decision, as built).** Showdown's revive request is an ordinary `forceSwitch` request: the move sets `selfSwitch`, so `switchFlag = 'revivalblessing'`
(battle-actions.ts 1371 lets it through when the side cannot switch) and battle.ts 2943-2951 keeps the request for it.
- No new `RequestKind`, no new `Choice`. The request is `Awaiting SwitchRequest` and the choice is `Switch n` (side.ts 943-987). `Compare.hs` is unchanged.
- `legalChoices` lists the fainted members of the side, in slot order, and no live one. One deviation from the decision: it recognises the request by a new `SwitchFlag`,
  `SwitchRevive`, not by the slot condition. `legalChoices` is pure and has no `Dex`, so it cannot find the condition's id (the field-condition table is built in the order of
  moves.json). The move sets the flag and the condition at the same place, and only the revive action clears them, so they go together; a property checks that.
- `choiceActions` turns that `Switch n` into the new `KRevivalBlessing` action, order 6 (battle-queue.ts 179). Its body is battle.ts 2822-2838: `pokemonLeft + 1`, the member is
  unfainted with no status and `hp = 1` then `sethp(maxhp / 2)` (the truncated half, at least 1), and the slot condition goes. The `instaswitch` of 2824-2829 is for a target at an
  active position, which in singles is the user's own slot, so it never runs. `switchRequests` keeps the flag when the side cannot switch and skips `runPursuitActivation` for it.
- Two requests at once cannot happen: the request is made at the tail of the Blessing's own action, and `checkFainted` waits for the last action of the turn (battle.ts 2942). The
  foe's faint is flagged only after the revive.

**Transform and Imposter** (`Engine.Dispatch.transformInto`, ESCAPE HATCH: transform). The body follows pokemon.ts 1291-1405 line by line (the comments say which). What it needed:
- State, in `MonTurn`: `mtTransformed`, `mtBaseMoves` (Showdown's `baseMoveSlots` while transformed; empty otherwise), `mtNoTera` (`canTerastallize === false`, 1399) and `mtHidden`
  (below). `clearVolatileTurnState` gives the slots back and clears the flags, so a switch-out and a faint do it with the rest of `clearVolatile`.
- No weight field: `getWeight` reads the species, and a Transform copies the weight of the target's species.
- `setSpecies(.., isTransform)` is `setSpeciesMon` with `baseStoredStats` kept. The cached `speed` stays what `setSpecies` computed (the user's spread on the target's base stats), as
  Showdown does not refresh it after copying `storedStats` (1319-1322).
- The copied types are the target's stored pair. `getTypes(true, true)` runs the `Type` event, and Roost's `typeWas` undoes its filter, so both give the stored types.
  LATENT(10h): `monAddedType` is copied but `Engine.Damage.monTypes` does not read it yet.
- The crit volatiles: only Focus Energy exists. LATENT(10j): Dragon Cheer and Laser Focus.
- `ignoringAbility` has the `notransform` clause (pokemon.ts 883) and a transformed Neutralizing Gas holder suppresses nothing (pokemon.ts 892) and its End returns (abilities.ts 2935). The faint's
  `formeRegression` skips a transformed Pokemon (battle.ts 2607).
- A surprise: the handlers that Showdown writes with `baseSpecies` (Wellspring and Cornerstone Mask, Soul Dew, Light Ball, the plates, Booster Energy, Poison Puppeteer) read the
  Pokemon's own species, which a Transform does not change. They read `monSpecies` before; they read `monBaseSpecies` now. An Ogerpon that transformed into a Sneasel still got its
  mask's 1.2 in the set's first traces.
- Imposter is the `SwitchIn` handler `NImposterSwitchIn`: `transformInto` the foe in front, if it is there.

**Illusion** (ESCAPE HATCH: illusion's mask). The state is `mtIllusion`, the orig of the mask or -1. Showdown reads `pokemon.illusion` at these sites, checked against the source:
- pokemon.ts 1294, `transformInto` refuses when either side has one (built);
- battle-actions.ts 1991-1999, `terastallize`: the Ogerpon crash guard has an Illusion clause, and a holder whose mask is an Ogerpon or Terapagos ends it before the Tera (built);
- abilities.ts 2922, Neutralizing Gas ends every Illusion in play (built);
- battle.ts 2595-2614, the faint: only the `detailschange` log reads it; the faint clears it (built);
- not state: battle-actions.ts 356 (Z-moves), 745 (a Prankster hint), battle.ts 1717-1731 and 1752 (`knownType` and `apparentType`, the request's `maybeTrapped` that the engine does not keep), pokemon.ts
  553-570, 1083, 1462-1503 (details, Dynamax, `formeChange` logs).
`onBeforeSwitchIn` has no event point and its only listener is Illusion (Chimera 1v1's is not in gen9ou), so `Engine.Turn.switchIn` runs it, unless the ability is ignored (then the old mask
stays). The mask is the last member of the party in slot order, from the end down to slot 1, that has not fainted, and none when the holder is Terastallized and that member is an
Ogerpon or Terapagos. `onDamagingHit`, `onEnd` and `onFaint` are real handlers. The End of a switch-out keeps the mask (`beingCalledBack`): `switchIn` puts it back after the event.

**Imprison.** The condition's two foe handlers have bodies (`nativeBody CImprison PFoe`). `onFoeDisableMove` disables, on the foe whose event it is, every slot that shares a move with the
imprisoner (Struggle aside), hidden. `onFoeBeforeMove` (priority 4) stops a foe's move that the imprisoner knows.
- Hidden is `msDisabled` plus a bit in `mtHidden`, set by `disableSlotsHidden`, cleared by every visible disable (`disableSlots`, which Encore, Taunt, the Choice lock, Assault Vest, Heal Block, Throat
  Chop and Gigaton Hammer now use: a visible disable overwrites a hidden one, `moveSlot.disabled !== true`) and at each `endTurn`. LATENT: a new handler that writes `msDisabled = True` must use
  `disableSlots` too.
- In singles a Pokemon is always `isLastActive` (pokemon.ts 1213-1220 compares the active slots), so the request shows a hidden slot as enabled (1046-1048) while `chooseMove`'s own
  `getMoves()` counts it disabled. `legalChoices`: no slot enabled by the visible effects gives `move 1` (Struggle's request); some, but every one of them imprisoned, gives every `move N`
  (and its Tera variant), each of which is Struggle (side.ts 719-728); else the usual list.
- **For the lead: `record.js` lists no switch in that second case.** Its all-disabled branch ends in `return out` before the switches are added, though `chooseSwitch` accepts a switch (the
  Pokemon is not trapped). The engine lists them (it means what Showdown accepts), so a trace that holds the state would fail parity. The set avoids it: `gen-slice10x.js` records a
  battle again, its script cut before the step or with another policy seed after it, when a trace has such a state with a live bench. Recommendation: add the switches to that branch, in
  `record.js` (one line); no recorded trace holds the state, so none changes.

**Copycat, Instruct, Fusion Bolt and Fusion Flare.**
- Copycat calls `bLastMove` through the same path as Sleep Talk (`HitCallMove`): no `failcopycat`, no Struggle (its dex entry holds none of the flags, so the id is the test).
- Instruct is `HitInstruct` and `Engine.Turn` queues the action: `resolveAction` (which runs `FractionalPriority`, so Quick Claw draws) and `prioritizeAction` (order 3, at the head). The slot is
  the target's first slot of the move. A move in no slot (a Transform's copy leaves one as the last move) is named by `-(3 + index)` in `acArg`: `runMovePrio` runs it up to the PP check and fails
  it with no PP, as `deductPP` returning 0 does. The same encoding names a locked move that is in no slot (Copycat called Solar Beam; side.ts 683-698 names it by id): `choiceActions`
  refused such a choice before and Showdown takes it. LATENT(10f): Instruct does not test `shelltrap`.
- Fusion Bolt and Flare read `bLastSuccessfulMoveThisTurn` through one native, `NFusionPower`.

**Interactions left as LATENT.** `LATENT(10h)`: `monAddedType` in `monTypes`; Mimic and Sketch will need the base slots too, and `mtBaseMoves` is that field: they should share it, and `disableSlots` for
their own writers. `LATENT(10j)`: Dragon Cheer and Laser Focus on a Transform. `LATENT(10f)`: `shelltrap` for Instruct. `LATENT(10i)`: a commanding Tatsugiri in Neutralizing Gas's loop, and Zygarde, Minior,
Darmanitan, Wishiwashi and Palafin read `transformed` (it is `monTransformed`).

**Tests** (test/props, block `slice 10x`). The generator `genCallerTeams` and the playout `callerPlayouts` (fast: `stat`, long: all 2000 cases too) with the new `Seen` counters; `checkBattle` holds the
revive flag and its slot condition together, the transformed state and the masks; `checkStep` holds a revive to Showdown's body and the PP of an instructed move. Two properties: `transformCopies` (the copy
and the revert, and a refusal changing nothing) and `fusionDoubles`. The existing invariants that the entries broke are changed where Showdown differs, each with its citation: the PP drops of a transformed
Pokemon, of a target of Instruct (two uses, 4 PP under Pressure) and of a Pokemon that Instruct made move twice; the slot-condition list; the species-change check (a Transform and its revert);
`ignoringAbility`'s expectation for a transformed Pokemon; the offered moves under Imprison; and the Disguise and Knock Off properties' setup (they now build an untransformed Pokemon with its own base species).

**The set** (`tools/oracle/gen-slice10x.js`, N = 1000: 999 traces, one seed skipped). Nine kinds of scripted opening (revive, transform, imposter, illusion, imprison, copycat, instruct, fusion) and plain random
play with the entries on the sets. Its counters come from Showdown's own methods, which the hooks only observe: a recording with them off (`SLICE10X_NOHOOK=1`) is byte-identical, checked on 60 seeds.
Tally over the set, none zero: Revival Blessing used 2220 times (740 revive requests, 31 with no bench, 455 refused for lack of a fainted member); Transform by the move 1049 and by Imposter 2085, refused 949
(52 against a Substitute, 274 by an Illusion, 289 against a transformed Pokemon, 436 for the Tera rule), 695 into a Pokemon with stages, 30 with a copied Intimidate, 50 copies barred from Terastallizing, 131 Ditto into Ditto;
Illusion masks made 2199, broken by a hit 676, by Terastallization 29, by Neutralizing Gas 47, no mask because of a Tera 82, a masked Pokemon fainting 65; Imprison used 1723 times, `cant` 73;
Copycat used 1888, calling 1781 (17 with no last move, 90 refused by `failcopycat`); Instruct used 1950, queued 855 (870 with no last move, 139 refused by `failinstruct`, 96 for a charge or recharge move, 20 for no PP,
33 against a transformed target, 49 with a Quick Claw holder); Fusion Bolt 1836 and Flare 1904, doubled 50 times, 104 through Copycat and 23 through Instruct. The scripted choice of an imprisoned move was refused by Showdown 1131 times
(the recorder takes the next candidate).
Two filters in the generator, both because the parity test replays only what the legal list holds: a battle with a state of the `record.js` quirk above is recorded again (120 times), and one whose script chose
something outside the list is too (a `terastallize` for a locked move, which Showdown ignores and the list leaves out).

**The slot-teams failure, settled.** It was the checker, not the engine. A hand-made Showdown trace (60 seeds: Healing Wish user faints, a full-HP member comes in and the wish keeps waiting, it uses Revival Blessing, the foe's Roar follows) matches the engine on
all 60, and in 20 of them the Roar drags the revived member in and the waiting Healing Wish heals it to full. `getRandomSwitchable` samples every unfainted member, the revived one included (battle.ts 1584-1587). So the revive step's HP test now allows a target that is
in play at the step's end, and the slot step's drag exemption (`forcing`) also holds when a Copycat user is in play and any member of the battle knows a forcing move (Copycat calls the battle's last move). `instaswitch` of battle.ts 2824-2830 is `target.position < active.length`:
in singles that is position 0, the user's own slot, and the user is alive there, so the target (fainted) never is: not run, and it cannot be.
Other checker cases found on the way, each narrowed with its Showdown line: a locked Pokemon under Instruct (the lock's last turn ends after its first use, conditions.ts 274-276, so the second use costs PP), a sleeper under Instruct, Knock Off's taker (`target.takeItem()` has no source),
a Recycled Lum or Chesto Berry after a Rest, a benched Supreme Overlord holder after a Transform, and a Smack Down already on the Pokemon.

**Still open: the long props suite did not pass five runs in a row.** Failures seen that are not settled: "Belly Drum and Clangorous Soul" (HP after the use 279, where the cost gives 161; once), "damage abilities" (Sniper's damage falls to a third with the ability; 2 in 80 runs of that property, and the moves are False Surrender and Torch Song, none of this phase),
and the Metronome holder without its volatile once in 11 runs (its message now carries the battle's result, to tell a finished battle).

### 10z findings

10z is slice 10's integration phase: the last entries, one combined set (`tools/oracle/gen-slice10z.js`, 3000 traces from the stacked engine's pool), the cross-phase notes
resolved, and the property suite made reliable. Part A (the suite) is in git history: `git log fbe0349..fe5b91f -- test/props`.

**State and interface added, each approved by the lead.**
- `Action.acSource :: Int` (battle-queue.ts 32, 251, 282-290: `action.sourceEffect`): the dex index of the move that is the action's source effect, -1 for none. A `switch` action
  takes the move whose id was the Pokemon's `switchFlag` (`resolveAction` reads the flag before it clears it); a move action that `prioritizeAction` moved (Round's `onTry`) takes the
  active move. `runMove` hands it to `useMove`; the use pays Pressure as a called move does (`callerMoveForPressure`, battle-actions.ts 540-541: the source effect has `pp`).
- `SwitchMove !Int` (was `SwitchMove`): the flag is the move's id, as Showdown's string.
- `Mon.monLastMoveUsedType :: !Int` (battle-actions.ts 455, 494; moves.ts conversion2): the type of the ActiveMove that `monLastMoveUsed` names, after ModifyType and ModifyMove. Written in
  `useMoveInner`: the move's own type with `monLastMoveUsed` at the start, the changed one once the events have run (`setActiveMove`); cleared with `monLastMoveUsed` (switch-out, faint),
  `noType` at the start; a called move's use writes it again, as it writes `monLastMoveUsed`. Read by Conversion 2 only.
- `MoveInUse.muType` (battle-actions.ts 367; moves.ts 2304): the active move's type after ModifyType, read by the AfterMove events (below; added in the final round, not part of the
  first three approvals).
- `MoveInUse.muExternal` (battle-actions.ts 300, 376; moves.ts 3676): the move was run by Dancer. Only Disable's `onStart` reads it (Cursed Body: `!activeMove.isExternal`).
- Dex-level only: `Condition.cnNoCopy` (the condition's `noCopy`, read from the export the way `dex.conditions.getByID` finds a condition), `Dex.dxMetronome`,
  `MoveData.mvSourceEffect` and `mvExternal` (the copy in use), `HandlerSpec.hsSubDefault`. New native ids and one row of `volatileRows` (Shed Tail's `substitute`), no new rule kind,
  no new event point.

**The entries** (Showdown file and line in the comments of each body).
- *Baton Pass and Shed Tail* (moves.ts 1092, 16165; battle-actions.ts 79-135; pokemon.ts 1267-1289). `selfSwitch` is the string `copyvolatile` or `shedtail`: the rule reads it as `true`
  (`runMoveEffects` tests only its truthiness), the flag holds the move's index, and `switchInWith` copies after the old Pokemon's ability and item `End` events and before its own
  `clearVolatile`: `copyVolatileFrom`. The copy keeps every volatile whose condition is not `noCopy` with its state but `effectOrder` 0 (the new Pokemon is not active yet: `initEffectState`,
  battle.ts 3385) and the boosts; Shed Tail only the Substitute, no boosts. `Copy` is an event Showdown runs only here, so it is not an event point: Power Trick swaps the new Pokemon's
  stored Attack and Defense again, Gastro Acid is removed from a holder of an ability that cannot be suppressed. `self.onHit` (`skipPursuit = true`) is read by one place,
  `runPursuitActivation` at the switch request, which `switchRequests` skips for a flag of these two moves. Baton Pass's `onHit` fails the move (NOT_FAIL, then false from the `selfSwitch`
  step) when the side cannot switch; Shed Tail's `onTryHit` fails with no one to switch to, with a Substitute, or at half HP or less (`hp <= ceil(maxhp / 2)`), and costs `ceil(maxhp / 2)` by
  `directDamage`; its Substitute has `floor(maxhp / 4)` HP. LATENT, kept: `skipPursuit` stays set when the move did not switch, and a later normal switch of that Pokemon would skip its
  `runPursuitActivation` (no `Update`): only a Revival Blessing can fill the bench afterwards.
- *Dancer* (battle-actions.ts 374-401, 266-273, 358-360): `runMoveFull` has `externalMove` (no `OverrideAction`, no lock, no PP, no `moveUsed`) and `sourceEffect`; `dancers` runs after the
  `AfterMove` events of a dance move that did something and was not external, for each other active Pokemon with the ability (not suppressed, not semi-invulnerable), after
  `resolveFaints` (a battle that ended in that call stops it) and skipping a fainted one. In singles there is one candidate, so the sort by Speed stat and `effectOrder` has no effect.
  The dancer's target is the user. A `lockedmove` that the external run added is deleted without an `End` (`noLock`).
- *Block, Jaw Lock*: Block is Mean Look's two natives. Jaw Lock's `onHit` adds the linked `trapped` to both Pokemon with `addVolatileLinked` (a Ghost type or a trapped one on either side returns false,
  which a damaging move ignores: `combineResults` prefers the damage).
- *Splash*: accepted as is (10k's body and 10j's no-effect self shape); its `onTry` is reachable only through Metronome, because Gravity's `onBeforeMove` (and `onDisableMove`) stops the move first.
- *Present* (`onModifyMove`, one `random(10)`): a power of 40, 80 or 120, or `move.heal = [1, 4]` with `infiltrates`. The move in use gets `mrOnHit = [EHeal 1 4]`; `hitTargetRest` runs the
  heal step of `runMoveEffects` before the move's own steps (a full target or a stopped heal makes the hit `false`). `getDamage` returns `undefined` for a move with no callback and a power of
  exactly 0 (`noDamageHit`), tested on the move's own power, so Eruption's fraction (floored to 0 by the integer arithmetic here, truthy in Showdown) is still clamped to 1. Kee Berry
  returns for `move.id === 'present' && move.heal` (items.ts 3199).
- *Round* (moves.ts 15502): `NRoundTry` takes the first queued move action whose move is Round, sets `acOrder = 3` and `acSource` to Round, at the queue's head (`prioritizeAction`,
  battle-queue.ts 282-290); `basePowerCallback` doubles when `mvSourceEffect` is Round.
- *Metronome* (moves.ts 11794): one `random(n)` over `dxMetronome`: every move with the `metronome` flag and an `isNonstandard` that is empty or `Unobtainable`, sorted by number, whatever the
  engine accepts. It is accepted only when all of them are, which a property checks from the export (`metronomeList`). That list holds four moves outside the legal dex, Burn Up, Corrosive Gas,
  Cut and Hold Back (all `Unobtainable`), so 10z accepts them: Cut has no body, Hold Back is False Swipe's (`onDamage`), Burn Up is Double Shock's with Fire (`onTryMove`, `self.onHit`; its
  `frz` clause: a frozen non-Fire user does not thaw, conditions.ts 98), Corrosive Gas takes the target's item. The called move is `HitCallMove`, as Sleep Talk's and Copycat's.

**Engine fixes the set found** (each with a trace kind in the set that pins it).
- Frozen Burn Up user: `frz.onBeforeMove` (conditions.ts 98) exempts a defrost move except Burn Up from a user that is not Fire. Kind `unobtainable`.
- Kee Berry and Present's heal; Sheer Force's `hasSheerForceBoost` (Electro Shot, Order Up: `onBasePower` boosts them, `onModifyMove` leaves their secondaries): kinds `present`, `sheerforce`.
- A pseudo-weather's fallback `subOrder` is 5 once `runEvent` has run one of its callbacks (battle.ts 908-909, 995-998), 2 before: Gravity and Wonder Room both have an `onModifyMove`
  with no subOrder, and a Wonder Room set after a Gravity that has run is not tied with it (no draw), while two that have both run tie (a `[0, 2)` draw). `hsSubDefault` marks the
  fallback. Kind `wonderroom` (272 tied sorts and 310 ordered ones). This resolves the LATENT note of 10e.
- A visible disable overwrites Imprison's hidden one: `pokemon.disableMove` takes `disabled !== true` (pokemon.ts 1654), so a slot that is Disabled, Encored away or Tormented is visibly
  disabled whichever of the handlers ran first. Disable, Gravity and Torment wrote `msDisabled` and left the hidden mark, so a request whose every other slot was disabled offered the
  slot as enabled (every `move N` instead of `move 1`); they use `disableSlots` now. Kind `imprisondisable` (50 `hiddenOverwritten`; the engine before the fix fails 1 trace in 80 of it:
  H faster, Disable then Encore then Imprison).
- The AfterMove events see the active move with the type its ModifyType events left (`move = this.battle.activeMove`, battle-actions.ts 367): a Galvanize user's Normal move, or the one
  Metronome called, is Electric there, and Charge's `onAfterMove` (moves.ts 2304) ends the volatile. `MoveInUse.muType` carries it (a fourth transient field, with `muExternal`: lead-only
  layout change, reported). Kind `chargeate` (41 `endedByChangedType`; the engine before the fix fails it: traces 10, 19, 37 and 38 of an 80-trace dev set were the first).
- Magician returns when `source.volatiles['gem']` is up (abilities.ts magician): a Normal Gem's item is used up by the Normal move but its volatile stays to the turn's end, so no
  item is taken. The engine tested only the empty item slot. Kind `magiciangem` (82 hits).
- `twoturnmove.onStart` draws `sample(attacker.foes(true))` (one `random(1)`) when a move called by Metronome or Copycat charges against a fainted defender (conditions.ts 299-308):
  the faster foe's Explosion, then Metronome calling Solar Beam, Fly or Dig. `mvSourceEffect` now carries the caller of a called move to the handler. Kind `calledcharge` (14 draws).
- Conversion 2 reads `target.lastMoveUsed.type` (moves.ts conversion2): `lastMoveUsed` is the ActiveMove that ModifyType then mutates (battle-actions.ts 455, 494), so a Pixilate,
  Galvanize, Liquid Voice, Normalize or Weather Ball use counts with its changed type. `Mon.monLastMoveUsedType` mirrors it. Kind `conversion2type` (206 Conversion 2 uses after a changed type).
- A called move takes `move.ignoreAbility` from its source effect (battle-actions.ts 486-489), not its own: Sleep Talk's or Copycat's call of Moongeist Beam, Sunsteel Strike or Photon Geyser
  into Multiscale or Shadow Shield loses the flag (the caller's is false), and a Mycelium Might user's Sleep Talk (a Status move: its ModifyMove sets the flag) calling Earth Power into
  Levitate gains it. The engine kept the dex flag. The called use now starts with its caller's flag; a locked move's (a condition) and Dancer's (an ability) and a bounced move's (Magic Bounce) source
  effects have none, so those start with the flag cleared; a direct move has no source effect (`battle.effect` is empty at the top level) and keeps its own. Kind `calledignore` (142 cleared, 12 inherited).
- Dive on a Cramorant with Gulp Missile changes its forme on the charge turn (moves.ts 3764-3768); Serene Grace doubles `move.self.chance` (Diamond Storm); Incinerate burns a Normal Gem
  (`item.isGem`); Shell Side Arm under Wonder Room reads the stored stat of its own side but the stage of the opposite one (pokemon.ts 622-631, `getStat` with `unmodified`); Acupressure
  (`adjacentAllyOrSelf`, no literal `self`) runs `ModifyAccuracy` and `Accuracy` on its user, whose tied No Guard handlers draw. Kind `latent` for each.
- A Burn Up or Double Shock user loses its Fire or Electric type for `???` (`self.onHit`, moves.ts 2095-2118): its Revelation Dance is typed `???`. Showdown skips STAB and the Stellar boost
  for that type (battle-actions.ts 1819: `type !== '???'`) and `runImmunity` returns true for it before any type chart or `NegateImmunity` (pokemon.ts 2258-2266); the engine's type table and bit sets indexed it with
  `unknownType` (-2) and died with an arithmetic overflow. Fixed in `isImmuneEv`, `stabIsSTAB`, `stabMod` and the Stellar checks. Kind `unobtainable` (64 `revelationDanceUnknownType`). `slotEffect` treats an attacking type below 0 as neutral (`dex.getEffectiveness` has no entry for `???`).

**Property gaps the combined suite found** (each a narrow exemption with its Showdown lines in the comment; none is an engine divergence). A Metronome caller's slots and PP (moves.ts 11804-11815); a
Substitute's HP after Baton Pass or Shed Tail is bounded by the side's maximum HP / 4; a Dancer holder's two-turn move aborted by the copied dance move's failed `BeforeMove` (battle-actions.ts 311-318,
conditions.ts 320: it pays PP and charges again); a knocked-out Effect Spore holder still answers a contact hit (abilities.ts 1161); a Mental Herb holder that a returned Attract (Destiny Knot) attracts
cures it and is used up; a foe that borrowed Magic Bounce (Entrainment bounced, Skill Swap, Role Play, Trace) and sent a heal back leaves its user externally stale; an Imposter foe copying Intimidate in
the self-cost properties, and an Opportunist holder copying a foe's switch-in or Residual raise (Mirror Herb's list, with Moody and Speed Boost); the `copyVolatiles` property needs a bench of three
(`teamsHaveBench`); a Copycat that calls a Trick or Switcheroo from a fainted Pokemon takes a Red Card holder's item; a Dancer holder's two-turn or locked move ended by the copied dance
move's AfterMove (conditions.ts 270-274) and a foe's continuing Petal Dance (its lock costs no PP); a Sniper critical hit whose 16-bit truncation wraps at extreme stages
(battle-actions.ts 1899, 1917); a Magic Room put up and taken down in one step under a Metronome item holder; a Pokemon with a move in two slots (no legal team) loses its Pressure PP from the
first slot (pokemon.ts 711-719, 909-923) and keeps a second Iron Head beside Behemoth Blade (conditions.ts 897); a transformed Pokemon's lock from a move of its base slots.

**The set** (N = 3000, no seed skipped). A tenth is random play with the entries sprinkled on the sets; the rest are scripted openings of 26 kinds: the 10 of the entries (`splash`, `round`,
`present`, `block`, `jawlock`, `batonpass`, `shedtail`, `dancer`, `metronome`, `unobtainable`) and 16 of the interactions (`imprisondisable`, `chargeate`, `magiciangem`, `calledcharge`, `conversion2type`, `calledignore`, `charge`, `zacian`, `flux`, `judgment`, `breaker`, `sheerforce`,
`transformed`, `mimikyu`, `wonderroom`, `latent`). Its counters come from Showdown's own methods (the hooks only observe) and none is zero. The generator checks them against the brief's list:
Baton Pass carries 15 volatiles that slice 7 to 10 add (aquaring, ingrain, magnetrise, focusenergy, substitute, leechseed, confusion, powertrick, gastroacid, charge, noretreat, curse, healblock,
perishsong, tarshot; Heal Block through Psychic Noise, since the move is Past) and boosts, and drops the 8 `noCopy` ones it should (stockpile, defensecurl, minimize, attract, torment, syrupbomb, saltcure, lockon); Cursed Body disables 102 times,
Electromorphosis charges 450, Wind Power 96 (Charge doubles an Electric move 242 times, a Disabled move is `cant` 89 times); Zacian and Zamazenta crowned 315 and 443 times with Intrepid Sword and
Dauntless Shield boosts; Magnetic Flux boosts a Plus or Minus user 148 times; Judgment with each of the 17 plates; Mold Breaker's family meets each of the 51 breakable and Neutralizing Gas each of
the 166 suppressible abilities that slice 10 added (Mind's Eye against Mold Breaker too); Sheer Force with Electro Shot and Order Up; a transformed Pokemon meets Mimic, Sketch, Shields Down,
Battle Bond, Relic Song, a Hangry Morpeko's Tera and Multitype; Disguise Mimikyu in a Tera type weak to the move eats Shuca, Chople and Passho Berry; confusion's self-hit under Wonder Room 53 times.
A Metal Burst or Comeuppance hit into a Substitute that would leave fractional HP is recorded again with another policy seed (the owner's recorded exception: the trace format and the engine hold
no half point); none came up in this set.

**The LATENT notes of `src/`.** All 85 notes that did not already say "unreachable" were reviewed in 10z, each against Showdown's source and the dex (the table is not kept; the rule is below).
- *Reachable and different* (3, fixed above): Magician with a Normal Gem, a charge move called with a fainted defender, Conversion 2 after a type-changed move. The review of the first 10z commit added a fourth,
  the `ignoreAbility` of a called move. One more is the owner's recorded
  exception, the fractional Substitute HP of Metal Burst and Comeuppance (`LATENT, the owner's recorded exception`).
- *Unreachable in singles* (kept as `LATENT, unreachable in singles: <citation>`): Past, Future, CAP and Gmax things (Sky Drop, Nightmare, Snatch, Mega Sol, Persistent, Heal Block as a move,
  Pollen Puff's heal, Lucky Chant, G-Max Steelsurge, the primal orbs), doubles-only handlers (Commander's `commanding` and `commanded`, forceSTAB, Storm Drain's redirect, Sap Sipper's ally clause,
  the redirect tie-break), `alwaysHit` and Low Kick against Dynamax (no Gen 9 OU move or Dynamax), a status move with contact, and the forme-then-Transform `revertForme` case.
- *Reachable and identical in effect, or implemented since the note was written* (the rest): the comments now say what the code does and carry no LATENT tag.
`grep -rn LATENT src/` lists what is left.
