# Testing against Pokémon Showdown

The engine's correctness is defined by one test: given the same teams, the same
choices and the same random draws, it must make the same draws in the same order
as Pokémon Showdown and reach the same state at every decision point.

Showdown is the referee, not the cartridge games. The ladder, the usage
statistics and every opponent the eventual bot will meet all run on Showdown.

## The pinned reference

| | |
|---|---|
| Project | [smogon/pokemon-showdown](https://github.com/smogon/pokemon-showdown) |
| Version | 0.11.11 |
| Commit | `c7fa6f16503de510c319239b5b2d29d4f7abd8c4` |
| Format | `gen9ou` |
| Location | `local/showdown` (gitignored) |

`data/gen9/meta.json` records the version and commit the checked-in data was
exported from. Changing the pin means re-exporting the data and re-recording
every trace.

The reference format is `gen9ou`, not `gen9customgame`. Custom Game replaces
Showdown's number truncation with plain `Math.trunc`; real formats wrap to
unsigned 32 bits and truncate some values to 16 or 13 bits. Testing against
Custom Game would validate the wrong arithmetic.

### Setting it up

Requires Node 22.18 or newer.

```sh
mkdir -p local/showdown && cd local/showdown
git init -q
git remote add origin https://github.com/smogon/pokemon-showdown.git
git fetch -q --depth 1 origin c7fa6f16503de510c319239b5b2d29d4f7abd8c4
git checkout -q FETCH_HEAD
npm ci --ignore-scripts --no-audit --no-fund
node build
```

The checkout plus `node_modules` and the build take about 300 MB. Treat it as
read-only: never edit it, and write throwaway scripts somewhere else.

## Why this works

- **All randomness goes through one function.** `PRNG.random(from, to)` in
  `sim/prng.ts` is the only place Showdown draws. `randomChance`, `sample` and
  `shuffle` all call it.
- **The generator can be injected.** `new Battle({ prng })` accepts any `PRNG`
  subclass, so a subclass can record every draw, or return scripted results.
- **Battles are deterministic.** The same seed, teams and choices replay
  identically.

The engine mirrors this with a single chance primitive, `roll lo hi`, that
returns a uniform integer in `[lo, hi)`. Under test, a replay interpreter feeds
it the recorded results and checks that each requested range matches the
recorded one. The first mismatched range points at the exact step where the
engine and Showdown part ways.

## Tools

All under `tools/oracle/`. Each finds Showdown through `$SHOWDOWN_DIR`, falling
back to `local/showdown`.

| Tool | Purpose |
|---|---|
| `record.js <scenario.json> [out.json]` | Play one battle on Showdown and write its trace, with the battle log and each player's request at every decision point ("Trace format v3"). |
| `gen-slice0.js <outDir> <count> [firstSeed] [format] [profile]` | Generate random slice-0 battles and record each. Deterministic per seed. |
| `gen-slice1.js <outDir> <count> <poolFile> [firstSeed]` | Generate random slice-1 battles from the engine's own pool and record each, then print a coverage tally from Showdown's log. Deterministic per seed and pool. |
| `gen-slice3.js <outDir> <count> <poolFile> [firstSeed]` | Slice 1's teams with hazard, screen, Tailwind and Trick Room setters, Light Clay, Flying, Poison and Steel types, Shedinja, low levels, and abilities and items weighted toward Toxic Debris and Heavy-Duty Boots, recorded, then a tally of the hazard outcomes (each hazard's damage and layers, absorption, immunities, Boots blocks, hazard KOs, the order of several hazards on one switch-in, screens against each category and crits, both screens on one side, expiries, Trick Room restarts and speed ties under it, weather setters as moves and abilities, rocks, sand chip and immunities, weather speed abilities and Hydration, terrain setters, Terrain Extender, grounding, Overcoat and Leaf Guard, Protosynthesis and Quark Drive with and without Booster Energy, the seeds and Unburden; about one battle in six pairs a faster Paradox or seed holder against a slower opposing setter, so switch-in priority decides the order). Deterministic per seed and pool. Re-record the whole set when the pool changes. |
| `gen-slice5.js <outDir> <count> <poolFile> [firstSeed]` | Slice 3's and slice 0's teams with a Tera type on every set (about half from usage, the rest uniform over the 18 types; about a quarter of sets are then made Stellar), recorded with Tera choices offered (`tera: true`, a `teraChance` of 0.1-0.5), plus scripted double Teras, Trick Room Teras and resistance duels, then a tally of each Tera branch. Deterministic per seed and pool. |
| `gen-slice6.js <outDir> <count> <poolFile> [firstSeed]` | Slice 5's teams, each Pokémon with a pivot move (U-turn, Flip Turn, Volt Switch, Teleport, Parting Shot, Chilly Reception), with Tera offered. About a third random play, the rest scripted openings: each move into each hazard, a pivot into Rocky Helmet, a pivot that KOs, no switch target, both sides pivoting, Volt Switch into Ground, Parting Shot at -6, Chilly Reception with and without snow; and for 6b, each forcing move (Roar, Whirlwind, Dragon Tail, Circle Throw) into each hazard, a drag with one and with several candidates, no switch target, Dragon Tail into Rocky Helmet, two -6 movers, and a drag on the turn of a pivot; and for 6c, Regenerator and Natural Cure through each kind of switch, damaging pivots and Dragon Tail into Eject Button and Red Card, no switch target, a KO on the holder, and both items in one turn; and for 6d, Eject Pack after self-drops, foe drops, Sticky Web on each kind of switch-in, Parting Shot, a stat at -6, two packs on one move, no switch target, Red Card and pivots in the same turn, and a holder dragged back in. Its teams alone cover every accepted move, species, ability and item. |
| `gen-slice7a.js` ... `gen-slice7f.js <outDir> <count> <poolFile> [firstSeed]` | Slice 7 (volatile conditions), one generator per phase, each on slice 6's teams with its own kit added and a tally from Showdown's own events: 7a the protect family and the stall counter (blocks, contact punishments, Endure, moving last, counter climbs); 7b Substitute (multi-hit, recoil and drain, status moves, forced switches, pivots, items, low HP, secondaries, Struggle); 7c Encore and Taunt (before and after the target moves, PP running out, switching, both at once); 7d Sucker Punch and Thunderclap (status, faster and slower targets, switches, pivots, Tera, priority ties); 7e the Choice items (locks, Trick and Switcheroo both ways, Knock Off, Thief, Scarf ties, pivots, PP, Tera). 7f crosses the five phases (the punches into Protect and Substitute, Protect under Encore and Taunt and against locked attackers, bypasssub moves, Encore against a Choice lock, Trick onto an encored or taunted Pokémon, Endure against a multi-hit through a Substitute, Scarf against priority), with about 40% random play. Deterministic per seed and pool. |
| `gen-slice8a.js` ... `gen-slice8g.js <outDir> <count> <poolFile> [firstSeed]` | Slice 8 (abilities), one generator per phase: 8a stat stages and switch-in abilities, 8b damage and stat abilities, 8c immunities and damage guards, 8d on-hit and after-move abilities, 8e the move pipeline (Pressure, Prankster, Libero, Protean, Liquid Voice, Infiltrator), 8f suppression and reflection (Mold Breaker, Neutralizing Gas, Magic Bounce). 8g crosses the six phases. Each prints a tally from Showdown's own events. Deterministic per seed and pool. |
| `gen-slice9a.js` ... `gen-slice9j.js <outDir> <count> <poolFile> [firstSeed]` | Slice 9 (the rest of the whitelist), one generator per phase: 9a formes, 9b sleep, confusion and attraction, 9c volatile moves, 9d locked and charging moves, 9e slot conditions, 9f power and damage callbacks, 9g one-off moves, 9h berries and eating, 9i held items. 9j crosses the nine phases with about 20 kinds of scripted opening, one per interaction family, repairing a scripted choice that Showdown rejects instead of cutting the script. Deterministic per seed and pool. |
| `gen-slice4.js <outDir> <count> <poolFile> [firstSeed]` | Slice 3's teams, with move slots weighted toward the moves with handler code and the conditions their bodies branch on (weights, statuses, boosts, held and used items, weather, terrain, grounding), recorded, then a tally of each branch from Showdown's own events. Deterministic per seed and pool. |
| `gen-slice2.js <outDir> <count> <poolFile> [firstSeed] [profile]` | Slice 1's teams (or, with `struggle`, slice 0's Struggle teams) with abilities and items from the engine's pool, recorded, then a tally of the outcomes that distinguish each handler, observed by wrapping Showdown's event methods. Deterministic per seed and pool. |
| `gen-fixallyacc.js <outDir> <count> <poolFile> [firstSeed]` | The `fixallyacc` set: scripted openings of two kinds (a Micle Berry holder hit into its range that then uses Howl, Jungle Healing, Life Dew or Lunar Blessing, with Acupressure and a plain self move as controls; No Guard on both Pokémon at one speed using one of the four), about a tenth random play, then a tally from Showdown's own methods and a line saying whether a counter is zero. Scaffolding of `gen-slice10fix.js`. Deterministic per seed and pool. |
| `gen-fixpowerspot.js <outDir> <count> <poolFile> [firstSeed]` | The `fixpowerspot` set: Future Sight or Doom Desire set on turn 1 whose user switches to a Power Spot or Battery holder before the hit lands on turn 3 (and controls: the user stays in, switches back in, the holder on the target's side, the target switching too), about a tenth random play, then a tally from Showdown's own methods (the BasePower event of each future-move hit by who is in play) and a line saying whether a counter is zero. Scaffolding of `gen-slice10fix.js`. Deterministic per seed and pool. |
| `gen-fixwishinstruct.js <outDir> <count> <poolFile> [firstSeed]` | The `fixwishinstruct` set: scripted openings of two kinds (a Lum Berry holder that uses Rest below full HP, is hurt, switches out, and comes back onto a Healing Wish or Lunar Dance that a teammate used and fainted with, with controls: a real status, full HP with no status, Lunar Dance with PP spent; Instruct on a foe whose last move is Counter, Mirror Coat or Chilly Reception (the last on a team of one, which cannot switch out), with a plain damaging move as the control), about a tenth random play, then a tally from Showdown's own methods (the Swap event of each wish by the switch-in's state, the action each Instruct queues) and a line saying whether a counter is zero. Scaffolding of `gen-fixpowerspot.js`. Deterministic per seed and pool. |
| `gen-campaign.js <outDir> <count> <poolFile> [firstSeed]` | The random-team campaign: each side's team drawn from whole-dex random sets that pass `[Gen 9] Anything Goes` validation (an event-only species built from one of its events), Showdown's Gen 9 Random Battle teams or its Battle Factory teams. The pool only fills the side files; it filters nothing, so a legal team the engine rejects fails the parity test. Recorded under `gen9ou` with Tera offered, with 10z's re-records. Deterministic per seed; shards by `firstSeed`. `--merge <pool> <stderr files...>` sums the shards' tallies. |
| `gen-viewa.js <outDir> <count> <poolFile> [firstSeed]` | The view slice's `viewa` set: the same as `gen-view0.js` under the set name `viewa` (1,000 battles recorded with `firstSeed` 1001, so that none is a `view0` battle). Files are named `viewa-<seed>.json`. |
| `gen-viewf.js <outDir> <count> <poolFile> [firstSeed]` | The view slice's `viewf` set (lane v-f), the requests' own: teams of three to six built for what a request reads, not campaign teams. Trapping abilities (Magnet Pull, Arena Trap, Shadow Tag) on the species that hold them and on those that can, against Steel, Ghost and Flying victims, Shed Shell and the Choice items, Air Balloon and Iron Ball; Imprison with a small kit of shared moves, Taunt, Encore, Disable, Torment; the locking moves; Ditto and Mew with Transform and Reflect Type, Zoroark (Illusion), Terapagos with Tera Starstorm, Revival Blessing. Everything is taken from the engine's pool. Recorded with `rejectRate` 0.5. Files are named `viewf-<seed>.json`. It runs `gen-campaign.js` with a team builder of its own (`config.makeScenario`). |
| `gen-viewe.js <outDir> <count> <poolFile> [firstSeed]` | The view slice's `viewe` set (lane v-e): `gen-campaign.js`'s battles in which the team slots are replaced by sets built for the item, ability, forme and text lines (about half of them, every slot for the groups marked `full`): groups of two lists that meet in play (Illusion against what breaks it, Imposter and Transform against Focus Energy, the moves that take, give and swap abilities against Ability Shield, the abilities that announce themselves, the abilities that boost a stage, Gooey and Sturdy and Mirror Armor, the moves that take, give and use up items against the berries and items they meet, Air Balloon, Frisk, Anticipation and Forewarn, the forme changers, the Tera formes, Terastallization, the hints: Fake Out, Prankster, Metronome-called Aura Wheel and Dark Void, Shell Side Arm, Psychic Terrain, Rising Voltage, Wonder Room; Future Sight and Wish; stalling teams). Two seeds in a thousand (`seed % 499 === 0`) are the turn limit's battle: six Splash-only Pokemon a side, run to turn 1001. Files are named `viewe-<seed>.json`. |
| `gen-viewz.js <outDir> <count> <poolFile> [firstSeed=30001]` | The view slice's integration set `viewz` (lane v-g): `gen-campaign.js`'s battles (`rejectRate` 0.2) whose teams are weighted two ways. Seven seeds in ten put four targets into the teams, a move, a species, an ability and an item taken in turn from the pool file (a set the validator accepts when some species can have the target, else the target written into a campaign set, as slice 10z did for Cut and Hold Back; an ability the engine does not accept, Shedinja's Wonder Guard, is replaced), so that the set alone covers everything the engine accepts. The other three in ten fill every slot of both teams from a group of two lists that meet in play: Blood Moon and Gigaton Hammer against Encore and Instruct (the `cantusetwice` hint; the user's side is built fast and the other slow), Pickup against the items a foe uses up, Hyperspace Fury (Hoopa, Hoopa-Unbound, any other species), Shaymin-Sky against the freezing moves, and Dancer holding a recharge move against the dance moves. The rotation of the targets counts from seed 30001, so a shard may start anywhere. Files are named `viewz-<seed>.json`. |
| `gen-view0.js <outDir> <count> <poolFile> [firstSeed]` | The small set of the per-player view slice: `gen-campaign.js`'s battles recorded with `rejectRate` 0.2, so the policy sometimes submits a choice Showdown rejects (see "Rejected choices" below). Files are named `view0-<seed>.json`. |
| `export-dex.js [outDir] [mod]` | Export species, moves, abilities, items, types and natures to `data/gen9/`. |

### Recording traces

This section is the single home of the corpus recipe. Generators write JSON to
`local/record/<set>`. The pool files and the packed sets live in
`local/traces`, so create both first. After a set passes, pack it (see "Trace
format v2") and delete its JSON.

```sh
mkdir -p local/record local/traces
```

**Pools.** From slice 1 on, a generator takes a pool file: the moves, species,
abilities and items the engine accepts, printed by

```sh
cabal run -v0 engine-pool > local/traces/<set>-pool.json
```

Only the choice of battles comes from the engine. The expected draws and states
still come from Showdown, so a wrong rule cannot agree with itself. Each
generator copies the pool into its output as `<set>-moves.json` and
`<set>-species.json` (slice 1) and, from slice 2, also `<set>-abilities.json` and
`<set>-items.json`; the parity
test checks that each list is accepted by the engine and that the lists
together cover everything it accepts.

**EVs.** From 2026-11-29, `record.js` refuses a team in which a Pokémon has
more than 252 EVs in a stat or 510 in all, the gen9ou validator's limits.
Showdown's `Battle` does not validate teams, so the sets recorded before then
replay as they are, but most of them exceed the total and no real team could.
The random-team helpers in `gen-slice0.js` and `gen-slice1.js` scale their
spreads down with `capEvs` (exported by `record.js`; it draws nothing), and
`gen-campaign.js` already drew within the limits. The scenario generators that
write spreads by hand (`gen-slice8b`, `8c`, `9d`, `9j`, `10a`, `10b`, `10d` to
`10i`, `10k`, `10x`, `10z`) still exceed it, so re-running one of them now
stops at the first such team until its spreads are brought within the cap. A
new generator keeps every spread within it.

**Which pool a set uses.** Record each set from a fresh pool, built from the
engine of the branch that adds the set's mechanics:

- a phase set (slice 7a to 7e, 8a to 8f, 9a to 9i, 10a to 10k and 10x) from its own phase branch's
  pool, because phases are built in parallel and each phase's engine accepts
  only its own additions;
- an integration set (7f, 8g, 9j, 10z) from the stacked engine, so that it covers the
  interactions between the phases;
- slices 0 to 6 from the engine of their own slice.

The phase branches are not kept after their slice merges, so a phase set cannot
be re-recorded byte for byte from main. Re-recording it from main's pool gives
different teams. They are still valid battles, but they are not the set that
was checked when the phase was built.

When the engine accepts more moves, abilities or items, re-record only the
newest slice's set, from a fresh pool. Earlier sets stay as recorded: each set's
pool must still be accepted by the engine, and the newest set's pool covers what
is new. Until it is re-recorded the parity test fails, because some accepted
move is in no set's pool list. The long tier also requires every accepted move,
species, ability and item to appear in some trace's teams, and in the teams of some trace with a log
(the logged coverage check, below).

**The sets.** Run each line as `node tools/oracle/<generator> local/record/<set> <count> [<pool>] [<extra args>]`,
with the pool at `local/traces/<set>-pool.json`. Counts are the traces in the
packed set at the last full run.

| Set | Generator | Count | Pool | Extra arguments and notes |
|---|---|---|---|---|
| slice0 | `gen-slice0.js` | 500 | none | Profile `random`. |
| slice0 | `gen-slice0.js` | 300 | none | Same set directory, arguments `1 gen9ou struggle` (first seed, format, profile). 800 in all. |
| slice1 | `gen-slice1.js` | 600 | slice1 | |
| slice2 | `gen-slice2.js` | 600 | slice2 | |
| slice2 | `gen-slice2.js` | 300 | slice2 | Same set directory, arguments `1 struggle`. 900 in all. |
| slice3 | `gen-slice3.js` | 1500 | slice3 | |
| slice4 | `gen-slice4.js` | 1500 | slice4 | |
| slice5 | `gen-slice5.js` | 1200 | slice5 | |
| slice6 | `gen-slice6.js` | 2500 | slice6 | |
| slice7a, b, c, e | `gen-slice7a.js`, `7b`, `7c`, `7e` | 1000 each | own phase | |
| slice7d | `gen-slice7d.js` | 600 | own phase | |
| slice7f | `gen-slice7f.js` | 2000 | stacked | Integration set. |
| slice8a, c, d, e, f | `gen-slice8a.js`, `8c`, `8d`, `8e`, `8f` | 1000 each | own phase | |
| slice8b | `gen-slice8b.js` | 1200 | own phase | |
| slice8g | `gen-slice8g.js` | 2000 | stacked | Integration set. |
| slice9a, b | `gen-slice9a.js`, `9b` | 1200 each | own phase | |
| slice9c | `gen-slice9c.js` | 1500 | own phase | |
| slice9d | `gen-slice9d.js` | 1200 | own phase | |
| slice9e | `gen-slice9e.js` | 1000 | own phase | |
| slice9f, g, h, i | `gen-slice9f.js`, `9g`, `9h`, `9i` | 1200 each | own phase | |
| slice9j | `gen-slice9j.js` | 2500 | stacked | Integration set, re-recorded with the `ruin` kind (a Future Sight or Doom Desire hit on a Vessel of Ruin holder). |
| slice10a, b, e | `gen-slice10a.js`, `10b`, `10e` | 1500 each | own phase | |
| slice10c, f, g, h, i, k | `gen-slice10c.js`, `10f`, `10g`, `10h`, `10i`, `10k` | 1200 each | own phase | |
| slice10d | `gen-slice10d.js` | 1183 | own phase | Recorded with 1200. A battle whose script would be cut before turn 1 is dropped. |
| slice10j | `gen-slice10j.js` | 1187 | own phase | Recorded with 1200. A seed is left out when every policy seed tried meets a Substitute left at a half HP (the recorded exception below). |
| slice10x | `gen-slice10x.js` | 999 | own phase | Recorded with 1000. A seed that yields no battle is skipped. |
| slice10z | `gen-slice10z.js` | 3000 | stacked | Integration set. Re-records a battle that would leave a Substitute at a fractional HP, and repairs a scripted choice that Showdown rejects instead of cutting the script. |
| slice10fix | `gen-slice10fix.js` | 400 | stacked | The four divergences of the Codex review of the slice 10 stack (#65): Enigma Berry, Ice Face under weather suppression, Toxic Thread under Safeguard, Transform types. |
| campaign | `gen-campaign.js` | 20000 | campaign's (any pool: it only fills the side files) | The random-team campaign (#67): random legal teams across the whole dex. Recorded in 8 shards of 2500 (`firstSeed` 1, 2501, ..., 17501), about 75 s on banana. |
| view0 | `gen-view0.js` | 300 | view0's (a fresh pool) | The per-player view slice's small set: campaign-style battles with logs, requests and rejected choices (`rejectRate` 0.2; 14 rejections in all: 6 trapped switches, 1 disabled move, 7 testfights). Recorded in one run of 300 (`firstSeed` 1), 12 s on banana's cores 14-19. Packed 12.6 KB a battle. |
| viewa | `gen-viewa.js` | 1,000 | viewa's (a fresh pool) | The battle frame's set: campaign-style battles with logs, requests and rejected choices as in `view0`, recorded for the check of the battle frame's lines (see "The parity test and the view fields"). Recorded in 8 shards of 125 (`firstSeed` 1001 + 125 k), about 20 s each; 67,756 decision points, 134,446 draws, 75 rejected choices (41 trapped switches, 2 disabled moves, 32 testfights). Packed 16.7 KB a battle. |
| viewb | `gen-viewb.js` | 1,000 | viewb's (a fresh pool) | The move outcomes' set (lane v-b): campaign-style battles with logs and requests (no rejected choices) in which about half the team slots are replaced by a set built for a rare site of the outcome lines: 26 groups of two lists that meet in play (Gravity with the moves it stops, Armor Tail with priority moves, a veil with the status moves it blocks, Ability Shield with the ability moves, the absorbing abilities with what they absorb, the stat-protecting abilities with Intimidate and stat drops, Metronome and Copycat for the moves that fail alone, ...); the rest of each team is the campaign's. `gen-campaign.js` gained `config.transform` for it. Recorded in one run of 1,000 (`firstSeed` 5001), about 40 s; 87,490 decision points, 157,107 draws. Packed 20 KB a battle. |
| viewc | `gen-viewc.js` | 1,000 | viewc's (a fresh pool) | The stages and conditions' set (lane v-c): campaign-style battles with logs, requests and rejected choices as in `view0`, in which about half the team slots are replaced by a set built for a rare site of the stage, status and condition lines (`-boost` and its family, `-status`, `-curestatus`, `-start`, `-end`): 20 groups of two lists that meet in play (boosters repeated to the stage limit with Haze, Clear Smog, Topsy-Turvy, Psych Up and the swaps; Intimidate with Defiant, Contrary, Mirror Armor and White Herb; the status givers and the cures; Taunt, Torment, Encore, Disable, Imprison and Heal Block; Substitute with the trapping moves; Stockpile, Yawn, Perish Song, Curse and Charge; the paradox abilities; the type changers; Future Sight and Doom Desire; abilities that end a condition when they are gained, ...), using the machinery of `gen-viewb.js`; the rest of each team is the campaign's. Recorded in 8 shards of 125 (`firstSeed` 9001 + 125 k), about 15 s in all; 85,572 decision points, 160,438 draws. Packed 20 KB a battle. |
| viewd | `gen-viewd.js` | 1,001 | viewd's (a fresh pool, the same as viewb's) | The field and activations' set (lane v-d): campaign-style battles with logs and requests (no rejected choices) in which about half the team slots (every slot, for the groups marked `full`) are replaced by a set built for a rare site of the field and activation lines: groups of two lists that meet in play (the abilities that cure a status they were given with the Mold Breaker, Teravolt, Turboblaze and Neutralizing Gas users that give it, Skill Swap and the other ability moves; Magic Guard and Protective Pads against Rough Skin, Iron Barbs, Gooey, Aftermath, Lingering Aroma; Safety Goggles with the powder moves; Feint and Phantom Force against the protecting moves; Quick Guard and Wide Guard; Eerie Spell, Spite, Speed Swap, Sketch; the forced switches against Ingrain, Guard Dog and Suction Cups; Destiny Bond, Instruct; Cud Chew and Ripen with berries; the hazard sweeps, Court Change, Fairy Lock, Tidy Up; ...). Recorded in 8 shards of 125 (`firstSeed` 13001 + 125 k), about 15 s, plus one battle (`viewd-14001`) from an earlier version of the groups that found a divergence (Micle Berry's `onSourceAccuracy` for a move on `allies`, fixed in `Engine.Turn.useMoveHit`), so the set has 1,001 traces; 91,244 decision points (1,000 traces), 165,059 draws. Packed 20 KB a battle. |
| viewf | `gen-viewf.js` | 1,000 | viewf's (a fresh pool) | The requests' set (lane v-f): teams of three to six built for what a request reads (see the tool's row above), `rejectRate` 0.5. Recorded in 6 shards of 167 (`firstSeed` 1 + 167 k, one core each); 86,047 decision points, 167,749 draws, 9,706 rejected choices (7,652 trapped switches, 256 disabled moves, 1,798 testfights). It found two engine differences, both fixed with it: a status hit's `attackedBy` entry, and a Tera variant on a Pokemon that must Struggle. Packed 16 KB a battle. |
| viewe | `gen-viewe.js` | 1,000 | viewe's (a fresh pool) | The items, abilities, formes and text's set (lane v-e): campaign-style battles with logs and requests (no rejected choices) in which team slots are replaced by sets built for a rare site of the lines of `-item`, `-enditem`, `-ability`, `-endability`, `-transform`, `-formechange`, `detailschange`, `replace`, `-terastallize`, `-hint`, `message` and `bigerror` (see the tool's row above). Recorded in 5 shards of 200 (`firstSeed` 15001 + 200 k, four cores each), about 20 s; `viewe-15519` found a divergence (a Power Spot or Battery holder boosts the hit of a Future Sight whose user has left the field: `NPowerSpotBasePower`, `NBatteryBasePower`); 99,433 decision points (1,000 traces), 181,526 draws, two turn-limit battles (1,001 turns). Packed 20 KB a battle. |
| viewz | `gen-viewz.js` | 10,000 | viewz's (a fresh pool, the same as viewe's) | The integration set (lane v-g): about a third of the seeds are themed (the groups in the tool's row above), the rest carry the coverage targets; `rejectRate` 0.2. Recorded in 10 shards of 1,000 (`firstSeed` 30001 + 1000 k, one core each, 43 s for all), packed with `--jobs 8` (about 2.5 min, 12.9 KB a battle; 126 MB of traces and 38 MB of `teams.json`). It alone puts every move, species, ability and item the engine accepts in a trace's teams. 777 thousand decision points and 1.47 million draws (776,833 and 1,465,383). It found three engine differences, all fixed with it (see "The parity test and the view fields"): Instruct on a Counter or Mirror Coat user, Natural Cure's switch-out with no status, and the name of a `cant nopp` on a recharge turn. |
| fixallyacc | `gen-fixallyacc.js` | 200 | fixallyacc's (a fresh pool) | The Accuracy event of the `allies` status moves (Howl, Jungle Healing, Life Dew, Lunar Blessing; found in a stacked branch's battle): the `micleberry` volatile ends at them, and No Guard on both sides at one speed draws a speed-sort tie. `firstSeed` 7000001, disjoint from every other set's seeds (the others use 1 to 20,000 at most). Recorded in one run, 12 s on cores 12-19; the tally has no zero counter. Before the fix the engine fails 87 of its 200 traces. |
| fixpowerspot | `gen-fixpowerspot.js` | 200 | fixpowerspot's (a fresh pool) | Power Spot and Battery (`onAllyBasePower`) on the hit of a Future Sight or Doom Desire whose user has switched out: the benched attacker's `alliesAndSelf()` is its side's active Pokémon. `firstSeed` 7200001, disjoint from every other set's seeds (the others use 1 to 20,000 at most). Recorded in one run, a few seconds on cores 12-19; the tally has no zero counter. Before the fix the engine fails 109 of its 200 traces. Battery's Physical branch is unreachable here: both future moves are Special. |
| fixwishinstruct | `gen-fixwishinstruct.js` | 200 | fixwishinstruct's (a fresh pool) | Healing Wish and Lunar Dance landing on a Pokémon with no status but a statusState (Rest's `time` and `startTime` left after a Lum Berry cured the sleep; `clearStatus()` returns first without a status), and Instruct on a foe whose last move is Counter, Mirror Coat or Chilly Reception (the callback branches fixed with `viewz`). `firstSeed` 7400001, disjoint from every other set's seeds (the others use 1 to 20,000 at most). Recorded in one run, 3 s (with logs and requests, 19,437 decision points, 31,686 draws); the tally has no zero counter (a wish on a statusless Pokémon with a statusState: 27 Healing Wish, 20 Lunar Dance; on a real status 20 and 18; Healing Wish not consumed at full HP 79; Lunar Dance consumed for PP alone 10; Instruct queuing Counter 9, Mirror Coat 9, Chilly Reception 26, a plain move 78). Before the fix the engine fails 56 of its 200 traces. The same pass made the Endless Battle Clause read `pokemon.set.moves` (`spMoves`), which no trace reaches; the `endlessClause` property covers it. |

The corpus is 92,570 traces in 56 sets: 37,200 in the 30 sets of slices 0 to 9, 18,469 in the 14 sets of slice 10 and 20,000 in the campaign; `view0`, `viewa`, `viewb`, `viewc`, `viewd`, `viewf` and `viewe` add 300, 1,000, 1,000, 1,000, 1,001, 1,000 and 1,000 more (the 46th to 52nd sets, 81,970 traces), with the log, request and rejection fields; `fixallyacc` and `fixpowerspot` add 200 each (the 53rd and 54th sets, 82,370 traces); `viewz` adds 10,000 (the 55th, 92,370 traces, 16,301 of them with logs); and `fixwishinstruct` adds 200 with logs (the 56th, 92,570 traces, 16,501 of them with logs).

Re-recording one set, for example:

```sh
cabal run -v0 engine-pool > local/traces/slice9j-pool.json
node tools/oracle/gen-slice9j.js local/record/slice9j 2500 local/traces/slice9j-pool.json
cabal run -v0 trace-pack -- pack local/record/slice9j local/traces/slice9j --jobs 4
```

Generators are deterministic per seed and pool. Each prints a tally to stderr,
counted from Showdown's own events by wrapping its methods (the wrappers only
observe: they pass every argument through and run nothing Showdown would not
run). A tally should show no counter at zero, except one that a generator lists
as unreachable on purpose.

**Slice 0 profiles.** `gen-slice0.js` has two, because random battles alone
never reach some behaviour:

| Profile | Teams | What it reaches |
|---|---|---|
| `random` (default) | Six random Pokémon with four random plain moves | Speed ties, priority, never-miss and high-crit moves, immunities, varied levels and spreads |
| `struggle` | One to three Ghost types with one low-PP Normal or Fighting move | PP running out, Struggle and its recoil, both sides fainting at once, both sides replacing at once, Shedinja's fixed 1 HP |

`gen-slice2.js` takes the same two profiles. Its `random` profile biases ability
draws toward observable cases (a pinch ability with a move of its type,
Technician with a weak move) and item draws toward the residual items, so that
two of them tie on speed. Its `struggle` profile puts the items and abilities
that act on Struggle in play: Rocky Helmet (Struggle makes contact), Life Orb,
Technician and Huge Power. A set without ability and item lists draws only "No
Ability" and no item.

**Known exception: the fractional Substitute.** Metal Burst or Comeuppance into
a Substitute can leave it at a fractional HP in Showdown. The trace format and
the engine use integers, so the generators re-record those seeds instead of
checking them.

The trace has no battle log, so a wrong order of events (for example several
hazards on one switch-in) fails only the traces where it changes HP, a side
condition or a later draw.

Traces live under `local/` and are not committed. The packed corpus of 92,570 battles is 575 MB of `.trace` files and about 340 MB
of `teams.json` files, one per set: 917 MB by file size, and about 1.2 GB on disk by `du -L` (which counts whole blocks
and the pool files). It is reproducible from the seeds and pools.

To isolate one behaviour, write a scenario by hand and give it explicit choices:

```json
{
  "format": "gen9ou",
  "seed": "gen5,0001000200030004",
  "policySeed": 1,
  "teams": [[{ "species": "Pikachu", "ability": "No Ability", "item": "",
               "moves": ["tackle"], "nature": "Hardy", "level": 100 }],
            [{ "species": "Snorlax", "ability": "No Ability", "item": "",
               "moves": ["tackle"], "nature": "Hardy", "level": 100 }]],
  "choices": [["team 1", "team 1"], ["move 1", "move 1"]]
}
```

When `choices` runs out, a seeded random policy picks among the legal choices.

### Trace format

```
{ traceVersion, showdownVersion, format, seed, policySeed,
  teams: [[set, ...], [set, ...]],
  steps: [ { draws, state, legal, chosen }, ... ],
  truncated, finalDraws, final }
```

A trace recorded with Tera choices offered also has `tera: true`, after
`policySeed`.

- **`steps[i].draws`**: the draws made since the previous decision point, each
  `[lo, hi, result]`. For step 0 these are the draws made while the battle was
  constructed.
- **`state`**: the snapshot at the decision point, before `chosen` is applied.
- **`legal`**: the choices Showdown accepts for each side (`Side.choose`), which
  is not always what the request shows. An empty list means that side is not
  being asked. At team preview it is `["team"]`. `record.js` reads it from the
  request and from the battle's Pokemon, because the request hides things:
  - **A hidden trap.** `tryTrap(true)` (Shadow Tag, Arena Trap, Magnet Pull)
    shows only `maybeTrapped` (pokemon.ts 1149-1153), yet `chooseSwitch`
    rejects the switch (side.ts 996). `legal` drops the switches when the
    active Pokemon's `trapped` is truthy, `'hidden'` included.
  - **A hidden disable.** Imprison's `disabled: 'hidden'` shows the move as
    enabled to the last Pokemon (pokemon.ts 1046-1047), yet `chooseMove` rejects
    it, because it reads `getMoves()` unrestricted (side.ts 740-755). `legal`
    drops a move whose slot's `disabled` is truthy. When every slot is disabled
    or out of PP, `getMoves()` is empty and every `move N` becomes Struggle
    (side.ts 719-728): `legal` then lists every move of the request.
  - **A revive request.** After Revival Blessing the request is a switch
    request, but `chooseSwitch` accepts only a fainted Pokemon (side.ts 943-987):
    `legal` lists the fainted party members as `switch N`.

  The engine's `legalChoices` means the same: it reads the true state. No entry
  accepted before slice 10 makes a hidden trap, a hidden disable or a revive, so
  every earlier trace's lists are unchanged: re-recording 100 traces of slice 0,
  slice 6 and slice 8g with their seeds gives the same JSON (compared with keys
  sorted, since `trace-pack unpack` rebuilds the objects).
- **`chosen`**: the choice each side made, or `null`.
- **`log`, `requests`, `rejected`, `endLog`**: optional, written by every recording
  from 2026-11-29 on (`traceVersion` 2); see "Trace format v3". A trace without them
  is checked exactly as before.
- **`finalDraws`, `final`**: the draws after the last choice, and the end state.
- **`tera`**: present and true only when the policy was offered
  `move N terastallize` choices. Without it the parity test compares the
  legal lists with the engine's minus its Tera choices, which Showdown allowed
  but the recorder did not list. Scenarios may set `teraChance`: the policy
  then picks among the other choices and takes a move's Tera variant with
  that probability.
- **`truncated`**: true when the recorder stopped at its turn limit (300 by
  default). It stops at the top of a decision point, so `final` is a battle
  that has not ended. The parity test checks such a trace like any other, up
  to the cut, and then requires an empty step to be refused for the missing
  choice, without a draw, instead of as a finished battle. Generators keep
  truncated traces; skipping them would drop the longest battles from the set.

Pokémon inside `state.sides[i].pokemon` are listed in Showdown's current slot
order, which is the order `switch N` indexes. Showdown reorders slots when a
Pokémon switches in. `orig` is the index into the original team.

### Trace format v2

`record.js` and the generators write JSON in the v1 shape (extended by format v3, below). Format v2 is a compact binary
encoding of the same trace, for the parity test to read: decoding the JSON was
35% of its run and comparing aeson values another 48%. A v2 file,
`<name>.trace` beside the name of the JSON it came from, encodes every field
of a v1 trace and nothing else.

- **A typed model.** `test/trace/Trace.hs` (the internal library `trace`) holds
  `Trace`, `Step` and `Snap`, which mirror `snapshot` in `record.js` field by
  field, with exactly two sides. `fromV1 :: Value -> Either String Trace`
  rejects any deviation from the schema (a missing or extra key, a wrong type,
  not exactly two sides, a draw that is not three integers with lo < hi) with the
  path of the offending value. `toV1` rebuilds the JSON.
- **The lossless law.** `toV1 <$> fromV1 v == Right v` for every trace, by aeson
  `Value` equality, so nulls and absent keys (`winner: null`,
  `weatherDuration: null`, a `tera` key present or absent) come back as
  recorded. `trace-pack pack` enforces it: for each trace it runs `fromV1` and
  `encodeV2`, then requires `decodeV2 bytes == Right t` and `toV1 t == v`, and
  writes the file only if both hold. A trace that fails stops the run with its
  name and the reason, and nothing is written for it.
- **The file.** The magic `PSTR`, a format version byte (2), then a
  zlib-compressed body: a per-file string table (each distinct string once), then
  the trace with strings as table indices and integers as zigzag varints. Each
  snapshot is a delta against the previous one (the snapshot before step 0 is
  empty, and `final` follows the last step): a Pokémon equal to the same side's
  Pokémon with the same `orig` in the previous snapshot is a back-reference, and
  otherwise is written in full. The field, side conditions and the rest are
  always written in full. Teams are kept as JSON.
- **Format v3** (below) adds optional fields to the file, as version byte 3; a
  trace without them is still written as version 2, byte for byte as before.
- **The parity test reads either.** A set directory holds `*.json` or `*.trace`
  traces; a set with both fails loudly. Both load into `Trace` and go through
  the same comparison (`test/parity/Compare.hs`). Sampling is by name without the
  extension, so the fast tier checks the same traces either way.

```sh
cabal run -v0 trace-pack -- pack local/record/slice7f local/traces/slice7f --jobs 6
cabal run -v0 trace-pack -- unpack local/traces/slice7f/slice7f-1000.trace          # JSON on stdout
cabal run -v0 trace-pack -- unpack local/traces/slice7f/slice7f-1000.trace out.json
```

`pack` copies every other file of the set (`*-moves.json` and the rest) unchanged,
never modifies the source set, and writes `teams.json` in the destination: an
array of `{"trace": name, "teams": teams}` in name order. Both benchmarks read
it when it is there, and otherwise the teams of the first 20 traces. `unpack`
writes the v1 JSON back, for reading a trace with `jq`.

### Trace format v3

The per-player view slice makes the engine produce what Showdown's protocol tells
each player, and the parity test compares it. For that a trace carries, per
decision point, the battle log and each player's request. These are optional keys
of the v1 shape; a trace that has any of them has `traceVersion` 2 (the parity test
requires 2 exactly when one is present, and 1 otherwise), and the older sets stay
as recorded, with none of them.

- **`steps[i].log`**: the lines Showdown *streamed* since the previous decision
  point: omniscient, with the `|split|pN` markers and the secret and shared line
  of each (an empty shared line is `""`), so `Trace.Channel.extractChannel` can cut
  out each channel (below). The first step's log starts at the battle's first line,
  `|t:|...`. **The log is the stream, not `battle.log`.** A server sends
  `battle.log.slice(sentLogPos)` after each batch of input and never resends
  (`sendUpdates`, battle.ts 3326-3333; it also flushes by itself, in the middle of a
  step, when more than 500 lines are unsent, 3088), while `attrLastMove` and
  `retargetLastMove` edit the last `|move|` or `|-anim|` line in place whenever it was
  sent (3176-3205: `lastMoveLine` is never reset, so Future Sight missing at a
  residual with no move line of its own edits the line of an earlier step). The
  recorder collects the `update` chunks `send` receives, calling `sendUpdates` at each
  decision point as a server does, so a step's `log` is what the players were told.
- **`steps[i].lateEdits`**: present (and omitted when empty) when, while the step
  was played, Showdown edited a line it had already streamed: a list of `{line, text}`
  (`line` is the line's index in the whole omniscient stream, every step's `log` in
  order and then the `endLog`, which is `battle.log`'s own index; `text` the line
  after the edit). The recorder accepts only an edit of a `|move|` or `|-anim|` line
  that appends tags, blanks the target for `[still]` or retargets; any other
  difference between the streamed lines and `battle.log`, a lost line included, stops
  it with an error. The parity test does not compare `lateEdits`: the stream is the
  contract. The engine follows it: `step` calls `decisionPoint` where it commits the
  choices, after which `Logged` drops an edit that would reach a move line emitted
  before (`docs/architecture.md`, "The log"). One edge: an engine edit that reaches
  behind one of Showdown's own mid-step flushes (more than 500 unsent lines) has no
  counterpart there and would fail the parity check loudly. In the 1,300 battles of
  `view0` and `viewa`, re-recorded with the stream recorder, no step has a late edit
  (the packed files are byte for byte those recorded from `battle.log`), and a probe of
  2,000 more found none: the case is rare.
- **`steps[i].requests`**: two values, each side's `side.activeRequest` as JSON at
  the decision point, before any choice (the object `emitRequest` sends, side.ts
  523-526), or `null` for a side that has none.
- **`steps[i].rejected`**: present when a choice was rejected at this point (see
  below): a list of `{player, choice, error, request}` in submission order.
- **`endLog`**: the lines after the last decision point (or, in a truncated trace,
  after the last recorded one).
- **The clock.** `record.js` replaces `Date.now` with a constant (1700000000000)
  while it records a battle, so the `|t:|1700000000` lines are the same in every
  trace. Battle's two `Date.now` calls (battle.ts 194 and 2999) are the only readers
  of the clock in `sim/`.

**Rejected choices.** A scenario with `rejectRate` p > 0 makes the policy, at a
decision point where a side's request offers a choice Showdown does not accept,
submit it with probability p (and again, with probability p, while the updated
request still offers one), and then choose from the accepted list as before. The
request offers what a client sees (`offeredChoices` in `record.js`: a move slot the
request shows enabled, a switch unless the request says `trapped`); `legal` stays
the accepted choices, so the rejectable ones are the difference. Three kinds, each
answered by `emitChoiceError` with an update or, for the last, with the request alone:

- `switch N` from a hidden trap: the Pokémon's `trapped` is `'hidden'` (Shadow Tag,
  Arena Trap, Magnet Pull) and the request shows only `maybeTrapped`. Showdown
  answers `|error|[Unavailable choice] Can't switch: The active Pokémon is trapped`
  and a request with `trapped: true` (side.ts 996-1004);
- a move (with or without `terastallize`) whose slot is disabled `'hidden'`
  (Imprison) while the request shows it enabled. Showdown answers `|error|[Unavailable
  choice] Can't move: ...'s ... is disabled` and a request with that move disabled
  (side.ts 740-770);
- `testfight`, the client's probe of a `maybeLocked` Pokémon, at most once per side
  and decision point: no error line, and a request in which the hidden disables are
  shown (side.ts 719-729).

Every updated request carries `update: true`. An entry's `error` is the `|error|`
line (`null` for `testfight`), and its `request` the side's request after the
rejection; the recorder checks that the `sideupdate` traffic is exactly those two
(the request equal to the side's `activeRequest`), that the rejection drew nothing
and that the snapshot is unchanged. The rejection policy has a random stream of its
own, so the accepted choices of a battle do not depend on `rejectRate`: the same
seed with `rejectRate` 0 and 0.2 records the same trace but for the `rejected` keys
(checked on the nine `view0` battles that have any).

**The packed file** (version byte 3). What it adds to the v2 body, all through the
string table: after `truncated`, a byte that says whether the trace has an `endLog`;
after each step's `chosen`, a flags byte (1 `log`, 2 `requests`, 4 `rejected`, 8 `lateEdits`) and
each present field; after the final snapshot, the `endLog`. A log is a list of
strings (a line seen before costs one index); a request is a tagged JSON tree
(null, false, true, integer, string, array, object with sorted keys, and for a
number that is not an `Int` its coefficient and exponent), so the strings that
repeat from one request to the next (a Pokémon's details, moves, stats) are table
entries. `Trace.V2.encodeV2` writes version 3 exactly when some step has a `log`,
`requests`, `rejected` or `lateEdits` or the trace has an `endLog`, and version 2 otherwise;
`decodeV2` reads both. Existing packed sets are not re-packed.

On the 300 battles of `view0` (66 decision points a battle), the fields add about 7.9
KB a battle, packed: 4.7 KB without them, 8.5 KB with only the logs, 8.8 KB with only
the requests and rejections, 12.6 KB with all.

**Channels.** `Trace.Channel.extractChannel :: Channel -> [Text] -> [Text]` (the
channels are omniscient, spectator, player 1 and player 2) is Showdown's
`extractChannelMessages` (battle.ts 33-58) over a list of lines: a plain non-empty
line goes to every channel; a `|split|pN` marker with the two lines after it gives
the secret line to player N and to the omniscient channel and the shared line to the
rest, skipping an empty one. It follows the regexp's behaviour at the edges (a marker
without its two following lines is a plain line; a `\r`, U+2028 or U+2029 ends a
line). It agrees with Showdown's own function on every channel of 4,093 recorded log
chunks (the first 60 traces of `view0`; checked once with a script, not part of the
tests), and `test/trace-props` checks it on generated logs in both tiers.

**The parity test and the view fields.** For a step with a `log` or `requests`,
`test/parity/ViewCheck.hs` derives the four channels' expected lines and the expected
requests and passes them to `compareView` with the engine's side (`ViewActual`),
which compares **every line of every channel**, whatever its kind (the view stack
staged this with a list of claimed kinds, which is gone). A line the engine does not
emit, or emits differently, fails the trace, so a kind the engine never emitted would
have failed it at once: none did.
The engine runs under `Logged Replay` with the recorder's clock (`t:` is 1700000000,
`Date.now` stubbed to a constant); the messages it logged since the previous
decision point (since `newBattle` for the first, since the last point for the end)
are projected to each channel with `projectChannel` and rendered with a roster built
from the trace's teams (nicknames and shiny flags) and the recorder's player names
`P1` and `P2` (empty avatar and rating). A failure names the trace, the step, the channel,
the first differing line and both versions. The summary prints a `view fields` line per
set that has any (decision points with logs, lines per channel, requests, rejected
choices by kind).

The requests and the rejected choices (lane v-f): at every decision point of a trace with `requests`, `requestView` of each player,
written by `renderRequest` with the roster, is equal as a JSON value to the recorded
request (a mismatch prints both), and `parseRequest` reads the recorded request back
to the same `RequestView` (for a team whose nicknames repeat, which a request cannot
tell apart, the comparison ignores the team indices). Each `rejected` entry is replayed
in order on the battle the previous one left, with the other player's recorded choice
in the other slot of `step`: the answer must be `ChoiceRejected` for that player and
choice, with no draw consumed and no message emitted, the state unchanged against the
step's recorded snapshot, the `|error|` line (`null` for `testfight`) equal to the
recorded one, and the player's request after it equal to the recorded `request`; the
recorded accepted choices are then applied to the battle that the rejections left, which
checks that the update goes when the choices are committed.

**Lines per kind, and the kinds that do not occur.** The summary prints, for each set
with logs and over all of them, the omniscient channel's lines per kind (`lineKind`: the
word after the first `|`). The 16,501 traces with logs (`view0`, `viewa` to `viewf`,
`viewz` and `fixwishinstruct`) hold 1,333,771 decision points, 2,502,163 draws, 11,986,170
omniscient lines (47,944,630 in the four channels), 2,667,542 requests and 10,753 rejected choices (8,053
trapped switches, 309 disabled moves, 2,391 testfights), every one compared, and these
lines per kind (omniscient channel): (blank) 2,507,417; `-ability` 129,968; `-activate` 82,155; `-anim` 488; `-block` 435; `-boost` 146,936; `-clearallboost` 3,846; `-clearboost` 640; `-clearnegativeboost` 531; `-copyboost` 3,870; `-crit` 26,837; `-curestatus` 12,975; `-damage` 835,925; `-end` 48,686; `-endability` 319; `-enditem` 27,591; `-fail` 182,541; `-fieldactivate` 1,793; `-fieldend` 15,326; `-fieldstart` 16,901; `-formechange` 6,254; `-heal` 160,730; `-hint` 6,654; `-hitcount` 11,024; `-immune` 44,555; `-invertboost` 35; `-item` 22,109; `-miss` 29,565; `-mustrecharge` 16,540; `-nothing` 6,466; `-ohko` 390; `-prepare` 18,826; `-resisted` 139,832; `-setboost` 786; `-sethp` 9,974; `-sideend` 11,675; `-sidestart` 20,018; `-singlemove` 1,102; `-singleturn` 50,978; `-start` 82,272; `-status` 41,015; `-supereffective` 91,422; `-swapboost` 700; `-swapsideconditions` 66; `-terastallize` 32,825; `-transform` 4,665; `-unboost` 148,386; `-weather` 151,198; `bigerror` 48; `cant` 60,660; `clearpoke` 16,501; `detailschange` 2,307; `drag` 8,073; `faint` 143,588; `gametype` 16,501; `gen` 16,501; `message` 2; `move` 1,235,168; `player` 33,002; `poke` 194,865; `replace` 4,398; `rule` 132,008; `start` 16,501; `switch` 1,190,228; `t:` 1,350,272; `teampreview` 16,501; `teamsize` 33,002; `tie` 4; `tier` 16,501; `turn` 1,171,875; `upkeep` 1,155,941; `win` 16,481.

Three kinds of the `Msg` vocabulary, and the lines the sim never adds, do not occur in them:
`rated` (battle.ts 1958 writes it for a rated battle, which the recorder never plays),
`-clearpositiveboost` (only Spectral Thief, battle-actions.ts 862, which is a Past move in
Gen 9 and not accepted), and `-message`: its sources are the tiebreak (`>tiebreak`, a decision
of the room, battle.ts 1481-1516), Natural Cure's doubles message (abilities.ts 2869: with
one active Pokémon a side the function returns first, 2819), Gen 1's Endless Battle Clause
(battle.ts 1848) and the Endless Battle Clause's berry-cycling line (battle.ts 1912-1916),
which a gen9ou battle reaches only when every side is stale, one of them externally, and a
side cannot switch, while a team has Harvest, Pickup or Recycle with a restorative berry:
no recorded battle gets there (the `endlessClause` property emits it and tests it, with
every warning rule of the turn limit and the shared message of a tie). The server and room
lines of the vocabulary (`inactive`, `inactiveoff`, `c`, `j`, `l`, `raw`, `html`, ...) are parsed and rendered, never
emitted: they are the room's (the timer, chat and joins), and a battle with no room has none.
The turn limit's `message` (2 lines) and `bigerror` (48) come from the two battles that
`gen-viewe.js` runs to turn 1001, which are among the 4 `tie` lines.

**The logged coverage check** (long tier only, beside the coverage check above, with the same
reporting of what is missing): every move, species, ability and item that the engine accepts
must appear in the teams of some trace that carries a log, so that every site that emits a line for one
of them is compared, not only replayed. `viewz` alone does it (its target rotation covers
all 688 moves, 912 species, 274 abilities and 250 items); before it the logged sets missed
nine moves (Behemoth Bash, Burn Up, Corrosive Gas, Cut, Hold Back, Psyshield Bash, Rock
Wrecker, Steel Roller, Triple Dive), Shedinja and seven abilities (the four Embody Aspect
ones, Tera Shell, Teraform Zero, No Ability).

**What the integration found.** Three engine differences, none of them in the draws, each
found by the line or state comparison on `viewz`, each fixed with it, with the parity trace
that pins it left in the set (the generator's seeds are fixed, so `viewz-31482` and
`viewz-34122` are the pins of the first two; the third is pinned by the Dancer group's traces):

- Instruct on a Pokémon whose last move is Counter or Mirror Coat (`beforeTurnCallback`) or
  Focus Punch, Beak Blast or Chilly Reception (`priorityChargeCallback`): `queue.resolveAction(...)[0]`
  is the first action `resolveAction` returns, which is the `beforeTurnMove` or `priorityChargeMove`
  action when the move has such a callback (battle-queue.ts 206-245; it is called mid turn
  with `midTurn` unset), so the instructed Pokémon runs the callback and not the move: no
  `|move|` line and no PP. The engine queued the move (PP 28 where Showdown has 29). **Main had this bug** (Instruct's escape hatch is slice 10x's).
- Natural Cure's switch-out with no status (abilities.ts 2875 returns first): the engine cleared
  the Pokémon's status state anyway, which loses the `time` and `startTime` that Rest writes
  after a Lum Berry cured the sleep it caused (moves.ts 14988-14994). A regression of the view
  stack's rewrite of the handler (the engine of #82 guarded the status), and so on main since the
  stack merged.
- `cant nopp` and `|move|` of the recharge placeholder move: a Dancer that copies a dance move
  while its Pokémon must recharge runs `BeforeMove` first and ends the recharge
  (`cant recharge`), and the Pokémon's own recharge action then pays no PP (`cant nopp recharge`)
  or runs as a move named `recharge`. The engine's state and draws agreed with Showdown; the lines
  named the placeholder with an empty string. Found by the `a playout under Logged Sample ...
  canonical` property, which had not met it before.

Property gaps found by the same long tier (seeds the earlier runs had not drawn; each fails on
the code before this lane too), none of them an engine defect: a Mimikyu that
Transform made a copy of a Busted one is Mimikyu again when it leaves, the Magic Bounce
property's Destiny Knot case left the stored event mask stale in its expected value, and the
Explosion check of the slice 10d playouts did not know that a Damp holder that came in during the step
and fainted of the sandstorm's chip had stopped the move all the same. The
`toldTheSame` property, with its mask of the player's own side removed (the log is complete),
still stops where a Pokémon's current ability differs between the two battles: Transform
and Imposter copy the foe's ability, and Showdown's request tells the player its own current
ability (`side.pokemon[].ability`) with no log line, so that is a difference the player has
been told.

### Exporting data

```sh
node tools/oracle/export-dex.js
```

Showdown implements much behaviour as handler code, which cannot be exported as
data. For those entries the export lists the handler names under `handlers`.
That list is the to-do list for hand-written rules. At the pinned commit:

| | Total | With handler code |
|---|---|---|
| Moves | 938 | 419 |
| Abilities | 321 | 306 |
| Items | 587 | 326 |

## Running the parity test

```sh
cabal test parity --test-show-details=direct
```

`POKESIM_TIER=fast` replays a fixed sample of each set, the traces at every
10th position in its sorted list. Each sampled trace is checked in full, and
the pool checks always cover every set. `long`, the default when the variable
is unset, replays every trace. The summary line names the tier and the sampled
and total counts for each set.

The test reads trace sets from `$POKESIM_TRACES`, defaulting to `local/traces`,
the packed corpus. Generators write JSON to `local/record/<set>`, which the test
also reads (`POKESIM_TRACES=local/record`) until the set is packed; see "Trace
format v2".
Each subdirectory is one set, such as `slice0` or `slice1`. Plain files there,
such as the pool file, are ignored. It fails if there are no sets or a set has
no traces.

Besides replaying each trace, it checks that:

- every draw is three integers with a non-empty range, and every snapshot has
  two sides (both enforced when the trace loads);
- the trace's `traceVersion` field is 1, or 2 for a trace with the log, requests, rejected or endLog fields (a packed trace keeps it), and its format is `gen9ou`;
- every snapshot field the engine does not model holds its default value, so a
  trace that uses a mechanic outside the current slice fails loudly;
- each set's `<set>-moves.json`, `<set>-species.json`, `<set>-abilities.json` and
  `<set>-items.json`, written by its generator, list only moves, species,
  abilities and items the engine accepts, and together the sets list everything it
  accepts, so the engine accepts exactly what it has been tested on (the fast
  tier makes this check too);
- in the long tier only, every accepted move, species, ability and item appears
  in some trace's teams. This is a check over the whole corpus, which a sample
  cannot make;
- `step` returns the right error for each kind of bad input.

## Debugging a divergence

1. Read the failure: it names the trace, the step, the first differing field
   and the draw index. For a packed trace, `trace-pack unpack FILE.trace` writes
   the v1 JSON to read with `jq`.
2. A range mismatch means the engine made a draw Showdown did not, or skipped
   one. A state mismatch with matching draws means the arithmetic or the
   bookkeeping differs.
3. Reduce it. Record a short scenario with explicit choices that shows the same
   difference.
4. Read the Showdown code path. To find which call made a draw, wrap the
   generator in a throwaway script and print a stack trace per draw.
5. Fix the engine. Never loosen the test: no skipped traces, no ignored fields,
   no tolerance on draw counts.

## Things Showdown does that are easy to get wrong

- **Draws happen where no effect is attached.** `eachEvent` speed-sorts the
  active Pokémon before dispatching, even to nothing. Exact speed ties cost a
  draw each time, for example at the `Update` event after every action and
  every hit.
- **`pokemon.speed` is a cache.** It is refreshed only by `updateSpeed()` at
  specific points. Stale or initial values can tie when real speeds differ.
- **A 100%-accurate move still draws for accuracy.** Only `accuracy: true`
  skips the draw.
- **Type immunity is checked before accuracy.** An immune target causes no
  draws at all.
- **Switches always precede moves.** Priority only orders actions of the same
  kind.
- **Gender is drawn** when neither the set nor the species fixes it.
