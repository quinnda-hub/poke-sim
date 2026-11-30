{-# LANGUAGE OverloadedStrings #-}
-- | The hand-written handler bodies of the abilities and items the engine supports (docs/handlers.md section
-- 3). The metadata (order, priority, subOrder) and the list of handlers come from the export
-- (@abilities.json@, @items.json@); only the bodies are written here, each from its Showdown source
-- (data/abilities.ts, data/items.ts).
--
-- An ability or item is supported only when it is in these tables and the export lists no handler without a
-- body here ('Engine.Dex').
--
-- A move's own handlers (slice 4a) are bodies in 'moveBodies', on the same terms: the move is an effect, and it is
-- supported only when every handler the export lists for it (other than its @condition.*@ handlers, which belong to
-- its field condition) has a body.
--
-- = Rule kinds
--
-- A body is a data rule only when the vocabulary expresses Showdown's handler exactly, and a rule kind or a
-- condition kind exists only when at least three effects on the usage whitelist (data/usage/gen9ou.json) need
-- it (docs/handlers.md section 3):
--
-- +------------------------------+------------------------------------------------------------------------+
-- | rule or condition            | whitelisted effects                                                    |
-- +==============================+========================================================================+
-- | @RChainModify n d@ (no cond) | hugepower (ModifyAtk 2), assaultvest (ModifySpD 3/2), lifeorb          |
-- |                              | (ModifyDamage 5324/4096)                                               |
-- | @CMoveType@                  | 12 type items (blackglasses, charcoal, dragonfang, magnet, metalcoat,  |
-- |                              | miracleseed, mysticwater, nevermeltice, silkscarf, silverpowder,       |
-- |                              | softsand, spelltag), blaze, overgrow, torrent                          |
-- | @CHolderHpAtMost@            | blaze, overgrow, torrent                                               |
-- +------------------------------+------------------------------------------------------------------------+
--
-- Everything else is a native handler: a move-category condition (wiseglasses is the only whitelisted user),
-- a super-effective condition (expertbelt), the base-power-at-most-60 check (technician), residual heal and
-- damage (leftovers, blacksludge), the status orbs (flameorb, toxicorb), contact damage (rockyhelmet), Life
-- Orb's recoil, and the Assault Vest's move disabling.
--
-- Tailwind's @onModifySpe@ is @RChainModify 2 1 []@, a rule with three whitelisted users now (hugepower,
-- purepower, tailwind). The weather-conditioned doubling @RChainModify 2 1 [CWeather ids]@ is the condition kind
-- @CWeather@, used by three whitelisted abilities (swiftswim, chlorophyll, sandrush; slushrush shares it). Reflect and Light Screen's damage halving, the duration callbacks and Trick Room's restart
-- are native: one or two users each.
--
-- The seeds share one body shape (@RUseItem [CTerrain ids]@: use the item when the terrain is one of these), and
-- three whitelisted seeds (grassyseed, psychicseed, mistyseed) meet the bar, so it is a rule. The Protosynthesis and
-- Quark Drive bodies (a best-stat check and a start that computes it) are shared by two abilities, under the bar:
-- natives. Booster Energy's and Unburden's bodies are used once each: natives.
--
-- The weather and terrain setters (drought, drizzle, sandstream, snowwarning, grassysurge, psychicsurge, mistysurge,
-- electricsurge) are natives. Eight whitelisted-or-free users would meet the bar for one rule kind ("set this field
-- condition"), but the ids of the field conditions are only known after the field table is built from the moves, so
-- the rule would need the table before the abilities; the natives are four lines each. Not adopted: a candidate for
-- folding when the abilities are next touched. The terrain base-power bodies are natives too: electric and psychic
-- share "move type and a grounded attacker" (two users), grassy has two branches in one handler, and misty tests
-- the defender.
--
-- The field conditions of slice 3a are all native, none of them reaches the bar: layers (spikes, toxicspikes) have
-- two whitelisted users, so there is no rule kind for them; each hazard's @onSwitchIn@ is a body of its own
-- (stealthrock: damage by Rock effectiveness; spikes: damage by layer; toxicspikes: poison or absorb; stickyweb: a
-- Speed drop), each used by one whitelisted condition; toxicdebris is the one ability that sets a side condition
-- on its attacker. Heavy-Duty Boots has no handler of its own: the hazard bodies read the item.
--
-- The moves' bodies (slice 4a) are all native. A move's @onBasePower@ is a modifier under a condition, but each
-- condition has one whitelisted user: facade (the user has a status other than sleep), psyblade (Electric Terrain),
-- expandingforce (Psychic Terrain and a grounded user) and ficklebeam (a draw), so none reaches the bar of three and no
-- rule kind is added (venoshock, barbbarrage and brine, which are not whitelisted, do not count). The accuracy and type
-- changes write to the move in use ('Engine.Dispatch.singleMoveEvent'), not to an event's modifier, which 'HandlerRule'
-- does not express. "Accuracy by weather" (thunder, hurricane, blizzard, bleakwindstorm) has four whitelisted users and
-- would meet the bar as a rule kind; it is not adopted, because the rule interpreter has no channel for a changed move, and
-- the four bodies are three lines each: a candidate for folding when that channel exists. A body shared by several moves is one native: the weight
-- bands (lowkick, grassknot), Stored Power's boost count (storedpower, powertrip), the rain accuracy (thunder, hurricane),
-- the halving (ruination, superfang), the poisoned-target doubling (venoshock, barbbarrage) and the Dynamax check of
-- onTryHit (lowkick, grassknot, heavyslam).
--
-- Slice 4c's bodies are native for the same reason: each of Rapid Spin and Mortal Spin (the hazard sweep), Ice Spinner,
-- Ceaseless Edge, Stone Axe, Defog, Tidy Up, Clear Smog, Court Change, Haze, Aurora Veil's @onTry@ and the screen breakers'
-- @onTryHit@ is one move's own handler or shared by two or three whitelisted moves, and none is "a modifier under a condition".
-- Aurora Veil's @onAnyModifyDamage@ joins Reflect's and Light Screen's: one more native, each used by one condition.
module Engine.Effects
  ( abilityBodies
  , itemBodies
  , fieldCondBodies
  , moveBodies
  , unnerveHandlers -- slice 10c
  ) where

import qualified Data.Text as T

import Engine.Event
import Engine.Rule (BoostStat (..))

-- | The bodies of an ability, or 'Nothing' when the engine does not implement it. The arguments resolve a type
-- name and a weather name to their ids.
abilityBodies :: (T.Text -> Maybe Int) -> (T.Text -> Maybe Int) -> T.Text -> Maybe [(Prefix, EventId, Body)]
abilityBodies ty wx name = case name of
  "noability" -> Just []
  -- slice 10z. dancer (data/abilities.ts 829): no handler, "implemented in runMove in scripts.js" (battle-actions.ts 374-401: ESCAPE HATCH, dancer's re-entrant runMove)
  "dancer" -> Just []
  -- data/abilities.ts blaze, overgrow, torrent, swarm: ModifyAtk and ModifySpA,
  -- `move.type === T && attacker.hp <= attacker.maxhp / 3` -> chainModify(1.5)
  "blaze" -> pinch "Fire"
  "overgrow" -> pinch "Grass"
  "torrent" -> pinch "Water"
  "swarm" -> pinch "Bug"
  -- hugepower, purepower: onModifyAtk -> chainModify(2)
  "hugepower" -> Just [(POwn, EvModifyAtk, BRule (RChainModify 2 1 []))]
  "purepower" -> Just [(POwn, EvModifyAtk, BRule (RChainModify 2 1 []))]
  -- data/abilities.ts swiftswim, chlorophyll, slushrush: onModifySpe, `weather` is one of ... -> chainModify(2);
  -- sandrush the same with `this.field.isWeather('sandstorm')`, and onImmunity (type 'sandstorm' -> false)
  "swiftswim" -> speed ["raindance", "primordialsea"]
  "chlorophyll" -> speed ["sunnyday", "desolateland"]
  "slushrush" -> speed ["hail", "snowscape"]
  "sandrush" -> (++ [(POwn, EvImmunity, BNative NSandRushImmunity)]) <$> speed ["sandstorm"]
  -- hydration: onResidual, a status under rain -> cureStatus
  "hydration" -> Just [(POwn, EvResidual, BNative NHydration)]
  -- drought, drizzle, sandstream, snowwarning: onStart sets the weather (Drought and Drizzle return for Groudon with a
  -- Red Orb and Kyogre with a Blue Orb: neither orb is a supported item)
  "drought" -> Just [(POwn, EvStart, BNative NDrought)]
  "drizzle" -> Just [(POwn, EvStart, BNative NDrizzle)]
  "sandstream" -> Just [(POwn, EvStart, BNative NSandStream)]
  "snowwarning" -> Just [(POwn, EvStart, BNative NSnowWarning)]
  -- grassysurge, psychicsurge, mistysurge, electricsurge: onStart sets the terrain
  "grassysurge" -> Just [(POwn, EvStart, BNative NGrassySurge)]
  "psychicsurge" -> Just [(POwn, EvStart, BNative NPsychicSurge)]
  "mistysurge" -> Just [(POwn, EvStart, BNative NMistySurge)]
  "electricsurge" -> Just [(POwn, EvStart, BNative NElectricSurge)]
  -- overcoat: onImmunity (sandstorm, hail, powder -> false), onTryHit (a powder move the target is not naturally immune
  -- to is blocked)
  "overcoat" -> Just [(POwn, EvImmunity, BNative NOvercoatImmunity), (POwn, EvTryHit, BNative NOvercoatTryHit)]
  -- leafguard: onSetStatus (any status, in sun), onTryAddVolatile (yawn, in sun)
  "leafguard" -> Just [(POwn, EvSetStatus, BNative NLeafGuardSetStatus), (POwn, EvTryAddVolatile, BNative NLeafGuardTryAddVolatile)]
  -- protosynthesis: onStart runs its onWeatherChange (priority -2 as the SwitchIn), which adds the volatile in sun and
  -- removes it otherwise unless it came from Booster Energy; onEnd deletes the volatile
  "protosynthesis" ->
    Just [ (POwn, EvStart, BNative NProtosynthesisStart), (POwn, EvWeatherChange, BNative NProtosynthesisWeatherChange)
         , (POwn, EvEnd, BNative NProtosynthesisEnd) ]
  -- quarkdrive: the same under Electric Terrain
  "quarkdrive" ->
    Just [ (POwn, EvStart, BNative NQuarkDriveStart), (POwn, EvTerrainChange, BNative NQuarkDriveTerrainChange)
         , (POwn, EvEnd, BNative NQuarkDriveEnd) ]
  -- unburden: onAfterUseItem adds the volatile, onTakeItem too, onEnd removes it
  "unburden" ->
    Just [ (POwn, EvAfterUseItem, BNative NUnburdenAfterUseItem), (POwn, EvTakeItem, BNative NUnburdenTakeItem)
         , (POwn, EvEnd, BNative NUnburdenEnd) ]
  -- toxicdebris: onDamagingHit, a Physical move sets Toxic Spikes on the attacker's side
  "toxicdebris" -> Just [(POwn, EvDamagingHit, BNative NToxicDebris)]
  -- embodyaspectteal: onStart (also its SwitchIn: the state is new at every switch-in, so it boosts again)
  "embodyaspectteal" -> Just [(POwn, EvStart, BNative NEmbodyAspectTeal)]
  -- slice 9a. embodyaspectwellspring, -cornerstone, -hearthflame: the same body for their own Tera forme and stat
  "embodyaspectwellspring" -> Just [(POwn, EvStart, BNative NEmbodyAspectWellspring)]
  "embodyaspectcornerstone" -> Just [(POwn, EvStart, BNative NEmbodyAspectCornerstone)]
  "embodyaspecthearthflame" -> Just [(POwn, EvStart, BNative NEmbodyAspectHearthflame)]
  -- disguise (data/abilities.ts 969-1011): onDamage (priority 1), onCriticalHit, onEffectiveness, onUpdate
  "disguise" ->
    Just [ (POwn, EvDamage, BNative NDisguiseDamage), (POwn, EvCriticalHit, BNative NDisguiseCriticalHit)
         , (POwn, EvEffectiveness, BNative NDisguiseEffectiveness), (POwn, EvUpdate, BNative NDisguiseUpdate) ]
  -- technician: onBasePower, basePower after the accumulated modifier <= 60 -> chainModify(1.5)
  "technician" -> Just [(POwn, EvBasePower, BNative NTechnician)]
  -- Slice 6c. regenerator (abilities.ts 3834): onSwitchOut heals baseMaxhp / 3 (Pokemon.heal); naturalcure (2812): onSwitchOut clears
  -- the status (its onCheckShow is log-only in singles and has no event point here: 'Engine.Dex.effectFor' skips it)
  "regenerator" -> Just [(POwn, EvSwitchOut, BNative NRegeneratorSwitchOut)]
  "naturalcure" -> Just [(POwn, EvSwitchOut, BNative NNaturalCureSwitchOut)]
  -- filter, solidrock, prismarmor: onSourceModifyDamage, `typeMod > 0` -> chainModify(0.75)
  "filter" -> Just [(PSource, EvModifyDamage, BNative NFilterLike)]
  "solidrock" -> Just [(PSource, EvModifyDamage, BNative NFilterLike)]
  "prismarmor" -> Just [(PSource, EvModifyDamage, BNative NFilterLike)]
  -- slice 8a
  "intimidate" -> Just [(POwn, EvStart, BNative NIntimidateStart)]
  "dauntlessshield" -> Just [(POwn, EvStart, BNative NDauntlessShieldStart)]
  "defiant" -> Just [(POwn, EvAfterEachBoost, BNative NDefiantAfterEachBoost)]
  "contrary" -> Just [(POwn, EvChangeBoost, BNative NContraryChangeBoost)]
  "clearbody" -> Just [(POwn, EvTryBoost, BNative NClearBodyTryBoost)]
  "guarddog" -> Just [(POwn, EvDragOut, BNative NGuardDogDragOut), (POwn, EvTryBoost, BNative NGuardDogTryBoost)]
  "innerfocus" -> Just [(POwn, EvTryAddVolatile, BNative NInnerFocusTryAddVolatile), (POwn, EvTryBoost, BNative NInnerFocusTryBoost)]
  "bigpecks" -> Just [(POwn, EvTryBoost, BNative NBigPecksTryBoost)]
  "mirrorarmor" -> Just [(POwn, EvTryBoost, BNative NMirrorArmorTryBoost)]
  "keeneye" -> Just [(POwn, EvModifyMove, BNative NKeenEyeModifyMove), (POwn, EvTryBoost, BNative NKeenEyeTryBoost)]
  "weakarmor" -> Just [(POwn, EvDamagingHit, BNative NWeakArmorDamagingHit)]
  "justified" -> Just [(POwn, EvDamagingHit, BNative NJustifiedDamagingHit)]
  "gooey" -> Just [(POwn, EvDamagingHit, BNative NGooeyDamagingHit)]
  "speedboost" -> Just [(POwn, EvResidual, BNative NSpeedBoostResidual)]
  -- slice 8b
  -- multiscale, heatproof, purifyingsalt, waterbubble, flashfire and unaware are @breakable@: the dispatcher's ability gate skips their
  -- handlers while the move in use ignores abilities (Mold Breaker and its kin: 8f's `ignoreAbility`). Slice 8g's set meets each with a Mold Breaker user.
  -- multiscale: onSourceModifyDamage, the holder at full HP -> chainModify(0.5)
  "multiscale" -> Just [(PSource, EvModifyDamage, BNative NMultiscale)]
  -- sharpness: onBasePower, `move.flags['slicing']` -> chainModify(1.5)
  "sharpness" -> Just [(POwn, EvBasePower, BNative NSharpness)]
  -- tintedlens: onModifyDamage, `typeMod < 0` -> chainModify(2); sniper: onModifyDamage, a critical hit -> chainModify(1.5)
  "tintedlens" -> Just [(POwn, EvModifyDamage, BNative NTintedLens)]
  "sniper" -> Just [(POwn, EvModifyDamage, BNative NSniper)]
  -- guts: onModifyAtk, any status -> chainModify(1.5) (the burn's halving is skipped in modifyDamage)
  "guts" -> Just [(POwn, EvModifyAtk, BNative NGuts)]
  -- transistor: onModifyAtk and onModifySpA, an Electric move -> chainModify([5325, 4096])
  "transistor" -> typeRule "Electric" 5325 4096 [POwn]
  -- heatproof: onSourceModifyAtk and onSourceModifySpA, a Fire move -> chainModify(0.5); onDamage halves burn damage
  "heatproof" -> (++ [(POwn, EvDamage, BNative NHeatproofDamage)]) <$> typeRule "Fire" 1 2 [PSource]
  -- purifyingsalt: onSetStatus (always false), onTryAddVolatile (yawn), onSourceModifyAtk and onSourceModifySpA, a Ghost move -> chainModify(0.5)
  "purifyingsalt" ->
    (++ [(POwn, EvSetStatus, BNative NPurifyingSaltSetStatus), (POwn, EvTryAddVolatile, BNative NPurifyingSaltTryAddVolatile)])
      <$> typeRule "Ghost" 1 2 [PSource]
  -- waterbubble: onModifyAtk and onModifySpA, a Water move -> chainModify(2); onSourceModifyAtk and onSourceModifySpA, a Fire move -> chainModify(0.5);
  -- onUpdate cures a burn; onSetStatus is false for a burn
  "waterbubble" -> do
    own <- typeRule "Water" 2 1 [POwn]
    src <- typeRule "Fire" 1 2 [PSource]
    Just (own ++ src ++ [(POwn, EvUpdate, BNative NWaterBubbleUpdate), (POwn, EvSetStatus, BNative NWaterBubbleSetStatus)])
  -- flashfire: onTryHit absorbs a Fire move and gives the holder the volatile (whose handlers are 'nativeBody' CFlashFire's); onEnd removes it
  "flashfire" -> Just [(POwn, EvTryHit, BNative NFlashFireTryHit), (POwn, EvEnd, BNative NFlashFireEnd)]
  -- supremeoverlord: onStart records the fallen count, onBasePower scales by it, onEnd only logs
  "supremeoverlord" ->
    Just [(POwn, EvStart, BNative NSupremeOverlordStart), (POwn, EvBasePower, BNative NSupremeOverlordPower), (POwn, EvEnd, BNative NSupremeOverlordEnd)]
  -- vesselofruin: onStart only logs; onAnyModifySpA lowers the special attack of every Pokemon but a Vessel of Ruin holder
  "vesselofruin" -> Just [(POwn, EvStart, BNative NLogOnly), (PAny, EvModifySpA, BNative NVesselOfRuinSpA)]
  -- unaware: onAnyModifyBoost
  "unaware" -> Just [(PAny, EvModifyBoost, BNative NUnawareModifyBoost)]
  -- slice 10f. noguard (abilities.ts 2971): onAnyInvulnerability (priority 1) and onAnyAccuracy; not `breakable`
  "noguard" -> Just [(PAny, EvInvulnerability, BNative NNoGuardInvulnerability), (PAny, EvAccuracy, BNative NNoGuardAccuracy)]
  -- slice 8c. The abilities that block a hit or guard against damage.
  -- All of them but Magic Guard and Poison Heal are `breakable` (Good as Gold, Water Absorb, Levitate, Sturdy, Sap Sipper, Soundproof,
  -- Bulletproof, Sweet Veil, Shell Armor): the dispatcher skips their handlers while 'Engine.Damage.suppressingAbility' holds, and Levitate's
  -- grounding reads it (Mold Breaker sets @ignoreAbility@). Slice 8g's set meets each with a Mold Breaker user, and a Magic Bounce reflection
  -- reaches Good as Gold the same way.
  -- goodasgold (abilities.ts 1631): onTryHit, a Status move from another Pokemon -> null
  "goodasgold" -> Just [(POwn, EvTryHit, BNative NGoodAsGoldTryHit)]
  -- waterabsorb (5365): onTryHit, a Water move from another Pokemon -> heal baseMaxhp / 4, null
  "waterabsorb" -> Just [(POwn, EvTryHit, BNative NWaterAbsorbTryHit)]
  -- levitate (2312): no handler; airborneness is Pokemon#isGrounded ('Engine.Damage.isGrounded')
  "levitate" -> Just []
  -- sturdy (4674): onTryHit blocks an OHKO move (none is accepted), onDamage (priority -30) leaves 1 HP from full HP
  "sturdy" -> Just [(POwn, EvTryHit, BNative NSturdyTryHit), (POwn, EvDamage, BNative NSturdyDamage)]
  -- magicguard (2466): onDamage cancels every damage that is not a Move's
  "magicguard" -> Just [(POwn, EvDamage, BNative NMagicGuardDamage)]
  -- poisonheal (3332): onDamage (priority 1), psn and tox damage heals baseMaxhp / 8 instead
  "poisonheal" -> Just [(POwn, EvDamage, BNative NPoisonHealDamage)]
  -- sapsipper (4024): onTryHit (priority 1), a Grass move from another Pokemon -> +1 Attack, null; onAllyTryHitSide for an ally
  "sapsipper" -> Just [(POwn, EvTryHit, BNative NSapSipperTryHit), (PAlly, EvTryHitSide, BNative NSapSipperAllyTryHitSide)]
  -- soundproof (4437): onTryHit, a sound move from another Pokemon -> null; onAllyTryHitSide only logs
  "soundproof" -> Just [(POwn, EvTryHit, BNative NSoundproofTryHit), (PAlly, EvTryHitSide, BNative NSoundproofAllyTryHitSide)]
  -- bulletproof (480): onTryHit, a bullet move -> null
  "bulletproof" -> Just [(POwn, EvTryHit, BNative NBulletproofTryHit)]
  -- sweetveil (4788): onAllySetStatus (slp), onAllyTryAddVolatile (yawn)
  "sweetveil" -> Just [(PAlly, EvSetStatus, BNative NSweetVeilSetStatus), (PAlly, EvTryAddVolatile, BNative NSweetVeilTryAddVolatile)]
  -- slice 9j. insomnia (data/abilities.ts 2169-2192): onUpdate cures sleep, onSetStatus refuses it, onTryAddVolatile refuses yawn. Worry Seed and Skill Swap hand it out.
  "insomnia" -> Just [(POwn, EvUpdate, BNative NInsomniaUpdate), (POwn, EvSetStatus, BNative NInsomniaSetStatus), (POwn, EvTryAddVolatile, BNative NInsomniaTryAddVolatile)]
  -- shellarmor (4223): `onCriticalHit: false`, a constant handler
  "shellarmor" -> Just [(POwn, EvCriticalHit, BConst (RBool False))]
  -- slice 8d (data/abilities.ts)
  -- flamebody, static: onDamagingHit, a contact move and randomChance(3, 10) -> source.trySetStatus('brn' / 'par', target)
  "flamebody" -> Just [(POwn, EvDamagingHit, BNative NFlameBodyDamagingHit)]
  "static" -> Just [(POwn, EvDamagingHit, BNative NStaticDamagingHit)]
  -- roughskin: onDamagingHit (order 1), a contact move damages the source by baseMaxhp / 8
  "roughskin" -> Just [(POwn, EvDamagingHit, BNative NRoughSkinDamagingHit)]
  -- toxicchain: onSourceDamagingHit, randomChance(3, 10) -> target.trySetStatus('tox', source)
  "toxicchain" -> Just [(PSource, EvDamagingHit, BNative NToxicChainDamagingHit)]
  -- baddreams: onResidual (order 28, subOrder 2)
  "baddreams" -> Just [(POwn, EvResidual, BNative NBadDreamsResidual)]
  -- synchronize: onAfterSetStatus
  "synchronize" -> Just [(POwn, EvAfterSetStatus, BNative NSynchronizeAfterSetStatus)]
  -- magician: onAfterMoveSecondarySelf; pickpocket: onAfterMoveSecondary
  "magician" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NMagicianAfterMoveSecondarySelf)]
  "pickpocket" -> Just [(POwn, EvAfterMoveSecondary, BNative NPickpocketAfterMoveSecondary)]
  -- berserk: onDamage, onAfterMoveSecondary, onTryEatItem
  -- (slice 9h: onTryEatItem is live now that Sitrus Berry exists)
  "berserk" ->
    Just [ (POwn, EvDamage, BNative NBerserkDamage), (POwn, EvAfterMoveSecondary, BNative NBerserkAfterMoveSecondary)
         , (POwn, EvTryEatItem, BNative NBerserkTryEatItem) ]
  -- moxie: onSourceAfterFaint
  "moxie" -> Just [(PSource, EvAfterFaint, BNative (NAfterFaintBoost BAtk Nothing))]
  -- shielddust: onModifySecondaries
  "shielddust" -> Just [(POwn, EvModifySecondaries, BNative NShieldDustModifySecondaries)]
  -- slice 8e (the move pipeline). pressure (abilities.ts 3438): onStart logs, onDeductPP returns 1 against a foe; prankster (3426):
  -- onModifyPriority; libero (2319) and protean (3498): onPrepareHit; liquidvoice (2417): onModifyType (priority -1, from the export);
  -- infiltrator (2132): onModifyMove
  "pressure" -> Just [(POwn, EvStart, BNative NLogOnly), (POwn, EvDeductPP, BNative NPressureDeductPP)]
  "prankster" -> Just [(POwn, EvModifyPriority, BNative NPranksterModifyPriority)]
  "libero" -> Just [(POwn, EvPrepareHit, BNative NLiberoPrepareHit)]
  "protean" -> Just [(POwn, EvPrepareHit, BNative NLiberoPrepareHit)]
  "liquidvoice" -> Just [(POwn, EvModifyType, BNative NLiquidVoiceModifyType)]
  "infiltrator" -> Just [(POwn, EvModifyMove, BNative NInfiltratorModifyMove)]
  -- slice 8f. moldbreaker (abilities.ts 2690): onStart logs (as the SwitchIn), onModifyMove sets move.ignoreAbility
  "moldbreaker" -> Just [(POwn, EvStart, BNative NLogOnly), (POwn, EvModifyMove, BNative NMoldBreakerModifyMove)]
  -- neutralizinggas (2906): onSwitchIn (priority 2) and onEnd; the suppression itself is Pokemon#ignoringAbility
  "neutralizinggas" -> Just [(POwn, EvSwitchIn, BNative NNeutralizingGasSwitchIn), (POwn, EvEnd, BNative NNeutralizingGasEnd)]
  -- slice 10h. trace (abilities.ts 5120): onStart (it is also the SwitchIn), onUpdate. lingeringaroma (2388): onDamagingHit. receiver (3788), powerofalchemy (3401):
  -- onAllyFaint, which singles never collects ('Engine.Dex.effectFor' filters it by name), so the ability has no handler
  "trace" -> Just [(POwn, EvStart, BNative NTraceStart), (POwn, EvUpdate, BNative NTraceUpdate)]
  "lingeringaroma" -> Just [(POwn, EvDamagingHit, BNative NLingeringAromaDamagingHit)]
  "receiver" -> Just []
  "powerofalchemy" -> Just []
  -- magicbounce (2438): onTryHit (priority 1) and onAllyTryHitSide reflect a reflectable move (ESCAPE HATCH)
  "magicbounce" -> Just [(POwn, EvTryHit, BNative NMagicBounce), (PAlly, EvTryHitSide, BNative NMagicBounce)]
  -- slice 9b. cutecharm (799): onDamagingHit attracts a contact attacker on a 3 in 10 draw; poisonpuppeteer (3358): onAnyAfterSetStatus
  "cutecharm" -> Just [(POwn, EvDamagingHit, BNative NCuteCharmDamagingHit)]
  "poisonpuppeteer" -> Just [(PAny, EvAfterSetStatus, BNative NPoisonPuppeteerAfterSetStatus)]
  -- slice 10a. The modifier abilities (data/abilities.ts; the priorities and the breakable flag come from the export).
  -- Mold Breaker (and Teravolt, Turboblaze, Mycelium Might) against each new breakable ability here (the `breaker` kind of the 10z set meets each of them: its tally counts them) (Armor Tail, Battle Armor, Dazzling, Fluffy, Fur Coat, Grass Pelt,
  -- Heavy Metal, Hyper Cutter, Ice Scales, Illuminate, Light Metal, Marvel Scale, Punk Rock, Sand Veil, Simple, Snow Cloak, Storm Drain, Suction Cups, Tangled Feet, Telepathy,
  -- Thermal Exchange, Thick Fat, Vital Spirit, Volt Absorb, Water Veil, Well-Baked Body, White Smoke, Wonder Skin): the dispatcher's gate is the one every earlier slice used, and the
  -- set's Teravolt, Turboblaze and Mycelium Might scripts meet some of them; the combined set meets the rest.
  -- (Queenly Majesty is Armor Tail's body ('NPriorityBlockTryMove'); Lightning Rod and Motor Drive are Storm Drain's and Volt Absorb's family ('NAbsorbTryHit').)
  -- (Utility Umbrella changes `effectiveWeather()` for Solar Power and Orichalcum Pulse (read per Pokemon through 'effectiveWeatherOf'); Float Stone is Light Metal's body.)
  -- (Gluttony in Custap Berry's threshold: 'NCustapFractionalPriority' reads it.)
  -- (Heal Pulse reads `hasAbility('megalauncher')` (moves.ts 8416); Gear Up and Magnetic Flux read Plus and Minus by name (moves.ts 6496, 10844): all accepted.)
  -- no handler, no `sim/` test of the id (fleeing is wild-only): honeygather (1869), runaway (3951)
  "honeygather" -> Just []
  "runaway" -> Just []
  -- battlearmor (355): `onCriticalHit: false`, a constant handler (Shell Armor's)
  "battlearmor" -> Just [(POwn, EvCriticalHit, BConst (RBool False))]
  -- dragonsmaw (1058), rockypayload (3919): onModifyAtk and onModifySpA, `move.type === T` -> chainModify(1.5)
  "dragonsmaw" -> typeRule "Dragon" 3 2 [POwn]
  "rockypayload" -> typeRule "Rock" 3 2 [POwn]
  -- furcoat (1579): onModifyDef -> chainModify(2); grasspelt (1698): `field.isTerrain('grassyterrain')` -> 1.5
  "furcoat" -> Just [(POwn, EvModifyDef, BRule (RChainModify 2 1 []))]
  "grasspelt" -> do
    t <- wx "grassyterrain"
    Just [(POwn, EvModifyDef, BRule (RChainModify 3 2 [CTerrain [t]]))]
  -- surgesurfer (4757): onModifySpe, Electric Terrain -> chainModify(2)
  "surgesurfer" -> do
    t <- wx "electricterrain"
    Just [(POwn, EvModifySpe, BRule (RChainModify 2 1 [CTerrain [t]]))]
  -- hadronengine (1783): onStart sets Electric Terrain (Electric Surge's body), onModifySpA, Electric Terrain -> chainModify([5461, 4096])
  "hadronengine" -> do
    t <- wx "electricterrain"
    Just [(POwn, EvStart, BNative NElectricSurge), (POwn, EvModifySpA, BRule (RChainModify 5461 4096 [CTerrain [t]]))]
  -- orichalcumpulse (3089): onStart sets the sun (Drought's body), onModifyAtk, `pokemon.effectiveWeather()` sun or Desolate Land -> chainModify([5461, 4096])
  "orichalcumpulse" -> do
    ws <- traverse wx ["sunnyday", "desolateland"]
    Just [(POwn, EvStart, BNative NDrought), (POwn, EvModifyAtk, BRule (RChainModify 5461 4096 [CWeather ws]))]
  -- solarpower (4397): onModifySpA, sun or Desolate Land -> chainModify(1.5); onWeather damages a quarter... an eighth of the HP in it
  "solarpower" -> do
    ws <- traverse wx ["sunnyday", "desolateland"]
    Just [(POwn, EvModifySpA, BRule (RChainModify 3 2 [CWeather ws])), (POwn, EvWeather, BNative NSolarPowerWeather)]
  -- steelyspirit (4590): onAllyBasePower, a Steel move -> chainModify(1.5); it fires for the holder's own moves (alliesAndSelf)
  "steelyspirit" -> do
    i <- ty "Steel"
    Just [(PAlly, EvBasePower, BRule (RChainModify 3 2 [CMoveType i]))]
  "adaptability" -> Just [(POwn, EvModifySTAB, BNative NAdaptabilityModifySTAB)]
  "analytic" -> Just [(POwn, EvBasePower, BNative NAnalyticBasePower)]
  -- armortail, dazzling: onFoeTryMove (queenlymajesty, slice 10d, is the same body)
  "armortail" -> Just [(PFoe, EvTryMove, BNative NPriorityBlockTryMove)]
  "dazzling" -> Just [(PFoe, EvTryMove, BNative NPriorityBlockTryMove)]
  -- the Ruin abilities: onStart only logs (after a `suppressingAbility` test), onAnyModifyX lowers the stat of the Pokemon that is not a holder
  "beadsofruin" -> Just [(POwn, EvStart, BNative NLogOnly), (PAny, EvModifySpD, BNative (NRuinModify RuinSpD))]
  "swordofruin" -> Just [(POwn, EvStart, BNative NLogOnly), (PAny, EvModifyDef, BNative (NRuinModify RuinDef))]
  "tabletsofruin" -> Just [(POwn, EvStart, BNative NLogOnly), (PAny, EvModifyAtk, BNative (NRuinModify RuinAtk))]
  -- singles no-ops (see 'NSinglesNoOp' for each Showdown line)
  "commander" -> Just [(POwn, EvStart, BNative NSinglesNoOp), (POwn, EvUpdate, BNative NSinglesNoOp), (PAny, EvSwitchIn, BNative NSinglesNoOp)]
  "minus" -> Just [(POwn, EvModifySpA, BNative NSinglesNoOp)]
  "plus" -> Just [(POwn, EvModifySpA, BNative NSinglesNoOp)]
  "powerspot" -> Just [(PAlly, EvBasePower, BNative NPowerSpotBasePower)]
  "propellertail" -> Just [(POwn, EvModifyMove, BNative NSinglesNoOp)]
  "stalwart" -> Just [(POwn, EvModifyMove, BNative NSinglesNoOp)]
  "symbiosis" -> Just [(PAlly, EvAfterUseItem, BNative NSinglesNoOp)]
  "telepathy" -> Just [(POwn, EvTryHit, BNative NSinglesNoOp)]
  -- accuracy: compoundeyes (666) and hustle (1909) onSourceModifyAccuracy; sandveil (4007), snowcloak (4371), tangledfeet (4892), wonderskin (5575) onModifyAccuracy
  "compoundeyes" -> Just [(PSource, EvModifyAccuracy, BNative (NAccuracyModify AccCompoundEyes))]
  "hustle" -> Just [(POwn, EvModifyAtk, BNative NHustleModifyAtk), (PSource, EvModifyAccuracy, BNative (NAccuracyModify AccHustle))]
  "sandveil" -> Just [(POwn, EvImmunity, BNative NSandRushImmunity), (POwn, EvModifyAccuracy, BNative (NAccuracyModify AccSandVeil))]
  "snowcloak" -> Just [(POwn, EvImmunity, BNative NSnowCloakImmunity), (POwn, EvModifyAccuracy, BNative (NAccuracyModify AccSnowCloak))]
  "tangledfeet" -> Just [(POwn, EvModifyAccuracy, BNative (NAccuracyModify AccTangledFeet))]
  "wonderskin" -> Just [(POwn, EvModifyAccuracy, BNative (NAccuracyModify AccWonderSkin))]
  -- base power
  "flareboost" -> Just [(POwn, EvBasePower, BNative NFlareBoostBasePower)]
  "toxicboost" -> Just [(POwn, EvBasePower, BNative NToxicBoostBasePower)]
  "ironfist" -> Just [(POwn, EvBasePower, BNative (NFlagBasePower PFIronFist))]
  "megalauncher" -> Just [(POwn, EvBasePower, BNative (NFlagBasePower PFMegaLauncher))]
  "toughclaws" -> Just [(POwn, EvBasePower, BNative (NFlagBasePower PFToughClaws))]
  "punkrock" -> Just [(POwn, EvBasePower, BNative (NFlagBasePower PFPunkRock)), (PSource, EvModifyDamage, BNative (NSourceDamage SDPunkRock))]
  "reckless" -> Just [(POwn, EvBasePower, BNative NRecklessBasePower)]
  "rivalry" -> Just [(POwn, EvBasePower, BNative NRivalryBasePower)]
  "sandforce" -> Just [(POwn, EvBasePower, BNative NSandForceBasePower), (POwn, EvImmunity, BNative NSandRushImmunity)]
  -- onSourceModifyDamage: fluffy (1459), icescales (2027), shadowshield (4145: full HP, Multiscale's body, not breakable)
  "fluffy" -> Just [(PSource, EvModifyDamage, BNative (NSourceDamage SDFluffy))]
  "icescales" -> Just [(PSource, EvModifyDamage, BNative (NSourceDamage SDIceScales))]
  "shadowshield" -> Just [(PSource, EvModifyDamage, BNative NMultiscale)]
  -- stats
  "marvelscale" -> Just [(POwn, EvModifyDef, BNative NMarvelScaleModifyDef)]
  "quickfeet" -> Just [(POwn, EvModifySpe, BNative NQuickFeetModifySpe)]
  "stakeout" -> Just [(POwn, EvModifyAtk, BNative NStakeoutModifyAtk), (POwn, EvModifySpA, BNative NStakeoutModifyAtk)]
  "thickfat" -> Just [(PSource, EvModifyAtk, BNative NThickFatModify), (PSource, EvModifySpA, BNative NThickFatModify)]
  -- priority
  "galewings" -> Just [(POwn, EvModifyPriority, BNative NGaleWingsModifyPriority)]
  "triage" -> Just [(POwn, EvModifyPriority, BNative NTriageModifyPriority)]
  "myceliummight" -> Just [(POwn, EvFractionalPriority, BNative NMyceliumMightFractionalPriority), (POwn, EvModifyMove, BNative NMyceliumMightModifyMove)]
  "quickdraw" -> Just [(POwn, EvFractionalPriority, BNative NQuickDrawFractionalPriority)]
  -- critical hits: merciless (2573), superluck (4704: critRatio + 1, Scope Lens's body)
  "merciless" -> Just [(POwn, EvModifyCritRatio, BNative NMercilessModifyCritRatio)]
  "superluck" -> Just [(POwn, EvModifyCritRatio, BNative NScopeLens)]
  -- boosts: simple (4285), hypercutter (1941), illuminate (2038: Keen Eye's pair), whitesmoke (5475: Clear Body's)
  "simple" -> Just [(POwn, EvChangeBoost, BNative NSimpleChangeBoost)]
  "hypercutter" -> Just [(POwn, EvTryBoost, BNative NHyperCutterTryBoost)]
  "illuminate" -> Just [(POwn, EvModifyMove, BNative NKeenEyeModifyMove), (POwn, EvTryBoost, BNative NKeenEyeTryBoost)]
  "whitesmoke" -> Just [(POwn, EvTryBoost, BNative NClearBodyTryBoost)]
  -- suctioncups (4693): onDragOut -> null (Guard Dog's)
  "suctioncups" -> Just [(POwn, EvDragOut, BNative NGuardDogDragOut)]
  -- status guards: vitalspirit (5317: Insomnia's three), waterveil (5431) and thermalexchange (4992: Water Bubble's pair for a burn, and a Fire hit raises Attack)
  "vitalspirit" -> Just [(POwn, EvUpdate, BNative NInsomniaUpdate), (POwn, EvSetStatus, BNative NInsomniaSetStatus), (POwn, EvTryAddVolatile, BNative NInsomniaTryAddVolatile)]
  "waterveil" -> Just [(POwn, EvUpdate, BNative NWaterBubbleUpdate), (POwn, EvSetStatus, BNative NWaterBubbleSetStatus)]
  "thermalexchange" ->
    Just [ (POwn, EvDamagingHit, BNative (NHitBoostDamagingHit HBThermalExchange)), (POwn, EvUpdate, BNative NWaterBubbleUpdate)
         , (POwn, EvSetStatus, BNative NWaterBubbleSetStatus) ]
  -- onDamagingHit: stamina (4515), watercompaction (5420), steamengine (4559), tanglinghair (4906: Gooey's body), seedsower (4120)
  "stamina" -> Just [(POwn, EvDamagingHit, BNative (NHitBoostDamagingHit HBStamina))]
  "watercompaction" -> Just [(POwn, EvDamagingHit, BNative (NHitBoostDamagingHit HBWaterCompaction))]
  "steamengine" -> Just [(POwn, EvDamagingHit, BNative (NHitBoostDamagingHit HBSteamEngine))]
  "tanglinghair" -> Just [(POwn, EvDamagingHit, BNative NGooeyDamagingHit)]
  "seedsower" -> Just [(POwn, EvDamagingHit, BNative NSeedSowerDamagingHit)]
  -- onTryHit absorbs: voltabsorb (5342), stormdrain (4637; its onAnyRedirectTarget is dropped by name in 'Engine.Dex.effectFor'), wellbakedbody (5461)
  "voltabsorb" -> Just [(POwn, EvTryHit, BNative (NAbsorbTryHit AbsVoltAbsorb))]
  "stormdrain" -> Just [(POwn, EvTryHit, BNative (NAbsorbTryHit AbsStormDrain))]
  "wellbakedbody" -> Just [(POwn, EvTryHit, BNative (NAbsorbTryHit AbsWellBakedBody))]
  -- teravolt (4980), turboblaze (5204): onStart logs, onModifyMove sets ignoreAbility (Mold Breaker's)
  "teravolt" -> Just [(POwn, EvStart, BNative NLogOnly), (POwn, EvModifyMove, BNative NMoldBreakerModifyMove)]
  "turboblaze" -> Just [(POwn, EvStart, BNative NLogOnly), (POwn, EvModifyMove, BNative NMoldBreakerModifyMove)]
  "longreach" -> Just [(POwn, EvModifyMove, BNative NLongReachModifyMove)]
  -- weight: heavymetal (1859), lightmetal (2335)
  "heavymetal" -> Just [(POwn, EvModifyWeight, BNative NHeavyMetalWeight)]
  "lightmetal" -> Just [(POwn, EvModifyWeight, BNative NLightMetalWeight)]
  -- slice 10b. multitype (abilities.ts 2773-2779): no handler ("implemented in statuses.js"); its effect is the @arceus@ species condition's @onType@ (conditions.ts 856-870),
  -- which 'Engine.Damage.monTypesPreTera' runs as the Type event's species listener
  "multitype" -> Just []
  -- slice 10c. gluttony (abilities.ts 1619): onStart and onDamage set `abilityState.gluttony`, which the pinch berries read
  "gluttony" -> Just [(POwn, EvStart, BNative NGluttonyStart), (POwn, EvDamage, BNative NGluttonyDamage)]
  -- ripen (3843): onTryHeal and onChangeBoost double a berry's, onSourceModifyDamage (priority -1) halves again after a resist berry, onTryEatItem
  -- (priority -1) only logs, onEatItem records a resist berry
  "ripen" ->
    Just [ (POwn, EvTryHeal, BNative NRipenTryHeal), (POwn, EvChangeBoost, BNative NRipenChangeBoost)
         , (PSource, EvModifyDamage, BNative NRipenSourceModifyDamage), (POwn, EvTryEatItem, BNative NActivateOwn)
         , (POwn, EvEatItem, BNative NRipenEatItem) ]
  -- cheekpouch (492): onEatItem; cudchew (742): onEatItem and onResidual (order 28, subOrder 2); harvest (1801): onResidual (order 28, subOrder 2)
  "cheekpouch" -> Just [(POwn, EvEatItem, BNative NCheekPouchEatItem)]
  "cudchew" -> Just [(POwn, EvEatItem, BNative NCudChewEatItem), (POwn, EvResidual, BNative NCudChewResidual)]
  "harvest" -> Just [(POwn, EvResidual, BNative NHarvestResidual)]
  -- unnerve (5260): see 'unnerveHandlers'
  "unnerve" -> Just unnerveHandlers
  -- angershell (143): berserk's three handlers (the natives read the ability: 'Engine.Dispatch' NBerserkAfterMoveSecondary)
  "angershell" ->
    Just [ (POwn, EvDamage, BNative NBerserkDamage), (POwn, EvAfterMoveSecondary, BNative NBerserkAfterMoveSecondary)
         , (POwn, EvTryEatItem, BNative NBerserkTryEatItem) ]
  -- The doubles-only handlers still run in singles and enter the speed sort (battle.ts 795-801), so they are real bodies that do nothing there:
  -- battery (342) `onAllyBasePower`: collected for the attacker's allies and itself (`alliesAndSelf`), and `attacker !== this.effectState.target`
  -- fails for the holder (it holds for the active Pokemon of a benched attacker's side: the hit of a Future Sight whose user has left, 'NBatteryBasePower'); friendguard (1534) `onAnyModifyDamage`: `target !== holder && target.isAlly(holder)` needs a second ally;
  -- healer (1818) `onResidual` (order 5, subOrder 3): `adjacentAllies()` is empty, so `randomChance(3, 10)` is never drawn
  "battery" -> Just [(PAlly, EvBasePower, BNative NBatteryBasePower)]
  "friendguard" -> Just [(PAny, EvModifyDamage, BNative NLogOnly)]
  "healer" -> Just [(POwn, EvResidual, BNative NLogOnly)]
  -- slice 10d (data/abilities.ts). Status and volatile guards, on-hit reactions, absorbs and residual abilities.
  -- aftermath (78): onDamagingHit (order 1); damp (811): onAnyTryMove and onAnyDamage
  "aftermath" -> Just [(POwn, EvDamagingHit, BNative NAftermathDamagingHit)]
  "damp" -> Just [(PAny, EvTryMove, BNative NDampTryMove), (PAny, EvDamage, BNative NDampDamage)]
  -- aromaveil (234): onAllyTryAddVolatile; comatose (588): onStart logs, onSetStatus is false; corrosion (691) and earlybird (1126) have no
  -- handler (pokemon.ts setStatus 1732 and conditions.ts slp 67-70 read them)
  "aromaveil" -> Just [(PAlly, EvTryAddVolatile, BNative NAromaVeilTryAddVolatile)]
  "comatose" -> Just [(POwn, EvStart, BNative NLogOnly), (POwn, EvSetStatus, BNative NComatoseSetStatus)]
  "corrosion" -> Just []
  "earlybird" -> Just []
  -- cursedbody (784), effectspore (1161), electromorphosis (1188), poisonpoint (3345), rattled (3772), sandspit (3989): onDamagingHit;
  -- poisontouch (3371): onSourceDamagingHit
  "cursedbody" -> Just [(POwn, EvDamagingHit, BNative NCursedBodyDamagingHit)]
  "effectspore" -> Just [(POwn, EvDamagingHit, BNative NEffectSporeDamagingHit)]
  "electromorphosis" -> Just [(POwn, EvDamagingHit, BNative NElectromorphosisDamagingHit)]
  "poisonpoint" -> Just [(POwn, EvDamagingHit, BNative NPoisonPointDamagingHit)]
  "poisontouch" -> Just [(PSource, EvDamagingHit, BNative NPoisonTouchDamagingHit)]
  "rattled" -> Just [(POwn, EvDamagingHit, BNative NRattledDamagingHit), (POwn, EvAfterBoost, BNative NRattledAfterBoost)]
  "sandspit" -> Just [(POwn, EvDamagingHit, BNative NSandSpitDamagingHit)]
  -- eartheater (1133), lightningrod (2344), motordrive (2736): onTryHit (lightningrod's onAnyRedirectTarget never runs in singles: 'Engine.Dex.effectFor')
  "eartheater" -> Just [(POwn, EvTryHit, BNative NEarthEaterTryHit)]
  "lightningrod" -> Just [(POwn, EvTryHit, BNative NLightningRodTryHit)]
  "motordrive" -> Just [(POwn, EvTryHit, BNative NMotorDriveTryHit)]
  -- hospitality (1875): onStart heals the adjacent allies, none in singles (the body logs only, and still enters the SwitchIn sort at priority -2)
  "hospitality" -> Just [(POwn, EvStart, BNative NLogOnly)]
  -- icebody (1956), raindish (3760): onWeather; icebody's onImmunity refuses hail
  "icebody" -> Just [(POwn, EvWeather, BNative NIceBodyWeather), (POwn, EvImmunity, BNative NIceBodyImmunity)]
  "raindish" -> Just [(POwn, EvWeather, BNative NRainDishWeather)]
  -- immunity (2097), limber (2369), magmaarmor (2502): onUpdate cures the status, onSetStatus (or onImmunity) refuses it
  "immunity" -> Just [(POwn, EvUpdate, BNative NImmunityUpdate), (POwn, EvSetStatus, BNative NImmunitySetStatus)]
  "limber" -> Just [(POwn, EvUpdate, BNative NLimberUpdate), (POwn, EvSetStatus, BNative NLimberSetStatus)]
  "magmaarmor" -> Just [(POwn, EvUpdate, BNative NMagmaArmorUpdate), (POwn, EvImmunity, BNative NMagmaArmorImmunity)]
  -- oblivious (3009), owntempo (3145): onUpdate, onImmunity or onTryAddVolatile, onTryHit or onHit, and onTryBoost (Intimidate: Inner Focus's body)
  "oblivious" ->
    Just [ (POwn, EvUpdate, BNative NObliviousUpdate), (POwn, EvImmunity, BNative NObliviousImmunity), (POwn, EvTryHit, BNative NObliviousTryHit)
         , (POwn, EvTryBoost, BNative NInnerFocusTryBoost) ]
  "owntempo" ->
    Just [ (POwn, EvUpdate, BNative NOwnTempoUpdate), (POwn, EvTryAddVolatile, BNative NOwnTempoTryAddVolatile), (POwn, EvHit, BNative NLogOnly)
         , (POwn, EvTryBoost, BNative NInnerFocusTryBoost) ]
  -- liquidooze (2403): onSourceTryHeal
  "liquidooze" -> Just [(PSource, EvTryHeal, BNative NLiquidOozeTryHeal)]
  -- moody (2702), pickup (3263): onResidual (order 28, subOrder 2)
  "moody" -> Just [(POwn, EvResidual, BNative NMoodyResidual)]
  "pickup" -> Just [(POwn, EvResidual, BNative NPickupResidual)]
  -- opportunist (3042): Mirror Herb's shape on the ability's state ('NMirrorHerbFoeAfterBoost' and 'NMirrorHerbEnd' are its first and last handlers);
  -- onAnyAfterMega never fires in Gen 9 and is dropped by 'Engine.Dex.effectFor'
  "opportunist" ->
    Just [ (PFoe, EvAfterBoost, BNative NMirrorHerbFoeAfterBoost), (PAny, EvSwitchIn, BNative NOpportunistTrigger)
         , (PAny, EvAfterMove, BNative NOpportunistTrigger), (PAny, EvAfterTerastallization, BNative NOpportunistTrigger)
         , (POwn, EvResidual, BNative NOpportunistTrigger), (POwn, EvEnd, BNative NMirrorHerbEnd) ]
  -- queenlymajesty (3717): onFoeTryMove, armortail's and dazzling's body (slice 10a)
  "queenlymajesty" -> Just [(PFoe, EvTryMove, BNative NPriorityBlockTryMove)]
  -- rockhead (3907): onDamage
  "rockhead" -> Just [(POwn, EvDamage, BNative NRockHeadDamage)]
  -- slice 10e (data/abilities.ts). The move edits: serenegrace (4129) onModifyMove (priority -2); sheerforce (4203) onModifyMove and onBasePower (priority 21);
  -- skilllink (4298) onModifyMove; stench (4603) onModifyMove (priority -1, King's Rock's and Razor Fang's body too); strongjaw (4662) onBasePower (priority 19);
  -- unseenfist (5278) onModifyMove; scrappy (4080) onModifyMove (priority -5) and onTryBoost (Inner Focus's body); mindseye (2620) onTryBoost (Keen Eye's body) and
  -- onModifyMove (priority -5)
  "serenegrace" -> Just [(POwn, EvModifyMove, BNative NSereneGraceModifyMove)]
  "sheerforce" -> Just [(POwn, EvModifyMove, BNative NSheerForceModifyMove), (POwn, EvBasePower, BNative NSheerForceBasePower)]
  "skilllink" -> Just [(POwn, EvModifyMove, BNative NSkillLinkModifyMove)]
  "stench" -> Just [(POwn, EvModifyMove, BNative NFlinchModifyMove)]
  "strongjaw" -> Just [(POwn, EvBasePower, BNative NStrongJawBasePower)]
  "unseenfist" -> Just [(POwn, EvModifyMove, BNative NUnseenFistModifyMove)]
  "scrappy" -> Just [(POwn, EvModifyMove, BNative NScrappyModifyMove), (POwn, EvTryBoost, BNative NInnerFocusTryBoost)]
  "mindseye" -> Just [(POwn, EvTryBoost, BNative NKeenEyeTryBoost), (POwn, EvModifyMove, BNative NMindsEyeModifyMove)]
  -- galvanize (1598) and pixilate (3297): onModifyType (priority -1) and onBasePower (priority 23), one body each for the two
  "galvanize" -> Just [(POwn, EvModifyType, BNative NTypeChangerModifyType), (POwn, EvBasePower, BNative NTypeChangerBasePower)]
  "pixilate" -> Just [(POwn, EvModifyType, BNative NTypeChangerModifyType), (POwn, EvBasePower, BNative NTypeChangerBasePower)]
  -- slice 10g (data/abilities.ts, the line is the ability's)
  -- airlock (76), cloudnine (543): onSwitchIn, onStart and onEnd; the suppression itself is Field#suppressingWeather
  "airlock" -> weatherSuppressor
  "cloudnine" -> weatherSuppressor
  -- klutz (2279): onStart (the SwitchIn, priority 1 from the export); the suppression itself is Pokemon#ignoringItem
  "klutz" -> Just [(POwn, EvStart, BNative NKlutzStart)]
  -- dryskin (1098): onTryHit is waterabsorb's, onSourceBasePower (priority 17) chainModify(1.25) against a Fire move, onWeather
  "dryskin" -> do
    i <- ty "Fire"
    Just [ (POwn, EvTryHit, BNative NWaterAbsorbTryHit), (PSource, EvBasePower, BRule (RChainModify 5 4 [CMoveType i]))
         , (POwn, EvWeather, BNative NDrySkinWeather) ]
  -- shadowtag (4157), arenatrap (196), magnetpull (2517): onFoeTrapPokemon and onFoeMaybeTrapPokemon (the second only writes maybeTrapped)
  "shadowtag" -> foeTrapper
  "arenatrap" -> foeTrapper
  "magnetpull" -> foeTrapper
  -- windpower (5512): onDamagingHit (order 1), onSideConditionStart; windrider (5530): onStart, onTryHit, onSideConditionStart
  "windpower" -> Just [(POwn, EvDamagingHit, BNative NWindPowerDamagingHit), (POwn, EvSideConditionStart, BNative NWindPowerSideStart)]
  "windrider" ->
    Just [ (POwn, EvStart, BNative NWindRiderStart), (POwn, EvTryHit, BNative NWindRiderTryHit)
         , (POwn, EvSideConditionStart, BNative NWindRiderSideStart) ]
  -- slice 10i (data/abilities.ts, one line per ability; every handler Showdown runs in singles has a body, even a no-op: it is collected and sorted with the others)
  -- Mold Breaker against Sticky Hold, Flower Veil and Ice Face (breakable) and Tera Shell (`teraShellActive`); Neutralizing Gas against Truant, Slow Start,
  -- Download and Shields Down (its restart runs their @Start@): the `breaker` kind of the 10z set. Serene Grace (Shaymin-Sky, Meloetta), Dive's Gulp Missile trigger, Yawn (Flower
  -- Veil, Shields Down), Air Lock and Cloud Nine (Ice Face's WeatherChange) and Transform (`transformed` in Shields Down and Battle Bond) are accepted: the `latent` and `transformed` kinds.
  -- chillingneigh (501), grimneigh (1717): moxie's body with Attack and Special Attack
  "chillingneigh" -> Just [(PSource, EvAfterFaint, BNative (NAfterFaintBoost BAtk Nothing))]
  "grimneigh" -> Just [(PSource, EvAfterFaint, BNative (NAfterFaintBoost BSpa Nothing))]
  -- asoneglastrier (249), asonespectrier (273): the Unnerve half (onStart at switch-in priority 1, onEnd, onFoeTryEatItem) and the neighing half, whose boost has the
  -- neighing ability as its effect. (10c's Unnerve natives have these three bodies; the entries of the two As Ones name them.)
  "asoneglastrier" -> Just (asOne BAtk "chillingneigh")
  "asonespectrier" -> Just (asOne BSpa "grimneigh")
  -- anticipation (174), frisk (1546): onStart only logs. costar (698), curiousmedicine (772): onStart does nothing in singles (no ally)
  "anticipation" -> Just [(POwn, EvStart, BNative NLogOnly)]
  "frisk" -> Just [(POwn, EvStart, BNative NLogOnly)]
  "costar" -> Just [(POwn, EvStart, BNative NLogOnly)]
  "curiousmedicine" -> Just [(POwn, EvStart, BNative NLogOnly)]
  -- fullmetalbody (1559): clearbody's onTryBoost
  "fullmetalbody" -> Just [(POwn, EvTryBoost, BNative NClearBodyTryBoost)]
  -- angerpoint (131): onHit. competitive (645): defiant's onAfterEachBoost with Special Attack. steadfast (4550): onFlinch. download (1017): onStart
  "angerpoint" -> Just [(POwn, EvHit, BNative NAngerPointHit)]
  "competitive" -> Just [(POwn, EvAfterEachBoost, BNative NCompetitiveAfterEachBoost)]
  "steadfast" -> Just [(POwn, EvFlinch, BNative NSteadfastFlinch)]
  "download" -> Just [(POwn, EvStart, BNative NDownloadStart)]
  "intrepidsword" -> Just [(POwn, EvStart, BNative NIntrepidSwordStart)]
  "supersweetsyrup" -> Just [(POwn, EvStart, BNative NSupersweetSyrupStart)]
  -- battlebond (362): onSourceAfterFaint, and onModifyMove (priority -1) for a Greninja-Ash, which no legal battle holds
  "battlebond" -> Just [(PSource, EvAfterFaint, BNative NBattleBondAfterFaint), (POwn, EvModifyMove, BNative NBattleBondModifyMove)]
  -- soulheart (4427): onAnyFaint (priority 1)
  "soulheart" -> Just [(PAny, EvFaint, BNative NSoulHeartFaint)]
  -- forewarn (1505): onStart
  "forewarn" -> Just [(POwn, EvStart, BNative NForewarnStart)]
  -- flowerveil (1420): onAllyTryBoost, onAllySetStatus, onAllyTryAddVolatile (the holder counts as its own ally)
  "flowerveil" -> Just [(PAlly, EvTryBoost, BNative NFlowerVeilTryBoost), (PAlly, EvSetStatus, BNative NFlowerVeilSetStatus), (PAlly, EvTryAddVolatile, BNative NFlowerVeilTryAddVolatile)]
  -- shedskin (4188): onResidual (order 5, subOrder 3 from the export)
  "shedskin" -> Just [(POwn, EvResidual, BNative NShedSkinResidual)]
  -- slowstart (4312): onStart, onResidual (order 28, subOrder 2), onModifyAtk (priority 5), onModifySpe, onEnd (a log)
  "slowstart" ->
    Just [ (POwn, EvStart, BNative NSlowStartStart), (POwn, EvResidual, BNative NSlowStartResidual), (POwn, EvModifyAtk, BNative NSlowStartModify)
         , (POwn, EvModifySpe, BNative NSlowStartModify), (POwn, EvEnd, BNative NSlowStartEnd) ]
  -- stall (4497): `onFractionalPriority: -0.1`, a constant (in tenths of a bracket: -1; 'Engine.Dex.constBody' gives the same); the ability's subOrder is 9 ('abilitySubOrder')
  "stall" -> Just [(POwn, EvFractionalPriority, BConst (RInt (-1)))]
  -- truant (5183): onStart and onBeforeMove (priority 9), and the empty @truant@ volatile
  "truant" -> Just [(POwn, EvStart, BNative NTruantStart), (POwn, EvBeforeMove, BNative NTruantBeforeMove)]
  -- stickyhold (4623): onTakeItem
  "stickyhold" -> Just [(POwn, EvTakeItem, BNative NStickyHoldTakeItem)]
  -- gulpmissile (1746): onSourceTryPrimaryHit and onDamagingHit
  "gulpmissile" -> Just [(PSource, EvTryPrimaryHit, BNative NGulpMissileTryPrimaryHit), (POwn, EvDamagingHit, BNative NGulpMissileDamagingHit)]
  -- hungerswitch (1897): onResidual (order 29)
  "hungerswitch" -> Just [(POwn, EvResidual, BNative NHungerSwitchResidual)]
  -- shieldsdown (4240): onStart (switch-in priority -1), onResidual (order 29), onSetStatus, onTryAddVolatile
  "shieldsdown" ->
    Just [ (POwn, EvStart, BNative NShieldsDownStart), (POwn, EvResidual, BNative NShieldsDownResidual)
         , (POwn, EvSetStatus, BNative NShieldsDownSetStatus), (POwn, EvTryAddVolatile, BNative NShieldsDownTryAddVolatile) ]
  -- iceface (1970): onStart (switch-in priority -2), onDamage (priority 1), onCriticalHit, onEffectiveness, onUpdate, onWeatherChange
  "iceface" ->
    Just [ (POwn, EvStart, BNative NIceFaceStart), (POwn, EvDamage, BNative NIceFaceDamage), (POwn, EvCriticalHit, BNative NIceFaceCriticalHit)
         , (POwn, EvEffectiveness, BNative NIceFaceEffectiveness), (POwn, EvUpdate, BNative NIceFaceUpdate), (POwn, EvWeatherChange, BNative NIceFaceWeatherChange) ]
  -- terashift (4966): onSwitchIn (priority 2). teraformzero (4945): onAfterTerastallization. terashell (4959): no handler, the effectiveness is in runEffectiveness
  -- ('Engine.Turn.getDamage', 'Engine.Damage.hitTypeMod')
  "terashift" -> Just [(POwn, EvSwitchIn, BNative NTeraShiftSwitchIn)]
  "teraformzero" -> Just [(POwn, EvAfterTerastallization, BNative NTeraformZeroAfterTerastallization)]
  "terashell" -> Just []
  -- zerotohero (5628): onSwitchOut, and onSwitchIn (only the log of the hero message, a handler all the same)
  "zerotohero" -> Just [(POwn, EvSwitchIn, BNative NZeroToHeroSwitchIn), (POwn, EvSwitchOut, BNative NZeroToHeroSwitchOut)]
  -- slice 10x. imposter (2116): onSwitchIn transforms into the foe in front (ESCAPE HATCH: transform). illusion (2056): onDamagingHit, onEnd and onFaint; its
  -- onBeforeSwitchIn has no event point ('Engine.Turn.switchIn' runs it, ESCAPE HATCH: illusion's mask)
  "imposter" -> Just [(POwn, EvSwitchIn, BNative NImposterSwitchIn)]
  "illusion" -> Just [(POwn, EvDamagingHit, BNative NIllusionDamagingHit), (POwn, EvEnd, BNative NIllusionEnd), (POwn, EvFaint, BNative NIllusionFaint)]
  _ -> Nothing
  where
    -- slice 10g
    weatherSuppressor = Just [(POwn, EvSwitchIn, BNative NWeatherSuppressSwitchIn), (POwn, EvStart, BNative NWeatherSuppressStart), (POwn, EvEnd, BNative NWeatherSuppressEnd)]
    foeTrapper = Just [(PFoe, EvTrapPokemon, BNative NFoeTrapPokemon), (PFoe, EvMaybeTrapPokemon, BNative NFoeMaybeTrapPokemon)]
    speed ws = do
      ids <- traverse wx ws
      Just [(POwn, EvModifySpe, BRule (RChainModify 2 1 [CWeather ids]))]
    pinch t = do
      i <- ty t
      let r = BRule (RChainModify 3 2 [CMoveType i, CHolderHpAtMost 1 3])
      Just [(POwn, EvModifyAtk, r), (POwn, EvModifySpA, r)]
    -- slice 8b: `move.type === T` -> chainModify(n / d) on both stat events, under each of the prefixes
    -- slice 10i: the As Ones' bodies; the stat and the neighing ability are the only differences
    -- (stacking: the Unnerve half is 10c's 'unnerveHandlers', the same three handlers; the neighing half is the AfterFaint boost)
    asOne st neigh = unnerveHandlers ++ [(PSource, EvAfterFaint, BNative (NAfterFaintBoost st (Just neigh)))]
    typeRule t n d ps = do
      i <- ty t
      let r = BRule (RChainModify n d [CMoveType i])
      Just [(p, e, r) | p <- ps, e <- [EvModifyAtk, EvModifySpA]]

-- | The bodies of an item, or 'Nothing' when the engine does not implement it. The arguments resolve a type name and
-- a field-condition name (the seeds' terrain) to their ids.
itemBodies :: (T.Text -> Maybe Int) -> (T.Text -> Maybe Int) -> T.Text -> Maybe [(Prefix, EventId, Body)]
itemBodies ty fid name = case name of
  -- data/items.ts leftovers: onResidual heal(baseMaxhp / 16); blacksludge: heal 1/16 for a Poison-type, else
  -- damage 1/8
  "leftovers" -> Just [(POwn, EvResidual, BNative NLeftovers)]
  "blacksludge" -> Just [(POwn, EvResidual, BNative NBlackSludge)]
  -- lifeorb: onModifyDamage chainModify([5324, 4096]); onAfterMoveSecondarySelf recoil of baseMaxhp / 10
  "lifeorb" ->
    Just [ (POwn, EvModifyDamage, BRule (RChainModify 5324 4096 []))
         , (POwn, EvAfterMoveSecondarySelf, BNative NLifeOrbRecoil) ]
  -- expertbelt: onModifyDamage, `typeMod > 0` -> chainModify([4915, 4096])
  "expertbelt" -> Just [(POwn, EvModifyDamage, BNative NExpertBelt)]
  -- rockyhelmet: onDamagingHit, a contact move damages the attacker by baseMaxhp / 6
  "rockyhelmet" -> Just [(POwn, EvDamagingHit, BNative NRockyHelmet)]
  -- flameorb, toxicorb: onResidual, pokemon.trySetStatus('brn' / 'tox', pokemon)
  "flameorb" -> Just [(POwn, EvResidual, BNative NFlameOrb)]
  "toxicorb" -> Just [(POwn, EvResidual, BNative NToxicOrb)]
  -- slice 7e. choiceband (data/items.ts 971-992): onStart removes choicelock, onModifyMove adds it, onModifyAtk (priority 1)
  -- chainModify(1.5) (the dynamax test is moot: no Dynamax in gen9ou); choicespecs the same with onModifySpA, choicescarf with onModifySpe
  "choiceband" -> Just (choiceItem EvModifyAtk)
  "choicespecs" -> Just (choiceItem EvModifySpA)
  "choicescarf" -> Just (choiceItem EvModifySpe)
  -- assaultvest: onModifySpD chainModify(1.5); onDisableMove disables the Status moves
  "assaultvest" ->
    Just [ (POwn, EvModifySpD, BRule (RChainModify 3 2 []))
         , (POwn, EvDisableMove, BNative NAssaultVestDisable) ]
  -- wiseglasses: onBasePower, `move.category === 'Special'` -> chainModify([4505, 4096])
  "wiseglasses" -> Just [(POwn, EvBasePower, BNative NWiseGlasses)]
  -- heavydutyboots: no handlers ("Hazard Immunity implemented in moves.ts": the hazards' onSwitchIn bodies call
  -- pokemon.hasItem('heavydutyboots'))
  "heavydutyboots" -> Just []
  -- lightclay: no handlers ("implemented in the corresponding thing": the screens' durationCallback reads the item)
  "lightclay" -> Just []
  -- heatrock, damprock, smoothrock, icyrock: no handlers (the weathers' durationCallback reads the item)
  "heatrock" -> Just []
  "damprock" -> Just []
  "smoothrock" -> Just []
  "icyrock" -> Just []
  -- boosterenergy: onStart (sets `started`, then runs onUpdate), onUpdate (a Paradox ability with no sun or no Electric
  -- Terrain: use the item and add the volatile), onTakeItem (Paradox species cannot lose it)
  "boosterenergy" ->
    Just [ (POwn, EvStart, BNative NBoosterEnergyStart), (POwn, EvUpdate, BNative NBoosterEnergyUpdate)
         , (POwn, EvTakeItem, BNative NBoosterTakeItem) ]
  -- electricseed, grassyseed, mistyseed, psychicseed: onStart and onTerrainChange call pokemon.useItem() under their
  -- terrain (onStart also needs `!pokemon.ignoringItem()`, always true here); the boosts are the item's `boosts`
  "electricseed" -> seed "electricterrain"
  "grassyseed" -> seed "grassyterrain"
  "mistyseed" -> seed "mistyterrain"
  "psychicseed" -> seed "psychicterrain"
  -- Slice 6c. ejectbutton (items.ts 1692, onAfterMoveSecondaryPriority 2), redcard (5170): onAfterMoveSecondary
  "ejectbutton" -> Just [(POwn, EvAfterMoveSecondary, BNative NEjectButtonAfterMoveSecondary)]
  "redcard" -> Just [(POwn, EvAfterMoveSecondary, BNative NRedCardAfterMoveSecondary)]
  -- Slice 6d. ejectpack (items.ts 1717-1769): onAfterBoost, onAnySwitchIn (priority -4), onAnyAfterMove, onResidual (order 29), onUseItem,
  -- onUse, onEnd; onAnyAfterMega never fires in Gen 9 (Mega Evolution does not exist), and its handler is dropped by 'Engine.Dex'
  "ejectpack" ->
    Just [ (POwn, EvAfterBoost, BNative NEjectPackAfterBoost), (PAny, EvSwitchIn, BNative NEjectPackTrigger)
         , (PAny, EvAfterMove, BNative NEjectPackTrigger), (POwn, EvResidual, BNative NEjectPackTrigger)
         , (POwn, EvUseItem, BNative NEjectPackUseItem), (POwn, EvUse, BNative NEjectPackUse), (POwn, EvEnd, BNative NEjectPackEnd) ]
  -- terrainextender: no handlers (the terrains' durationCallback reads the item)
  "terrainextender" -> Just []
  -- slice 9a (data/items.ts 1177-1190 cornerstonemask, wellspringmask; earthplate, splashplate; souldew; lightball).
  -- The plates: onBasePower `move?.type === T` -> chainModify([4915, 4096]) (the plain type check), onTakeItem (an Arceus refuses)
  "earthplate" -> plate "Ground"
  "splashplate" -> plate "Water"
  -- the masks: onBasePower (the holder's own Ogerpon forme), onTakeItem (any Ogerpon holder refuses)
  "wellspringmask" -> Just [(POwn, EvBasePower, BNative NOgerponMaskPower), (POwn, EvTakeItem, BNative NMaskTakeItem)]
  "cornerstonemask" -> Just [(POwn, EvBasePower, BNative NOgerponMaskPower), (POwn, EvTakeItem, BNative NMaskTakeItem)]
  -- souldew: onBasePower, a Latios or Latias user and a Psychic or Dragon move
  "souldew" -> Just [(POwn, EvBasePower, BNative NSoulDewPower)]
  -- lightball: onModifyAtk and onModifySpA (priority 1), a Pikachu holder -> chainModify(2)
  "lightball" -> Just [(POwn, EvModifyAtk, BNative NLightBallModify), (POwn, EvModifySpA, BNative NLightBallModify)]
  -- slice 9d. powerherb (data/items.ts 4799-4810): onChargeMove uses the item and returns false, which skips the charge turn
  "powerherb" -> Just [(POwn, EvChargeMove, BNative NPowerHerbChargeMove)]
  -- slice 9h. The berries and Quick Claw (data/items.ts). Each berry's onEat runs from eatItem (pokemon.ts 1809) and from Bug Bite and Fling.
  -- sitrusberry: onUpdate eats at half HP or less, onTryEatItem asks TryHeal, onEat heals a quarter
  "sitrusberry" -> Just [(POwn, EvUpdate, BNative NSitrusUpdate), (POwn, EvTryEatItem, BNative NSitrusTryEatItem), (POwn, EvEat, BNative NSitrusEat)]
  -- lumberry: onAfterSetStatus (priority -1) and onUpdate eat it when a status or confusion is there, onEat cures both
  "lumberry" -> Just [(POwn, EvAfterSetStatus, BNative NLumAfterSetStatus), (POwn, EvUpdate, BNative NLumUpdate), (POwn, EvEat, BNative NLumEat)]
  -- chestoberry: onUpdate eats it asleep, onEat cures the sleep
  "chestoberry" -> Just [(POwn, EvUpdate, BNative NChestoUpdate), (POwn, EvEat, BNative NChestoEat)]
  -- lansatberry, salacberry: onUpdate at a quarter of the HP or less; onEat adds focusenergy (lansat) or raises Speed (salac)
  "lansatberry" -> Just [(POwn, EvUpdate, BNative NPinchBerryUpdate), (POwn, EvEat, BNative NLansatEat)]
  "salacberry" -> Just [(POwn, EvUpdate, BNative NPinchBerryUpdate), (POwn, EvEat, BNative NSalacEat)]
  -- keeberry: onAfterMoveSecondary eats it after a Physical move, onEat raises Defense
  "keeberry" -> Just [(POwn, EvAfterMoveSecondary, BNative NKeeAfterMoveSecondary), (POwn, EvEat, BNative NKeeEat)]
  -- shucaberry, colburberry, tangaberry, chopleberry, roseliberry: onSourceModifyDamage; their onEat is empty
  _ | name `elem` resistBerries -> Just [(PSource, EvModifyDamage, BNative NResistBerry), (POwn, EvEat, BNative NLogOnly)]
  -- custapberry: onFractionalPriority (priority -2), onEat empty; quickclaw: onFractionalPriority (priority -2)
  "custapberry" -> Just [(POwn, EvFractionalPriority, BNative NCustapFractionalPriority), (POwn, EvEat, BNative NLogOnly)]
  -- slice 10c. The rest of the berries (data/items.ts). Each onEat runs from eatItem, Bug Bite, Pluck and Fling. The resist berries are in 'resistBerries'.
  -- cheriberry (848), aspearberry (292), rawstberry (5092), pechaberry (4521): onUpdate when the status is there, onEat cures it
  _ | name `elem` ["cheriberry", "aspearberry", "rawstberry", "pechaberry"] -> Just [(POwn, EvUpdate, BNative NStatusBerryUpdate), (POwn, EvEat, BNative NStatusBerryEat)]
  -- persimberry (4542): onUpdate while confused, onEat removes the confusion
  "persimberry" -> Just [(POwn, EvUpdate, BNative NPersimUpdate), (POwn, EvEat, BNative NPersimEat)]
  -- ganlonberry (2398), liechiberry (3402), petayaberry (4561), apicotberry (262): the pinch update (Salac's) and one stage
  _ | name `elem` ["ganlonberry", "liechiberry", "petayaberry", "apicotberry"] -> Just [(POwn, EvUpdate, BNative NPinchBerryUpdate), (POwn, EvEat, BNative NPinchBoostEat)]
  -- starfberry (6013): the pinch update, onEat samples a stat
  "starfberry" -> Just [(POwn, EvUpdate, BNative NPinchBerryUpdate), (POwn, EvEat, BNative NStarfEat)]
  -- micleberry (4090): onResidual (not onUpdate), onEat adds the volatile whose bodies are 'Engine.Event.nativeBody' CMicleBerry's
  "micleberry" -> Just [(POwn, EvResidual, BNative NMicleResidual), (POwn, EvEat, BNative NMicleEat)]
  -- oranberry (4415): onUpdate at half HP, onTryEatItem asks TryHeal for 10, onEat heals 10
  "oranberry" -> Just [(POwn, EvUpdate, BNative NOranUpdate), (POwn, EvTryEatItem, BNative NOranTryEatItem), (POwn, EvEat, BNative NOranEat)]
  -- aguavberry (159), figyberry (2057), iapapaberry (2925), magoberry (3722), wikiberry (7752): a pinch update, TryHeal for a third, onEat heals a third and confuses
  _ | name `elem` ["aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"] ->
    Just [(POwn, EvUpdate, BNative NHealBerryUpdate), (POwn, EvTryEatItem, BNative NHealBerryTryEatItem), (POwn, EvEat, BNative NHealBerryEat)]
  -- leppaberry (3370): onUpdate with a slot at 0 PP, onEat restores PP
  "leppaberry" -> Just [(POwn, EvUpdate, BNative NLeppaUpdate), (POwn, EvEat, BNative NLeppaEat)]
  -- enigmaberry (1858): onHit, onTryEatItem, an empty onEat
  "enigmaberry" -> Just [(POwn, EvHit, BNative NEnigmaHit), (POwn, EvTryEatItem, BNative NEnigmaTryEatItem), (POwn, EvEat, BNative NLogOnly)]
  -- jabocaberry (3100), rowapberry (5408): onDamagingHit, an empty onEat
  _ | name `elem` ["jabocaberry", "rowapberry"] -> Just [(POwn, EvDamagingHit, BNative NJabocaDamagingHit), (POwn, EvEat, BNative NLogOnly)]
  -- marangaberry (3805): Kee Berry's body for a Special move
  "marangaberry" -> Just [(POwn, EvAfterMoveSecondary, BNative NKeeAfterMoveSecondary), (POwn, EvEat, BNative NKeeEat)]
  -- chilanberry (910): like a resist berry, for any Normal move
  "chilanberry" -> Just [(PSource, EvModifyDamage, BNative NChilanModifyDamage), (POwn, EvEat, BNative NLogOnly)]
  -- grepaberry, hondewberry, kelpsyberry, pomegberry, qualotberry, tamatoberry: `onEat: false` is the one key, a constant handler (as Shell Armor's
  -- `onCriticalHit: false`, written out): no berry's own trigger eats them, so only the moves do (Bug Bite, Pluck, Fling, Stuff Cheeks, Teatime). `singleEvent('Eat')` returns the
  -- constant false, so Bug Bite, Pluck and Fling run no EatItem and set no `ateBerry` ('Engine.Dispatch.itemHasOnEat'); `eatItem` ignores that result and goes on
  _ | name `elem` ["grepaberry", "hondewberry", "kelpsyberry", "pomegberry", "qualotberry", "tamatoberry"] -> Just [(POwn, EvEat, BConst (RBool False))]
  "quickclaw" -> Just [(POwn, EvFractionalPriority, BNative NQuickClawFractionalPriority)]
  -- slice 9i (data/items.ts)
  -- airballoon: onStart logs (the switch-in; no state), onDamagingHit and onAfterSubDamage pop it; airborneness is Pokemon#isGrounded
  "airballoon" ->
    Just [ (POwn, EvStart, BNative NLogOnly), (POwn, EvDamagingHit, BNative NAirBalloonDamagingHit)
         , (POwn, EvAfterSubDamage, BNative NAirBalloonDamagingHit) ]
  -- focussash: onDamage (priority -40, from the export)
  "focussash" -> Just [(POwn, EvDamage, BNative NFocusSash)]
  -- loadeddice: onModifyMove deletes multiaccuracy; the hit count is in hitStepMoveHitLoop ('Engine.Turn.hitLoop')
  "loadeddice" -> Just [(POwn, EvModifyMove, BNative NLoadedDiceModifyMove)]
  -- covertcloak: onModifySecondaries, `secondaries.filter(effect => !!effect.self)`: Shield Dust's body
  "covertcloak" -> Just [(POwn, EvModifySecondaries, BNative NShieldDustModifySecondaries)]
  "weaknesspolicy" -> Just [(POwn, EvDamagingHit, BNative NWeaknessPolicy)]
  "mentalherb" -> Just [(POwn, EvUpdate, BNative NMentalHerbUpdate)]
  -- mirrorherb (items.ts 4168): onFoeAfterBoost, onAnySwitchIn (priority -3), onAnyAfterMove, onAnyAfterTerastallization,
  -- onResidual (order 29), onUse, onEnd; onAnyAfterMega never fires in Gen 9 and its handler is dropped by 'Engine.Dex'
  "mirrorherb" ->
    Just [ (PFoe, EvAfterBoost, BNative NMirrorHerbFoeAfterBoost), (PAny, EvSwitchIn, BNative NMirrorHerbTrigger)
         , (PAny, EvAfterMove, BNative NMirrorHerbTrigger), (PAny, EvAfterTerastallization, BNative NMirrorHerbTrigger)
         , (POwn, EvResidual, BNative NMirrorHerbTrigger), (POwn, EvUse, BNative NMirrorHerbUse), (POwn, EvEnd, BNative NMirrorHerbEnd) ]
  "throatspray" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NThroatSpray)]
  -- widelens: onSourceModifyAccuracy (priority -2); scopelens: onModifyCritRatio
  "widelens" -> Just [(PSource, EvModifyAccuracy, BNative NWideLens)]
  "scopelens" -> Just [(POwn, EvModifyCritRatio, BNative NScopeLens)]
  -- stickybarb: onResidual (order 28, subOrder 3), onHit
  "stickybarb" -> Just [(POwn, EvResidual, BNative NStickyBarbResidual), (POwn, EvHit, BNative NStickyBarbHit)]
  -- clearamulet: onTryBoost (priority 1), the body of Clear Body
  "clearamulet" -> Just [(POwn, EvTryBoost, BNative NClearBodyTryBoost)]
  -- punchingglove: onBasePower (priority 23), onModifyMove (priority 1)
  "punchingglove" -> Just [(POwn, EvBasePower, BNative NPunchingGloveBasePower), (POwn, EvModifyMove, BNative NPunchingGloveModifyMove)]
  -- metronome: onStart adds the volatile whose bodies are 'Engine.Event.nativeBody' CMetronome's
  "metronome" -> Just [(POwn, EvStart, BNative NMetronomeItemStart)]
  -- slice 10b (data/items.ts). The items of the data sweep have no handler (checked against the source: no handler, no @onPlate@, no @forcedForme@, no @isGem@, and no
  -- sim or data call site by name; a constant handler value would be translated by 'Engine.Dex.effectFor' whatever this table says, and a property reads the export).
  _ | name `elem` dataItems10b -> Just []
  -- the plates (items.ts, e.g. insectplate 703): onBasePower `move.type === T` -> chainModify([4915, 4096]), onTakeItem (an Arceus refuses)
  _ | Just t <- lookup name plates10b -> plate t
  -- hearthflamemask (2820): the other masks' two handlers; 'NOgerponMaskPower' derives the forme from the item id
  "hearthflamemask" -> Just [(POwn, EvBasePower, BNative NOgerponMaskPower), (POwn, EvTakeItem, BNative NMaskTakeItem)]
  -- the orbs (adamantorb 95, lustrousorb 3634, griseousorb 2692): onBasePower (priority 15), a species by `baseSpecies.num` and two types; the crystals (adamantcrystal 75,
  -- lustrousglobe 3614, griseouscore 2672) add onTakeItem; the Rusted Sword and Shield (5427 and its pair) have only onTakeItem (their forme change is the species
  -- condition's onBattleStart, 'Engine.Dispatch.battleStartSpecies')
  "adamantorb" -> Just [(POwn, EvBasePower, BNative NOriginPower)]
  "lustrousorb" -> Just [(POwn, EvBasePower, BNative NOriginPower)]
  "griseousorb" -> Just [(POwn, EvBasePower, BNative NOriginPower)]
  "adamantcrystal" -> Just [(POwn, EvBasePower, BNative NOriginPower), (POwn, EvTakeItem, BNative NSpeciesTakeItem)]
  "lustrousglobe" -> Just [(POwn, EvBasePower, BNative NOriginPower), (POwn, EvTakeItem, BNative NSpeciesTakeItem)]
  "griseouscore" -> Just [(POwn, EvBasePower, BNative NOriginPower), (POwn, EvTakeItem, BNative NSpeciesTakeItem)]
  "rustedsword" -> Just [(POwn, EvTakeItem, BNative NSpeciesTakeItem)]
  "rustedshield" -> Just [(POwn, EvTakeItem, BNative NSpeciesTakeItem)]
  -- poweranklet, powerband, powerbelt, powerbracer, powerlens, powerweight: onModifySpe chainModify(0.5) (4747-4829)
  _ | name `elem` ["poweranklet", "powerband", "powerbelt", "powerbracer", "powerlens", "powerweight"] -> Just [(POwn, EvModifySpe, BRule (RChainModify 1 2 []))]
  -- razorclaw (5113): onModifyCritRatio +1, Scope Lens's body
  "razorclaw" -> Just [(POwn, EvModifyCritRatio, BNative NScopeLens)]
  -- muscleband (4257): onBasePower (priority 16), a Physical move -> chainModify([4505, 4096])
  "muscleband" -> Just [(POwn, EvBasePower, BNative NMuscleBand)]
  -- brightpowder (671): onModifyAccuracy (priority -2); zoomlens (7849): onSourceModifyAccuracy (priority -2)
  "brightpowder" -> Just [(POwn, EvModifyAccuracy, BNative NBrightPowder)]
  "zoomlens" -> Just [(PSource, EvModifyAccuracy, BNative NZoomLens)]
  -- safetygoggles (5482): onImmunity (sandstorm, hail, powder) and onTryHit (a powder move): Overcoat's two bodies
  "safetygoggles" -> Just [(POwn, EvImmunity, BNative NOvercoatImmunity), (POwn, EvTryHit, BNative NOvercoatTryHit)]
  -- eviolite (1880): onModifyDef and onModifySpD (priority 2)
  "eviolite" -> Just [(POwn, EvModifyDef, BNative NEviolite), (POwn, EvModifySpD, BNative NEviolite)]
  -- floatstone (2189): onModifyWeight
  "floatstone" -> Just [(POwn, EvModifyWeight, BNative NFloatStone)]
  -- ironball (3062): onEffectiveness (read by hitTypeMod) and onModifySpe chainModify(0.5); the grounding is Pokemon#isGrounded
  "ironball" -> Just [(POwn, EvEffectiveness, BNative NIronBallEffectiveness), (POwn, EvModifySpe, BRule (RChainModify 1 2 []))]
  -- shedshell (5657): onTrapPokemon (priority -10) and onMaybeTrapPokemon (priority -10), which clears @maybeTrapped@ (view slice: the request's field)
  "shedshell" -> Just [(POwn, EvTrapPokemon, BNative NShedShellTrap), (POwn, EvMaybeTrapPokemon, BNative NShedShellMaybeTrap)]
  -- abilityshield (2): onSetAbility returns null; the other clauses are 'Engine.Damage.ignoringAbility', 'suppressingAbility' and Neutralizing Gas's loops
  "abilityshield" -> Just [(POwn, EvSetAbility, BNative NAbilityShieldSetAbility)]
  -- utilityumbrella (7xxx): onStart, onUpdate, onEnd; the rest is Pokemon#effectiveWeather ('Engine.Dispatch.effectiveWeatherOf')
  "utilityumbrella" -> Just [(POwn, EvStart, BNative NUmbrellaStart), (POwn, EvUpdate, BNative NUmbrellaUpdate), (POwn, EvEnd, BNative NUmbrellaEnd)]
  -- protectivepads: no handler (battle.ts checkMoveMakesContact)
  "protectivepads" -> Just []
  -- ringtarget (5251): the constant `onNegateImmunity: false`; laggingtail (3255): the constant `onFractionalPriority: -0.1`, a tenth of a priority bracket below ('priorityScale').
  -- 'Engine.Dex.effectFor' would make both from the export, as it does for any constant; they are written here so that the table lists every handler the effect runs
  "ringtarget" -> Just [(POwn, EvNegateImmunity, BConst (RBool False))]
  "laggingtail" -> Just [(POwn, EvFractionalPriority, BConst (RInt (negate 1)))]
  -- slice 10e (data/items.ts). absorbbulb (58), luminousmoss (3579), cellbattery (756), snowball (5864): onDamagingHit, one body for the four
  "absorbbulb" -> Just [(POwn, EvDamagingHit, BNative NTypeHitUseItem)]
  "luminousmoss" -> Just [(POwn, EvDamagingHit, BNative NTypeHitUseItem)]
  "cellbattery" -> Just [(POwn, EvDamagingHit, BNative NTypeHitUseItem)]
  "snowball" -> Just [(POwn, EvDamagingHit, BNative NTypeHitUseItem)]
  -- adrenalineorb (111): onAfterBoost; bigroot (482): onTryHeal (priority 1); destinyknot (1402): onAttract (priority -100); focusband (2265): onDamage (priority -40)
  "adrenalineorb" -> Just [(POwn, EvAfterBoost, BNative NAdrenalineOrbAfterBoost)]
  "bigroot" -> Just [(POwn, EvTryHeal, BNative NBigRootTryHeal)]
  "destinyknot" -> Just [(POwn, EvAttract, BNative NDestinyKnotAttract)]
  "focusband" -> Just [(POwn, EvDamage, BNative NFocusBandDamage)]
  -- bindingband (498) and gripclaw (2662): no handlers ("implemented in statuses": partiallytrapped's onStart and durationCallback read them);
  -- blunderpolicy (624): none ("Item activation located in scripts.js": the miss branch of hitStepAccuracy, 'Engine.Turn.useMoveHit')
  "bindingband" -> Just []
  "gripclaw" -> Just []
  "blunderpolicy" -> Just []
  -- kingsrock (3221) and razorfang (5125): onModifyMove (priority -1), stench's body
  "kingsrock" -> Just [(POwn, EvModifyMove, BNative NFlinchModifyMove)]
  "razorfang" -> Just [(POwn, EvModifyMove, BNative NFlinchModifyMove)]
  -- normalgem (4342): onSourceTryPrimaryHit; roomservice (5334): onStart (its SwitchIn, priority -1) and onAnyPseudoWeatherChange; shellbell (5674):
  -- onAfterMoveSecondarySelf (priority -1)
  "normalgem" -> Just [(PSource, EvTryPrimaryHit, BNative NNormalGemTryPrimaryHit)]
  "roomservice" -> Just [(POwn, EvStart, BNative NRoomServiceStart), (PAny, EvPseudoWeatherChange, BNative NRoomServiceStart)]
  "shellbell" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NShellBellAfterMoveSecondarySelf)]
  -- whiteherb (7682): onStart, onAnySwitchIn (priority -2), onAnyAfterMove, onResidual (order 29) are one body; onUse resets the lowered stages
  -- (onAnyAfterMega never fires in Gen 9: 'Engine.Dex' drops it, as for Eject Pack and Mirror Herb)
  "whiteherb" ->
    Just [ (POwn, EvStart, BNative NWhiteHerbTrigger), (PAny, EvSwitchIn, BNative NWhiteHerbTrigger), (PAny, EvAfterMove, BNative NWhiteHerbTrigger)
         , (POwn, EvResidual, BNative NWhiteHerbTrigger), (POwn, EvUse, BNative NWhiteHerbUse) ]
  _ -> case lookup name typeItems of
    -- onBasePower, `move.type === T` -> chainModify([4915, 4096]) (data/items.ts; each body checked against the
    -- source: the plain type check and nothing else)
    Just t -> do
      i <- ty t
      Just [(POwn, EvBasePower, BRule (RChainModify 4915 4096 [CMoveType i]))]
    Nothing -> Nothing
  where
    seed terrain = do
      i <- fid terrain
      let r = BRule (RUseItem [CTerrain [i]])
      Just [(POwn, EvStart, r), (POwn, EvTerrainChange, r)]
    plate t = do
      i <- ty t
      Just [(POwn, EvBasePower, BRule (RChainModify 4915 4096 [CMoveType i])), (POwn, EvTakeItem, BNative NPlateTakeItem)]

-- | slice 10b. The items with no handler and no mechanic of their own (Fling's power and Knock Off's boost are data): the evolution stones and held curiosities, the
-- armors, cuffs and wreaths, the bottle caps, the nuggets, the pots and teacups, the sweets, the apples, and the balls with Metal Alloy (no Fling data).
dataItems10b :: [T.Text]
dataItems10b =
  [ "auspiciousarmor", "maliciousarmor", "galaricacuff", "galaricawreath", "bottlecap", "goldbottlecap", "bignugget", "rarebone", "prettyfeather"
  , "chippedpot", "crackedpot", "masterpieceteacup", "unremarkableteacup", "dawnstone", "duskstone", "shinystone", "ovalstone", "firestone"
  , "icestone", "leafstone", "moonstone", "sunstone", "thunderstone", "waterstone", "dragonscale", "dubiousdisc", "electirizer", "magmarizer"
  , "protector", "reapercloth", "upgrade", "prismscale", "sweetapple", "syrupyapple", "tartapple", "berrysweet", "cloversweet", "lovesweet"
  , "ribbonsweet", "starsweet", "strawberrysweet", "flowersweet", "metalalloy"
  , "beastball", "diveball", "dreamball", "duskball", "fastball", "friendball", "greatball", "healball", "heavyball", "levelball", "loveball"
  , "lureball", "luxuryball", "masterball", "moonball", "nestball", "netball", "pokeball", "premierball", "quickball", "repeatball"
  , "safariball", "sportball", "timerball", "ultraball" ]

-- | slice 10b. The plates (each item's @onPlate@ type).
plates10b :: [(T.Text, T.Text)]
plates10b =
  [ ("dracoplate", "Dragon"), ("dreadplate", "Dark"), ("fistplate", "Fighting"), ("flameplate", "Fire"), ("icicleplate", "Ice"), ("insectplate", "Bug")
  , ("ironplate", "Steel"), ("meadowplate", "Grass"), ("mindplate", "Psychic"), ("pixieplate", "Fairy"), ("skyplate", "Flying"), ("spookyplate", "Ghost")
  , ("stoneplate", "Rock"), ("toxicplate", "Poison"), ("zapplate", "Electric") ]

-- | slice 9h: the resist berries of the whitelist (data/items.ts), each with the type it halves ('Engine.Dispatch.resistBerryType').
resistBerries :: [T.Text]
resistBerries =
  ["shucaberry", "colburberry", "tangaberry", "chopleberry", "roseliberry"]
  -- slice 10c
  ++ ["babiriberry", "chartiberry", "cobaberry", "habanberry", "kasibberry", "kebiaberry", "occaberry", "passhoberry", "payapaberry", "rindoberry", "wacanberry", "yacheberry"]

-- | Items whose only handler is the plain type check above. Excluded: souldew and the orbs (a species check),
-- the plates and masks (onTakeItem), punchingglove, pinkbow and polkadotbow (@basePower * 1.1@), muscleband
-- (a category check, no whitelisted user), and the incenses (nonstandard in Gen 9).
typeItems :: [(T.Text, T.Text)]
typeItems =
  [ ("blackbelt", "Fighting"), ("blackglasses", "Dark"), ("charcoal", "Fire"), ("dragonfang", "Dragon")
  , ("fairyfeather", "Fairy"), ("hardstone", "Rock"), ("magnet", "Electric"), ("metalcoat", "Steel")
  , ("miracleseed", "Grass"), ("mysticwater", "Water"), ("nevermeltice", "Ice"), ("poisonbarb", "Poison")
  , ("sharpbeak", "Flying"), ("silkscarf", "Normal"), ("silverpowder", "Bug"), ("softsand", "Ground")
  , ("spelltag", "Ghost"), ("twistedspoon", "Psychic")
  ]

-- | The bodies of a field condition (data/moves.ts @condition@ of the move that sets it), by its key, or 'Nothing'
-- when the engine does not implement it. 'PSide' is the condition's own @onSide<Event>@ callback, 'POwn' its
-- @on<Event>@ (run for each Pokemon in play by @fieldEvent@).
fieldCondBodies :: T.Text -> Maybe [(Prefix, EventId, Body)]
fieldCondBodies name = case name of
  -- stealthrock: onSideStart logs; onSwitchIn damages by the Rock effectiveness (Heavy-Duty Boots: none)
  "stealthrock" -> Just [(PSide, EvStart, BNative (NFieldLog True)), (POwn, EvSwitchIn, BNative NStealthRockSwitchIn)]
  -- spikes: onSideStart layers = 1; onSideRestart fails at 3 layers, else layers++; onSwitchIn damages a grounded
  -- Pokemon by damageAmounts[layers]
  "spikes" ->
    Just [ (PSide, EvStart, BNative NLayerStart), (PSide, EvRestart, BNative NSpikesRestart)
         , (POwn, EvSwitchIn, BNative NSpikesSwitchIn) ]
  -- toxicspikes: the same with 2 layers; onSwitchIn: a grounded Poison type absorbs it, Steel and Boots ignore
  -- it, else poison (1 layer) or bad poison (2)
  "toxicspikes" ->
    Just [ (PSide, EvStart, BNative NLayerStart), (PSide, EvRestart, BNative NToxicSpikesRestart)
         , (POwn, EvSwitchIn, BNative NToxicSpikesSwitchIn) ]
  -- stickyweb: onSideStart logs; onSwitchIn drops a grounded Pokemon's Speed by 1 stage
  "stickyweb" -> Just [(PSide, EvStart, BNative (NFieldLog True)), (POwn, EvSwitchIn, BNative NStickyWebSwitchIn)]
  -- reflect, lightscreen: durationCallback (8 turns with Light Clay, else 5), onAnyModifyDamage (halve the damage of
  -- a Physical / Special move that is not a critical hit, against the side), onSideStart and onSideEnd (log lines);
  -- the countdown is the duration key of onSideResidual
  "reflect" -> screen NReflectDamage
  "lightscreen" -> screen NLightScreenDamage
  -- auroraveil: durationCallback (the same Light Clay rule), onAnyModifyDamage (halve a non-critical hit unless Reflect or
  -- Light Screen already covers its category), onSideStart and onSideEnd (log lines)
  "auroraveil" -> screen NAuroraVeilDamage
  -- tailwind: durationCallback (4), onModifySpe chainModify(2), onSideStart and onSideEnd (log lines)
  "tailwind" ->
    Just [ (POwn, EvDurationCallback, BNative NTailwindDuration), (POwn, EvModifySpe, BRule (RChainModify 2 1 []))
         , (PSide, EvStart, BNative (NFieldLog True)), (PSide, EvEnd, BNative (NFieldLog False)) ]
  -- trickroom: durationCallback (5), onFieldStart and onFieldEnd (log lines), onFieldRestart removes it; its effect
  -- is in getActionSpeed (pokemon.ts 662)
  "trickroom" ->
    Just [ (POwn, EvDurationCallback, BNative NTrickRoomDuration), (PField, EvStart, BNative (NFieldLog True))
         , (PField, EvRestart, BNative NTrickRoomRestart), (PField, EvEnd, BNative (NFieldLog False)) ]
  -- sunnyday, raindance, sandstorm, snowscape (data/conditions.ts): durationCallback (8 with the setter's rock, else 5),
  -- onFieldStart and onFieldEnd (log lines), onFieldResidual (a log line and eachEvent('Weather'), for sandstorm and
  -- snowscape only while it is the weather), and each weather's own handlers
  "sunnyday" ->
    Just (weather NSunnyDayDamage NWeatherResidual ++ [(POwn, EvImmunity, BNative NSunnyDayImmunity)])
  "raindance" -> Just (weather NRainDanceDamage NWeatherResidual)
  "sandstorm" ->
    Just ([ (POwn, EvModifySpD, BNative NSandstormSpD), (POwn, EvWeather, BNative NSandstormWeather) ]
           ++ common NWeatherResidualIfActive)
  "snowscape" -> Just ((POwn, EvModifyDef, BNative NSnowscapeDef) : common NWeatherResidualIfActive)
  -- electricterrain, grassyterrain, mistyterrain, psychicterrain (data/moves.ts condition): durationCallback (8 with
  -- Terrain Extender, else 5), onFieldStart and onFieldEnd (log lines), and each terrain's own handlers
  "electricterrain" ->
    Just (terrain [ (POwn, EvSetStatus, BNative NElectricTerrainSetStatus)
                  , (POwn, EvTryAddVolatile, BNative NElectricTerrainTryAddVolatile)
                  , (POwn, EvBasePower, BNative NElectricTerrainPower) ])
  "grassyterrain" ->
    Just (terrain [(POwn, EvBasePower, BNative NGrassyTerrainPower), (POwn, EvResidual, BNative NGrassyTerrainHeal)])
  "mistyterrain" ->
    Just (terrain [ (POwn, EvSetStatus, BNative NMistyTerrainSetStatus)
                  , (POwn, EvTryAddVolatile, BNative NMistyTerrainTryAddVolatile)
                  , (POwn, EvBasePower, BNative NMistyTerrainPower) ])
  "psychicterrain" ->
    Just (terrain [(POwn, EvTryHit, BNative NPsychicTerrainTryHit), (POwn, EvBasePower, BNative NPsychicTerrainPower)])
  -- slice 10g (data/moves.ts @condition@ blocks, the line is the move's). mist (12081): onTryBoost, onSideStart and onSideEnd log; safeguard (15579):
  -- durationCallback (5; Persistent is not a legal Gen 9 ability), onSetStatus, onTryAddVolatile, the side logs; quickguard (14494), wideguard (20815): onTryHit
  -- (priority 4 from the export), onSideStart logs; magicroom (10761): durationCallback, onFieldStart, onFieldRestart removes it, onFieldEnd logs; wonderroom
  -- (20982): the same with onModifyMove for onFieldStart's log. Their countdowns are the duration key.
  "mist" -> Just [(POwn, EvTryBoost, BNative NMistTryBoost), (PSide, EvStart, BNative (NFieldLog True)), (PSide, EvEnd, BNative (NFieldLog False))]
  "safeguard" ->
    Just [ (POwn, EvDurationCallback, BNative NTrickRoomDuration), (POwn, EvSetStatus, BNative NSafeguardSetStatus)
         , (POwn, EvTryAddVolatile, BNative NSafeguardTryAddVolatile), (PSide, EvStart, BNative (NFieldLog True)), (PSide, EvEnd, BNative (NFieldLog False)) ]
  "quickguard" -> Just [(POwn, EvTryHit, BNative NQuickGuardTryHit), (PSide, EvStart, BNative (NFieldLog True))]
  "wideguard" -> Just [(POwn, EvTryHit, BNative NWideGuardTryHit), (PSide, EvStart, BNative (NFieldLog True))]
  "magicroom" ->
    Just [ (POwn, EvDurationCallback, BNative NTrickRoomDuration), (PField, EvStart, BNative NMagicRoomStart)
         , (PField, EvRestart, BNative NTrickRoomRestart), (PField, EvEnd, BNative (NFieldLog False)) ]
  "wonderroom" ->
    Just [ (POwn, EvDurationCallback, BNative NTrickRoomDuration), (POwn, EvModifyMove, BNative NWonderRoomModifyMove)
         , (PField, EvStart, BNative (NFieldLog True)), (PField, EvRestart, BNative NTrickRoomRestart), (PField, EvEnd, BNative (NFieldLog False)) ]
  -- slice 9c. fairylock (data/moves.ts 5056): onFieldStart logs, onTrapPokemon traps; the countdown is the duration key
  "fairylock" -> Just [(PField, EvStart, BNative (NFieldLog True)), (POwn, EvTrapPokemon, BNative NFairyLockTrap)]
  -- slice 10f. gravity (data/moves.ts 7770): durationCallback (5: Persistent is no legal ability), onFieldStart (grounds the Pokemon in play: removes Fly, Bounce, Magnet
  -- Rise), onModifyAccuracy (x6840/4096), onDisableMove, onBeforeMove and onModifyMove (a move with the `gravity` flag), onFieldEnd (a log line); the countdown is the
  -- duration key. echoedvoice (4409): onFieldStart (multiplier 1) and onFieldRestart (the multiplier grows once a turn).
  "gravity" ->
    Just [ (POwn, EvDurationCallback, BNative NGravityDuration), (PField, EvStart, BNative NGravityStart), (POwn, EvModifyAccuracy, BNative NGravityModifyAccuracy)
         , (POwn, EvDisableMove, BNative NGravityDisableMove), (POwn, EvBeforeMove, BNative NGravityBeforeMove), (POwn, EvModifyMove, BNative NGravityModifyMove)
         , (PField, EvEnd, BNative (NFieldLog False)) ]
  "echoedvoice" -> Just [(PField, EvStart, BNative NEchoedVoiceStart), (PField, EvRestart, BNative NEchoedVoiceRestart)]
  -- slice 9e: the slot conditions (side.slotConditions; their callbacks are the plain on<Event> ones, collected through the Pokemon in the slot).
  -- wish (data/moves.ts condition 20927): onStart stores the amount and the turn, onRestart fails, onResidual (order 4) ends it a turn later, onEnd heals
  "wish" ->
    Just [ (POwn, EvStart, BNative NWishStart), (POwn, EvRestart, BNative NSlotRestart), (POwn, EvResidual, BNative NWishResidual)
         , (POwn, EvEnd, BNative NWishEnd) ]
  -- healingwish, lunardance (8365, 10581): onSwitchIn runs the condition's onSwap
  "healingwish" -> Just [(POwn, EvSwitchIn, BNative NHealingWishSwitchIn), (POwn, EvSwap, BNative NHealingWishSwap)]
  "lunardance" -> Just [(POwn, EvSwitchIn, BNative NHealingWishSwitchIn), (POwn, EvSwap, BNative NLunarDanceSwap)]
  -- futuremove (data/conditions.ts 379): the slot condition of Future Sight (order 3 residual)
  "futuremove" ->
    Just [ (POwn, EvStart, BNative NFutureMoveStart), (POwn, EvRestart, BNative NSlotRestart), (POwn, EvResidual, BNative NFutureMoveResidual)
         , (POwn, EvEnd, BNative NFutureMoveEnd) ]
  -- slice 10x. revivalblessing (data/moves.ts 15135-15138): `duration: 1` and no callback ("reviving implemented in side.ts"); the duration's Residual entry is added by 'effectFor'
  "revivalblessing" -> Just []
  _ -> Nothing
  where
    terrain own =
      own ++ [ (POwn, EvDurationCallback, BNative NTerrainDuration), (PField, EvStart, BNative (NFieldLog True))
             , (PField, EvEnd, BNative (NFieldLog False)) ]
    common residual =
      [ (POwn, EvDurationCallback, BNative NWeatherDuration), (PField, EvStart, BNative (NFieldLog True))
      , (PField, EvResidual, BNative residual), (PField, EvEnd, BNative (NFieldLog False)) ]
    weather dmg residual = (POwn, EvWeatherModifyDamage, BNative dmg) : common residual
    screen dmg =
      Just [ (POwn, EvDurationCallback, BNative NLightClayDuration), (PAny, EvModifyDamage, BNative dmg)
           , (PSide, EvStart, BNative (NFieldLog True)), (PSide, EvEnd, BNative (NFieldLog False)) ]

-- | The bodies of a move's own handlers (data/moves.ts), by its id, or 'Nothing' when the engine does not implement
-- them. A move with no handler of its own needs no entry. The @condition.*@ handlers are not listed here.
--
-- The heal and Pain Split bodies (slice 4b) are native, each used by one to three moves: the weather heal by moonlight, synthesis and
-- morningsun (and shoreup's sand variant), the quarter heal and cure by junglehealing and lunarblessing. Roost has no handler of its
-- own: its heal and volatile are rules (@heal@, @self.volatileStatus@) and the volatile's @onType@ is
-- 'Engine.Event.nativeBody'.
--
-- Not implemented: mistyexplosion has the @onBasePower@ of expandingforce under Misty Terrain, but its @selfdestruct@
-- keeps the move rejected, so a body would run on no path. Slice 9f adds payback, tripleaxel and the others below.
--
-- Slice 4d takes items: knockoff, trick, switcheroo, thief and poltergeist. Not accepted, with the reason: covet (not on the
-- whitelist; it would share thief's body), bugbite and pluck (eat the target's berry), fling, recycle, embargo, magicroom and
-- corrosivegas (item state and effects the engine does not hold, or no body here), and the abilities magician, pickpocket,
-- stickyhold, harvest and cudchew.
moveBodies :: T.Text -> Maybe [(Prefix, EventId, Body)]
moveBodies name = case name of
  -- lowkick, grassknot: basePowerCallback by the target's weight; onTryHit fails on a Dynamaxed target
  "lowkick" -> Just [(POwn, EvBasePowerCallback, BNative NWeightPower), (POwn, EvTryHit, BNative NDynamaxTryHit)]
  "grassknot" -> Just [(POwn, EvBasePowerCallback, BNative NWeightPower), (POwn, EvTryHit, BNative NDynamaxTryHit)]
  -- heavyslam: basePowerCallback by the weight ratio; onTryHit as above
  "heavyslam" -> Just [(POwn, EvBasePowerCallback, BNative NHeavySlamPower), (POwn, EvTryHit, BNative NDynamaxTryHit)]
  -- hex: doubled against a target with a status
  "hex" -> Just [(POwn, EvBasePowerCallback, BNative NHexPower)]
  -- storedpower, powertrip: 20 more per positive stat stage of the user
  "storedpower" -> Just [(POwn, EvBasePowerCallback, BNative NStoredPower)]
  "powertrip" -> Just [(POwn, EvBasePowerCallback, BNative NStoredPower)]
  -- acrobatics: doubled with no item
  "acrobatics" -> Just [(POwn, EvBasePowerCallback, BNative NAcrobaticsPower)]
  -- risingvoltage: doubled against a grounded target in Electric Terrain
  "risingvoltage" -> Just [(POwn, EvBasePowerCallback, BNative NRisingVoltagePower)]
  -- facade: onBasePower, chainModify(2) when the user has a status other than sleep
  "facade" -> Just [(POwn, EvBasePower, BNative NFacadePower)]
  -- psyblade: onBasePower, chainModify(1.5) under Electric Terrain
  "psyblade" -> Just [(POwn, EvBasePower, BNative NPsybladePower)]
  -- expandingforce: onBasePower, chainModify(1.5) under Psychic Terrain with a grounded user; onModifyMove widens the target
  "expandingforce" -> Just [(POwn, EvBasePower, BNative NExpandingForcePower), (POwn, EvModifyMove, BNative NExpandingForceModifyMove)]
  -- ficklebeam: onBasePower, randomChance(3, 10) -> chainModify(2)
  "ficklebeam" -> Just [(POwn, EvBasePower, BNative NFickleBeamPower)]
  -- venoshock, barbbarrage: onBasePower, chainModify(2) against a poisoned target; brine: against a target at half HP or less
  "venoshock" -> Just [(POwn, EvBasePower, BNative NVenoshockPower)]
  "barbbarrage" -> Just [(POwn, EvBasePower, BNative NVenoshockPower)]
  "brine" -> Just [(POwn, EvBasePower, BNative NBrinePower)]
  -- thunder, hurricane: onModifyMove, accuracy true in rain and 50 in sun; blizzard: true in snow; bleakwindstorm: true in rain
  "thunder" -> Just [(POwn, EvModifyMove, BNative NRainAccuracyModifyMove)]
  "hurricane" -> Just [(POwn, EvModifyMove, BNative NRainAccuracyModifyMove)]
  "blizzard" -> Just [(POwn, EvModifyMove, BNative NBlizzardModifyMove)]
  "bleakwindstorm" -> Just [(POwn, EvModifyMove, BNative NBleakwindModifyMove)]
  -- weatherball: onModifyType by the weather, onModifyMove doubles the power in any weather the move knows
  "weatherball" -> Just [(POwn, EvModifyType, BNative NWeatherBallType), (POwn, EvModifyMove, BNative NWeatherBallModifyMove)]
  -- terrainpulse: onModifyType by the terrain, onModifyMove doubles the power, both for a grounded user
  "terrainpulse" -> Just [(POwn, EvModifyType, BNative NTerrainPulseType), (POwn, EvModifyMove, BNative NTerrainPulseModifyMove)]
  -- ivycudgel: onModifyType by Ogerpon's forms (no form is a species here), onPrepareHit only logs
  "ivycudgel" -> Just [(POwn, EvModifyType, BNative NIvyCudgelType), (POwn, EvPrepareHit, BNative NLogOnly)]
  -- freezedry: onEffectiveness, super effective against Water; flyingpress: adds Flying's effectiveness
  "freezedry" -> Just [(POwn, EvEffectiveness, BNative NFreezeDryEffectiveness)]
  "flyingpress" -> Just [(POwn, EvEffectiveness, BNative NFlyingPressEffectiveness)]
  -- grassyglide: onModifyPriority, +1 under Grassy Terrain for a grounded user
  "grassyglide" -> Just [(POwn, EvModifyPriority, BNative NGrassyGlidePriority)]
  -- ruination, superfang: damageCallback, half of the target's HP (at least 1)
  "ruination" -> Just [(POwn, EvDamageCallback, BNative NHalfHpDamage)]
  "superfang" -> Just [(POwn, EvDamageCallback, BNative NHalfHpDamage)]
  -- moonlight, synthesis, morningsun (data/moves.ts 12252, 18732, 12288): onHit heals by the weather; shoreup (16365): by
  -- sandstorm only
  "moonlight" -> Just [(POwn, EvHit, BNative NWeatherHeal)]
  "synthesis" -> Just [(POwn, EvHit, BNative NWeatherHeal)]
  "morningsun" -> Just [(POwn, EvHit, BNative NWeatherHeal)]
  "shoreup" -> Just [(POwn, EvHit, BNative NShoreUpHeal)]
  -- junglehealing (9863), lunarblessing (10554): onHit heals a quarter, then cures the status
  "junglehealing" -> Just [(POwn, EvHit, BNative NHealCureStatus)]
  "lunarblessing" -> Just [(POwn, EvHit, BNative NHealCureStatus)]
  -- strengthsap (18181): onHit lowers the target's Attack and heals by it
  "strengthsap" -> Just [(POwn, EvHit, BNative NStrengthSapHit)]
  -- painsplit (13133): onHit averages the two HPs
  "painsplit" -> Just [(POwn, EvHit, BNative NPainSplitHit)]
  -- Slice 4c. rapidspin (14699), mortalspin (12324): onAfterHit removes Leech Seed and the user's hazards and trapping;
  -- onAfterSubDamage does the same only while the user has HP, where a hit landed on a Substitute
  "rapidspin" -> Just [(POwn, EvAfterHit, BNative NHazardSweepAfterHit), (POwn, EvAfterSubDamage, BNative NAfterSubDamage)]
  "mortalspin" -> Just [(POwn, EvAfterHit, BNative NHazardSweepAfterHit), (POwn, EvAfterSubDamage, BNative NAfterSubDamage)]
  -- icespinner (9422): onAfterHit clears the terrain
  "icespinner" -> Just [(POwn, EvAfterHit, BNative NIceSpinnerAfterHit), (POwn, EvAfterSubDamage, BNative NAfterSubDamage)]
  -- ceaselessedge (2223), stoneaxe (18076): onAfterHit sets Spikes / Stealth Rock on the foe's side
  "ceaselessedge" -> Just [(POwn, EvAfterHit, BNative NCeaselessEdgeAfterHit), (POwn, EvAfterSubDamage, BNative NAfterSubDamage)]
  "stoneaxe" -> Just [(POwn, EvAfterHit, BNative NStoneAxeAfterHit), (POwn, EvAfterSubDamage, BNative NAfterSubDamage)]
  -- defog (3450), tidyup (19632), clearsmog (2557): onHit
  "defog" -> Just [(POwn, EvHit, BNative NDefogHit)]
  "tidyup" -> Just [(POwn, EvHit, BNative NTidyUpHit)]
  "clearsmog" -> Just [(POwn, EvHit, BNative NClearSmogHit)]
  -- courtchange (3035), haze (8162): onHitField
  "courtchange" -> Just [(POwn, EvHitField, BNative NCourtChangeHitField)]
  "haze" -> Just [(POwn, EvHitField, BNative NHazeHitField)]
  -- brickbreak (1825), psychicfangs (14065): onTryHit shatters the target's screens before the damage; ragingbull (14638) the
  -- same, and its onModifyType changes the type only for Tauros's Paldean forms
  "brickbreak" -> Just [(POwn, EvTryHit, BNative NScreenBreakTryHit)]
  "psychicfangs" -> Just [(POwn, EvTryHit, BNative NScreenBreakTryHit)]
  "ragingbull" -> Just [(POwn, EvTryHit, BNative NScreenBreakTryHit), (POwn, EvModifyType, BNative NRagingBullType)]
  -- Slice 4d. knockoff (9966): onBasePower is 1.5 against a target whose item can be taken, onAfterHit takes it
  "knockoff" -> Just [(POwn, EvBasePower, BNative NKnockOffPower), (POwn, EvAfterHit, BNative NKnockOffAfterHit)]
  -- trick (19872), switcheroo (18651): onTryImmunity (not against Sticky Hold), onHit swaps the items
  "trick" -> Just [(POwn, EvTryImmunity, BNative NTrickTryImmunity), (POwn, EvHit, BNative NTrickHit)]
  "switcheroo" -> Just [(POwn, EvTryImmunity, BNative NTrickTryImmunity), (POwn, EvHit, BNative NTrickHit)]
  -- thief (19309): onAfterHit takes the target's item when the user has none
  "thief" -> Just [(POwn, EvAfterHit, BNative NThiefAfterHit)]
  -- poltergeist (13600): onTry fails against a target with no item, onTryHit only logs
  "poltergeist" -> Just [(POwn, EvTry, BNative NPoltergeistTry), (POwn, EvTryHit, BNative NPoltergeistTryHit)]
  -- slice 9a. hyperspacefury (data/moves.ts 9165-9195): onTry, only Hoopa-Unbound can use it (the self Defense drop is a plain `self.boosts`,
  -- `breaksProtect` the hit step 'Engine.Turn.useMoveWith' runs)
  "hyperspacefury" -> Just [(POwn, EvTry, BNative NHyperspaceFuryTry)]
  -- slice 9h. bugbite (1923): onHit eats the target's berry; recycle (14831): onHit restores lastItem; fling (5738): onPrepareHit (its volatile's onUpdate
  -- is 'Engine.Event.nativeBody')
  "bugbite" -> Just [(POwn, EvHit, BNative NBugBiteHit)]
  "recycle" -> Just [(POwn, EvHit, BNative NRecycleHit)]
  "fling" -> Just [(POwn, EvPrepareHit, BNative NFlingPrepareHit)]
  -- auroraveil (830): onTry needs snow (its condition is in 'fieldCondBodies')
  "auroraveil" -> Just [(POwn, EvTry, BNative NAuroraVeilTry)]
  -- Slice 6a. teleport (19183): onTry fails it when the side cannot switch; partingshot (13179): onHit drops Attack and Special
  -- Attack and deletes the move's selfSwitch when neither dropped; chillyreception (2408): priorityChargeCallback adds its volatile
  -- (the volatile's onBeforeMove only logs)
  "teleport" -> Just [(POwn, EvTry, BNative NTeleportTry)]
  "partingshot" -> Just [(POwn, EvHit, BNative NPartingShotHit)]
  "chillyreception" -> Just [(POwn, EvPriorityChargeCallback, BNative NChillyReceptionCharge)]
  -- Slice 7a. protect (13966), spikyshield (17539), banefulbunker (985), endure (4811): onPrepareHit is `!!this.queue.willAct() &&
  -- this.runEvent('StallMove', pokemon)`, onHit adds the stall volatile (the move's own volatile is added before it)
  "protect" -> Just stallingMove
  "spikyshield" -> Just stallingMove
  "banefulbunker" -> Just stallingMove
  "endure" -> Just stallingMove
  -- slice 7d. suckerpunch (18403), thunderclap (19504): onTry reads queue.willMove(target)
  "suckerpunch" -> Just [(POwn, EvTry, BNative NSuckerPunchTry)]
  "thunderclap" -> Just [(POwn, EvTry, BNative NSuckerPunchTry)]
  -- slice 7b. substitute (18311): onTryHit fails it, onHit pays the quarter (its volatile is added just before, runMoveEffects)
  "substitute" -> Just [(POwn, EvTryHit, BNative NSubstituteTryHit), (POwn, EvHit, BNative NSubstituteHit)]
  -- slice 9b. rest (14962): onTry fails it, onHit puts the user to sleep and heals it; sleeptalk (16870): onTry needs a sleeping user, onHit
  -- picks a move (ESCAPE HATCH: sleeptalk); alluringvoice (282): the secondary's onHit confuses a target that raised a stat this turn;
  -- attract (706): onTryImmunity needs a man and a woman (its volatile is added by runMoveEffects; the condition is in 'nativeBody')
  "rest" -> Just [(POwn, EvTry, BNative NRestTry), (POwn, EvHit, BNative NRestHit)]
  "sleeptalk" -> Just [(POwn, EvTry, BNative NSleepTalkTry), (POwn, EvHit, BNative NSleepTalkHit)]
  "alluringvoice" -> Just [(POwn, EvSecondaryHit, BNative NAlluringVoiceSecondaryHit)]
  -- slice 9c. throatchop (19396): the secondary's onHit adds the move's volatile (`target.addVolatile('throatchop')`)
  "throatchop" -> Just [(POwn, EvSecondaryHit, BNative NThroatChopSecondaryHit)]
  -- slice 9g. burningjealousy (2074): the secondary's onHit burns a target that raised a stat this turn
  "burningjealousy" -> Just [(POwn, EvSecondaryHit, BNative NBurningJealousySecondaryHit)]
  "attract" -> Just [(POwn, EvTryImmunity, BNative NAttractTryImmunity)]
  -- slice 9c (data/moves.ts line in brackets). leechseed (10209): onTryImmunity keeps a Grass type out. curse (3269): onModifyMove, onTryHit and onHit
  -- split the Ghost and the other path. destinybond (3485): onPrepareHit removes the volatile and fails the move when it was there. magnetrise (10860):
  -- onTry. stockpile (17967): onTry. healbell (8246): onHit. skillswap (16594): onHit. worryseed (21063): onTryImmunity, onTryHit, onHit.
  "leechseed" -> Just [(POwn, EvTryImmunity, BNative NLeechSeedTryImmunity)]
  "curse" -> Just [(POwn, EvModifyMove, BNative NCurseModifyMove), (POwn, EvTryHit, BNative NCurseTryHit), (POwn, EvHit, BNative NCurseHit)]
  "destinybond" -> Just [(POwn, EvPrepareHit, BNative NDestinyBondPrepareHit)]
  "magnetrise" -> Just [(POwn, EvTry, BNative NMagnetRiseTry)]
  "stockpile" -> Just [(POwn, EvTry, BNative NStockpileTry)]
  "healbell" -> Just [(POwn, EvHit, BNative NHealBellHit)]
  "skillswap" -> Just [(POwn, EvHit, BNative NSkillSwapHit)]
  "worryseed" -> Just [(POwn, EvTryImmunity, BNative NWorrySeedTryImmunity), (POwn, EvTryHit, BNative NWorrySeedTryHit), (POwn, EvHit, BNative NWorrySeedHit)]
  -- slice 9d. solarbeam (data/moves.ts 17228), solarblade (17264): onTryMove (the charge turn, none in sun) and onBasePower (halved in rain, sand,
  -- hail and snow); meteorbeam (11749): onTryMove with a Special Attack boost on the charge turn; phantomforce (13312): onTryMove (its volatile is
  -- the semi-invulnerability, and its `breaksProtect` is a rule)
  "solarbeam" -> Just [(POwn, EvTryMove, BNative NSolarTryMove), (POwn, EvBasePower, BNative NSolarBasePower)]
  "solarblade" -> Just [(POwn, EvTryMove, BNative NSolarTryMove), (POwn, EvBasePower, BNative NSolarBasePower)]
  "meteorbeam" -> Just [(POwn, EvTryMove, BNative NMeteorBeamTryMove)]
  "phantomforce" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  -- slice 9e. futuresight (6397): onTry adds the futuremove slot condition; healingwish (8354), lunardance (10570): onTryHit fails without a switch target
  "futuresight" -> Just [(POwn, EvTry, BNative NFutureSightTry)]
  "healingwish" -> Just [(POwn, EvTryHit, BNative NHealingWishTryHit)]
  "lunardance" -> Just [(POwn, EvTryHit, BNative NHealingWishTryHit)]
  -- slice 9f. counter (data/moves.ts 2990), mirrorcoat (11993): beforeTurnCallback adds the volatile, damageCallback reads it, onTry fails without
  -- a recorded hit (the volatile's handlers are in 'Engine.Event.nativeBody')
  "counter" -> Just counterMove
  "mirrorcoat" -> Just counterMove
  -- endeavor (4790): damageCallback and onTryImmunity
  "endeavor" -> Just [(POwn, EvDamageCallback, BNative NEndeavorDamage), (POwn, EvTryImmunity, BNative NEndeavorTryImmunity)]
  -- the basePowerCallbacks that read the per-turn state: payback (13191), temperflare (19192), stompingtantrum (18056), avalanche (908),
  -- eruption (4894), electroball (4594), tripleaxel (20012: `20 * move.hit`)
  "payback" -> Just [(POwn, EvBasePowerCallback, BNative NPaybackPower)]
  "temperflare" -> Just [(POwn, EvBasePowerCallback, BNative NFailedMovePower)]
  "stompingtantrum" -> Just [(POwn, EvBasePowerCallback, BNative NFailedMovePower)]
  "avalanche" -> Just [(POwn, EvBasePowerCallback, BNative NAvalanchePower)]
  "eruption" -> Just [(POwn, EvBasePowerCallback, BNative NEruptionPower)]
  "electroball" -> Just [(POwn, EvBasePowerCallback, BNative NElectroBallPower)]
  "tripleaxel" -> Just [(POwn, EvBasePowerCallback, BNative NTripleAxelPower)]
  -- beatup (1150): basePowerCallback shifts `move.allies`, onModifyMove makes the list
  "beatup" -> Just [(POwn, EvBasePowerCallback, BNative NBeatUpPower), (POwn, EvModifyMove, BNative NBeatUpModifyMove)]
  -- slice 9g
  -- firstimpression (5479), upperhand (20194): onTry
  "firstimpression" -> Just [(POwn, EvTry, BNative NFirstImpressionTry)]
  "upperhand" -> Just [(POwn, EvTry, BNative NUpperHandTry)]
  -- highjumpkick (8904), axekick (931), supercellslam (18452): onMoveFail costs the user half its maximum HP; steelbeam (17883): round(maxhp / 2)
  "highjumpkick" -> Just [(POwn, EvMoveFail, BNative NCrashMoveFail)]
  "axekick" -> Just [(POwn, EvMoveFail, BNative NCrashMoveFail)]
  "supercellslam" -> Just [(POwn, EvMoveFail, BNative NCrashMoveFail)]
  "steelbeam" -> Just [(POwn, EvMoveFail, BNative NSteelBeamMoveFail)]
  -- mistyexplosion (12142): onBasePower under Misty Terrain
  "mistyexplosion" -> Just [(POwn, EvBasePower, BNative NMistyExplosionPower)]
  -- bellydrum (1216), takeheart (18936): onHit; clangoroussoul (2501): onTry, onTryHit, onHit
  "bellydrum" -> Just [(POwn, EvHit, BNative NBellyDrumHit)]
  "takeheart" -> Just [(POwn, EvHit, BNative NTakeHeartHit)]
  "clangoroussoul" -> Just [(POwn, EvTry, BNative NClangorousTry), (POwn, EvTryHit, BNative NClangorousTryHit), (POwn, EvHit, BNative NClangorousHit)]
  -- growth (7866): onModifyMove; sparklingaria (17361): onAfterMove
  "growth" -> Just [(POwn, EvModifyMove, BNative NGrowthModifyMove)]
  "sparklingaria" -> Just [(POwn, EvAfterMove, BNative NSparklingAriaAfterMove)]
  -- slice 10c. pluck (13444): onHit, Bug Bite's body; incinerate (9529): onHit takes a berry or a gem; belch (1197): onDisableMove and onTry read
  -- `ateBerry`; stuffcheeks (18259): onDisableMove and onTry need a berry, onHit; teatime (19042): onHitField
  "pluck" -> Just [(POwn, EvHit, BNative NBugBiteHit)]
  "incinerate" -> Just [(POwn, EvHit, BNative NIncinerateHit)]
  "belch" -> Just [(POwn, EvTry, BNative NBelchTry), (POwn, EvDisableMove, BNative NBelchDisableMove)]
  "stuffcheeks" -> Just [(POwn, EvTry, BNative NStuffCheeksTry), (POwn, EvDisableMove, BNative NStuffCheeksDisableMove), (POwn, EvHit, BNative NStuffCheeksHit)]
  "teatime" -> Just [(POwn, EvHitField, BNative NTeatimeHitField)]
  -- slice 10f (data/moves.ts line in brackets). The two-turn moves: bounce (340), dig, dive, fly (5900), freezeshock (6184), iceburn (9324) have 9d's generic
  -- @onTryMove@ (Phantom Force's body: the volatile of the move's own id is the charge); electroshot (4636) is Meteor Beam's with a rain skip.
  "bounce" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "dig" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  -- (dive's onTryMove also changes a Cramorant with Gulp Missile to its Gulping or Gorging forme (`attacker.formeChange(forme, move)`, data/moves.ts 3764-3768): 'Engine.Dispatch.moveTryMove')
  "dive" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "fly" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "freezeshock" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "iceburn" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "electroshot" -> Just [(POwn, EvTryMove, BNative NElectroShotTryMove)]
  -- gravapple (7737): onBasePower; echoedvoice (4409): onTryMove adds the pseudo-weather, basePowerCallback reads it
  "gravapple" -> Just [(POwn, EvBasePower, BNative NGravAppleBasePower)]
  "echoedvoice" -> Just [(POwn, EvTryMove, BNative NEchoedVoiceTryMove), (POwn, EvBasePowerCallback, BNative NEchoedVoicePower)]
  -- focuspunch (5963): priorityChargeCallback adds the volatile, beforeMoveCallback stops a move whose volatile lost its focus; beakblast (1119): the same
  -- callback, and onAfterMove removes the volatile
  "focuspunch" -> Just [(POwn, EvPriorityChargeCallback, BNative NFocusPunchPriorityCharge), (POwn, EvBeforeMoveCallback, BNative NFocusPunchBeforeMove)]
  "beakblast" -> Just [(POwn, EvPriorityChargeCallback, BNative NBeakBlastPriorityCharge), (POwn, EvAfterMove, BNative NBeakBlastAfterMove)]
  -- allyswitch (302): onPrepareHit adds the volatile, onHit always fails in singles; burningbulwark (202) and detect (3529): the protect family's pair
  "allyswitch" -> Just [(POwn, EvPrepareHit, BNative NAllySwitchPrepareHit), (POwn, EvHit, BNative NAllySwitchHit)]
  "burningbulwark" -> Just stallingMove
  "detect" -> Just stallingMove
  -- disable (3651): onTryHit; lockon (10401): onTryHit and onHit; followme (6045): onTry (`activePerHalf > 1`: always false in singles);
  -- furycutter (6311): basePowerCallback
  "disable" -> Just [(POwn, EvTryHit, BNative NDisableTryHit)]
  "lockon" -> Just [(POwn, EvTryHit, BNative NLockOnTryHit), (POwn, EvHit, BNative NLockOnHit)]
  "followme" -> Just [(POwn, EvTry, BNative NFollowMeTry)]
  "furycutter" -> Just [(POwn, EvBasePowerCallback, BNative NFuryCutterPower)]
  -- slice 10g (data/moves.ts, the line is the move's). meanlook (11499): onTryImmunity, onHit; spiritshackle (17627): the secondary's onHit; noretreat (12797): onTry
  -- (its volatile is the move's own); perishsong (13238): onHitField; yawn (21144): onTryHit; uproar (20217): onTryHit; rollout (15368): basePowerCallback,
  -- onModifyMove, onAfterMove; quickguard (14494), wideguard (20815): onTry, onHitSide; magneticflux (10833): onHitSide; silktrap (16409): the stalling move's
  -- onPrepareHit and onHit
  "meanlook" -> Just [(POwn, EvTryImmunity, BNative NMeanLookTryImmunity), (POwn, EvHit, BNative NMeanLookHit)]
  "spiritshackle" -> Just [(POwn, EvSecondaryHit, BNative NSpiritShackleSecondaryHit)]
  "noretreat" -> Just [(POwn, EvTry, BNative NNoRetreatTry)]
  "perishsong" -> Just [(POwn, EvHitField, BNative NPerishSongHitField)]
  "yawn" -> Just [(POwn, EvTryHit, BNative NYawnTryHit)]
  "uproar" -> Just [(POwn, EvTryHit, BNative NUproarTryHit)]
  "rollout" -> Just [(POwn, EvBasePowerCallback, BNative NRolloutPower), (POwn, EvModifyMove, BNative NRolloutModifyMove), (POwn, EvAfterMove, BNative NRolloutAfterMove)]
  "quickguard" -> Just [(POwn, EvTry, BNative NSideGuardTry), (POwn, EvHitSide, BNative NSideGuardHitSide)]
  "wideguard" -> Just [(POwn, EvTry, BNative NSideGuardTry), (POwn, EvHitSide, BNative NSideGuardHitSide)]
  "magneticflux" -> Just [(POwn, EvHitSide, BNative NMagneticFluxHitSide)]
  "silktrap" -> Just stallingMove
  -- slice 10h (data/moves.ts line in brackets). acupressure (137): onHit. conversion (2798), conversion2 (2817), forestscurse (6131), magicpowder (10745), soak (17190):
  -- onHit (the type moves). doodle (3819), entrainment (4865: onTryHit, onHit), roleplay (15328: onTryHit, onHit), simplebeam (16486: onTryHit, onHit): the ability
  -- moves. gastroacid (6432): onTryHit (its volatile is in 'nativeBody'). guardsplit (7955), powersplit (13764), speedswap (17434), guardswap (7978), heartswap
  -- (8453): onHit. lastresort (10073): onTry. mimic (11848), sketch (16557): onHit. powertrick (13816): none of its own (the volatile is in nativeBody). ragefist (14588): basePowerCallback.
  -- reflecttype (14888): onHit. retaliate (15000): onBasePower. terablast (19211): basePowerCallback, onModifyType, onModifyMove, onPrepareHit (log only).
  -- terastarstorm (19247): onModifyType, onModifyMove. doubleshock (3951): onTryMove, self.onHit.
  "acupressure" -> Just [(POwn, EvHit, BNative NAcupressureHit)]
  "conversion" -> Just [(POwn, EvHit, BNative NConversionHit)]
  "conversion2" -> Just [(POwn, EvHit, BNative NConversion2Hit)]
  "forestscurse" -> Just [(POwn, EvHit, BNative NForestsCurseHit)]
  "magicpowder" -> Just [(POwn, EvHit, BNative NMagicPowderHit)]
  "soak" -> Just [(POwn, EvHit, BNative NSoakHit)]
  "doodle" -> Just [(POwn, EvHit, BNative NDoodleHit)]
  "entrainment" -> Just [(POwn, EvTryHit, BNative NEntrainmentTryHit), (POwn, EvHit, BNative NEntrainmentHit)]
  "roleplay" -> Just [(POwn, EvTryHit, BNative NRolePlayTryHit), (POwn, EvHit, BNative NRolePlayHit)]
  "simplebeam" -> Just [(POwn, EvTryHit, BNative NSimpleBeamTryHit), (POwn, EvHit, BNative NSimpleBeamHit)]
  "gastroacid" -> Just [(POwn, EvTryHit, BNative NGastroAcidTryHit)]
  "guardsplit" -> Just [(POwn, EvHit, BNative NGuardSplitHit)]
  "powersplit" -> Just [(POwn, EvHit, BNative NPowerSplitHit)]
  "speedswap" -> Just [(POwn, EvHit, BNative NSpeedSwapHit)]
  "guardswap" -> Just [(POwn, EvHit, BNative NGuardSwapHit)]
  "heartswap" -> Just [(POwn, EvHit, BNative NHeartSwapHit)]
  "lastresort" -> Just [(POwn, EvTry, BNative NLastResortTry)]
  "mimic" -> Just [(POwn, EvHit, BNative NMimicHit)]
  "sketch" -> Just [(POwn, EvHit, BNative NSketchHit)]
  "ragefist" -> Just [(POwn, EvBasePowerCallback, BNative NRageFistPower)]
  "reflecttype" -> Just [(POwn, EvHit, BNative NReflectTypeHit)]
  "retaliate" -> Just [(POwn, EvBasePower, BNative NRetaliatePower)]
  "terablast" -> Just [(POwn, EvBasePowerCallback, BNative NTeraBlastPower), (POwn, EvModifyType, BNative NTeraBlastType), (POwn, EvModifyMove, BNative NTeraBlastModifyMove), (POwn, EvPrepareHit, BNative NLogOnly)]
  "terastarstorm" -> Just [(POwn, EvModifyType, BNative NTeraStarStormType), (POwn, EvModifyMove, BNative NTeraStarStormModifyMove)]
  "doubleshock" -> Just [(POwn, EvTryMove, BNative NDoubleShockTryMove), (POwn, EvSelfHit, BNative NDoubleShockSelfHit)]
  -- slice 10i. aurawheel (775): onTry and onModifyType; relicsong (14939): onAfterMoveSecondarySelf
  "aurawheel" -> Just [(POwn, EvTry, BNative NAuraWheelTry), (POwn, EvModifyType, BNative NAuraWheelType)]
  "relicsong" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NRelicSongAfterMoveSecondarySelf)]
  -- slice 10j (data/moves.ts line in brackets; the lane notes are local/research/slice10/laneC0.md)
  -- the base power callbacks: assurance (643), crushgrip (3247), hardpress (8143), flail (5535), gyroball (8053), heatcrash (8482: heavyslam's two bodies), dragonenergy
  -- (4139: eruption's), infernalparade (9548: hex's)
  "assurance" -> Just [(POwn, EvBasePowerCallback, BNative NAssurancePower)]
  "crushgrip" -> Just [(POwn, EvBasePowerCallback, BNative NCrushGripPower)]
  "hardpress" -> Just [(POwn, EvBasePowerCallback, BNative NHardPressPower)]
  "flail" -> Just [(POwn, EvBasePowerCallback, BNative NFlailPower)]
  "gyroball" -> Just [(POwn, EvBasePowerCallback, BNative NGyroBallPower)]
  -- (Heat Crash's `minimize` flag (it hits a Minimize user for double, battle-actions.ts modifyDamage) is read by Minimize's own handler, accepted)
  "heatcrash" -> Just [(POwn, EvBasePowerCallback, BNative NHeavySlamPower), (POwn, EvTryHit, BNative NDynamaxTryHit)]
  "dragonenergy" -> Just [(POwn, EvBasePowerCallback, BNative NEruptionPower)]
  "infernalparade" -> Just [(POwn, EvBasePowerCallback, BNative NHexPower)]
  -- the onBasePower handlers: collisioncourse (2628), electrodrift (4616), lashout (10055)
  "collisioncourse" -> Just [(POwn, EvBasePower, BNative NSuperEffectivePower)]
  "electrodrift" -> Just [(POwn, EvBasePower, BNative NSuperEffectivePower)]
  "lashout" -> Just [(POwn, EvBasePower, BNative NLashOutPower)]
  -- fakeout (5093): onTry is firstimpression's; afteryou (195): onHit; celebrate (2250): onTryHit only logs; darkvoid (3358): onTry; comeuppance (2684): damageCallback and onTry
  -- (its onModifyTarget is filtered in 'Engine.Dex.effectFor'); covet (3102): onAfterHit is thief's; finalgambit (5307): damageCallback; fellstinger (5208):
  -- onAfterMoveSecondarySelf; falseswipe (5145): onDamage
  "fakeout" -> Just [(POwn, EvTry, BNative NFirstImpressionTry)]
  "afteryou" -> Just [(POwn, EvHit, BNative NAfterYouHit)]
  "celebrate" -> Just [(POwn, EvTryHit, BNative NLogOnly)]
  "darkvoid" -> Just [(POwn, EvTry, BNative NDarkVoidTry)]
  "comeuppance" -> Just [(POwn, EvDamageCallback, BNative NComeuppanceDamage), (POwn, EvTry, BNative NComeuppanceTry)]
  "covet" -> Just [(POwn, EvAfterHit, BNative NThiefAfterHit)]
  "finalgambit" -> Just [(POwn, EvDamageCallback, BNative NFinalGambitDamage)]
  "fellstinger" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NFellStingerAfterMoveSecondarySelf)]
  "falseswipe" -> Just [(POwn, EvDamage, BNative NFalseSwipeDamage)]
  -- filletaway (5280): onTry, onTryHit (clangoroussoul's), onHit; floralhealing (5824), healpulse (8405): onHit; judgment (9825): onModifyType; dreameater (4256): onTryImmunity;
  -- eeriespell (4464), direclaw (3632): the secondary's onHit
  "filletaway" -> Just [(POwn, EvTry, BNative NFilletAwayTry), (POwn, EvTryHit, BNative NClangorousTryHit), (POwn, EvHit, BNative NFilletAwayHit)]
  "floralhealing" -> Just [(POwn, EvHit, BNative NFloralHealingHit)]
  "healpulse" -> Just [(POwn, EvHit, BNative NHealPulseHit)]
  "judgment" -> Just [(POwn, EvModifyType, BNative NJudgmentType)]
  "dreameater" -> Just [(POwn, EvTryImmunity, BNative NDreamEaterTryImmunity)]
  "eeriespell" -> Just [(POwn, EvSecondaryHit, BNative NEerieSpellSecondaryHit)]
  "direclaw" -> Just [(POwn, EvSecondaryHit, BNative NDireClawSecondaryHit)]
  -- doomdesire (3852): onTry is futuresight's (the native reads the move's id)
  "doomdesire" -> Just [(POwn, EvTry, BNative NFutureSightTry)]
  -- helpinghand (8579), happyhour (8109): the onTryHit that singles never runs ('Engine.Dex.effectFor' filters it by name), so no body
  "helpinghand" -> Just []
  "happyhour" -> Just []
  -- firepledge (5385), grasspledge (7584): basePowerCallback, onPrepareHit and onModifyMove run in singles and find nothing to combine with
  "firepledge" -> Just pledgeMove
  "grasspledge" -> Just pledgeMove
  -- slice 10k (data/moves.ts line in brackets). The basePowerCallbacks: lastrespects (10098), reversal (15082), spitup (17669), triplekick (20044); waterspout (20668) is
  -- eruption's; watershuriken (20613) returns `move.basePower` (its Greninja-Ash clause needs a forme that is no Gen 9 forme), and waterpledge (20525) too (its
  -- combination clause needs an ally's Fire or Grass Pledge): no body changes the power
  "lastrespects" -> Just [(POwn, EvBasePowerCallback, BNative NLastRespectsPower)]
  "reversal" -> Just [(POwn, EvBasePowerCallback, BNative NReversalPower)]
  "triplekick" -> Just [(POwn, EvBasePowerCallback, BNative NTripleKickPower)]
  "waterspout" -> Just [(POwn, EvBasePowerCallback, BNative NEruptionPower)]
  "watershuriken" -> Just [(POwn, EvBasePowerCallback, BNative NLogOnly)]
  -- waterpledge: basePowerCallback, onPrepareHit (looks for an ally's Fire or Grass Pledge in the queue: none in singles) and onModifyMove (a `sourceEffect` of a
  -- combined pledge: none) change nothing in singles
  "waterpledge" -> Just [(POwn, EvBasePowerCallback, BNative NLogOnly), (POwn, EvPrepareHit, BNative NLogOnly), (POwn, EvModifyMove, BNative NLogOnly)]
  -- metalburst (11665): damageCallback and onTry; its onModifyTarget (runEvent 'ModifyTarget', battle-actions.ts 480) only sets the target to the foe that hit the user,
  -- which in singles is the foe already (filtered by name in 'Engine.Dex.effectFor', as Counter's onRedirectTarget)
  "metalburst" -> Just [(POwn, EvDamageCallback, BNative NMetalBurstDamage), (POwn, EvTry, BNative NMetalBurstTry)]
  -- orderup (13045): onAfterMoveSecondarySelf returns at once without the `commanded` volatile, which only Commander adds, with an ally Dondozo
  "orderup" -> Just [(POwn, EvAfterMoveSecondarySelf, BNative NLogOnly)]
  -- photongeyser (13341): onModifyMove; revelationdance (15038): onModifyType
  "photongeyser" -> Just [(POwn, EvModifyMove, BNative NPhotonGeyserModifyMove)]
  "revelationdance" -> Just [(POwn, EvModifyType, BNative NRevelationDanceType)]
  -- pollenpuff (13567): onTryHit, onTryMove and onHit all test `source.isAlly(target)`, false in singles
  "pollenpuff" -> Just [(POwn, EvTryHit, BNative NLogOnly), (POwn, EvTryMove, BNative NLogOnly), (POwn, EvHit, BNative NLogOnly)]
  -- powerswap (13787), psychup (14216), quash (14459), spite (17646), topsyturvy (19662): onHit
  "powerswap" -> Just [(POwn, EvHit, BNative NPowerSwapHit)]
  "psychup" -> Just [(POwn, EvHit, BNative NPsychUpHit)]
  "quash" -> Just [(POwn, EvHit, BNative NQuashHit)]
  "spite" -> Just [(POwn, EvHit, BNative NSpiteHit)]
  "topsyturvy" -> Just [(POwn, EvHit, BNative NTopsyTurvyHit)]
  -- ragepowder (14603): onTry (its volatile's onFoeRedirectTarget never runs in singles)
  "ragepowder" -> Just [(POwn, EvTry, BNative NRagePowderTry)]
  -- sandsearstorm (15682), wildboltstorm (20859): bleakwindstorm's onModifyMove
  "sandsearstorm" -> Just [(POwn, EvModifyMove, BNative NBleakwindModifyMove)]
  "wildboltstorm" -> Just [(POwn, EvModifyMove, BNative NBleakwindModifyMove)]
  -- shadowforce (16077), skyattack (16655): phantomforce's onTryMove
  "shadowforce" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  "skyattack" -> Just [(POwn, EvTryMove, BNative NPhantomForceTryMove)]
  -- shellsidearm (16218): onModifyMove; onPrepareHit, onHit and onAfterSubDamage only hint (`!source.isAlly(target)`: log lines)
  "shellsidearm" -> Just [(POwn, EvModifyMove, BNative NShellSideArmModifyMove), (POwn, EvPrepareHit, BNative NLogOnly), (POwn, EvHit, BNative NShellSideArmHint), (POwn, EvAfterSubDamage, BNative NShellSideArmHint)]
  -- snore (17156): onTry is sleeptalk's
  "snore" -> Just [(POwn, EvTry, BNative NSleepTalkTry)]
  -- spitup (17669): basePowerCallback, onTry, onAfterMove; swallow (18580): onTry (the same test), onHit
  "spitup" -> Just [(POwn, EvBasePowerCallback, BNative NSpitUpPower), (POwn, EvTry, BNative NSpitUpTry), (POwn, EvAfterMove, BNative NSpitUpAfterMove)]
  "swallow" -> Just [(POwn, EvTry, BNative NSpitUpTry), (POwn, EvHit, BNative NSwallowHit)]
  -- splash (17692): onTry (Gravity), onTryHit (log)
  "splash" -> Just [(POwn, EvTry, BNative NSplashTry), (POwn, EvTryHit, BNative NLogOnly)]
  -- steelroller (17900): onTry, onHit and onAfterSubDamage
  "steelroller" -> Just [(POwn, EvTry, BNative NSteelRollerTry), (POwn, EvHit, BNative NSteelRollerHit), (POwn, EvAfterSubDamage, BNative NSteelRollerHit)]
  -- triattack (19852): the secondary's onHit
  "triattack" -> Just [(POwn, EvSecondaryHit, BNative NTriAttackSecondaryHit)]
  -- slice 10x
  -- revivalblessing (15115): onTryHit fails without a fainted member (the slot condition and the selfSwitch request are rules and the turn loop's)
  "revivalblessing" -> Just [(POwn, EvTryHit, BNative NRevivalBlessingTryHit)]
  -- transform (19835): onHit transforms the user into the target (ESCAPE HATCH: transform); instruct (9646): onHit queues the target's last move (ESCAPE HATCH: instruct)
  "transform" -> Just [(POwn, EvHit, BNative NTransformHit)]
  "instruct" -> Just [(POwn, EvHit, BNative NInstructHit)]
  -- copycat (2852): onHit calls the battle's last move (ESCAPE HATCH: copycat)
  "copycat" -> Just [(POwn, EvHit, BNative NCopycatHit)]
  -- fusionbolt (6359), fusionflare (6378): onBasePower reads `battle.lastSuccessfulMoveThisTurn`
  "fusionbolt" -> Just [(POwn, EvBasePower, BNative NFusionPower)]
  "fusionflare" -> Just [(POwn, EvBasePower, BNative NFusionPower)]
  -- slice 10z (data/moves.ts, the line is the move's). block (1511): onTryImmunity, onHit, Mean Look's (11499); jawlock (9794): onHit; burnup (2095): onTryMove and self.onHit,
  -- doubleshock's (3951) with Fire; holdback (8921): onDamage, falseswipe's (5145); corrosivegas (2917): onHit; round (15502): basePowerCallback, onTry; present (13924):
  -- onModifyMove; batonpass (1092): onHit and self.onHit (`skipPursuit`, which 'Engine.Turn.switchRequests' reads off the flag); shedtail (16165): onTryHit, onHit and self.onHit;
  -- metronome (11794): onHit (ESCAPE HATCH: metronome's call)
  "block" -> Just [(POwn, EvTryImmunity, BNative NMeanLookTryImmunity), (POwn, EvHit, BNative NMeanLookHit)]
  "jawlock" -> Just [(POwn, EvHit, BNative NJawLockHit)]
  "burnup" -> Just [(POwn, EvTryMove, BNative NDoubleShockTryMove), (POwn, EvSelfHit, BNative NDoubleShockSelfHit)]
  "holdback" -> Just [(POwn, EvDamage, BNative NFalseSwipeDamage)]
  "corrosivegas" -> Just [(POwn, EvHit, BNative NCorrosiveGasHit)]
  "round" -> Just [(POwn, EvBasePowerCallback, BNative NRoundPower), (POwn, EvTry, BNative NRoundTry)]
  "present" -> Just [(POwn, EvModifyMove, BNative NPresentModifyMove)]
  "batonpass" -> Just [(POwn, EvHit, BNative NBatonPassHit)]
  "shedtail" -> Just [(POwn, EvTryHit, BNative NShedTailTryHit), (POwn, EvHit, BNative NShedTailHit)]
  "metronome" -> Just [(POwn, EvHit, BNative NMetronomeHit)]
  _ -> Nothing
  where
    -- slice 9f: the handlers counter and mirrorcoat share
    counterMove =
      [ (POwn, EvBeforeTurnCallback, BNative NCounterBeforeTurn), (POwn, EvDamageCallback, BNative NCounterDamage)
      , (POwn, EvTry, BNative NCounterTry) ]
    -- slice 10j: the handlers the two pledge moves share
    pledgeMove = [(POwn, EvBasePowerCallback, BNative NPledgeBasePower), (POwn, EvPrepareHit, BNative NPledgeNoop), (POwn, EvModifyMove, BNative NPledgeNoop)]
    -- slice 7a: the handlers the four moves share
    stallingMove = [(POwn, EvPrepareHit, BNative NStallPrepareHit), (POwn, EvHit, BNative NStallHit)]

-- | slice 7e: the handlers every Choice item has (data/items.ts 971-1040): onStart, onModifyMove, and the 1.5 stat boost of its stat.
choiceItem :: EventId -> [(Prefix, EventId, Body)]
choiceItem statEvent =
  [ (POwn, EvStart, BNative NChoiceItemStart)
  , (POwn, EvModifyMove, BNative NChoiceItemModifyMove)
  , (POwn, statEvent, BRule (RChainModify 3 2 [])) ]

-- | slice 10c. Unnerve's handlers (abilities.ts 5260-5277: @onStart@ (switch-in priority 1), @onEnd@, @onFoeTryEatItem@). As One (Glastrier) and (Spectrier) (249, 273) run the
-- same three; 10i's entries for them append @onSourceAfterFaint@ (Chilling Neigh and Grim Neigh) to this list. The state is the ability state's 'esA'.
-- As One (Glastrier) and (Spectrier) (slice 10i) are @unnerveHandlers ++ [(PSource, EvAfterFaint, ...)]@.
unnerveHandlers :: [(Prefix, EventId, Body)]
unnerveHandlers =
  [ (POwn, EvStart, BNative NUnnerveStart), (POwn, EvEnd, BNative NUnnerveEnd), (PFoe, EvTryEatItem, BNative NUnnerveFoeTryEatItem) ]
