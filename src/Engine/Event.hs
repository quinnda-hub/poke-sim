{-# LANGUAGE DeriveGeneric, OverloadedStrings #-}
-- | The vocabulary of the event dispatcher (docs/handlers.md sections 1-3): events, effects, handler metadata
-- and handler bodies, as plain data. The dispatcher itself is "Engine.Dispatch".
module Engine.Event
  ( -- * Events
    EventId (..)
  , SortKind (..)
  , eventSort
  , eventPrefixed
  , eventFastExit
  , eventName
  , Prefix (..)
  , prefixName
  , parseHandlerName
    -- * Effects
  , CondId (..)
  , condName
  , condByName
  , moveVolatile -- slice 9c
  , pendingCondIds -- slice 10 base
  , lockVolatiles
  , EffectKind (..)
  , ownPrefix
  , EffectKey (..)
    -- * Handlers
  , HandlerSpec (..)
  , Body (..)
  , HandlerRule (..)
  , RuleCond (..)
  , NativeId (..)
  , AbsorbKind (..) -- slice 10a
  , HitBoostKind (..)
  , AccuracyKind (..)
  , RuinStat (..)
  , PowerFlag (..)
  , SourceDamageKind (..)
  , Relay (..)
  , MoveEdit (..)
  , relayTruthy
  , nativeBody
    -- * Sort keys
  , speedScale
  , priorityScale
  , SortKey (..)
  , compareKey
  , compareLeftToRight
  , compareRedirect
  ) where

import qualified Data.Text as T
import GHC.Generics (Generic)

import Engine.Rule (BoostStat, Effect (..), MoveFlag, Secondary, VolRow (..), volatileRows)

-- ---------------------------------------------------------------------------
-- Events

-- | The Showdown events the engine runs. An event is added only when a handler that the engine supports needs it
-- (docs/handlers.md section 1).
data EventId
  = EvBeforeMove
  | EvResidual
  | EvModifySpe
  | EvSwitchIn
  | EvStart
  | EvModifyMove
  | EvDamagingHit
  | EvAfterMoveSecondary
  | EvBasePower
  | EvModifyAtk
  | EvModifySpA
  | EvModifyDef
  | EvModifySpD
  | EvModifyDamage
  | EvAfterMoveSecondarySelf
  | EvDisableMove
  | EvUpdate
  | EvBeforeTurn
  | EvRestart
  -- ^ @SideRestart@ / @FieldRestart@ (the handler is @onSideRestart@, prefix 'PSide').
  | EvPrepareHit
  | EvTryHitSide
  | EvTryHitField
  | EvEnd
  -- ^ @SideEnd@ / @FieldEnd@ (the handler is @onSideEnd@ / @onFieldEnd@).
  | EvDurationCallback
  -- ^ Not an event: the export lists a condition's @durationCallback@ as a handler, and the engine keeps it as the
  -- handler @(POwn, EvDurationCallback)@, run where side.ts @addSideCondition@ and field.ts @addPseudoWeather@ call it.
  | EvWeather
  -- ^ @Weather@ (@eachEvent('Weather')@ from a weather's @onFieldResidual@): the handler @onWeather@ of sandstorm.
  | EvWeatherChange
  | EvWeatherModifyDamage
  -- ^ @priorityEvent('WeatherModifyDamage', attacker, defender, move, damage)@ in @modifyDamage@.
  | EvImmunity
  -- ^ @runEvent('Immunity', pokemon, null, null, type)@ in @runStatusImmunity@; the relay value is the type or status key.
  | EvSetWeather
  | EvTryHit
  -- ^ @runEvent('TryHit', targets, pokemon, move)@ (battle-actions.ts @hitStepTryHitEvent@): step 1 of @trySpreadMoveHit@.
  | EvSetStatus
  -- ^ @runEvent('SetStatus', pokemon, source, effect, status)@ in @setStatus@; the relay value is the status id.
  | EvTryAddVolatile
  -- ^ @runEvent('TryAddVolatile', pokemon, source, effect, status)@ in @addVolatile@; the relay value is the volatile id.
  | EvTerrainChange
  | EvUseItem
  -- ^ @runEvent('UseItem', pokemon, null, null, item)@ in @useItem@ (pokemon.ts 1844).
  | EvAfterUseItem
  -- ^ @runEvent('AfterUseItem', pokemon, null, null, item)@ in @useItem@ (1867): Unburden.
  | EvTakeItem
  -- ^ @runEvent('TakeItem', pokemon, source, null, item)@ in @takeItem@ (pokemon.ts 1878): Booster Energy (Paradox holders keep
  -- it) and Unburden (adds its volatile). Also @singleEvent('TakeItem', item, ...)@ on the item alone (Knock Off's @BasePower@,
  -- Trick, Switcheroo, Thief).
  | EvModifyType
  -- ^ @singleEvent('ModifyType', move, ...)@ then @runEvent('ModifyType', pokemon, target, move, move)@ in @useMoveInner@
  -- (battle-actions.ts 494, 497). A move's own handler and, since slice 8e, an ability's (Liquid Voice): the relay value is the move's type id.
  | EvEffectiveness
  -- ^ @singleEvent('Effectiveness', move, null, pokemon, type, move, typeMod)@ then @runEvent('Effectiveness', ...)@ in
  -- @runEffectiveness@ (pokemon.ts 2237-2238), once per defending type. Only a move's own handler is supported.
  | EvModifyPriority
  -- ^ @singleEvent('ModifyPriority', move, ...)@ then @runEvent('ModifyPriority', ...)@ in @getActionSpeed@ (battle.ts
  -- 2699-2700). A move's own handler and, since slice 8e, an ability's (Prankster).
  | EvBasePowerCallback
  -- ^ Not an event: a move's @basePowerCallback@, called directly by @getDamage@ (battle-actions.ts 1676). The export
  -- lists it as the handler @basePowerCallback@ and the engine keeps it as @(POwn, EvBasePowerCallback)@, as it does
  -- @durationCallback@.
  | EvDamageCallback
  -- ^ Not an event: a move's @damageCallback@, called directly by @getDamage@ (battle-actions.ts 1665).
  | EvHit
  -- ^ @singleEvent('Hit', moveData, {}, target, source, move)@ in @runMoveEffects@ (battle-actions.ts 1338), then
  -- @runEvent('Hit', target, source, move)@ (1342). Only a move's own @onHit@ is supported.
  | EvType
  -- ^ @runEvent('Type', pokemon, null, null, pokemon.types)@ in @getTypes@ (pokemon.ts 2165): every read of a Pokemon's
  -- types. Only the Roost volatile listens to it; 'Engine.Damage.monTypes' is the pure form of the event.
  | EvTry
  -- ^ @singleEvent('Try', move, null, pokemon, target, move)@ in @tryMoveHit@ (battle-actions.ts 889) and @trySpreadMoveHit@
  -- (656): the move's own @onTry@, whose falsy result fails the move (Aurora Veil). Only a move's own handler is supported.
  | EvAfterHit
  -- ^ @singleEvent('AfterHit', moveData, {}, target, pokemon, move)@ in @spreadMoveHit@ (battle-actions.ts 1186), once per
  -- damaged target after @DamagingHit@, while the user has HP. Only a move's own handler is supported.
  | EvAfterSubDamage
  -- ^ The move's @onAfterSubDamage@: Showdown runs it where a hit lands on a Substitute (@singleEvent('AfterSubDamage', ...)@ in
  -- substitute's @onTryPrimaryHit@, data/moves.ts 18375), then @runEvent('AfterSubDamage', target, source, move, damage)@ (18376).
  | EvTryImmunity
  -- ^ @singleEvent('TryImmunity', move, {}, target, pokemon, move)@ in @hitStepTryImmunity@ (battle-actions.ts 739): the move's
  -- own @onTryImmunity@ (Trick, Switcheroo), whose falsy result makes the target immune. Only a move's own handler is supported.
  | EvHitField
  -- ^ @singleEvent('HitField', moveData, {}, target, source, move)@ in @runMoveEffects@ (battle-actions.ts 1328-1331), for a
  -- move with target @all@. Only a move's own handler is supported.
  | EvAfterTerastallization
  -- ^ @runEvent('AfterTerastallization', pokemon)@ at the end of @terastallize@ (battle-actions.ts 2024). No supported effect
  -- listens to it, but the event point keeps its (draw-free, with fewer than two handlers) sort.
  | EvSwitchOut
  -- ^ @runEvent('SwitchOut', oldActive)@ in @switchIn@ (battle-actions.ts 100): every switch-out of a Pokemon with HP, after
  -- @runPursuitActivation@. No supported effect listens until Regenerator and Natural Cure (slice 6c), but the event point keeps
  -- its (draw-free, with fewer than two handlers) sort.
  | EvDragOut
  -- ^ @runEvent('DragOut', target, source, move)@ in @forceSwitch@ (battle-actions.ts 1418, @spreadMoveHit@ step 6), and
  -- @runEvent('DragOut', oldActive)@ in @dragIn@ (battle-actions.ts 222), with no source or move. No supported effect listens
  -- (Suction Cups, Guard Dog and Ingrain are not supported), but the event points keep their (draw-free, with fewer than two
  -- handlers) sort.
  | EvPriorityChargeCallback
  -- ^ Not an event: a move's @priorityChargeCallback@, called directly by the @priorityChargeMove@ action (battle.ts 2793-2798).
  -- The export lists it as the handler @priorityChargeCallback@ and the engine keeps it as @(POwn, EvPriorityChargeCallback)@,
  -- as it does @durationCallback@.
  | EvAfterBoost
  -- ^ @runEvent('AfterBoost', target, source, effect, boost)@ at the end of @battle.boost@ (battle.ts 2098), once the boost is past the
  -- early returns, with the capped table ('RBoosts'). Eject Pack (slice 6d).
  | EvUse
  -- ^ @singleEvent('Use', item, itemState, pokemon, source, sourceEffect)@ in @useItem@ (pokemon.ts 1859), after the item's @boosts@ and
  -- before the item and its state are cleared. Eject Pack (slice 6d).
  | EvAfterMove
  -- ^ @singleEvent('AfterMove', move, null, pokemon, target, move)@ then @runEvent('AfterMove', pokemon, target, move)@ in @runMove@
  -- (battle-actions.ts 367-368), after @useMove@. Eject Pack's @onAnyAfterMove@ (slice 6d).
  -- slice 7a
  | EvStallMove
  -- ^ @runEvent('StallMove', pokemon)@ in the @onPrepareHit@ of Protect, Spiky Shield, Baneful Bunker and Endure (data/moves.ts 13978 and
  -- the like), when the user is not the last to act: the @stall@ volatile's @onStallMove@ draws @randomChance(1, counter)@.
  | EvDamage
  -- ^ @runEvent('Damage', target, source, effect, damage, true)@ in @spreadDamage@ (battle.ts 2146), after the damage is clamped to at least 1
  -- and before it is dealt. Endure's @onDamage@ (priority -10). Run for a move's damage; see 'Engine.Turn.hitMove'.
  -- slice 7c
  | EvOverrideAction
  -- ^ @runEvent('OverrideAction', pokemon, target, baseMove)@ at the head of @runMove@ (battle-actions.ts 278-287), for every move but
  -- Struggle: a handler returns the id of the move to use instead (Encore). The relay value is the id (@RText@), or @true@ (@RNone@).
  -- slice 7b
  | EvTryPrimaryHit
  -- ^ @runEvent('TryPrimaryHit', target, pokemon, moveData)@ in @tryPrimaryHitEvent@ (battle-actions.ts 1197-1205), step 0 of
  -- @spreadMoveHit@ (1115-1119) for a hit that is neither secondary nor on the user: its result is the damage array's entry.
  -- Only the Substitute volatile listens (priority -1).
  -- slice 8 base
  | EvChangeBoost
  -- ^ @runEvent('ChangeBoost', target, source, effect, {...boost})@ in @battle.boost@ (battle.ts 2048), before the cap: the relay value is the
  -- stage changes as given ('RBoosts', zeros included); a handler returns the table that replaces it (Contrary, Simple).
  | EvTryBoost
  -- ^ @runEvent('TryBoost', target, source, effect, {...boost})@ in @battle.boost@ (battle.ts 2050), after @getCappedBoost@: the relay value is the
  -- capped table ('RBoosts'); a handler returns the table that replaces it (Clear Body, Hyper Cutter, Mirror Armor).
  | EvAfterEachBoost
  -- ^ @runEvent('AfterEachBoost', target, source, effect, currentBoost)@ in @battle.boost@ (battle.ts 2091), after each stat whose stage changed, with
  -- that stat alone as the relay value ('RBoosts'). Opportunist's and Defiant's kin read it.
  -- slice 8b
  | EvModifyBoost
  -- ^ @runEvent('ModifyBoost', pokemon, null, null, boosts)@ where Showdown reads a stage to use it: @calculateStat@ (pokemon.ts 602, the stat user's
  -- event in @getDamage@), @getStat@ (639, @getActionSpeed@) and @hitStepAccuracy@ (battle-actions.ts 782, 786). The relay value is the table of the
  -- stat read ('RBoosts'); a handler returns the table that replaces it (Unaware's @onAnyModifyBoost@ zeroes stages).
  -- slice 8c
  | EvCriticalHit
  -- ^ @runEvent('CriticalHit', target, null, move)@ in @getDamage@ (battle-actions.ts 1704-1706), after a successful crit roll: a falsy result
  -- cancels the critical hit (Shell Armor's @onCriticalHit: false@, a constant). The relay value starts as the hidden @true@.
  -- slice 8d
  | EvAfterSetStatus
  -- ^ @runEvent('AfterSetStatus', this, source, sourceEffect, status)@ at the end of @setStatus@ (pokemon.ts 1768-1770), once the status and its @Start@
  -- are in place: the relay value is the status id ('RText'). The source is the Pokemon that inflicted it (the Pokemon itself when none did) and
  -- the effect is the running one ('cEffect'). Synchronize.
  | EvAfterFaint
  -- ^ @runEvent('AfterFaint', faintData.target, faintData.source, faintData.effect, length)@ at the end of @resolveFaints@ (battle.ts 2654-2656), after
  -- the win check and only when a faint was processed: the relay value is the length of the faint queue ('RInt'). Moxie's @onSourceAfterFaint@.
  | EvModifySecondaries
  -- ^ @runEvent('ModifySecondaries', target, source, moveData, secondaries.slice())@ in @secondaries@ (battle-actions.ts 1401), before the draws of
  -- the secondaries, once per hit: the relay value is the list of secondaries ('RSecondaries'), and a handler returns the list that replaces it.
  -- slice 8e
  | EvDeductPP
  -- ^ @runEvent('DeductPP', pressureTarget, pokemon, move)@ in @useMoveInner@ (battle-actions.ts 543-546), once per Pressure target of the
  -- move, with no relay value (@true@): Pressure returns 1 (not for an ally of the user). 'Engine.Turn.useMove' sums the numbers.
  -- slice 9 base
  | EvLockMove
  -- ^ @priorityEvent('LockMove', pokemon)@ in @getLockedMove@ (pokemon.ts 965-968): a handler returns the id of the move the Pokemon is locked into
  -- ('RText'; @lockedmove@, @twoturnmove@) or @'recharge'@ (@mustrecharge@). With no value it is @true@ ('RNone'), no lock. A priority event
  -- ('eventFastExit'): the first handler that returns a value ends it. Read by the move request, the choice's queueing and @runMove@; no
  -- listener in the base (9d adds them).
  | EvTrapPokemon
  -- ^ @runEvent('TrapPokemon', pokemon)@ in @endTurn@ (battle.ts 1742-1744), after @pokemon.trapped = false@: a handler that traps calls
  -- @pokemon.tryTrap@ ('Engine.Dispatch.tryTrap'). No listener in the base (9c: partiallytrapped, Fairy Lock).
  | EvTryHeal
  -- ^ @runEvent('TryHeal', target, source, effect, damage)@ in @battle.heal@ (battle.ts 2288): the relay value is the amount ('RInt'); a handler
  -- returns a new amount or a falsy value (Heal Block). 'Engine.Dispatch.battleHeal'.
  | EvHeal
  -- ^ @runEvent('Heal', target, source, effect, finalDamage)@ at the end of @battle.heal@ (battle.ts 2313), after the HP is restored. No listener.
  | EvModifyCritRatio
  -- ^ @runEvent('ModifyCritRatio', source, target, move, critRatio)@ in @getDamage@ (battle-actions.ts 1692-1693): the relay value is the move's
  -- crit ratio ('RInt'). No listener in the base (Focus Energy 9c, Scope Lens 9i).
  -- slice 9b
  | EvSecondaryHit
  -- ^ Not an event: a move's @secondary.onHit@ (the export lists it as @secondary.onHit@), which @runMoveEffects@ calls as @singleEvent('Hit', secondary,
  -- {}, target, source, move)@ when the secondary's chance passes (battle-actions.ts 1338). The engine keeps it as the handler @(POwn, EvSecondaryHit)@, as it does
  -- @durationCallback@; 'Engine.Dispatch.moveSecondaryHit' runs it. Alluring Voice; 9c's Throat Chop and 9g's Burning Jealousy have one too.
  -- slice 9c
  | EvSetAbility
  -- ^ @runEvent('SetAbility', pokemon, source, effect, ability)@ in @setAbility@ (pokemon.ts 1942) and, twice, in @skillSwap@ (battle.ts 1334-1336): the relay value is
  -- the ability the Pokemon would get ('RText' id). A falsy result stops the change. No supported effect listens (Ability Shield is not on the
  -- whitelist), but the event point keeps its (draw-free, with fewer than two handlers) sort.
  | EvFaint
  -- ^ @runEvent('Faint', pokemon, faintData.source, faintData.effect)@ in @resolveFaints@ (battle.ts 2599, gen >= 5), after the faint is counted and before the
  -- ability and item @End@ events and @clearVolatile@: Destiny Bond's @onFaint@. The event's source and effect are those of the faint queue's entry.
  | EvMoveAborted
  -- ^ @runEvent('MoveAborted', pokemon, target, move)@ in @runMove@ (battle-actions.ts 307), when @BeforeMove@ stopped the move: Destiny Bond's @onMoveAborted@ (9c) and @twoturnmove@'s, which ends the charge (9d).
  -- slice 9d
  | EvTryMove
  -- ^ @singleEvent('TryMove', move, null, pokemon, target, move)@ then @runEvent('TryMove', pokemon, target, move)@ in @useMoveInner@ (battle-actions.ts
  -- 553-556), after the Pressure PP and before the hit steps: the move's own @onTryMove@ (the charge moves). A falsy result ends the use with
  -- that value (@null@ for the charge turn: 'RNull'). No supported effect listens to the @runEvent@ (the abilities' @onFoeTryMove@ and
  -- @onAnyTryMove@ have no body).
  | EvInvulnerability
  -- ^ @runEvent('Invulnerability', target, source, move)@ in @hitStepInvulnerabilityEvent@ (battle-actions.ts 687-706), step 0 of @trySpreadMoveHit@:
  -- a @false@ result makes the move miss. It sorts left to right ('eventSort'); the volatile @phantomforce@ returns @false@
  -- (data/moves.ts 13335-13338).
  | EvChargeMove
  -- ^ @runEvent('ChargeMove', attacker, defender, move)@ in a charge move's @onTryMove@ (data/moves.ts 11760 and the like): Power Herb's
  -- @onChargeMove@ returns @false@ (it skips the charge turn).
  -- slice 9e
  | EvSwap
  -- ^ @singleEvent('Swap', this.effect, this.effectState, target)@ from the @onSwitchIn@ of Healing Wish and Lunar Dance (data/moves.ts 8365, 10581):
  -- the slot condition's own @onSwap@. (@runEvent('Swap')@ of @swapPosition@, battle.ts 1620-1621, is for doubles: no Ally Switch in singles.)
  -- slice 9f
  | EvBeforeTurnCallback
  -- ^ Not an event: a move's @beforeTurnCallback@, called directly by the @beforeTurnMove@ action (battle.ts 2784-2791). The export lists it as
  -- the handler @beforeTurnCallback@ and the engine keeps it as @(POwn, EvBeforeTurnCallback)@, as it does @priorityChargeCallback@.
  -- slice 9g
  | EvMoveFail
  -- ^ @singleEvent('MoveFail', move, null, target, pokemon, move)@ in @useMoveInner@ (battle-actions.ts 595), when the move did not succeed: the
  -- move's own @onMoveFail@ (the crash of High Jump Kick, Axe Kick, Supercell Slam and Steel Beam). Not run when the move had no target.
  -- slice 9h
  | EvTryEatItem
  -- ^ @runEvent('TryEatItem', pokemon, null, null, item)@ in @eatItem@ (pokemon.ts 1803-1804), after @UseItem@ and unless the eat is forced: the relay
  -- value is the item's id ('RText'). A falsy result stops the eat (Sitrus Berry's own @onTryEatItem@, and Berserk's).
  | EvEat
  -- ^ @singleEvent('Eat', item, itemState, pokemon, source, sourceEffect)@ in @eatItem@ (pokemon.ts 1809), and in Bug Bite's and Fling's @onHit@: the
  -- berry's @onEat@. Run on the item alone.
  | EvEatItem
  -- ^ @runEvent('EatItem', pokemon, source, sourceEffect, item)@ in @eatItem@ (pokemon.ts 1810) and in Bug Bite's and Fling's @onHit@. No whitelisted
  -- ability or item listens (Cheek Pouch, Ripen and Cud Chew are not on the whitelist), but the event point keeps its place.
  | EvFractionalPriority
  -- ^ @runEvent('FractionalPriority', pokemon, null, move, 0)@ in @queue.resolveAction@ (battle-queue.ts 249), once for each queued @move@ action, before
  -- @getActionSpeed@. The relay value is the priority so far, scaled by 'priorityScale' ('RInt'); a handler returns the fraction (Quick Claw and Custap
  -- Berry: 0.1, that is 1). Quick Claw draws @randomChance(1, 5)@ here.
  -- slice 9i
  | EvModifyAccuracy
  -- ^ @runEvent('ModifyAccuracy', target, pokemon, move, accuracy)@ in @hitStepAccuracy@ (battle-actions.ts 779), before the stage step: the relay value is
  -- the move's accuracy ('RInt'), or the hidden @true@ ('RBool' True) for a move that never misses, which a handler leaves alone (`typeof accuracy ===
  -- 'number'`). Wide Lens's @onSourceModifyAccuracy@ (the user's item, priority -2).
  -- slice 10 base. The event points below have no listener: each phase that needs one writes its body.
  | EvAccuracy
  -- ^ @runEvent('Accuracy', target, pokemon, move, accuracy)@ in @hitStepAccuracy@ (battle-actions.ts 802) and in @hitStepMoveHitLoop@'s multi-accuracy check (1000),
  -- after the stage step and never for a move that always hits or for a Poison-type user's Toxic. The relay value is the accuracy ('RInt'), or the
  -- hidden @true@ ('RBool' True) of a move that never misses: a handler that returns @true@ (No Guard, Lock-On, Minimize's target) skips the accuracy draw.
  | EvModifyWeight
  -- ^ @runEvent('ModifyWeight', pokemon, null, null, weighthg)@ in @getWeight@ (pokemon.ts 707): the relay value is the weight ('RInt'); @max(1, weight)@ follows.
  -- ('Engine.Dispatch.getWeight')
  | EvMaybeTrapPokemon
  -- ^ @runEvent('MaybeTrapPokemon', pokemon)@ in @endTurn@ (battle.ts 1745-1747), after @TrapPokemon@ and only for a Pokemon that can be trapped (a Ghost cannot).
  | EvModifySTAB
  -- ^ @runEvent('ModifySTAB', pokemon, target, move, stab)@ in @modifyDamage@ (battle-actions.ts 1847), on the non-Stellar branch only: the relay value is
  -- the STAB multiplier scaled by 4096 ('RInt'; Showdown's is a fraction, 1.5 = 6144).
  | EvNegateImmunity
  -- ^ @runEvent('NegateImmunity', pokemon, type)@ in @runImmunity@ (pokemon.ts 2271): the relay value is the hidden @true@ ('RNone'); a falsy result (a constant
  -- @onNegateImmunity: false@: Ring Target, Iron Ball) means the immunity is negated. The event is run for a typed move only, as @runImmunity@ is.
  | EvHitSide
  -- ^ @singleEvent('HitSide', moveData, {}, target.side, source, move)@ in @runMoveEffects@ (battle-actions.ts 1333), for a move on a side (@foeSide@, @allySide@)
  -- that has an @onHitSide@: the move's own handler, whose result is combined with the move's others (Quick Guard, Wide Guard, Crafty Shield, Mat Block, Magnetic Flux).
  | EvSideConditionStart
  -- ^ @runEvent('SideConditionStart', side, source, status)@ at the end of @side.addSideCondition@ (side.ts 443): the target is a Side, so its handlers are
  -- collected by 'Engine.Dispatch.findSideEventHandlers' (battle.ts 1049-1116, @shouldBubbleDown@).
  | EvFlinch
  -- ^ @runEvent('Flinch', pokemon)@ in the @flinch@ volatile's @onBeforeMove@ (conditions.ts 204), after @-cant@ and before it returns false (Steadfast).
  | EvAttract
  -- ^ @runEvent('Attract', pokemon, source)@ in the @attract@ volatile's @onStart@ (data/moves.ts 723), after the gender check (Oblivious blocks it, Destiny Knot reflects it).
  | EvPseudoWeatherChange
  -- ^ @runEvent('PseudoWeatherChange', source, source, status)@ at the end of @field.addPseudoWeather@ (field.ts 214), once the pseudo-weather is in place (Room Service).
  | EvBattleStart
  -- ^ @singleEvent('BattleStart', species condition, pokemon.speciesState, pokemon)@ for every Pokemon of both teams at the @start@ action (battle.ts 2733): the
  -- crowned formes' @onBattleStart@ (conditions.ts 886-940: Zacian, Zamazenta).
  -- slice 10f
  | EvBeforeMoveCallback
  -- ^ A move's @beforeMoveCallback@ (Focus Punch's, battle-actions.ts 328-334): a move callback that @runMove@ calls directly after @BeforeMove@, as it calls @basePowerCallback@.
  -- slice 10h
  | EvSelfHit
  -- ^ Not an event: a move's @self.onHit@ (the export lists it as @self.onHit@), which @selfDrops@ calls through @moveHit(source, source, move, moveData.self, ...)@ and its
  -- @singleEvent('Hit', moveData.self, {}, source, source, move)@ (battle-actions.ts 1383-1395, 1292-1338), as 'EvSecondaryHit' is the secondary's. The engine keeps it as the
  -- handler @(POwn, EvSelfHit)@; 'Engine.Dispatch.moveSelfHit' runs it. Double Shock.
  deriving (Eq, Show, Enum, Bounded)

-- | How @runEvent@ orders the handlers of an event (battle.ts 797-803).
data SortKind
  = -- | @speedSort@: @comparePriority@, with tie runs shuffled by random draws.
    SpeedSort
  | -- | @compareLeftToRightOrder@: a stable sort, never draws.
    LeftToRight
  | -- | @compareRedirectOrder@ (@priorityEvent@, @fastExit@): a stable sort, never draws.
    RedirectSort
  deriving (Eq, Show)

-- | @['Invulnerability', 'TryHit', 'DamagingHit', 'EntryHazard'].includes(eventid)@ sorts left to right; every
-- other event is a @speedSort@. (@fastExit@ / @compareRedirectOrder@ is a flag of @priorityEvent@ for
-- @RedirectTarget@ and @ModifyTarget@, which are not events here yet.)
eventSort :: EventId -> SortKind
eventSort e = case e of
  EvDamagingHit -> LeftToRight
  EvTryHit -> LeftToRight
  EvWeatherModifyDamage -> RedirectSort
  EvLockMove -> RedirectSort -- slice 9 base: priorityEvent (pokemon.ts 966)
  -- slice 9d: battle.ts 796: `['Invulnerability', 'TryHit', 'DamagingHit', 'EntryHazard'].includes(eventid)` sorts left to right
  EvInvulnerability -> LeftToRight
  _ -> SpeedSort

-- | @priorityEvent@ is @runEvent(..., fastExit = true)@: the event ends at the first handler that returns a value (not
-- @undefined@), and its handlers sort with @compareRedirectOrder@ (battle.ts 927-934, 797-803). Only
-- @WeatherModifyDamage@ and (slice 9 base) @LockMove@ are the ones here.
eventFastExit :: EventId -> Bool
eventFastExit e = e == EvWeatherModifyDamage || e == EvLockMove

-- | Whether the @onAlly@, @onFoe@, @onAny@ and @onSource@ handlers of the event take part
-- (battle.ts @findEventHandlers@ 1055: not for @BeforeTurn@, @Update@, @Weather@, @WeatherChange@,
-- @TerrainChange@).
eventPrefixed :: EventId -> Bool
eventPrefixed e = case e of
  EvBeforeTurn -> False
  EvUpdate -> False
  EvWeather -> False
  EvWeatherChange -> False
  EvTerrainChange -> False
  _ -> True

-- | The event's name in Showdown (@on<Name>@ is a handler).
eventName :: EventId -> T.Text
eventName e = case e of
  EvBeforeMove -> "BeforeMove"
  EvResidual -> "Residual"
  EvModifySpe -> "ModifySpe"
  EvSwitchIn -> "SwitchIn"
  EvStart -> "Start"
  EvModifyMove -> "ModifyMove"
  EvDamagingHit -> "DamagingHit"
  EvAfterMoveSecondary -> "AfterMoveSecondary"
  EvBasePower -> "BasePower"
  EvModifyAtk -> "ModifyAtk"
  EvModifySpA -> "ModifySpA"
  EvModifyDef -> "ModifyDef"
  EvModifySpD -> "ModifySpD"
  EvModifyDamage -> "ModifyDamage"
  EvAfterMoveSecondarySelf -> "AfterMoveSecondarySelf"
  EvDisableMove -> "DisableMove"
  EvUpdate -> "Update"
  EvBeforeTurn -> "BeforeTurn"
  EvRestart -> "Restart"
  EvPrepareHit -> "PrepareHit"
  EvTryHitSide -> "TryHitSide"
  EvTryHitField -> "TryHitField"
  EvEnd -> "End"
  EvDurationCallback -> "DurationCallback"
  EvWeather -> "Weather"
  EvWeatherChange -> "WeatherChange"
  EvWeatherModifyDamage -> "WeatherModifyDamage"
  EvImmunity -> "Immunity"
  EvSetWeather -> "SetWeather"
  EvTryHit -> "TryHit"
  EvSetStatus -> "SetStatus"
  EvTryAddVolatile -> "TryAddVolatile"
  EvTerrainChange -> "TerrainChange"
  EvUseItem -> "UseItem"
  EvAfterUseItem -> "AfterUseItem"
  EvTakeItem -> "TakeItem"
  EvTryImmunity -> "TryImmunity"
  EvModifyType -> "ModifyType"
  EvEffectiveness -> "Effectiveness"
  EvModifyPriority -> "ModifyPriority"
  EvBasePowerCallback -> "BasePowerCallback"
  EvDamageCallback -> "DamageCallback"
  EvHit -> "Hit"
  EvType -> "Type"
  EvTry -> "Try"
  EvAfterHit -> "AfterHit"
  EvAfterSubDamage -> "AfterSubDamage"
  EvHitField -> "HitField"
  EvAfterTerastallization -> "AfterTerastallization"
  EvSwitchOut -> "SwitchOut"
  EvDragOut -> "DragOut"
  EvPriorityChargeCallback -> "PriorityChargeCallback"
  EvAfterBoost -> "AfterBoost"
  EvUse -> "Use"
  EvAfterMove -> "AfterMove"
  EvStallMove -> "StallMove"
  EvDamage -> "Damage"
  -- slice 7c
  EvOverrideAction -> "OverrideAction"
  -- slice 7b
  EvTryPrimaryHit -> "TryPrimaryHit"
  -- slice 8 base
  EvChangeBoost -> "ChangeBoost"
  EvTryBoost -> "TryBoost"
  EvAfterEachBoost -> "AfterEachBoost"
  -- slice 8b
  EvModifyBoost -> "ModifyBoost"
  -- slice 8c
  EvCriticalHit -> "CriticalHit"
  -- slice 8d
  EvAfterSetStatus -> "AfterSetStatus"
  EvAfterFaint -> "AfterFaint"
  EvModifySecondaries -> "ModifySecondaries"
  -- slice 8e
  EvDeductPP -> "DeductPP"
  -- slice 9 base
  EvLockMove -> "LockMove"
  EvTrapPokemon -> "TrapPokemon"
  EvTryHeal -> "TryHeal"
  EvHeal -> "Heal"
  EvModifyCritRatio -> "ModifyCritRatio"
  -- slice 9b
  EvSecondaryHit -> "SecondaryHit"
  -- slice 9c
  EvSetAbility -> "SetAbility"
  EvFaint -> "Faint"
  -- slice 9d
  EvTryMove -> "TryMove"
  EvInvulnerability -> "Invulnerability"
  EvChargeMove -> "ChargeMove"
  EvMoveAborted -> "MoveAborted"
  -- slice 9e
  EvSwap -> "Swap"
  -- slice 9f
  EvBeforeTurnCallback -> "BeforeTurnCallback"
  -- slice 9g
  EvMoveFail -> "MoveFail"
  -- slice 9h
  EvTryEatItem -> "TryEatItem"
  EvEat -> "Eat"
  EvEatItem -> "EatItem"
  EvFractionalPriority -> "FractionalPriority"
  -- slice 9i
  EvModifyAccuracy -> "ModifyAccuracy"
  -- slice 10 base
  EvAccuracy -> "Accuracy"
  EvModifyWeight -> "ModifyWeight"
  EvMaybeTrapPokemon -> "MaybeTrapPokemon"
  EvModifySTAB -> "ModifySTAB"
  EvNegateImmunity -> "NegateImmunity"
  EvHitSide -> "HitSide"
  EvSideConditionStart -> "SideConditionStart"
  EvFlinch -> "Flinch"
  EvAttract -> "Attract"
  EvPseudoWeatherChange -> "PseudoWeatherChange"
  EvBattleStart -> "BattleStart"
  EvBeforeMoveCallback -> "BeforeMoveCallback"
  -- slice 10h
  EvSelfHit -> "SelfHit"

-- | Which Pokemon a handler reacts to: the holder (@onX@), its allies (@onAllyX@), its foes (@onFoeX@), the
-- source of the event (@onSourceX@) or anyone (@onAnyX@).
--
-- 'PSide' and 'PField' are the callbacks a side condition or a field condition keeps for itself:
-- @onSide<Event>@ and @onField<Event>@ (battle.ts @fieldEvent@ collects them with @findSideEventHandlers(side,
-- 'onSide' + eventid)@ and @findFieldEventHandlers(field, 'onField' + eventid)@, and @singleEvent('SideStart', ...)@
-- reads @onSideStart@). The plain @on<Event>@ of a side or field condition ('POwn') is what @runEvent@ and the
-- per-Pokemon collection of @fieldEvent@ (hazards' @onSwitchIn@) run.
data Prefix = POwn | PAlly | PFoe | PSource | PAny | PSide | PField
  deriving (Eq, Show, Enum, Bounded)

prefixName :: Prefix -> T.Text
prefixName p = case p of
  POwn -> ""
  PAlly -> "Ally"
  PFoe -> "Foe"
  PSource -> "Source"
  PAny -> "Any"
  PSide -> "Side"
  PField -> "Field"

-- | Split a handler name of the export (@onBeforeMove@, @onFoeBeforeMove@) into its prefix and event, when the
-- engine knows the event.
parseHandlerName :: T.Text -> Maybe (Prefix, EventId)
parseHandlerName "durationCallback" = Just (POwn, EvDurationCallback)
parseHandlerName "basePowerCallback" = Just (POwn, EvBasePowerCallback)
parseHandlerName "damageCallback" = Just (POwn, EvDamageCallback)
parseHandlerName "priorityChargeCallback" = Just (POwn, EvPriorityChargeCallback)
parseHandlerName "secondary.onHit" = Just (POwn, EvSecondaryHit) -- slice 9b
parseHandlerName "beforeTurnCallback" = Just (POwn, EvBeforeTurnCallback) -- slice 9f
parseHandlerName "beforeMoveCallback" = Just (POwn, EvBeforeMoveCallback) -- slice 10f
parseHandlerName "self.onHit" = Just (POwn, EvSelfHit) -- slice 10h
parseHandlerName n = case T.stripPrefix "on" n of
  Nothing -> Nothing
  Just rest -> case [(p, e) | p <- [minBound .. maxBound], e <- [minBound .. maxBound], prefixName p <> eventName e == rest] of
    (x : _) -> Just x
    [] -> Nothing

-- ---------------------------------------------------------------------------
-- Effects

-- | The conditions the engine supports: the statuses of slice 1 and the flinch volatile. The index
-- ('fromEnum') is the id used in the state and in the @Dex@ condition table.
data CondId = CBrn | CPar | CPsn | CTox | CFrz | CFlinch | CProtosynthesis | CQuarkDrive | CUnburden | CRoost | CChillyReception
  -- slice 7a
  | CStall | CProtect | CSpikyShield | CBanefulBunker | CEndure
  -- slice 7e
  | CChoiceLock
  -- slice 7c
  | CEncore | CTaunt
  -- slice 7b
  | CSubstitute
  -- slice 8b
  | CFlashFire
  -- slice 9 (pre-added by the base so that no two phases edit these lines; each phase writes the bodies of its own;
  -- 9j found every constructor used, and removed 'pendingCondIds'.)
  -- 9b (CSlp is the @slp@ status: its condition is in conditions.json)
  | CConfusion | CAttract | CSlp
  -- 9c
  | CHealBlock | CLeechSeed | CSaltCure | CCurse | CDestinyBond | CThroatChop | CSmackDown | CMagnetRise | CFocusEnergy | CStockpile | CPartiallyTrapped
  -- 9d
  | CLockedMove | CMustRecharge | CTwoTurnMove | CMeteorBeam | CSolarBeam | CSolarBlade | CPhantomForce
  -- 9f
  | CCounter | CMirrorCoat
  -- slice 9g
  | CSparklingAria
  -- slice 9h: Fling's volatile (data/moves.ts 5774-5792), which the design's list of pre-added ids left out
  | CFling
  -- slice 9i
  | CMetronome
  -- slice 10 base: the volatiles the lanes name, pre-added so that no two phases edit these lines (each phase writes the bodies of its own; the data comes from
  -- conditions.json, a move's or an item's @condition@ block, or none: 'Engine.Dex.conditionFor')
  | CTrapped
  | CTrapper
  | CGem
  | CAquaRing
  | CBeakBlast
  | CBounce
  | CBurningBulwark
  | CCharge
  | CDefenseCurl
  | CDig
  | CDisable
  | CDive
  | CEmbargo
  | CFly
  | CFocusPunch
  | CFollowMe
  | CFuryCutter
  | CGastroAcid
  | CGlaiveRush
  | CImprison
  | CIngrain
  | CLockOn
  | CMinimize
  | CNoRetreat
  | CPerishSong
  | CPowerTrick
  | CRagePowder
  | CRollout
  | CShadowForce
  | CSilkTrap
  | CSkyDrop
  | CSyrupBomb
  | CTarShot
  | CTelekinesis
  | CTorment
  | CUproar
  | CYawn
  | CMicleBerry
  | CSkyAttack
  | CFreezeShock
  | CIceBurn
  | CElectroShot
  | CTruant
  | CLeppaBerry
  -- slice 10f: Ally Switch's volatile, which the base's list left out
  | CAllySwitch
  deriving (Eq, Show, Enum, Bounded, Generic)

-- | The key of the condition in @conditions.json@ (data/conditions.ts).
condName :: CondId -> T.Text
condName c = case c of
  CBrn -> "brn"
  CPar -> "par"
  CPsn -> "psn"
  CTox -> "tox"
  CFrz -> "frz"
  CFlinch -> "flinch"
  CProtosynthesis -> "protosynthesis"
  CQuarkDrive -> "quarkdrive"
  CUnburden -> "unburden"
  CRoost -> "roost"
  CChillyReception -> "chillyreception"
  -- slice 7a
  CStall -> "stall"
  CProtect -> "protect"
  CSpikyShield -> "spikyshield"
  CBanefulBunker -> "banefulbunker"
  CEndure -> "endure"

  -- slice 7e
  CChoiceLock -> "choicelock"
  -- slice 7c
  CEncore -> "encore"
  CTaunt -> "taunt"
  -- slice 7b
  CSubstitute -> "substitute"
  -- slice 8b
  CFlashFire -> "flashfire"
  -- slice 9
  CConfusion -> "confusion"
  CAttract -> "attract"
  CSlp -> "slp"
  CHealBlock -> "healblock"
  CLeechSeed -> "leechseed"
  CSaltCure -> "saltcure"
  CCurse -> "curse"
  CDestinyBond -> "destinybond"
  CThroatChop -> "throatchop"
  CSmackDown -> "smackdown"
  CMagnetRise -> "magnetrise"
  CFocusEnergy -> "focusenergy"
  CStockpile -> "stockpile"
  CPartiallyTrapped -> "partiallytrapped"
  CLockedMove -> "lockedmove"
  CMustRecharge -> "mustrecharge"
  CTwoTurnMove -> "twoturnmove"
  CMeteorBeam -> "meteorbeam"
  CSolarBeam -> "solarbeam"
  CSolarBlade -> "solarblade"
  CPhantomForce -> "phantomforce"
  CCounter -> "counter"
  CMirrorCoat -> "mirrorcoat"
  -- slice 9g
  CSparklingAria -> "sparklingaria"
  -- slice 9h
  CFling -> "fling"
  -- slice 9i
  CMetronome -> "metronome"
  -- slice 10 base
  CTrapped -> "trapped"
  CTrapper -> "trapper"
  CGem -> "gem"
  CAquaRing -> "aquaring"
  CBeakBlast -> "beakblast"
  CBounce -> "bounce"
  CBurningBulwark -> "burningbulwark"
  CCharge -> "charge"
  CDefenseCurl -> "defensecurl"
  CDig -> "dig"
  CDisable -> "disable"
  CDive -> "dive"
  CEmbargo -> "embargo"
  CFly -> "fly"
  CFocusPunch -> "focuspunch"
  CFollowMe -> "followme"
  CFuryCutter -> "furycutter"
  CGastroAcid -> "gastroacid"
  CGlaiveRush -> "glaiverush"
  CImprison -> "imprison"
  CIngrain -> "ingrain"
  CLockOn -> "lockon"
  CMinimize -> "minimize"
  CNoRetreat -> "noretreat"
  CPerishSong -> "perishsong"
  CPowerTrick -> "powertrick"
  CRagePowder -> "ragepowder"
  CRollout -> "rollout"
  CShadowForce -> "shadowforce"
  CSilkTrap -> "silktrap"
  CSkyDrop -> "skydrop"
  CSyrupBomb -> "syrupbomb"
  CTarShot -> "tarshot"
  CTelekinesis -> "telekinesis"
  CTorment -> "torment"
  CUproar -> "uproar"
  CYawn -> "yawn"
  CMicleBerry -> "micleberry"
  CSkyAttack -> "skyattack"
  CFreezeShock -> "freezeshock"
  CIceBurn -> "iceburn"
  CElectroShot -> "electroshot"
  CTruant -> "truant"
  CLeppaBerry -> "leppaberry"
  CAllySwitch -> "allyswitch" -- slice 10f

-- | The volatiles with a @LockMove@ handler (conditions.ts: @lockedmove@, @twoturnmove@, @mustrecharge@): the only effects that lock a Pokemon into a
-- move. A property checks the dex for a @LockMove@ handler anywhere else. 'Engine.Choice.hardLocked' and 'Engine.Dispatch.getLockedMove' read it, so
-- the event is only run for a Pokemon that holds one; a new listener must be added here.
lockVolatiles :: [CondId]
lockVolatiles = [CLockedMove, CTwoTurnMove, CMustRecharge, CRollout, CUproar {- slice 10g: `onLockMove: 'rollout'` and `'uproar'` -}]

-- | The slice 10 conditions that have no body yet. 'Engine.Dex' builds each from the export as it does any other (the entry exists, or the move's or the
-- item's @condition@ block does, or it is bare), but the condition is unsupported until every handler the export lists for it has a body
-- ('Engine.Dex.cnSupported'), and the property that every 'CondId' is supported leaves these out. A phase removes its ids from its own block when it writes
-- their bodies; a bare condition (no handlers at all) is supported at once and stays here only until its phase says so. The ids with no phase are
-- state that a helper reads ('Engine.Damage.ignoringItem', 'isGrounded', 'isSemiInvulnerable') and that no legal Gen 9 source can add (Embargo, Sky Drop and
-- Telekinesis are Past moves, `isNonstandard: 'Past'`: no legal Gen 9 Pokemon has them, so no battle reaches these conditions), they stay.
pendingCondIds :: [CondId]
pendingCondIds =
  -- slice 10 base: no phase
  [ CEmbargo, CSkyDrop, CTelekinesis
  -- slice 10c (CMicleBerry has its body now; CLeppaBerry is Mystery Berry's, a Past item, and stays)
  , CLeppaBerry
  -- slice 10f: written (the volatiles of 'nativeBody')
  -- slice 10g: none left (the bodies of its volatiles are in 'nativeBody')
  -- slice 10h: written (the bodies of both are 'nativeBody' entries; their @onCopy@ is filtered by name)
  -- slice 10i: none (Truant's volatile is bare and its bodies are written)
  -- slice 10k: none (CRagePowder, CShadowForce and CSkyAttack have their bodies)
  -- slice 10x: Imprison's condition has its bodies now ('nativeBody'), and there is no other bare one
  ]

-- | The condition with a key of @conditions.json@ (or a move's own volatile).
condByName :: T.Text -> Maybe CondId
condByName n = case [c | c <- [minBound .. maxBound], condName c == n] of
  (c : _) -> Just c
  [] -> Nothing

-- | slice 9c. The volatile a move adds by its own @volatileStatus@ (@EOwnVolatile@, @EOwnSelfVolatile@): the condition of its row of 'Engine.Rule.volatileRows' (slice 10
-- base: the binding moves add @partiallytrapped@, Psychic Noise's secondary adds @healblock@), else the condition named for the move.
moveVolatile :: T.Text -> Maybe CondId
moveVolatile moveId = case [vrCond r | r <- volatileRows, vrMove r == Just moveId, vrEffect r `elem` [Just EOwnVolatile, Just EOwnSelfVolatile]] of
  (c : _) -> condByName c
  [] -> condByName moveId

-- | What kind of effect holds a handler. Showdown's other kinds (slot conditions, the move itself) join when their
-- holders exist in the state. A move is one for @onEffect@ events.
data EffectKind
  = EffStatus
  | EffVolatile
  | EffAbility
  | EffItem
  | -- | A side condition (@side.sideConditions@): hazards, screens, Tailwind.
    EffSideCond
  | EffWeather
  | EffTerrain
  | -- | @field.pseudoWeather@: Trick Room, Gravity, ...
    EffPseudoWeather
  | -- | A move, as the effect of a @runEvent@ with @onEffect@ (@BasePower@): its state is @initEffectState({})@, which
    -- has no id, so it is not in the state and the key's id is unused (the handler carries the move's spec).
    EffMove
  | -- | The effect of recoil damage (@effect: 'recoil'@ of @applyRecoilDamage@, battle-actions.ts 1451): Showdown's @Condition@ with
    -- @effectType: 'Recoil'@ (dex-conditions.ts 700). It is no Move, and no state holds it; the key's id is unused.
    EffRecoil
  | -- | The effect of a drain heal (@effect: 'drain'@, battle.ts 2283): Showdown's @Condition@ with @effectType: 'Drain'@ (dex-conditions.ts 703).
    -- No state holds it; the key's id is unused. Slice 9 base.
    EffDrain
  | -- | A slot condition (@side.slotConditions[0]@): Wish, Healing Wish, Lunar Dance, @futuremove@. Its id is an index into the @Dex@ field-condition
    -- table; its state is in 'Engine.State.sSlotConds'. Its callbacks are the plain @on<Event>@ ones ('POwn'), collected through the Pokemon in the
    -- slot (battle.ts 1152-1168). Slice 9e.
    EffSlotCond
  | -- | slice 9g. The effect of the damage a failed crash move does to its user: @this.damage(..., this.dex.conditions.get('High Jump Kick'))@
    -- (data/moves.ts, High Jump Kick, Axe Kick, Supercell Slam, Steel Beam; Steel Beam's recoil after a hit too, battle-actions.ts 1451). A move
    -- with no @condition@ block gives a @Condition@ (dex-conditions.ts 692-709): its effectType is @'Condition'@, so it is no Move (Magic Guard
    -- blocks it, Endure and Sturdy leave it) and its id is the move's, not @'recoil'@. No state holds it; the key's id is unused.
    EffCrash
  deriving (Eq, Show)

-- | The prefix of the callbacks an effect of this kind keeps for itself, as @singleEvent@ reads them: a side
-- condition's @SideStart@ is its @onSideStart@, a field condition's @FieldStart@ its @onFieldStart@.
ownPrefix :: EffectKind -> Prefix
ownPrefix k = case k of
  EffSideCond -> PSide
  EffWeather -> PField
  EffTerrain -> PField
  EffPseudoWeather -> PField
  _ -> POwn

-- | An effect: its kind and its id (a 'CondId' index for statuses and volatiles; an index into the @Dex@
-- ability, item or field-condition table for the others).
data EffectKey = EffectKey !EffectKind !Int
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Handlers

-- | The metadata of one handler (battle.ts @resolvePriority@ 957-1032), from the exported data.
data HandlerSpec = HandlerSpec
  { hsOrder :: !Int
  -- ^ @on<Event>Order@; 0 when absent (the comparison reads 0 as @4294967296@, @order || 4294967296@).
  , hsPriority :: !Int
  -- ^ @on<Event>Priority@ times 'priorityScale'; default 0.
  , hsSubOrder :: !Int
  -- ^ @on<Event>SubOrder@, else the @effectTypeOrder@ fallback (battle.ts 973-1011).
  , hsBody :: !(Maybe Body)
  -- ^ 'Nothing' for the handler Showdown collects with an undefined callback because the effect has a duration
  -- (@getKey = 'duration'@, @Residual@ only): it counts the duration down and does nothing else.
  , hsSubDefault :: !Bool
  -- ^ slice 10z. 'hsSubOrder' is the @effectTypeOrder@ fallback, not an @on<Event>SubOrder@ of the effect: for a pseudo-weather (a @Condition@) the fallback is 2 until
  -- `runEvent` has run one of its callbacks, which sets `effectState.target` to the Field, and 5 from then on (battle.ts 908-909, 995-998).
  }
  deriving (Eq, Show)

-- | The vocabulary of data rules for handlers: @chainModify(n, d)@ of the event's modifier when every
-- condition holds (docs/handlers.md section 3). A rule kind or condition kind exists only when at least three
-- whitelisted effects are expressed by it exactly; the justification is in "Engine.Effects".
data HandlerRule
  = RChainModify !Int !Int ![RuleCond]
  | -- | @pokemon.useItem()@ when every condition holds (the seeds: @onStart@ and @onTerrainChange@ under their terrain).
    RUseItem ![RuleCond]
  deriving (Eq, Show)

-- | A condition of a rule, on the event's move or the handler's holder.
data RuleCond
  = -- | @move.type === T@ (the type id).
    CMoveType !Int
  | -- | @holder.hp <= holder.maxhp * n / d@.
    CHolderHpAtMost !Int !Int
  | -- | The effective weather is one of these field-condition ids (@pokemon.effectiveWeather()@ or
    -- @field.isWeather(...)@: swiftswim, chlorophyll, sandrush, slushrush).
    CWeather ![Int]
  | -- | @this.field.isTerrain(...)@: the terrain is one of these field-condition ids (the seeds).
    CTerrain ![Int]
  deriving (Eq, Show)

-- | What a handler does.
data Body
  = BRule !HandlerRule
  | -- | A named Haskell function, run by 'Engine.Dispatch'.
    BNative !NativeId
  | -- | A constant (a non-function @on<Event>@ value, such as Lagging Tail's @onFractionalPriority: -0.1@).
    BConst !Relay
  deriving (Eq, Show)

-- | The value an event threads through its handlers (Showdown's @relayVar@). 'RNone' is the hidden @true@ of an
-- event run without one: it is not passed to the handlers and it is relayTruthy.
data Relay = RNone | RBool !Bool | RInt !Int | RText !T.Text | RBoosts ![(BoostStat, Int)] | RMoveEdits ![MoveEdit] | RSecondaries ![Secondary]
  -- ^ slice 8d: 'RSecondaries' is @move.secondaries@ as 'EvModifySecondaries' passes it (an array, so truthy even when empty).
  | RNull
  -- ^ slice 9d: a handler's @return null@ where it differs from @return false@: 'BeforeMove' (mustrecharge) and 'EvTryMove' (the charge turn).
  -- Falsy, like @false@; the callers that write @moveThisTurnResult@ tell the two apart (battle-actions.ts 319, 434-438).
  | RFutureMoveDue
  -- ^ slice 9e, ESCAPE HATCH: futuremove. The @onResidual@ of a future move says its turn has come (`removeSlotCondition(..., 'futuremove')`): the removal runs its
  -- @onEnd@, which calls @trySpreadMoveHit@, so 'Engine.Dispatch.fieldEvent' does it, with the hit that 'Engine.Turn' gives it (the dispatcher sits below the move pipeline).
  | RBounce
  -- ^ slice 8f, ESCAPE HATCH: magicbounce. A @TryHit@ or @TryHitSide@ result that is falsy (Showdown's @null@) because Magic Bounce asked for
  -- the move to be used again on its user: the caller ('Engine.Turn') runs that nested @useMove@, which the dispatcher cannot (it sits below
  -- the move pipeline).
  -- ^ 'RText' is a type or status key (@Immunity@: @'frz'@, @'sandstorm'@). 'RBoosts' is the capped stage changes @AfterBoost@ passes
  -- (@getCappedBoost@: a stat with no change is absent, as in Showdown's sparse table). 'RMoveEdits' is the relay of the
  -- holders' @ModifyType@ and @ModifyMove@ events (see 'MoveEdit').
  deriving (Eq, Show)

-- | One change a holder's @ModifyType@ or @ModifyMove@ handler makes to the move in use. Showdown passes the ActiveMove
-- itself as the relay of both events (@move = this.battle.runEvent('ModifyType', pokemon, target, move, move)@, then
-- @'ModifyMove'@, battle-actions.ts 502-503) and a handler edits that one object. Here the relay starts as
-- @RMoveEdits []@; a handler returns it with its edits appended, in order. The dispatcher applies the edits so far to the
-- move the later handlers of the same event see ('Engine.Dispatch.applyMoveEdits'), and 'Engine.Turn.useMove' applies
-- the result to the move in use. A phase that needs another kind of edit adds a constructor here.
data MoveEdit
  = MESetType !Int
  -- ^ @move.type = ...@ (Liquid Voice: @'Water'@), a type index as in 'Engine.Dex.mvType'
  | MEIgnoreEvasion
  -- ^ @move.ignoreEvasion = true@ (Keen Eye)
  | MEIgnoreAbility
  -- ^ @move.ignoreAbility = true@ (Mold Breaker)
  | MEInfiltrates
  -- ^ @move.infiltrates = true@ (Infiltrator)
  -- slice 9i
  | MENoContact
  -- ^ @delete move.flags['contact']@ (Punching Glove)
  -- slice 9j
  | MENoMultiAccuracy
  -- ^ @delete move.multiaccuracy@ (Loaded Dice)
  -- slice 10 base. The edits of the abilities and items of slice 10 (each at its Showdown site; no handler returns one yet):
  | MEAddSecondary !Secondary
  -- ^ @move.secondaries.push({chance, volatileStatus: 'flinch'})@ (King's Rock, Razor Fang: items.ts 3226-3240, Stench): the move gets one more secondary, after its own.
  | MEMultiplySecondaryChance !Int
  -- ^ @secondary.chance *= n@ for each secondary that has one (Serene Grace, n = 2: abilities.ts 4163-4177). A secondary with no chance (always applies) is left.
  -- (`move.self.chance`, Diamond Storm's, is doubled too: 'mrSelfChance'.)
  | MEFixHits !Int
  -- ^ @move.multihit = n@ (Skill Link: `move.multihit = move.multihit[1]` for a ranged count, so 5): the hit count is fixed, with no @sample@ draw.
  | MEDeleteFlag !MoveFlag
  -- ^ @delete move.flags[flag]@ for one of the flags of 'Engine.Rule.MoveFlag' ('MENoContact' and 'MENoProtect' are the two the rule has as fields).
  | MENoProtect
  -- ^ @delete move.flags['protect']@ (Unseen Fist, on a contact move: abilities.ts 5280)
  | MEIgnoreImmunityType !Int
  -- ^ @move.ignoreImmunity[type] = true@ for a type id (Scrappy, Mind's Eye: Fighting and Normal), unless the move's @ignoreImmunity@ is already @true@: 'Engine.Dex.mvIgnoreImmunityTypes'.
  | METypeChangerBoosted !Int
  -- ^ @move.typeChangerBoosted = this.effect@ (Aerilate, Galvanize, Pixilate, Refrigerate: abilities.ts 57-79): the ability index; with 'MESetType' it is the change.
  | MESheerForce
  -- ^ Sheer Force's @onModifyMove@ (abilities.ts 4204-4213) for a move with secondaries and no @hasSheerForceBoost@: @delete move.secondaries; delete move.self@
  -- (and `selfBoost` for Clangorous Soulblaze), then @move.hasSheerForce = true@.
  deriving (Eq, Show)

-- | Showdown's truthiness of a relay value: @false@ and 0 are falsy.
relayTruthy :: Relay -> Bool
relayTruthy r = case r of
  RBool False -> False
  RBounce -> False
  RNull -> False
  RInt 0 -> False
  RText t | T.null t -> False
  _ -> True

-- | The handlers written in Haskell. Each is named after the condition and event it implements.
data NativeId
  = NLogOnly
  -- ^ A handler whose only effect is a log line (@this.add(...)@): brn, par, psn and frz @onStart@.
  | NFieldLog !Bool
  -- ^ A handler of a side, field, weather or terrain condition whose only effect is its log line (view slice): @True@ for the start line
  -- (@onSideStart@, @onFieldStart@), @False@ for the end line. The line is 'Engine.Dispatch.fieldLogMsgs'.
  | NSingleTurnLog !T.Text
  -- ^ A volatile's @onStart@ that adds @-singleturn@ for the Pokemon (Protect and its kin, Endure, Focus Punch, Follow Me, Rage Powder, Beak Blast, Silk Trap): the effect's text.
  | NZeroToHeroSwitchIn
  -- ^ zerotohero @onSwitchIn@: the Hero Palafin says so once ('Engine.State.monHeroShown').
  | NActivateOwn
  -- ^ A handler whose only effect is @-activate@ for its Pokemon with the running ability or item itself (Ripen's @onTryEatItem@).
  | NActivateLog !T.Text
  -- ^ A volatile's @onStart@ that adds @-activate@ for the Pokemon with one effect (trapped): the effect's text.
  | NSingleMoveLog !T.Text !Bool
  -- ^ The same with @-singlemove@ (Destiny Bond, Glaive Rush), and whether the line is @[silent]@.
  | NBrnResidual
  | NPsnResidual
  | NToxStart
  | NToxSwitchIn
  | NToxResidual
  | NParModifySpe
  | NParBeforeMove
  | NFrzBeforeMove
  | NFrzModifyMove
  | NFrzAfterMoveSecondary
  | NFrzDamagingHit
  | NFlinchBeforeMove
  | NTechnician
  | NWiseGlasses
  | NExpertBelt
  | NFilterLike
  | NLeftovers
  | NBlackSludge
  | NLifeOrbRecoil
  | NRockyHelmet
  | NFlameOrb
  | NToxicOrb
  | NAssaultVestDisable
  | NStealthRockSwitchIn
  | NLayerStart
  -- ^ @this.effectState.layers = 1@ (spikes, toxicspikes @onSideStart@).
  | NSpikesRestart
  | NToxicSpikesRestart
  | NSpikesSwitchIn
  | NToxicSpikesSwitchIn
  | NStickyWebSwitchIn
  | NToxicDebris
  | NEmbodyAspectTeal
  -- ^ embodyaspectteal @onStart@: +1 Speed once per ability state, for a terastallized Ogerpon-Teal-Tera.
  | NLightClayDuration
  -- ^ reflect, lightscreen @durationCallback@: 8 with a Light Clay user, else 5.
  | NTailwindDuration
  | NTrickRoomDuration
  | NReflectDamage
  | NLightScreenDamage
  | NTrickRoomRestart
  | NWeatherDuration
  -- ^ A weather's @durationCallback@: 8 turns when the setter holds its rock (heatrock, damprock, smoothrock, icyrock).
  | NWeatherResidual
  -- ^ @onFieldResidual@: a log line, then @eachEvent('Weather')@.
  | NWeatherResidualIfActive
  -- ^ The same when @field.isWeather(own id)@ (sandstorm, snowscape).
  | NSandstormWeather
  -- ^ sandstorm @onWeather@: chip damage of @baseMaxhp / 16@ behind the weather immunity.
  | NSandstormSpD
  | NSnowscapeDef
  | NSunnyDayDamage
  | NRainDanceDamage
  | NSunnyDayImmunity
  | NSandRushImmunity
  | NHydration
  | NDrought
  | NDrizzle
  | NSandStream
  | NSnowWarning
  | NTerrainDuration
  -- ^ A terrain's @durationCallback@: 8 turns when the setter holds Terrain Extender, else 5.
  | NElectricTerrainSetStatus
  | NElectricTerrainTryAddVolatile
  | NElectricTerrainPower
  | NGrassyTerrainPower
  | NGrassyTerrainHeal
  | NMistyTerrainSetStatus
  | NMistyTerrainTryAddVolatile
  | NMistyTerrainPower
  | NPsychicTerrainTryHit
  | NPsychicTerrainPower
  | NOvercoatImmunity
  | NOvercoatTryHit
  | NLeafGuardSetStatus
  | NLeafGuardTryAddVolatile
  | NElectricSurge
  | NGrassySurge
  | NPsychicSurge
  | NMistySurge
  | NParadoxStart
  -- ^ protosynthesis, quarkdrive @condition.onStart@: @fromBooster@ when the effect is Booster Energy, @bestStat@.
  | NParadoxAtk
  | NParadoxDef
  | NParadoxSpA
  | NParadoxSpD
  | NParadoxSpe
  | NUnburdenSpe
  | NProtosynthesisStart
  | NProtosynthesisWeatherChange
  | NProtosynthesisEnd
  | NQuarkDriveStart
  | NQuarkDriveTerrainChange
  | NQuarkDriveEnd
  | NUnburdenAfterUseItem
  | NUnburdenEnd
  | NBoosterTakeItem
  -- ^ boosterenergy @onTakeItem@: a Paradox species cannot lose it.
  | NUnburdenTakeItem
  -- ^ unburden @onTakeItem@: adds the volatile.
  | NKnockOffPower
  -- ^ knockoff @onBasePower@: 1.5 when the target holds an item that can be taken.
  | NKnockOffAfterHit
  -- ^ knockoff @onAfterHit@: the target loses its item.
  | NTrickTryImmunity
  -- ^ trick, switcheroo @onTryImmunity@: not against Sticky Hold.
  | NTrickHit
  -- ^ trick, switcheroo @onHit@: the two Pokemon swap items.
  | NThiefAfterHit
  -- ^ thief @onAfterHit@: the user takes the target's item when it has none.
  | NPoltergeistTryHit
  -- ^ poltergeist @onTryHit@: `-activate` with the target's item.
  | NPoltergeistTry
  -- ^ poltergeist @onTry@: fails against a target with no item.
  | NBoosterEnergyStart
  | NBoosterEnergyUpdate
  -- Moves' own handlers (slice 4a). Each is named for the move and the callback; a body shared by several moves is
  -- named for what it does.
  | NWeightPower
  -- ^ lowkick, grassknot @basePowerCallback@: the target's weight bands.
  | NHeavySlamPower
  | NHexPower
  | NStoredPower
  -- ^ storedpower, powertrip @basePowerCallback@: @move.basePower + 20 * pokemon.positiveBoosts()@.
  | NAcrobaticsPower
  | NRisingVoltagePower
  | NDynamaxTryHit
  -- ^ lowkick, grassknot, heavyslam @onTryHit@: fails against a Dynamaxed target; nothing is ever Dynamaxed here.
  | NFacadePower
  | NPsybladePower
  | NExpandingForcePower
  | NExpandingForceModifyMove
  -- ^ @move.target = 'allAdjacentFoes'@ under Psychic Terrain: the same single foe in singles.
  | NFickleBeamPower
  | NRainAccuracyModifyMove
  -- ^ thunder, hurricane @onModifyMove@: accuracy @true@ in rain, 50 in sun.
  | NBlizzardModifyMove
  | NBleakwindModifyMove
  | NWeatherBallType
  | NWeatherBallModifyMove
  | NTerrainPulseType
  | NTerrainPulseModifyMove
  | NIvyCudgelType
  -- ^ @onModifyType@ by the Pokemon's species name (Ogerpon's forms, which are not species here).
  | NFreezeDryEffectiveness
  | NFlyingPressEffectiveness
  | NGrassyGlidePriority
  | NHalfHpDamage
  -- ^ ruination, superfang @damageCallback@: @clampIntRange(floor(target.hp / 2), 1)@.
  | NVenoshockPower
  -- ^ venoshock, barbbarrage @onBasePower@: a poisoned target doubles the power.
  | NBrinePower
  -- Moves' own handlers (slice 4b).
  | NWeatherHeal
  -- ^ moonlight, synthesis, morningsun @onHit@: heal @modify(maxhp, factor)@, the factor by the weather.
  | NShoreUpHeal
  | NHealCureStatus
  -- ^ junglehealing, lunarblessing @onHit@: heal a quarter, then @cureStatus()@.
  | NStrengthSapHit
  | NPainSplitHit
  | NRoostStart
  -- ^ roost @condition.onStart@: false for a terastallized target (data/moves.ts 15449-15453), so the volatile is not added.
  | NRoostType
  -- ^ roost @condition.onType@: the Pokemon's types without Flying, applied by 'Engine.Damage.monTypes'.
  -- Moves' own handlers (slice 4c).
  | NHazardSweepAfterHit
  -- ^ rapidspin, mortalspin @onAfterHit@: the user's side loses its entry hazards.
  | NIceSpinnerAfterHit
  -- ^ icespinner @onAfterHit@: @this.field.clearTerrain()@.
  | NCeaselessEdgeAfterHit
  -- ^ ceaselessedge @onAfterHit@: Spikes on the foe's side.
  | NStoneAxeAfterHit
  -- ^ stoneaxe @onAfterHit@: Stealth Rock on the foe's side.
  | NAfterSubDamage
  -- ^ The @onAfterSubDamage@ of the moves above: it runs where a hit lands on a Substitute ('Engine.Dispatch.moveAfterSubDamage').
  | NDefogHit
  | NTidyUpHit
  | NClearSmogHit
  | NCourtChangeHitField
  | NHazeHitField
  | NScreenBreakTryHit
  -- ^ brickbreak, psychicfangs, ragingbull @onTryHit@: the target's side loses Reflect, Light Screen and Aurora Veil.
  | NRagingBullType
  -- ^ @onModifyType@ by the Pokemon's species name (Tauros's Paldean forms, which are not species here).
  | NAuroraVeilTry
  -- ^ auroraveil @onTry@: fails unless the weather is snow.
  | NAuroraVeilDamage
  -- ^ auroraveil @condition.onAnyModifyDamage@.
  | NTeleportTry
  -- ^ teleport @onTry@: fails when the side cannot switch.
  | NPartingShotHit
  -- ^ partingshot @onHit@: drops the target's Attack and Special Attack; when neither drops, the move loses its @selfSwitch@.
  -- slice 7d
  | NSuckerPunchTry
  -- ^ suckerpunch, thunderclap @onTry@: fails unless the target has a queued attacking move.
  | NChillyReceptionCharge
  -- ^ chillyreception @priorityChargeCallback@: the user takes the move's volatile.
  | NRegeneratorSwitchOut
  -- ^ regenerator @onSwitchOut@: @pokemon.heal(baseMaxhp / 3)@.
  | NNaturalCureSwitchOut
  -- ^ naturalcure @onSwitchOut@: @pokemon.clearStatus()@.
  | NEjectButtonAfterMoveSecondary
  -- ^ ejectbutton @onAfterMoveSecondary@: the holder switches out.
  | NRedCardAfterMoveSecondary
  -- ^ redcard @onAfterMoveSecondary@: the attacker is forced out.
  | NEjectPackAfterBoost
  -- ^ ejectpack @onAfterBoost@: any negative capped stage sets @eject@ (the item state's 'esA'), unless the move in use is Parting Shot.
  | NEjectPackTrigger
  -- ^ ejectpack @onAnySwitchIn@, @onAnyAfterMove@ and @onResidual@: with @eject@ set, @useItem()@ on the holder, then delete @eject@.
  | NEjectPackUseItem
  -- ^ ejectpack @onUseItem@: false when the holder's side cannot switch or an active Pokemon has @switchFlag === true@.
  | NEjectPackUse
  -- ^ ejectpack @onUse@: the holder's @switchFlag = true@.
  | NEjectPackEnd
  -- ^ ejectpack @onEnd@: delete @eject@.
  -- slice 7a: the protect family
  | NStallStart
  -- ^ stall @onStart@: @counter = 3@ (data/conditions.ts 443-447).
  | NStallStallMove
  -- ^ stall @onStallMove@: @randomChance(1, counter)@, deleting the volatile on a failure.
  | NStallRestart
  -- ^ stall @onRestart@: the counter triples while below 729, and the duration is 2 again.
  | NStallPrepareHit
  -- ^ protect, spikyshield, banefulbunker, endure @onPrepareHit@: `!!this.queue.willAct() && this.runEvent('StallMove', pokemon)`.
  | NStallHit
  -- ^ the same four moves' @onHit@: @pokemon.addVolatile('stall')@.
  | NProtectTryHit
  -- ^ protect @condition.onTryHit@ (priority 3): a move with the @protect@ flag is blocked (@NOT_FAIL@).
  | NSpikyShieldTryHit
  -- ^ spikyshield @condition.onTryHit@: as Protect's, and a contact move costs its user @baseMaxhp / 8@.
  | NBanefulBunkerTryHit
  -- ^ banefulbunker @condition.onTryHit@: as Protect's, and a contact move poisons its user.
  | NInertZMaxHit
  -- ^ spikyshield, banefulbunker @condition.onHit@: acts only for a Z or Max move, of which there are none.
  | NEndureDamage
  -- ^ endure @condition.onDamage@ (priority -10): a move's damage of at least the holder's HP leaves it 1 HP.
  -- slice 7e
  | NChoiceItemStart
  -- ^ choiceband, choicescarf, choicespecs @onStart@: `pokemon.removeVolatile('choicelock')` (data/items.ts 971-1040).
  | NChoiceItemModifyMove
  -- ^ the same items' @onModifyMove@: `pokemon.addVolatile('choicelock')`, which records the move in use.
  | NChoiceLockStart
  -- ^ choicelock @onStart@ (data/conditions.ts 326-330): `effectState.move = activeMove.id`; the move is recorded by 'NChoiceItemModifyMove'.
  | NChoiceLockBeforeMove
  | NChoiceLockDisableMove
  -- slice 7c
  | NEncoreStart
  -- ^ encore @condition.onStart@: fails without a usable last move; records the move and adds a turn when the target has no move queued.
  | NEncoreOverride
  -- ^ encore @condition.onOverrideAction@: the encored move's id when the chosen move is another.
  | NEncoreResidual
  -- ^ encore @condition.onResidual@: ends when the encored move has no PP (or no slot).
  | NEncoreDisable
  -- ^ encore @condition.onDisableMove@: every move but the encored one is disabled.
  | NTauntStart
  -- ^ taunt @condition.onStart@: one more turn when the target has already been on the field a turn and has no move queued.
  | NTauntBeforeMove
  -- ^ taunt @condition.onBeforeMove@: a Status move other than Me First fails.
  | NTauntDisable
  -- ^ taunt @condition.onDisableMove@: every Status move other than Me First is disabled.
  -- slice 7b
  | NSubstituteTryHit
  -- ^ substitute @onTryHit@ (data/moves.ts 18321-18330): fails (NOT_FAIL) with a Substitute already, or with HP at most a quarter of
  -- the maximum, or a maximum of 1.
  | NSubstituteHit
  -- ^ substitute @volatileStatus@ then @onHit@ (runMoveEffects adds the volatile, then @directDamage(target.maxhp / 4)@).
  | NSubstituteStart
  -- ^ substitute @condition.onStart@: @effectState.hp = floor(target.maxhp / 4)@ (the state's 'esA').
  | NSubstituteTryPrimaryHit
  -- ^ ESCAPE HATCH: substitute. @condition.onTryPrimaryHit@, the test only: the hit is the Substitute's (a result of @HIT_SUBSTITUTE@, 0)
  -- unless the user is the target or the move has @bypasssub@ or @infiltrates@; a status move fails (the @getDamage@ of a move with no
  -- base power is undefined, @null@ here). The damage is 'Engine.Turn.hitSubstitute', where @getDamage@ lives.
  -- slice 8a
  | NIntimidateStart
  -- ^ intimidate @onStart@: Attack -1 to the foe, unless it has a Substitute.
  | NDauntlessShieldStart
  -- ^ dauntlessshield @onStart@: Defense +1, once per battle for each Pokemon ('Engine.State.monShieldBoost').
  | NDefiantAfterEachBoost
  -- ^ defiant @onAfterEachBoost@: a stat the foe lowered gives Attack +2.
  | NContraryChangeBoost
  -- ^ contrary @onChangeBoost@: every change is negated.
  | NClearBodyTryBoost
  -- ^ clearbody @onTryBoost@: the drops that the foe causes are deleted.
  | NGuardDogTryBoost
  -- ^ guarddog @onTryBoost@ (priority 2): Intimidate's Attack drop becomes Attack +1.
  | NGuardDogDragOut
  -- ^ guarddog @onDragOut@ (priority 1): returns null, so the Pokemon cannot be forced out.
  | NInnerFocusTryAddVolatile
  -- ^ innerfocus @onTryAddVolatile@: flinch returns null.
  | NInnerFocusTryBoost
  -- ^ innerfocus @onTryBoost@: Intimidate's Attack drop is deleted.
  | NBigPecksTryBoost
  -- ^ bigpecks @onTryBoost@: the foe's Defense drop is deleted.
  | NMirrorArmorTryBoost
  -- ^ mirrorarmor @onTryBoost@: each drop that the foe causes is deleted and reflected onto it.
  | NKeenEyeTryBoost
  -- ^ keeneye @onTryBoost@: the foe's accuracy drop is deleted.
  | NKeenEyeModifyMove
  -- ^ keeneye @onModifyMove@: @move.ignoreEvasion = true@ (the edit 'MEIgnoreEvasion').
  | NWeakArmorDamagingHit
  -- ^ weakarmor @onDamagingHit@: a Physical move gives Defense -1 and Speed +2.
  | NJustifiedDamagingHit
  -- ^ justified @onDamagingHit@: a Dark move gives Attack +1.
  | NGooeyDamagingHit
  -- ^ gooey @onDamagingHit@: a contact move gives the attacker Speed -1.
  | NSpeedBoostResidual
  -- ^ speedboost @onResidual@: Speed +1 once the Pokemon has been on the field a turn.
  -- slice 8b
  | NMultiscale
  -- ^ multiscale @onSourceModifyDamage@: the holder at full HP halves the damage.
  | NSharpness
  -- ^ sharpness @onBasePower@: a slicing move, chainModify(1.5).
  | NTintedLens
  -- ^ tintedlens @onModifyDamage@: a resisted hit, chainModify(2).
  | NGuts
  -- ^ guts @onModifyAtk@: any status, chainModify(1.5).
  | NSniper
  -- ^ sniper @onModifyDamage@: a critical hit, chainModify(1.5).
  | NHeatproofDamage
  -- ^ heatproof @onDamage@: burn damage is halved.
  | NPurifyingSaltSetStatus
  | NPurifyingSaltTryAddVolatile
  | NWaterBubbleSetStatus
  | NWaterBubbleUpdate
  | NFlashFireTryHit
  -- ^ flashfire @onTryHit@: a Fire move on the holder is absorbed, and the holder takes the @flashfire@ volatile.
  | NFlashFireEnd
  -- ^ flashfire @onEnd@: the holder loses the volatile.
  | NFlashFireBoost
  -- ^ flashfire @condition.onModifyAtk@ and @onModifySpA@.
  | NSupremeOverlordStart
  | NSupremeOverlordEnd
  -- ^ supremeoverlord @onEnd@ (data/abilities.ts 4740-4743): the `-end fallen<n>` line, unless the Pokemon is being called back or has none fallen.
  | NSupremeOverlordPower
  | NVesselOfRuinSpA
  | NUnawareModifyBoost
  -- slice 8c
  | NGoodAsGoldTryHit
  -- ^ goodasgold @onTryHit@: a Status move from another Pokemon is blocked (null).
  | NWaterAbsorbTryHit
  -- ^ waterabsorb @onTryHit@: a Water move from another Pokemon is blocked, and heals the holder a quarter.
  | NSapSipperTryHit
  -- ^ sapsipper @onTryHit@ (priority 1): a Grass move from another Pokemon is blocked, and raises the holder's Attack.
  | NSapSipperAllyTryHitSide
  -- ^ sapsipper @onAllyTryHitSide@: for an ally of the holder that is not the user; no ally exists in singles, so it never acts.
  | NSoundproofTryHit
  -- ^ soundproof @onTryHit@: a sound move from another Pokemon is blocked.
  | NSoundproofAllyTryHitSide
  -- ^ soundproof @onAllyTryHitSide@: logs only.
  | NBulletproofTryHit
  -- ^ bulletproof @onTryHit@: a bullet move is blocked.
  | NSturdyTryHit
  -- ^ sturdy @onTryHit@: an OHKO move is blocked (no OHKO move is accepted).
  | NSturdyDamage
  -- ^ sturdy @onDamage@ (priority -30): at full HP a move's damage of at least the HP leaves 1 HP.
  | NMagicGuardDamage
  -- ^ magicguard @onDamage@: every damage that is not a Move's is cancelled.
  | NPoisonHealDamage
  -- ^ poisonheal @onDamage@ (priority 1): psn and tox damage heals the holder an eighth instead.
  | NSweetVeilSetStatus
  -- ^ sweetveil @onAllySetStatus@: sleep is blocked.
  | NSweetVeilTryAddVolatile
  -- ^ sweetveil @onAllyTryAddVolatile@: yawn is blocked.
  -- slice 9j
  | NInsomniaUpdate
  -- ^ insomnia @onUpdate@: a sleeping holder is cured (a Worry Seed on a sleeper, a Skill Swap that hands it the ability).
  | NInsomniaSetStatus
  -- ^ insomnia @onSetStatus@: sleep is refused.
  | NInsomniaTryAddVolatile
  -- ^ insomnia @onTryAddVolatile@: yawn is refused (Yawn is not accepted).
  -- slice 8d
  | NFlameBodyDamagingHit
  -- ^ flamebody @onDamagingHit@: a contact move burns its user on a 3 in 10 draw.
  | NStaticDamagingHit
  -- ^ static @onDamagingHit@: the same, paralysis.
  | NRoughSkinDamagingHit
  -- ^ roughskin @onDamagingHit@ (order 1): a contact move costs its user @baseMaxhp / 8@.
  | NToxicChainDamagingHit
  -- ^ toxicchain @onSourceDamagingHit@: any damaging hit poisons the target badly on a 3 in 10 draw, but not through Shield Dust or Covert Cloak.
  | NBadDreamsResidual
  -- ^ baddreams @onResidual@ (order 28, subOrder 2): a sleeping foe takes @baseMaxhp / 8@.
  | NSynchronizeAfterSetStatus
  -- ^ synchronize @onAfterSetStatus@: the status is passed back to its source.
  | NMagicianAfterMoveSecondarySelf
  -- ^ magician @onAfterMoveSecondarySelf@: a user with no item takes the item of the target it hit.
  | NPickpocketAfterMoveSecondary
  -- ^ pickpocket @onAfterMoveSecondary@: a contact attacker's item goes to a holder with none.
  | NBerserkDamage
  -- ^ berserk @onDamage@: records in the ability state whether the damage came from a single-hit move ('esA' is @checkedBerserk@).
  | NBerserkAfterMoveSecondary
  -- ^ berserk @onAfterMoveSecondary@: +1 Special Attack when a move took the holder across half HP.
  | NAfterFaintBoost !BoostStat !(Maybe T.Text)
  -- ^ @onSourceAfterFaint@ of moxie (Attack), chillingneigh (Attack), grimneigh (Special Attack) and the two As Ones (the same stat, with the neighing ability as the effect, the
  -- 'Just' name): +length of the stat per faint, when a move caused it. (slice 10i: moxie's body, parametrized by the stat and an effect override.)
  | NShieldDustModifySecondaries
  -- ^ shielddust @onModifySecondaries@: only the secondaries with a @self@ effect remain.
  -- slice 8e
  | NPressureDeductPP
  -- ^ pressure @onDeductPP(target, source)@ (data/abilities.ts 3438-3444): `if (target.isAlly(source)) return; return 1`.
  | NPranksterModifyPriority
  -- ^ prankster @onModifyPriority(priority, pokemon, target, move)@ (3426-3433): a Status move gets +1 (and sets @pranksterBoosted@, which
  -- 'Engine.Turn.runMove' recomputes for the move in use).
  | NLiberoPrepareHit
  -- ^ libero and protean @onPrepareHit(source, target, move)@ (2319, 3498): once per ability state, the user takes the move's type.
  | NLiquidVoiceModifyType
  -- ^ liquidvoice @onModifyType(move, pokemon)@ (2417): a sound move becomes Water. 
  | NInfiltratorModifyMove
  -- ^ infiltrator @onModifyMove(move)@ (2132): @move.infiltrates = true@. An edit: 'MEInfiltrates'.
  -- slice 8f
  | NMoldBreakerModifyMove
  -- ^ moldbreaker @onModifyMove@ (data/abilities.ts 2694): @move.ignoreAbility = true@. It returns the edit
  -- 'MEIgnoreAbility' through the relay ('RMoveEdits').
  | NNeutralizingGasSwitchIn
  -- ^ neutralizinggas @onSwitchIn@ (data/abilities.ts 2909-2933), priority 2: logs, @abilityState.ending = false@, and ends what the gas
  -- ends on entry (Illusion, Slow Start and the strong weathers: none is supported).
  | NNeutralizingGasEnd
  -- ^ neutralizinggas @onEnd@ (2934-2965): when the last gas leaves, speed-sort the Pokemon in play and restart their abilities.
  | NMagicBounce
  -- ^ ESCAPE HATCH: magicbounce. @onTryHit@ and @onAllyTryHitSide@ (2440-2460), the test only: a reflectable move that has not bounced is
  -- stopped with 'RBounce', and 'Engine.Turn' uses it again on the user.
  -- slice 9a
  | NPlateTakeItem
  -- ^ earthplate, splashplate @onTakeItem(item, pokemon, source)@: an Arceus (num 493) holder or taker refuses.
  | NMaskTakeItem
  -- ^ wellspringmask, cornerstonemask @onTakeItem(item, source)@: an Ogerpon holder refuses.
  | NOgerponMaskPower
  -- ^ wellspringmask, cornerstonemask @onBasePower@: chainModify([4915, 4096]) for the mask's own Ogerpon forme (and its Tera forme).
  | NSoulDewPower
  -- ^ souldew @onBasePower@: a Latios or Latias user's Psychic and Dragon moves, chainModify([4915, 4096]).
  | NLightBallModify
  -- ^ lightball @onModifyAtk@ and @onModifySpA@: a Pikachu (any forme) holder, chainModify(2).
  | NEmbodyAspectWellspring
  | NEmbodyAspectCornerstone
  | NEmbodyAspectHearthflame
  -- ^ embodyaspect* @onStart@: once per ability state, a terastallized Ogerpon in the matching Tera forme gets +1 SpD, Def, Atk.
  | NDisguiseDamage
  -- ^ disguise @onDamage@ (priority 1): a Move's damage on an intact Mimikyu becomes 0 and sets @busted@.
  | NDisguiseCriticalHit
  -- ^ disguise @onCriticalHit@: an intact Mimikyu is not critically hit (unless the hit is on a Substitute or the move is blocked by immunity).
  | NDisguiseEffectiveness
  -- ^ disguise @onEffectiveness@: the type effectiveness is 0 against an intact Mimikyu. Read by 'Engine.Damage.hitTypeMod', not run as an event.
  | NDisguiseUpdate
  -- ^ disguise @onUpdate@: a busted Mimikyu changes forme to Busted and loses 1/8 of its HP.
  | NHyperspaceFuryTry
  -- ^ hyperspacefury @onTry@: only Hoopa-Unbound can use it.
  -- slice 9b
  | NSlpStart
  -- ^ slp @onStart@ (data/conditions.ts 52-66): @startTime = random(2, 5)@, @time = startTime@ (the status state's 'esB' and 'esA').
  | NSlpBeforeMove
  -- ^ slp @onBeforeMove@ (priority 10, 70-82): the counter goes down (twice with Early Bird); at 0 the Pokemon wakes and the move goes on, else the move is
  -- stopped unless it has @sleepUsable@.
  | NConfusionStart
  -- ^ confusion @onStart@ (data/conditions.ts 163-175): @time = random(2, 6)@, @random(3, 6)@ when Axe Kick's secondary adds it (the volatile state's 'esA').
  | NConfusionBeforeMove
  -- ^ confusion @onBeforeMove@ (priority 3, 179-196): the counter goes down, at 0 the volatile ends; else a 33 in 100 draw hits the Pokemon with typeless damage.
  | NAttractStart
  -- ^ attract @condition.onStart@ (data/moves.ts 718-733): fails unless the genders are a man and a woman; the volatile's 'esA' holds the source.
  | NAttractUpdate
  -- ^ attract @condition.onUpdate@ (734-741): the volatile goes when its source is no longer in play.
  | NAttractBeforeMove
  -- ^ attract @condition.onBeforeMove@ (priority 2, 742-748): `randomChance(1, 2)` stops the move.
  | NAttractTryImmunity
  -- ^ attract @onTryImmunity@ (753-755): only a man and a woman.
  | NRestTry
  -- ^ rest @onTry@ (data/moves.ts 14971-14987): fails when asleep, with Comatose, at full HP, or with Insomnia or Vital Spirit.
  | NRestHit
  -- ^ rest @onHit@ (14988-14994): @setStatus('slp')@ (it replaces any other status), the counter set to 3, then the heal of the whole HP.
  | NSleepTalkTry
  -- ^ sleeptalk @onTry@ (16880-16882): only for an asleep user (or Comatose).
  | NSleepTalkHit
  -- ^ ESCAPE HATCH: sleeptalk. @onHit@ (16883-16900): the @sample@ draw over the user's eligible moves; 'Engine.Turn' runs the @useMove@ it picks.
  | NAlluringVoiceSecondaryHit
  -- ^ alluringvoice @secondary.onHit@ (data/moves.ts 372-376): a target that raised a stat this turn becomes confused.
  | NCuteCharmDamagingHit
  -- ^ cutecharm @onDamagingHit@ (data/abilities.ts 799-805): a contact hit attracts its user on a 3 in 10 draw.
  | NPoisonPuppeteerAfterSetStatus
  -- ^ poisonpuppeteer @onAnyAfterSetStatus@ (3359-3365): a Pecharunt's move that poisons confuses the target.
  -- slice 9c
  | NLeechSeedStart
  -- ^ leechseed @condition.onStart@: the volatile's @sourceSlot@ (the source's side) is the state's 'esA'. Showdown's @addVolatile@ writes it before @Start@.
  | NLeechSeedResidual
  -- ^ leechseed @condition.onResidual@ (order 8): damage of an eighth to the holder and a heal of that damage to whoever is active in the source's slot.
  | NLeechSeedTryImmunity
  -- ^ leechseed @onTryImmunity@: a Grass type is immune.
  | NSaltCureResidual
  -- ^ saltcure @condition.onResidual@ (order 13): an eighth of the maximum HP, a quarter for a Water or Steel type.
  | NCurseResidual
  -- ^ curse @condition.onResidual@ (order 12): a quarter of the maximum HP.
  | NCurseModifyMove
  -- ^ curse @onModifyMove@: a user that is not a Ghost type makes the move one on itself.
  | NCurseTryHit
  -- ^ curse @onTryHit@: a user that is not a Ghost type loses the move's volatile and onHit and gets the self boosts; a Ghost user fails against a cursed target.
  | NCurseHit
  -- ^ curse @onHit@: the user loses half its maximum HP (@directDamage@).
  | NDestinyBondPrepareHit
  -- ^ destinybond @onPrepareHit@: `!pokemon.removeVolatile('destinybond')`: the move fails when the volatile was there.
  | NDestinyBondFaint
  -- ^ destinybond @condition.onFaint@: a Pokemon of the other side that fainted it with a move faints too.
  | NDestinyBondBeforeMove
  -- ^ destinybond @condition.onBeforeMove@ (priority -1): any move but Destiny Bond itself removes the volatile.
  | NDestinyBondMoveAborted
  -- ^ destinybond @condition.onMoveAborted@: the volatile goes.
  | NHealBlockDuration
  -- ^ healblock @condition.durationCallback@: 2 for Psychic Noise, else 5 (7 with Persistent: not on the whitelist).
  | NHealBlockStart
  -- ^ healblock @condition.onStart@: `source.moveThisTurnResult = true`.
  | NHealBlockDisable
  -- ^ healblock @condition.onDisableMove@: every move slot of a move with the @heal@ flag is disabled.
  | NHealBlockBeforeMove
  -- ^ healblock @condition.onBeforeMove@ (priority 6): a move with the @heal@ flag is stopped.
  | NHealBlockModifyMove
  -- ^ healblock @condition.onModifyMove@: the same, as a falsy @ModifyMove@ result.
  | NHealBlockTryHeal
  -- ^ healblock @condition.onTryHeal@: every heal of the holder fails.
  | NHealBlockRestart
  -- ^ healblock @condition.onRestart@: nothing for Psychic Noise.
  | NBurningJealousySecondaryHit
  -- ^ burningjealousy @secondary.onHit@ (data/moves.ts 2074): `if (target?.statsRaisedThisTurn) target.trySetStatus('brn', source, move)`, run by 'Engine.Dispatch.moveSecondaryHit'.
  | NThroatChopSecondaryHit
  -- ^ throatchop @secondary.onHit@ (data/moves.ts 19435-19440): `target.addVolatile('throatchop')`, run by 'Engine.Dispatch.moveSecondaryHit'.
  | NThroatChopDisable
  -- ^ throatchop @condition.onDisableMove@: every move slot of a sound move is disabled.
  | NThroatChopBeforeMove
  -- ^ throatchop @condition.onBeforeMove@ (priority 6): a sound move is stopped.
  | NThroatChopModifyMove
  -- ^ throatchop @condition.onModifyMove@: the same, as a falsy @ModifyMove@ result.
  | NSmackDownStart
  -- ^ smackdown @condition.onStart@: it applies to a Flying type, a Levitate holder or a Pokemon on a Magnet Rise (which it ends), and fails otherwise.
  | NSmackDownRestart
  -- ^ smackdown @condition.onRestart@: only `fly` and `bounce` react, and neither exists here.
  | NMagnetRiseTry
  -- ^ magnetrise @onTry@: fails against a Smack Down.
  | NMagnetRiseImmunity
  -- ^ magnetrise @condition.onImmunity@: Ground returns false (the event only runs for status keys).
  | NFocusEnergyCritRatio
  -- ^ focusenergy @condition.onModifyCritRatio@: +2.
  | NStockpileTry
  -- ^ stockpile @onTry@: fails at three layers.
  | NStockpileStart
  -- ^ stockpile @condition.onStart@: one layer, Defense and Special Defense +1 and a count of the stages that moved.
  | NStockpileRestart
  -- ^ stockpile @condition.onRestart@: one more layer up to three, the same boosts and count.
  | NStockpileEnd
  -- ^ stockpile @condition.onEnd@: the counted stages go back.
  | NPartiallyTrappedDuration
  -- ^ partiallytrapped @durationCallback@: `random(5, 7)` (8 with Grip Claw: not on the whitelist).
  | NPartiallyTrappedStart
  -- ^ partiallytrapped @onStart@: records the source (the state's 'esA'); Binding Band is not on the whitelist, so the divisor is 8.
  | NPartiallyTrappedResidual
  -- ^ partiallytrapped @onResidual@ (order 13): ends when the source left, fainted or has not been in play a turn, else an eighth of the maximum HP.
  | NPartiallyTrappedTrap
  -- ^ partiallytrapped @onTrapPokemon@: traps while the source is in play.
  | NFairyLockTrap
  -- ^ fairylock @condition.onTrapPokemon@: `pokemon.tryTrap()`.
  | NHealBellHit
  -- ^ healbell @onHit@: every Pokemon of the user's team is cured of its status, unless it is protected; the move fails when none was cured.
  | NSkillSwapHit
  -- ^ skillswap @onHit@: @battle.skillSwap(source, target)@.
  | NWorrySeedTryHit
  -- ^ worryseed @onTryHit@: fails against an ability with @cantsuppress@.
  | NWorrySeedTryImmunity
  -- ^ worryseed @onTryImmunity@: Truant and Insomnia holders are immune.
  | NWorrySeedHit
  -- ^ worryseed @onHit@: the target's ability becomes Insomnia.
  -- slice 9d
  | NLockedMoveStart
  -- ^ lockedmove @onStart@ (data/conditions.ts 264-267): @trueDuration = random(2, 4)@ (the state's 'esA') and @move = effect.id@ ('esB').
  | NLockedMoveRestart
  -- ^ lockedmove @onRestart@ (268-272): with @trueDuration >= 2@ the duration is 2 again.
  | NLockedMoveResidual
  -- ^ lockedmove @onResidual@ (257-263): a sleeping holder loses the volatile with no @End@, else @trueDuration--@.
  | NLockedMoveAfterMove
  -- ^ lockedmove @onAfterMove@ (273-277): with @duration === 1@ the volatile is removed.
  | NLockedMoveEnd
  -- ^ lockedmove @onEnd@ (278-281): @trueDuration <= 1@ adds @confusion@ (the fatigue; in the slice 9j set).
  | NLockedMoveLockMove
  -- ^ lockedmove @onLockMove@ (282-285): the move's id.
  | NMustRechargeBeforeMove
  -- ^ mustrecharge @onBeforeMove@ (priority 11, data/conditions.ts 367-373): the volatile goes and the move is cancelled with @null@.
  | NTwoTurnMoveStart
  -- ^ twoturnmove @onStart@ (291-313): @move = effect.id@, the move's own volatile, then @PrepareHit@.
  | NTwoTurnMoveEnd
  -- ^ twoturnmove @onEnd@ (314-316): the move's volatile goes.
  | NTwoTurnMoveLockMove
  -- ^ twoturnmove @onLockMove@ (317-319): the move's id.
  | NTwoTurnMoveMoveAborted
  -- ^ twoturnmove @onMoveAborted@ (320-322): the volatile goes.
  | NSolarTryMove
  -- ^ solarbeam, solarblade @onTryMove@ (data/moves.ts 17236-17252, 17274-17290).
  | NMeteorBeamTryMove
  -- ^ meteorbeam @onTryMove@ (11758-11769): as above with a Special Attack boost on the charge turn and no sun.
  | NPhantomForceTryMove
  -- ^ phantomforce @onTryMove@ (13324-13334): as meteorbeam without the boost.
  | NSolarBasePower
  -- ^ solarbeam, solarblade @onBasePower@ (17253-17259): halved in rain, sand, hail and snow.
  | NPowerHerbChargeMove
  -- ^ powerherb @onChargeMove@ (data/items.ts 4800-4806): the item is used and the charge turn skipped.
  -- slice 9e
  | NSlotRestart
  -- ^ wish and futuremove @onRestart@: log a hint and return false, so a second use on a slot that already has the condition fails.
  | NWishStart
  -- ^ wish @condition.onStart(pokemon, source)@ (data/moves.ts 20933): @hp = source.maxhp / 2@ (the state's 'esA', the amount @heal@ truncates) and
  -- @startingTurn = getOverflowedTurnCount()@ ('esB').
  | NWishResidual
  -- ^ wish @condition.onResidual@ (order 4): once the turn count has passed @startingTurn@, remove the condition (its @onEnd@ heals).
  | NWishEnd
  -- ^ wish @condition.onEnd@: the Pokemon in the slot, if it has not fainted, is healed by @hp@ through @battle.heal@.
  | NHealingWishTryHit
  -- ^ healingwish and lunardance @onTryHit(source)@ (data/moves.ts 8362, 10578): fails (NOT_FAIL, `-fail`) when the user's side cannot switch.
  | NHealingWishSwitchIn
  -- ^ healingwish and lunardance @condition.onSwitchIn(target)@: @singleEvent('Swap', ...)@ on the condition.
  | NHealingWishSwap
  -- ^ healingwish @condition.onSwap(target)@: a Pokemon with HP missing or a status is fully healed and cured, and the condition ends.
  | NLunarDanceSwap
  -- ^ lunardance @condition.onSwap(target)@: as Healing Wish's, and a Pokemon with any move short of PP counts and gets all its PP back.
  | NFutureSightTry
  -- ^ futuresight @onTry(source, target)@ (data/moves.ts 6405): adds the @futuremove@ slot condition to the target's slot and stores the user; a
  -- success is NOT_FAIL (the move ends there, a success), a slot that already has one fails. Run where 'Engine.Turn.useMoveWith' runs the move's Try.
  | NFutureMoveStart
  -- ^ futuremove @onStart(target)@ (data/conditions.ts 381): @endingTurn = (turn - 1) + 2@ ('esA').
  | NFutureMoveResidual
  -- ^ futuremove @onResidual@ (order 3): once @getOverflowedTurnCount() >= endingTurn@ the turn has come: 'RFutureMoveDue' (ESCAPE HATCH: futuremove).
  | NFutureMoveEnd
  -- ^ futuremove @onEnd@: no body of its own. ESCAPE HATCH: futuremove. The delayed hit runs in 'Engine.Dispatch.removeSlotConditionWith', which has the
  -- hit that 'Engine.Turn' supplies.
  -- slice 9f
  | NCounterBeforeTurn
  -- ^ counter, mirrorcoat @beforeTurnCallback(pokemon)@: `pokemon.addVolatile('counter')` (or 'mirrorcoat'). Run by the @beforeTurnMove@ action.
  | NCounterDamage
  -- ^ counter, mirrorcoat @damageCallback(pokemon)@: the volatile's damage, or 1 when it is 0; 0 with no volatile.
  | NCounterTry
  -- ^ counter, mirrorcoat @onTry(source)@: fails with no volatile or with its slot still null.
  | NCounterStart
  -- ^ counter, mirrorcoat @condition.onStart@: `slot = null; damage = 0` (the state's 'esB' = -1 and 'esA' = 0).
  | NCounterDamagingHit
  -- ^ counter, mirrorcoat @condition.onDamagingHit(damage, target, source, move)@: a Physical (Counter) or Special (Mirror Coat) hit records the
  -- attacker's slot and twice the damage.
  | NEndeavorDamage
  -- ^ endeavor @damageCallback(pokemon, target)@: `target.getUndynamaxedHP() - pokemon.hp`.
  | NEndeavorTryImmunity
  -- ^ endeavor @onTryImmunity(target, pokemon)@: `pokemon.hp < target.hp`.
  | NPaybackPower
  -- ^ payback @basePowerCallback@: doubled unless the target switched in this turn or is still to move.
  | NFailedMovePower
  -- ^ temperflare, stompingtantrum @basePowerCallback@: doubled after the user's move last turn failed.
  | NAvalanchePower
  -- ^ avalanche @basePowerCallback@: doubled when the target damaged the user this turn.
  | NEruptionPower
  -- ^ eruption @basePowerCallback@: @move.basePower * pokemon.hp / pokemon.maxhp@.
  | NElectroBallPower
  -- ^ electroball @basePowerCallback@: by the ratio of the two Speed stats.
  | NBeatUpPower
  -- ^ beatup @basePowerCallback@: from the Attack of the next ally in @move.allies@.
  | NBeatUpModifyMove
  -- ^ beatup @onModifyMove(move, pokemon)@: @move.allies@ and @move.multihit@.
  | NTripleAxelPower
  -- ^ tripleaxel @basePowerCallback@: `20 * move.hit`.
  -- slice 9g: the moves' own bodies, each run at its own call site in "Engine.Dispatch"
  | NFirstImpressionTry
  -- ^ firstimpression @onTry(source)@ (data/moves.ts 5479): fails after the user's first move action since it came out (`activeMoveActions > 1`).
  | NUpperHandTry
  -- ^ upperhand @onTry(source, target)@: fails unless the target has a queued move action (data/moves.ts 20194) of priority above 0.1 that is not a Status move.
  | NCrashMoveFail
  -- ^ highjumpkick, axekick, supercellslam @onMoveFail@: the user takes @baseMaxhp / 2@ (an effect that is no Move).
  | NSteelBeamMoveFail
  -- ^ steelbeam @onMoveFail@: the user takes @round(maxhp / 2)@, unless the move is a multi-hit one.
  | NMistyExplosionPower
  -- ^ mistyexplosion @onBasePower@: 1.5 under Misty Terrain for a grounded user.
  | NBellyDrumHit
  -- ^ bellydrum @onHit@: fails at half HP or less, Attack at +6 or a maximum of 1; else costs half the maximum and raises Attack by 12.
  | NTakeHeartHit
  -- ^ takeheart @onHit@: Special Attack and Special Defense +1, then cures the status.
  | NClangorousTry
  -- ^ clangoroussoul @onTry@: fails at 33% HP or less or a maximum of 1.
  | NClangorousTryHit
  -- ^ clangoroussoul @onTryHit@: applies the move's boosts itself (a failed boost is null) and deletes them from the move.
  | NClangorousHit
  -- ^ clangoroussoul @onHit@: the user takes @maxhp * 33 / 100@ (directDamage).
  | NGrowthModifyMove
  -- ^ growth @onModifyMove@: in sun the boosts are Attack and Special Attack +2.
  | NSparklingAriaAfterMove
  -- ^ sparklingaria @onAfterMove@: cures the burn of the targets that took the move's secondary.
  -- slice 9h
  | NBerserkTryEatItem
  -- ^ berserk @onTryEatItem@ (data/abilities.ts 421-429): a healing berry (Sitrus is the one on the whitelist) is refused while @checkedBerserk@ is false.
  | NSitrusUpdate
  -- ^ sitrusberry @onUpdate@ (items.ts): @hp <= maxhp / 2@ eats it.
  | NSitrusTryEatItem
  -- ^ sitrusberry @onTryEatItem@: `runEvent('TryHeal', pokemon, null, this.effect, baseMaxhp / 4)` must pass.
  | NSitrusEat
  -- ^ sitrusberry @onEat@: `this.heal(pokemon.baseMaxhp / 4)`.
  | NPinchBerryUpdate
  -- ^ lansatberry and salacberry @onUpdate@: @hp <= maxhp / 4@ (or half with Gluttony, which is not on the whitelist) eats it.
  | NLansatEat
  -- ^ lansatberry @onEat@: `pokemon.addVolatile('focusenergy')`.
  | NSalacEat
  -- ^ salacberry @onEat@: `this.boost({ spe: 1 })`.
  | NKeeAfterMoveSecondary
  -- ^ keeberry @onAfterMoveSecondary@: a Physical move eats it.
  | NKeeEat
  -- ^ keeberry @onEat@: `this.boost({ def: 1 })`.
  | NLumAfterSetStatus
  -- ^ lumberry @onAfterSetStatus@ (priority -1): eats it.
  | NLumUpdate
  -- ^ lumberry @onUpdate@: a status or confusion eats it.
  | NLumEat
  -- ^ lumberry @onEat@: `pokemon.cureStatus(); pokemon.removeVolatile('confusion')`.
  | NChestoUpdate
  -- ^ chestoberry @onUpdate@: sleep eats it.
  | NChestoEat
  -- ^ chestoberry @onEat@: sleep is cured.
  | NResistBerry
  -- ^ shucaberry, colburberry, tangaberry, chopleberry and roseliberry @onSourceModifyDamage@: a super effective hit of the berry's type, not on a
  -- Substitute, eats the berry and halves the damage. The type is the berry's (a table in 'Engine.Dispatch').
  | NCustapFractionalPriority
  -- ^ custapberry @onFractionalPriority@ (priority -2): at a quarter of the HP or less, with no priority yet, eats the berry for +0.1.
  | NQuickClawFractionalPriority
  -- ^ quickclaw @onFractionalPriority@ (priority -2): a 1 in 5 draw for +0.1.
  | NFlingPrepareHit
  -- ^ fling @onPrepareHit@ (data/moves.ts 5738-5773): takes the item's power and effect, and adds the @fling@ volatile.
  | NFlingUpdate
  -- ^ the @fling@ volatile's @onUpdate@ (5774-5792): the item goes, with the lines of a used item.
  | NBugBiteHit
  -- ^ bugbite @onHit@ (data/moves.ts 1923-1934): eats the target's berry.
  | NRecycleHit
  -- ^ recycle @onHit@ (14831-14842): restores @lastItem@.
  -- slice 9i (held items, data/items.ts)
  | NAirBalloonDamagingHit
  -- ^ airballoon @onDamagingHit@ and @onAfterSubDamage@: the item pops (no @useItem@: no @lastItem@, no boosts, no @UseItem@ event).
  | NFocusSash
  -- ^ focussash @onDamage@ (priority -40).
  | NLoadedDiceModifyMove
  -- ^ loadeddice @onModifyMove@: @delete move.multiaccuracy@ (Triple Axel, Population Bomb; 'MENoMultiAccuracy').
  | NWeaknessPolicy
  -- ^ weaknesspolicy @onDamagingHit@.
  | NThroatSpray
  -- ^ throatspray @onAfterMoveSecondarySelf@.
  | NMentalHerbUpdate
  -- ^ mentalherb @onUpdate@.
  | NMirrorHerbFoeAfterBoost
  -- ^ mirrorherb @onFoeAfterBoost@: the item state holds the accumulated boosts ('mirrorBoostsOf').
  | NMirrorHerbTrigger
  -- ^ mirrorherb @onAnySwitchIn@, @onAnyAfterMove@, @onAnyAfterTerastallization@ and @onResidual@.
  | NMirrorHerbUse
  -- ^ mirrorherb @onUse@.
  | NMirrorHerbEnd
  -- ^ mirrorherb @onEnd@.
  | NWideLens
  -- ^ widelens @onSourceModifyAccuracy@ (priority -2).
  | NScopeLens
  -- ^ scopelens @onModifyCritRatio@.
  | NStickyBarbResidual
  -- ^ stickybarb @onResidual@ (order 28, subOrder 3).
  | NStickyBarbHit
  -- ^ stickybarb @onHit@ (the event @Hit@ run on the target after the move's own @onHit@).
  | NPunchingGloveBasePower
  -- ^ punchingglove @onBasePower@ (priority 23).
  | NPunchingGloveModifyMove
  -- ^ punchingglove @onModifyMove@ (priority 1): a punch move loses its contact flag ('MENoContact').
  | NMetronomeItemStart
  -- ^ the Metronome item's @onStart@: `pokemon.addVolatile('metronome')`.
  | NMetronomeStart
  -- ^ the @metronome@ volatile's @onStart@: `lastMove = ''`, `numConsecutive = 0` ('esB' and 'esA').
  | NMetronomeTryMove
  -- ^ the volatile's @onTryMove@ (priority -2).
  | NMetronomeModifyDamage
  -- ^ the volatile's @onModifyDamage@.
  -- slice 10a
  | NAdaptabilityModifySTAB
  -- ^ adaptability @onModifySTAB@: the relay is the STAB scaled by 4096.
  | NAnalyticBasePower
  -- ^ analytic @onBasePower@ (priority 21).
  | NPriorityBlockTryMove
  -- ^ armortail, dazzling and queenlymajesty @onFoeTryMove@: one body, three abilities (10a's, 10d's).
  | NRuinModify !RuinStat
  -- ^ tabletsofruin @onAnyModifyAtk@, swordofruin @onAnyModifyDef@, beadsofruin @onAnyModifySpD@ (vesselofruin's @NVesselOfRuinSpA@ is the fourth, kept as it was).
  | NPowerSpotBasePower
  -- ^ powerspot @onAllyBasePower@ (abilities.ts 3415-3420): `attacker !== this.effectState.target` -> x1.3. In singles the attacker is the holder itself, except for the hit of a Future Sight whose user has since left.
  | NBatteryBasePower
  -- ^ battery @onAllyBasePower@ (abilities.ts 344-349): the same for a Special move.
  | NSinglesNoOp
  -- ^ A handler Showdown runs in singles that returns before any write or draw there (Commander, Minus, Plus, Propeller Tail, Stalwart, Symbiosis,
  -- Telepathy): it is collected and takes part in the speed sort.
  | NAbsorbTryHit !AbsorbKind
  -- ^ voltabsorb, stormdrain and wellbakedbody @onTryHit@.
  | NHitBoostDamagingHit !HitBoostKind
  -- ^ stamina, watercompaction, steamengine and thermalexchange @onDamagingHit@.
  | NAccuracyModify !AccuracyKind
  -- ^ the @onModifyAccuracy@ and @onSourceModifyAccuracy@ bodies of sandveil, snowcloak, tangledfeet, wonderskin, compoundeyes and hustle.
  | NHustleModifyAtk
  -- ^ hustle @onModifyAtk@ (priority 5): @this.modify(atk, 1.5)@, the stat itself.
  | NFlagBasePower !PowerFlag
  -- ^ ironfist, megalauncher, toughclaws and punkrock @onBasePower@: a flag of the move.
  | NSourceDamage !SourceDamageKind
  -- ^ fluffy, icescales and punkrock @onSourceModifyDamage@.
  | NFlareBoostBasePower
  | NToxicBoostBasePower
  | NRecklessBasePower
  | NRivalryBasePower
  | NSandForceBasePower
  | NMarvelScaleModifyDef
  | NQuickFeetModifySpe
  | NStakeoutModifyAtk
  -- ^ stakeout @onModifyAtk@ and @onModifySpA@.
  | NThickFatModify
  -- ^ thickfat @onSourceModifyAtk@ and @onSourceModifySpA@.
  | NGaleWingsModifyPriority
  | NTriageModifyPriority
  | NMyceliumMightFractionalPriority
  | NMyceliumMightModifyMove
  | NQuickDrawFractionalPriority
  | NMercilessModifyCritRatio
  | NSnowCloakImmunity
  | NSimpleChangeBoost
  | NHyperCutterTryBoost
  | NLongReachModifyMove
  | NSolarPowerWeather
  | NSeedSowerDamagingHit
  | NHeavyMetalWeight
  | NLightMetalWeight
  -- ^ lightmetal @onModifyWeight@ (floatstone's, 10b, is the same body).
  -- slice 10b
  | NOriginPower
  -- ^ adamantorb, adamantcrystal, lustrousorb, lustrousglobe, griseousorb, griseouscore @onBasePower@ (priority 15): the species by item id.
  | NSpeciesTakeItem
  -- ^ adamantcrystal, lustrousglobe, griseouscore, rustedsword, rustedshield @onTakeItem@: a holder or taker of the item's species refuses.
  | NMuscleBand
  -- ^ muscleband @onBasePower@ (priority 16): a Physical move.
  | NBrightPowder
  -- ^ brightpowder @onModifyAccuracy@ (priority -2).
  | NZoomLens
  -- ^ zoomlens @onSourceModifyAccuracy@ (priority -2): the target is not about to move.
  | NEviolite
  -- ^ eviolite @onModifyDef@ and @onModifySpD@ (priority 2): the holder's base species is not fully evolved.
  | NFloatStone
  -- ^ floatstone @onModifyWeight@.
  | NIronBallEffectiveness
  -- ^ ironball @onEffectiveness@: read by 'Engine.Damage.hitTypeMod', not run as an event.
  | NShedShellTrap
  -- ^ shedshell @onTrapPokemon@ (priority -10).
  | NShedShellMaybeTrap
  -- ^ shedshell @onMaybeTrapPokemon@ (priority -10): `pokemon.maybeTrapped = false`.
  | NAbilityShieldSetAbility
  -- ^ abilityshield @onSetAbility@: null.
  | NUmbrellaStart
  -- ^ utilityumbrella @onStart@.
  | NUmbrellaUpdate
  -- ^ utilityumbrella @onUpdate@.
  | NUmbrellaEnd
  -- ^ utilityumbrella @onEnd@.
  -- slice 10c (berries and eating)
  | NStatusBerryUpdate
  -- ^ cheriberry, aspearberry, rawstberry and pechaberry @onUpdate@: their status is there, eat (keyed on the item).
  | NStatusBerryEat
  -- ^ the same four @onEat@: `cureStatus()` under the same test.
  | NPersimUpdate
  -- ^ persimberry @onUpdate@: confused, eat.
  | NPersimEat
  -- ^ persimberry @onEat@: `removeVolatile('confusion')`.
  | NPinchBoostEat
  -- ^ ganlonberry, liechiberry, petayaberry, apicotberry @onEat@: one stage of Defense, Attack, Special Attack, Special Defense (keyed on the item).
  | NStarfEat
  -- ^ starfberry @onEat@: `this.sample(stats)` of the stats below +6, then +2.
  | NHealBerryUpdate
  -- ^ aguavberry, figyberry, iapapaberry, magoberry, wikiberry @onUpdate@: a quarter of the HP, or half with Gluttony.
  | NHealBerryTryEatItem
  -- ^ the same five @onTryEatItem@: `runEvent('TryHeal', ..., baseMaxhp / 3)` must pass.
  | NHealBerryEat
  -- ^ the same five @onEat@: heal a third, then confusion for the nature that dislikes the berry's flavour.
  | NOranUpdate
  | NOranTryEatItem
  | NOranEat
  -- ^ oranberry: @onUpdate@ at half the HP, @onTryEatItem@ asks TryHeal for 10, @onEat@ heals 10.
  | NLeppaUpdate
  -- ^ leppaberry @onUpdate@: a move slot at 0 PP.
  | NLeppaEat
  -- ^ leppaberry @onEat@: 10 PP (20 with Ripen) to the first empty slot, else the first below its maximum.
  | NEnigmaHit
  -- ^ enigmaberry @onHit@: a super effective move eats it and heals a quarter.
  | NEnigmaTryEatItem
  -- ^ enigmaberry @onTryEatItem@: TryHeal for a quarter.
  | NJabocaDamagingHit
  -- ^ jabocaberry (Physical) and rowapberry (Special) @onDamagingHit@: eat, then the attacker loses an eighth (a quarter with Ripen).
  | NChilanModifyDamage
  -- ^ chilanberry @onSourceModifyDamage@: any Normal move, not on a Substitute.
  | NMicleResidual
  -- ^ micleberry @onResidual@: a quarter of the HP (half with Gluttony) eats it.
  | NMicleEat
  -- ^ micleberry @onEat@: `pokemon.addVolatile('micleberry')`.
  | NMicleAccuracy
  -- ^ the @micleberry@ volatile's @onSourceAccuracy@: a move that is no OHKO removes it and gains 4915/4096 of a numeric accuracy.
  | NGluttonyStart
  -- ^ gluttony @onStart@: `abilityState.gluttony = true` ('esA' 1).
  | NGluttonyDamage
  -- ^ gluttony @onDamage@: the same.
  | NCheekPouchEatItem
  -- ^ cheekpouch @onEatItem@: `this.heal(baseMaxhp / 3)`.
  | NCudChewEatItem
  -- ^ cudchew @onEatItem@: remembers the berry ('esA') and a counter ('esB').
  | NCudChewResidual
  -- ^ cudchew @onResidual@ (order 28, subOrder 2): the counter reaching 0 eats the berry again.
  | NHarvestResidual
  -- ^ harvest @onResidual@ (order 28, subOrder 2).
  | NRipenTryHeal
  | NRipenChangeBoost
  | NRipenSourceModifyDamage
  | NRipenEatItem
  -- ^ ripen: @onTryHeal@ and @onChangeBoost@ double a berry's, @onSourceModifyDamage@ halves once more after a resist berry, @onEatItem@ records that one.
  | NUnnerveStart
  -- ^ unnerve @onStart@ (and As One's): `effectState.unnerved = true` ('esA' 1).
  | NUnnerveEnd
  -- ^ unnerve @onEnd@: false.
  | NUnnerveFoeTryEatItem
  -- ^ unnerve @onFoeTryEatItem@: `!this.effectState.unnerved`.
  | NBelchTry
  | NBelchDisableMove
  -- ^ belch @onTry@ and @onDisableMove@: `pokemon.ateBerry`.
  | NStuffCheeksTry
  | NStuffCheeksDisableMove
  | NStuffCheeksHit
  -- ^ stuffcheeks: @onTry@ and @onDisableMove@ need a berry; @onHit@ is Defense +2, then `eatItem(true)`.
  | NTeatimeHitField
  -- ^ teatime @onHitField@: every Pokemon in play that holds a berry eats it.
  | NIncinerateHit
  -- ^ incinerate @onHit@: a berry (or gem) of the target is destroyed.
  -- slice 10d
  | NAftermathDamagingHit
  -- ^ aftermath @onDamagingHit@ (order 1): a contact move that leaves the holder at 0 HP costs the attacker a quarter.
  | NDampTryMove
  -- ^ damp @onAnyTryMove@: Explosion, Mind Blown, Misty Explosion and Self-Destruct fail.
  | NDampDamage
  -- ^ damp @onAnyDamage@: Aftermath's damage is cancelled.
  | NAromaVeilTryAddVolatile
  -- ^ aromaveil @onAllyTryAddVolatile@: attract, disable, encore, healblock, taunt and torment are refused.
  | NComatoseSetStatus
  -- ^ comatose @onSetStatus@: every status is refused.
  | NCursedBodyDamagingHit
  -- ^ cursedbody @onDamagingHit@: a 3 in 10 draw adds @disable@ to the attacker.
  | NEarthEaterTryHit
  -- ^ eartheater @onTryHit@: a Ground move heals the holder a quarter.
  | NEffectSporeDamagingHit
  -- ^ effectspore @onDamagingHit@: a contact attacker that is not immune to powder gets sleep, paralysis or poison from one @random(100)@ draw.
  | NElectromorphosisDamagingHit
  -- ^ electromorphosis @onDamagingHit@ (order 1): the holder gets the @charge@ volatile.
  | NIceBodyWeather
  -- ^ icebody @onWeather@: hail and snowscape heal a sixteenth.
  | NIceBodyImmunity
  -- ^ icebody @onImmunity@: hail damage is refused.
  | NImmunityUpdate
  -- ^ immunity @onUpdate@: poison is cured.
  | NImmunitySetStatus
  -- ^ immunity @onSetStatus@: poison and bad poison are refused.
  | NLimberUpdate
  -- ^ limber @onUpdate@: paralysis is cured.
  | NLimberSetStatus
  -- ^ limber @onSetStatus@: paralysis is refused.
  | NMagmaArmorUpdate
  -- ^ magmaarmor @onUpdate@: freeze is cured.
  | NMagmaArmorImmunity
  -- ^ magmaarmor @onImmunity@: freeze is refused.
  | NLightningRodTryHit
  -- ^ lightningrod @onTryHit@: an Electric move gives the holder +1 Special Attack.
  | NMotorDriveTryHit
  -- ^ motordrive @onTryHit@: an Electric move gives the holder +1 Speed.
  | NLiquidOozeTryHeal
  -- ^ liquidooze @onSourceTryHeal@: a drain, Leech Seed or Strength Sap heal damages the healer instead.
  | NMoodyResidual
  -- ^ moody @onResidual@ (order 28, subOrder 2): two @sample@ draws, +2 and -1.
  | NObliviousUpdate
  -- ^ oblivious @onUpdate@: attract and taunt are removed.
  | NObliviousImmunity
  -- ^ oblivious @onImmunity@: attract is refused.
  | NObliviousTryHit
  -- ^ oblivious @onTryHit@: Attract, Captivate and Taunt fail.
  | NOpportunistTrigger
  -- ^ opportunist @onAnySwitchIn@, @onAnyAfterMove@, @onAnyAfterTerastallization@ and @onResidual@: the saved boosts are applied.
  | NOwnTempoUpdate
  -- ^ owntempo @onUpdate@: confusion is removed.
  | NOwnTempoTryAddVolatile
  -- ^ owntempo @onTryAddVolatile@: confusion is refused.
  | NPickupResidual
  -- ^ pickup @onResidual@ (order 28, subOrder 2): the foe's used item, one @sample@ draw.
  | NPoisonPointDamagingHit
  -- ^ poisonpoint @onDamagingHit@.
  | NPoisonTouchDamagingHit
  -- ^ poisontouch @onSourceDamagingHit@.
  | NRainDishWeather
  -- ^ raindish @onWeather@: rain heals a sixteenth.
  | NRattledDamagingHit
  -- ^ rattled @onDamagingHit@: Dark, Bug and Ghost moves give +1 Speed.
  | NRattledAfterBoost
  -- ^ rattled @onAfterBoost@: Intimidate's Attack drop gives +1 Speed.
  | NRockHeadDamage
  -- ^ rockhead @onDamage@: recoil is cancelled.
  | NSandSpitDamagingHit
  -- ^ sandspit @onDamagingHit@: the weather becomes a sandstorm.
  -- slice 10e
  | NSereneGraceModifyMove
  -- ^ serenegrace @onModifyMove@ (priority -2): every secondary's chance doubled ('MEMultiplySecondaryChance').
  | NSheerForceModifyMove
  -- ^ sheerforce @onModifyMove@: a move with secondaries loses them and its @self@ ('MESheerForce').
  | NSheerForceBasePower
  -- ^ sheerforce @onBasePower@ (priority 21): `move.hasSheerForce` -> 5325 / 4096.
  | NSkillLinkModifyMove
  -- ^ skilllink @onModifyMove@: a ranged hit count becomes its top ('MEFixHits') and @multiaccuracy@ goes ('MENoMultiAccuracy').
  | NFlinchModifyMove
  -- ^ stench's, King's Rock's and Razor Fang's @onModifyMove@ (priority -1): a damaging move with no flinch secondary gets a 10% one ('MEAddSecondary').
  | NStrongJawBasePower
  -- ^ strongjaw @onBasePower@ (priority 19): a bite move, 1.5.
  | NUnseenFistModifyMove
  -- ^ unseenfist @onModifyMove@: a contact move loses its @protect@ flag ('MENoProtect').
  | NScrappyModifyMove
  -- ^ scrappy @onModifyMove@ (priority -5): Fighting and Normal moves ignore immunities ('MEIgnoreImmunityType').
  | NMindsEyeModifyMove
  -- ^ mindseye @onModifyMove@ (priority -5): @ignoreEvasion@ and Scrappy's edit.
  | NTypeChangerModifyType
  -- ^ galvanize's and pixilate's @onModifyType@ (priority -1): a Normal move becomes Electric or Fairy and is marked ('MESetType', 'METypeChangerBoosted').
  | NTypeChangerBasePower
  -- ^ galvanize's and pixilate's @onBasePower@ (priority 23): a move they marked, 4915 / 4096.
  | NTypeHitUseItem
  -- ^ absorbbulb's, luminousmoss's, cellbattery's and snowball's @onDamagingHit@: a hit of the item's type uses it (the type is read from the item).
  | NAdrenalineOrbAfterBoost
  -- ^ adrenalineorb @onAfterBoost@.
  | NBigRootTryHeal
  -- ^ bigroot @onTryHeal@ (priority 1).
  | NDestinyKnotAttract
  -- ^ destinyknot @onAttract@ (priority -100).
  | NFocusBandDamage
  -- ^ focusband @onDamage@ (priority -40).
  | NNormalGemTryPrimaryHit
  -- ^ normalgem @onSourceTryPrimaryHit@.
  | NGemBasePower
  -- ^ the @gem@ volatile's @onBasePower@ (priority 14).
  | NRoomServiceStart
  -- ^ roomservice @onStart@ (run as its SwitchIn, priority -1) and its @onAnyPseudoWeatherChange@.
  | NShellBellAfterMoveSecondarySelf
  -- ^ shellbell @onAfterMoveSecondarySelf@ (priority -1).
  | NWhiteHerbTrigger
  -- ^ whiteherb @onStart@, @onAnySwitchIn@ (priority -2), @onAnyAfterMove@ and @onResidual@ (order 29).
  | NWhiteHerbUse
  -- ^ whiteherb @onUse@.
  -- slice 10f
  | NElectroShotTryMove
  -- ^ electroshot @onTryMove@ (data/moves.ts 4636-4665): Meteor Beam's, and rain or primordial sea skips the charge turn.
  | NSemiInvulnerable
  -- ^ the @onInvulnerability@ of fly, bounce, dig and dive (data/moves.ts 1737, 3606, 3772, 5922): `false` for every move but the ones the table names.
  | NSemiSourceDamage
  -- ^ the doubling of the moves the charge volatile lets through: @onSourceModifyDamage@ of fly, dig and dive, @onSourceBasePower@ of bounce.
  | NSemiImmunity
  -- ^ dig and dive @onImmunity@: sandstorm and hail do not hurt the holder.
  | NGravityDuration
  | NGravityStart
  | NGravityModifyAccuracy
  | NGravityDisableMove
  | NGravityBeforeMove
  | NGravityModifyMove
  -- ^ gravity's @durationCallback@, @onFieldStart@, @onModifyAccuracy@, @onDisableMove@, @onBeforeMove@ and @onModifyMove@ (data/moves.ts 7770-7850).
  | NGravAppleBasePower
  -- ^ gravapple @onBasePower@ (7745-7751): 1.5 under Gravity.
  | NEchoedVoiceTryMove
  | NEchoedVoiceStart
  | NEchoedVoiceRestart
  | NEchoedVoicePower
  -- ^ echoedvoice @onTryMove@, the pseudo-weather's @onFieldStart@ and @onFieldRestart@, and the move's @basePowerCallback@ (4409-4446).
  | NFocusPunchPriorityCharge
  | NFocusPunchBeforeMove
  | NFocusPunchHit
  | NFocusPunchTryAddVolatile
  -- ^ focuspunch @priorityChargeCallback@, @beforeMoveCallback@, and the volatile's @onHit@ and @onTryAddVolatile@ (data/moves.ts 5963-6000).
  | NBeakBlastPriorityCharge
  | NBeakBlastHit
  | NBeakBlastAfterMove
  -- ^ beakblast @priorityChargeCallback@, the volatile's @onHit@ and the move's @onAfterMove@ (1119-1149).
  | NChargeBasePower
  | NChargeAfterMove
  -- ^ charge's volatile: @onBasePower@ (priority 9) doubles an Electric move; @onAfterMove@ and @onMoveAborted@ remove it after an Electric move that is not Charge (2267-2320).
  | NAquaRingResidual
  -- ^ aquaring and ingrain @onResidual@ (orders 6 and 7): `this.heal(pokemon.baseMaxhp / 16)`.
  | NIngrainTrap
  | NIngrainDragOut
  -- ^ ingrain's @onTrapPokemon@ and @onDragOut@ (9614-9645).
  | NAllySwitchPrepareHit
  | NAllySwitchHit
  | NAllySwitchRestart
  -- ^ allyswitch @onPrepareHit@, @onHit@ and the volatile's @onRestart@ (302-358).
  | NRestartNull
  -- ^ a volatile's `onRestart: () => null` (Defense Curl, Minimize).
  | NMinimizeSourceModifyDamage
  | NMinimizeAccuracy
  -- ^ minimize's volatile: @onSourceModifyDamage@ doubles a `minimize` flag move; @onAccuracy@ makes it always hit.
  | NBurningBulwarkTryHit
  -- ^ burningbulwark's volatile @onTryHit@ (data/moves.ts 202-250): Protect's, burning a contact attacker.
  | NDisableTryHit
  | NDisableStart
  | NDisableBeforeMove
  | NDisableDisableMove
  -- ^ disable @onTryHit@ and its volatile's @onStart@, @onBeforeMove@ (priority 7) and @onDisableMove@ (3651-3729).
  | NLockOnTryHit
  | NLockOnHit
  | NLockOnInvulnerability
  | NLockOnAccuracy
  -- ^ lockon @onTryHit@, @onHit@ and the volatile's @onSourceInvulnerability@ (priority 1) and @onSourceAccuracy@ (10401-10440).
  | NGlaiveRushAccuracy
  | NGlaiveRushSourceModifyDamage
  | NGlaiveRushBeforeMove
  -- ^ glaiverush's volatile (6653-6684): @onAccuracy@ true, @onSourceModifyDamage@ doubled, @onBeforeMove@ (priority 100) removes it.
  | NFollowMeTry
  -- ^ followme @onTry@: `this.activePerHalf > 1`, never in singles.
  | NFuryCutterStart
  | NFuryCutterRestart
  | NFuryCutterPower
  -- ^ furycutter's volatile @onStart@ and @onRestart@, and the move's @basePowerCallback@ (6311-6343).
  | NAllySwitchStart
  -- ^ allyswitch's volatile @onStart@: `this.effectState.counter = 3`.
  | NNoGuardInvulnerability
  | NNoGuardAccuracy
  -- ^ noguard @onAnyInvulnerability@ (priority 1) and @onAnyAccuracy@ (abilities.ts 2971-2983).
  -- slice 10g (trapping, side guards, rooms, weather suppression, the wind abilities)
  | NWeatherSuppressStart
  -- ^ airlock, cloudnine @onSwitchIn@ and @onStart@ (data/abilities.ts 90-100, 543-553): `abilityState.ending = false` ('esA' 0), then `eachEvent('WeatherChange')`.
  | NWeatherSuppressSwitchIn
  -- ^ airlock, cloudnine @onSwitchIn@ (data/abilities.ts 90-95, 543-548): `-ability`, then @onStart@'s body ('NWeatherSuppressStart': Skill Swap and Neutralizing Gas leaving run only that one).
  | NWeatherSuppressEnd
  -- ^ airlock, cloudnine @onEnd@: `abilityState.ending = true` ('esA' 1), then `eachEvent('WeatherChange')`.
  | NKlutzStart
  -- ^ klutz @onStart@ (data/abilities.ts 2279): `singleEvent('End', pokemon.getItem(), pokemon.itemState, pokemon)`.
  | NDrySkinWeather
  -- ^ dryskin @onWeather@ (data/abilities.ts 1098): rain heals an eighth of the maximum HP, sun costs one.
  | NFoeTrapPokemon
  -- ^ shadowtag, arenatrap, magnetpull @onFoeTrapPokemon@ (data/abilities.ts 4157, 196, 2517): the holder's foe is trapped, hidden (`tryTrap(true)`), under the ability's own condition.
  | NFoeMaybeTrapPokemon
  -- ^ the same three abilities' @onFoeMaybeTrapPokemon@: it only writes `pokemon.maybeTrapped`, which is no state ('Engine.Turn.endTurn').
  | NWindPowerDamagingHit
  -- ^ windpower @onDamagingHit@ (data/abilities.ts 5512, order 1): a wind move that hit the holder gives it the @charge@ volatile.
  | NWindPowerSideStart
  -- ^ windpower @onSideConditionStart@: Tailwind on the holder's side gives it @charge@.
  | NWindRiderStart
  -- ^ windrider @onStart@ (data/abilities.ts 5530): Tailwind on the holder's side raises its Attack.
  | NWindRiderTryHit
  -- ^ windrider @onTryHit@: a wind move from another Pokemon raises Attack and is blocked.
  | NWindRiderSideStart
  -- ^ windrider @onSideConditionStart@: Tailwind on the holder's side raises its Attack.
  | NMeanLookTryImmunity
  -- ^ meanlook @onTryImmunity@ (data/moves.ts 11499): `target.runTrappingImmunity()`.
  | NMeanLookHit
  -- ^ meanlook @onHit@: `target.addVolatile('trapped', source, move, 'trapper')`.
  | NSpiritShackleSecondaryHit
  -- ^ spiritshackle's secondary @onHit@ (data/moves.ts 17627): `source.isActive && target.runTrappingImmunity()` then the same linked volatile.
  | NNoRetreatTry
  -- ^ noretreat @onTry@ (data/moves.ts 12797): fails for a user that already has the volatile.
  | NNoRetreatStart
  -- ^ the @noretreat@ volatile's @onStart@: `pokemon.addVolatile('trapped')`, failing the volatile when that fails.
  | NTrappedTrap
  -- ^ the @trapped@ volatile's @onTrapPokemon@ (data/conditions.ts 212): `pokemon.tryTrap()`.
  | NPerishSongHitField
  -- ^ perishsong @onHitField@ (data/moves.ts 13238): the volatile on every Pokemon in play that the song reaches.
  | NPerishSongEnd
  -- ^ the @perishsong@ volatile's @onEnd@: `target.faint()`.
  | NPerishSongResidual
  -- ^ the @perishsong@ volatile's @onResidual@ (data/moves.ts 13276-13279): only the `-start perish<duration>` line.
  | NYawnTryHit
  -- ^ yawn @onTryHit@ (data/moves.ts 21144): fails for a target with a status or immune to sleep.
  | NYawnStart
  -- ^ the @yawn@ volatile's @onStart@: keeps `effectState.source` ('esA').
  | NYawnEnd
  -- ^ the @yawn@ volatile's @onEnd@: `target.trySetStatus('slp', this.effectState.source)`.
  | NTormentDisable
  -- ^ the @torment@ volatile's @onDisableMove@ (data/moves.ts 19708): the last move used (not Struggle) is disabled.
  | NUproarTryHit
  -- ^ uproar @onTryHit@ (data/moves.ts 20217): every sleeping Pokemon in play wakes.
  | NUproarResidual
  -- ^ the @uproar@ volatile's @onResidual@: Throat Chop or a Struggle ends it.
  | NUproarSetStatus
  -- ^ the @uproar@ volatile's @onAnySetStatus@: sleep is refused to every Pokemon in play.
  | NRolloutPower
  -- ^ rollout @basePowerCallback@ (data/moves.ts 15368): doubles for each earlier hit, and counts this one in the volatile.
  | NRolloutModifyMove
  -- ^ rollout @onModifyMove@: `pokemon.addVolatile('rollout')` on the first use.
  | NRolloutAfterMove
  -- ^ rollout @onAfterMove@: only the Gen 7 and 8 storage, never met in Gen 9.
  | NRolloutStart
  -- ^ the @rollout@ volatile's @onStart@: `hitCount = contactHitCount = 0` ('esA', 'esB').
  | NRolloutResidual
  -- ^ the @rollout@ volatile's @onResidual@: Struggle ends the lock.
  | NSyrupBombStart
  -- ^ the @syrupbomb@ volatile's @onStart@: keeps `effectState.source` ('esA').
  | NSyrupBombUpdate
  -- ^ the volatile's @onUpdate@: it goes when its source is no longer active.
  | NSyrupBombResidual
  -- ^ the volatile's @onResidual@ (order 14): the Speed drops by one stage, the source being the user.
  | NTarShotStart
  -- ^ the @tarshot@ volatile's @onStart@: a Terastallized Pokemon refuses it.
  | NTarShotEffectiveness
  -- ^ the volatile's @onEffectiveness@ (priority -2): a Fire move is one step more effective against the Pokemon's first type ('Engine.Damage.moveTypeMod').
  | NMistTryBoost
  -- ^ mist @condition.onTryBoost@: negative stages from another Pokemon are removed.
  | NSafeguardSetStatus
  -- ^ safeguard @condition.onSetStatus@.
  | NSafeguardTryAddVolatile
  -- ^ safeguard @condition.onTryAddVolatile@.
  | NSideGuardTry
  -- ^ quickguard, wideguard @onTry@ (data/moves.ts 14494, 20815): `!!this.queue.willAct()`.
  | NSideGuardHitSide
  -- ^ quickguard, wideguard @onHitSide@: `source.addVolatile('stall')`.
  | NQuickGuardTryHit
  -- ^ quickguard @condition.onTryHit@ (priority 4): a move with positive priority is blocked.
  | NWideGuardTryHit
  -- ^ wideguard @condition.onTryHit@ (priority 4): a spread move is blocked.
  | NMagneticFluxHitSide
  -- ^ magneticflux @onHitSide@ (data/moves.ts 10833): Plus and Minus holders of the user's side gain a stage of Defense and Special Defense.
  | NSilkTrapTryHit
  -- ^ silktrap @condition.onTryHit@ (priority 3).
  | NMagicRoomStart
  -- ^ magicroom @condition.onFieldStart@ (data/moves.ts 10761): `singleEvent('End', item)` for each Pokemon in play.
  | NWonderRoomModifyMove
  -- ^ wonderroom @condition.onModifyMove@: it swaps the override of Def and SpD, which 'Engine.Turn.getDamage' reads.
  -- slice 10h: the moves that rewrite a Pokemon's type, ability, stats or move slots, and the ability copiers
  | NAcupressureHit
  -- ^ acupressure @onHit@ (data/moves.ts 137-167): `this.sample(stats below +6)`, then +2 to it.
  | NConversionHit
  -- ^ conversion @onHit@ (2798-2816): the user takes the type of its first move.
  | NConversion2Hit
  -- ^ conversion2 @onHit@ (2817-2851): the user takes a random type that resists the type of the target's last move.
  | NDoodleHit
  -- ^ doodle @onHit@ (3819-3851): the user (and its allies) take the target's ability.
  | NDoubleShockTryMove
  -- ^ doubleshock @onTryMove@: only an Electric type can use it.
  | NDoubleShockSelfHit
  -- ^ doubleshock @self.onHit@: the user's Electric type becomes @???@.
  | NEntrainmentTryHit
  | NEntrainmentHit
  -- ^ entrainment @onTryHit@ and @onHit@ (4865-4893): the target takes the user's ability.
  | NForestsCurseHit
  -- ^ forestscurse @onHit@: `target.addType('Grass')`.
  | NGastroAcidTryHit
  -- ^ gastroacid @onTryHit@: fails against a @cantsuppress@ ability; an Ability Shield blocks it.
  | NGastroAcidStart
  -- ^ gastroacid @condition.onStart@: fails for an Ability Shield holder; the ability's @End@ (which its own gate skips: the volatile is already in place).
  | NGuardSplitHit
  | NPowerSplitHit
  -- ^ guardsplit, powersplit @onHit@: the stored Defense and Special Defense (Attack and Special Attack) become the average of the two Pokemon's.
  | NSpeedSwapHit
  -- ^ speedswap @onHit@: the stored Speeds are exchanged.
  | NGuardSwapHit
  | NHeartSwapHit
  -- ^ guardswap, heartswap @onHit@: `setBoost` of the other's Defense and Special Defense stages (all of them for Heart Swap).
  | NLastResortTry
  -- ^ lastresort @onTry@: every other move of the user has been used, and the user has Last Resort and another move.
  | NMagicPowderHit
  | NSoakHit
  -- ^ magicpowder, soak @onHit@: the target's type becomes Psychic, Water.
  | NMimicHit
  | NSketchHit
  -- ^ mimic, sketch @onHit@: the user's move slot is rewritten as the target's last move (Mimic: until the switch-out; Sketch: permanently).
  | NPowerTrickStart
  | NPowerTrickEnd
  -- ^ powertrick @condition.onStart@ and @onEnd@: the stored Attack and Defense are exchanged.
  | NPowerTrickRestart
  -- ^ powertrick @condition.onRestart@: `pokemon.removeVolatile('Power Trick')`.
  | NRageFistPower
  -- ^ ragefist @basePowerCallback@: `min(350, 50 + 50 * timesAttacked)`.
  | NReflectTypeHit
  -- ^ reflecttype @onHit@ (14888): the user takes the target's types and added type.
  | NRetaliatePower
  -- ^ retaliate @onBasePower@: doubled when a Pokemon of the user's side fainted last turn.
  | NRolePlayTryHit
  | NRolePlayHit
  -- ^ roleplay @onTryHit@ and @onHit@: the user takes the target's ability.
  | NSimpleBeamTryHit
  | NSimpleBeamHit
  -- ^ simplebeam @onTryHit@ and @onHit@: the target's ability becomes Simple.
  | NTeraBlastPower
  | NTeraBlastType
  | NTeraBlastModifyMove
  -- ^ terablast @basePowerCallback@, @onModifyType@ and @onModifyMove@.
  | NTeraStarStormType
  | NTeraStarStormModifyMove
  -- ^ terastarstorm @onModifyType@ and @onModifyMove@: only Terapagos-Stellar changes the move.
  | NTraceStart
  -- ^ trace @onStart@: @seek@ in the ability state, and the first @Update@.
  | NTraceUpdate
  -- ^ trace @onUpdate@: the holder copies the ability of one of the adjacent foes (a @sample@ draw).
  | NLingeringAromaDamagingHit
  -- ^ lingeringaroma @onDamagingHit@: a contact attacker takes the ability.
  -- slice 10i
  | NFrzStart
  -- ^ frz @onStart@ (data/conditions.ts 85-98): the log, then Shaymin-Sky's permanent forme change to Shaymin.
  | NCompetitiveAfterEachBoost
  -- ^ competitive @onAfterEachBoost@: a stat lowered by another Pokemon gives +2 Special Attack (Defiant's shape).
  | NSteadfastFlinch
  -- ^ steadfast @onFlinch@: +1 Speed.
  | NDownloadStart
  -- ^ download @onStart@: +1 Special Attack or Attack by the foe's boosted, unmodified Defense and Special Defense.
  | NIntrepidSwordStart
  -- ^ intrepidsword @onStart@: +1 Attack once per battle ('Engine.State.monSwordBoost').
  | NSupersweetSyrupStart
  -- ^ supersweetsyrup @onStart@: once per battle ('monSyrupTriggered'), -1 evasion on the foe.
  | NBattleBondAfterFaint
  -- ^ battlebond @onSourceAfterFaint@: once per battle ('monBondTriggered'), +1 Attack, Special Attack and Speed for a Greninja-Bond.
  | NBattleBondModifyMove
  -- ^ battlebond @onModifyMove@ (priority -1): Water Shuriken's three hits for a Greninja-Ash, which no legal battle holds.
  | NAngerPointHit
  -- ^ angerpoint @onHit@: a critical hit sets Attack to +6.
  | NSoulHeartFaint
  -- ^ soulheart @onAnyFaint@ (priority 1): +1 Special Attack on the holder.
  | NForewarnStart
  -- ^ forewarn @onStart@: the foes' strongest moves, and a @sample@ of them (one draw).
  | NFlowerVeilTryBoost
  -- ^ flowerveil @onAllyTryBoost@: a Grass-type target keeps its stat drops from others off.
  | NFlowerVeilSetStatus
  -- ^ flowerveil @onAllySetStatus@: a Grass-type target is not statused by another Pokemon.
  | NFlowerVeilTryAddVolatile
  -- ^ flowerveil @onAllyTryAddVolatile@: a Grass-type target does not get Yawn.
  | NShedSkinResidual
  -- ^ shedskin @onResidual@ (order 5, subOrder 3): a status is cured on a 33 in 100 draw.
  | NSlowStartEnd
  -- ^ slowstart @onEnd@ (data/abilities.ts 4339-4342): the `[silent]` `-end` line, unless the Pokemon is being called back or the counter is out.
  | NSlowStartStart
  -- ^ slowstart @onStart@: @counter = 5@ ('esA').
  | NSlowStartResidual
  -- ^ slowstart @onResidual@ (order 28, subOrder 2): the counter counts down once the Pokemon has been active a turn.
  | NSlowStartModify
  -- ^ slowstart @onModifyAtk@ (priority 5) and @onModifySpe@: halved while the counter runs.
  | NTruantStart
  -- ^ truant @onStart@: the @truant@ volatile is removed, and added for a Pokemon that has been active and has moved (or will not move).
  | NTruantBeforeMove
  -- ^ truant @onBeforeMove@ (priority 9): with the volatile the move is lost, else the volatile is added.
  | NStickyHoldTakeItem
  -- ^ stickyhold @onTakeItem@: another Pokemon (or Knock Off) cannot take the item.
  | NGulpMissileTryPrimaryHit
  -- ^ gulpmissile @onSourceTryPrimaryHit@: Surf from a Cramorant changes it to Gulping or Gorging.
  | NGulpMissileDamagingHit
  -- ^ gulpmissile @onDamagingHit@: a Gulping or Gorging holder spits at the attacker and goes back to Cramorant.
  | NHungerSwitchResidual
  -- ^ hungerswitch @onResidual@ (order 29): Morpeko and Morpeko-Hangry trade places, not permanently.
  | NShieldsDownStart
  -- ^ shieldsdown @onStart@ (priority -1): the Minior forme by the HP.
  | NShieldsDownResidual
  -- ^ shieldsdown @onResidual@ (order 29).
  | NShieldsDownSetStatus
  -- ^ shieldsdown @onSetStatus@: a Meteor Minior takes no status.
  | NShieldsDownTryAddVolatile
  -- ^ shieldsdown @onTryAddVolatile@: a Meteor Minior takes no Yawn.
  | NIceFaceStart
  -- ^ iceface @onStart@ (priority -2): snow restores the face.
  | NIceFaceDamage
  -- ^ iceface @onDamage@ (priority 1): a Physical move breaks the face and does no damage.
  | NIceFaceCriticalHit
  -- ^ iceface @onCriticalHit@: no critical hit against the face. Read by the hit, as Disguise's is.
  | NIceFaceEffectiveness
  -- ^ iceface @onEffectiveness@: read by 'Engine.Damage.hitTypeMod', not run as an event.
  | NIceFaceUpdate
  -- ^ iceface @onUpdate@: a broken face becomes Eiscue-Noice.
  | NIceFaceWeatherChange
  -- ^ iceface @onWeatherChange@: snow restores the face.
  | NTeraShiftSwitchIn
  -- ^ terashift @onSwitchIn@ (priority 2): Terapagos becomes Terapagos-Terastal.
  | NTeraformZeroAfterTerastallization
  -- ^ teraformzero @onAfterTerastallization@: a Terapagos-Stellar clears the weather and the terrain.
  | NZeroToHeroSwitchOut
  -- ^ zerotohero @onSwitchOut@: Palafin becomes Palafin-Hero for good.
  | NAuraWheelTry
  -- ^ aurawheel @onTry@: only a Morpeko may use it.
  | NAuraWheelType
  -- ^ aurawheel @onModifyType@: Dark for Morpeko-Hangry, else Electric.
  | NRelicSongAfterMoveSecondarySelf
  -- ^ relicsong @onAfterMoveSecondarySelf@: a Meloetta changes forme, not permanently.
  -- slice 10j (one-off move bodies, data/moves.ts)
  | NAssurancePower
  -- ^ assurance @basePowerCallback@: doubled against a target with a non-zero @hurtThisTurn@.
  | NCrushGripPower
  -- ^ crushgrip @basePowerCallback@: the target's HP ratio, scaled by 120.
  | NHardPressPower
  -- ^ hardpress @basePowerCallback@: the same formula, scaled by 100.
  | NFlailPower
  -- ^ flail @basePowerCallback@: the user's HP ratio in 48ths, in bands.
  | NGyroBallPower
  -- ^ gyroball @basePowerCallback@: `25 * target.getStat('spe') / pokemon.getStat('spe') + 1`, at most 150.
  | NSuperEffectivePower
  -- ^ collisioncourse, electrodrift @onBasePower@: `chainModify([5461, 4096])` against a super effective hit.
  | NLashOutPower
  -- ^ lashout @onBasePower@: doubled when the user's stats were lowered this turn.
  | NPledgeBasePower
  -- ^ firepledge, grasspledge @basePowerCallback@: `move.basePower` (the combined 150 needs a queued ally's pledge: never in singles).
  | NPledgeNoop
  -- ^ firepledge, grasspledge @onPrepareHit@ and @onModifyMove@: the loop over the queue finds no ally's pledge and `move.sourceEffect` is never a pledge: nothing happens in singles.
  | NAfterYouHit
  -- ^ afteryou @onHit@: `if (this.activePerHalf === 1) return false`.
  | NDarkVoidTry
  -- ^ darkvoid @onTry@: only a Darkrai, or a move that Magic Bounce sent back.
  | NComeuppanceTry
  -- ^ comeuppance @onTry@: the user needs a hit it took this turn.
  | NComeuppanceDamage
  -- ^ comeuppance @damageCallback@: `lastDamagedBy.damage * 1.5 || 1`.
  | NFinalGambitDamage
  -- ^ finalgambit @damageCallback@: the user's HP, and the user faints.
  | NFellStingerAfterMoveSecondarySelf
  -- ^ fellstinger @onAfterMoveSecondarySelf@: Attack +3 when the target has fainted.
  | NFilletAwayTry
  -- ^ filletaway @onTry@: fails at half HP or less or a maximum of 1.
  | NFilletAwayHit
  -- ^ filletaway @onHit@: the user pays half its maximum HP (directDamage).
  | NFloralHealingHit
  -- ^ floralhealing @onHit@: heals 0.667 in Grassy Terrain, else half (rounded up).
  | NHealPulseHit
  -- ^ healpulse @onHit@: heals half (rounded up), three quarters for Mega Launcher.
  | NJudgmentType
  -- ^ judgment @onModifyType@: the type of the held Plate.
  | NDreamEaterTryImmunity
  -- ^ dreameater @onTryImmunity@: the target must sleep or have Comatose.
  | NEerieSpellSecondaryHit
  -- ^ eeriespell secondary @onHit@: the target's last move loses 3 PP.
  | NDireClawSecondaryHit
  -- ^ direclaw secondary @onHit@: `this.sample(['psn', 'par', 'slp'])`, then `trySetStatus`.
  | NFalseSwipeDamage
  -- ^ falseswipe @onDamage@ (priority -20): the damage never reaches the target's last HP.
  -- slice 10k (one-off moves, data/moves.ts)
  | NLastRespectsPower
  -- ^ lastrespects @basePowerCallback@: `50 + 50 * pokemon.side.totalFainted`.
  | NMetalBurstDamage
  -- ^ metalburst @damageCallback@: 1.5 times the last damage the user took from a foe.
  | NMetalBurstTry
  -- ^ metalburst @onTry@: the user was damaged this turn.
  | NPhotonGeyserModifyMove
  -- ^ photongeyser @onModifyMove@: Physical when the user's Attack is above its Special Attack.
  | NPowerSwapHit
  -- ^ powerswap @onHit@: the two Pokemon swap their Attack and Special Attack stages.
  | NPsychUpHit
  -- ^ psychup @onHit@: the user copies the target's stages and its critical-hit volatile.
  | NQuashHit
  -- ^ quash @onHit@: fails in singles (`activePerHalf === 1`).
  | NRagePowderTry
  -- ^ ragepowder @onTry@: `this.activePerHalf > 1`, false in singles.
  | NRevelationDanceType
  -- ^ revelationdance @onModifyType@: the user's first type.
  | NReversalPower
  -- ^ reversal, flail-like @basePowerCallback@ by the user's HP.
  | NShellSideArmHint
  -- ^ shellsidearm @onHit@ and @onAfterSubDamage@ (data/moves.ts 16246-16251): `-hint` with the move's category.
  | NShellSideArmModifyMove
  -- ^ shellsidearm @onModifyMove@: the category with the better damage.
  | NSpiteHit
  -- ^ spite @onHit@: the target's last move loses 4 PP.
  | NSpitUpPower
  -- ^ spitup @basePowerCallback@: 100 per stockpile layer.
  | NSpitUpTry
  -- ^ spitup @onTry@: needs the stockpile volatile.
  | NSpitUpAfterMove
  -- ^ spitup @onAfterMove@: the stockpile goes.
  | NSplashTry
  -- ^ splash @onTry@: fails under Gravity.
  | NSteelRollerTry
  -- ^ steelroller @onTry@: needs a terrain.
  | NSteelRollerHit
  -- ^ steelroller @onHit@ and @onAfterSubDamage@: the terrain goes.
  | NSwallowHit
  -- ^ swallow @onHit@: heals by the stockpile's layers, which go.
  | NTopsyTurvyHit
  -- ^ topsyturvy @onHit@: the target's stages are negated.
  | NTriAttackSecondaryHit
  -- ^ triattack @secondary.onHit@: a status sampled from brn, par and frz.
  | NTripleKickPower
  -- ^ triplekick @basePowerCallback@: `10 * move.hit`.
  -- slice 10x
  | NFusionPower
  -- ^ fusionbolt and fusionflare @onBasePower@ (data/moves.ts 6368, 6387): doubled when the other one was the battle's last successful move this turn.
  | NTransformHit
  -- ^ ESCAPE HATCH: transform. @onHit(target, pokemon)@ (data/moves.ts 19844-19846): `return pokemon.transformInto(target)`.
  | NImposterSwitchIn
  -- ^ imposter @onSwitchIn@ (data/abilities.ts 2117-2126): `transformInto` the foe in front of the holder.
  | NIllusionDamagingHit
  -- ^ illusion @onDamagingHit@ (data/abilities.ts 2072-2076): a disguised holder's @End@.
  | NIllusionEnd
  -- ^ illusion @onEnd@ (2077-2088): the disguise goes (unless the holder is being called back: 'Engine.Turn.switchIn' keeps it across the switch-out's @End@).
  | NIllusionFaint
  -- ^ illusion @onFaint@ (2089-2091): `pokemon.illusion = null`.
  | NImprisonDisable
  -- ^ imprison @condition.onFoeDisableMove@ (data/moves.ts 9509-9515): every move of the imprisoner (but Struggle) is hidden-disabled on the foe.
  | NImprisonBeforeMove
  -- ^ imprison @condition.onFoeBeforeMove@ (9517-9522), priority 4: a foe's move that the imprisoner knows is @cant@ (false).
  | NInstructHit
  -- ^ ESCAPE HATCH: instruct. @onHit(target, source)@ (data/moves.ts 9655-9674): the target's last move goes to the front of the queue as a move action.
  | NCopycatHit
  -- ^ ESCAPE HATCH: copycat. @onHit@ (data/moves.ts 2861-2870): the battle's last move, used with @useMove@ unless it has @failcopycat@.
  | NRevivalBlessingTryHit
  -- ^ revivalblessing @onTryHit(source)@ (data/moves.ts 15125-15129): fails when no member of the user's side has fainted.
  -- slice 10z
  | NJawLockHit
  -- ^ jawlock @onHit(target, source, move)@ (data/moves.ts 9803-9808): both Pokemon get the linked @trapped@ volatile, unless either is immune or already trapped.
  | NCorrosiveGasHit
  -- ^ corrosivegas @onHit(target, source)@ (data/moves.ts 2927-2934): `target.takeItem(source)`.
  | NRoundPower
  -- ^ round @basePowerCallback@ (data/moves.ts 15506-15512): doubled when the move's source effect is Round.
  | NRoundTry
  -- ^ round @onTry@ (15518-15526): the first Round action in the queue is made to move next, with Round as its source effect.
  | NPresentModifyMove
  -- ^ present @onModifyMove@ (13933-13945): one @random(10)@ draw picks a heal of a quarter (and @infiltrates@) or a base power of 40, 80 or 120.
  | NBatonPassHit
  -- ^ batonpass @onHit(target)@ (1101-1107): fails (NOT_FAIL) when the side cannot switch or the user is commanded.
  | NShedTailTryHit
  -- ^ shedtail @onTryHit(source)@ (16175-16188): fails with no one to switch to, with a Substitute already, or with HP at most half the maximum.
  | NShedTailHit
  -- ^ shedtail @onHit(target)@ (16189-16191): `directDamage(Math.ceil(target.maxhp / 2))`.
  | NMetronomeHit
  -- ^ ESCAPE HATCH: metronome. @onHit@ (11803-11815): one @sample@ of the moves it can call, which is then used.
  deriving (Eq, Show)

-- | slice 10a. The parameters of the shared natives above.
data AbsorbKind = AbsVoltAbsorb | AbsStormDrain | AbsWellBakedBody
  deriving (Eq, Show)

data HitBoostKind = HBStamina | HBWaterCompaction | HBSteamEngine | HBThermalExchange
  deriving (Eq, Show)

data AccuracyKind = AccSandVeil | AccSnowCloak | AccTangledFeet | AccWonderSkin | AccCompoundEyes | AccHustle
  deriving (Eq, Show)

-- | The stat a Ruin ability lowers: Tablets (Atk), Sword (Def), Beads (SpD).
data RuinStat = RuinAtk | RuinDef | RuinSpD
  deriving (Eq, Show)

data PowerFlag = PFIronFist | PFMegaLauncher | PFToughClaws | PFPunkRock
  deriving (Eq, Show)

data SourceDamageKind = SDFluffy | SDIceScales | SDPunkRock
  deriving (Eq, Show)

-- | The body of each handler the engine implements (written by hand: Showdown's handlers are code). A condition
-- is supported only when every handler the export lists for it has a body here.
-- Source: data/conditions.ts, @brn@ (lines 2-19), @par@ (20-47), @frz@ (92-122), @psn@ (123-137), @tox@
-- (138-163) and @flinch@ (198-206); and the @condition@ blocks of the abilities protosynthesis, quarkdrive and
-- unburden (data/abilities.ts); and the @condition@ block of the move roost (data/moves.ts 15442-15463).
nativeBody :: CondId -> Prefix -> EventId -> Maybe Body
-- slice 9d. The two constant callbacks: mustrecharge's @onLockMove: 'recharge'@ (data/conditions.ts 376) and phantomforce's @condition.onInvulnerability:
-- false@ (data/moves.ts 13337). Showdown runs a callback that is no function as the event's value ('runEvent', battle.ts 903-905), as Shell
-- Armor's @onCriticalHit: false@. They come before the general clause, which would answer 'Nothing' for the pair.
nativeBody CMustRecharge POwn EvLockMove = Just (BConst (RText "recharge"))
nativeBody CPhantomForce POwn EvInvulnerability = Just (BConst (RBool False))
-- slice 10c. The micleberry volatile (the item's @condition@ block, items.ts 4095-4107): @onSourceAccuracy@ is a source handler, so it has its own clause.
nativeBody CMicleBerry PSource EvAccuracy = Just (BNative NMicleAccuracy)
-- slice 10f. The Source-prefixed handlers of the volatiles of 10f's moves (data/moves.ts @condition@ blocks): the event's source is the volatile's holder (the one hit), so
-- they run for the hit the holder takes. 'NSemiSourceDamage' and 'NMinimizeSourceModifyDamage' double the damage of the moves the volatile names (the hit's damage
-- event, 'EvModifyDamage'; Bounce's reads the base power instead, 'EvBasePower').
nativeBody CFly PSource EvModifyDamage = Just (BNative NSemiSourceDamage)
nativeBody CDig PSource EvModifyDamage = Just (BNative NSemiSourceDamage)
nativeBody CDive PSource EvModifyDamage = Just (BNative NSemiSourceDamage)
nativeBody CBounce PSource EvBasePower = Just (BNative NSemiSourceDamage)
nativeBody CMinimize PSource EvModifyDamage = Just (BNative NMinimizeSourceModifyDamage)
nativeBody CGlaiveRush PSource EvModifyDamage = Just (BNative NGlaiveRushSourceModifyDamage)
nativeBody CLockOn PSource EvInvulnerability = Just (BNative NLockOnInvulnerability)
nativeBody CLockOn PSource EvAccuracy = Just (BNative NLockOnAccuracy)
-- slice 10g. uproar's @condition.onAnySetStatus@ (data/moves.ts 20254): the one volatile handler on another prefix.
nativeBody CUproar PAny EvSetStatus = Just (BNative NUproarSetStatus)
nativeBody c POwn e = BNative <$> case (c, e) of
  -- slice 10k. ragepowder.condition.onStart (data/moves.ts 14611): `-singleturn` (a log line). Its onFoeRedirectTarget is filtered ('Engine.Dex.effectFor')
  (CRagePowder, EvStart) -> Just (NSingleTurnLog "move: Rage Powder")
  (CBrn, EvStart) -> Just NLogOnly
  (CBrn, EvResidual) -> Just NBrnResidual
  (CPar, EvStart) -> Just NLogOnly
  (CPar, EvModifySpe) -> Just NParModifySpe
  (CPar, EvBeforeMove) -> Just NParBeforeMove
  (CPsn, EvStart) -> Just NLogOnly
  (CPsn, EvResidual) -> Just NPsnResidual
  (CTox, EvStart) -> Just NToxStart
  (CTox, EvSwitchIn) -> Just NToxSwitchIn
  (CTox, EvResidual) -> Just NToxResidual
  (CFrz, EvStart) -> Just NFrzStart -- slice 10i: the log, then Shaymin-Sky's forme change (data/conditions.ts 85-98)
  (CFrz, EvBeforeMove) -> Just NFrzBeforeMove
  (CFrz, EvModifyMove) -> Just NFrzModifyMove
  (CFrz, EvAfterMoveSecondary) -> Just NFrzAfterMoveSecondary
  (CFrz, EvDamagingHit) -> Just NFrzDamagingHit
  (CFlinch, EvBeforeMove) -> Just NFlinchBeforeMove
  (CProtosynthesis, EvStart) -> Just NParadoxStart
  (CProtosynthesis, EvEnd) -> Just NLogOnly
  (CQuarkDrive, EvStart) -> Just NParadoxStart
  (CQuarkDrive, EvEnd) -> Just NLogOnly
  (CUnburden, EvModifySpe) -> Just NUnburdenSpe
  -- roost: onStart logs (it returns false for a Terastallized Pokemon: 'Engine.Dispatch.NRoostStart'), onType removes Flying
  (CRoost, EvStart) -> Just NRoostStart
  (CRoost, EvType) -> Just NRoostType
  -- chillyreception (data/moves.ts 2413-2420): onBeforeMove only logs `-prepare`
  (CChillyReception, EvBeforeMove) -> Just NLogOnly
  -- slice 7a: stall (data/conditions.ts 443-466) and the volatiles of protect, spikyshield, banefulbunker and endure (their moves'
  -- @condition@ blocks, data/moves.ts 13966, 17539, 985, 4811). Their @onStart@ only logs `-singleturn`.
  (CStall, EvStart) -> Just NStallStart
  (CStall, EvStallMove) -> Just NStallStallMove
  (CStall, EvRestart) -> Just NStallRestart
  (CProtect, EvStart) -> Just (NSingleTurnLog "Protect")
  (CProtect, EvTryHit) -> Just NProtectTryHit
  (CSpikyShield, EvStart) -> Just (NSingleTurnLog "move: Protect")
  (CSpikyShield, EvTryHit) -> Just NSpikyShieldTryHit
  (CSpikyShield, EvHit) -> Just NInertZMaxHit
  (CBanefulBunker, EvStart) -> Just (NSingleTurnLog "move: Protect")
  (CBanefulBunker, EvTryHit) -> Just NBanefulBunkerTryHit
  (CBanefulBunker, EvHit) -> Just NInertZMaxHit
  (CEndure, EvStart) -> Just (NSingleTurnLog "move: Endure")
  (CEndure, EvDamage) -> Just NEndureDamage
  -- slice 7e: choicelock (data/conditions.ts 324-362)
  (CChoiceLock, EvStart) -> Just NChoiceLockStart
  (CChoiceLock, EvBeforeMove) -> Just NChoiceLockBeforeMove
  (CChoiceLock, EvDisableMove) -> Just NChoiceLockDisableMove
  -- slice 7c: encore (data/moves.ts 4741-4786) and taunt (18988-19009); the End handlers only log
  (CEncore, EvStart) -> Just NEncoreStart
  (CEncore, EvOverrideAction) -> Just NEncoreOverride
  (CEncore, EvResidual) -> Just NEncoreResidual
  (CEncore, EvEnd) -> Just NLogOnly
  (CEncore, EvDisableMove) -> Just NEncoreDisable
  (CTaunt, EvStart) -> Just NTauntStart
  (CTaunt, EvEnd) -> Just NLogOnly
  (CTaunt, EvDisableMove) -> Just NTauntDisable
  (CTaunt, EvBeforeMove) -> Just NTauntBeforeMove
  -- slice 7b. substitute (data/moves.ts 18311-18381): onStart sets the hp, onTryPrimaryHit is the escape hatch, onEnd only logs
  (CSubstitute, EvStart) -> Just NSubstituteStart
  (CSubstitute, EvTryPrimaryHit) -> Just NSubstituteTryPrimaryHit
  (CSubstitute, EvEnd) -> Just NLogOnly
  -- slice 9d. lockedmove, mustrecharge and twoturnmove (data/conditions.ts 253-377). mustrecharge's onStart only logs `-mustrecharge`; the
  -- volatiles of the charge moves (meteorbeam, solarbeam, solarblade and phantomforce's duration) have no other handler
  (CLockedMove, EvStart) -> Just NLockedMoveStart
  (CLockedMove, EvRestart) -> Just NLockedMoveRestart
  (CLockedMove, EvResidual) -> Just NLockedMoveResidual
  (CLockedMove, EvAfterMove) -> Just NLockedMoveAfterMove
  (CLockedMove, EvEnd) -> Just NLockedMoveEnd
  (CLockedMove, EvLockMove) -> Just NLockedMoveLockMove
  (CMustRecharge, EvBeforeMove) -> Just NMustRechargeBeforeMove
  (CMustRecharge, EvStart) -> Just NLogOnly
  (CTwoTurnMove, EvStart) -> Just NTwoTurnMoveStart
  (CTwoTurnMove, EvEnd) -> Just NTwoTurnMoveEnd
  (CTwoTurnMove, EvLockMove) -> Just NTwoTurnMoveLockMove
  (CTwoTurnMove, EvMoveAborted) -> Just NTwoTurnMoveMoveAborted
  -- slice 8b. flashfire (data/abilities.ts 1342-1385), the @condition@ block: onStart and onEnd only log
  (CFlashFire, EvStart) -> Just NLogOnly
  (CFlashFire, EvEnd) -> Just NLogOnly
  (CFlashFire, EvModifyAtk) -> Just NFlashFireBoost
  (CFlashFire, EvModifySpA) -> Just NFlashFireBoost
  -- slice 9b: slp and confusion (data/conditions.ts), and attract (the @condition@ block of data/moves.ts 706-757); the End handlers only log
  (CSlp, EvStart) -> Just NSlpStart
  (CSlp, EvBeforeMove) -> Just NSlpBeforeMove
  (CConfusion, EvStart) -> Just NConfusionStart
  (CConfusion, EvEnd) -> Just NLogOnly
  (CConfusion, EvBeforeMove) -> Just NConfusionBeforeMove
  (CAttract, EvStart) -> Just NAttractStart
  (CAttract, EvUpdate) -> Just NAttractUpdate
  (CAttract, EvBeforeMove) -> Just NAttractBeforeMove
  (CAttract, EvEnd) -> Just NLogOnly
  -- slice 9f: the volatiles of counter and mirrorcoat (data/moves.ts 2990 and 11993, their @condition@ blocks). onRedirectTarget is never run in singles
  -- (pokemon.ts 850: `activePerHalf > 1`) and has no entry ('Engine.Dex.effectFor').
  (CCounter, EvStart) -> Just NCounterStart
  (CCounter, EvDamagingHit) -> Just NCounterDamagingHit
  (CMirrorCoat, EvStart) -> Just NCounterStart
  (CMirrorCoat, EvDamagingHit) -> Just NCounterDamagingHit
  -- slice 9h. fling's volatile (data/moves.ts 5774-5792). Lansat Berry's onEat adds 9c's focusenergy volatile (its handlers are 9c's, above)
  (CFling, EvUpdate) -> Just NFlingUpdate
  -- slice 9i. metronome (data/items.ts, the @condition@ block of the item): onStart, onTryMove (priority -2, from the export), onModifyDamage
  (CMetronome, EvStart) -> Just NMetronomeStart
  (CMetronome, EvTryMove) -> Just NMetronomeTryMove
  (CMetronome, EvModifyDamage) -> Just NMetronomeModifyDamage
  -- slice 10f. The volatiles of the two-turn moves, of the volatile moves and of Charge (data/moves.ts @condition@ blocks); a handler that only logs is 'NLogOnly'.
  -- The semi-invulnerable turn of fly, bounce, dig and dive (the volatile's duration is 2; freezeshock, iceburn and electroshot have none).
  (CFly, EvInvulnerability) -> Just NSemiInvulnerable
  (CBounce, EvInvulnerability) -> Just NSemiInvulnerable
  (CDig, EvInvulnerability) -> Just NSemiInvulnerable
  (CDive, EvInvulnerability) -> Just NSemiInvulnerable
  (CDig, EvImmunity) -> Just NSemiImmunity
  (CDive, EvImmunity) -> Just NSemiImmunity
  (CCharge, EvStart) -> Just NLogOnly
  (CCharge, EvRestart) -> Just NLogOnly
  (CCharge, EvBasePower) -> Just NChargeBasePower
  (CCharge, EvMoveAborted) -> Just NChargeAfterMove
  (CCharge, EvAfterMove) -> Just NChargeAfterMove
  (CCharge, EvEnd) -> Just NLogOnly
  (CDefenseCurl, EvRestart) -> Just NRestartNull
  (CMinimize, EvRestart) -> Just NRestartNull
  (CMinimize, EvAccuracy) -> Just NMinimizeAccuracy
  (CAquaRing, EvStart) -> Just NLogOnly
  (CAquaRing, EvResidual) -> Just NAquaRingResidual
  (CIngrain, EvStart) -> Just NLogOnly
  (CIngrain, EvResidual) -> Just NAquaRingResidual
  (CIngrain, EvTrapPokemon) -> Just NIngrainTrap
  (CIngrain, EvDragOut) -> Just NIngrainDragOut
  (CAllySwitch, EvStart) -> Just NAllySwitchStart
  (CAllySwitch, EvRestart) -> Just NAllySwitchRestart
  (CBeakBlast, EvStart) -> Just (NSingleTurnLog "move: Beak Blast")
  (CBeakBlast, EvHit) -> Just NBeakBlastHit
  (CBurningBulwark, EvStart) -> Just (NSingleTurnLog "move: Protect")
  (CBurningBulwark, EvTryHit) -> Just NBurningBulwarkTryHit
  (CBurningBulwark, EvHit) -> Just NInertZMaxHit
  (CDisable, EvStart) -> Just NDisableStart
  (CDisable, EvBeforeMove) -> Just NDisableBeforeMove
  (CDisable, EvDisableMove) -> Just NDisableDisableMove
  (CDisable, EvEnd) -> Just NLogOnly
  (CFocusPunch, EvStart) -> Just (NSingleTurnLog "move: Focus Punch")
  (CFocusPunch, EvHit) -> Just NFocusPunchHit
  (CFocusPunch, EvTryAddVolatile) -> Just NFocusPunchTryAddVolatile
  (CFollowMe, EvStart) -> Just (NSingleTurnLog "move: Follow Me")
  (CFuryCutter, EvStart) -> Just NFuryCutterStart
  (CFuryCutter, EvRestart) -> Just NFuryCutterRestart
  (CGlaiveRush, EvStart) -> Just (NSingleMoveLog "Glaive Rush" True)
  (CGlaiveRush, EvAccuracy) -> Just NGlaiveRushAccuracy
  (CGlaiveRush, EvBeforeMove) -> Just NGlaiveRushBeforeMove
  (_, EvModifyAtk) | paradox c -> Just NParadoxAtk
  (_, EvModifyDef) | paradox c -> Just NParadoxDef
  (_, EvModifySpA) | paradox c -> Just NParadoxSpA
  (_, EvModifySpD) | paradox c -> Just NParadoxSpD
  (_, EvModifySpe) | paradox c -> Just NParadoxSpe
  -- slice 9c. The @condition@ blocks of the moves (data/moves.ts) and partiallytrapped (data/conditions.ts 222-250). A handler that only logs is 'NLogOnly'.
  (CLeechSeed, EvStart) -> Just NLeechSeedStart
  (CLeechSeed, EvResidual) -> Just NLeechSeedResidual
  (CSaltCure, EvStart) -> Just NLogOnly
  (CSaltCure, EvResidual) -> Just NSaltCureResidual
  (CSaltCure, EvEnd) -> Just NLogOnly
  (CCurse, EvStart) -> Just NLogOnly
  (CCurse, EvResidual) -> Just NCurseResidual
  (CDestinyBond, EvStart) -> Just (NSingleMoveLog "Destiny Bond" False)
  (CDestinyBond, EvFaint) -> Just NDestinyBondFaint
  (CDestinyBond, EvBeforeMove) -> Just NDestinyBondBeforeMove
  (CDestinyBond, EvMoveAborted) -> Just NDestinyBondMoveAborted
  (CHealBlock, EvDurationCallback) -> Just NHealBlockDuration
  (CHealBlock, EvStart) -> Just NHealBlockStart
  (CHealBlock, EvDisableMove) -> Just NHealBlockDisable
  (CHealBlock, EvBeforeMove) -> Just NHealBlockBeforeMove
  (CHealBlock, EvModifyMove) -> Just NHealBlockModifyMove
  (CHealBlock, EvEnd) -> Just NLogOnly
  (CHealBlock, EvTryHeal) -> Just NHealBlockTryHeal
  (CHealBlock, EvRestart) -> Just NHealBlockRestart
  (CThroatChop, EvStart) -> Just NLogOnly
  (CThroatChop, EvDisableMove) -> Just NThroatChopDisable
  (CThroatChop, EvBeforeMove) -> Just NThroatChopBeforeMove
  (CThroatChop, EvModifyMove) -> Just NThroatChopModifyMove
  (CThroatChop, EvEnd) -> Just NLogOnly
  (CSmackDown, EvStart) -> Just NSmackDownStart
  (CSmackDown, EvRestart) -> Just NSmackDownRestart
  (CMagnetRise, EvStart) -> Just NLogOnly
  (CMagnetRise, EvImmunity) -> Just NMagnetRiseImmunity
  (CMagnetRise, EvEnd) -> Just NLogOnly
  (CFocusEnergy, EvStart) -> Just NLogOnly
  (CFocusEnergy, EvModifyCritRatio) -> Just NFocusEnergyCritRatio
  (CStockpile, EvStart) -> Just NStockpileStart
  (CStockpile, EvRestart) -> Just NStockpileRestart
  (CStockpile, EvEnd) -> Just NStockpileEnd
  (CPartiallyTrapped, EvDurationCallback) -> Just NPartiallyTrappedDuration
  (CPartiallyTrapped, EvStart) -> Just NPartiallyTrappedStart
  (CPartiallyTrapped, EvResidual) -> Just NPartiallyTrappedResidual
  (CPartiallyTrapped, EvEnd) -> Just NLogOnly
  (CPartiallyTrapped, EvTrapPokemon) -> Just NPartiallyTrappedTrap
  -- slice 10e: the gem volatile (data/conditions.ts 467-475)
  (CGem, EvBasePower) -> Just NGemBasePower
  -- slice 10g. trapped (data/conditions.ts 208-217: onStart logs, onTrapPokemon traps; trapper has no handler) and the volatiles of the moves (data/moves.ts @condition@
  -- blocks, the line is the move's): noretreat 12797, perishsong 13238, yawn 21144, torment 19708, uproar 20217 (onLockMove is a constant), rollout 15368
  -- (onLockMove is a constant), syrupbomb 18768, tarshot 18952, silktrap 16409 (its @onHit@ is for Z and Max moves only). A handler that only logs is 'NLogOnly'.
  (CTrapped, EvStart) -> Just (NActivateLog "trapped")
  (CTrapped, EvTrapPokemon) -> Just NTrappedTrap
  (CNoRetreat, EvStart) -> Just NNoRetreatStart
  (CPerishSong, EvEnd) -> Just NPerishSongEnd
  (CPerishSong, EvResidual) -> Just NPerishSongResidual
  (CYawn, EvStart) -> Just NYawnStart
  (CYawn, EvEnd) -> Just NYawnEnd
  (CTorment, EvStart) -> Just NLogOnly
  (CTorment, EvEnd) -> Just NLogOnly
  (CTorment, EvDisableMove) -> Just NTormentDisable
  (CUproar, EvStart) -> Just NLogOnly
  (CUproar, EvResidual) -> Just NUproarResidual
  (CUproar, EvEnd) -> Just NLogOnly
  (CRollout, EvStart) -> Just NRolloutStart
  (CRollout, EvResidual) -> Just NRolloutResidual
  (CSyrupBomb, EvStart) -> Just NSyrupBombStart
  (CSyrupBomb, EvUpdate) -> Just NSyrupBombUpdate
  (CSyrupBomb, EvResidual) -> Just NSyrupBombResidual
  (CSyrupBomb, EvEnd) -> Just NLogOnly
  (CTarShot, EvStart) -> Just NTarShotStart
  (CTarShot, EvEffectiveness) -> Just NTarShotEffectiveness
  (CSilkTrap, EvStart) -> Just (NSingleTurnLog "Protect")
  (CSilkTrap, EvTryHit) -> Just NSilkTrapTryHit
  (CSilkTrap, EvHit) -> Just NInertZMaxHit
  -- slice 10h. powertrick (data/moves.ts 13816-13846) and gastroacid (6432-6466) @condition@ blocks. Their @onCopy@ is reached only by Baton Pass (pokemon.ts
  -- @copyVolatileFrom@): run by 'Engine.Turn.copyVolatileFrom' (slice 10z), filtered by name in 'Engine.Dex.effectFor'.
  (CPowerTrick, EvStart) -> Just NPowerTrickStart
  (CPowerTrick, EvEnd) -> Just NPowerTrickEnd
  (CPowerTrick, EvRestart) -> Just NPowerTrickRestart
  (CGastroAcid, EvStart) -> Just NGastroAcidStart
  -- slice 10x: imprison.condition.onStart (data/moves.ts 9506) only logs
  (CImprison, EvStart) -> Just NLogOnly
  _ -> Nothing
-- slice 10x. imprison.condition.onFoeDisableMove, onFoeBeforeMove (data/moves.ts 9509, 9517): the foe's events, handled by the imprisoner's volatile
nativeBody CImprison PFoe EvDisableMove = Just (BNative NImprisonDisable)
nativeBody CImprison PFoe EvBeforeMove = Just (BNative NImprisonBeforeMove)
nativeBody _ _ _ = Nothing

-- | The two Paradox abilities' volatiles share their bodies.
paradox :: CondId -> Bool
paradox c = c == CProtosynthesis || c == CQuarkDrive

-- ---------------------------------------------------------------------------
-- Sort keys

-- | Speeds in sort keys are scaled by 2, so that the half-speed step of @SwitchIn@ (battle.ts 1027-1030,
-- @speed -= speedOrder.indexOf(pos) / (activePerHalf * 2)@, singles) is an integer.
speedScale :: Int
speedScale = 2

-- | Priorities in sort keys are scaled by 10, so that fractional priority (+-0.1: Quick Claw, Custap Berry,
-- Lagging Tail, Stall; battle-queue.ts 249) is an integer.
priorityScale :: Int
priorityScale = 10

-- | Showdown's sort key (battle.ts @comparePriority@ 409): order, priority, speed, subOrder, effectOrder.
data SortKey = SortKey
  { skOrder :: !Int
  , skPriority :: !Int
  , skSpeed :: !Int
  , skSubOrder :: !Int
  , skEffectOrder :: !Int
  }
  deriving (Eq, Show)

-- | @battle.comparePriority@: order ascending (0 = absent, last), priority descending, speed descending, then
-- subOrder and effectOrder ascending. 'LT' means the first goes first.
compareKey :: SortKey -> SortKey -> Ordering
compareKey a b =
  compare (order (skOrder a)) (order (skOrder b))
    <> compare (skPriority b) (skPriority a)
    <> compare (skSpeed b) (skSpeed a)
    <> compare (skSubOrder a) (skSubOrder b)
    <> compare (skEffectOrder a) (skEffectOrder b)
  where
    order = absentLast
{-# INLINE compareKey #-}

absentLast :: Int -> Int
absentLast o = if o == 0 then 4294967296 else o

-- | @battle.compareLeftToRightOrder@: order ascending, priority descending, then the index of the target. Singles
-- has one target (index 0), so the comparison ends at priority and the stable sort keeps collection order.
compareLeftToRight :: SortKey -> SortKey -> Ordering
compareLeftToRight a b =
  compare (absentLast (skOrder a)) (absentLast (skOrder b)) <> compare (skPriority b) (skPriority a)

-- | @battle.compareRedirectOrder@ (battle.ts 420): priority descending, speed descending, then (both holders being
-- Pokemon) the order of their ability states, which is not modelled: its only other user is @RedirectTarget@, and a
-- @WeatherModifyDamage@ list holds one handler.
-- LATENT, unreachable in singles: the ability-state tie-break of @compareRedirectOrder@ matters only with several redirecting abilities in play (doubles, pokemon.ts 850).
compareRedirect :: SortKey -> SortKey -> Ordering
compareRedirect a b = compare (skPriority b) (skPriority a) <> compare (skSpeed b) (skSpeed a)
