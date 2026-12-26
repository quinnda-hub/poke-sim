{-# OPTIONS_GHC -fexpose-all-unfoldings #-}
-- Unfoldings are exposed so that "Engine.Turn" can specialise every engine function to the concrete chance monads
-- ('Engine.Chance.Sample', 'Engine.Log.Logged' 'Engine.Chance.Sample', 'Engine.Log.Logged' 'Engine.Chance.Replay'); without them each call here passes a Monad dictionary.
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The event dispatcher (docs/handlers.md section 4), after Showdown's @sim/battle.ts@: @runEvent@,
-- @singleEvent@, @fieldEvent@ and @eachEvent@, with the handler collection (@findEventHandlers@), the sort keys
-- (@resolvePriority@) and the call-time gates.
--
-- Handlers are the status, volatile, ability and item effects of a Pokemon, and the side conditions and field
-- conditions (weather, terrain, pseudo-weather); the hooks where species, slot-condition and format handlers are
-- collected are marked and empty. The functions the natives and the turn loop share (damage, healing, fainting,
-- stat stages, side conditions) live here too, because @fieldEvent@ resolves faints after every handler.
module Engine.Dispatch
  ( Eng
  , runEvent
  , runEventMove
  , runEventCrit
  , runEventEff
  , runEventOnEffect
  , singleMoveEvent
  , HitResult (..)
  , moveOwnHit
  , moveTry
  , movePrepareHit
  , movePriorityCharge
  , movePrepareHitAnim
  , moveBeforeMoveCallback -- slice 10f
  , moveBeforeTurn -- slice 9f
  , canSwitch
  , switchCandidates
  , moveTryImmunity
  , moveTryHit
  , moveAfterHit
  -- slice 7b
  , moveStatusTryHit
  , moveAfterSubDamage
  , monSubstituteHp
  , removeVolatile
  , moveTryMove -- slice 9d
  , moveFieldHit
  , moveSideHit -- slice 10 base
  , basePowerCallback
  , damageCallback
  , movePriorityEvent
  , isBerryItem
  , singleEvent
  , fieldEvent
  , eachEvent
  , getAllActive
  , getActionSpeed
  , actorCode
  , updateSpeedAll
  , Owner (..)
  , addVolatile
  -- slice 9b
  , addVolatileSrc
  , addVolatileSrcR
  , Attempt (..)
  , setStatusFx
  , setStatusFxMvR
  , moveSecondaryHit
  , moveSelfHit -- slice 10h
  -- slice 9c
  , removeVolatileEnd
  , setAbility
  , setAbilityR
  , statusRefused
  , skillSwapR
  , skillSwap
  , useItem
  , eatItem -- slice 9h
  , flingPrepare
  , flingOf
  , FlingKind (..)
  , effectiveTerrain
  , addSideCondition
  , removeSideCondition
  , addPseudoWeather
  , setWeather
  , setTerrain
  , runStatusImmunity
  , effectiveWeather
  , boostMon
  , apparentTypeLines
  , apparentCode
  , boostMonFlags
  , modifyBoost -- slice 8b
  , mirrorBoostsOf -- slice 9i
  , mirrorPack
  , moveCause
  , drainCause
  , getLockedMove
  , getWeight -- slice 10 base
  , isImmuneEv
  , runImmunityMsg
  , tryTrap
  , tryTrapWith
  , speciesMaybeTrap
  , checkMoveMakesContact -- slice 10 base
  , battleStartSpecies
  , moveOwnDisable -- slice 10c
  , revertAbility
  , clearItemStarted
  , clampStage
  , trySetStatus
  -- slice 8d
  , trySetStatusFx
  , clearStatus
  , resolveFaints
  , endAbilityAndItem
  , formeChange
  , moveAfterSecondarySelf -- slice 10i
  , checkWin
  , win
  , applyDamage
  , directDamageWith
  -- slice 10 base
  , setSpeciesMon
  , setSpreadOf
  , updateMaxHpMon
  , revertForme
  , damageMon
  , applyMoveEdits
  , healMon
  , battleHeal
  -- slice 10x
  , fieldIds
  , transformInto
  , illusionBeforeSwitchIn
  -- slice 9e
  , FutureHit
  , fieldEventWith
  , futureSightTry
  , addSlotCondition
  , removeSlotCondition
  -- slice 9g
  , moveFail
  , moveAfterMove
  , futureMoveCause
  , crashCause
  , faintMon
  -- slice 10g
  , wonderRoomActive
  , bestStatIx
  , removeLinkedVolatiles
  , trySetStatusFxMv
  ) where

import Control.Monad (forM, forM_, unless, void, when)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.List (sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Chance
import Engine.Emit
import Engine.EmitCond
import Engine.Log (MonadEngine, MonadLog (..))
import Engine.View.Msg
import Engine.View.Names (abilityName, fieldName, itemName)
import qualified Engine.View.Names as VN
import Engine.Damage (baseDamage, disguiseGuards, hasAbility, hasItemNamed, hasTypeId, hasTypeNamed, hitTypeMod, iceFaceGuards, ignoringAbility, ignoringItem, ignoringItemFling, isGrounded, isGroundedWith, isImmuneNeg, isSemiInvulnerable, isStellar, monTypes, monTypesBase, monTypesStored, suppressingAbility, suppressingSecondaries, statusKey, typeIdNamed, typeImmuneTo, typeIsNamed, typeMod, unknownType)
import Engine.Dex
import Engine.Event
import Engine.Format (Format (fmtTrunc), TruncRule (..))
import Engine.Heard
import Engine.Monad (Eng, get, gets, modify')
import Engine.Modifier (baseMod, chainModify, finalModify, modify)
import Engine.Rule (BoostStat (..), Effect (..), Hits (..), MoveRule (..), Ohko (..), RuleTarget (..), Secondary (..), StatusId (..), VolRow (..), VolSite (..), MoveFlag (..), moveDeleteFlag, moveHasFlag, volatileRowFor)
import Engine.State
import Engine.Format (trunc, truncBits)
import Engine.Stats (actionSpeed, boostedStat, parSpe)
import Engine.Team (spreadStats)

-- ---------------------------------------------------------------------------
-- Effects on a Pokemon

-- | Where an effect's state lives: on a Pokemon, in a side's @sideConditions@, or in the @field@ (weather, terrain,
-- pseudo-weather: the 'EffectKind' of the key says which).
data Owner = OwnMon !Actor | OwnSide !Player | OwnField
  | OwnSlot !Player
  -- ^ slice 9e: a slot condition, in 'sSlotConds' of the side (the state's @target@ is the side, flagged @isSlotCondition@).
  deriving (Eq, Show)

-- | The state of an effect a Pokemon currently has, or 'Nothing' when it does not (the status is another one, the
-- volatile is gone).
effectState :: Mon -> EffectKey -> Maybe EffectState
effectState m (EffectKey kind i) = case kind of
  EffStatus
    | fmap fromEnum (statusCond (monStatus m)) == Just i -> Just (monStatusState m)
    | otherwise -> Nothing
  EffVolatile -> case SV.find (\(Volatile j _) -> j == i) (monVolatiles m) of
    Just (Volatile _ st) -> Just st
    Nothing -> Nothing
  EffAbility -> if monAbility m == i then Just (monAbilityState m) else Nothing
  EffItem -> if monItem m == i then Just (monItemState m) else Nothing
  _ -> Nothing

-- | Replace the state of an effect a Pokemon has.
setEffectState :: EffectKey -> EffectState -> Mon -> Mon
setEffectState (EffectKey kind i) st m = case kind of
  EffStatus -> if fmap fromEnum (statusCond (monStatus m)) == Just i then m {monStatusState = st} else m
  EffVolatile -> m {monVolatiles = SV.map (\v@(Volatile j _) -> if j == i then Volatile j st else v) (monVolatiles m)}
  EffAbility -> if monAbility m == i then m {monAbilityState = st} else m
  EffItem -> if monItem m == i then m {monItemState = st} else m
  _ -> m

-- | The state of an effect in its owner, or 'Nothing' when it is not there (Showdown's @sideConditions[id]@,
-- @weatherState@, @terrainState@ and @pseudoWeather[id]@ lookups).
ownerState :: Battle -> Owner -> EffectKey -> Maybe EffectState
ownerState b owner key@(EffectKey kind i) = case owner of
  OwnMon a -> effectState (monOf b a) key
  OwnSide p -> entryState (sConds (sideOf p b))
  OwnSlot p -> entryState (sSlotConds (sideOf p b)) -- slice 9e
  OwnField -> case kind of
    EffWeather -> if fWeather f == i then Just (fWeatherState f) else Nothing
    EffTerrain -> if fTerrain f == i then Just (fTerrainState f) else Nothing
    _ -> entryState (fPseudo f)
  where
    f = bField b
    entryState es = case SV.find (\(CondEntry j _) -> j == i) es of
      Just (CondEntry _ st) -> Just st
      Nothing -> Nothing

-- | Replace the state of an effect in its owner.
setOwnerState :: Owner -> EffectKey -> EffectState -> Battle -> Battle
setOwnerState owner key@(EffectKey kind i) st b = case owner of
  OwnMon a -> modifyMon a (setEffectState key st) b
  OwnSide p -> modifySide p (\s -> s {sConds = setEntry (sConds s)}) b
  OwnSlot p -> modifySide p (\s -> s {sSlotConds = setEntry (sSlotConds s)}) b -- slice 9e
  OwnField -> case kind of
    EffWeather -> b {bField = (bField b) {fWeatherState = st}}
    EffTerrain -> b {bField = (bField b) {fTerrainState = st}}
    _ -> b {bField = (bField b) {fPseudo = setEntry (fPseudo (bField b))}}
  where
    setEntry = SV.map (\e@(CondEntry j _) -> if j == i then CondEntry j st else e)

-- | @pokemon.removeVolatile@: the @End@ event of the volatile has no handler here.
removeVolatile :: Dex -> Int -> Mon -> Mon
removeVolatile dx i m = refreshMonHeard dx m {monVolatiles = SV.filter (\(Volatile j _) -> j /= i) (monVolatiles m)}

-- | @pokemon.setStatus('')@ through @clearStatus@ / @cureStatus@: the status goes with its state.
clearStatus :: Dex -> Mon -> Mon
clearStatus dx m = refreshMonHeard dx m {monStatus = StatusNone, monStatusState = noEffectState}

-- | @pokemon.cureStatus()@ (pokemon.ts 1695-1703): needs HP and a status. `-curestatus` with @[msg]@ (no caller passes @silent@), then @setStatus('')@; the cure of a sleeper also removes its
-- Nightmare (a Past move: none exists). Returns whether it cured.
cureStatus :: MonadEngine m => Dex -> Actor -> Eng m Bool
cureStatus dx a = do
  b <- get
  let x = monOf b a
  if monHp x > 0 && monStatus x /= StatusNone
    then do
      forM_ (statusIdOf (monStatus x)) (\st -> emit (MCureStatus (identOf b a) st [TMsg]))
      modify' (modifyMon a (clearStatus dx))
      pure True
    else pure False

-- | @pokemon.addVolatile(id)@ (pokemon.ts 1995-2040) of a condition with no @onRestart@: needs HP (no @affectsFainted@)
-- and fails when the volatile is already there. Then @runStatusImmunity(id)@ (no type is immune to a volatile, but
-- the @Immunity@ event runs, and Showdown asks it first) and @runEvent('TryAddVolatile', pokemon, source, effect,
-- status)@ (Misty Terrain's confusion block, Electric Terrain's and Leaf Guard's yawn block; a secondary's volatile
-- reaches it too), either falsy failing it. The state gets the condition's duration; the @Start@ event runs (and,
-- returning false, cancels it).
addVolatile :: MonadEngine m => Dex -> Actor -> CondId -> Eng m Bool
addVolatile dx a c = addVolatileFx dx a c Nothing

-- | 'addVolatile' with the effect that adds it (@sourceEffect@: `effect?.name === 'Booster Energy'` in the Paradox
-- volatiles' @onStart@).
addVolatileFx :: MonadEngine m => Dex -> Actor -> CondId -> Maybe EffectKey -> Eng m Bool
addVolatileFx dx a c eff = addVolatileSrc dx a c Nothing Nothing eff

-- | slice 9c. 'addVolatileFx' with the source Pokemon and the move that add the volatile (@addVolatile(status, source, sourceEffect)@): the handlers
-- of @TryAddVolatile@, @Restart@, @durationCallback@ and @Start@ read them as 'cSource', 'cMove' and 'cEffect' (Heal Block's duration and start, partiallytrapped's
-- source, Leech Seed's slot). The state is made as pokemon.ts 2021-2031 makes it: the duration of the condition, then its @durationCallback@ (which may draw:
-- partiallytrapped's `random(5, 7)`), then @Start@. A callback that does not use them gets the same result as before. A call with no source passes
-- 'Nothing', where Showdown makes the Pokemon its own source: the handlers that read it ask for the holder then ('NHealBlockStart').
addVolatileSrc :: MonadEngine m => Dex -> Actor -> CondId -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Eng m Bool
addVolatileSrc dx a c msrc mmv eff = (== Succeeded) <$> addVolatileSrcR dx a c msrc mmv eff

-- | How @addVolatile@ (pokemon.ts 1993-2045) or @setStatus@ (1708-1771) went: it worked, was refused with `false` (no HP, already there and no @onRestart@, an immunity, a failed
-- @Start@: the move that caused it gets `-fail` and @[still]@) or refused with `null` (a @TryAddVolatile@ or @SetStatus@ handler that explains itself: Own Tempo, Oblivious, Aroma
-- Veil, Sweet Veil, Flower Veil, Safeguard, Uproar).
data Attempt = Succeeded | FailedFalse | FailedNull
  deriving (Eq)

-- | A move's own @onHit@ that returns what an attempt returned: success, or a failure whose `-fail` and @[still]@ are its own business when it was `null`.
attemptHit :: Attempt -> HitResult
attemptHit r = case r of
  Succeeded -> HitOk
  FailedFalse -> HitFail
  FailedNull -> HitNull

addVolatileSrcR :: MonadEngine m => Dex -> Actor -> CondId -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Eng m Attempt
addVolatileSrcR dx a c msrc mmv eff = do
  m <- gets (`monOf` a)
  -- pokemon.ts 1996: `!this.hp && !status.affectsFainted` (slice 10e: the gem volatile is the one that has it)
  if monHp m <= 0 && c /= CGem
    then pure FailedFalse
    else if isJust (effectState m key)
    -- pokemon.ts 2004-2010: `if (this.volatiles[status.id]) { if (!status.onRestart) return false; return this.battle.singleEvent('Restart',
    -- status, this.volatiles[status.id], this, source, sourceEffect); }` (slice 7a: stall). The result is the handler's, `true` for none.
    then case condSpec (conditionOf dx c) POwn EvRestart >>= hsBody of
      Nothing -> pure FailedFalse
      -- (defensecurl and minimize: `onRestart: () => null`, data/moves.ts 3443, 11939: a refusal that explains itself, as for the other `null`s)
      Just _ -> do
        r <- singleEventFx dx EvRestart key (OwnMon a) msrc mmv eff RNone
        if relayTruthy r
          then do
            -- (Charge's `onRestart` adds its `-start` line again, data/moves.ts 2285-2290)
            bR <- get
            emitMsgs (restartMsgs dx bR a c msrc mmv eff)
            pure Succeeded
          else pure (if c `elem` [CDefenseCurl, CMinimize] then FailedNull else FailedFalse)
    else do
      immune <- runStatusImmunity dx a (condName c)
      allowed <- if immune then relayTruthy <$> runEventEff dx eff EvTryAddVolatile a msrc mmv (RText (condName c)) else pure False
      if not allowed
        then pure (if immune then FailedNull else FailedFalse)
        else do
          -- this.volatiles[status.id] = this.battle.initEffectState({ id, name, target: this }) (pokemon.ts 2021)
          order <- stateOrderFor a
          modify' (modifyMon a (\x -> refreshMonHeard dx x {monVolatiles = SV.snoc (monVolatiles x) (Volatile (fromEnum c) noEffectState {esOrder = order, esDuration = cnDuration (conditionOf dx c)})}))
          -- `if (status.durationCallback) this.volatiles[status.id].duration = status.durationCallback.call(this.battle, this, source, sourceEffect)` (2030-2032)
          forM_ (condSpec (conditionOf dx c) POwn EvDurationCallback >>= hsBody) $ \body -> do
            Res out _ <- runBody dx body (Ctx a (OwnMon a) key (Just (fromMaybe a msrc)) mmv baseMod eff False a) RNone
            case out of
              Replace (RInt d) -> modify' (\bb -> maybe bb (\st -> setOwnerState (OwnMon a) key st {esDuration = d} bb) (ownerState bb (OwnMon a) key))
              _ -> pure ()
          r <- singleEventFx dx EvStart key (OwnMon a) msrc mmv eff RNone
          if relayTruthy r
            then do
              -- the `-start` line of the condition's `onStart` (a handler that interleaves it with other lines writes its own: Stockpile, Substitute)
              bV <- get
              emitMsgs (startMsgs dx bV a c msrc mmv eff)
              pure Succeeded
            else modify' (modifyMon a (removeVolatile dx (fromEnum c))) >> pure FailedFalse
  where
    key = EffectKey EffVolatile (fromEnum c)

-- | slice 9d. @pokemon.removeVolatile(status)@ (pokemon.ts 2057-2068): false without HP or without the volatile; else @singleEvent('End', status,
-- this.volatiles[status.id], this)@ with the state still in place, then the volatile goes. The plain 'removeVolatile' is the version for a volatile
-- whose @End@ only logs (the engine's older volatiles); lockedmove's @onEnd@ adds @confusion@ and twoturnmove's removes the move's volatile, so those
-- go through here ('Engine.Dispatch.runNative', and the @Residual@ end of 'fieldEvent').
-- @linkedPokemon@ is not handled here: the only linked volatiles of Gen 9 are @trapped@ and @trapper@ (their links are removed by 'addVolatileLinked''s partner code and by the
-- switch-out and faint clears), and neither is ever removed through this function.
removeVolatileEnd :: MonadEngine m => Dex -> Actor -> CondId -> Eng m Bool
removeVolatileEnd dx a c = do
  m <- gets (`monOf` a)
  if monHp m <= 0 || isNothing (effectState m key)
    then pure False
    else do
      -- the `-end` line of the condition's `onEnd`, before the volatile goes (a handler that adds other lines first writes its own: Stockpile)
      bE <- get
      emitMsgs (endMsgs dx bE a c)
      void (singleEvent dx EvEnd key (OwnMon a) Nothing Nothing RNone)
      modify' (modifyMon a (removeVolatile dx (fromEnum c)))
      pure True
  where
    key = EffectKey EffVolatile (fromEnum c)

-- | @pokemon.trySetStatus(status)@ -> @setStatus(this.status || status)@ (pokemon.ts) of a Pokemon, with no
-- ability or field effect: fails with no HP, off the field, with any status already (including the same
-- one) or when the type is immune; otherwise sets the status and its fresh @statusState@ (toxic's @onStart@
-- sets the stage to 0). @SetStatus@ and @AfterSetStatus@ run with the Pokemon itself as source and no effect (slice 8d: see 'trySetStatusFx').
trySetStatus :: MonadEngine m => Dex -> Actor -> StatusId -> Eng m Bool
trySetStatus dx a st = trySetStatusFx dx a st Nothing Nothing

-- | slice 8d. 'trySetStatus' with the source and the effect of @setStatus(status, source, sourceEffect)@ (pokemon.ts 1708-1771): the Pokemon
-- that inflicts it and the effect it comes from (a move: 'moveCause'; an ability, item or condition: its key), which @SetStatus@ and
-- @AfterSetStatus@ hand to their handlers. With no source @setStatus@ takes the Pokemon itself (pokemon.ts 1713: `if (!source) source = this`).
trySetStatusFx :: MonadEngine m => Dex -> Actor -> StatusId -> Maybe Actor -> Maybe EffectKey -> Eng m Bool
trySetStatusFx dx a st msrc eff = setStatusFxMv dx a st msrc eff Nothing True

-- | slice 10g. 'trySetStatusFx' with the move that inflicts the status, for the @SetStatus@ handlers that read the move's flags through the effect
-- (Safeguard: `effect.effectType === 'Move' && effect.infiltrates`).
trySetStatusFxMv :: MonadEngine m => Dex -> Actor -> StatusId -> Maybe Actor -> Maybe EffectKey -> Maybe MoveData -> Eng m Bool
trySetStatusFxMv dx a st msrc eff mmv = setStatusFxMv dx a st msrc eff mmv True

-- | slice 9b. @pokemon.setStatus(status, source, sourceEffect)@ (pokemon.ts 1708-1771). With @tryOnly@ it is @trySetStatus@, which calls
-- @setStatus(this.status || status)@ and so fails whenever the Pokemon has a status. Without it (Rest's @onHit@ calls @target.setStatus@
-- directly) only the same status fails (`this.status === status.id`), and any other status is replaced by the new one with a fresh state.
setStatusFx :: MonadEngine m => Dex -> Actor -> StatusId -> Maybe Actor -> Maybe EffectKey -> Bool -> Eng m Bool
setStatusFx dx a st msrc eff tryOnly = setStatusFxMv dx a st msrc eff Nothing tryOnly

-- | 'setStatusFx' with the move that inflicts the status (slice 10g).
setStatusFxMv :: MonadEngine m => Dex -> Actor -> StatusId -> Maybe Actor -> Maybe EffectKey -> Maybe MoveData -> Bool -> Eng m Bool
setStatusFxMv dx a st msrc eff mmv tryOnly = (== Succeeded) <$> setStatusFxMvR dx a st msrc eff mmv tryOnly

-- | 'setStatusFxMv' that tells a `false` result from a `null` one (a @SetStatus@ handler that returned `null`).
setStatusFxMvR :: MonadEngine m => Dex -> Actor -> StatusId -> Maybe Actor -> Maybe EffectKey -> Maybe MoveData -> Bool -> Eng m Attempt
setStatusFxMvR dx a st msrc eff mmv tryOnly = do
  b <- get
  let m = monOf b a
      has
        | tryOnly = monStatus m `elem` [StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz, StatusSlp]
        | otherwise = monStatus m == monStatusOf st
  -- setStatus: `this.runStatusImmunity(status.id === 'tox' ? 'psn' : status.id)`: the type table, then the Immunity event
  -- (Sunny Day's frz, Sand Rush's sandstorm), which only runs when the type does not already block it
  -- slice 10d. pokemon.ts 1731-1732: `!ignoreImmunities && status.id && !(source?.hasAbility('corrosion') && ['tox', 'psn'].includes(status.id))`: a Corrosion
  -- source skips the whole immunity step (the type table and the Immunity event) for poison and bad poison. The SetStatus event still runs.
  let corroded = (st == Psn || st == Tox) && hasAbility dx b (fromMaybe a msrc) (dxAbCorrosion dx)
  -- (pokemon.ts 1735-1741: a failed `runStatusImmunity` is `-immune` for the Pokemon when the effect has a `status`: 'effectHasStatusFx')
  let statusMsg = maybe False (any (\e -> case e of EStatus _ -> True; _ -> False) . mrOnHit . mvRule) mmv
        || eff == Just (EffectKey EffAbility (M.findWithDefault (-1) "synchronize" (dxAbilityIx dx)))
  ok0 <- if monHp m <= 0 || not (monActive m) || has
    then pure False
    else if corroded then pure True
    else do
      imm <- if typeImmuneTo dx (statusKey st) m then pure False else runStatusImmunity dx a (statusKey st)
      unless imm (when statusMsg (emit (MImmune (identOf b a) [] [])))
      pure imm
  -- `runEvent('SetStatus', this, source, sourceEffect, status)`: a falsy result fails (Misty Terrain, Leaf Guard, Electric
  -- Terrain's sleep). It runs before the state is created, and `AfterSetStatus` (no handler) after it.
  rel <- if ok0 then runEventEff dx eff EvSetStatus a (Just source) mmv (RText (statusId st)) else pure (RBool False)
  if not (relayTruthy rel)
    then pure (if rel == RNull then FailedNull else FailedFalse)
    else do
      -- this.status = status.id; this.statusState = initEffectState({id, target: this}) (pokemon.ts 1754);
      -- `if (status.duration) duration`
      order <- stateOrderFor a
      modify' (modifyMon a (\x -> refreshMonHeard dx x {monStatus = monStatusOf st, monStatusState = noEffectState {esOrder = order, esDuration = cnDuration (conditionOf dx (condOf st))}}))
      -- the status's @onStart@ opens with its `-status` line (conditions.ts 5-148), before anything else it does
      bS <- get
      emit (MStatus (identOf bS a) st (statusTags dx bS st source eff mmv))
      -- singleEvent('Start', status, statusState, this, source, sourceEffect): toxic's onStart sets the stage to 0
      started <- relayTruthy <$> singleEvent dx EvStart (EffectKey EffStatus (fromEnum (condOf st))) (OwnMon a) Nothing Nothing RNone
      -- slice 8d, pokemon.ts 1768: `runEvent('AfterSetStatus', this, source, sourceEffect, status)` (Synchronize); a falsy result fails the call, but
      -- the status is already set. (Showdown's Start failing restores the previous status, which the engine's Start handlers never do.)
      ok' <- if started
        then relayTruthy <$> runEventEff dx eff EvAfterSetStatus a (Just source) Nothing (RText (statusId st))
        else pure False
      pure (if ok' then Succeeded else FailedFalse)
  where
    source = fromMaybe a msrc
    statusId s = case s of
      Brn -> "brn"
      Par -> "par"
      Psn -> "psn"
      Tox -> "tox"
      Frz -> "frz"
      Slp -> "slp" -- slice 9b
    condOf s = case s of
      Brn -> CBrn
      Par -> CPar
      Psn -> CPsn
      Tox -> CTox
      Frz -> CFrz
      Slp -> CSlp -- slice 9b

-- | The tags of the @-status@ line a status's @onStart@ adds (conditions.ts 5-148): Flame Orb's and Toxic Orb's item, an ability's name and source, and a sleep that a
-- move put on (`[from] move: Rest`); any other cause adds none.
statusTags :: Dex -> Battle -> StatusId -> Actor -> Maybe EffectKey -> Maybe MoveData -> [Tag]
statusTags dx b st source eff mmv = case eff of
  Just (EffectKey EffItem i)
    | (st == Brn && itemId dx i == "flameorb") || (st == Tox && itemId dx i == "toxicorb") -> [TFrom (Full (EItem i))]
  -- (Synchronize passes a plain `{status: ...}` object as the effect, abilities.ts 5001: no tags)
  Just (EffectKey EffAbility i) | abilityId dx i == "synchronize" -> []
                                | otherwise -> [TFrom (Full (EAbility i)), TOf (identOf b source)]
  Just (EffectKey EffMove _) | st == Slp, Just mv <- mmv -> [TFrom (Full (EMove (mvIx mv)))]
  _ -> []

-- | The 'MonStatus' of a status.
monStatusOf :: StatusId -> MonStatus
monStatusOf s = case s of
  Brn -> StatusBrn
  Par -> StatusPar
  Psn -> StatusPsn
  Tox -> StatusTox
  Frz -> StatusFrz
  Slp -> StatusSlp -- slice 9b

-- | @pokemon.runStatusImmunity(type)@ (pokemon.ts 2299): false for a fainted Pokemon, when a type of it is immune to the
-- key (@dex.getImmunity@: types.json @otherDamageTaken@), or when the @Immunity@ event returns false (the
-- handlers: Sunny Day's @frz@, Sand Rush's @sandstorm@). The relay value is the key.
runStatusImmunity :: MonadEngine m => Dex -> Actor -> T.Text -> Eng m Bool
runStatusImmunity dx a key = do
  b <- get
  let m = monOf b a
  if monFainted m
    then pure False
    else if typeImmuneTo dx key m
      then pure False
      else relayTruthy <$> runEvent dx EvImmunity a Nothing Nothing (RText key)

-- | @pokemon.getBestStat(false, true)@ (pokemon.ts 677): the index (0 atk, 1 def, 2 spa, 3 spd, 4 spe) of the first stat
-- with the greatest value after its stage (@getStat@ with @unboosted@ false and @unmodified@ true: no
-- @ModifyBoost@ and no stat modifier events), compared with @>@ from 0, so a tie goes to the earlier stat.
-- With Wonder Room, @getStat(..., unmodified)@ swaps the defensive stats: the flag.
bestStatIx :: Bool -> Mon -> Int
bestStatIx wonderRoom m = fst (foldl pick (0, 0) (zip [0 ..] values))
  where
    st = monStats m
    bs = monBoosts m
    -- slice 10g. pokemon.ts 627-632: with Wonder Room, `unmodified` swaps the name after the stat is read, so the stat is its own and the stage is the other defense's
    (defBoost, spdBoost) = if wonderRoom then (bsSpd bs, bsDef bs) else (bsDef bs, bsSpd bs)
    values = [boostedStat (stAtk st) (bsAtk bs), boostedStat (stDef st) defBoost, boostedStat (stSpa st) (bsSpa bs), boostedStat (stSpd st) spdBoost, boostedStat (stSpe st) (bsSpe bs)]
    pick (bi, bv) (i, v) = if v > bv then (i, v) else (bi, bv)

-- | @field.effectiveTerrain()@ (field.ts 177): the terrain after @runEvent('TryTerrain', target)@, which no supported
-- handler listens to. 'Nothing' is @''@.
-- @TryTerrain@ has no handler in data/*.ts, so it is not run.
effectiveTerrain :: Battle -> Maybe Int
effectiveTerrain b = if fTerrain (bField b) == noCond then Nothing else Just (fTerrain (bField b))

-- | slice 10c. The pinch test of the berries that eat at a quarter of the HP: `pokemon.hp <= pokemon.maxhp / 4 || (pokemon.hp <= pokemon.maxhp / 2 &&
-- pokemon.hasAbility('gluttony') && pokemon.abilityState.gluttony)` (items.ts: aguav, apicot, custap, figy, ganlon, iapapa, lansat, liechi, mago, micle, petaya, salac, starf,
-- wiki). Gluttony's flag is its ability state's 'esA' (1), set by its onStart and every Damage event.
pinchBerryReady :: Dex -> Battle -> Actor -> Bool
pinchBerryReady dx b a =
  let m = monOf b a
   in monHp m * 4 <= monMaxHp m
        || (monHp m * 2 <= monMaxHp m && hasAbility dx b a (dxAbGluttony dx) && esA (monAbilityState m) == 1)

-- | slice 10c. Whether a status berry's test holds: cheriberry (par), aspearberry (frz), rawstberry (brn), pechaberry (psn or tox).
statusBerryCures :: T.Text -> MonStatus -> Bool
statusBerryCures berry st = case berry of
  "cheriberry" -> st == StatusPar
  "aspearberry" -> st == StatusFrz
  "rawstberry" -> st == StatusBrn
  _ -> st == StatusPsn || st == StatusTox

-- | slice 10c. Ripen's `weakenBerries` (abilities.ts 3862-3866), as item ids.
ripenWeakenBerries :: [T.Text]
ripenWeakenBerries =
  [ "babiriberry", "chartiberry", "chilanberry", "chopleberry", "cobaberry", "colburberry", "habanberry", "kasibberry", "kebiaberry", "occaberry", "passhoberry"
  , "payapaberry", "rindoberry", "roseliberry", "shucaberry", "tangaberry", "wacanberry", "yacheberry" ]

-- | slice 10c. A move's own @onDisableMove@ (battle.ts 1711, `singleEvent('DisableMove', activeMove, null, pokemon)` for each move slot), true when it disables the slot's
-- move: Belch without a berry eaten (`!pokemon.ateBerry`), Stuff Cheeks without a berry held (`!pokemon.getItem().isBerry`).
moveOwnDisable :: Dex -> Mon -> MoveData -> Bool
moveOwnDisable dx m mv = case moveSpec mv POwn EvDisableMove >>= hsBody of
  Just (BNative NBelchDisableMove) -> not (monAteBerry m)
  Just (BNative NStuffCheeksDisableMove) -> not (isBerryItem dx (monItem m))
  _ -> False

-- | @pokemon.eatItem(force, source, sourceEffect)@ (pokemon.ts 1790-1831), slice 9h. Callers pass the @source@ and @sourceEffect@ that Showdown would
-- have found (`source ||= this.battle.event.target`, `sourceEffect ||= this.battle.effect`): the Pokemon the running event is on and the running
-- effect (the berry's own handler, or the move). A Pokemon with no item, no HP (Jaboca and Rowap Berry, which eat at 0 HP, are not
-- supported) or not in play cannot eat, nor one whose item is told to eat by a different item (`sourceEffect.effectType === 'Item' && this.item !==
-- sourceEffect.id && source === this`). Then `runEvent('UseItem')` and, unless forced, `runEvent('TryEatItem')` (Sitrus Berry's TryHeal, Berserk's
-- check) must pass. The berry's @Eat@ runs on the item alone, then @runEvent('EatItem')@ (no whitelisted listener), then a restorative berry
-- promotes the pending staleness (pokemon.ts 1810-1820: the Endless Battle Clause), the item goes into @lastItem@, the item and its state are
-- cleared, @usedItemThisTurn@ and @ateBerry@ are set and @runEvent('AfterUseItem')@ runs (Unburden). It draws nothing itself.
-- Returns whether the berry was eaten.
-- No log line (@-enditem [eat]@) is kept, as nowhere in the engine.
eatItem :: MonadEngine m => Dex -> Actor -> Bool -> Maybe Actor -> Maybe EffectKey -> Eng m Bool
eatItem dx a force msource msourceEffect = do
  b <- get
  let m = monOf b a
      ix = monItem m
      itemKey = EffectKey EffItem ix
      relay = RText (itemId dx ix)
  -- pokemon.ts 1792: `(!this.hp && this.item !== 'jabocaberry' && this.item !== 'rowapberry') || !this.isActive` (slice 10 base: the two berries that eat at 0 HP)
  if ix == noItem || (monHp m <= 0 && itemId dx ix `notElem` ["jabocaberry", "rowapberry"]) || not (monActive m)
    then pure False
    else case msourceEffect of
      Just (EffectKey EffItem i) | i /= ix, msource == Just a -> pure False
      _ -> do
        used <- relayTruthy <$> runEvent dx EvUseItem a Nothing Nothing relay
        tried <- if used && not force then relayTruthy <$> runEvent dx EvTryEatItem a Nothing Nothing relay else pure used
        if not tried
          then pure False
          else do
            -- pokemon.ts 1805: `this.battle.add('-enditem', this, item, '[eat]')`, before the berry's Eat
            emit (MEndItem (identOf b a) ix [TEat])
            void (singleEventFx dx EvEat itemKey (OwnMon a) msource Nothing msourceEffect RNone)
            void (runEventEff dx msourceEffect EvEatItem a msource Nothing relay)
            -- pokemon.ts 1810-1820: `RESTORATIVE_BERRIES.has(item.id)`, then the pending staleness is promoted and cleared.
            -- Checked in the slice 9j set: an external staleness (Skill Swap, Worry Seed: 'mtVolatileStaleness'; Trick with a source, which no caller passes) is what lets the Endless
            -- Battle Clause end a battle, so the promoted internal staleness of a Sitrus Berry shows in a parity trace only with them
            let restorative = itemId dx ix `elem` ["leppaberry", "aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "sitrusberry", "wikiberry", "oranberry"]
                promote t
                  | not restorative = t
                  | otherwise = (case mtPendingStaleness t of
                      StaleInternal -> if mtStaleness t /= StaleExternal then t {mtStaleness = StaleInternal} else t
                      StaleExternal -> t {mtStaleness = StaleExternal}
                      StaleNone -> t) {mtPendingStaleness = StaleNone}
            -- pokemon.ts 1822-1826: `lastItem = item; item = ''; clearEffectState(itemState); usedItemThisTurn = true; ateBerry = true`
            modify' (modifyMon a (modTurn (\t -> (promote t) {mtUsedItemThisTurn = True, mtLastItem = ix, mtAteBerry = True}) . \x -> refreshMonHeard dx x {monItem = noItem, monItemState = noEffectState}))
            void (runEvent dx EvAfterUseItem a Nothing Nothing relay)
            pure True

-- | @item.onEat@ is truthy (data/items.ts): the berry has an @onEat@ function, or the constant true; the Eat-less berries (Belue, Blukberry, ... : `onEat: false`) have
-- none. The handler is read from the item's table ('Engine.Dex.effectFor' gives a constant its 'BConst' body), so an item the engine does not run has none.
itemHasOnEat :: Dex -> Int -> Bool
itemHasOnEat dx ix = case effectOf dx (EffectKey EffItem ix) >>= \cn -> condSpec cn POwn EvEat >>= hsBody of
  Just (BConst r) -> relayTruthy r
  Just _ -> True
  Nothing -> False

-- | slice 10e. @this.field.getPseudoWeather('trickroom')@ (Room Service): Trick Room is on the field.
trickRoomUp :: Dex -> Battle -> Bool
trickRoomUp dx b = case knownId (dxFcTrickroom dx) of
  Just ci -> any (\(CondEntry j _) -> j == ci) (fPseudo (bField b))
  Nothing -> False

-- | slice 10e. Some stage of the Pokemon is negative (White Herb's @onStart@: `for (i in pokemon.boosts) if (pokemon.boosts[i] < 0)`).
boostsHaveNegative :: Boosts -> Bool
boostsHaveNegative bs = any (< 0) [bsAtk bs, bsDef bs, bsSpa bs, bsSpd bs, bsSpe bs, bsAccuracy bs, bsEvasion bs]

-- | slice 10e. Every negative stage set to 0 (White Herb's @onUse@ and its Fling effect: `pokemon.setBoost(boosts)` with 0 for each negative stat).
clearNegativeBoosts :: Boosts -> Boosts
clearNegativeBoosts bs = bs {bsAtk = max 0 (bsAtk bs), bsDef = max 0 (bsDef bs), bsSpa = max 0 (bsSpa bs), bsSpd = max 0 (bsSpd bs), bsSpe = max 0 (bsSpe bs), bsAccuracy = max 0 (bsAccuracy bs), bsEvasion = max 0 (bsEvasion bs)}

-- | @pokemon.useItem(source, sourceEffect)@ (pokemon.ts 1833-1871) as far as the supported items reach. A fainted or
-- inactive Pokemon, or one with no item, cannot; nor one an item tells to eat a different item than it holds.
-- @runEvent('UseItem')@ (Eject Pack's @onUseItem@) can refuse it. Then the item's @boosts@ go through @battle.boost@ (source the
-- Pokemon, effect the item), @singleEvent('Use')@ runs (Eject Pack), the item and its state are cleared, and
-- @runEvent('AfterUseItem')@ runs (Unburden). Returns whether the item was used.
-- It sets @usedItemThisTurn@ (pokemon.ts 1866; slice 9 base: 'monUsedItemThisTurn') when the item goes.
-- Gems work at 0 HP (the Normal Gem of an Explosion's user, below); @usedItemThisBattle@ is not in the state: no handler reads it. @red card@'s log differs. @lastItem@ is set
-- here (slice 9h: Recycle reads it).
useItem :: MonadEngine m => Dex -> Actor -> Maybe EffectKey -> Eng m Bool
useItem dx a = useItemFrom dx a Nothing

-- | 'useItem' with the @source@ Pokemon Showdown's @useItem(source)@ was given (Red Card's `[of]`, pokemon.ts 1847: the attacker the card sent away).
useItemFrom :: MonadEngine m => Dex -> Actor -> Maybe Actor -> Maybe EffectKey -> Eng m Bool
useItemFrom dx a msrc sourceEffect = do
  b <- get
  let m = monOf b a
      itemKey = EffectKey EffItem (monItem m)
  -- pokemon.ts 1834: `(!this.hp && !this.getItem().isGem) || !this.isActive` (slice 10e: Normal Gem is the one gem; the user of an Explosion has no HP left by the hit)
  if (monHp m <= 0 && (monItem m) /= dxItNormalgem dx) || not (monActive m) || monItem m == noItem
    then pure False
    else case sourceEffect of
      -- `sourceEffect?.effectType === 'Item' && this.item !== sourceEffect.id && source === this`: the source is the event's
      -- target, the Pokemon itself, in every supported caller
      Just (EffectKey EffItem i) | i /= monItem m -> pure False
      _ -> do
        ok <- relayTruthy <$> runEvent dx EvUseItem a Nothing Nothing (RText (itemId dx (monItem m)))
        if not ok
          then pure False
          else do
            -- pokemon.ts 1845-1856: `-enditem`, the Pokemon and the item; Red Card adds `[of]` the source; a gem says `[from] gem` and `[move]` the move in use
            emit (MEndItem (identOf b a) (monItem m)
              ( [TOf (identOf b src) | itemId dx (monItem m) == "redcard", Just src <- [msrc]]
              ++ (if monItem m == dxItNormalgem dx then TFrom (Bare (ECond CGem)) : [TMove (muMove mu) | Just mu <- [bActiveMove b]] else []) ))
            -- `if (item.boosts) this.battle.boost(item.boosts, this, source, item)`
            let boosts = maybe [] cnItemBoosts (effectOf dx itemKey)
            -- (the event's target is the source Pokemon; no supported AfterBoost listener reads it, and the active move matters only
            -- when it is Parting Shot, which never runs while an item is used)
            unless (null boosts) (void (boostMon dx (Just a) Nothing (Just itemKey) a boosts))
            -- singleEvent('Use', item, itemState, this, source, sourceEffect) (Eject Pack's onUse sets the switch flag), then the item and its
            -- state go. Its result is not read
            void (singleEventFx dx EvUse itemKey (OwnMon a) Nothing Nothing sourceEffect RNone)
            -- pokemon.ts 1864-1866: `this.item = ''; clearEffectState(this.itemState); this.usedItemThisTurn = true`, before AfterUseItem
            -- (slice 9h: `this.lastItem = this.item` first, pokemon.ts 1863)
            modify' (modifyMon a (modTurn (\t -> t {mtUsedItemThisTurn = True, mtLastItem = monItem m}) . \x -> refreshMonHeard dx x {monItem = noItem, monItemState = noEffectState}))
            void (runEvent dx EvAfterUseItem a Nothing Nothing (RText (itemId dx (monItem m))))
            pure True

-- | @battle.singleEvent('TakeItem', item, owner.itemState, target, source, move, item)@ (Knock Off's @BasePower@, Trick,
-- Switcheroo, Thief): the item's own @onTakeItem@ and no other effect's. Its @target@ argument is the Pokemon the handler
-- reads as @source@ (Booster Energy asks whether it is a Paradox). The item is not gated by @ignoringItem@ for @TakeItem@
-- (battle.ts 614). True when the item has no handler.
itemTakeEvent :: MonadEngine m => Dex -> Actor -> Actor -> Actor -> Int -> Maybe MoveData -> Eng m Bool
itemTakeEvent dx owner target source ix mv =
  case effectOf dx key >>= \cn -> condSpec cn POwn EvTakeItem >>= hsBody of
    Nothing -> pure True
    Just body -> relayTruthy <$> singleBody dx EvTakeItem body key (OwnMon owner) target (Just source) mv (RText (itemId dx ix))
  where
    key = EffectKey EffItem ix

-- | @pokemon.getItem().isChoice@ (slice 7e): the holder's item is one of the three Choice items of the whitelist. It reads the item itself, not `hasItem`: an ignored item
-- (Klutz, Magic Room, Embargo; slice 10g) is still the one the holder has, which choicelock's own handlers ask about with `pokemon.ignoringItem()` where it matters.
isChoiceItem :: Dex -> Battle -> Mon -> Bool
isChoiceItem dx _ m = monItem m >= 0 && (monItem m == dxItChoiceband dx || monItem m == dxItChoicescarf dx || monItem m == dxItChoicespecs dx)

-- | What @pokemon.takeItem(source)@ returned (pokemon.ts 1873): @undefined@ with no item, @false@ when a handler refused,
-- else the item.
data TakeResult = TookNone | TookRefused | Took !Int
  deriving (Eq, Show)

-- | @pokemon.takeItem(source)@ (pokemon.ts 1873-1888). With no item it returns at once. Otherwise
-- @runEvent('TakeItem', pokemon, source, null, item)@ runs every effect's @onTakeItem@ (Booster Energy refuses a Paradox
-- holder; Unburden adds its volatile, before or after the refusal); a falsy result is @false@. Else the item goes and its
-- state is cleared (@clearEffectState@: no keys, @effectOrder@ 0), the item's @End@ runs with that cleared state, and
-- @AfterTakeItem@ runs. A missing @source@ is the Pokemon itself (Knock Off's takeItem()).
-- @gen === 4@'s @itemKnockedOff@ check is not reached in gen 9; @lastItem@ is not set by takeItem (only @useItem@ and
-- @eatItem@ set it). It clears @pendingStaleness@ (1882: the Endless Battle Clause's bookkeeping, 'monPendingStaleness').
-- @AfterTakeItem@ has no handler in data/*.ts, so it is not run (a run with no handlers draws nothing).
takeItem :: MonadEngine m => Dex -> Actor -> Maybe Actor -> Eng m TakeResult
takeItem dx a msource = do
  m <- gets (`monOf` a)
  let ix = monItem m
  if ix == noItem
    then pure TookNone
    else do
      ok <- relayTruthy <$> runEvent dx EvTakeItem a (Just (fromMaybe a msource)) Nothing (RText (itemId dx ix))
      if not ok
        then pure TookRefused
        else do
          -- pokemon.ts 1880-1882: `this.item = ''; clearEffectState; this.pendingStaleness = undefined` (slice 9 base)
          modify' (modifyMon a (modTurn (\t -> t {mtPendingStaleness = StaleNone}) . \x -> refreshMonHeard dx x {monItem = noItem, monItemState = noEffectState}))
          void (singleEvent dx EvEnd (EffectKey EffItem ix) (OwnMon a) Nothing Nothing RNone)
          pure (Took ix)

-- | @target.item = yourItem.id@: a plain assignment that puts an item back after a failed Trick or Thief. The item's state
-- stays as @takeItem@ left it (cleared).
restoreItem :: Monad m => Dex -> Actor -> TakeResult -> Eng m ()
restoreItem dx a r = case r of
  Took ix -> modify' (modifyMon a (\x -> refreshMonHeard dx x {monItem = ix}))
  _ -> pure ()

-- | @pokemon.getLockedMove()@ (pokemon.ts 965-968): @priorityEvent('LockMove', this)@, with @true@ (no handler) read as no lock. A handler returns
-- the id of the move the Pokemon is locked into (@lockedmove@, @twoturnmove@) or @recharge@ (@mustrecharge@). Run where Showdown asks: when the
-- request is made ('Engine.Turn.endTurn': @getMoveRequestData@), when a move choice is queued (side.ts 683, @chooseMove@) and when @runMove@
-- deducts PP (battle-actions.ts 338). @SemiLockMove@ (@getSemiLockedMove@) has no Gen 9 listener, so it is not run.
-- 'EvLockMove' is a priority event: the first handler that returns a value ends it ('Engine.Event.eventFastExit'), and its handlers sort with
-- @compareRedirectOrder@ ('Engine.Event.eventSort'). There is no listener in the base.
getLockedMove :: MonadEngine m => Dex -> Actor -> Eng m (Maybe T.Text)
getLockedMove dx a = do
  m <- gets (`monOf` a)
  -- exact without the event: only the volatiles of 'lockVolatiles' have a LockMove handler (a property checks the dex), and the event draws
  -- nothing, so a Pokemon that holds none gets `true` (no lock)
  if not (SV.any (\(Volatile i _) -> i `elem` locks) (monVolatiles m))
    then pure Nothing
    else do
      r <- runEvent dx EvLockMove a Nothing Nothing RNone
      pure (case r of RText t -> Just t; _ -> Nothing)
  where
    locks = map fromEnum lockVolatiles

-- | slice 10b. The orbs' and crystals' species (by the item id) and the two types each boosts (items.ts 75-110, 2672-2707, 3614-3649).
originItems :: [(T.Text, (T.Text, T.Text, T.Text))]
originItems =
  [ ("adamantorb", ("Dialga", "Steel", "Dragon")), ("adamantcrystal", ("Dialga", "Steel", "Dragon"))
  , ("lustrousorb", ("Palkia", "Water", "Dragon")), ("lustrousglobe", ("Palkia", "Water", "Dragon"))
  , ("griseousorb", ("Giratina", "Ghost", "Dragon")), ("griseouscore", ("Giratina", "Ghost", "Dragon")) ]

-- | slice 10b. The items whose @onTakeItem@ refuses a holder or taker of one species (`baseSpecies.num === N`): the crystals, the globe and the core, and the Rusted
-- Sword (Zacian 888) and Shield (Zamazenta 889).
takeItemSpecies :: [(T.Text, T.Text)]
takeItemSpecies =
  [ ("adamantcrystal", "Dialga"), ("lustrousglobe", "Palkia"), ("griseouscore", "Giratina"), ("rustedsword", "Zacian"), ("rustedshield", "Zamazenta") ]

-- | slice 10 base. @singleEvent('BattleStart', conditions.getByID(pokemon.species.id), pokemon.speciesState, pokemon)@ (battle.ts 2733) for one Pokemon at the @start@
-- action ('Engine.Turn.startAction'). The species conditions of conditions.json (@zacian@, @zamazenta@, @arceus@, @silvally@) are not effects the engine holds (a Pokemon's
-- forme is decided by 'Engine.Dex.spBattleOnly' and the set), and no @onBattleStart@ has a body: the call site is here for 10b's Rusted Sword and Rusted Shield.
battleStartSpecies :: MonadEngine m => Dex -> Actor -> Eng m ()
battleStartSpecies dx a = do
  m <- gets (`monOf` a)
  -- the condition is looked up by the id of the Pokemon's current species: the base formes, not the crowned ones (which have none). `pokemon.item` is the raw item.
  case (spId (speciesData dx (monSpecies m)), if monItem m == noItem then "" else itemId dx (monItem m)) of
    -- The crowned forme's ability (Intrepid Sword, Dauntless Shield) sets its Start with the Pokemon out of play, where Showdown's singleEvent skips an
    -- ability that is ignored; the boost of each is 10i's, and the set of slice 10z has both crowned formes (the `zacian` kind). The ability change below goes through
    -- setAbility as the forme change does.
    ("zacian", "rustedsword") -> crown "zaciancrowned" "behemothblade"
    ("zamazenta", "rustedshield") -> crown "zamazentacrowned" "behemothbash"
    _ -> pure ()
  where
    -- conditions.ts 886-912 and 916-940: `pokemon.setSpecies(rawSpecies)` (stats, types and weight of the crowned forme from the set), `pokemon.baseSpecies = rawSpecies`,
    -- `setAbility(species.abilities['0'], null, null, true)` and `baseAbility = ability`, then, when `baseMoves` has Iron Head, its base slot becomes the signature move with
    -- the PP of `calculatePP(move, ppUps[index])` (3 PP Ups, as the constructor gave the slot) and `moveSlots = baseMoveSlots.slice()`. No updateMaxHp (the crowned formes' HP
    -- is the base formes') and no forme-change special cases: this is no `formeChange`.
    crown newSp moveName = forM_ (M.lookup newSp (dxSpeciesIx dx)) $ \ns -> do
      b0 <- get
      let fmt = bFormat b0
          spread = setSpreadOf b0 a
          nsp = speciesData dx ns
      modify' (modifyMon a (\x -> (setSpeciesMon fmt dx spread ns x) {monBaseSpecies = ns}))
      forM_ (M.lookup (spAbility0 nsp) (dxAbilityIx dx)) $ \ab -> do
        void (setAbility dx a ab Nothing Nothing True False)
        modify' (modifyMon a (\x -> x {monBaseAbility = ab}))
      let ironHead = knownId (dxMvIronhead dx)
      forM_ (M.lookup moveName (dxMoveIx dx)) $ \mix -> modify' $ modifyMon a $ \x ->
        let md = moveData dx mix
            pp = if mvNoPPBoosts md then mvPP md else mvPP md * 8 `quot` 5
            swap ms = if Just (msMove ms) == ironHead then MoveSlot mix pp pp False False else ms
         in x {monMoves = SV.fromList (swapFirst swap (SV.toList (monMoves x)))}
    -- only the first slot of Iron Head (`baseMoves.indexOf('ironhead')`)
    swapFirst f xs = case break (\ms -> f ms /= ms) xs of
      (pre, ms : post) -> pre ++ f ms : post
      _ -> xs

-- | @battle.checkMoveMakesContact(move, attacker, defender)@ (battle.ts 1303-1312): the move has the @contact@ flag and the attacker does not hold Protective Pads (@hasItem@,
-- so not while the item is ignored). Showdown logs the pads' activation for some callers (@announcePads@): no state. Every contact reaction that Showdown
-- asks this function goes through here (Rocky Helmet, Rough Skin, Gooey, Static, Flame Body, Cute Charm, Sticky Barb, the protect family); a handler that reads
-- @move.flags['contact']@ directly (Pickpocket, Tough Claws) does not.
checkMoveMakesContact :: Dex -> Battle -> MoveData -> Actor -> Bool
checkMoveMakesContact dx b mv attacker = mrContact (mvRule mv) && not (hasItemNamed dx b (dxItProtectivepads dx) (monOf b attacker))

-- | @pokemon.tryTrap(isHidden = false)@ (pokemon.ts 1629-1634), for the @TrapPokemon@ handlers of 9c. @runTrappingImmunity@ (2291-2297): a Ghost
-- type cannot be trapped (gen >= 6), and it fails. Returns whether the Pokemon was trapped (true when it already was).
tryTrap :: Monad m => Dex -> Actor -> Eng m Bool
tryTrap = tryTrapWith False

-- | @pokemon.tryTrap(isHidden)@ (pokemon.ts 1629-1634): `if (this.trapped && isHidden) return true; this.trapped = isHidden ? 'hidden' : true`. 'monTrapped' is the
-- truthiness of @trapped@ and 'reqTrapHidden' says it is @'hidden'@ (view slice: the request shows only a @trapped === true@, side.ts / pokemon.ts 1149-1153); a hidden call on
-- a Pokemon that is already trapped changes nothing, and a visible one makes it visibly trapped.
tryTrapWith :: Monad m => Bool -> Dex -> Actor -> Eng m Bool
tryTrapWith hidden dx a = do
  m <- gets (`monOf` a)
  if hasTypeId dx (dxTyGhost dx) m
    then pure False
    else do
      unless (hidden && monTrapped m) (modify' (modifyMon a (setTrapState True (\r -> if hidden then r .|. reqTrapHidden else r .&. complement reqTrapHidden))))
      pure True

-- | The condition under which one of the three trapping abilities' @onFoeMaybeTrapPokemon@ sets @pokemon.maybeTrapped@ for the victim, once the adjacency test has passed (abilities.ts
-- 4163-4174, 202-209, 2522-2528; the foe is alive in singles, so adjacency is the victim's own @fainted@ test, made by the caller): Shadow Tag when the victim does not have Shadow Tag,
-- Arena Trap when `pokemon.isGrounded(!pokemon.knownType)` (the Flying immunity ignored while the type is unknown), Magnet Pull when the type is unknown or Steel. Any other ability: no.
maybeTrapGuard :: Dex -> Battle -> Int -> Actor -> Bool
maybeTrapGuard dx b ability victim
  | monFainted vm = False
  | ability == dxAbShadowtag dx = not (hasAbility dx b victim (dxAbShadowtag dx))
  | ability == dxAbArenatrap dx = isGroundedWith unknown dx b victim
  | ability == dxAbMagnetpull dx = unknown || hasTypeId dx (dxTySteel dx) vm
  | otherwise = False
  where
    vm = monOf b victim
    unknown = monTypeUnknown vm

-- | The loop of @endTurn@ over the foes' possible abilities (battle.ts 1751-1773): for each foe in play, the abilities of its /displayed/ species (`(source.illusion || source).species`,
-- so an Illusion shows the mask's), but not those the format bans (`ruleTable.has('-ability:...')`: gen9ou bans Arena Trap and Shadow Tag, config/formats.ts 77) and not the hidden slot of an
-- @unreleasedHidden@ species (no gen9 species is), run @singleEvent('FoeMaybeTrapPokemon', ability, {}, pokemon, source)@, which stops at once while the victim's own ability is ignored
-- (battle.ts 619, a Pokemon that is not active included). The foe's actual ability is not consulted: the loop's `if (abilityName === source.ability) continue;` (battle.ts 1756)
-- compares a display name (@Magnet Pull@) with an id (@magnetpull@) and never fires, so even the foe's own ability is run again here, as the species list gives it. (A
-- skip of the actual ability would break a Shed Shell holder against a real Magnet Pull: the event's @maybeTrapped@ is cleared by Shed Shell's later handler and only this
-- loop, which runs after it, sets it again.) The loop reads the species list only, which is why it is part of what the request tells a player. Returns whether the victim
-- got @maybeTrapped@ from it. 'Engine.Request.requestView' ORs it with the bit the event left, at the request.
speciesMaybeTrap :: Dex -> Battle -> Actor -> Bool
speciesMaybeTrap dx b victim@(Actor p _)
  | not (sHasActive foeSide) || monFainted f = False
  -- (the species lists the three trappers' holders only: for every other foe this is one test)
  | otherwise = case spTrapAbilities (speciesData dx shown) of
      [] -> False
      traps -> not (ignoringAbility dx b victim) && any (\ab -> ab /= dxAbArenatrap dx && ab /= dxAbShadowtag dx && maybeTrapGuard dx b ab victim) traps
  where
    foeSide = sideOf (other p) b
    f = activeMon (other p) b
    ill = monIllusion f
    shown = if ill >= 0 then maybe (monSpecies f) monSpecies (sMons foeSide SV.!? ill) else monSpecies f

-- | @pokemon.setItem(item)@ (pokemon.ts 1890-1913) with no source or effect: false for a Pokemon with no HP or not in play.
-- The item and a fresh state (@initEffectState({ id, target })@: the next @effectOrder@ for a real item, since the target is
-- active, 0 for the empty item) are put in place, the old item's @End@ runs if there was one, then the new item's @Start@
-- (Booster Energy, the seeds).
-- It sets @pendingStaleness@ (pokemon.ts 1894-1900; slice 9 base): `RESTORATIVE_BERRIES.has('leppaberry')` is always true, so it is @'external'@
-- when @effect.id@ is trick or switcheroo and a @source@ that is not an ally of the Pokemon was given, else @'internal'@. No caller passes a source
-- (Trick and Switcheroo call `target.setItem(myItem)` bare, data/moves.ts 18681, 19902), so it is always @'internal'@ here: a caller that does
-- must pass it on.
-- The @Start@ event's source and effect are only read by handlers that use them (no item's @onStart@ does).
setItem :: MonadEngine m => Dex -> Actor -> Int -> Eng m Bool
setItem dx a ix = do
  m <- gets (`monOf` a)
  if monHp m <= 0 || not (monActive m)
    then pure False
    else do
      order <- if ix == noItem then pure 0 else stateOrderFor a
      modify' (modifyMon a (modTurn (\t -> t {mtPendingStaleness = StaleInternal}) . \x -> refreshMonHeard dx x {monItem = ix, monItemState = noEffectState {esOrder = order}}))
      when (monItem m /= noItem) (void (singleEvent dx EvEnd (EffectKey EffItem (monItem m)) (OwnMon a) Nothing Nothing RNone))
      when (ix /= noItem) (void (singleEvent dx EvStart (EffectKey EffItem ix) (OwnMon a) Nothing Nothing RNone))
      pure True

-- | slice 9c. @pokemon.setAbility(ability, source, sourceEffect, isFromFormeChange, isTransform)@ (pokemon.ts 1930-1976): the one function that changes a Pokemon's ability
-- in play (Worry Seed, and Skill Swap through its own steps). False without HP, when the new or the old ability has @cantsuppress@ (unless the change is
-- a forme change's), or when @runEvent('SetAbility', pokemon, source, sourceEffect, ability)@ returns a falsy value (unless a forme change or a transform;
-- Ability Shield, the only listener, is not supported). Else the old ability's @End@ (@singleEvent('End', oldAbility, this.abilityState, this, source)@), the new
-- ability and a fresh state (the next @effectOrder@: the Pokemon is active), and the new ability's @Start@ (not for a transform that keeps the ability). True is
-- the old ability's id, which is never empty. @baseAbility@ is not touched: a switch-out or a faint puts the old ability back ('clearVolatile').
-- The log lines are not modelled.
setAbility :: MonadEngine m => Dex -> Actor -> Int -> Maybe Actor -> Maybe EffectKey -> Bool -> Bool -> Eng m Bool
setAbility dx a newIx msource meff isFromFormeChange isTransform = (== Succeeded) <$> setAbilityR dx a newIx msource meff isFromFormeChange isTransform

-- | 'setAbility' that tells a `false` result from a `null` one (Ability Shield's @onSetAbility@ returns `null` after its `-block`).
setAbilityR :: MonadEngine m => Dex -> Actor -> Int -> Maybe Actor -> Maybe EffectKey -> Bool -> Bool -> Eng m Attempt
setAbilityR dx a newIx msource meff isFromFormeChange isTransform = do
  m <- gets (`monOf` a)
  let old = monAbility m
      cantsuppress i = maybe False cnCantSuppress (dxAbilities dx V.!? i)
  if monHp m <= 0 || (not isFromFormeChange && (cantsuppress newIx || cantsuppress old))
    then pure FailedFalse
    else do
      rel <- if not isFromFormeChange && not isTransform
        then runEventEff dx meff EvSetAbility a msource Nothing (RText (abilityId dx newIx))
        else pure (RBool True)
      if not (relayTruthy rel)
        then pure (if rel == RNull then FailedNull else FailedFalse)
        else do
          void (singleEventFx dx EvEnd (EffectKey EffAbility old) (OwnMon a) msource Nothing meff RNone)
          order <- stateOrderFor a
          modify' (modifyMon a (\x -> refreshMonHeard dx x {monAbility = newIx, monAbilityState = noEffectState {esOrder = order}}))
          -- pokemon.ts 1948-1953: Mummy and Lingering Aroma say `-activate`, the source, the effect's name, this Pokemon and `[ability]` the old ability (the other effects say `-ability`)
          when (not isFromFormeChange && not isTransform) $ case (meff, msource) of
            (Just (EffectKey EffAbility ai), Just src) | abilityId dx ai `elem` ["mummy", "lingeringaroma"] ->
              emitB (\bF -> MActivate (Just (identOf bF src)) [Full (EAbility ai), Poke (identOf bF a)] [TAbility old])
            -- (1954-1959: any other effect, `-ability`, this Pokemon, the new ability, the old, `[from]` the effect's full name and `[of]` the source when there is one)
            (Just ek, _) -> emitB (\bF -> MAbility (identOf bF a) [abilityBare dx newIx, abilityBare dx old]
              (maybeToList (TFrom <$> causeFull bF ek) ++ [TOf (identOf bF src) | Just src <- [msource]]))
            _ -> pure ()
          when (not isTransform || old /= newIx) (void (singleEventFx dx EvStart (EffectKey EffAbility newIx) (OwnMon a) msource Nothing meff RNone))
          pure Succeeded

-- | slice 9c. @battle.skillSwap(source, target)@ (battle.ts 1325-1359): false when either has fainted or an ability with @failskillswap@; `runEvent('SetAbility', target, source,
-- skillswap, sourceAbility)` then `runEvent('SetAbility', source, source, skillswap, targetAbility)` (a falsy result fails it; the effect is the @skillswap@ condition,
-- which no handler reads); then both @End@ events, the two abilities exchanged with fresh states (the user's first), `source.volatileStaleness` cleared and, against a foe,
-- `target.volatileStaleness = 'external'` (the Endless Battle Clause), and the @Start@ events (the ability the user had, on the target; then the target's, on the user).
skillSwap :: MonadEngine m => Dex -> Actor -> Actor -> Eng m Bool
skillSwap dx source target = (== Succeeded) <$> skillSwapR dx source target

-- | 'skillSwap' that tells a `false` result from a `null` one (a @SetAbility@ handler's: Ability Shield).
skillSwapR :: MonadEngine m => Dex -> Actor -> Actor -> Eng m Attempt
skillSwapR dx source target = do
  b <- get
  let sm = monOf b source
      tm = monOf b target
      sa = monAbility sm
      ta = monAbility tm
      fails i = maybe False cnFailSkillSwap (dxAbilities dx V.!? i)
  if monFainted sm || monFainted tm || fails sa || fails ta
    then pure FailedFalse
    else do
      relTarget <- runEvent dx EvSetAbility target (Just source) Nothing (RText (abilityId dx sa))
      relSource <- if relayTruthy relTarget then runEvent dx EvSetAbility source (Just source) Nothing (RText (abilityId dx ta)) else pure relTarget
      if not (relayTruthy relTarget && relayTruthy relSource)
        then pure (if relTarget == RNull || (relayTruthy relTarget && relSource == RNull) then FailedNull else FailedFalse)
        else do
          -- (battle.ts 1345: `-activate`, the user, `Skill Swap`, the target's ability and the user's (bare names), `[of]` the target; the allies' form says no abilities)
          emitB (\bF -> MActivate (Just (identOf bF source)) [effNamed dx "Skill Swap", effNamed dx (abilityName dx ta), effNamed dx (abilityName dx sa)] [TOf (identOf bF target)])
          void (singleEvent dx EvEnd (EffectKey EffAbility sa) (OwnMon source) Nothing Nothing RNone)
          void (singleEvent dx EvEnd (EffectKey EffAbility ta) (OwnMon target) Nothing Nothing RNone)
          so <- stateOrderFor source
          modify' (modifyMon source (\x -> refreshMonHeard dx x {monAbility = ta, monAbilityState = noEffectState {esOrder = so}}))
          to <- stateOrderFor target
          modify' (modifyMon target (\x -> refreshMonHeard dx x {monAbility = sa, monAbilityState = noEffectState {esOrder = to}}))
          modify' (modifyMon source (modTurn (\t -> t {mtVolatileStaleness = False})))
          when (playerOf source /= playerOf target) (modify' (modifyMon target (modTurn (\t -> t {mtVolatileStaleness = True}))))
          void (singleEvent dx EvStart (EffectKey EffAbility sa) (OwnMon target) Nothing Nothing RNone)
          void (singleEvent dx EvStart (EffectKey EffAbility ta) (OwnMon source) Nothing Nothing RNone)
          pure Succeeded

-- | @field.suppressingWeather()@ (field.ts 106-115): a Pokemon in play, not fainted, whose ability counts (@!pokemon.ignoringAbility()@) and has @suppressWeather@ (Air
-- Lock, Cloud Nine), and whose ability is not ending (@abilityState.ending@: 'esA' of the ability state is 1, set while the ability's @End@ runs). The gates of
-- @singleEvent@ (battle.ts 624-627) and @runEvent@ (897-900) and 'effectiveWeather' read it. Slice 10 base: real (it was the constant false until an ability had the flag).
suppressingWeather :: Dex -> Battle -> Bool
suppressingWeather dx b = any holder [P1, P2]
  where
    holder p =
      let s = sideOf p b
          m = monOf b (activeActor p b)
       in sHasActive s && not (monFainted m) && not (ignoringAbility dx b (activeActor p b))
            && maybe False cnSuppressWeather (dxAbilities dx V.!? monAbility m) && esA (monAbilityState m) /= 1

-- | @field.effectiveWeather()@: the weather, unless it is suppressed. 'Nothing' is @''@.
effectiveWeather :: Dex -> Battle -> Maybe Int
effectiveWeather dx b
  | fWeather (bField b) == noCond = Nothing
  | suppressingWeather dx b = Nothing
  | otherwise = Just (fWeather (bField b))

-- | @pokemon.effectiveWeather()@ (pokemon.ts 2212-2228): the field's, except that a Pokemon holding Utility Umbrella (not ignored: @hasItem@) ignores sun and rain
-- (@sunnyday@, @raindance@, @desolateland@, @primordialsea@). A site that Showdown reads as @field.effectiveWeather()@ or @field.isWeather()@ calls 'effectiveWeather'.
-- LATENT, unreachable in singles: the Mega Sol clause (2215-2218) is not modelled: Mega Sol is isNonstandard Future.
effectiveWeatherOf :: Dex -> Battle -> Actor -> Maybe Int
effectiveWeatherOf dx b a = case effectiveWeather dx b of
  Just w | monItem m == dxUmbrella dx, w `elem` dxUmbrellaWeathers dx, hasItemNamed dx b (dxItUtilityumbrella dx) m -> Nothing
  r -> r
  where
    m = monOf b a

-- | @field.setWeather(status, source, sourceEffect)@ (field.ts 39-100) by a source Pokemon, from an ability (@isAbility@)
-- or a move. The same weather already in place fails (gen > 5 for an ability, gen > 2 otherwise). @SetWeather@ runs on
-- the source (no handler) and a falsy result fails. The state is created with no target (so no @effectOrder@: field.ts
-- 70) and the duration of the condition, then the @durationCallback@ (the rock); @FieldStart@ runs and a falsy result
-- restores the previous weather. @eachEvent('WeatherChange')@ follows (no handler yet, but it sorts).
setWeather :: MonadEngine m => Dex -> Int -> Actor -> Bool -> Eng m Bool
setWeather dx ci source isAbility = do
  b <- get
  let f = bField b
      key = EffectKey EffWeather ci
  -- `if (this.weather === status.id)`: an Ability source returns false when `gen > 5 || duration === 0`, any other source
  -- when `gen > 2 || status.id === 'sandstorm'`; the format is gen 9
  let gen = 9 :: Int
      sameRefused = if isAbility then gen > 5 else gen > 2
  if fWeather f == ci && sameRefused
    then pure False
    else do
      r <- runEvent dx EvSetWeather source (Just source) Nothing RNone
      if not (relayTruthy r)
        then pure False
        else do
          modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fWeather = ci, fWeatherState = noEffectState {esDuration = maybe 0 cnDuration (effectOf dx key)}}})
          setDurationFromCallback dx key OwnField source
          -- (`effect?.effectType === 'Ability'` in onFieldStart: the source effect, `this.effect` of the ability's handler, is the source's ability)
          started <- singleEventFx dx EvStart key OwnField (Just source) Nothing (if isAbility then Just (EffectKey EffAbility (monAbility (monOf b source))) else Nothing) RNone
          if relayTruthy started
            then eachEvent dx EvWeatherChange >> pure True
            else do
              modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fWeather = fWeather f, fWeatherState = fWeatherState f}})
              pure False

-- | @battle.initEffectState@ for a state with an id whose target is a Pokemon (battle.ts 3381-3392): the next
-- @effectOrder@ when the Pokemon is active, else 0 and no increment.
stateOrderFor :: Monad m => Actor -> Eng m Int
stateOrderFor a = do
  b <- get
  if monActive (monOf b a)
    then do
      let (o, b') = takeEffectOrder b
      modify' (const b')
      pure o
    else pure 0

-- | @side.addSideCondition@ (side.ts 420-445) of a field-condition id by a source Pokemon. A condition the side
-- already has restarts through its @onSideRestart@ (no handler: the move fails); otherwise its state is created
-- (@initEffectState@ with the side as target, so the counter advances) with the condition's duration, and
-- @SideStart@ runs; a falsy result deletes it again.
-- slice 10 base: @runEvent('SideConditionStart', side, source, status)@ (side.ts 443) runs once the condition is in place ('runEventSide').
addSideCondition :: MonadEngine m => Dex -> Player -> Int -> Actor -> Eng m Bool
addSideCondition dx p ci source = do
  b <- get
  let key = EffectKey EffSideCond ci
      owner = OwnSide p
  case ownerState b owner key of
    Just _ -> case effectOf dx key >>= \cn -> condSpec cn PSide EvRestart >>= hsBody of
      Nothing -> pure False -- `if (!status.onSideRestart) return false`
      Just body -> relayTruthy <$> singleBody dx EvRestart body key owner (activeActor p b) (Just source) Nothing RNone
    Nothing -> do
      let (order, b') = takeEffectOrder b
          duration = maybe 0 cnDuration (effectOf dx key)
      modify' (const (modifySide p (\s -> refreshSideConds dx s {sConds = SV.snoc (sConds s) (CondEntry ci noEffectState {esOrder = order, esDuration = duration})}) b'))
      -- this.sideConditions[status.id].duration = status.durationCallback.call(this.battle, this.active[0], source, sourceEffect)
      setDurationFromCallback dx key owner source
      r <- singleEvent dx EvStart key owner (Just source) Nothing RNone
      if relayTruthy r
        then do
          -- side.ts 443: `this.battle.runEvent('SideConditionStart', this, source, status)` (slice 10 base: Wind Rider, Wind Power)
          void (runEventSide dx (Just key) EvSideConditionStart p (Just source) RNone)
          pure True
        else do
          modify' (modifySide p (\s -> refreshSideConds dx s {sConds = SV.filter (\(CondEntry j _) -> j /= ci) (sConds s)}))
          pure False

-- | @side.removeSideCondition@ (side.ts 458-464): a condition the side has ends (@singleEvent('SideEnd')@, with the side's
-- state) and goes. Returns whether the side had it.
removeSideCondition :: MonadEngine m => Dex -> Player -> Int -> Eng m Bool
removeSideCondition dx p ci = do
  b <- get
  let key = EffectKey EffSideCond ci
  case ownerState b (OwnSide p) key of
    Nothing -> pure False -- `if (!this.sideConditions[status.id]) return false`
    Just _ -> do
      void (singleEvent dx EvEnd key (OwnSide p) Nothing Nothing RNone)
      modify' (modifySide p (\s -> refreshSideConds dx s {sConds = SV.filter (\(CondEntry j _) -> j /= ci) (sConds s)}))
      pure True

-- | 'removeSideCondition' of the condition with this key (@removeSideCondition('spikes')@); a key the engine has no
-- condition for is never in place.
removeNamedSide :: MonadEngine m => Dex -> Player -> T.Text -> Eng m Bool
removeNamedSide dx p name = or <$> mapM (removeSideCondition dx p) (fieldIds dx [name])

-- | 'removeNamedSide' of a hazard (or any condition) that the mover then tells with a @-sideend@ line (Defog, Rapid Spin, Mortal Spin, Tidy Up: @this.add('-sideend', side,
-- this.dex.conditions.get(c).name, ...)@): the condition's name bare, then the tags the mover gives (@[from] move: Defog@, @[of] user@), added only when the side had it.
removeNamedSideTold :: MonadEngine m => Dex -> Player -> T.Text -> (Battle -> [Tag]) -> Eng m Bool
removeNamedSideTold dx p name tags = do
  removed <- removeNamedSide dx p name
  when removed (emitB (\b -> MSideEnd (Side' p) (case fieldIds dx [name] of ci : _ -> effNamed dx (fieldName dx ci); [] -> Literal LEmpty) (tags b)))
  pure removed

-- | The tags of a move that sweeps a side (@[from] move: Rapid Spin@, @[of] user@).
sweepTags :: Dex -> Actor -> MoveData -> Battle -> [Tag]
sweepTags _ user mv b = [TFrom (Full (EMove (mvIx mv))), TOf (identOf b user)]

-- | @side.addSlotCondition(target, status, source, sourceEffect)@ (side.ts 466-488) of a field-condition id on a side's slot 0 (singles) by a source Pokemon. A
-- condition the slot already has restarts through its @onRestart@ (Wish's and futuremove's return false: the move fails); otherwise its state is created
-- (@initEffectState@ with the side as target, so the counter advances) with the condition's duration (none), @durationCallback@ (none) is skipped, and
-- @Start@ runs on the Pokemon in the slot (`this.active[target]`); a falsy result deletes it again. The state's @id@, @source@, @sourceSlot@ and
-- @isSlotCondition@ are implied (the condition's key, the side, and the side in singles); the keys a condition keeps are named at its native body.
addSlotCondition :: MonadEngine m => Dex -> Player -> Int -> Actor -> Eng m Bool
addSlotCondition dx p ci source = do
  b <- get
  let key = EffectKey EffSlotCond ci
      owner = OwnSlot p
  case ownerState b owner key of
    Just _ -> case effectOf dx key >>= \cn -> condSpec cn POwn EvRestart >>= hsBody of
      Nothing -> pure False -- `if (!status.onRestart) return false`
      Just body -> relayTruthy <$> singleBody dx EvRestart body key owner (activeActor p b) (Just source) Nothing RNone
    Nothing -> do
      let (order, b') = takeEffectOrder b
          duration = maybe 0 cnDuration (effectOf dx key)
      modify' (const (modifySide p (\s -> refreshSlotConds dx s {sSlotConds = SV.snoc (sSlotConds s) (CondEntry ci noEffectState {esOrder = order, esDuration = duration})}) b'))
      r <- singleEvent dx EvStart key owner (Just source) Nothing RNone
      if relayTruthy r
        then pure True
        else do
          modify' (modifySide p (\s -> refreshSlotConds dx s {sSlotConds = SV.filter (\(CondEntry j _) -> j /= ci) (sSlotConds s)}))
          pure False

-- | @side.removeSlotCondition(target, status)@ (side.ts 503-510): a condition the slot has ends (@singleEvent('End')@ on the Pokemon in the slot, with the
-- condition's state) and goes. Returns whether the slot had it.
removeSlotCondition :: MonadEngine m => Dex -> Player -> Int -> Eng m Bool
removeSlotCondition dx = removeSlotConditionWith Nothing dx

-- | 'removeSlotCondition' with the future move's hit, for @futuremove@'s @onEnd@ (see 'futureMoveEnd').
removeSlotConditionWith :: MonadEngine m => Maybe (FutureHit m) -> Dex -> Player -> Int -> Eng m Bool
removeSlotConditionWith futureHit dx p ci = do
  b <- get
  let key = EffectKey EffSlotCond ci
  case ownerState b (OwnSlot p) key of
    Nothing -> pure False -- `if (!this.slotConditions[target][status.id]) return false`
    Just st -> do
      case effectOf dx key >>= \cn -> condSpec cn POwn EvEnd >>= hsBody of
        -- ESCAPE HATCH: futuremove. The End of a future move is the delayed hit
        Just (BNative NFutureMoveEnd) -> forM_ futureHit (\hit -> futureMoveEnd hit dx p st)
        _ -> void (singleEvent dx EvEnd key (OwnSlot p) Nothing Nothing RNone)
      modify' (modifySide p (\s -> refreshSlotConds dx s {sSlotConds = SV.filter (\(CondEntry j _) -> j /= ci) (sSlotConds s)}))
      pure True

-- | ESCAPE HATCH: futuremove (slice 9e). @futuremove.onEnd(target)@ (data/conditions.ts 397-418), the delayed hit of Future Sight: @target@ is the Pokemon in the
-- slot. The stored move is Future Sight (the only future move on the whitelist: Doom Desire is Past; its id is not stored, which would take a third key) and
-- the stored source is the state's 'esB' (@playerIx * 8 + orig@). The hit does not happen when the Pokemon in the slot has fainted or is the source. The hit
-- move is a @new Move(data.moveData)@ of a plain object: the dex move with none of its callbacks ('bareEffect') and @ignoreImmunity: false@ (data/moves.ts 6416),
-- with Infiltrator's @infiltrates@ and Normalize's Normal type set from the source's current ability (gen >= 6). 'Engine.Turn' runs @trySpreadMoveHit@ for it
-- from the source, benched or fainted or not. Afterwards a source that is still in play and holds a Life Orb takes its recoil through the item's
-- @AfterMoveSecondarySelf@ alone (the event is run on the item directly; @move@ of its handler is the item, which is no Status move), the active move is cleared and
-- the win is checked.
-- Destiny Bond's @onFaint@ and Grudge's skip a @futuremove@ move (data/moves.ts 3505, 7906): a Pokemon that this hit knocks out takes the user with it in neither case
-- (the hit's damage cause is 'futureMoveCause'; found by the slice 9j set). Counter and Mirror Coat answer the last hit taken, which this one is (the user may be benched
-- or fainted). Air Balloon, Focus Sash and Disguise meet the hit as they meet any other. All of these are in the slice 9j set.
futureMoveEnd :: MonadEngine m => FutureHit m -> Dex -> Player -> EffectState -> Eng m ()
futureMoveEnd hit dx p st = do
  b <- get
  let target = activeActor p b
      tm = monOf b target
      -- (slice 10j: the state's 'esB' is the source's @playerIx * 8 + orig@, plus 16 for Doom Desire: `data.move` is the stored move's id, which the state holds no key for)
      sourceIx = esB st `rem` 16
      source = Actor (if sourceIx >= 8 then P2 else P1) (sourceIx `rem` 8)
  -- (conditions.ts 404-407: a target that fainted or is the user says the move did not hit, by hint)
  when (monFainted tm || target == source) $
    forM_ (knownId (if esB st >= 16 then dxMvDoomdesire dx else dxMvFuturesight dx)) $ \ix ->
      emit (MHint (VN.moveName dx ix <> " did not hit because the target is " <> (if monFainted tm then "fainted" else "the user") <> "."))
  unless (monFainted tm || target == source) $
    forM_ (knownId (if esB st >= 16 then dxMvDoomdesire dx else dxMvFuturesight dx)) $ \ix -> do
      let m0 = moveData dx ix
          normal = knownId (dxTyNormal dx)
          hitMove = m0
            { mvEffect = bareEffect (mvEffect m0)
            , mvRule = (mvRule m0) {mrIgnoreImmunity = False}
            , mvInfiltrates = hasAbility dx b source (dxAbInfiltrator dx)
            , mvType = if hasAbility dx b source (dxAbNormalize dx) then fromMaybe (mvType m0) normal else mvType m0
            }
      -- conditions.ts 409: `this.add('-end', target, 'move: ' + move.name)`, before the hit
      emit (MEnd (identOf b target) [Full (EMove ix)] [])
      hit source target hitMove
      b2 <- get
      let sm = monOf b2 source
      when (monActive sm && hasItemNamed dx b2 (dxItLifeorb dx) sm) $
        void (singleEvent dx EvAfterMoveSecondarySelf (EffectKey EffItem (monItem sm)) (OwnMon source) (Just target) (Just hitMove) RNone)
      modify' (\bb -> bb {bActiveMove = Nothing}) -- `this.activeMove = null`
      void (checkWin Nothing) -- `this.checkWin()`

-- | @futuresight.onTry(source, target)@ (data/moves.ts 6405-6422), run where @trySpreadMoveHit@ runs the move's Try event: @target.side.addSlotCondition(target,
-- 'futuremove')@ for the user (the event's target is the @source@ it defaults to), false when the slot has one already; then the user is stored in the new state
-- ('esB'). Returns whether it was added: the caller's move then ends with NOT_FAIL, a success that does nothing else.
futureSightTry :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
futureSightTry dx user (Actor tp _) mv = case knownIds [dxFcFuturemove dx] of
  ci : _ -> do
    added <- addSlotCondition dx tp ci user
    when added $ do
      let Actor up uo = user
      -- slice 10j. doomdesire.onTry (data/moves.ts 3852) is the same with `move: 'doomdesire'` and its own @moveData@ (Steel, 140): the state's 'esB' says which (see 'futureMoveEnd')
      modify' (\b -> maybe b (\st -> setOwnerState (OwnSlot tp) (EffectKey EffSlotCond ci) st {esB = playerIx up * 8 + uo + (if isMove mv (dxMvDoomdesire dx) then 16 else 0)} b) (ownerState b (OwnSlot tp) (EffectKey EffSlotCond ci)))
    -- futuresight.onTry (data/moves.ts 8062-8064): `if (!target.side.addSlotCondition(target, 'futuremove')) return false` (`-fail` and `[still]`, battle-actions.ts 660-664)
    -- (data/moves.ts 6425, 3878: `this.add('-start', source, 'move: Future Sight')`, Doom Desire's without the `move: `)
    when added $ do
      bF <- get
      emit (MStart' (identOf bF user) [if isMove mv (dxMvDoomdesire dx) then effText dx "Doom Desire" else effText dx "move: Future Sight"] [])
    unless added (emitB (\b -> MFail (identOf b user) [] []) >> attrLastMove [TStill])
    pure added
  [] -> pure False

-- | @field.removePseudoWeather@ (field.ts 223): a pseudo-weather the field has ends (@singleEvent('FieldEnd')@) and goes.
-- It removes by id, and does nothing when it is absent.
removePseudoWeather :: MonadEngine m => Dex -> EffectKey -> Eng m ()
removePseudoWeather dx key@(EffectKey _ i) = do
  b <- get
  case ownerState b OwnField key of
    Nothing -> pure ()
    Just _ -> do
      void (singleEvent dx EvEnd key OwnField Nothing Nothing RNone)
      modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fPseudo = SV.filter (\(CondEntry j _) -> j /= i) (fPseudo (bField bb))}})

-- | @field.setTerrain(status, source, sourceEffect)@ (field.ts 130-165) by a source Pokemon: the same terrain already in
-- place fails (any source); the state is created with no target (no @effectOrder@) and the condition's duration, then
-- the @durationCallback@ (Terrain Extender); @FieldStart@ runs and a falsy result restores the previous terrain.
-- @eachEvent('TerrainChange')@ follows (no handler until phase 3e, but it sorts). There is no @SetTerrain@ event.
setTerrain :: MonadEngine m => Dex -> Int -> Actor -> Eng m Bool
setTerrain dx ci source = setTerrainFx dx ci source Nothing

-- | 'setTerrain' with the source effect that is an ability (@sourceEffect@, which @onFieldStart@ reads: the Surge abilities and Seed Sower), for the line's @[from]@.
setTerrainFx :: MonadEngine m => Dex -> Int -> Actor -> Maybe EffectKey -> Eng m Bool
setTerrainFx dx ci source eff = do
  b <- get
  let f = bField b
      key = EffectKey EffTerrain ci
  if fTerrain f == ci
    then pure False
    else do
      modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fTerrain = ci, fTerrainState = noEffectState {esDuration = maybe 0 cnDuration (effectOf dx key)}}})
      setDurationFromCallback dx key OwnField source
      started <- singleEventFx dx EvStart key OwnField (Just source) Nothing eff RNone
      if relayTruthy started
        then eachEvent dx EvTerrainChange >> pure True
        else do
          modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fTerrain = fTerrain f, fTerrainState = fTerrainState f}})
          pure False

-- | @field.clearTerrain@ (field.ts 167): like 'clearWeather', whatever terrain is in place ends, its state is reset
-- keeping its target, and @eachEvent('TerrainChange')@ runs.
clearTerrain :: MonadEngine m => Dex -> Eng m ()
clearTerrain dx = do
  b <- get
  let f = bField b
  when (fTerrain f /= noCond) $ do
    void (singleEvent dx EvEnd (EffectKey EffTerrain (fTerrain f)) OwnField Nothing Nothing RNone)
    modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fTerrain = noCond, fTerrainState = noEffectState {esHasTarget = esHasTarget (fTerrainState (bField bb))}}})
    eachEvent dx EvTerrainChange

-- | @field.clearWeather@ (field.ts 90): it ignores which weather asked for it (the residual @end@ is called with the
-- holder and the effect id, but @clearWeather@ takes no argument): whatever weather is in place ends
-- (@singleEvent('FieldEnd')@), the weather and its state are reset (@clearEffectState@: no id, no duration, effectOrder 0,
-- but the target stays) and @eachEvent('WeatherChange')@ runs. Nothing happens with no weather.
clearWeather :: MonadEngine m => Dex -> Eng m ()
clearWeather dx = do
  b <- get
  let f = bField b
  when (fWeather f /= noCond) $ do
    void (singleEvent dx EvEnd (EffectKey EffWeather (fWeather f)) OwnField Nothing Nothing RNone)
    modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fWeather = noCond, fWeatherState = noEffectState {esHasTarget = esHasTarget (fWeatherState (bField bb))}}})
    eachEvent dx EvWeatherChange

-- | @field.addPseudoWeather@ (field.ts 187-212) of a field-condition id by a source Pokemon. A pseudo-weather the field
-- already has restarts through its @onFieldRestart@ (none: the move fails); otherwise its state is created (no
-- target, so no @effectOrder@ and no counter), the @durationCallback@ sets its duration, and @FieldStart@ runs; a
-- falsy result deletes it again.
-- slice 10 base: @runEvent('PseudoWeatherChange', source, source, status)@ (field.ts 214) runs once the pseudo-weather is in place (Room Service listens).
addPseudoWeather :: MonadEngine m => Dex -> Int -> Actor -> Eng m Bool
addPseudoWeather dx ci source = do
  b <- get
  let key = EffectKey EffPseudoWeather ci
  case ownerState b OwnField key of
    Just _ -> case effectOf dx key >>= \cn -> condSpec cn PField EvRestart >>= hsBody of
      Nothing -> pure False -- `if (!status.onFieldRestart) return false`
      Just body -> relayTruthy <$> singleBody dx EvRestart body key OwnField (holderOf b OwnField) (Just source) Nothing RNone
    Nothing -> do
      modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fPseudo = SV.snoc (fPseudo (bField bb)) (CondEntry ci noEffectState {esDuration = maybe 0 cnDuration (effectOf dx key)})}})
      -- state.duration = status.durationCallback.call(this.battle, source, source, sourceEffect)
      setDurationFromCallback dx key OwnField source
      r <- singleEvent dx EvStart key OwnField (Just source) Nothing RNone
      if relayTruthy r
        then do
          void (runEventEff dx (Just key) EvPseudoWeatherChange source (Just source) Nothing RNone)
          pure True
        else do
          modify' (\bb -> bb {bField = refreshFieldHeard dx (bField bb) {fPseudo = SV.filter (\(CondEntry j _) -> j /= ci) (fPseudo (bField bb))}})
          pure False

-- | The condition's @durationCallback@ (the handler @(POwn, EvDurationCallback)@), if it has one: its result is the
-- state's duration. @source@ is the Pokemon that sets the condition.
-- LATENT, unreachable in singles: Tailwind's and Trick Room's callbacks read @source.hasAbility('persistent')@ (6 and 7 turns); Persistent is isNonstandard CAP.
setDurationFromCallback :: MonadEngine m => Dex -> EffectKey -> Owner -> Actor -> Eng m ()
setDurationFromCallback dx key owner source = do
  b <- get
  case effectOf dx key >>= \cn -> condSpec cn POwn EvDurationCallback >>= hsBody of
    Nothing -> pure ()
    Just body -> do
      Res out _ <- runBody dx body (Ctx (holderOf b owner) owner key (Just source) Nothing baseMod Nothing False (holderOf b owner)) RNone
      case out of
        Replace (RInt d) -> modify' (\bb -> maybe bb (\st -> setOwnerState owner key st {esDuration = d} bb) (ownerState bb owner key))
        _ -> pure ()

-- | The log lines of the start or end handler of a side, field, weather or terrain condition (the @onSideStart@, @onFieldStart@, @onSideEnd@, @onFieldEnd@ that
-- data/moves.ts and data/conditions.ts write for it; view slice). The start handlers get the event's source (the Pokemon that set the condition: the move's user, the
-- ability's holder) and its source effect: a weather or terrain that an ability sets says so (@effect?.effectType === 'Ability'@). Each text is Showdown's, read in
-- the canonical form by 'effNamed': a move's condition is named with its kind (@move: Light Screen@), a few bare (@Reflect@, @Mist@, @Safeguard@, @Spikes@, the Pledges),
-- Misty Terrain's end bare too (data/moves.ts 12211).
fieldLogMsgs :: Dex -> Battle -> EffectKey -> Owner -> Maybe Actor -> Maybe EffectKey -> Bool -> [Msg]
fieldLogMsgs dx b ckey cowner csource ceffect start = case ckey of
  key@(EffectKey kind ci) ->
    let name = fieldName dx ci
        cid = maybe "" cnId (effectOf dx key)
        moveNamed = effNamed dx ("move: " <> name)
        ofSource = [TOf (identOf b src) | Just src <- [csource]]
        viaAbility = case ceffect of
          Just (EffectKey EffAbility ai) -> TFrom (Full (EAbility ai)) : ofSource
          _ -> []
     in case kind of
          EffSideCond
            | OwnSide p <- cowner ->
                if cid `elem` ["quickguard", "wideguard"]
                  then [MSingleTurn (identOf b src) [effNamed dx name] [] | start, Just src <- [csource]] -- (quickguard.onSideStart, wideguard.onSideStart: `-singleturn`)
                  else
                    let named = if cid `elem` ["reflect", "mist", "safeguard", "spikes", "firepledge", "waterpledge", "grasspledge"] then effNamed dx name else moveNamed
                     in [(if start then MSideStart else MSideEnd) (Side' p) named []]
          EffWeather -> [if start then MWeather (Just (effNamed dx name)) viaAbility else MWeather Nothing []]
          EffTerrain
            | start -> [MFieldStart moveNamed viaAbility]
            | otherwise -> [MFieldEnd (if cid == "mistyterrain" then effNamed dx name else moveNamed) []]
          EffPseudoWeather -> case cid of
            "trickroom" -> [if start then MFieldStart moveNamed ofSource else MFieldEnd moveNamed []]
            "wonderroom" -> [if start then MFieldStart moveNamed ofSource else MFieldEnd moveNamed []]
            "magicroom"
              | start -> [MFieldStart moveNamed ofSource]
              -- magicroom.onFieldEnd (data/moves.ts 10797): `'[of] ' + this.effectState.source`, the state's 'esB' (set by 'NMagicRoomStart')
              | otherwise -> [MFieldEnd moveNamed [TOf (identOf b (Actor (if so >= 8 then P2 else P1) (so `rem` 8))) | Just st <- [ownerState b OwnField key], let so = esB st, so >= 0]]
            "gravity" -> [if start then MFieldStart moveNamed [] else MFieldEnd moveNamed []]
            "fairylock" -> [MFieldActivate moveNamed [] | start]
            _ -> []
          _ -> []

-- ---------------------------------------------------------------------------
-- Collection and keys

-- | A collected handler (battle.ts @EventListener@).
data Handler = Handler
  { hKey :: {-# UNPACK #-} !EffectKey
  , hOwner :: !Owner
  -- ^ Where the effect's state lives (Showdown's @state.target@).
  , hHolder :: !(Maybe Actor)
  -- ^ @effectHolder@ when it is a Pokemon: the Pokemon an effect belongs to, or the @customHolder@ a side or field
  -- condition is collected for. 'Nothing' when the holder is the side or the field.
  , hSpec :: !HandlerSpec
  , hSortKey :: {-# UNPACK #-} !SortKey
  , hDuration :: !Int
  -- ^ The state's duration when collected (Showdown's @handler.state@ is that object: while it is in place the live
  -- duration is its own, once it is stale only this copy counts down).
  , hHasTarget :: !Bool
  -- ^ A field state's 'esHasTarget' when collected.
  , hStateOrder :: !Int
  -- ^ The @effectOrder@ of the state when collected: the identity of the state object (battle.ts 535-560 compares
  -- the object itself).
  , hEnd :: !Bool
  -- ^ Whether the handler has an @end@ (@customHolder@ handlers of a side or field condition have none).
  }

-- | @battle.getAllActive@: the Pokemon in play, p1 first.
getAllActive :: Bool -> Battle -> [Actor]
getAllActive includeFainted b = pick P1 (pick P2 [])
  where
    -- p2's entry is consed first, so p1 comes out first, and each cell is built only for a Pokemon that is in the list
    pick p rest
      | sHasActive (sideOf p b) =
          let !a = activeActor p b
           in if includeFainted || not (monFainted (monOf b a)) then a : rest else rest
      | otherwise = rest

-- | @findPokemonEventHandlers@ (battle.ts 1111): the status, then the volatiles in insertion order. With
-- @byDuration@ (@getKey = 'duration'@, @Residual@) an effect whose state has a duration is collected even when it has
-- no callback.
-- Then the ability and the item. Hook: the species and slot-condition handlers are collected here once the state
-- holds them.
-- Keys are those of @resolvePriority@ (957-1032): order, priority and subOrder from the spec, the holder's cached
-- speed (scaled), and for @SwitchIn@ the holder's @effectOrder@ and the half-speed step by its position in
-- @battle.speedOrder@ (an absent position is -1, as @indexOf@).
-- An ability's or item's @onStart@ is also its @onSwitchIn@ when it has none (battle.ts getCallback 1025-1036): the
-- dex table gives it the handler @(POwn, EvSwitchIn)@ ('Engine.Dex.effectFor'), so it is collected here and sorted with
-- the holder's speed and its ability state's @effectOrder@ (the weather setters).
pokemonHandlers :: Dex -> Battle -> Bool -> Prefix -> EventId -> Actor -> [Handler]
pokemonHandlers dx b byDuration pfx ev a = pokemonHandlersOnto dx b byDuration pfx ev a []

-- | 'pokemonHandlers' with the handlers after these ones given: the list is built back to front, so nothing is
-- allocated for an effect without an entry for the prefix and event ('hasEntry'). Same list, same order: the status,
-- the volatiles, the ability, the item, then @rest@.
pokemonHandlersOnto :: Dex -> Battle -> Bool -> Prefix -> EventId -> Actor -> [Handler] -> [Handler]
pokemonHandlersOnto dx b byDuration !pfx !ev a rest =
  let !m = monOf b a
      !pix = fromEnum pfx
      !q = evBit (fromEnum ev)
      -- slice 9e: the slot conditions come last in the Pokemon's own handlers (battle.ts 1152-1168: after the status, the volatiles, the ability, the item and
      -- the species), so the list is built from them back to the status
      !a00 = slotHandlersOnto dx b byDuration pfx ev a rest
      !a0 = if monItem m == noItem then a00 else monOne dx b byDuration pfx ev pix q a (EffectKey EffItem (monItem m)) (monItemState m) a00
      !a1 = monOne dx b byDuration pfx ev pix q a (EffectKey EffAbility (monAbility m)) (monAbilityState m) a0
      !a2 = SV.foldr' (\(Volatile i st) acc -> monOne dx b byDuration pfx ev pix q a (EffectKey EffVolatile i) st acc) a1 (monVolatiles m)
   in case statusCond (monStatus m) of
        Just c -> monOne dx b byDuration pfx ev pix q a (EffectKey EffStatus (fromEnum c)) (monStatusState m) a2
        Nothing -> a2

-- | One effect of a Pokemon onto the handlers after it: the test that most effects fail (no entry for the prefix and event, given as its index @pix@ and its
-- query @q@) is inline; the handler is built by 'monHandler', which only an effect with an entry reaches, so the work for it (the speed key, the owner, the
-- holder) is not done for the others.
monOne :: Dex -> Battle -> Bool -> Prefix -> EventId -> Int -> EvMask -> Actor -> EffectKey -> EffectState -> [Handler] -> [Handler]
monOne dx b byDuration pfx ev pix q a key st acc = case effectOf dx key of
  Just cn | hasEntryIx cn pix q -> monHandler b byDuration pfx ev a False key st cn acc
  _ -> acc
{-# INLINE monOne #-}

-- | The handler of 'monOne' (and, for a slot condition, of 'slotHandlersOnto': @slot@, the owner is the side), if its spec has a body or the duration key applies.
monHandler :: Battle -> Bool -> Prefix -> EventId -> Actor -> Bool -> EffectKey -> EffectState -> Condition -> [Handler] -> [Handler]
monHandler b byDuration pfx ev a@(Actor p _) slot key st cn acc = case condSpec cn pfx ev of
  Just spec
    | isJust (hsBody spec) || (byDuration && esDuration st /= 0) ->
        let !h = Handler key (if slot then OwnSlot p else OwnMon a) (Just a) spec (sortKey ev spec (monSpeedKey b ev a) st) (esDuration st) False (esOrder st) True
         in h : acc
  _ -> acc
{-# NOINLINE monHandler #-}

-- | slice 9e. The loop of @findPokemonEventHandlers@ over @side.slotConditions[pokemon.position]@ (battle.ts 1152-1168): the conditions of the slot the Pokemon is in.
-- In singles that is slot 0, which the Pokemon at the head of 'sSlots' holds (a fainted one until it is replaced, a benched one never). Each is a handler of the
-- Pokemon, keyed as @resolvePriority@ keys it (subOrder 3: a Condition whose state targets a Side and is a slot condition, 984-988), sorted at the Pokemon's speed,
-- with an @end@ that removes the condition ('removeSlotCondition'). The state is collected as it is now: its @effectOrder@ is the one @SwitchIn@ sorts by.
slotHandlersOnto :: Dex -> Battle -> Bool -> Prefix -> EventId -> Actor -> [Handler] -> [Handler]
slotHandlersOnto dx b byDuration !pfx !ev a@(Actor p o) rest
  | SV.null conds || activeOrig (sideOf p b) /= o = rest
  | otherwise = SV.foldr' step rest conds
  where
    conds = sSlotConds (sideOf p b)
    !pix = fromEnum pfx
    !q = evBit (fromEnum ev)
    step (CondEntry i st) acc =
      let key = EffectKey EffSlotCond i
       in case effectOf dx key of
            Just cn | hasEntryIx cn pix q -> monHandler b byDuration pfx ev a True key st cn acc
            _ -> acc

-- | @resolvePriority@ (battle.ts 957-1032): order, priority and subOrder from the spec, the speed given, and for
-- @SwitchIn@ the state's @effectOrder@ (the callback names ending in @SwitchIn@ and @RedirectTarget@; @RedirectTarget@
-- is not an event here yet).
sortKey :: EventId -> HandlerSpec -> Int -> EffectState -> SortKey
sortKey ev spec speed st = SortKey
  { skOrder = hsOrder spec
  , skPriority = hsPriority spec
  , skSpeed = speed
  , skSubOrder = hsSubOrder spec
  , skEffectOrder = if ev == EvSwitchIn then esOrder st else 0
  }

-- | The speed of a Pokemon's handlers: its cached @speed@ (scaled), and for @SwitchIn@ the half-speed step by its
-- position in @battle.speedOrder@ (an absent position is -1, as @indexOf@; battle.ts 1027-1030).
monSpeedKey :: Battle -> EventId -> Actor -> Int
monSpeedKey b ev a@(Actor p _) =
  monSpeed (monOf b a) * speedScale - (if ev == EvSwitchIn then fromMaybe (-1) (U.elemIndex (playerIx p) (bSpeedOrder b)) else 0)

-- | How a side's or the field's conditions are collected (battle.ts @findSideEventHandlers@ and
-- @findFieldEventHandlers@, 1155-1200).
data Collect
  = -- | The condition's own @onSide<Event>@ / @onField<Event>@ callback (@fieldEvent@): the holder is the side or the
    -- field, the speed 0, and the handler has an @end@. With the duration key, for @Residual@.
    Owned
  | -- | The plain @on<Event>@ callback for one Pokemon in play (@fieldEvent@'s @customHolder@): the Pokemon is the
    -- holder, so the speed is its speed (with the @SwitchIn@ step); no duration key and no @end@.
    Custom !Actor
  | -- | The plain callback with a prefix (@on@, @onFoe@, @onAny@) as @runEvent@ collects it: the holder is the side or
    -- the field, the speed 0.
    Run !Prefix

-- | The callback prefix, speed, holder and @end@ of a 'Collect'.
collectParts :: Battle -> EventId -> Prefix -> Collect -> (Prefix, Int, Maybe Actor, Bool)
collectParts b ev ownPfx how = case how of
  Owned -> (ownPfx, 0, Nothing, True)
  Custom a -> (POwn, monSpeedKey b ev a, Just a, False)
  Run pfx -> (pfx, 0, Nothing, True)

-- | The prefix of 'collectParts' alone.
collectPrefix :: Prefix -> Collect -> Prefix
collectPrefix ownPfx how = case how of
  Owned -> ownPfx
  Custom _ -> POwn
  Run pfx -> pfx

-- | @findSideEventHandlers@ (battle.ts 1177): the side's conditions in insertion order. A condition with a duration
-- is collected for @Residual@ even without a callback (@getKey = 'duration'@). The key is @resolvePriority@'s
-- (957-1032): the side condition's subOrder (4 unless the export gives one), @effectOrder@ for @SwitchIn@.
sideHandlers :: Dex -> Battle -> Bool -> Collect -> EventId -> Player -> [Handler]
sideHandlers dx b byDuration how ev p = sideHandlersOnto dx b byDuration how ev p []

-- | 'sideHandlers' with the handlers after these ones given (see 'pokemonHandlersOnto').
sideHandlersOnto :: Dex -> Battle -> Bool -> Collect -> EventId -> Player -> [Handler] -> [Handler]
sideHandlersOnto dx b byDuration !how !ev p rest = SV.foldr' step rest (sConds (sideOf p b))
  where
    !pix = fromEnum (collectPrefix PSide how)
    !q = evBit (fromEnum ev)
    step (CondEntry i st) acc = case effectOf dx (EffectKey EffSideCond i) of
      Just cn | hasEntryIx cn pix q -> sideHandler b byDuration how ev p i st cn acc
      _ -> acc

-- | The handler of 'sideHandlersOnto' for a condition that has an entry for the prefix and event (see 'monHandler').
sideHandler :: Battle -> Bool -> Collect -> EventId -> Player -> Int -> EffectState -> Condition -> [Handler] -> [Handler]
sideHandler b byDuration how ev p i st cn acc
  | (pfx, speed, holder, end) <- collectParts b ev PSide how
  , Just spec <- condSpec cn pfx ev
  , isJust (hsBody spec) || (byDuration && esDuration st /= 0) =
      let !h = Handler (EffectKey EffSideCond i) (OwnSide p) holder spec (sortKey ev spec speed st) (esDuration st) False (esOrder st) end
       in h : acc
  | otherwise = acc
{-# NOINLINE sideHandler #-}

-- | @findFieldEventHandlers@ (battle.ts 1150): the pseudo-weathers in insertion order, then the weather, then the
-- terrain. Their states have no target, so their @effectOrder@ is 0.
fieldHandlers :: Dex -> Battle -> Bool -> Collect -> EventId -> [Handler]
fieldHandlers dx b byDuration how ev = fieldHandlersOnto dx b byDuration how ev []

-- | 'fieldHandlers' with the handlers after these ones given (see 'pokemonHandlersOnto').
fieldHandlersOnto :: Dex -> Battle -> Bool -> Collect -> EventId -> [Handler] -> [Handler]
fieldHandlersOnto dx b byDuration !how !ev rest =
  let !f = bField b
      !pix = fromEnum (collectPrefix PField how)
      !q = evBit (fromEnum ev)
      !t = if fTerrain f /= noCond then fieldOne dx b byDuration how ev pix q (EffectKey EffTerrain (fTerrain f)) (fTerrainState f) rest else rest
      !w = if fWeather f /= noCond then fieldOne dx b byDuration how ev pix q (EffectKey EffWeather (fWeather f)) (fWeatherState f) t else t
   in SV.foldr' (\(CondEntry i st) acc -> fieldOne dx b byDuration how ev pix q (EffectKey EffPseudoWeather i) st acc) w (fPseudo f)

-- | One condition of the field onto the handlers after it (see 'monOne').
fieldOne :: Dex -> Battle -> Bool -> Collect -> EventId -> Int -> EvMask -> EffectKey -> EffectState -> [Handler] -> [Handler]
fieldOne dx b byDuration how ev pix q key st acc = case effectOf dx key of
  Just cn | hasEntryIx cn pix q -> fieldHandler b byDuration how ev key st cn acc
  _ -> acc
{-# INLINE fieldOne #-}

-- | The handler of 'fieldHandlersOnto' for a condition that has an entry for the prefix and event (see 'monHandler').
fieldHandler :: Battle -> Bool -> Collect -> EventId -> EffectKey -> EffectState -> Condition -> [Handler] -> [Handler]
fieldHandler b byDuration how ev key st cn acc
  | (pfx, speed, holder, end) <- collectParts b ev PField how
  , Just spec <- condSpec cn pfx ev
  , isJust (hsBody spec) || (byDuration && esDuration st /= 0) =
      -- slice 10z. resolvePriority (battle.ts 995-998): a pseudo-weather's fallback subOrder is 2 (`Condition`) while its state has no target and 5 (`state.target
      -- instanceof Field`) once `runEvent` has run one of its callbacks ('esHasTarget'); an `on<Event>SubOrder` of its own is kept
      let sk = sortKey ev spec speed st
          sk' = case key of
            EffectKey EffPseudoWeather _ | hsSubDefault spec, esHasTarget st -> sk {skSubOrder = 5}
            _ -> sk
          !h = Handler key OwnField holder spec sk' (esDuration st) (esHasTarget st) (esOrder st) end
       in h : acc
  | otherwise = acc
{-# NOINLINE fieldHandler #-}

-- | @findBattleEventHandlers@ (the format and its rules): none exist yet.
battleHandlers :: Battle -> EventId -> [Handler]
battleHandlers _ _ = []

-- | @battle.findEventHandlers@ (battle.ts 1049-1116) for a Pokemon target: its own handlers first, then, when the
-- event takes prefixed handlers, those of allies and foes, then the source's @onSource@ handlers, the sides' (the
-- target's own side @on@, the other side @onFoe@, both @onAny@, p1 first), the field's @on@ and the format's. An
-- inactive target with no active source contributes nothing, and the side handlers are reached only through an
-- active target (1070).
findEventHandlers :: Dex -> Battle -> EventId -> Actor -> Maybe Actor -> [Handler]
findEventHandlers dx b ev target@(Actor tp _) source =
  let active a = monActive (monOf b a)
      !bubbles = active target || maybe False active source
      !prefixed = eventPrefixed ev
      -- the lists are built back to front, each part consing onto what follows it
      !a0 = fieldHandlersOnto dx b False (Run POwn) ev (battleHandlers b ev)
      !a1 = if bubbles then sideEventHandlersOnto dx b prefixed tp ev P1 (sideEventHandlersOnto dx b prefixed tp ev P2 a0) else a0
      !a2 = case source of
        Just s | prefixed -> pokemonHandlersOnto dx b False PSource ev s a1
        _ -> a1
      -- alliesAndSelf() and foes(): the allies (the target's side), then the foes
      !a3
        | bubbles && prefixed = activeHandlersOnto dx b ev PAlly tp (activeHandlersOnto dx b ev PFoe (other tp) a2)
        | otherwise = a2
   in if bubbles then pokemonHandlersOnto dx b False POwn ev target a3 else a3

-- | The loop over @this.sides@ of @findEventHandlers@ for one side @p@ (@tp@ the target's side): @onAny@ for prefixed events, @on@ for the target's side, @onFoe@ for the other
-- (prefixed events).
sideEventHandlersOnto :: Dex -> Battle -> Bool -> Player -> EventId -> Player -> [Handler] -> [Handler]
sideEventHandlersOnto dx b prefixed tp ev p acc =
  let !x = if prefixed then sideHandlersOnto dx b False (Run PAny) ev p acc else acc
   in if p == tp
        then sideHandlersOnto dx b False (Run POwn) ev p x
        else if prefixed then sideHandlersOnto dx b False (Run PFoe) ev p x else x

-- | The handlers of a side's active Pokemon with HP (@alliesAndSelf()@ and @foes()@ are the active Pokemon with HP; singles has at most one per side): its @pfx@ handlers,
-- then its @onAny@ ones.
activeHandlersOnto :: Dex -> Battle -> EventId -> Prefix -> Player -> [Handler] -> [Handler]
activeHandlersOnto dx b ev pfx p acc
  | sHasActive (sideOf p b) && monHp (monOf b a) > 0 = pokemonHandlersOnto dx b False pfx ev a (pokemonHandlersOnto dx b False PAny ev a acc)
  | otherwise = acc
  where
    a = activeActor p b

-- 'eventHeard' (is anything in reach listening to the event) is 'Engine.Heard.eventHeard': it reads the masks stored on the Pokemon, sides and field.

-- | Sort handlers by the event's sort kind (battle.ts 797-803). A @speedSort@ draws only for tie runs.
sortHandlers :: MonadEngine m => EventId -> [Handler] -> m [Handler]
sortHandlers ev hs = case eventSort ev of
  SpeedSort -> speedSortWith (\x y -> compareKey (hSortKey x) (hSortKey y)) hs
  LeftToRight -> pure (sortBy (\x y -> compareLeftToRight (hSortKey x) (hSortKey y)) hs)
  RedirectSort -> pure (sortBy (\x y -> compareRedirect (hSortKey x) (hSortKey y)) hs)

-- ---------------------------------------------------------------------------
-- The events

-- | What a handler did: returned @undefined@ (keep going), or returned a value (the new relay value).
data Outcome = Keep | Replace !Relay
  | KeepMarked !Int
  -- ^ slice 9j: 'Keep', and the handler wrote @move.ruinedSpA@ (the slot of the Pokemon it names) on the move in use; 'runEventMove' passes the marked move to the
  -- handlers after it and returns it. Only Vessel of Ruin writes it; another Ruin ability would add its own mark (@ruinedAtk@, @ruinedDef@, @ruinedSpD@).

-- | The return @false@ of a handler.
stop :: Outcome
stop = Replace (RBool False)

-- | A handler's result and the event's modifier after it (@chainModify@ / @finalModify@ change it).
data Res = Res !Outcome !Int

-- | The context a handler runs in: its holder, the event's source Pokemon, its source effect (the move) and the
-- event's modifier. (The event's target is the holder, except for the @onSource@ handlers of @ModifyDamage@,
-- whose holder is the event's source; the natives that care know which.) For a side or field condition the holder
-- is the Pokemon it is collected for (@customHolder@, or the event's target in @runEvent@); an owned callback
-- (@onSideStart@, @onSideResidual@) has no Pokemon, Showdown passes the side or field, and 'cHolder' is then a
-- placeholder (the side's active Pokemon) that natives must not read: they use 'cOwner'.
data Ctx = Ctx
  { cHolder :: !Actor
  , cOwner :: !Owner
  -- ^ Where the running effect's state lives.
  , cKey :: !EffectKey
  , cSource :: !(Maybe Actor)
  , cMove :: !(Maybe MoveData)
  , cMod :: !Int
  , cEffect :: !(Maybe EffectKey)
  -- ^ The effect that caused the event (Showdown's @sourceEffect@ argument of @singleEvent@ and @runEvent@) when it is not a move: the
  -- Booster Energy that adds a volatile (`effect?.name === 'Booster Energy'`). The boost events ('boostMon') also name a move,
  -- as @EffectKey EffMove 0@ (the move itself is then 'cMove'), so that a handler can tell a move's boost from an ability's.
  , cCrit :: !Bool
  -- ^ The target's @getMoveHitData(move).crit@ of the hit the event belongs to (@ModifyDamage@: Reflect and Light Screen
  -- do not weaken a critical hit); false for every other event.
  , cTarget :: !Actor
  -- ^ slice 8b. The event's target (@runEvent@'s first argument; for @singleEvent@ the holder). It differs from 'cHolder' for an @onAny@, @onFoe@
  -- or @onAlly@ handler, which Unaware (@pokemon@ of @onAnyModifyBoost@) and Vessel of Ruin (@source@ of @onAnyModifySpA@) read.
  }

-- | @battle.runEvent@ (battle.ts 765-925) on a Pokemon: collect the handlers, sort them, run them with the relay
-- value threaded through (a handler's value replaces it, a falsy one stops the event), and apply the accumulated
-- modifier to an integer result.
--
-- Arguments: the event, the target, the source Pokemon and the source effect (the move, for @BeforeMove@,
-- @ModifyMove@, @DamagingHit@, @AfterMoveSecondary@) and the relay value.
-- Call-time gates skip a handler (battle.ts 870-914): its status is no longer the holder's; a @breakable@
-- ability while the holder's ability is suppressed (Mold Breaker's move in use, 'suppressingAbility'); an item of a
-- holder that is not active, except for @Start@ and @SwitchIn@ (@ignoringItem@: Klutz, Embargo and Magic Room
-- cannot happen yet); an ability of a holder that is ignored, except for @End@ (@ignoringAbility@: not in play, Neutralizing
-- Gas; Gastro Acid is not supported). The Air Lock gate joins with weather.
-- The move's own callback (@onEffect@, 785-795) is 'runEventOnEffect'.
-- Array targets (@AfterMoveSecondary@ and @DamagingHit@ pass the target as a one-element array) are not modelled: in singles that is the same as the single target.
runEvent :: MonadEngine m => Dex -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
runEvent dx = runEventCrit dx False

-- | 'runEvent' for an event of a hit whose critical-hit result is known (@ModifyDamage@): the handlers can read it as
-- 'cCrit'.
runEventCrit :: MonadEngine m => Dex -> Bool -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
runEventCrit dx crit = runEventFull dx crit False Nothing

-- | @runEvent@ with @onEffect@ (battle.ts 785-795): the source effect's own @on<Event>@ callback joins the collected handlers
-- (first, `handlers.unshift`), and the whole list is then sorted as usual. The source effect is the move in use. Its keys
-- are those of @resolvePriority@ (957-1032) for `{effect: move, callback, state: initEffectState({}), end: null,
-- effectHolder: target}`: order, priority and subOrder from the move's own @on<Event>Order@, @on<Event>Priority@ and
-- @on<Event>SubOrder@ (subOrder falling back to 0, since @Move@ is not in @effectTypeOrder@), the speed of the event's
-- target (the effect holder), and @effectOrder@ 0 (an @initEffectState({})@ has no id and does not advance the counter,
-- 3381-3391). Its state has no duration. The callbacks that pass @onEffect@: @BasePower@ (battle-actions.ts 1708, here),
-- @ModifyTarget@ (480) and @Damage@ (battle.ts 2138); only @BasePower@ has a supported handler of a move.
runEventOnEffect :: MonadEngine m => Dex -> EventId -> Actor -> Maybe Actor -> MoveData -> Relay -> Eng m Relay
runEventOnEffect dx ev target source mv = runEventFull dx False True Nothing ev target source (Just mv)

-- | @runEvent@ with the effect that caused it, as Showdown's @sourceEffect@ argument: the handlers read it as 'cEffect'. It is
-- what the boost events carry ('boostMon').
runEventEff :: MonadEngine m => Dex -> Maybe EffectKey -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
runEventEff dx = runEventFull dx False False

-- | 'runEventCrit' with the @onEffect@ flag and the source effect.
runEventFull :: MonadEngine m => Dex -> Bool -> Bool -> Maybe EffectKey -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
runEventFull dx crit onEffect eff ev target source mv relay0 = do
  b <- get
  case ownHandlers b onEffect ev target mv of
    -- nothing listens (see 'runEventFullMove'): the relay value comes back, with no pair built for the move
    [] | not (eventHeard dx b ev target source) -> let !r = finishRelay (bFormat b) relay0 baseMod in pure r
       | otherwise -> do
           (r, _) <- runSorted dx crit eff ev target source mv relay0 (findEventHandlers dx b ev target source)
           pure r
    own -> do
      (r, _) <- runSorted dx crit eff ev target source mv relay0 (own ++ findEventHandlers dx b ev target source)
      pure r
{-# INLINE runEventFull #-}

-- | 'runEvent' that also returns the move in use as the handlers left it: Showdown's handlers write to the one @ActiveMove@ object (@move.ruinedSpA@),
-- here a handler returns 'KeepMarked' and the move with the mark is passed on. @getDamage@ keeps it for the rest of the use.
runEventMove :: MonadEngine m => Dex -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m (Relay, Maybe MoveData)
runEventMove dx = runEventFullMove dx False False Nothing

runEventFullMove :: MonadEngine m => Dex -> Bool -> Bool -> Maybe EffectKey -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m (Relay, Maybe MoveData)
runEventFullMove dx crit onEffect eff ev target source mv relay0 = do
  b <- get
  case ownHandlers b onEffect ev target mv of
    -- No effect in reach has a handler for the event: the list is empty, the sort of an empty list draws nothing and the
    -- relay value comes back as it went in. This is what the collection below finds, without building it.
    [] | not (eventHeard dx b ev target source) -> let !r = finishRelay (bFormat b) relay0 baseMod in pure (r, mv)
       | otherwise -> runSorted dx crit eff ev target source mv relay0 (findEventHandlers dx b ev target source)
    own -> runSorted dx crit eff ev target source mv relay0 (own ++ findEventHandlers dx b ev target source)

-- | The handler 'runEventOnEffect' adds (battle.ts 785-795): the source effect's own @on<Event>@ callback, collected first. None unless the
-- caller passes @onEffect@ and the move has the callback.
ownHandlers :: Battle -> Bool -> EventId -> Actor -> Maybe MoveData -> [Handler]
ownHandlers b onEffect ev target mv
  | onEffect
  , Just m <- mv
  , Just spec <- moveSpec m POwn ev =
      [Handler (EffectKey EffMove 0) (OwnMon target) (Just target) spec (sortKey ev spec (monSpeedKey b ev target) noEffectState) 0 False 0 False]
  | otherwise = []
{-# INLINE ownHandlers #-}

-- | The sort and the run of 'runEventFullMove' (battle.ts 797-925) over the handlers collected for the event: shared with 'runEventSide', whose target is a
-- Side (the target actor is then the placeholder 'Ctx' documents). Returns the move as the handlers left it ('KeepMarked').
runSorted :: MonadEngine m => Dex -> Bool -> Maybe EffectKey -> EventId -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> [Handler] -> Eng m (Relay, Maybe MoveData)
runSorted dx crit eff !ev target source mv relay0 !handlers = do
  fmt <- gets bFormat
  -- `speedSort` returns at once for fewer than two handlers (battle.ts 435: `if (list.length < 2) return`), and sorting one element with the other two
  -- sorts compares nothing and draws nothing (797-803): the list is its own sort, so a lone handler (or none) goes straight to the run.
  sorted <- case handlers of
    [] -> pure handlers
    [_] -> pure handlers
    _ -> sortHandlers ev handlers
  go fmt sorted relay0 baseMod mv
  where
    finish = finishRelay
    go fmt [] r md mvC = pure (finish fmt r md, mvC)
    go fmt (h : hs) r md mvC = do
      b <- get
      if skipped dx ev b h
        then go fmt hs r md mvC
        else case hsBody (hSpec h) of
          Nothing -> go fmt hs r md mvC
          Just body -> do
            -- `this.effectState.target = effectHolder` (battle.ts 908-909) when the callback is a function: a field state
            -- gets its target (the Field) the first time one of its callbacks runs through runEvent.
            -- (no trace observes the bit: see the in-place check in 'fieldEvent')
            case (hOwner h, body) of
              (OwnField, BConst _) -> pure ()
              (OwnField, _) -> modify' (\bb -> maybe bb (\st -> setOwnerState OwnField (hKey h) st {esHasTarget = True} bb) (ownerState bb OwnField (hKey h)))
              _ -> pure ()
            -- a side or field handler is called with the event's own arguments: the Pokemon is the event's target
            -- a ModifyType or ModifyMove handler sees the move as the earlier handlers left it (one ActiveMove object in Showdown)
            let mvNow = case r of
                  RMoveEdits es@(_ : _) -> applyMoveEdits es <$> mvC
                  _ -> mvC
            Res out md' <- runBody dx body (Ctx (fromMaybe target (hHolder h)) (hOwner h) (hKey h) source mvNow md eff crit target) r
            case out of
              Keep -> go fmt hs r md' mvC
              KeepMarked slot -> go fmt hs r md' ((\m -> m {mvRuinedSpA = slot}) <$> mvC)
              Replace r'
                -- priorityEvent (fastExit): `if (!relayVar || fastExit) break` on the first returned value (927-934)
                | relayTruthy r' && not (eventFastExit ev) -> go fmt hs r' md' mvC
                | otherwise -> pure (finish fmt r' md', mvC)

-- | after the handlers: `typeof relayVar === 'number' && relayVar === Math.abs(Math.floor(relayVar))`
finishRelay :: Format -> Relay -> Int -> Relay
finishRelay fmt r md = case r of
  RInt v | v >= 0 -> RInt (modify fmt v md)
  _ -> r

-- | slice 10 base. @runEvent@ with a Side as its target (battle.ts 765-925 over @findEventHandlers@ 1049-1116, the @target instanceof Side@ branch): 'SideConditionStart'.
-- The handlers are 'findSideEventHandlers'; the handler context's target Pokemon is the target side's active Pokemon, a placeholder (Showdown passes the side).
runEventSide :: MonadEngine m => Dex -> Maybe EffectKey -> EventId -> Player -> Maybe Actor -> Relay -> Eng m Relay
runEventSide dx eff ev side source relay0 = do
  b <- get
  fst <$> runSorted dx False eff ev (activeActor side b) source Nothing relay0 (findSideEventHandlers dx b ev side source)

-- | @battle.findEventHandlers@ for a Side target (battle.ts 1049-1116: @shouldBubbleDown@). Showdown's order: the source's @onSource@ handlers (when prefixed), then, for
-- each side p1 then p2: the active Pokemon's handlers (@on@ for the target side, @onFoe@ for the other, @onAny@ for both), then the side's own conditions (the same
-- prefixes), then the field's and the format's. Both active Pokemon are read as they stand, fainted or not (@side.active@): no @hp@ filter, unlike
-- @alliesAndSelf@ and @foes@.
findSideEventHandlers :: Dex -> Battle -> EventId -> Player -> Maybe Actor -> [Handler]
findSideEventHandlers dx b ev tp source = srcs ++ concatMap perSide [P1, P2] ++ fieldHandlers dx b False (Run POwn) ev ++ battleHandlers b ev
  where
    prefixed = eventPrefixed ev
    srcs = case source of
      Just s | prefixed -> pokemonHandlers dx b False PSource ev s
      _ -> []
    perSide p =
      let actives = [activeActor p b | sHasActive (sideOf p b)]
          mons = concat [ (if p == tp then pokemonHandlers dx b False POwn ev a else if prefixed then pokemonHandlers dx b False PFoe ev a else [])
                          ++ (if prefixed then pokemonHandlers dx b False PAny ev a else [])
                        | a <- actives ]
          sides = (if p == tp then sideHandlers dx b False (Run POwn) ev p else if prefixed then sideHandlers dx b False (Run PFoe) ev p else [])
                  ++ (if prefixed then sideHandlers dx b False (Run PAny) ev p else [])
       in mons ++ sides

-- | The call-time gates of @runEvent@ (battle.ts 870-914), as documented there. They concern a Pokemon's own
-- effects; a side or field condition has none (the weather gate joins with weather).
skipped :: Dex -> EventId -> Battle -> Handler -> Bool
skipped dx ev b h = case (hKey h, hOwner h) of
  (EffectKey EffStatus _, OwnMon a) -> not (isJust (effectState (monOf b a) (hKey h))) -- it's changed
  -- battle.ts 843-847 (a breakable ability while Mold Breaker's move is in use) and 884-886
  -- (`eventid !== 'End' && effect.effectType === 'Ability' && effectHolder.ignoringAbility()`: Neutralizing Gas, an inactive holder)
  -- Every breakable ability that 8a, 8b, 8c and 8d add (Levitate, Sturdy, Multiscale, Clear Body, the absorb abilities, ...) is gated here by its
  -- @breakable@ flag alone, as Showdown gates it, and slice 8g's set runs a Mold Breaker user against each. An ability that Showdown checks with a
  -- direct @this.suppressingAbility(...)@ call instead (the Ruin abilities and the Aura abilities: data/abilities.ts 386, 838, 1269, 4823, 4876,
  -- 5289) must make that call itself; the only one accepted, Vessel of Ruin, asks only to log (see 'Engine.Damage.suppressingAbility').
  (EffectKey EffAbility _, OwnMon a) ->
    (maybe False cnBreakable (effectOf dx (hKey h)) && suppressingAbility dx b a)
      || (ev /= EvEnd && ignoringAbility dx b a)
  -- battle.ts 881: `eventid !== 'Start' && eventid !== 'SwitchIn' && eventid !== 'TakeItem'`
  -- slice 10 base: `effectHolder.ignoringItem()` is 'ignoringItem' (pokemon.ts 900-907): not in play (gen >= 5), Embargo, Magic Room, Klutz
  (EffectKey EffItem _, OwnMon a) -> ev /= EvStart && ev /= EvSwitchIn && ev /= EvTakeItem && ignoringItem dx b (monOf b a)
  -- battle.ts 897-900: `(effect.effectType === 'Weather' || eventid === 'Weather') && eventid !== 'Residual' && eventid !== 'End'
  -- && this.field.suppressingWeather()` (Air Lock, Cloud Nine: 'suppressingWeather' is always false here)
  (EffectKey kind _, _) | (kind == EffWeather || ev == EvWeather) && ev /= EvResidual && ev /= EvEnd -> suppressingWeather dx b
  _ -> False

-- | @battle.singleEvent@ (battle.ts 578-656): run one effect's handler for an event on its owner (a Pokemon, a side or
-- the field; the callback is the effect's own: @onStart@ of a status, @onSideStart@ of a side condition). Returns
-- the relay value, which a handler may replace. Gates (601-628): the status is no longer the holder's; an item of a
-- holder that is not active, except for @Start@ and @TakeItem@; an ability of an inactive holder,
-- except for @End@. The weather gate joins with weather.
singleEvent :: MonadEngine m => Dex -> EventId -> EffectKey -> Owner -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
singleEvent dx ev key owner source mv = singleEventFx dx ev key owner source mv Nothing

-- | 'singleEvent' with the effect that caused it (an item, when it is not a move).
singleEventFx :: MonadEngine m => Dex -> EventId -> EffectKey -> Owner -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Relay -> Eng m Relay
singleEventFx dx ev key@(EffectKey kind _) owner source mv eff relay = case effectOf dx key >>= \cn -> condSpec cn (ownPrefix kind) ev >>= hsBody of
  Nothing -> pure relay
  Just body -> do
    b <- get
    singleBodyFx dx ev body key owner (holderOf b owner) source mv eff relay

-- | The Pokemon an owner's callback is called with: the Pokemon itself, or for a side or field a placeholder (see
-- 'Ctx').
holderOf :: Battle -> Owner -> Actor
holderOf b owner = case owner of
  OwnMon a -> a
  OwnSide p -> activeActor p b
  OwnSlot p -> activeActor p b -- slice 9e: `this.active[target]`, the Pokemon in the slot
  OwnField -> activeActor P1 b

-- | The part of @singleEvent@ after finding the callback. @holder@ is the target the callback is called with: the
-- owner for a Pokemon's effect, the Pokemon a side's condition is collected for in @fieldEvent@.
singleBody :: MonadEngine m => Dex -> EventId -> Body -> EffectKey -> Owner -> Actor -> Maybe Actor -> Maybe MoveData -> Relay -> Eng m Relay
singleBody dx ev body key owner holder source mv = singleBodyFx dx ev body key owner holder source mv Nothing

singleBodyFx :: MonadEngine m => Dex -> EventId -> Body -> EffectKey -> Owner -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Relay -> Eng m Relay
singleBodyFx dx ev body key owner holder source mv eff relay = do
  b0 <- get
  let m = monOf b0 holder
      off = case (key, owner) of
        (EffectKey EffStatus _, OwnMon _) -> not (isJust (effectState m key)) -- it's changed; call it off
        -- battle.ts 614: `eventid !== 'Start' && eventid !== 'TakeItem' && eventid !== 'SetAbility'`
        -- (slice 10 base: `target.ignoringItem()`, 'ignoringItem'; SetAbility is exempt too, as Ability Shield's own handler needs)
        (EffectKey EffItem _, OwnMon _) -> ev /= EvStart && ev /= EvTakeItem && ev /= EvSetAbility && ignoringItem dx b0 m
        -- battle.ts 609-612: `eventid === 'SwitchIn' && effect.effectType === 'Ability' && effect.flags['breakable'] &&
        -- this.suppressingAbility(target)`; 621: `eventid !== 'End' && effect.effectType === 'Ability' && target.ignoringAbility()`
        (EffectKey EffAbility _, OwnMon _) ->
          (ev == EvSwitchIn && maybe False cnBreakable (effectOf dx key) && suppressingAbility dx b0 holder)
            || (ev /= EvEnd && ignoringAbility dx b0 holder)
        -- battle.ts 624-627: a weather's callbacks other than FieldStart, FieldResidual and FieldEnd while the weather is
        -- suppressed (Air Lock, Cloud Nine; 'suppressingWeather' is always false here)
        (EffectKey EffWeather _, _) -> ev /= EvStart && ev /= EvResidual && ev /= EvEnd && suppressingWeather dx b0
        _ -> False
  if off
    then pure relay
    else do
      Res out _ <- runBody dx body (Ctx holder owner key source mv baseMod eff False holder) relay
      pure (case out of Replace r -> r; _ -> relay)

-- | @battle.eachEvent@ (battle.ts 470), for @Update@, @BeforeTurn@, @Weather@ and @WeatherChange@: speed-sort the active Pokemon by their cached
-- @speed@ (ties are shuffled) and run the event on each.
eachEvent :: MonadEngine m => Dex -> EventId -> Eng m ()
eachEvent dx = eachEventFx dx Nothing

-- | slice 10d. 'eachEvent' with the effect it passes on: `if (!effect && this.effect) effect = this.effect` (battle.ts 472), then `runEvent(eventid, pokemon, null,
-- effect, relayVar)` for each Pokemon. The weather's @onFieldResidual@ is the running effect for @Weather@, which Rain Dish and Ice Body read as @effect.id@.
eachEventFx :: MonadEngine m => Dex -> Maybe EffectKey -> EventId -> Eng m ()
eachEventFx dx eff ev = do
  b <- get
  let speedOf a = monSpeed (monOf b a)
  actives <- speedSortWith (\x y -> compare (speedOf y) (speedOf x)) (getAllActive False b)
  forM_ actives $ \a -> runEventEff dx eff ev a Nothing Nothing RNone
  -- `if (eventid === 'Weather' && this.gen >= 7) this.eachEvent('Update')` (battle.ts 477)
  when (ev == EvWeather) (eachEvent dx EvUpdate)

-- | @battle.fieldEvent@ (battle.ts 489-577), for @Residual@ and @SwitchIn@. The handlers of the field, then of each
-- side and of each Pokemon in play (fainted ones too: they still take part in the sort, and are skipped when
-- run) are collected, sorted by @comparePriority@ and run one at a time, each followed by @resolveFaints()@.
--
-- Collected as Showdown does (489-512), field first, then side by side, p1 first: the field's own @onField<Event>@
-- callbacks (with the duration key for @Residual@), then for each side its own @onSide<Event>@ callbacks, then for
-- each Pokemon in play its @onAny@ (SwitchIn), and, for the Pokemon in @targets@, its own handlers (status before
-- volatiles), the side's, the field's and the format's plain @on<Event>@ with that Pokemon as @customHolder@ (so
-- they sort at its speed, and have no duration key and no @end@). That second collection is how hazards run: gen 9
-- has no @EntryHazard@ event, so each hazard is a side condition with @onSwitchIn@. @effectOrder@ enters a key only
-- for @SwitchIn@ (@resolvePriority@); a Pokemon's hazards tie on everything else, so the order they were set decides.
-- A handler of a fainted Pokemon is skipped. For @Residual@ a state with a duration and an @end@ counts it down
-- first and the effect ends at 0 (flinch, duration 1, is removed here), skipping the faint resolution of that
-- handler. A handler whose effect is no longer in place is skipped (a hazard absorbed by an earlier switch-in): for
-- a side condition the state is compared by its @effectOrder@, unique to each creation. When a faint ends the battle
-- the remaining handlers do not run.
-- For a Pokemon's effect and for the field, "in place" is checked by presence of the effect id, where Showdown compares the state object itself (battle.ts ~530-561). An
-- effect removed and re-added within one fieldEvent would run here and not in Showdown; no handler of Gen 9 removes and re-adds an effect during Residual or SwitchIn.
-- @targets@ restricts the Pokemon whose own handlers run (@SwitchIn@: the switchers); @onAnySwitchIn@ handlers
-- of every Pokemon in play are collected regardless.
fieldEvent :: MonadEngine m => Dex -> EventId -> Maybe [Actor] -> Eng m ()
fieldEvent dx = fieldEventWith dx Nothing

-- | slice 9e. The hit of a future move's @onEnd@ (@trySpreadMoveHit@ of the stored move from the stored source on the Pokemon in the slot), which the turn
-- loop gives to the Residual event: the dispatcher sits below the move pipeline and cannot run it ('RFutureMoveDue').
type FutureHit m = Actor -> Actor -> MoveData -> Eng m ()

-- | 'fieldEvent' with the future move's hit. Slot conditions are collected with the Pokemon in the slot (@findPokemonEventHandlers@) and, as battle.ts 518-520 has it,
-- a fainted holder's handlers are skipped unless the state is a slot condition's. A slot condition's state is not checked to be in place (537-560 test a
-- Side target only when it is no slot condition), and it has no duration to count down.
fieldEventWith :: MonadEngine m => Dex -> Maybe (FutureHit m) -> EventId -> Maybe [Actor] -> Eng m ()
fieldEventWith dx futureHit ev targets = do
  b <- get
  let byDuration = ev == EvResidual
      inTargets a = maybe True (a `elem`) targets
      perActive p a =
        (if ev == EvSwitchIn then pokemonHandlers dx b False PAny ev a else [])
          ++ ( if inTargets a
                 then
                   pokemonHandlers dx b byDuration POwn ev a
                     ++ sideHandlers dx b False (Custom a) ev p
                     ++ fieldHandlers dx b False (Custom a) ev
                     ++ battleHandlers b ev
                 else []
             )
      handlers =
        fieldHandlers dx b byDuration Owned ev
          ++ concat
            [ sideHandlers dx b byDuration Owned ev p ++ [h | sHasActive s, h <- perActive p (activeActor p b)]
            | p <- [P1, P2]
            , let s = sideOf p b
            ]
  sorted <- sortHandlers ev handlers
  run sorted
  where
    run [] = pure ()
    run (h : rest) = do
      b <- get
      let key = hKey h
          owner = hOwner h
          -- `(handler.effectHolder as Pokemon).fainted`
          -- (slice 9e: `if (!(handler.state?.isSlotCondition)) continue`: a slot condition's handler runs for a fainted holder)
          fainted = not (isSlotOwner owner) && maybe False (monFainted . monOf b) (hHolder h)
          current = ownerState b owner key
          -- battle.ts 535-560: the state object is still where it was. A side condition is compared by its
          -- effectOrder, unique to each creation; a Pokemon's effect by id. A field state is checked only once it has a
          -- target (548-561; docs/handlers.md "A field state gains a target"): before that the callback runs
          -- whatever has become of the state. The bit is the live state's, or the collected one's when it is gone.
          -- The target bit ('esHasTarget', set where runEvent runs a field state's callback, below) is implemented
          -- but unverified: removing the line that sets it leaves every recorded trace passing. It only matters when a
          -- weather or terrain state is replaced or removed while one of its handlers is still queued in the same
          -- fieldEvent, and no weather or terrain has a SwitchIn handler and nothing sets one during Residual; their
          -- subOrders (5 and 0) do not depend on it.
          -- Showdown compares the state object itself for a Pokemon's effect (an effect removed and re-added
          -- in one fieldEvent would pass here) and for a field state with a target (a weather cleared and set again
          -- with the same id would pass here; clearWeather also resets the same object in place, so it would pass there
          -- too).
          hasTarget = maybe (hHasTarget h) esHasTarget current
          inPlace = case (current, owner) of
            (Just st, OwnSide _) -> esOrder st == hStateOrder h
            (_, OwnSlot _) -> True -- slice 9e: battle.ts 546: no in-place check for a slot condition
            (_, OwnField) | not hasTarget -> True
            (Just _, _) -> True
            (Nothing, _) -> False
          -- `handler.state.duration`: the live state while it is in place, else the object as it was collected
          liveDuration = case current of
            Just st | inPlace -> esDuration st
            _ -> hDuration h
      if fainted
        then run rest
        else
          if ev == EvResidual && hEnd h && liveDuration /= 0
            then do
              -- handler.state.duration--: only an object still in place changes anything; a stale copy only counts
              let d = liveDuration - 1
              case current of
                Just st | inPlace -> modify' (setOwnerState owner key st {esDuration = d})
                _ -> pure ()
              if d == 0
                then do
                  -- `handler.end.call(effectHolder, effect.id)`: removes by id whatever is there now, then `continue`
                  endEffect owner key
                  ended <- gets ((/= Ongoing) . bResult)
                  unless ended (run rest)
                else afterCount h inPlace rest
            else afterCount h inPlace rest
    -- the in-place check (battle.ts 535-560), then the callback
    afterCount h inPlace rest
      | not inPlace = run rest
      | otherwise = callback h >> after rest
    -- `if (handler.callback) singleEvent(...)`: the effect holder is the target (the side's condition collected for a
    -- Pokemon is called with that Pokemon)
    callback h = forM_ (hsBody (hSpec h)) $ \body -> do
      b <- get
      r <- singleBody dx ev body (hKey h) (hOwner h) (fromMaybe (holderOf b (hOwner h)) (hHolder h)) Nothing Nothing RNone
      -- ESCAPE HATCH: futuremove (slice 9e). futuremove's onResidual returned: `target.side.removeSlotCondition(getAtSlot(targetSlot), 'futuremove')`, whose
      -- onEnd makes the hit
      case (r, hOwner h, hKey h) of
        (RFutureMoveDue, OwnSlot sp, EffectKey _ ci) -> void (removeSlotConditionWith futureHit dx sp ci)
        _ -> pure ()
    after rest = do
      resolveFaints dx False True -- this.resolveFaints() (checkWin defaults to true)
      ended <- gets ((/= Ongoing) . bResult)
      unless ended (run rest)
    isSlotOwner o = case o of OwnSlot _ -> True; _ -> False
    endEffect owner key = case (owner, key) of
      -- pokemon.clearStatus: `if (!this.hp || !this.status) return false`, then clears whatever status it has now
      (OwnMon holder, EffectKey EffStatus _) -> modify' (modifyMon holder (\x -> if monHp x > 0 then clearStatus dx x else x))
      -- pokemon.removeVolatile: `if (!this.hp) return false`, then by id (false when it is not there)
      -- (slice 9d: through the @End@ event, which lockedmove's, twoturnmove's and the charge moves' volatiles run; the other volatiles' @End@ only
      -- logs, so the plain removal they had is the same)
      (OwnMon holder, EffectKey EffVolatile i) -> when (i >= fromEnum (minBound :: CondId) && i <= fromEnum (maxBound :: CondId)) (void (removeVolatileEnd dx holder (toEnum i)))
      (OwnSide p, EffectKey EffSideCond i) -> void (removeSideCondition dx p i)
      (OwnSlot p, EffectKey EffSlotCond i) -> void (removeSlotConditionWith futureHit dx p i) -- slice 9e (a slot condition has no duration: never reached)
      (OwnField, EffectKey EffWeather _) -> clearWeather dx
      (OwnField, EffectKey EffTerrain _) -> clearTerrain dx
      (OwnField, _) -> removePseudoWeather dx key
      _ -> pure () -- abilities and items have no duration, so never end here

-- ---------------------------------------------------------------------------
-- slice 9i: the Mirror Herb's item state

-- | The accumulated @effectState.boosts@ of a Mirror Herb (items.ts 4168), in the order its stats were first added, as an item state holds them.
-- The design gives an effect two integer keys, and a table of up to seven stages with an order needs more, so it is packed: 'esB' is -1 for no
-- table (Showdown's absent key, or `{}`: `ready` is never set then), else the count of stats in bits 0-2 and the stat indices in order,
-- 3 bits each, from bit 3; 'esA' holds each stat's total in 6 bits at its index. A total is the sum of the positive stage changes of the boosts
-- the foe made since the item last fired: below 64 for any play of a battle (a stage moves at most 12 between two firings, and the herb
-- fires after every move and at the end of every turn).
mirrorBoostsOf :: EffectState -> [(BoostStat, Int)]
mirrorBoostsOf st
  | esB st < 0 = []
  | otherwise =
      [ (mirrorStatOf ix, (esA st `shiftR` (6 * ix)) .&. 63)
      | k <- [0 .. (esB st .&. 7) - 1]
      , let ix = (esB st `shiftR` (3 + 3 * k)) .&. 7
      ]

-- | The state with this table (empty: the absent key).
mirrorPack :: [(BoostStat, Int)] -> EffectState -> EffectState
mirrorPack [] st = st {esA = -1, esB = -1}
mirrorPack table st =
  st { esA = foldl' (.|.) 0 [min 63 v `shiftL` (6 * mirrorStatIx s) | (s, v) <- table]
     , esB = length table .|. foldl' (.|.) 0 [mirrorStatIx s `shiftL` (3 + 3 * k) | (k, (s, _)) <- zip [0 ..] table] }

mirrorStatIx :: BoostStat -> Int
mirrorStatIx s = case s of
  BAtk -> 0
  BDef -> 1
  BSpa -> 2
  BSpd -> 3
  BSpe -> 4
  BAccuracy -> 5
  BEvasion -> 6

mirrorStatOf :: Int -> BoostStat
mirrorStatOf i = case i of
  0 -> BAtk
  1 -> BDef
  2 -> BSpa
  3 -> BSpd
  4 -> BSpe
  5 -> BAccuracy
  _ -> BEvasion

-- ---------------------------------------------------------------------------
-- Handler bodies

runBody :: MonadEngine m => Dex -> Body -> Ctx -> Relay -> Eng m Res
runBody dx body !c relay = case body of
  -- pokemon.useItem() when every condition holds (the seeds)
  BRule (RUseItem conds) -> do
    b <- get
    let m = monOf b (cHolder c)
        holds cond = case cond of
          CTerrain ids -> maybe False (`elem` ids) (effectiveTerrain b)
          CMoveType _ -> False
          CHolderHpAtMost x y -> monHp m * y <= monMaxHp m * x
          CWeather ids -> maybe False (`elem` ids) (effectiveWeatherOf dx b (cHolder c))
    when (all holds conds) (void (useItem dx (cHolder c) (Just (cKey c))))
    pure (Res Keep (cMod c))
  -- chainModify(n, d) of the event's modifier when every condition holds
  BRule (RChainModify n d conds) -> do
    b <- get
    let m = monOf b (cHolder c)
        holds cond = case cond of
          CMoveType t -> maybe False ((== t) . mvType) (cMove c)
          CHolderHpAtMost x y -> monHp m * y <= monMaxHp m * x
          -- `pokemon.effectiveWeather()` (swiftswim, chlorophyll, slushrush) or `field.isWeather(...)` (sandrush), which
          -- differ only for Utility Umbrella (unsupported)
          CWeather ids -> maybe False (`elem` ids) (effectiveWeatherOf dx b (cHolder c))
          CTerrain ids -> maybe False (`elem` ids) (effectiveTerrain b)
    let !out = Res Keep (if all holds conds then chainModify (bFormat b) (cMod c) (n, d) else cMod c)
    pure out
  BConst r -> pure (Res (Replace r) (cMod c))
  BNative n -> runNative dx n c relay

-- | The named handlers (data/conditions.ts). Damage is @battle.damage(n)@: @clampIntRange(n, 1)@ of the floored
-- amount, with the Pokemon as its own target and no source.
runNative :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative dx n !c relay = do
  let holder = cHolder c
      keep = pure (Res Keep (cMod c))
      returning o = pure (Res o (cMod c))
      -- `this.damage(n)` of the holder's own handler: the holder is the target, the event has no source, and the effect is the
      -- running one (`effect ||= this.effect`, battle.ts 2252)
      damageKeep amount = damageMon dx holder Nothing Nothing (Just (cKey c)) amount >> keep
  b0 <- get
  let m = monOf b0 holder
      fmt = bFormat b0
  let boots = hasItemNamed dx b0 (dxItHeavydutyboots dx) m
      -- slice 7e: the choicelock volatile of the holder
      lockKey = EffectKey EffVolatile (fromEnum CChoiceLock)
      lockedMove = maybe (-1) esA (effectState m lockKey)
      dropLock = modify' (modifyMon holder (\x -> if monHp x > 0 then removeVolatile dx (fromEnum CChoiceLock) x else x))
      -- `isGrounded() && !isSemiInvulnerable()` of the holder (the event's target: the Pokemon being hit or statused, or
      -- the attacker of a BasePower event)
      groundedHolder = isGrounded dx b0 holder && not (isSemiInvulnerable m)
  case n of
    -- brn, par, psn, frz onStart: `this.add('-status', ...)` only
    -- (mustrecharge.onStart, conditions.ts 374-376: `-mustrecharge`)
    -- (shellsidearm.onHit and onAfterSubDamage: their `-hint` is emitted where the move's own events run, 'moveOwnHitOwn' and 'moveAfterSubDamage')
    NShellSideArmHint -> keep
    NLogOnly -> do
      when (cKey c == EffectKey EffVolatile (fromEnum CMustRecharge)) (emit (MMustRecharge (identOf b0 holder)))
      -- (chillyreception.onBeforeMove, data/moves.ts 2414-2418: for Chilly Reception itself, `-prepare`, the user, the move's name and `[premajor]`)
      -- (owntempo.onHit, abilities.ts 3155-3160: a move whose own volatile is confusion: `-immune`, the holder, `confusion` and `[from] ability: Own Tempo`)
      when (cKey c == EffectKey EffAbility (M.findWithDefault (-1) "owntempo" (dxAbilityIx dx)) && maybe False (\mv -> EConfuse `elem` mrOnHit (mvRule mv)) (cMove c)) $
        emit (MImmune (identOf b0 holder) [Bare (ECond CConfusion)] [TFrom (abilityFull dx "owntempo")])
      when (cKey c == EffectKey EffVolatile (fromEnum CChillyReception) && maybe False ((== "chillyreception") . mvId) (cMove c)) $
        emit (MPrepare (identOf b0 holder) [moveBare dx "chillyreception"] [TPremajor])
      -- (the abilities whose onStart only announces itself, and Frisk's item lines: 'announceMsgs')
      emitMsgs (announceMsgs dx b0 holder (cKey c))
      keep
    -- (a side, field, weather or terrain condition's start or end handler that only logs: data/moves.ts @condition@ blocks, data/conditions.ts)
    -- (a volatile's onStart that adds `-singleturn` or `-singlemove` for its Pokemon)
    NActivateOwn -> activateOwn c >> keep
    NActivateLog t -> emit (MActivate (Just (identOf b0 holder)) [effNamed dx t] []) >> keep
    NSingleTurnLog t -> emit (MSingleTurn (identOf b0 holder) [effNamed dx t] []) >> keep
    NSingleMoveLog t silent -> emit (MSingleMove (identOf b0 holder) [effNamed dx t] [TSilent | silent]) >> keep
    NFieldLog start -> emitMsgs (fieldLogMsgs dx b0 (cKey c) (cOwner c) (cSource c) (cEffect c) start) >> keep
    -- brn.onResidual: this.damage(pokemon.baseMaxhp / 16)
    NBrnResidual -> damageKeep (max 1 (monMaxHp m `quot` 16))
    -- psn.onResidual: this.damage(pokemon.baseMaxhp / 8)
    NPsnResidual -> damageKeep (max 1 (monMaxHp m `quot` 8))
    -- tox.onStart and tox.onSwitchIn: this.effectState.stage = 0
    NToxStart -> setStage holder 0 >> keep
    NToxSwitchIn -> setStage holder 0 >> keep
    -- tox.onResidual: `if (stage < 15) stage++`; damage(clampIntRange(baseMaxhp / 16, 1) * stage)
    NToxResidual -> do
      let stage0 = esA (monStatusState m)
          stage = if stage0 < 15 then stage0 + 1 else stage0
      setStage holder stage
      void (damageMon dx holder Nothing Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16) * stage))
      keep
    -- par.onModifySpe: spe = finalModify(spe); floor(spe * 50 / 100), unless `pokemon.hasAbility('quickfeet')` (slice 10a: the halving is skipped, the finalModify is not)
    NParModifySpe -> case relay of
      RInt spe ->
        let (v, md) = if hasAbility dx b0 holder (dxAbQuickfeet dx) then finalModify fmt spe (cMod c) else parSpe fmt (cMod c) spe
         in pure (Res (Replace (RInt v)) md)
      _ -> keep
    -- par.onBeforeMove: `if (this.randomChance(1, 4)) { cant; return false }`
    NParBeforeMove -> do
      full <- randomChance 1 4
      when full (emit (MCant (identOf b0 holder) [statusEffect Par] []))
      returning (if full then stop else Keep)
    -- frz.onBeforeMove: a defrost move returns (it thaws in ModifyMove), except Burn Up from a user that is not a Fire type (conditions.ts 98: `move.flags['defrost'] &&
    -- !(move.id === 'burnup' && !pokemon.hasType('Fire'))`, slice 10z: Burn Up is accepted); else randomChance(1, 5) cures the status and lets the move go on, and failing it is `cant`
    NFrzBeforeMove
      | defrost && not (maybe False (`isMove` dxMvBurnup dx) (cMove c) && not (hasTypeId dx (dxTyFire dx) m)) -> keep
      | otherwise -> do
          thawed <- randomChance 1 5
          if thawed then void (cureStatus dx holder) >> keep else emit (MCant (identOf b0 holder) [statusEffect Frz] []) >> returning stop
    -- frz.onModifyMove: `if (move.flags['defrost']) { this.add('-curestatus', pokemon, 'frz', `[from] move: ${move}`); pokemon.clearStatus() }` (conditions.ts 106-110)
    NFrzModifyMove -> do
      when defrost $ do
        forM_ (cMove c) (\mv -> emit (MCureStatus (identOf b0 holder) Frz [TFrom (Full (EMove (mvIx mv)))]))
        modify' (modifyMon holder (\x -> if monHp x > 0 then clearStatus dx x else x))
      keep
    -- frz.onAfterMoveSecondary: `if (move.thawsTarget) target.cureStatus()`
    NFrzAfterMoveSecondary -> do
      when (maybe False (mrThawsTarget . mvRule) (cMove c)) (void (cureStatus dx holder))
      keep
    -- frz.onDamagingHit: a damaging Fire move cures the target (`move.id !== 'polarflare'`, which has handlers
    -- and is not supported)
    NFrzDamagingHit -> do
      when (maybe False (\mv -> typeIsId (mvType mv) (dxTyFire dx)) (cMove c)) (void (cureStatus dx holder))
      keep
    -- flinch.onBeforeMove (conditions.ts 201-206): `cant`, `this.runEvent('Flinch', pokemon)` (slice 10 base: Steadfast listens), return false
    NFlinchBeforeMove -> do
      emit (MCant (identOf b0 holder) [Bare (ECond CFlinch)] [])
      void (runEvent dx EvFlinch holder Nothing Nothing RNone)
      returning stop
    -- data/abilities.ts technician.onBasePower: `basePowerAfterMultiplier = this.modify(basePower, this.event.modifier)`;
    -- `if (basePowerAfterMultiplier <= 60) return this.chainModify(1.5)`
    -- powerspot.onAllyBasePower (abilities.ts 3415-3420), battery's (344-349, Special moves only): `attacker !== this.effectState.target` -> chainModify([5325, 4096]). The event's
    -- target is the attacker. `alliesAndSelf()` of a benched attacker (the user of a Future Sight that has switched out) is its side's active Pokemon, so the holder boosts it.
    NPowerSpotBasePower | cTarget c /= holder -> chained (5325, 4096)
                        | otherwise -> keep
    NBatteryBasePower | cTarget c /= holder, Just mv <- cMove c, not (mvPhysical mv), not (mvStatus mv) -> chained (5325, 4096)
                      | otherwise -> keep
    NTechnician -> case relay of
      RInt bp | modify fmt bp (cMod c) <= 60 -> pure (Res Keep (chainModify fmt (cMod c) (3, 2)))
      _ -> keep
    -- data/items.ts wiseglasses.onBasePower: `move.category === 'Special'` -> chainModify([4505, 4096])
    NWiseGlasses
      | Just mv <- cMove c, not (mvPhysical mv), not (mvStatus mv) -> chained (4505, 4096)
      | otherwise -> keep
    -- expertbelt.onModifyDamage(damage, source, target, move): `move && target.getMoveHitData(move).typeMod > 0`
    -- -> chainModify([4915, 4096]); the target is the event's source (the defender), whose hit data holds the
    -- clamped effectiveness 'typeMod'
    NExpertBelt -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just d) | hitTypeMod dx b d mv > 0 -> chained (4915, 4096) -- (slice 9a: 'hitTypeMod', 0 against an intact Disguise)
        _ -> keep
    -- filter, solidrock, prismarmor .onSourceModifyDamage(damage, source, target, move): the holder is the target
    -- (the event's source): `typeMod > 0` -> chainModify(0.75)
    NFilterLike -> case cMove c of
      Just mv | hitTypeMod dx b0 holder mv > 0 -> chained (3, 4) -- (slice 9a: 'hitTypeMod')
      _ -> keep
    -- The moves' own @onBasePower@ (run by 'runEventOnEffect': the holder is the attacker, the event's target, and the
    -- source the defender, as in the move's `onBasePower(basePower, pokemon, target)`).
    -- facade: `pokemon.status && pokemon.status !== 'slp'` -> chainModify(2) (slice 9b: a sleeping user does not get it)
    NFacadePower | monStatus m /= StatusNone && monStatus m /= StatusSlp -> chained (2, 1)
    -- slice 10h. retaliate (data/moves.ts 15000-15005): `pokemon.side.faintedLastTurn` (a Pokemon of the user's side fainted during the last turn) -> chainModify(2)
    NRetaliatePower | sFaintedLastTurn (sideOf (playerOf holder) b0) /= -1 -> chained (2, 1)
    -- slice 10x. fusionbolt (data/moves.ts 6368-6373), fusionflare (6387-6392): `this.lastSuccessfulMoveThisTurn === 'fusionflare'` (respectively 'fusionbolt') ->
    -- chainModify(2). The battle's field, written after each chosen move's `useMove` ('Engine.Turn.runMovePrio') and reset at `endTurn`.
    NFusionPower | Just mv <- cMove c
                 , knownId (if isMove mv (dxMvFusionbolt dx) then dxMvFusionflare dx else dxMvFusionbolt dx) == Just (bLastSuccessfulMoveThisTurn b0) -> chained (2, 1)
    -- psyblade: `this.field.isTerrain('electricterrain')` -> chainModify(1.5)
    NPsybladePower -> do
      b <- get
      if terrainIs dx b [dxFcElectricterrain dx] then chained (3, 2) else keep
    -- expandingforce: `this.field.isTerrain('psychicterrain') && source.isGrounded()` -> chainModify(1.5)
    NExpandingForcePower -> do
      b <- get
      if terrainIs dx b [dxFcPsychicterrain dx] && isGrounded dx b holder then chained (3, 2) else keep
    -- slice 9g. mistyexplosion: `this.field.isTerrain('mistyterrain') && source.isGrounded()` -> chainModify(1.5)
    NMistyExplosionPower -> do
      b <- get
      if terrainIs dx b [dxFcMistyterrain dx] && isGrounded dx b holder then chained (3, 2) else keep
    -- ficklebeam: `if (this.randomChance(3, 10))` -> chainModify(2). The draw is made when this handler runs, at its place in
    -- the sorted BasePower handlers, after the crit roll (getDamage 1698-1708)
    NFickleBeamPower -> do
      hit <- randomChance 3 10
      -- (data/moves.ts 5233-5237: `this.attrLastMove('[anim] Fickle Beam All Out')`, then `-activate`)
      when hit (attrLastMove [TAnim AnimFickleBeamAllOut] >> emitB (\bF -> MActivate (Just (identOf bF holder)) [moveFull dx "ficklebeam"] []))
      if hit then chained (2, 1) else keep
    -- venoshock, barbbarrage: `target.status === 'psn' || target.status === 'tox'` -> chainModify(2)
    NVenoshockPower -> do
      b <- get
      case cSource c of
        Just d | monStatus (monOf b d) `elem` [StatusPsn, StatusTox] -> chained (2, 1)
        _ -> keep
    -- brine: `target.hp * 2 <= target.maxhp` -> chainModify(2)
    NBrinePower -> do
      b <- get
      case cSource c of
        Just d | let td = monOf b d, monHp td * 2 <= monMaxHp td -> chained (2, 1)
        _ -> keep
    -- The moves' other handlers are not run through here: basePowerCallback and damageCallback are called directly
    -- ('basePowerCallback', 'damageCallback'), ModifyType, ModifyMove and TryHit by 'singleMoveEvent', Effectiveness by
    -- 'Engine.Damage.moveTypeMod', ModifyPriority by 'movePriorityEvent'.
    NFacadePower -> keep
    NFusionPower -> keep
    NWeightPower -> keep
    NHeavySlamPower -> keep
    NHexPower -> keep
    NStoredPower -> keep
    NAcrobaticsPower -> keep
    NRisingVoltagePower -> keep
    NDynamaxTryHit -> keep
    NExpandingForceModifyMove -> keep
    NRainAccuracyModifyMove -> keep
    NBlizzardModifyMove -> keep
    NBleakwindModifyMove -> keep
    NWeatherBallType -> keep
    NWeatherBallModifyMove -> keep
    NTerrainPulseType -> keep
    NTerrainPulseModifyMove -> keep
    NIvyCudgelType -> keep
    NFreezeDryEffectiveness -> keep
    NFlyingPressEffectiveness -> keep
    NGrassyGlidePriority -> keep
    NHalfHpDamage -> keep
    -- the moves' onHit bodies are run by 'moveOwnHit'
    NWeatherHeal -> keep
    NShoreUpHeal -> keep
    NHealCureStatus -> keep
    NStrengthSapHit -> keep
    NPainSplitHit -> keep
    -- roost.condition.onType is applied by 'Engine.Damage.monTypes' at every read of the types, not run here
    -- roost.onStart(target): `if (target.terastallized) { ...; return false }`, else only a message
    NRoostStart -> if monTerastallized m
      then do
        -- (data/moves.ts 15451: a Terastallized Flying type gets `-hint`, before the failure)
        when (hasTypeId dx (dxTyFlying dx) m) (emit (MHint "If a Terastallized Pokemon uses Roost, it remains Flying-type."))
        returning stop
      else emit (MSingleTurn (identOf b0 holder) [moveFull dx "roost"] []) >> keep -- (data/moves.ts 15455)
    NRoostType -> keep
    -- slice 7b: substitute's move bodies are run by 'moveStatusTryHit' and 'moveOwnHit'
    NSubstituteTryHit -> keep
    NSubstituteHit -> keep
    -- substitute.condition.onStart(target, source, effect): `this.effectState.hp = Math.floor(target.maxhp / 4)` (the state's 'esA'); then (data/moves.ts
    -- 18342-18345; slice 9c: partial trapping exists) `if (target.volatiles['partiallytrapped'])` it is deleted (no End event), so a Substitute frees the Pokemon.
    NSubstituteStart -> do
      -- (the `-start` line, `[from] move: Shed Tail` for that move, and the `-end` of the trap that goes, `[partiallytrapped]` and `[silent]` with the move that made it)
      emit (MStart' (identOf b0 holder) [effText dx "Substitute"] [TFrom (Full (EMove (mvIx mv))) | Just mv <- [cMove c], mvId mv == "shedtail"])
      forM_ (trapMoveOf m) (\tm -> emit (MEnd (identOf b0 holder) [bareMove dx tm] [TPartiallyTrapped, TSilent]))
      modify' (modifyMon holder (\x -> x {monVolatiles = SV.map (\v@(Volatile j st) -> if j == fromEnum CSubstitute then Volatile j st {esA = monMaxHp x `quot` 4} else v) (monVolatiles x)}))
      modify' (modifyMon holder (removeVolatile dx (fromEnum CPartiallyTrapped)))
      keep
    -- ESCAPE HATCH: substitute. condition.onTryPrimaryHit(target, source, move) (data/moves.ts 18348-18381), the test:
    -- `if (target === source || move.flags['bypasssub'] || move.infiltrates) return;` (slice 8e: Infiltrator sets `infiltrates`).
    -- Otherwise the damage is worked out where getDamage lives ('Engine.Turn.hitSubstitute'): a damaging move's hit goes to the
    -- Substitute (HIT_SUBSTITUTE, 0: RInt 0), a move with no base power finds `getDamage` undefined and fails (`-fail`, null: RBool False).
    NSubstituteTryPrimaryHit -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | src /= holder, not (mrBypassSub (mvRule mv)), not (mvInfiltrates mv) -> returning (Replace (if mvStatus mv then RBool False else RInt 0))
      _ -> keep
    -- slice 8c. The holder is the event's target (`onTryHit(target, source, move)`, `onDamage(damage, target, source, effect)`), the
    -- source is the attacker. Each TryHit body returns null (a stop) to block the hit; the log lines are not modelled.
    -- goodasgold.onTryHit (data/abilities.ts 1631): `move.category === 'Status' && target !== source`.
    -- Magic Bounce reflects a status move first (it runs at priority 2) and the reflected use comes back through here (slice 8g's set bounces
    -- reflectable moves at a Good as Gold user); Mold Breaker (breakable) is 'skipped' in the dispatcher by 'suppressingAbility'.
    NGoodAsGoldTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | mvStatus mv, src /= holder -> immuneFrom c holder >> returning stop
      _ -> keep
    -- waterabsorb.onTryHit (5365): `target !== source && move.type === 'Water'` -> `this.heal(target.baseMaxhp / 4)` (battle.heal:
    -- an amount of at most 1 is 1, then truncated; it heals nothing at full HP and the move is blocked either way), null.
    -- (slice 9 base: through 'battleHeal': target the event's target (the holder), source the event's source, effect the running ability)
    NWaterAbsorbTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | src /= holder, typeIsId (mvType mv) (dxTyWater dx) -> do
        healed <- battleHeal dx holder (Just src) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 4))
        unless healed (immuneFrom c holder)
        returning stop
      _ -> keep
    -- sapsipper.onTryHit (4024, priority 1): `target !== source && move.type === 'Grass'` -> `this.boost({atk: 1})` (battle.boost's defaults:
    -- the event's target and source, and the running effect, the ability), null whether or not the boost happened
    NSapSipperTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | src /= holder, typeIsId (mvType mv) (dxTyGrass dx) -> do
        done <- boostMon dx (Just src) (Just mv) (Just (cKey c)) holder [(BAtk, 1)]
        unless done (immuneFrom c holder)
        returning stop
      _ -> keep
    -- sapsipper.onAllyTryHitSide(target, source, move): `source === this.effectState.target || !target.isAlly(source)` returns. The event
    -- is 'TryHitSide' for a move on a side, whose target is the Pokemon the move is aimed at; in singles the holder is the only ally of
    -- that target (alliesAndSelf), and the source is either the holder (returns) or the foe (not an ally: returns). Never acts here.
    -- LATENT, unreachable in singles: `this.boost({atk: 1}, this.effectState.target)` for a Grass move on an ally's side (doubles).
    NSapSipperAllyTryHitSide -> keep
    -- soundproof.onTryHit (4437): `target !== source && move.flags['sound']`; onAllyTryHitSide only logs `-immune`
    NSoundproofTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | src /= holder, mrSound (mvRule mv) -> immuneFrom c holder >> returning stop
      _ -> keep
    -- (abilities.ts 4442-4448: for a sound move on the side of an ally, `-immune` for the holder, and the move goes on)
    NSoundproofAllyTryHitSide -> do
      when (maybe False (mrSound . mvRule) (cMove c)) (immuneFrom c holder)
      keep
    -- bulletproof.onTryHit (480): `move.flags['bullet']` (no source test: a move on the user does not run TryHit)
    NBulletproofTryHit -> case cMove c of
      Just mv | mrBullet (mvRule mv) -> immuneFrom c holder >> returning stop
      _ -> keep
    -- sturdy.onTryHit (4674): `move.ohko` -> null (abilities.ts 4675-4678): the OHKO moves are accepted (slice 10f)
    -- (slice 10f: Fissure, Guillotine and Horn Drill are accepted: the move's own `ohko` test)
    NSturdyTryHit -> if maybe False ((/= NoOhko) . mrOhko . mvRule) (cMove c) then immuneFrom c holder >> returning stop else keep
    -- sturdy.onDamage (priority -30; data/abilities.ts 4680-4686): `target.hp === target.maxhp && damage >= target.hp && effect?.effectType
    -- === 'Move'` -> `target.hp - 1`. It runs after Endure's (-10), so an Endure that already left 1 HP leaves nothing to save.
    NSturdyDamage -> case (cEffect c, relay) of
      (Just (EffectKey EffMove _), RInt d) | monHp m == monMaxHp m, d >= monHp m -> do
        emit (MAbility (identOf b0 holder) [effText dx "Sturdy"] []) -- (abilities.ts 4684: `-ability`, the holder and Sturdy)
        returning (Replace (RInt (monHp m - 1)))
      _ -> keep
    -- magicguard.onDamage (2466): `effect.effectType !== 'Move'` -> false. Every damageMon site passes its cause (a status, an item, a side
    -- condition, a weather, 'EffRecoil', a volatile: none is a Move), so it blocks them all; directDamage (Struggle's recoil, Substitute's
    -- cost) runs no Damage event and is not blocked.
    -- Rough Skin's and Iron Barbs' damage has the ability as its effect and Rocky Helmet's has the item (neither is a move), so Magic Guard
    -- blocks both; slice 8g's set meets Magic Guard with each.
    NMagicGuardDamage -> case cEffect c of
      Just (EffectKey EffMove _) -> keep
      -- (`if (effect.effectType === 'Ability') this.add('-activate', source, 'ability: ' + effect.name)`: the damage's source, which holds that ability)
      Just (EffectKey EffAbility ai) -> do
        forM_ (cSource c) (\src -> emitB (\bF -> MActivate (Just (identOf bF src)) [Full (EAbility ai)] []))
        returning stop
      _ -> returning stop
    -- poisonheal.onDamage (3332, priority 1): `effect.id === 'psn' || effect.id === 'tox'` -> `this.heal(target.baseMaxhp / 8)`, false
    NPoisonHealDamage -> case cEffect c of
      -- (slice 9 base: `this.heal` through 'battleHeal': the target and source of the Damage event, the running ability as the effect)
      Just (EffectKey EffStatus i) | i == fromEnum CPsn || i == fromEnum CTox -> do
        void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 8)))
        returning stop
      _ -> keep
    -- sweetveil.onAllySetStatus (4788): `status.id === 'slp'` -> null; onAllyTryAddVolatile: `status.id === 'yawn'` -> null. The holder is
    -- the target's ally (or the target itself).
    -- (slice 9b: sleep comes from Rest, which `setStatus('slp')` hands to this handler; Yawn is not accepted (Sleep Moves Clause), so the second never runs.)
    -- (abilities.ts: `return null`, after `-block`)
    NSweetVeilSetStatus -> if relay == RText "slp" then veilBlock c >> returning (Replace RNull) else keep
    NSweetVeilTryAddVolatile -> if relay == RText "yawn" then veilBlock c >> returning stop else keep
    -- slice 4c: the moves' own bodies are run by 'moveAfterHit', 'moveOwnHit', 'moveFieldHit', 'moveTryHit', 'moveTry' and
    -- 'singleMoveEvent', each at its own call site
    NHazardSweepAfterHit -> keep
    NIceSpinnerAfterHit -> keep
    NCeaselessEdgeAfterHit -> keep
    NStoneAxeAfterHit -> keep
    -- the move's own onAfterSubDamage: run by 'moveAfterSubDamage'
    NAfterSubDamage -> keep
    NDefogHit -> keep
    NTidyUpHit -> keep
    NClearSmogHit -> keep
    NCourtChangeHitField -> keep
    NHazeHitField -> keep
    NScreenBreakTryHit -> keep
    NRagingBullType -> keep
    NAuroraVeilTry -> keep
    -- slice 7a: stall. onStart `this.effectState.counter = 3`; the counter is the state's esA
    NStallStart -> setState c (\st -> st {esA = 3}) >> keep
    -- stall.onStallMove(pokemon): `const counter = this.effectState.counter || 1; const success = this.randomChance(1, counter);
    -- if (!success) delete pokemon.volatiles['stall']; return success` (data/conditions.ts 451-459). randomChance(1, d) is
    -- `random(d) < 1`, one draw of range [0, d) (prng.ts 115), the same as 'randomChance' here
    NStallStallMove -> do
      st <- gets (\b -> ownerState b (cOwner c) (cKey c))
      let counter = case st of Just x | esA x /= 0 -> esA x; _ -> 1
      ok <- randomChance 1 counter
      unless ok (modify' (modifyMon holder (removeVolatile dx (fromEnum CStall))))
      returning (Replace (RBool ok))
    -- stall.onRestart: `if (counter < counterMax (729)) counter *= 3; duration = 2` (data/conditions.ts 460-465)
    NStallRestart -> setState c (\st -> st {esA = if esA st < 729 then esA st * 3 else esA st, esDuration = 2}) >> keep
    -- the moves' own onPrepareHit and onHit are run by 'movePrepareHit' and 'moveOwnHitResult'
    NStallPrepareHit -> keep
    NStallHit -> keep
    -- protect.condition.onTryHit(target, source, move) (data/moves.ts 13989-14004): `if (this.checkMoveBypassesProtect(move, source,
    -- target)) return;` lets a move without the protect flag through (`runEvent('HitProtect')` has no listener: Unseen Fist is not
    -- in this version, and Piercing Drill is not supported); otherwise the hit is blocked with NOT_FAIL (''), a falsy value
    -- that is not `false`. (The `lockedmove` reset is for Outrage and the like: not supported.)
    -- Protective Pads ('checkMoveMakesContact'), Unseen Fist and the moves with @breaksProtect@ (Feint, Phantom Force, Shadow Force, Hyperspace Hole and Fury: 'Engine.Turn')
    -- are handled where they act; Outrage's lockedmove reset is in 'protectBlock'.
    NProtectTryHit -> protectBlock Nothing
    NSpikyShieldTryHit -> protectBlock (Just (\src srcM -> void (damageMon dx src (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp srcM `quot` 8)))))
    -- (slice 8d: `source.trySetStatus('psn', target)`: the holder is the source, which Synchronize reads.) slice 9b: the source effect is the move
    -- `this.dex.getActiveMove('Baneful Bunker')` (data/moves.ts 1021), whose effectType is Move: Poison Puppeteer's `effect.effectType !== 'Move'`
    -- lets a Pecharunt's attacker that touched the bunker be confused
    NBanefulBunkerTryHit -> protectBlock (Just (\src _ -> void (trySetStatusFx dx src Psn (Just holder) moveCause)))
    -- slice 10f. burningbulwark.condition.onTryHit(target, source, move) (data/moves.ts 202-250), priority 3: Protect's block and Outrage reset, and a contact attacker is
    -- burned by `source.trySetStatus('brn', target, this.dex.getActiveMove('Burning Bulwark'))`: the holder is the source of the status and the move the effect, as for
    -- Baneful Bunker. (Its `onHit` is for Z and Max moves only: 'NInertZMaxHit'.)
    -- Unlike Protect it does not block a Status move: `this.checkMoveBypassesProtect(move, source, target, false)` (`blockStatus` false, battle.ts 1314-1316) returns true for one,
    -- so Stun Spore and Thunder Wave go through (King's Shield, Obstruct and Silk Trap are the same)
    NBurningBulwarkTryHit | maybe False mvStatus (cMove c) -> keep
    NBurningBulwarkTryHit -> protectBlock (Just (\src _ -> void (trySetStatusFx dx src Brn (Just holder) moveCause)))
    NInertZMaxHit -> keep
    -- endure.condition.onDamage(damage, target, source, effect): `if (effect?.effectType === 'Move' && damage >= target.hp)` the
    -- damage becomes `target.hp - 1` (data/moves.ts 4834-4839)
    NEndureDamage -> case (cEffect c, relay) of
      (Just (EffectKey EffMove _), RInt d) | d >= monHp m -> activateTarget c (moveFull dx "endure") >> returning (Replace (RInt (monHp m - 1)))
      _ -> keep
    -- slice 6a: run by 'moveTry', 'moveOwnHit' and 'movePriorityCharge'
    NTeleportTry -> keep
    -- slice 7d: run by 'moveTry'
    NSuckerPunchTry -> keep
    -- slice 9g: run by 'moveTry', 'moveFail', 'moveStatusTryHit', 'moveOwnHitResult', 'singleMoveEvent' and 'moveAfterMove'
    NFirstImpressionTry -> keep
    NUpperHandTry -> keep
    NCrashMoveFail -> keep
    NSteelBeamMoveFail -> keep
    NBellyDrumHit -> keep
    NTakeHeartHit -> keep
    NClangorousTry -> keep
    NClangorousTryHit -> keep
    NClangorousHit -> keep
    NGrowthModifyMove -> keep
    NSparklingAriaAfterMove -> keep
    NPartingShotHit -> keep
    NChillyReceptionCharge -> keep
    -- slice 9f: the moves' callbacks are called directly ('moveBeforeTurn', 'damageCallback', 'moveTry', 'moveTryImmunity', 'basePowerCallback',
    -- 'singleMoveEvent')
    NCounterBeforeTurn -> keep
    NCounterDamage -> keep
    NCounterTry -> keep
    NEndeavorDamage -> keep
    NEndeavorTryImmunity -> keep
    NPaybackPower -> keep
    NFailedMovePower -> keep
    NAvalanchePower -> keep
    NEruptionPower -> keep
    NElectroBallPower -> keep
    NBeatUpPower -> keep
    NBeatUpModifyMove -> keep
    NTripleAxelPower -> keep
    -- slice 10j: the moves' callbacks are called directly ('basePowerCallback', 'damageCallback', 'moveTry', 'moveTryImmunity', 'moveOwnHitResult', 'singleMoveEvent',
    -- 'moveSecondaryHit', 'moveAfterSecondarySelf'); lashout, collisioncourse, electrodrift and falseswipe run through the events below
    NAssurancePower -> keep
    NCrushGripPower -> keep
    NHardPressPower -> keep
    NFlailPower -> keep
    NGyroBallPower -> keep
    NPledgeBasePower -> keep
    NPledgeNoop -> keep
    NAfterYouHit -> keep
    NDarkVoidTry -> keep
    NComeuppanceTry -> keep
    NComeuppanceDamage -> keep
    NFinalGambitDamage -> keep
    NFellStingerAfterMoveSecondarySelf -> keep
    NFilletAwayTry -> keep
    NFilletAwayHit -> keep
    NFloralHealingHit -> keep
    NHealPulseHit -> keep
    NJudgmentType -> keep
    NDreamEaterTryImmunity -> keep
    NEerieSpellSecondaryHit -> keep
    NDireClawSecondaryHit -> keep
    -- collisioncourse.onBasePower, electrodrift.onBasePower (data/moves.ts 2628, 4616): `target.runEffectiveness(move) > 0` -> chainModify([5461, 4096]). The holder is
    -- the attacker and the event's source the target ('hitTypeMod' is `getMoveHitData(move).typeMod`, which `getDamage` took from `runEffectiveness`: Disguise's 0 included)
    NSuperEffectivePower -> case (cMove c, cSource c) of
      (Just mv, Just d) | hitTypeMod dx b0 d mv > 0 -> chained (5461, 4096)
      _ -> keep
    -- lashout.onBasePower(basePower, source) (10055): `source.statsLoweredThisTurn` -> chainModify(2)
    NLashOutPower | monStatsLoweredThisTurn m -> chained (2, 1)
                  | otherwise -> keep
    -- falseswipe.onDamage(damage, target, source, effect) (5145, onDamagePriority -20): `if (damage >= target.hp) return target.hp - 1`. A 0 ends the event ('runSorted'): a target
    -- at 1 HP takes 0
    NFalseSwipeDamage -> case relay of
      RInt d | d >= monHp m -> returning (Replace (RInt (monHp m - 1)))
      _ -> keep
    -- counter.condition.onStart, mirrorcoat.condition.onStart (2998, 12001): `this.effectState.slot = null; this.effectState.damage = 0`
    -- (the state's 'esB' = -1 for null and 'esA' = 0)
    NCounterStart -> setState c (\st -> st {esA = 0, esB = -1}) >> keep
    -- counter.condition.onDamagingHit(damage, target, source, move) (3010-3015), mirrorcoat's (12013-12018): `if (!source.isAlly(target) &&
    -- this.getCategory(move) === 'Physical')` (Counter; 'Special' for Mirror Coat): `slot = source.getSlot(); damage = 2 * damage`. In singles the
    -- source is never an ally. The event's relay value is the hit's damage; the last hit of a multi-hit move wins. The slot is the source's
    -- side (the state's 'esB', never -1 once set)
    NCounterDamagingHit -> case (cMove c, cSource c, relay) of
      (Just mv, Just src, RInt dmg)
        | not (mvStatus mv)
        , mvPhysical mv == (cKey c == EffectKey EffVolatile (fromEnum CCounter)) ->
            setState c (\st -> st {esA = 2 * dmg, esB = playerIx (playerOf src)}) >> keep
      _ -> keep
    -- regenerator.onSwitchOut(pokemon): `pokemon.heal(pokemon.baseMaxhp / 3)`. Pokemon.heal (pokemon.ts 1662-1672), not battle.heal: no
    -- TryHeal or Heal event. It needs HP, truncates the amount and does nothing at full HP ('healMon'). It stays direct (slice 9 base).
    NRegeneratorSwitchOut -> modify' (healMon holder (monMaxHp m `quot` 3)) >> keep
    -- naturalcure.onSwitchOut(pokemon): `if (!pokemon.status) return; ... pokemon.clearStatus()` (pokemon.ts 1777: needs HP and a
    -- status; setStatus('') runs no End event, and the sleep's Nightmare is not supported). With no status it returns before anything is cleared: a
    -- Pokemon that Rest put to sleep and a Lum Berry woke keeps the `time` and `startTime` that Rest wrote after the cure (moves.ts 14988-14994).
    -- (abilities.ts 2878-2884: in singles `showCure` is true: `-curestatus` with the ability and `[silent]`, then `clearStatus()`)
    NNaturalCureSwitchOut -> do
      forM_ ((,) <$> statusIdOf (monStatus m) <*> effectNameOf (cKey c)) (\(st, ab) -> emit (MCureStatus (identOf b0 holder) st [TFrom ab, TSilent]))
      when (monHp m > 0 && monStatus m /= StatusNone) (modify' (modifyMon holder (clearStatus dx)))
      keep
    -- ejectbutton.onAfterMoveSecondary(target, source, move) (items.ts 1692-1716)
    -- slice 9e: `!move.flags['futuremove']`: the hit of a Future Sight does not eject its target (the delayed hit runs this event too)
    NEjectButtonAfterMoveSecondary -> do
      b <- get
      case (cSource c, cMove c) of
        (Just src, Just mv)
          | src /= holder, monHp m > 0, not (mvStatus mv), not (mrFutureMove (mvRule mv))
          , canSwitch b (playerOf holder) > 0
          , not (monForceSwitchFlag m)
          , not (switchForcedAny b) -> do
              -- `target.switchFlag = true; if (target.useItem()) source.switchFlag = false; else target.switchFlag = false`
              modify' (modifyMon holder (\x -> x {monSwitchFlag = SwitchForced}))
              used <- useItem dx holder (Just (cKey c))
              if used
                then modify' (modifyMon src (\x -> x {monSwitchFlag = NoSwitch}))
                else modify' (modifyMon holder (\x -> x {monSwitchFlag = NoSwitch}))
              keep
        _ -> keep
    -- ejectpack.onAfterBoost(boost, pokemon) (items.ts 1722-1730): `if (this.effectState.eject || this.activeMove?.id === 'partingshot')
    -- return;` then any negative stage of the capped table sets `eject`. The active move is the event's move argument ('boostMon')
    NEjectPackAfterBoost
      | RBoosts caps <- relay, not (ejectSet m), maybe True (not . (`isMove` dxMvPartingshot dx)) (cMove c), any ((< 0) . snd) caps -> do
          setEject 1
          keep
      | otherwise -> keep
    -- ejectpack.onAnySwitchIn, onAnyAfterMove and onResidual (items.ts 1733-1755): `if (!this.effectState.eject) return;
    -- this.effectState.target.useItem(); delete this.effectState.eject;`. The holder is the Pokemon the state belongs to; the item's state
    -- is gone when useItem used it up, and the deletion then has nothing to act on
    NEjectPackTrigger -> do
      when (ejectSet m) $ do
        void (useItem dx holder (Just (cKey c)))
        setEject (-1)
      keep
    -- ejectpack.onUseItem(item, pokemon) (items.ts 1756-1763): false when the side cannot switch or any active Pokemon has
    -- `switchFlag === true` (a second Eject Pack triggered by the same move, an Eject Button). LATENT, unreachable in singles: the commanding
    -- and commanded volatiles (Tatsugiri, Dondozo) exist only in doubles (abilities.ts 613).
    NEjectPackUseItem -> do
      b <- get
      if canSwitch b (playerOf holder) == 0 || switchForcedAny b then returning stop else keep
    -- ejectpack.onUse(pokemon): `pokemon.switchFlag = true`
    NEjectPackUse -> modify' (modifyMon holder (\x -> x {monSwitchFlag = SwitchForced})) >> keep
    -- ejectpack.onEnd(): `delete this.effectState.eject` (on switch-out and faint)
    NEjectPackEnd -> setEject (-1) >> keep
    -- redcard.onAfterMoveSecondary(target, source, move) (items.ts 5170-5188)
    NRedCardAfterMoveSecondary -> do
      b <- get
      case (cSource c, cMove c) of
        (Just src, Just mv)
          | src /= holder, let sm = monOf b src, monHp sm > 0, monHp m > 0, not (mvStatus mv)
          , monActive sm, canSwitch b (playerOf src) > 0
          , not (monForceSwitchFlag sm), not (monForceSwitchFlag m) -> do
              -- the item is used up even when the attacker cannot be forced out; then `runEvent('DragOut', source, target, move)`
              used <- useItemFrom dx holder (Just src) (Just (cKey c))
              when used $ do
                r <- runEvent dx EvDragOut src (Just holder) (Just mv) RNone
                when (relayTruthy r) (modify' (modifyMon src (\x -> x {monForceSwitchFlag = True})))
              keep
        _ -> keep
    -- leftovers.onResidual: this.heal(pokemon.baseMaxhp / 16); battle.heal turns an amount in (0, 1] into 1 and
    -- truncates, so the amount is floor(maxhp / 16), at least 1
    -- (slice 9 base: `this.heal(amount)` from a Residual callback through 'battleHeal': the Pokemon is the event's target, there is no source, and
    -- the running item is the effect)
    NLeftovers -> void (battleHeal dx holder Nothing Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16))) >> keep
    -- blacksludge.onResidual: a Poison-type heals baseMaxhp / 16, anything else takes this.damage(baseMaxhp / 8)
    NBlackSludge
      | hasTypeId dx (dxTyPoison dx) m -> void (battleHeal dx holder Nothing Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16))) >> keep
      | otherwise -> damageKeep (max 1 (monMaxHp m `quot` 8))
    -- lifeorb.onAfterMoveSecondarySelf(source, target, move): `source && source !== target && move &&
    -- move.category !== 'Status' && !source.forceSwitchFlag` -> this.damage(source.baseMaxhp / 10, source, source,
    -- lifeorb); the holder is the user, and the move category is never Status where the event is run (a
    -- damaging move). A Red Card on the target sets the user's forceSwitchFlag (slice 6c) before this event runs, and
    -- then no recoil is taken: the user is dragged out at the action tail
    NLifeOrbRecoil
      | Just mv <- cMove c, not (mvStatus mv), cSource c /= Just holder, not (monForceSwitchFlag m) ->
          void (damageMon dx holder (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 10))) >> keep
      | otherwise -> keep
    -- rockyhelmet.onDamagingHit(damage, target, source, move): `this.checkMoveMakesContact(move, source, target)`
    -- (no Protective Pads) -> this.damage(source.baseMaxhp / 6, source, target); the source is the attacker
    NRockyHelmet -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just src) | checkMoveMakesContact dx b mv src ->
          void (damageMon dx src (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp (monOf b src) `quot` 6))) >> keep
        _ -> keep
    -- flameorb, toxicorb .onResidual: pokemon.trySetStatus('brn' / 'tox', pokemon)
    -- (slice 8d: the holder is its own source, so Synchronize does not answer; the effect is the item)
    NFlameOrb -> void (trySetStatusFx dx holder Brn (Just holder) (Just (cKey c))) >> keep
    NToxicOrb -> void (trySetStatusFx dx holder Tox (Just holder) (Just (cKey c))) >> keep
    -- assaultvest.onDisableMove: every Status move except Me First is disabled (pokemon.disableMove)
    NAssaultVestDisable -> do
      modify' (modifyMon holder (disableSlots disableStatus))
      keep
    -- slice 7e. choiceband, choicescarf, choicespecs .onStart(pokemon): `pokemon.removeVolatile('choicelock')` (needs HP)
    NChoiceItemStart -> do
      modify' (modifyMon holder (\x -> if monHp x > 0 then removeVolatile dx (fromEnum CChoiceLock) x else x))
      keep
    -- the same items' .onModifyMove(move, pokemon): `pokemon.addVolatile('choicelock')`. The volatile's onStart reads
    -- `this.activeMove.id` (the move being used, which is the event's move here), so the move is recorded once the volatile has
    -- been added; with the volatile already present addVolatile fails and choicelock has no onRestart, so the lock never moves.
    -- (slice 8f: `this.activeMove.hasBounced` makes onStart return false (conditions.ts 329), so a move Magic Bounce sent back locks its user
    -- into nothing: the volatile is added and removed again at once, or, with a lock already in place, not added at all. The move in
    -- use is the event's move. `sourceEffect === 'snatch'`, which does the same, needs Snatch: LATENT, unreachable in singles, isNonstandard Past.)
    -- Struggle records no Dex index (-1): the lock is gone at the next endTurn (`hasMove('struggle')` is false).
    NChoiceItemModifyMove
      | maybe False mvHasBounced (cMove c) -> keep
      | otherwise -> do
          added <- addVolatile dx holder CChoiceLock
          when added $ forM_ (cMove c) $ \mv ->
            modify' (modifyMon holder (\x -> maybe x (\st -> setEffectState lockKey st {esA = mvIx mv} x)
              (effectState x lockKey)))
          keep
    NChoiceLockStart -> keep
    -- choicelock.onBeforeMove(pokemon, target, move): a holder whose item is not a Choice item drops the lock and the move goes on;
    -- otherwise a move other than the locked one and Struggle fails (`-fail`, no PP lost, returns false). The `ignoringItem` and
    -- `dynamax` exceptions cannot arise (no Klutz, Embargo, Magic Room or Dynamax is supported). The `-fail` path is not reached by any
    -- recorded trace: a locked holder is offered only its locked move, so it needs a move that the request did not offer.
    -- Encore's onOverrideAction (battle-actions.ts 277-287) swaps the encored move in before BeforeMove, so this `-fail` runs for the
    -- encored move (no PP lost, the lock kept). Slice 7f found no way to reach it with one active Pokemon a side: the lock is added in
    -- the same ModifyMove step that records the move as `lastMove`, so the move Encore names (the last move) is the locked move.
    -- slice 10g: `!pokemon.ignoringItem()` is live now (Klutz, Magic Room): a locked holder whose item is ignored may use another move
    NChoiceLockBeforeMove
      | not (isChoiceItem dx b0 m) -> dropLock >> keep
      -- (conditions.ts 340-346: `this.addMove('move', pokemon, move.name); this.attrLastMove('[still]')`, then `-fail`: a move line of its own, with no target)
      | Just mv <- cMove c, not (isMove mv (dxMvStruggle dx)), not (ignoringItem dx b0 m), knownId (mvIx mv) /= Just lockedMove ->
          emit (MMove (identOf b0 holder) (mvIx mv) TgtNone [TStill]) >> emit (MFail (identOf b0 holder) [] []) >> returning stop
      | otherwise -> keep
    -- choicelock.onDisableMove(pokemon): without a Choice item, or without the locked move among its slots, the lock goes;
    -- otherwise every other slot is disabled (pokemon.disableMove(id, false, sourceEffect))
    -- slice 10g: `if (pokemon.ignoringItem() || pokemon.volatiles['dynamax']) return` comes after the drop and before the disabling
    NChoiceLockDisableMove
      | not (isChoiceItem dx b0 m) || not (any ((== lockedMove) . msMove) (monMoves m)) -> dropLock >> keep
      | ignoringItem dx b0 m -> keep
      | otherwise -> do
          modify' (modifyMon holder (disableSlots ((/= lockedMove) . msMove)))
          keep
    -- stealthrock.onSwitchIn(pokemon): `if (pokemon.hasItem('heavydutyboots')) return;`, then
    -- typeMod = clampIntRange(pokemon.runEffectiveness(stealthrock), -6, 6) and this.damage(maxhp * 2 ** typeMod / 8),
    -- which spreadDamage floors and clamps to at least 1 (exact in integers: a power of two over 8)
    NStealthRockSwitchIn
      | boots -> keep
      | Just rock <- knownId (dxTyRock dx) -> do
          let tm = typeMod dx rock m
              dmg = if tm >= 0 then monMaxHp m * 2 ^ tm `quot` 8 else monMaxHp m `quot` (8 * 2 ^ negate tm)
          damageKeep (max 1 dmg)
      | otherwise -> keep
    -- spikes, toxicspikes onSideStart: this.effectState.layers = 1
    NLayerStart -> emitMsgs (fieldLogMsgs dx b0 (cKey c) (cOwner c) (cSource c) (cEffect c) True) >> setLayers 1 >> keep -- (`-sidestart` first: data/moves.ts 17520, 19769)
    -- spikes.onSideRestart: `if (this.effectState.layers >= 3) return false; layers++`
    NSpikesRestart -> restartLayers 3
    -- toxicspikes.onSideRestart: the same, at 2 layers
    NToxicSpikesRestart -> restartLayers 2
    -- spikes.onSwitchIn(pokemon): `if (!pokemon.isGrounded() || pokemon.hasItem('heavydutyboots')) return;`, then
    -- this.damage(damageAmounts[layers] * maxhp / 24) with damageAmounts [0, 3, 4, 6] (floored, at least 1)
    NSpikesSwitchIn
      | not (isGrounded dx b0 holder) || boots -> keep
      | otherwise -> do
          layers <- getLayers
          let amount = case layers of 1 -> 3; 2 -> 4; 3 -> 6; _ -> 0
          damageKeep (max 1 (amount * monMaxHp m `quot` 24))
    -- toxicspikes.onSwitchIn(pokemon): `if (!pokemon.isGrounded()) return;` a Poison type removes the condition
    -- (checked before Steel and the boots); Steel or Heavy-Duty Boots do nothing; else
    -- pokemon.trySetStatus('tox' at 2 layers or more, else 'psn', the foe's active Pokemon): a source with Corrosion
    -- is the only thing the source changes, and no supported ability is Corrosion
    NToxicSpikesSwitchIn
      | not (isGrounded dx b0 holder) -> keep
      | hasTypeId dx (dxTyPoison dx) m -> do
          let Actor p _ = holder
              EffectKey _ ci = cKey c
          -- (data/moves.ts 19780: `-sideend`, `move: Toxic Spikes`, `[of] pokemon`, then the removal)
          emit (MSideEnd (Side' p) (effNamed dx "move: Toxic Spikes") [TOf (identOf b0 holder)])
          void (removeSideCondition dx p ci)
          keep
      | hasTypeId dx (dxTySteel dx) m || boots -> keep
      | otherwise -> do
          layers <- getLayers
          -- (slice 8d: the source is the foe's active Pokemon and the effect Toxic Spikes, which Synchronize reads: `effect?.id === 'toxicspikes'`)
          let Actor hp' _ = holder
          b' <- get
          void (trySetStatusFx dx holder (if layers >= 2 then Tox else Psn) (Just (activeActor (other hp') b')) (Just (cKey c)))
          keep
    -- stickyweb.onSwitchIn(pokemon): `if (!pokemon.isGrounded() || pokemon.hasItem('heavydutyboots')) return;`, then
    -- this.boost({spe: -1}, pokemon, foe.active[0], stickyweb)
    NStickyWebSwitchIn
      | not (isGrounded dx b0 holder) || boots -> keep
      -- (the source is the foe's active Pokemon; no move is in use: the switch-in comes after the action tail's clearActiveMove or
      -- runPursuitActivation's, docs/handlers.md "6d: Eject Pack")
      | otherwise -> do
          activateTarget c (moveFull dx "stickyweb") -- (data/moves.ts 17958: `-activate`, the Pokemon, `move: Sticky Web`, before the boost)
          b <- get
          let Actor hp' _ = holder
          void (boostMon dx (Just (activeActor (other hp') b)) Nothing (Just (cKey c)) holder [(BSpe, -1)])
          keep
    -- reflect, lightscreen durationCallback(target, source, effect): `source?.hasItem('lightclay')` -> 8, else 5
    NLightClayDuration -> do
      b <- get
      duration (if maybe False (hasItemNamed dx b (dxItLightclay dx) . monOf b) (cSource c) then 8 else 5)
    -- tailwind durationCallback: 4 (6 with Persistent, which is not supported); trickroom durationCallback: 5 (7)
    NTailwindDuration -> duration 4
    NTrickRoomDuration -> duration 5
    -- reflect.onAnyModifyDamage(damage, source, target, move): `target !== source && this.effectState.target.hasAlly(target)
    -- && this.getCategory(move) === 'Physical'`, then `!target.getMoveHitData(move).crit && !move.infiltrates` ->
    -- chainModify(0.5) (activePerHalf is 1 in singles). The event is run with the attacker as its target and the defender
    -- as its source, so the handler's `source` is the attacker (the holder here) and its `target` the defender (the
    -- event's source). Slice 8e: a move with `infiltrates` (Infiltrator) is not weakened.
    NReflectDamage -> screenDamage True
    -- lightscreen.onAnyModifyDamage: the same for a Special move
    NLightScreenDamage -> screenDamage False
    -- auroraveil.onAnyModifyDamage(damage, source, target, move): `target !== source && this.effectState.target.hasAlly(target)`,
    -- then nothing when the defender's side has Reflect (Physical move) or Light Screen (Special move: Reflect's turn first), else
    -- `!target.getMoveHitData(move).crit && !move.infiltrates` -> chainModify(0.5). Reflect and Light Screen do the halving
    -- themselves, so the veil adds nothing on top of them.
    NAuroraVeilDamage -> case (cMove c, cSource c, cOwner c) of
      (Just mv, Just defender@(Actor dp _), OwnSide sp)
        | defender /= cHolder c, dp == sp -> do
            b <- get
            let has name = any (\(CondEntry i _) -> i `elem` fieldIds dx [name]) (SV.toList (sConds (sideOf sp b)))
                covered = (has "reflect" && mvPhysical mv) || (has "lightscreen" && not (mvPhysical mv) && not (mvStatus mv))
            if covered || cCrit c || mvInfiltrates mv then pure (Res Keep (cMod c)) else chained (1, 2)
      _ -> pure (Res Keep (cMod c))
    -- trickroom.onFieldRestart: this.field.removePseudoWeather('trickroom'); it returns undefined, so the move succeeds
    NTrickRoomRestart -> removePseudoWeather dx (cKey c) >> keep
    -- sunnyday, raindance, sandstorm, snowscape durationCallback(source, effect): 8 when the source holds the weather's rock
    -- (heatrock, damprock, smoothrock, icyrock), else 5
    NWeatherDuration -> do
      b <- get
      let rock = case maybe "" cnId (effectOf dx (cKey c)) of
            "sunnyday" -> dxItHeatrock dx
            "raindance" -> dxItDamprock dx
            "sandstorm" -> dxItSmoothrock dx
            _ -> dxItIcyrock dx
      duration (if maybe False (hasItemNamed dx b rock . monOf b) (cSource c) then 8 else 5)
    -- onFieldResidual: `this.add('-weather', ..., '[upkeep]'); this.eachEvent('Weather')`. Sandstorm and snowscape do it
    -- `if (this.field.isWeather(own id))`
    NWeatherResidual -> weatherUpkeep dx c >> eachEventFx dx (Just (cKey c)) EvWeather >> keep
    NWeatherResidualIfActive -> do
      b <- get
      let EffectKey _ ci = cKey c
      weatherUpkeep dx c
      when (effectiveWeather dx b == Just ci) (eachEventFx dx (Just (cKey c)) EvWeather)
      keep
    -- sandstorm.onWeather(target): this.damage(target.baseMaxhp / 16). spreadDamage first asks
    -- `target.runStatusImmunity('sandstorm')` of a Weather effect (battle.ts 2133): Rock, Ground and Steel types, and
    -- the Immunity event (Sand Rush), skip it
    NSandstormWeather -> do
      damageKeep (max 1 (monMaxHp m `quot` 16))
    -- sandstorm.onModifySpD(spd, pokemon): `pokemon.hasType('Rock') && pokemon.effectiveWeather() === 'sandstorm'` ->
    -- this.modify(spd, 1.5) (a modify, not a chainModify: the stat itself changes)
    NSandstormSpD -> weatherStat "Rock"
    -- snowscape.onModifyDef(def, pokemon): the same for an Ice type
    NSnowscapeDef -> weatherStat "Ice"
    -- sunnyday.onWeatherModifyDamage(damage, attacker, defender, move): Hydro Steam by an attacker in sun, then
    -- `defender.effectiveWeather() !== 'sunnyday'` returns; Fire 1.5, Water 0.5
    NSunnyDayDamage -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just defender)
          | isMove mv (dxMvHydrosteam dx), ownWeather b holder -> chained (3, 2)
          | not (ownWeather b defender) -> keep
          | typeIsId (mvType mv) (dxTyFire dx) -> chained (3, 2)
          | typeIsId (mvType mv) (dxTyWater dx) -> chained (1, 2)
        _ -> keep
    -- raindance.onWeatherModifyDamage: Water 1.5, Fire 0.5 in rain
    NRainDanceDamage -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just defender)
          | not (ownWeather b defender) -> keep
          | typeIsId (mvType mv) (dxTyWater dx) -> chained (3, 2)
          | typeIsId (mvType mv) (dxTyFire dx) -> chained (1, 2)
        _ -> keep
    -- sunnyday.onImmunity(type, pokemon): in sun, freezing is blocked
    NSunnyDayImmunity -> do
      b <- get
      if relay == RText "frz" && ownWeather b holder then returning stop else keep
    -- sandrush.onImmunity(type, pokemon): `type === 'sandstorm'` -> false
    NSandRushImmunity -> if relay == RText "sandstorm" then returning stop else keep
    -- hydration.onResidual(pokemon): a status under rain (or Primordial Sea) -> pokemon.cureStatus()
    NHydration -> do
      b <- get
      let rainy = [dxFcRaindance dx, dxFcPrimordialsea dx]
      when (monStatus m /= StatusNone && maybe False (`elem` rainy) (effectiveWeatherOf dx b holder)) (activateOwn c >> void (cureStatus dx holder))
      keep
    -- electricterrain, grassyterrain, mistyterrain, psychicterrain durationCallback(source, effect): `source?.hasItem(
    -- 'terrainextender')` -> 8, else 5
    NTerrainDuration -> do
      b <- get
      duration (if maybe False (hasItemNamed dx b (dxItTerrainextender dx) . monOf b) (cSource c) then 8 else 5)
    -- electricterrain.onSetStatus(status, target, source, effect): `status.id === 'slp' && target.isGrounded() &&
    -- !target.isSemiInvulnerable()` -> false (no supported move or ability inflicts sleep)
    NElectricTerrainSetStatus
      | relay == RText "slp" && groundedHolder -> do
          -- (`effect.id === 'yawn' || (effect.effectType === 'Move' && !effect.secondaries)`: `-activate`, `move: Electric Terrain`)
          when (cEffect c == Just (EffectKey EffVolatile (fromEnum CYawn)) || (effectIsMove c && not (moveWithSecondaries c))) (activateTarget c (moveFull dx "electricterrain"))
          returning stop
      | otherwise -> keep
    -- electricterrain.onTryAddVolatile(status, target): a grounded target is protected from yawn (return null)
    NElectricTerrainTryAddVolatile
      | relay == RText "yawn" && groundedHolder -> activateTarget c (moveFull dx "electricterrain") >> returning stop
      | otherwise -> keep
    -- electricterrain.onBasePower(basePower, attacker, defender, move): an Electric move by a grounded attacker,
    -- chainModify([5325, 4096]); the event's target is the attacker
    NElectricTerrainPower -> moveTypePower "Electric" groundedHolder (5325, 4096)
    -- grassyterrain.onBasePower: earthquake, bulldoze and magnitude against a grounded defender (the event's source),
    -- chainModify(0.5) and return; else a Grass move by a grounded attacker, chainModify([5325, 4096])
    NGrassyTerrainPower -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just def)
          | any (isMove mv) [dxMvEarthquake dx, dxMvBulldoze dx, dxMvMagnitude dx], isGrounded dx b def, not (isSemiInvulnerable (monOf b def)) -> chained (1, 2)
        _ -> moveTypePower "Grass" (isGrounded dx b holder) (5325, 4096)
    -- grassyterrain.onResidual(pokemon): a grounded, not semi-invulnerable Pokemon heals baseMaxhp / 16 (this.heal: at
    -- least 1)
    NGrassyTerrainHeal -> do
      -- (slice 9 base: `this.heal(pokemon.baseMaxhp / 16, pokemon, pokemon)` (data/conditions.ts grassyterrain, moves.ts 7721): the Pokemon is both
      -- target and source, the terrain the effect)
      when groundedHolder (void (battleHeal dx holder (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16))))
      keep
    -- mistyterrain.onSetStatus(status, target, source, effect): a grounded target takes no status (return false)
    NMistyTerrainSetStatus
      | groundedHolder -> do
          -- (`effect && (effect.status || effect.id === 'yawn')`: `-activate`, `move: Misty Terrain`)
          when (effectHasStatus dx c || cEffect c == Just (EffectKey EffVolatile (fromEnum CYawn))) (activateTarget c (moveFull dx "mistyterrain"))
          returning stop
      | otherwise -> keep
    -- mistyterrain.onTryAddVolatile(status, target, source, effect): a grounded target takes no confusion (return null)
    NMistyTerrainTryAddVolatile
      | relay == RText "confusion" && groundedHolder -> do
          when (effectIsMove c && not (moveWithSecondaries c)) (activateTarget c (moveFull dx "mistyterrain"))
          returning stop
      | otherwise -> keep
    -- mistyterrain.onBasePower: a Dragon move against a grounded defender, chainModify(0.5)
    NMistyTerrainPower -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just def)
          | typeIsId (mvType mv) (dxTyDragon dx), isGrounded dx b def, not (isSemiInvulnerable (monOf b def)) -> chained (1, 2)
        _ -> keep
    -- psychicterrain.onTryHit(target, source, effect): `effect.priority <= 0.1 || effect.target === 'self'` returns; so
    -- does a semi-invulnerable or allied target and an ungrounded one; else the move is blocked (return null). The
    -- holder is the target and the source the user
    NPsychicTerrainTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | mvPriority mv <= 0 -> keep
        | isSemiInvulnerable m || src == holder -> keep
        | not (isGrounded dx b0 holder) -> do
            -- (data/moves.ts 14127-14130: an ungrounded target of a move whose own priority is above 0 gets the hint)
            when (mvIx mv >= 0 && mvPriority (moveData dx (mvIx mv)) > 0) (emit (MHint "Psychic Terrain doesn't affect airborne Pok\233mon."))
            keep
        | otherwise -> activateTarget c (moveFull dx "psychicterrain") >> returning stop
      _ -> keep
    -- psychicterrain.onBasePower: a Psychic move by a grounded attacker, chainModify([5325, 4096])
    NPsychicTerrainPower -> moveTypePower "Psychic" groundedHolder (5325, 4096)
    -- overcoat.onImmunity(type, pokemon): sandstorm, hail and powder are false
    NOvercoatImmunity -> if relay `elem` [RText "sandstorm", RText "hail", RText "powder"] then returning stop else keep
    -- overcoat.onTryHit(target, source, move): `move.flags['powder'] && target !== source &&
    -- this.dex.getImmunity('powder', target)` (the target is not naturally immune) -> return null
    NOvercoatTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | mrPowder (mvRule mv), src /= holder, not (typeImmuneTo dx "powder" m) -> do
        case cKey c of
          -- (safetygoggles.onTryHit, items.ts 5488-5492: `-activate`, the holder, `item: Safety Goggles`, the move's name)
          EffectKey EffItem _ -> emitB (\bF -> MActivate (Just (identOf bF holder)) (maybeToList (effectNameOf (cKey c)) ++ [moveBareIx dx (mvIx mv)]) [])
          _ -> immuneFrom c holder
        returning stop
      _ -> keep
    -- leafguard.onSetStatus(status, target, source, effect): in sun (or Desolate Land) any status fails
    NLeafGuardSetStatus -> do
      b <- get
      if inSun b holder then setStatusRefused dx c >> returning stop else keep
    -- leafguard.onTryAddVolatile(status, target): yawn fails in sun
    NLeafGuardTryAddVolatile -> do
      b <- get
      if relay == RText "yawn" && inSun b holder then immuneFrom c holder >> returning stop else keep
    -- protosynthesis, quarkdrive condition.onStart(pokemon, source, effect): `fromBooster` when the effect is Booster
    -- Energy, and `bestStat = pokemon.getBestStat(false, true)`: the first of atk, def, spa, spd, spe with the greatest
    -- stat after its stage (no stat modifier events), a tie going to the earlier
    NParadoxStart -> do
      b <- get
      let fromBooster = case cEffect c of
            Just (EffectKey EffItem i) -> i == dxItBoosterenergy dx
            _ -> False
      -- (`-activate`, `ability: Protosynthesis` or `Quark Drive`, with `[fromitem]` for a Booster Energy's)
      emit (MActivate (Just (identOf b holder)) [abilityFull dx (if cKey c == EffectKey EffVolatile (fromEnum CProtosynthesis) then "protosynthesis" else "quarkdrive")] [TFromItem | fromBooster])
      modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) st {esA = bestStatIx (wonderRoomActive dx b) (monOf b holder), esB = if fromBooster then 1 else 0} bb) (ownerState bb (cOwner c) (cKey c)))
      keep
    -- the five modifiers: `this.effectState.bestStat !== stat || pokemon.ignoringAbility()` returns; else
    -- chainModify([5325, 4096]), and 1.5 for Speed
    NParadoxAtk -> paradoxBoost 0 (5325, 4096)
    NParadoxDef -> paradoxBoost 1 (5325, 4096)
    NParadoxSpA -> paradoxBoost 2 (5325, 4096)
    NParadoxSpD -> paradoxBoost 3 (5325, 4096)
    NParadoxSpe -> paradoxBoost 4 (3, 2)
    -- unburden condition.onModifySpe(spe, pokemon): `!pokemon.item && !pokemon.ignoringAbility()` -> chainModify(2)
    NUnburdenSpe -> do
      b <- get
      if monItem m == noItem && not (ignoringAbility dx b holder) then chained (2, 1) else keep
    -- protosynthesis.onStart(pokemon): this.singleEvent('WeatherChange', this.effect, this.effectState, pokemon); the
    -- handler runs as the SwitchIn at priority -2
    NProtosynthesisStart -> singleEvent dx EvWeatherChange (cKey c) (cOwner c) Nothing Nothing RNone >> keep
    NQuarkDriveStart -> singleEvent dx EvTerrainChange (cKey c) (cOwner c) Nothing Nothing RNone >> keep
    -- protosynthesis.onWeatherChange(pokemon): `this.field.isWeather('sunnyday')` (not Utility Umbrella's) ->
    -- pokemon.addVolatile('protosynthesis') (the effect is the ability: no Booster Energy); else, a volatile that
    -- is not fromBooster -> pokemon.removeVolatile('protosynthesis')
    NProtosynthesisWeatherChange -> do
      b <- get
      let sun = knownId (dxFcSunnyday dx)
      if effectiveWeather dx b /= Nothing && effectiveWeather dx b == sun
        then void (addVolatileFx dx holder CProtosynthesis (Just (cKey c)))
        -- (`pokemon.removeVolatile('protosynthesis')` runs the volatile's End: `-end`, abilities.ts 3573)
        else unless (fromBoosterOf b holder CProtosynthesis) (void (removeVolatileEnd dx holder CProtosynthesis))
      keep
    -- quarkdrive.onTerrainChange(pokemon): the same with `this.field.isTerrain('electricterrain')`
    NQuarkDriveTerrainChange -> do
      b <- get
      let electric = knownId (dxFcElectricterrain dx)
      if effectiveTerrain b /= Nothing && effectiveTerrain b == electric
        then void (addVolatileFx dx holder CQuarkDrive (Just (cKey c)))
        else unless (fromBoosterOf b holder CQuarkDrive) (void (removeVolatileEnd dx holder CQuarkDrive))
      keep
    -- protosynthesis.onEnd, quarkdrive.onEnd(pokemon): `delete pokemon.volatiles[...]` (no End event for the volatile)
    -- (`this.add('-end', pokemon, 'Protosynthesis', '[silent]')` follows the delete, whether or not the volatile was there: abilities.ts 3529, 3665)
    NProtosynthesisEnd -> modify' (modifyMon holder (removeVolatile dx (fromEnum CProtosynthesis))) >> emit (MEnd (identOf b0 holder) [effText dx "Protosynthesis"] [TSilent]) >> keep
    NQuarkDriveEnd -> modify' (modifyMon holder (removeVolatile dx (fromEnum CQuarkDrive))) >> emit (MEnd (identOf b0 holder) [effText dx "Quark Drive"] [TSilent]) >> keep
    -- unburden.onAfterUseItem(item, pokemon): `pokemon !== this.effectState.target` returns (the event's holder is its
    -- target); else pokemon.addVolatile('unburden')
    NUnburdenAfterUseItem -> void (addVolatileFx dx holder CUnburden (Just (cKey c))) >> keep
    -- unburden.onEnd(pokemon): pokemon.removeVolatile('unburden') (a Pokemon with no HP keeps it: clearVolatile follows)
    NUnburdenEnd -> modify' (modifyMon holder (\x -> if monHp x > 0 then removeVolatile dx (fromEnum CUnburden) x else x)) >> keep
    -- boosterenergy.onTakeItem(item, source): `if (source.baseSpecies.tags.includes("Paradox")) return false`. The `source`
    -- parameter is the target of the event (the holder, in takeItem's runEvent; the Pokemon that would receive the item, in a
    -- singleEvent of Trick or Thief), which is the Ctx holder here.
    NBoosterTakeItem
      -- (slice 10x: `source.baseSpecies.tags`, which a Transform does not change: 'monBaseSpecies')
      | spParadox (speciesData dx (monBaseSpecies m)) -> returning stop
      | otherwise -> keep
    -- unburden.onTakeItem(item, pokemon): pokemon.addVolatile('unburden'). It runs whether or not the take then succeeds
    -- (a later handler may refuse, and Trick may fail after takeItem)
    NUnburdenTakeItem -> void (addVolatileFx dx holder CUnburden (Just (cKey c))) >> keep
    -- knockoff.onBasePower(basePower, source, target, move): `item = target.getItem()`; if
    -- singleEvent('TakeItem', item, target.itemState, target, target, move, item) is falsy, return; `if (item.id)`
    -- chainModify(1.5). Only the item's own onTakeItem is asked (no ability's: Unburden's would add its volatile)
    NKnockOffPower -> case cSource c of
      Just d -> do
        b <- get
        let ix = monItem (monOf b d)
        if ix == noItem
          then keep
          else do
            ok <- itemTakeEvent dx d d d ix (cMove c)
            if ok then chained (3, 2) else keep
      Nothing -> keep
    -- the other moves' bodies on items are run by their call sites ('moveAfterHit', 'moveOwnHit', 'moveTry',
    -- 'moveTryImmunity')
    NKnockOffAfterHit -> keep
    NTrickTryImmunity -> keep
    NTrickHit -> keep
    NThiefAfterHit -> keep
    NPoltergeistTry -> keep
    -- poltergeist.onTryHit is run by 'moveTryHit'
    NPoltergeistTryHit -> keep
    -- slice 9h: bugbite, recycle (moveOwnHit) and fling (Engine.Turn.useMoveWith, 'flingPrepare')
    NBugBiteHit -> keep
    NRecycleHit -> keep
    NFlingPrepareHit -> keep
    -- slice 10c: the moves' bodies that run at a call site ('moveTry', 'moveOwnHitOwn', 'moveFieldHit', 'moveOwnDisable')
    NIncinerateHit -> keep
    NBelchTry -> keep
    NBelchDisableMove -> keep
    NStuffCheeksTry -> keep
    NStuffCheeksDisableMove -> keep
    NStuffCheeksHit -> keep
    NTeatimeHitField -> keep
    -- slice 7c
    -- encore.onStart(target) (data/moves.ts 4741-4757): `let move = target.lastMove; if (!move || target.volatiles['dynamax']) return false`;
    -- `moveSlot = target.getMoveData(move.id)`; it fails for a `failencore` move, no slot for the move, or a slot with no PP (Struggle has
    -- no slot, and the flag); else `effectState.move = move.id` and, when `!this.queue.willMove(target)`, one more turn.
    NEncoreStart -> do
      b <- get
      let lm = monLastMove m
          slots = [ms | lm >= 0, ms <- SV.toList (monMoves m), msMove ms == lm]
      case slots of
        ms : _ | not (mrFailEncore (mvRule (moveData dx lm))), msPP ms > 0 -> do
          let extra = if isNothing (willMove b holder) then 1 else 0
          modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) st {esA = lm, esDuration = esDuration st + extra} bb) (ownerState bb (cOwner c) (cKey c)))
          keep
        _ -> returning stop
    -- encore.onOverrideAction(pokemon, target, move) (4758-4760): `if (move.id !== this.effectState.move) return this.effectState.move`
    NEncoreOverride -> do
      b <- get
      case (cMove c, esA <$> ownerState b (cOwner c) (cKey c)) of
        (Just mv, Just e) | e >= 0, mvId mv /= mvId (moveData dx e) -> returning (Replace (RText (mvId (moveData dx e))))
        _ -> keep
    -- encore.onResidual(target) (4762-4767), order 16: `moveSlot = target.getMoveData(this.effectState.move); if (!moveSlot || moveSlot.pp <= 0)
    -- target.removeVolatile('encore')`
    NEncoreResidual -> do
      b <- get
      let e = maybe (-1) esA (ownerState b (cOwner c) (cKey c))
      when (not (any (\ms -> msMove ms == e && msPP ms > 0) (monMoves m))) $
        void (removeVolatileEnd dx holder CEncore) -- (`target.removeVolatile('encore')`: the End line)
      keep
    -- encore.onDisableMove(pokemon) (4771-4780): `if (!this.effectState.move || !pokemon.hasMove(this.effectState.move)) return;` then every other
    -- slot is disabled
    NEncoreDisable -> do
      b <- get
      let e = maybe (-1) esA (ownerState b (cOwner c) (cKey c))
      when (e >= 0 && any ((== e) . msMove) (monMoves m)) $
        modify' (modifyMon holder (disableSlots ((/= e) . msMove)))
      keep
    -- taunt.onStart(target) (18989-18994): `if (target.activeTurns && !this.queue.willMove(target)) this.effectState.duration!++`
    NTauntStart -> do
      b <- get
      when (monActiveTurns m > 0 && isNothing (willMove b holder)) $
        modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) st {esDuration = esDuration st + 1} bb) (ownerState bb (cOwner c) (cKey c)))
      keep
    -- taunt.onBeforeMove(attacker, defender, move) (19000-19006), priority 5: a Status move other than Me First is `cant` and returns false
    -- (no Z or Max move is supported)
    NTauntBeforeMove -> case cMove c of
      Just mv | mvStatus mv, not (isMove mv (dxMvMefirst dx)) -> emit (MCant (identOf b0 holder) [moveFull dx "taunt", moveBareIx dx (mvIx mv)] []) >> returning stop
      _ -> keep
    -- taunt.onDisableMove(pokemon) (18996-19001): every Status move other than Me First is disabled
    NTauntDisable -> do
      modify' (modifyMon holder (disableSlots disableStatus))
      keep
    -- boosterenergy.onStart(pokemon): `this.effectState.started = true`, then its onUpdate
    NBoosterEnergyStart -> do
      modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) st {esA = 1} bb) (ownerState bb (cOwner c) (cKey c)))
      boosterUpdate
    NBoosterEnergyUpdate -> boosterUpdate
    -- grassysurge, psychicsurge, mistysurge, electricsurge.onStart(source): this.field.setTerrain(...)
    NGrassySurge -> setTerrainNamed (dxFcGrassyterrain dx)
    NPsychicSurge -> setTerrainNamed (dxFcPsychicterrain dx)
    NMistySurge -> setTerrainNamed (dxFcMistyterrain dx)
    NElectricSurge -> setTerrainNamed (dxFcElectricterrain dx)
    -- drought.onStart(source): `if (source.species.id === 'groudon' && source.item === 'redorb') return;`, then
    -- this.field.setWeather('sunnyday'); drizzle the same for Kyogre and a Blue Orb; neither orb is a supported item
    NDrought -> setWeatherNamed (dxFcSunnyday dx)
    NDrizzle -> setWeatherNamed (dxFcRaindance dx)
    NSandStream -> setWeatherNamed (dxFcSandstorm dx)
    NSnowWarning -> setWeatherNamed (dxFcSnowscape dx)
    -- toxicdebris.onDamagingHit(damage, target, source, move): `side = source.isAlly(target) ? source.side.foe :
    -- source.side` (singles: the attacker's side); a Physical move with no Toxic Spikes there, or fewer than 2
    -- layers, calls side.addSideCondition('toxicspikes', target)
    NToxicDebris -> do
      b <- get
      case (cMove c, cSource c, knownId (dxFcToxicspikes dx)) of
        (Just mv, Just (Actor sp _), Just ts)
          | mvPhysical mv
          , maybe True ((< 2) . esA) (ownerState b (OwnSide sp) (EffectKey EffSideCond ts)) ->
              activateOwn c >> void (addSideCondition dx sp ts holder) >> keep
        _ -> keep
    -- embodyaspectteal.onStart(pokemon) (data/abilities.ts 1225-1231): `pokemon.baseSpecies.name === 'Ogerpon-Teal-Tera' &&
    -- pokemon.terastallized && !this.effectState.embodied` -> embodied = true, boost({spe: 1}). baseSpecies is the species:
    -- only a Tera forme change (permanent, to this species) differs from it, and a fainted one is back to Ogerpon
    NEmbodyAspectTeal
      | monSpecies m == dxSpOgerpontealtera dx, monTerastallized m
      , esA (monAbilityState m) /= 1 -> do
          modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 1}}))
          void (boostMon dx Nothing Nothing (Just (cKey c)) holder [(BSpe, 1)]) >> keep
      | otherwise -> keep
    -- slice 9a. The other three Embody Aspects (data/abilities.ts 1197-1245): the same handler, for the Tera forme of their own mask
    -- (`pokemon.baseSpecies.name === 'Ogerpon-Cornerstone-Tera'` ...) and their own stat: Cornerstone Def, Hearthflame Atk, Wellspring SpD.
    NEmbodyAspectWellspring -> embodyAspect "ogerponwellspringtera" BSpd
    NEmbodyAspectCornerstone -> embodyAspect "ogerponcornerstonetera" BDef
    NEmbodyAspectHearthflame -> embodyAspect "ogerponhearthflametera" BAtk
    -- earthplate, splashplate .onTakeItem(item, pokemon, source) (data/items.ts 1469-1476): `(source?.baseSpecies.num === 493) ||
    -- pokemon.baseSpecies.num === 493` -> false. `pokemon` is the event's target (the holder here), `source` its source (the taker). Every Arceus
    -- forme has num 493, so its base species name is Arceus. (An unset source is the holder itself: takeItem's default.)
    -- (slice 10x: `baseSpecies`, which a Transform does not change: 'monBaseSpecies')
    NPlateTakeItem
      | baseArceus m || maybe False (baseArceus . monOf b0) (cSource c) -> returning stop
      | otherwise -> keep
    -- wellspringmask, cornerstonemask .onTakeItem(item, source) (1180-1184): `source.baseSpecies.baseSpecies === 'Ogerpon'` -> false. The
    -- handler's `source` is the event's target, the holder here, as for Booster Energy's.
    -- Fling and Bug Bite on a mask, plate, Soul Dew or Light Ball (Fling reads the item's `fling` data from the export): in the slice 9j set.
    -- (slice 10x: the species is `baseSpecies`, the Pokemon's own: 'monBaseSpecies'; the same for the mask's power, Soul Dew and Light Ball below, which a Transform leaves alone)
    NMaskTakeItem
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Ogerpon" -> returning stop
      | otherwise -> keep
    -- wellspringmask, cornerstonemask .onBasePower(basePower, user, target, move) (1174-1179): `user.baseSpecies.name.startsWith('Ogerpon-Wellspring')`
    -- -> chainModify([4915, 4096]). The name is the species id's (the forme and its Tera forme begin with it); no move check, so a status move
    -- never runs the event (BasePower is a damaging move's).
    NOgerponMaskPower -> case cKey c of
      EffectKey EffItem ix
        | ("ogerpon" <> T.dropEnd 4 (itemId dx ix)) `T.isPrefixOf` spId (speciesData dx (monBaseSpecies m)) -> chained (4915, 4096)
      _ -> keep
    -- souldew.onBasePower(basePower, user, target, move) (1155-1161): `move && (user.baseSpecies.num === 380 || user.baseSpecies.num === 381) &&
    -- (move.type === 'Psychic' || move.type === 'Dragon')` -> chainModify([4915, 4096]); Latias is 380, Latios 381
    NSoulDewPower
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) `elem` ["Latias", "Latios"]
      , Just mv <- cMove c, typeIsId (mvType mv) (dxTyPsychic dx) || typeIsId (mvType mv) (dxTyDragon dx) -> chained (4915, 4096)
      | otherwise -> keep
    -- lightball.onModifyAtk(atk, pokemon), onModifySpA (priority 1; 1207-1220): `pokemon.baseSpecies.baseSpecies === 'Pikachu'` -> chainModify(2)
    NLightBallModify
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Pikachu" -> chained (2, 1)
      | otherwise -> keep
    -- disguise.onDamage(damage, target, source, effect) (data/abilities.ts 970-977, priority 1): `effect?.effectType === 'Move' &&
    -- ['mimikyu', 'mimikyutotem'].includes(target.species.id)` -> `-activate`, `this.effectState.busted = true` (the ability state's esA, 1), return 0.
    -- A falsy 0 ends the event ('runEventFull'), so no later Damage handler (Sturdy, Berserk, ...) sees the hit; 'damageMon' deals nothing.
    -- Focus Sash's onDamage (full HP, damage >= HP) is another Damage handler of the same hit: its order against this one is items.ts's
    -- (read it in 9i). Weakness Policy's `typeMod > 0` reads 'hitTypeMod' (0 against an intact Disguise).
    -- Skill Swap and Worry Seed cannot change Disguise (`failskillswap`, `cantsuppress`).
    NDisguiseDamage -> case cEffect c of
      Just (EffectKey EffMove _) | mimikyu m -> do
        activateOwn c
        setState c (\st -> st {esA = 1})
        returning (Replace (RInt 0))
      _ -> keep
    -- disguise.onCriticalHit(target, source, move) (978-989): returns false (no critical hit) for an intact Mimikyu, unless the hit is on a
    -- Substitute or `target.runImmunity(move)` fails ('disguiseGuards'). It runs after the crit roll's draw (getDamage 1704-1706).
    NDisguiseCriticalHit -> case cMove c of
      Just mv | disguiseGuards dx b0 holder mv -> returning stop
      _ -> keep
    -- disguise.onEffectiveness: read by 'Engine.Damage.hitTypeMod' (the type chart is a pure function, so the event is not run); no
    -- handler runs for it ('moveTypeMod' needs no listener list).
    NDisguiseEffectiveness -> keep
    -- disguise.onUpdate(pokemon) (1001-1008): `['mimikyu', 'mimikyutotem'].includes(pokemon.species.id) && this.effectState.busted` ->
    -- `pokemon.formeChange(speciesid, this.effect, true)` (Mimikyu-Busted, or Mimikyu-Busted-Totem), then `this.damage(pokemon.baseMaxhp / 8,
    -- pokemon, pokemon, species)`. The forme change is permanent and, for Disguise, leaves the ability alone (pokemon.ts 1495); the damage's
    -- effect is the species, which is no Move, Ability or Status ('damageMon' with no cause). The Damage event runs for it (Mimikyu's
    -- other abilities, were it to have them, would see it).
    NDisguiseUpdate
      | mimikyu m, esA (monAbilityState m) == 1 -> do
          let bustedId = if monSpecies m == dxSpMimikyutotem dx then "mimikyubustedtotem" else "mimikyubusted"
          forM_ (M.lookup bustedId (dxSpeciesIx dx)) $ \ns -> do
            formeChange dx holder ns (Just (cKey c)) True
            -- abilities.ts: `this.damage(pokemon.baseMaxhp / 8, pokemon, pokemon, this.dex.species.get(speciesid))`: the effect is the species (`[from] pokemon: Mimikyu-Busted`)
            damageMonWith (Just [TFrom (Full (ESpecies ns))]) dx holder (Just holder) Nothing Nothing (monMaxHp m `quot` 8)
          keep
      | otherwise -> keep
    NHyperspaceFuryTry -> keep
    -- slice 8a. The boost abilities. Each `this.boost(...)` of a handler runs inside an event, so Showdown fills the arguments it leaves
    -- null from `this.event` (battle.ts 2044-2048): the target and source of the running event, and the effect, which is the
    -- running ability (`this.effect`). The handler's own call passes them explicitly except where noted.
    -- Unaware reads the stages these handlers change (it ignores the foe's boosts in the damage and accuracy steps); slice 8g's set meets it with
    -- Intimidate, Defiant, Contrary, Speed Boost and Weak Armor on both sides.
    -- Mold Breaker, Teravolt and Turboblaze suppress the `breakable` ones (Contrary, Clear Body, Big Pecks, Keen Eye, Inner Focus, Guard Dog,
    -- Mirror Armor) through 'skipped' and 'suppressingAbility', which read the move in use (slice 8g's set runs a Mold Breaker user against each).
    -- LATENT, unreachable in singles: a drag-in after Roar sees that move still active (battle.ts 2863-2875), so its Intimidate has the Roar user's `ignoreAbility`;
    -- the only foe it meets is the Roar user, which is never its own target (`activePokemon !== target`), so no breakable ability is suppressed
    -- that way (a Mold Breaker, Teravolt or Turboblaze user's Roar changes nothing).
    -- Magic Bounce reflects moves only (the `reflectable` flag), so it never meets Intimidate; Parting Shot is reflectable, and its boost then runs
    -- against the user (see 'moveOwnHit'; slice 8g's set bounces it).
    -- intimidate.onStart(pokemon) (abilities.ts 1759-1776): for each adjacent foe (`side.foes()`: the foe's active Pokemon with HP),
    -- a Substitute makes it immune (`-immune`), else `this.boost({atk: -1}, target, pokemon, null, true)`. The effect is Intimidate
    -- itself (`effect.name === 'Intimidate'` is what Guard Dog and Inner Focus read).
    NIntimidateStart -> do
      b <- get
      let foe = activeActor (other (playerOf holder)) b
          fm = monOf b foe
      when (sHasActive (sideOf (other (playerOf holder)) b) && monHp fm > 0) $ do
        -- (abilities.ts 2198-2200: the first adjacent foe makes the `-ability` line, `Intimidate` and `boost`)
        emit (MAbility (identOf b holder) [effText dx "Intimidate", Literal LBoost] [])
        -- (abilities.ts 2211-2215: a foe with a Substitute is `-immune`, any other gets the drop)
        if isNothing (effectState fm (EffectKey EffVolatile (fromEnum CSubstitute)))
          then void (boostMonFlags True False dx (Just holder) Nothing (Just (cKey c)) foe [(BAtk, -1)])
          else emit (MImmune (identOf b foe) [] [])
      keep
    -- dauntlessshield.onStart(pokemon): `if (pokemon.shieldBoost) return; pokemon.shieldBoost = true; this.boost({def: 1}, pokemon)`;
    -- the event (SwitchIn through fieldEvent) has no source
    NDauntlessShieldStart
      | monShieldBoost m -> keep
      | otherwise -> do
          modify' (modifyMon holder (\x -> x {monShieldBoost = True}))
          void (boostMon dx Nothing Nothing (Just (cKey c)) holder [(BDef, 1)])
          keep
    -- defiant.onAfterEachBoost(boost, target, source, effect): `if (!source || target.isAlly(source)) return;` then any negative stat of
    -- `boost` (the one stat just changed) gives `this.boost({atk: 2}, target, target, null, false, true)`. The move in use stays what it was
    NDefiantAfterEachBoost
      | RBoosts t <- relay, Just src <- cSource c, playerOf src /= playerOf holder, any ((< 0) . snd) t -> do
          void (boostMonFlags False True dx (Just holder) (cMove c) (Just (cKey c)) holder [(BAtk, 2)])
          keep
      | otherwise -> keep
    -- slice 10i. competitive.onAfterEachBoost (abilities.ts 645-662): defiant's body with `{spa: 2}`
    NCompetitiveAfterEachBoost
      | RBoosts t <- relay, Just src <- cSource c, playerOf src /= playerOf holder, any ((< 0) . snd) t -> do
          void (boostMonFlags False True dx (Just holder) (cMove c) (Just (cKey c)) holder [(BSpa, 2)])
          keep
      | otherwise -> keep
    -- contrary.onChangeBoost(boost, target, source, effect): `if (effect?.id === 'zpower') return;` then every change is negated
    -- (Mold Breaker suppresses it through the breakable gate)
    NContraryChangeBoost
      | RBoosts t <- relay -> returning (Replace (RBoosts [(st, negate v) | (st, v) <- t]))
      | otherwise -> keep
    -- clearbody.onTryBoost(boost, target, source, effect): `if (source && target === source) return;` then every negative stat is deleted
    -- (the `-fail` line is the only use of `effect.secondaries` and `octolock`)
    NClearBodyTryBoost
      | RBoosts t <- relay, not (selfCaused c) -> do
          when (any ((< 0) . snd) t && noSecondaries) (unboostFail Nothing)
          returning (Replace (RBoosts (filter ((>= 0) . snd) t)))
      | otherwise -> keep
    -- bigpecks.onTryBoost: the same for a negative Defense; keeneye.onTryBoost: for a negative accuracy
    NBigPecksTryBoost
      | RBoosts t <- relay, not (selfCaused c) -> do
          when (any (\(st, v) -> st == BDef && v < 0) t && noSecondaries) (unboostFail (Just BDef))
          returning (Replace (RBoosts (filter (\(st, v) -> st /= BDef || v >= 0) t)))
      | otherwise -> keep
    NKeenEyeTryBoost
      | RBoosts t <- relay, not (selfCaused c) -> do
          when (any (\(st, v) -> st == BAccuracy && v < 0) t && noSecondaries) (unboostFail (Just BAccuracy))
          returning (Replace (RBoosts (filter (\(st, v) -> st /= BAccuracy || v >= 0) t)))
      | otherwise -> keep
    -- keeneye.onModifyMove(move): `move.ignoreEvasion = true` (the edit 'MEIgnoreEvasion')
    NKeenEyeModifyMove -> returning (Replace (RMoveEdits ((case relay of RMoveEdits es -> es; _ -> []) ++ [MEIgnoreEvasion])))
    -- innerfocus.onTryBoost: `effect.name === 'Intimidate' && boost.atk` deletes the Attack drop; onTryAddVolatile: `status.id === 'flinch'`
    -- returns null
    -- (slice 10e: `boost.atk` is a truthiness test, as Guard Dog's: a stat the cap left at 0 (a holder at -6) is kept in the table, and Adrenaline Orb reads it. Scrappy's
    -- onTryBoost is this body)
    NInnerFocusTryBoost
      | RBoosts t <- relay, byAbility c (dxAbIntimidate dx), any (\(st, v) -> st == BAtk && v /= 0) t -> do
          unboostFail (Just BAtk)
          returning (Replace (RBoosts (filter ((/= BAtk) . fst) t)))
      | otherwise -> keep
    NInnerFocusTryAddVolatile -> if relay == RText "flinch" then returning stop else keep
    -- guarddog.onTryBoost(boost, target, source, effect) (priority 2): `effect.name === 'Intimidate' && boost.atk` deletes the drop, then
    -- `this.boost({atk: 1}, target, target, null, false, true)`. `boost.atk` is a truthiness test (data/abilities.ts 1736): `getCappedBoost`
    -- keeps a stat whose change caps to 0 (pokemon.ts 1236-1237, a holder at -6), and so does 'boostMon', so the value is tested, not the key
    NGuardDogTryBoost
      | RBoosts t <- relay, byAbility c (dxAbIntimidate dx), any (\(st, v) -> st == BAtk && v /= 0) t -> do
          void (boostMonFlags False True dx (Just holder) (cMove c) (Just (cKey c)) holder [(BAtk, 1)])
          returning (Replace (RBoosts (filter ((/= BAtk) . fst) t)))
      | otherwise -> keep
    -- guarddog.onDragOut (priority 1): `-activate`, `return null`. The null is falsy but is not `false`, which makes `forceSwitch` end
    -- without failing a Status move (battle-actions.ts 1419-1423): the same here, where a falsy result sets no flag
    NGuardDogDragOut -> activateOwn c >> returning stop
    -- mirrorarmor.onTryBoost(boost, target, source, effect) (abilities.ts): `if (!source || target === source || !boost || effect.name ===
    -- 'Mirror Armor') return;` then, for each stat of the table in order, a negative one (unless the holder is at -6) is deleted and, if
    -- the source still has HP, reflected: `this.boost(negativeBoost, source, target, null, true)` runs at once, inside this loop
    NMirrorArmorTryBoost
      | RBoosts t <- relay, Just src <- cSource c, src /= holder, not (byAbility c (dxAbMirrorarmor dx)) -> do
          let reflect [] = pure []
              reflect (e@(st, v) : rest)
                | v >= 0 = (e :) <$> reflect rest
                | otherwise = do
                    bb <- get
                    if boostOf st (monBoosts (monOf bb holder)) == -6
                      then (e :) <$> reflect rest
                      else do
                        when (monHp (monOf bb src) > 0) $ do
                          -- (abilities.ts 2670: `-ability`, the holder and Mirror Armor, before the reflected boost)
                          emit (MAbility (identOf bb holder) [effText dx "Mirror Armor"] [])
                          void (boostMonFlags True False dx (Just holder) (cMove c) (Just (cKey c)) src [(st, v)])
                        reflect rest
          t' <- reflect t
          returning (Replace (RBoosts t'))
      | otherwise -> keep
    -- weakarmor.onDamagingHit(damage, target, source, move): `move.category === 'Physical'` -> `this.boost({def: -1, spe: 2}, target, target)`.
    -- The move in use is the hit's move
    NWeakArmorDamagingHit
      | Just mv <- cMove c, mvPhysical mv -> do
          void (boostMon dx (Just holder) (cMove c) (Just (cKey c)) holder [(BDef, -1), (BSpe, 2)])
          keep
      | otherwise -> keep
    -- justified.onDamagingHit: `move.type === 'Dark'` -> `this.boost({atk: 1})`: target and source are the event's, the holder and the attacker
    NJustifiedDamagingHit
      | Just mv <- cMove c, typeIsId (mvType mv) (dxTyDark dx) -> do
          void (boostMon dx (cSource c) (cMove c) (Just (cKey c)) holder [(BAtk, 1)])
          keep
      | otherwise -> keep
    -- gooey.onDamagingHit(damage, target, source, move): `this.checkMoveMakesContact(move, source, target, true)` (Protective Pads is read by 'checkMoveMakesContact') -> `this.boost({spe: -1}, source, target, null, true)`
    NGooeyDamagingHit
      | Just mv <- cMove c, Just src <- cSource c -> do
          contact <- checkContactAnnounced dx holder (cKey c) mv src
          -- (abilities.ts 1646, 4909: `-ability`, the holder and Gooey's or Tangling Hair's name, before the boost)
          when contact (emit (MAbility (identOf b0 holder) [abilityBare dx (let EffectKey _ i = cKey c in i)] []))
          when contact (void (boostMonFlags True False dx (Just holder) (cMove c) (Just (cKey c)) src [(BSpe, -1)]))
          keep
      | otherwise -> keep
    -- speedboost.onResidual(pokemon) (order 28, subOrder 2): `if (pokemon.activeTurns) this.boost({spe: 1})`; the Residual event has no source
    NSpeedBoostResidual
      | monActiveTurns m > 0 -> void (boostMon dx Nothing Nothing (Just (cKey c)) holder [(BSpe, 1)]) >> keep
      | otherwise -> keep
    -- slice 8b ---------------------------------------------------------------------------------------------------------------------------
    -- multiscale.onSourceModifyDamage(damage, source, target, move) (data/abilities.ts 2689): `target.hp >= target.maxhp` -> chainModify(0.5).
    -- The holder is the target (the event's source). It reads the HP as it is at each hit, so a multi-hit move is halved only on its first.
    -- Breakable, so Mold Breaker and its kin skip it (the dispatcher's gate: `ignoreAbility`).
    NMultiscale
      | monHp m >= monMaxHp m -> chained (1, 2)
      | otherwise -> keep
    -- sharpness.onBasePower(basePower, attacker, defender, move) (priority 19): `move.flags['slicing']` -> chainModify(1.5)
    NSharpness
      | Just mv <- cMove c, mrSlicing (mvRule mv) -> chained (3, 2)
      | otherwise -> keep
    -- tintedlens.onModifyDamage(damage, source, target, move): `target.getMoveHitData(move).typeMod < 0` -> chainModify(2). The target is the
    -- event's source, whose clamped effectiveness 'moveTypeMod' is the hit data's typeMod (as for Expert Belt)
    NTintedLens -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just d) | hitTypeMod dx b d mv < 0 -> chained (2, 1) -- (slice 9a: 'hitTypeMod')
        _ -> keep
    -- sniper.onModifyDamage: `target.getMoveHitData(move).crit` -> chainModify(1.5); the crit of this hit is the event's 'cCrit'
    NSniper
      | cCrit c -> chained (3, 2)
      | otherwise -> keep
    -- guts.onModifyAtk(atk, pokemon) (priority 5): `pokemon.status` -> chainModify(1.5). The burn's halving of a Physical move skips a Guts
    -- holder in 'Engine.Damage.modifyDamage' (`!pokemon.hasAbility('guts')`).
    NGuts
      | monStatus m /= StatusNone -> chained (3, 2)
      | otherwise -> keep
    -- heatproof.onDamage(damage, target, source, effect): `effect?.id === 'brn'` -> `damage / 2`, which is not an integer for an odd damage;
    -- spreadDamage then clampIntRange()s it, which floors it and raises it to 1 (battle.ts 2133 and 2142-2143; the first damage is at least 1)
    NHeatproofDamage -> case (cEffect c, relay) of
      (Just (EffectKey EffStatus i), RInt d) | i == fromEnum CBrn -> returning (Replace (RInt (if d == 0 then 0 else max 1 (d `quot` 2))))
      _ -> keep
    -- purifyingsalt.onSetStatus(status, target, source, effect): always false (the `-immune` line is for a status move only)
    NPurifyingSaltSetStatus -> setStatusRefused dx c >> returning stop
    -- purifyingsalt.onTryAddVolatile(status, target): `status.id === 'yawn'` -> null.
    NPurifyingSaltTryAddVolatile
      | relay == RText "yawn" -> immuneFrom c holder >> returning stop
      | otherwise -> keep
    -- slice 9j. insomnia.onUpdate(pokemon) (data/abilities.ts 2170-2175): a sleeping holder logs `-activate` and `cureStatus()`s. Its onSetStatus refuses `slp` (the
    -- `-immune` line is only for a move's own status), and its onTryAddVolatile refuses yawn (Yawn is not accepted). Breakable: the gate is the dispatcher's.
    NInsomniaUpdate -> do
      when (monStatus m == StatusSlp) (activateOwn c >> void (cureStatus dx holder))
      keep
    NInsomniaSetStatus
      | relay == RText "slp" -> setStatusRefused dx c >> returning stop
      | otherwise -> keep
    NInsomniaTryAddVolatile
      | relay == RText "yawn" -> immuneFrom c holder >> returning stop
      | otherwise -> keep
    -- waterbubble.onSetStatus(status, target, source, effect): `status.id !== 'brn'` returns; a burn is refused (false)
    NWaterBubbleSetStatus
      | relay == RText "brn" -> setStatusRefused dx c >> returning stop
      | otherwise -> keep
    -- waterbubble.onUpdate(pokemon): a burned holder is cured (`pokemon.cureStatus()`). A burn can only be there when the status was set past the
    -- onSetStatus above (a Mold Breaker user's Will-O-Wisp, or a suppressed ability that comes back: both are in slice 8g's set).
    NWaterBubbleUpdate -> do
      when (monStatus m == StatusBrn) (activateOwn c >> void (cureStatus dx holder))
      keep
    -- flashfire.onTryHit(target, source, move) (data/abilities.ts 1342): `target !== source && move.type === 'Fire'`: `move.accuracy = true` (the
    -- move is dropped for this target right after, so no later step reads it), `target.addVolatile('flashfire')` (false when it is already there:
    -- only the `-immune` line differs), and `return null`, which fails the hit.
    -- TryHit runs left to right (never a draw): the order among the holder's other TryHit handlers (Volt Absorb, Water Absorb, Protect,
    -- Overcoat) and the immunity steps is the dispatcher's. Slice 8g's set runs Fire moves into a Flash Fire holder that protects and one that
    -- has a Substitute; Mold Breaker's skip of it is the breakable gate.
    NFlashFireTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | src /= holder, typeIsId (mvType mv) (dxTyFire dx) -> do
        added <- addVolatile dx holder CFlashFire
        unless added (immuneFrom c holder)
        returning stop
      _ -> keep
    -- flashfire.onEnd(pokemon): `pokemon.removeVolatile('flashfire')` (a Pokemon with no HP keeps it: clearVolatile follows)
    NFlashFireEnd -> void (removeVolatileEnd dx holder CFlashFire) >> keep
    -- flashfire.condition.onModifyAtk and onModifySpA(atk, attacker, defender, move) (priority 5): `move.type === 'Fire' &&
    -- attacker.hasAbility('flashfire')` -> chainModify(1.5). The volatile's holder is the attacker; it is no ability, so the dispatcher's
    -- ability gates do not apply and only `hasAbility` (the Pokemon in play) does
    NFlashFireBoost -> case cMove c of
      Just mv | typeIsId (mvType mv) (dxTyFire dx), hasAbility dx b0 holder (dxAbFlashfire dx) -> chained (3, 2)
      _ -> keep
    -- supremeoverlord.onStart(pokemon) (data/abilities.ts 4732): `if (pokemon.side.totalFainted)`: `fallen = Math.min(totalFainted, 5)`, kept in the
    -- ability state's 'esA' (-1: absent). The state is new at each switch-in, so the count is read again each time
    NSupremeOverlordStart -> do
      let tf = sTotalFainted (sideOf (playerOf holder) b0)
      when (tf /= 0) $ do
        activateOwn c
        modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = min tf 5}}))
        -- (abilities.ts 4735-4737: `-activate`, then `this.add('-start', pokemon, `fallen${fallen}`, '[silent]')`)
        emit (MStart' (identOf b0 holder) [Literal (LFallen (min tf 5))] [TSilent])
      keep
    -- supremeoverlord.onEnd(pokemon) (4740-4743): `if (pokemon.beingCalledBack || !this.effectState.fallen) return;` `-end ... fallen<n> [silent]`
    NSupremeOverlordEnd -> do
      when (cEffect c /= Just calledBackKey && esA (monAbilityState m) > 0) (emit (MEnd (identOf b0 holder) [Literal (LFallen (esA (monAbilityState m)))] [TSilent]))
      keep
    -- supremeoverlord.onBasePower(basePower, attacker, defender, move) (priority 21): `if (this.effectState.fallen)` (nonzero)
    -- -> chainModify([powMod[fallen], 4096]) with powMod = [4096, 4506, 4915, 5325, 5734, 6144]
    NSupremeOverlordPower
      | fallen >= 1, fallen <= 5 -> chained ([4096, 4506, 4915, 5325, 5734, 6144] !! fallen, 4096)
      | otherwise -> keep
      where fallen = esA (monAbilityState m)
    -- vesselofruin.onAnyModifySpA(spa, source, target, move) (data/abilities.ts 5287): the event's target is `source`, the attacker.
    -- `if (source.hasAbility('Vessel of Ruin')) return` (a holder's own special attack is not lowered, nor by the other holder);
    -- `if (!move.ruinedSpA) move.ruinedSpA = abilityHolder; if (move.ruinedSpA !== abilityHolder) return`: a move is lowered by one holder only, the
    -- first whose handler reaches the line (the event's handler order). The mark is written on the move in use ('KeepMarked'), as Showdown writes it on the
    -- ActiveMove, so it holds for the rest of the use. Both active Pokemon can hold it when the attacker is benched (a future move's hit).
    NVesselOfRuinSpA -> case cMove c of
      Just mv
        | hasAbility dx b0 (cTarget c) (dxAbVesselofruin dx) -> keep
        | mvRuinedSpA mv == -1 -> pure (Res (KeepMarked (ruinSlot holder)) (chainModify fmt (cMod c) (3, 4)))
        | mvRuinedSpA mv /= ruinSlot holder -> keep
        | otherwise -> chained (3, 4)
      Nothing -> keep
    -- unaware.onAnyModifyBoost(boosts, pokemon) (data/abilities.ts 5217): `pokemon` is the event's target. The holder's own stages are left alone.
    -- `unawareUser === this.activePokemon && pokemon === this.activeTarget`: the holder is using the move on the target, whose Defense, Special
    -- Defense and evasion count as 0; `pokemon === this.activePokemon && unawareUser === this.activeTarget`: the holder is the move's target, and
    -- the user's Attack, Defense, Special Attack and accuracy count as 0. The active target of a move that reaches a stage is the foe of its user.
    -- It zeroes the stages that stat and accuracy reads see; the boost events (ChangeBoost, TryBoost, AfterEachBoost: Intimidate,
    -- Defiant, Contrary) see the real ones (slice 8g's set checks it against each). Breakable, so Mold Breaker skips it.
    NUnawareModifyBoost -> case (relay, bActiveMove b0) of
      (RBoosts table, Just (MoveInUse active _ _ _ _ _))
        | pokemon /= holder ->
            let activeTarget = activeActor (other (playerOf active)) b0
                zeroed =
                  [s | holder == active, pokemon == activeTarget, s <- [BDef, BSpd, BEvasion]]
                    ++ [s | pokemon == active, holder == activeTarget, s <- [BAtk, BDef, BSpa, BAccuracy]]
             in if null zeroed then keep else returning (Replace (RBoosts [(s, if s `elem` zeroed then 0 else v) | (s, v) <- table]))
      _ -> keep
      where pokemon = cTarget c
    -- slice 10d (data/abilities.ts). The holder is the event's target (`onDamagingHit(damage, target, source, move)`) unless noted.
    -- aftermath.onDamagingHit (order 1, line 80): `!target.hp && this.checkMoveMakesContact(move, source, target, true)` -> `this.damage(source.baseMaxhp / 4, source,
    -- target)` (the effect is the ability, which Damp reads by name and Magic Guard blocks). The hit that faints the holder has not yet faulted it (`fainted` is set by
    -- `faintMessages`), so the event runs.
    NAftermathDamagingHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | monHp m <= 0 -> do
        contact <- checkContactAnnounced dx holder (cKey c) mv src
        when contact (void (damageMon dx src (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp (monOf b0 src) `quot` 4))))
        keep
      _ -> keep
    -- damp.onAnyTryMove(target, source, effect) (811): `['explosion', 'mindblown', 'mistyexplosion', 'selfdestruct'].includes(effect.id)` -> false (the move in use is the
    -- event's effect). onAnyDamage(damage, target, source, effect): `effect?.name === 'Aftermath'` -> false. Breakable: the dispatcher's gate.
    NDampTryMove -> case cMove c of
      -- (abilities.ts 811-815: `this.attrLastMove('[still]')`, the `cant` line, `return false`)
      -- (`add('cant', this.effectState.target, 'ability: Damp', effect, `[of] ${target}`)`: the effect is the move, the target the event's, the one using it)
      Just mv | any (isMove mv) [dxMvExplosion dx, dxMvMindblown dx, dxMvMistyexplosion dx, dxMvSelfdestruct dx] ->
        attrLastMove [TStill] >> emit (MCant (identOf b0 holder) [abilityFull dx "damp", moveBareIx dx (mvIx mv)] [TOf (identOf b0 (cTarget c))]) >> returning stop
      _ -> keep
    NDampDamage
      | byAbility c (dxAbAftermath dx) -> returning stop
      | otherwise -> keep
    -- aromaveil.onAllyTryAddVolatile(status, target, source, effect) (234): `['attract', 'disable', 'encore', 'healblock', 'taunt', 'torment'].includes(status.id)` -> null.
    -- The holder is the target's ally or the target itself (`alliesAndSelf`); the `-block` line (for a move's effect) is a log. Breakable.
    -- (`disable` and `torment` are in the list: both moves are accepted, and Cursed Body's Disable meets Aroma Veil in the 10z set.)
    NAromaVeilTryAddVolatile
      | relay `elem` map RText ["attract", "disable", "encore", "healblock", "taunt", "torment"] -> do
          -- (abilities.ts 235-241: `-block`, the target and `ability: Aroma Veil` with `[of]` the holder, when a move adds the volatile)
          when (isJust (cMove c)) (veilBlock c)
          returning stop
      | otherwise -> keep
    -- comatose.onSetStatus (588): `return false` for every status (the `-immune` line is for a move's own status). onStart only logs.
    -- Dream Eater (moves.ts 4267), Infernal Parade (9553) and Snore (17167) read `hasAbility('comatose')` as Rest, Sleep Talk, Hex and Bad Dreams do ('NDreamEaterTryImmunity' and
    -- the others). Nightmare (12720) and Wake-Up Slap (20476) are Past moves: no legal Gen 9 Pokemon has them.
    NComatoseSetStatus -> setStatusRefused dx c >> returning stop
    -- cursedbody.onDamagingHit (784): `if (source.volatiles['disable']) return;` (no draw), then for a move that is not Max, not a future move and not Struggle,
    -- `randomChance(3, 10)` -> `source.addVolatile('disable', this.effectState.target)` (the source is the holder, the effect the ability).
    -- (The @disable@ condition is 10f's and is accepted; the `charge` kind of the 10z set reaches this trigger, which the set of 10d was cut before.)
    NCursedBodyDamagingHit -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | not (hasVolatileId CDisable (monOf b0 src)), not (mrFutureMove (mvRule mv)), not (isMove mv (dxMvStruggle dx)) -> do
            hit <- randomChance 3 10
            when hit (void (addVolatileSrc dx src CDisable (Just holder) Nothing (Just (cKey c))))
            keep
      _ -> keep
    -- eartheater.onTryHit (1133): Water Absorb's body with Ground. Breakable.
    NEarthEaterTryHit -> absorbHeal "Ground"
    -- effectspore.onDamagingHit (1161): `checkMoveMakesContact(move, source, target) && source.runStatusImmunity('powder')` (Grass types, Overcoat and Safety Goggles are
    -- immune; no draw then), then `r = this.random(100)`: below 11 sleep, below 21 paralysis, below 30 poison (`source.trySetStatus(.., target)`; 30 or more nothing).
    NEffectSporeDamagingHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | checkMoveMakesContact dx b0 mv src -> do
        ok <- runStatusImmunity dx src "powder"
        when ok $ do
          r <- roll 0 100
          let st | r < 11 = Just Slp
                 | r < 21 = Just Par
                 | r < 30 = Just Psn
                 | otherwise = Nothing
          forM_ st (\s -> trySetStatusFx dx src s (Just holder) (Just (cKey c)))
        keep
      _ -> keep
    -- electromorphosis.onDamagingHit (order 1, 1188): `target.addVolatile('charge')`: the source is the event's (the attacker), the effect the ability.
    -- (The @charge@ condition is 10f's and is accepted; the 10z set has this trigger.)
    NElectromorphosisDamagingHit -> addVolatileSrc dx holder CCharge (cSource c) Nothing (Just (cKey c)) >> keep
    -- icebody.onWeather(target, source, effect) (1957): `effect.id === 'hail' || effect.id === 'snowscape'` -> `this.heal(target.baseMaxhp / 16)` (battle.heal: at least 1;
    -- the target and source of the Weather event, the ability as the effect). No effectiveWeather test, unlike Rain Dish.
    NIceBodyWeather -> do
      when (weatherEffectIs ["hail", "snowscape"]) (void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16))))
      keep
    -- icebody.onImmunity(type, pokemon): `type === 'hail'` -> false (no accepted weather has that key: Hail is not a Gen 9 move)
    NIceBodyImmunity
      | relay == RText "hail" -> returning stop
      | otherwise -> keep
    -- immunity (2097), limber (2369), magmaarmor (2502): onUpdate cures psn or tox / par / frz (`pokemon.cureStatus()`, with a log); onSetStatus refuses the status (the
    -- `-immune` line is for a move's own status); magmaarmor's onImmunity(type) refuses 'frz' (runStatusImmunity: the frost of Ice-type-less holders and Hail). Breakable.
    NImmunityUpdate -> cureWhen [StatusPsn, StatusTox]
    NImmunitySetStatus
      | relay == RText "psn" || relay == RText "tox" -> setStatusRefused dx c >> returning stop
      | otherwise -> keep
    NLimberUpdate -> cureWhen [StatusPar]
    NLimberSetStatus
      | relay == RText "par" -> setStatusRefused dx c >> returning stop
      | otherwise -> keep
    NMagmaArmorUpdate -> cureWhen [StatusFrz]
    NMagmaArmorImmunity
      | relay == RText "frz" -> returning stop
      | otherwise -> keep
    -- lightningrod.onTryHit (2344), motordrive.onTryHit (2736): Sap Sipper's body with Electric and +1 Special Attack / +1 Speed. Breakable.
    -- (lightningrod.onAnyRedirectTarget never runs in singles: 'Engine.Dex.effectFor')
    NLightningRodTryHit -> absorbBoost "Electric" BSpa
    NMotorDriveTryHit -> absorbBoost "Electric" BSpe
    -- liquidooze.onSourceTryHeal(damage, target, source, effect) (2403): `['drain', 'leechseed', 'strengthsap'].includes(effect.id)` -> `this.damage(damage)` (the healer is the
    -- event's target, the holder its source, the ability the effect) and `return 0`, which ends the heal. The holder is the event's source. The effect of a move
    -- (Strength Sap) is the move in use, which battleHeal passes as the move.
    NLiquidOozeTryHeal -> case (cEffect c, relay) of
      (Just eff, RInt amount)
        | eff == EffectKey EffDrain 0 || eff == EffectKey EffVolatile (fromEnum CLeechSeed) || maybe False (`isMove` dxMvStrengthsap dx) (cMove c) -> do
            void (damageMon dx (cTarget c) (Just holder) Nothing (Just (cKey c)) amount)
            returning (Replace (RInt 0))
      _ -> keep
    -- moody.onResidual(pokemon) (2702): the stats below +6 (atk, def, spa, spd, spe in that order) -> `this.sample` (one random(n) draw) gives the +2 stat; then the stats
    -- above -6 other than that one -> a second sample, the -1 stat. Each list that is empty draws nothing. `this.boost(boost, pokemon, pokemon)`: the effect is the ability.
    NMoodyResidual -> do
      let stats = [BAtk, BDef, BSpa, BSpd, BSpe]
          bs = monBoosts m
          pickOf xs = if null xs then pure Nothing else (\i -> Just (xs !! i)) <$> roll 0 (length xs)
      up <- pickOf [s | s <- stats, boostOf s bs < 6]
      down <- pickOf [s | s <- stats, boostOf s bs > -6, Just s /= up]
      void (boostMon dx (Just holder) Nothing (Just (cKey c)) holder ([(s, 2) | Just s <- [up]] ++ [(s, -1) | Just s <- [down]]))
      keep
    -- oblivious.onUpdate (3009): the attract volatile, then the taunt volatile, are removed (`pokemon.removeVolatile`: the End event runs). onImmunity(type): `type ===
    -- 'attract'` -> false. onTryHit(pokemon, target, move): Attract, Captivate and Taunt -> null. onTryBoost: Inner Focus's body. Breakable.
    NObliviousUpdate -> do
      when (hasVolatileId CAttract m) $ do
        activateOwn c
        void (removeVolatileEnd dx holder CAttract)
        -- (abilities.ts 3014, after the removal: `-end ... move: Attract [from] ability: Oblivious`)
        emit (MEnd (identOf b0 holder) [effText dx "move: Attract"] [TFrom (effText dx "ability: Oblivious")])
      bU <- get
      when (hasVolatileId CTaunt (monOf bU holder)) (activateOwn c >> void (removeVolatileEnd dx holder CTaunt))
      keep
    NObliviousImmunity
      | relay == RText "attract" -> returning stop
      | otherwise -> keep
    NObliviousTryHit -> case cMove c of
      Just mv | any (isMove mv) [dxMvAttract dx, dxMvCaptivate dx, dxMvTaunt dx] -> immuneFrom c holder >> returning stop
      _ -> keep
    -- opportunist.onAnySwitchIn (priority -3), onAnyAfterMove, onAnyAfterTerastallization and onResidual (order 29) (3042): `if (!this.effectState.boosts) return;
    -- this.boost(this.effectState.boosts, this.effectState.target); delete this.effectState.boosts`. The table is the ability state's, packed as Mirror Herb's
    -- ('mirrorPack': filled by 'NMirrorHerbFoeAfterBoost', which skips an Opportunist and a Mirror Herb boost, and cleared by 'NMirrorHerbEnd'). The boost takes
    -- the event's source and the ability as its effect.
    NOpportunistTrigger -> do
      let table = mirrorBoostsOf (monAbilityState m)
      unless (null table) $ do
        void (boostMon dx (cSource c) Nothing (Just (cKey c)) holder table)
        setState c (\st -> st {esA = -1, esB = -1})
      keep
    -- owntempo.onUpdate (3145): the confusion volatile is removed. onTryAddVolatile(status, pokemon): `status.id === 'confusion'` -> null. onHit only logs (`move?.volatileStatus
    -- === 'confusion'`). onTryBoost: Inner Focus's body. Breakable.
    NOwnTempoUpdate -> do
      when (hasVolatileId CConfusion m) (activateOwn c >> void (removeVolatileEnd dx holder CConfusion))
      keep
    NOwnTempoTryAddVolatile
      | relay == RText "confusion" -> returning stop
      | otherwise -> keep
    -- pickup.onResidual(pokemon) (order 28, subOrder 2, 3263): `if (pokemon.item) return;` the targets are the Pokemon in play with a `lastItem` that `usedItemThisTurn` and
    -- adjacent to the holder (`isAdjacent`: neither fainted, and `this !== pokemon2` in singles): only the foe. `this.sample(pickupTargets)` draws random(n) even for one;
    -- the foe's `lastItem` is cleared and `pokemon.setItem(item)` follows (no source, no effect).
    NPickupResidual
      | monItem m /= noItem -> keep
      | otherwise -> do
          let foe = activeActor (other (playerOf holder)) b0
              fm = monOf b0 foe
              cands = [foe | sHasActive (sideOf (other (playerOf holder)) b0), not (monFainted fm), not (monFainted m), monLastItem fm /= noItem, monUsedItemThisTurn fm]
          unless (null cands) $ do
            i <- roll 0 (length cands)
            let target = cands !! i
                item = monLastItem (monOf b0 target)
            modify' (modifyMon target (modTurn (\tn -> tn {mtLastItem = noItem})))
            -- (abilities.ts 3275: `-item`, the Pokemon, the item and `[from] ability: Pickup`, before the setItem)
            emit (MItem (identOf b0 holder) item [TFrom (abilityFull dx "pickup")])
            void (setItem dx holder item)
          keep
    -- poisonpoint.onDamagingHit (3345): Static's body with poison.
    NPoisonPointDamagingHit -> contactStatus Psn
    -- poisontouch.onSourceDamagingHit(damage, target, source, move) (3371, subOrder 6): the holder is the attacker (the event's source). `target.hasAbility('shielddust') ||
    -- target.hasItem('covertcloak')` returns (no draw), then `checkMoveMakesContact(move, target, source)`: the attacker slot of that call is the *target*, so it is the
    -- defender's Protective Pads that count (`attacker.hasItem('protectivepads')`), not the holder's; then `randomChance(3, 10)` -> `target.trySetStatus('psn', source)`.
    NPoisonTouchDamagingHit -> do
      let Actor hp' _ = holder
          target = activeActor (other hp') b0
      case cMove c of
        Just mv | not (hasAbility dx b0 target (dxAbShielddust dx) || hasItemNamed dx b0 (dxItCovertcloak dx) (monOf b0 target)), checkMoveMakesContact dx b0 mv target -> do
          hit <- randomChance 3 10
          when hit (void (trySetStatusFx dx target Psn (Just holder) (Just (cKey c))))
        _ -> pure ()
      keep
    -- raindance's Rain Dish.onWeather(target, source, effect) (3760): `target.effectiveWeather() !== effect.id` returns; rain or Primordial Sea -> `this.heal(target.baseMaxhp / 16)`
    NRainDishWeather -> do
      let rainy = weatherEffectIs ["raindance", "primordialsea"]
          mine = case cEffect c of
            Just (EffectKey EffWeather ci) -> effectiveWeatherOf dx b0 holder == Just ci
            _ -> False
      when (rainy && mine) (void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 16))))
      keep
    -- rattled.onDamagingHit (3772): `['Dark', 'Bug', 'Ghost'].includes(move.type)` -> `this.boost({spe: 1})` (the event's target and source, the ability as the effect).
    -- onAfterBoost(boost, target, source, effect): `effect?.name === 'Intimidate' && boost.atk` (a truthy value: a drop capped to 0 does not count) -> `this.boost({spe: 1})`.
    NRattledDamagingHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | any (typeIsId (mvType mv)) [dxTyDark dx, dxTyBug dx, dxTyGhost dx] ->
        void (boostMon dx (Just src) (Just mv) (Just (cKey c)) holder [(BSpe, 1)]) >> keep
      _ -> keep
    NRattledAfterBoost
      | byAbility c (dxAbIntimidate dx), RBoosts t <- relay, any (\(st, v) -> st == BAtk && v /= 0) t -> do
          void (boostMon dx (cSource c) (cMove c) (Just (cKey c)) holder [(BSpe, 1)])
          keep
      | otherwise -> keep
    -- rockhead.onDamage(damage, target, source, effect) (3907): `effect.id === 'recoil'` -> null unless the active move is Struggle (whose recoil is directDamage and runs
    -- no Damage event, so a recoil here is never Struggle's).
    NRockHeadDamage -> case (cEffect c, bActiveMove b0) of
      (Just (EffectKey EffRecoil _), Just mu) | Just (muMove mu) /= knownId (dxMvStruggle dx) -> returning stop
      _ -> keep
    -- sandspit.onDamagingHit (3989): `this.field.setWeather('sandstorm')`: the source is the event's target (the holder), the effect the ability.
    NSandSpitDamagingHit -> setWeatherNamed (dxFcSandstorm dx)
    -- slice 8d. flamebody, static .onDamagingHit(damage, target, source, move) (data/abilities.ts 1280-1290, 4094-4104): `if
    -- (this.checkMoveMakesContact(move, source, target))` then `if (this.randomChance(3, 10)) source.trySetStatus('brn' / 'par', target)`. The
    -- draw is made for every contact hit, whatever the attacker's state (a fainted, already statused or immune one included): only the
    -- status is conditional. (Protective Pads, the other half of checkMoveMakesContact, is not accepted.) The holder is the defender
    NFlameBodyDamagingHit -> contactStatus Brn
    NStaticDamagingHit -> contactStatus Par
    -- roughskin.onDamagingHit (order 1, so it runs before every other DamagingHit handler of the target): a contact move ->
    -- this.damage(source.baseMaxhp / 8, source, target), by the ability
    -- Magic Guard stops it (the Damage event's effect is the ability, not a move: see NMagicGuardDamage).
    NRoughSkinDamagingHit -> do
      b <- get
      case (cMove c, cSource c) of
        (Just mv, Just src) -> do
          contact <- checkContactAnnounced dx holder (cKey c) mv src
          when contact (void (damageMon dx src (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp (monOf b src) `quot` 8))))
          keep
        _ -> keep
    -- toxicchain.onSourceDamagingHit(damage, target, source, move): the holder is the attacker (the event's source) and the target is
    -- the defender, the foe in singles. `if (target.hasAbility('shielddust') || target.hasItem('covertcloak')) return;` (no draw), then
    -- `if (this.randomChance(3, 10)) target.trySetStatus('tox', source)`. It needs no contact and no move category.
    -- (hasAbility is not changed by Mold Breaker or by a move's `ignoreAbility` (only the handler of a breakable ability is), so Shield Dust stops a Toxic Chain holder's
    -- Sunsteel Strike here as in Showdown.)
    NToxicChainDamagingHit -> do
      b <- get
      let Actor hp' _ = holder
          target = activeActor (other hp') b
      unless (hasAbility dx b target (dxAbShielddust dx) || hasItemNamed dx b (dxItCovertcloak dx) (monOf b target)) $ do
        hit <- randomChance 3 10
        when hit (void (trySetStatusFx dx target Tox (Just holder) (Just (cKey c))))
      keep
    -- baddreams.onResidual(pokemon) (data/abilities.ts 320-333): `if (!pokemon.hp) return; for (const target of pokemon.foes())`, a foe that is
    -- asleep (`status === 'slp'`) or has Comatose takes this.damage(target.baseMaxhp / 8, target, pokemon)
    -- (slice 9b: a Pokemon is asleep after Rest; Comatose is still unsupported)
    NBadDreamsResidual -> do
      b <- get
      let Actor hp' _ = holder
          foe = activeActor (other hp') b
          fm = monOf b foe
          asleep = monStatus fm == StatusSlp -- `target.status === 'slp'`
      when (monHp m > 0 && monHp fm > 0 && monActive fm && (asleep || hasAbility dx b foe (dxAbComatose dx))) $
        void (damageMon dx foe (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp fm `quot` 8)))
      keep
    -- synchronize.onAfterSetStatus(status, target, source, effect) (data/abilities.ts 4044-4056): the holder (target) was statused by another Pokemon,
    -- not by Toxic Spikes, and not with sleep or freeze: `source.trySetStatus(status, target, {status: status.id, id: 'synchronize'})`.
    -- The fake effect shows in the log lines of the status-blocking handlers and (slice 10g) in Safeguard's @onSetStatus@ (`effect.id === 'synchronize'`): the ability's
    -- key stands for it, as no handler reads its kind. A source that already has a status fails at once, which ends a mutual Synchronize.
    NSynchronizeAfterSetStatus -> do
      let toxicSpikes = [EffectKey EffSideCond i | Just i <- [knownId (dxFcToxicspikes dx)]]
      case (cSource c, relay) of
        (Just src, RText st)
          | src /= holder
          , maybe True (`notElem` toxicSpikes) (cEffect c)
          , Just status <- lookup st [("brn", Brn), ("par", Par), ("psn", Psn), ("tox", Tox)] ->
              do
                activateOwn c -- (`-activate`, the target (the holder), `ability: Synchronize`, before `source.trySetStatus`)
                -- pokemon.ts 1726-1736: the pseudo-effect has a `status`, so a source that already holds another status is refused with `-fail` and `[still]` (the last move line's)
                srcBefore <- gets (`monOf` src)
                r <- trySetStatusFx dx src status (Just holder) (Just (cKey c))
                unless r (statusRefused holder src srcBefore status)
                keep -- slice 10g: the effect is the object `{status, id: 'synchronize'}`, which Safeguard's @onSetStatus@ reads by id
        _ -> keep
    -- magician.onAfterMoveSecondarySelf(source, target, move) (data/abilities.ts 2397-2420): the holder is the user, and `target` the event's source.
    -- Returns for a user that is forced out (`switchFlag === true`), or holds an item, or has the `gem` volatile (Normal Gem: its item is used up by the time this runs,
    -- but `source.volatiles['gem']` is still up until the turn's end), or for Fling or a Status move. `move.hitTargets` is the targets the move got through to, the one target in singles whenever this event runs (a move that
    -- fails earlier never reaches it). The target's item goes through takeItem(source) (Sticky Hold, Unburden, Booster Energy ask),
    -- then setItem on the user; if that fails the item is put back by plain assignment. Only a target that gave its item ends the loop.
    NMagicianAfterMoveSecondarySelf -> case (cSource c, cMove c) of
      (Just target, Just mv)
        | monSwitchFlag m /= SwitchForced, monItem m == noItem, not (hasVolatileId CGem m), not (isMove mv (dxMvFling dx)), not (mvStatus mv), target /= holder -> do
            taken <- takeItem dx target (Just holder)
            case taken of
              Took ix -> do
                placed <- setItem dx holder ix
                unless placed (restoreItem dx target taken)
                -- (abilities.ts 2492: `-item`, the user, the item, `[from] ability: Magician` and `[of]` the target)
                when placed (emitB (\bF -> MItem (identOf bF holder) ix [TFrom (abilityFull dx "magician"), TOf (identOf bF target)]))
              _ -> pure ()
            keep
      _ -> keep
    -- pickpocket.onAfterMoveSecondary(target, source, move) (data/abilities.ts 3241-3260): the holder is the target and `source` the attacker. A
    -- contact move; returns if the holder has an item, is switching or being forced out, or the attacker is forced out
    -- (`switchFlag === true`). `source.takeItem(target)`, then `target.setItem(yourItem)`, else the item goes back to the attacker.
    NPickpocketAfterMoveSecondary -> case (cSource c, cMove c) of
      (Just src, Just mv)
        | src /= holder, mrContact (mvRule mv)
        , monItem m == noItem, monSwitchFlag m == NoSwitch, not (monForceSwitchFlag m), monSwitchFlag (monOf b0 src) /= SwitchForced -> do
            taken <- takeItem dx src (Just holder)
            case taken of
              Took ix -> do
                placed <- setItem dx holder ix
                unless placed (restoreItem dx src taken)
                -- (abilities.ts 3254-3255: `-enditem` of the attacker's item, `[silent]`, `[from] ability: Pickpocket`, `[of]` the attacker; then `-item` for the holder, with the same tags)
                when placed $ get >>= \bF ->
                  let tg = [TFrom (abilityFull dx "pickpocket"), TOf (identOf bF src)]
                   in emitMsgs [MEndItem (identOf bF src) ix (TSilent : tg), MItem (identOf bF holder) ix tg]
              _ -> pure ()
            keep
      _ -> keep
    -- berserk.onDamage(damage, target, source, effect) (data/abilities.ts 140-148): `checkedBerserk = !(effect.effectType === "Move" &&
    -- !effect.multihit && !this.suppressingSecondaries())`, stored in the ability state's esA (1, 0; -1 before the first). It runs for every
    -- damage the holder takes. (Slice 10 base: 'suppressingSecondaries' is read; nothing sets Sheer Force's mark yet.)
    NBerserkDamage -> do
      let singleMove = case (cEffect c, cMove c) of
            (Just (EffectKey EffMove _), Just mv) -> mrHits (mvRule mv) == OneHit && not (suppressingSecondaries dx b0)
            _ -> False
      setState c (\st -> st {esA = if singleMove then 0 else 1})
      keep
    -- berserk.onAfterMoveSecondary(target, source, move) (data/abilities.ts 158-171): `checkedBerserk = true`; then for another Pokemon's move that
    -- did damage and left the holder alive, `damage` is the move's total damage when it hit several times (`move.multihit`, which the event's
    -- relay carries: 'Engine.Turn.hitLoop'), else the damage of the last hit it took (`getLastAttackedBy().damage`, pushed by the hit loop just
    -- before this event: 'monAttackedBy', slice 9 base). A holder at or below half HP that was above it before the damage gets spa +1 (boost
    -- from itself, effect Berserk).
    -- Sturdy and Endure-like survivals change the damage, and so the HP before it, through the same total (slice 8g's set crosses half HP
    -- against Sturdy and against multi-hit moves).
    NBerserkAfterMoveSecondary -> do
      setState c (\st -> st {esA = 1})
      case (cSource c, relay, cMove c) of
        (Just src, RInt total, Just mv)
          | src /= holder, monHp m > 0, total > 0
          , Just att <- lastAttackedBy m ->
              let damage = if mrHits (mvRule mv) /= OneHit then total else atDamage att
               in when (monHp m * 2 <= monMaxHp m && (monHp m + damage) * 2 > monMaxHp m)
                    -- slice 10c. angershell.onAfterMoveSecondary (abilities.ts 158-171 with `this.boost({ atk: 1, spa: 1, spe: 1, def: -1, spd: -1 }, target, target)`)
                    -- is Berserk's body with that boost (`move.multihit` without the `smartTarget` test, which is false in singles); onDamage and onTryEatItem
                    -- are the same too (the effect state is 'esA' under either ability)
                    (void (boostMon dx (Just holder) Nothing (Just (cKey c)) holder
                      (case cKey c of
                        EffectKey EffAbility ai | ai == dxAbAngershell dx -> [(BAtk, 1), (BSpa, 1), (BSpe, 1), (BDef, -1), (BSpd, -1)]
                        _ -> [(BSpa, 1)])))
        _ -> pure ()
      keep
    -- moxie.onSourceAfterFaint(length, target, source, effect) (data/abilities.ts 2744-2750): `if (effect?.effectType === 'Move') this.boost({atk:
    -- length}, source)`; the holder is the source and the effect arrives as 'cEffect' ('Engine.Dispatch.resolveFaints'). The boost is the ability's.
    -- (slice 10i: the one body of moxie, chillingneigh, grimneigh and the two As Ones; the As Ones' boost has the neighing ability as its effect:
    -- `this.boost({atk: length}, source, source, this.dex.abilities.get('chillingneigh'))`, abilities.ts 249-272)
    NAfterFaintBoost st neigh -> case (cEffect c, relay) of
      (Just (EffectKey EffMove _), RInt len) ->
        let cause = case neigh >>= (\nm -> M.lookup nm (dxAbilityIx dx)) of
              Just i -> Just (EffectKey EffAbility i)
              Nothing -> Just (cKey c)
         in void (boostMon dx (Just holder) Nothing cause holder [(st, len)]) >> keep
      _ -> keep
    -- shielddust.onModifySecondaries(secondaries) (data/abilities.ts 4231-4234): `secondaries.filter(effect => !!effect.self)`, so only the
    -- secondaries with a self effect stay (and draw).
    -- Shield Dust is `breakable`: Mold Breaker's suppression is the dispatcher's gate ('skipped'), not written here (slice 8g's set meets it).
    NShieldDustModifySecondaries -> case relay of
      RSecondaries ss -> returning (Replace (RSecondaries (filter (not . null . secSelf) ss)))
      _ -> keep
    -- slice 8e. pressure.onDeductPP(target, source) (data/abilities.ts 3441): `if (target.isAlly(source)) return; return 1`; the holder is
    -- the Pressure target and the source the user (an ally is the same side)
    NPressureDeductPP -> case cSource c of
      Just src | playerOf src == playerOf holder -> keep
      _ -> returning (Replace (RInt 1))
    -- prankster.onModifyPriority(priority, pokemon, target, move) (3427): `move?.category === 'Status'` -> `move.pranksterBoosted = true;
    -- return priority + 1`. The flag is on the ActiveMove in Showdown; here 'Engine.Turn.runMove' derives it for the move in use (a
    -- Status move of a Prankster holder), because a priority event has no move to write to.
    -- Magic Bounce: a bounced move is not prankster-boosted (battle-actions.ts 476, `!move.hasBounced`; slice 8g's set bounces a Prankster
    -- user's move into a Dark and a non-Dark type).
    NPranksterModifyPriority -> case (cMove c, relay) of
      (Just mv, RInt p) | mvStatus mv -> returning (Replace (RInt (p + 1)))
      _ -> keep
    -- libero, protean .onPrepareHit(source, target, move) (2319, 3498): `if (this.effectState.libero) return; if (move.hasBounced ||
    -- move.flags['futuremove'] || move.sourceEffect === 'snatch' || move.callsMove) return; const type = move.type; if (type && type !==
    -- '???' && source.getTypes().join() !== type) { if (!source.setType(type)) return; this.effectState.libero = true }`. The ability
    -- state's 'esA' is the flag (a fresh state at every switch-in). setType (pokemon.ts 2131-2151) refuses Stellar, a Terastallized
    -- Pokemon and Arceus and Silvally; it overwrites both types. getTypes().join() equals the type only for a single-typed Pokemon of it.
    -- slice 9e: `move.flags['futuremove']` returns (the delayed hit of Future Sight runs PrepareHit). `move.sourceEffect === 'snatch'` needs Snatch (LATENT, unreachable in singles: isNonstandard Past) and `callsMove` is 'mrCallsMove'. Libero against a bounced move
    -- ('mvHasBounced' is set by Magic Bounce; slice 8g's set bounces moves of Libero and Protean users).
    NLiberoPrepareHit -> case cMove c of
      Just mv
        | esA (monAbilityState m) /= 1
        , not (mvHasBounced mv)
        , not (mrCallsMove (mvRule mv)) -- slice 9b: `move.callsMove` (Sleep Talk) returns
        , not (mrFutureMove (mvRule mv))
        , mvType mv /= noType
        , let (t1, t2, t3) = monTypes dx m
        -- (slice 10h: `source.getTypes().join() !== type`: a single type, with no added one, that is the move's)
        , not (t2 == noType && t3 == noType && t1 == mvType mv)
        , not (typeIsId (mvType mv) (dxTyStellar dx))
        , not (monTerastallized m)
        , let sp = spId (speciesData dx (monSpecies m))
        , not ("arceus" `T.isPrefixOf` sp || "silvally" `T.isPrefixOf` sp) -> do
            -- (slice 10h: `setType` clears `addedType`, pokemon.ts 2146)
            modify' (modifyMon holder (\x -> setApparentType (-1) (knowType x) {monType1 = mvType mv, monType2 = noType, monAddedType = noType, monAbilityState = (monAbilityState x) {esA = 1}}))
            -- (abilities.ts 2327, 3506: `this.add('-start', source, 'typechange', type, '[from] ability: Libero')`, after `source.setType(type)`)
            emit (typeChangeMsg b0 holder [mvType mv] [TFrom ab | Just ab <- [effectNameOf (cKey c)]])
            keep
      _ -> keep
    -- liquidvoice.onModifyType(move, pokemon) (2419): `move.flags['sound'] && !pokemon.volatiles['dynamax']` -> `move.type = 'Water'`
    -- (an edit of the move in use: 'MoveEdit')
    NLiquidVoiceModifyType -> case (cMove c, knownId (dxTyWater dx)) of
      (Just mv, Just w) | mrSound (mvRule mv) -> returning (Replace (RMoveEdits (edits ++ [MESetType w])))
      _ -> keep
    -- infiltrator.onModifyMove(move) (2133): `move.infiltrates = true` 
    NInfiltratorModifyMove -> returning (Replace (RMoveEdits (edits ++ [MEInfiltrates])))
    -- slice 8f. moldbreaker.onModifyMove(move) (data/abilities.ts 2694): `move.ignoreAbility = true`, an edit of the move in use
    -- ('MoveEdit') appended to the relay's edits so far
    NMoldBreakerModifyMove -> returning (Replace (RMoveEdits (edits ++ [MEIgnoreAbility])))
    -- neutralizinggas.onSwitchIn(pokemon) (data/abilities.ts 2909-2933), priority 2: `this.add('-ability', ...)` and
    -- `pokemon.abilityState.ending = false` ('esA' 0; absent is -1: both are "not ending"). Then, for each Pokemon in play: an Ability Shield
    -- holder is skipped (`-block`); a commanding Tatsugiri is skipped; an Illusion is ended (`singleEvent('End', Illusion)`); Slow Start
    -- is removed; a strong weather's ability ends (`singleEvent('End', ...)`).
    -- (An Ability Shield holder is skipped; Illusion is ended below (10x); a commanding Tatsugiri is LATENT, unreachable in singles (doubles only); Slow Start is an ability
    -- state and not a volatile (abilities.ts 4312), so the `volatiles['slowstart']` delete acts on nothing; Desolate Land, Primordial Sea and Delta Stream belong to the Past
    -- Primal and Mega formes, so the strong-weather step acts on nothing.)
    NNeutralizingGasSwitchIn -> do
      emit (MAbility (identOf b0 holder) [effText dx "Neutralizing Gas"] []) -- (abilities.ts 2909: `-ability`, before `ending = false`)
      modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 0}}))
      -- slice 10x. For each Pokemon in play (`getAllActive()`, not the fainted), in order: an Ability Shield holder is skipped (`-block`), and a disguised one has Illusion
      -- ended (`singleEvent('End', Illusion, target.abilityState, target, pokemon, 'neutralizinggas')`). (A commanding Tatsugiri is skipped: `commanding` is a doubles volatile, which no singles battle holds (Commander needs an ally,
      -- abilities.ts 1085-1111).)
      forM_ (knownId (dxAbIllusion dx)) $ \ill -> do
        bg <- get
        forM_ (getAllActive False bg) $ \a -> do
          bb <- get
          let am = monOf bb a
          -- (abilities.ts 2913-2916: an Ability Shield holder is `-block`ed and skipped)
          if hasItemNamed dx bb (dxItAbilityshield dx) am
            then emit (MBlock (identOf bb a) [itemFull dx "abilityshield"] [])
            else when (monIllusion am /= -1) $
              void (singleEvent dx EvEnd (EffectKey EffAbility ill) (OwnMon a) (Just holder) Nothing RNone)
      keep
    -- slice 10x. ESCAPE HATCH: transform. imposter.onSwitchIn(pokemon) (data/abilities.ts 2117-2126): `target = pokemon.side.foe.active[length - 1 - position]`, in
    -- singles the foe in front; `if (target) pokemon.transformInto(target, imposter)`. A fainted foe fails the transform (`pokemon.fainted`), whatever it does.
    NImposterSwitchIn -> do
      let Actor hp' _ = holder
          foeSide = sideOf (other hp') b0
      when (sHasActive foeSide) (void (transformInto dx holder (activeActor (other hp') b0) (Just (cKey c))))
      keep
    -- slice 10x. illusion.onDamagingHit(damage, target, source, move) (data/abilities.ts 2072-2076): `if (target.illusion) this.singleEvent('End', Illusion, target.abilityState,
    -- target, source, move)`; its End clears the disguise (the holder is not being called back: it is in a hit)
    NIllusionDamagingHit -> do
      when (monIllusion m /= -1) $
        void (singleEvent dx EvEnd (EffectKey EffAbility (monAbility m)) (OwnMon holder) (cSource c) Nothing RNone)
      keep
    -- illusion.onEnd(pokemon) (2077-2088): `if (pokemon.illusion && !pokemon.beingCalledBack) pokemon.illusion = null`; a switch-out's End keeps it ('Engine.Turn.switchIn' puts the
    -- disguise back after it: `beingCalledBack`), the faint clears it again below. illusion.onFaint (2089-2091): `pokemon.illusion = null`.
    -- (abilities.ts 2077-2088: only `pokemon.illusion && !pokemon.beingCalledBack` clears it, `replace` and then `-end ... Illusion`; the `replace` line is the formes' lane)
    NIllusionEnd -> do
      modify' (modifyMon holder (modTurn (\tn -> tn {mtIllusion = -1})))
      bI <- get
      -- (2081-2083: `replace` with the details of the species it is now, then `-end`, both naming the Pokemon itself)
      when (monIllusion m /= -1 && cEffect c /= Just calledBackKey) $
        emitMsgs [MReplace (identOf bI holder) (updatedDetails dx m), MEnd (identOf bI holder) [effText dx "Illusion"] []]
      keep
    NIllusionFaint -> modify' (modifyMon holder (modTurn (\tn -> tn {mtIllusion = -1}))) >> keep
    -- slice 10x. imprison.condition.onFoeDisableMove(pokemon) (data/moves.ts 9509-9515): for each move slot of `effectState.source` (the Pokemon that used Imprison, the holder of
    -- the volatile) but Struggle, `pokemon.disableMove(moveSlot.id, true)` on the foe whose event it is (the event's target): every slot of that move, hidden (a truthy
    -- 'msDisabled': the request shows it enabled and `chooseMove` refuses it, which record.js reads), then `pokemon.maybeDisabled = true` ('reqMaybeDisabled': the request's
    -- @maybeDisabled@ and, with it, @maybeLocked@).
    NImprisonDisable -> do
      let ids = [msMove ms | ms <- SV.toList (monMoves m), not (isMove (moveData dx (msMove ms)) (dxMvStruggle dx))]
      modify' (modifyMon (cTarget c) (setReqFlag reqMaybeDisabled True . disableSlotsHidden ((`elem` ids) . msMove)))
      keep
    -- imprison.condition.onFoeBeforeMove(attacker, defender, move) (9517-9522), priority 4: `move.id !== 'struggle' && this.effectState.source.hasMove(move.id) &&
    -- !move.isZOrMaxPowered`: `cant` and false (the move is stopped, with moveThisTurnResult false)
    NImprisonBeforeMove -> case cMove c of
      -- (9519: `this.add('cant', attacker, 'move: Imprison', move)`, the attacker the event's target)
      Just mv | not (isMove mv (dxMvStruggle dx)), any ((== mvId mv) . mvId . moveData dx . msMove) (monMoves m) ->
        emit (MCant (identOf b0 (cTarget c)) [moveFull dx "imprison", moveBareIx dx (mvIx mv)] []) >> returning stop
      _ -> keep
    -- neutralizinggas.onEnd(source) (data/abilities.ts 2934-2965), run by the `End` of a switch-out (battle-actions.ts 142) and of a
    -- faint (battle.ts 2605): the gas leaves while the Pokemon is still in play, so `abilityState.ending` is what ends its effect.
    -- `source.transformed` returns (10x). Another Pokemon in play whose ability is Neutralizing Gas (`hasAbility`) keeps
    -- the suppression: return. Else `-end`; `source.abilityState.ending` set returns (a second End); `ending = true`;
    -- `speedSort(getAllActive())`: the Pokemon in play, the source included, by cached speed (a tie draws, as in 'eachEvent');
    -- every one but the source restarts its ability (`singleEvent('Start', ...)`) unless it is `cantsuppress` or holds an Ability Shield
    -- (it was never suppressed), and a Gluttony holder's `gluttony` state is reset (slice 10c).
    -- The restart runs every supported ability's @onStart@: Intimidate, Dauntless Shield and the other switch-in abilities of 8a (their stat
    -- boosts go through 'boostMon') and the log-only ones; every accepted ability's @onStart@ runs.
    NNeutralizingGasEnd -> do
      b <- get
      let active = getAllActive False b
          others = [a | a <- active, a /= holder]
      -- (slice 10x: abilities.ts 2935, `if (source.transformed) return`)
      if monTransformed m || any (\a -> hasAbility dx b a (dxAbNeutralizinggas dx)) others
        then keep
        else do
         -- (abilities.ts 2941: `this.add('-end', source, 'ability: Neutralizing Gas')` comes before the `ending` test, so a second End adds it again)
         emit (MEnd (identOf b holder) [effText dx "ability: Neutralizing Gas"] [])
         if esA (monAbilityState m) == 1 then keep else do
          modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 1}}))
          let speedOf a = monSpeed (monOf b a)
          sorted <- speedSortWith (\x y -> compare (speedOf y) (speedOf x)) active
          forM_ sorted $ \a -> when (a /= holder) $ do
            bb <- get
            let am = monOf bb a
                cantSuppress = maybe False cnCantSuppress (effectOf dx (EffectKey EffAbility (monAbility am)))
            unless (cantSuppress || hasItemNamed dx bb (dxItAbilityshield dx) am) $ do
              void (singleEvent dx EvStart (EffectKey EffAbility (monAbility am)) (OwnMon a) Nothing Nothing RNone)
              -- slice 10c. abilities.ts 2960-2962: `if (pokemon.ability === "gluttony") pokemon.abilityState.gluttony = false` (the raw ability), after the restart
              when ((monAbility am) == dxAbGluttony dx) $
                modify' (modifyMon a (\x -> x {monAbilityState = (monAbilityState x) {esA = 0}}))
          keep
    -- ESCAPE HATCH: magicbounce. onTryHit(target, source, move) and onAllyTryHitSide(target, source, move) (data/abilities.ts 2440-2460), the
    -- test only: `target === source || move.hasBounced || !move.flags['reflectable'] || target.isSemiInvulnerable()` returns. Otherwise the
    -- move is used again on its user (`this.actions.useMove(newMove, target, { target: source })`) and the event returns null: the
    -- relay 'RBounce' stops the event and 'Engine.Turn' runs the nested use ('bounceMove'). In singles the Pokemon the move was aimed at
    -- (the event's target, `isAlly(source)` false) is the holder, so both handlers are one body.
    NMagicBounce -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | src /= holder, not (mvHasBounced mv), mrReflectable (mvRule mv), not (isSemiInvulnerable m) -> returning (Replace RBounce)
      _ -> keep
    -- slice 9b. slp.onStart(target, source, sourceEffect) (data/conditions.ts 52-69): `this.effectState.startTime = this.random(2, 5)` (1 to 3
    -- turns), `time = startTime`: the status state's 'esB' and 'esA' (the keys record.js writes). `target.removeVolatile('nightmare')` has no
    -- Nightmare to remove (not supported). The log lines depend on the source effect and are not kept.
    NSlpStart -> do
      t <- roll 2 5
      setState c (\st -> st {esA = t, esB = t})
      keep
    -- slp.onBeforeMove(pokemon, target, move) (priority 10; 70-82): `if (pokemon.hasAbility('earlybird')) time--` (slice 10d: Early Bird, accepted with no handler of its own),
    -- `time--`, and at 0 or less `pokemon.cureStatus()` and the move goes on (`return`); else `cant`, and a `sleepUsable` move (Sleep Talk) goes on too,
    -- any other is stopped (false).
    NSlpBeforeMove -> do
      let t = esA (monStatusState m) - (if hasAbility dx b0 holder (dxAbEarlybird dx) then 2 else 1)
      setState c (\st -> st {esA = t})
      if t <= 0
        then void (cureStatus dx holder) >> keep
        else do
          emit (MCant (identOf b0 holder) [statusEffect Slp] [])
          if maybe False (mrSleepUsable . mvRule) (cMove c) then keep else returning stop
    -- confusion.onStart(target, source, sourceEffect) (data/conditions.ts 163-175): `time = this.random(min, 6)` with `min = sourceEffect?.id === 'axekick'
    -- ? 3 : 2`, the volatile state's 'esA' (the key record.js writes). The effect is the move that added it ('cMove'). The fatigue of Outrage
    -- (`sourceEffect.id === 'lockedmove'`) only changes the log line.
    NConfusionStart -> do
      t <- roll (if maybe False (`isMove` dxMvAxekick dx) (cMove c) then 3 else 2) 6
      setState c (\st -> st {esA = t})
      keep
    -- confusion.onBeforeMove(pokemon) (priority 3; 179-196): `time--`; at 0 `pokemon.removeVolatile('confusion')` and the move goes on; else
    -- `randomChance(33, 100)`: when it hits, `this.activeTarget = pokemon` and the self-hit (`getConfusionDamage(pokemon, 40)`, a typeless hit with the
    -- pseudo-move `confused`) ends the move (false).
    NConfusionBeforeMove -> do
      let t = esA (fromMaybe noEffectState (effectState m (cKey c))) - 1
      setState c (\st -> st {esA = t})
      if t == 0
        then do
          -- pokemon.removeVolatile: `if (!this.hp) return false`; the End event logs `-end`
          void (removeVolatileEnd dx holder CConfusion)
          keep
        else do
          emit (MActivate (Just (identOf b0 holder)) [Bare (ECond CConfusion)] []) -- (data/conditions.ts 186: `-activate`, `confusion`, before the 33% draw)
          hit <- randomChance 33 100
          if not hit
            then keep
            else do
              -- getConfusionDamage (battle-actions.ts 1908-1925): `calculateStat('atk', boosts.atk)` and `calculateStat('def', boosts.def)`, each running
              -- ModifyBoost on the Pokemon itself. `this.activeTarget = pokemon` makes Unaware's `onAnyModifyBoost` leave both alone (its holder is
              -- never `activeTarget` while the Pokemon is the active one), which the engine's Unaware reads from the move in use: run the two events
              -- with no move in use. Then the 16-bit base damage (the level term is `2 * level / 5 + 2`, base power 40, no weather, crit or STAB)
              -- and `randomizer` (one `random(16)` draw), at least 1.
              saved <- gets bActiveMove
              modify' (\bb -> bb {bActiveMove = Nothing})
              atkS <- modifyBoost dx holder BAtk (bsAtk (monBoosts m))
              defS <- modifyBoost dx holder BDef (bsDef (monBoosts m))
              modify' (\bb -> bb {bActiveMove = saved})
              r <- roll 0 16
              let attack = boostedStat (stAtk (monStats m)) atkS
                  -- slice 10g: Wonder Room (pokemon.ts 590-597): `calculateStat('def', ...)` reads the stored Special Defense, with the Defense stage
                  defense = boostedStat (if wonderRoomActive dx b0 then stSpd (monStats m) else stDef (monStats m)) defS
                  base = truncBits fmt 16 (baseDamage fmt (monLevel m) 40 attack defense + 2)
                  dmg = max 1 (trunc fmt (trunc fmt (base * (100 - r)) `quot` 100))
                  -- `{ id: 'confused', effectType: 'Move', type: '???' }`: a typeless one-hit Move for the Damage handlers (Berserk reads `multihit`)
                  confused = (dxStruggle dx) {mvId = "confused", mvIx = -1 {- no dex move: the Map lookup of "confused" gave -1; the same -1 as 'Engine.View.Msg.rechargeMoveIx', but this pseudo-move is only an effect of the damage and is never the move of a message -}, mvType = noType, mvStruggleRecoil = False}
              void (damageMon dx holder (Just holder) (Just confused) moveCause dmg)
              returning stop
    -- attract.condition.onStart(pokemon, source, effect) (data/moves.ts 718-733): fails (false) unless one is a man and the other a woman;
    -- `runEvent('Attract', pokemon, source)` (data/moves.ts 723, slice 10 base: Oblivious and Destiny Knot listen); a falsy result fails the volatile. The volatile keeps its
    -- source (`effectState.source`, set by addVolatile) in 'esA' as 'actorCode'; the other keys (`sourceSlot`, `sourceEffect`) are not read.
    NAttractStart -> case cSource c of
      Just src | oppositeGenders (monGender m) (monGender (monOf b0 src)) -> do
        setState c (\st -> st {esA = actorCode src})
        r <- runEvent dx EvAttract holder (Just src) Nothing RNone
        if relayTruthy r then keep else returning stop
      _ -> returning stop
    -- attract.condition.onUpdate(pokemon) (734-741): `if (this.effectState.source && !this.effectState.source.isActive && pokemon.volatiles['attract'])`
    -- the volatile goes (removeVolatile: the Pokemon has HP while Update runs for it)
    NAttractUpdate -> do
      let src = codeActor (maybe 0 esA (effectState m (cKey c)))
      unless (monActive (monOf b0 src)) (void (removeVolatileEnd dx holder CAttract))
      keep
    -- attract.condition.onBeforeMove(pokemon, target, move) (priority 2; 742-748): `-activate`, then `randomChance(1, 2)`: `cant` and false
    NAttractBeforeMove -> do
      -- (`-activate`, `move: Attract`, `[of] this.effectState.source`: the source is the state's 'esA')
      emit (MActivate (Just (identOf b0 holder)) [moveFull dx "attract"] [TOf (identOf b0 (codeActor (maybe 0 esA (effectState m (cKey c)))))])
      stuck <- randomChance 1 2
      when stuck (emit (MCant (identOf b0 holder) [moveBare dx "attract"] []))
      returning (if stuck then stop else Keep)
    -- run by 'moveTry' (rest, sleeptalk) and 'moveTryImmunity' (attract)
    NRestTry -> keep
    NSleepTalkTry -> keep
    NAttractTryImmunity -> keep
    -- run by 'moveOwnHitResult' (rest, sleeptalk) and 'moveSecondaryHit' (alluringvoice)
    NRestHit -> keep
    NSleepTalkHit -> keep
    NCopycatHit -> keep -- slice 10x
    NTransformHit -> keep
    NInstructHit -> keep
    NAlluringVoiceSecondaryHit -> keep
    -- cutecharm.onDamagingHit(damage, target, source, move) (data/abilities.ts 799-805): `if (this.checkMoveMakesContact(move, source, target))` then
    -- `if (this.randomChance(3, 10)) source.addVolatile('attract', this.effectState.target)`. As Static: the draw is made for every contact hit; the
    -- volatile's source is the holder and the effect the ability.
    NCuteCharmDamagingHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | checkMoveMakesContact dx b0 mv src -> do
        hit <- randomChance 3 10
        when hit (void (addVolatileSrc dx src CAttract (Just holder) Nothing (Just (cKey c))))
        keep
      _ -> keep
    -- poisonpuppeteer.onAnyAfterSetStatus(status, target, source, effect) (data/abilities.ts 3359-3365): the holder is `effectState.target`. `source.baseSpecies.name
    -- !== "Pecharunt"` returns; `source !== this.effectState.target || target === source || effect.effectType !== 'Move'` returns; a poison or bad poison
    -- gives `target.addVolatile('confusion')` (source: the event's, the effect: the ability).
    NPoisonPuppeteerAfterSetStatus -> case (cSource c, cEffect c, relay) of
      (Just src, Just (EffectKey EffMove _), RText st)
        | spBaseSpecies (speciesData dx (monBaseSpecies (monOf b0 src))) == "Pecharunt" -- (slice 10x: `source.baseSpecies.name`)
        , src == holder, cTarget c /= src, st `elem` ["psn", "tox"] -> do
            void (addVolatileSrc dx (cTarget c) CConfusion (Just src) Nothing (Just (cKey c)))
            keep
      _ -> keep
    -- slice 9d. lockedmove (data/conditions.ts 253-286): the state keeps @trueDuration@ in 'esA' and the move's id (a Dex move index) in 'esB'
    -- (the recorded @move@ key); its @duration@ is the state's.
    -- onStart(target, source, effect): `this.effectState.trueDuration = this.random(2, 4); this.effectState.move = effect.id` (the move that adds it)
    NLockedMoveStart -> do
      t <- roll 2 4
      let ix = maybe (-1) (\mv -> mvIx mv) (cMove c)
      setState c (\st -> st {esA = t, esB = ix})
      keep
    -- onRestart(): `if (this.effectState.trueDuration >= 2) this.effectState.duration = 2`
    NLockedMoveRestart -> setState c (\st -> if esA st >= 2 then st {esDuration = 2} else st) >> keep
    -- onResidual(target): a sleeping holder `delete target.volatiles['lockedmove']` (no End: "don't lock, and bypass confusion for calming");
    -- then `this.effectState.trueDuration--` (on the deleted state when it was deleted: nothing)
    NLockedMoveResidual
      | monStatus m == StatusSlp -> modify' (modifyMon holder (removeVolatile dx (fromEnum CLockedMove))) >> keep
      | otherwise -> setState c (\st -> st {esA = esA st - 1}) >> keep
    -- onAfterMove(pokemon): `if (this.effectState.duration === 1) pokemon.removeVolatile('lockedmove')`
    NLockedMoveAfterMove -> do
      d <- gets (\bb -> maybe 0 esDuration (ownerState bb (cOwner c) (cKey c)))
      when (d == 1) (void (removeVolatileEnd dx holder CLockedMove))
      keep
    -- onEnd(target): `if (this.effectState.trueDuration > 1) return; target.addVolatile('confusion')`, with the lockedmove condition as the source
    -- effect (confusion's onStart logs the fatigue and reads it).
    NLockedMoveEnd -> do
      let td = maybe 0 esA (ownerState b0 (cOwner c) (cKey c))
      when (td <= 1) (void (addVolatileSrc dx holder CConfusion Nothing Nothing (Just (cKey c))))
      keep
    -- onLockMove(pokemon): `if (pokemon.volatiles['dynamax']) return; return this.effectState.move` (nothing is Dynamaxed)
    NLockedMoveLockMove -> returning (Replace (RText (stateMoveId b0 (cOwner c) (cKey c) esB)))
    -- mustrecharge.onBeforeMove(pokemon) (priority 11): `this.add('cant', pokemon, 'recharge'); pokemon.removeVolatile('mustrecharge');
    -- pokemon.removeVolatile('truant'); return null`: the move is cancelled with null, not false.
    -- (slice 10i: `pokemon.removeVolatile('truant')`, conditions.ts 371, which a recharging Truant holder needs: the volatile has no End)
    NMustRechargeBeforeMove -> do
      emit (MCant (identOf b0 holder) [Literal LRecharge] [])
      void (removeVolatileEnd dx holder CMustRecharge)
      void (removeVolatileEnd dx holder CTruant)
      returning (Replace RNull)
    -- twoturnmove.onStart(attacker, defender, effect) (conditions.ts 291-313): `this.effectState.move = effect.id; attacker.addVolatile(effect.id)`
    -- (the move's own volatile: source the event's, the defender; effect this condition), then `this.attrLastMove('[still]')` (log) and
    -- `this.runEvent('PrepareHit', attacker, defender, effect)` (Libero and Protean: the charge turn changes the type).
    -- `attacker.volatiles[effect.id].targetLoc = moveTargetLoc` (the target location of the next turn's move) is not in the state: singles has one target.
    -- The `effect.sourceEffect && target !== 'self'` branch (a move called by Metronome or Copycat: 'mvSourceEffect' is the caller) draws `sample(attacker.foes(true))`
    -- when the defender has fainted (the faster foe's Explosion): one `random(1)`, after the move's own volatile and before PrepareHit. Sleep Talk's filter leaves out the
    -- `charge` flag (moves.ts 16889), so only those two reach it.
    NTwoTurnMoveStart -> case cMove c of
      Just mv -> do
        setState c (\st -> st {esA = mvIx mv})
        forM_ (condByName (mvId mv)) (\cid -> addVolatileSrc dx holder cid (cSource c) Nothing (Just (cKey c)))
        defenderFainted <- gets (\bb -> maybe False (\d -> monFainted (monOf bb d)) (cSource c))
        when (mvSourceEffect mv >= 0 && mrTarget (mvRule mv) /= TargetSelf && defenderFainted) (void (roll 0 1))
        -- conditions.ts 310: `this.attrLastMove('[still]')`, before the PrepareHit event
        attrLastMove [TStill]
        void (runEvent dx EvPrepareHit holder (cSource c) (Just mv) RNone)
        keep
      Nothing -> keep
    -- onEnd(target): `target.removeVolatile(this.effectState.move)`
    NTwoTurnMoveEnd -> do
      forM_ (condByName (stateMoveId b0 (cOwner c) (cKey c) esA)) (void . removeVolatileEnd dx holder)
      keep
    -- onLockMove(): `return this.effectState.move`
    NTwoTurnMoveLockMove -> returning (Replace (RText (stateMoveId b0 (cOwner c) (cKey c) esA)))
    -- onMoveAborted(pokemon): `pokemon.removeVolatile('twoturnmove')`
    NTwoTurnMoveMoveAborted -> void (removeVolatileEnd dx holder CTwoTurnMove) >> keep
    -- run by 'moveTryMove'
    NSolarTryMove -> keep
    NMeteorBeamTryMove -> keep
    NPhantomForceTryMove -> keep
    -- slice 10f: run by 'moveTryMove', 'moveTry', 'movePrepareHit', 'movePriorityCharge', 'moveBeforeMoveCallback', 'moveAfterMove', 'moveStatusTryHit',
    -- 'moveOwnHitOwn' and 'basePowerCallback'
    NElectroShotTryMove -> keep
    NEchoedVoiceTryMove -> keep
    NEchoedVoicePower -> keep
    NFocusPunchPriorityCharge -> keep
    NFocusPunchBeforeMove -> keep
    NBeakBlastPriorityCharge -> keep
    NBeakBlastAfterMove -> keep
    NAllySwitchPrepareHit -> keep
    NAllySwitchHit -> keep
    NDisableTryHit -> keep
    NLockOnTryHit -> keep
    NLockOnHit -> keep
    NFollowMeTry -> keep
    NFuryCutterPower -> keep
    -- solarbeam, solarblade .onBasePower(basePower, pokemon, target): `if (weakWeathers.includes(pokemon.effectiveWeather())) return this.chainModify(0.5)`
    NSolarBasePower
      | weatherIs dx b0 holder [dxFcRaindance dx, dxFcPrimordialsea dx, dxFcSandstorm dx, dxFcHail dx, dxFcSnowscape dx] -> chained (1, 2)
      | otherwise -> keep
    -- powerherb.onChargeMove(pokemon, target, move): `if (pokemon.useItem()) { this.attrLastMove('[still]'); this.addMove('-anim', ...); return false }`:
    -- a false result skips the charge turn
    NPowerHerbChargeMove -> do
      used <- useItem dx holder (Just (cKey c))
      -- (items.ts 4800-4806, after `pokemon.useItem()`: `this.attrLastMove('[still]'); this.addMove('-anim', pokemon, move.name, target)`; the foe is the event's source)
      when used $ do
        attrLastMove [TStill]
        bA <- get
        forM_ ((,) <$> cMove c <*> cSource c) $ \(mv, tgt) -> emit (MAnim (identOf bA holder) (mvIx mv) (TgtIdent (identOf bA tgt)) [])
      if used then returning stop else keep
    -- slice 9e: the slot conditions. A slot condition's state keeps its keys in 'esA' and 'esB' (a third would go to the lead): Wish's amount and starting turn,
    -- futuremove's ending turn and source. `getOverflowedTurnCount()` is `trunc(turn - 1, 8)`, (turn - 1) mod 256 (gen >= 8, battle.ts 3377).
    -- wish.condition.onRestart, futuremove.onRestart: `hint(...)`, `return false`
    -- (futuremove 387-392, wish 20941-20943: a restart on a slot whose condition can never resolve says so; a Wish's `startingTurn === 255`, a future move's `endingTurn >= 256`)
    NSlotRestart -> do
      case (cKey c, ownerState b0 (cOwner c) (cKey c)) of
        (EffectKey _ ci, Just st)
          | ci `elem` knownIds [dxFcFuturemove dx] -> when (esA st >= 256) (emit (MHint "A previous future attack is stuck on this slot and will never resolve."))
          | esB st == 255 -> emit (MHint "A previous Wish is stuck on this slot and will never resolve.")
        _ -> pure ()
      returning stop
    -- wish.condition.onStart(pokemon, source) (data/moves.ts 20933): `this.effectState.hp = source.maxhp / 2; this.effectState.startingTurn =
    -- this.getOverflowedTurnCount()`. `battle.heal` turns an amount in (0, 1] into 1 and truncates the rest, so the stored amount is that: at least 1
    -- (a source with a maximum of 1 has half an HP)
    NWishStart -> do
      let srcMax = maybe 1 (monMaxHp . monOf b0) (cSource c)
      -- (data/moves.ts 20936-20938: a Wish used when the overflowed turn count is 255 says it will never resolve, with the turn)
      when ((bTurn b0 - 1) `mod` 256 == 255) (emit (MHint ("In Gen 8+, Wish will never resolve when used on the " <> T.pack (show (bTurn b0)) <> "th turn.")))
      -- (view slice: `effectState.source`, the wisher whose name the heal's line shows, is kept above the amount in 'esA', as its team index times 1024: an amount is below 1024)
      setState c (\st -> st {esA = max 1 (srcMax `quot` 2) + 1024 * maybe 0 (\(Actor _ o) -> o) (cSource c), esB = (bTurn b0 - 1) `mod` 256})
      keep
    -- wish.condition.onResidual(target) (order 4): `if (this.getOverflowedTurnCount() <= this.effectState.startingTurn) return;
    -- target.side.removeSlotCondition(this.getAtSlot(this.effectState.sourceSlot), 'wish')`: the slot of the wisher is the holder's side's
    NWishResidual -> do
      case (cOwner c, cKey c, ownerState b0 (cOwner c) (cKey c)) of
        (OwnSlot sp, EffectKey _ ci, Just st) | (bTurn b0 - 1) `mod` 256 > esB st -> void (removeSlotCondition dx sp ci)
        _ -> pure ()
      keep
    -- wish.condition.onEnd(target): `if (target && !target.fainted) { const damage = this.heal(this.effectState.hp, target, target); ... }`. The effect is the
    -- running condition and the source the Pokemon itself
    -- Heal Block's @TryHeal@ listener reaches this heal through 'battleHeal' and blocks it (its `effect.id === 'zpower'` test is the only way past); in the slice 9j set
    NWishEnd -> do
      forM_ (ownerState b0 (cOwner c) (cKey c)) $ \st ->
        unless (monFainted m) $ do
          healed <- battleHeal dx holder (Just holder) Nothing (Just (cKey c)) (esA st .&. 1023)
          -- data/moves.ts 20952-20956: `if (damage) this.add('-heal', target, target.getHealth, '[from] move: Wish', '[wisher] ' + this.effectState.source.name)`
          when healed $ do
            bW <- get
            emit (MHeal (identOf bW holder) (healthOf (monOf bW holder)) [TFrom (Full (EMove (moveIxNamed dx "wish"))), TWisher (esA st `shiftR` 10)])
      keep
    -- healingwish.onTryHit and lunardance.onTryHit are run by 'moveStatusTryHit'
    NHealingWishTryHit -> keep
    -- run by 'moveStatusTryHit' (slice 10x)
    NRevivalBlessingTryHit -> keep
    -- healingwish.condition.onSwitchIn(target), lunardance.condition.onSwitchIn: `this.singleEvent('Swap', this.effect, this.effectState, target)`
    NHealingWishSwitchIn -> do
      void (singleEvent dx EvSwap (cKey c) (cOwner c) Nothing Nothing RNone)
      keep
    -- healingwish.condition.onSwap(target): `if (!target.fainted && (target.hp < target.maxhp || target.status))`: `target.heal(target.maxhp)` (Pokemon.heal: no
    -- TryHeal or Heal event, so Heal Block does not stop it), `target.clearStatus()`, then `target.side.removeSlotCondition(target, 'healingwish')`
    -- LATENT, unreachable in singles: `clearStatus` of a sleeping Pokemon also removes its @nightmare@ volatile (pokemon.ts 1776-1779): Nightmare is isNonstandard Past, so no Pokemon has one
    NHealingWishSwap -> healingWishSwap False
    -- lunardance.condition.onSwap(target): the same, and a move short of PP counts and is restored (`moveSlot.pp = moveSlot.maxpp`)
    NLunarDanceSwap -> healingWishSwap True
    -- futuresight.onTry is run where the move's Try is ('futureSightTry'); the handler is a marker
    NFutureSightTry -> keep
    -- futuremove.onStart(target): `this.effectState.targetSlot = target.getSlot()` (the holder's slot: implied) and `this.effectState.endingTurn =
    -- (this.turn - 1) + 2`
    -- (conditions.ts 385-387: an ending turn of 256 or more says it will never resolve)
    NFutureMoveStart -> do
      when (bTurn b0 + 1 >= 256) (emit (MHint "In Gen 8+, Future attacks will never resolve when used on the 255th turn or later."))
      setState c (\st -> st {esA = bTurn b0 + 1}) >> keep
    -- futuremove.onResidual(target) (order 3): `if (this.getOverflowedTurnCount() < this.effectState.endingTurn) return;` then the condition is removed and its
    -- onEnd hits. ESCAPE HATCH: futuremove: 'fieldEventWith' removes it, with the hit.
    NFutureMoveResidual -> case ownerState b0 (cOwner c) (cKey c) of
      Just st | (bTurn b0 - 1) `mod` 256 >= esA st -> returning (Replace RFutureMoveDue)
      _ -> keep
    NFutureMoveEnd -> keep
    -- slice 9h. berserk.onTryEatItem(item) (data/abilities.ts 421-429): a healing item (Sitrus Berry is the one on the whitelist) returns
    -- `this.effectState.checkedBerserk`, which is false after a single-hit move's damage and until its AfterMoveSecondary ('esA' 0), true after
    -- (1), and `undefined` (so the event goes on) before either ever ran (-1); any other item returns true.
    NBerserkTryEatItem -> case relay of
      RText t | t `elem` ["aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "sitrusberry", "wikiberry", "oranberry", "berryjuice"]
              , esA (monAbilityState m) == 0 -> returning stop
      _ -> keep
    -- sitrusberry.onUpdate(pokemon): `pokemon.hp <= pokemon.maxhp / 2` -> `pokemon.eatItem()` (the event's target is the Pokemon, and the running
    -- effect the berry)
    NSitrusUpdate -> do
      when (monHp m * 2 <= monMaxHp m) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    -- sitrusberry.onTryEatItem(item, pokemon): `if (!this.runEvent('TryHeal', pokemon, null, this.effect, pokemon.baseMaxhp / 4)) return false`
    -- (Heal Block: its onTryHeal refuses here and again in the heal; in the slice 9j set). The amount only matters to a handler that changes it; `baseMaxhp / 4` is a
    -- fraction, truthy even below 1.
    NSitrusTryEatItem -> do
      r <- runEventEff dx (Just (cKey c)) EvTryHeal holder Nothing Nothing (RInt (max 1 (monMaxHp m `quot` 4)))
      returning (if relayTruthy r then Keep else stop)
    -- sitrusberry.onEat(pokemon): `this.heal(pokemon.baseMaxhp / 4)`: the event's target and source, the berry as the effect; heal truncates the
    -- amount (a fraction at most 1 is 1)
    NSitrusEat -> void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 4))) >> keep
    -- lansatberry, salacberry .onUpdate(pokemon): `pokemon.hp <= pokemon.maxhp / 4 || (pokemon.hp <= pokemon.maxhp / 2 && pokemon.hasAbility('gluttony')
    -- && pokemon.abilityState.gluttony)` (slice 10c: Gluttony is accepted now)
    NPinchBerryUpdate -> do
      -- slice 10c: Gluttony's half ('pinchBerryReady'), and the body of ganlonberry, liechiberry, petayaberry, apicotberry and starfberry too
      when (pinchBerryReady dx b0 holder) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    -- lansatberry.onEat(pokemon): `pokemon.addVolatile('focusenergy')` (the effect is the berry, the source the Pokemon). Focus Energy's
    -- body is 9c's; the two handlers it needs are in 'Engine.Event.nativeBody'.
    NLansatEat -> void (addVolatileFx dx holder CFocusEnergy (Just (cKey c))) >> keep
    -- salacberry.onEat: `this.boost({ spe: 1 })`: the event's target, its source, the berry as the effect
    NSalacEat -> void (boostMon dx (cSource c) Nothing (Just (cKey c)) holder [(BSpe, 1)]) >> keep
    -- keeberry.onAfterMoveSecondary(target, source, move): `move.category === 'Physical'` (`present` with a `heal` returns first: slice 10z, its heal is the move in use's
    -- `mrOnHit`) -> `target.eatItem()`. The event's target is an array in Showdown, so the eat's source is never the Pokemon itself.
    -- slice 10c: marangaberry.onAfterMoveSecondary (3805) is the same for `move.category === 'Special'`, and its onEat boosts Special Defense
    NKeeAfterMoveSecondary -> do
      let special = itemId dx (itemIx (cKey c)) == "marangaberry"
      let presentHeal mv = isMove mv (dxMvPresent dx) && not (null [() | EHeal _ _ <- mrOnHit (mvRule mv)])
      when (maybe False (\mv -> if special then not (mvPhysical mv) && not (mvStatus mv) else mvPhysical mv && not (presentHeal mv)) (cMove c)) (void (eatItem dx holder False Nothing (Just (cKey c))))
      keep
    -- keeberry.onEat: `this.boost({ def: 1 })`
    NKeeEat -> void (boostMon dx (cSource c) Nothing (Just (cKey c)) holder [(if itemId dx (itemIx (cKey c)) == "marangaberry" then BSpd else BDef, 1)]) >> keep
    -- lumberry.onAfterSetStatus(status, pokemon) (priority -1): `pokemon.eatItem()`
    NLumAfterSetStatus -> void (eatItem dx holder False (Just holder) (Just (cKey c))) >> keep
    -- lumberry.onUpdate(pokemon): `pokemon.status || pokemon.volatiles['confusion']` -> `pokemon.eatItem()`.
    NLumUpdate -> do
      when (monStatus m /= StatusNone || SV.any (\(Volatile i _) -> i == fromEnum CConfusion) (monVolatiles m))
        (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    -- lumberry.onEat(pokemon): `pokemon.cureStatus(); pokemon.removeVolatile('confusion')`. The removal runs confusion's End (a log
    -- line) and nothing else once 9b writes the condition.
    NLumEat -> do
      void (cureStatus dx holder)
      void (removeVolatileEnd dx holder CConfusion)
      keep
    -- chestoberry.onUpdate(pokemon): `pokemon.status === 'slp'` -> `pokemon.eatItem()`; onEat cures it. Slice 9j: a Rest (and a Sleep Talk that calls it) puts
    -- a Pokemon to sleep until 9b.
    NChestoUpdate -> do
      when (monStatus m == StatusSlp) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NChestoEat -> do
      when (monStatus m == StatusSlp) (void (cureStatus dx holder))
      keep
    -- shucaberry, colburberry, tangaberry, chopleberry, roseliberry .onSourceModifyDamage(damage, source, target, move): the holder is the target
    -- (the event's source) and `source` the attacker (the event's target). `move.type === T && target.getMoveHitData(move).typeMod > 0`; a hit that lands
    -- on a Substitute (`target.volatiles['substitute'] && !move.flags['bypasssub'] && !(move.infiltrates && this.gen >= 6)`) returns; then
    -- `target.eatItem()` (the source of the eat is the event's target, the attacker) and, if it was eaten, `chainModify(0.5)`.
    NResistBerry -> case (cMove c, resistBerryType (itemId dx (itemIx (cKey c)))) of
      (Just mv, Just ty)
        | typeIsNamed dx (mvType mv) ty, hitTypeMod dx b0 holder mv > 0
        , not (isJust (monSubstituteHp m) && not (mrBypassSub (mvRule mv)) && not (mvInfiltrates mv)) -> do
            ate <- eatItem dx holder False (Just (cTarget c)) (Just (cKey c))
            -- (items.ts 370 and the other resist berries: `this.add('-enditem', target, this.effect, '[weaken]')` after the eating)
            when ate (emit (MEndItem (identOf b0 holder) (itemIx (cKey c)) [TWeaken]))
            if ate then chained (1, 2) else keep
      _ -> keep
    -- custapberry.onFractionalPriority(priority, pokemon, target, move) (priority -2): `move.category === 'Status' && pokemon.hasAbility('myceliummight')`
    -- returns first (Mycelium Might is not on the whitelist); `priority <= 0 && (pokemon.hp <= pokemon.maxhp / 4 || (... Gluttony))`, then
    -- `pokemon.eatItem()` and, if it was eaten, 0.1 (scaled: 1)
    NCustapFractionalPriority -> case relay of
      -- slice 10a: `move.category === 'Status' && pokemon.hasAbility('myceliummight')` returns first (items.ts 1257)
      _ | Just mv <- cMove c, mvStatus mv, hasAbility dx b0 holder (dxAbMyceliummight dx) -> keep
      RInt p | p <= 0, pinchBerryReady dx b0 holder -> do
        ate <- eatItem dx holder False (Just holder) (Just (cKey c))
        -- (`-activate`, the holder, `item: Custap Berry`, `[consumed]`)
        when ate (emitB (\bF -> MActivate (Just (identOf bF holder)) (maybeToList (effectNameOf (cKey c))) [TConsumed]))
        if ate then returning (Replace (RInt 1)) else keep
      _ -> keep
    -- quickclaw.onFractionalPriority (priority -2): `priority <= 0 && this.randomChance(1, 5)` -> 0.1 (scaled: 1). The draw is made only when the
    -- priority so far is 0 or less
    NQuickClawFractionalPriority -> case relay of
      -- slice 10a: the Mycelium Might return first (items.ts 5016)
      _ | Just mv <- cMove c, mvStatus mv, hasAbility dx b0 holder (dxAbMyceliummight dx) -> keep
      RInt p | p <= 0 -> do
        hit <- randomChance 1 5
        if hit then activateOwn c >> returning (Replace (RInt 1)) else keep
      _ -> keep
    -- the fling volatile's onUpdate(pokemon) (data/moves.ts 5775-5782): `const item = pokemon.getItem(); pokemon.setItem(''); pokemon.lastItem = item.id;
    -- pokemon.usedItemThisTurn = true; runEvent('AfterUseItem', pokemon, null, null, item); pokemon.removeVolatile('fling')`. setItem('') sets the
    -- pending staleness and runs the item's End; it does nothing for a Pokemon with no HP or not in play.
    NFlingUpdate -> do
      let ix = monItem m
      void (setItem dx holder noItem)
      modify' (modifyMon holder (modTurn (\t -> t {mtLastItem = ix, mtUsedItemThisTurn = True})))
      -- (data/moves.ts 5784: `-enditem`, the Pokemon, the item and `[from] move: Fling`, before AfterUseItem)
      emit (MEndItem (identOf b0 holder) ix [TFrom (moveFull dx "fling")])
      void (runEvent dx EvAfterUseItem holder Nothing Nothing (RText (itemId dx ix)))
      modify' (modifyMon holder (removeVolatile dx (fromEnum CFling)))
      keep
    -- ------------------------------------------------------------------------------------------------------------------------------
    -- slice 9i (data/items.ts)
    -- airballoon.onDamagingHit(damage, target, source, move) and onAfterSubDamage(damage, target, source, effect) (items.ts 33-50): `-enditem`,
    -- `target.item = ''`, `clearEffectState(target.itemState)`, `runEvent('AfterUseItem', target, null, null, airballoon)`. It does not call
    -- useItem: no UseItem event, no lastItem, no usedItemThisTurn, no boost. onAfterSubDamage tests `effect.effectType === 'Move'`: the event is
    -- only run for a move ('moveAfterSubDamage'). Unburden hears the AfterUseItem.
    -- Phantom Force against Air Balloon (a hit on a semi-invulnerable target never reaches here): in the slice 9j set.
    NAirBalloonDamagingHit -> do
      emit (MEndItem (identOf b0 holder) (monItem m) []) -- (items.ts 198, 206: `-enditem`, the holder and `Air Balloon`)
      modify' (modifyMon holder (\x -> refreshMonHeard dx x {monItem = noItem, monItemState = noEffectState}))
      void (runEvent dx EvAfterUseItem holder Nothing Nothing (RText (itemId dx (monItem m))))
      keep
    -- focussash.onDamage(damage, target, source, effect) (items.ts, priority -40: after Endure's -10 and Sturdy's -30, so an HP already left at 1
    -- is no full HP): `target.hp === target.maxhp && damage >= target.hp && effect?.effectType === 'Move'` and `target.useItem()` -> `target.hp - 1`.
    -- The effect is the move: a confusion hit, a residual or Life Orb's recoil is no Move. A Substitute's hit runs no Damage event.
    -- Disguise (its onDamage is a different handler: Disguise breaks first), a multi-hit move (it reaches here once per hit; the sash is gone after the first, its HP is
    -- no longer full) and the damage of confusion's self-hit are all in the slice 9j set. Confusion's damage IS a Move effect (conditions.ts 193 makes its effect a Move), so
    -- the sash fires for it, as this code has it.
    NFocusSash -> case (cEffect c, relay) of
      (Just (EffectKey EffMove _), RInt d) | monHp m == monMaxHp m, d >= monHp m -> do
        used <- useItem dx holder (Just (cKey c))
        if used then returning (Replace (RInt (monHp m - 1))) else keep
      _ -> keep
    -- loadeddice.onModifyMove(move) (items.ts 3479-3481): `if (move.multiaccuracy) delete move.multiaccuracy`, an edit of the move in use ('MoveEdit'): the later
    -- hits of Triple Axel and Population Bomb roll no accuracy. The hit count is in 'Engine.Turn.hitLoop' (battle-actions.ts 934-944).
    NLoadedDiceModifyMove -> case cMove c of
      Just mv | mrMultiAccuracy (mvRule mv) -> returning (Replace (RMoveEdits (edits ++ [MENoMultiAccuracy])))
      _ -> keep
    -- weaknesspolicy.onDamagingHit(damage, target, source, move): `!move.damage && !move.damageCallback && target.getMoveHitData(move).typeMod > 0`
    -- -> target.useItem() (the boosts are the item's `boosts`, +2 Attack and +2 Special Attack, done by useItem). The hit data's typeMod is the
    -- hit's clamped effectiveness, as in Expert Belt, stored by 'Engine.Turn.getDamage' ('mvHitTypeMod': 0 for a hit Disguise absorbed, even though the
    -- forme has changed by the time this runs).
    -- The boost moves (Belly Drum, Clangorous Soul, Take Heart) meet the policy's capped boost like any other (slice 9j set); the item's `boosts` go
    -- through 'boostMon', which caps them. 'useItem' sets lastItem (9h), which Recycle restores.
    NWeaknessPolicy -> case cMove c of
      Just mv
        | mrDamage (mvRule mv) == Nothing, isNothing (moveSpec mv POwn EvDamageCallback), mvHitTypeMod mv > 0 ->
            void (useItem dx holder (Just (cKey c))) >> keep
      _ -> keep
    -- throatspray.onAfterMoveSecondarySelf(target, source, move): `move.flags['sound']` -> target.useItem(); the target is the user, the holder
    -- (the item's `boosts` are +1 Special Attack). Run after a damaging move and, since slice 9i, after a status move that did something
    -- (Metal Sound, Roar, Parting Shot, Howl).
    -- Throat Chop (the holder's sound moves are disabled) is a different effect; the two meet in the slice 9j set.
    NThroatSpray -> case cMove c of
      Just mv | mrSound (mvRule mv) -> void (useItem dx holder (Just (cKey c))) >> keep
      _ -> keep
    -- mentalherb.onUpdate(pokemon) (items.ts 4157-4166 of the pinned file): the first of attract, taunt, encore, torment, disable, healblock that
    -- the holder has: `if (!pokemon.useItem()) return;` then every one of the six is removed (pokemon.removeVolatile). Torment and Disable are
    -- not supported volatiles, so only the others can be held. removeVolatile runs each volatile's End, which only logs.
    -- Attract's End logs `-end ... [from] item: Mental Herb` and Heal Block's End only logs: the logs are not compared.
    NMentalHerbUpdate ->
      if mentalHerbHas m
        then do
          used <- useItem dx holder (Just (cKey c))
          when used (mentalHerbCure dx holder)
          keep
        else keep
    -- mirrorherb.onFoeAfterBoost(boost, target, source, effect) (items.ts 4168): `if (effect?.name === 'Opportunist' || effect?.name === 'Mirror Herb')
    -- return;` then each positive entry of `boost` (the capped table, in its order) is added to the item state's `boosts` (insertion order of the
    -- stats kept) and `ready` is set. The state is packed ('mirrorPack'): 'esA' the totals, 'esB' the order of the stats.
    -- Opportunist's copy and another Mirror Herb's are the two named (`byAbility`, `byMirrorHerb`). Belly Drum, Clangorous Soul and Take Heart
    -- boost the user by amounts that the table keeps like any other (the capped table is what AfterBoost carries).
    NMirrorHerbFoeAfterBoost
      | byAbility c (dxAbOpportunist dx) || byMirrorHerb -> keep
      | RBoosts t <- relay, any ((> 0) . snd) t -> do
          let add acc (st, v)
                | v <= 0 = acc
                | otherwise = case lookup st acc of
                    Just _ -> [(s', if s' == st then v' + v else v') | (s', v') <- acc]
                    Nothing -> acc ++ [(st, v)]
          setState c (\st -> mirrorPack (foldl add (mirrorBoostsOf st) t) st)
          keep
      | otherwise -> keep
    -- mirrorherb.onAnySwitchIn (priority -3), onAnyAfterMove, onAnyAfterTerastallization and onResidual (order 29): `if (!this.effectState.ready)
    -- return; this.effectState.target.useItem();` The holder is the effect's target. A useItem that fails (a fainted holder) leaves it ready.
    NMirrorHerbTrigger -> do
      when (not (null (mirrorBoostsOf (monItemState m)))) (void (useItem dx holder (Just (cKey c))))
      keep
    -- mirrorherb.onUse(pokemon): `this.boost(this.effectState.boosts, pokemon)`: the accumulated table, in order. The effect is the item, which
    -- another Mirror Herb's onFoeAfterBoost ignores. (The boost's source is the event's, an unobservable difference for a positive boost.)
    NMirrorHerbUse -> do
      void (boostMon dx Nothing Nothing (Just (cKey c)) holder (mirrorBoostsOf (monItemState m)))
      keep
    -- mirrorherb.onEnd(): `delete this.effectState.boosts; delete this.effectState.ready` (the state may be gone: the item was used up)
    NMirrorHerbEnd -> setState c (\st -> st {esA = -1, esB = -1}) >> keep
    -- slice 10e ---------------------------------------------------------------------------------------------------------------------------
    -- serenegrace.onModifyMove(move) (abilities.ts 4129-4144, priority -2): `secondary.chance *= 2` for each secondary that has a chance, and `move.self.chance`
    -- (and `move.self.chance`: 'mrSelfChance', Diamond Storm's, slice 10z). The move's own entries only: the secondaries Stench, King's Rock and Razor Fang
    -- add (priority -1) are in the list by now and are doubled too, as Showdown's loop does. The draw count is unchanged: the threshold is.
    NSereneGraceModifyMove -> returning (Replace (RMoveEdits (edits ++ [MEMultiplySecondaryChance 2])))
    -- sheerforce.onModifyMove(move) (abilities.ts 4204-4213): `if (move.secondaries && !move.hasSheerForceBoost)` deletes the secondaries and `move.self` and sets
    -- `hasSheerForce`. A move with `hasSheerForceBoost` (Electro Shot, moves.ts 4662; Order Up, 13070: slice 10z records both with Sheer Force) is left alone here and its own
    -- boost is read by `onBasePower` below (`move.hasSheerForce || move.hasSheerForceBoost`). A move with no secondary is untouched, `self` included
    -- (Close Combat keeps its drop). The secondaries' draws go with them.
    NSheerForceModifyMove -> case cMove c of
      Just mv | not (null (mrSecondaries (mvRule mv))), not (mrSheerForceBoost (mvRule mv)) -> returning (Replace (RMoveEdits (edits ++ [MESheerForce])))
      _ -> keep
    -- sheerforce.onBasePower (priority 21, abilities.ts 4214-4218): `move.hasSheerForce || move.hasSheerForceBoost` -> chainModify([5325, 4096])
    NSheerForceBasePower -> case cMove c of
      Just mv | mvHasSheerForce mv || mrSheerForceBoost (mvRule mv) -> chained (5325, 4096)
      _ -> keep
    -- skilllink.onModifyMove(move) (abilities.ts 4298-4311): `move.multihit = move.multihit[1]` for a ranged count (the [2, 5] moves: 5, so no sample draw and no Loaded Dice
    -- draw, which both live in the array branch of battle-actions.ts 928-936), and `delete move.multiaccuracy` (Triple Axel, Population Bomb)
    NSkillLinkModifyMove -> case cMove c of
      Just mv ->
        let rule = mvRule mv
            es = [MEFixHits 5 | mrHits rule == TwoToFive] ++ [MENoMultiAccuracy | mrMultiAccuracy rule]
         in if null es then keep else returning (Replace (RMoveEdits (edits ++ es)))
      _ -> keep
    -- stench.onModifyMove (abilities.ts 4603-4622), kingsrock and razorfang.onModifyMove (items.ts 3221, 5125), priority -1: a non-Status move with no secondary
    -- whose volatile is flinch gets `{chance: 10, volatileStatus: 'flinch'}` pushed after its own. A holder of both an ability and an item of these sees the first
    -- one's secondary and adds nothing.
    NFlinchModifyMove -> case cMove c of
      Just mv | not (mvStatus mv), not (any (elem EFlinch . secTarget) (mrSecondaries (mvRule mv))) ->
        returning (Replace (RMoveEdits (edits ++ [MEAddSecondary (Secondary 10 [EFlinch] [])])))
      _ -> keep
    -- strongjaw.onBasePower (priority 19, abilities.ts 4662-4673): `move.flags['bite']` -> chainModify(1.5)
    NStrongJawBasePower -> case cMove c of
      Just mv | moveHasFlag FlBite (mvRule mv) -> chained (3, 2)
      _ -> keep
    -- unseenfist.onModifyMove (abilities.ts 5278-5286): `if (move.flags['contact']) delete move.flags['protect']`. Punching Glove's priority 1 removed the contact flag
    -- first, and the move this handler sees is the one with that edit: a glove holder's punch keeps its protect flag.
    NUnseenFistModifyMove -> case cMove c of
      Just mv | mrContact (mvRule mv) -> returning (Replace (RMoveEdits (edits ++ [MENoProtect])))
      _ -> keep
    -- scrappy.onModifyMove (abilities.ts 4080-4091, priority -5): `if (!move.ignoreImmunity) move.ignoreImmunity = {}`, then, unless it is `true`, Fighting and Normal are set
    NScrappyModifyMove -> returning (Replace (RMoveEdits (edits ++ ignoreFightingNormal)))
    -- mindseye.onModifyMove (abilities.ts 2620-2629, priority -5): `move.ignoreEvasion = true`, then Scrappy's edit
    NMindsEyeModifyMove -> returning (Replace (RMoveEdits (edits ++ [MEIgnoreEvasion] ++ ignoreFightingNormal)))
    -- galvanize and pixilate .onModifyType(move, pokemon) (abilities.ts 1598-1613, 3297-3312, priority -1): a Normal move that is none of judgment, multiattack, naturalgift,
    -- revelationdance, technoblast, terrainpulse and weatherball (`!noModifyType.includes(move.id) || this.activeMove?.isMax`; no Max or Z move here) and not a
    -- Terastallized user's Tera Blast becomes Electric (Fairy) and is marked `typeChangerBoosted = this.effect` (the ability, its index)
    NTypeChangerModifyType -> case (cMove c, cKey c) of
      (Just mv, EffectKey _ ai)
        | typeIsId (mvType mv) (dxTyNormal dx)
        , not (any (isMove mv) [dxMvJudgment dx, dxMvMultiattack dx, dxMvNaturalgift dx, dxMvRevelationdance dx, dxMvTechnoblast dx, dxMvTerrainpulse dx, dxMvWeatherball dx])
        , not (isMove mv (dxMvTerablast dx) && monTerastallized m)
        , Just t <- typeIdNamed dx (if ai == dxAbGalvanize dx then "Electric" else "Fairy") ->
            returning (Replace (RMoveEdits (edits ++ [MESetType t, METypeChangerBoosted ai])))
      _ -> keep
    -- galvanize and pixilate .onBasePower (priority 23): `move.typeChangerBoosted === this.effect` -> chainModify([4915, 4096])
    NTypeChangerBasePower -> case (cMove c, cKey c) of
      (Just mv, EffectKey _ ai) | mvTypeChangerBoosted mv == ai -> chained (4915, 4096)
      _ -> keep
    -- absorbbulb and luminousmoss (Water), cellbattery (Electric), snowball (Ice) .onDamagingHit(damage, target, source, move) (items.ts 58, 3579, 756, 5864): `move.type ===
    -- T` -> `target.useItem()`, the item's `boosts` going through 'useItem'. The move's type is the one in use (a Normal move a -ate ability changed counts as what it became).
    NTypeHitUseItem -> case cMove c of
      Just mv | Just t <- lookup (itemId dx (itemIx (cKey c))) [("absorbbulb", "Water"), ("luminousmoss", "Water"), ("cellbattery", "Electric"), ("snowball", "Ice")]
              , typeIsNamed dx (mvType mv) t -> void (useItem dx holder (Just (cKey c))) >> keep
      _ -> keep
    -- adrenalineorb.onAfterBoost(boost, target, source, effect) (items.ts 111-125): `target.boosts['spe'] === 6 || boost.atk === 0` returns (an Attack that the cap left at
    -- 0: an Intimidate on a holder at -6; a deleted `boost.atk`, Clear Body's or Hyper Cutter's, is `undefined` and does not stop it), then `effect.name === 'Intimidate'`
    -- -> `target.useItem()` (+1 Speed)
    NAdrenalineOrbAfterBoost -> case relay of
      RBoosts t
        | byAbility c (dxAbIntimidate dx), boostOf BSpe (monBoosts m) /= 6, not (any (\(st, v) -> st == BAtk && v == 0) t) -> void (useItem dx holder (Just (cKey c))) >> keep
      _ -> keep
    -- bigroot.onTryHeal(damage, target, source, effect) (items.ts 482-492, priority 1): `['drain', 'leechseed', 'ingrain', 'aquaring', 'strengthsap'].includes(effect.id)` ->
    -- chainModify([5324, 4096]). The holder is the Pokemon healed (a drain's user, the seeder). (Ingrain's and Aqua Ring's volatiles, and Strength Sap, are accepted: 'bigRootCause'.)
    NBigRootTryHeal -> case relay of
      RInt _ | bigRootCause -> chained (5324, 4096)
      _ -> keep
    -- destinyknot.onAttract(target, source) (items.ts 1402-1410, priority -100): `if (!source || source === target) return; if (!source.volatiles['attract'])
    -- source.addVolatile('attract', target)`: the attacker (the event's source) falls for the holder, with the holder as the source and the item as the effect.
    -- The attract the holder just got is on it already (the volatile is in place before its Start runs), so the nested one's own Attract event stops at the same test.
    NDestinyKnotAttract -> case cSource c of
      Just src | src /= holder, isNothing (effectState (monOf b0 src) (EffectKey EffVolatile (fromEnum CAttract))) -> do
        void (addVolatileSrc dx src CAttract (Just holder) Nothing (Just (cKey c)))
        keep
      _ -> keep
    -- focusband.onDamage(damage, target, source, effect) (items.ts 2265-2276, priority -40): `this.randomChance(1, 10) && damage >= target.hp && effect?.effectType === 'Move'`
    -- -> `target.hp - 1`. The draw comes first and is made for every Damage event the holder gets, whatever its cause or size.
    NFocusBandDamage -> do
      saved <- randomChance 1 10
      case (saved, cEffect c, relay) of
        (True, Just (EffectKey EffMove _), RInt d) | d >= monHp m -> activateOwn c >> returning (Replace (RInt (monHp m - 1)))
        _ -> keep
    -- normalgem.onSourceTryPrimaryHit(target, source, move) (items.ts 4342-4349): `target === source || move.category === 'Status' || move.flags['pledgecombo']` returns;
    -- `move.type === 'Normal' && source.useItem()` -> `source.addVolatile('gem')` (source and effect: the event's and the item). The holder is the attacker. 'useItem' and
    -- 'addVolatileSrc' let a gem work at 0 HP (`affectsFainted`, `isGem`): the user of an Explosion has none by now.
    NNormalGemTryPrimaryHit -> case cMove c of
      Just mv
        | cTarget c /= holder, not (mvStatus mv), not (moveHasFlag FlPledgeCombo (mvRule mv)), typeIsId (mvType mv) (dxTyNormal dx) -> do
            used <- useItem dx holder (Just (cKey c))
            when used (void (addVolatileSrc dx holder CGem (Just holder) Nothing (Just (cKey c))))
            keep
      _ -> keep
    -- gem.onBasePower (priority 14, conditions.ts 467-475): chainModify([5325, 4096])
    NGemBasePower -> chained (5325, 4096)
    -- roomservice.onStart(pokemon) (items.ts 5334-5340, run as its SwitchIn at priority -1, and by setItem's Start): `!pokemon.ignoringItem() && trickroom` -> `pokemon.useItem()`.
    -- onAnyPseudoWeatherChange (field.ts 214): `this.field.getPseudoWeather('trickroom')` -> `pokemon.useItem(pokemon)`, for the holder of the item. One body: the
    -- gate already skipped an ignoring holder for the second, and Start and SwitchIn are the events it exempts.
    NRoomServiceStart
      | trickRoomUp dx b0, not (ignoringItem dx b0 m) -> void (useItem dx holder (Just (cKey c))) >> keep
      | otherwise -> keep
    -- shellbell.onAfterMoveSecondarySelf(pokemon, target, move) (items.ts 5674-5682, priority -1): `move.totalDamage && !pokemon.forceSwitchFlag` -> `this.heal(move.totalDamage /
    -- 8, pokemon)`: the amount is a fraction, which heal raises to 1 when it is at most 1 and truncates; the event's source (the target of the move) and the item as the effect.
    -- The total is the move's, set by the hit loop ('mvTotalDamage'); a status move has none.
    NShellBellAfterMoveSecondarySelf -> case cMove c of
      Just mv | mvTotalDamage mv > 0, not (monForceSwitchFlag m) ->
        void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (mvTotalDamage mv `quot` 8))) >> keep
      _ -> keep
    -- whiteherb.onStart(pokemon) and its onAnySwitchIn (priority -2), onAnyAfterMove and onResidual (order 29), items.ts 7682-7740: `ready` when any of the holder's stages is
    -- negative -> `(this.effectState.target as Pokemon).useItem()`. The holder is the effect's target.
    NWhiteHerbTrigger -> do
      when (boostsHaveNegative (monBoosts m)) (void (useItem dx holder (Just (cKey c))))
      keep
    -- whiteherb.onUse(pokemon): `pokemon.setBoost(this.effectState.boosts)`: the stages that were negative when onStart looked go to 0 (nothing runs between, so they are
    -- the negative ones now), with no event
    -- (items.ts 7731-7732: `pokemon.setBoost(this.effectState.boosts); this.add('-clearnegativeboost', pokemon, '[silent]')`)
    NWhiteHerbUse -> do
      modify' (modifyMon holder (\x -> x {monBoosts = clearNegativeBoosts (monBoosts x)}))
      emit (MClearNegativeBoost (identOf b0 holder) [TSilent])
      keep
    -- widelens.onSourceModifyAccuracy(accuracy) (priority -2): `typeof accuracy === 'number'` -> chainModify([4505, 4096])
    NWideLens -> case relay of
      RInt _ -> chained (4505, 4096)
      _ -> keep
    -- scopelens.onModifyCritRatio(critRatio): critRatio + 1
    NScopeLens -> case relay of
      RInt r -> returning (Replace (RInt (r + 1)))
      _ -> keep
    -- stickybarb.onResidual(pokemon) (order 28, subOrder 3): this.damage(pokemon.baseMaxhp / 8); the effect is the item
    NStickyBarbResidual -> damageKeep (max 1 (monMaxHp m `quot` 8))
    -- stickybarb.onHit(target, source, move) (items.ts, run by `runEvent('Hit', target, source, move)` in runMoveEffects): `source && source !==
    -- target && !source.item && move && checkMoveMakesContact(move, source, target)` -> `barb = target.takeItem(); if (!barb) return;
    -- source.setItem(barb)`. takeItem has no source (the holder itself: Unburden, Booster Energy ask), and a setItem that fails loses the barb.
    -- No message. Protective Pads, which checkMoveMakesContact also reads, is not accepted.
    NStickyBarbHit -> case (cSource c, cMove c) of
      (Just src, Just mv) | src /= holder, checkMoveMakesContact dx b0 mv src, monItem (monOf b0 src) == noItem -> do
        taken <- takeItem dx holder Nothing
        case taken of
          Took ix -> void (setItem dx src ix)
          _ -> pure ()
        keep
      _ -> keep
    -- punchingglove.onBasePower (priority 23): `move.flags['punch']` -> chainModify([4506, 4096])
    NPunchingGloveBasePower -> case cMove c of
      Just mv | mrPunch (mvRule mv) -> chained (4506, 4096)
      _ -> keep
    -- punchingglove.onModifyMove (priority 1): `if (move.flags['punch']) delete move.flags['contact']`, an edit of the move in use
    NPunchingGloveModifyMove -> case cMove c of
      Just mv | mrPunch (mvRule mv) -> returning (Replace (RMoveEdits (edits ++ [MENoContact])))
      _ -> keep
    -- metronome (item).onStart(pokemon): `pokemon.addVolatile('metronome')` (a fresh volatile each switch-in: the volatile's onStart resets it)
    NMetronomeItemStart -> void (addVolatileFx dx holder CMetronome (Just (cKey c))) >> keep
    -- metronome volatile .onStart(pokemon): `this.effectState.lastMove = ''; this.effectState.numConsecutive = 0`. Its keys are the state's
    -- 'esA' (numConsecutive) and 'esB' (lastMove: a move's dex index, -1 for '', -2 for Struggle).
    NMetronomeStart -> setState c (\st -> st {esA = 0, esB = -1}) >> keep
    -- metronome volatile .onTryMove(pokemon, target, move) (priority -2), run by `runEvent('TryMove')` before the hit steps: a holder that lost the
    -- item drops the volatile; a move that calls another (`move.callsMove`) returns; the same move as the last one that worked last turn (or a
    -- two-turn move being used again) counts up, anything else resets the count; then `lastMove = move.id`.
    -- Sleep Talk has `callsMove`, so the `callsMove` branch is reachable (a Metronome holder asleep); the slice 9j set has one. `pokemon.volatiles['twoturnmove']`
    -- is read by id: Sleep Talk never calls a charge move (`flags['charge']`), so no caller of this branch has the volatile, and it is not built.
    NMetronomeTryMove
      | not (hasItemNamed dx b0 (dxItMetronome dx) m) -> modify' (modifyMon holder (removeVolatile dx (fromEnum CMetronome))) >> keep
      -- `if (move.callsMove) return;` (items.ts, the item's condition onTryMove): a move that calls another (Sleep Talk) leaves the count and the last move alone
      -- (found by the slice 9j set; the called move runs its own TryMove)
      | Just mv <- cMove c, mrCallsMove (mvRule mv) -> keep
      | Just mv <- cMove c -> do
          let cur = if isMove mv (dxMvStruggle dx) then -2 else mvIx mv
              (num, lastMv) = case ownerState b0 (cOwner c) (cKey c) of
                Just st -> (esA st, esB st)
                Nothing -> (0, -1)
              twoTurn = SV.any (\(Volatile i _) -> i == fromEnum CTwoTurnMove) (monVolatiles m)
              num'
                | lastMv == cur && monMoveLastTurnResult m == MoveTrue = num + 1
                | twoTurn = if lastMv /= cur then 1 else num + 1
                | otherwise = 0
          setState c (\st -> st {esA = num', esB = cur})
          keep
      | otherwise -> keep
    -- metronome volatile .onModifyDamage(damage, source, target, move): `dmgMod[min(numConsecutive, 5)] / 4096` of [4096, 4915, 5734, 6553, 7372, 8192]
    NMetronomeModifyDamage ->
      let num = maybe 0 esA (ownerState b0 (cOwner c) (cKey c))
       in chained (case max 0 (min 5 num) of 0 -> 4096; 1 -> 4915; 2 -> 5734; 3 -> 6553; 4 -> 7372; _ -> 8192, 4096)
    -- slice 10a. The modifier abilities (data/abilities.ts). The holder is the effect's owner ('cHolder'); 'cTarget' is the event's target, 'cSource' its source.
    -- adaptability.onModifySTAB(stab, source, target, move) (43): `move.forceSTAB || source.hasType(move.type)`, then 2.25 for a stab of 2 (a Tera type that is an
    -- original type) and 2 otherwise. The relay is the stab scaled by 4096 (battle-actions.ts 1847, 'Engine.Turn.getDamage'): 8192 is 2, 9216 is 2.25. `hasType` reads
    -- the current types ('monTypes': a Terastallized Pokemon has only its Tera type), so a Tera user of another type keeps the 1.5 `isSTAB` gave it for an original type.
    -- LATENT, unreachable in singles: `move.forceSTAB` is set only by the Pledge combinations (moves.ts 5419-5424, 7618-7623, 20562), which need an ally.
    NAdaptabilityModifySTAB -> case (cMove c, relay) of
      (Just mv, RInt stab) | let (t1, t2, t3) = monTypes dx m, mvType mv == t1 || mvType mv == t2 || mvType mv == t3 ->
        returning (Replace (RInt (if stab == 8192 then 9216 else 8192)))
      _ -> keep
    -- analytic.onBasePower(basePower, pokemon) (110, priority 21): no other Pokemon in play (`getAllActive()`, which drops the fainted) has a move queued
    -- (`queue.willMove`, which is null for a fainted one) -> chainModify([5325, 4096])
    NAnalyticBasePower
      | all (isNothing . willMove b0) [a | a <- getAllActive False b0, a /= holder] -> chained (5325, 4096)
      | otherwise -> keep
    -- armortail (215), dazzling (864), queenlymajesty (3717) .onFoeTryMove(target, source, move): one body for the three (slice 10a and 10d, joined at stacking): the event is `runEvent('TryMove', user, target, move)`, so the event's target is the user and its source the
    -- move's target. `move.target === 'foeSide'` or `'all'` (except perishsong, flowershield, rototiller) returns; else `(source.isAlly(holder) || move.target === 'all') &&
    -- move.priority > 0.1` -> false. The move's priority is the queued one (battle.ts 2699-2703 writes it back, gen > 5). Breakable.
    NPriorityBlockTryMove -> case cMove c of
      Just mv
        | tgt == TargetFoeSide || (tgt == TargetAll && not (any (isMove mv) [dxMvPerishsong dx, dxMvFlowershield dx, dxMvRototiller dx])) -> keep
        -- (abilities.ts 224-227: `this.attrLastMove('[still]')`, the `cant` line, `return false`)
        | (maybe False (\s -> playerOf s == playerOf holder) moveTarget || tgt == TargetAll) && mvPriority mv > 0 ->
            attrLastMove [TStill] >> emit (MCant (identOf b0 holder) (maybeToList (effectNameOf (cKey c)) ++ [moveBareIx dx (mvIx mv)]) [TOf (identOf b0 (cTarget c))]) >> returning stop
        where
          tgt = mrTarget (mvRule mv)
          -- the move's target is the user for a move on the user's side (`getMoveTargets`, pokemon.ts 812-873: 'allySide' and 'allyTeam' target the user and its allies;
          -- the default branch's `getRandomTarget` gives a 'self' move its user), which the engine passes as the foe here
          moveTarget = if tgt `elem` [TargetSelf, TargetAllySide, TargetAllyTeam] then Just (cTarget c) else cSource c
      _ -> keep
    -- tabletsofruin.onAnyModifyAtk(atk, source, target, move) (4874), swordofruin.onAnyModifyDef(def, target, source, move) (4821), beadsofruin.onAnyModifySpD (384), as
    -- vesselofruin's (see 'NVesselOfRuinSpA'): the event's target is the Pokemon whose stat it is. `if (target.hasAbility('X')) return` (Tablets: `source.hasAbility`: the
    -- same Pokemon); `if (!move.ruinedX?.hasAbility('X')) move.ruinedX = abilityHolder` (Tablets: `if (!move.ruinedAtk)`); `if (move.ruinedX !== abilityHolder) return`;
    -- chainModify(0.75). No mark is read or written (unlike Vessel of Ruin's): in singles a use is lowered by at most one holder. Each handler returns early when the Pokemon it
    -- would lower holds the ability itself, so with the two actives both holding X neither lowers the other's stat, and with one holder only that holder's handler reaches the
    -- line. Only a benched attacker lets both actives count, and only a delayed hit (Future Sight, Doom Desire) has one, which reaches the special attack alone (Vessel's mark).
    -- Foul Play and Body Press still run ModifyAtk and ModifyDef on the user (battle-actions.ts 1766).
    NRuinModify stat -> case cMove c of
      Just _
        | hasAbility dx b0 (cTarget c) ruinName -> keep
        | otherwise -> chained (3, 4)
        where
          ruinName = case stat of
            RuinAtk -> dxAbTabletsofruin dx
            RuinDef -> dxAbSwordofruin dx
            RuinSpD -> dxAbBeadsofruin dx
      Nothing -> keep
    -- A handler that Showdown runs in singles and that returns before any write or draw there; the handler still takes part in the sort.
    -- commander (604) onStart, onUpdate and onAnySwitchIn (priority -2): `if (this.gameType !== 'doubles') return` (onUpdate; the other two only call it);
    -- minus (2644), plus (3318) onModifySpA: `pokemon.allies()` is empty (it leaves the Pokemon itself out); powerspot (3413) onAllyBasePower: `attacker !== this.effectState.target`
    -- (the attacker is the only Pokemon `alliesAndSelf()` finds, so it is the holder); propellertail (3487), stalwart (4504) onModifyMove: `tracksTarget` only
    -- matters in `getTarget` (battle.ts 2453-2463) and `getMoveTargets` (pokemon.ts 850), which agree with the plain choice for the one foe of singles;
    -- symbiosis (4839) onAllyAfterUseItem: the holder's own item use, which clears the item first (pokemon.ts 1827, 1863-1867), so `source.takeItem()` finds none;
    -- telepathy (4933) onTryHit: `target.isAlly(source)` needs `target !== source` (the foe is no ally).
    NSinglesNoOp -> keep
    -- voltabsorb.onTryHit (5342), stormdrain.onTryHit (4637), wellbakedbody.onTryHit (5461): `target !== source && move.type === T`, then Volt Absorb heals baseMaxhp / 4
    -- (as Water Absorb, 'NWaterAbsorbTryHit'), Storm Drain boosts +1 Special Attack and Well-Baked Body +2 Defense (`this.boost`, as Sap Sipper's), and the hit is blocked (null).
    -- LATENT, unreachable in singles: Storm Drain's onAnyRedirectTarget runs only when `activePerHalf > 1` (pokemon.ts 850), and is dropped by name ('Engine.Dex.effectFor').
    NAbsorbTryHit kind -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | src /= holder, typeIsNamed dx (mvType mv) (case kind of AbsVoltAbsorb -> "Electric"; AbsStormDrain -> "Water"; AbsWellBakedBody -> "Fire") -> do
            done <- case kind of
              AbsVoltAbsorb -> battleHeal dx holder (Just src) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 4))
              AbsStormDrain -> boostMon dx (Just src) (Just mv) (Just (cKey c)) holder [(BSpa, 1)]
              AbsWellBakedBody -> boostMon dx (Just src) (Just mv) (Just (cKey c)) holder [(BDef, 2)]
            unless done (immuneFrom c holder)
            returning stop
      _ -> keep
    -- stamina (4515): every hit, +1 Defense; watercompaction (5420): Water, +2 Defense; steamengine (4559): Water or Fire, +6 Speed; thermalexchange (4992): Fire, +1 Attack.
    -- All `this.boost({...})` of onDamagingHit: the target is the holder, the source the attacker (as Justified's).
    NHitBoostDamagingHit kind -> case cMove c of
      Just mv
        | Just table <- case kind of
            HBStamina -> Just [(BDef, 1)]
            HBWaterCompaction -> if is "Water" then Just [(BDef, 2)] else Nothing
            HBSteamEngine -> if is "Water" || is "Fire" then Just [(BSpe, 6)] else Nothing
            HBThermalExchange -> if is "Fire" then Just [(BAtk, 1)] else Nothing -> do
            void (boostMon dx (cSource c) (cMove c) (Just (cKey c)) holder table)
            keep
        where is = typeIsNamed dx (mvType mv)
      _ -> keep
    -- The accuracy handlers (`typeof accuracy !== 'number'` returns: a move that never misses carries the hidden `true`):
    -- sandveil (4007) in a sandstorm and snowcloak (4371) in hail or snow: the target's, chainModify([3277, 4096]) (`field.isWeather`: the field's weather, not the holder's);
    -- tangledfeet (4892): a confused target, chainModify(0.5); wonderskin (5575, priority 10): a Status move -> 50 (the value itself); compoundeyes (666, priority -1):
    -- the user's, chainModify([5325, 4096]); hustle (1909, priority -1): a Physical move, chainModify([3277, 4096])
    NAccuracyModify kind -> case relay of
      RInt _ -> do
        let fieldWeather ns = maybe False (`elem` fieldIds dx ns) (effectiveWeather dx b0)
        case kind of
          AccSandVeil | fieldWeather ["sandstorm"] -> chained (3277, 4096)
          AccSnowCloak | fieldWeather ["hail", "snowscape"] -> chained (3277, 4096)
          AccTangledFeet | hasVolatileId CConfusion m -> chained (1, 2)
          AccWonderSkin | maybe False mvStatus (cMove c) -> returning (Replace (RInt 50))
          AccCompoundEyes -> chained (5325, 4096)
          AccHustle | maybe False mvPhysical (cMove c) -> chained (3277, 4096)
          _ -> keep
      _ -> keep
    -- hustle.onModifyAtk(atk) (1909, priority 5): `this.modify(atk, 1.5)`, applied to the stat directly (not chainModify)
    NHustleModifyAtk -> case relay of
      RInt atk -> returning (Replace (RInt (modify fmt atk 6144)))
      _ -> keep
    -- ironfist (2237, priority 23) `flags.punch` [4915, 4096]; megalauncher (2547, priority 19) `flags.pulse` 1.5; toughclaws (5068, priority 21) `flags.contact` [5325, 4096]
    -- (the flag of the move in use: Long Reach's edit has deleted it); punkrock (3590, priority 7) `flags.sound` [5325, 4096]
    NFlagBasePower flag -> case cMove c of
      Just mv -> case flag of
        PFIronFist | mrPunch (mvRule mv) -> chained (4915, 4096)
        PFMegaLauncher | moveHasFlag FlPulse (mvRule mv) -> chained (3, 2)
        PFToughClaws | mrContact (mvRule mv) -> chained (5325, 4096)
        PFPunkRock | mrSound (mvRule mv) -> chained (5325, 4096)
        _ -> keep
      Nothing -> keep
    -- fluffy.onSourceModifyDamage (1459): `mod = 1; Fire: mod *= 2; contact: mod /= 2; chainModify(mod)` (a mod of 1 is the identity); icescales (2027): Special -> 0.5;
    -- punkrock (3590): sound -> 0.5. The holder is the target, the event's source.
    NSourceDamage kind -> case cMove c of
      Just mv -> case kind of
        SDFluffy -> chained (if typeIsId (mvType mv) (dxTyFire dx) then 2 else 1, if mrContact (mvRule mv) then 2 else 1)
        SDIceScales | not (mvPhysical mv) && not (mvStatus mv) -> chained (1, 2)
        SDPunkRock | mrSound (mvRule mv) -> chained (1, 2)
        _ -> keep
      Nothing -> keep
    -- flareboost.onBasePower (1330, priority 19): the attacker is burned and the move Special -> 1.5; toxicboost (5080, priority 19): poisoned (psn or tox) and Physical -> 1.5
    NFlareBoostBasePower -> case cMove c of
      Just mv | monStatus m == StatusBrn, not (mvPhysical mv), not (mvStatus mv) -> chained (3, 2)
      _ -> keep
    NToxicBoostBasePower -> case cMove c of
      Just mv | monStatus m == StatusPsn || monStatus m == StatusTox, mvPhysical mv -> chained (3, 2)
      _ -> keep
    -- reckless.onBasePower (3800, priority 23): `move.recoil || move.hasCrashDamage` -> [4915, 4096] (Struggle's recoil is `struggleRecoil`, no `recoil`)
    NRecklessBasePower -> case cMove c of
      Just mv | isJust (mrRecoil (mvRule mv)) || mrCrashDamage (mvRule mv), not (isMove mv (dxMvStruggle dx)) -> chained (4915, 4096)
      _ -> keep
    -- rivalry.onBasePower(basePower, attacker, defender, move) (3882, priority 24): both have a gender (a genderless one has none): the same -> 1.25, else 0.75
    NRivalryBasePower -> case cSource c of
      Just d | monGender m /= GenderNone, monGender (monOf b0 d) /= GenderNone ->
        if monGender m == monGender (monOf b0 d) then chained (5, 4) else chained (3, 4)
      _ -> keep
    -- sandforce.onBasePower (3957, priority 21): `field.isWeather('sandstorm')` and a Rock, Ground or Steel move -> [5325, 4096]
    NSandForceBasePower -> case cMove c of
      Just mv | maybe False (`elem` knownIds [dxFcSandstorm dx]) (effectiveWeather dx b0), any (typeIsId (mvType mv)) [dxTyRock dx, dxTyGround dx, dxTySteel dx] -> chained (5325, 4096)
      _ -> keep
    -- marvelscale.onModifyDef (2535, priority 6): `pokemon.status` -> 1.5; quickfeet.onModifySpe (3749): the same for Speed
    NMarvelScaleModifyDef
      | monStatus m /= StatusNone -> chained (3, 2)
      | otherwise -> keep
    NQuickFeetModifySpe
      | monStatus m /= StatusNone -> chained (3, 2)
      | otherwise -> keep
    -- stakeout.onModifyAtk and onModifySpA(atk, attacker, defender) (4477, priority 5): `!defender.activeTurns` -> chainModify(2). The defender is the event's source
    NStakeoutModifyAtk -> case cSource c of
      Just d | monActiveTurns (monOf b0 d) == 0 -> chained (2, 1)
      _ -> keep
    -- thickfat.onSourceModifyAtk (priority 6) and onSourceModifySpA (priority 5) (5016): an Ice or Fire move -> chainModify(0.5); the holder is the defender
    NThickFatModify -> case cMove c of
      Just mv | typeIsId (mvType mv) (dxTyIce dx) || typeIsId (mvType mv) (dxTyFire dx) -> chained (1, 2)
      _ -> keep
    -- galewings.onModifyPriority(priority, pokemon, target, move) (1589): a Flying move at full HP -> priority + 1; triage (5174): `move.flags['heal']` -> priority + 3
    NGaleWingsModifyPriority -> case (cMove c, relay) of
      (Just mv, RInt p) | typeIsId (mvType mv) (dxTyFlying dx), monHp m == monMaxHp m -> returning (Replace (RInt (p + 1)))
      _ -> keep
    NTriageModifyPriority -> case (cMove c, relay) of
      (Just mv, RInt p) | mrHeal (mvRule mv) -> returning (Replace (RInt (p + 3)))
      _ -> keep
    -- myceliummight.onFractionalPriority (2795, priority -1): a Status move -> -0.1 (scaled: -1); onModifyMove: a Status move -> `move.ignoreAbility = true`
    -- (Quick Claw's and Custap Berry's bodies return first for it, as items.ts 1257 and 5016 do)
    NMyceliumMightFractionalPriority -> case cMove c of
      Just mv | mvStatus mv -> returning (Replace (RInt (-1)))
      _ -> keep
    NMyceliumMightModifyMove -> case cMove c of
      Just mv | mvStatus mv -> returning (Replace (RMoveEdits (edits ++ [MEIgnoreAbility])))
      _ -> keep
    -- quickdraw.onFractionalPriority (3736, priority -1): `move.category !== 'Status' && this.randomChance(3, 10)` -> 0.1 (scaled: 1). The recharge placeholder (no
    -- move here) has no category in Showdown, so it draws too; the draw is made only for a move that is not Status.
    NQuickDrawFractionalPriority -> case cMove c of
      Just mv | mvStatus mv -> keep
      _ -> do
        hit <- randomChance 3 10
        if hit then activateOwn c >> returning (Replace (RInt 1)) else keep
    -- merciless.onModifyCritRatio(critRatio, source, target) (2573): a poisoned target (psn or tox) -> 5 (clamped to 4 by getDamage). The target is the event's source
    NMercilessModifyCritRatio -> case cSource c of
      Just t | monStatus (monOf b0 t) == StatusPsn || monStatus (monOf b0 t) == StatusTox -> returning (Replace (RInt 5))
      _ -> keep
    -- snowcloak.onImmunity(type) (4371): `type === 'hail'` -> false (Gen 9 has no hail weather, so the event is never run with it; the handler still sorts)
    NSnowCloakImmunity -> if relay == RText "hail" then returning stop else keep
    -- simple.onChangeBoost(boost, target, source, effect) (4285): every change times 2 (`effect?.id === 'zpower'` returns: no Z-moves)
    NSimpleChangeBoost
      | RBoosts t <- relay -> returning (Replace (RBoosts [(st, v * 2) | (st, v) <- t]))
      | otherwise -> keep
    -- hypercutter.onTryBoost (1941): as Big Pecks' for a negative Attack
    NHyperCutterTryBoost
      | RBoosts t <- relay, not (selfCaused c) -> do
          when (any (\(st, v) -> st == BAtk && v < 0) t && noSecondaries) (unboostFail (Just BAtk))
          returning (Replace (RBoosts (filter (\(st, v) -> st /= BAtk || v >= 0) t)))
      | otherwise -> keep
    -- longreach.onModifyMove(move) (2429): `delete move.flags['contact']`
    NLongReachModifyMove -> returning (Replace (RMoveEdits (edits ++ [MENoContact])))
    -- solarpower.onWeather(target, source, effect) (4397): `target.effectiveWeather() !== effect.id` returns; sun or Desolate Land -> `this.damage(target.baseMaxhp / 8,
    -- target, target)` (effect: the ability, so Magic Guard stops it)
    NSolarPowerWeather -> do
      when (weatherIs dx b0 holder [dxFcSunnyday dx, dxFcDesolateland dx]) $
        void (damageMon dx holder (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 8)))
      keep
    -- seedsower.onDamagingHit (4120): `this.field.setTerrain('grassyterrain')` (the source defaults to the event's target, the holder; it runs for a holder that fainted)
    NSeedSowerDamagingHit -> setTerrainNamed (dxFcGrassyterrain dx)
    -- heavymetal.onModifyWeight (1859, priority 1): weighthg * 2; lightmetal (2335): trunc(weighthg / 2)
    NHeavyMetalWeight -> case relay of
      RInt w -> returning (Replace (RInt (w * 2)))
      _ -> keep
    NLightMetalWeight -> case relay of
      RInt w -> returning (Replace (RInt (w `quot` 2)))
      _ -> keep
    -- slice 10b (data/items.ts). The orbs and crystals' onBasePower(basePower, user, target, move): `user.baseSpecies.num === N && (move.type === T1 || move.type === T2)`
    -- -> chainModify([4915, 4096]). The user is the holder; `baseSpecies` is the Pokemon's base forme ('monBaseSpecies': a Transform does not change it), and its number is
    -- shared by every forme of the species, so the species name stands for it (Dialga 483, Palkia 484, Giratina 487; Origin formes included)
    NOriginPower -> case cKey c of
      EffectKey EffItem ix
        | Just (sp, t1, t2) <- lookup (itemId dx ix) originItems
        , spBaseSpecies (speciesData dx (monBaseSpecies m)) == sp
        , Just mv <- cMove c, typeIsNamed dx (mvType mv) t1 || typeIsNamed dx (mvType mv) t2 -> chained (4915, 4096)
      _ -> keep
    -- adamantcrystal, lustrousglobe, griseouscore, rustedsword, rustedshield .onTakeItem(item, pokemon, source): `source?.baseSpecies.num === N || pokemon.baseSpecies.num === N`
    -- -> false, else true. `pokemon` is the holder and `source` the taker (the holder itself when unset: takeItem's default)
    NSpeciesTakeItem -> case cKey c of
      EffectKey EffItem ix
        | Just sp <- lookup (itemId dx ix) takeItemSpecies
        , let isSp x = spBaseSpecies (speciesData dx (monBaseSpecies x)) == sp
        , isSp m || maybe False (isSp . monOf b0) (cSource c) -> returning stop
      _ -> keep
    -- muscleband.onBasePower (priority 16): `move.category === 'Physical'` -> chainModify([4505, 4096])
    NMuscleBand
      | Just mv <- cMove c, mvPhysical mv, not (mvStatus mv) -> chained (4505, 4096)
      | otherwise -> keep
    -- brightpowder.onModifyAccuracy(accuracy) (priority -2): `typeof accuracy !== 'number'` returns; else chainModify([3686, 4096]). The holder is the target
    NBrightPowder -> case relay of
      RInt _ -> chained (3686, 4096)
      _ -> keep
    -- zoomlens.onSourceModifyAccuracy(accuracy, target) (priority -2): `typeof accuracy === 'number' && !this.queue.willMove(target)` -> chainModify([4915, 4096]).
    -- The holder is the user and `target` the event's target, the defender
    NZoomLens -> case relay of
      RInt _ | isNothing (willMove b0 (cTarget c)) -> chained (4915, 4096)
      _ -> keep
    -- eviolite.onModifyDef(def, pokemon), onModifySpD (priority 2): `pokemon.baseSpecies.nfe` -> chainModify(1.5)
    NEviolite
      | spNfe (speciesData dx (monBaseSpecies m)) -> chained (3, 2)
      | otherwise -> keep
    -- floatstone.onModifyWeight(weighthg): `this.trunc(weighthg / 2)`
    NFloatStone -> case relay of
      RInt w -> returning (Replace (RInt (w `quot` 2)))
      _ -> keep
    -- ironball.onEffectiveness: read by 'Engine.Damage.hitTypeMod' (the event is not run: the type chart is a pure function)
    NIronBallEffectiveness -> keep
    -- shedshell.onTrapPokemon(pokemon) (priority -10): `pokemon.trapped = false`. It runs after the trapping handlers (priority 0) of the same event. A trap that
    -- Showdown stores as @'hidden'@ (Shadow Tag) is cleared by it too; the engine's flag is a Bool, whose one value covers both
    NShedShellTrap -> modify' (modifyMon holder (setTrapState False (.&. complement reqTrapHidden))) >> keep
    -- shedshell.onMaybeTrapPokemon(pokemon) (priority -10) (items.ts 5662-5665): `pokemon.maybeTrapped = false`
    NShedShellMaybeTrap -> modify' (modifyMon holder (setReqFlag reqMaybeTrapped False)) >> keep
    -- abilityshield.onSetAbility(ability, target, source, effect): logs (not kept) and returns null. The dispatcher's item gate exempts SetAbility from 'ignoringItem'
    -- (battle.ts 615 and 882), so Embargo and Magic Room do not lift the shield; Klutz does not either (the item has @ignoreKlutz@)
    -- (The item's other clauses by name, in Trace (abilities.ts 5129) and Gastro Acid (moves.ts 6446, 6454), are those bodies' own tests; Neutralizing Gas's
    -- `-block` for a shielded Pokemon (abilities.ts 2914) only logs.)
    -- (the `-block` line, the holder and `item: Ability Shield`, follows the `-ability` line of an ability that tried to take the ability, items.ts 11-16)
    -- (items.ts 12-14: an ability that tried to change the holder's, other than Trace, is named first: `-ability`, the source Pokemon and the ability)
    NAbilityShieldSetAbility -> do
      emitMsgs ([MAbility (identOf b0 src) [abilityBare dx ai] [] | Just (EffectKey EffAbility ai) <- [cEffect c], abilityId dx ai /= "trace", Just src <- [cSource c]]
        ++ [MBlock (identOf b0 holder) [itemFull dx "abilityshield"] []])
      returning (Replace RNull)
    -- utilityumbrella.onStart(pokemon): `if (!pokemon.ignoringItem()) return;` then, if `this.field.effectiveWeather()` is a sun or rain,
    -- `this.runEvent('WeatherChange', pokemon, pokemon, this.effect)`. (The source effect is not passed on: Protosynthesis's handler, the one listener, does not read it.)
    NUmbrellaStart -> when (ignoringItem dx b0 m) umbrellaFire >> keep
    -- utilityumbrella.onUpdate(pokemon): `if (!this.effectState.inactive) return; inactive = false;` and the same weather test and event. The state's 'esA' is `inactive`
    -- (1 true, 0 false, -1 absent)
    NUmbrellaUpdate
      | maybe False ((== 1) . esA) (ownerState b0 (cOwner c) (cKey c)) -> do
          setState c (\st -> st {esA = 0})
          umbrellaFire
          keep
      | otherwise -> keep
    -- utilityumbrella.onEnd(pokemon): the same weather test and event, then `inactive = true`
    -- (Magic Room's start ends the item of every Pokemon in play (moves.ts magicroom onFieldStart), which is when `inactive` matters: its end then runs Update)
    NUmbrellaEnd -> do
      umbrellaFire
      setState c (\st -> st {esA = 1})
      keep
    -- ------------------------------------------------------------------------------------------------------------------------------
    -- slice 10c (berries and eating, data/items.ts and data/abilities.ts). The holder of an Eat handler is the Pokemon that eats (`pokemon`, the event's target):
    -- the berry's holder for 'eatItem', the user of Bug Bite, Pluck and Cud Chew, the target of a Fling.
    -- cheriberry (848), aspearberry (292), rawstberry (5092), pechaberry (4521): `onUpdate` eats when the status is the berry's; `onEat` cures it under the same test
    NStatusBerryUpdate -> do
      when (statusBerryCures (itemId dx (itemIx (cKey c))) (monStatus m)) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NStatusBerryEat -> do
      when (statusBerryCures (itemId dx (itemIx (cKey c))) (monStatus m)) (void (cureStatus dx holder))
      keep
    -- persimberry.onUpdate (4542): `pokemon.volatiles['confusion']` -> `pokemon.eatItem()`; onEat: `pokemon.removeVolatile('confusion')` (as Lum's, no End event of its own)
    NPersimUpdate -> do
      when (hasVolatileId CConfusion m) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NPersimEat -> void (removeVolatileEnd dx holder CConfusion) >> keep
    -- ganlonberry (2398, Defense), liechiberry (3402, Attack), petayaberry (4561, Special Attack), apicotberry (262, Special Defense): `onEat` is `this.boost({ stat: 1 })`
    -- (the event's target and source, the berry as the effect: Ripen's ChangeBoost doubles it)
    NPinchBoostEat -> do
      let st = case itemId dx (itemIx (cKey c)) of
            "ganlonberry" -> BDef
            "liechiberry" -> BAtk
            "petayaberry" -> BSpa
            _ -> BSpd
      void (boostMon dx (cSource c) Nothing (Just (cKey c)) holder [(st, 1)])
      keep
    -- starfberry.onEat (6013-6035): the stats other than accuracy and evasion that are below +6, in `pokemon.boosts` order; `if (stats.length)` one is
    -- `this.sample(stats)` (a `random(n)` draw, even for one) and gets `this.boost({ stat: 2 })`
    NStarfEat -> do
      let cands = [s' | s' <- [BAtk, BDef, BSpa, BSpd, BSpe], boostOf s' (monBoosts m) < 6]
      unless (null cands) $ do
        i <- roll 0 (length cands)
        void (boostMon dx (cSource c) Nothing (Just (cKey c)) holder [(cands !! i, 2)])
      keep
    -- aguavberry (159), figyberry (2057), iapapaberry (2925), magoberry (3722), wikiberry (7752): onUpdate at a quarter of the HP (half with Gluttony: 'pinchBerryReady');
    -- onTryEatItem: `runEvent('TryHeal', pokemon, null, this.effect, pokemon.baseMaxhp / 3)`; onEat: `this.heal(pokemon.baseMaxhp / 3)`, then the nature that lowers
    -- the berry's stat (`pokemon.getNature().minus`: spd, atk, def, spe, spa) adds confusion (no source: the event's, no move)
    NHealBerryUpdate -> do
      when (pinchBerryReady dx b0 holder) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NHealBerryTryEatItem -> do
      r <- runEventEff dx (Just (cKey c)) EvTryHeal holder Nothing Nothing (RInt (max 1 (monMaxHp m `quot` 3)))
      returning (if relayTruthy r then Keep else stop)
    NHealBerryEat -> do
      void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 3)))
      let minus = natMinus (dxNatures dx V.! spNature (setSpreadOf b0 holder))
          disliked = case itemId dx (itemIx (cKey c)) of
            "aguavberry" -> 3
            "figyberry" -> 0
            "iapapaberry" -> 1
            "magoberry" -> 4
            _ -> 2
      when (minus == disliked) (void (addVolatileFx dx holder CConfusion (Just (cKey c))))
      keep
    -- oranberry (4415): onUpdate `pokemon.hp <= pokemon.maxhp / 2`, onTryEatItem TryHeal 10, onEat `this.heal(10)`
    NOranUpdate -> do
      when (monHp m * 2 <= monMaxHp m) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NOranTryEatItem -> do
      r <- runEventEff dx (Just (cKey c)) EvTryHeal holder Nothing Nothing (RInt 10)
      returning (if relayTruthy r then Keep else stop)
    NOranEat -> void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) 10) >> keep
    -- leppaberry.onUpdate (3370): `if (!pokemon.hp) return; if (pokemon.moveSlots.some(move => move.pp === 0)) pokemon.eatItem()`
    NLeppaUpdate -> do
      when (monHp m > 0 && any ((== 0) . msPP) (SV.toList (monMoves m))) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    -- leppaberry.onEat: the first slot with 0 PP, else the first below its maximum, gets 10 PP (20 with Ripen, which `hasAbility` reads), at most its maximum
    NLeppaEat -> do
      let slots = zip [0 :: Int ..] (SV.toList (monMoves m))
          pick = case [i | (i, ms) <- slots, msPP ms == 0] of
            i : _ -> Just i
            [] -> case [i | (i, ms) <- slots, msPP ms < msMaxPP ms] of
              i : _ -> Just i
              [] -> Nothing
          added = if hasAbility dx b0 holder (dxAbRipen dx) then 20 else 10
      forM_ pick $ \k -> do
        modify' (modifyMon holder (\x -> x {monMoves = SV.imap (\j ms -> if j == k then ms {msPP = min (msPP ms + added) (msMaxPP ms)} else ms) (monMoves x)}))
        -- (items.ts 3390: `-activate`, the holder, `item: Leppa Berry`, the slot's move, `[consumed]`)
        forM_ (monMoves m SV.!? k) $ \ms -> emitB (\bF -> MActivate (Just (identOf bF holder)) (maybeToList (effectNameOf (cKey c)) ++ [moveBareIx dx (msMove ms)]) [TConsumed])
      keep
    -- enigmaberry.onHit(target, source, move) (1858): `target.getMoveHitData(move).typeMod > 0` -> `if (target.eatItem()) this.heal(target.baseMaxhp / 4)`; the heal's source is the
    -- event's (the attacker) and its effect the berry. onTryEatItem: TryHeal for a quarter
    NEnigmaHit -> do
      case cMove c of
        -- (slice 10 codex: the typeMod recorded by that hit's damage ('mvHitTypeMod', battle-actions.ts 1854-1856), not a recomputation from the state after it: a
        -- fixed-damage move returns from getDamage before modifyDamage and records 0, and a super-effective hit that broke Disguise or Ice Face recorded 0)
        Just mv | mvHitTypeMod mv > 0 -> do
          ate <- eatItem dx holder False (Just holder) (Just (cKey c))
          when ate (void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 4))))
        _ -> pure ()
      keep
    NEnigmaTryEatItem -> do
      r <- runEventEff dx (Just (cKey c)) EvTryHeal holder Nothing Nothing (RInt (max 1 (monMaxHp m `quot` 4)))
      returning (if relayTruthy r then Keep else stop)
    -- jabocaberry.onDamagingHit (3100, Physical), rowapberry.onDamagingHit (5408, Special): `move.category === ... && source.hp && source.isActive &&
    -- !source.hasAbility('magicguard')` -> `if (target.eatItem()) this.damage(source.baseMaxhp / (target.hasAbility('ripen') ? 4 : 8), source, target)`. The event's target
    -- is an array (battle-actions.ts 1182), so the eat has no `source`; the damage is the berry's, to the attacker, from the holder. The holder may be at 0 HP:
    -- 'eatItem' lets these two berries eat then.
    NJabocaDamagingHit -> do
      case (cMove c, cSource c) of
        (Just mv, Just src)
          | (if itemId dx (itemIx (cKey c)) == "jabocaberry" then mvPhysical mv else not (mvPhysical mv) && not (mvStatus mv))
          , sm <- monOf b0 src, monHp sm > 0, monActive sm, not (hasAbility dx b0 src (dxAbMagicguard dx)) -> do
              ate <- eatItem dx holder False Nothing (Just (cKey c))
              when ate $ do
                let divisor = if hasAbility dx b0 holder (dxAbRipen dx) then 4 else 8
                void (damageMon dx src (Just holder) Nothing (Just (cKey c)) (max 1 (monMaxHp sm `quot` divisor)))
        _ -> pure ()
      keep
    -- chilanberry.onSourceModifyDamage (910): a Normal move, not on a Substitute, `target.eatItem()` (the event's target, the attacker, is its source) and chainModify(0.5)
    NChilanModifyDamage -> case cMove c of
      Just mv
        | typeIsId (mvType mv) (dxTyNormal dx)
        , not (isJust (monSubstituteHp m) && not (mrBypassSub (mvRule mv)) && not (mvInfiltrates mv)) -> do
            ate <- eatItem dx holder False (Just (cTarget c)) (Just (cKey c))
            when ate (emit (MEndItem (identOf b0 holder) (itemIx (cKey c)) [TWeaken])) -- (items.ts 925)
            if ate then chained (1, 2) else keep
      _ -> keep
    -- micleberry.onResidual (4090): the pinch test, `pokemon.eatItem()`; onEat: `pokemon.addVolatile('micleberry')`; the volatile's onSourceAccuracy (the user of
    -- the move is the holder): `if (!move.ohko) { source.removeVolatile('micleberry'); if (typeof accuracy === 'number') return chainModify([4915, 4096]) }`
    NMicleResidual -> do
      when (pinchBerryReady dx b0 holder) (void (eatItem dx holder False (Just holder) (Just (cKey c))))
      keep
    NMicleEat -> void (addVolatileFx dx holder CMicleBerry (Just (cKey c))) >> keep
    NMicleAccuracy -> case cMove c of
      Just mv | mrOhko (mvRule mv) == NoOhko -> do
        -- (items.ts 4111: `this.add('-enditem', source, 'Micle Berry')`, the user of the move, before the volatile goes)
        emit (MEndItem (identOf b0 holder) (M.findWithDefault (-1) "micleberry" (dxItemIx dx)) [])
        modify' (modifyMon holder (removeVolatile dx (fromEnum CMicleBerry)))
        case relay of
          RInt _ -> chained (4915, 4096)
          _ -> keep
      _ -> keep
    -- gluttony.onStart and onDamage (1619): `pokemon.abilityState.gluttony = true` ('esA' 1)
    NGluttonyStart -> setState c (\st -> st {esA = 1}) >> keep
    NGluttonyDamage -> setState c (\st -> st {esA = 1}) >> keep
    -- cheekpouch.onEatItem (492): `this.heal(pokemon.baseMaxhp / 3)`: the event's target and source, the ability the effect
    NCheekPouchEatItem -> do
      void (battleHeal dx holder (cSource c) Nothing (Just (cKey c)) (max 1 (monMaxHp m `quot` 3)))
      keep
    -- cudchew.onEatItem(item, pokemon, source, effect) (742): `item.isBerry && (!effect || !['bugbite', 'pluck'].includes(effect.id))` -> `berry = item` ('esA'),
    -- `counter = 2` ('esB'), minus one when the queue is empty (`!this.queue.peek()`: eaten during the residual action). Bug Bite and Pluck run EatItem with their move
    -- ('cMove'); every other eat (a berry's own, Stuff Cheeks, Teatime, Fling) has an effect that is none of them.
    NCudChewEatItem -> do
      case relay of
        RText t
          | Just ix <- M.lookup t (dxItemIx dx), isBerryItem dx ix
          , not (maybe False (\mv0 -> isMove mv0 (dxMvBugbite dx) || isMove mv0 (dxMvPluck dx)) (cMove c)) ->
              setState c (\st -> st {esA = ix, esB = if SV.null (bQueue b0) then 1 else 2})
        _ -> pure ()
      keep
    -- cudchew.onResidual(pokemon) (order 28, subOrder 2): `if (!this.effectState.berry || !pokemon.hp) return; if (--this.effectState.counter <= 0)`: the berry is eaten
    -- again (`singleEvent('Eat', item, null, pokemon, null, null)`, then `runEvent('EatItem', pokemon, null, null, item)` if that was truthy, then
    -- `if (item.onEat) pokemon.ateBerry = true`), and the memory is deleted
    NCudChewResidual -> do
      case ownerState b0 (cOwner c) (cKey c) of
        Just st | esA st >= 0, monHp m > 0 -> do
          let left = esB st - 1
          if left > 0
            then setState c (\x -> x {esB = left})
            else do
              let ix = esA st
                  key = EffectKey EffItem ix
              activateOwn c -- (`-activate`, `ability: Cud Chew`, then `-enditem` and the eating)
              emit (MEndItem (identOf b0 holder) ix [TEat]) -- (abilities.ts 758: `-enditem`, the Pokemon, the berry and `[eat]`)
              ate <- case effectOf dx key >>= \cn -> condSpec cn POwn EvEat >>= hsBody of
                Nothing -> pure True
                Just body -> relayTruthy <$> singleBodyFx dx EvEat body key (OwnMon holder) holder Nothing Nothing Nothing RNone
              when ate (void (runEvent dx EvEatItem holder Nothing Nothing (RText (itemId dx ix))))
              when (itemHasOnEat dx ix) (modify' (modifyMon holder (modTurn (\tn -> tn {mtAteBerry = True}))))
              setState c (\x -> x {esA = -1, esB = -1})
        _ -> pure ()
      keep
    -- harvest.onResidual(pokemon) (1801, order 28, subOrder 2): `this.field.isWeather(['sunnyday', 'desolateland']) || this.randomChance(1, 2)` (the field's weather; sun
    -- skips the draw), then `pokemon.hp && !pokemon.item && this.dex.items.get(pokemon.lastItem).isBerry` -> `pokemon.setItem(pokemon.lastItem); pokemon.lastItem = ''`
    NHarvestResidual -> do
      let sun = maybe False (`elem` knownIds [dxFcSunnyday dx, dxFcDesolateland dx]) (effectiveWeather dx b0)
      go <- if sun then pure True else randomChance 1 2
      when (go && monHp m > 0 && monItem m == noItem && isBerryItem dx (monLastItem m)) $ do
        void (setItem dx holder (monLastItem m))
        modify' (modifyMon holder (modTurn (\tn -> tn {mtLastItem = noItem})))
        -- (abilities.ts 1809: `-item`, the Pokemon, its item and `[from] ability: Harvest`, after the setItem)
        emitB (\bF -> MItem (identOf bF holder) (monLastItem m) [TFrom (abilityFull dx "harvest")])
      keep
    -- ripen (3843). onTryHeal(damage, target, source, effect): `if (!effect) return; ... if (effect.isBerry) return this.chainModify(2)`; onChangeBoost: a berry's boost
    -- is doubled; onSourceModifyDamage (priority -1): `target.abilityState.berryWeaken` (the holder's, 'esA' 1) -> reset and chainModify(0.5); onEatItem: records whether
    -- the berry eaten is one of the eighteen resist berries (Chilan included)
    NRipenTryHeal -> do
      -- (`effect.name === 'Berry Juice' || effect.name === 'Leftovers'`: `-activate`, the target, `ability: Ripen`)
      when (case cEffect c of Just (EffectKey EffItem i) -> i == dxItLeftovers dx || i == dxItBerryjuice dx; _ -> False) (activateOwn c)
      case cEffect c of
        Just (EffectKey EffItem i) | isBerryItem dx i -> chained (2, 1)
        _ -> keep
    NRipenChangeBoost -> case (cEffect c, relay) of
      (Just (EffectKey EffItem i), RBoosts t) | isBerryItem dx i -> returning (Replace (RBoosts [(st, v * 2) | (st, v) <- t]))
      _ -> keep
    NRipenSourceModifyDamage -> case ownerState b0 (cOwner c) (cKey c) of
      Just st | esA st == 1 -> setState c (\x -> x {esA = 0}) >> chained (1, 2)
      _ -> keep
    NRipenEatItem -> do
      case relay of
        RText t -> setState c (\st -> st {esA = if t `elem` ripenWeakenBerries then 1 else 0})
        _ -> pure ()
      keep
    -- unnerve (5260) and As One's Unnerve half (249-255, 'unnerveHandlers'): onStart `if (this.effectState.unnerved) return; ... unnerved = true`, onEnd `unnerved = false`, onFoeTryEatItem
    -- `return !this.effectState.unnerved` ('esA' 1 is true; absent is -1)
    -- (unnerve 5262-5264: `-ability` Unnerve; As One 252-254, 277-279: `-ability` As One, then `-ability` Unnerve; neither when already unnerved)
    NUnnerveStart -> do
      let unnerved = maybe False ((== 1) . esA) (ownerState b0 (cOwner c) (cKey c))
          asOneHolder = case cKey c of EffectKey EffAbility i -> abilityId dx i `elem` ["asoneglastrier", "asonespectrier"]; _ -> False
      unless unnerved $
        emitMsgs ([MAbility (identOf b0 holder) [Literal LAsOne] [] | asOneHolder] ++ [MAbility (identOf b0 holder) [effText dx "Unnerve"] []])
      setState c (\st -> st {esA = 1}) >> keep
    NUnnerveEnd -> setState c (\st -> st {esA = 0}) >> keep
    NUnnerveFoeTryEatItem -> case ownerState b0 (cOwner c) (cKey c) of
      Just st | esA st == 1 -> returning stop
      _ -> keep
    -- slice 9c: the volatile moves' bodies, in 'runNative9c'
    _ -> runNative10f dx n c relay
  where
    -- slice 10b. The tail common to utilityumbrella's three handlers: `if (['sunnyday', 'raindance', 'desolateland', 'primordialsea'].includes(this.field.effectiveWeather()))
    -- this.runEvent('WeatherChange', pokemon, pokemon, this.effect)`. `field.effectiveWeather()` is the field's, not the holder's.
    umbrellaFire = do
      bw <- get
      when (maybe False (`elem` dxUmbrellaWeathers dx) (effectiveWeather dx bw)) $
        void (runEvent dx EvWeatherChange (cHolder c) (Just (cHolder c)) Nothing RNone)
    -- slice 9d: the move an effect's state names (a Dex move index in the key of @pick@), as its id
    stateMoveId bb owner key pick = case ownerState bb owner key of
      Just st | pick st >= 0 -> mvId (moveData dx (pick st))
      _ -> ""
    -- slice 9e: healingwish.condition.onSwap, lunardance.condition.onSwap
    healingWishSwap withPP = do
      b <- get
      let holder' = cHolder c
          mon = monOf b holder'
          shortPP = withPP && any (\ms -> msPP ms < msMaxPP ms) (SV.toList (monMoves mon))
      when (not (monFainted mon) && (monHp mon < monMaxHp mon || monStatus mon /= StatusNone || shortPP)) $ do
        -- `target.heal(target.maxhp); target.clearStatus()`: clearStatus returns first when there is no status (pokemon.ts 1777), so the statusState
        -- survives (a Pokemon Rest put to sleep and a Lum Berry woke keeps Rest's `time` and `startTime`, moves.ts 14988-14994)
        modify' (modifyMon holder' (\x ->
          (if monStatus x /= StatusNone then clearStatus dx else id) x
            { monHp = monMaxHp x
            , monMoves = if withPP then SV.map (\ms -> ms {msPP = msMaxPP ms}) (monMoves x) else monMoves x }))
        -- data/moves.ts 8379-8381, 10603-10605: `this.add('-heal', target, target.getHealth, '[from] move: Healing Wish')` (Lunar Dance likewise), before the condition goes
        bW <- get
        emit (MHeal (identOf bW holder') (healthOf (monOf bW holder')) [TFrom (Full (EMove (moveIxNamed dx (if withPP then "lunardance" else "healingwish"))))])
        case cOwner c of
          OwnSlot sp | EffectKey _ ci <- cKey c -> void (removeSlotCondition dx sp ci)
          _ -> pure ()
      pure (Res Keep (cMod c))
    -- the item of an item effect key
    itemIx k = case k of EffectKey _ i -> i
    -- slice 9i: `effect?.name === 'Mirror Herb'`
    byMirrorHerb = case cEffect c of
      Just (EffectKey EffItem i) -> i == dxItMirrorherb dx
      _ -> False
    -- the edits the earlier handlers of this event made to the move ('RMoveEdits')
    edits = case relay of RMoveEdits es -> es; _ -> []
    -- slice 10e: scrappy's and mindseye's `move.ignoreImmunity['Fighting'] = ['Normal'] = true` ('MEIgnoreImmunityType' of the two type ids)
    ignoreFightingNormal = [MEIgnoreImmunityType t | tn <- ["Fighting", "Normal"], Just t <- [typeIdNamed dx tn]]
    -- slice 10e: bigroot's `['drain', 'leechseed', 'ingrain', 'aquaring', 'strengthsap'].includes(effect.id)`: the drain, the three volatiles, the move
    bigRootCause = case cEffect c of
      Just (EffectKey EffDrain _) -> True
      Just (EffectKey EffVolatile i) -> i `elem` map fromEnum [CLeechSeed, CIngrain, CAquaRing]
      Just (EffectKey EffMove _) -> maybe False (`isMove` dxMvStrengthsap dx) (cMove c)
      _ -> False
    -- slice 8a: `source && target === source` of the TryBoost handlers: a boost the holder causes itself (Guard Dog's, Weak Armor's)
    selfCaused ctx = cSource ctx == Just (cHolder ctx)
    -- `!(effect as ActiveMove).secondaries`: the effect that lowers the stat is no move with secondaries (the `-fail` lines of the stat-protecting abilities and items)
    noSecondaries = not (moveWithSecondaries c)
    -- `this.add('-fail', target, 'unboost'[, stat], '[from] ability: X', `[of] ${target}`)`: the holder, the stat if the ability names one, the running ability or item
    unboostFail stat = emitB (\bF -> MFail (identOf bF (cHolder c)) (Literal LUnboost : [Literal (LStat st) | Just st <- [stat]])
      ([TFrom e | Just e <- [effectNameOf (cKey c)]] ++ [TOf (identOf bF (cHolder c))]))
    -- `effect.name === ...` for an ability as the boost's effect
    byAbility ctx name = case cEffect ctx of
      Just (EffectKey EffAbility i) -> i == name
      _ -> False
    -- vesselofruin: `move.ruinedSpA` names the holder; the slot is the side and the original position
    ruinSlot = actorCode -- (slice 9j: the one code of a Pokemon, side * 8 + position)
    oppositeGenders g1 g2 = (g1 == GenderM && g2 == GenderF) || (g1 == GenderF && g2 == GenderM)
    -- flamebody, static: a contact move and a 3 in 10 draw, then the attacker's status (effect: the ability, source: the holder)
    contactStatus st = case (cMove c, cSource c) of
      (Just mv, Just src) -> do
        bC <- get
        when (checkMoveMakesContact dx bC mv src) $ do
          hit <- randomChance 3 10
          when hit (void (trySetStatusFx dx src st (Just (cHolder c)) (Just (cKey c))))
        pure (Res Keep (cMod c))
      _ -> pure (Res Keep (cMod c))
    -- slice 10d. The Electric absorbs: `target !== source && move.type === T` -> `this.boost({stat: 1})` (the event's target and source, and the running ability as the
    -- effect), `return null` whether or not the boost happened (Sap Sipper's shape: Lightning Rod, Motor Drive)
    absorbBoost ty st = case (cMove c, cSource c) of
      (Just mv, Just src) | src /= cHolder c, typeIsNamed dx (mvType mv) ty -> do
        done <- boostMon dx (Just src) (Just mv) (Just (cKey c)) (cHolder c) [(st, 1)]
        unless done (immuneFrom c (cHolder c))
        pure (Res (Replace (RBool False)) (cMod c))
      _ -> pure (Res Keep (cMod c))
    -- `target !== source && move.type === T` -> `this.heal(target.baseMaxhp / 4)`, null (Water Absorb's shape: Earth Eater)
    absorbHeal ty = case (cMove c, cSource c) of
      (Just mv, Just src) | src /= cHolder c, typeIsNamed dx (mvType mv) ty -> do
        bH <- get
        healed <- battleHeal dx (cHolder c) (Just src) Nothing (Just (cKey c)) (max 1 (monMaxHp (monOf bH (cHolder c)) `quot` 4))
        unless healed (immuneFrom c (cHolder c))
        pure (Res (Replace (RBool False)) (cMod c))
      _ -> pure (Res Keep (cMod c))
    -- the weather the running @Weather@ event names (`effect.id`)
    weatherEffectIs names = case cEffect c of
      Just k@(EffectKey EffWeather _) -> maybe False ((`elem` names) . cnId) (effectOf dx k)
      _ -> False
    -- a status the holder carries now, for the Update cures
    cureWhen sts = do
      bC <- get
      when (monStatus (monOf bC (cHolder c)) `elem` sts) (activateOwn c >> void (cureStatus dx (cHolder c)))
      pure (Res Keep (cMod c))
    -- the `eject` key of the holder's item state ('esA': 1 set, -1 absent)
    ejectSet mm = esA (monItemState mm) == 1
    -- a no-op when the state is gone (the item was used up or lost)
    setEject v = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) st {esA = v} bb) (ownerState bb (cOwner c) (cKey c)))
    duration d = pure (Res (Replace (RInt d)) (cMod c))
    -- the weather this handler belongs to is the effective weather as the Pokemon sees it
    ownWeather b a = let EffectKey _ ci = cKey c in effectiveWeatherOf dx b a == Just ci
    paradoxBoost ix nd = do
      b <- get
      case ownerState b (cOwner c) (cKey c) of
        -- `this.effectState.bestStat !== stat || pokemon.ignoringAbility()` returns (Neutralizing Gas, an inactive holder)
        Just st | esA st == ix -> if ignoringAbility dx b (cHolder c) then pure (Res Keep (cMod c)) else chained nd
        _ -> pure (Res Keep (cMod c))
    fromBoosterOf b a cid = maybe False ((== 1) . esB) (effectState (monOf b a) (EffectKey EffVolatile (fromEnum cid)))
    -- boosterenergy.onUpdate(pokemon): once started, a Protosynthesis holder with no sun uses the item and adds the
    -- volatile (the effect is Booster Energy: fromBooster), then a Quark Drive holder with no Electric Terrain
    boosterUpdate = do
      b0 <- get
      case ownerState b0 (cOwner c) (cKey c) of
        Just st | esA st == 1 -> do
          paradox (dxAbProtosynthesis dx) CProtosynthesis (\b -> effectiveWeather dx b /= Nothing && effectiveWeather dx b == knownId (dxFcSunnyday dx))
          paradox (dxAbQuarkdrive dx) CQuarkDrive (\b -> effectiveTerrain b /= Nothing && effectiveTerrain b == knownId (dxFcElectricterrain dx))
        _ -> pure ()
      pure (Res Keep (cMod c))
    paradox name cid active = do
      b <- get
      when (hasAbility dx b (cHolder c) name && not (active b)) $ do
        used <- useItem dx (cHolder c) (Just (cKey c))
        when used (void (addVolatileFx dx (cHolder c) cid (Just (cKey c))))
    moveTypePower ty cond nd = case cMove c of
      Just mv | typeIsNamed dx (mvType mv) ty, cond -> chained nd
      _ -> pure (Res Keep (cMod c))
    setTerrainNamed ci0 = case knownId ci0 of
      Just ci -> do
        ok <- setTerrainFx dx ci (cHolder c) (Just (cKey c))
        -- hadronengine.onStart (data/abilities.ts 1783-1787): `if (!this.field.setTerrain('electricterrain') && this.field.isTerrain('electricterrain'))` `-activate`
        bT <- get
        when (not ok && fTerrain (bField bT) == ci && cKey c == EffectKey EffAbility (dxAbHadronengine dx)) (activateOwn c)
        pure (Res Keep (cMod c))
      Nothing -> pure (Res Keep (cMod c))
    inSun b a =
      let sun = [dxFcSunnyday dx, dxFcDesolateland dx]
       in maybe False (`elem` sun) (effectiveWeatherOf dx b a)
    setWeatherNamed ci0 = case knownId ci0 of
      Just ci -> do
        ok <- setWeather dx ci (cHolder c) True
        -- orichalcumpulse.onStart (3089-3095): `if (setWeather('sunnyday')) -activate pokemon 'Orichalcum Pulse' [source]` else, if the sun is up, `-activate pokemon 'ability: Orichalcum Pulse'`
        bW <- get
        when (cKey c == EffectKey EffAbility (dxAbOrichalcumpulse dx)) $
          if ok
            then emit (MActivate (Just (identOf bW (cHolder c))) [effNamed dx "Orichalcum Pulse"] [TSource])
            else when (effectiveWeather dx bW == Just ci) (activateOwn c)
        pure (Res Keep (cMod c))
      Nothing -> pure (Res Keep (cMod c))
    weatherStat ty = do
      b <- get
      let mm = monOf b (cHolder c)
      case relay of
        RInt v | hasTypeNamed dx ty mm, ownWeather b (cHolder c) -> do
          fmt <- gets bFormat
          pure (Res (Replace (RInt (modify fmt v 6144))) (cMod c))
        _ -> pure (Res Keep (cMod c))
    screenDamage physical = case (cMove c, cSource c, cOwner c) of
      (Just mv, Just defender@(Actor dp _), OwnSide sp)
        | defender /= cHolder c
        , dp == sp
        , not (mvStatus mv)
        , mvPhysical mv == physical
        , not (cCrit c)
        , not (mvInfiltrates mv) -> chained (1, 2) -- slice 8e: `!move.infiltrates` (data/moves.ts 14867, 10342)
      _ -> pure (Res Keep (cMod c))
    getLayers = gets (\b -> maybe 0 esA (ownerState b (cOwner c) (cKey c)))
    setLayers v = modify' (\b -> maybe b (\st -> setOwnerState (cOwner c) (cKey c) st {esA = v} b) (ownerState b (cOwner c) (cKey c)))
    restartLayers limit = do
      layers <- getLayers
      bL <- get
      if layers >= limit
        then pure (Res stop (cMod c))
        else emitMsgs (fieldLogMsgs dx bL (cKey c) (cOwner c) (cSource c) (cEffect c) True) >> setLayers (layers + 1) >> pure (Res Keep (cMod c)) -- (`-sidestart` again for the new layer: 17525, 19774)
    defrost = maybe False (mrDefrost . mvRule) (cMove c)
    chained nd = do
      fmt <- gets bFormat
      let !out = Res Keep (chainModify fmt (cMod c) nd)
      pure out
    -- slice 9a. embodyaspect*.onStart(pokemon): `pokemon.baseSpecies.name === '<forme>-Tera' && pokemon.terastallized && !this.effectState.embodied`
    -- -> `embodied = true` (the ability state's esA, 1), `this.boost({stat: 1}, pokemon)`. baseSpecies is the species: only a Tera forme change
    -- (permanent) differs from it, and a fainted one is back to the set's forme
    embodyAspect sid stat = do
      b <- get
      let hm = monOf b (cHolder c)
      if spId (speciesData dx (monSpecies hm)) == sid && monTerastallized hm && esA (monAbilityState hm) /= 1
        then do
          modify' (modifyMon (cHolder c) (\x -> x {monAbilityState = (monAbilityState x) {esA = 1}}))
          void (boostMon dx Nothing Nothing (Just (cKey c)) (cHolder c) [(stat, 1)])
          pure (Res Keep (cMod c))
        else pure (Res Keep (cMod c))
    baseArceus x = spBaseSpecies (speciesData dx (monBaseSpecies x)) == "Arceus"
    mimikyu x = spId (speciesData dx (monSpecies x)) `elem` ["mimikyu", "mimikyutotem"]
    disableStatus ms =
      let mv = moveData dx (msMove ms)
       in mvStatus mv && not (isMove mv (dxMvMefirst dx))
    setStage holder v = modify' (modifyMon holder (\x -> x {monStatusState = (monStatusState x) {esA = v}}))
    -- the running effect's own state, changed in place
    setState c' f = modify' (\b -> maybe b (\st -> setOwnerState (cOwner c') (cKey c') (f st) b) (ownerState b (cOwner c') (cKey c')))
    -- the TryHit of the protect family: the attacker is `cSource`, the move `cMove`. A move without the protect flag passes; else
    -- the punishment for contact (checkMoveMakesContact: the contact flag; Protective Pads is not accepted) runs, then NOT_FAIL
    protectBlock punish = case (cMove c, cSource c) of
      (Just mv, Just src) | mrProtect (mvRule mv) -> do
        activateTarget c (moveFull dx "protect") -- (`-activate`, `move: Protect`: the same line for Protect, Spiky Shield, Baneful Bunker, Burning Bulwark and Silk Trap)
        -- slice 9d. `const lockedmove = source.getVolatile('lockedmove'); if (lockedmove) { // Outrage counter is reset
        -- if (source.volatiles['lockedmove'].duration === 2) delete source.volatiles['lockedmove'] }` (data/moves.ts 1015-1021, 13996-14002,
        -- 17569-17575), before the contact punishment: the volatile goes with no End event (no confusion)
        srcL <- gets (\bb -> effectState (monOf bb src) (EffectKey EffVolatile (fromEnum CLockedMove)))
        case srcL of
          Just st | esDuration st == 2 -> modify' (modifyMon src (removeVolatile dx (fromEnum CLockedMove)))
          _ -> pure ()
        bC <- get
        when (checkMoveMakesContact dx bC mv src) $ do
          srcM <- gets (`monOf` src)
          forM_ punish (\f -> f src srcM)
        pure (Res (Replace (RText "")) (cMod c))
      _ -> pure (Res Keep (cMod c))


-- ---------------------------------------------------------------------------
-- slice 10f: charge, two-turn, accuracy, grounding and volatile moves

-- | @queue.cancelMove(pokemon)@ (battle-queue.ts): the first queued @move@ action of the Pokemon is taken out (Gravity, Smack Down against a Fly or Bounce user).
cancelMove :: Actor -> Battle -> Battle
cancelMove a b = case SV.findIndex (\ac -> acKind ac == KMove && acActor ac == Just a) (bQueue b) of
  Just i -> b {bQueue = SV.take i (bQueue b) <> SV.drop (i + 1) (bQueue b)}
  Nothing -> b

-- | @field.getPseudoWeather('gravity')@.
gravityUp :: Dex -> Battle -> Bool
gravityUp dx b = dxGravity dx >= 0 && SV.any (\(CondEntry i _) -> i == dxGravity dx) (fPseudo (bField b))

-- | The state of a volatile of a Pokemon, changed in place (when the Pokemon holds it).
setVolatileState :: Actor -> CondId -> (EffectState -> EffectState) -> Battle -> Battle
setVolatileState a cid f b = let key = EffectKey EffVolatile (fromEnum cid) in
  maybe b (\st -> setOwnerState (OwnMon a) key (f st) b) (ownerState b (OwnMon a) key)

-- | The handler bodies of the slice 10f volatiles, pseudo-weathers and abilities (data/moves.ts @condition@ blocks, data/abilities.ts).
runNative10f :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative10f dx n !c relay = do
  b <- get
  let holder = cHolder c
      m = monOf b holder
      keep = pure (Res Keep (cMod c))
      returning o = pure (Res o (cMod c))
      key = cKey c
      volId = case key of EffectKey _ i -> i
      setState f = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) key (f st) bb) (ownerState bb (cOwner c) key))
      myState = ownerState b (cOwner c) key
      chained nd = do
        fmt <- gets bFormat
        pure (Res Keep (chainModify fmt (cMod c) nd))
      moveIs ids = maybe False ((`elem` ids) . mvId) (cMove c)
      -- gravity.condition.onBeforeMove, onModifyMove (data/moves.ts 7828-7838): `cant`, the mover (the event's target), `move: Gravity` and the move; the handler returns false
      gravityCant = case cMove c of
        Just mv | moveHasFlag FlGravity (mvRule mv) -> emit (MCant (identOf b (cTarget c)) [moveFull dx "gravity", moveBareIx dx (mvIx mv)] []) >> returning stop
        _ -> keep
      -- the moves a charge volatile lets through (`move.id` lists of the @condition@ blocks): Fly and Bounce (Gust and Twister double; Sky Uppercut, Thunder, Hurricane,
      -- Smack Down and Thousand Arrows reach), Dig (Earthquake, Magnitude), Dive (Surf, Whirlpool)
      semiReach
        | volId == fromEnum CFly || volId == fromEnum CBounce = ["gust", "twister", "skyuppercut", "thunder", "hurricane", "smackdown", "thousandarrows"]
        | volId == fromEnum CDig = ["earthquake", "magnitude"]
        | otherwise = ["surf", "whirlpool"]
      -- `move && source === this.effectState.target && target === this.effectState.source` of Lock-On's two handlers: the holder attacks the Pokemon it locked on
      lockedOn = case (cMove c, myState) of
        (Just _, Just st) -> esA st == actorCode (cTarget c)
        _ -> False
      semiDouble
        | volId == fromEnum CFly || volId == fromEnum CBounce = ["gust", "twister"]
        | otherwise = semiReach
  case n of
    -- fly, bounce, dig, dive .condition.onInvulnerability(target, source, move) (data/moves.ts 1737, 3606, 3772, 5922): a move of the list returns (it hits); every other
    -- move returns `false` (it misses: `hitStepInvulnerabilityEvent`)
    NSemiInvulnerable -> if moveIs semiReach then keep else returning stop
    -- fly.condition.onSourceModifyDamage (5934), dig's (3620), dive's (3789): `chainModify(2)` for the moves of the list; bounce's is `onSourceBasePower` (1752), Gust and
    -- Twister. The holder is the Pokemon being hit (the event's source)
    NSemiSourceDamage -> if moveIs semiDouble then chained (2, 1) else keep
    -- dig, dive .condition.onImmunity(type, pokemon) (3611, 3778): `if (type === 'sandstorm' || type === 'hail') return false`
    NSemiImmunity -> case relay of
      RText t | t `elem` ["sandstorm", "hail"] -> returning stop
      _ -> keep
    -- gravity.condition.durationCallback(source, effect) (data/moves.ts 7779-7785): 7 with Persistent (no legal holder), else 5
    NGravityDuration -> returning (Replace (RInt 5))
    -- gravity.condition.onFieldStart (7786-7822): `for (const pokemon of this.getAllActive())`: a Pokemon in Fly or Bounce loses the volatile (`removeVolatile('bounce') ||
    -- removeVolatile('fly')`, each with its End event), its queued move is cancelled and `twoturnmove` goes; Magnet Rise is deleted with no End event; the Pokemon is
    -- told `-activate`. (Sky Drop and Telekinesis, 7799-7810, are no accepted volatile: Sky Drop and Telekinesis are Past moves (data/moves.ts, `isNonstandard: 'Past'`), so no legal Gen 9 Pokemon has a source. Unreachable.)
    NGravityStart -> do
      emitMsgs (fieldLogMsgs dx b (cKey c) (cOwner c) (cSource c) (cEffect c) True) -- (`-fieldstart` of Gravity, before the Pokemon in the air come down)
      forM_ (getAllActive False b) $ \a -> do
        bounced <- removeVolatileEnd dx a CBounce
        flew <- if bounced then pure False else removeVolatileEnd dx a CFly
        when (bounced || flew) $ do
          modify' (cancelMove a)
          void (removeVolatileEnd dx a CTwoTurnMove)
        bG <- get
        let hadRise = hasVolatileId CMagnetRise (monOf bG a)
        modify' (modifyMon a (removeVolatile dx (fromEnum CMagnetRise)))
        -- (data/moves.ts 7810: `if (applies) this.add('-activate', pokemon, 'move: Gravity')`: a Pokemon in Fly or Bounce, or with Magic Rise, was brought down)
        when (bounced || flew || hadRise) (emitB (\bF -> MActivate (Just (identOf bF a)) [moveFull dx "gravity"] []))
      keep
    -- gravity.condition.onModifyAccuracy(accuracy) (7823-7826): `if (typeof accuracy !== 'number') return; return this.chainModify([6840, 4096])`
    NGravityModifyAccuracy -> case relay of
      RInt _ -> chained (6840, 4096)
      _ -> keep
    -- gravity.condition.onDisableMove(pokemon) (7827-7833): every move slot with the `gravity` flag is disabled
    NGravityDisableMove -> do
      modify' (modifyMon holder (disableSlots (moveHasFlag FlGravity . mvRule . moveData dx . msMove))) -- slice 10z: `disableMove` overwrites a hidden disable (pokemon.ts 1654), as every visible one
      keep
    -- gravity.condition.onBeforeMove(pokemon, target, move) (7835-7840) and onModifyMove (7841-7846): a move with the `gravity` flag is `cant` and returns false
    NGravityBeforeMove -> gravityCant
    NGravityModifyMove -> gravityCant
    -- gravapple.onBasePower(basePower) (data/moves.ts 7745-7751): `if (this.field.getPseudoWeather('gravity')) return this.chainModify(1.5)`
    NGravAppleBasePower -> if gravityUp dx b then chained (3, 2) else keep
    -- echoedvoice.condition.onFieldStart (4437-4439): `this.effectState.multiplier = 1`; onFieldRestart (4440-4446): once a turn (`duration !== 2`) the duration is 2 again
    -- and the multiplier grows up to 5
    -- (the multiplier is the state's 'esB': the compare reads a pseudo-weather's 'esA' as `layers`, which Showdown's state does not have here)
    NEchoedVoiceStart -> setState (\st -> st {esB = 1}) >> keep
    NEchoedVoiceRestart -> do
      setState (\st -> if esDuration st /= 2 then st {esDuration = 2, esB = if esB st < 5 then esB st + 1 else esB st} else st)
      keep
    -- focuspunch.condition.onHit(pokemon, source, move) (5982-5986): a hit by a move that is not Status loses the focus (`lostFocus`: the state's esA)
    NFocusPunchHit -> do
      when (maybe False (not . mvStatus) (cMove c)) (setState (\st -> st {esA = 1}))
      keep
    -- focuspunch.condition.onTryAddVolatile(status, pokemon) (5987-5989): `if (status.id === 'flinch') return null`
    NFocusPunchTryAddVolatile -> if relay == RText "flinch" then returning stop else keep
    -- beakblast.condition.onHit(target, source, move) (1131-1135): a contact attacker is burned: `source.trySetStatus('brn', target)`, the volatile the effect
    -- (`this.battle.effect` while its handler runs)
    NBeakBlastHit -> do
      case (cMove c, cSource c) of
        (Just mv, Just src) | checkMoveMakesContact dx b mv src -> void (trySetStatusFx dx src Brn (Just holder) (Just key))
        _ -> pure ()
      keep
    -- charge.condition.onBasePower(basePower, attacker, defender, move) (priority 9, 2287-2292): an Electric move doubles
    NChargeBasePower -> if maybe False (\mv -> typeIsId (mvType mv) (dxTyElectric dx)) (cMove c) then chained (2, 1) else keep
    -- charge.condition.onMoveAborted and onAfterMove(pokemon, target, move) (2293-2303): an Electric move that is not Charge ends the volatile
    NChargeAfterMove -> do
      when (maybe False (\mv -> typeIsId (mvType mv) (dxTyElectric dx) && not (isMove mv (dxMvCharge dx))) (cMove c)) (void (removeVolatileEnd dx holder CCharge))
      keep
    -- aquaring.condition.onResidual (order 6, 480-483), ingrain's (order 7, 9627-9629): `this.heal(pokemon.baseMaxhp / 16)`: no source, the volatile the effect
    NAquaRingResidual -> void (battleHeal dx holder Nothing Nothing (Just key) (max 1 (monMaxHp m `quot` 16))) >> keep
    -- ingrain.condition.onTrapPokemon(pokemon) (9630-9632): `pokemon.tryTrap()`
    NIngrainTrap -> void (tryTrap dx holder) >> keep
    -- ingrain.condition.onDragOut(pokemon) (9634-9637): `-activate`, `return null`: Roar, Whirlwind, Dragon Tail and Circle Throw fail to move it
    NIngrainDragOut -> activateTarget c (moveFull dx "ingrain") >> returning stop -- (data/moves.ts 9637: `-activate`, the Pokemon, `move: Ingrain`)
    -- allyswitch.condition.onStart (338-340): `this.effectState.counter = 3` (the state's esA)
    NAllySwitchStart -> setState (\st -> st {esA = 3}) >> keep
    -- allyswitch.condition.onRestart(pokemon) (341-357): `const counter = this.effectState.counter || 1; success = this.randomChance(1, counter)`; a failure deletes the
    -- volatile (no End event) and returns false; a success triples the counter (up to 729) and restores the duration to 2
    NAllySwitchRestart -> do
      let counter = case myState of Just st | esA st /= 0 -> esA st; _ -> 1
      ok <- randomChance 1 counter
      if not ok
        then modify' (modifyMon holder (removeVolatile dx volId)) >> returning stop
        else do
          setState (\st -> st {esA = if counter < 729 then counter * 3 else counter, esDuration = 2})
          keep
    -- defensecurl.condition.onRestart, minimize's (`onRestart: () => null`): a second use does not add the volatile again (the stat boost may still work)
    NRestartNull -> returning (Replace RNull)
    -- minimize.condition.onSourceModifyDamage(damage, source, target, move) (11933-11937): a move with the `minimize` flag doubles; onAccuracy(accuracy, target, source,
    -- move) (11938-11943): such a move always hits (`return true`), any other keeps the accuracy
    NMinimizeSourceModifyDamage -> if maybe False (moveHasFlag FlMinimize . mvRule) (cMove c) then chained (2, 1) else keep
    NMinimizeAccuracy -> if maybe False (moveHasFlag FlMinimize . mvRule) (cMove c) then returning (Replace (RBool True)) else keep
    -- disable.condition.onStart(pokemon, source, effect) (data/moves.ts 3669-3698): the duration loses one when the Pokemon has yet to move (`queue.willMove`) or is the
    -- one moving now (Cursed Body: `pokemon === this.activePokemon && this.activeMove && !this.activeMove.isExternal`: a move run by Dancer is
    -- external, 'muExternal'); a Pokemon with no last move, or whose last move has no PP left, is not disabled (false); else the move is remembered
    -- (`effectState.move = pokemon.lastMove.id`, the state's esA, a dex index)
    NDisableStart -> do
      let moving = maybe False (\mu -> muUser mu == holder && not (muExternal mu)) (bActiveMove b)
          last' = monLastMove m
      when (isJust (willMove b holder) || moving) (setState (\st -> st {esDuration = esDuration st - 1}))
      if last' < 0 || any (\ms -> msMove ms == last' && msPP ms == 0) (monMoves m)
        then returning stop
        else setState (\st -> st {esA = last'}) >> keep
    -- disable.condition.onBeforeMove(attacker, defender, move) (priority 7, 3699-3704): the disabled move is `cant` and returns false
    NDisableBeforeMove -> case (cMove c, myState) of
      (Just mv, Just st) | mvIx mv == esA st -> emit (MCant (identOf b holder) [moveBare dx "disable", moveBareIx dx (mvIx mv)] []) >> returning stop
      _ -> keep
    -- disable.condition.onDisableMove(pokemon) (3708-3714): the slots of the remembered move are disabled
    NDisableDisableMove -> do
      forM_ myState $ \st ->
        modify' (modifyMon holder (disableSlots ((== esA st) . msMove))) -- slice 10z: a visible disable overwrites Imprison's hidden one (pokemon.ts 1654: `disabled !== true`)
      keep
    -- lockon.condition.onSourceInvulnerability(target, source, move) (priority 1, 10425-10427): when the holder (the event's source) hits the Pokemon it locked on, the
    -- result is 0: not `false`, so the move does not miss, and it ends the event before a semi-invulnerable volatile's `false`. The locked Pokemon is the state's esA
    NLockOnInvulnerability -> if lockedOn then returning (Replace (RInt 0)) else keep
    -- lockon.condition.onSourceAccuracy (10428-10430): the same pair returns true, which skips the accuracy draw
    NLockOnAccuracy -> if lockedOn then returning (Replace (RBool True)) else keep
    -- glaiverush.condition.onAccuracy (6667-6669): every move at the holder hits; onSourceModifyDamage (6670-6672): `chainModify(2)`; onBeforeMove (priority 100,
    -- 6673-6676): the holder's next move removes the volatile before anything else
    NGlaiveRushAccuracy -> returning (Replace (RBool True))
    NGlaiveRushSourceModifyDamage -> chained (2, 1)
    NGlaiveRushBeforeMove -> void (removeVolatileEnd dx holder CGlaiveRush) >> keep
    -- furycutter.condition.onStart (6329-6331): `this.effectState.multiplier = 1`; onRestart (6332-6337): the multiplier doubles up to 4 and the duration is 2 again
    NFuryCutterStart -> setState (\st -> st {esA = 1}) >> keep
    NFuryCutterRestart -> do
      setState (\st -> st {esA = if esA st < 4 then esA st * 2 else esA st, esDuration = 2})
      keep
    -- noguard.onAnyInvulnerability(target, source, move) (priority 1, abilities.ts 2971-2976): a move by the holder or at it returns 0 (no miss, and the event stops);
    -- onAnyAccuracy (2977-2982): the same pair returns true
    NNoGuardInvulnerability -> if noGuardPair then returning (Replace (RInt 0)) else keep
    NNoGuardAccuracy -> if noGuardPair then returning (Replace (RBool True)) else keep
    _ -> runNative9c dx n c relay
  where
    noGuardPair = isJust (cMove c) && (cSource c == Just (cHolder c) || cTarget c == cHolder c)

-- ---------------------------------------------------------------------------
-- slice 9c: the volatile moves

-- | A Pokemon as a state key ('esA' of a volatile that keeps its @source@): the side and the original position. A team has at most 6.
actorCode :: Actor -> Int
actorCode (Actor p o) = playerIx p * 8 + o

-- | The Pokemon an 'actorCode' names.
codeActor :: Int -> Actor
codeActor n = Actor (if n >= 8 then P2 else P1) (n `rem` 8)

-- | Whether a Pokemon holds a volatile.
hasVolatileId :: CondId -> Mon -> Bool
hasVolatileId c m = SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)

-- | The handler bodies of the volatiles of slice 9c (data/moves.ts @condition@ blocks and data/conditions.ts @partiallytrapped@). The move bodies that run
-- at a call site ('moveTry', 'moveTryImmunity', 'movePrepareHit', 'moveStatusTryHit', 'moveOwnHitResult', 'singleMoveEvent') are not here.
runNative9c :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative9c dx n !c relay = do
  b <- get
  let holder = cHolder c
      m = monOf b holder
      keep = pure (Res Keep (cMod c))
      returning o = pure (Res o (cMod c))
      key = cKey c
      -- `this.damage(n)` of the holder's own handler: the holder is the target, the event has no source, the effect the running one
      damageKeep amount = damageMon dx holder Nothing Nothing (Just key) amount >> keep
      -- the running effect's own state, changed in place
      setState f = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) key (f st) bb) (ownerState bb (cOwner c) key))
      myState = ownerState b (cOwner c) key
      -- `source` of an @addVolatile@ with none given is the Pokemon itself (pokemon.ts 1998)
      source = fromMaybe holder (cSource c)
      cMoveIs ix = maybe False (`isMove` ix) (cMove c)
      -- healblock.onBeforeMove, onModifyMove (data/moves.ts 8308-8320): `cant`, the holder, `move: Heal Block` and the move; false
      healBlockCant = case cMove c of
        Just mv | mrHeal (mvRule mv) -> emit (MCant (identOf b holder) [moveFull dx "healblock", moveBareIx dx (mvIx mv)] []) >> returning stop
        _ -> keep
      -- throatchop.onBeforeMove, onModifyMove (data/moves.ts 19419-19431): `cant`, the holder, `move: Throat Chop` (no move)
      throatChopCant = case cMove c of
        Just mv | mrSound (mvRule mv) -> emit (MCant (identOf b holder) [moveFull dx "throatchop"] []) >> returning stop
        _ -> keep
      -- a move slot of the holder is disabled when its move has the flag
      disableWhere f = do
        modify' (modifyMon holder (disableSlots (f . moveData dx . msMove)))
        keep
  case n of
    -- leechseed.onStart: addVolatile has set `sourceSlot = source.getSlot()` (pokemon.ts 2025-2028) by now; singles has one position, so the slot is the side
    NLeechSeedStart -> setState (\st -> st {esA = playerIx (playerOf source)}) >> keep
    -- leechseed.onResidual(pokemon) (data/moves.ts 10222-10231), order 8: `target = this.getAtSlot(sourceSlot)` is whoever is in that slot now; `if (!target ||
    -- target.fainted || target.hp <= 0) return`; `damage = this.damage(pokemon.baseMaxhp / 8, pokemon, target)` (the effect is the volatile); `if (damage)
    -- this.heal(damage, target, pokemon)` (the same effect). A falsy damage (Magic Guard) heals nothing.
    NLeechSeedResidual -> case myState of
      Just st | esA st >= 0 -> do
        let p = if esA st == 0 then P1 else P2
            tgt = activeActor p b
            tm = monOf b tgt
        if not (sHasActive (sideOf p b)) || monFainted tm || monHp tm <= 0
          then keep
          else do
            r <- damageMon dx holder (Just tgt) Nothing (Just key) (max 1 (monMaxHp m `quot` 8))
            case r of
              Just d | d > 0 -> void (battleHeal dx tgt (Just holder) Nothing (Just key) d)
              _ -> pure ()
            keep
      _ -> keep
    -- saltcure.onResidual(pokemon) (15646-15648), order 13: `this.damage(pokemon.baseMaxhp / (pokemon.hasType(['Water', 'Steel']) ? 4 : 8))`
    NSaltCureResidual -> damageKeep (max 1 (monMaxHp m `quot` (if hasTypeId dx (dxTyWater dx) m || hasTypeId dx (dxTySteel dx) m then 4 else 8)))
    -- curse.onResidual(pokemon) (3299-3301), order 12: `this.damage(pokemon.baseMaxhp / 4)`
    NCurseResidual -> damageKeep (max 1 (monMaxHp m `quot` 4))
    -- destinybond.onFaint(target, source, effect) (3496-3507): `if (!source?.hp || !effect || target.isAlly(source)) return;` then, for a move that is not
    -- a future move, `source.faint()`: no source and no effect for the new queue entry (battle.ts: the faint queue takes it, and `resolveFaints` goes on to it).
    -- The effect is the move when it is 'moveCause' (the faint queue keeps it); a Future Sight hit has the `futuremove` flag, which Destiny Bond ignores: its cause is
    -- 'futureMoveCause' (slice 9j), which this test does not match.
    -- An Explosion or Memento user faints by `faint(pokemon, pokemon, move)` (battle-actions.ts 562): its own queue entry has the move as effect and itself as source, so
    -- a Destiny Bond holder that the explosion knocks out takes the user (already queued) with it by the same test, and a user holding Destiny Bond reads its own faint here.
    NDestinyBondFaint -> case (cSource c, cEffect c) of
      (Just src, Just eff) | eff == EffectKey EffMove 0, monHp (monOf b src) > 0, playerOf src /= playerOf holder ->
        activateTarget c (moveFull dx "destinybond") >> modify' (\bb -> applyDamage src Nothing Nothing (monHp (monOf bb src)) bb) >> keep
      _ -> keep
    -- destinybond.onBeforeMove(pokemon, target, move) (3513-3517), priority -1: `if (move.id === 'destinybond') return;` else `pokemon.removeVolatile('destinybond')`
    NDestinyBondBeforeMove
      | cMoveIs (dxMvDestinybond dx) -> keep
      | otherwise -> void (removeVolatileEnd dx holder CDestinyBond) >> keep
    -- destinybond.onMoveAborted (3518-3520): `pokemon.removeVolatile('destinybond')`
    NDestinyBondMoveAborted -> void (removeVolatileEnd dx holder CDestinyBond) >> keep
    -- healblock.durationCallback(target, source, effect) (8287-8296): `effect?.name === "Psychic Noise"` is 2; a Persistent source 7 (LATENT, unreachable in singles: Persistent is isNonstandard CAP); else 5
    NHealBlockDuration -> pure (Res (Replace (RInt (if cMoveIs (dxMvPsychicnoise dx) then 2 else 5))) (cMod c))
    -- healblock.onStart(pokemon, source) (8297-8300): `source.moveThisTurnResult = true`. `useMove` keeps a result that the move wrote itself (battle-actions.ts 436-438)
    -- Wish, Rest and Sitrus Berry heal through 'battleHeal' (Heal Block's TryHeal fails them), and Rest's and Sleep Talk's called moves meet its onModifyMove (slice 9j
    -- set); a drain move is never offered under it (`heal` flag, disabled). Mental Herb cures it (items.ts 3913-3928, its `conditions` list).
    NHealBlockStart -> modify' (modifyMon source (modTurn (\t -> t {mtMoveThisTurnResult = MoveTrue}))) >> keep
    -- healblock.onDisableMove(pokemon) (8301-8307): every slot whose move has the `heal` flag
    NHealBlockDisable -> disableWhere (mrHeal . mvRule)
    -- healblock.onBeforeMove(pokemon, target, move) (8308-8314), priority 6, and onModifyMove(move, pokemon) (8315-8320): a move with the `heal` flag (and no Z or Max
    -- power) is `cant`, and the handler returns false
    NHealBlockBeforeMove -> healBlockCant
    NHealBlockModifyMove -> healBlockCant
    -- healblock.onTryHeal(damage, target, source, effect) (8322-8330): a Z-power effect keeps the amount (LATENT, unreachable: no Z-moves in Gen 9), a Pollen Puff from another Pokemon
    -- is `cant` and returns null (LATENT, unreachable in singles: Pollen Puff heals only an ally); every other heal returns false
    NHealBlockTryHeal -> returning stop
    -- healblock.onRestart(target, source, effect) (8331-8338): `if (effect?.name === 'Psychic Noise') return;` else `-fail`, and
    -- `if (!source.moveThisTurnResult) source.moveThisTurnResult = false` (LATENT, unreachable in singles: a Heal Block move is isNonstandard Past, so only Psychic Noise gives the volatile, and its restart returns above)
    NHealBlockRestart
      | cMoveIs (dxMvPsychicnoise dx) -> keep
      | otherwise -> do
          when (monMoveThisTurnResult (monOf b source) /= MoveTrue) (modify' (modifyMon source (modTurn (\t -> t {mtMoveThisTurnResult = MoveFalse}))))
          keep
    -- Throat Spray (a sound move raises the user's Special Attack) meets Throat Chop's `sound` tests only through the move's flag (slice 9j set).
    -- throatchop.onDisableMove(pokemon) (19412-19418): every slot whose move has the `sound` flag
    NThroatChopSecondaryHit -> keep
    NBurningJealousySecondaryHit -> keep
    NThroatChopDisable -> disableWhere (mrSound . mvRule)
    -- throatchop.onBeforeMove (19419-19425), priority 6, and onModifyMove (19426-19431): a sound move (no Z or Max power) is `cant` and the handler returns false
    NThroatChopBeforeMove -> throatChopCant
    NThroatChopModifyMove -> throatChopCant
    -- smackdown.onStart(pokemon) (16979-17003): it applies to a Flying type or a Levitate holder (`hasAbility`, so not under Neutralizing Gas), and not to a Pokemon
    -- with Iron Ball, Ingrain or Gravity; a Fly or Bounce volatile and a Telekinesis volatile (a Past move: no source in Gen 9 legal play) make it
    -- apply; a Magnet Rise volatile makes it apply and is deleted (no End event). `if (!applies) return false` cancels the volatile.
    -- A Pokemon in the semi-invulnerable turn of Fly or Bounce loses it here and the queued move is cancelled (`queue.cancelMove`,
    -- `removeVolatile('twoturnmove')`); Air Balloon is `isGrounded`'s (items.ts 196). (Phantom Force's turn is not touched: the move does not list it.)
    -- (slice 10f: Iron Ball, Ingrain and Gravity make it not apply; a Fly or Bounce volatile is removed with its End event (`removeVolatile('fly') || removeVolatile('bounce')`),
    -- its queued move cancelled and `twoturnmove` removed, and the Pokemon is brought down: it applies. Telekinesis is no accepted volatile: a Past move, no source)
    NSmackDownStart -> do
      let rising = hasVolatileId CMagnetRise m
          base = hasTypeId dx (dxTyFlying dx) m || hasAbility dx b holder (dxAbLevitate dx) || hasAbility dx b holder (dxAbEelevate dx)
          grounded = hasItemNamed dx b (dxItIronball dx) m || hasVolatileId CIngrain m || gravityUp dx b
      flew <- smackDownFlyer
      when rising (modify' (modifyMon holder (removeVolatile dx (fromEnum CMagnetRise))))
      if (base && not grounded) || flew || rising then keep else returning stop
    -- smackdown.onRestart (17004-17010): a Fly or Bounce volatile is brought down
    -- (data/moves.ts 16990-16995: onRestart's `-start ... Smack Down` only when it brought a flier down)
    NSmackDownRestart -> do
      flew <- smackDownFlyer
      when flew (emit (MStart' (identOf b (cHolder c)) [effText dx "Smack Down"] []))
      keep
    -- magnetrise.onImmunity(type) (10874-10876): `if (type === 'Ground') return false`; `Immunity` only runs for the status and weather keys ('runStatusImmunity')
    NMagnetRiseImmunity -> if relay == RText "Ground" then returning stop else keep
    -- focusenergy.onModifyCritRatio(critRatio) (5990-5992): `critRatio + 2`
    NFocusEnergyCritRatio -> case relay of
      RInt r -> pure (Res (Replace (RInt (r + 2))) (cMod c))
      _ -> keep
    -- stockpile.onStart(target) (17973-17982): layers 1, def and spd 0; `this.boost({def: 1, spd: 1}, target, target)` (the effect is the volatile); a stat that
    -- moved counts one (`this.effectState.def--`). The state is 'esA' = layers and 'esB' = def * 4 + spd, the counts of the stages that moved (each 0 to 3).
    -- (`this.add('-start', target, 'stockpile' + this.effectState.layers)` comes before the boost: onStart and onRestart, data/moves.ts 17986, 17995)
    NStockpileStart -> setState (\st -> st {esA = 1, esB = 0}) >> emit (MStart' (identOf b holder) [Literal (LStockpile 1)] []) >> stockpileBoost
    -- stockpile.onRestart(target) (17983-17991): `if (layers >= 3) return false`; `layers++`; the same boost and count
    NStockpileRestart -> case myState of
      Just st | esA st >= 3 -> returning stop
              | otherwise -> setState (\x -> x {esA = esA x + 1}) >> emit (MStart' (identOf b holder) [Literal (LStockpile (esA st + 1))] []) >> stockpileBoost
      Nothing -> keep
    -- stockpile.onEnd(target) (17992-18004): `if (this.effectState.def || this.effectState.spd)` the counted stages go back: `boosts.def = this.effectState.def` (a negative
    -- count), `boosts.spd` likewise, in that order, through `this.boost(boosts, target, target)`
    NStockpileEnd -> case myState of
      Just st | esB st > 0 -> do
        let d = esB st `quot` 4
            sp = esB st `rem` 4
        void (boostMon dx (Just holder) Nothing (Just key) holder ([(BDef, negate d) | d /= 0] ++ [(BSpd, negate sp) | sp /= 0]))
        emitStockpileEnd
        keep
      _ -> emitStockpileEnd >> keep
    -- partiallytrapped.durationCallback(target, source) (conditions.ts 224-227): `source?.hasItem('gripclaw')` is 8 and skips the draw (slice 10e), else `this.random(5, 7)`
    NPartiallyTrappedDuration
      | hasItemNamed dx b (dxItGripclaw dx) (monOf b source) -> pure (Res (Replace (RInt 8)) (cMod c))
      | otherwise -> do
          d <- roll 5 7
          pure (Res (Replace (RInt d)) (cMod c))
    -- partiallytrapped.onStart(pokemon, source) (228-231): `this.effectState.boundDivisor = source.hasItem('bindingband') ? 6 : 8` (slice 10e), kept in the state's 'esB'.
    -- The source (`this.effectState.source`, set by addVolatile) is the state's 'esA'.
    NPartiallyTrappedStart -> forM_ (cMove c) (\mv -> emit (MActivate (Just (identOf b holder)) [Full (EMove (mvIx mv))] [TOf (identOf b source)])) >> setState (\st -> st {esA = actorCode source, esB = (if hasItemNamed dx b (dxItBindingband dx) (monOf b source) then 6 else 8) + 16 * (maybe 0 ((+ 1) . mvIx) (cMove c))}) >> keep
    -- partiallytrapped.onResidual(pokemon) (232-243), order 13: `source = this.effectState.source`; the G-Max exemption is LATENT, unreachable (isNonstandard Gmax); a source that is
    -- not active, has no HP or has no `activeTurns` (it has not ended a turn on the field: a turn-1 lead's Fire Spin ends at once) deletes the volatile (no End event);
    -- else `this.damage(pokemon.baseMaxhp / this.effectState.boundDivisor)`
    NPartiallyTrappedResidual -> case myState of
      Just st | esA st >= 0 -> do
        let sm = monOf b (codeActor (esA st))
        if not (monActive sm) || monHp sm <= 0 || monActiveTurns sm == 0
          then do
            -- conditions.ts 238-241: `delete pokemon.volatiles['partiallytrapped']; this.add('-end', pokemon, sourceEffect, '[partiallytrapped]', '[silent]')`
            forM_ (trapMoveOf m) (\tm -> emit (MEnd (identOf b holder) [bareMove dx tm] [TPartiallyTrapped, TSilent]))
            modify' (modifyMon holder (removeVolatile dx (fromEnum CPartiallyTrapped)))
            keep
          else damageKeep (max 1 (monMaxHp m `quot` (let d = esB st .&. 15 in if d > 0 then d else 8)))
      _ -> keep
    -- partiallytrapped.onTrapPokemon(pokemon) (245-249): `if (this.effectState.source?.isActive || gmaxEffect) pokemon.tryTrap()`
    NPartiallyTrappedTrap -> case myState of
      Just st | esA st >= 0, monActive (monOf b (codeActor (esA st))) -> void (tryTrap dx holder) >> keep
      _ -> keep
    -- A binding move or Fairy Lock meets a locked or charging move (slice 9j set) (the trap holds; `pokemon.trapped` and `getLockedMove` are independent: Showdown's
    -- `getMoveRequestData` sets `trapped` for a lock too).
    -- fairylock.onTrapPokemon(pokemon) (5069-5071): `pokemon.tryTrap()`
    NFairyLockTrap -> void (tryTrap dx holder) >> keep
    -- slice 10g
    _ -> runNative10g dx n c relay
  where
    -- slice 10f. smackdown's `if (pokemon.removeVolatile('fly') || pokemon.removeVolatile('bounce')) { applies = true; this.queue.cancelMove(pokemon);
    -- pokemon.removeVolatile('twoturnmove') }` (data/moves.ts 16975-16979, 17005-17009): the result is whether a flyer was brought down
    smackDownFlyer = do
      let holder = cHolder c
      f <- removeVolatileEnd dx holder CFly
      bn <- if f then pure False else removeVolatileEnd dx holder CBounce
      when (f || bn) $ do
        modify' (cancelMove holder)
        void (removeVolatileEnd dx holder CTwoTurnMove)
      pure (f || bn)
    -- stockpile's boost and count (the Showdown lines are the same in onStart and onRestart): `const [curDef, curSpD] = [target.boosts.def, target.boosts.spd]`,
    -- `this.boost({ def: 1, spd: 1 }, target, target)`, `if (curDef !== target.boosts.def) this.effectState.def--` and the same for spd
    -- (`this.add('-end', target, 'Stockpile')`, after the stages go back, data/moves.ts 18009)
    emitStockpileEnd = gets (\bb -> identOf bb (cHolder c)) >>= \i -> emit (MEnd i [effText dx "Stockpile"] [])
    stockpileBoost = do
      b0 <- get
      let holder = cHolder c
          before = monBoosts (monOf b0 holder)
      void (boostMon dx (Just holder) Nothing (Just (cKey c)) holder [(BDef, 1), (BSpd, 1)])
      b1 <- get
      let after = monBoosts (monOf b1 holder)
          bump st = let d = esB st `quot` 4
                        sp = esB st `rem` 4
                        d' = if bsDef after /= bsDef before then d + 1 else d
                        sp' = if bsSpd after /= bsSpd before then sp + 1 else sp
                     in st {esB = d' * 4 + sp'}
      modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) (cKey c) (bump st) bb) (ownerState bb (cOwner c) (cKey c)))
      pure (Res Keep (cMod c))

-- ---------------------------------------------------------------------------
-- slice 10i: the formes with stats, and the boost, faint and switch-in abilities

-- | @pokemon.foes()@ in singles (pokemon.ts, side.ts @foes@): the foe's active Pokemon when it is in play with HP.
foesOf :: Battle -> Actor -> [Actor]
foesOf b a =
  [ f | let p = other (playerOf a), sHasActive (sideOf p b), let f = activeActor p b, monHp (monOf b f) > 0 ]

-- | The bodies of slice 10i's abilities (data/abilities.ts; the line of each is in "Engine.Effects"). Where Showdown's handler does nothing in singles it still has a body here
-- ('NLogOnly' or a @keep@): it is collected and sorted with the others.
runNative10i :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative10i dx n !c relay = do
  b <- get
  let holder = cHolder c
      m = monOf b holder
      keep = pure (Res Keep (cMod c))
      returning o = pure (Res o (cMod c))
      key = cKey c
      -- the running effect's own state, changed in place
      setState f = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) key (f st) bb) (ownerState bb (cOwner c) key))
      myState = ownerState b (cOwner c) key
      stateA = maybe (-1) esA myState
      speciesIs x i = monSpecies x == i
      -- `pokemon.formeChange(name, this.effect, permanent)`: the effect is the running one
      changeForme name permanent = forM_ (M.lookup name (dxSpeciesIx dx)) (\ns -> formeChange dx holder ns (Just key) permanent)
      iceWeather = maybe False (`elem` knownIds [dxFcHail dx, dxFcSnowscape dx]) (effectiveWeather dx b)
      foes = foesOf b holder
      -- shieldsdown.onStart and onResidual (abilities.ts 4240-4284), the same body but for the residual's HP test
      shieldsDown = when (spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Minior" && not (monTransformed m)) $ -- (abilities.ts 4243, 4256: `|| pokemon.transformed` returns)
        if monHp m * 2 > monMaxHp m
          then unless (speciesIs m (dxSpMiniormeteor dx)) (changeForme "miniormeteor" False)
          else when (speciesIs m (dxSpMiniormeteor dx)) (formeChange dx holder (monBaseSpecies m) (Just key) False)
      yawnKey = EffectKey EffVolatile (fromEnum CYawn)
  case n of
    -- frz.onStart (data/conditions.ts 85-98), after the log: `target.species.name === 'Shaymin-Sky' && target.baseSpecies.baseSpecies === 'Shaymin'` ->
    -- `target.formeChange('Shaymin', this.effect, true)`: a permanent change with the status as its source, so the new species' first ability replaces the old
    -- one (Natural Cure) and the stats are recomputed from the set. (Shaymin-Sky's Serene Grace is accepted: 10e's.)
    NFrzStart -> do
      when (speciesIs m (dxSpShayminsky dx) && spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Shaymin") (changeForme "shaymin" True)
      keep
    -- steadfast.onFlinch(pokemon) (abilities.ts 4550): `this.boost({spe: 1})`; the event has no source
    NSteadfastFlinch -> void (boostMon dx Nothing Nothing (Just key) holder [(BSpe, 1)]) >> keep
    -- download.onStart(pokemon) (1017-1031): the sums of `target.getStat('def', false, true)` and of `'spd'` over the foes (boosted, not modified; with Wonder Room the
    -- stat of one is boosted by the stage of the other, pokemon.ts 628-634), then `this.boost({spa: 1})` when `totaldef && totaldef >= totalspd`, else `{atk: 1}` when `totalspd`
    NDownloadStart -> do
      let wonder = maybe False (\i -> any (\(CondEntry j _) -> j == i) (SV.toList (fPseudo (bField b)))) (knownId (dxFcWonderroom dx))
          defOf fm = boostedStat (stDef (monStats fm)) (if wonder then bsSpd (monBoosts fm) else bsDef (monBoosts fm))
          spdOf fm = boostedStat (stSpd (monStats fm)) (if wonder then bsDef (monBoosts fm) else bsSpd (monBoosts fm))
          totalDef = sum [defOf (monOf b f) | f <- foes]
          totalSpd = sum [spdOf (monOf b f) | f <- foes]
      if totalDef /= 0 && totalDef >= totalSpd
        then void (boostMon dx Nothing Nothing (Just key) holder [(BSpa, 1)])
        else when (totalSpd /= 0) (void (boostMon dx Nothing Nothing (Just key) holder [(BAtk, 1)]))
      keep
    -- intrepidsword.onStart(pokemon) (2214): `if (pokemon.swordBoost) return; pokemon.swordBoost = true; this.boost({atk: 1}, pokemon)`
    NIntrepidSwordStart
      | monSwordBoost m -> keep
      | otherwise -> do
          modify' (modifyMon holder (\x -> x {monSwordBoost = True}))
          void (boostMon dx Nothing Nothing (Just key) holder [(BAtk, 1)])
          keep
    -- supersweetsyrup.onStart(pokemon) (4713-4730): once per battle (`syrupTriggered`), each adjacent foe (the foe in play with HP, in singles) with no Substitute
    -- (`-immune` otherwise) gets `this.boost({evasion: -1}, target, pokemon, null, true)`: the effect is the ability
    NSupersweetSyrupStart
      | monSyrupTriggered m -> keep
      | otherwise -> do
          modify' (modifyMon holder (\x -> x {monSyrupTriggered = True}))
          emit (MAbility (identOf b holder) [effText dx "Supersweet Syrup"] []) -- (abilities.ts 4716, before the foes)
          forM_ foes $ \f ->
            if isNothing (effectState (monOf b f) (EffectKey EffVolatile (fromEnum CSubstitute)))
              then void (boostMonFlags True False dx (Just holder) Nothing (Just key) f [(BEvasion, -1)])
              else emit (MImmune (identOf b f) [] [])
          keep
    -- battlebond.onSourceAfterFaint(length, target, source, effect) (362-373): `if (source.bondTriggered) return; if (effect?.effectType !== 'Move') return;` then, for a
    -- Greninja-Bond with HP that is not transformed (`!source.transformed`) and a foe with Pokemon left (`foePokemonLeft()`: the faint already counted), the boost
    -- `{atk: 1, spa: 1, spe: 1}` (source, source, this.effect) and `source.bondTriggered = true`, set whether or not a stage moved
    NBattleBondAfterFaint
      | monBondTriggered m -> keep
      | Just (EffectKey EffMove _) <- cEffect c, speciesIs m (dxSpGreninjabond dx), monHp m > 0, not (monTransformed m), sLeft (sideOf (other (playerOf holder)) b) > 0 -> do
          void (boostMon dx (Just holder) Nothing (Just key) holder [(BAtk, 1), (BSpa, 1), (BSpe, 1)])
          activateOwn c -- (`-activate`, `ability: Battle Bond`, after the boost)
          modify' (modifyMon holder (\x -> x {monBondTriggered = True}))
          keep
      | otherwise -> keep
    -- battlebond.onModifyMove(move, attacker) (375-380): `move.id === 'watershuriken' && attacker.species.name === 'Greninja-Ash' && !attacker.transformed` sets
    -- `move.multihit = 3`. Greninja-Ash is a Past species and Battle Bond gives no forme change in Gen 9, so no battle reaches it: the handler is collected and does nothing.
    NBattleBondModifyMove -> keep
    -- angerpoint.onHit(target, source, move) (131-137): `if (!target.hp) return; if (move?.effectType === 'Move' && target.getMoveHitData(move).crit)`
    -- `this.boost({atk: 12}, target, target)`. The hit's crit is on the move in use ('mvHitCrit', which 'Engine.Turn.getDamage' sets): a hit on a Substitute runs no @Hit@.
    NAngerPointHit
      | monHp m > 0, Just mv <- cMove c, mvHitCrit mv -> void (boostMon dx (Just holder) (cMove c) (Just key) holder [(BAtk, 12)]) >> keep
      | otherwise -> keep
    -- soulheart.onAnyFaint (4427-4436, priority 1): `this.boost({spa: 1}, this.effectState.target)`: the boost's source is the event's, the faint's source
    NSoulHeartFaint -> void (boostMon dx (cSource c) Nothing (Just key) holder [(BSpa, 1)]) >> keep
    -- forewarn.onStart(pokemon) (1505-1530): over the moves of the foes, `bp = move.basePower`; an OHKO move is 150; Counter, Metal Burst and Mirror Coat 120; a
    -- base power of 1 is 80; no power on a move that is not Status is 80. The moves above the best so far (it starts at 1) replace the list, an equal one joins it;
    -- `this.sample(warnMoves)` is `random(length)`, one draw even for one move (prng.ts 132-136), only when the list is not empty. The rest is the log.
    NForewarnStart -> do
      let bpOf mv =
            let bp0 = mvPower mv
                bp1 = if mrOhko (mvRule mv) /= NoOhko then 150 else bp0
                bp2 = if any (isMove mv) [dxMvCounter dx, dxMvMetalburst dx, dxMvMirrorcoat dx] then 120 else bp1
                bp3 = if bp2 == 1 then 80 else bp2
             in if bp3 == 0 && not (mvStatus mv) then 80 else bp3
          step (best, cnt) mv =
            let bp = bpOf mv
             in if bp > best then (bp, 1 :: Int) else if bp == best then (best, cnt + 1) else (best, cnt)
          slots = [moveData dx (msMove ms) | f <- foes, ms <- SV.toList (monMoves (monOf b f))]
          (_, count) = foldl' step (1, 0) slots
      when (count > 0) $ do
        pick <- roll 0 count
        -- (`-activate`, the holder, `ability: Forewarn`, the move's name, `[of]` the foe: the pick-th of the best moves, in the order they were collected)
        emitMsgs [ MActivate (Just (identOf b holder)) [Full (EAbility (let EffectKey _ ai = cKey c in ai)), moveBareIx dx (mvIx mv)] [TOf (identOf b f)]
                 | (mv, f) <- take 1 (drop pick [(mv', f') | f' <- foes, ms <- SV.toList (monMoves (monOf b f')), let mv' = moveData dx (msMove ms), bpOf mv' == fst (foldl' step (1, 0) slots)]) ]
      keep
    -- flowerveil.onAllyTryBoost(boost, target, source, effect) (1420-1432): `(source && target === source) || !target.hasType('Grass')` returns, else every
    -- negative stage is deleted. The holder is its own ally (`alliesAndSelf`), the only ally in singles.
    NFlowerVeilTryBoost
      | RBoosts t <- relay, cSource c /= Just (cTarget c), hasTypeId dx (dxTyGrass dx) (monOf b (cTarget c)) -> do
          -- (abilities.ts 1431-1435: a lowered stat, from an effect that is no move with secondaries, is `-block`)
          when (any ((< 0) . snd) t && not (moveWithSecondaries c)) (veilBlock c)
          returning (Replace (RBoosts (filter ((>= 0) . snd) t)))
      | otherwise -> keep
    -- flowerveil.onAllySetStatus(status, target, source, effect) (1433-1443): a Grass-type target, a source other than the target, and an effect that is not Yawn -> null
    NFlowerVeilSetStatus
      | hasTypeId dx (dxTyGrass dx) (monOf b (cTarget c)), Just src <- cSource c, src /= cTarget c, Just eff <- cEffect c, eff /= yawnKey -> do
          -- (abilities.ts 1437-1443: `-block` when the effect is Synchronize or a move with no secondaries)
          when (effectIsSynchronize dx c || (effectIsMove c && not (moveWithSecondaries c))) (veilBlock c)
          returning (Replace RNull)
      | otherwise -> keep
    -- flowerveil.onAllyTryAddVolatile(status, target) (1444-1451): a Grass-type target and Yawn -> null (Yawn is accepted: 10g's)
    NFlowerVeilTryAddVolatile
      | relay == RText "yawn", hasTypeId dx (dxTyGrass dx) (monOf b (cTarget c)) -> veilBlock c >> returning stop
      | otherwise -> keep
    -- shedskin.onResidual(pokemon) (4188-4202): `pokemon.hp && pokemon.status && this.randomChance(33, 100)` -> `pokemon.cureStatus()`; the draw only for a statused Pokemon
    NShedSkinResidual
      | monHp m > 0, monStatus m /= StatusNone -> do
          hit <- randomChance 33 100
          when hit (activateOwn c >> void (cureStatus dx holder))
          keep
      | otherwise -> keep
    -- slowstart.onStart (4312): `this.effectState.counter = 5`; onResidual (order 28, subOrder 2): `if (pokemon.activeTurns && this.effectState.counter)` the counter goes
    -- down, and at 0 it is deleted ('esA' 0); onModifyAtk and onModifySpe: `if (this.effectState.counter) return this.chainModify(0.5)`
    -- (data/abilities.ts 4314-4315: `this.add('-start', pokemon, 'ability: Slow Start')`, then the counter)
    NSlowStartStart -> emit (MStart' (identOf b holder) [effText dx "ability: Slow Start"] []) >> setState (\st -> st {esA = 5}) >> keep
    -- (4319-4325: when the counter reaches 0, `this.add('-end', pokemon, 'Slow Start')`)
    NSlowStartResidual
      | monActiveTurns m > 0, stateA > 0 -> do
          setState (\st -> st {esA = esA st - 1})
          when (stateA == 1) (emit (MEnd (identOf b holder) [effText dx "Slow Start"] []))
          keep
      | otherwise -> keep
    -- slowstart.onEnd(pokemon) (4339-4342): `if (pokemon.beingCalledBack || !this.effectState.counter) return;` `-end ... Slow Start [silent]`
    NSlowStartEnd -> do
      when (cEffect c /= Just calledBackKey && stateA > 0) (emit (MEnd (identOf b holder) [effText dx "Slow Start"] [TSilent]))
      keep
    NSlowStartModify
      | stateA > 0 -> do
          fmt <- gets bFormat
          pure (Res Keep (chainModify fmt (cMod c) (1, 2)))
      | otherwise -> keep
    -- truant.onStart(pokemon) (5183-5190): `pokemon.removeVolatile('truant')`, then `if (pokemon.activeTurns && (pokemon.moveThisTurnResult !== undefined ||
    -- !this.queue.willMove(pokemon))) pokemon.addVolatile('truant')`
    NTruantStart -> do
      void (removeVolatileEnd dx holder CTruant)
      bb <- get
      when (monActiveTurns m > 0 && (mtMoveThisTurnResult (monTurn m) /= MoveUndefined || isNothing (willMove bb holder))) $
        void (addVolatileFx dx holder CTruant (Just key))
      keep
    -- truant.onBeforeMove(pokemon) (priority 9; 5193-5202): a Pokemon that has the volatile loses the move (`cant`, false), else it gets it (no return value)
    NTruantBeforeMove -> do
      had <- removeVolatileEnd dx holder CTruant
      if had then emit (MCant (identOf b holder) [abilityFull dx "truant"] []) >> returning stop else addVolatileFx dx holder CTruant (Just key) >> keep
    -- stickyhold.onTakeItem(item, pokemon, source) (4623-4636): `if (!pokemon.hp || pokemon.item === 'stickybarb') return;` (the raw item, as Showdown compares it: not
    -- `hasItem`, which Klutz and Embargo would change), then `(source && source !== pokemon) || this.activeMove.id === 'knockoff'` -> false (`takeItem` gives the Pokemon
    -- itself as the source when there is none). `this.activeMove` is null only outside a move, which every taker is inside.
    NStickyHoldTakeItem
      | monHp m > 0, monItem m == noItem || (monItem m) /= dxItStickybarb dx
      , cSource c /= Just holder || activeIsKnockOff b -> activateOwn c >> returning stop
      | otherwise -> keep
    -- gulpmissile.onSourceTryPrimaryHit(target, source, effect) (1746-1771): `effect?.id === 'surf' && source.hasAbility('gulpmissile') && source.species.name ===
    -- 'Cramorant'` -> `source.formeChange(source.hp <= source.maxhp / 2 ? 'cramorantgorging' : 'cramorantgulping', effect)`: not permanent. Dive's `onTryMove` makes the same change
    -- ('moveTryMove', slice 10z).
    NGulpMissileTryPrimaryHit -> case cMove c of
      Just mv | isMove mv (dxMvSurf dx), hasAbility dx b holder (dxAbGulpmissile dx), speciesIs m (dxSpCramorant dx) -> do
        changeFormeByMove dx holder (if monHp m * 2 <= monMaxHp m then "cramorantgorging" else "cramorantgulping")
        keep
      _ -> keep
    -- gulpmissile.onDamagingHit(damage, target, source, move) (1746-1760): `!source.hp || !source.isActive || target.isSemiInvulnerable()` returns; a Gulping or Gorging
    -- holder: `this.damage(source.baseMaxhp / 4, source, target)` (the ability is the effect), then `this.boost({def: -1}, source, target, null, true)` for Gulping, else
    -- `source.trySetStatus('par', target, move)`, then `target.formeChange('cramorant', move)` (not permanent)
    NGulpMissileDamagingHit -> case cSource c of
      Just src
        | let sm = monOf b src
        , monHp sm > 0, monActive sm, not (isSemiInvulnerable m)
        , gulping || speciesIs m (dxSpCramorantgorging dx) -> do
            void (damageMon dx src (Just holder) Nothing (Just key) (max 1 (monMaxHp sm `quot` 4)))
            if gulping
              then void (boostMonFlags True False dx (Just holder) Nothing (Just key) src [(BDef, -1)])
              else void (trySetStatusFx dx src Par (Just holder) moveCause)
            changeFormeByMove dx holder "cramorant"
            keep
      _ -> keep
      where gulping = speciesIs m (dxSpCramorantgulping dx)
    -- hungerswitch.onResidual(pokemon) (order 29; 1897-1904): `pokemon.species.baseSpecies !== 'Morpeko' || pokemon.terastallized` returns; else
    -- `formeChange(species.name === 'Morpeko' ? 'Morpeko-Hangry' : 'Morpeko')`, not permanent
    NHungerSwitchResidual
      | spBaseSpecies (speciesData dx (monSpecies m)) == "Morpeko", not (monTerastallized m) -> do
          changeForme (if speciesIs m (dxSpMorpeko dx) then "morpekohangry" else "morpeko") False
          keep
      | otherwise -> keep
    -- shieldsdown.onStart (priority -1) and onResidual (order 29): a Minior (by its base species) that is not transformed changes to Minior-Meteor above half HP, and back
    -- to its set's species (`pokemon.set.species`: 'monBaseSpecies', which no permanent change moves for a Minior) at half or below; the residual skips a fainted one
    NShieldsDownStart -> shieldsDown >> keep
    NShieldsDownResidual -> when (monHp m > 0) shieldsDown >> keep
    -- shieldsdown.onSetStatus (4262-4270): a Meteor Minior takes no status (the `-immune` is logged only for a move's status); onTryAddVolatile: nor Yawn
    NShieldsDownSetStatus -> if speciesIs m (dxSpMiniormeteor dx) && not (monTransformed m) then setStatusRefused dx c >> returning stop else keep -- (4268: `|| target.transformed` returns)
    NShieldsDownTryAddVolatile -> if speciesIs m (dxSpMiniormeteor dx) && not (monTransformed m) && relay == RText "yawn" then immuneFrom c holder >> returning stop else keep -- (4275)
    -- iceface.onStart(pokemon) (1970-1977): `this.field.isWeather(['hail', 'snowscape']) && pokemon.species.id === 'eiscuenoice'` -> `this.effectState.busted = false` ('esA' 0),
    -- `pokemon.formeChange('Eiscue', this.effect, true)`: permanent, and the ability stays (pokemon.ts 1495)
    NIceFaceStart
      | iceWeather, speciesIs m (dxSpEiscuenoice dx) -> activateOwn c >> setState (\st -> st {esA = 0}) >> changeForme "eiscue" True >> keep
      | otherwise -> keep
    -- iceface.onDamage(damage, target, source, effect) (1978-1985, priority 1): `effect?.effectType === 'Move' && effect.category === 'Physical' && target.species.id ===
    -- 'eiscue'` -> `busted = true` ('esA' 1), and the damage is 0
    -- (slice 10 codex: confusion's self-hit is the pseudo-move `{ id: 'confused', effectType: 'Move', type: '???' }` (conditions.ts 193), which has no `category`: the face does not
    -- absorb it, though the engine's copy of it ('mvId' "confused", a Struggle's body) is physical)
    NIceFaceDamage -> case (cEffect c, cMove c) of
      (Just (EffectKey EffMove _), Just mv) | mvPhysical mv, mvId mv /= "confused", speciesIs m (dxSpEiscue dx) -> do
        activateOwn c
        setState (\st -> st {esA = 1})
        returning (Replace (RInt 0))
      _ -> keep
    -- iceface.onCriticalHit(target, type, move) (1986-1992): no critical hit against the face ('iceFaceGuards'), after the roll's draw
    NIceFaceCriticalHit -> case cMove c of
      Just mv | iceFaceGuards dx b holder mv -> returning stop
      _ -> keep
    -- iceface.onEffectiveness: read by 'Engine.Damage.hitTypeMod', as Disguise's is
    NIceFaceEffectiveness -> keep
    -- iceface.onUpdate(pokemon) (2005-2009): `pokemon.species.id === 'eiscue' && this.effectState.busted` -> `formeChange('Eiscue-Noice', this.effect, true)`
    NIceFaceUpdate
      | speciesIs m (dxSpEiscue dx), stateA == 1 -> changeForme "eiscuenoice" True >> keep
      | otherwise -> keep
    -- iceface.onWeatherChange(pokemon, source, sourceEffect) (2010-2018): a sourceEffect with `suppressWeather` (Air Lock or Cloud Nine ending) returns; `!pokemon.hp`
    -- returns; then as onStart. (The source effect of 'eachEvent' is not carried: Air Lock and Cloud Nine end through `suppressingWeather`, whose change the engine reads from the field.)
    -- (slice 10 codex: the source effect is now carried, 'eachEventFx': Air Lock's and Cloud Nine's Start and End pass `this.effect` (abilities.ts 98, 102, 551, 555), whose `suppressWeather`
    -- (104, 557) is what the first line reads: the snow that returns when the suppression ends does not restore the forme)
    NIceFaceWeatherChange
      | Just (EffectKey EffAbility ix) <- cEffect c, abilityId dx ix `elem` ["airlock", "cloudnine"] -> keep
      | monHp m > 0, iceWeather, speciesIs m (dxSpEiscuenoice dx) -> activateOwn c >> setState (\st -> st {esA = 0}) >> changeForme "eiscue" True >> keep
      | otherwise -> keep
    -- terashift.onSwitchIn(pokemon) (4966-4979, priority 2): `pokemon.baseSpecies.baseSpecies !== 'Terapagos'` returns; a Pokemon whose forme is not Terastal ->
    -- `formeChange('Terapagos-Terastal', this.effect, true)`: permanent, so the ability becomes Tera Shell and the maximum HP follows the new base stat
    NTeraShiftSwitchIn
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Terapagos", not (speciesIs m (dxSpTerapagosterastal dx)) -> activateOwn c >> changeForme "terapagosterastal" True >> keep
      | otherwise -> keep
    -- teraformzero.onAfterTerastallization(pokemon) (4945-4958): `pokemon.baseSpecies.name !== 'Terapagos-Stellar'` returns; `this.field.weather || this.field.terrain` ->
    -- `this.field.clearWeather(); this.field.clearTerrain()`
    NTeraformZeroAfterTerastallization
      | monBaseSpecies m == dxSpTerapagosstellar dx -> do
          when (fWeather (bField b) /= noCond || fTerrain (bField b) /= noCond) $ do
            emit (MAbility (identOf b holder) [effText dx "Teraform Zero"] []) -- (abilities.ts 4949: `-ability`, before the weather and terrain go)
            clearWeather dx >> clearTerrain dx
          keep
      | otherwise -> keep
    -- zerotohero.onSwitchOut(pokemon) (5628-5647): `pokemon.baseSpecies.baseSpecies !== 'Palafin'` returns; a Pokemon whose forme is not Hero ->
    -- `formeChange('Palafin-Hero', this.effect, true)` (permanent: it stays the hero through the switch's `clearVolatile`, and Zero to Hero is its own first ability again)
    NZeroToHeroSwitchOut
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Palafin", not (speciesIs m (dxSpPalafinhero dx)) ->
          changeForme "palafinhero" True >> modify' (modifyMon holder (setHeroShown False)) >> keep
      | otherwise -> keep
    -- zerotohero.onSwitchIn(pokemon) (5636-5641): `pokemon.baseSpecies.baseSpecies !== 'Palafin'` returns; a Hero whose message has not been shown -> `-activate`, `ability: Zero to Hero`,
    -- and `heroMessageDisplayed = true`
    NZeroToHeroSwitchIn
      | spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Palafin", not (monHeroShown m), speciesIs m (dxSpPalafinhero dx) ->
          activateOwn c >> modify' (modifyMon holder (setHeroShown True)) >> keep
      | otherwise -> keep
    -- aurawheel's onTry and onModifyType and relicsong's onAfterMoveSecondarySelf are run at their call sites ('moveTry', 'singleMoveEvent', 'Engine.Turn')
    NAuraWheelTry -> keep
    NAuraWheelType -> keep
    NRelicSongAfterMoveSecondarySelf -> keep
    _ -> keep
  where
    activeIsKnockOff bb = case bActiveMove bb of
      Just (MoveInUse _ _ ix _ _ _) | ix >= 0 -> isMove (moveData dx ix) (dxMvKnockoff dx)
      _ -> False

-- ---------------------------------------------------------------------------
-- A move's own handlers (docs/handlers.md, "A move's own handlers")

-- | The ids of the named field conditions (weathers, terrains) that the dex has.
fieldIds :: Dex -> [T.Text] -> [Int]
fieldIds dx names = [i | n <- names, Just i <- [M.lookup n (dxFieldIx dx)]]

-- | @this.field.isTerrain(names)@ (field.ts 174).
terrainIs :: Dex -> Battle -> [Int] -> Bool
terrainIs _ b ids = maybe False (`elem` ids) (effectiveTerrain b)

-- | @pokemon.effectiveWeather()@ is one of the weathers.
weatherIs :: Dex -> Battle -> Actor -> [Int] -> Bool
weatherIs dx b a ids = maybe False (`elem` ids) (effectiveWeatherOf dx b a)

-- | @!pokemon.runImmunity(type)@ for a typed move (pokemon.ts 2258-2290), without the move's own @ignoreImmunity@ (the caller's): whether the Pokemon is immune. Slice 10
-- base: @negateImmunity = !this.battle.runEvent('NegateImmunity', this, type)@ (2271) runs first. Showdown passes the type as the event's @source@ argument and
-- no relay value, which an engine event cannot carry, so the type name is the relay ('RText', truthy): a handler returns @false@ (Ring Target's constant) to negate, and
-- the verdict is read from the result. The event is not run for the typeless move (`if (!type || type === '???') return true`).
isImmuneEv :: MonadEngine m => Dex -> Actor -> Int -> Eng m Bool
isImmuneEv dx a atkType
  -- (slice 10z: a Revelation Dance of a Burn Up or Double Shock user has the type `???` ('unknownType'): `type === '???'` returns too)
  | atkType == noType || atkType == unknownType = pure False
  | otherwise = do
      r <- runEvent dx EvNegateImmunity a Nothing Nothing (RText (dxTypeNames dx V.! atkType))
      b <- get
      pure (isImmuneNeg (not (relayTruthy r)) dx b a atkType)

-- | 'isImmuneEv' for @runImmunity(move, true)@ (pokemon.ts 2258-2290, from battle-actions.ts 727 @hitStepTypeImmunity@): an immune Pokemon gets its @-immune@ line, in
-- Levitate's form where @isGrounded@ gave @null@.
runImmunityMsg :: MonadEngine m => Dex -> Actor -> Int -> Eng m Bool
runImmunityMsg dx a atkType
  | atkType == noType || atkType == unknownType = pure False
  | otherwise = do
      r <- runEvent dx EvNegateImmunity a Nothing Nothing (RText (dxTypeNames dx V.! atkType))
      b <- get
      let neg = not (relayTruthy r)
          immune = isImmuneNeg neg dx b a atkType
      when immune (emit (let (i, es, ts) = immuneMessage dx b a atkType neg in MImmune i es ts))
      pure immune

-- | @pokemon.getWeight()@ (pokemon.ts 706-709): @max(1, runEvent('ModifyWeight', this, null, null, this.weighthg))@. Slice 10 base: the event runs (Heavy Metal, Light
-- Metal and Float Stone listen); @weighthg@ is the species' own ('spWeight'; the Mon holds no weight of its own).
-- (A forme change's weight, @setSpecies@'s @weighthg@, is the species' own here: the Mon holds none, and Transform's copy sets @weighthg@ from the target: 'Engine.Dispatch.transformInto'.)
getWeight :: MonadEngine m => Dex -> Actor -> Eng m Int
getWeight dx a = do
  m <- gets (`monOf` a)
  let w0 = spWeight (speciesData dx (monSpecies m))
  r <- runEvent dx EvModifyWeight a Nothing Nothing (RInt w0)
  pure (max 1 (case r of RInt w -> w; _ -> w0))

-- | A move's @basePowerCallback@ (@move.basePowerCallback.call(this.battle, source, target, move)@, battle-actions.ts
-- 1675-1677), called directly by @getDamage@ for the user and the target, or the move's own base power when it has none.
-- The callbacks read the move in use (@move.basePower@). The result is the power and the move in use afterwards: Beat Up's callback
-- shifts @move.allies@ (slice 9f).
basePowerCallback :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (Int, MoveData)
basePowerCallback dx user target mv = case moveSpec mv POwn EvBasePowerCallback >>= hsBody of
  -- slice 9f. electroball (data/moves.ts 4594): `Math.floor(pokemon.getStat('spe') / target.getStat('spe'))`, the user's first. Each @getStat@ runs
  -- ModifyBoost and ModifySpe ('getStatSpe'), whose handler sort can draw. `!isFinite(ratio)` (a target Speed of 0) is 0.
  Just (BNative NElectroBallPower) -> do
    su <- getStatSpe dx user
    st <- getStatSpe dx target
    let ratio = if st == 0 then 0 else su `quot` st
    pure ([40, 60, 80, 120, 150] !! min ratio 4, mv)
  -- beatup (1150): `this.dex.species.get(move.allies!.shift()!.set.species)`, `5 + Math.floor(setSpecies.baseStats.atk / 10)`
  -- (slice 10i: @set.species@ is the set's species, which no forme change alters (Palafin-Hero, Eiscue-Noice, Meteor Minior): 'NBeatUpModifyMove' lists 'spSpecies'.)
  Just (BNative NBeatUpPower) -> case mvAllies mv of
    (sp : rest) -> pure (5 + (spBase (speciesData dx sp) U.! 1) `quot` 10, mv {mvAllies = rest})
    [] -> pure (mvPower mv, mv)
  -- lowkick, grassknot (`target.getWeight()`): `targetWeight >= 2000` ... 120, 100, 80, 60, 40, else 20
  Just (BNative NWeightPower) -> do
    w <- getWeight dx target
    pure (if w >= 2000 then 120 else if w >= 1000 then 100 else if w >= 500 then 80 else if w >= 250 then 60 else if w >= 100 then 40 else 20, mv)
  -- heavyslam, heatcrash: `targetWeight = target.getWeight(); pokemonWeight = pokemon.getWeight()`, in that order (each runs ModifyWeight): `pokemonWeight >= targetWeight * 5`
  -- ... 120, 100, 80, 60, else 40
  Just (BNative NHeavySlamPower) -> do
    tw <- getWeight dx target
    uw <- getWeight dx user
    pure (if uw >= tw * 5 then 120 else if uw >= tw * 4 then 100 else if uw >= tw * 3 then 80 else if uw >= tw * 2 then 60 else 40, mv)
  -- slice 10f. furycutter (data/moves.ts 6314-6321): `if (!pokemon.volatiles['furycutter'] || move.hit === 1) pokemon.addVolatile('furycutter')` (a first hit starts or
  -- restarts it: the multiplier doubles), then `clampIntRange(move.basePower * multiplier, 1, 160)`
  Just (BNative NFuryCutterPower) -> do
    held <- gets (\b -> hasVolatileId CFuryCutter (monOf b user))
    when (not held || mvHit mv == 1) (void (addVolatile dx user CFuryCutter))
    mult <- gets (\b -> maybe 1 esA (effectState (monOf b user) (EffectKey EffVolatile (fromEnum CFuryCutter))))
    pure (max 1 (min 160 (mvPower mv * mult)), mv)
  -- echoedvoice (4413-4421): `bp = move.basePower; if (this.field.pseudoWeather.echoedvoice) bp = move.basePower * multiplier`
  Just (BNative NEchoedVoicePower) -> gets (\b -> (case knownIds [dxFcEchoedvoice dx] of
    (ci : _) | Just st <- ownerState b OwnField (EffectKey EffPseudoWeather ci) -> mvPower mv * esB st
    _ -> mvPower mv, mv))
  -- slice 10g. rollout (data/moves.ts 15372-15390): `bp = move.basePower; if (rolloutData?.hitCount) bp *= 2 ** rolloutData.contactHitCount; if (rolloutData && pokemon.status !==
  -- 'slp') { hitCount++; contactHitCount++; if (hitCount < 5) duration = 2 }; if (pokemon.volatiles['defensecurl']) bp *= 2`. The volatile keeps hitCount in 'esA' and
  -- contactHitCount in 'esB'.
  Just (BNative NRolloutPower) -> do
    b <- get
    let um = monOf b user
        rk = EffectKey EffVolatile (fromEnum CRollout)
        bp1 = case effectState um rk of
          Just st | esA st > 0 -> mvPower mv * 2 ^ esB st
          _ -> mvPower mv
    case effectState um rk of
      Just st | monStatus um /= StatusSlp ->
        let hc = esA st + 1
         in modify' (modifyMon user (setEffectState rk st {esA = hc, esB = esB st + 1, esDuration = if hc < 5 then 2 else esDuration st}))
      _ -> pure ()
    pure (if hasVolatileId CDefenseCurl um then bp1 * 2 else bp1, mv)
  -- slice 10z. round (data/moves.ts 15506-15512): `if (move.sourceEffect === 'round') return move.basePower * 2`, else `move.basePower`
  Just (BNative NRoundPower) ->
    pure (if mvSourceEffect mv >= 0 && mvSourceEffect mv == dxMvRound dx then mvPower mv * 2 else mvPower mv, mv)
  -- slice 10j. gyroball (data/moves.ts 8053): `Math.floor(25 * target.getStat('spe') / pokemon.getStat('spe')) + 1`, the target's Speed read first (each @getStat@ runs
  -- ModifyBoost and ModifySpe: 'getStatSpe'); `!isFinite(power)` (a user Speed of 0: Infinity or NaN) is 1; at most 150
  Just (BNative NGyroBallPower) -> do
    st <- getStatSpe dx target
    su <- getStatSpe dx user
    pure (if su == 0 then 1 else min 150 (25 * st `quot` su + 1), mv)
  -- risingvoltage (data/moves.ts 15147-15149): the doubling against a foe says so by hint
  Just (BNative NRisingVoltagePower) -> do
    b <- get
    let doubled = terrainIs dx b [dxFcElectricterrain dx] && isGrounded dx b target
    when (doubled && playerOf user /= playerOf target) (emit (MHint (VN.moveName dx (mvIx mv) <> "'s BP doubled on grounded target.")))
    pure (if doubled then mvPower mv * 2 else mvPower mv, mv)
  Just (BNative n) -> gets (\b -> (calc (monOf b user) (monOf b target) b n, mv))
  _ -> pure (mvPower mv, mv)
  where
    positive bs = sum [max 0 (boostOf s bs) | s <- [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion]]
    -- (the integer arithmetic of the formula: every division is a floor of a non-negative quotient)
    hpRatioPower n t = max 1 (((n * (100 * (monHp t * 4096 `quot` monMaxHp t)) + 2047) `quot` 4096) `quot` 100)
    calc u t b n = case n of
      -- hex: `target.status || target.hasAbility('comatose')` -> move.basePower * 2 (slice 10d: Comatose)
      NHexPower -> if monStatus t /= StatusNone || hasAbility dx b target (dxAbComatose dx) then mvPower mv * 2 else mvPower mv
      -- (slice 10j: infernalparade's callback is the same: `target.status || target.hasAbility('comatose')`)
      -- slice 10j. assurance (data/moves.ts 643): `target.hurtThisTurn` truthy (the HP the target had after the last damage it took this turn: 0 and null are falsy)
      -- doubles it
      NAssurancePower -> if monHurtThisTurn t > 0 then mvPower mv * 2 else mvPower mv
      -- crushgrip (3247), hardpress (8143): `Math.floor(Math.floor((N * (100 * Math.floor(hp * 4096 / maxHP)) + 2048 - 1) / 4096) / 100) || 1`, N 120 and 100
      NCrushGripPower -> hpRatioPower 120 t
      NHardPressPower -> hpRatioPower 100 t
      -- flail (5535): `ratio = Math.max(Math.floor(pokemon.hp * 48 / pokemon.maxhp), 1)`, the bands 200 / 150 / 100 / 80 / 40 / 20
      NFlailPower ->
        let ratio = max 1 (monHp u * 48 `quot` monMaxHp u)
         in if ratio < 2 then 200 else if ratio < 5 then 150 else if ratio < 10 then 100 else if ratio < 17 then 80 else if ratio < 33 then 40 else 20
      -- storedpower, powertrip: move.basePower + 20 * pokemon.positiveBoosts()
      NStoredPower -> mvPower mv + 20 * positive (monBoosts u)
      -- acrobatics: `!pokemon.item` -> move.basePower * 2
      NAcrobaticsPower -> if monItem u == noItem then mvPower mv * 2 else mvPower mv
      -- risingvoltage: `this.field.isTerrain('electricterrain') && target.isGrounded()` -> move.basePower * 2
      NRisingVoltagePower -> if terrainIs dx b [dxFcElectricterrain dx] && isGrounded dx b target then mvPower mv * 2 else mvPower mv
      -- slice 9f. payback (data/moves.ts 13191): `if (target.newlySwitched || this.queue.willMove(target))` the base power, else doubled. The queue is
      -- the one now: the running action is already off it, so a target still to move has a move action (a fainted target has none)
      NPaybackPower -> if monNewlySwitched t || isJust (willMove b target) then mvPower mv else mvPower mv * 2
      -- temperflare (19192), stompingtantrum (18056): `pokemon.moveLastTurnResult === false` doubles it (not null, not undefined)
      NFailedMovePower -> if monMoveLastTurnResult u == MoveFalse then mvPower mv * 2 else mvPower mv
      -- avalanche (908): `pokemon.attackedBy.some(p => p.source === target && p.damage > 0 && p.thisTurn)` doubles it
      NAvalanchePower
        | any (\at -> atSource at == target && atNumeric at && atDamage at > 0 && atThisTurn at) (monAttackedBy u) -> mvPower mv * 2
        | otherwise -> mvPower mv
      -- eruption (4894): `move.basePower * pokemon.hp / pokemon.maxhp`, a fraction that getDamage's clampIntRange floors (Math.floor in utils.ts):
      -- exact in integers, as the quotient of two integers below 2^53 is never rounded across an integer
      NEruptionPower -> mvPower mv * monHp u `quot` monMaxHp u
      -- tripleaxel (20012): `20 * move.hit`
      NTripleAxelPower -> 20 * mvHit mv
      -- slice 10h. ragefist (14588): `Math.min(350, 50 + 50 * pokemon.timesAttacked)`
      NRageFistPower -> min 350 (50 + 50 * monTimesAttacked u)
      -- terablast (19211): `if (pokemon.terastallized === 'Stellar') return 100`, else the move's own power
      NTeraBlastPower -> if isStellar dx u then 100 else mvPower mv
      -- slice 10k. triplekick (data/moves.ts 20044): `10 * move.hit`
      NTripleKickPower -> 10 * mvHit mv
      -- lastrespects (10098): `50 + 50 * pokemon.side.totalFainted`
      NLastRespectsPower -> 50 + 50 * sTotalFainted (sideOf (playerOf user) b)
      -- reversal (15082): `ratio = Math.max(Math.floor(pokemon.hp * 48 / pokemon.maxhp), 1)`, then the power by the ratio's bracket
      NReversalPower ->
        let ratio = max 1 (monHp u * 48 `quot` monMaxHp u)
         in if ratio < 2 then 200 else if ratio < 5 then 150 else if ratio < 10 then 100 else if ratio < 17 then 80 else if ratio < 33 then 40 else 20
      -- spitup (17669): `if (!pokemon.volatiles['stockpile']?.layers) return false; return pokemon.volatiles['stockpile'].layers * 100`. onTry has kept a user with no
      -- stockpile out, and a stockpile has at least one layer; the volatile's layers are its state's 'esA'
      NSpitUpPower -> maybe 0 ((* 100) . esA) (effectState u (EffectKey EffVolatile (fromEnum CStockpile)))
      _ -> mvPower mv

-- | @pokemon.getStat('spe')@ (pokemon.ts 639-657): the Speed stat with its stage after @ModifyBoost@ and through the @ModifySpe@ event, capped at 10000. Not
-- 'getActionSpeed': no Trick Room, no 13-bit truncation. Electro Ball's callback reads it.
getStatSpe :: MonadEngine m => Dex -> Actor -> Eng m Int
getStatSpe dx a = do
  b <- get
  let m = monOf b a
  speStage <- modifyBoost dx a BSpe (bsSpe (monBoosts m))
  let boosted = boostedStat (stSpe (monStats m)) speStage
  r <- runEvent dx EvModifySpe a Nothing Nothing (RInt boosted)
  let v = case r of RInt x -> x; _ -> boosted
  pure (case fmtTrunc (bFormat b) of
    TruncUnsigned32 -> min 10000 v
    TruncPlain -> v)

-- | A move's @damageCallback@ (battle-actions.ts 1665, called directly by @getDamage@ before the crit roll: the damage it
-- returns skips the crit, @BasePower@, the random factor and every damage modifier), or 'Nothing' when it has none.
-- (slice 9f: it also gets the user, which Counter, Mirror Coat and Endeavor read: `damageCallback.call(this.battle, source, target)`.)
damageCallback :: Monad m => MoveData -> Actor -> Actor -> Eng m (Maybe Int)
damageCallback mv user target = case moveSpec mv POwn EvDamageCallback >>= hsBody of
  Just (BNative NHalfHpDamage) ->
    -- ruination, superfang: `this.clampIntRange(Math.floor(target.getUndynamaxedHP() / 2), 1)`
    -- (getUndynamaxedHP is the HP: nothing is Dynamaxed)
    gets (\b -> Just (max 1 (monHp (monOf b target) `quot` 2)))
  -- slice 9f. counter (2990), mirrorcoat (11993): `if (!pokemon.volatiles['counter']) return 0; return pokemon.volatiles['counter'].damage || 1`
  Just (BNative NCounterDamage) ->
    gets (\b -> Just (case effectState (monOf b user) (counterKey mv) of
      Nothing -> 0
      Just st -> if esA st == 0 then 1 else esA st))
  -- endeavor (4790): `target.getUndynamaxedHP() - pokemon.hp` (the HP: nothing is Dynamaxed). onTryImmunity has made it positive
  Just (BNative NEndeavorDamage) -> gets (\b -> Just (monHp (monOf b target) - monHp (monOf b user)))
  -- slice 10j. comeuppance (data/moves.ts 2684): `lastDamagedBy.damage * 1.5 || 1`, 0 when there is none (onTry has failed it before). The product is the half-integer
  -- Showdown returns: 'getDamage' hands it to @spreadDamage@, whose clamp floors it. Kept (the owner's recorded exception, 2026-11-28): against a Substitute Showdown subtracts the raw value, so the
  -- Substitute's HP can be a half-integer, which the state (an Int, and Compare.hs's @SInt@) cannot hold: the engine takes the floor; gen-slice10j.js drops such a battle.
  Just (BNative NComeuppanceDamage) -> gets (\b -> Just (case lastDamagedBy (monOf b user) of
    Just at -> if atDamage at == 0 then 1 else 3 * atDamage at `quot` 2
    Nothing -> 0))
  -- finalgambit (5307): `const damage = pokemon.hp; pokemon.faint(); return damage`. `faint()` has no source or effect (pokemon.ts 1603: the entry is queued with both
  -- undefined), and the user is out of the battle before the target takes the damage; the rule's @selfdestruct: 'ifHit'@ then finds it queued already
  Just (BNative NFinalGambitDamage) -> do
    hp <- gets (\b -> monHp (monOf b user))
    modify' (faintMon user Nothing Nothing)
    pure (Just hp)
  -- slice 10k. metalburst (data/moves.ts 11665): `const lastDamagedBy = pokemon.getLastDamagedBy(true); if (lastDamagedBy !== undefined) return (lastDamagedBy.damage *
  -- 1.5) || 1; return 0`. The product is a float that `spreadDamage`'s `clampIntRange` floors (battle.ts 2130; utils.ts 320): `floor(1.5 * damage)`, exact as
  -- `3 * damage / 2` in integers, and 1 for a recorded damage of 0. onTry has made sure a damage of this turn is on record.
  -- LATENT, the owner's recorded exception: against a Substitute the float is subtracted from the Substitute's HP as it is (moves.ts 18361: `target.volatiles['substitute'].hp -= damage`), so an odd damage leaves a
  -- half point there, which the state ('esA') and the trace's `hp` (an integer) cannot hold; the engine floors it. The scripts keep this move off a foe with a Substitute.
  Just (BNative NMetalBurstDamage) -> gets (\b -> Just (case lastDamagedBy (monOf b user) of
    Just a | atDamage a == 0 -> 1
           | otherwise -> 3 * atDamage a `quot` 2
    Nothing -> 0))
  _ -> pure Nothing

-- | slice 10j and 10k (one definition). @pokemon.getLastDamagedBy(true)@ (pokemon.ts 956-963): the last @attackedBy@ entry whose damage value was a number, whose source is no ally (every source is a foe
-- in singles).
lastDamagedBy :: Mon -> Maybe Attacker
lastDamagedBy m = case filter atNumeric (SV.toList (monAttackedBy m)) of
  [] -> Nothing
  xs -> Just (last xs)

-- | The volatile of Counter or Mirror Coat (slice 9f): the key of the move's own condition, @pokemon.volatiles['counter']@ or @['mirrorcoat']@.
counterKey :: MoveData -> EffectKey
counterKey mv = EffectKey EffVolatile (fromEnum (if mvId mv == "mirrorcoat" then CMirrorCoat else CCounter))

-- | @battle.singleEvent(event, move, ...)@ on the move in use, for the events whose handler of a move changes the move or
-- only logs: @ModifyType@ and @ModifyMove@ (battle-actions.ts 494-495), @PrepareHit@ (657) and @TryHit@ (1102). No sort, and
-- a draw only if the body draws (none does). Returns the move after the handler: a copy changed only as
-- Showdown's handler changes the @ActiveMove@. @user@ is the Pokemon the event's target argument names and @target@ its
-- source argument, as the callbacks `(move, pokemon, target)` read them.
-- A handler that can fail (a falsy return) is not modelled: no move-level @onModifyType@, @onModifyMove@ or @onAfterMove@ of a Gen 9 move returns one (the falsy ones are @onTryMove@ and @onPrepareHit@, run elsewhere).
singleMoveEvent :: MonadEngine m => Dex -> EventId -> Actor -> Maybe Actor -> MoveData -> Eng m MoveData
singleMoveEvent dx ev user target mv = case moveSpec mv POwn ev >>= hsBody of
  -- slice 10g. rollout.onModifyMove(move, pokemon, target) (data/moves.ts 15398-15402): `if (pokemon.volatiles['rollout'] || pokemon.status === 'slp' || !target) return;
  -- pokemon.addVolatile('rollout')`: the event's source (the foe) and the move are its source and effect (`this.battle.event.source`, `this.battle.effect`)
  Just (BNative NRolloutModifyMove) -> do
    b <- get
    let um = monOf b user
    forM_ target $ \t -> unless (hasVolatileId CRollout um || monStatus um == StatusSlp) (void (addVolatileSrc dx user CRollout (Just t) (Just mv) moveCause))
    pure mv
  -- slice 10k. shellsidearm.onModifyMove(move, pokemon, target) (data/moves.ts 16218-16232): `if (!target) return`; both damages as the formula's first steps work them out
  -- from the stats with their stages and no modifier event (`getStat(stat, false, true)`):
  -- `Math.floor(Math.floor(Math.floor(Math.floor(2 * level / 5 + 2) * 90 * atk) / def) / 50)`, the level the user's for both. Physical wins with the larger value, or on a tie
  -- with one `randomChance(1, 2)` (drawn only on a tie); then `move.category = 'Physical'; move.flags.contact = 1`.
  -- slice 10z. present.onModifyMove(move, pokemon, target) (data/moves.ts 13933-13945): one `this.random(10)`: below 2 `move.heal = [1, 4]; move.infiltrates = true` (the hit heals the
  -- target a quarter and ignores a Substitute: 'Engine.Turn.hitTargetRest'), below 6 `move.basePower = 40`, below 9 80, else 120
  Just (BNative NPresentModifyMove) -> do
    rand <- roll 0 10
    pure (if rand < 2 then mv {mvRule = (mvRule mv) {mrOnHit = [EHeal 1 4]}, mvInfiltrates = True}
          else mv {mvPower = if rand < 6 then 40 else if rand < 9 then 80 else 120})
  Just (BNative NShellSideArmModifyMove) | Just t <- target -> do
    b <- get
    let um = monOf b user
        tm = monOf b t
        level = 2 * monLevel um `quot` 5 + 2
        stat sel m boosts = boostedStat (sel (monStats m)) (boosts (monBoosts m))
        damageOf off def = level * 90 * off `quot` def `quot` 50
        -- slice 10z. pokemon.ts 622-631 (`getStat(stat, false, true)`, unmodified): under Wonder Room the stored stat is the stat's own, but the stage is the opposite defensive stat's
        wonder = wonderRoomActive dx b
        physical = damageOf (stat stAtk um bsAtk) (stat stDef tm (if wonder then bsSpd else bsDef))
        special = damageOf (stat stSpa um bsSpa) (stat stSpd tm (if wonder then bsDef else bsSpd))
    toPhysical <- if physical > special then pure True else if physical == special then randomChance 1 2 else pure False
    pure (if toPhysical then mv {mvPhysical = True, mvRule = (mvRule mv) {mrContact = True}} else mv)
  Just (BNative n) -> gets (\b -> changed b n)
  _ -> pure mv
  where
    changed b n = case n of
      -- thunder, hurricane: `switch (target?.effectiveWeather())`: rain -> accuracy true, sun -> 50
      NRainAccuracyModifyMove
        | Just t <- target, weatherIs dx b t [dxFcRaindance dx, dxFcPrimordialsea dx] -> mv {mvAccuracy = neverMisses}
        | Just t <- target, weatherIs dx b t [dxFcSunnyday dx, dxFcDesolateland dx] -> mv {mvAccuracy = 50}
      -- blizzard: `this.field.isWeather(['hail', 'snowscape'])` -> accuracy true
      NBlizzardModifyMove | maybe False (`elem` knownIds [dxFcHail dx, dxFcSnowscape dx]) (effectiveWeather dx b) -> mv {mvAccuracy = neverMisses}
      -- bleakwindstorm: `target && ['raindance', 'primordialsea'].includes(target.effectiveWeather())` -> accuracy true
      NBleakwindModifyMove | Just t <- target, weatherIs dx b t [dxFcRaindance dx, dxFcPrimordialsea dx] -> mv {mvAccuracy = neverMisses}
      -- slice 9f. beatup onModifyMove(move, pokemon) (1150): `move.allies = pokemon.side.pokemon.filter(ally => ally === pokemon || !ally.fainted &&
      -- !ally.status); move.multihit = move.allies.length`. `side.pokemon` is the slot order ('sSlots'); the list is kept as species ids (the hit
      -- count is the list's length, one hit for the user alone)
      NBeatUpModifyMove ->
        let side = sideOf (playerOf user) b
            -- (slice 10i: `this.dex.species.get(move.allies.shift().set.species)` reads the set's species: a Palafin that became Palafin-Hero still has Palafin's Attack)
            allies = [ spSpecies (sSetSpreads side SV.! o)
                     | o <- U.toList (sSlots side)
                     , let am = monOf b (Actor (playerOf user) o)
                     , Actor (playerOf user) o == user || (not (monFainted am) && monStatus am == StatusNone) ]
        in mv {mvAllies = allies, mvRule = (mvRule mv) {mrHits = FixedHits (length allies)}}
      -- weatherball onModifyType: `switch (pokemon.effectiveWeather())`
      NWeatherBallType -> case [ty | (names, tyName) <- weatherTypes, weatherIs dx b user names, Just ty <- [knownId tyName]] of
        (ty : _) -> mv {mvType = ty}
        [] -> mv
      -- weatherball onModifyMove: the power doubles in sun, rain, sand and snow
      NWeatherBallModifyMove
        | any (\(names, _) -> weatherIs dx b user names) weatherTypes -> mv {mvPower = mvPower mv * 2}
      -- terrainpulse onModifyType: `if (!pokemon.isGrounded()) return; switch (this.field.terrain)`
      NTerrainPulseType | isGrounded dx b user ->
        case [ty | (i, tyName) <- terrainTypes, i >= 0, fTerrain (bField b) == i, Just ty <- [knownId tyName]] of
          (ty : _) -> mv {mvType = ty}
          [] -> mv
      -- terrainpulse onModifyMove: `this.field.terrain && pokemon.isGrounded()` -> move.basePower *= 2
      NTerrainPulseModifyMove | fTerrain (bField b) /= noCond, isGrounded dx b user -> mv {mvPower = mvPower mv * 2}
      -- slice 9c. curse.onModifyMove(move, source, target) (data/moves.ts 3277-3282): a user that is not a Ghost type makes it `move.target = 'self'` (a Ghost user's
      -- `randomNormal` is the one foe in singles). The target is chosen again (battle-actions.ts 497-500), so the move runs on the user.
      NCurseModifyMove | not (hasTypeId dx (dxTyGhost dx) (monOf b user)) -> mv {mvRule = (mvRule mv) {mrTarget = TargetSelf}}
      -- slice 9g. growth.onModifyMove(move, pokemon) (7866): `if (['sunnyday', 'desolateland'].includes(pokemon.effectiveWeather())) move.boosts = {atk: 2, spa: 2}`
      NGrowthModifyMove
        | weatherIs dx b user [dxFcSunnyday dx, dxFcDesolateland dx] -> mv {mvRule = (mvRule mv) {mrOnHit = [EBoost [(BAtk, 2), (BSpa, 2)]]}}
      -- slice 10i. aurawheel.onModifyType(move, pokemon) (data/moves.ts 792-798): `pokemon.species.name === 'Morpeko-Hangry'` -> Dark, else Electric
      NAuraWheelType -> case (monSpecies (monOf b user) == dxSpMorpekohangry dx, knownId (dxTyDark dx), knownId (dxTyElectric dx)) of
        (True, Just t, _) -> mv {mvType = t}
        (False, _, Just t) -> mv {mvType = t}
        _ -> mv
      -- slice 10j. judgment.onModifyType(move, pokemon) (data/moves.ts 9825): `if (pokemon.ignoringItem()) return; const item = pokemon.getItem(); if (item.id &&
      -- item.onPlate && !item.zMove) move.type = item.onPlate`. A Plate is the item that has the field (no Z crystal is accepted): 'Engine.Dex.dxPlateType' (slice 10b)
      NJudgmentType
        | not (ignoringItem dx b (monOf b user))
        , monItem (monOf b user) /= noItem
        , let ty = dxPlateType dx V.! monItem (monOf b user), ty /= noType -> mv {mvType = ty}
        | otherwise -> mv
      -- slice 10k. photongeyser.onModifyMove(move, pokemon) (data/moves.ts 13341): `if (pokemon.getStat('atk', false, true) > pokemon.getStat('spa', false, true))
      -- move.category = 'Physical'`: the stats with their stages and no modifier event (Wonder Room's swap is in `getStat`'s stored stat, pokemon.ts 590-597, which these two calls do not take: they read `storedStats` through `calculateStat` with no swap; the `latent` kind of the 10z set runs Shell Side Arm under Wonder Room)
      NPhotonGeyserModifyMove ->
        let um = monOf b user
         in if boostedStat (stAtk (monStats um)) (bsAtk (monBoosts um)) > boostedStat (stSpa (monStats um)) (bsSpa (monBoosts um)) then mv {mvPhysical = True} else mv
      -- revelationdance.onModifyType(move, pokemon) (15038): `types = pokemon.getTypes(); type = types[0]; if (type === 'Bird') type = '???'; if (type === '???' && types[1])
      -- type = types[1]; move.type = type`. A Terastallized user has its Tera type alone (monTypes). Slice 10h's triple is `getTypes()` with the added type last, so the second slot
      -- is `types[1]`, and a `???` first type (Burn Up, Double Shock) is 'unknownType'.
      NRevelationDanceType ->
        let (t0, t1, _) = monTypes dx (monOf b user)
         in mv {mvType = if t0 == unknownType && t1 /= noType then t1 else t0}
      -- ivycudgel onModifyType: Ogerpon-Wellspring, -Hearthflame and -Cornerstone (and their Tera forms) change the type.
      -- (slice 9a: the formes are species now. `switch (pokemon.species.name)`: the species' own name, so an Ogerpon in its Tera forme
      -- is the Tera forme's species, and Ogerpon and its Teal Tera forme keep Grass)
      -- slice 10h. terablast.onModifyType(move, pokemon) (data/moves.ts 19224-19228): `if (pokemon.terastallized) move.type = pokemon.teraType`
      NTeraBlastType | monTerastallized (monOf b user) -> mv {mvType = monTeraType (monOf b user)}
      -- terablast.onModifyMove(move, pokemon) (19229-19237): a Terastallized user whose unmodified Attack (`getStat('atk', false, true)`: the stage applies, no event does) beats
      -- its Special Attack makes the move Physical; a Stellar user gets `move.self = { boosts: { atk: -1, spa: -1 } }` (which `selfDrops` rolls `random(100)` for)
      NTeraBlastModifyMove ->
        let u = monOf b user
            physical = monTerastallized u && boostedStat (stAtk (monStats u)) (bsAtk (monBoosts u)) > boostedStat (stSpa (monStats u)) (bsSpa (monBoosts u))
            mv1 = if physical then mv {mvPhysical = True} else mv
         in if isStellar dx u then mv1 {mvRule = (mvRule mv1) {mrSelf = [EBoost [(BAtk, -1), (BSpa, -1)]]}} else mv1
      -- terastarstorm.onModifyType(move, pokemon) (19254-19261): only Terapagos-Stellar changes it: type Stellar, and Physical for a Terastallized user whose unmodified Attack
      -- beats its Special Attack. Its onModifyMove (19262-19266) makes the target `allAdjacentFoes`, the one foe of singles. (Terapagos-Stellar is 10i's forme.)
      -- (Terapagos-Stellar is reached by 10i's forme change; without this branch the move is a plain Normal 120
      NTeraStarStormType | monSpecies (monOf b user) == dxSpTerapagosstellar dx ->
        let u = monOf b user
            physical = monTerastallized u && boostedStat (stAtk (monStats u)) (bsAtk (monBoosts u)) > boostedStat (stSpa (monStats u)) (bsSpa (monBoosts u))
            mv1 = if physical then mv {mvPhysical = True} else mv
         in maybe mv1 (\st -> mv1 {mvType = st}) (knownId (dxTyStellar dx))
      NIvyCudgelType -> byForme b [("ogerponwellspring", "Water"), ("ogerponwellspringtera", "Water"), ("ogerponhearthflame", "Fire")
                                , ("ogerponhearthflametera", "Fire"), ("ogerponcornerstone", "Rock"), ("ogerponcornerstonetera", "Rock")]
      -- slice 9a. ragingbull onModifyType (data/moves.ts 14654-14666): `switch (pokemon.species.name)` Tauros-Paldea-Combat Fighting, -Blaze Fire, -Aqua Water
      NRagingBullType -> byForme b [("taurospaldeacombat", "Fighting"), ("taurospaldeablaze", "Fire"), ("taurospaldeaaqua", "Water")]
      -- expandingforce onModifyMove: under Psychic Terrain with a grounded user `move.target = 'allAdjacentFoes'`, which
      -- in singles is the one foe it already hits (no spread, so no spread modifier; the target is re-picked as the same foe).
      _ -> mv
    -- the move's type by the user's species id (slice 9a)
    byForme b table = case (lookup (spId (speciesData dx (monSpecies (monOf b user)))) table >>= typeIdNamed dx) of
      Just ty -> mv {mvType = ty}
      Nothing -> mv
    -- (speed pass 1c: field-condition and type ids from the dex's well-known ids)
    weatherTypes =
      [ ([dxFcSunnyday dx, dxFcDesolateland dx], dxTyFire dx), ([dxFcRaindance dx, dxFcPrimordialsea dx], dxTyWater dx)
      , ([dxFcSandstorm dx], dxTyRock dx), ([dxFcHail dx, dxFcSnowscape dx], dxTyIce dx) ] :: [([Int], Int)]
    terrainTypes =
      [ (dxFcElectricterrain dx, dxTyElectric dx), (dxFcGrassyterrain dx, dxTyGrass dx), (dxFcMistyterrain dx, dxTyFairy dx), (dxFcPsychicterrain dx, dxTyPsychic dx) ] :: [(Int, Int)]

-- | What a move's @onHit@ returned, as @runMoveEffects@ reads it (battle-actions.ts 1338, @combineResults@ 1619):
-- the move's own @Hit@ event is its whole effect, so its result decides how the hit went.
data HitResult
  = HitOk
  -- ^ @true@ or @undefined@: the hit did something. The hit loop goes on to its @Update@ events.
  | HitNotFail
  -- ^ @this.NOT_FAIL@ (@''@): the heal failed ("-fail") and the move reports no failure. @combineResults@ keeps @''@, which
  -- @spreadMoveHit@ treats as falsy (the target is dropped), but @hitStepMoveHitLoop@ reads it as damage that is not
  -- @false@ (@!moveDamage.some(val => val !== false)@, 1019) and counts it as 0: the loop runs its @Update@ events as for a
  -- hit that did something, and the move succeeds.
  | HitFail
  -- ^ @false@ or @null@: the move fails ("-fail"), with none of the hit loop's @Update@ events.
  | HitNull
  -- ^ view slice: the same failure as 'HitFail' where Showdown's handler returned `null` after saying why (Rest blocked by Sweet Veil, Flower Veil, Safeguard or Uproar): `-fail` and
  -- @[still]@ are the handler's own, so the move gets neither from @runMoveEffects@. Everything but the log treats it as 'HitFail'.
  -- slice 9b
  | HitInstruct !Int
  -- ^ slice 10x. ESCAPE HATCH: instruct. The body queued nothing itself: the target's last move (the 'Engine.Dex' index) is to run next, which 'Engine.Turn' arranges
  -- (the queue's actions are resolved in "Engine.Queue", above the dispatcher). The @onHit@ returns nothing: the hit did something, as 'HitOk'.
  | HitCallMove !Int
  -- ^ ESCAPE HATCH: sleeptalk. The body picked a move (the 'Engine.Dex' index) that its @onHit@ then uses with @useMove@; the dispatcher sits below the move pipeline,
  -- so 'Engine.Turn' runs the nested use. The @onHit@ returns nothing after it: the hit did something, as 'HitOk'.
  deriving (Eq, Show)

-- | @-immune@, the Pokemon and @[from]@ the running ability or item: the line of a handler that refuses a hit, a status or a volatile (abilities.ts, items.ts).
immuneFrom :: MonadEngine m => Ctx -> Actor -> Eng m ()
immuneFrom c a = case cKey c of
  -- (an item that stops a hit logs `-activate`, not `-immune`: Safety Goggles share Overcoat's handler)
  EffectKey EffAbility _ -> emitB (\b -> MImmune (identOf b a) [] [TFrom e | Just e <- [effectNameOf (cKey c)]])
  _ -> pure ()

-- | @(effect as Move)?.status@, the test before the @-immune@ line of an @onSetStatus@ handler: the effect that sets the status is a move whose own effect is a status
-- (Toxic, Thunder Wave), or Synchronize's pseudo-effect `{status, id: 'synchronize'}`. A secondary's status, Rest's and a condition's carry none.
effectHasStatus :: Dex -> Ctx -> Bool
effectHasStatus dx c =
  maybe False (any (\e -> case e of EStatus _ -> True; _ -> False) . mrOnHit . mvRule) (cMove c) || effectIsSynchronize dx c

-- | The effect of the event is a move (`effect.effectType === 'Move'`): the boost and status events name a move's own effect as 'moveCause'.
effectIsMove :: Ctx -> Bool
effectIsMove c = case cEffect c of
  Just (EffectKey EffMove _) -> True
  _ -> False

-- | `(effect as ActiveMove).secondaries`: the effect of the event is a move that has secondaries (an ability's or an item's effect has none, whatever move is in use).
moveWithSecondaries :: Ctx -> Bool
moveWithSecondaries c = effectIsMove c && maybe False (not . null . mrSecondaries . mvRule) (cMove c)

-- | The effect that sets a status is Synchronize (`effect.name === 'Synchronize'`).
effectIsSynchronize :: Dex -> Ctx -> Bool
effectIsSynchronize dx c = cEffect c == Just (EffectKey EffAbility (M.findWithDefault (-1) "synchronize" (dxAbilityIx dx)))

-- | The @-block@ line of a veil ability (Aroma Veil, Flower Veil, Sweet Veil): the protected Pokemon (the event's target), the ability, @[of]@ its holder.
veilBlock :: MonadEngine m => Ctx -> Eng m ()
veilBlock c = emitB (\b -> MBlock (identOf b (cTarget c)) (maybeToList (effectNameOf (cKey c))) [TOf (identOf b (cHolder c))])

-- | @battle.checkMoveMakesContact(move, attacker, defender, true)@ (battle.ts 1303-1312) as Aftermath, Gooey, Iron Barbs, Rough Skin and Tangling Hair call it: a contact move whose
-- attacker holds Protective Pads is announced, `-activate` for the defender (the holder of the running ability) with that ability and `-activate` for the attacker with the pads;
-- the result is 'checkMoveMakesContact''s.
checkContactAnnounced :: MonadEngine m => Dex -> Actor -> EffectKey -> MoveData -> Actor -> Eng m Bool
checkContactAnnounced dx holder key mv attacker = do
  b <- get
  when (mrContact (mvRule mv) && hasItemNamed dx b (dxItProtectivepads dx) (monOf b attacker)) $ do
    emit (MActivate (Just (identOf b holder)) (maybeToList (effectNameOf key)) [])
    emit (MActivate (Just (identOf b attacker)) [itemFull dx "protectivepads"] [])
  pure (checkMoveMakesContact dx b mv attacker)

-- | The weather's @onFieldResidual@ line (data/conditions.ts): `this.add('-weather', name, '[upkeep]')`, before the Weather event. A top-level function: a binding of
-- @runNative@'s @where@ that two branches use is allocated at every call of it.
weatherUpkeep :: MonadEngine m => Dex -> Ctx -> Eng m ()
weatherUpkeep dx c = emit (MWeather (Just (effNamed dx (fieldName dx (let EffectKey _ wi = cKey c in wi)))) [TUpkeep])
{-# INLINE weatherUpkeep #-}

-- | @this.add('-activate', pokemon, 'ability: Own Name')@ (or the item's): the running effect's holder and the effect itself, the line most abilities and items give when they act.
activateOwn :: MonadEngine m => Ctx -> Eng m ()
activateOwn c = emitB (\b -> MActivate (Just (identOf b (cHolder c))) (maybeToList (effectNameOf (cKey c))) [])
{-# INLINE activateOwn #-}

-- | @this.add('-activate', target, effect)@ of a handler: the event's target and one effect (a move's condition, an ability).
activateTarget :: MonadEngine m => Ctx -> EffectName -> Eng m ()
activateTarget c e = emitB (\b -> MActivate (Just (identOf b (cTarget c))) [e] [])
{-# INLINE activateTarget #-}

-- | The refusal of an @onSetStatus@ handler that logs @-immune@ for a status move: the line, then the handler's @false@.
setStatusRefused :: MonadEngine m => Dex -> Ctx -> Eng m ()
setStatusRefused dx c = when (effectHasStatus dx c) (immuneFrom c (cHolder c))

-- | pokemon.ts 1726-1736 (@setStatus@): an effect that has a @status@ (a status move, Synchronize's pseudo-effect) that sets one on a Pokemon holding a different status is refused as
-- `this.status === status.id` (@trySetStatus@ passes the Pokemon's own status), which is `-fail` and @[still]@ on the last move line; the same status gets `-fail` with the
-- status named and nothing else.
statusRefused :: MonadEngine m => Actor -> Actor -> Mon -> StatusId -> Eng m ()
statusRefused src tgt tm st = case statusIdOf (monStatus tm) of
  Just cur
    | cur /= st -> emitB (\b -> MFail (identOf b src) [] []) >> attrLastMove [TStill]
    -- (pokemon.ts 1722-1723: `-fail`, the Pokemon, and its status)
    | otherwise -> emitB (\b -> MFail (identOf b tgt) [statusEffect cur] [])
  _ -> pure ()

-- | @battle.heal(damage, target, source, effect)@ (battle.ts 2277-2319): the one path of every heal that Showdown makes through it, as 'damageMon'
-- is for damage. @amount@ is the amount as @heal@ truncates it (`if (damage && damage <= 1) damage = 1; damage = this.trunc(damage)`), which the
-- callers have worked out in integers. @source@ and @cause@ are the event's source Pokemon and Showdown's @effect@ (a move: 'moveCause' with the move in
-- @mv@; an ability, item, terrain or condition: its key; a drain: 'EffDrain'), which the handlers read as 'cEffect'. A @null@ source or effect of
-- Showdown falls back to the running event's and effect (battle.ts 2278-2282); the caller resolves it.
--
-- 1. @runEvent('TryHeal', target, source, effect, damage)@ (2288): a handler returns a new amount or a falsy value (Heal Block). It runs for 0 too;
-- 2. a falsy result ends it (`if (!damage) return damage`);
-- 3. no HP, not active, or at full HP: @false@;
-- 4. @target.heal@ (pokemon.ts 1662-1674) restores up to the maximum, then @runEvent('Heal', target, source, effect, finalDamage)@ (2313).
--
-- Returns whether the call was truthy (Showdown returns the amount healed, at least 1, then): the callers read only that. A @TryHeal@ result of
-- exactly 0 returns 0, which @runMoveEffects@ (battle-actions.ts 1272) counts as a success and the engine counts as false: no handler returns 0.
-- Sites that call @pokemon.heal@ or @sethp@ directly stay direct: Regenerator (@pokemon.heal@), Pain Split (@sethp@), Healing Wish and Lunar Dance (9e: @target.heal(target.maxhp)@).
battleHeal :: MonadEngine m => Dex -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Int -> Eng m Bool
battleHeal dx target source mv cause amount = do
  r <- runEventEff dx cause EvTryHeal target source mv (RInt amount)
  case r of
    _ | not (relayTruthy r) -> pure False
    RInt n -> go n
    _ -> go amount
  where
    go n = do
      m <- gets (`monOf` target)
      if monHp m <= 0 || not (monActive m) || monHp m >= monMaxHp m
        then pure False
        else do
          -- pokemon.heal: `this.hp += d; if (this.hp > this.maxhp) d -= this.hp - this.maxhp`, so the event's amount is what was restored
          modify' (healMon target n)
          -- battle.ts 2294-2314: the `-heal` line, after `target.heal` and before the Heal event
          bH <- get
          when (healLogs cause) (emit (MHeal (identOf bH target) (healthOf (monOf bH target)) (healTags bH target source mv cause)))
          void (runEventEff dx cause EvHeal target source mv (RInt (min n (monMaxHp m - monHp m))))
          pure True

-- | Whether @heal@ adds a @-heal@ line for this effect (battle.ts 2294-2314): not for no effect, and not for Wish (the slot condition's heal adds nothing: the move writes its
-- own line).
healLogs :: Maybe EffectKey -> Bool
healLogs cause = case cause of
  Nothing -> False
  Just (EffectKey EffSlotCond _) -> False
  Just (EffectKey k _) -> k `notElem` [EffRecoil, EffCrash]

-- | The tags of the @-heal@ line that @heal@ adds (battle.ts 2294-2314) for an effect that adds one ('healLogs'). Leech Seed's and Rest's heals are @[silent]@ (`effect.id`
-- @leechseed@ or @rest@: Rest is the move, an effect of kind Move), a drain's names the Pokemon it drained (@[from] drain@, @[of]@), a move's other heals have no tag, and
-- any other effect is written with its full name and @[of]@ for a source that is another Pokemon.
healTags :: Battle -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> [Tag]
healTags b target source mv cause = case cause of
  Just (EffectKey EffDrain _) -> TFrom (Literal LDrain) : [TOf (identOf b s) | Just s <- [source]]
  Just (EffectKey EffVolatile i) | i == fromEnum CLeechSeed -> [TSilent]
  Just (EffectKey EffMove _) -> [TSilent | maybe False ((== "rest") . mvId) mv]
  Just k | Just e <- effectNameOf k -> TFrom e : [TOf (identOf b s) | Just s <- [source], s /= target]
  _ -> []

-- | @battle.singleEvent('Hit', moveData, {}, target, source, move)@ (battle-actions.ts 1338) for the move in use: the
-- body of its own @onHit@. @target@ is the Pokemon hit (the user for a move on itself) and @user@ its source. Its result
-- is the move's 'HitResult'. A move with no @onHit@ body returns 'HitOk'. The @runEvent('Hit')@ that follows (1342) has
-- no listener.
-- LATENT, unreachable in singles: Heal Block (@TryHeal@: a Past move) and Dynamax (not in Gen 9 OU) have no user, so the bodies read none of them. The abilities that change a drop
-- (slice 8a) act through 'boostMon' and need nothing here, except Parting Shot's own Mirror Armor test.
--
-- It also returns the move in use, which a body may change (Showdown's handlers mutate the ActiveMove): Parting Shot deletes its
-- @selfSwitch@ (see 'NPartingShotHit').
moveOwnHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (HitResult, MoveData)
moveOwnHit dx user target mv
  -- slice 9h. A flung berry's `move.onHit = function (foe) { if (this.singleEvent('Eat', item, source.itemState, foe, source, move)) {
  -- this.runEvent('EatItem', foe, source, move, item); ...} if (item.onEat) foe.ateBerry = true; }` (data/moves.ts 5758-5766): the target eats the
  -- berry the user threw (no UseItem, no TryEatItem, no staleness for a berry on the whitelist), whatever the user holds by now. It returns nothing.
  -- slice 9j. A flung Mental Herb: `move.onHit = item.fling.effect` (items.ts 3910-3926), called with the target: the first of attract, taunt, encore, torment,
  -- disable, healblock the target holds removes all six (pokemon.removeVolatile; Torment and Disable are not supported volatiles), and Attract's removal logs. No item
  -- is used up: the target need hold nothing. It returns nothing.
  | mvFlungItem mv >= 0, maybe False (maybe False flEffect . cnFling) (effectOf dx (EffectKey EffItem (mvFlungItem mv))) = do
      flingEffect dx (mvFlungItem mv) target
      pure (HitOk, mv)
  | mvFlungItem mv >= 0 = do
      let ix = mvFlungItem mv
      ate <- relayTruthy <$> eatEvent dx (EffectKey EffItem ix) user target (Just user) mv
      when ate $ do
        void (runEventEff dx moveCause EvEatItem target (Just user) (Just mv) (RText (itemId dx ix)))
        -- slice 10c. moves.ts 5762: `if (item.id === 'leppaberry') foe.staleness = 'external'`
        when (ix == dxItLeppaberry dx) (modify' (modifyMon target (modTurn (\tn -> tn {mtStaleness = StaleExternal}))))
      -- (slice 10 base: `if (item.onEat) foe.ateBerry = true`)
      when (itemHasOnEat dx ix) (modify' (modifyMon target (modTurn (\tn -> tn {mtAteBerry = True}))))
      pure (HitOk, mv)
  | otherwise = moveOwnHitOwn dx user target mv

-- | 'moveOwnHit' for a move whose own @onHit@ is a handler of the move.
moveOwnHitOwn :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (HitResult, MoveData)
moveOwnHitOwn dx user target mv = case moveSpec mv POwn EvHit >>= hsBody of
  -- partingshot.onHit(target, source, move): `const success = this.boost({atk: -1, spa: -1}, target, source)`; `if (!success &&
  -- !target.hasAbility('mirrorarmor')) delete move.selfSwitch` (data/moves.ts 13179-13184). It returns nothing, so the hit did
  -- whatever the rest of runMoveEffects says ('HitOk').
  -- slice 8a: a Mirror Armor target reflects the drops, so the boost fails for it and the move still switches: `hasAbility` reads the
  -- ability as it is after the boost (the reflected drop can KO nothing, and no supported effect changes an ability).
  -- (White Smoke, Hyper Cutter, Competitive and the other abilities that answer a drop act through 'boostMon'.)
  -- shellsidearm.onHit (data/moves.ts 16245-16247): `-hint` with the category the move has now
  Just (BNative NShellSideArmHint) -> emit (MHint ((if mvPhysical mv then "Physical" else "Special") <> " Shell Side Arm")) >> pure (HitOk, mv)
  Just (BNative NPartingShotHit) -> do
    boosted <- boostMon dx (Just user) (Just mv) moveCause target [(BAtk, -1), (BSpa, -1)]
    b <- get
    pure (HitOk, if boosted || hasAbility dx b target (dxAbMirrorarmor dx) then mv else mv {mvSelfSwitch = False})
  -- ESCAPE HATCH: substitute (slice 7b). `volatileStatus: 'substitute'` is added by runMoveEffects (1316) before the move's onHit ('statusMove',
  -- [EOwnVolatile, EOwnHit]): the volatile's onStart sets the hp. Then substitute.onHit(target): `this.directDamage(target.maxhp / 4)`: floor,
  -- at least 1, with no Damage event (battle.ts 2216-2240: directDamage never runs spreadDamage). onTryHit has kept a user at or under a quarter
  -- of its HP (and a Shedinja) out of here.
  Just (BNative NSubstituteHit) -> do
    t <- gets (`monOf` target)
    directDamage target (Just user) moveCause (max 1 (monMaxHp t `quot` 4))
    pure (HitOk, mv)
  -- slice 10c. stuffcheeks.onHit(pokemon) (data/moves.ts 18274-18277): `if (!this.boost({ def: 2 })) return null; pokemon.eatItem(true)`. The boost is the event's
  -- target's (the user), from the event's source (the user), the move the effect; a failed one returns null, which ends the move like false
  -- (`combineResults` then `didSomething === null ? false : didSomething`, battle-actions.ts 1359; only the `-fail` line differs). `eatItem(true)`: no TryEatItem;
  -- its `source` is the event's target (the user) and its `sourceEffect` the move.
  Just (BNative NStuffCheeksHit) -> do
    boosted <- boostMon dx (Just user) (Just mv) moveCause target [(BDef, 2)]
    if not boosted
      then pure (HitFail, mv)
      else do
        void (eatItem dx target True (Just user) moveCause)
        pure (HitOk, mv)
  -- slice 10c. incinerate.onHit(pokemon, source) (data/moves.ts 9540-9546): `if ((item.isBerry || item.isGem) && pokemon.takeItem(source))` (the berry is gone, no eat).
  -- (slice 10z: Normal Gem is the one gem the engine accepts, and Incinerate burns it: `item.isBerry || item.isGem`, data/moves.ts 9540.)
  Just (BNative NIncinerateHit) -> do
    ix <- gets (\b -> monItem (monOf b target))
    -- (slice 10z: `item.isGem`: Normal Gem is the one gem the engine accepts; the others are Past)
    -- (data/moves.ts 9541: the item taken is `-enditem` with `[from] move: Incinerate`)
    when (isBerryItem dx ix || (ix /= noItem && ix == dxItNormalgem dx)) $ do
      r <- takeItem dx target (Just user)
      case r of
        Took tx -> emitB (\bF -> MEndItem (identOf bF target) tx [TFrom (Full (EMove (mvIx mv)))])
        _ -> pure ()
    pure (HitOk, mv)
  -- slice 9c. curse.onHit(target, source) (data/moves.ts 3295-3297), the Ghost path (the other path deleted it): `this.directDamage(source.maxhp / 2, source, source)`:
  -- floor, at least 1, with no Damage event (battle.ts 2225-2243). slice 9j: the effect is the running one (`effect ||= this.effect`, 2225-2228), the Curse move, as
  -- for the other direct damage of a move ('moveCause'): a user it knocks out is queued with the move as the cause.
  Just (BNative NCurseHit) -> do
    u <- gets (`monOf` user)
    directDamage user (Just user) moveCause (max 1 (monMaxHp u `quot` 2))
    pure (HitOk, mv)
  -- slice 10f. lockon.onHit(target, source) (data/moves.ts 10416-10419): `source.addVolatile('lockon', target)`: the user holds the volatile, with the target as its source
  -- (the state's esA, 'actorCode'), and the move the effect. It returns nothing: the hit did something.
  Just (BNative NLockOnHit) -> do
    void (addVolatileSrc dx user CLockOn (Just target) (Just mv) moveCause)
    modify' (setVolatileState user CLockOn (\st -> st {esA = actorCode target}))
    emitB (\bb -> MActivate (Just (identOf bb user)) [moveFull dx "lockon"] [TOf (identOf bb target)]) -- (data/moves.ts 10417: `-activate` after the volatile is added)
    pure (HitOk, mv)
  -- allyswitch.onHit(pokemon) (data/moves.ts 319-337): in singles `success` is false: `-fail`, and `return this.NOT_FAIL` (a failure that is not a failure)
  -- (data/moves.ts 326-330: `-fail`, `this.attrLastMove('[still]')`, NOT_FAIL)
  Just (BNative NAllySwitchHit) -> emitB (\bF -> MFail (identOf bF user) [moveFull dx "allyswitch"] []) >> attrLastMove [TStill] >> pure (HitNotFail, mv)
  -- slice 10z. jawlock.onHit(target, source, move) (data/moves.ts 9803-9808): `if (!source.runTrappingImmunity() || !target.runTrappingImmunity() || source.volatiles['trapped'] ||
  -- target.volatiles['trapped']) return false` (a Ghost type, gen >= 6, is immune: pokemon.ts 2291-2297; a damaging move's false leaves the damage as it is, `combineResults`
  -- prefers the number), then `source.addVolatile('trapped', target, move, 'trapper')` and `target.addVolatile('trapped', source, move, 'trapper')`: each holds `trapped` and
  -- `trapper`, linked to the other ('addVolatileLinked', as Mean Look does for one). A target that fainted of the hit has no HP, so neither is added.
  Just (BNative NJawLockHit) -> do
    b <- get
    let ghost a = hasTypeId dx (dxTyGhost dx) (monOf b a)
        trapped a = hasVolatileId CTrapped (monOf b a)
    if ghost user || ghost target || trapped user || trapped target
      then pure (HitFail, mv)
      else do
        void (addVolatileLinked dx user CTrapped target (Just mv) CTrapper)
        void (addVolatileLinked dx target CTrapped user (Just mv) CTrapper)
        pure (HitOk, mv)
  -- slice 10z. corrosivegas.onHit(target, source) (data/moves.ts 2927-2934): `const item = target.takeItem(source)`; the log lines only differ. It returns nothing: the hit did something.
  Just (BNative NCorrosiveGasHit) -> do
    r <- takeItem dx target (Just user)
    -- (data/moves.ts 2930-2932: the item gone is `-enditem` with `[from] move: Corrosive Gas` and `[of]` the user; none to take is `-fail` for the target and `move: Corrosive Gas`)
    case r of
      Took ix -> emitB (\bF -> MEndItem (identOf bF target) ix [TFrom (moveFull dx "corrosivegas"), TOf (identOf bF user)])
      _ -> emitB (\bF -> MFail (identOf bF target) [moveFull dx "corrosivegas"] [])
    pure (HitOk, mv)
  -- slice 10z. batonpass.onHit(target) (data/moves.ts 1101-1107): `if (!this.canSwitch(target.side) || target.volatiles['commanded']) { attrLastMove('[still]'); add('-fail', target);
  -- return this.NOT_FAIL }` (`commanded` needs Commander, a doubles ability). `runMoveEffects` then folds NOT_FAIL with the `selfSwitch` step's false (1349-1353) into false:
  -- `combineResults('', false)` is false, as '' is falsy and `boolean` outranks `string`, so the move fails
  -- (data/moves.ts 1102-1106: `this.attrLastMove('[still]'); this.add('-fail', target); return this.NOT_FAIL`; the engine's `HitFail` stands for NOT_FAIL here, and 'Engine.Turn.statusMoveHit' adds no second @[still]@)
  Just (BNative NBatonPassHit) -> do
    can <- gets (\b -> canSwitch b (playerOf user) > 0)
    unless can (emitB (\bF -> MFail (identOf bF target) [] []) >> attrLastMove [TStill])
    pure (if can then HitOk else HitFail, mv)
  -- slice 10z. shedtail.onHit(target) (data/moves.ts 16189-16191): `this.directDamage(Math.ceil(target.maxhp / 2))`: no Damage event, at least 1 (battle.ts 2224-2234)
  Just (BNative NShedTailHit) -> do
    t <- gets (`monOf` target)
    directDamage target (Just user) moveCause (max 1 ((monMaxHp t + 1) `quot` 2))
    pure (HitOk, mv)
  -- slice 10z. ESCAPE HATCH: metronome. metronome.onHit(pokemon) (data/moves.ts 11803-11815): `moves.sort((a, b) => a.num - b.num); randomMove = this.sample(moves).id`, one
  -- `random(moves.length)` draw over every move with the @metronome@ flag and an empty or Unobtainable @isNonstandard@ ('Engine.Dex.dxMetronome'); `this.actions.useMove(randomMove,
  -- pokemon)`, which 'Engine.Turn' runs as it runs Sleep Talk's pick (the called move has Metronome as its source effect: no PP of its own, the Pressure PP off Metronome's slot)
  Just (BNative NMetronomeHit)
    | not (U.null (dxMetronome dx)) -> (\i -> (HitCallMove (dxMetronome dx U.! i), mv)) <$> roll 0 (U.length (dxMetronome dx))
    | otherwise -> pure (HitFail, mv)
  _ -> (\r -> (r, mv)) <$> moveOwnHitResult dx user target mv

-- | The result of a move's @onHit@ body, for every body that changes nothing in the move in use.
moveOwnHitResult :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m HitResult
moveOwnHitResult dx user target mv = case moveSpec mv POwn EvHit >>= hsBody of
  Just (BNative n) -> do
    b <- get
    let fmt = bFormat b
        t = monOf b target
        weatherFactor = case () of
          -- moonlight, synthesis, morningsun: `switch (pokemon.effectiveWeather(undefined, true))`: sun 0.667, the other
          -- weathers 0.25, none 0.5; `this.modify(pokemon.maxhp, factor)` is modify(maxhp, trunc(factor * 4096))
          _ | weatherIs dx b target [dxFcSunnyday dx, dxFcDesolateland dx] -> 2732
            | weatherIs dx b target [dxFcRaindance dx, dxFcPrimordialsea dx, dxFcSandstorm dx, dxFcHail dx, dxFcSnowscape dx] -> 1024
            | otherwise -> 2048
    case n of
      -- (slice 9 base: `this.heal(amount)` in a move's onHit: target the event's target, source the user, the move the effect)
      NWeatherHeal -> healResult (battleHeal dx target (Just user) (Just mv) moveCause (modify fmt (monMaxHp t) weatherFactor))
      -- shoreup: `this.field.isWeather('sandstorm')` (the field's, not the Pokemon's) -> 0.667, else 0.5
      NShoreUpHeal ->
        let factor = if maybe False (`elem` knownIds [dxFcSandstorm dx]) (effectiveWeather dx b) then 2732 else 2048
         in healResult (battleHeal dx target (Just user) (Just mv) moveCause (modify fmt (monMaxHp t) factor))
      -- slice 9g. bellydrum.onHit(target) (data/moves.ts 1216): `if (target.hp <= target.maxhp / 2 || target.boosts.atk >= 6 || target.maxhp === 1) return
      -- false` (the Shedinja clause), then `this.directDamage(target.maxhp / 2)` (floor, at least 1, no Damage event) and `this.boost({atk: 12}, target)`
      -- (the event's source and the move as the effect: Contrary turns it into a drop to -6). It returns nothing: the hit did something.
      -- Weakness Policy, Mirror Herb and White Herb-like items answer these boosts (slice 9j set) (`this.boost`'s events); the boost goes through 'boostMon', so
      -- the handlers of 9i meet them where Showdown's do, and Throat Spray (9i) meets Clangorous Soul's sound flag through the move.
      NBellyDrumHit
        | 2 * monHp t <= monMaxHp t || boostOf BAtk (monBoosts t) >= 6 || monMaxHp t == 1 -> pure HitFail
        | otherwise -> do
            directDamage target (Just user) moveCause (max 1 (monMaxHp t `quot` 2))
            void (boostMon dx (Just user) (Just mv) moveCause target [(BAtk, 12)])
            pure HitOk
      -- slice 9g. takeheart.onHit(pokemon) (18936): `const success = !!this.boost({spa: 1, spd: 1}); return pokemon.cureStatus() || success;`: the boost
      -- first, then the cure, which both run
      NTakeHeartHit -> do
        raised <- boostMon dx (Just user) (Just mv) moveCause target [(BSpa, 1), (BSpd, 1)]
        cured <- gets (\bb -> let x = monOf bb target in monHp x > 0 && monStatus x /= StatusNone)
        when cured (void (cureStatus dx target))
        pure (if cured || raised then HitOk else HitFail)
      -- slice 9g. clangoroussoul.onHit(pokemon): `this.directDamage(pokemon.maxhp * 33 / 100)` (floor, at least 1; onTry has kept HP above 33%)
      NClangorousHit -> do
        directDamage target (Just user) moveCause (max 1 (monMaxHp t * 33 `quot` 100))
        pure HitOk
      -- junglehealing, lunarblessing: `const success = !!this.heal(this.modify(pokemon.maxhp, 0.25));
      -- return pokemon.cureStatus() || success;` The heal comes first, then cureStatus (which needs HP and a status), and
      -- both always run: the result is false only when neither did anything
      NHealCureStatus -> do
        healed <- battleHeal dx target (Just user) (Just mv) moveCause (modify fmt (monMaxHp t) 1024)
        cured <- gets (\bb -> let x = monOf bb target in monHp x > 0 && monStatus x /= StatusNone)
        when cured (void (cureStatus dx target))
        pure (if healed || cured then HitOk else HitFail)
      -- strengthsap.onHit(target, source): `if (target.boosts.atk === -6) return false;`, `atk = target.getStat('atk',
      -- false, true)` (the stat with its stage, no modifier events) read before the drop, then
      -- `this.boost({atk: -1}, target, source, null, false, true)`, then `!!(this.heal(atk, source, target) || success)`:
      -- the user heals by that Attack, and the move succeeds if either happened
      NStrengthSapHit
        | bsAtk (monBoosts t) == -6 -> pure HitFail
        | otherwise -> do
            let atk = boostedStat (stAtk (monStats t)) (bsAtk (monBoosts t))
            boosted <- boostMonFlags False True dx (Just user) (Just mv) moveCause target [(BAtk, -1)]
            healed <- battleHeal dx user (Just target) (Just mv) moveCause atk
            pure (if healed || boosted then HitOk else HitFail)
      -- painsplit.onHit(target, pokemon): `averagehp = Math.floor((target.hp + pokemon.hp) / 2) || 1`, then
      -- target.sethp(...) and pokemon.sethp(averagehp): sethp sets the HP (at least 1, at most max HP), with no damage and no
      -- faint
      NPainSplitHit -> do
        let u = monOf b user
            avg = max 1 ((monHp t + monHp u) `quot` 2)
            setHp x = x {monHp = if monHp x <= 0 then monHp x else min (monMaxHp x) avg}
        modify' (modifyMon target setHp . modifyMon user setHp)
        -- data/moves.ts 13146-13149: a `-sethp` line for the target (@[silent]@), then one for the user
        bP <- get
        emit (MSetHp (identOf bP target) (healthOf (monOf bP target)) [TFrom (Full (EMove (mvIx mv))), TSilent])
        emit (MSetHp (identOf bP user) (healthOf (monOf bP user)) [TFrom (Full (EMove (mvIx mv)))])
        pure HitOk
      -- defog.onHit(target, source, move): `success = !!this.boost({evasion: -1})` (the target is the event's: the foe; with no
      -- Substitute), then the target's side loses its screens, Safeguard, Mist and hazards (only a hazard counts as a success),
      -- then the user's side its hazards, then `this.field.clearTerrain()`; the result is `success`, so the move fails only when
      -- nothing happened (Clear Terrain never counts)
      -- (Safeguard and Mist are in 'defogTargetOnly'; G-Max Steelsurge is LATENT, unreachable: isNonstandard Gmax.)
      NDefogHit -> do
        -- `if (!target.volatiles['substitute'] || move.infiltrates) success = !!this.boost({ evasion: -1 })` (slice 7b; infiltrates: slice 8e)
        behindSub <- gets (\bb -> isJust (monSubstituteHp (monOf bb target)) && not (mvInfiltrates mv))
        boosted <- if behindSub then pure False else boostMon dx (Just user) (Just mv) moveCause target [(BEvasion, -1)]
        let tp = playerOf target
            up = playerOf user
        onTarget <- forM (defogTargetOnly ++ hazards) $ \name ->
          -- (only a `removeAll` condition is told, `-sideend` with `[from] move: Defog` and `[of] source`: data/moves.ts 3467)
          if name `elem` hazards
            then removeNamedSideTold dx tp name (sweepTags dx user mv)
            else removeNamedSide dx tp name >> pure False
        onUser <- mapM (\name -> removeNamedSideTold dx up name (sweepTags dx user mv)) hazards
        clearTerrain dx
        pure (if boosted || or onTarget || or onUser then HitOk else HitFail)
      -- tidyup.onHit(pokemon): every active Substitute goes (`removeVolatile('substitute')`: a Pokemon with HP; a success), then the
      -- hazards of the user's side and of the foe's (`[pokemon.side, ...foeSidesWithConditions()]`), then `!!this.boost({atk: 1,
      -- spe: 1}, pokemon, pokemon, null, false, true) || success`
      NTidyUpHit -> do
        subs <- gets (\bb -> [a | a <- getAllActive False bb, isJust (monSubstituteHp (monOf bb a))])
        forM_ subs (\a -> removeVolatileEnd dx a CSubstitute)
        let up = playerOf target
        removed <- forM [up, other up] $ \p -> or <$> mapM (\name -> removeNamedSideTold dx p name (const [])) hazards
        -- (`if (success) this.add('-activate', pokemon, 'move: Tidy Up')`, success: a Substitute or a hazard went)
        when (or removed || not (null subs)) $ emitB (\bb -> MActivate (Just (identOf bb target)) [moveFull dx "tidyup"] [])
        boosted <- boostMonFlags False True dx (Just user) (Just mv) moveCause target [(BAtk, 1), (BSpe, 1)]
        pure (if boosted || or removed || not (null subs) then HitOk else HitFail)
      -- trick, switcheroo .onHit(target, source, move): `yourItem = target.takeItem(source)`, `myItem = source.takeItem()` (both
      -- always run, in that order, whatever the first returned). A refusal (`false`), or no item on either side, puts the
      -- items back (`target.item = yourItem.id`, a plain assignment) and fails the move. Then each item's own TakeItem is
      -- asked with the Pokemon that would receive it as its target (the user's item first), and a refusal puts both back. Then
      -- `target.setItem(myItem)` and `source.setItem(yourItem)` (each only for an item that exists)
      NTrickHit -> do
        yours <- takeItem dx target (Just user)
        mine <- takeItem dx user Nothing
        let refused = yours == TookRefused || mine == TookRefused
            neither = yours == TookNone && mine == TookNone
            putBack = restoreItem dx target yours >> restoreItem dx user mine
        if refused || neither
          then putBack >> pure HitFail
          else do
            okMine <- case mine of
              Took ix -> itemTakeEvent dx user target user ix (Just mv)
              _ -> pure True
            okYours <- case yours of
              Took ix | okMine -> itemTakeEvent dx target user target ix (Just mv)
              _ -> pure True
            if not (okMine && okYours)
              then putBack >> pure HitFail
              else do
                -- (data/moves.ts 18679, 19900: both Trick and Switcheroo say `-activate`, the user, `move: Trick`, `[of]` the target, before the items change hands)
                emitB (\bb -> MActivate (Just (identOf bb user)) [moveFull dx "trick"] [TOf (identOf bb target)])
                -- (data/moves.ts 18683-18691, 19902-19912: each side's `-item` for the item it was given after its `setItem` (whose Start can add a line of its own), or, with
                -- no item given, the `-enditem` of the one it lost, `[silent]`; all `[from]` the move)
                let fromMv = [TFrom (Full (EMove (mvIx mv)))]
                case (mine, yours) of
                  (Took ix, _) -> setItem dx target ix >> emitB (\bF -> MItem (identOf bF target) ix fromMv)
                  (_, Took iy) -> emitB (\bF -> MEndItem (identOf bF target) iy (TSilent : fromMv))
                  _ -> pure ()
                case (yours, mine) of
                  (Took iy, _) -> setItem dx user iy >> emitB (\bF -> MItem (identOf bF user) iy fromMv)
                  (_, Took ix) -> emitB (\bF -> MEndItem (identOf bF user) ix (TSilent : fromMv))
                  _ -> pure ()
                pure HitOk
      -- clearsmog.onHit(target): target.clearBoosts() (every stage, accuracy and evasion too, 0), whatever the target's HP
      -- (data/moves.ts 2565-2568: `target.clearBoosts(); this.add('-clearboost', target)`)
      NClearSmogHit -> do
        modify' (modifyMon target (\x -> x {monBoosts = noBoosts}))
        emit (MClearBoost (identOf b target) [])
        pure HitOk
      -- protect, spikyshield, banefulbunker, endure .onHit(pokemon): `pokemon.addVolatile('stall')`; returns nothing (true). A stall
      -- already there restarts (its counter triples)
      NStallHit -> addVolatile dx target CStall >> pure HitOk
      -- slice 9b. rest.onHit(target, source, move) (data/moves.ts 14988-14994): `const result = target.setStatus('slp', source, move); if (!result) return
      -- result;` (setStatus, not trySetStatus: any status already there is replaced), then `statusState.time = 3; startTime = 3` and `this.heal(target.maxhp)`
      -- (the event's target and source, the move as the effect)
      NRestHit -> do
        ok <- setStatusFxMvR dx target Slp (Just user) moveCause (Just mv) False
        if ok /= Succeeded
          then pure (if ok == FailedNull then HitNull else HitFail)
          else do
            modify' (modifyMon target (\x -> x {monStatusState = (monStatusState x) {esA = 3, esB = 3}}))
            _ <- battleHeal dx target (Just user) (Just mv) moveCause (monMaxHp t)
            pure HitOk
      -- ESCAPE HATCH: sleeptalk. sleeptalk.onHit(pokemon) (16883-16900): every move slot of the user whose move has neither `nosleeptalk` nor `charge` (and is no
      -- Z or Max move) is a candidate, in slot order; with none the move fails (false), else `this.sample(moves)` (one `random(n)` draw, even for one
      -- candidate) picks the move that 'Engine.Turn' then uses.
      -- (slice 9j: `move.flags['charge']` is the other test of the filter, so Sleep Talk never calls a charge move: Solar Beam, Meteor Beam, Phantom Force)
      NSleepTalkHit -> do
        let candidates = [msMove ms | ms <- SV.toList (monMoves (monOf b user)), not (mrNoSleepTalk (mvRule (moveData dx (msMove ms))) || mrCharge (mvRule (moveData dx (msMove ms))))]
        if null candidates
          then pure HitFail
          else (\i -> HitCallMove (candidates !! i)) <$> roll 0 (length candidates)
      -- slice 10x. ESCAPE HATCH: copycat. copycat.onHit(pokemon) (data/moves.ts 2861-2870): `let move = this.lastMove; if (!move) return;` (nothing: the hit did something),
      -- `if (move.flags['failcopycat'] || move.isZ || move.isMax) return false`, else `this.actions.useMove(move.id, pokemon)`, which 'Engine.Turn' runs as it runs Sleep Talk's
      -- pick (the called move has Copycat as its source effect: no PP of its own, the Pressure PP off Copycat's slot). No draw of its own. `battle.lastMove` is 'bLastMove' (-1 for null).
      NCopycatHit
        | bLastMove b < 0 -> pure HitOk
        -- (Struggle's `failcopycat`: its dex entry is the rejected one, which holds none of the flags, so its id is the test)
        | moveHasFlag FlFailCopycat (mvRule (moveData dx (bLastMove b))) || isMove (moveData dx (bLastMove b)) (dxMvStruggle dx) -> pure HitFail
        | otherwise -> pure (HitCallMove (bLastMove b))
      -- slice 10x. ESCAPE HATCH: transform. transform.onHit(target, pokemon) (data/moves.ts 19844-19846): `return pokemon.transformInto(target)`; false fails the move.
      NTransformHit -> (\ok -> if ok then HitOk else HitFail) <$> transformInto dx user target Nothing
      -- slice 10x. ESCAPE HATCH: instruct. instruct.onHit(target, source) (data/moves.ts 9655-9674): fails (false) when the target has no last move, or its last move has
      -- `failinstruct`, `charge` or `recharge`, or the target holds beakblast or focuspunch (shelltrap is a Past move), or its slot for the
      -- move is out of PP (a move with no slot is not stopped by this: `moveSlot && moveSlot.pp <= 0`). Else the move is queued as the next action ('Engine.Turn' runs
      -- `queue.prioritizeAction(queue.resolveAction({choice: 'move', ...}))`). `isZ`, `isMax` and `dynamax` do not exist.
      NInstructHit ->
        let lm = monLastMove t
            lmv = moveData dx lm
            rule = mvRule lmv
            slotEmpty = case SV.find ((== lm) . msMove) (monMoves t) of
              Just ms -> msPP ms <= 0
              Nothing -> False
         in pure $ if lm < 0 || moveHasFlag FlFailInstruct rule || isMove lmv (dxMvStruggle dx) || mrCharge rule || moveHasFlag FlRecharge rule
                        || hasVolatileId CBeakBlast t || hasVolatileId CFocusPunch t || slotEmpty
              then HitFail
              else HitInstruct lm
      -- slice 9c. healbell.onHit(target, source) (data/moves.ts 8246-8265): `allies = [...target.side.pokemon]` (the team in its current order, the user
      -- included), and for each: a Pokemon other than the user, when the move's ability suppression does not reach it (`!this.suppressingAbility(ally)`), is
      -- skipped with `-immune` if it has Soundproof or Good as Gold (`hasAbility`: a benched Pokemon has no ability in play); every other one is `cureStatus()`d
      -- (needs HP and a status), and any cure is a success. The result is `success`: false fails the move.
      NHealBellHit -> do
        let up = playerOf target
            team = [Actor up o | o <- U.toList (sSlots (sideOf up b))]
            skipped' ally = ally /= user && not (suppressingAbility dx b ally) && (hasAbility dx b ally (dxAbSoundproof dx) || hasAbility dx b ally (dxAbGoodasgold dx))
            cures = [ally | ally <- team, not (skipped' ally), let am = monOf b ally, monHp am > 0, monStatus am /= StatusNone]
        -- (data/moves.ts 8256-8272: `-activate` for the user, then each of the side's Pokemon in turn; one with Soundproof or Good as Gold is `-immune` and skipped, any other is cured if it has a status)
        emitB (\bb -> MActivate (Just (identOf bb user)) [moveFull dx "healbell"] [])
        forM_ team $ \ally ->
          if skipped' ally
            then emitB (\bF -> MImmune (identOf bF ally) [] [TFrom (abilityFull dx (if hasAbility dx b ally (dxAbSoundproof dx) then "soundproof" else "goodasgold"))])
            else when (ally `elem` cures) (void (cureStatus dx ally))
        pure (if null cures then HitFail else HitOk)
      -- skillswap.onHit(target, source, move) (16594-16601): `return this.skillSwap(source, target)`: undefined (true) when it happened, else false or null
      -- (a `null` result, Ability Shield's `-block`, is the move's own explanation: 'HitNull')
      NSkillSwapHit -> attemptHit <$> skillSwapR dx user target
      -- slice 10g. meanlook.onHit(target, source, move) (data/moves.ts 11512-11514): `return target.addVolatile('trapped', source, move, 'trapper')`: false when it was not added
      NMeanLookHit -> (\ok -> if ok then HitOk else HitFail) <$> addVolatileLinked dx target CTrapped user (Just mv) CTrapper
      -- worryseed.onHit(target, source) (21082-21086): `oldAbility = target.setAbility('insomnia')`, a falsy result is returned (the move fails); a sleeping target is woken
      -- (`cureStatus`). Insomnia is accepted (slice 9j) with its @SetStatus@, @Update@ and @TryAddVolatile@ handlers. Disguise has
      -- `cantsuppress` and `failskillswap` (read from the data), so Worry Seed and Skill Swap fail on it; its `busted` state is 9a's.
      NWorrySeedHit -> case knownId (dxAbInsomnia dx) of
        Just ins -> do
          r <- setAbilityR dx target ins Nothing moveCause False False
          slept <- gets (\bb -> monStatus (monOf bb target) == StatusSlp)
          when (r == Succeeded && slept) (void (cureStatus dx target))
          pure (attemptHit r)
        Nothing -> pure HitFail
      -- slice 9h. bugbite.onHit(target, source, move) (data/moves.ts 1923-1934): `const item = target.getItem(); if (source.hp && item.isBerry &&
      -- target.takeItem(source))`: `singleEvent('Eat', item, target.itemState, source, source, move)` (the user eats it: no UseItem or TryEatItem, so
      -- Berserk's check and Heal Block's do not apply), `runEvent('EatItem', source, source, move, item)` (the leppaberry staleness is for a berry
      -- that is not on the whitelist), then `if (item.onEat) source.ateBerry = true`. The Pokemon that ate the berry gets no lastItem. It returns nothing.
      NBugBiteHit -> do
        let ix = monItem t
        when (monHp (monOf b user) > 0 && isBerryItem dx ix) $ do
          taken <- takeItem dx target (Just user)
          case taken of
            Took _ -> do
              -- (data/moves.ts 1926, 13456: `-enditem`, the target, the item, `[from] stealeat`, `[move]` Bug Bite or Pluck and `[of]` the user, before the Eat)
              emit (MEndItem (identOf b target) ix [TFrom (Literal LStealEat), TMove (mvIx mv), TOf (identOf b user)])
              -- `if (this.singleEvent('Eat', ...)) runEvent('EatItem', ...)`, then `if (item.onEat) source.ateBerry = true` (slice 10 base: a berry whose @onEat@ is
              -- the constant false, the Eat-less EV berries, is neither eaten for that event nor counted)
              ate <- relayTruthy <$> eatEvent dx (EffectKey EffItem ix) target user (Just user) mv
              when ate $ do
                void (runEventEff dx moveCause EvEatItem user (Just user) (Just mv) (RText (itemId dx ix)))
                -- slice 10c. moves.ts 1929 and 13459 (Bug Bite, Pluck): `if (item.id === 'leppaberry') target.staleness = 'external'`, the berry's former holder
                when (ix == dxItLeppaberry dx) (modify' (modifyMon target (modTurn (\tn -> tn {mtStaleness = StaleExternal}))))
              when (itemHasOnEat dx ix) (modify' (modifyMon user (modTurn (\tn -> tn {mtAteBerry = True}))))
            _ -> pure ()
        pure HitOk
      -- slice 10j. afteryou.onHit(target) (data/moves.ts 195-218): `if (this.activePerHalf === 1) return false` (singles: always; the rest, which finds the target's queued
      -- action, is for doubles). It runs after the hit steps, so the move spent its PP and passed the accuracy check (always)
      NAfterYouHit -> pure HitFail
      -- filletaway.onHit(pokemon) (5280): `this.directDamage(pokemon.maxhp / 2)` (floor, at least 1, no Damage event); onTry kept a user at half HP or less out, and
      -- onTryHit has applied the boosts ('NClangorousTryHit')
      NFilletAwayHit -> do
        directDamage target (Just user) moveCause (max 1 (monMaxHp t `quot` 2))
        pure HitOk
      -- floralhealing.onHit(target, source) (5824), healpulse.onHit (8405): `success = !!this.heal(...)`: Floral Healing heals `this.modify(target.baseMaxhp, 0.667)` in Grassy
      -- Terrain, else `Math.ceil(target.baseMaxhp * 0.5)`; Heal Pulse `this.modify(target.baseMaxhp, 0.75)` for a Mega Launcher user, else the ceil. A failed heal is NOT_FAIL
      -- ('healResult'). A heal that worked on a Pokemon that is no ally of the user sets `target.staleness = 'external'` (the Endless Battle Clause's, 'Engine.Turn.endlessBattleClause':
      -- the slice 10j set found battles that ended in a tie there); the target is the foe in singles, never an ally.
      NFloralHealingHit ->
        let amount = if terrainIs dx b [dxFcGrassyterrain dx] then modify fmt (monMaxHp t) 2732 else (monMaxHp t + 1) `quot` 2
         in healStale (battleHeal dx target (Just user) (Just mv) moveCause amount)
      NHealPulseHit ->
        let amount = if hasAbility dx b user (dxAbMegalauncher dx) then modify fmt (monMaxHp t) 3072 else (monMaxHp t + 1) `quot` 2
         in healStale (battleHeal dx target (Just user) (Just mv) moveCause amount)
      -- recycle.onHit(pokemon, source, move) (data/moves.ts 14831-14842): `if (pokemon.item || !pokemon.lastItem) return false`; then `pokemon.lastItem
      -- = ''` and `pokemon.setItem(item, source, move)` (which sets the pending staleness and runs the item's Start). It returns nothing.
      NRecycleHit
        | monItem t /= noItem || monLastItem t == noItem -> pure HitFail
        | otherwise -> do
            modify' (modifyMon target (modTurn (\tn -> tn {mtLastItem = noItem})))
            -- (data/moves.ts 14839: `-item`, the Pokemon, the item and `[from] move: Recycle`, before `setItem`)
            emit (MItem (identOf b target) (monLastItem t) [TFrom (Full (EMove (mvIx mv)))])
            void (setItem dx target (monLastItem t))
            pure HitOk
      -- slice 10k. powerswap.onHit(target, source) (data/moves.ts 13787): the two Pokemon swap their Attack and Special Attack stages (`setBoost`: plain assignments, no
      -- boost event and no `statsRaisedThisTurn`)
      NPowerSwapHit -> do
        let u = monOf b user
            swapped x y = x {monBoosts = (monBoosts x) {bsAtk = bsAtk (monBoosts y), bsSpa = bsSpa (monBoosts y)}}
        modify' (modifyMon user (`swapped` t) . modifyMon target (`swapped` u))
        -- data/moves.ts 13809: `this.add('-swapboost', source, target, 'atk, spa', '[from] move: Power Swap')` (the user is the source)
        emit (MSwapBoost (identOf b user) (identOf b target) [BAtk, BSpa] [TFrom (Full (EMove (mvIx mv)))])
        pure HitOk
      -- psychup.onHit(target, source) (14216): every stage of the target is copied (`source.boosts[i] = target.boosts[i]`), then the user's `focusenergy` goes and the target's
      -- comes over (`addVolatile`: the user is its own source). Dragon Cheer, Laser Focus and G-Max Chi Strike: the first is a doubles-only volatile (never on a foe
      -- in singles), the others are not Gen 9 moves.
      NPsychUpHit -> do
        modify' (modifyMon user (\x -> x {monBoosts = monBoosts t}))
        void (removeVolatileEnd dx user CFocusEnergy)
        -- (`source.addVolatile(volatile)`: the move is the running effect, which makes the Start line `[silent]`, moves.ts 5990-5995)
        when (hasVolatileId CFocusEnergy t) (void (addVolatileSrc dx user CFocusEnergy Nothing (Just mv) moveCause))
        -- data/moves.ts 14242: `this.add('-copyboost', source, target, '[from] move: Psych Up')`, after the crit volatiles
        emit (MCopyBoost (identOf b user) (identOf b target) [TFrom (Full (EMove (mvIx mv)))])
        pure HitOk
      -- quash.onHit(target) (14459): `if (this.activePerHalf === 1) return false`: fails in singles (the hit steps, accuracy included, ran before)
      NQuashHit -> pure HitFail
      -- spite.onHit(target) (17646): `move = target.lastMove; if (!move || move.isZ) return false` (no Z or Max move exists); `ppDeducted = target.deductPP(move.id, 4)`: no slot
      -- for the move (Struggle) or no PP left is 0 (false), and the slot is marked used before that test (pokemon.ts 913); the PP stops at 0
      NSpiteHit
        | monLastMove t < 0 -> pure HitFail
        | otherwise -> case SV.findIndex (\ms -> msMove ms == monLastMove t) (monMoves t) of
            Nothing -> pure HitFail
            Just i -> do
              let slot = monMoves t SV.! i
              modify' (modifyMon target (\x -> x {monMoves = SV.imap (\j ms -> if j == i then ms {msUsed = True, msPP = max 0 (msPP ms - 4)} else ms) (monMoves x)}))
              -- (data/moves.ts 17662: `-activate`, the target, `move: Spite`, the move's name and the PP taken, `ppDeducted`)
              when (msPP slot /= 0) (emitB (\bF -> MActivate (Just (identOf bF target)) [moveFull dx "spite", moveBareIx dx (monLastMove t), Literal (LNum (min 4 (msPP slot)))] []))
              pure (if msPP slot == 0 then HitFail else HitOk)
      -- swallow.onHit(pokemon) (18580): `layers = pokemon.volatiles['stockpile']?.layers || 1`, `success = !!this.heal(this.modify(pokemon.maxhp, [0.25, 0.5, 1][layers - 1]))`,
      -- `-fail` when it healed nothing, the stockpile removed either way (its onEnd gives back the stages), and `return success || this.NOT_FAIL`
      NSwallowHit -> do
        let layers = maybe 1 esA (effectState t (EffectKey EffVolatile (fromEnum CStockpile)))
            factor = case layers of 1 -> 1024; 2 -> 2048; _ -> 4096
        healed <- battleHeal dx target (Just user) (Just mv) moveCause (modify fmt (monMaxHp t) factor)
        unless healed (emitB (\bF -> MFail (identOf bF target) [Literal LHeal] []))
        void (removeVolatileEnd dx target CStockpile)
        pure (if healed then HitOk else HitNotFail)
      -- topsyturvy.onHit(target) (19662): every stage that is not 0 is negated (accuracy and evasion too); with none the move fails
      NTopsyTurvyHit -> do
        let bs = monBoosts t
            neg = Boosts (negate (bsAtk bs)) (negate (bsDef bs)) (negate (bsSpa bs)) (negate (bsSpd bs)) (negate (bsSpe bs)) (negate (bsAccuracy bs)) (negate (bsEvasion bs))
        if bs == noBoosts then pure HitFail else do
          modify' (modifyMon target (\x -> x {monBoosts = neg}))
          -- data/moves.ts 19680: `this.add('-invertboost', target, '[from] move: Topsy-Turvy')`
          emit (MInvertBoost (identOf b target) [TFrom (Full (EMove (mvIx mv)))])
          pure HitOk
      -- steelroller.onHit() (17900): `this.field.clearTerrain()`
      NSteelRollerHit -> clearTerrain dx >> pure HitOk
      -- slice 10h: the rewrite moves, in 'moveOwnHit10h'
      _ -> moveOwnHit10h dx user target mv n
  _ -> pure HitOk
  where
    -- `const success = !!this.heal(...); if (!success) { this.add('-fail', pokemon, 'heal'); return this.NOT_FAIL; } return success`
    -- (the `-fail` line, the Pokemon the heal was for and `heal`, comes before the stockpile or anything else is touched: 'NSwallowHit' adds it itself)
    healResult act = do
      ok <- act
      unless ok (emitB (\bF -> MFail (identOf bF target) [Literal LHeal] []))
      pure (if ok then HitOk else HitNotFail)
    -- slice 10j: the same, and `target.staleness = 'external'` for a heal that worked on a foe (floralhealing.onHit, healpulse.onHit)
    healStale act = do
      r <- healResult act
      when (r == HitOk && playerOf target /= playerOf user) (modify' (modifyMon target (modTurn (\tn -> tn {mtStaleness = StaleExternal}))))
      pure r

playerOf :: Actor -> Player
playerOf (Actor p _) = p

-- | slice 9b. The @onHit@ of a move's secondary (@singleEvent('Hit', secondary, {}, target, source, move)@ when the secondary's chance passes,
-- battle-actions.ts 1338): its result changes nothing, as no secondary's @onHit@ returns one. Alluring Voice
-- (data/moves.ts 289-295): `if (target?.statsRaisedThisTurn) target.addVolatile('confusion', source, move)`.
moveSecondaryHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
moveSecondaryHit dx user target mv = case moveSpec mv POwn EvSecondaryHit >>= hsBody of
  Just (BNative NAlluringVoiceSecondaryHit) -> do
    raised <- gets (monStatsRaisedThisTurn . (`monOf` target))
    when raised (void (addVolatileSrc dx target CConfusion (Just user) (Just mv) moveCause))
  -- slice 9c. throatchop.secondary.onHit(target): `target.addVolatile('throatchop')`
  Just (BNative NThroatChopSecondaryHit) -> void (addVolatileSrc dx target CThroatChop (Just user) (Just mv) moveCause)
  -- slice 9g. burningjealousy.secondary.onHit(target, source, move) (data/moves.ts 2074): `if (target?.statsRaisedThisTurn) target.trySetStatus('brn', source, move)`
  Just (BNative NBurningJealousySecondaryHit) -> do
    raised <- gets (monStatsRaisedThisTurn . (`monOf` target))
    when raised (void (trySetStatusFxMv dx target Brn (Just user) moveCause (Just mv)))
  -- slice 10g. spiritshackle.secondary.onHit(target, source, move) (data/moves.ts 17636-17640): `if (source.isActive && target.runTrappingImmunity())
  -- target.addVolatile('trapped', source, move, 'trapper')`
  Just (BNative NSpiritShackleSecondaryHit) -> do
    b <- get
    when (monActive (monOf b user) && not (hasTypeId dx (dxTyGhost dx) (monOf b target))) (void (addVolatileLinked dx target CTrapped user (Just mv) CTrapper))
  -- slice 10j. direclaw.secondary.onHit(target, source) (data/moves.ts 3641): `const status = this.sample(['psn', 'par', 'slp']); target.trySetStatus(status, source)`: one
  -- `random(3)` draw, then the status (`trySetStatus` has no move as its effect: the running one is the secondary, which is no Pokemon, so it is the source effect
  -- all the same, pokemon.ts 1713-1716)
  Just (BNative NDireClawSecondaryHit) -> do
    i <- roll 0 3
    void (trySetStatusFx dx target ([Psn, Par, Slp] !! i) (Just user) moveCause)
  -- eeriespell.secondary.onHit(target) (4464): `if (!target.hp) return; let move = target.lastMove; if (!move || move.isZ) return;` then `target.deductPP(move.id, 3)`: the
  -- slot of that move (`getMoveData`), marked used, loses up to 3 PP (nothing when it has none). Struggle has no slot. `-activate` only logs.
  Just (BNative NEerieSpellSecondaryHit) -> do
    b <- get
    let t = monOf b target
        lm = monLastMove t
    when (monHp t > 0 && lm >= 0) $ do
      modify' (modifyMon target (\x -> x {monMoves = SV.map (\ms -> if msMove ms == lm then ms {msUsed = True, msPP = max 0 (msPP ms - 3)} else ms) (monMoves x)}))
      -- (data/moves.ts 4483: `-activate`, the target, `move: Eerie Spell`, the move's name and the PP taken, when any was: `if (!ppDeducted) return`)
      forM_ (SV.find ((== lm) . msMove) (monMoves t)) $ \ms ->
        when (msPP ms > 0) (emitB (\bF -> MActivate (Just (identOf bF target)) [moveFull dx "eeriespell", moveBareIx dx lm, Literal (LNum (min 3 (msPP ms)))] []))
  -- slice 10k. triattack.secondary.onHit(target, source) (data/moves.ts 19852): `const status = this.sample(['brn', 'par', 'frz']); target.trySetStatus(status, source)`: one
  -- `random(3)` draw (after the secondary's chance draw), then the status with the user as source. Showdown passes no effect, so the status runs under the running
  -- effect, the secondary object (no effect type, so no `infiltrates` and no `status` flag).
  -- Safeguard's `onSetStatus` reads `effect.effectType === 'Move' && effect.infiltrates` and `!effect || !source`; the engine gives the move as the cause (the `latent` kind of the
  -- 10z set runs Tri Attack and Dire Claw from an Infiltrator into Safeguard).
  Just (BNative NTriAttackSecondaryHit) -> do
    i <- roll 0 3
    void (trySetStatusFx dx target ([Brn, Par, Frz] !! i) (Just user) moveCause)
  _ -> pure ()
-- | @battle.singleEvent('Eat', item, state, target, source, move)@ of a berry that Bug Bite or Fling feeds to a Pokemon: the berry's own @onEat@, with the
-- state of its former holder (@owner@) and the Pokemon that eats it (@eater@) as the event's target. The move is the source effect. True when the berry
-- has no @onEat@ body (Showdown's @singleEvent@ gives the relay value back).
eatEvent :: MonadEngine m => Dex -> EffectKey -> Actor -> Actor -> Maybe Actor -> MoveData -> Eng m Relay
eatEvent dx key owner eater source mv = case effectOf dx key >>= \cn -> condSpec cn POwn EvEat >>= hsBody of
  Nothing -> pure RNone
  Just body -> singleBodyFx dx EvEat body key (OwnMon owner) eater source (Just mv) moveCause RNone

-- | @item.isBerry@ of the whitelist's items (data/items.ts): the berries that the engine supports. Bug Bite eats only these, and Fling feeds only these
-- to its target.
isBerryItem :: Dex -> Int -> Bool
isBerryItem dx ix = ix /= noItem && maybe False cnIsBerry (effectOf dx (EffectKey EffItem ix))

-- | The type each resist berry halves (data/items.ts: the type of its @onSourceModifyDamage@).
resistBerryType :: T.Text -> Maybe T.Text
resistBerryType n = lookup n
  [ ("shucaberry", "Ground"), ("colburberry", "Dark"), ("tangaberry", "Bug"), ("chopleberry", "Fighting"), ("roseliberry", "Fairy")
  -- slice 10c (the type of each berry's `move.type === T`)
  , ("babiriberry", "Steel"), ("chartiberry", "Rock"), ("cobaberry", "Flying"), ("habanberry", "Dragon"), ("kasibberry", "Ghost"), ("kebiaberry", "Poison")
  , ("occaberry", "Fire"), ("passhoberry", "Water"), ("payapaberry", "Psychic"), ("rindoberry", "Grass"), ("wacanberry", "Electric"), ("yacheberry", "Ice") ]

-- | What Fling does with an item (@item.fling@, data/items.ts and sim/dex-items.ts 146-150), read from the export ('cnFling'): a berry is eaten by the target, an
-- item with an @effect@ (Mental Herb) runs it as the move's @onHit@, an item with a @status@ adds it as a secondary of the move, any other only has its power.
-- An item with no @fling@ cannot be flung. (slice 9j: the table that stood here was copied by hand; a property checks the export against it.)
data FlingKind = FlingBerry | FlingPlain | FlingStatus !StatusId | FlingVolatile !T.Text | FlingEffect
  deriving (Eq, Show)

-- | The kind and the base power of an item's Fling, or 'Nothing' for an item that cannot be flung (`if (!item.fling) return false`). The volatile a @fling@ may add
-- (King's Razor Fang) and an @effect@ other than Mental Herb's have no accepted item; the property @flingData@ checks that.
flingOf :: Dex -> Int -> Maybe (FlingKind, Int)
flingOf dx ix = do
  cn <- effectOf dx (EffectKey EffItem ix)
  fd <- cnFling cn
  let kind
        | cnIsBerry cn = FlingBerry
        | flEffect fd = FlingEffect
        | Just st <- flStatus fd, Just sid <- lookup st [("brn", Brn), ("par", Par), ("psn", Psn), ("tox", Tox), ("frz", Frz), ("slp", Slp)] = FlingStatus sid
        -- slice 10 base: `else if (item.fling.volatileStatus) move.secondaries.push({ volatileStatus: item.fling.volatileStatus })` (data/moves.ts 5772-5773):
        -- King's Rock and Razor Fang's `flinch`
        | Just v <- flVolatile fd = FlingVolatile v
        | otherwise = FlingPlain
  pure (kind, flPower fd)

-- | @fling.onPrepareHit(target, source, move)@ (data/moves.ts 5738-5773), the part of @trySpreadMoveHit@ that follows the move's @onTry@ and is run by
-- 'Engine.Turn.useMoveWith' before the hit steps. @source.ignoringItem(true)@ needs Klutz, Embargo or Magic Room (none is supported). The item's own
-- @TakeItem@ (`singleEvent('TakeItem', item, source.itemState, source, source, move, item)`, which a Paradox holder's Booster Energy or a mask refuses)
-- and its @fling@ data must exist, else the move fails (@false@: 'Nothing'). Then `move.basePower = item.fling.basePower`; a berry sets
-- `move.onHit` (a per-use 'mvFlungItem' and an own-hit effect: 'moveOwnHit'), an item with a @status@ pushes a secondary with that status (no chance:
-- it still draws @random(100)@ and always applies); and `source.addVolatile('fling')`, whose @onUpdate@ takes the item at the next @Update@ (the
-- hit loop's), after the hit.
-- The move in use is returned changed.
flingPrepare :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m (Maybe MoveData)
flingPrepare dx user mv = do
  b <- get
  let ix = monItem (monOf b user)
  okTake <- if ix == noItem then pure True else itemTakeEvent dx user user user ix (Just mv)
  -- `if (source.ignoringItem(true)) return false` (data/moves.ts 5739), first of all (slice 10 base: Klutz, Embargo and Magic Room are readable now)
  let ignoring = ignoringItemFling dx b (monOf b user)
  case [(k, bp) | not ignoring, okTake, ix /= noItem, Just (k, bp) <- [flingOf dx ix]] of
    ((kind, bp) : _) -> do
      -- slice 10c. moves.ts 5750-5752: `if (item.isBerry) { if (source.hasAbility('cudchew')) this.singleEvent('EatItem', source.getAbility(), source.abilityState, source,
      -- source, move, item)`: the thrower's Cud Chew remembers the berry it throws
      when (kind == FlingBerry && hasAbility dx b user (dxAbCudchew dx)) $
        void (singleEventFx dx EvEatItem (EffectKey EffAbility (monAbility (monOf b user))) (OwnMon user) (Just user) (Just mv) moveCause (RText (itemId dx ix)))
      void (addVolatile dx user CFling)
      let rule = mvRule mv
          rule' = case kind of
            FlingBerry -> rule {mrOnHit = [EOwnHit]}
            FlingStatus st -> rule {mrSecondaries = mrSecondaries rule ++ [Secondary 100 [EStatus st] []]}
            -- slice 10 base: a secondary with the item's volatile and no chance (it still draws random(100) and always applies), through the table of volatiles a key adds
            FlingVolatile v -> rule {mrSecondaries = mrSecondaries rule ++ [Secondary 100 (maybe [] (maybeToList . vrEffect) (volatileRowFor "fling" VolSecondary v)) []]}
            -- slice 9j. `else if (item.fling.effect) move.onHit = item.fling.effect` (data/moves.ts 5767-5768): Mental Herb's, the one effect an accepted item has
            FlingEffect -> rule {mrOnHit = [EOwnHit]}
            FlingPlain -> rule
      pure (Just mv {mvPower = bp, mvRule = rule', mvFlungItem = if kind `elem` [FlingBerry, FlingEffect] then ix else -1})
    [] -> pure Nothing

-- | slice 10 base. @item.fling.effect@ (data/moves.ts 5767-5768: `move.onHit = item.fling.effect`) of a flung item, called with the target: dispatched by the item. Mental
-- Herb's cures (items.ts 3910-3926); slice 10e: White Herb's reset of lowered stats.
flingEffect :: MonadEngine m => Dex -> Int -> Actor -> Eng m ()
flingEffect dx ix target = case itemId dx ix of
  "mentalherb" -> mentalHerbCure dx target
  -- slice 10e. whiteherb's fling effect (items.ts 7682-7700): every negative stage of the target goes to 0 (`pokemon.setBoost(boosts)`, only when some is negative)
  -- (`if (activate) { pokemon.setBoost(boosts); this.add('-clearnegativeboost', pokemon, '[silent]') }`, items.ts 7698-7699)
  "whiteherb" -> do
    activate <- gets (\b -> boostsHaveNegative (monBoosts (monOf b target)))
    modify' (modifyMon target (\x -> x {monBoosts = clearNegativeBoosts (monBoosts x)}))
    when activate (gets (\b -> identOf b target) >>= \i -> emit (MClearNegativeBoost i [TSilent]))
  _ -> pure ()

-- | The volatiles Mental Herb cures, for 'NMentalHerbUpdate' and a flung Mental Herb (items.ts 3910-3926: attract, taunt, encore, torment, disable, healblock; the
-- one that is not a supported volatile is left out).
-- slice 10g: Torment joined, in its place of the list. Disable is in its place (items.ts mentalherb order).
mentalHerbCures :: [CondId]
-- (slice 10f: Disable is a supported volatile; slice 10g: Torment, items.ts mentalherb: attract, taunt, encore, torment, disable, healblock)
mentalHerbCures = [CAttract, CTaunt, CEncore, CTorment, CDisable, CHealBlock]

mentalHerbHas :: Mon -> Bool
mentalHerbHas m = any (\cid -> SV.any (\(Volatile i _) -> i == fromEnum cid) (monVolatiles m)) mentalHerbCures

-- | Every one of the six removed, when the Pokemon holds any (items.ts 3910-3926: `pokemon.removeVolatile(secondCondition)` for each, in the list's order, each with its End line; when
-- Attract is the one that was held, `-end ... move: Attract [from] item: Mental Herb` follows the removal of Attract's own).
mentalHerbCure :: MonadEngine m => Dex -> Actor -> Eng m ()
mentalHerbCure dx a = do
  m <- gets (`monOf` a)
  case [c | c <- mentalHerbCures, hasVolatileId c m] of
    (held : _) -> forM_ mentalHerbCures $ \c -> do
      void (removeVolatileEnd dx a c)
      when (held == CAttract && c == CAttract) $ do
        bM <- get
        emit (MEnd (identOf bM a) [effText dx "move: Attract"] [TFrom (effText dx "item: Mental Herb")])
    [] -> pure ()

-- | The entry hazards that Defog, Tidy Up and Rapid Spin remove (`removeAll`, in Showdown's order). G-Max Steelsurge, their
-- last, is not a condition here.
hazards :: [T.Text]
hazards = ["spikes", "toxicspikes", "stealthrock", "stickyweb"]

-- | Defog's @removeTarget@ before @removeAll@: removed from the target's side, never counted as a success.
defogTargetOnly :: [T.Text]
defogTargetOnly = ["reflect", "lightscreen", "auroraveil", "safeguard", "mist"]

-- | @singleEvent('Try', move, null, pokemon, target, move)@ (battle-actions.ts 889, @tryMoveHit@: a move on a side or the field):
-- the move's own @onTry@, whose falsy result fails the move. Aurora Veil needs snow (`this.field.isWeather(['hail',
-- 'snowscape'])`, which reads the effective weather).
-- The same event opens @trySpreadMoveHit@ (656): Teleport's, on the user.
--
-- A move whose @onTry@ returns `false` gets `-fail` and @[still]@ (battle-actions.ts 660-664, 895-899: `if (hitResult === false)`); one that returns `null` after its own message gets
-- neither (Dark Void's, Splash's under Gravity, Rest at full HP or with Insomnia or Vital Spirit), and Aura Wheel's and Hyperspace Fury's attribute the line themselves.
moveTry :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
moveTry dx user target mv = do
  ok <- moveTryBody dx user target mv
  unless ok $ do
    b <- get
    let m = monOf b user
        failUser es ts = emit (MFail (identOf b user) es ts)
        generic = failUser [] [] >> attrLastMove [TStill]
    case moveSpec mv POwn EvTry >>= hsBody of
      -- splash.onTry (data/moves.ts 17692-17697): `cant`, the user, `move: Gravity` and the move; null
      Just (BNative NSplashTry) -> emit (MCant (identOf b user) [moveFull dx "gravity", moveBareIx dx (mvIx mv)] [])
      -- darkvoid.onTry (3358-3376): `-fail`, the user and `move: Dark Void` (then a hint); null
      Just (BNative NDarkVoidTry) -> failUser [moveFull dx "darkvoid"] [] >> emit (MHint "Only a Pokemon whose form is Darkrai can use this move.")
      -- rest.onTry (14971-14987): false for a sleeper or Comatose (the generic `-fail`); null with its own line for the rest
      Just (BNative NRestTry)
        | monStatus m == StatusSlp || hasAbility dx b user (dxAbComatose dx) -> generic
        | monHp m == monMaxHp m -> failUser [Literal LHeal] []
        | hasAbility dx b user (dxAbInsomnia dx) -> failUser [] [TFrom (abilityFull dx "insomnia"), TOf (identOf b user)]
        | otherwise -> failUser [] [TFrom (abilityFull dx "vitalspirit"), TOf (identOf b user)]
      -- aurawheel.onTry (797-806): `attrLastMove('[still]')`, `-fail` with `move: Aura Wheel` (then a hint); null
      Just (BNative NAuraWheelTry) ->
        attrLastMove [TStill] >> failUser [moveFull dx "aurawheel"] [] >> emit (MHint "Only a Pokemon whose form is Morpeko or Morpeko-Hangry can use this move.")
      -- hyperspacefury.onTry (9181-9195): (a hint,) `attrLastMove('[still]')`, `-fail` with `move: Hyperspace Fury` (and `[forme]` for a Hoopa); null
      Just (BNative NHyperspaceFuryTry) ->
        emit (MHint "Only a Pokemon whose form is Hoopa Unbound can use this move.") >> attrLastMove [TStill] >> failUser [moveFull dx "hyperspacefury"] [TForme | spId (speciesData dx (monSpecies m)) == "hoopa"]
      -- fakeout.onTry (5102-5107), firstimpression.onTry (5488-5493): `hint` and false, so the generic failure follows
      Just (BNative NFirstImpressionTry) ->
        emit (MHint (if mvId mv == "fakeout" then "Fake Out only works on your first turn out." else "First Impression only works on your first turn out.")) >> generic
      _ -> generic
  pure ok

moveTryBody :: Monad m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
moveTryBody dx user target mv = case moveSpec mv POwn EvTry >>= hsBody of
  -- teleport.onTry(source): `return !!this.canSwitch(source.side)`
  Just (BNative NTeleportTry) -> gets (\b -> canSwitch b (playerOf user) > 0)
  Just (BNative NAuroraVeilTry) -> gets (maybe False (`elem` knownIds [dxFcHail dx, dxFcSnowscape dx]) . effectiveWeather dx)
  -- slice 7d. suckerpunch.onTry, thunderclap.onTry (data/moves.ts 18412, 19513): `const action = this.queue.willMove(target);
  -- const move = action?.choice === 'move' ? action.move : null; if (!move || (move.category === 'Status' && move.id !== 'mefirst')
  -- || target.volatiles['mustrecharge']) return false`. The queued action's move is the base move of the slot chosen (resolveAction's
  -- getActiveMove, battle-queue.ts 261), Struggle included; a Tera action is a separate action, so the move action still counts.
  -- A fainted target has no move action ('willMove'). Me First is Past, so every status move fails it.
  -- (A target with `mustrecharge` fails it too: the recharge lock is slot -2 below.)
  -- Encore's onOverrideAction swaps the move at runMove, not in the queue, so the queued move stays the chosen one. In singles this never
  -- shows (slice 7f): the only Encore that could land on a target before its queued move is the puncher's own, and a punch (priority 1)
  -- always moves before it.
  Just (BNative NSuckerPunchTry) -> gets (\b -> case willMove b target of
    -- the move of the slot ('Engine.Queue.moveInSlot', which this module cannot import); Struggle is slot -1
    -- (slice 9 base: slot -2 is the lock `recharge`, whose target has `mustrecharge`: the Sucker Punch fails, as `target.volatiles['mustrecharge']`
    -- says)
    Just ac | acArg ac == -1 -> not (mvStatus (dxStruggle dx))
            | Just ms <- monMoves (monOf b target) SV.!? acArg ac -> not (mvStatus (moveData dx (msMove ms)))
    _ -> False)
  -- slice 10i. aurawheel.onTry(source) (data/moves.ts 784-791): `source.species.baseSpecies === 'Morpeko'` goes on; any other user fails (`-fail`, null)
  Just (BNative NAuraWheelTry) -> gets (\b -> spBaseSpecies (speciesData dx (monSpecies (monOf b user))) == "Morpeko")
  -- poltergeist.onTry(source, target): `return !!target.item`
  Just (BNative NPoltergeistTry) -> gets (\b -> monItem (monOf b target) /= noItem)
  -- slice 10c. belch.onTry(source) (data/moves.ts 1209-1211): `return source.ateBerry`; stuffcheeks.onTry(source) (18271-18273): `return source.getItem().isBerry`
  -- (the item as it is held, whether or not it is ignored)
  Just (BNative NBelchTry) -> gets (\b -> monAteBerry (monOf b user))
  Just (BNative NStuffCheeksTry) -> gets (\b -> isBerryItem dx (monItem (monOf b user)))
  -- slice 10k. metalburst.onTry(source) (data/moves.ts 11678): `const lastDamagedBy = source.getLastDamagedBy(true); if (!lastDamagedBy?.thisTurn) return false`
  Just (BNative NMetalBurstTry) -> gets (\b -> maybe False atThisTurn (lastDamagedBy (monOf b user)))
  -- ragepowder.onTry(source) (14611): `return this.activePerHalf > 1`: never in singles, so the move always fails (before its volatile is added)
  Just (BNative NRagePowderTry) -> pure False
  -- spitup.onTry(source) (17669), swallow.onTry(source, target, move) (18580: `if (move.sourceEffect === 'snatch') return`, a Past move's): `return !!source.volatiles['stockpile']`
  Just (BNative NSpitUpTry) -> gets (\b -> hasVolatileId CStockpile (monOf b user))
  -- steelroller.onTry() (17900): `return !this.field.isTerrain('')`: a terrain must be up ('isTerrain' with an empty id is true when there is none)
  Just (BNative NSteelRollerTry) -> gets (isJust . effectiveTerrain)
  -- slice 10z. round.onTry(source, target, move) (data/moves.ts 15518-15526): `for (const action of this.queue.list) { if (!action.pokemon || !action.move || action.maxMove || action.zmove)
  -- continue; if (action.move.id === 'round') { this.queue.prioritizeAction(action, move); return } }`: the first queued move action of Round (the foe's, in singles; the move of
  -- the slot it was chosen from, as `resolveAction` made it) leaves the list and goes to its head with `order = 3` (battle-queue.ts 282-290) and the active move, Round, as its
  -- source effect. The Round in use is no longer in the list. A hit-less return: the move goes on.
  Just (BNative NRoundTry) -> do
    b <- get
    let roundIx = dxMvRound dx
        moveIxOf ac = case acActor ac of
          Just a | acKind ac == KMove ->
            let sl = acArg ac
             in if sl >= 0 then msMove <$> (monMoves (monOf b a) SV.!? sl) else if sl <= -3 then Just (negate (sl + 3)) else Nothing
          _ -> Nothing
    case SV.findIndex (\ac -> moveIxOf ac == Just roundIx) (bQueue b) of
      Just i -> modify' (\bb -> bb {bQueue = SV.cons ((bQueue b) SV.! i) {acOrder = 3, acSource = mvIx mv} (SV.take i (bQueue b) SV.++ SV.drop (i + 1) (bQueue b))})
      Nothing -> pure ()
    pure True
  -- splash.onTry(source, target, move) (17692): `if (this.field.getPseudoWeather('Gravity')) { add('cant', ...); return null }`
  Just (BNative NSplashTry) -> gets (\b -> not (SV.any (\(CondEntry i _) -> i `elem` knownIds [dxFcGravity dx]) (fPseudo (bField b))))
  -- slice 9a. hyperspacefury.onTry(source) (data/moves.ts 9172-9186): `source.species.name === 'Hoopa-Unbound'` returns (the move goes on);
  -- every other user fails it with `-fail` (Hoopa, with `[forme]`) and null: a falsy result that is not NOT_FAIL, so no `moveThisTurnResult`
  -- null (the move result is false, as for Poltergeist)
  Just (BNative NHyperspaceFuryTry) -> gets (\b -> monSpecies (monOf b user) == dxSpHoopaunbound dx)
  -- slice 9b. rest.onTry(source) (data/moves.ts 14971-14987): `source.status === 'slp' || source.hasAbility('comatose')` fails (false); at full HP it fails
  -- (null); with Insomnia or Vital Spirit it fails (null). A false and a null both end the move with no result of its own ('trySpreadMoveHit' 664).
  -- Heal Block's own handlers disable and stop a `heal` move (it is the move's `onTry` that these checks are); Rest under it is never offered.
  Just (BNative NRestTry) -> gets (\b ->
    let m = monOf b user
     in not (monStatus m == StatusSlp || hasAbility dx b user (dxAbComatose dx)) && monHp m /= monMaxHp m
          && not (hasAbility dx b user (dxAbInsomnia dx)) && not (hasAbility dx b user (dxAbVitalspirit dx)))
  -- sleeptalk.onTry(source) (16880-16882): `return source.status === 'slp' || source.hasAbility('comatose')`
  Just (BNative NSleepTalkTry) -> gets (\b -> monStatus (monOf b user) == StatusSlp || hasAbility dx b user (dxAbComatose dx))
  -- slice 9c. magnetrise.onTry(source, target, move) (data/moves.ts 10870-10878): `if (target.volatiles['smackdown'] || target.volatiles['ingrain']) return false`
  -- The target of a move on the user is the user.
  -- (slice 10f: Ingrain exists, so the first clause is whole. The Gravity clause (`this.field.getPseudoWeather('Gravity')`, `cant`, null) is unreachable: a Pokemon
  -- under Gravity is stopped by its BeforeMove (`flags['gravity']`) or its ModifyMove (a called move) first, and the key `Gravity` is not even the pseudo-weather's id.)
  Just (BNative NMagnetRiseTry) -> gets (\b -> not (hasVolatileId CSmackDown (monOf b target)) && not (hasVolatileId CIngrain (monOf b target)))
  -- slice 10f. followme.onTry(source) (data/moves.ts 6050-6052): `return this.activePerHalf > 1`: false in singles, so the move fails (`-fail`) and its volatile is never added
  Just (BNative NFollowMeTry) -> pure False
  -- stockpile.onTry(source) (17968-17970): `if (source.volatiles['stockpile'] && source.volatiles['stockpile'].layers >= 3) return false`
  Just (BNative NStockpileTry) -> gets (\b -> maybe True ((< 3) . esA) (effectState (monOf b user) (EffectKey EffVolatile (fromEnum CStockpile))))
  -- slice 9f. counter.onTry, mirrorcoat.onTry (2990, 11993): `if (!source.volatiles['counter']) return false; if (source.volatiles['counter'].slot === null)
  -- return false`: the user needs the volatile and a hit it recorded (its slot, 'esB', is -1 while null)
  Just (BNative NCounterTry) -> gets (\b -> case effectState (monOf b user) (counterKey mv) of
    Just st -> esB st /= -1
    Nothing -> False)
  -- slice 9g. clangoroussoul.onTry(source) (2501): `if (source.hp <= (source.maxhp * 33 / 100) || source.maxhp === 1) return false`
  Just (BNative NClangorousTry) -> gets (\b -> let m = monOf b user in not (100 * monHp m <= 33 * monMaxHp m || monMaxHp m == 1))
  -- slice 9g. firstimpression.onTry(source) (data/moves.ts 5479): `if (source.activeMoveActions > 1) return false` (a hint is logged)
  Just (BNative NFirstImpressionTry) -> gets (\b -> monActiveMoveActions (monOf b user) <= 1)
  -- slice 10j. darkvoid.onTry(source, target, move) (data/moves.ts 3358): `source.species.baseSpecies === 'Darkrai' || move.hasBounced` goes on; every other user fails it
  -- (`-fail` and null: no move result of its own, as for Hyperspace Fury)
  Just (BNative NDarkVoidTry) -> gets (\b -> spBaseSpecies (speciesData dx (monSpecies (monOf b user))) == "Darkrai" || mvHasBounced mv)
  -- comeuppance.onTry(source) (2684): `const lastDamagedBy = source.getLastDamagedBy(true); if (!lastDamagedBy?.thisTurn) return false`
  Just (BNative NComeuppanceTry) -> gets (\b -> maybe False atThisTurn (lastDamagedBy (monOf b user)))
  -- filletaway.onTry(source) (5280): `if (source.hp <= source.maxhp / 2 || source.maxhp === 1) return false`
  Just (BNative NFilletAwayTry) -> gets (\b -> let m = monOf b user in not (2 * monHp m <= monMaxHp m || monMaxHp m == 1))
  -- slice 9g. upperhand.onTry(source, target) (20194): `const action = this.queue.willMove(target); const move = action?.choice === 'move' ? action.move : null;
  -- if (!move || move.priority <= 0.1 || move.category === 'Status') return false`. `action.move.priority` is the priority 'getActionSpeed' wrote into the
  -- queued move (battle.ts 2702: after ModifyPriority, without the fractional part), the action's own 'acPriority' here; an integer priority is above
  -- 0.1 exactly when it is at least 1, and a fractional part below 1 cannot reach it. The move is the one of the queued slot (Struggle is slot -1,
  -- typeless Physical with priority 0; slot -2, the lock `recharge`, has no move). A fainted target has no queued action (`willMove`).
  Just (BNative NUpperHandTry) -> gets (\b -> case willMove b target of
    Just ac | acPriority ac >= priorityScale -> case () of
      _ | acArg ac == -1 -> not (mvStatus (dxStruggle dx))
        | Just ms <- monMoves (monOf b target) SV.!? acArg ac -> not (mvStatus (moveData dx (msMove ms)))
      _ -> False
    _ -> False)
  -- slice 10g. noretreat.onTry(source, target, move) (data/moves.ts 12806-12808): `if (source.volatiles['noretreat']) return false`
  Just (BNative NNoRetreatTry) -> gets (\b -> not (hasVolatileId CNoRetreat (monOf b user)))
  -- quickguard.onTry, wideguard.onTry (14494, 20815): `return !!this.queue.willAct()`: the user moves before someone else (a move or a switch is still queued)
  Just (BNative NSideGuardTry) -> gets (isJust . willAct)
  -- slice 10h. lastresort.onTry(source) (data/moves.ts 10073-10086): `source.moveSlots.length < 2` fails; every move slot but Last Resort's own must have `used`; the user
  -- must have Last Resort (a called Last Resort fails). `used` is set by `deductPP` (before its PP test) and reset at switch-in ('msUsed').
  Just (BNative NLastResortTry) -> gets (\b ->
    let slots = SV.toList (monMoves (monOf b user))
        isLR ms = isMove (moveData dx (msMove ms)) (dxMvLastresort dx)
     in length slots >= 2 && any isLR slots && all (\ms -> isLR ms || msUsed ms) slots)
  _ -> pure True

-- | @singleEvent('TryMove', move, null, pokemon, target, move)@ then @runEvent('TryMove', pokemon, target, move)@ (battle-actions.ts 539-546, in
-- @useMoveInner@, after the Pressure PP): the move's own @onTryMove@ and then the other effects' (no supported effect listens). The result
-- is the relay value: 'RNone' (Showdown's @true@, the move goes on) or a falsy one, which ends the use and is its result: 'RNull' for the
-- charge turn (`return null`), so the use writes @moveThisTurnResult = null@.
--
-- The charge moves (data/moves.ts 11749 meteorbeam, 17228 solarbeam, 17264 solarblade, 13312 phantomforce): the second turn
-- finds its own volatile (`attacker.removeVolatile(move.id)`, which ends the first turn's charge) and goes on to hit; the first turn announces
-- `-prepare` (log), Meteor Beam raises Special Attack by one (`this.boost({spa: 1}, attacker, attacker, move)`), Solar Beam and Solar Blade
-- under sun or desolate land go on to hit at once (`attrLastMove`, `addMove('-anim')`: logs, and no @ChargeMove@ event, so no Power Herb),
-- and `runEvent('ChargeMove', attacker, defender, move)` lets Power Herb skip the charge by returning false (the move then hits the same turn);
-- else `attacker.addVolatile('twoturnmove', defender)` and `return null`. No @-prepare@ log is kept (the engine has no log).
moveTryMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Relay
moveTryMove dx user target mv = do
  own <- case moveSpec mv POwn EvTryMove >>= hsBody of
    Just (BNative n) | n `elem` [NSolarTryMove, NMeteorBeamTryMove, NPhantomForceTryMove, NElectroShotTryMove] -> chargeTurn n
    -- slice 10f. echoedvoice.onTryMove (data/moves.ts 4430-4432): `this.field.addPseudoWeather('echoedvoice')` with no source and no effect, which returns nothing: the
    -- move goes on. The pseudo-weather starts (multiplier 1) or restarts (once a turn the multiplier grows) before the damage is worked out.
    -- Showdown's `runEvent('PseudoWeatherChange', source, source, status)` has a null source here, so no Pokemon's handler hears it; 'addPseudoWeather' takes the user, whom
    -- Room Service's `onAnyPseudoWeatherChange` would hear, but it reads `pseudoWeather.id === 'trickroom'` only (items.ts 5214-5220) and this one is Echoed Voice's: unreachable.
    Just (BNative NEchoedVoiceTryMove) -> do
      forM_ (knownIds [dxFcEchoedvoice dx]) (\ci -> void (addPseudoWeather dx ci user))
      pure RNone
    -- slice 10h. doubleshock.onTryMove(pokemon) (data/moves.ts 3955-3960): `if (pokemon.hasType('Electric')) return;` else `-fail` and null
    -- slice 10z: burnup.onTryMove (data/moves.ts 2105-2110) is the same with Fire
    -- (`-fail`, `this.attrLastMove('[still]')`, `return null`)
    Just (BNative NDoubleShockTryMove) -> do
      ok <- gets (\b -> hasTypeNamed dx (if isMove mv (dxMvBurnup dx) then "Fire" else "Electric") (monOf b user))
      -- (`-fail`, the user and `move: Burn Up` / `move: Double Shock`, then `attrLastMove('[still]')`)
      if ok then pure RNone else emitB (\bF -> MFail (identOf bF user) [moveFull dx (if isMove mv (dxMvBurnup dx) then "burnup" else "doubleshock")] []) >> attrLastMove [TStill] >> pure RNull
    _ -> pure RNone
  -- `if (tryMoveResult) tryMoveResult = this.battle.runEvent('TryMove', pokemon, target, move)`
  -- (slice 10a: the target of a move on the user, a side or the field is the user, as `getRandomTarget` gives it (battle.ts 2516-2517): Armor Tail's and Dazzling's
  -- `source` is that target)
  let eventTarget = if mrTarget (mvRule mv) `elem` [TargetSelf, TargetAllySide, TargetAllyTeam, TargetAll] then user else target
  if relayTruthy own then runEvent dx EvTryMove user (Just eventTarget) (Just mv) RNone else pure own
  where
    chargeTurn n = do
      -- `if (attacker.removeVolatile(move.id)) return`
      charged <- maybe (pure False) (removeVolatileEnd dx user) (condByName (mvId mv))
      if charged then pure RNone else do
        -- (slice 10f: electroshot.onTryMove, data/moves.ts 4640-4663: the same Special Attack boost, then rain or primordial sea (`attacker.effectiveWeather()`)
        -- goes on to hit at once, with no ChargeMove event: `attrLastMove`, `addMove('-anim')`, `return`)
        -- slice 10z. dive.onTryMove (data/moves.ts 3764-3768): `if (attacker.hasAbility('gulpmissile') && attacker.species.name === 'Cramorant' && !attacker.transformed) {
        -- const forme = attacker.hp <= attacker.maxhp / 2 ? 'cramorantgorging' : 'cramorantgulping'; attacker.formeChange(forme, move) }` (not permanent), after the
        -- second-turn test and before the `-prepare` and the ChargeMove event
        when (isMove mv (dxMvDive dx)) $ do
          bD <- get
          let mD = monOf bD user
          when (hasAbility dx bD user (dxAbGulpmissile dx) && monSpecies mD == dxSpCramorant dx && not (monTransformed mD)) $
            forM_ (M.lookup (if monHp mD * 2 <= monMaxHp mD then "cramorantgorging" else "cramorantgulping") (dxSpeciesIx dx)) (\ns -> formeChange dx user ns moveCause False)
        -- `this.add('-prepare', attacker, move.name)`, then (Meteor Beam, Electro Shot) `this.boost({ spa: 1 }, attacker, attacker, move)`
        emitB (\bP -> MPrepare (identOf bP user) [moveBareIx dx (mvIx mv)] [])
        when (n == NMeteorBeamTryMove || n == NElectroShotTryMove) (void (boostMon dx (Just user) (Just mv) moveCause user [(BSpa, 1)]))
        b <- get
        if (n == NSolarTryMove && weatherIs dx b user [dxFcSunnyday dx, dxFcDesolateland dx]) || (n == NElectroShotTryMove && weatherIs dx b user [dxFcRaindance dx, dxFcPrimordialsea dx])
          then do
            -- data/moves.ts 17239-17245 (4650-4655, 17275-17281): `this.attrLastMove('[still]'); this.addMove('-anim', attacker, move.name, defender); return`
            attrLastMove [TStill]
            emit (MAnim (identOf b user) (mvIx mv) (TgtIdent (identOf b target)) [])
            pure RNone
          else do
            go <- relayTruthy <$> runEvent dx EvChargeMove user (Just target) (Just mv) RNone
            if not go then pure RNone else do
              void (addVolatileSrc dx user CTwoTurnMove (Just target) (Just mv) moveCause)
              pure RNull

-- | @singleEvent('PrepareHit', move, {}, targets[0], pokemon, move)@ (battle-actions.ts 657) of a move on the user, whose handler can
-- fail the move: the result is its truthiness. Protect, Spiky Shield, Baneful Bunker and Endure: `!!this.queue.willAct() &&
-- this.runEvent('StallMove', pokemon)`. Nothing queued after the running action means the user moves last and the move fails with no
-- draw; otherwise the @stall@ volatile (if the user has one) draws `randomChance(1, counter)`.
--
-- A falsy result is `false` for every handler here (Protect's `!!this.queue.willAct() && ...`, Destiny Bond's `!removeVolatile`, Ally Switch's `addVolatile`): `-fail` and
-- @[still]@ (battle-actions.ts 660-664).
movePrepareHit :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m Bool
movePrepareHit dx user mv = do
  ok <- movePrepareHitBody dx user mv
  unless ok (emitB (\b -> MFail (identOf b user) [] []) >> attrLastMove [TStill])
  pure ok

movePrepareHitBody :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m Bool
movePrepareHitBody dx user mv = case moveSpec mv POwn EvPrepareHit >>= hsBody of
  Just (BNative NStallPrepareHit) -> do
    b <- get
    case willAct b of
      Nothing -> pure False
      Just _ -> relayTruthy <$> runEvent dx EvStallMove user Nothing Nothing RNone
  -- slice 9c. destinybond.onPrepareHit(pokemon) (data/moves.ts 3495-3497): `return !pokemon.removeVolatile('destinybond')`: a user that has the volatile
  -- loses it, and the move fails (a falsy PrepareHit result, no draw)
  Just (BNative NDestinyBondPrepareHit) -> not <$> removeVolatileEnd dx user CDestinyBond
  -- slice 10f. allyswitch.onPrepareHit(pokemon) (data/moves.ts 316-318): `return pokemon.addVolatile('allyswitch')`: a use the turn after another (the volatile lasts 2) goes
  -- through the volatile's onRestart, which draws `randomChance(1, counter)` and fails the move when it loses
  Just (BNative NAllySwitchPrepareHit) -> addVolatile dx user CAllySwitch
  _ -> pure True

-- | The moves' own @onPrepareHit@ that edit the move line (battle-actions.ts 657, `singleEvent('PrepareHit', move, {}, targets[0], pokemon, move)`): Tera Blast of a
-- Terastallized user (`[anim] Tera Blast <tera type>`), Ivy Cudgel of a type other than Grass and Shell Side Arm (the category it settled on; in singles the target is never
-- an ally) animate as the move they are made to look like (data/moves.ts 19226-19230, 9773-9777, 16227-16231).
movePrepareHitAnim :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
movePrepareHitAnim dx user mv
  | isMove mv (dxMvTerablast dx) = do
      m <- gets (`monOf` user)
      when (monTerastallized m) (attrLastMove [TAnim (AnimTeraBlast (monTeraType m))])
  | isMove mv (dxMvIvycudgel dx) = when (mvType mv /= dxTyGrass dx) (attrLastMove [TAnim (AnimIvyCudgel (mvType mv))])
  | isMove mv (dxMvShellsidearm dx) = attrLastMove [TAnim (AnimShellSideArm (mvPhysical mv))]
  | otherwise = pure ()

-- | The @priorityChargeMove@ action (battle.ts 2793-2798): `action.move.priorityChargeCallback.call(this, action.pokemon)`, a direct
-- call. Chilly Reception: `source.addVolatile('chillyreception')`.
movePriorityCharge :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
movePriorityCharge dx user mv = case moveSpec mv POwn EvPriorityChargeCallback >>= hsBody of
  Just (BNative NChillyReceptionCharge) -> void (addVolatile dx user CChillyReception)
  -- slice 10f. focuspunch.priorityChargeCallback (data/moves.ts 5968-5970), beakblast's (1127-1129): `pokemon.addVolatile('focuspunch')` / `('beakblast')`
  Just (BNative NFocusPunchPriorityCharge) -> void (addVolatile dx user CFocusPunch)
  Just (BNative NBeakBlastPriorityCharge) -> void (addVolatile dx user CBeakBlast)
  _ -> pure ()

-- | slice 10f. A move's @beforeMoveCallback@ (battle-actions.ts 328-334), called by @runMove@ after @BeforeMove@ and before the PP is paid: a true result stops the move
-- (`clearActiveMove(true)`, `moveThisTurnResult = false`). Focus Punch's (data/moves.ts 5971-5976): `if (pokemon.volatiles['focuspunch']?.lostFocus)` it logs `cant` and
-- returns true. The volatile's state is 'esA' = 1 once a hit has landed ('NFocusPunchHit').
moveBeforeMoveCallback :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m Bool
moveBeforeMoveCallback dx user mv = case moveSpec mv POwn EvBeforeMoveCallback >>= hsBody of
  Just (BNative NFocusPunchBeforeMove) -> do
    lost <- gets (\b -> maybe False ((== 1) . esA) (effectState (monOf b user) (EffectKey EffVolatile (fromEnum CFocusPunch))))
    -- (data/moves.ts 6023: `this.add('cant', pokemon, 'Focus Punch', 'Focus Punch')`)
    when lost (emitB (\b -> MCant (identOf b user) [moveBare dx "focuspunch", moveBare dx "focuspunch"] []))
    pure lost
  _ -> pure False

-- | slice 9f. The @beforeTurnMove@ action (battle.ts 2784-2791): `action.move.beforeTurnCallback.call(this, action.pokemon, target)`, a direct call.
-- Counter, Mirror Coat: `pokemon.addVolatile('counter')` (or 'mirrorcoat'): the volatile (duration 1) records the next hit.
-- `onRedirectTarget` of the volatile is never run: `priorityEvent('RedirectTarget')` needs `activePerHalf > 1` (pokemon.ts 850).
-- Sleep Talk can call Counter or Mirror Coat (no `nosleeptalk` flag); this action does not run then, so the volatile is missing and `onTry` fails (slice 9j set).
moveBeforeTurn :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
moveBeforeTurn dx user mv = case moveSpec mv POwn EvBeforeTurnCallback >>= hsBody of
  Just (BNative NCounterBeforeTurn) -> void (addVolatile dx user (if isMove mv (dxMvMirrorcoat dx) then CMirrorCoat else CCounter))
  _ -> pure ()

-- | @battle.canSwitch(side)@ (battle.ts 1580): the number of 'switchCandidates'.
canSwitch :: Battle -> Player -> Int
canSwitch b p
  | sLeft s == 0 = 0
  | otherwise = U.ifoldl' (\n i o -> if i > 0 && switchCandidate b p o then n + 1 else n) 0 (sSlots s)
  where s = sideOf p b

-- | `for (const active of this.getAllActive()) if (active.switchFlag === true)`: an unfainted active Pokemon with the flag of a faint or an
-- item (not a pivot's move id). Eject Button and Eject Pack's @onUseItem@ test it.
switchForcedAny :: Battle -> Bool
switchForcedAny b = or [monSwitchFlag a == SwitchForced | p <- [P1, P2], sHasActive (sideOf p b), let a = monOf b (activeActor p b), not (monFainted a)]

-- | @possibleSwitches(side)@ (battle.ts 1589-1602): the origs of the unfainted Pokemon in the back slots that are not already
-- queued to switch in, in slot order (the order @getRandomSwitchable@'s @sample@ indexes).
switchCandidates :: Battle -> Player -> [Int]
switchCandidates b p
  | sLeft s == 0 = []
  | otherwise =
      [ o
      | i <- [1 .. U.length (sSlots s) - 1]
      , Just o <- [sSlots s U.!? i]
      , switchCandidate b p o
      ]
  where
    s = sideOf p b

-- | One back-slot Pokemon (by orig) of 'switchCandidates': not fainted and not already queued to switch in (a queued 'KSwitch' or 'KInstaSwitch' of the side with this orig).
switchCandidate :: Battle -> Player -> Int -> Bool
switchCandidate b p o =
  not (monFainted (monOf b (Actor p o)))
    && not (SV.any queuedTo (bQueue b))
  where
    queuedTo a = acArg a == o && (acKind a == KSwitch || acKind a == KInstaSwitch) && fmap (\(Actor q _) -> q) (acActor a) == Just p

-- | @singleEvent('TryImmunity', move, {}, target, pokemon, move)@ (battle-actions.ts 739, @hitStepTryImmunity@, after the powder
-- check): the move's own @onTryImmunity@, whose falsy result makes the target immune. Trick and Switcheroo: `!target.hasAbility('stickyhold')`.
-- @hasAbility@ needs the ability not to be ignored (Mold Breaker's Trick breaks Sticky Hold here as in Showdown).
moveTryImmunity :: Monad m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
moveTryImmunity dx user target mv = case moveSpec mv POwn EvTryImmunity >>= hsBody of
  Just (BNative NTrickTryImmunity) ->
    gets (\b -> not (hasAbility dx b target (dxAbStickyhold dx)))
  -- slice 9b. attract.onTryImmunity(target, source) (data/moves.ts 753-755): `(target.gender === 'M' && source.gender === 'F') || (target.gender === 'F'
  -- && source.gender === 'M')`; the target is immune otherwise (the event's source is the user)
  Just (BNative NAttractTryImmunity) -> gets (\b ->
    let g1 = monGender (monOf b target)
        g2 = monGender (monOf b user)
     in (g1 == GenderM && g2 == GenderF) || (g1 == GenderF && g2 == GenderM))
  -- slice 9c. leechseed.onTryImmunity(target) (data/moves.ts 10232-10234): `return !target.hasType('Grass')`
  Just (BNative NLeechSeedTryImmunity) -> gets (\b -> not (hasTypeId dx (dxTyGrass dx) (monOf b target)))
  -- worryseed.onTryImmunity(target) (21064-21069): `target.ability === 'truant' || target.ability === 'insomnia'` returns false. It reads the raw ability (not
  -- `hasAbility`: a gas or an inactive Pokemon changes nothing), so it compares ids here
  Just (BNative NWorrySeedTryImmunity) -> gets (\b -> abilityId dx (monAbility (monOf b target)) `notElem` ["truant", "insomnia"])
  -- slice 9f. endeavor.onTryImmunity(target, pokemon) (4790): `return pokemon.hp < target.hp`
  Just (BNative NEndeavorTryImmunity) -> gets (\b -> monHp (monOf b user) < monHp (monOf b target))
  -- slice 10g. meanlook.onTryImmunity(target) (data/moves.ts 11509-11511): `return target.runTrappingImmunity()` (pokemon.ts 2291-2297): gen >= 6, a Ghost type cannot be trapped
  Just (BNative NMeanLookTryImmunity) -> gets (\b -> not (hasTypeId dx (dxTyGhost dx) (monOf b target)))
  -- slice 10j. dreameater.onTryImmunity(target) (data/moves.ts 4256): `return target.status === 'slp' || target.hasAbility('comatose')`
  -- (Comatose is accepted: the clause reads `hasAbility`, as Hex does.)
  Just (BNative NDreamEaterTryImmunity) -> gets (\b -> monStatus (monOf b target) == StatusSlp || hasAbility dx b target (dxAbComatose dx))
  _ -> pure True

-- | @singleEvent('TryHit', moveData, {}, target, pokemon, move)@ (battle-actions.ts 1102), the move's own @onTryHit@, at the start of
-- each @spreadMoveHit@. Brick Break, Psychic Fangs and Raging Bull shatter the target's screens here, before the damage is
-- worked out, and so before the hit steps that follow (`will shatter screens through sub, before you hit`). The others (Low Kick's
-- Dynamax check) change nothing here.
-- The comment says "through sub": this event runs before the Substitute's @TryPrimaryHit@ (slice 7b), so the screens go even when the
-- hit lands on a Substitute.
moveTryHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
moveTryHit dx user target mv = do
  void (singleMoveEvent dx EvTryHit target (Just user) mv)
  case moveSpec mv POwn EvTryHit >>= hsBody of
    Just (BNative NScreenBreakTryHit) ->
      forM_ ["reflect", "lightscreen", "auroraveil"] (void . removeNamedSide dx (playerOf target))
    -- slice 10g. uproar.onTryHit(target) (data/moves.ts 20233-20243): for each slot, the target's side's Pokemon (`activeTeam`: the target) and then the foe side's (the user)
    -- is cured when it sleeps (`cureStatus`: needs HP)
    Just (BNative NUproarTryHit) ->
      forM_ [target, user] (\a -> do
        slept <- gets (\bb -> monStatus (monOf bb a) == StatusSlp)
        when slept (void (cureStatus dx a)))
    -- poltergeist.onTryHit(target, source, move) (data/moves.ts 13612-13614): `-activate`, the target, `move: Poltergeist`, the target's item (its bare name)
    Just (BNative NPoltergeistTryHit) ->
      emitB (\bF -> MActivate (Just (identOf bF target)) [moveFull dx "poltergeist", effNamed dx (itemName dx (monItem (monOf bF target)))] [])
    _ -> pure ()

-- | The HP of the target's Substitute (the state's 'esA'), if it has one: @target.volatiles['substitute'].hp@.
monSubstituteHp :: Mon -> Maybe Int
monSubstituteHp m = esA <$> effectState m (EffectKey EffVolatile (fromEnum CSubstitute))

-- | @singleEvent('TryHit', moveData, {}, target, pokemon, move)@ (battle-actions.ts 1102) of a status move's hit: the move's own
-- @onTryHit@, whose falsy result ends the move (`return [[false], targets]`). Substitute's (data/moves.ts 18321-18330): a user with a
-- Substitute already, or with `hp <= maxhp / 4` (exact: `4 * hp <= maxhp`), or a maximum of 1 (Shedinja), fails (NOT_FAIL, and `-fail`).
--
-- A move whose @onTryHit@ returns `false` gets `-fail` and @[still]@ (battle-actions.ts 1107-1112); NOT_FAIL (Substitute, Shed Tail) and `null` (Clangorous Soul's failed boost,
-- Gastro Acid against an Ability Shield) get neither; Healing Wish and Lunar Dance attribute the line themselves and return NOT_FAIL.
moveStatusTryHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (Bool, MoveData)
moveStatusTryHit dx user target mv = do
  r@(ok, _) <- moveStatusTryHitBody dx user target mv
  unless ok $ do
    b <- get
    let m = monOf b user
        failUser es ts = emit (MFail (identOf b user) es ts)
        -- a result of `false` (battle-actions.ts 1107-1112): `-fail` for the user and `attrLastMove('[still]')`
        generic = failUser [] [] >> attrLastMove [TStill]
    case moveSpec mv POwn EvTryHit >>= hsBody of
      -- substitute.onTryHit (data/moves.ts 18321-18331): NOT_FAIL, with `-fail` and `move: Substitute` (`[weak]` for a user too low on HP)
      Just (BNative NSubstituteTryHit)
        | isJust (monSubstituteHp m) -> failUser [moveFull dx "substitute"] []
        | otherwise -> failUser [moveFull dx "substitute"] [TWeak]
      -- shedtail.onTryHit (16175-16188): NOT_FAIL, with `-fail` alone when the side cannot switch, `move: Shed Tail` for a user with a Substitute, `[weak]` for too low an HP
      Just (BNative NShedTailTryHit)
        | canSwitch b (playerOf user) == 0 -> failUser [] []
        | isJust (monSubstituteHp m) -> failUser [moveFull dx "shedtail"] []
        | otherwise -> failUser [moveFull dx "shedtail"] [TWeak]
      -- clangoroussoul.onTryHit: a failed boost is null, with the boost's own lines
      Just (BNative NClangorousTryHit) -> pure ()
      -- gastroacid.onTryHit (6445-6454): an Ability Shield holder is `-block` and null; an ability that cannot be suppressed is false
      Just (BNative NGastroAcidTryHit)
        | hasItemNamed dx b (dxItAbilityshield dx) (monOf b target) && not (maybe False cnCantSuppress (dxAbilities dx V.!? monAbility (monOf b target))) ->
            emit (MBlock (identOf b target) [itemFull dx "abilityshield"] [])
        | otherwise -> generic
      _ -> generic
  pure r

moveStatusTryHitBody :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (Bool, MoveData)
moveStatusTryHitBody dx user target mv = case moveSpec mv POwn EvTryHit >>= hsBody of
  Just (BNative NSubstituteTryHit) ->
    gets (\b -> let m = monOf b user in (not (isJust (monSubstituteHp m)) && 4 * monHp m > monMaxHp m && monMaxHp m /= 1, mv))
  -- splash.onTryHit (data/moves.ts 17708-17710): `this.add('-nothing')`; Celebrate's `-activate` is the other log-only one
  Just (BNative NLogOnly)
    | mvId mv == "splash" -> emit MNothing >> pure (True, mv)
    -- (celebrate.onTryHit, data/moves.ts 2260: `-activate`, the target, `move: Celebrate`)
    | mvId mv == "celebrate" -> emitB (\bb -> MActivate (Just (identOf bb target)) [moveFull dx "celebrate"] []) >> pure (True, mv)
    | otherwise -> pure (True, mv)
  -- slice 10z. shedtail.onTryHit(source) (data/moves.ts 16175-16188): fails (NOT_FAIL) when the side cannot switch (or the user is commanded), when the user has a Substitute, or when
  -- `source.hp <= Math.ceil(source.maxhp / 2)`
  Just (BNative NShedTailTryHit) ->
    gets (\b -> let m = monOf b user in (canSwitch b (playerOf user) > 0 && not (isJust (monSubstituteHp m)) && monHp m > (monMaxHp m + 1) `quot` 2, mv))
  -- slice 9c. curse.onTryHit(target, source, move) (data/moves.ts 3283-3294): a user that is not a Ghost type `delete move.volatileStatus; delete move.onHit;
  -- move.self = { boosts: { spe: -1, atk: 1, def: 1 } }` (the move in use changes: no hit effect, and the self drop, whose `random(100)` draw 'Engine.Turn.hitEffects'
  -- makes for every `self.boosts`); a Ghost user fails when `move.volatileStatus && target.volatiles['curse']`
  Just (BNative NCurseTryHit) -> gets (\b ->
    let um = monOf b user
        rule = mvRule mv
     in if not (hasTypeId dx (dxTyGhost dx) um)
          then (True, mv {mvRule = rule {mrOnHit = [], mrSelf = [EBoost [(BSpe, -1), (BAtk, 1), (BDef, 1)]]}})
          else (not (EOwnVolatile `elem` mrOnHit rule && hasVolatileId CCurse (monOf b target)), mv))
  -- worryseed.onTryHit(target) (21070-21074): `if (target.getAbility().flags['cantsuppress']) return false` (the ability itself, whatever suppresses it)
  Just (BNative NWorrySeedTryHit) -> gets (\b -> (not (maybe False cnCantSuppress (dxAbilities dx V.!? monAbility (monOf b target))), mv))
  -- slice 9e. healingwish.onTryHit(source), lunardance.onTryHit (data/moves.ts 8362, 10578): `if (!this.canSwitch(source.side)) { attrLastMove('[still]');
  -- add('-fail', source); return this.NOT_FAIL }`
  Just (BNative NHealingWishTryHit) -> gets (\b -> (canSwitch b (playerOf user) > 0, mv))
  -- slice 10f. disable.onTryHit(target) (data/moves.ts 3665-3671): fails when the target has no last move or its last move was Struggle (a Z or Max move: not here)
  Just (BNative NDisableTryHit) -> gets (\b -> let ix = monLastMove (monOf b target) in (ix >= 0 && not (isMove (moveData dx ix) (dxMvStruggle dx)), mv))
  -- lockon.onTryHit(target, source) (10413-10415): `if (source.volatiles['lockon']) return false`
  Just (BNative NLockOnTryHit) -> gets (\b -> (not (hasVolatileId CLockOn (monOf b user)), mv))
  -- slice 10x. revivalblessing.onTryHit(source) (data/moves.ts 15125-15129): `if (!source.side.pokemon.filter(ally => ally.fainted).length) return false`
  Just (BNative NRevivalBlessingTryHit) -> gets (\b -> (any monFainted (SV.toList (sMons (sideOf (playerOf user) b))), mv))
  -- slice 9g. clangoroussoul.onTryHit(pokemon, target, move) (data/moves.ts 2501): `if (!this.boost(move.boosts!)) return null; delete move.boosts;`.
  -- `boost` takes the event's target and source (the user) and the move as the effect. A null result fails the move with no `-fail` message, which
  -- is a failure for 'useMove' all the same; the move in use loses its boosts, so `runMoveEffects` raises nothing again.
  Just (BNative NClangorousTryHit) | [EBoost bs, EOwnHit] <- mrOnHit (mvRule mv) -> do
    raised <- boostMon dx (Just user) (Just mv) moveCause user bs
    pure (raised, if raised then mv {mvRule = (mvRule mv) {mrOnHit = [EOwnHit]}} else mv)
  -- slice 10g. yawn.onTryHit(target) (data/moves.ts 21152-21156): `if (target.status || !target.runStatusImmunity('slp')) return false`
  Just (BNative NYawnTryHit) -> do
    t <- gets (`monOf` target)
    if monStatus t /= StatusNone then pure (False, mv) else (\ok -> (ok, mv)) <$> runStatusImmunity dx target "slp"
  -- slice 10h. The ability moves' @onTryHit@ (a falsy result fails the move; each reads the raw abilities, and the flags of the ability objects):
  -- entrainment (data/moves.ts 4871-4881): `target === source || dynamax` (neither here), the same ability, a target with @cantsuppress@ or Truant, a user with @noentrain@;
  -- roleplay (15341-15344): the same ability, a target with @failroleplay@, a user with @cantsuppress@; simplebeam (16499-16503): a target with @cantsuppress@, Simple or Truant;
  -- gastroacid (6445-6454): a target with @cantsuppress@, and an Ability Shield holder (`-block`, null).
  Just (BNative n) | n `elem` [NEntrainmentTryHit, NRolePlayTryHit, NSimpleBeamTryHit, NGastroAcidTryHit] -> gets (\b ->
    let um = monOf b user
        tm = monOf b target
        flagOf m f = maybe False (\cn -> f `elem` cnFlags cn) (dxAbilities dx V.!? monAbility m)
        ability m = abilityId dx (monAbility m)
        ok = case n of
          NEntrainmentTryHit -> not (monAbility tm == monAbility um || flagOf tm "cantsuppress" || ability tm == "truant" || flagOf um "noentrain")
          NRolePlayTryHit -> not (monAbility tm == monAbility um || flagOf tm "failroleplay" || flagOf um "cantsuppress")
          NSimpleBeamTryHit -> not (flagOf tm "cantsuppress" || ability tm == "simple" || ability tm == "truant")
          _ -> not (flagOf tm "cantsuppress" || hasItemNamed dx b (dxItAbilityshield dx) tm)
     in (ok, mv))
  _ -> pure (True, mv)

-- | @singleEvent('AfterSubDamage', move, null, target, source, move, damage)@ then @runEvent('AfterSubDamage', target, source, move,
-- damage)@ (data/moves.ts 18375-18376), where a hit landed on a Substitute. The move's own @onAfterSubDamage@ of Rapid Spin, Mortal
-- Spin, Ice Spinner, Ceaseless Edge and Stone Axe is its @onAfterHit@ behind a guard on the user's HP (`source.hp`, each time), so the
-- bodies are the same ('moveAfterHit'). No supported item or ability listens to the event (Air Balloon does not exist here); it runs for
-- its sort, which draws nothing.
moveAfterSubDamage :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Int -> Eng m ()
moveAfterSubDamage dx user target mv dmg = do
  case moveSpec mv POwn EvAfterSubDamage >>= hsBody of
    Just (BNative NAfterSubDamage) -> do
      alive <- gets (\b -> monHp (monOf b user) > 0)
      when alive (moveAfterHit dx user target mv)
    -- slice 10k. steelroller.onAfterSubDamage() (data/moves.ts 17900): `this.field.clearTerrain()` too, whoever has HP
    Just (BNative NSteelRollerHit) -> clearTerrain dx
    -- shellsidearm.onAfterSubDamage (data/moves.ts 16249-16251): the same `-hint`
    Just (BNative NShellSideArmHint) -> emit (MHint ((if mvPhysical mv then "Physical" else "Special") <> " Shell Side Arm"))
    _ -> pure ()
  void (runEvent dx EvAfterSubDamage target (Just user) (Just mv) (RInt dmg))

-- | @singleEvent('AfterHit', moveData, {}, target, pokemon, move)@ (battle-actions.ts 1186) for one damaged target: the move's own
-- @onAfterHit@, run after @DamagingHit@ and only while the user has HP (1184; the caller checks). Its event has the hit target as
-- its target and the user as its source, so a side condition added without a source takes the target as its source (side.ts 418).
-- @hasSheerForce@ (slice 10 base): Ceaseless Edge, Stone Axe, Rapid Spin and Mortal Spin do nothing for a move whose secondaries Sheer Force removed.
-- (LATENT, unreachable: G-Max Steelsurge, a fifth hazard, is isNonstandard Gmax.) (Slice 9c: Rapid Spin and Mortal Spin remove Leech Seed and partial trapping from the user.)
moveAfterHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
moveAfterHit dx user target mv = case moveSpec mv POwn EvAfterHit >>= hsBody of
  Just (BNative n) -> case n of
    -- rapidspin, mortalspin: Leech Seed, then `pokemon.side.removeSideCondition(c)` for each hazard in order, then partial trapping
    -- (slice 9c: `if (pokemon.removeVolatile('leechseed'))` first, then the hazards, then
    -- `if (pokemon.volatiles['partiallytrapped']) pokemon.removeVolatile('partiallytrapped')`; the same behind `pokemon.hp` for @onAfterSubDamage@, which
    -- 'moveAfterSubDamage' checks once: the removals change no HP)
    -- (slice 10 base: `if (!move.hasSheerForce)` guards all three of them, data/moves.ts 12333, 14708)
    NHazardSweepAfterHit -> unless (mvHasSheerForce mv) $ do
      removed <- removeVolatileEnd dx user CLeechSeed
      -- (data/moves.ts 12336, 14711: `this.add('-end', pokemon, 'Leech Seed', '[from] move: Rapid Spin', `[of] ${pokemon}`)` after the removal)
      when removed (gets (\b -> identOf b user) >>= \i -> emit (MEnd i [effText dx "Leech Seed"] [TFrom (Full (EMove (mvIx mv))), TOf i]))
      forM_ hazards (\name -> removeNamedSideTold dx (playerOf user) name (sweepTags dx user mv))
      void (removeVolatileEnd dx user CPartiallyTrapped)
    -- icespinner: `this.field.clearTerrain()`
    NIceSpinnerAfterHit -> clearTerrain dx
    -- ceaselessedge, stoneaxe: `for (const side of source.side.foeSidesWithConditions()) side.addSideCondition(...)`
    -- (slice 10 base: `if (!move.hasSheerForce)`, data/moves.ts 2233-2240, 18086-18093)
    NCeaselessEdgeAfterHit -> unless (mvHasSheerForce mv) (foeHazard "spikes")
    NStoneAxeAfterHit -> unless (mvHasSheerForce mv) (foeHazard "stealthrock")
    -- knockoff.onAfterHit(target, source): `const item = target.takeItem()` (no source: the target is its own source)
    -- (data/moves.ts 9985: `-enditem`, the target, the item, `[from] move: Knock Off` and `[of]` the user)
    NKnockOffAfterHit -> do
      r <- takeItem dx target Nothing
      case r of
        Took ix -> emitB (\bF -> MEndItem (identOf bF target) ix [TFrom (Full (EMove (mvIx mv))), TOf (identOf bF user)])
        _ -> pure ()
    -- thief.onAfterHit(target, source, move): a user holding an item (or a gem volatile: slice 10e, Normal Gem's; Thief is Dark, so only a Normal-typed Thief, which no
    -- accepted ability makes, meets it: Covet's `source.volatiles['gem']` (moves.ts 3112) is the same test) returns;
    -- `yourItem = target.takeItem(source)`; none, or refused, returns; then the item's own TakeItem is asked again with the
    -- user as the receiver, and `source.setItem(yourItem)`; if either fails the item goes back by plain assignment
    -- (`target.item = yourItem.id`, "so we don't break choicelock or anything")
    NThiefAfterHit -> do
      uItem <- gets (\b -> monItem (monOf b user))
      uGem <- gets (\b -> SV.any (\(Volatile i _) -> i == fromEnum CGem) (monVolatiles (monOf b user)))
      when (uItem == noItem && not uGem) $ do
        r <- takeItem dx target (Just user)
        case r of
          Took ix -> do
            ok <- itemTakeEvent dx target user target ix (Just mv)
            placed <- if ok then setItem dx user ix else pure False
            unless placed (restoreItem dx target r)
            -- (data/moves.ts 19331-19332 Thief: `-enditem` of the target's item, `[silent]`, `[from] move: Thief` and `[of]` the user, then `-item` for the user with `[of]` the target;
            -- 3125 Covet: the `-item` line only)
            when placed $ get >>= \bF -> emitMsgs
              ( [MEndItem (identOf bF target) ix [TSilent, TFrom (Full (EMove (mvIx mv))), TOf (identOf bF user)] | mvId mv == "thief"]
              ++ [MItem (identOf bF user) ix [TFrom (Full (EMove (mvIx mv))), TOf (identOf bF target)]] )
          _ -> pure ()
    _ -> pure ()
  _ -> pure ()
  where
    foeHazard name = forM_ (fieldIds dx [name]) (\ci -> void (addSideCondition dx (other (playerOf user)) ci target))

-- | @singleEvent('HitField', moveData, {}, target, source, move)@ (battle-actions.ts 1328-1331) of a move on @all@, in
-- @runMoveEffects@ after the move's own side, weather, terrain and pseudo-weather effects. Its result is the move's: Court
-- Change fails when no side has a condition to swap.
moveFieldHit :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m HitResult
moveFieldHit dx user mv = case moveSpec mv POwn EvHitField >>= hsBody of
  -- haze.onHitField: `pokemon.clearBoosts()` for each Pokemon in play (getAllActive leaves out the fainted)
  Just (BNative NHazeHitField) -> do
    -- (data/moves.ts 8172: `this.add('-clearallboost')` before the loop)
    emit (MClearAllBoost [])
    modify' (\b -> foldr (\a -> modifyMon a (\x -> x {monBoosts = noBoosts})) b (getAllActive False b))
    pure HitOk
  -- courtchange.onHitField (non-freeforall): each side's conditions in the list are taken out in insertion order (`delete`), then
  -- the user's are added to the foe's side and the foe's to the user's, each appended in that order, as the same state object
  -- (so its duration, layers and effectOrder are unchanged; its `target` becomes the new side). A condition that is not in the
  -- list stays where it was, ahead of those that arrive. `if (!success) return false` when neither side had one.
  -- Mist and Safeguard are in the list; Lucky Chant is Past, the Pledge conditions arise only from doubles combinations and the G-Max ones are Gmax: LATENT, unreachable in singles.
  Just (BNative NCourtChangeHitField) -> do
    b <- get
    let up = playerOf user
        ids = fieldIds dx courtChangeConditions
        swapped (CondEntry i _) = i `elem` ids
        mine = sConds (sideOf up b)
        theirs = sConds (sideOf (other up) b)
        out = SV.filter swapped mine
        inn = SV.filter swapped theirs
    if SV.null out && SV.null inn
      then pure HitFail
      else do
        -- (courtchange.onHitField, data/moves.ts 3096-3097: `-swapsideconditions`, then `-activate` of the user with the move; the swap itself adds no line)
        emit MSwapSideConditions
        emitB (\bb -> MActivate (Just (identOf bb user)) [moveFull dx "courtchange"] [])
        modify' (modifySide up (\s -> refreshSideConds dx s {sConds = SV.filter (not . swapped) mine SV.++ inn})
                   . modifySide (other up) (\s -> refreshSideConds dx s {sConds = SV.filter (not . swapped) theirs SV.++ out}))
        pure HitOk
  -- slice 10c. teatime.onHitField(target, source, move) (data/moves.ts 19042-19063): for each Pokemon in play (`getAllActive()`, the first side first), a
  -- `runEvent('Invulnerability', pokemon, source, move) === false` is a miss; else `runEvent('TryHit', pokemon, source, move) && pokemon.getItem().isBerry`
  -- (the item as held) makes it a target. No target: `-fail` and NOT_FAIL. Then each target `eatItem(true)`, in that order: the event's target is the
  -- user (a move on `all` is aimed at its user), so that is the `source` of every eat, and the move its `sourceEffect`.
  Just (BNative NTeatimeHitField) -> do
    b <- get
    targets <- fmap concat $ forM (getAllActive False b) $ \a -> do
      inv <- runEvent dx EvInvulnerability a (Just user) (Just mv) RNone
      if inv == RBool False
        then emitB (\bF -> MMiss (identOf bF user) (Just (identOf bF a))) >> pure []
        else do
          hit <- runEvent dx EvTryHit a (Just user) (Just mv) RNone
          held <- gets (\bb -> monItem (monOf bb a))
          pure [a | relayTruthy hit && isBerryItem dx held]
    emit (MFieldActivate (moveFull dx "teatime") []) -- (data/moves.ts 19059: `-fieldactivate`, before the `-fail` or the eating; always)
    if null targets
      then emitB (\bF -> MFail (identOf bF user) [moveFull dx "teatime"] []) >> attrLastMove [TStill] >> pure HitNotFail -- (data/moves.ts 19060-19064: `-fail`, `this.attrLastMove('[still]')`, NOT_FAIL)
      else do
        forM_ targets (\a -> eatItem dx a True (Just user) moveCause)
        pure HitOk
  -- slice 10g. perishsong.onHitField(target, source, move) (data/moves.ts 13250-13267): for each Pokemon in play, p1 first: `runEvent('Invulnerability', pokemon, source, move) ===
  -- false` (a semi-invulnerable one: `-miss`) or `runEvent('TryHit', pokemon, source, move) === null` (Soundproof, Good as Gold: the handlers that return null, 'stop' here)
  -- counts as a result and gets nothing; else a Pokemon without the volatile gets it (`addVolatile('perishsong')`: the event's source, the user, and the move as the effect).
  -- `if (!result) return false`
  Just (BNative NPerishSongHitField) -> do
    b <- get
    rs <- forM (getAllActive False b) $ \pk -> do
      inv <- runEvent dx EvInvulnerability pk (Just user) (Just mv) RNone
      if inv == RBool False then emitB (\bF -> MMiss (identOf bF user) (Just (identOf bF pk))) >> pure (True, False) else do
        th <- runEvent dx EvTryHit pk (Just user) (Just mv) RNone
        if th `elem` [RBool False, RNull, RBounce] then pure (True, False) else do
          bb <- get
          if hasVolatileId CPerishSong (monOf bb pk)
            then pure (False, False)
            else do
              void (addVolatileSrc dx pk CPerishSong (Just user) (Just mv) moveCause)
              -- (data/moves.ts 13258: `this.add('-start', pokemon, 'perish3', '[silent]')`, after `addVolatile`)
              bP <- get
              emit (MStart' (identOf bP pk) [Literal (LPerish 3)] [TSilent])
              pure (True, True)
    -- (`if (message) this.add('-fieldactivate', 'move: Perish Song')`: some Pokemon got the volatile; data/moves.ts 13264)
    when (any snd rs) (emit (MFieldActivate (moveFull dx "perishsong") []))
    pure (if any fst rs then HitOk else HitFail)
  _ -> pure HitOk

-- | slice 10 base. @singleEvent('HitSide', moveData, {}, target.side, source, move)@ (battle-actions.ts 1333) of a move on a side, in @runMoveEffects@ after the move's own side,
-- weather, terrain and pseudo-weather effects. Its result is the move's: a handler that fails (Magnetic Flux with no Plus or Minus user) fails the move.
-- slice 10g: Quick Guard, Wide Guard and Magnetic Flux. (Crafty Shield and Mat Block are Past moves: not accepted, no legal Gen 9 Pokemon has them.)
moveSideHit :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m HitResult
moveSideHit dx user mv = case moveSpec mv POwn EvHitSide >>= hsBody of
  -- quickguard.onHitSide(side, source), wideguard.onHitSide (data/moves.ts 14501-14503, 20822-20824): `source.addVolatile('stall')`; it returns nothing
  Just (BNative NSideGuardHitSide) -> addVolatile dx user CStall >> pure HitOk
  -- magneticflux.onHitSide(side, source, move) (10842-10854): the allies of the user's side (the user, in singles, while it has not fainted) with Plus or Minus
  -- (`hasAbility`; `maxguard` is a Max move's); none: false. (Plus and Minus are accepted: the `flux` kind of the 10z set has both.) Each gets `this.boost({def: 1, spd: 1}, target, source, move, false, true)`; the move did something if any did.
  Just (BNative NMagneticFluxHitSide) -> do
    b <- get
    let targets = [user | not (monFainted (monOf b user)), hasAbility dx b user (dxAbPlus dx) || hasAbility dx b user (dxAbMinus dx)]
    if null targets
      then pure HitFail
      else do
        rs <- forM targets (\t -> boostMonFlags False True dx (Just user) (Just mv) moveCause t [(BDef, 1), (BSpd, 1)])
        pure (if or rs then HitOk else HitFail)
  _ -> pure HitOk

-- | The conditions Court Change swaps (data/moves.ts 3045-3047).
courtChangeConditions :: [T.Text]
courtChangeConditions =
  [ "mist", "lightscreen", "reflect", "spikes", "safeguard", "tailwind", "toxicspikes", "stealthrock", "waterpledge", "firepledge"
  , "grasspledge", "stickyweb", "auroraveil", "luckychant", "gmaxsteelsurge", "gmaxcannonade", "gmaxvinelash", "gmaxwildfire"
  , "gmaxvolcalith" ]

-- | A move action's priority (battle.ts 2690-2705, @getActionSpeed@): the base move's priority, then
-- @singleEvent('ModifyPriority', move, null, pokemon, target, null, priority)@ and @runEvent('ModifyPriority', pokemon,
-- target, move, priority)@. Where @getActionSpeed@ runs, so the handler reads the field as it is then (Grassy Glide: the
-- terrain, and whether the user is grounded). The fractional priority is the caller's.
-- For gen > 5 Showdown stores the result in @action.move.priority@ (2702), which is the priority of the move when it is used (@getActiveMove@ returns the same object);
-- 'Engine.Turn.runMovePrio' gives the move in use the priority of its queued action (slice 8e), which Prankster raises. Whoever adds another reader of @move.priority@ relies on that.
movePriorityEvent :: MonadEngine m => Dex -> Actor -> Maybe Actor -> MoveData -> Eng m Int
movePriorityEvent dx user target mv = do
  b <- get
  let single = case moveSpec mv POwn EvModifyPriority >>= hsBody of
        -- grassyglide: `this.field.isTerrain('grassyterrain') && source.isGrounded()` -> priority + 1
        Just (BNative NGrassyGlidePriority) | terrainIs dx b [dxFcGrassyterrain dx] && isGrounded dx b user -> mvPriority mv + 1
        _ -> mvPriority mv
  r <- runEvent dx EvModifyPriority user target (Just mv) (RInt single)
  pure (fromRelayInt single r)
  where
    fromRelayInt d r = case r of RInt v -> v; _ -> d

-- ---------------------------------------------------------------------------
-- Speed

-- | @pokemon.getActionSpeed()@ (pokemon.ts 662): the Spe stat with its stage, through the @ModifySpe@ event
-- (@getStat('spe')@ first runs @ModifyBoost@ on the stage: Unaware's handler never zeroes Speed, but the event sorts its handlers, which
-- can draw), capped and truncated to 13 bits.
getActionSpeed :: MonadEngine m => Dex -> Actor -> Eng m Int
getActionSpeed dx a = do
  b <- get
  let !m = monOf b a
  -- slice 8b. getStat (pokemon.ts 639): `runEvent('ModifyBoost', this, null, null, {...boosts})`, read for the Spe stage
  speStage <- modifyBoost dx a BSpe (bsSpe (monBoosts m))
  let !boosted = boostedStat (stSpe (monStats m)) speStage
  r <- runEvent dx EvModifySpe a Nothing Nothing (RInt boosted)
  -- `this.battle.field.getPseudoWeather('trickroom')` (the twisteddimensionmod rule, which inverts it, is not in gen9ou)
  let !trickRoom = case knownId (dxFcTrickroom dx) of
        Just ci -> any (\(CondEntry j _) -> j == ci) (fPseudo (bField b))
        Nothing -> False
      !speed = actionSpeed (bFormat b) trickRoom (case r of RInt v -> v; _ -> boosted)
  pure speed

-- | slice 8b. @runEvent('ModifyBoost', statUser, null, null, boosts)@ of @calculateStat@ (pokemon.ts 602), @getStat@ (639) and @hitStepAccuracy@ (battle-actions.ts
-- 782, 786), for the one stage the caller reads: the stage a handler leaves. Showdown's table holds every stage (@getStat@, accuracy) or only that
-- one (@calculateStat@: `boosts[boostName] = boost`); a handler's writes to the other keys are never read.
modifyBoost :: MonadEngine m => Dex -> Actor -> BoostStat -> Int -> Eng m Int
modifyBoost dx statUser s !stage = do
  b <- get
  -- nothing listens: the event returns the table it was given, so the stage is read back as it went in (no table is built)
  if not (eventHeard dx b EvModifyBoost statUser Nothing)
    then pure stage
    else do
      (r, _) <- runSorted dx False Nothing EvModifyBoost statUser Nothing Nothing (RBoosts [(s, stage)]) (findEventHandlers dx b EvModifyBoost statUser Nothing)
      pure (case r of
        RBoosts t | Just v <- lookup s t -> v
        _ -> stage)

-- | @battle.updateSpeed()@: refresh the cached speed of every Pokemon in play.
updateSpeedAll :: MonadEngine m => Dex -> Eng m ()
updateSpeedAll dx = do
  b <- get
  forM_ (getAllActive False b) $ \a -> do
    s <- getActionSpeed dx a
    modify' (modifyMon a (\m -> m {monSpeed = s}))

-- ---------------------------------------------------------------------------
-- Damage, healing, fainting

clampStage :: Int -> Int
clampStage = max (-6) . min 6

-- | @battle.boost@ (battle.ts 2037-2100) of one target, step for step:
--
-- 1. it fails (@false@ or 0) for a target with no HP or off the field, and when the foe side has no Pokemon left, before any event;
-- 2. @runEvent('ChangeBoost', target, source, effect, {...boost})@ (Contrary), then @getCappedBoost@ (pokemon.ts 1231): each change
--    becomes the move of the stage within [-6, 6] relative to the stage now, a zero change is dropped, and a change that the limit
--    cancels stays as a zero;
-- 3. @runEvent('TryBoost', ...)@ with the capped table (Clear Body, Mirror Armor);
-- 4. each stat of the table, in order: @boostBy@ caps it again against the stage as it stands and applies it; when the stage moved,
--    @runEvent('AfterEachBoost', ..., {stat: value})@ runs (a zero change runs nothing);
-- 5. @runEvent('AfterBoost', ..., boost)@ with the table.
--
-- A handler of the first three events replaces the table by returning one ('RBoosts'); any other result (@false@) leaves no stat to
-- visit, as @for...in@ over @false@ does. Returns whether any stage changed (Showdown's @success@, null otherwise).
--
-- @source@ is the event's source Pokemon, @active@ the move the events carry as their move argument (Showdown's @activeMove@: the
-- move whose hit or effect boosts, or 'Nothing' where none is in use: a switch-in, a seed; Eject Pack reads it), and @cause@ Showdown's
-- @effect@ argument, read by the handlers as 'cEffect': 'moveCause' for a move (the move is then @active@), otherwise the ability,
-- item or condition that boosts. Showdown's @null@ effect, which falls back to @this.effect@ (the effect running the event), is
-- resolved by the caller: Intimidate passes the ability. @isSecondary@ and @isSelf@ only choose log lines, and are not passed.
-- On success it sets @target.statsRaisedThisTurn@ / @statsLoweredThisTurn@ (battle.ts 2100-2103; slice 9 base: 'monStatsRaisedThisTurn').
{-# INLINABLE boostMon #-}
boostMon :: MonadEngine m => Dex -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Actor -> [(BoostStat, Int)] -> Eng m Bool
boostMon dx source active cause a changes = boostMonFlags False False dx source active cause a changes

-- | 'boostMon' of a call that passes @isSecondary@ or @isSelf@ (view slice): the flags only choose the log line of a change that the limit cancels (battle.ts 2091-2098).
{-# INLINABLE boostMonFlags #-}
boostMonFlags :: MonadEngine m => Bool -> Bool -> Dex -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Actor -> [(BoostStat, Int)] -> Eng m Bool
boostMonFlags isSecondary isSelf dx source active cause a@(Actor p _) changes = do
  b <- get
  let m = monOf b a
  if monHp m <= 0 || not (monActive m) || sLeft (sideOf (other p) b) == 0
    then pure False
    else do
      let table r = case r of RBoosts t -> t; _ -> []
      changed <- table <$> runEventEff dx cause EvChangeBoost a source active (RBoosts changes)
      -- getCappedBoost reads the target's stages after ChangeBoost (a handler does not change them)
      b1 <- get
      let curNow = monBoosts (monOf b1 a)
          capped0 = [(s, clampStage (boostOf s curNow + d) - boostOf s curNow) | (s, d) <- changed, d /= 0]
      boost <- table <$> runEventEff dx cause EvTryBoost a source active (RBoosts capped0)
      -- (`let boosted = isSecondary`, battle.ts 2056, set once an ability's change has been told: the first change of an ability's boost names the ability, unless the call is a
      -- secondary effect's; `success` is true once a change has happened, so `boosted` is `isSecondary || (success && an ability's boost)`, with no state of its own)
      let visit success [] = pure success
          visit success ((s, v) : rest) = do
            bb <- get
            let cur = boostOf s (monBoosts (monOf bb a))
                delta = clampStage (cur + v) - cur -- boostBy: getCappedBoost again, then apply
            modify' (modifyMon a (\x -> x {monBoosts = setBoostOf s (cur + delta) (monBoosts x)}))
            -- battle.ts 2064-2098: the line is added after `boostBy` and before AfterEachBoost. A change that the limit cancelled gets a line of its own only for
            -- the effects and flags that 2091-2098 name (an ability's: when `isSecondary || isSelf`; any other: when neither).
            bL <- get
            let stageNow = cur + delta
                unboost = v < 0 || stageNow == -6
                -- (`boostBy = -boostBy` for an unboost, 2060-2063)
                line n = (if unboost then MUnboost else MBoost) (identOf bL a) s (if unboost then negate n else n)
            if delta /= 0
              then do
                -- bellydrum and angerpoint: `-setboost` with the new stage (2066-2069); an item adds `[from] item:` (2083); a move, a condition or no effect adds none
                -- (the `-ability` line before an ability's first boost, 2085-2087, is the ability lines' business)
                -- (2085-2088: an ability's first change is preceded by `-ability`, the target, the ability and `boost`)
                emitMsgs (case cause of
                  Just (EffectKey EffMove _) | Just mv <- active, mvId mv == "bellydrum" -> [MSetBoost (identOf bL a) BAtk stageNow [TFrom (Full (EMove (mvIx mv)))]]
                  Just (EffectKey EffAbility i)
                    | abilityId dx i == "angerpoint" -> [MSetBoost (identOf bL a) BAtk stageNow [TFrom (Full (EAbility i))]]
                    | not (isSecondary || success) -> [MAbility (identOf bL a) [abilityBare dx i, Literal LBoost] [], line delta []]
                  Just (EffectKey EffItem i) -> [line delta [TFrom (Full (EItem i))]]
                  _ -> [line delta []])
                runEventEff dx cause EvAfterEachBoost a source active (RBoosts [(s, v)]) >> visit True rest
              else do
                let abilityCause = case cause of Just (EffectKey EffAbility _) -> True; _ -> False
                when (if abilityCause then isSecondary || isSelf else not (isSecondary || isSelf)) (emit (line 0 []))
                visit success rest
      success <- visit False boost
      void (runEventEff dx cause EvAfterBoost a source active (RBoosts boost))
      -- slice 9 base. battle.ts 2100-2103: `if (success) { if (Object.values(boost).some(x => x > 0)) target.statsRaisedThisTurn = true; if
      -- (Object.values(boost).some(x => x < 0)) target.statsLoweredThisTurn = true }`, after AfterBoost, from the capped table that TryBoost left
      -- (not from the stages that actually moved)
      when success $ modify' $ modifyMon a $ modTurn $ \x -> x
        { mtStatsRaisedThisTurn = mtStatsRaisedThisTurn x || any ((> 0) . snd) boost
        , mtStatsLoweredThisTurn = mtStatsLoweredThisTurn x || any ((< 0) . snd) boost
        }
      pure success

-- | Apply the edits a holder's @ModifyType@ or @ModifyMove@ handlers made to the move in use ('MoveEdit'), in order.
applyMoveEdits :: [MoveEdit] -> MoveData -> MoveData
applyMoveEdits es mv0 = foldl' edit mv0 es
  where
    edit m e = case e of
      MESetType t -> m {mvType = t}
      MEIgnoreEvasion -> m {mvIgnoreEvasion = True}
      MEIgnoreAbility -> m {mvIgnoreAbility = True}
      MEInfiltrates -> m {mvInfiltrates = True}
      -- slice 9i: `delete move.flags['contact']` (Punching Glove)
      MENoContact -> m {mvRule = (mvRule m) {mrContact = False}}
      MENoMultiAccuracy -> m {mvRule = (mvRule m) {mrMultiAccuracy = False}} -- slice 9j
      -- slice 10 base
      MEAddSecondary sec -> m {mvRule = (mvRule m) {mrSecondaries = mrSecondaries (mvRule m) ++ [sec]}}
      -- (slice 10z: Serene Grace also doubles `move.self.chance`, abilities.ts 4129-4144: Diamond Storm's)
      MEMultiplySecondaryChance n -> m {mvRule = (mvRule m) {mrSecondaries = [sec {secChance = secChance sec * n} | sec <- mrSecondaries (mvRule m)], mrSelfChance = (* n) <$> mrSelfChance (mvRule m)}}
      MEFixHits n -> m {mvRule = (mvRule m) {mrHits = FixedHits n}}
      MEDeleteFlag f -> m {mvRule = moveDeleteFlag f (mvRule m)}
      MENoProtect -> m {mvRule = (mvRule m) {mrProtect = False}}
      -- `if (move.ignoreImmunity !== true) move.ignoreImmunity[type] = true`: a move that already ignores every immunity keeps it
      MEIgnoreImmunityType t -> if mrIgnoreImmunity (mvRule m) then m else m {mvIgnoreImmunityTypes = t : mvIgnoreImmunityTypes m}
      METypeChangerBoosted ab -> m {mvTypeChangerBoosted = ab}
      -- `delete move.secondaries; delete move.self` (and `selfBoost` for Clangorous Soulblaze: the engine has no such move), then `hasSheerForce = true`
      MESheerForce -> m {mvRule = (mvRule m) {mrSecondaries = [], mrSelf = []}, mvHasSheerForce = True}

-- | The effect of a boost caused by the move in use ('boostMon').
moveCause :: Maybe EffectKey
moveCause = Just (EffectKey EffMove 0)

-- | slice 9j. The effect of the damage of a future move's delayed hit (Future Sight): a Move all the same (every reader tests the kind), but one with the
-- @futuremove@ flag, which Destiny Bond's and Grudge's @onFaint@ ignore (data/moves.ts 3505, 7906). It is index 1 of the move kind.
futureMoveCause :: Maybe EffectKey
futureMoveCause = Just (EffectKey EffMove 1)

-- | slice 9g. The effect of a crash move's damage to its user ('EffCrash').
crashCause :: MoveData -> Maybe EffectKey
crashCause mv = Just (EffectKey EffCrash (mvIx mv)) -- (view slice: the key's id is the crashing move, which the @-damage@ line names)

-- | slice 9g. @pokemon.faint(source, effect)@ (pokemon.ts 1603-1615) of a Pokemon with HP: its HP goes to 0 and the faint is queued ('applyDamage' does
-- the same for the damage that brings a Pokemon to 0). Nothing for a Pokemon that has fainted or is queued to.
-- Destiny Bond reads the queued entry's source and effect; Explosion and Memento queue theirs with the user as source and the move as effect (slice 9j set).
faintMon :: Actor -> Maybe Actor -> Maybe EffectKey -> Battle -> Battle
faintMon a src eff b = applyDamage a src eff (monHp (monOf b a)) b

-- | @singleEvent('MoveFail', move, null, target, pokemon, move)@ (battle-actions.ts 595) of a move that did not succeed, and had a target: the move's own
-- @onMoveFail@ (data/moves.ts 8904, 931, 18452, 17883). The crash of High Jump Kick, Axe Kick and Supercell Slam is `this.damage(source.baseMaxhp / 2,
-- source, source, this.dex.conditions.get(<the move>))`: the amount is not an integer, and 'damageMon''s clamp floors it (`clampIntRange(damage, 1)`,
-- battle.ts 2124), so an odd maximum loses the half and a maximum of 1 still takes 1. Steel Beam's is `Math.round(source.maxhp / 2)`, and none for a
-- multi-hit move. The effect is no Move, so Magic Guard blocks it ('EffCrash').
moveFail :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
moveFail dx user mv = case moveSpec mv POwn EvMoveFail >>= hsBody of
  Just (BNative NCrashMoveFail) -> do
    m <- gets (`monOf` user)
    void (damageMon dx user (Just user) Nothing (crashCause mv) (max 1 (monMaxHp m `quot` 2)))
  Just (BNative NSteelBeamMoveFail) | mrHits (mvRule mv) == OneHit -> do
    m <- gets (`monOf` user)
    void (damageMon dx user (Just user) Nothing (crashCause mv) (max 1 ((2 * monMaxHp m + 2) `quot` 4)))
  _ -> pure ()

-- | @singleEvent('AfterMove', move, null, pokemon, target, move)@ (battle-actions.ts 367), the move's own @onAfterMove@. Sparkling Aria's (data/moves.ts
-- 17361): when the user has fainted, or the move never reached its hit steps (`!move.hitTargets`), every Pokemon in play loses the move's volatile; else a
-- target that is still active and held the volatile (the secondary applied: Shield Dust drops it) loses it, and its burn is cured. With one target
-- `numberTargets > 1` is false, so the volatile decides; a target the move did not hit never got it. @hitTargets@ is the target when the move succeeded:
-- the volatile is added only inside a hit, so holding it implies the target is in the list.
moveAfterMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
moveAfterMove dx user target mv = case moveSpec mv POwn EvAfterMove >>= hsBody of
  -- slice 10f. beakblast.onAfterMove(pokemon) (data/moves.ts 1141-1143): `pokemon.removeVolatile('beakblast')`
  Just (BNative NBeakBlastAfterMove) -> void (removeVolatileEnd dx user CBeakBlast)
  -- slice 10k. spitup.onAfterMove(pokemon) (data/moves.ts 17669): `pokemon.removeVolatile('stockpile')`, whether or not the move hit (its onEnd gives back the stages)
  Just (BNative NSpitUpAfterMove) -> void (removeVolatileEnd dx user CStockpile)
  Just (BNative NSparklingAriaAfterMove) -> do
    b <- get
    let ariaI = fromEnum CSparklingAria
        held a = isJust (effectState (monOf b a) (EffectKey EffVolatile ariaI))
    -- (slice 10 base: `if (source.fainted || !move.hitTargets || move.hasSheerForce)` clears them, data/moves.ts 17375)
    if monFainted (monOf b user) || mvHasSheerForce mv
      then forM_ (getAllActive False b) (\a -> modify' (modifyMon a (removeVolatile dx ariaI)))
      else when (monActive (monOf b target) && monHp (monOf b target) > 0 && held target) $ do
        modify' (modifyMon target (removeVolatile dx ariaI))
        when (monStatus (monOf b target) == StatusBrn) (void (cureStatus dx target))
  _ -> pure ()

-- | slice 10i and 10j (one function for both: stacking). @singleEvent('AfterMoveSecondarySelf', move, null, pokemon, target, move)@ (battle-actions.ts 605), the move's own
-- @onAfterMoveSecondarySelf@, before the event on the Pokemon in play. Relic Song's (data/moves.ts 14952-14958): `pokemon.baseSpecies.baseSpecies === 'Meloetta' &&
-- !pokemon.transformed` -> `pokemon.formeChange(species.id === 'meloettapirouette' ? 'Meloetta' : 'Meloetta-Pirouette', this.effect, false, '0',
-- '[msg]')`: not permanent, so the forme goes back at the switch-out. The event has no @hp@ test: a user that fainted of recoil changes forme as well. Fell Stinger's
-- (data/moves.ts 5208): `if (!target || target.fainted || target.hp <= 0) this.boost({ atk: 3 }, pokemon, pokemon, move)`.
moveAfterSecondarySelf :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
moveAfterSecondarySelf dx user target mv = case moveSpec mv POwn EvAfterMoveSecondarySelf >>= hsBody of
  Just (BNative NRelicSongAfterMoveSecondarySelf) -> do
    b <- get
    let m = monOf b user
        newId = if monSpecies m == dxSpMeloettapirouette dx then "meloetta" else "meloettapirouette" :: T.Text
    when (spBaseSpecies (speciesData dx (monBaseSpecies m)) == "Meloetta" && not (monTransformed m)) $
      forM_ (M.lookup newId (dxSpeciesIx dx)) (\ns -> formeChangeWith True dx user ns (Just (EffectKey EffMove 0)) False)
  Just (BNative NFellStingerAfterMoveSecondarySelf) -> do
    tm <- gets (`monOf` target)
    when (monFainted tm || monHp tm <= 0) (void (boostMon dx (Just user) (Just mv) moveCause user [(BAtk, 3)]))
  _ -> pure ()

-- | The effect of a drain heal: @this.heal(amount, source, target, 'drain')@ makes it @dex.conditions.getByID('drain')@ (battle.ts 2283).
drainCause :: Maybe EffectKey
drainCause = Just (EffectKey EffDrain 0)

-- | @singleEvent('End', pokemon.getAbility(), pokemon.abilityState, pokemon)@ and the same for the item: run when a
-- Pokemon switches out (battle-actions.ts 142-143) and when it faints (battle.ts 2605-2606), before @clearVolatile@.
-- Protosynthesis, Quark Drive and Unburden remove their volatile here (which @clearVolatile@ then removes anyway).
-- With @calledBack@ (the switch-out: Showdown's @beingCalledBack@, battle-actions.ts 92) the events carry 'calledBackKey' as their effect, which Illusion's, Slow Start's and Supreme Overlord's
-- @onEnd@ read.
endAbilityAndItem :: MonadEngine m => Dex -> Actor -> Bool -> Eng m ()
endAbilityAndItem dx a calledBack = do
  m <- gets (`monOf` a)
  let eff = if calledBack then Just calledBackKey else Nothing
  void (singleEventFx dx EvEnd (EffectKey EffAbility (monAbility m)) (OwnMon a) Nothing Nothing eff RNone)
  when (monItem m /= noItem) (void (singleEventFx dx EvEnd (EffectKey EffItem (monItem m)) (OwnMon a) Nothing Nothing eff RNone))

-- | The effect an @End@ event carries when the Pokemon is being called back (@pokemon.beingCalledBack@, which Illusion, Slow Start and Supreme Overlord read): a marker that is no effect of
-- the dex, so no handler takes it for one.
calledBackKey :: EffectKey
calledBackKey = EffectKey EffRecoil (-1)

-- | @formeChange(forme, effect)@ with the move as the effect (Gulp Missile, abilities.ts 1756, 1763: the line then has no @[from] ability:@), the forme by its species id.
-- (A function of its own: a binding in the head of 'runNative10i' would be built at every call.)
changeFormeByMove :: MonadEngine m => Dex -> Actor -> T.Text -> Eng m ()
changeFormeByMove dx holder name = forM_ (M.lookup name (dxSpeciesIx dx)) (\ns -> formeChange dx holder ns moveCause False)

-- | @pokemon.setSpecies(rawSpecies, source)@ (pokemon.ts 1409-1445, @isTransform@ false) as a function of the Pokemon: the species, @setType(species.types, true)@
-- (the stored types, and @addedType@ cleared: 1416, 2146), @weighthg@ (read from the species, whose weight 'Engine.Dex.spWeight' is), the stats from the new base
-- stats and the set's spread (@spreadModify@: 'Engine.Team.spreadStats'), both @baseStoredStats@ and @storedStats@, and @this.speed = this.storedStats.spe@.
-- The Pokemon already has HP (@if (!this.maxhp)@ does not run). @runEvent('ModifySpecies')@ has no listener.
setSpeciesMon :: Format -> Dex -> SetSpread -> Int -> Mon -> Mon
setSpeciesMon fmt dx spread ns m = setApparentType (-1) (knowType m) -- (`this.setType(species.types, true)` leaves `apparentType` the types; pokemon.ts 1417: `this.knownType = true`)
  { monSpecies = ns
  , monType1 = spType1 nsp
  , monType2 = spType2 nsp
  , monAddedType = -1
  , monBaseStoredStats = st
  , monStats = st
  , monSpeed = stSpe st
  }
  where
    nsp = speciesData dx ns
    st = snd (spreadStats fmt dx spread nsp)

-- | The set's spread of a Pokemon.
setSpreadOf :: Battle -> Actor -> SetSpread
setSpreadOf b (Actor p o) = sSetSpreads (sideOf p b) SV.! o

-- | @pokemon.updateMaxHp()@ (pokemon.ts 1530-1540): the base max HP of the species from the set (@statModify@, which has no @maxHP@ override), and when it differs the
-- HP keeps its distance from the maximum (at least 1, or 0 for a Pokemon with no HP). There is no Dynamax, so @baseMaxhp@ and @maxhp@ are 'monMaxHp'.
updateMaxHpMon :: Format -> Dex -> SetSpread -> Mon -> Mon
updateMaxHpMon fmt dx spread m
  | newMax == monMaxHp m = m
  | otherwise = m {monMaxHp = newMax, monHp = if monHp m <= 0 then 0 else max 1 (newMax - (monMaxHp m - monHp m))}
  where
    newMax = fst (spreadStats fmt dx spread (speciesData dx (monSpecies m)))

-- | The species part of @clearVolatile@ (pokemon.ts 1581, @this.setSpecies(this.baseSpecies)@), used where the engine clears a Pokemon's volatile state (a switch-out
-- and a faint): a non-permanent forme reverts, and the stored types, @addedType@, the stats and the cached speed are the base species' again. A Pokemon that is
-- already its base species takes the stats of @baseStoredStats@ (the same ones, so no recomputation); one that is not (after the faint path's @formeRegression@
-- moved @baseSpecies@) recomputes them from the set.
-- LATENT (10z), unreachable in singles: a Pokemon that wore a forme (so its @baseStoredStats@ are the forme's) and then transformed into its own base species takes the first
-- branch here, where Showdown recomputes the base species' stats; no legal Pokemon has both a non-permanent forme change and Transform or Imposter.
revertForme :: Format -> Dex -> SetSpread -> Mon -> Mon
revertForme fmt dx spread m
  | monSpecies m == monBaseSpecies m =
      setApparentType (-1) (knowType m) {monType1 = spType1 sp, monType2 = spType2 sp, monAddedType = -1, monStats = monBaseStoredStats m, monSpeed = stSpe (monBaseStoredStats m)}
  | otherwise = setSpeciesMon fmt dx spread (monBaseSpecies m) m
  where
    sp = speciesData dx (monSpecies m)

-- | @pokemon.formeChange(species, source, isPermanent)@ (pokemon.ts 1449-1528), the one engine path for every forme change (Ogerpon's Tera forme, Disguise's bust).
-- @source@ is the effect that causes it, 'Nothing' for the Tera forme (battle-actions.ts 2010-2014).
--
-- 1. 'setSpeciesMon' (1409-1445): the species, types, stats and speed.
-- 2. `isPermanent`: @baseSpecies = rawSpecies@, @updateMaxHp()@, and the @formeRegression@ flag of a Tera forme (@source@ null), which 'regressForme' reads from the species (a
--    battle-only Ogerpon forme). A non-permanent change stops after step 1 (the @-formechange@ log): 'clearVolatile' undoes it ('revertForme').
-- 3. `isPermanent && (!source || !['disguise', 'iceface'].includes(source.id))`: the new species' first ability replaces the ability through
--    @setAbility(ability, null, null, true)@ (pokemon.ts 1930-1968, the forme-change form): nothing for a Pokemon with no HP, the old ability's
--    @End@, a fresh state (the next effect order), the new ability's @Start@; then @baseAbility@ is that ability. Disguise's own change keeps the
--    ability, and a Tera forme change (no source) leaves an ability with the @cantsuppress@ flag (1509: Disguise), though @baseAbility@ still becomes the new one.
-- (The ability change is 9c's @setAbility@ in its @isFromFormeChange@ case.)
--
-- Every forme changed to so far has its base species' stats, so the recomputation changes nothing on the corpus (parity checks it).
formeChange :: MonadEngine m => Dex -> Actor -> Int -> Maybe EffectKey -> Bool -> Eng m ()
formeChange = formeChangeWith False

-- | 'formeChange' with the @message@ argument Showdown's call may give (pokemon.ts 1449: Relic Song's @'[msg]'@, the third field of the @-formechange@ line).
formeChangeWith :: MonadEngine m => Bool -> Dex -> Actor -> Int -> Maybe EffectKey -> Bool -> Eng m ()
formeChangeWith msg dx a ns source permanent = do
  b0 <- get
  let fmt = bFormat b0
      spread = setSpreadOf b0 a
  modify' (modifyMon a (setSpeciesMon fmt dx spread ns))
  -- pokemon.ts 1491-1500: a change that is not permanent says `-formechange`, with `[from] ability:` when an ability caused it, else the species the foe sees (an Illusion's)
  unless permanent $ emitB (\bF ->
    let mm = monOf bF a
        ab = [TFrom (Full (EAbility i)) | Just (EffectKey EffAbility i) <- [source]]
        shown
          | null ab, monIllusion mm >= 0 = maybe ns monSpecies (sMons (sideOf (playerOf a) bF) SV.!? monIllusion mm)
          | otherwise = ns
     in MFormeChange (identOf bF a) shown msg ab)
  when permanent $ do
    -- slice 10i. pokemon.ts 1478-1498: `if (!source) { this.formeRegression = true } else if (source.effectType === 'Item') { ...; this.formeRegression = true }`
    -- (the Tera formes, and the item formes of 10b; an ability's or a status's change sets none)
    let regression = case source of
          Nothing -> True
          Just (EffectKey EffItem _) -> True
          _ -> False
    maxBefore <- gets (monMaxHp . (`monOf` a))
    modify' (modifyMon a (\x -> updateMaxHpMon fmt dx spread (setFormeRegression (monFormeRegression x || regression) x {monBaseSpecies = ns})))
    -- pokemon.ts 1465-1468: `detailschange`, before `updateMaxHp()` (whose `-heal` follows)
    emitB (\bF -> MDetailsChange (identOf bF a) (detailsChangeOf dx bF a) [])
    -- pokemon.ts 1527 (@updateMaxHp@): `if (this.hp) this.battle.add('-heal', this, this.getHealth, '[silent]')` once the maximum changed
    bMax <- get
    when (monMaxHp (monOf bMax a) /= maxBefore && monHp (monOf bMax a) > 0) $
      emit (MHeal (identOf bMax a) (healthOf (monOf bMax a)) [TSilent])
    -- pokemon.ts 1484-1485: a change caused by a status (Shaymin-Sky frozen) adds `-formechange` after the details
    case source of
      Just (EffectKey EffStatus _) -> emitB (\bF -> MFormeChange (identOf bF a) ns False [])
      _ -> pure ()
    m <- gets (`monOf` a)
    let nsp = speciesData dx ns
        -- `source || !this.getAbility().flags['cantsuppress']` (1509): the Tera forme (no source) does not override a permanent ability (Disguise)
        keepsAbility = case source of
          Just (EffectKey EffAbility i) -> abilityId dx i `elem` ["disguise", "iceface"]
          Nothing -> False
          _ -> False
        keepsPermanent = isNothing source && maybe False cnCantSuppress (effectOf dx (EffectKey EffAbility (monAbility m)))
    unless keepsAbility $ forM_ (M.lookup (spAbility0 nsp) (dxAbilityIx dx)) $ \ab -> do
      -- (slice 9c's 'setAbility', its forme-change form: nothing without HP; the old ability's End, a fresh state, the new ability's Start)
      unless keepsPermanent (void (setAbility dx a ab Nothing Nothing True False))
      modify' (modifyMon a (\x -> x {monBaseAbility = ab}))
  -- pokemon.ts 1513-1516, for every forme change: `if (this.terastallized) { this.knownType = true; this.apparentType = this.terastallized; }`
  -- ('setSpeciesMon' left the apparent type unset: a Pokemon that transforms into this one copies it, pokemon.ts 1319)
  modify' (modifyMon a (\x -> if monTerastallized x then setApparentType (apparentCode (monTeraType x, noType)) x else x))

-- | slice 10x. ESCAPE HATCH: transform. @pokemon.transformInto(pokemon, effect)@ (pokemon.ts 1291-1405, gen 9), the user @self@ copying the target @tgt@. It fails (false, nothing
-- changes) when the target has fainted, when either has an Illusion (@illusion@ is set), when the target has a Substitute or is already transformed, when the user is, when the
-- target is Eternatus-Eternamax (no legal holder), when either is Terastallized and the target is Ogerpon or Terapagos, and when the user is Stellar. Else, in order:
--
-- 1. @setSpecies(species, effect, true)@ (1409-1445): the target's species, with its types, the stats of its base stats from the user's own set ('setSpeciesMon'), the cached
--    speed from those (@speed@ is not refreshed by the copy below, only by the next @updateSpeed@), but not @baseStoredStats@ (`if (!isTransform)`);
-- 2. @transformed@, the target's weight (the species' own: the Pokemon's weight is read from its species), the target's types, `pokemon.volatiles['roost'] ? typeWas :
--    getTypes(true, true)` (pokemon.ts 1315-1316; slice 10 codex): the stored types through the @Type@ event without Roost's filter, which @typeWas@ undoes, so the pair the
--    Arceus condition leaves ('monTypesBase': a plate's type, not the forme's own) and its @addedType@;
-- 3. the target's stats (all but HP), `timesAttacked`, and move slots with `min(5, pp)` for both PP and maximum, enabled and unused ('mtBaseMoves' keeps the user's slots as 'baseMoveSlotsOf' has them: a slot Mimic replaced is the original);
-- 4. the target's boosts; the crit volatiles (@dragoncheer@, @focusenergy@, @gmaxchistrike@, @laserfocus@) removed from the user and each one the target has added again
--    (Dragon Cheer's volatile is a doubles one, Laser Focus is Past; Gigantamax is not a Gen 9 mechanic);
-- 5. `setAbility(pokemon.ability, this, null, true, true)`: the old ability's @End@, the target's ability with a fresh state, its @Start@ unless it is the same ability;
-- 6. an Ogerpon or Terapagos copy cannot Terastallize (@canTerastallize = false@, 1399) while it still could.
--
-- The `-transform` log is not state. Gens 1 to 4's branches are not run.
transformInto :: MonadEngine m => Dex -> Actor -> Actor -> Maybe EffectKey -> Eng m Bool
transformInto dx self tgt _eff = do
  b <- get
  let m = monOf b self
      t = monOf b tgt
      tsp = speciesData dx (monSpecies t)
      baseSp = spBaseSpecies tsp
      fails =
        monFainted t || monIllusion m /= -1 || monIllusion t /= -1 || hasVolatileId CSubstitute t
          || monTransformed t || monTransformed m || spId tsp == "eternatuseternamax"
          || (baseSp `elem` ["Ogerpon", "Terapagos"] && (monTerastallized m || monTerastallized t))
          || isStellar dx m
  if fails
    then pure False
    else do
      let fmt = bFormat b
          spread = setSpreadOf b self
          slots = SV.map (\ms -> let pp = min 5 (mvPP (moveData dx (msMove ms))) in MoveSlot (msMove ms) pp pp False False) (monMoves t)
      modify' $ modifyMon self $ \x ->
        let x1 = setSpeciesMon fmt dx spread (monSpecies t) x
         in setApparentType (if monTerastallized x then apparentCode (monTeraType x, noType) else monApparentType t)
              {- (pokemon.ts 1319: `this.apparentType = pokemon.apparentType`; 1369-1372: a Terastallized user keeps its Tera type as the apparent type) -} $ (modTurn (\tn -> tn {mtTransformed = True, mtBaseMoves = baseMoveSlotsOf x, mtMimicMask = 0, mtTimesAttacked = monTimesAttacked t, mtHidden = mtHidden tn .&. complement 255}) (
                 -- pokemon.ts 1318, 1370: `this.knownType = this.isAlly(pokemon) && pokemon.knownType` (the target is the foe: false), then true again `if (this.terastallized)`
                 setReqFlag reqTypeUnknown (not (monTerastallized x)) x1))
              { monBaseStoredStats = monBaseStoredStats x
              , monType1 = fst (monTypesBase dx t), monType2 = snd (monTypesBase dx t), monAddedType = monAddedType t
              , monStats = monStats t, monMoves = slots, monBoosts = monBoosts t }
      -- gen >= 6: `removeVolatile` of the four crit volatiles, then `addVolatile` of each the target has
      modify' (modifyMon self (removeVolatile dx (fromEnum CFocusEnergy)))
      -- (`this.addVolatile(volatile)` with the running effect, Transform or Imposter, which makes the Start line `[silent]`: data/moves.ts 5992)
      when (hasVolatileId CFocusEnergy t) $ case _eff of
        Nothing -> void (addVolatileSrc dx self CFocusEnergy Nothing (Just (moveData dx (moveIxNamed dx "transform"))) moveCause)
        Just k -> void (addVolatileSrc dx self CFocusEnergy Nothing Nothing (Just k))
      -- pokemon.ts 1363-1367: `-transform`, the user, the target and, when an effect (Imposter) did it, `[from]` its full name, after the volatiles copied above
      emitB (\bF -> MTransform (identOf bF self) (identOf bF tgt) [TFrom e | Just k <- [_eff], Just e <- [causeFull bF k]])
      void (setAbility dx self (monAbility t) (Just self) Nothing True True)
      bAfter <- get
      when (baseSp `elem` ["Ogerpon", "Terapagos"] && not (sTeraUsed (sideOf (case self of Actor p _ -> p) bAfter))) $
        modify' (modifyMon self (modTurn (\tn -> tn {mtNoTera = True})))
      pure True

-- | slice 10x. ESCAPE HATCH: illusion's mask. @illusion.onBeforeSwitchIn(pokemon)@ (data/abilities.ts 2057-2071), run by @runEvent('BeforeSwitchIn', pokemon)@ (battle-actions.ts 187) once
-- the Pokemon is in slot 0 (@position@ 0): the disguise is cleared, then the last member of the side's party in slot order, down to slot 1, that has not fainted is the mask,
-- unless the holder is Terastallized and that member is Ogerpon or Terapagos (no mask at all: the loop breaks).
illusionBeforeSwitchIn :: Dex -> Actor -> Battle -> Battle
illusionBeforeSwitchIn dx a@(Actor p _) b = modifyMon a (modTurn (\tn -> tn {mtIllusion = mask})) b
  where
    s = sideOf p b
    m = monOf b a
    n = U.length (sSlots s)
    candidates = [o | i <- [n - 1, n - 2 .. 1], let o = sSlots s U.! i, not (monFainted (sMons s SV.! o))]
    mask = case candidates of
      (o : _) | not (monTerastallized m) || spBaseSpecies (speciesData dx (monSpecies (sMons s SV.! o))) `notElem` ["Ogerpon", "Terapagos"] -> o
      _ -> -1

-- | @battle.heal@ + @Pokemon.heal@: restore up to max HP; nothing for 0, or at full HP, or when fainted.
healMon :: Actor -> Int -> Battle -> Battle
healMon a amount b
  | amount <= 0 || monHp m <= 0 || monHp m >= monMaxHp m = b
  | otherwise = modifyMon a (\x -> x {monHp = min (monMaxHp x) (monHp x + amount)}) b
  where
    m = monOf b a

-- | @battle.damage@ / @spreadDamage@ (battle.ts 2107-2214, 2252-2260) for one target: the one path of every damage that Showdown deals
-- through them. @source@ is the Pokemon that deals it, @mv@ the move when the effect is one ('moveCause'; the event's move argument),
-- @cause@ the damaging effect (Showdown's @effect@: a move, a status, an item, an ability, a hazard or weather, 'EffRecoil'), which
-- the handlers read as 'cEffect'. Showdown's @null@ effect falls back to @this.effect@, the effect running the event; the caller
-- resolves it.
--
-- 1. no HP: 0, nothing happens; not in play: Showdown returns @false@, here 'Nothing';
-- 2. a damage other than 0 is at least 1;
-- 3. a Weather effect needs @target.runStatusImmunity(effect.id)@ (@weather immunity@: 0, nothing happens);
-- 4. @runEvent('Damage', target, source, effect, damage, true)@: a handler returns the new damage, or a falsy value (@damage event
--    failed@: 'Nothing'); the result is clamped to at least 1 again unless 0;
-- 5. @Pokemon.damage@ ('applyDamage'), which queues the faint.
--
-- Returns the damage dealt (at most the HP the target had), 'Nothing' where Showdown returns @false@ or the event fails. The drain
-- heal and the @-damage@ log of @spreadDamage@ are the caller's (the hit path heals; the engine does not log). @directDamage@ (Struggle's
-- recoil, Substitute's cost) runs no Damage event and calls 'applyDamage' itself.
-- @onEffect@ (the @true@ argument) lets the damaging effect's own @onDamage@ run too: only a move is looked up (False Swipe's and Hold Back's: the events of the move spec),
-- and no other effect that deals damage has an @onDamage@.
-- slice 10 base: @pokemon.hurtThisTurn@ (battle.ts 2155) is written. @source.lastDamage@ (2156) is not in the state: nothing in data/*.ts reads it.
{-# INLINABLE damageMon #-}
damageMon :: MonadEngine m => Dex -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Int -> Eng m (Maybe Int)
damageMon = damageMonWith Nothing

-- | 'damageMon' with the tags of its @-damage@ line given, for an effect that is none of the engine's keys (Disguise's: the Pokemon species `Mimikyu-Busted`).
{-# INLINABLE damageMonWith #-}
damageMonWith :: MonadEngine m => Maybe [Tag] -> Dex -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> Int -> Eng m (Maybe Int)
damageMonWith tagsOver dx target source mv cause amount0 = do
  b <- get
  let m = monOf b target
  if monHp m <= 0
    then pure (Just 0)
    else
      if not (monActive m)
        then pure Nothing
        else do
          let amount1 = if amount0 == 0 then 0 else max 1 amount0
          immune <- case cause of
            Just key@(EffectKey EffWeather _) | Just cn <- effectOf dx key -> not <$> runStatusImmunity dx target (cnId cn)
            _ -> pure False
          if immune
            then pure (Just 0)
            else do
              r <- runEventFull dx False True cause EvDamage target source mv (RInt amount1)
              let result = case r of
                    RInt v -> Just v
                    _ | relayTruthy r -> Just amount1
                    _ -> Nothing
              case result of
                Nothing -> pure Nothing
                Just v -> do
                  let requested = if v == 0 then 0 else max 1 v
                      dealt = min requested (monHp m)
                  modify' (applyDamage target source cause requested)
                  -- slice 10 base. battle.ts 2154-2155: `retVals[i] = targetDamage = target.damage(...); if (targetDamage !== 0) target.hurtThisTurn = target.hp`
                  when (dealt /= 0) (modify' (modifyMon target (modTurn (\tn -> tn {mtHurtThisTurn = max 0 (monHp m - dealt)}))))
                  -- battle.ts 2160-2176: the `-damage` line, after the damage is dealt, whatever it was (a damage of 0 is logged too); its tags follow the effect
                  bD <- get
                  emit (MDamage (identOf bD target) (healthOf (monOf bD target)) (fromMaybe (damageTags dx bD target source mv cause) tagsOver))
                  pure (Just dealt)

-- | @battle.directDamage(damage, target, source, effect)@ (battle.ts 2216-2260), for the effects that run no Damage event (Belly Drum, Curse's cost, Substitute,
-- Shed Tail, Clangorous Soul, Fillet Away): nothing for a Pokemon with no HP or a damage of 0, else 'applyDamage' and a plain @-damage@ line.
directDamage :: MonadEngine m => Actor -> Maybe Actor -> Maybe EffectKey -> Int -> Eng m ()
directDamage = directDamageWith []

-- | 'directDamage' with the tags the line carries: Struggle's recoil writes @[from] recoil@ (battle.ts 2263-2266).
directDamageWith :: MonadEngine m => [Tag] -> Actor -> Maybe Actor -> Maybe EffectKey -> Int -> Eng m ()
directDamageWith tags a src eff d = do
  b0 <- get
  when (monHp (monOf b0 a) > 0 && d > 0) $ do
    modify' (applyDamage a src eff d)
    bD <- get
    emit (MDamage (identOf bD a) (healthOf (monOf bD a)) tags)

-- | The tags of the @-damage@ line that @spreadDamage@ adds (battle.ts 2159-2176) for the damage a Pokemon took from an effect. @mv@ is the move when the effect is one.
--
-- A binding move's damage names the move that trapped (@partiallytrapped@: `target.volatiles['partiallytrapped'].sourceEffect.fullname`, kept in the volatile's
-- 'esB', see 'trapMoveOf') and is marked @[partiallytrapped]@; confusion (`confused`) writes @confusion@; a move's own damage has no tag; recoil is @Recoil@ and
-- a crash the id of the move (@[from] highjumpkick@: the effect is the move's @Condition@, whose name Showdown writes as its id); any other effect is written
-- with its full name, and @[of]@ names the source when it is another Pokemon or the effect is an ability.
damageTags :: Dex -> Battle -> Actor -> Maybe Actor -> Maybe MoveData -> Maybe EffectKey -> [Tag]
damageTags _dx b target source mv cause = case cause of
  _ | Just m <- mv, mvId m == "confused" -> [TFrom (Bare (ECond CConfusion))]
  Just (EffectKey EffVolatile i)
    | i == fromEnum CPartiallyTrapped -> [TFrom (maybe (Bare (ECond CPartiallyTrapped)) (Full . EMove) (trapMoveOf (monOf b target))), TPartiallyTrapped]
  Just (EffectKey EffMove _) -> []
  Just (EffectKey EffRecoil _) -> [TFrom (Literal LRecoilCap)]
  Just (EffectKey EffCrash ix) -> [TFrom (Literal (LMoveId ix))]
  Just k | Just e <- effectNameOf k -> TFrom e : [TOf (identOf b s) | Just s <- [source], s /= target || isAbilityKey k]
  _ -> []
  where
    isAbilityKey (EffectKey k _) = k == EffAbility

-- | The move that put a Pokemon in a binding trap (`effectState.sourceEffect` of @partiallytrapped@), packed above the bound divisor in the volatile's 'esB'
-- (the divisor is the low 4 bits; the move's index plus 1 the rest).
trapMoveOf :: Mon -> Maybe Int
trapMoveOf m = case [esB st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum CPartiallyTrapped] of
  (v : _) | v `shiftR` 4 > 0 -> Just ((v `shiftR` 4) - 1)
  _ -> Nothing

-- | @Pokemon.damage(d, source, effect)@ / @faint(source, effect)@: reduce HP and queue the faint, with that source and effect, when it reaches zero
-- (a Pokemon already fainted or queued is not queued again, pokemon.ts 1604).
applyDamage :: Actor -> Maybe Actor -> Maybe EffectKey -> Int -> Battle -> Battle
applyDamage a src eff d b
  | monHp m <= 0 || d <= 0 = b
  | monHp m - d <= 0 =
      (modifyMon a (\x -> x {monHp = 0, monSwitchFlag = NoSwitch, monFaintQueued = True}) b)
        {bFaintQueue = if monFainted m || monFaintQueued m then bFaintQueue b else SV.snoc (bFaintQueue b) (FaintEntry a src eff)}
  | otherwise = modifyMon a (\x -> x {monHp = monHp x - d}) b
  where
    m = monOf b a

-- | @battle.resolveFaints@ (battle.ts 2562-2660), gen 5+ path: faint everything in the faint queue, then optionally check for a winner. Arguments:
-- @checkWinIfNoFaints@, @checkWin@.
--
-- slice 9c: the queue is read as the loop runs, as Showdown's @while (this.faintQueue.length)@ does: a faint that queues another (Destiny Bond's @Faint@ handler)
-- is processed in the same call, after the entries already there. For each entry that has not fainted: the Pokemon is counted (`pokemonLeft--`,
-- `totalFainted++`), `runEvent('Faint', pokemon, faintData.source, faintData.effect)` runs (gen >= 5, before the @End@ events), then the ability and item @End@ events and
-- @clearVolatile@; when the queue is no shorter than before the entry was taken, a faint was queued and the win check is forced (`checkWin = true`). The win check and
-- @AfterFaint@ use the last entry taken (`faintData`), and @AfterFaint@'s length is the queue's when the call began.
resolveFaints :: MonadEngine m => Dex -> Bool -> Bool -> Eng m ()
resolveFaints dx checkWinIfNoFaints checkWin' = do
  b <- get
  when (bResult b == Ongoing) $
    case SV.toList (bFaintQueue b) of
      [] -> when checkWinIfNoFaints (void (checkWin Nothing))
      entries -> do
        (lastEntry, forced) <- faintLoop Nothing False
        ended <- case lastEntry of
          Just fd | checkWin' || forced -> checkWin (Just (feTarget fd))
          _ -> pure False
        -- slice 8d, battle.ts 2652-2656: `if (checkWin && this.checkWin(faintData)) return true; if (faintData && length)
        -- this.runEvent('AfterFaint', faintData.target, faintData.source, faintData.effect, length)`.
        unless ended $ forM_ lastEntry $ \fd ->
          void (runEventEff dx (feEffect fd) EvAfterFaint (feTarget fd) (feSource fd) Nothing (RInt (length entries)))
  where
    faintLoop lastEntry forced = do
      bb <- get
      case SV.uncons (bFaintQueue bb) of
        Nothing -> pure (lastEntry, forced)
        Just (fd, rest) -> do
          let left = SV.length (bFaintQueue bb) -- `faintQueueLeft`
              a@(Actor p fo) = feTarget fd
          modify' (\x -> x {bFaintQueue = rest})
          m <- gets (\x -> monOf x a)
          if monFainted m
            then faintLoop (Just fd) forced
            else do
              -- battle.ts 2599: `this.add('faint', pokemon)`, before `pokemonLeft--`
              emit (MFaint (identOf bb a))
              modify' (modifySide p (\s -> if sLeft s > 0 then s {sLeft = sLeft s - 1} else s))
              -- slice 8b. battle.ts 2601: `if (pokemon.side.totalFainted < 100) pokemon.side.totalFainted++`, right after pokemonLeft
              modify' (modifySide p (\s -> if sTotalFainted s < 100 then s {sTotalFainted = sTotalFainted s + 1} else s))
              -- slice 9c. battle.ts 2599-2600: `if (this.gen >= 5 && !faintData.faintEventDone) this.runEvent('Faint', pokemon, faintData.source, faintData.effect)`
              void (runEventEff dx (feEffect fd) EvFaint a (feSource fd) Nothing RNone)
              -- singleEvent('End', ability) and singleEvent('End', item) (battle.ts 2605-2606), before the volatiles go
              endAbilityAndItem dx a False
              -- pokemon.clearVolatile(false) resets the stat stages, the volatiles and the cached speed (setSpecies)
              -- slice 8e: `setSpecies(baseSpecies)` (pokemon.ts 1581) also gives back the species' types (Libero and Protean's setType)
              -- slice 9 base: and the per-turn state, 'clearVolatileTurnState' (move results, attackedBy, newlySwitched, hurtThisTurn, volatileStaleness); `delete this.itemState.started` (1579): 'clearItemStarted'
              -- (what happens to the Pokemon after this point in the same action is not undone: a hit that knocked it out is followed by `gotAttacked` (battle-actions.ts 1055), the end of its own move by
              -- `moveThisTurnResult` (438), Relic Song by a forme change; Showdown leaves those fields set too)
              -- slice 10 base: pokemon.ts 1581, `setSpecies(baseSpecies)` ('revertForme'), after the faint path's `baseSpecies = set.species` ('regressForme'); then
              -- battle.ts 2618-2623, for a `formeRegression` Pokemon: `updateMaxHp()` (the Pokemon has no HP, so only the maximum can change)
              removeLinkedVolatiles dx a -- slice 10g: pokemon.ts 1548-1552
              bF <- get
              let fmtF = bFormat bF
                  spreadF = setSpreadOf bF a
                  regressed = monFormeRegression (monOf bF a) -- (slice 10i: `if (pokemon.formeRegression)` of battle.ts 2618)
              -- slice 10x: `pokemon.illusion = null` (battle.ts 2614)
              -- speed pass 2: the volatiles and the ability change, so the Pokemon's stored event mask is recomputed at the end of the composition
              modify' (modifyMon a (refreshMonHeard dx . (if regressed then updateMaxHpMon fmtF dx spreadF else id) . modTurn (\tn -> tn {mtIllusion = -1}) . clearVolatileTurnState . clearItemStarted dx . revertForme fmtF dx spreadF . regressForme dx . \mm -> mm
                { monBoosts = noBoosts
                , monVolatiles = SV.empty
                , monLastMove = -1 -- slice 7c: clearVolatile's `this.lastMove = null` (pokemon.ts 1563)
                , monLastMoveUsed = -1 -- slice 10 base: `this.lastMoveUsed = null` (1565)
                , monLastMoveUsedType = noType
                , monFainted = True
                , monActive = False
                , monTerastallized = False -- delete pokemon.terastallized (battle.ts 2617)
                }))
              -- slice 10 base. battle.ts 2625: `pokemon.side.faintedThisTurn = pokemon`
              -- battle.ts 2618-2622: a Pokemon with `formeRegression` is back to its set's species: `detailschange`, `[silent]`, unless it was wearing an Illusion
              when (regressed && monIllusion m < 0) $ emitB (\bR -> MDetailsChange (identOf bR a) (updatedDetails dx (monOf bR a)) [TSilent])
              modify' (modifySide p (\s -> s {sFaintedThisTurn = fo}))
              -- `if (this.faintQueue.length >= faintQueueLeft) checkWin = true` (battle.ts 2635-2639)
              after <- gets (SV.length . bFaintQueue)
              faintLoop (Just fd) (forced || after >= left)

-- | The formeRegression branch of the faint path (battle.ts 2607-2611, 2618-2623) and @clearVolatile@'s @ability = baseAbility@
-- and @setSpecies(baseSpecies)@ (pokemon.ts 1544, 1581), for a Pokemon that fainted. A Pokemon in a Tera forme (a battle-only
-- Ogerpon forme: @formeRegression@ is set by its permanent Tera forme change; it is read from the species, as no other forme sets it yet) has its
-- @baseSpecies@ set back to the set's species (the forme's @battleOnly@) and its @baseAbility@ to the set's ability; its species, stats and ability follow
-- ('revertForme' and the ability here).
regressForme :: Dex -> Mon -> Mon
regressForme dx m
  -- slice 10i and 10x: `pokemon.formeRegression && !pokemon.transformed` (battle.ts 2607): the flag 'formeChange' sets (Ogerpon's and Terapagos's Tera formes, Morpeko's
  -- Terastallization, the item formes). The set's species is the base species' battle-only name (`this.dex.species.get(pokemon.set.species)`)
  | monFormeRegression m && not (monTransformed m) =
      -- (slice 10c: the ability goes back through 'revertAbility', so the Embody Aspect state of the Tera forme does not outlive it as a Cud Chew memory)
      revertAbility (setFormeRegression False m) { monBaseSpecies = M.findWithDefault (monBaseSpecies m) (spBattleOnly sp) (dxSpeciesIx dx)
        , monBaseAbility = monSetAbility m }
  | otherwise = revertAbility m
  where
    sp = speciesData dx (monBaseSpecies m)

-- | @clearVolatile@'s `delete this.itemState.started` (pokemon.ts 1579), for a switch-out and a faint. The only effect state that sets @started@ is Booster Energy's (@esA@ is 1 once it has started, -1 when the key is absent, and 0 for a battle built from a description that says `started: false`; data/items.ts 641-646);
-- `delete this.abilityState.started` (1578) has nothing to delete, no ability sets the key. A Pokemon that comes in gets a fresh item state (battle-actions.ts 186), so the flag is
-- not read again, but a Pokemon out of play must not hold it.
clearItemStarted :: Dex -> Mon -> Mon
clearItemStarted dx m
  | monItem m == dxItBoosterenergy dx && esA (monItemState m) == 1 = m {monItemState = (monItemState m) {esA = -1}} -- (-1: the key is absent, 'Engine.State.EffectState')
  | otherwise = m

-- | slice 10c. @clearVolatile@'s `this.ability = this.baseAbility` (pokemon.ts 1544), for a switch-out and a faint. It keeps the ability state object, whose keys are those of the
-- ability that Skill Swap or Worry Seed put there; the base ability reads none of them (Cud Chew's `berry`, Berserk's `checkedBerserk`, Gluttony's `gluttony` are different keys),
-- but the engine's state has two numbers that every ability shares, so a reverted ability starts from a fresh state (its effect order stays). An ability that never changed keeps
-- its own state (Cud Chew's berry outlives a switch-out).
revertAbility :: Mon -> Mon
revertAbility m
  | monAbility m /= monBaseAbility m = m {monAbility = monBaseAbility m, monAbilityState = noEffectState {esOrder = esOrder (monAbilityState m)}}
  | otherwise = m

-- | @battle.checkWin@: end the battle if a side has no Pokemon left. Returns whether it ended.
checkWin :: MonadEngine m => Maybe Actor -> Eng m Bool
checkWin faint = do
  b <- get
  let left p = sLeft (sideOf p b)
  if left P1 == 0 && left P2 == 0
    then win (fmap (\(Actor p _) -> p) faint) >> pure True
    else case [p | p <- [P1, P2], left (other p) == 0] of
      (p : _) -> win (Just p) >> pure True
      [] -> pure False

-- | @battle.win@: end the battle with a winner, or a tie when 'Nothing'.
win :: MonadEngine m => Maybe Player -> Eng m ()
win w = do
  b <- get
  when (bResult b == Ongoing) $ do
    -- battle.ts 1543-1549: `this.add('')`, then `win <name>` or `tie`
    emit MBlank
    emit (maybe MTie MWin w)
    modify' (\bb -> bb {bResult = maybe Tied Won w, bRequest = ReqNone})

-- ---------------------------------------------------------------------------
-- slice 10g: trapping, side guards, rooms, weather suppression, the wind abilities

-- | @'wonderroom' in this.battle.field.pseudoWeather@ (pokemon.ts 590, 627).
wonderRoomActive :: Dex -> Battle -> Bool
wonderRoomActive dx b = case knownId (dxFcWonderroom dx) of
  Just i -> SV.any (\(CondEntry j _) -> j == i) (fPseudo (bField b))
  Nothing -> False

-- | @pokemon.addVolatile(status, source, sourceEffect, linkedStatus)@ (pokemon.ts 1993-2045) with a linked status (Mean Look, Spirit Shackle: @'trapped'@ linked to
-- @'trapper'@), the move being the source effect. `if (linkedStatus && source && !source.hp) return false` comes after the target's own HP test. When the volatile
-- is newly added: the source gets the linked volatile (`source.addVolatile(linkedStatus, this, sourceEffect)`) unless it has it, each pointing at the other
-- (@linkedPokemon@, in the volatile's 'esB' as an 'actorCode'; @linkedStatus@ is implied by the condition).
-- (Baton Pass's copy of volatiles, pokemon.ts 1269-1281, skips `trapped` and `trapper`: both are @noCopy@, so the linked-volatile branch is never reached: 'Engine.Turn.copyVolatileFrom'.)
-- `source.volatiles[linkedStatus].linkedPokemon.push(this)` (the source already has the linked volatile) would make a list of two; singles has one foe in play at a
-- time, and a foe that leaves, faints or is replaced takes its link away first ('removeLinkedVolatiles'), so the list never holds more than one.
addVolatileLinked :: MonadEngine m => Dex -> Actor -> CondId -> Actor -> Maybe MoveData -> CondId -> Eng m Bool
addVolatileLinked dx a c src mv linked = do
  b <- get
  if monHp (monOf b a) <= 0 || monHp (monOf b src) <= 0
    then pure False
    else do
      r <- addVolatileSrc dx a c (Just src) mv moveCause
      when r $ do
        b1 <- get
        when (isNothing (effectState (monOf b1 src) (EffectKey EffVolatile (fromEnum linked)))) $ do
          void (addVolatileSrc dx src linked (Just a) mv moveCause)
          setLink src linked a
        setLink a c src
      pure r
  where
    -- `this.volatiles[status].linkedPokemon = [source]`
    setLink x cid partner = modify' (modifyMon x (\m -> case effectState m (EffectKey EffVolatile (fromEnum cid)) of
      Just st -> setEffectState (EffectKey EffVolatile (fromEnum cid)) st {esB = actorCode partner} m
      Nothing -> m))

-- | @pokemon.removeLinkedVolatiles@ for each linked volatile of the Pokemon (pokemon.ts 1548-1552, in @clearVolatile@; 2070-2081): the linked Pokemon's side of the link goes
-- (`splice` empties its list, so `removeVolatile(linkedStatus)`: only for one with HP). The volatile holds one linked Pokemon at most (see 'addVolatileLinked').
removeLinkedVolatiles :: Monad m => Dex -> Actor -> Eng m ()
removeLinkedVolatiles dx a = do
  m <- gets (`monOf` a)
  forM_ (SV.toList (monVolatiles m)) $ \(Volatile i st) ->
    when (esB st >= 0 && (i == fromEnum CTrapped || i == fromEnum CTrapper)) $ do
      let partner = codeActor (esB st)
          linkedI = if i == fromEnum CTrapped then fromEnum CTrapper else fromEnum CTrapped
      modify' (\bb -> if monHp (monOf bb partner) > 0 then modifyMon partner (removeVolatile dx linkedI) bb else bb)

-- | The Outrage reset of the side guards and the protect family (data/moves.ts 1015-1021): `const lockedmove = source.getVolatile('lockedmove'); if (lockedmove) { if
-- (source.volatiles['lockedmove'].duration === 2) delete source.volatiles['lockedmove'] }`, with no End event.
lockedMoveReset :: Monad m => Dex -> Actor -> Eng m ()
lockedMoveReset dx src = do
  m <- gets (`monOf` src)
  case effectState m (EffectKey EffVolatile (fromEnum CLockedMove)) of
    Just st | esDuration st == 2 -> modify' (modifyMon src (removeVolatile dx (fromEnum CLockedMove)))
    _ -> pure ()

-- | The handlers of slice 10g (data/abilities.ts and data/moves.ts; the line is given at each). The move bodies that run at a call site ('moveTry', 'moveTryImmunity',
-- 'moveStatusTryHit', 'moveTryHit', 'moveFieldHit', 'moveSideHit', 'moveOwnHitResult', 'moveSecondaryHit', 'basePowerCallback', 'singleMoveEvent') are not here.
runNative10g :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative10g dx n !c relay = do
  b <- get
  let holder = cHolder c
      m = monOf b holder
      keep = pure (Res Keep (cMod c))
      returning o = pure (Res o (cMod c))
      key = cKey c
      setState f = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) key (f st) bb) (ownerState bb (cOwner c) key))
      myState = ownerState b (cOwner c) key
      -- `source` of an @addVolatile@ with none given is the Pokemon itself (pokemon.ts 1998)
      source = fromMaybe holder (cSource c)
      tailwind = knownIds [dxFcTailwind dx]
      -- `pokemon.side.sideConditions['tailwind']`
      tailwindOn = any (\i -> isJust (ownerState b (OwnSide (playerOf holder)) (EffectKey EffSideCond i))) tailwind
      -- `sideCondition.id === 'tailwind'` of @SideConditionStart@ (the condition is the event's effect)
      tailwindStart = case cEffect c of
        Just (EffectKey EffSideCond i) -> i `elem` tailwind
        _ -> False
      windMove = maybe False (moveHasFlag FlWind . mvRule) (cMove c)
      isMoveEffect = case cEffect c of
        Just (EffectKey EffMove _) -> True
        _ -> False
      -- `effect.effectType === 'Move' && effect.infiltrates`
      infiltrating = isMoveEffect && maybe False mvInfiltrates (cMove c)
      lastIsStruggle x = monLastMove x >= 0 && isMove (moveData dx (monLastMove x)) (dxMvStruggle dx)
  case n of
    -- airlock.onSwitchIn and onStart, cloudnine's (data/abilities.ts 90-100, 543-553): `pokemon.abilityState.ending = false`, then `this.eachEvent('WeatherChange', this.effect)`
    -- (slice 10 codex: the effect is passed, 'eachEventFx': Ice Face's handler reads its `suppressWeather`; no other WeatherChange handler reads it). onEnd: `ending = true` first. The state's 'esA' is `ending`
    -- (Neutralizing Gas's is the same key), which 'suppressingWeather' reads.
    NWeatherSuppressSwitchIn -> do
      emit (MAbility (identOf b holder) [abilityBare dx (let EffectKey _ i = key in i)] []) -- (abilities.ts 93, 546: the line, then onStart's body)
      modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 0}}))
      eachEventFx dx (Just key) EvWeatherChange
      keep
    NWeatherSuppressStart -> do
      modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 0}}))
      eachEventFx dx (Just key) EvWeatherChange
      keep
    NWeatherSuppressEnd -> do
      modify' (modifyMon holder (\x -> x {monAbilityState = (monAbilityState x) {esA = 1}}))
      eachEventFx dx (Just key) EvWeatherChange
      keep
    -- klutz.onStart(pokemon) (data/abilities.ts 2279-2281): `this.singleEvent('End', pokemon.getItem(), pokemon.itemState, pokemon)`. `singleEvent` itself refuses an ignored
    -- item (battle.ts 614: only Start, TakeItem and SetAbility are exempt), and Klutz makes its holder's item ignored unless the item has `ignoreKlutz`
    NKlutzStart -> do
      when (monItem m /= noItem) (void (singleEvent dx EvEnd (EffectKey EffItem (monItem m)) (OwnMon holder) Nothing Nothing RNone))
      keep
    -- dryskin.onWeather(target, source, effect) (data/abilities.ts 1098-1106): `target.effectiveWeather() !== effect.id` returns (the effect is the weather whose residual runs
    -- the event: the field's); rain (or Primordial Sea) `this.heal(target.baseMaxhp / 8)` (the event's target, no source, the ability as the effect), sun (or Desolate Land)
    -- `this.damage(target.baseMaxhp / 8, target, target)`
    NDrySkinWeather -> do
      let cur = fWeather (bField b)
          eighth = max 1 (monMaxHp m `quot` 8)
      when (cur /= noCond && effectiveWeatherOf dx b holder == Just cur) $
        if cur `elem` knownIds [dxFcRaindance dx, dxFcPrimordialsea dx]
          then void (battleHeal dx holder Nothing Nothing (Just key) eighth)
          else when (cur `elem` knownIds [dxFcSunnyday dx, dxFcDesolateland dx]) (void (damageMon dx holder (Just holder) Nothing (Just key) eighth))
      keep
    -- shadowtag.onFoeTrapPokemon(pokemon) (data/abilities.ts 4157-4162): `!pokemon.hasAbility('shadowtag') && pokemon.isAdjacent(this.effectState.target)` -> `pokemon.tryTrap(true)`;
    -- arenatrap (196-201): `isAdjacent`, then `pokemon.isGrounded()`; magnetpull (2517-2521): `pokemon.hasType('Steel') && pokemon.isAdjacent(...)`. The holder is the
    -- foe's ability, the event's target the Pokemon trapped. `isAdjacent` (pokemon.ts 2050-2054) is, with at most two active Pokemon a side, "neither has fainted".
    -- The trap is hidden (@trapped = 'hidden'@: 'tryTrapWith'), and both truthy values stop a switch (side.ts 996).
    -- (Shed Shell's @onTrapPokemon@ (priority -10) clears the trap this event made: its handler sorts after these (priority 0).)
    NFoeTrapPokemon -> do
      let victim = cTarget c
          vm = monOf b victim
          adjacent = not (monFainted m) && not (monFainted vm)
          ability = case key of EffectKey _ i -> abilityId dx i
          traps = case ability of
            "shadowtag" -> not (hasAbility dx b victim (dxAbShadowtag dx)) && adjacent
            "arenatrap" -> adjacent && isGrounded dx b victim
            "magnetpull" -> hasTypeId dx (dxTySteel dx) vm && adjacent
            _ -> False
      when traps (void (tryTrapWith True dx victim))
      keep
    -- onFoeMaybeTrapPokemon(pokemon, source) (4163-4174, 202-209, 2522-2528), run by `runEvent('MaybeTrapPokemon', pokemon)` with no source, so @source@ is the ability's holder (@effectState.target@):
    -- @!pokemon.isAdjacent(source)@ (neither has fainted) stops it, then `pokemon.maybeTrapped = true` under the ability's own condition (Shadow Tag: the victim has not Shadow Tag; Arena
    -- Trap: `pokemon.isGrounded(!pokemon.knownType)`; Magnet Pull: `!pokemon.knownType || pokemon.hasType('Steel')`) ('maybeTrapGuard')
    NFoeMaybeTrapPokemon -> do
      let victim = cTarget c
          ability = case key of EffectKey _ i -> i
      when (not (monFainted m) && maybeTrapGuard dx b ability victim) (modify' (modifyMon victim (setReqFlag reqMaybeTrapped True)))
      keep
    -- windpower.onDamagingHit(damage, target, source, move) (data/abilities.ts 5512-5517), order 1: `if (move.flags['wind']) target.addVolatile('charge')` (the event's source, the ability
    -- as the effect); onSideConditionStart(side, source, sideCondition) (5518-5523): `pokemon = this.effectState.target`; Tailwind gives it `charge`
    -- (The charge volatile's bodies, the Electric doubling, its removal and its duration, are 10f's.)
    NWindPowerDamagingHit -> do
      when windMove (void (addVolatileSrc dx holder CCharge (cSource c) Nothing (Just key)))
      keep
    NWindPowerSideStart -> do
      when tailwindStart (void (addVolatileSrc dx holder CCharge (cSource c) Nothing (Just key)))
      keep
    -- windrider.onStart(pokemon) (data/abilities.ts 5531-5535): `if (pokemon.side.sideConditions['tailwind']) this.boost({atk: 1}, pokemon, pokemon)`; onTryHit(target, source, move)
    -- (5536-5543): `target !== source && move.flags['wind']` -> `this.boost({atk: 1}, target, target)` (the log of a failed boost aside), null; onSideConditionStart
    -- (5544-5549): the same boost when the condition is Tailwind. The boost's effect is the running ability.
    NWindRiderStart -> do
      when tailwindOn (void (boostMon dx (Just holder) Nothing (Just key) holder [(BAtk, 1)]))
      keep
    NWindRiderTryHit -> case cSource c of
      Just src | src /= holder, windMove -> do
        done <- boostMon dx (Just holder) Nothing (Just key) holder [(BAtk, 1)]
        unless done (immuneFrom c holder)
        returning stop
      _ -> keep
    NWindRiderSideStart -> do
      when tailwindStart (void (boostMon dx (Just holder) Nothing (Just key) holder [(BAtk, 1)]))
      keep
    -- trapped.onTrapPokemon(pokemon) (data/conditions.ts 212-214): `pokemon.tryTrap()`
    NTrappedTrap -> void (tryTrap dx holder) >> keep
    -- noretreat.condition.onStart(pokemon) (data/moves.ts 12809-12812): `if (!pokemon.addVolatile('trapped')) return false` (the event's source, the user, and the volatile as the effect:
    -- `this.battle.event.source`, `this.battle.effect`); a falsy result takes the volatile away again ('addVolatileSrc')
    NNoRetreatStart -> do
      ok <- addVolatileSrc dx holder CTrapped (cSource c) Nothing (Just key)
      if ok then keep else returning stop
    -- perishsong.condition.onEnd(target) (data/moves.ts 13271-13274): `target.faint()`: no source, no effect
    -- (`this.add('-start', target, 'perish0')` comes before the faint, data/moves.ts 13270)
    NPerishSongEnd -> emit (MStart' (identOf b holder) [Literal (LPerish 0)] []) >> modify' (faintMon holder Nothing Nothing) >> keep
    -- perishsong.condition.onResidual(pokemon) (13276-13279): `this.add('-start', pokemon, `perish${duration}`)`, the duration after the Residual event counted it down
    NPerishSongResidual -> emit (MStart' (identOf b holder) [Literal (LPerish (maybe 0 esDuration myState))] []) >> keep
    -- yawn.condition.onStart(target, source): `this.effectState.source` is set by addVolatile (the user): the state's 'esA' as an 'actorCode'; onEnd(target) (21177-21180):
    -- `target.trySetStatus('slp', this.effectState.source)`, the volatile being the effect (`this.battle.effect`), which Safeguard and Misty Terrain's handlers read
    NYawnStart -> setState (\st -> st {esA = actorCode source}) >> keep
    NYawnEnd -> do
      let src = case myState of
            Just st | esA st >= 0 -> Just (codeActor (esA st))
            _ -> Nothing
      void (trySetStatusFx dx holder Slp src (Just key))
      keep
    -- torment.condition.onDisableMove(pokemon) (data/moves.ts 19733-19735): `if (pokemon.lastMove && pokemon.lastMove.id !== 'struggle') pokemon.disableMove(pokemon.lastMove.id)`:
    -- the slot of that move (by id)
    NTormentDisable -> do
      let lm = monLastMove m
      when (lm >= 0 && not (lastIsStruggle m)) $
        modify' (modifyMon holder (disableSlots ((== lm) . msMove))) -- slice 10z: as Disable's
      keep
    -- uproar.condition.onResidual(target) (data/moves.ts 20243-20252), order 28 subOrder 1: Throat Chop (`target.volatiles['throatchop']`) removes the volatile (`removeVolatile`: its End
    -- logs) and returns; a last move of Struggle `delete`s it (no End)
    NUproarResidual -> do
      if hasVolatileId CThroatChop m
        then void (removeVolatileEnd dx holder CUproar)
        else do
          when (lastIsStruggle m) (modify' (modifyMon holder (removeVolatile dx (fromEnum CUproar))))
          -- (data/moves.ts 20252: `this.add('-start', target, 'Uproar', '[upkeep]')`, after the Struggle `delete` that does not return)
          emit (MStart' (identOf b holder) [effText dx "Uproar"] [TUpkeep])
      keep
    -- uproar.condition.onAnySetStatus(status, pokemon) (20257-20266): `status.id === 'slp'` -> null, for every Pokemon (the holder's is told apart only in the log line)
    -- (data/moves.ts 20262-20271: `-fail`, the Pokemon, `slp` and `[from] Uproar`, with `[msg]` for the Uproar user itself; null)
    NUproarSetStatus
      | relay == RText "slp" -> do
          emitB (\bF -> MFail (identOf bF (cTarget c)) [Bare (ECond CSlp)] (TFrom (moveBare dx "uproar") : [TMsg | cTarget c == holder]))
          returning (Replace RNull)
      | otherwise -> keep
    -- rollout.onAfterMove(source, target, move) (data/moves.ts 15403-15416): `rolloutData?.hitCount === 5 && rolloutData.contactHitCount < 5` stores the Gen 7 and 8 hit count; the two
    -- counts rise together in Gen 9, so it never holds
    NRolloutAfterMove -> keep
    -- rollout.condition.onStart (15421-15424): `hitCount = 0; contactHitCount = 0` ('esA', 'esB'); onResidual(target) (15425-15430): a last move of Struggle `delete`s the volatile
    NRolloutStart -> setState (\st -> st {esA = 0, esB = 0}) >> keep
    NRolloutResidual -> do
      when (lastIsStruggle m) (modify' (modifyMon holder (removeVolatile dx (fromEnum CRollout))))
      keep
    -- syrupbomb.condition.onStart: `this.effectState.source` is the user (set by addVolatile): 'esA' as an 'actorCode'; onUpdate(pokemon) (data/moves.ts 18778-18782): the source
    -- not active removes the volatile; onResidual(pokemon) (order 14): `this.boost({spe: -1}, pokemon, this.effectState.source)` (the running volatile is the effect)
    NSyrupBombStart -> setState (\st -> st {esA = actorCode source}) >> keep
    NSyrupBombUpdate -> case myState of
      Just st | esA st >= 0, not (monActive (monOf b (codeActor (esA st)))) -> void (removeVolatileEnd dx holder CSyrupBomb) >> keep
      _ -> keep
    NSyrupBombResidual -> case myState of
      Just st | esA st >= 0 -> void (boostMon dx (Just (codeActor (esA st))) Nothing (Just key) holder [(BSpe, -1)]) >> keep
      _ -> keep
    -- tarshot.condition.onStart(pokemon) (data/moves.ts 18960-18963): `if (pokemon.terastallized) return false`; onEffectiveness is read by 'Engine.Damage.moveTypeMod'
    NTarShotStart -> if monTerastallized m then returning stop else keep
    NTarShotEffectiveness -> keep
    -- mist.condition.onTryBoost(boost, target, source, effect) (data/moves.ts 12089-12104): `effect.effectType === 'Move' && effect.infiltrates && !target.isAlly(source)` returns; `if
    -- (source && target !== source)` every negative stage is deleted from the table (the log is for a table that had one)
    NMistTryBoost -> case relay of
      RBoosts bs
        | infiltrating && maybe True (\src -> playerOf src /= playerOf holder) (cSource c) -> keep
        | Just src <- cSource c, src /= holder -> do
            -- (`showMsg && !effect.secondaries`: a stage was deleted, and the effect is no move with secondaries)
            when (any ((< 0) . snd) bs && not (moveWithSecondaries c)) (activateTarget c (moveFull dx "mist"))
            returning (Replace (RBoosts [(s, v) | (s, v) <- bs, v >= 0]))
      _ -> keep
    -- safeguard.condition.onSetStatus(status, target, source, effect) (data/moves.ts 15590-15602): no effect or no source returns; `effect.id === 'yawn'` returns; a Move that infiltrates against
    -- a foe returns; `target !== source` -> null. onTryAddVolatile(status, target, source, effect) (15603-15611): the same three returns, then confusion and yawn from another Pokemon -> null.
    -- (A Pokemon's own effect, Toxic Orb, is its own source; Toxic Spikes, Static and Synchronize have the foe as source.)
    NSafeguardSetStatus -> case (cEffect c, cSource c) of
      (Just eff, Just src)
        | eff == EffectKey EffVolatile (fromEnum CYawn) -> keep
        | infiltrating && playerOf src /= playerOf holder -> keep
        | src /= holder -> do
            -- (`effect.id === 'synchronize' || (effect.effectType === 'Move' && !effect.secondaries)`: `-activate`, `move: Safeguard`)
            when (effectIsSynchronize dx c || (effectIsMove c && not (moveWithSecondaries c))) (activateTarget c (moveFull dx "safeguard"))
            returning (Replace RNull)
      _ -> keep
    NSafeguardTryAddVolatile -> case cEffect c of
      Just _
        | infiltrating && maybe False (\src -> playerOf src /= playerOf holder) (cSource c) -> keep
        | relay `elem` [RText "confusion", RText "yawn"], maybe False (/= holder) (cSource c) -> do
            when (effectIsMove c && not (moveWithSecondaries c)) (activateTarget c (moveFull dx "safeguard"))
            returning stop
      _ -> keep
    -- quickguard.condition.onTryHit(target, source, move) (data/moves.ts 14507-14522), priority 4: `move.priority <= 0.1` returns (the move in use has the priority of its queued action);
    -- `checkMoveBypassesProtect(move, source, target)` returns for a move with no `protect` flag; else the Outrage reset and NOT_FAIL. wideguard (20832-20846): the move's target
    -- must be `allAdjacent` or `allAdjacentFoes` ('mrSpreadTarget'), then the same.
    NQuickGuardTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | mvPriority mv <= 0 || not (mrProtect (mvRule mv)) -> keep
        | otherwise -> activateTarget c (moveFull dx "quickguard") >> lockedMoveReset dx src >> pure (Res (Replace (RText "")) (cMod c))
      _ -> keep
    NWideGuardTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src)
        | not (mrSpreadTarget (mvRule mv)) || not (mrProtect (mvRule mv)) -> keep
        | otherwise -> activateTarget c (moveFull dx "wideguard") >> lockedMoveReset dx src >> pure (Res (Replace (RText "")) (cMod c))
      _ -> keep
    -- the moves' own onHitSide, onHitField and onHit are run by 'moveSideHit', 'moveFieldHit' and 'moveOwnHitResult'
    NSideGuardHitSide -> keep
    NMagneticFluxHitSide -> keep
    NPerishSongHitField -> keep
    NMeanLookHit -> keep
    NMeanLookTryImmunity -> keep
    -- slice 10z: the moves' own handlers run at their call sites ('moveOwnHitResult', 'moveStatusTryHit', 'moveTry', 'singleMoveEvent', 'basePowerCallback')
    NJawLockHit -> keep
    NCorrosiveGasHit -> keep
    NRoundPower -> keep
    NRoundTry -> keep
    NPresentModifyMove -> keep
    NBatonPassHit -> keep
    NShedTailTryHit -> keep
    NShedTailHit -> keep
    NMetronomeHit -> keep
    NSpiritShackleSecondaryHit -> keep
    NYawnTryHit -> keep
    NUproarTryHit -> keep
    NRolloutPower -> keep
    NRolloutModifyMove -> keep
    NNoRetreatTry -> keep
    NSideGuardTry -> keep
    -- silktrap.condition.onTryHit(target, source, move) (data/moves.ts 16421-16443), priority 3: `checkMoveBypassesProtect(move, source, target, false)` returns for a Status move
    -- (`blockStatus` false) and for a move with no `protect` flag; else the Outrage reset, and a move that makes contact (checkMoveMakesContact) drops the user's Speed
    -- (`this.boost({spe: -1}, source, target, Silk Trap)`: the attacker's boost, the holder its source, the move Silk Trap its effect); NOT_FAIL
    NSilkTrapTryHit -> case (cMove c, cSource c) of
      (Just mv, Just src) | mrProtect (mvRule mv), not (mvStatus mv) -> do
        activateTarget c (moveFull dx "protect") -- (data/moves.ts 16437: `-activate`, `move: Protect`, before the Outrage reset)
        lockedMoveReset dx src
        bC <- get
        when (checkMoveMakesContact dx bC mv src) $
          forM_ (knownId (dxMvSilktrap dx)) (\ix -> void (boostMon dx (Just holder) (Just (moveData dx ix)) moveCause src [(BSpe, -1)]))
        pure (Res (Replace (RText "")) (cMod c))
      _ -> keep
    -- magicroom.condition.onFieldStart(target, source) (data/moves.ts 10780-10790): `singleEvent('End', mon.getItem(), mon.itemState, mon)` for each Pokemon in play (the room
    -- is already there, so every item is ignored and 'singleEvent' refuses the End)
    NMagicRoomStart -> do
      -- (the line first, with the source: `-fieldstart`, `[of] source`; the source is kept for the end line, whose `[of]` is `this.effectState.source`, in 'esB')
      emitMsgs (fieldLogMsgs dx b (cKey c) (cOwner c) (cSource c) (cEffect c) True)
      forM_ (cSource c) $ \(Actor sp so) -> setState (\st -> st {esB = playerIx sp * 8 + so})
      forM_ (getAllActive False b) $ \a ->
        let am = monOf b a
         in when (monItem am /= noItem) (void (singleEvent dx EvEnd (EffectKey EffItem (monItem am)) (OwnMon a) Nothing Nothing RNone))
      keep
    -- wonderroom.condition.onModifyMove(move, source, target) (20996-21004): a move with an `overrideOffensiveStat` of def or spd swaps it. The override is a field of the rule here,
    -- read by 'Engine.Turn.getDamage' (the only place it is used), which swaps it while the room is up
    NWonderRoomModifyMove -> do
      -- (data/moves.ts 21007: a move that reads Defense or Special Defense as its attacking stat says so by `hint`)
      case cMove c of
        Just mv | Just st <- mrOverrideOffensiveStat (mvRule mv), st == BDef || st == BSpd ->
          emit (MHint (VN.moveName dx (mvIx mv) <> " uses " <> (if st == BDef then "" else "Sp. ") <> "Def boosts when Wonder Room is active."))
        _ -> pure ()
      keep
    -- slice 10h: the next block of the chain
    _ -> runNative10h dx n c relay

-- ---------------------------------------------------------------------------
-- slice 10h: type, ability, stat and move-slot rewrites, and the ability copiers

-- | Whether the species is Arceus or Silvally, whose first type cannot be changed (pokemon.ts 2133-2137: `species.num === 493 || species.num === 773`, every forme).
isArceusLike :: SpeciesData -> Bool
isArceusLike sp = spId sp `elem` ["arceus", "silvally"] || spBaseSpecies sp `elem` ["Arceus", "Silvally"]

-- | A pair of types as 'monApparentType' holds it.
apparentCode :: (Int, Int) -> Int
apparentCode (a, b) = (a + 2) + 32 * (b + 2)

-- | battle.ts 1730-1740, in @endTurn@'s pass over each active Pokemon (a Gen 7 or later battle, the Pokemon not Terastallized): when the types the players were last told
-- (@apparentType@) differ from @getTypes(true)@, a `[silent]` @-start ... typechange@ with the real ones tells them, then the added type is told again (`typeadd`), and the
-- apparent type is the real one. The differences a singles battle has: an Arceus's plate type (its @Type@ event), Reflect Type's from a foe ('monApparentType'), and a disguised
-- Pokemon's check, which is its disguise's (a Terastallized party member's apparent types went back to its species' at its switch-out).
apparentTypeLines :: MonadEngine m => Dex -> Actor -> Eng m ()
apparentTypeLines dx a@(Actor p _) = do
  b <- get
  let m = monOf b a
      -- `const seenPokemon = pokemon.illusion || pokemon`: the party member the Pokemon looks like, whose types and apparent types are the ones compared
      seenA = if monIllusion m >= 0 then Actor p (monIllusion m) else a
      seen = monOf b seenA
      real = typesNoAdded dx seen
      realCode = apparentCode (case real of (x : y : _) -> (x, y); [x] -> (x, noType); [] -> (noType, noType))
      -- (-1: the Pokemon's own stored types, as `setType` and `setSpecies` leave `apparentType`; the Type event's changes to them (an Arceus's plate) are not in it)
      apparent = if monApparentType seen >= 0 then monApparentType seen else apparentCode (monType1 seen, monType2 seen)
  -- (the caller has tested that something can differ: a Pokemon with no kept apparent types, no disguise and no Multitype has nothing)
  when (not (monTerastallized m)) $ do
    when (realCode /= apparent) $ do
      emit (typeChangeMsg b a real [TSilent])
      when (monAddedType m /= noType) (emit (MStart' (identOf b a) [Literal LTypeAdd, Literal (LTypes [Just (monAddedType m)])] [TSilent]))
      -- (`seenPokemon.apparentType = realTypeString`)
      modify' (modifyMon seenA (setApparentType realCode))

-- | The line a type change adds: `-start`, the Pokemon, @typechange@, its types joined by @/@ (`???` for the unknown type) and the tags of the cause.
typeChangeMsg :: Battle -> Actor -> [Int] -> [Tag] -> Msg
typeChangeMsg b a tys = MStart' (identOf b a) [Literal LTypeChange, Literal (LTypes [if t == unknownType then Nothing else Just t | t <- tys])]

-- | @pokemon.setType(newType)@ (pokemon.ts 2131-2151) with @enforce@ false, for a list of one or two types (a slot of 'unknownType' is @???@): refused when the list holds
-- Stellar, for Arceus and Silvally, and for a Terastallized Pokemon (`if (this.terastallized) return false`); else the stored types are the list and @addedType@ is
-- cleared (2146). True when it was set. (@apparentType@ and @knownType@ are no state.)
setTypeOf :: Monad m => Dex -> Actor -> [Int] -> Eng m Bool
setTypeOf dx a tys = do
  m <- gets (`monOf` a)
  if any (\t -> typeIsId t (dxTyStellar dx)) tys || isArceusLike (speciesData dx (monSpecies m)) || monTerastallized m
    then pure False
    else do
      let (t1, t2) = case tys of
            (x : y : _) -> (x, y)
            [x] -> (x, noType)
            [] -> (noType, noType)
      modify' (modifyMon a (\x -> setApparentType (-1) (knowType x) {monType1 = t1, monType2 = t2, monAddedType = noType})) -- (pokemon.ts 2147: `this.knownType = true`)
      pure True

-- | @pokemon.getTypes(true)@ (excluding the added type): the Tera type alone for a Terastallized Pokemon (not Stellar), else the stored types through the @Type@ event.
typesNoAdded :: Dex -> Mon -> [Int]
typesNoAdded dx m
  | monTerastallized m && not (isStellar dx m) = [monTeraType m]
  | otherwise = let (a, b) = monTypesStored dx m in a : [b | b /= noType]

-- | @pokemon.adjacentFoes()@ in singles: the foe in play, when it has HP (`side.foes()` leaves out a fainted one).
adjacentFoesOf :: Battle -> Actor -> [Actor]
adjacentFoesOf b (Actor p _) = [a | sHasActive (sideOf (other p) b), let a = activeActor (other p) b, monHp (monOf b a) > 0]

-- | An ability's @flags@ key, by the ability index.
abilityFlag :: Dex -> Int -> T.Text -> Bool
abilityFlag dx i f = maybe False (\cn -> f `elem` cnFlags cn) (dxAbilities dx V.!? i)

-- | The stats of two Pokemon, written back (the @storedStats@ writes of Power Split, Guard Split, Speed Swap and Power Trick). @clearVolatile@'s @setSpecies(baseSpecies)@
-- recomputes them at the switch-out ('Engine.Dispatch.revertForme': `monStats = monBaseStoredStats`), and the cached speed is not refreshed here, as Showdown's @pokemon.speed@
-- is not (@updateSpeed@ does it).
setStatsOf :: Monad m => Actor -> (Stats -> Stats) -> Eng m ()
setStatsOf a f = modify' (modifyMon a (\x -> x {monStats = f (monStats x)}))

-- | slice 10h. The @onHit@ bodies of the rewrite moves (data/moves.ts line in brackets), as 'moveOwnHitResult' runs them: @target@ is the Pokemon hit (the user for a move on
-- itself) and @user@ its source. A false or null result is 'HitFail'; the doodle's @NOT_FAIL@ is 'HitNotFail'.
moveOwnHit10h :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> NativeId -> Eng m HitResult
moveOwnHit10h dx user target mv n = do
  b <- get
  let u = monOf b user
      t = monOf b target
      typeId name = typeIdNamed dx name
      ok r = if r then HitOk else HitFail
      -- mimic and sketch: `move = target.lastMove`; a transformed user (`source.transformed`, moves.ts 11862, 16572: slice 10x), a null move, a move the user knows, one with the flag, or a user with no slot of the move
      -- (Mimic, Sketch) fails. The move and the slot to rewrite. Struggle has both flags (its dex rule is not translated, so the flag is read by id).
      copiedMove flagName =
        let lm = monLastMove t
            lmv = moveData dx lm
            (flag, selfName) = if flagName == ("failmimic" :: T.Text) then (FlFailMimic, "mimic") else (FlNoSketch, "sketch")
            idx = SV.findIndex (\ms -> mvId (moveData dx (msMove ms)) == selfName) (monMoves u)
         in if monTransformed u || lm < 0 || isMove lmv (dxMvStruggle dx) || moveHasFlag flag (mvRule lmv) || SV.any ((== lm) . msMove) (monMoves u) then Nothing else (,) lm <$> idx
  case n of
    -- acupressure (137-167): `for (stat in target.boosts) if (target.boosts[stat] < 6) stats.push(stat)` (the boost table's order: atk, def, spa, spd, spe, accuracy,
    -- evasion); none left is false; else `this.sample(stats)` (a draw) and `this.boost({[randomStat]: 2})` (the event's target and source: the user)
    -- The TryHit step of a move on `adjacentAllyOrSelf` (battle-actions.ts 709) is skipped here, as for every move on the user ('Engine.Turn.useMoveHit'): every TryHit handler
    -- tests `target !== source`. Its Accuracy events are run (Turn.hs: 10z).
    NAcupressureHit -> do
      let stats = [s | s <- [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion], boostOf s (monBoosts t) < 6]
      if null stats
        then pure HitFail
        else do
          i <- roll 0 (length stats)
          void (boostMon dx (Just user) (Just mv) moveCause target [(stats !! i, 2)])
          pure HitOk
    -- conversion (2798-2816): `type = dex.moves.get(target.moveSlots[0].id).type`; `target.hasType(type) || !target.setType(type)` is false
    NConversionHit -> case SV.uncons (monMoves t) of
      Just (ms0, _) -> do
        let ty = mvType (moveData dx (msMove ms0))
            (t1, t2, t3) = monTypes dx t
        if ty `elem` [t1, t2, t3] then pure HitFail else do
          done <- setTypeOf dx target [ty]
          -- (`this.add('-start', target, 'typechange', type)`, data/moves.ts 2810)
          when done (emit (typeChangeMsg b target [ty] []))
          pure (ok done)
      Nothing -> pure HitFail
    -- conversion2 (2817-2851): `target.lastMoveUsed` null is false; the types of `dex.types.names()` (in the table's order) that the user does not have and that resist or are
    -- immune to the last move's type (`damageTaken[attackType]` 2 or 3); none is false; else `this.sample(possibleTypes)` (a draw) and `source.setType`
    -- (a refusal is false, after the draw). A Struggle's type is `???` (its onModifyMove), which resists nothing. `lastMoveUsed` is the ActiveMove itself, so a last move that
    -- changed its own type (Pixilate, Weather Ball, Liquid Voice, Tera Blast) counts with the type it ended with ('monLastMoveUsedType').
    NConversion2Hit
      | monLastMoveUsed t < 0 -> pure HitFail
      | otherwise -> do
          let attackType = monLastMoveUsedType t -- slice 10z: the type the move ended with (`target.lastMoveUsed.type`), not the dex one
              (u1, u2, u3) = monTypes dx u
              possible = [ i | attackType >= 0, i <- [0 .. V.length (dxTypeNames dx) - 1], i `notElem` [u1, u2, u3]
                         , let c = typeEffect dx i attackType, c == 2 || c == 3 ]
          if null possible
            then pure HitFail
            else do
              k <- roll 0 (length possible)
              done <- setTypeOf dx user [possible !! k]
              -- (data/moves.ts 2845: `this.add('-start', source, 'typechange', randomType)`)
              when done (emit (typeChangeMsg b user [possible !! k] []))
              pure (ok done)
    -- forestscurse (6131-6149): `target.hasType('Grass')` is false; `target.addType('Grass')` is false for a Terastallized target, else the added type
    NForestsCurseHit -> case typeId "Grass" of
      Just g | not (hasTypeId dx (dxTyGrass dx) t), not (monTerastallized t) -> do
        modify' (modifyMon target (\x -> x {monAddedType = g}))
        -- (data/moves.ts 6143: `this.add('-start', target, 'typeadd', 'Grass', '[from] move: Forest\'s Curse')`)
        emit (MStart' (identOf b target) [Literal LTypeAdd, Literal (LTypes [Just g])] [TFrom (Full (EMove (mvIx mv)))])
        pure HitOk
      _ -> pure HitFail
    -- magicpowder (10745-10751), soak (17190-17200): `target.getTypes().join() === 'Psychic' (Water) || !target.setType(...)` is false (Soak: `-fail`, null)
    NMagicPowderHit -> typeSet "Psychic" t
    NSoakHit -> typeSet "Water" t
    -- doodle (3819-3851): `target.getAbility().flags['failroleplay']` fails; for each of `source.alliesAndSelf()` (the user alone in singles, if it has HP) with another
    -- ability than the target's and none with @cantsuppress@: `pokemon.setAbility(target.ability, null, move)`. Nothing changed is `NOT_FAIL` (`-fail` for a false result)
    -- Ability Shield's @onSetAbility@ makes `setAbility` return null, which `success` then keeps as null (still NOT_FAIL) where this reads a plain refusal
    -- (a failure is `this.attrLastMove('[still]')` and NOT_FAIL, data/moves.ts 3840-3846)
    -- (`success === false` is `-fail` for the user; `null`, a refusal that explained itself, is not)
    NDoodleHit
      | abilityFlag dx (monAbility t) "failroleplay" -> doodleFail True
      | monHp u <= 0 || monAbility u == monAbility t || abilityFlag dx (monAbility u) "cantsuppress" -> doodleFail True
      | otherwise -> setAbilityR dx user (monAbility t) Nothing moveCause False False >>= \r -> case r of
          Succeeded -> pure HitOk
          FailedNull -> doodleFail False
          FailedFalse -> doodleFail True
    -- entrainment.onHit(target, source) (4882-4891): `oldAbility = target.setAbility(source.ability, source)`; a falsy result is returned; a foe gets `volatileStaleness =
    -- 'external'` (the Endless Battle Clause)
    NEntrainmentHit -> do
      r <- setAbilityR dx target (monAbility u) (Just user) moveCause False False
      when (r == Succeeded && playerOf user /= playerOf target) (modify' (modifyMon target (modTurn (\tn -> tn {mtVolatileStaleness = True}))))
      pure (attemptHit r)
    -- roleplay.onHit(target, source) (15345-15348): `source.setAbility(target.ability, target)`
    NRolePlayHit -> attemptHit <$> setAbilityR dx user (monAbility t) (Just target) moveCause False False
    -- simplebeam.onHit(target, source) (16504-16507): `target.setAbility('simple')`, no source
    -- (Simple's own handlers are 10a's, accepted.)
    NSimpleBeamHit -> case knownId (dxAbSimple dx) of
      Just ix -> attemptHit <$> setAbilityR dx target ix Nothing moveCause False False
      Nothing -> pure HitFail
    -- guardsplit (7955-7977), powersplit (13764-13786): `Math.floor((target.storedStats.def + source.storedStats.def) / 2)` written to both, then the Special Defense (Attack and
    -- Special Attack) the same
    NGuardSplitHit -> do
      let d = (stDef (monStats t) + stDef (monStats u)) `quot` 2
          sd = (stSpd (monStats t) + stSpd (monStats u)) `quot` 2
      mapM_ (\a -> setStatsOf a (\s -> s {stDef = d, stSpd = sd})) [target, user]
      emitB (\bF -> MActivate (Just (identOf bF user)) [moveFull dx "guardsplit"] [TOf (identOf bF target)]) -- (data/moves.ts 7971)
      pure HitOk
    NPowerSplitHit -> do
      let at = (stAtk (monStats t) + stAtk (monStats u)) `quot` 2
          sa = (stSpa (monStats t) + stSpa (monStats u)) `quot` 2
      mapM_ (\a -> setStatsOf a (\s -> s {stAtk = at, stSpa = sa})) [target, user]
      emitB (\bF -> MActivate (Just (identOf bF user)) [moveFull dx "powersplit"] [TOf (identOf bF target)]) -- (data/moves.ts 13780)
      pure HitOk
    -- speedswap (17434-17447): the stored Speeds are exchanged
    NSpeedSwapHit -> do
      setStatsOf target (\s -> s {stSpe = stSpe (monStats u)})
      setStatsOf user (\s -> s {stSpe = stSpe (monStats t)})
      emitB (\bF -> MActivate (Just (identOf bF user)) [moveFull dx "speedswap"] [TOf (identOf bF target)]) -- (data/moves.ts 17447)
      pure HitOk
    -- guardswap (7978-8006): `source.setBoost(targetBoosts)` and `target.setBoost(sourceBoosts)` for Defense and Special Defense (no boost events); heartswap (8453-8481):
    -- every stage
    NGuardSwapHit -> do
      let tb = monBoosts t
          ub = monBoosts u
      modify' (modifyMon user (\x -> x {monBoosts = (monBoosts x) {bsDef = bsDef tb, bsSpd = bsSpd tb}}))
      modify' (modifyMon target (\x -> x {monBoosts = (monBoosts x) {bsDef = bsDef ub, bsSpd = bsSpd ub}}))
      -- data/moves.ts 8000: `this.add('-swapboost', source, target, 'def, spd', '[from] move: Guard Swap')`
      emit (MSwapBoost (identOf b user) (identOf b target) [BDef, BSpd] [TFrom (Full (EMove (mvIx mv)))])
      pure HitOk
    NHeartSwapHit -> do
      modify' (modifyMon user (\x -> x {monBoosts = monBoosts t}))
      modify' (modifyMon target (\x -> x {monBoosts = monBoosts u}))
      -- data/moves.ts 8475: `this.add('-swapboost', source, target, '[from] move: Heart Swap')`
      emit (MSwapBoost (identOf b user) (identOf b target) [] [TFrom (Full (EMove (mvIx mv)))])
      pure HitOk
    -- mimic (11848-11870): `move = target.lastMove`; a null one, a move with `failmimic`, or one the user knows fails; the user must have Mimic. The slot of Mimic becomes
    -- a virtual slot of the move (`pp: move.pp, maxpp: move.pp`, not disabled, not used), until the Pokemon leaves the field ('mtBaseMoves')
    NMimicHit -> case copiedMove "failmimic" of
      Just (lm, idx) -> do
        let new = MoveSlot lm (mvPP (moveData dx lm)) (mvPP (moveData dx lm)) False False
        modify' (modifyMon user (\x ->
          let cur = monMoves x
              old = mtBaseMoves (monTurn x)
              base = (if SV.null old then cur else old) SV.// [(idx, cur SV.! idx)]
           in (modTurn (\tn -> tn {mtBaseMoves = base, mtMimicMask = mtMimicMask tn .|. (1 `shiftL` idx)}) x) {monMoves = cur SV.// [(idx, new)]}))
        -- (data/moves.ts 11879: `this.add('-start', source, 'Mimic', move.name)`)
        emit (MStart' (identOf b user) [effText dx "Mimic", bareMove dx lm] [])
        pure HitOk
      Nothing -> pure HitFail
    -- sketch (16557-16580): the same checks (`nosketch`), and both `moveSlots[i]` and `baseMoveSlots[i]` are the new slot: permanent
    NSketchHit -> case copiedMove "nosketch" of
      Just (lm, idx) -> do
        let new = MoveSlot lm (mvPP (moveData dx lm)) (mvPP (moveData dx lm)) False False
        modify' (modifyMon user (\x ->
          let old = mtBaseMoves (monTurn x)
              keepBase tn = if SV.null old then tn else tn {mtBaseMoves = old SV.// [(idx, new)]}
           in (modTurn keepBase x) {monMoves = monMoves x SV.// [(idx, new)]}))
        emitB (\bF -> MActivate (Just (identOf bF user)) [moveFull dx "sketch", moveBareIx dx lm] []) -- (data/moves.ts 16587: `-activate`, the user, `move: Sketch`, the sketched move's name)
        pure HitOk
      Nothing -> pure HitFail
    -- reflecttype (14888-14910): a user that is Arceus or Silvally, or Terastallized, fails; `newBaseTypes = target.getTypes(true).filter(type => type !== '???')`, with none left
    -- Normal if the target has an added type, else false; `source.setType(newBaseTypes)`, then `source.addedType = target.addedType`
    NReflectTypeHit
      | isArceusLike (speciesData dx (monSpecies u)) || monTerastallized u -> pure HitFail
      | otherwise -> do
          let base = filter (/= unknownType) (typesNoAdded dx t)
              new | not (null base) = base
                  | monAddedType t /= noType = maybeToList (typeId "Normal")
                  | otherwise = []
          if null new
            then pure HitFail
            else do
              -- (`const oldApparentType = source.apparentType` ... `source.knownType = target.isAlly(source) && target.knownType; if (!source.knownType) source.apparentType = oldApparentType`:
              -- in singles the target is a foe, so the players are not told the new types before the end of the turn: 'apparentTypeLines')
              let oldApparent = if monApparentType u >= 0 then monApparentType u else apparentCode (monTypesStored dx u)
              void (setTypeOf dx user new)
              modify' (modifyMon user (setApparentType oldApparent))
              -- `source.knownType = target.isAlly(source) && target.knownType`: false against a foe
              modify' (modifyMon user (\x -> setReqFlag reqTypeUnknown True (x {monAddedType = monAddedType t})))
              -- (data/moves.ts 14909: `this.add('-start', source, 'typechange', '[from] move: Reflect Type', `[of] ${target}`)`: no type is written)
              emit (MStart' (identOf b user) [Literal LTypeChange] [TFrom (Full (EMove (mvIx mv))), TOf (identOf b target)])
              pure HitOk
    _ -> pure HitOk
  where
    -- magicpowder, soak: the target's types are exactly the type already, or `setType` refuses
    doodleFail loud = do
      when loud (emitB (\bF -> MFail (identOf bF user) [] []))
      attrLastMove [TStill]
      pure HitNotFail
    typeSet name tm = case typeIdNamed dx name of
      Just ty -> do
        let (t1, t2, t3) = monTypes dx tm
        if t1 == ty && t2 == noType && t3 == noType then soakFail else setTypeOf dx target [ty] >>= \r -> if r then typeChangedLine >> pure HitOk else soakFail
      Nothing -> pure HitFail
      where
        -- (`this.add('-start', target, 'typechange', 'Water')`, data/moves.ts 17206; Magic Powder's Psychic, 10756)
        typeChangedLine = emitB (\bT -> typeChangeMsg bT target [fromMaybe noType (typeIdNamed dx name)] [])
        -- soak.onHit (17190-17200): `-fail` for the target and null, whether the type was already Water or `setType` refused it (Magic Powder has no line)
        soakFail = do
          when (mvId mv == "soak") (emitB (\bF -> MFail (identOf bF target) [] []))
          pure HitFail

-- | slice 10h. @doubleshock.self.onHit(pokemon)@ (data/moves.ts 3961-3965), the move's @self@ effect that @selfDrops@ runs through @moveHit(source, source, move, moveData.self,
-- ...)@ after each hit that did damage (battle-actions.ts 1383-1395: it has no @boosts@, so no @random(100)@ draw): `pokemon.setType(pokemon.getTypes(true).map(type => type ===
-- 'Electric' ? '???' : type))`. @setType@ refuses a Terastallized user, whose Tera type is not changed.
moveSelfHit :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
moveSelfHit dx user mv = case moveSpec mv POwn EvSelfHit >>= hsBody of
  Just (BNative NDoubleShockSelfHit) -> do
    m <- gets (`monOf` user)
    -- (slice 10z: burnup.self.onHit, data/moves.ts 2111-2116, with Fire)
    let tys = [if typeIsNamed dx t (if isMove mv (dxMvBurnup dx) then "Fire" else "Electric") then unknownType else t | t <- typesNoAdded dx m]
    void (setTypeOf dx user tys)
    -- (data/moves.ts 2111-2116, 3961-3965: `this.add('-start', pokemon, 'typechange', pokemon.getTypes().join('/'), '[from] move: ...')`, whether or not `setType` changed anything)
    bD <- get
    let (d1, d2, d3) = monTypes dx (monOf bD user)
    emit (typeChangeMsg bD user [t | t <- [d1, d2, d3], t /= noType] [TFrom (Full (EMove (mvIx mv)))])
  _ -> pure ()

-- | slice 10h. The handlers of the volatiles and abilities of the rewrite moves ('runNative9c' passes on what it does not know). @c@ is the running effect's context, as there.
runNative10h :: MonadEngine m => Dex -> NativeId -> Ctx -> Relay -> Eng m Res
runNative10h dx n !c relay = do
  b <- get
  let holder = cHolder c
      m = monOf b holder
      keep = pure (Res Keep (cMod c))
      key = cKey c
      -- the running effect's own state, changed in place
      setState f = modify' (\bb -> maybe bb (\st -> setOwnerState (cOwner c) key (f st) bb) (ownerState bb (cOwner c) key))
      swapAtkDef = setStatsOf holder (\s -> s {stAtk = stDef s, stDef = stAtk s})
  case n of
    -- powertrick.condition.onStart and onEnd (data/moves.ts 13820-13836): `[storedStats.atk, storedStats.def] = [def, atk]`; onRestart removes the volatile (`removeVolatile`: its
    -- @End@ swaps them back). (onCopy is reached only by Baton Pass and Shed Tail: 'Engine.Turn.copyVolatileFrom', slice 10z.)
    NPowerTrickStart -> swapAtkDef >> keep
    NPowerTrickEnd -> swapAtkDef >> keep
    NPowerTrickRestart -> void (removeVolatileEnd dx holder CPowerTrick) >> keep
    -- gastroacid.condition.onStart(pokemon) (6445-6451): an Ability Shield holder returns false (the volatile is not added); else `-endability` and `singleEvent('End',
    -- pokemon.getAbility(), pokemon.abilityState, pokemon, pokemon, 'gastroacid')`. The volatile is in place by now, so `ignoringAbility` is true and the singleEvent's own gate
    -- (battle.ts 624-627) skips the ability's @End@ (Neutralizing Gas, which is exempt from the gate, has @cantsuppress@ and is stopped by the move's @onTryHit@).
    NGastroAcidStart
      | hasItemNamed dx b (dxItAbilityshield dx) m -> pure (Res stop (cMod c))
      | otherwise -> do
          emit (MEndAbility (identOf b holder) []) -- (moves.ts 6455: `-endability`, the Pokemon)
          void (singleEventFx dx EvEnd (EffectKey EffAbility (monAbility m)) (OwnMon holder) (Just holder) Nothing (Just key) RNone)
          keep
    -- trace.onStart(pokemon) (abilities.ts 5122-5140): `this.effectState.seek = true`, false when an adjacent foe has No Ability or the holder holds an Ability Shield;
    -- with it still set, `this.singleEvent('Update', this.effect, this.effectState, pokemon)` runs the Update handler at once. The state's 'esA' is `seek` (1 or 0).
    NTraceStart -> do
      let noAbility = any (\f -> abilityId dx (monAbility (monOf b f)) == "noability") (adjacentFoesOf b holder)
          seek = not (noAbility || hasItemNamed dx b (dxItAbilityshield dx) m)
      -- (abilities.ts 5128-5131: a holder of an Ability Shield is `-block`ed)
      when (hasItemNamed dx b (dxItAbilityshield dx) m) (emit (MBlock (identOf b holder) [itemFull dx "abilityshield"] []))
      setState (\st -> st {esA = if seek then 1 else 0})
      when seek (void (singleEvent dx EvUpdate key (cOwner c) Nothing Nothing RNone))
      keep
    -- trace.onUpdate(pokemon) (5141-5153): `if (!this.effectState.seek) return`; `possibleTargets` are the adjacent foes whose ability lacks @notrace@ and is not No Ability; none
    -- returns; else `target = this.sample(possibleTargets)` (one `random(n)` draw, even for one) and `pokemon.setAbility(target.getAbility(), target)` (the effect is Trace)
    NTraceUpdate
      | maybe False ((== 1) . esA) (ownerState b (cOwner c) key) -> do
          let possible = [ f | f <- adjacentFoesOf b holder, let ab = monAbility (monOf b f)
                         , not (abilityFlag dx ab "notrace"), ab /= dxAbNoability dx ]
          unless (null possible) $ do
            i <- roll 0 (length possible)
            let foe = possible !! i
            void (setAbility dx holder (monAbility (monOf b foe)) (Just foe) (Just key) False False)
          keep
      | otherwise -> keep
    -- lingeringaroma.onDamagingHit(damage, target, source, move) (abilities.ts 2388-2398): a source whose ability has @cantsuppress@ or is Lingering Aroma returns; a contact move
    -- (`checkMoveMakesContact(move, source, target, ...)`) gives the source the ability, `source.setAbility('lingeringaroma', target)` (the effect is the ability)
    NLingeringAromaDamagingHit -> case (cMove c, cSource c, knownId (dxAbLingeringaroma dx)) of
      (Just mv, Just src, Just ix)
        | let sa = monAbility (monOf b src), not (abilityFlag dx sa "cantsuppress" || sa == ix) -> do
            -- (`checkMoveMakesContact(move, source, target, !source.isAlly(target))`, abilities.ts 2394: announced against a foe)
            contact <- checkContactAnnounced dx holder (cKey c) mv src
            when contact (void (setAbility dx src ix (Just holder) (Just key) False False))
            keep
      _ -> keep
    -- slice 10i: the next block of the chain
    _ -> runNative10i dx n c relay
