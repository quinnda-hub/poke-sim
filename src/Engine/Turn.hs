{-# OPTIONS_GHC -fexpose-all-unfoldings -fspecialise-aggressively #-}
-- The SPECIALIZE pragmas of 'newBattle' and 'step' below make this module compile the whole engine once for each concrete
-- chance monad; -fspecialise-aggressively lets that reach the functions of "Engine.Dispatch" and "Engine.Queue".
{-# LANGUAGE OverloadedStrings #-}
-- | The turn loop, structured after Showdown's sim/battle.ts and sim/battle-actions.ts.
--
-- Showdown's control flow is reproduced function by function: @start@ ('newBattle'),
-- @commitChoices@, @turnLoop@, @runAction@ (with its post-action tail), @runMove@ /
-- @useMove@ / @trySpreadMoveHit@, @switchIn@ / @runSwitch@, @resolveFaints@,
-- @checkFainted@, @checkWin@ and @endTurn@. The event points (@eachEvent@, @fieldEvent@, @runEvent@) are
-- "Engine.Dispatch"'s; they perform Showdown's speed sorts, which consume random draws on speed ties, whatever
-- is attached to them.
module Engine.Turn
  ( newBattle
  , step
  , stagedAccuracy
  , roundDiv
    -- slice 7d
  , runMove
    -- slice 8b
  , getDamage
    -- slice 9 base
  , endlessBattleClause
  , choiceActions
    -- slice 10z
  , copyVolatileFrom
    -- the damage query ("Engine.DamageQuery")
  , hitDamageSteady
  , noDamageHit
  , prepareMoveInUse
  , moveTypeInUse
  , terastallize
    -- the switch of the damage query's hypothetical states (the pieces of 'runAction''s cases for the start and for a queued switch)
  , SwitchHow (..)
  , switchInWith
  , runSwitch
  , startAction
  , afterAction
  , endTurn
  , commitSwitches
  ) where

import Control.Monad (forM, forM_, unless, void, when)
import Data.Bits (complement, setBit, shiftL, (.&.), (.|.))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Vector.Strict as SV
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import Engine.Chance
import Engine.Emit
import Engine.Log (Logged, MonadEngine, MonadLog (..))
import Engine.Choice
import Engine.Damage
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import Engine.Format (Format, FormatLines (..), formatLines, trunc)
import Engine.Heard (refreshMonHeard, refreshSideConds)
import Engine.Monad (evalEng, execEng, get, gets, modify')
import Engine.Queue
import Engine.Request (rejection)
import Engine.Rule
import Engine.State
import Engine.Stats (boostedStat)
import Engine.Team
import Engine.View.Msg
import Engine.View.Names (lookupBare, moveName, previewSpecies)

-- ---------------------------------------------------------------------------
-- Construction and the public step

-- | Showdown @new Battle@ + @setPlayer@ x2 + @start()@: build both sides (drawing genders in
-- team order, p1 first), queue the @start@ action and stop at the team-preview request.
{-# INLINABLE newBattle #-}
{-# SPECIALIZE newBattle :: Dex -> Format -> Team -> Team -> Sample Battle #-}
{-# SPECIALIZE newBattle :: Dex -> Format -> Team -> Team -> Logged Sample Battle #-}
{-# SPECIALIZE newBattle :: Dex -> Format -> Team -> Team -> Logged Replay Battle #-}
newBattle :: MonadEngine m => Dex -> Format -> Team -> Team -> m Battle
newBattle dx fmt t1 t2 = do
  -- battle.ts 194, 294: `this.add('t:', ...)` and `this.add('gametype', ...)` in the constructor, then `setPlayer` (3314) for each side. The player
  -- lines' strings (name, avatar, rating) are the roster's.
  emit (MTime 0)
  emit MGameType
  emit (MPlayer P1)
  emit (MPlayer P2)
  s1 <- buildSide fmt dx t1
  s2 <- buildSide fmt dx t2
  -- battle.ts 1953-1966 (`start`): `gen`, `tier`, `rated` (only a rated battle: none here), then the `onBegin` of the format's rules, one `rule` line each
  -- in the rule table's order ('Engine.Format.formatLines')
  emit (MGen 9)
  emit MTier
  forM_ [0 .. length (flRules (formatLines fmt)) - 1] (emit . MRule)
  -- data/rulesets.ts 1946-1967 (the `teampreview` rule's `onTeamPreview`): `clearpoke`, a `poke` line for each Pokemon of each side in team order (the
  -- details without the shiny flag and with the formes Showdown hides: Engine.View.Render), then `makeRequest('teampreview')` adds `teampreview`
  -- (battle.ts 1405-1409; `pickedTeamSize` is unset in gen9ou)
  emit MClearPoke
  forM_ [(P1, s1), (P2, s2)] $ \(p, s) -> forM_ (SV.toList (sMons s)) $ \m ->
    emit (MPoke p (Details (previewSpecies dx (monSpecies m)) (monLevel m) (monGender m) False Nothing) False)
  emit (MTeamPreview Nothing)
  let start = Action
        { acKind = KStart
        , acOrder = orderOf KStart
        , acPriority = 0
        , acSpeed = 1 * speedScale
        , acActor = Nothing
        , acArg = 0
        , acPranksterBoosted = False
        , acFractional = 0
        , acSource = -1
        }
  pure Battle
    { bFormat = fmt
    , bTurn = 0
    , bRequest = ReqTeamPreview
    , bResult = Ongoing
    , bMidTurn = True
    , bQueue = SV.singleton start
    , bFaintQueue = SV.empty
    , bActiveMove = Nothing
    , bSpeedOrder = U.empty
    , bField = noField
    , bEffectOrder = 0
    -- slice 10 base: battle.ts 258, 260
    , bLastMove = -1
    , bLastSuccessfulMoveThisTurn = -1
    , bP1 = s1
    , bP2 = s2
    }

-- | Apply the choices of the sides that were asked and run to the next decision point.
-- Bad input is reported without drawing or changing anything: a finished battle, a missing choice,
-- an illegal choice (not in 'legalChoices'; at team preview any permutation of 1..n), a choice
-- from a side that is not being asked, or a queued move that is not known. A choice that the side's request offers but Showdown does not accept
-- ('Engine.Request.rejection') is a 'ChoiceRejected' outcome: nothing is drawn or emitted, and the battle it carries has the side's
-- request updated.
step :: MonadEngine m => Dex -> Battle -> (Maybe Choice, Maybe Choice) -> m (Either StepError Battle)
step dx b (c1, c2) = case request b of
  Finished _ -> pure (Left BattleFinished)
  Awaiting kind a1 a2
   | kind == SwitchRequest, Just p <- unnamed -> pure (Left (MissingChoice p))
   | otherwise ->
    case (validate P1 a1 c1, validate P2 a2 c2) of
      (Left e, _) -> pure (Left e)
      (_, Left e) -> pure (Left e)
      (Right m1, Right m2) -> do
        -- the actions of a choice that is legal (so bad input has run nothing): a move choice asks `getLockedMove` first (side.ts 683)
        r1 <- actionsOf P1 m1
        r2 <- actionsOf P2 m2
        case (r1, r2) of
          (Left e, _) -> pure (Left e)
          (_, Left e) -> pure (Left e)
          -- A decision point lies behind this call: what was emitted so far is what the players were sent, and an edit made from here on to a move line behind it (Showdown's
          -- `lastMoveLine` is never reset) is not in the stream ('Engine.Log.decisionPoint'). Here, where the choices are committed, and not at the start: a refused
          -- choice changes nothing.
          (Right x1, Right x2) -> decisionPoint >> (Right <$> execEng (commitChoices dx (x1 ++ x2)) (clearRequestUpdates b))
    where
      -- (the side whose Pokemon still makes a move that nobody has named: 'unknownMove'; never one that the engine has queued)
      unnamed = listToMaybe [p | ac <- SV.toList (bQueue b), acKind ac == KMove, acArg ac == unknownMove, Just a@(Actor p _) <- [acActor ac], let m = monOf b a, monActive m, not (monFainted m), monHp m > 0, stays (monSwitchFlag m)]
      stays f = case f of { SwitchForced -> False; SwitchMove _ -> False; _ -> True }
      validate _ False Nothing = Right Nothing
      validate p False (Just c) = Left (UnexpectedChoice p c)
      validate p True Nothing = Left (MissingChoice p)
      validate p True (Just c)
        | isLegal b p c = Right (Just c)
        -- `chooseMove` (side.ts 683-716): a locked move, or no move that is not disabled (hidden disables count: Struggle), takes any `move` choice, `testfight` included, before
        -- the probe's own branch (719)
        | c == TestFight, kind == MoveRequest, hardLocked (activeMon p b) || mustStruggle b p = Right (Just (Move 1))
        -- an offered choice that Showdown does not accept: the rejection, with the side's request updated (side.ts 740-770, 996-1004, 719-729)
        | Just r <- rejection dx b p c = Left (ChoiceRejected r)
        | otherwise = Left (IllegalChoice p c)
      actionsOf _ Nothing = pure (Right [])
      actionsOf p (Just c) = do
        -- `pokemon.getLockedMove()` (side.ts 683, in `chooseMove`): the event's state changes are not kept (no listener in the base; the
        -- listeners of 9d draw nothing: a Pokemon has at most one lock volatile, so the handler sort has nothing to shuffle)
        lock <- if kind == MoveRequest then evalEng (getLockedMove dx (activeActor p b)) b else pure Nothing
        pure (maybe (Left (IllegalChoice p c)) Right (choiceActions dx b kind lock p c))
{-# INLINABLE step #-}
{-# SPECIALIZE step :: Dex -> Battle -> (Maybe Choice, Maybe Choice) -> Sample (Either StepError Battle) #-}
{-# SPECIALIZE step :: Dex -> Battle -> (Maybe Choice, Maybe Choice) -> Logged Sample (Either StepError Battle) #-}
{-# SPECIALIZE step :: Dex -> Battle -> (Maybe Choice, Maybe Choice) -> Logged Replay (Either StepError Battle) #-}

-- | The new requests of the next decision point are new objects: what rejected choices changed in the old ones ('Engine.State.reqUpdated') goes. A test first, so the usual
-- battle is not copied.
clearRequestUpdates :: Battle -> Battle
clearRequestUpdates b
  | not (updated P1) && not (updated P2) = b
  | otherwise = foldr clear b [p | p <- [P1, P2], updated p]
  where
    updated p = sHasActive (sideOf p b) && hasReq reqUpdateBits (activeMon p b)
    clear p = modifyMon (activeActor p b) (\m -> m {monTurn = modReq (.&. complement reqUpdateBits) (monTurn m)})

-- | Build the actions of a legal choice (Showdown @side.choose@ -> @choice.actions@). @lock@ is the active Pokemon's @getLockedMove()@ for a move
-- request.
choiceActions :: Dex -> Battle -> RequestKind -> Maybe T.Text -> Player -> Choice -> Maybe [Action]
choiceActions dx b kind lock p c = case (kind, c) of
  (TeamPreview, Team xs) -> Just
    [ mk KTeam (Just (Actor p (x - 1))) (negate i) i
    | (i, x) <- zip [0 ..] xs
    ]
  -- side.ts 683-698 (`chooseMove`): `const lockedMove = pokemon.getLockedMove() || pokemon.getSemiLockedMove(); if (lockedMove)` pushes the one
  -- `move` action with `moveid: toID(lockedMove)` and returns, before the Terastallization and `priorityChargeCallback` code (no Tera, no
  -- priority charge). The move is found by id, whatever its slot (the request offered only `move 1`). `recharge` (mustrecharge, pokemon.ts
  -- 988-993) names no move slot: `acArg = -2`, which 'runMovePrio' runs as the `recharge` placeholder move (Showdown's num 0, 9d).
  -- A locked move that is in no slot (Sleep Talk calling Outrage: `effectState.move` is the called move's id) is named by -(3 + its index) (slice 10x: after Copycat called Solar Beam
  -- Showdown takes `move 1` for it, a trace of the slice 10x set shows; before, the choice was refused). SemiLockMove has no listener in Gen 9, so `getSemiLockedMove` is never set and is not run.
  (MoveRequest, Move _)
    | Just lk <- lock ->
        if lk == "recharge"
          then Just [mk KMove active 0 (-2)]
          else (\i -> [mk KMove active 0 i]) <$> lockedSlot lk
  (MoveRequest, Move n)
    | mustStruggle b p -> Just [mk KMove active 0 (-1)]
    -- battle-queue.ts 242-247: `unshift` of a 'priorityChargeMove' action when the move has a `priorityChargeCallback` (Chilly
    -- Reception), ahead of the move; its speed is the Pokemon's action speed ('Engine.Queue.resolveAction')
    -- slice 9f. battle-queue.ts 207-211, the first `unshift` of resolveAction: a 'beforeTurnMove' action when the move has a `beforeTurnCallback` (Counter,
    -- Mirror Coat), ahead of the move and behind the terastallize and priorityChargeMove actions unshifted after it: [priorityChargeMove,
    -- terastallize, beforeTurnMove, move]. Its order is 5 and its speed the Pokemon's action speed ('Engine.Queue.resolveAction').
    -- (The locked-move and Struggle choices above skip it: no lock move or Struggle has a `beforeTurnCallback`; Focus Punch and Beak Blast are not lock moves.)
    | otherwise -> Just ([mk KPriorityChargeMove active 0 (n - 1) | charges n] ++ [mk KBeforeTurnMove active 0 (n - 1) | beforeTurns n] ++ [mk KMove active 0 (n - 1)])
  -- battle-queue.ts 230-236: `unshift` of a 'terastallize' action (only when the Pokemon is not already terastallized),
  -- ahead of the move; its priority is unset (0) and its speed the Pokemon's action speed ('Engine.Queue.resolveAction').
  -- The priority charge is unshifted after it (242), so it comes first in the list: [priorityChargeMove, terastallize, move].
  -- side.ts 706-716: with no move that is not disabled (hidden disables count), `chooseMove` pushes Struggle's action and returns before the Terastallization code
  -- (817-844 of the same function), whatever the choice said: a Tera variant of a Pokemon that must Struggle ('legalChoices' lists them: Showdown accepts them) is Struggle
  -- without a Terastallization. (Found by the `viewf` set: Imprison on every move of a Pokemon with a Tera type.)
  (MoveRequest, MoveTera n) | mustStruggle b p -> choiceActions dx b kind lock p (Move n)
  (MoveRequest, MoveTera n) ->
    (\ms -> let (charge, rest) = span ((== KPriorityChargeMove) . acKind) ms
            in charge ++ [mk KTerastallize active 0 0 | not (monTerastallized (activeMon p b))] ++ rest)
      <$> choiceActions dx b kind lock p (Move n)
  (MoveRequest, Switch n) -> switchTo KSwitch n
  -- slice 10x. side.ts 976-987 (`chooseSwitch` with the `revivalblessing` slot condition): the choice is the `revivalblessing` action, the user's and the fainted target's
  (SwitchRequest, Switch n)
    | monSwitchFlag (activeMon p b) == SwitchRevive -> switchTo KRevivalBlessing n
  (SwitchRequest, Switch n) -> switchTo KInstaSwitch n
  _ -> Nothing
  where
    s = sideOf p b
    active = Just (activeActor p b)
    mk k actor prio arg = Action
      { acKind = k, acOrder = 0, acPriority = prio, acSpeed = 0, acActor = actor, acArg = arg, acPranksterBoosted = False, acFractional = 0, acSource = -1}
    switchTo k n = (\o -> [mk k active 0 o]) <$> sSlots s U.!? (n - 1)
    -- the slot of a locked move, or -(3 + index) for one that is in no slot (slice 10x: Copycat calling Solar Beam or Outrage, a Transform's copy; side.ts 683-698 names the
    -- move by id, whatever the slots: 'runMovePrio' runs it with no PP, as a locked move)
    lockedSlot lk = case SV.findIndex ((== lk) . mvId . moveData dx . msMove) (monMoves (activeMon p b)) of
      Just i -> Just i
      Nothing -> (\ix -> negate (3 + ix)) <$> M.lookup lk (dxMoveIx dx)
    charges n = case monMoves (activeMon p b) SV.!? (n - 1) of
      Just ms -> isJust (moveSpec (moveData dx (msMove ms)) POwn EvPriorityChargeCallback)
      Nothing -> False
    -- slice 9f
    beforeTurns n = case monMoves (activeMon p b) SV.!? (n - 1) of
      Just ms -> isJust (moveSpec (moveData dx (msMove ms)) POwn EvBeforeTurnCallback)
      Nothing -> False

-- ---------------------------------------------------------------------------
-- commitChoices / turnLoop

-- | @battle.commitChoices@ (battle.ts): refresh speeds, queue the sorted choice actions in front of any
-- saved mid-turn queue, then run the turn loop.
-- ('commitSwitches' below repeats these steps for the damage query: a change here is a change there.)
commitChoices :: MonadEngine m => Dex -> [Action] -> Eng m ()
commitChoices dx choices = do
  updateSpeedAll dx
  old <- gets bQueue
  resolved <- mapM (resolveAction dx) choices
  sorted <- sortQueue (SV.fromList resolved)
  modify' (\b -> b {bQueue = sorted SV.++ old, bRequest = ReqNone})
  turnLoop dx
{-# INLINABLE commitChoices #-}

-- | 'commitChoices' for the switches of the damage query's hypothetical states (a switch request's turn, finished as the engine finishes it), the same steps as a function of its own: exporting
-- 'commitChoices' itself would change how @step@ is compiled.
{-# INLINABLE commitSwitches #-}
commitSwitches :: MonadEngine m => Dex -> [Action] -> Eng m ()
commitSwitches dx choices = do
  updateSpeedAll dx
  old <- gets bQueue
  resolved <- mapM (resolveAction dx) choices
  sorted <- sortQueue (SV.fromList resolved)
  modify' (\b -> b {bQueue = sorted SV.++ old, bRequest = ReqNone})
  turnLoop dx

-- | @battle.turnLoop@ (battle.ts): run queued actions until a request is made, the battle ends, or the
-- queue empties (then @endTurn@).
turnLoop :: MonadEngine m => Dex -> Eng m ()
turnLoop dx = do
  -- battle.ts 2998-2999: `this.add('')` and `this.add('t:', ...)` open every run of the turn loop (a turn, and a mid-turn resumption after a request)
  emit MBlank
  emit (MTime 0)
  mid <- gets bMidTurn
  unless mid $ do
    -- queue.insertChoice({choice: 'beforeTurn'}); queue.addChoice({choice: 'residual'})
    before <- resolveAction dx (plain KBeforeTurn)
    residual <- resolveAction dx (plain KResidual)
    q <- gets bQueue
    q' <- insertChoice before q
    modify' (\b -> b {bQueue = SV.snoc q' residual, bMidTurn = True})
  loop
  where
    plain k = Action {acKind = k, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Nothing, acArg = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1}
    loop = do
      q <- gets bQueue
      case SV.uncons q of
        Nothing -> do
          endTurn dx
          modify' (\b -> b {bMidTurn = False, bQueue = SV.empty})
        Just (a, rest) -> do
          modify' (\b -> b {bQueue = rest})
          runAction dx a
          stop <- gets (\b -> bRequest b /= ReqNone || bResult b /= Ongoing)
          unless stop loop
{-# INLINABLE turnLoop #-}

-- | @battle.setActiveMove@ (battle.ts 375-379): the move in use and its user.
setActiveMove :: Monad m => Dex -> Actor -> MoveData -> Eng m ()
setActiveMove _ user mv = modify' (\b -> b {bActiveMove = Just (MoveInUse user (mvIgnoreAbility mv) (mvIx mv) (mvHasSheerForce mv) (mvExternal mv) (mvType mv))})

-- | @battle.clearActiveMove()@ (battle.ts 381-389) without @failed@: the move in use becomes @battle.lastMove@ (slice 10 base).
clearActiveMove :: Monad m => Eng m ()
clearActiveMove = modify' (\b -> case bActiveMove b of Nothing -> b; Just mu -> b {bActiveMove = Nothing, bLastMove = muMove mu})

-- | @battle.clearActiveMove(true)@: the same, with @failed@, which leaves @battle.lastMove@ alone.
clearActiveMoveFailed :: Monad m => Eng m ()
clearActiveMoveFailed = modify' (\b -> case bActiveMove b of Nothing -> b; Just _ -> b {bActiveMove = Nothing})

-- | @battle.endTurn@ (battle.ts 1640-1818): advance the turn counter, reset and recompute each active Pokemon's per-turn state, run the Endless
-- Battle Clause and request moves.
{-# INLINABLE endTurn #-}
endTurn :: MonadEngine m => Dex -> Eng m ()
endTurn dx = do
  -- slice 10 base. battle.ts 1642: `this.lastSuccessfulMoveThisTurn = null`
  modify' (\b -> b {bTurn = bTurn b + 1, bLastSuccessfulMoveThisTurn = -1})
  t <- gets bTurn
  -- for (const side of this.sides) { for (const pokemon of side.active) {...} } (battle.ts 1685-1787). Each side's entry is Showdown's
  -- `sideTrapped` (starts true, `&&` the trapped flag of each Pokemon that has not fainted) and `sideStaleness` (the Pokemon's `volatileStaleness ||
  -- staleness`, when it has not fainted).
  perSide <- forM [P1, P2] $ \p -> do
    b <- get
    if not (sHasActive (sideOf p b))
      then pure (True, StaleNone)
      else do
        let a = activeActor p b
        -- battle.ts 1690-1700: `moveThisTurn = ''` (not in the state), `newlySwitched = false`, `moveLastTurnResult = moveThisTurnResult;
        -- moveThisTurnResult = undefined`, and, `if (this.turn !== 1)`, `usedItemThisTurn`, `statsRaisedThisTurn` and `statsLoweredThisTurn`
        -- reset, and `hurtThisTurn = null` (slice 10 base)
        -- every move slot is enabled again, then runEvent('DisableMove', pokemon) lets handlers (Assault Vest) disable some. This is the only place
        -- DisableMove runs (battle.ts 1702-1708); the move's own onDisableMove (singleEvent, 1711) has no supported user. (One update does both:
        -- nothing runs between them.)
        modify' $ modifyMon a $ \m -> modTurn (\tn -> tn
          { mtNewlySwitched = False
          , mtMoveLastTurnResult = mtMoveThisTurnResult tn
          , mtMoveThisTurnResult = MoveUndefined
          , mtUsedItemThisTurn = mtUsedItemThisTurn tn && t == 1
          , mtStatsRaisedThisTurn = mtStatsRaisedThisTurn tn && t == 1
          , mtStatsLoweredThisTurn = mtStatsLoweredThisTurn tn && t == 1
          , mtHurtThisTurn = if t == 1 then mtHurtThisTurn tn else -1
          -- (slice 10x: no slot is hidden-disabled any more; view slice: `pokemon.maybeDisabled = false`, battle.ts 1702, the other request fields stay)
          , mtHidden = mtHidden tn .&. complement (255 .|. (reqMaybeDisabled `shiftL` 8))
          }) (if SV.any msDisabled (monMoves m) then m {monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)} else m)
        void (runEvent dx EvDisableMove a Nothing Nothing RNone)
        -- slice 9g. battle.ts 1709-1715, for each move slot after the DisableMove event: `this.singleEvent('DisableMove', activeMove, null, pokemon)` (no
        -- move of the engine has an onDisableMove) and `if (activeMove.flags['cantusetwice'] && pokemon.lastMove?.id === moveSlot.id)
        -- pokemon.disableMove(pokemon.lastMove.id)` (Gigaton Hammer): the slot of the move just used is disabled for the next turn.
        -- slice 10c. The same loop's `singleEvent('DisableMove', activeMove, null, pokemon)` is the move's own @onDisableMove@ ('moveOwnDisable'): Belch without a berry eaten and
        -- Stuff Cheeks without a berry held disable their slot (`pokemon.disableMove(id)`: `moveSlot.disabled = true`)
        -- battle.ts 1720-1727: from the newest entry back, an attacker that is still active has `thisTurn = false`, any other entry is dropped
        -- battle.ts 1742-1748: `pokemon.trapped = pokemon.maybeTrapped = false; this.runEvent('TrapPokemon', pokemon)`, then
        -- `if (!pokemon.knownType || this.dex.getImmunity('trapped', pokemon)) this.runEvent('MaybeTrapPokemon', pokemon)`. `maybeTrapped` is a request field
        -- ('reqMaybeTrapped', view slice). The typechart has no `trapped` key, so
        -- `getImmunity('trapped', pokemon)` is true for every Pokemon (a Ghost's immunity is `runTrappingImmunity`, inside `tryTrap`): the event always runs, and a handler that traps hidden
        -- calls `tryTrapWith` as 'TrapPokemon''s do. `MaybeTrapPokemon` is an event point (Shadow Tag, Arena Trap and Magnet Pull listen). The `FoeMaybeTrapPokemon` loop over the foes' possible
        -- abilities (1751-1773) is 'speciesMaybeTrap', which 'Engine.Request.requestView' runs when the request is read: its inputs do not change between here and the request.
        -- One update does the slots' disabling above, the attackedBy pass and `pokemon.trapped = false` (nothing runs between them, after the DisableMove event), and leaves
        -- each of them alone when it would change nothing.
        modify' $ \bb -> modifyMon a (\m0 ->
          let cantUse ms = mrCantUseTwice (mvRule (moveData dx (msMove ms))) && monLastMove m0 == msMove ms || moveOwnDisable dx m0 (moveData dx (msMove ms))
              m1a = if SV.any cantUse (monMoves m0) then disableSlots cantUse m0 else m0
              -- view slice. battle.ts 1718: `if (pokemon.getLastAttackedBy() && this.gen >= 7) pokemon.knownType = true`
              m1 = if monTypeUnknown m1a && isJust (lastAttackedBy m1a) then setReqFlag reqTypeUnknown False m1a else m1a
              tn = monTurn m1
              attacked
                | SV.null (mtAttackedBy tn) = tn
                | otherwise = tn {mtAttackedBy = SV.mapMaybe (\at -> if monActive (monOf bb (atSource at)) then Just at {atThisTurn = False} else Nothing) (mtAttackedBy tn)}
              -- view slice. battle.ts 1743: `pokemon.trapped = pokemon.maybeTrapped = false` (the trap is cleared with 'monTrapped'; 'clearReqFlags' says what stays)
              kept = mtHidden attacked .&. complement ((reqMaybeTrapped .|. reqTrapHidden .|. reqUpdateBits) `shiftL` 8)
              -- slice 7c: `pokemon.activeTurns++` (battle.ts 1782) for a Pokemon that has not fainted, in this update and not in one of its own: neither event below reads it or
              -- faints the Pokemon (they only trap it), so the state they see differs in nothing they read
              turns = if monFainted m1 then monActiveTurns m1 else monActiveTurns m1 + 1
           in m1 {monTurn = if kept == mtHidden attacked then attacked else attacked {mtHidden = kept}, monTrapped = False, monActiveTurns = turns}) bb
        void (runEvent dx EvTrapPokemon a Nothing Nothing RNone)
        void (runEvent dx EvMaybeTrapPokemon a Nothing Nothing RNone)
        m <- gets (`monOf` a)
        -- battle.ts 1730-1740, between the `attackedBy` pass and the trapping events in Showdown (which add no line): the players are told the real types when they differ from the
        -- apparent ones. The test that something can differ is made here, on the Pokemon already read, so that no call is made for the Pokemon that cannot ('apparentTypeLines').
        when (monApparentType m >= 0 || monIllusion m >= 0 || monAbility m == dxMultitype dx) (apparentTypeLines dx a)
        -- `if (pokemon.fainted) continue;`
        if monFainted m
          then pure (True, StaleNone)
          else do
            -- (slice 7c: `pokemon.activeTurns++`, battle.ts 1782, is made above, with the trap fields)
            -- `const staleness = pokemon.volatileStaleness || pokemon.staleness; if (staleness) sideStaleness = ...` (one Pokemon in singles)
            pure (monTrapped m, if monVolatileStaleness m then StaleExternal else monStaleness m)
  -- slice 10 base. battle.ts 1786-1787, at the end of each side's pass: `side.faintedLastTurn = side.faintedThisTurn; side.faintedThisTurn = null`
  forM_ [P1, P2] $ \p -> modify' (\b -> if sFaintedLastTurn (sideOf p b) == -1 && sFaintedThisTurn (sideOf p b) == -1 then b else modifySide p (\s -> s {sFaintedLastTurn = sFaintedThisTurn s, sFaintedThisTurn = -1}) b)
  -- battle.ts 1790: `if (this.maybeTriggerEndlessBattleClause(trappedBySide, stalenessBySide)) return;`
  ended <- endlessBattleClause dx (map fst perSide) (map snd perSide)
  unless ended $ do
    -- battle.ts 1802: `this.add('turn', this.turn)`, before `makeRequest('move')`
    emit (MTurn t)
    modify' (\b -> b {bRequest = ReqMove})
    -- battle.ts 1814 `makeRequest('move')` -> `getRequests` (1460): `side.active.map(pokemon => pokemon?.getMoveRequestData())`, whose first
    -- lines are `let lockedMove = this.getLockedMove(); const hardLocked = !!lockedMove; if (lockedMove) this.trapped = true` (pokemon.ts 1105-1109).
    -- The rest of the request data is 'Engine.Choice.legalChoices''.
    forM_ [P1, P2] $ \p -> do
      b <- get
      when (sHasActive (sideOf p b)) $ do
        let a = activeActor p b
        lock <- getLockedMove dx a
        -- (view slice: `this.trapped = true` is visible, and a hard lock clears `maybeDisabled`, `maybeLocked` and `maybeTrapped`, 1134-1138)
        when (isJust lock) (modify' (modifyMon a (setTrapState True (.&. complement (reqMaybeDisabled .|. reqMaybeTrapped .|. reqTrapHidden)))))

-- | @battle.maybeTriggerEndlessBattleClause(trappedBySide, stalenessBySide)@ (battle.ts 1820-1918) for gen9ou, whose @Standard AG@ has
-- @Endless Battle Clause@ (rulesets.ts 16) and which is not a free-for-all. Returns whether the battle ended (Showdown's @true@).
--
-- 1. up to turn 100 nothing happens; past turn 1000 the battle ties (the turn limit is no part of the clause: it comes first);
-- 2. every side's Pokemon must be stale, and at least one externally stale;
-- 3. when both sides can switch to a Pokemon that is neither fainted nor stale the clause does not trigger. A side whose active Pokemon is trapped
--    cannot (`if (trapped) break` leaves later sides unset, and @every@ skips holes, but the broken side is already @false@: any trapped side
--    makes the whole test false);
-- 4. the sides whose set has restorative berry cycling lose: one loser, and the foe wins; else a tie.
endlessBattleClause :: MonadEngine m => Dex -> [Bool] -> [Staleness] -> Eng m Bool
endlessBattleClause dx trappedBySide stalenessBySide = do
  t <- gets bTurn
  b <- get
  let stale m = monVolatileStaleness m || monStaleness m /= StaleNone
      sideMons p = [monOf b (Actor p o) | o <- U.toList (sSlots (sideOf p b))]
      canSwitchTo (p, trapped) = not trapped && any (\m -> not (monFainted m) && not (stale m)) (sideMons p)
      -- @berry = RESTORATIVE_BERRIES.has(toID(pokemon.set.item))@ is reassigned for each Pokemon of `side.pokemon` (the current team order),
      -- while @cycle@ only accumulates (Harvest, Pickup or Recycle in the set), and the loop breaks when both hold: so a side loses when some Pokemon
      -- has a restorative berry and itself or an earlier one has a cycle.
      -- @pokemon.set.item@ is the item the set started with ('sSetItems'), not the one held now.
      restorative i = itemId dx i `elem` ["leppaberry", "aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "sitrusberry", "wikiberry", "oranberry"]
      -- @pokemon.set.moves@ is likewise the set's own list ('spMoves'), not the current move slots Transform or Sketch rewrite.
      cycles p o m = abilityId dx (monSetAbility m) `elem` ["harvest", "pickup"] || any ((== "recycle") . mvId . moveData dx) (U.toList (spMoves (sSetSpreads (sideOf p b) SV.! o)))
      cycling p = go False [(o, monOf b (Actor p o), sSetItems (sideOf p b) U.! o) | o <- U.toList (sSlots (sideOf p b))]
        where
          go _ [] = False
          go cyc ((o, m, i) : ms) = let cyc' = cyc || cycles p o m in (restorative i && cyc') || go cyc' ms
      losers = [p | p <- [P1, P2], cycling p]
  if t <= 100
    then pure False
    else
      if t > 1000
        then do
          -- (battle.ts 1857-1859: `this.add('message', ...)`, then the tie)
          emit (MServer "message" ["It is turn 1000. You have hit the turn limit!"])
          win Nothing >> pure True
        else do
          -- (battle.ts 1863-1870: the warnings of the turns near the limit, `bigerror`, before the clause itself is looked at)
          when ((t >= 500 && t `mod` 100 == 0) || (t >= 900 && t `mod` 10 == 0) || t >= 990) $ do
            let left = 1000 - t
            emit (MServer "bigerror" ["You will auto-tie if the battle doesn't end in " <> (if left == 1 then "1 turn" else T.pack (show left) <> " turns") <> " (on turn 1000)."])
          if not (all (/= StaleNone) stalenessBySide) || StaleExternal `notElem` stalenessBySide
            then pure False
            else
              if all canSwitchTo (zip [P1, P2] trappedBySide)
                then pure False
                else do
                  -- (battle.ts 1910-1917: one loser gets `-message` naming its team and the foe wins; both sides with the means get the other `-message` and a tie; neither, a tie)
                  case losers of
                    [loser] -> emit (MBerryCycling (Just loser)) >> win (Just (other loser))
                    [_, _] -> emit (MBerryCycling Nothing) >> win Nothing
                    _ -> win Nothing
                  pure True

-- ---------------------------------------------------------------------------
-- runAction

-- | @battle.runAction@ (battle.ts): perform one queued action, then the shared tail that resolves
-- faints, runs the @Update@ event, raises switch requests and re-sorts the remaining queue.
runAction :: MonadEngine m => Dex -> Action -> Eng m ()
runAction dx ac = do
  fmt <- gets bFormat
  case acKind ac of
    KTeam -> teamAction ac
    KStart -> do
      startAction dx
      afterAction dx ac
    KMove -> do
      b <- get
      case acActor ac of
        Just a | monActive (monOf b a), not (monFainted (monOf b a)) -> do
          -- (slice 9h: `move.priority = priority` is the integer priority, without the action's fractional part: battle.ts 2701, 2704)
          -- (slice 10z: `sourceEffect: action.sourceEffect`, battle.ts 2762-2765: Round's prioritized action carries Round)
          runMoveFull fmt dx a (acArg ac) (Just ((acPriority ac - acFractional ac) `quot` priorityScale, acPranksterBoosted ac)) (acSource ac) False
          afterAction dx ac
        _ -> pure () -- the Pokemon left the field or fainted: no tail (battle.ts 'move' case returns false)
    KInstaSwitch -> switchAction dx ac >> afterAction dx ac
    KSwitch -> switchAction dx ac >> afterAction dx ac
    -- battle.ts 2793-2798: `case 'priorityChargeMove'`: `if (!pokemon.isActive) return false; if (pokemon.fainted) return false;`
    -- (no tail), then `action.move.priorityChargeCallback.call(this, action.pokemon)`, then the shared tail
    KPriorityChargeMove -> do
      b <- get
      case acActor ac of
        Just a | monActive (monOf b a), not (monFainted (monOf b a)), Just mix <- actionMoveAt (monOf b a) (acArg ac) -> do
          movePriorityCharge dx a (moveData dx mix)
          afterAction dx ac
        _ -> pure ()
    -- slice 9f. battle.ts 2784-2791: `case 'beforeTurnMove'`: `if (!pokemon.isActive) return false; if (pokemon.fainted) return false;` (no tail), `target =
    -- this.getTarget(pokemon, move, targetLoc); if (!target) return false;` (in singles the foe: 'Engine.Rule' scripted), then
    -- `move.beforeTurnCallback.call(this, pokemon, target)`, then the shared tail. The foe is always there at the turn's start.
    KBeforeTurnMove -> do
      b <- get
      case acActor ac of
        Just a | monActive (monOf b a), not (monFainted (monOf b a)), Just mix <- actionMoveAt (monOf b a) (acArg ac) -> do
          moveBeforeTurn dx a (moveData dx mix)
          afterAction dx ac
        _ -> pure ()
    KRunSwitch -> do
      forM_ (acActor ac) (runSwitch dx)
      afterAction dx ac
    -- slice 10x. battle.ts 2822-2838: `case 'revivalblessing'`, then the shared tail
    KRevivalBlessing -> do
      revivalBlessing dx ac
      afterAction dx ac
    -- battle.ts 2781-2782: `case 'terastallize': this.actions.terastallize(action.pokemon)`, then the shared tail
    KTerastallize -> do
      forM_ (acActor ac) (terastallize dx)
      afterAction dx ac
    KBeforeTurn -> do
      eachEvent dx EvBeforeTurn -- eachEvent('BeforeTurn')
      afterAction dx ac
    KResidual -> do
      emit MBlank -- battle.ts 2853: `this.add('')`
      clearActiveMoveFailed -- battle.ts 2854: `this.clearActiveMove(true)` before `updateSpeed`
      updateSpeedAll dx
      fieldEventWith dx (Just (futureHit fmt dx)) EvResidual Nothing -- fieldEvent('Residual') (slice 9e: with the hit of a future move that is due)
      -- battle.ts 2858: `if (!this.ended) this.add('upkeep')`
      over <- gets ((/= Ongoing) . bResult)
      unless over (emit MUpkeep)
      afterAction dx ac
{-# INLINABLE runAction #-}

-- | slice 10x. @case 'revivalblessing'@ (battle.ts 2822-2838): the user's side has one more Pokemon left; the target, a fainted member, is alive again with no
-- status and half its maximum HP (`hp = 1`, then `sethp(maxhp / 2)`: the truncated half, at least 1); the slot condition goes. The `instaswitch` of 2824-2829 is queued
-- for a target whose position is below the number of active slots, that is the user's own slot in singles; a fainted target is never there, so it is not run.
-- The log lines (`-heal`) are not state.
revivalBlessing :: MonadEngine m => Dex -> Action -> Eng m ()
revivalBlessing dx ac = case acActor ac of
  Just (Actor p _) -> do
    let target = Actor p (acArg ac)
    modify' (modifySide p (\s -> s {sLeft = sLeft s + 1}))
    modify' (modifyMon target (\m -> refreshMonHeard dx m
      { monFainted = False, monFaintQueued = False, monStatus = StatusNone
      , monHp = min (monMaxHp m) (max 1 (monMaxHp m `quot` 2)) }))
    -- battle.ts 2837: `this.add('-heal', action.target, action.target.getHealth, '[from] move: Revival Blessing')`, before the slot condition goes
    bR <- get
    emit (MHeal (identOf bR target) (healthOf (monOf bR target)) [TFrom (Full (EMove (dxMvRevivalblessing dx)))])
    forM_ (knownIds [dxFcRevivalblessing dx]) (void . removeSlotCondition dx p)
  Nothing -> pure ()

-- | @actions.terastallize@ (battle-actions.ts 1990-2026), which draws nothing. An Ogerpon whose Tera type is not Fire, Grass,
-- Rock or Water returns at once (no illusion is supported): nothing is set, the side keeps its Tera. Otherwise the Pokemon is
-- terastallized and the side's @canTerastallize@ goes ('sTeraUsed'); an Ogerpon changes forme permanently
-- (@formeChange@: Ogerpon-Teal-Tera with Embody Aspect (Teal)); then @AfterTerastallization@ runs.
-- (slice 10i: Terapagos-Terastal changes to Terapagos-Stellar, and a Hangry Morpeko keeps the forme.)
{-# INLINABLE terastallize #-}
terastallize :: MonadEngine m => Dex -> Actor -> Eng m ()
terastallize dx a@(Actor p _) = do
  m <- gets (`monOf` a)
  let sp = speciesData dx (monSpecies m)
      ogerpon = spBaseSpecies sp == "Ogerpon"
      teraName = dxTypeNames dx V.! monTeraType m
  b <- get
  let illusionMon = let o = monIllusion m in if o < 0 then Nothing else Just (monOf b (Actor p o))
      illusionBase = maybe "" (spBaseSpecies . speciesData dx . monSpecies) illusionMon
  -- battle-actions.ts 1991-1993: `pokemon.species.baseSpecies === 'Ogerpon' && !['Fire', 'Grass', 'Rock', 'Water'].includes(teraType) && (!pokemon.illusion ||
  -- pokemon.illusion.species.baseSpecies === 'Ogerpon')` returns (slice 10x: the Illusion clause)
  let crashes = ogerpon && teraName `notElem` ["Fire", "Grass", "Rock", "Water"] && (isNothing illusionMon || illusionBase == "Ogerpon")
  -- (1992-1993: `this.battle.hint("If Ogerpon Terastallizes ...", false, pokemon.side)`, a hint for the Pokemon's own side, before the return)
  when crashes (emit (MHintTo p "If Ogerpon Terastallizes into a type other than Fire, Grass, Rock, or Water, the game crashes."))
  unless crashes $ do
    -- battle-actions.ts 1997-1999 (slice 10x): `if (pokemon.illusion && ['Ogerpon', 'Terapagos'].includes(pokemon.illusion.species.baseSpecies)) singleEvent('End', Illusion, ...)`
    when (illusionBase `elem` ["Ogerpon", "Terapagos"]) $
      void (singleEvent dx EvEnd (EffectKey EffAbility (monAbility m)) (OwnMon a) Nothing Nothing RNone)
    -- battle-actions.ts 2002: `this.battle.add('-terastallize', pokemon, type)`, once the disguise (an Ogerpon's or a Terapagos's breaks) is gone
    bTera <- get
    emit (MTerastallize (identOf bTera a) (monTeraType m))
    modify' (modifySide p (\s -> s {sTeraUsed = True}) . modifyMon a (\x -> setApparentType (apparentCode (monTeraType x, noType)) {- 2009: `pokemon.apparentType = type` -} (knowType x) {monTerastallized = True, monAddedType = noType {- battle-actions.ts 2007-2008: `pokemon.addedType = ''`, `pokemon.knownType = true` -}}))
    when ogerpon (formeChangeTera dx a)
    -- slice 10i. battle-actions.ts 2015-2023: `if (pokemon.species.name === 'Terapagos-Terastal') pokemon.formeChange('Terapagos-Stellar', null, true)` (permanent, no
    -- source: Teraform Zero becomes its ability), and for a Morpeko that is not transformed and whose species is not its base species (it is Hangry): `formeRegression =
    -- true; baseSpecies = species`, so the Hangry forme stays through a switch-out until it faints
    bT <- get
    when (monSpecies (monOf bT a) == dxSpTerapagosterastal dx) $
      forM_ (knownId (dxSpTerapagosstellar dx)) $ \ns -> formeChange dx a ns Nothing True
    mT <- gets (`monOf` a)
    when (spBaseSpecies (speciesData dx (monSpecies mT)) == "Morpeko" && not (monTransformed mT) && monBaseSpecies mT /= monSpecies mT) $
      modify' (modifyMon a (\x -> (setFormeRegression True x) {monBaseSpecies = monSpecies x}))
    void (runEvent dx EvAfterTerastallization a Nothing Nothing RNone)

-- | @pokemon.formeChange(ogerponSpecies, null, true)@ (pokemon.ts 1449-1518) of Ogerpon's Terastallization: @setSpecies@
-- (species, stored types, stats and speed), @baseSpecies@ (the species: transform is unsupported), then @setAbility(ability0,
-- null, null, true)@: the old ability's @End@, the new ability and a fresh state (the next effect order), the new ability's
-- @Start@ (Embody Aspect boosts a terastallized Ogerpon-Teal-Tera); @baseAbility@ is the new ability.
-- It goes through 'formeChange', which recomputes the stats and applies `source || !getAbility().flags['cantsuppress']` (1509).
formeChangeTera :: MonadEngine m => Dex -> Actor -> Eng m ()
formeChangeTera dx a = do
  m <- gets (`monOf` a)
  let sp = speciesData dx (monSpecies m)
      base = if T.null (spBattleOnly sp) then spId sp else spBattleOnly sp
      newId = base <> (if base == "ogerpon" then "tealtera" else "tera")
  -- (slice 9a: through 'formeChange', which does what this did: species, types, speed, then `setAbility(ability0, null, null, true)`)
  forM_ (M.lookup newId (dxSpeciesIx dx)) $ \ns -> formeChange dx a ns Nothing True

-- | @case 'team'@: rebuild the side's Pokemon order one action at a time. No tail.
teamAction :: Monad m => Action -> Eng m ()
teamAction ac = case acActor ac of
  Just (Actor p o) -> modify' $ modifySide p $ \s ->
    s {sSlots = if acArg ac == 0 then U.singleton o else U.snoc (sSlots s) o}
  Nothing -> pure ()

-- | @case 'start'@: set @pokemonLeft@ and switch in each side's lead.
{-# INLINABLE startAction #-}
startAction :: MonadEngine m => Dex -> Eng m ()
startAction dx = do
  -- battle.ts 2725-2730: for each side `pokemonLeft = side.pokemon.length` and `this.add('teamsize', side.id, side.pokemon.length)`, then `this.add('start')`
  forM_ [P1, P2] $ \p -> do
    modify' (modifySide p (\s -> if sLeft s > 0 then s {sLeft = SV.length (sMons s)} else s))
    n <- gets (SV.length . sMons . sideOf p)
    emit (MTeamSize p n)
  emit MStart
  -- slice 10 base. battle.ts 2732-2734, after `this.add('start')`: `for (const pokemon of this.getAllPokemon()) this.singleEvent('BattleStart',
  -- this.dex.conditions.getByID(pokemon.species.id), pokemon.speciesState, pokemon)`: every Pokemon of both teams, p1's first, in `side.pokemon` order (the
  -- order the `team` actions left, 'sSlots'). A species with no condition (everything but Zacian, Zamazenta, Arceus and Silvally) gives `{exists: false}`, which has
  -- no @onBattleStart@. No listener yet: the crowned formes' (conditions.ts 886-940) is 10b's. The format's own @onBattleStart@ and the rules' (2736-2741) have none in gen9ou.
  forM_ [P1, P2] $ \p -> do
    s <- gets (sideOf p)
    forM_ (U.toList (sSlots s)) $ \o -> battleStartSpecies dx (Actor p o)
  forM_ [P1, P2] $ \p -> do
    s <- gets (sideOf p)
    switchIn dx HowSwitch p (activeOrig s)
  modify' (\b -> b {bMidTurn = True})

-- | @case 'switch'@ / @'instaswitch'@: switch the target in at the actor's position. A live Pokemon replaced by an instaswitch is
-- one whose switch flag was set, and the action tail's @runPursuitActivation@ already ran for it when the request was made
-- ('switchRequests'), setting @skipPursuit@: its @switchIn@ skips it (battle-actions.ts 97-98 and 62-63, battle.ts 2954). A plain @switch@ runs it
-- there.
{-# INLINABLE switchAction #-}
switchAction :: MonadEngine m => Dex -> Action -> Eng m ()
switchAction dx ac = case acActor ac of
  -- (slice 10z: `this.actions.switchIn(action.target, action.pokemon.position, action.sourceEffect)`, battle.ts 2754-2757)
  Just (Actor p _) -> switchInWith dx (if acKind ac == KSwitch then HowSwitch else HowInsta) (acSource ac) p (acArg ac)
  Nothing -> pure ()

-- | The move index an action names by its argument: the move in that slot, or, for a move in no slot, the -(3 + index) of 'HitInstruct' and Sleep Talk's lock
-- ('Nothing' for the placeholders -1 and -2: Struggle and a recharge).
actionMoveAt :: Mon -> Int -> Maybe Int
actionMoveAt m arg
  | arg >= 0 = msMove <$> monMoves m SV.!? arg
  | arg <= -3 = Just (negate arg - 3)
  | otherwise = Nothing

-- | The part of @runAction@ after the action's own work.
{-# INLINABLE afterAction #-}
afterAction :: MonadEngine m => Dex -> Action -> Eng m ()
afterAction dx ac = do
  -- phazing (battle.ts 2866-2873): after the action and before the faints are resolved, whether or not the battle has ended
  phazing dx
  -- battle.ts 2875: `if (this.gen > 4) this.clearActiveMove()`, after the phazing and before the faints are resolved
  clearActiveMove
  -- fainting: resolveFaints({ checkWinIfNoFaints: true, checkWin: true })
  resolveFaints dx True True
  ended <- gets ((/= Ongoing) . bResult)
  unless ended $ do
    next <- gets (peekQueue . bQueue)
    -- switching (fainted pokemon): only when the queue is exhausted
    when (isNothing next) (checkFainted dx)
    -- gen >= 5: eachEvent('Update') unless the next action is an instaswitch
    when (acKind ac /= KStart && fmap acKind next /= Just KInstaSwitch) (eachEvent dx EvUpdate)
    flagged <- switchRequests dx
    if or flagged
      then modify' (\b -> b {bRequest = ReqSwitch})
      else do
        -- gen >= 8: speeds are refreshed and the queue re-sorted before the next move
        next' <- gets (peekQueue . bQueue)
        when (fmap acKind next' == Just KMove) $ do
          updateSpeedAll dx
          q <- gets bQueue
          refreshed <- SV.mapM (\a -> if isNothing (acActor a) then pure a else actionSpeedOf dx a) q
          sorted <- sortQueue refreshed
          modify' (\b' -> b' {bQueue = sorted})
  where
    peekQueue q = q SV.!? 0

-- | The action tail's phazing step (battle.ts 2866-2873): for each side in order, an active Pokemon with @forceSwitchFlag@ is dragged
-- out when it still has HP, and the flag is cleared either way. It follows the action's own work (the residual branch included) and
-- precedes @resolveFaints@, and Showdown does not test @ended@ first: a battle that a Rocky Helmet has just ended still drags.
{-# INLINABLE phazing #-}
phazing :: MonadEngine m => Dex -> Eng m ()
phazing dx = forM_ [P1, P2] $ \p -> do
  b <- get
  let s = sideOf p b
  when (sHasActive s) $ do
    let a = activeActor p b
        m = monOf b a
    when (monForceSwitchFlag m) $ do
      when (monHp m > 0) (dragIn dx p)
      modify' (modifyMon a (\x -> x {monForceSwitchFlag = False}))

-- | @actions.dragIn@ (battle-actions.ts 216-227) for singles position 0. @getRandomSwitchable@ (battle.ts 1584-1587) draws first:
-- `sample` is @random(n)@ over 'switchCandidates', and it draws even for one candidate; no candidate means no draw and no drag.
-- Only then the HP check (`!oldActive.hp`; the phazing step has already tested it, so the order is not observable), the second
-- @DragOut@ event with no source or move, and the drag-mode 'switchIn'.
{-# INLINABLE dragIn #-}
dragIn :: MonadEngine m => Dex -> Player -> Eng m ()
dragIn dx p = do
  b <- get
  let cands = switchCandidates b p
  unless (null cands) $ do
    i <- roll 0 (length cands)
    case drop i cands of
      target : _ -> do
        b' <- get
        let old = activeActor p b'
        when (monHp (monOf b' old) > 0) $ do
          ok <- relayTruthy <$> runEvent dx EvDragOut old Nothing Nothing RNone
          when ok (switchIn dx HowDrag p target)
      [] -> pure ()

-- | Which sides have a pending switch (battle.ts 2937-2967). A side that cannot switch has its flag cleared. For a side that can, each
-- flagged Pokemon with HP runs @runPursuitActivation@ (battle-actions.ts 69-80): `eachEvent('Update')` (gen >= 5), whose speed sort
-- draws on a tie, before the request is made; the @BeforeSwitchOut@ event has no handlers. It sets @skipPursuit@ so the switch-out
-- itself does not run it again ('switchAction'). A fainted flagged Pokemon (@checkFainted@) has no HP and skips it.
{-# INLINABLE switchRequests #-}
switchRequests :: MonadEngine m => Dex -> Eng m [Bool]
switchRequests dx = mapM one [P1, P2]
  where
    one p = do
      b <- get
      let s = sideOf p b
          flagged = sHasActive s && maybe False ((/= NoSwitch) . monSwitchFlag) (slotMon s 0)
      -- slice 10x. battle.ts 2943-2951: a side that cannot switch but holds the `revivalblessing` slot condition keeps its flag (`reviveSwitch`), and the request is made
      let reviving = flagged && monSwitchFlag (activeMon p b) == SwitchRevive
      if flagged && canSwitch b p == 0 && not reviving
        then do
          modify' (modifyMon (activeActor p b) (\m -> m {monSwitchFlag = NoSwitch}))
          pure False
        else do
          -- runPursuitActivation: `this.battle.clearActiveMove()` (battle-actions.ts 65), then the Update
          -- (slice 10x: not for the flag `'revivalblessing'`, battle.ts 2955)
          -- (slice 10z: Baton Pass's and Shed Tail's `self.onHit` set `source.skipPursuit = true` (data/moves.ts 1108-1112, 16192-16196), so `runPursuitActivation` returns at once,
          -- battle-actions.ts 63: no `clearActiveMove`, no `Update`. The flag the move left is the mark. Showdown's field stays set when the move did not switch; only a later switch of
          -- the same Pokemon (a bench filled by Revival Blessing) could feel it, and the events it would skip (BeforeSwitchOut: Pursuit's condition, Past; an Update that has run) change nothing)
          let copying = case monSwitchFlag (activeMon p b) of
                SwitchMove ix -> mvId (moveData dx ix) `elem` ["batonpass", "shedtail"]
                _ -> False
          when (flagged && not reviving && not copying && monHp (activeMon p b) > 0) (clearActiveMove >> eachEvent dx EvUpdate)
          pure flagged

-- ---------------------------------------------------------------------------
-- Faints and the winner

-- | @battle.checkFainted@: flag fainted active Pokemon for replacement when their side can switch.
{-# INLINABLE checkFainted #-}
checkFainted :: Monad m => Dex -> Eng m ()
checkFainted dx = forM_ [P1, P2] $ \p -> do
  b <- get
  let s = sideOf p b
      a = activeActor p b
  when (canSwitch b p > 0 && sHasActive s && monFainted (monOf b a)) $
    -- pokemon.status = 'fnt'; pokemon.switchFlag = true
    modify' (modifyMon a (\m -> refreshMonHeard dx m {monSwitchFlag = SwitchForced, monStatus = StatusFainted}))

-- ---------------------------------------------------------------------------
-- Switching

-- | How @switchIn@ is called: a plain @switch@ choice (and the start's leads), an @instaswitch@, or a drag ('dragIn').
data SwitchHow = HowSwitch | HowInsta | HowDrag
  deriving (Eq)

-- | @actions.switchIn@ (battle-actions.ts) for singles position 0, without messages. @runPursuitActivation@ runs for a live Pokemon
-- being replaced only for a plain switch (battle-actions.ts 97-98: not after an instaswitch, see 'switchAction', and not for a
-- drag, @isDrag@). A drag runs @runSwitch@ at once (208-212) instead of inserting a @runSwitch@ action: no @updateSpeed@ of the
-- incoming Pokemon (that is @insertChoice@'s), so it keeps the speed cached when it last left the field.
--
-- @isStarted@ (battle-actions.ts ~241) is not modelled: nothing in data/*.ts or sim/ reads it.
{-# INLINABLE switchIn #-}
switchIn :: MonadEngine m => Dex -> SwitchHow -> Player -> Int -> Eng m ()
switchIn dx how = switchInWith dx how (-1)

-- | 'switchIn' with the switch's source effect (battle-actions.ts 79: @sourceEffect@): the 'Engine.Dex' index of the move whose id was the replaced Pokemon's @switchFlag@
-- ('Engine.State.acSource'), or -1. Baton Pass and Shed Tail have a string @selfSwitch@, so their switch copies volatiles at once (battle-actions.ts 93-95, 129-131).
{-# INLINABLE switchInWith #-}
switchInWith :: MonadEngine m => Dex -> SwitchHow -> Int -> Player -> Int -> Eng m ()
switchInWith dx how src p target = do
  b0 <- get
  let s0 = sideOf p b0
      tgt = Actor p target
  unless (monActive (monOf b0 tgt)) $ do
    let old = if sHasActive s0 then Just (activeActor p b0) else Nothing
    case old of
      Just o | monHp (monOf b0 o) > 0 -> do
        -- runPursuitActivation(oldActive): eachEvent('Update') (the BeforeSwitchOut event has no handlers). It returns at once for a
        -- Pokemon whose `skipPursuit` is set, which a flagged one has ('switchRequests'): not for an instaswitch
        when (how == HowSwitch) (clearActiveMove >> eachEvent dx EvUpdate)
        -- battle-actions.ts 100: `if (!this.battle.runEvent('SwitchOut', oldActive)) return false` (Regenerator and Natural Cure listen,
        -- neither refuses; custom formats are the only thing that can)
        void (runEvent dx EvSwitchOut o Nothing Nothing RNone)
        -- singleEvent('End', oldActive.getAbility(), ...) and singleEvent('End', oldActive.getItem(), ...) (battle-actions.ts
        -- 142-143: Protosynthesis, Quark Drive and Unburden remove their volatile)
        -- (slice 10x: `oldActive.beingCalledBack = true` (battle-actions.ts 92) keeps Illusion's `onEnd` from clearing the disguise: it is put back after the events)
        illusionWas <- gets (monIllusion . (`monOf` o))
        -- (view slice: the events know the Pokemon is being called back: 'calledBackKey')
        endAbilityAndItem dx o True
        -- slice 10g. clearVolatile (pokemon.ts 1548-1552): `removeLinkedVolatiles` for each linked volatile (trapped, trapper), before the volatiles go
        removeLinkedVolatiles dx o
        modify' (modifyMon o (modTurn (\tn -> tn {mtIllusion = illusionWas})))
        -- slice 10z. battle-actions.ts 93-95, 129-131: `switchCopyFlag = sourceEffect.selfSwitch` when it is a string, and after the old Pokemon's ability and item End events and the
        -- cancelled queue actions `pokemon.copyVolatileFrom(oldActive, switchCopyFlag)` (ESCAPE HATCH: Baton Pass's copy), before `oldActive.clearVolatile()`
        let copyFlag
              | src < 0 = Nothing
              | otherwise = case mvId (moveData dx src) of
                  "batonpass" -> Just False
                  "shedtail" -> Just True
                  _ -> Nothing
        forM_ copyFlag (\shed -> copyVolatileFrom dx shed o tgt)
        -- queue.cancelAction(oldActive) (battle-actions.ts 124-127: a Pokemon forced out or switching by its own move cannot use its
        -- chosen move; the actions it still has queued go, except a runSwitch); oldActive.clearVolatile() (resets the stat stages, the volatiles, both switch flags (`includeSwitchFlags`, pokemon.ts 1530, 1558-1561: a U-turn user dragged out by Red Card keeps none) and the cached speed; the status, and toxic's stage, stay)
        -- (slice 9 base: `clearVolatile` also puts both move results back to undefined, empties `attackedBy`, sets `newlySwitched` and clears
        -- `volatileStaleness` (pokemon.ts 1565-1576): 'clearVolatileTurnState')
        -- (and `delete this.itemState.started` (pokemon.ts 1579): 'clearItemStarted' lifts Booster Energy's flag)
        -- (slice 10 base: and `setSpecies(baseSpecies)` (pokemon.ts 1581): 'revertForme' gives back the species, its types (Libero and Protean's setType is undone: slice 8e),
        -- `addedType`, the stats and the cached speed)
        modify' (\b -> modifyMon o (refreshMonHeard dx . clearVolatileTurnState . clearItemStarted dx . revertForme (bFormat b) dx (setSpreadOf b o) . revertAbility {- slice 10c -} . \m -> m {monBoosts = noBoosts, monVolatiles = SV.empty, monLastMove = -1 {- slice 7c: clearVolatile, pokemon.ts 1563 -}, monLastMoveUsed = -1 {- slice 10 base: 1565 -}, monLastMoveUsedType = noType, 
          monSwitchFlag = NoSwitch, monForceSwitchFlag = False}) b {bQueue = cancelAction o (bQueue b)})
      _ -> pure ()
    case old of
      Just o -> do
        -- oldActive.isActive = false; `if (oldActive.fainted) oldActive.status = ''`
        -- (slice 9 base: battle-actions.ts 138-142, for a live and a fainted old active alike: `usedItemThisTurn`, `statsRaisedThisTurn` and
        -- `statsLoweredThisTurn` are reset)
        modify' (modifyMon o (modTurn (\tn -> tn {mtUsedItemThisTurn = False, mtStatsRaisedThisTurn = False, mtStatsLoweredThisTurn = False}) . \m -> refreshMonHeard dx m {monActive = False, monStatus = if monFainted m then StatusNone else monStatus m}))
        -- the old active and the incoming Pokemon trade slots
        modify' (modifySide p (\s -> s {sSlots = swapSlot0 target (sSlots s)}))
      Nothing -> pure ()
    -- (slice 7c: `pokemon.activeTurns = 0`, battle-actions.ts 157; slice 9 base: and `pokemon.activeMoveActions = 0`, 158; slice 10 base: and each slot's `used = false`, 159-161)
    modify' (modifyMon tgt (modTurn (\tn -> tn {mtActiveMoveActions = 0}) . \m -> m {monActive = True, monActiveTurns = 0, monMoves = SV.map (\ms -> ms {msUsed = False}) (monMoves m)}) . modifySide p (\s -> s {sHasActive = True}))
    -- pokemon.abilityState = initEffectState({ id: pokemon.ability, target: pokemon }); pokemon.itemState =
    -- initEffectState({ id: pokemon.item, target: pokemon }) (battle-actions.ts 185-186). The Pokemon is active, so a
    -- state with an id takes the next effectOrder: the ability always (`noability` is an id), the item when held
    let monT = monOf b0 tgt
    abilityOrder <- nextEffectOrder (abilityId dx (monAbility monT) /= "")
    itemOrder <- nextEffectOrder (monItem monT /= noItem)
    modify' (modifyMon tgt (\m -> m {monAbilityState = noEffectState {esOrder = abilityOrder}, monItemState = noEffectState {esOrder = itemOrder}}))
    -- slice 10x. battle-actions.ts 187, `runEvent('BeforeSwitchIn', pokemon)`: Illusion's `onBeforeSwitchIn`, its only listener (ESCAPE HATCH: illusion's mask), unless the ability is
    -- ignored (Neutralizing Gas, Gastro Acid): then the old disguise stays
    bIll <- get
    when (hasAbility dx bIll tgt (dxAbIllusion dx)) (modify' (illusionBeforeSwitchIn dx tgt))
    -- battle-actions.ts 188-192: `this.battle.add(isDrag ? 'drag' : 'switch', pokemon, pokemon.getFullDetails)`, with `[from] ${sourceEffect}` for a switch
    -- that has a source effect (the move whose switch flag was set; a drag has none). The line shows the disguise under Illusion ('identOf', 'detailsOf')
    bSw <- get
    emit ((if how == HowDrag then MDrag else MSwitch) (identOf bSw tgt) (detailsOf dx bSw tgt) (healthOf (monOf bSw tgt)) [TFrom (Bare (fromMaybe (EMove src) (lookupBare dx (moveName dx src)))) | src >= 0]) -- (a bare name that is also a condition's, Chilly Reception's, reads as the condition: 'Engine.View.Canon')
    if how == HowDrag
      -- `if (isDrag) this.runSwitch(pokemon)` (battle-actions.ts 208-209), which also takes the runSwitch actions at the queue's head
      then runSwitch dx tgt
      else do
        -- queue.insertChoice({ choice: 'runSwitch', pokemon }): updateSpeed first, then a tie-aware insert
        getActionSpeed dx tgt >>= \sp -> modify' (modifyMon tgt (\m -> m {monSpeed = sp}))
        new <- resolveAction dx Action
          { acKind = KRunSwitch, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Just tgt, acArg = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1}
        q <- gets bQueue
        q' <- insertChoice new q
        modify' (\b -> b {bQueue = q'})
  where
    swapSlot0 o slots = case U.elemIndex o slots of
      Just i | i /= 0 -> slots U.// [(0, slots U.! i), (i, slots U.! 0)]
      _ -> slots

-- | slice 10z. ESCAPE HATCH: Baton Pass's copy. @pokemon.copyVolatileFrom(oldActive, switchCause)@ (pokemon.ts 1267-1289) for the replacement @new@ of @old@. The replacement's own
-- `this.clearVolatile()` changes nothing: it came from the bench, where its volatiles and boosts were cleared when it left (a Pokemon that has not been in play has none). Unless
-- the cause is Shed Tail's (@shed@), the boosts are the old Pokemon's; each of its volatiles is copied (shallow, with a fresh @effectOrder@ of 0: the new Pokemon is not active yet,
-- `initEffectState`, battle.ts 3385) unless its condition has @noCopy@, and Shed Tail copies only @substitute@. (The linked volatiles, @trapped@ and @trapper@, are @noCopy@, so the
-- `linkedPokemon` branch, pokemon.ts 1275-1282, is never reached.) The old Pokemon's own `clearVolatile()` (1284) and the second one in @switchIn@ follow in 'switchInWith'.
-- Then each copied condition's @Copy@ event, in order: Power Trick swaps the new Pokemon's stored Attack and Defense again (its stats are the base's now), and Gastro Acid ends
-- when the new Pokemon's ability cannot be suppressed.
copyVolatileFrom :: MonadEngine m => Dex -> Bool -> Actor -> Actor -> Eng m ()
copyVolatileFrom dx shed old new = do
  b <- get
  let om = monOf b old
      keep (Volatile i _) = if shed then i == fromEnum CSubstitute else not (cnNoCopy (conditionOf dx (toEnum i)))
      copied = [Volatile i st {esOrder = 0} | v@(Volatile i st) <- SV.toList (monVolatiles om), keep v]
  modify' (modifyMon new (\m -> refreshMonHeard dx m {monVolatiles = SV.fromList copied, monBoosts = if shed then monBoosts m else monBoosts om}))
  forM_ copied $ \(Volatile i _) -> do
    when (i == fromEnum CPowerTrick) $ modify' (modifyMon new (\m -> m {monStats = (monStats m) {stAtk = stDef (monStats m), stDef = stAtk (monStats m)}}))
    when (i == fromEnum CGastroAcid) $ do
      m <- gets (`monOf` new)
      when (maybe False cnCantSuppress (dxAbilities dx V.!? monAbility m)) (void (removeVolatileEnd dx new CGastroAcid))

-- | @battle.initEffectState@'s counter (battle.ts 3381-3392) when the state has an id: its value, and the counter
-- advances; a state with no id gets 0.
nextEffectOrder :: Monad m => Bool -> Eng m Int
nextEffectOrder False = pure 0
nextEffectOrder True = do
  b <- get
  let (o, b') = takeEffectOrder b
  modify' (const b')
  pure o

-- | @actions.runSwitch@ (battle-actions.ts 225-250): gather consecutive @runSwitch@ actions, speed-sort every
-- Pokemon on the field (including fainted ones), record the result as @battle.speedOrder@ and run
-- @fieldEvent('SwitchIn', switchersIn)@ for the switchers.
--
-- The @SwitchIn@ handlers' keys use @speedOrder@: @resolvePriority@ gives each the speed
-- @pokemon.speed - speedOrder.indexOf(position) / 2@, so no two Pokemon tie and the sort draws nothing.
-- A Pokemon's own handlers and the hazards of its side tie on everything but @effectOrder@ (the order the states were
-- created, 'bEffectOrder'), which is therefore what orders two hazards on one side.
{-# INLINABLE runSwitch #-}
runSwitch :: MonadEngine m => Dex -> Actor -> Eng m ()
runSwitch dx first = do
  -- while (queue.peek()?.choice === 'runSwitch') switchersIn.push(queue.shift().pokemon)
  q <- gets bQueue
  let following = SV.takeWhile ((== KRunSwitch) . acKind) q
      switchersIn = first : [a | Just a <- map acActor (SV.toList following)]
  modify' (\b -> b {bQueue = SV.drop (SV.length following) (bQueue b)})
  b <- get
  let speedOf a = monSpeed (monOf b a)
  -- battle.speedSort(allActive): comparePriority on Pokemon objects reduces to cached speed
  allActive <- speedSortWith (\x y -> compare (speedOf y) (speedOf x)) (getAllActive True b)
  -- this.battle.speedOrder = allActive.map(a => a.getFieldPositionValue()); singles: side.n + 2 * position
  modify' (\bb -> bb {bSpeedOrder = U.fromList [playerIx p | Actor p _ <- allActive]})
  fieldEvent dx EvSwitchIn (Just switchersIn)

-- ---------------------------------------------------------------------------
-- Moves

-- | @actions.runMove@ + @useMove@ + @trySpreadMoveHit@ (battle-actions.ts) for a supported move or
-- Struggle (slot -1: no PP is deducted and the move is typeless with recoil).
{-# INLINABLE runMove #-}
runMove :: MonadEngine m => Format -> Dex -> Actor -> Int -> Eng m ()
runMove fmt dx user slot = runMovePrio fmt dx user slot Nothing

-- | 'runMove' with the priority of the queued action (slice 8e). Showdown's @getActionSpeed@ writes the priority that the
-- @ModifyPriority@ events gave into @action.move.priority@ (battle.ts 2702), and @runMove@ reads it back off the same ActiveMove
-- (@baseMove.priority@, 283): the move in use carries it, which Psychic Terrain's @onTryHit@ reads (a Prankster status move has priority
-- 1). @pranksterBoosted@ is set on the same object by Prankster's handler: 'Engine.Queue.actionSpeedOf' records it in the action
-- ('acPranksterBoosted') and it is carried here. 'Nothing' is the dex priority and no flag.
{-# INLINABLE runMovePrio #-}
runMovePrio :: MonadEngine m => Format -> Dex -> Actor -> Int -> Maybe (Int, Bool) -> Eng m ()
runMovePrio fmt dx user slot qprio = runMoveFull fmt dx user slot qprio (-1) False

-- | 'runMovePrio' with the options of @runMove@ that a caller may pass (battle-actions.ts 266-273): @sourceEffect@ (@src@: the 'Engine.Dex' index of the move that is the source
-- effect, -1 for none; slice 10z: Round's prioritized action) and @externalMove@ (@ext@: Dancer's re-entrant @runMove@, which skips the Encore override, the lock and the PP and
-- never sets @lastMove@; its source effect is the Dancer ability, which has no @pp@).
{-# INLINABLE runMoveFull #-}
runMoveFull :: MonadEngine m => Format -> Dex -> Actor -> Int -> Maybe (Int, Bool) -> Int -> Bool -> Eng m ()
runMoveFull fmt dx user@(Actor p _) slot qprio src ext = do
  -- battle-actions.ts 274: `pokemon.activeMoveActions++`, first thing in runMove
  modify' (modifyMon user (modTurn (\tn -> tn {mtActiveMoveActions = mtActiveMoveActions tn + 1})))
  b <- get
  let target = activeActor (other p) b
      um = monOf b user
  case (slot == -1, monMoves um SV.!? slot) of
    -- Struggle: `baseMove.id !== 'struggle'` skips OverrideAction (battle-actions.ts 277); pokemon.deductPP finds no Struggle slot and
    -- returns 0, which runMove allows for struggle
    (True, _) -> go target (inUse b (dxStruggle dx)) (dxMvStruggle dx) Nothing
    (False, Just ms) -> do
      -- slice 7c. runEvent('OverrideAction', pokemon, target, baseMove) (battle-actions.ts 278-287): Encore returns the encored move's id;
      -- `baseMove = getActiveMove(changedMove); baseMove.priority = priority` keeps the chosen move's priority, on the move in use too
      -- (Psychic Terrain's TryHit and the Tera floor read `move.priority`; the queue is not re-sorted either), and the target is `getRandomTarget(pokemon, baseMove)` ('go' recomputes it from the
      -- move). The slot whose PP is deducted is the new move's (`deductPP(baseMove)` finds it by id).
      let chosen = inUse b (moveData dx (msMove ms))
      -- (slice 10z: `!externalMove`, battle-actions.ts 277: a move run by Dancer skips the override)
      over <- if ext then pure RNone else runEvent dx EvOverrideAction user (Just target) (Just chosen) RNone
      case over of
        -- (`if (pranksterBoosted) baseMove.pranksterBoosted = pranksterBoosted`, 289)
        RText i | Just ix <- M.lookup i (dxMoveIx dx) -> go target ((moveData dx ix) {mvPriority = mvPriority chosen, mvPranksterBoosted = mvPranksterBoosted chosen}) ix (SV.findIndex ((== ix) . msMove) (monMoves um))
        _ -> go target chosen (msMove ms) (Just slot)
    -- slice 9d. slot -2, the lock `recharge` ('choiceActions'). Showdown has no `recharge` entry in moves.ts, so `runMove('recharge', ...)` is given a
    -- nonexistent move: `getActiveMove` of an unknown id is a copy of `{name: 'recharge', exists: false}` (dex-moves.ts 666-669), with priority 0 and no
    -- type, category or flags. What `runMove` does with it, line by line (battle-actions.ts 269-320):
    --   - `pokemon.activeMoveActions++` (above);
    --   - `getTarget(pokemon, 'recharge', targetLoc)`: the foe in singles, no draw;
    --   - `runEvent('OverrideAction', pokemon, target, baseMove)`: Encore returns its move, which only changes `baseMove` and the target, both unread
    --     below (no state, no draw: Encore's `onOverrideAction` is the whole handler), so the event is not run;
    --   - `setActiveMove(move, pokemon, target)` and `runEvent('BeforeMove', pokemon, target, move)`: mustrecharge's handler (priority 11, the first
    --     of every BeforeMove handler there is) logs `cant ... recharge`, removes the volatile and returns null, which ends the event; nothing else
    --     runs, so the nonexistent move is read by none;
    --   - `runEvent('MoveAborted', pokemon, target, move)`, `clearActiveMove(true)` and `pokemon.moveThisTurnResult = willTryMove` (null).
    -- It writes `activeMoveActions` and `moveThisTurnResult` (null) and nothing else: no PP (`deductPP` comes after BeforeMove), no `lastMove`
    -- (`moveUsed` comes after it), no `lastSuccessfulMoveThisTurn`. A placeholder move (Struggle's data under the id `recharge`) stands for the
    -- nonexistent one in the event; mustrecharge's handler reads none of its fields. The queue entry has priority 0 ('Engine.Queue.moveInSlot'): the
    -- action's priority events read a move with no category and no type, which no supported handler reacts to.
    -- (slice 9h: the queue's `runEvent('FractionalPriority', ...)` (Quick Claw) runs for this action too, in 'Engine.Queue'.)
    _ | slot == -2 -> go target ((inUse b (dxStruggle dx)) {mvId = "recharge", mvIx = -1 {- no dex move: the Map lookup of "recharge" gave -1 -}}) (-1) Nothing
    -- slice 10x. -(3 + index): the move Instruct queued for a Pokemon that has no slot of it (battle-actions.ts 336-342: `deductPP` finds no slot and returns 0, so `cant nopp`);
    -- the move runs up to there (BeforeMove) and fails with no PP deducted, as a slot out of PP does
    _ | slot <= -3 -> let ix = negate (slot + 3) in go target (inUse b (moveData dx ix)) ix Nothing
    _ -> pure ()
  where
    -- the move as the queue left it: its priority and its prankster flag
    inUse _ mv0 = mv0
      { mvPriority = maybe (mvPriority mv0) fst qprio
      , mvPranksterBoosted = maybe False snd qprio }
    -- @mix@: the Dex index of the move in use; @mslot@: the index of its move slot (Nothing: none, as for Struggle)
    go target mv0x mix mslot = do
      -- slice 10z. `move.isExternal = externalMove` (battle-actions.ts 300); the source effect reaches the use as `move.sourceEffect` (486-487)
      let mv = mv0x {mvExternal = ext, mvSourceEffect = src}
      -- runEvent('BeforeMove'): before PP is deducted; a move stopped here costs no PP and returns from
      -- runMove without the closing resolveFaints / checkWin (there is nothing to resolve), and does not set lastMove
      -- (a move on the user targets the user: battle.getRandomTarget returns the Pokemon for 'self')
      -- (battle.getRandomTarget: `self`, `all`, `allySide` and `allyTeam` return the Pokemon; foeSide the foe)
      let eventTarget = if mrTarget (mvRule mv) `elem` [TargetSelf, TargetAllySide, TargetAllyTeam, TargetAll] then user else target
      -- runMove (battle-actions.ts 302): `this.battle.setActiveMove(move, pokemon, target)`, before BeforeMove
      setActiveMove dx user mv
      beforeRelay <- runEvent dx EvBeforeMove user (Just eventTarget) (Just mv) RNone
      let proceed = relayTruthy beforeRelay
      -- a move stopped here: `runEvent('MoveAborted', pokemon, target, move)` (slice 9d: twoturnmove's `onMoveAborted` ends a charge, and Destiny Bond's, 9c),
      -- `clearActiveMove(true)` (309), and `pokemon.moveThisTurnResult = willTryMove` (319): false for the handlers that return false (par, frz,
      -- flinch, taunt, choicelock), null for the ones that return null (mustrecharge, Destiny Bond, Focus Punch: 'RNull', slice 9d)
      unless proceed $ do
        void (runEvent dx EvMoveAborted user (Just eventTarget) (Just mv) RNone)
        clearActiveMoveFailed
        setMoveResult user (if beforeRelay == RNull then MoveNull else MoveFalse)
      -- battle-actions.ts 328-333: `if (move.beforeMoveCallback) { if (move.beforeMoveCallback.call(this.battle, pokemon, target, move)) { clearActiveMove(true);
      -- pokemon.moveThisTurnResult = false; return } }`, after BeforeMove and before the PP is paid (slice 10f: Focus Punch's, which has lost its focus). No MoveAborted event.
      cbStop <- if proceed then moveBeforeMoveCallback dx user mv else pure False
      when cbStop (clearActiveMoveFailed >> setMoveResult user MoveFalse)
      when (proceed && not cbStop) $ do
        -- battle-actions.ts 336-352: `if (!externalMove) { const lockedMove = pokemon.getLockedMove(); if (!lockedMove) { if (!pokemon.deductPP(...) &&
        -- move.id !== 'struggle') {`cant nopp`; moveThisTurnResult = false; return} } else sourceEffect = lockedmove; pokemon.moveUsed(...) }`.
        -- A locked move deducts no PP, and its `useMove` has a source effect with no `pp`, so no Pressure PP either ('useMove''s @fromPPless@).
        -- (`useMoveInner` also takes `move.ignoreAbility = sourceEffect.ignoreAbility` (undefined for a condition) and `move.sourceEffect = 'lockedmove'` (470-471): no lock
        -- move has `ignoreAbility`, and `sourceEffect` is read only for `snatch` and the Pledge ids.)
        -- (slice 10z: `if (!externalMove)`: a move run by Dancer has no lock, no PP and no `moveUsed`)
        lock <- if ext then pure Nothing else getLockedMove dx user
        b <- get
        let um = monOf b user
            locked = isJust lock
            struggling = slot == -1
            hasPP = case mslot of
              Just i -> maybe False ((> 0) . msPP) (monMoves um SV.!? i)
              Nothing -> False
            -- battle-actions.ts 323-326, after BeforeMove: `if (move.flags['cantusetwice'] && pokemon.lastMove?.id === move.id) pokemon.addVolatile(move.id)`, a volatile
            -- "used exclusively for a hint later" (370-372). Encore's override or Instruct makes Blood Moon or Gigaton Hammer run twice in a row. The volatile itself is
            -- not kept: its `addVolatile` has no listener that draws or acts on these ids (`TryAddVolatile` has at most one handler per order class in singles), and
            -- AfterMove removes it within the same action. LATENT: a run stopped between the two (no PP left, 340-342) leaves Showdown's volatile on the Pokemon.
            twice = mrCantUseTwice (mvRule mv) && monLastMove um == mix
        -- pokemon.deductPP (battle-actions.ts 339), after BeforeMove: `if (!pokemon.deductPP(baseMove, null, target) && move.id !== 'struggle')`
        -- the move fails (`cant nopp`) and returns. deductPP returns 0 for a move with no slot or no PP left. (A chosen move always has PP
        -- at the request, but BeforeMove can no longer hide that: Encore's override can name a move whose PP ran out this turn.)
        -- the PP check fails: `cant nopp`, `clearActiveMove(true)` (341) and `moveThisTurnResult = false` (342)
        -- slice 10 base. pokemon.ts 913: `deductPP` sets `ppData.used = true` before it tests the PP, so a slot with none left is marked too
        unless (locked || ext) $ forM_ mslot $ \i ->
          modify' (modifyMon user (\m -> m {monMoves = SV.imap (\j x -> if j == i then x {msUsed = True} else x) (monMoves m)}))
        -- (battle-actions.ts 340: `this.battle.add('cant', pokemon, 'nopp', move)`; the recharge placeholder move, which has no dex index, is named `recharge`: a Dancer's
        -- copied dance move runs BeforeMove first and ends the Pokemon's recharge, so its own recharge action then finds the volatile gone, runs on and has no PP to pay)
        unless (locked || ext || struggling || hasPP) (emitB (\bF -> MCant (identOf bF user) [Literal LNoPp, if mvIx mv < 0 then Literal LRecharge else moveBareIx dx (mvIx mv)] []) >> clearActiveMoveFailed >> setMoveResult user MoveFalse)
        when (locked || ext || struggling || hasPP) $ do
          unless (locked || ext) $ forM_ mslot $ \i ->
            modify' (modifyMon user (\m -> m {monMoves = SV.imap (\j x -> if j == i then x {msPP = msPP x - 1} else x) (monMoves m)}))
          -- pokemon.moveUsed(move, targetLoc) (battle-actions.ts 354; pokemon.ts 920-935): `this.lastMove = move`
          unless ext $ modify' (modifyMon user (\m -> m {monLastMove = mix}))
          -- slice 10z. battle-actions.ts 358-360: `const noLock = externalMove && !pokemon.volatiles['lockedmove']`, before the use
          noLock <- gets (\bb -> ext && not (SV.any (\(Volatile i _) -> i == fromEnum CLockedMove) (monVolatiles (monOf bb user))))
          -- (slice 10z: a use with a source effect that has `pp` (Round's prioritized action) pays Pressure as a called move does: `callerMoveForPressure`, 540-541; Dancer's source, an
          -- ability, has none, so a Dancer's use runs no DeductPP at all)
          let ppSource | ext = PPDancer
                       | locked = PPLocked
                       | src >= 0 = PPOf (mvId (moveData dx src))
                       | otherwise = PPOwn
          -- (slice 10z: `useMoveInner` takes `move.ignoreAbility = sourceEffect.ignoreAbility` whenever there is a source effect (battle-actions.ts 486-489): a locked move's is a
          -- condition and Dancer's an ability, both `undefined`, so such a use starts without its own `ignoreAbility`; Round's source effect is the first Round's ActiveMove, whose
          -- flag only a Mold Breaker-family user sets, and its only target is that user. A plain move has no source effect: `battle.effect` is empty at the top level)
          let mvUse = if locked || ext then mv {mvIgnoreAbility = False} else mv
          didSomething <- useMove fmt dx ppSource user target mvUse
          -- slice 10 base. battle-actions.ts 366: `this.battle.lastSuccessfulMoveThisTurn = moveDidSomething ? this.battle.activeMove?.id ?? null : null`
          activeNow <- gets bActiveMove
          modify' (\bb -> bb {bLastSuccessfulMoveThisTurn = if didSomething then maybe (-1) muMove activeNow else -1})
          -- runMove (battle-actions.ts 363-369), after useMove: `if (this.battle.activeMove) move = this.battle.activeMove`, then `singleEvent('AfterMove', move, null,
          -- pokemon, target, move)` and `runEvent('AfterMove', pokemon, target, move)` (Eject Pack's onAnyAfterMove). Gen 9 restores no active move after a nested use
          -- (416 is for gen <= 4), so after Sleep Talk `move` is the move it called (and after a Magic Bounce the bounced one, the same move); a move that cleared
          -- the active move leaves the chosen one. A move stopped before useMove (BeforeMove, the PP check) returns earlier and reaches neither.
          active <- gets bActiveMove
          -- (Showdown hands AfterMove the active move object, with every field the use mutated; here only `type` is carried over ('muType'), which Charge's `onAfterMove` reads. The
          -- other mutated fields, `hasSheerForce` and `hitTargets`, are read by one AfterMove handler, Sparkling Aria's (moves.ts 17374), which `moveAfterMove` runs: with Sheer Force
          -- the burn-curing volatile is never added, so the clearing that `move.hasSheerForce` asks for finds none, and `hitTargets` holds the one target in singles. Beak Blast, Spit Up,
          -- Rollout and Ice Ball read none of the move's fields.)
          let lastMv = case active of
                Just (MoveInUse _ _ ix _ _ ty) | ix >= 0, ix /= mvIx mv -> (moveData dx ix) {mvType = ty}
                Just (MoveInUse _ _ _ _ _ ty) -> mv {mvType = ty}
                _ -> mv
          void (singleMoveEvent dx EvAfterMove user (Just target) lastMv)
          -- (slice 9g: the move's own onAfterMove has a body to run: Sparkling Aria's volatile and burn cure)
          moveAfterMove dx user target lastMv
          void (runEvent dx EvAfterMove user (Just target) (Just lastMv) RNone)
          -- battle-actions.ts 370-372: `if (move.flags['cantusetwice'] && pokemon.removeVolatile(move.id)) this.battle.add('-hint', ...)` (`removeVolatile` is false
          -- without HP, pokemon.ts 2058, and for any id but the volatile's)
          when (twice && mvIx lastMv == mix) $ do
            alive <- gets (\bb -> monHp (monOf bb user) > 0)
            when alive (emit (MHint ("Some effects can force a Pokemon to use " <> moveName dx mix <> " again in a row.")))
          -- slice 10z. battle-actions.ts 374-401: Dancer's re-entrant `runMove`, after the AfterMove events and before the faints are resolved
          when (didSomething && moveHasFlag FlDance (mvRule lastMv) && not (mvExternal lastMv)) (dancers fmt dx user lastMv)
          -- battle-actions.ts 402: `if (noLock && pokemon.volatiles['lockedmove']) delete pokemon.volatiles['lockedmove']` (a plain delete: no End event)
          when noLock (modify' (modifyMon user (removeVolatile dx (fromEnum CLockedMove))))
          -- resolveFaints(); checkWin()
          resolveFaints dx False True
          void (checkWin Nothing)

-- | slice 10z. ESCAPE HATCH: Dancer's re-entrant @runMove@ (battle-actions.ts 374-401), for a dance move that did something and was not itself run by Dancer. Every other active Pokemon
-- that has the ability (not suppressed) and is not semi-invulnerable dances in turn: in singles that is the foe alone, so the sort (lowest Speed stat first, ties to the ability held
-- the least time) has one entry. For each, `if (this.battle.resolveFaints()) break` (the battle ended in that call), a fainted dancer is skipped, and then
-- `runMove(move.id, dancer, dancersTargetLoc, { sourceEffect: dancer, externalMove: true })`: the dancer's target is the user (`!targetOf1stDance.isAlly(dancer) && pokemon.isAlly(dancer)`
-- is false for a foe). The move is found by id (it need not be in the dancer's slots): the index-coded slot of 'runMoveFull'.
{-# INLINABLE dancers #-}
dancers :: MonadEngine m => Format -> Dex -> Actor -> MoveData -> Eng m ()
dancers fmt dx (Actor p _) mv = do
  b <- get
  let q = other p
      foe = activeActor q b
      candidates = [foe | sHasActive (sideOf q b), not (monFainted (monOf b foe)), hasAbility dx b foe (dxAbDancer dx), not (isSemiInvulnerable (monOf b foe))]
      ix = mvIx mv
      loop [] = pure ()
      loop (d : ds) = do
        before <- gets bResult
        resolveFaints dx False True
        after <- gets bResult
        -- (`resolveFaints` is true when the win check ended the battle in this call, undefined when it had ended before)
        unless (before == Ongoing && after /= Ongoing) $ do
          fainted <- gets (\bb -> monFainted (monOf bb d))
          unless fainted $ do
            emitB (\bF -> MActivate (Just (identOf bF d)) [abilityFull dx "dancer"] []) -- (battle-actions.ts 395: `-activate`, the dancer, `ability: Dancer`, then its `runMove`)
            runMoveFull fmt dx d (negate (3 + ix)) Nothing (-1) True
          loop ds
  when (ix >= 0) (loop candidates)

-- | The hit steps of @trySpreadMoveHit@ (battle-actions.ts): target check, type immunity, accuracy, then the
-- hit loop. Spread targets and @randomNormal@ reach the one foe in singles ('TargetFoe'); a move on the
-- user ('TargetSelf') skips immunity and accuracy (@hitStepAccuracy@: a self-targeted status move).
{-# INLINABLE useMove #-}
useMove :: MonadEngine m => Format -> Dex -> PPSource -> Actor -> Actor -> MoveData -> Eng m Bool
useMove fmt dx fromPPless user target mv0 = do
  -- battle-actions.ts 434-438 (@useMove@): `pokemon.moveThisTurnResult = undefined; const oldMoveResult = pokemon.moveThisTurnResult; const moveResult =
  -- this.useMoveInner(...); if (oldMoveResult === pokemon.moveThisTurnResult) pokemon.moveThisTurnResult = moveResult`: a use that wrote null
  -- itself (a Protect-blocked move, 'useMoveWith') keeps it, any other gets the move's result
  setMoveResult user MoveUndefined
  moveResult <- useMoveInner fmt dx fromPPless user target mv0
  now <- gets (monMoveThisTurnResult . (`monOf` user))
  when (now == MoveUndefined) (setMoveResult user (if moveResult then MoveTrue else MoveFalse))
  pure moveResult

-- | slice 9b. What a use of a move was called by (battle-actions.ts 540-551, `sourceEffect` and `callerMoveForPressure`): the player's choice or an effect with no
-- @pp@ (a lock, Dancer, Magic Bounce): no @DeductPP@ at all; a move that has @pp@ (Sleep Talk): the Pressure PP of the called move comes off the caller's slot
-- ('PPOf', the caller's id); nothing: the move's own slot ('PPOwn').
--
-- The cases with no @pp@ say which effect called the move, which the @|move|@ line cites (@[from] ...@, battle-actions.ts 521-523): a lock (@lockedmove@), Dancer
-- ('PPDancer', the @sourceEffect@ of the re-entrant @runMove@) and Magic Bounce. A caller with @pp@ is the move whose 'mvSourceEffect' the move in use carries.
data PPSource = PPOwn | PPLocked | PPDancer | PPBounce | PPOf !T.Text
  deriving (Eq)

-- | @pokemon.moveThisTurnResult = result@.
setMoveResult :: Monad m => Actor -> MoveResult -> Eng m ()
setMoveResult a r = modify' (modifyMon a (modTurn (\tn -> tn {mtMoveThisTurnResult = r})))

-- | @useMoveInner@ (battle-actions.ts 445-640): the result is @moveResult@, whether the move did something.
{-# INLINABLE useMoveInner #-}
useMoveInner :: MonadEngine m => Format -> Dex -> PPSource -> Actor -> Actor -> MoveData -> Eng m Bool
useMoveInner fmt dx fromPPless user target mv0 = do
  -- slice 10 base. battle-actions.ts 455: `pokemon.lastMoveUsed = move` (after the `instruct` / `custapberry` source reset, before anything reads the move)
  modify' (modifyMon user (\m -> m {monLastMoveUsed = mvIx mv0, monLastMoveUsedType = mvType mv0}))
  (mv, modifyRelay) <- prepareMoveInUse dx user target mv0
  -- slice 9c. battle-actions.ts 504-506: `move = this.battle.runEvent('ModifyMove', ...)`; `if (!move || pokemon.fainted) return false`: a handler that returns false
  -- (Heal Block's and Throat Chop's `onModifyMove`, for a move that `BeforeMove` did not see: a called one) ends the use before Pressure and the hit steps
  stillThere <- gets (\bb -> not (monFainted (monOf bb user)))
  -- slice 10 base. battle-actions.ts 529-532: `if (!target) { this.battle.attrLastMove('[notarget]'); this.battle.add('-fail', pokemon); return false }`, after the move is
  -- announced and before Pressure and the hit steps: a move on `adjacentAlly` has no target in singles ('TargetNone'). No MoveFail event (the use returns before it).
  if modifyRelay == RBool False || not stillThere then pure False else do
    -- battle-actions.ts 507-525: `this.battle.addMove('move', pokemon, movename, `${target!}${attrs}`)`, where @attrs@ is `|[from] ${sourceEffect.fullname}` for a move
    -- with a source effect. @target@ is the Pokemon `getRandomTarget` gives for the move as `ModifyMove` left it (its own for a move on the user, the side or the
    -- field; the foe, a fainted one too, for the others; none (`null`) for an `adjacentAlly` move in singles).
    bL <- get
    let ownSide = mrTarget (mvRule mv) `elem` [TargetSelf, TargetAllySide, TargetAllyTeam, TargetAll]
        lineTarget
          | mrTarget (mvRule mv) == TargetNone = TgtNull
          | ownSide = TgtIdent (identOf bL user)
          | otherwise = TgtIdent (identOf bL target)
    emit (MMove (identOf bL user) (mvIx mv) lineTarget [TFrom e | Just e <- [moveFrom dx fromPPless mv]])
    if mrTarget (mvRule mv) == TargetNone
      then attrLastMove [TNoTarget] >> emitB (\bF -> MFail (identOf bF user) [] []) >> pure False
      else useMovePressure fmt dx fromPPless user target mv

-- | The first steps of 'useMoveInner' that settle the move in use (battle-actions.ts 492-503): @setActiveMove@, the @ModifyType@ and @ModifyMove@ events, and
-- Struggle's @onModifyMove@. Returns the move as those left it and @ModifyMove@'s result (a falsy one ends the use). Split off so that "Engine.DamageQuery" prepares
-- a move exactly as a use does.
{-# INLINE prepareMoveInUse #-}
prepareMoveInUse :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m (MoveData, Relay)
prepareMoveInUse dx user target mv0 = do
  -- useMoveInner (battle-actions.ts 494-497): singleEvent('ModifyType') and singleEvent('ModifyMove') on the move change
  -- the move in use (the copy made for this use: accuracy, type, power, ...), then runEvent('ModifyType') and
  -- runEvent('ModifyMove') run the other effects' handlers (a frozen user of a defrost move thaws:
  -- conditions.ts frz.onModifyMove; no other supported effect changes the move). The target they see is the one
  -- `getRandomTarget` gives (a move on the user targets the user). Every later step of the use reads the changed move.
  -- Showdown re-picks the target (`getRandomTarget`) after a ModifyMove that changes `move.target` (battle-actions.ts 497-503): a non-Ghost Curse then has
  -- its user as the target of the next events, where this keeps the move's own target for them. No ModifyType or ModifyMove handler reads the event's target (the
  -- holder is the user), and Curse is the only move that retargets there, so the difference is unobservable on the whitelist.
  let eventTarget = if mrTarget (mvRule mv0) `elem` [TargetSelf, TargetAllySide, TargetAllyTeam, TargetAll] then user else target
  -- useMoveInner (battle-actions.ts 492): `this.battle.setActiveMove(move, pokemon, target)`, before the ModifyType and ModifyMove events.
  -- Showdown's ActiveMove is one object that those handlers mutate: 'mvIgnoreAbility' of the changed move is set again after them
  -- (Mold Breaker sets it in onModifyMove, 8f). There is no restore after a nested useMove in Gen 9 (battle-actions.ts 415-417 restores only for `gen <= 4`).
  setActiveMove dx user mv0
  mvT <- singleMoveEvent dx EvModifyType user (Just eventTarget) mv0
  mv1 <- singleMoveEvent dx EvModifyMove user (Just eventTarget) mvT
  -- struggle.onModifyMove (data/moves.ts 18230-18233): `move.type = '???'` and `-activate`, `move: Struggle`
  when (isMove mv0 (dxMvStruggle dx)) (emitB (\bF -> MActivate (Just (identOf bF user)) [moveFull dx "struggle"] []))
  -- the holders' handlers edit the move ('MoveEdit'): ModifyType's result is the move ModifyMove sees (battle-actions.ts 502-503)
  let edited r m = case r of
        RMoveEdits es@(_ : _) -> applyMoveEdits es m
        _ -> m
  mvTy <- (`edited` mv1) <$> runEvent dx EvModifyType user (Just eventTarget) (Just mv1) (RMoveEdits [])
  modifyRelay <- runEvent dx EvModifyMove user (Just eventTarget) (Just mvTy) (RMoveEdits [])
  let mv = modifyRelay `edited` mvTy
  setActiveMove dx user mv
  -- (slice 10z: `lastMoveUsed` is this same ActiveMove, whose type the events above have changed: Conversion 2 reads it)
  modify' (modifyMon user (\m -> m {monLastMoveUsedType = mvType mv}))
  pure (mv, modifyRelay)

-- | The type that a move has if it is used now, by the events that decide it alone ('prepareMoveInUse' also runs those that draw a power or weigh the stats): the move's own (Weather Ball, Tera Blast) and its
-- user's (Pixilate).
moveTypeInUse :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Int
moveTypeInUse dx user target mv0 = do
  mvT <- singleMoveEvent dx EvModifyType user (Just target) mv0
  r <- runEvent dx EvModifyType user (Just target) (Just mvT) (RMoveEdits [])
  pure $ mvType $ case r of
    RMoveEdits es@(_ : _) -> applyMoveEdits es mvT
    _ -> mvT

-- | The effect that called a move, as the @|move|@ line's @[from]@ cites it (@sourceEffect.fullname@, battle-actions.ts 521-523): the @lockedmove@
-- condition, the Dancer or Magic Bounce ability, or the move that called it (Sleep Talk, Round).
moveFrom :: Dex -> PPSource -> MoveData -> Maybe EffectName
moveFrom dx pp mv = case pp of
  PPOwn -> Nothing
  PPLocked -> Just (Bare (ECond CLockedMove))
  PPDancer -> Just (Full (EAbility (dxAbDancer dx)))
  PPBounce -> Just (Full (EAbility (M.findWithDefault (-1) "magicbounce" (dxAbilityIx dx))))
  PPOf _ -> Just (Full (EMove (mvSourceEffect mv)))

-- | The rest of 'useMoveInner' once the move is settled (slice 9c: split off so that a falsy @ModifyMove@ result can end the use).
{-# INLINABLE useMovePressure #-}
useMovePressure :: MonadEngine m => Format -> Dex -> PPSource -> Actor -> Actor -> MoveData -> Eng m Bool
useMovePressure fmt dx fromPPless user target mv = do
  -- useMoveInner (battle-actions.ts 540-551): the Pressure targets of the move pay for it, after the move is announced and before
  -- its `TryMove` and the hit steps. `runEvent('DeductPP', source, pokemon, move)` runs once per Pressure target and its numbers are
  -- summed; `pokemon.deductPP(moveOrMoveName, extraPP)` then takes them from the move's slot (pokemon.ts 909-923: nothing when the move
  -- has no slot, as Struggle, or its PP is 0 already; the PP stops at 0). `getMoveTargets` (pokemon.ts 812-873) gives the targets:
  -- the foe for a move on one foe (none when it has fainted: the move has no targets), the user alone for a move on itself or its
  -- side, the user and the foe (a fainted one too: `foes(true)`) for a move on the field, none for a move on the foe's side, and for
  -- a move with `mustpressure` (Spikes, Stealth Rock, Toxic Spikes) the foe that has not fainted, whatever its target.
  b <- get
  let foeAlive = not (monFainted (monOf b target))
      rule = mvRule mv
      pressureTargets
        | mrMustPressure rule = [target | foeAlive]
        | otherwise = case mrTarget rule of
            TargetFoe -> [target | foeAlive]
            TargetSelf -> [user]
            TargetAllySide -> [user]
            TargetAllyTeam -> [user] -- slice 9c: `alliesAndSelf()` (pokemon.ts 812-826)
            TargetFoeSide -> []
            TargetAll -> [user, target]
            TargetNone -> [] -- slice 10 base: `useMoveInner` already ended the use
  -- `if (!sourceEffect || callerMoveForPressure)` (540-541): a use called with a source effect that has no `pp` (Magic Bounce's nested use,
  -- 'bounceMove': `sourceEffect` is the running effect, 451) runs no DeductPP at all
  -- (slice 9b: a use called by a move with `pp`, Sleep Talk's, does run it: `callerMoveForPressure` is that move, and the PP comes off its slot)
  unless (fromPPless `elem` [PPLocked, PPDancer, PPBounce]) $ do
    drops <- mapM (\pt -> runEvent dx EvDeductPP pt (Just user) (Just mv) RNone) pressureTargets
    let extraPP = sum [n | RInt n <- drops]
        payer = case fromPPless of
          PPOf caller -> caller
          _ -> mvId mv
        slotOf = SV.findIndex (\ms -> mvId (moveData dx (msMove ms)) == payer) (monMoves (monOf b user))
    when (extraPP > 0) $ forM_ slotOf $ \i ->
      modify' (modifyMon user (\m -> m {monMoves = SV.imap (\j x -> if j == i && msPP x > 0 then x {msPP = max 0 (msPP x - extraPP)} else x) (monMoves m)}))
  -- slice 9d. battle-actions.ts 539-546: `singleEvent('TryMove', move, null, pokemon, target, move)` (553) then `runEvent('TryMove', pokemon, target, move)` (555), after (slice 9i: its Metronome item's volatile listens to the runEvent, 'moveTryMove')
  -- the Pressure PP and before the target checks and the hit steps (a charge move charges against a target that has fainted). A falsy result is
  -- the use's result and ends it: `return tryMoveResult`, where `useMove` then writes `moveThisTurnResult = null` (null: the charge turn)
  tried <- moveTryMove dx user target mv
  if relayTruthy tried
    then do
      -- slice 9g. useMoveInner (battle-actions.ts 568-570), after `TryMove` and before the targets are tested or any hit step runs:
      -- `if (this.battle.gen !== 4 && move.selfdestruct === 'always') this.battle.faint(pokemon, pokemon, move)` (Explosion, Misty Explosion). The user's HP
      -- is 0 from here on, though it has not fainted: the move goes on, and the faint is resolved after the hits.
      when (mrSelfDestruct rule == SelfDestructAlways) $ modify' (faintMon user (Just user) moveCause)
      moveResult <- useMoveWith fmt dx user target mv
      -- slice 9g. useMoveInner (battle-actions.ts 594-601): `if (!moveResult) { ...; this.battle.singleEvent('MoveFail', move, null, target, pokemon, move); ...;
      -- return false }`. A move with no target returned earlier (576-580: `-fail`, false), so it has no MoveFail (the foe has fainted: 'useMoveWith' fails
      -- it with no draw).
      when (not moveResult && (foeAlive || mrTarget rule /= TargetFoe)) (moveFail dx user mv)
      pure moveResult
    else do
      when (tried == RNull) (setMoveResult user MoveNull)
      pure False

-- | 'useMoveInner' after the @ModifyType@ and @ModifyMove@ events: the rest of @useMoveInner@ and the hit steps, which read the
-- move in use. The result is @useMoveInner@'s @moveResult@ (false where a step failed, as @trySpreadMoveHit@'s @moveResult@ is
-- `!!targets.length`); a move that was blocked with NOT_FAIL (Protect) writes `moveThisTurnResult = null` itself.
{-# INLINABLE useMoveWith #-}
useMoveWith :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m Bool
useMoveWith fmt dx user target mv
  -- slice 9e: Future Sight's @onTry@ ends the move before any hit step ('futureSightMove')
  | Just (BNative NFutureSightTry) <- moveSpec mv POwn EvTry >>= hsBody = futureSightMove dx user target mv
  | otherwise = useMoveWith' fmt dx user target mv

-- | slice 9e. @trySpreadMoveHit@ (battle-actions.ts 656-668) of Future Sight: `singleEvent('Try', move, null, pokemon, targets[0], move)` is the move's
-- @onTry@, which adds the @futuremove@ slot condition to the target's slot and returns NOT_FAIL: a falsy value that is not @false@, so no @-fail@, and
-- `return hitResult === NOT_FAIL` makes the move a success with no @PrepareHit@, no hit step and no @moveThisTurnResult@ of null. A slot that already has a
-- future move fails the move (`return false`). There is no @monFainted@ test: `getMoveTargets` keeps a fainted target for a @futuremove@ move (pokemon.ts
-- 859), so Future Sight can be set on a slot whose Pokemon has just fainted; the Pressure targets then have none in play ('useMoveInner').
{-# INLINABLE futureSightMove #-}
futureSightMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
futureSightMove = futureSightTry

-- | slice 9e. The delayed hit of a future move: @this.actions.trySpreadMoveHit([target], data.source, hitMove, true)@ (data/conditions.ts 411): `notActive` makes it
-- @setActiveMove(move, pokemon, targets[0])@ first; the move has no @onTry@ ('bareEffect'). Its result is not used.
{-# INLINABLE futureHit #-}
futureHit :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m ()
futureHit fmt dx source target mv = do
  setActiveMove dx source mv
  void (useMoveWith' fmt dx source target mv)

-- | 'useMoveWith' for a move that is not Future Sight's setup: Fling's @PrepareHit@ (slice 9h), then the hit steps.
{-# INLINABLE useMoveWith' #-}
useMoveWith' :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m Bool
useMoveWith' fmt dx user target mv = case moveSpec mv POwn EvPrepareHit >>= hsBody of
  -- slice 9h. Fling's @onPrepareHit@ (data/moves.ts 5738-5773) edits the move in use (its power, its @onHit@ or secondaries) and can fail it, so it runs
  -- here, at the place of `singleEvent('PrepareHit', move, {}, targets[0], pokemon, move)` (battle-actions.ts 657: after the move's @onTry@, which
  -- Fling has none of, and after `getMoveTargets` left a target), and the rest of the use reads the changed move. A fainted target leaves no target:
  -- the move fails before that step, in 'useMoveHit'.
  Just (BNative NFlingPrepareHit) -> do
    fainted <- gets (\b -> monFainted (monOf b target))
    if fainted then useMoveHit fmt dx user target mv else do
      prepared <- flingPrepare dx user mv
      case prepared of
        Just mv' -> useMoveHit fmt dx user target mv'
        Nothing -> emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill] >> pure False -- `return false` from onPrepareHit: `-fail`, `[still]` (battle-actions.ts 660-664), and the move did not work
  _ -> useMoveHit fmt dx user target mv

-- | 'useMoveWith'' for the move as the @PrepareHit@ step left it: the hit steps by the move's target.
{-# INLINABLE useMoveHit #-}
useMoveHit :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m Bool
useMoveHit fmt dx user target mv = case mrTarget rule of
  -- trySpreadMoveHit (battle-actions.ts 656): the move's own onTry first, on the user (Teleport fails when the side cannot switch)
  -- (slice 7a: then `singleEvent('PrepareHit', move, {}, targets[0], pokemon, move) && runEvent('PrepareHit', pokemon, targets[0], move)`
  -- (656-658): Protect and its kin fail here, on the stall draw or when the user moves last; a falsy result ends the move)
  TargetSelf -> do
    tried <- moveTry dx user user mv
    prepared <- if tried then movePrepareHit dx user mv else pure False
    ran <- if prepared then relayTruthy <$> runEvent dx EvPrepareHit user (Just user) (Just mv) RNone else pure False
    -- The Invulnerability, TryHit and BreakProtect steps of a self-targeted move are skipped, a Dancer's or Instruct's repeat included: `runEvent` runs the handlers left to right
    -- with no draw, and none acts on the user's own hit (a Protect user holds no protect volatile when it moves, Protect has no `protect` flag, and every TryHit handler tests
    -- `target !== source`).
    -- (trySpreadMoveHit's first return, `if (!hitResult) return hitResult === NOT_FAIL` (battle-actions.ts 664): false, and no null)
    -- slice 10z. battle-actions.ts 777-801: `ModifyAccuracy` runs for every move that is not an OHKO one; only the `Accuracy` event is skipped, for a Status move whose target
    -- is literally `self` (796-801). This engine skips both for the moves on the user, except those whose target is no literal `self` ('dxMvAccuracyOnUser': Acupressure's
    -- `adjacentAllyOrSelf` (data/moves.ts 163), and the `allies` of Howl, Jungle Healing, Life Dew and Lunar Blessing, which `Engine.Rule` reads as a move on the user; found by
    -- viewd-14001 and the fixallyacc set: the `micleberry` volatile's `onSourceAccuracy` (data/items.ts 4107-4119) ended at Jungle Healing): they run `ModifyAccuracy` and `Accuracy` on the user. LATENT, unreachable in singles: the skipped `ModifyAccuracy` of another self move could
    -- draw only if two of its handlers tied: Victory Star is rejected (Victini is not in Gen 9), the user's ability and item handlers differ in priority (-1 and -2), and Gravity's is alone.
    -- Acupressure's: no handler changes the relay `true`, but the speed sort of tied handlers draws
    -- (No Guard on both Pokemon at one speed: `onAnyAccuracy`, abilities.ts 2971)
    when (ran && any (isMove mv) (dxMvAccuracyOnUser dx)) $ do
      void (runEvent dx EvModifyAccuracy user (Just user) (Just mv) (RBool True))
      void (runEvent dx EvAccuracy user (Just user) (Just mv) (RBool True))
    if ran then afterSecondarySelf user user (statusMove dx user user mv) else pure False
  -- getMoveTargets (pokemon.ts 812): foeSide -> the foes (fainted ones too), allySide -> the allies and the user,
  -- all -> both, and tryMoveHit takes targets[0]: the foe for foeSide, the user for allySide and all
  TargetFoeSide -> afterSecondarySelf user target (sideMove dx user target mv)
  TargetAllySide -> afterSecondarySelf user user (sideMove dx user user mv)
  TargetAllyTeam -> afterSecondarySelf user user (sideMove dx user user mv) -- slice 9c: tryMoveHit (battle-actions.ts 573: `allyTeam` goes through it as `allySide` does)
  TargetAll -> afterSecondarySelf user user (sideMove dx user user mv)
  -- slice 10 base: `adjacentAlly` has no target in singles: 'useMoveInner' ends the use before this point
  TargetNone -> pure False
  TargetFoe -> do
    b <- get
    let tm = monOf b target
        um = monOf b user
    -- getMoveTargets (battle-actions.ts ~842-859, pokemon.ts getMoveTargets): a fainted target leaves no
    -- targets, so the move fails before any draw. getRandomTarget in singles returns foe.active[0] even when
    -- it has fainted; the spread targets (allAdjacentFoes, allAdjacent) use side.foes(), which skips it.
    -- (`if (!targets.length) { ...; return false }`, battle-actions.ts 576-580: moveResult false)
    -- (battle-actions.ts 576-577: `if (!targets.length) { this.battle.attrLastMove('[notarget]'); this.battle.add('-fail', pokemon); return false }`)
    if monFainted tm then attrLastMove [TNoTarget] >> emitB (\bF -> MFail (identOf bF user) [] []) >> pure False else do
     -- hitStepTryHitEvent (battle-actions.ts 709, step 1 of trySpreadMoveHit): runEvent('TryHit', targets, pokemon, move);
     -- a falsy result removes the target and the move fails before any draw (Psychic Terrain, Overcoat). It is sorted
     -- left to right (never a draw). Self-targeted moves skip it here: no handler acts on one (Psychic Terrain returns
     -- for `effect.target === 'self'`, Overcoat for `target === source`).
     -- (The Invulnerability event (step 0) is run below, and the move's own @Try@ event by 'moveTry'.)
     -- trySpreadMoveHit (battle-actions.ts 656-657): singleEvent('PrepareHit', move, {}, target, pokemon, move) (Ivy Cudgel
     -- logs), then runEvent('PrepareHit', pokemon, target, move), before the hit steps
     -- (656: `singleEvent('Try', move, null, pokemon, targets[0], move) && singleEvent('PrepareHit') && runEvent('PrepareHit')`:
     -- the move's own onTry first, whose falsy result fails the move: Poltergeist against a target with no item)
     tried <- moveTry dx user target mv
     when tried (void (singleMoveEvent dx EvPrepareHit target (Just user) mv) >> movePrepareHitAnim dx user mv)
     prepared <- if tried then relayTruthy <$> runEvent dx EvPrepareHit user (Just target) (Just mv) RNone else pure False
     -- slice 9d. trySpreadMoveHit step 0, `hitStepInvulnerabilityEvent` (battle-actions.ts 687-706), before TryHit: `runEvent('Invulnerability', target,
     -- pokemon, move)`; a result that is `false` makes the move miss (`-miss`, no accuracy draw). The `phantomforce` volatile returns false; No Guard
     -- returns 0, which is no `false` (not supported). A Poison-type Toxic user skips it (gen >= 8), and Helping Hand and `commanding` are no
     -- supported move or volatile. `atLeastOneFailure` is set, so `moveThisTurnResult` keeps the false that `useMove` writes.
     -- (the user's types as they are now: Libero and Protean's PrepareHit may have changed them)
     umInv <- gets (`monOf` user)
     invulnerable <- if prepared && not (isToxic && hasTypeId dx (dxTyPoison dx) umInv)
       then (== RBool False) <$> runEvent dx EvInvulnerability target (Just user) (Just mv) RNone
       else pure False
     -- battle-actions.ts 702: `if (!move.spreadHit) this.battle.attrLastMove('[miss]')`, then `-miss`
     when invulnerable (attrLastMove [TMiss] >> emitB (\bF -> MMiss (identOf bF user) (Just (identOf bF target))))
     hitRelay <- if prepared && not invulnerable then runEvent dx EvTryHit target (Just user) (Just mv) RNone else pure (RBool False)
     -- (battle-actions.ts 711-714, `hitStepTryHitEvent`: `-fail` and `[still]` for a result of exactly `false`; every TryHit handler of the abilities, items and conditions
     -- returns `null` or NOT_FAIL, so none reaches it)
     -- ESCAPE HATCH: magicbounce (slice 8f). The handler stopped the event with `null` after calling `useMove(newMove, target, { target: source })`
     -- inside it; the nested use runs here, after the event returned, which changes nothing it could observe (the event's handlers after a
     -- falsy result do not run). The failed hit then ends this move (`!moveResult`, no `-fail` for null).
     when (hitRelay == RBounce) (bounceMove dx target user mv)
     let tryHit = relayTruthy hitRelay && not invulnerable
     -- trySpreadMoveHit (battle-actions.ts 682): `if (!moveResult && !atLeastOneFailure) pokemon.moveThisTurnResult = null`. The steps mark a
     -- failure with `false`; the TryHit step (716) keeps NOT_FAIL (`''`) as it is, which Protect and its kin return, so a move they block fails
     -- with no failure and writes null. (Every other falsy TryHit result becomes false: `hitResults[i] || false`.)
     if not tryHit then when (hitRelay == RText "" && not invulnerable) (setMoveResult user MoveNull) >> pure False else do
      -- hitStepTypeImmunity (before accuracy: an immune target consumes no draws); a move with
      -- ignoreImmunity (every status move but a few) skips it
      -- (slice 10 base: `move.ignoreImmunity` is `true` or an object by type, Scrappy's and Mind's Eye's edit 'mvIgnoreImmunityTypes'; pokemon.ts 2260-2264)
      immune <- if mrIgnoreImmunity rule || mvType mv `elem` mvIgnoreImmunityTypes mv then pure False else runImmunityMsg dx target (mvType mv)
      if immune then pure False else
       -- hitStepTryImmunity (battle-actions.ts 735): `gen >= 6 && move.flags['powder'] && target !== pokemon &&
       -- !this.dex.getImmunity('powder', target)`: Grass types are immune to a powder move (no draw)
       if mrPowder rule && typeImmuneTo dx "powder" tm then emitB (\bF -> MImmune (identOf bF target) [] []) >> pure False else do
        -- hitStepTryImmunity, the move's own onTryImmunity (battle-actions.ts 739): Trick and Switcheroo against Sticky Hold
        -- hitStepTryImmunity (battle-actions.ts 742), after it: `gen >= 7 && move.pranksterBoosted && pokemon.hasAbility('prankster') &&
        -- !targets[i].isAlly(pokemon) && !this.dex.getImmunity('prankster', target)`: a Dark target is immune (the foe is never an
        -- ally here). A move on the user or a side never reaches this per-target step against a foe.
        tryImm0 <- moveTryImmunity dx user target mv
        -- (battle-actions.ts 740: a falsy `onTryImmunity` is `-immune`; 745-749: the Prankster case is `-hint` (when the target is not just immune to the move's status) and `-immune`)
        pranksterImmune <- gets (\bP -> mvPranksterBoosted mv && hasAbility dx bP user (dxAbPrankster dx) && typeImmuneTo dx "prankster" tm)
        let tryImm = tryImm0 && not pranksterImmune
        -- (battle-actions.ts 746-748: the Prankster case adds `-hint` first, `Since gen 7, Dark is immune to Prankster moves.`, unless the move has a status that the target is immune
        -- to by its type and shows no Illusion: `target.illusion || !(move.status && !this.dex.getImmunity(move.status, target))`, where `getImmunity` is true for a target that is not immune)
        let moveStatusImmune = case [st | EStatus st <- mrOnHit rule] of
              (st : _) -> typeImmuneTo dx (statusKey st) tm
              [] -> False
        when (tryImm0 && pranksterImmune && (monIllusion tm >= 0 || not moveStatusImmune)) (emit (MHint "Since gen 7, Dark is immune to Prankster moves."))
        unless tryImm (emitB (\bF -> MImmune (identOf bF target) [] []))
        if not tryImm then pure False else do
         -- hitStepAccuracy
         -- (the user as it is now: Libero and Protean's PrepareHit may have changed its types, which Toxic's check reads)
         umNow <- gets (`monOf` user)
         -- slice 10f. `if (move.ohko)` (battle-actions.ts 762-777, "bypasses accuracy modifiers"): no ModifyAccuracy and no stage step. Against a target that is not
         -- semi-invulnerable the accuracy is 30 (20 for Sheer Cold from a user that is not an Ice type, gen >= 7), plus the user's level over the target's; a target of a
         -- higher level, or immune to the move's type (Sheer Cold: Ice), is `-immune [ohko]` and the hit fails with no draw. A semi-invulnerable target (a Lock-On or No
         -- Guard hit reached it) keeps the move's accuracy. Then `runEvent('Accuracy')` as for any move (803).
         -- (Anticipation and Forewarn read `move.ohko` (abilities.ts 183, 1513): both are accepted and read the rule's 'mrOhko'.)
         let ohkoRule = mrOhko rule
             ohkoImmune = monLevel umNow < monLevel tm || (case ohkoRule of OhkoImmuneType t -> hasTypeNamed dx t tm; _ -> False)
             ohkoFails = ohkoRule /= NoOhko && not (isSemiInvulnerable tm) && ohkoImmune
             ohkoAcc
               | isSemiInvulnerable tm = mvAccuracy mv
               | otherwise = (case ohkoRule of OhkoImmuneType "Ice" | not (hasTypeId dx (dxTyIce dx) umNow) -> 20; _ -> 30) + (monLevel umNow - monLevel tm)
         -- slice 9i. hitStepAccuracy (battle-actions.ts 779): `accuracy = runEvent('ModifyAccuracy', target, pokemon, move, accuracy)`, before the stage
         -- step: Wide Lens's onSourceModifyAccuracy. A move that never misses carries the hidden `true`, which a handler leaves alone.
         -- (Not run for a move on the user, Acupressure's excepted: see the note above, LATENT, unreachable in singles.)
         accRelay <- if ohkoRule /= NoOhko then pure (RInt ohkoAcc)
           else runEvent dx EvModifyAccuracy target (Just user) (Just mv) (if mvAccuracy mv == neverMisses then RBool True else RInt (mvAccuracy mv))
         let acc0 = case accRelay of RInt a -> a; _ -> mvAccuracy mv
         -- slice 10 base. The accuracy after the stage step is `accuracy` of battle-actions.ts 779-791, the hidden `true` for a move that never misses (the stage
         -- step is skipped for it). Then (797-803) `move.alwaysHit` (no move has it yet) and a Poison-type user's Toxic (gen >= 8) set `accuracy = true` with no event;
         -- every other move runs `accuracy = runEvent('Accuracy', target, pokemon, move, accuracy)` (802): a handler that returns `true` (No Guard, Lock-On, Minimize's
         -- target) skips the draw. `accuracy !== true && !randomChance(accuracy, 100)` is the miss.
         -- LATENT, unreachable in singles: `move.alwaysHit` is not modelled; no Gen 9 move has it.
         staged <- if ohkoRule /= NoOhko then pure (Just acc0)
           else if mvAccuracy mv == neverMisses then pure Nothing
           else do
             -- slice 8b. `accuracy !== true` (battle-actions.ts 779-791): the user's @ModifyBoost@ event, then (`if (!move.ignoreEvasion)`) the
             -- target's, each read for its one stage (Unaware zeroes the foe's evasion and the foe's accuracy). They run for Toxic by a Poison type
             -- too, which `accuracy = true` (797) then overrides: only an event's tie-break draws could tell.
             accStage <- modifyBoost dx user BAccuracy (bsAccuracy (monBoosts um))
             evaStage <- if mrIgnoreEvasion rule || mvIgnoreEvasion mv then pure 0 else modifyBoost dx target BEvasion (bsEvasion (monBoosts tm))
             -- the target's evasion stage joins the accuracy stage (battle-actions.ts 785-788)
             pure (Just (stagedAccuracy fmt acc0 ((monBoosts um) {bsAccuracy = accStage}) ((monBoosts tm) {bsEvasion = evaStage})))
         hits <- if ohkoFails then pure False
           else if isToxic && hasTypeId dx (dxTyPoison dx) umNow then pure True
           else do
             accEv <- runEvent dx EvAccuracy target (Just user) (Just mv) (maybe (RBool True) RInt staged)
             case accEv of
               RInt a -> randomChance a 100
               _ -> pure True
         if not hits then do
           -- battle-actions.ts 808-810: `if (!move.spreadHit) this.battle.attrLastMove('[miss]')`, then `-miss`; the OHKO move that fails on a higher-level target is `-immune` instead (766-770)
           if ohkoFails
             then emitB (\bF -> MImmune (identOf bF target) [] [TOhko]) -- battle-actions.ts 772: `-immune`, `[ohko]`
             else attrLastMove [TMiss] >> emitB (\bF -> MMiss (identOf bF user) (Just (identOf bF target)))
           -- hitStepAccuracy (battle-actions.ts 814-816), after `-miss`: `if (!move.ohko && pokemon.hasItem('blunderpolicy') && pokemon.useItem()) this.battle.boost({ spe: 2 },
           -- pokemon)` (slice 10e). Only this first-hit accuracy step: the multi-accuracy miss of a later hit (1000-1001) has no such line. The boost has no source and no
           -- effect (the running effect is the empty one of the top level, which no handler tests), so Contrary reverses it and a foe's Mirror Herb copies it.
           bMiss <- get
           when (mrOhko rule == NoOhko && hasItemNamed dx bMiss (dxItBlunderpolicy dx) (monOf bMiss user)) $ do
             used <- useItem dx user Nothing
             when used (void (boostMon dx Nothing Nothing Nothing user [(BSpe, 2)]))
           pure False
         else do
          -- slice 9a. hitStepBreakProtect (battle-actions.ts 822-845, step 5, after the accuracy step): `move.breaksProtect` (Hyperspace Fury; a
          -- move with the `protect` flag was already blocked by the protect volatile's TryHit, so this reaches only a move that bypasses it)
          when (mrBreaksProtect rule) (breakProtect dx target mv)
          if mrDamaging rule
            then do
              (moveResult, totalDamage) <- hitLoop fmt dx user target mv
              -- useMoveInner (battle-actions.ts 588): `if (move.selfBoost && moveResult) this.moveHit(pokemon, pokemon, move,
              -- move.selfBoost, false, true)`, once, after the whole hit loop (trySpreadMoveHit returned): the boosts go
              -- through battle.boost with isSelf (no draw, no Update). The move succeeded: the first hit always lands
              -- once accuracy passed. A user with no HP gets nothing.
              -- LATENT, unreachable in singles: a first hit that fails (a move TryHit that returns false, as Low Kick's against a Dynamaxed target: no Dynamax) would
              -- make `moveResult` false and skip the boost.
              -- (slice 8c: `moveResult` is false when the first hit's damage event failed, 'hitLoop': the boost and the events below are skipped)
              when (moveResult && not (null (mrSelfBoost rule))) (void (boostMonFlags False True dx (Just user) (Just mv) moveCause user (mrSelfBoost rule)))
              -- useMoveInner: the move succeeded (`moveResult`), the user is queued to faint if it has no HP, then
              -- runEvent('AfterMoveSecondarySelf', pokemon, target, move): Life Orb's recoil. A status move
              -- raises it too, but no supported handler acts on one.
              -- (slice 9e: not for the delayed hit of a future move, which is `trySpreadMoveHit` called from the condition: `useMoveInner` is not run, and
              -- `futuremove.onEnd` makes the Life Orb call itself, 'Engine.Dispatch.futureMoveEnd'; the flag also guards `!move.flags['futuremove']` of 604)
              -- (slice 10 base: `!this.battle.suppressingSecondaries()`, battle-actions.ts 604)
              supSelf <- gets (suppressingSecondaries dx)
              -- (slice 10e: the move the event sees carries `move.totalDamage`, Shell Bell's)
              -- (slice 10i and 10j: `singleEvent('AfterMoveSecondarySelf', move, null, pokemon, target, move)` comes first, battle-actions.ts 605: the move's own, Relic Song's or Fell Stinger's)
              when (moveResult && not (mrFutureMove rule) && not supSelf) $ do
                moveAfterSecondarySelf dx user target mv {mvTotalDamage = totalDamage}
                void (runEvent dx EvAfterMoveSecondarySelf user (Just target) (Just mv {mvTotalDamage = totalDamage}) RNone)
              pure moveResult
            else afterSecondarySelf user target (statusMove dx user target mv)
  where
    rule = mvRule mv
    -- slice 9i. useMoveInner (battle-actions.ts 609-613): a status move that did something runs `runEvent('AfterMoveSecondarySelf', pokemon,
    -- target, move)` as a damaging one does (below, in the damaging branch). Life Orb and Magician return for a Status move; Throat Spray acts
    -- on a sound one (Metal Sound, Roar, Parting Shot, Howl). The move result is `moveResult`.
    afterSecondarySelf u t run = do
      r <- run
      supSelf <- gets (suppressingSecondaries dx)
      when (r && not supSelf) $ do
        moveAfterSecondarySelf dx u t mv -- slice 10j: the move's own event first (battle-actions.ts 605)
        void (runEvent dx EvAfterMoveSecondarySelf u (Just t) (Just mv) RNone)
      pure r
    -- ID-SPECIAL: battle-actions.ts hitStepAccuracy ~797 (and hitStepInvulnerabilityEvent ~693): in gen >= 8 Toxic
    -- used by a Poison-type skips the accuracy check (`accuracy = true`), so it draws nothing
    isToxic = mrOnHit rule == [EStatus Tox] && isMove mv (dxMvToxic dx)

-- | @hitStepBreakProtect@ (battle-actions.ts 822-845) for the one target: @removeVolatile@ of each of banefulbunker, burningbulwark, protect, silktrap and spikyshield
-- (kingsshield and obstruct are not supported, and none of the volatiles has an @onEnd@), then the target's side's quickguard and wideguard (craftyshield and
-- matblock are not supported), and when one was there (`broke`) `delete target.volatiles['stall']` (gen >= 6).
breakProtect :: MonadEngine m => Dex -> Actor -> MoveData -> Eng m ()
breakProtect dx target@(Actor tp _) mv = do
  -- slice 10g: silktrap is in the list, and (gen >= 6) so are the side conditions quickguard and wideguard (craftyshield and matblock are not supported); none has an @onEnd@
  let sideIds = knownIds [dxFcQuickguard dx, dxFcWideguard dx]
  sideBroke <- gets (\b -> any (\(CondEntry j _) -> j `elem` sideIds) (sConds (sideOf tp b)))
  modify' (modifySide tp (\s -> refreshSideConds dx s {sConds = SV.filter (\(CondEntry j _) -> j `notElem` sideIds) (sConds s)}))
  let ids = map fromEnum [CBanefulBunker, CBurningBulwark, CProtect, CSilkTrap, CSpikyShield]
  volBroke <- gets (\b -> any (\(Volatile j _) -> j `elem` ids) (monVolatiles (monOf b target)))
  modify' (modifyMon target (\m ->
    let broke = sideBroke || any (\(Volatile j _) -> j `elem` ids) (monVolatiles m)
     in if broke then removeVolatile dx (fromEnum CStall) (foldr (removeVolatile dx) m ids) else m))
  -- (battle-actions.ts 836-839: `-activate`, the target, `move: Feint`; any other move says `move: <its name>` with `[broken]`)
  when (sideBroke || volBroke) $
    emitB (\bF -> MActivate (Just (identOf bF target)) [moveFull dx (mvId mv)] [TBroken | mvId mv /= "feint"])

-- | ESCAPE HATCH: magicbounce (slice 8f). The nested @useMove(newMove, target, { target: source })@ of Magic Bounce's @onTryHit@ and
-- @onAllyTryHitSide@ (data/abilities.ts 2444-2447, 2454-2457): the bouncer uses the move again on the Pokemon that used it.
--
-- - @newMove = this.dex.getActiveMove(move.id)@ is a fresh copy from the dex, so nothing Mold Breaker or another ModifyMove handler
--   did to the first use carries over; @hasBounced@ is set and @pranksterBoosted@ cleared. @useMoveInner@ then gives it the priority of
--   the move in use (battle-actions.ts 475: `move.priority = this.battle.activeMove.priority`), here the first use's.
-- - @sourceEffect@ is the running effect, Magic Bounce (@this.battle.effect@, 451): it has no @pp@, so there is no @DeductPP@ for
--   Pressure, and the move's @ignoreAbility@ is the ability's (none). The use costs the bouncer no PP either: this is @useMove@, not @runMove@.
--   Pressure's @DeductPP@ does not run: `if (!sourceEffect || callerMoveForPressure)` (battle-actions.ts 540-541) is false, because Magic Bounce
--   has no @pp@, so the bounced move costs the original user nothing extra ('useMove''s @fromPPless@ argument).
-- - The nested use sets the active move and nothing restores it in Gen 9 (battle-actions.ts 414-416 is for @gen <= 4@), so the first
--   use finishes with the bounced move active ('runMove' reads @activeMove@ for @AfterMove@).
--   'runMove' passes the bounced use's move to @AfterMove@ (the active move, with its type: 10z); no AfterMove handler reads `hasBounced`.
-- - The move can bounce only once (@hasBounced@), so a second Magic Bounce on the original user lets it through.
bounceMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
bounceMove dx bouncer source mv = do
  fmt <- gets bFormat
  forM_ (knownId (mvIx mv)) $ \ix ->
    void $ useMove fmt dx PPBounce bouncer source ((moveData dx ix) {mvPriority = mvPriority mv, mvHasBounced = True, mvPranksterBoosted = False, mvIgnoreAbility = False {- the source effect is the Magic Bounce ability: `ignoreAbility` undefined, battle-actions.ts 489 -}})

-- | @tryMoveHit@ (battle-actions.ts 883-919) of a move on a side or the field (@foeSide@, @allySide@, @all@): no
-- type immunity, accuracy or crit draw. The event points are @singleEvent('Try')@ (Aurora Veil's @onTry@: it needs snow),
-- @singleEvent('PrepareHit')@, @runEvent('PrepareHit')@, then @runEvent('TryHitField')@ for @all@ or @runEvent('TryHitSide')@, then
-- @moveHit@. The @PrepareHit@ callback is the move's own (@onPrepareHit@), which no supported side or field move has; the
-- @runEvent@s sort the handlers of the Pokemon in play (none attached today: Magic Bounce's
-- @onAllyTryHitSide@ is unsupported), and a sort over fewer than two handlers draws nothing, but they stay so that
-- a handler that appears later is sorted where Showdown sorts it. A falsy result fails the move.
-- @useMoveInner@ then runs @AfterMoveSecondarySelf@ (battle-actions.ts ~607), which this path skips like the
-- Pokemon-targeted status path: its only listener, Life Orb, is gated on @move.category !== 'Status'@, so no
-- supported handler can act. Unlike a Pokemon-targeted status move there are no @Update@ events inside: @hitStepMoveHitLoop@ is not used.
{-# INLINABLE sideMove #-}
sideMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
sideMove dx user target mv = do
  -- tryMoveHit (battle-actions.ts 887): `this.battle.setActiveMove(move, pokemon, targets[0])`
  setActiveMove dx user mv
  -- tryMoveHit (battle-actions.ts 889-891): `singleEvent('Try') && singleEvent('PrepareHit') && runEvent('PrepareHit')`; the move's
  -- own onTry (Aurora Veil needs snow) comes first and a falsy result fails the move before anything else
  tried <- moveTry dx user target mv
  prepared <- if tried then relayTruthy <$> runEvent dx EvPrepareHit user (Just target) (Just mv) RNone else pure False
  -- the result is `tryMoveHit`'s: false for a failed Try, PrepareHit or TryHit step (`return false`, 898 and 913), else `moveHit`'s
  if not prepared then pure False else do
    let tryHit = if mrTarget (mvRule mv) == TargetAll then EvTryHitField else EvTryHitSide
    hitRelay <- runEvent dx tryHit target (Just user) (Just mv) RNone
    -- ESCAPE HATCH: magicbounce (slice 8f). onAllyTryHitSide returned null after `useMove(newMove, this.effectState.target, { target: source })`;
    -- the Pokemon the hazard was aimed at is the bouncer in singles (the foe the target names), and the move's user is its target.
    when (hitRelay == RBounce) (bounceMove dx target user mv)
    if not (relayTruthy hitRelay) then pure False else do
      r <- moveHitSide dx user target mv
      -- useMoveInner (battle-actions.ts 574-576): `if (damage === this.battle.NOT_FAIL) pokemon.moveThisTurnResult = null; if (damage || damage === 0
      -- || damage === undefined) moveResult = true`: a NOT_FAIL hit writes null and is no success
      case r of
        HitOk -> pure True
        HitNotFail -> setMoveResult user MoveNull >> pure False
        -- battle-actions.ts 1363-1368: `didAnything === false` (and no `self` or `selfdestruct`) adds `-fail` and `[still]`
        HitFail -> unless (not (null (mrSelf (mvRule mv))) || mrSelfDestruct (mvRule mv) /= NoSelfDestruct) (emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill]) >> pure False
        HitNull -> pure False
        HitCallMove _ -> pure True -- slice 9b: only a move on the user has one
        HitInstruct _ -> pure True -- slice 10x: only a status move on the foe has one

-- | @moveHit@ -> @spreadMoveHit@ -> @runMoveEffects@ (battle-actions.ts 1430, 1175, 1330) of a side-targeted move:
-- the damage is @undefined@ (basePower 0), so only the effect on the target's side runs.
-- The @TryHitSide@ and @TryHitField@ callbacks of the move itself (@onTryHitSide@, ...) are not supported; its @onHitField@
-- (Court Change, Haze) runs after its field effects, and its @onHitSide@ (none supported) would run beside it.
-- A failed effect (the condition is already there and cannot restart) fails the move; nothing else follows.
{-# INLINABLE moveHitSide #-}
moveHitSide :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m HitResult
moveHitSide dx user (Actor tp _) mv = do
  -- `target.side.addSideCondition(moveData.sideCondition, source, move)`
  r1 <- forM (mrSideCondition rule) $ \ci -> DBool <$> addSideCondition dx tp ci user
  -- `this.battle.field.addPseudoWeather(moveData.pseudoWeather, source, move)`
  r2 <- forM (mrPseudoWeather rule) $ \ci -> DBool <$> addPseudoWeather dx ci user
  -- `this.battle.field.setWeather(moveData.weather, source, move)`
  r3 <- forM (mrWeather rule) $ \ci -> DBool <$> setWeather dx ci user False
  -- `this.battle.field.setTerrain(moveData.terrain, source, move)`
  r4 <- forM (mrTerrain rule) $ \ci -> DBool <$> setTerrain dx ci user
  -- `if (move.target === 'all' && !isSelf) { if (moveData.onHitField) singleEvent('HitField', ...) }` (battle-actions.ts 1328-1331).
  -- (HitSide, 1332-1335, is for the moves with an onHitSide: none is supported.)
  r5 <- if mrOnHit rule == [EOwnHitField]
    then (\h -> case h of HitOk -> DBool True; HitNotFail -> DNotFail; HitFail -> DBool False; HitNull -> DBool False; HitCallMove _ -> DBool True; HitInstruct _ -> DBool True) <$> moveFieldHit dx user mv
    else pure DUndef
  -- slice 9c. battle-actions.ts 1332-1342: a move on `allyTeam` (not `foeSide` or `allySide`) takes the `else` branch: `singleEvent('Hit', moveData, {}, target, source, move)`,
  -- the move's own onHit (Heal Bell), with the user as its target; its result joins the others (`combineResults`: false fails the move)
  r6 <- if mrTarget rule == TargetAllyTeam && mrOnHit rule == [EOwnHit]
    then (\h -> case h of HitOk -> DBool True; HitNotFail -> DNotFail; HitFail -> DBool False; HitNull -> DBool False; HitCallMove _ -> DBool True; HitInstruct _ -> DBool True) . fst <$> moveOwnHit dx user user mv
    else pure DUndef
  -- slice 10 base. `else if ((move.target === 'foeSide' || move.target === 'allySide') && !isSelf) { if (moveData.onHitSide) singleEvent('HitSide', moveData, {},
  -- target.side, source, move) }` (battle-actions.ts 1332-1335), in the place of the field's: the move's own handler, its result joining the others
  r7 <- if EOwnHitSide `elem` mrOnHit rule && (mrTarget rule == TargetFoeSide || mrTarget rule == TargetAllySide)
    then (\h -> case h of HitOk -> DBool True; HitNotFail -> DNotFail; HitFail -> DBool False; HitNull -> DBool False; HitCallMove _ -> DBool True; HitInstruct _ -> DBool True) <$> moveSideHit dx user mv
    else pure DUndef
  -- `if (moveData.selfSwitch) { if (canSwitch(source.side) ...) didSomething = true; else combineResults(didSomething, false) }`
  -- (1349-1353): with a switch target the move did something even if its weather was already up (Chilly Reception); then
  -- the flag step (1369-1372)
  can <- gets (\b -> canSwitch b (playerOfActor user) > 0)
  when (mvSelfSwitch mv) (setSelfSwitchFlag dx user mv)
  -- `didSomething` is the effects' results combined (`combineResults`, 1619-1633), `undefined` meaning `true` (1357), and it is what the hit
  -- gives back: `damage[i] = this.combineResults(damage[i], didSomething)` with `damage[i]` undefined for a move with no damage (1209-1237, 1358).
  -- The order of the effects follows Showdown's (side condition, weather, terrain, pseudo-weather): a move has one of them.
  let combined = foldl combineSide DUndef (concatMap maybeToList [r1, r3, r4, r2] ++ [r5, r6, r7])
      done = if mvSelfSwitch mv then (if can then DBool True else combineSide combined (DBool False)) else combined
  pure (case done of
    DUndef -> HitOk
    DNotFail -> HitNotFail
    DBool True -> HitOk
    DBool False -> HitFail)
  where
    rule = mvRule mv

-- | A hit effect's result as @combineResults@ sees it: @undefined@, @NOT_FAIL@ (@''@) or a boolean.
data SideResult = DUndef | DNotFail | DBool !Bool

-- | @battle.actions.combineResults(left, right)@ (battle-actions.ts 1619-1633) over those values: the priorities are `undefined`, NOT_FAIL, null, boolean,
-- number; the higher one wins, then a truthy `left` against a falsy `right`, else `right`.
combineSide :: SideResult -> SideResult -> SideResult
combineSide l r = case (l, r) of
  (DUndef, _) -> r
  (_, DUndef) -> l
  (DNotFail, _) -> r
  (DBool _, DNotFail) -> l
  (DBool a, DBool b) -> DBool (a || b)

-- | @hitStepAccuracy@'s stage step (battle-actions.ts): the user's accuracy stage minus the target's evasion
-- stage, each clamped to [-6, 6], scales the accuracy by @(3 + s) / 3@ or @3 / (3 - s)@, truncated.
stagedAccuracy :: Format -> Int -> Boosts -> Boosts -> Int
stagedAccuracy fmt acc user tgt
  | stage > 0 = trunc fmt (acc * (3 + stage) `quot` 3)
  | stage < 0 = trunc fmt (acc * 3 `quot` (3 - stage))
  | otherwise = acc
  where
    stage = clampStage (clampStage (bsAccuracy user) - bsEvasion tgt)

-- | A status move's single hit (@trySpreadMoveHit@ -> @runMoveEffects@): a self-targeted heal, a stat
-- change or a status condition on the target. When the effect does nothing (heal at full HP, a stage already
-- at its limit, a status the target is immune to or already has) the move fails with no draw and no @Update@: @runMoveEffects@ marks the damage false, @spreadMoveHit@ reports it, and
-- @hitStepMoveHitLoop@ stops before its first @Update@. On success the one hit runs the same two @Update@
-- events as a damaging hit, with no damage dealt.
{-# INLINABLE statusMove #-}
statusMove :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
statusMove dx user tgt mv0 = do
  -- spreadMoveHit's first step (battle-actions.ts 1102): singleEvent('TryHit', moveData, {}, target, pokemon, move), the move's own
  -- onTryHit; a falsy result ends the move with no other effect (Substitute's fail cases, slice 7b)
  -- The result is whether the move did something (@moveResult@): a failed TryHit, or an effect that did nothing, is `false` for @trySpreadMoveHit@.
  -- (slice 9c: the handler may change the move in use, as Showdown's Curse does for a user that is not a Ghost type, and reads the target: Worry Seed)
  (tryHit, mv1) <- moveStatusTryHit dx user tgt mv0
  if tryHit then statusMoveHit dx user tgt mv1 else pure False

-- | The rest of 'statusMove', once the move's own @onTryHit@ passed.
{-# INLINABLE statusMoveHit #-}
statusMoveHit :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
statusMoveHit dx user tgt mv0 = do
  b <- get
  let tm = monOf b tgt
  -- ESCAPE HATCH: substitute (slice 7b). spreadMoveHit step 0 (battle-actions.ts 1115-1119): runEvent('TryPrimaryHit') for a move on
  -- another Pokemon. A Substitute that does not let the move through makes `getDamage` return undefined for a move with no base
  -- power, so the Substitute fails it (`-fail`, null): the target is dropped from every later step of this hit (no effect, no
  -- force switch), but the hit loop still counts the hit (null is not false, battle-actions.ts 1019): it runs the Update events
  -- as a hit that did something, and the move succeeds. A move on the user skips the event (`target === source` returns).
  blocked <- if user == tgt then pure False else (== RBool False) <$> runEvent dx EvTryPrimaryHit tgt (Just user) (Just mv0) RNone
  -- substitute.condition.onTryPrimaryHit (data/moves.ts 18353-18357): `this.add('-fail', source); this.attrLastMove('[still]'); return null`
  when blocked (emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill])
  (done0, mv, nullFail) <- if blocked then pure (True, mv0, False) else case mrOnHit (mvRule mv0) of
    [EHeal n d]
      -- battle-actions.ts 1260-1267: `if (target.hp >= target.maxhp) { this.battle.add('-fail', target, 'heal'); this.battle.attrLastMove('[still]'); ...; continue }`
      | monHp tm >= monMaxHp tm -> emitB (\bF -> MFail (identOf bF tgt) [Literal LHeal] []) >> attrLastMove [TStill] >> pure (False, mv0, True)
      -- amount = baseMaxhp * n / d; battle.heal(Math.round(amount), ...) (gen >= 5)
      | otherwise -> do
          -- (slice 9 base: `this.battle.heal(round(amount), target, source, move)` through 'battleHeal': a falsy result (Heal Block's TryHeal) fails the
          -- move, `damage[i] = false; continue` (1273-1280), with no selfDrops)
          healed <- battleHeal dx tgt (Just user) (Just mv0) moveCause (roundDiv (monMaxHp tm * n) d)
          if healed
            then do
              -- selfDrops (battle-actions.ts 1157, 1383-1395), after runMoveEffects of the same hit and only when it did not
              -- fail: `moveHit(source, source, move, moveData.self, ..., true)` adds roost's volatile (no draw)
              forM_ (mrSelf (mvRule mv0)) (applyEffect dx user mv0 True tgt)
              pure (True, mv0, False)
            -- battle-actions.ts 1270-1276: `if (!d && d !== 0) { if (d !== null) { this.battle.add('-fail', source); this.battle.attrLastMove('[still]') } ... continue }`. Only a
            -- `TryHeal` handler can make `heal` return falsy here (the HP and fullness tests are above), and none of the supported ones does (Heal Block is not accepted; Liquid Ooze
            -- answers drain and Leech Seed, not a move's heal), so this is unreachable: written as Showdown has it for a handler that returns `false`, not `null`.
            else emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill] >> pure (False, mv0, True)
    -- (`boost` returns `null` when no stage changed, which `combineResults` keeps: no `-fail`, battle.ts 2062, battle-actions.ts 1260)
    [EBoost bs] -> (\r -> (r, mv0, True)) <$> boostMon dx (Just user) (Just mv0) moveCause tgt bs
    -- slice 10f and 10g (one clause for both): runMoveEffects (battle-actions.ts 1256-1298): `boosts` first, then `volatileStatus` (Charge, Defense Curl, Minimize: on the user; No Retreat;
    -- Tar Shot: a Terastallized target refuses its volatile and its Speed still drops, so the volatile is tried whether or not the boost changed a stage), each folded into didSomething by
    -- combineResults, where a success is enough: a capped boost with a volatile that cannot be added again (Defense Curl's and Minimize's `onRestart: () => null`) is the failure
    [EBoost bs, EOwnVolatile] -> do
      raised <- boostMon dx (Just user) (Just mv0) moveCause tgt bs
      added <- maybe (pure FailedFalse) (\c -> addVolatileSrcR dx tgt c (Just user) (Just mv0) moveCause) (moveVolatile (mvId mv0))
      pure (raised || added == Succeeded, mv0, added == FailedNull)
    -- slice 10j. runMoveEffects (battle-actions.ts 1252-1295): `moveData.boosts` first, `didSomething = combineResults(undefined, hitResult)`, then
    -- `hitResult = target.addVolatile(moveData.volatileStatus, source, move)`, combined: one success is enough (a Substitute stopped the move earlier). Flatter: Special
    -- Attack +1 and confusion; Confuse Ray: confusion alone, whose failure fails the move.
    -- (battle-actions.ts 1340: `runEvent('Hit', target, source, move)` follows, where Own Tempo's `onHit` logs its `-immune`)
    [EConfuse] -> do
      r <- addVolatileSrcR dx tgt CConfusion (Just user) (Just mv0) moveCause
      void (runEvent dx EvHit tgt (Just user) (Just mv0) RNone)
      pure (r == Succeeded, mv0, r == FailedNull)
    [EBoost bs, EConfuse] -> do
      raised <- boostMon dx (Just user) (Just mv0) moveCause tgt bs
      confused <- addVolatileSrcR dx tgt CConfusion (Just user) (Just mv0) moveCause
      void (runEvent dx EvHit tgt (Just user) (Just mv0) RNone)
      pure (raised || confused == Succeeded, mv0, confused == FailedNull)
    -- the move's own onHit (singleEvent('Hit'), battle-actions.ts 1338): its result decides whether the hit did
    -- something. A heal that fails with NOT_FAIL still counts as a hit (see 'HitResult'), a false return fails the move
    -- (the move in use comes back: Parting Shot's body deletes its selfSwitch)
    [EOwnHit] -> do
      (r, m) <- moveOwnHit dx user tgt mv0
      -- ESCAPE HATCH: sleeptalk (slice 9b). `this.actions.useMove(randomMove, pokemon)` inside onHit: the nested use of the move the body picked, by the user
      -- on the foe (`getRandomTarget`). It is called by Sleep Talk: no PP of its own, the Pressure PP off Sleep Talk's slot, and it takes the move in use's
      -- priority and prankster flag (useMoveInner 474-476: `move.priority = activeMove.priority; if (!move.hasBounced) move.pranksterBoosted =
      -- activeMove.pranksterBoosted`). It sets the move result itself (`useMove` 434-438), so the outer use keeps that result.
      -- (slice 9j: Sleep Talk never calls a charge move, `flags['charge']` in its filter; it can call a locked or recharge move: the called move sets the lock or the recharge itself)
      case r of
        -- slice 10x. ESCAPE HATCH: instruct. `this.queue.prioritizeAction(this.queue.resolveAction({choice: 'move', pokemon: target, moveid: target.lastMove.id, targetLoc:
        -- target.lastMoveTargetLoc})[0])` (data/moves.ts 9668-9673): the target's move action is made as the queue makes one (no Terastallization action: the choice has none;
        -- `FractionalPriority` runs, Quick Claw draws), its slot the target's first slot of the move (a move in no slot, which a Transform leaves as the last move, is
        -- named by -(3 + index): 'runMovePrio' deducts no PP and fails it), and `prioritizeAction` makes it order 3 at the queue's head, ahead of every other action. Which
        -- action that is depends on the move, see below: for most moves the move action itself.
        HitInstruct ix -> do
          bNow <- get
          emit (MSingleTurn (identOf bNow tgt) [moveFull dx "instruct"] [TOf (identOf bNow user)]) -- (data/moves.ts 9667: `-singleturn`, the target, `move: Instruct`, `[of]` the user)
          let instructed = monOf bNow tgt
              slot = maybe (negate (3 + ix)) id (SV.findIndex ((== ix) . msMove) (monMoves instructed))
          ac <- resolveAction dx Action
            { acKind = KMove, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Just tgt, acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1}
          -- `resolveAction(...)[0]` is the first of the actions it returns, and it is called with `midTurn` unset (battle-queue.ts 160, 206-245): a move with a
          -- `priorityChargeCallback` has its 'priorityChargeMove' action unshifted last, so it comes first, and a move with a `beforeTurnCallback` its 'beforeTurnMove'
          -- action, ahead of the move. It is that action which `prioritizeAction` queues, so the instructed Pokemon runs the callback and not the move (no `|move|` line,
          -- no PP). Instruct's own filter (`failinstruct`, data/moves.ts 9660) already refuses Focus Punch, Beak Blast and Shell Trap, so of the accepted moves only Chilly
          -- Reception reaches the priority-charge branch and only Counter and Mirror Coat the before-turn one (Pursuit's callback would be the same, if it were accepted).
          -- The move action's own `FractionalPriority` event ran above (261: it is run when the 'move' action is resolved, whichever element the caller takes).
          let lmv = moveData dx ix
              kind
                | isJust (moveSpec lmv POwn EvPriorityChargeCallback) = KPriorityChargeMove
                | isJust (moveSpec lmv POwn EvBeforeTurnCallback) = KBeforeTurnMove
                | otherwise = KMove
          modify' (\bb -> bb {bQueue = SV.cons ac {acKind = kind, acOrder = 3} (bQueue bb)})
        HitCallMove ix -> do
          bNow <- get
          let foe = activeActor (other (playerOfActor user)) bNow
          -- (slice 10z: `move.sourceEffect` of the called use is its caller, battle-actions.ts 486-487: twoturnmove.onStart reads it, conditions.ts 299; and `move.ignoreAbility =
          -- sourceEffect.ignoreAbility` (489) gives the called move the caller's flag, as Mold Breaker's or Mycelium Might's ModifyMove left it on the caller, instead of its own)
          let called = (moveData dx ix) {mvPriority = mvPriority mv0, mvPranksterBoosted = mvPranksterBoosted mv0, mvSourceEffect = mvIx mv0, mvIgnoreAbility = mvIgnoreAbility mv0}
          void (useMove (bFormat bNow) dx (PPOf (mvId mv0)) user foe called)
        _ -> pure ()
      pure (r `notElem` [HitFail, HitNull], m, r == HitNull || mvId mv0 `elem` ["soak", "stuffcheeks", "batonpass"])
    -- slice 7a, runMoveEffects (battle-actions.ts 1294-1296, 1338): `target.addVolatile(moveData.volatileStatus, source, move)` (the move's own
    -- volatile: protect, spikyshield, banefulbunker, endure), then the move's onHit (adds `stall`), each folded into didSomething by
    -- combineResults: one success is enough
    -- (slice 9c: the volatile is added with the user as its source and the move as its effect: `target.addVolatile(moveData.volatileStatus, source, move)`; Curse's is
    -- a foe's, and its own volatile is then followed by the user's payment in onHit)
    [EOwnVolatile, EOwnHit] -> do
      added <- case moveVolatile (mvId mv0) of
        Just c -> addVolatileSrcR dx tgt c (Just user) (Just mv0) moveCause
        Nothing -> pure FailedFalse
      (r, m') <- moveOwnHit dx user tgt mv0
      pure (added == Succeeded || r `notElem` [HitFail, HitNull], m', False)
    -- slice 7c. encore, taunt: runMoveEffects (battle-actions.ts 1305-1308) `hitResult = target.addVolatile(moveData.volatileStatus, source, move)`,
    -- the move's only effect: it did something exactly when the volatile was added (already there, no HP or a failing onStart: the
    -- move fails, with no Update). A Substitute does not stop them (both are `bypasssub`: 'mrBypassSub'). Oblivious (Taunt's
    -- onTryHit), Aroma Veil (onAllyTryAddVolatile), Mental Herb (onUpdate) and Magic Bounce act through their own handlers; Magic Coat is Past.
    -- (slice 9c: with the user as source and the move as effect, 'addVolatileSrc': Leech Seed's slot, Heal Block's start, the binding moves' source read them; and
    -- on the user for Focus Energy, Magnet Rise, Stockpile and Destiny Bond)
    [EOwnVolatile] -> (\r -> (r == Succeeded, mv0, r == FailedNull)) <$> maybe (pure FailedFalse) (\c -> addVolatileSrcR dx tgt c (Just user) (Just mv0) moveCause) (moveVolatile (mvId mv0))
    -- `target.trySetStatus(moveData.status, ...)`; `!hitResult && move.status` fails the move
    -- (slice 8d: `target.trySetStatus(moveData.status, source, move)`: the user is the source and the move the effect, which Synchronize reads)
    [EStatus st] -> do
      r <- trySetStatusFxMv dx tgt st (Just user) moveCause (Just mv0)
      unless r (statusRefused user tgt tm st)
      pure (r, mv0, True)
    -- the boost, then the status (Toxic Thread): `if (!hitResult && move.status) { damage[i] = combineResults(damage[i], false); ...; continue }` (1278-1284): a status that
    -- did not take fails the move, the boost already made staying; a status that took makes the move succeed whatever the boost did
    [EBoost bs, EStatus st] -> do
      void (boostMon dx (Just user) (Just mv0) moveCause tgt bs)
      -- (slice 10 codex: with the move, as the single-status shape above: `target.trySetStatus(moveData.status, source, move)`, 1276, so Safeguard sees `infiltrates`)
      statused <- trySetStatusFxMv dx tgt st (Just user) moveCause (Just mv0)
      unless statused (statusRefused user tgt tm st)
      pure (statused, mv0, True)
    -- runMoveEffects (battle-actions.ts 1319-1322): `if (moveData.forceSwitch) hitResult = !!canSwitch(target.side)`, the move's only
    -- effect (Roar, Whirlwind), so it did something only if the target's side can switch
    -- slice 9e. runMoveEffects (battle-actions.ts 1303-1306): `target.side.addSlotCondition(target, moveData.slotCondition, source, move)` (Wish, Healing Wish,
    -- Lunar Dance: the target is the user), its result the move's. Then `if (moveData.selfdestruct === 'ifHit' && damage[i] !== false) battle.faint(source,
    -- source, move)` (1346): `damage[i]` is still undefined here (a status move's getDamage), so the user faints whether or not the condition was added; only a failed
    -- onTryHit (above) saves it. The faint is the `SelfDestructIfHit` step below (slice 9g, shared with Memento). The fail message of 1362 is skipped for a selfdestruct move (log only); the move still fails when the condition was not added.
    [] | Just ci <- mrSlotCondition (mvRule mv0) -> do
      added <- addSlotCondition dx (playerOfActor tgt) ci user
      when (mrSelfDestruct (mvRule mv0) == SelfDestructIfHit) $
        modify' (\bb -> applyDamage user (Just user) moveCause (monHp (monOf bb user)) bb)
      pure (added, mv0, False)
    [] | mrForceSwitch (mvRule mv0) -> (\bb -> (canSwitch bb (playerOfActor tgt) > 0, mv0, False)) <$> get
    -- slice 9c: a move with no hit effect and a `self` boost (Curse for a user that is not a Ghost type: 'moveStatusTryHit'): runMoveEffects has nothing to do, so
    -- `didSomething` is undefined, which is true (battle-actions.ts 1357); the boosts are the self drop's, below
    [] | not (null (mrSelf (mvRule mv0))) -> pure (True, mv0, False)
    -- slice 10j: a move on the user with no effect of its own (Celebrate: onTryHit only logs): `didSomething` is undefined, which is true (battle-actions.ts 1357)
    [] | mrTarget (mvRule mv0) == TargetSelf, not (mvSelfSwitch mv0) -> pure (True, mv0, False)
    _ -> pure (False, mv0, False) -- not executable ('Engine.Rule.executable' admits one effect)
  -- slice 9g. runMoveEffects (battle-actions.ts 1346-1348), after the target's effects and before the selfSwitch step: `if (moveData.selfdestruct ===
  -- 'ifHit' && damage[i] !== false) this.battle.faint(source, source, move)` (Memento). It sits in the loop over the targets but outside `if (target)`; a
  -- target that a Substitute blocked is `false` there and the loop skips it (`if (target === false) continue`), so a blocked move does not faint its
  -- user; a boost that did nothing does (`damage[i]` still true: the failure is combined into it after this line).
  when (mrSelfDestruct (mvRule mv) == SelfDestructIfHit && not blocked) $ modify' (faintMon user (Just user) moveCause)
  -- runMoveEffects (battle-actions.ts 1349-1353, 1369-1372) for a selfSwitch move: `if (canSwitch(source.side)) didSomething = true;
  -- else didSomething = combineResults(didSomething, false)`. With a switch target the hit did something, whatever the effects
  -- before it returned; without one, `combineResults` keeps a `true` and turns an `undefined` into `false`. A move's own onHit
  -- that returns nothing still gives `true` (`singleEvent` returns its relay value, `true`, for an `undefined` result: battle.ts
  -- 658), so Parting Shot with no target drops the foe's stats and still succeeds, with all its Update events; only a move with
  -- no effect at all (Teleport) would turn `undefined` into `false`, and its onTry has failed it before this. Then the flag step,
  -- before the hit loop's first Update. A move whose selfSwitch was deleted (Parting Shot with no drop) is an ordinary one.
  done <- if mvSelfSwitch mv && not blocked
    then do
      setSelfSwitchFlag dx user mv
      can <- gets (\bb -> canSwitch bb (playerOfActor user) > 0)
      pure (can || done0)
    else pure done0
  if done
    then do
      -- slice 9c. spreadMoveHit step 4, @selfDrops@ (battle-actions.ts 1383-1395): `self.boosts` draws `random(100)` (the chance, when absent, always passes) and boosts the user
      -- (Curse for a user that is not a Ghost type; a status move's `self` is otherwise a volatile that its own branch above adds). Roost's is added in the heal branch.
      unless blocked $ forM_ (mrSelf (mvRule mv)) $ \e -> case e of
        EBoost bs -> roll 0 100 >> void (boostMonFlags False True dx (Just user) (Just mv) moveCause user bs)
        _ -> pure ()
      -- spreadMoveHit step 6 (battle-actions.ts 1165), before the hit loop's first Update
      unless blocked (forceSwitchStep dx user tgt mv)
      eachEvent dx EvUpdate -- eachEvent('Update') after the hit
      -- resolveFaints({ checkWin: !pokemon.hp }); the user is alive
      userDown <- gets (\bb -> monHp (monOf bb user) <= 0)
      resolveFaints dx False userDown
      eachEvent dx EvUpdate -- second eachEvent('Update')
      -- view slice. hitStepMoveHitLoop 1055: `target.gotAttacked(move, moveDamage[i], pokemon)` for a target that is not the user and that the hit did not fail or hand to a Substitute
      bGot <- get
      let tm' = monOf bGot tgt
      -- (the entry matters to one reader, `endTurn`'s `knownType`: kept for a Pokemon whose type is unknown, or that may Transform or Reflect Type later, 'dxTypeUnknownMakers')
      when (user /= tgt && not blocked && (monTypeUnknown tm' || SV.any (\ms -> dxTypeUnknownMakers dx U.! msMove ms) (monMoves tm'))) (gotAttackedNoDamage user tgt mv)
      pure True
    else do
      -- battle-actions.ts 1363-1368 (@runMoveEffects@): `if (!didAnything && didAnything !== 0 && !moveData.self && !moveData.selfdestruct) { if (!isSelf && !isSecondary) { if (didAnything === false)
      -- { this.battle.add('-fail', source); this.battle.attrLastMove('[still]') } } }`. `didAnything` is `false` unless a failing effect left `null`: a status (`!hitResult && move.status`:
      -- the status explained itself, 1277-1283), the heal (its own `-fail` above), and the onHit that returns `null` (Soak, Stuff Cheeks).
      let rule0 = mvRule mv0
      unless (nullFail || not (null (mrSelf rule0)) || mrSelfDestruct rule0 /= NoSelfDestruct) (emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill])
      pure False

-- | The end of @runMoveEffects@ (battle-actions.ts 1369-1372): `else if (move.selfSwitch && source.hp && (this.battle.canSwitch(source.side)
-- ...)) source.switchFlag = move.id`, reached when the move did something. The callers only reach it past the checks that make a hit
-- do something (a damaging move that got through immunity and accuracy; a status move 'statusMove' counted as done). It runs inside the
-- hit, before the self drops, secondaries and @DamagingHit@: a user that a Rocky Helmet or Rough Skin then faints has its flag
-- cleared by the faint (@faint@ sets `switchFlag = false`, pokemon.ts 1607: 'applyDamage'), and Life Orb's recoil does the same.
{-# INLINABLE setSelfSwitchFlag #-}
-- slice 10x: `(this.battle.canSwitch(source.side) || move.id === 'revivalblessing')`; the flag is then `'revivalblessing'` ('SwitchRevive').
-- slice 10z: the flag of any other move is its id ('SwitchMove', the dex index): Baton Pass's and Shed Tail's decide what the switch copies.
setSelfSwitchFlag :: Monad m => Dex -> Actor -> MoveData -> Eng m ()
setSelfSwitchFlag dx user mv = modify' $ \b ->
  let revive = isMove mv (dxMvRevivalblessing dx)
   in if monHp (monOf b user) > 0 && (revive || canSwitch b (playerOfActor user) > 0)
        then modifyMon user (\m -> m {monSwitchFlag = if revive then SwitchRevive else SwitchMove (mvIx mv)}) b
        else b

playerOfActor :: Actor -> Player
playerOfActor (Actor p _) = p

-- | @hitStepMoveHitLoop@ (battle-actions.ts): the hit count, then one @spreadMoveHit@ per hit with an
-- @Update@ event after each, then the faint resolution, recoil and the closing @Update@.
{-# INLINABLE hitLoop #-}
hitLoop :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Bool, Int)
hitLoop fmt dx user target mv = do
  let rule = mvRule mv
  -- targetHits: multihit n is fixed; [2, 5] is battle.sample([2 x7, 3 x7, 4 x3, 5 x3]), one random(20) draw
  -- slice 9j: Loaded Dice (`targetHits === 10`, Population Bomb; `targetHits < 4`, the [2, 5] moves; battle-actions.ts 928-944); Focus Sash against a multi-hit
  -- move needs nothing here (the sash is gone after the first hit).
  targetHits <- case mrHits rule of
    OneHit -> pure 1
    -- slice 9j. battle-actions.ts 944: `if (targetHits === 10 && pokemon.hasItem('loadeddice')) targetHits -= this.battle.random(7)` (Population Bomb's
    -- `multihit: 10`), after the sample branch, one draw
    FixedHits n -> do
      loaded <- gets (\b -> hasItemNamed dx b (dxItLoadeddice dx) (monOf b user))
      if n == 10 && loaded then (n -) <$> roll 0 7 else pure n
    TwoToFive -> do
      n <- (\i -> if i < 7 then 2 else if i < 14 then 3 else if i < 17 then 4 else 5) <$> roll 0 20
      -- slice 9i. battle-actions.ts 934-936: `if (targetHits < 4 && pokemon.hasItem('loadeddice')) targetHits = 5 - this.battle.random(2)`, a second
      -- draw after the sample, for a roll of 2 or 3 hits only.
      loaded <- gets (\b -> hasItemNamed dx b (dxItLoadeddice dx) (monOf b user))
      if n < 4 && loaded then (5 -) <$> roll 0 2 else pure (n :: Int)
  -- slice 10d. The loop's `if (hit > 1 && pokemon.status === 'slp' && (!isSleepUsable || this.battle.gen === 4)) break;` (battle-actions.ts 954): the user fell asleep between
  -- two hits of its own multi-hit move (Effect Spore's draw on a contact hit). `isSleepUsable` is `move.sleepUsable || sourceEffect.sleepUsable`: a user that was asleep when
  -- the move began can only be using a sleep-usable move or Sleep Talk's call, so that test is `asleep0`.
  asleep0 <- gets (\b -> monStatus (monOf b user) == StatusSlp)
  (total, lastSub, firstFailed, lastDealt, hitCount) <- hits asleep0 targetHits (1 :: Int) 0 False 0 mv
  -- slice 8c. `if (hit === 1) return damage.fill(false)` (battle-actions.ts 1037): a first hit whose damage event failed ends the move
  -- here, with no faint resolution, recoil or Update, and the move has failed (`moveResult` false)
  -- (slice 10e: the loop's @move.totalDamage@ goes back to the caller, whose AfterMoveSecondarySelf reads it)
  if firstFailed then pure (False, total) else afterHits dx user target mv total lastSub lastDealt hitCount >> pure (True, total)
  where
    -- the loop `for (hit = 1; hit <= targetHits; hit++)`; returns move.totalDamage
    -- the copy of the move threads through the hits: a Stellar boost spent on one hit stays on it ('mvStellarBoosted')
    -- (slice 7b: it also returns whether the last hit went to a Substitute: that hit's targetsCopy entry is null)
    -- (slice 8c: and whether the loop ended at its first hit because that hit's damage event failed)
    -- (slice 9 base: and the last hit's damage, @moveDamage[i]@ of the last @spreadMoveHit@, which @gotAttacked@ records)
    hits asleep0 n hit acc sub lastD m
      | hit > n = pure (acc, sub, False, lastD, hit - 1)
      | otherwise = do
          b <- get
          -- `if (hit > 1 && pokemon.status === 'slp' && !isSleepUsable) break;` (slice 10d), then
          -- `if (targets.every(target => !target?.hp)) break;`
          if (hit > 1 && monStatus (monOf b user) == StatusSlp && not asleep0 && not (mrSleepUsable (mvRule m))) || monHp (monOf b target) <= 0
            then pure (acc, sub, False, lastD, hit - 1)
            else do
              -- slice 9f. `move.hit = hit` (battle-actions.ts 969), then the multiaccuracy roll of a hit after the first (977-994: Triple Axel,
              -- Population Bomb): a miss ends the loop, with the hits so far (at least one) counted
              let m1 = m {mvHit = hit}
              -- battle-actions.ts 965-971: `if (target && typeof move.smartTarget === 'boolean')`, Dragon Darts (whose `getSmartTargets` finds no ally in singles and sets it false):
              -- the first hit retargets the move line (to the one target), a later hit adds an `-anim` line
              when (mvId m == "dragondarts") $
                if hit > 1 then emit (MAnim (identOf b user) (mvIx m) (TgtIdent (identOf b target)) []) else retargetLastMove (identOf b target)
              accurate <- if mrMultiAccuracy (mvRule m) && hit > 1 then multiAccuracy dx user target m1 else pure True
              if not accurate then pure (acc, sub, False, lastD, hit - 1) else do
               (mdealt, m', onSub) <- hitMove fmt dx user target m1
               case mdealt of
                -- slice 8c. spreadMoveHit's spreadDamage gave `false` (`damage event failed`): the target is dropped from the later steps (no
                -- onHit, self drops, secondaries or DamagingHit) and `if (!moveDamage.some(val => val !== false)) break;` (battle-actions.ts
                -- 1019) ends the loop before this hit's Update. At the first hit the whole move failed ('hitLoop').
                -- From the second hit on, `[moveDamageThisHit, targetsCopy] = this.spreadMoveHit(targetsCopy, ...)` (1010) has put `false` in
                -- targetsCopy (1143), so the later steps that read it see no target, as after a hit on a Substitute: `gotAttacked` (1055) and
                -- the target's AfterMoveSecondary (1069) do not run for it. The earlier hit's flag does not carry over: it is 'True' here.
                -- Showdown drops the target only for `false` (battle.ts 2138-2143 returns the handler's value); a `null` or `undefined`
                -- result is no `false`, so the loop goes on and that hit's Update runs (battle-actions.ts 1019-1029; 1150 then drops the target from targetsCopy). The engine's Damage
                -- event cannot tell the two apart ('stop' is `false`), and no supported handler returns `null` for a Move cause (Magic Guard and
                -- Poison Heal return `false`, Sturdy and Endure a damage), so only `false` is modelled. `gotAttacked` is not in the state.
                 Nothing -> pure (acc, True, hit == 1, lastD, hit - 1)
                 Just dealt -> do
                  hitEffects dx user target m' onSub dealt
                  eachEvent dx EvUpdate -- eachEvent('Update') after each hit
                  -- `if (!pokemon.hp && targets.length === 1) break;`
                  userDown <- gets (\bb -> monHp (monOf bb user) <= 0)
                  if userDown then pure (acc + max 0 dealt, onSub, False, dealt, hit) else hits asleep0 n (hit + 1) (acc + max 0 dealt) onSub dealt m'

-- | slice 9f. The accuracy roll of a hit after the first of a @multiaccuracy@ move (battle-actions.ts @hitStepMoveHitLoop@ 977-994: Triple Axel, Population
-- Bomb): the accuracy is scaled by the user's accuracy stage and then the target's evasion stage, each from the table @[1, 4/3, 5/3, 2, 7/3, 8/3, 3]@ by
-- multiplication or division in a JavaScript number, then @ModifyAccuracy@ and @Accuracy@ and `randomChance(accuracy, 100)`. The arithmetic is
-- 'Double' with the same operations in the same order, so the result is the same float: unlike @hitStepAccuracy@ (battle-actions.ts 790-793, integer
-- truncation) this one is not truncated, and the roll is `random(100) < accuracy`. `accuracy === true` skips the scaling and the roll.
-- A miss returns False (the loop ends: Showdown's `break`).
-- Each stage is read through @ModifyBoost@ (the user's, then the target's unless the move ignores evasion), as @hitStepAccuracy@ does.
-- slice 9j: @ModifyAccuracy@ runs here as it does for the first hit (Wide Lens); @Accuracy@ has no listener on the whitelist.
{-# INLINABLE multiAccuracy #-}
multiAccuracy :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m Bool
multiAccuracy dx user target mv
  | mvAccuracy mv == neverMisses = pure True
  | otherwise = do
      b <- get
      let um = monOf b user
          tm = monOf b target
          table = [1, 4 / 3, 5 / 3, 2, 7 / 3, 8 / 3, 3] :: [Double]
          at i = table !! i
      -- `!move.ignoreAccuracy`: no move here has it
      accStage <- clampStage <$> modifyBoost dx user BAccuracy (bsAccuracy (monBoosts um))
      let afterAcc = if accStage > 0 then fromIntegral (mvAccuracy mv) * at accStage else fromIntegral (mvAccuracy mv) / at (negate accStage)
      afterEva <- if mrIgnoreEvasion (mvRule mv) || mvIgnoreEvasion mv
        then pure afterAcc
        else do
          evaStage <- clampStage <$> modifyBoost dx target BEvasion (bsEvasion (monBoosts tm))
          pure (if evaStage > 0 then afterAcc / at evaStage else if evaStage < 0 then afterAcc * at (negate evaStage) else afterAcc)
      -- slice 9j. `accuracy = runEvent('ModifyAccuracy', target, pokemon, move, accuracy)` (battle-actions.ts 997), on the unrounded accuracy. runEvent applies the
      -- chained modifier only `if (typeof relayVar === 'number' && relayVar === Math.abs(Math.floor(relayVar)))` (battle.ts 934-940): a whole number (no stage, or a
      -- stage whose factor divides it, as 90 * 2) goes through Wide Lens's chainModify, a fraction comes back as it was. The event runs for the whole number only:
      -- Wide Lens is the one listener the engine has, and it draws nothing. `Accuracy` (not for `alwaysHit`, which no accepted multiaccuracy move has) has no listener.
      let whole = afterEva == fromIntegral (floor afterEva :: Int)
      final <- if whole
        then do
          rel <- runEvent dx EvModifyAccuracy target (Just user) (Just mv) (RInt (floor afterEva))
          pure (case rel of RInt a -> fromIntegral a; _ -> afterEva)
        else pure afterEva
      -- slice 10 base. hitStepMoveHitLoop 1000: `if (!move.alwaysHit) { accuracy = runEvent('Accuracy', target, pokemon, move, accuracy); if (accuracy !== true &&
      -- !randomChance(accuracy, 100)) break }`, after ModifyAccuracy. The accuracy is a fraction when the stage factor does not divide it, which a relay value cannot
      -- hold: the event gets its floor, and only a result of `true` (No Guard's, Lock-On's: they return `true` whatever the accuracy) changes the outcome, as every
      -- Accuracy handler either returns `true` or hands the accuracy back. (Gravity's `onModifyAccuracy` runs on the whole number above; no accepted `Accuracy` handler returns another number: slice 10f's four return `true` or the accuracy back.)
      accEv <- runEvent dx EvAccuracy target (Just user) (Just mv) (RInt (floor final))
      case accEv of
        RBool True -> pure True
        _ -> do
          r <- roll 0 100
          pure (fromIntegral r < final)

-- | @pokemon.gotAttacked(move, damage, source)@ (pokemon.ts 938-950) for a status move that hit (@damage@ is @true@, not a number; a move on a side or the field goes through
-- @tryMoveHit@, which has no @hitStepMoveHitLoop@ and no @gotAttacked@): the entry
-- 'afterHits' makes with a damage of 0 and 'atNumeric' false. 'lastAttackedBy' reads the newest entry of either kind, and `endTurn` turns @knownType@ true when there is one.
gotAttackedNoDamage :: Monad m => Actor -> Actor -> MoveData -> Eng m ()
gotAttackedNoDamage user target mv = modify' $ modifyMon target $ modTurn $ \m -> m
  { mtAttackedBy = SV.snoc (mtAttackedBy m) Attacker
      { atSource = user, atDamage = 0, atNumeric = False, atThisTurn = True, atMove = mvIx mv, atSlot = playerOfActor user, atPhysical = False } }

-- | The part of 'hitLoop' after the hits (battle-actions.ts @hitStepMoveHitLoop@ 1018-1060): faint resolution, recoil, the closing @Update@
-- and @AfterMoveSecondary@. @total@ is @move.totalDamage@, @lastSub@ whether the last hit went to a Substitute and @lastDealt@ the last hit's damage.
{-# INLINABLE afterHits #-}
afterHits :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Int -> Bool -> Int -> Int -> Eng m ()
afterHits dx user target mv total lastSub lastDealt hitCount = do
  let rule = mvRule mv
  b <- get
  let userDown = monHp (monOf b user) <= 0
  -- gen >= 5: resolveFaints({ checkWin: !pokemon.hp })
  resolveFaints dx False userDown
  -- battle-actions.ts 1040-1042: `if (move.multihit && typeof move.smartTarget !== 'boolean') this.battle.add('-hitcount', targets[0], hit - 1)`, after the faints are resolved (Dragon
  -- Darts' `smartTarget` is the boolean false in singles, so it has none)
  when (mrHits rule /= OneHit && mvId mv /= "dragondarts") (emitB (\bH -> MHitCount (identOf bH target) hitCount))
  -- applyRecoilDamage (after the loop, from move.totalDamage; battle-actions.ts ~1439)
  let um = monOf b user
  case (mvStruggleRecoil mv, mrRecoil rule) of
    -- struggleRecoil: round(baseMaxhp / 4), at least 1, as directDamage (battle-actions.ts 1449): no Damage event
    -- (slice 7b: `move.totalDamage || (move.struggleRecoil && damage.some((val, i) => val === 0 && !!targetsCopy[i]))`: a last hit on a
    -- Substitute leaves no target in targetsCopy, and its recoil was taken inside the hit ('hitSubstitute'))
    (True, _) | not lastSub -> directDamageWith [TFrom (Literal LRecoil)] user (Just user) (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (monMaxHp um) 4))
    -- recoil: round(totalDamage * n / d), at least 1, as battle.damage(recoil, pokemon, pokemon, 'recoil'): the Damage event runs
    -- with the 'EffRecoil' effect (Magic Guard and Rock Head read it)
    (_, Just (n, d)) | total > 0 -> void (damageMon dx user (Just user) Nothing (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (total * n) d)))
    -- slice 9g. `move.mindBlownRecoil` (Steel Beam): `recoilDamage = Math.round(pokemon.maxhp / 2)` whatever the damage dealt, `this.battle.damage(recoilDamage,
    -- pokemon, pokemon, this.dex.conditions.get(move.name))` (battle-actions.ts 1442, 1451): the effect is no Move and no recoil ('EffCrash')
    _ | mrMindBlownRecoil rule, total > 0 -> void (damageMon dx user (Just user) Nothing (crashCause mv) (max 1 (roundDiv (monMaxHp um) 2)))
    -- slice 10j. `move.chloroblastRecoil` (Chloroblast): the same amount, but `move.mindBlownRecoil ? this.dex.conditions.get(move.name) : 'recoil'` (battle-actions.ts 1442,
    -- 1451) makes the effect `recoil`: Rock Head blocks it and Magic Guard does not read it as a Move
    _ | mrChloroblastRecoil rule, total > 0 -> void (damageMon dx user (Just user) Nothing (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (monMaxHp um) 2)))
    _ -> pure ()
  -- slice 9 base. hitStepMoveHitLoop (battle-actions.ts 1055-1062), after the recoil: `for (const [i, target] of targetsCopy.entries()) { if (target
  -- && pokemon !== target) target.gotAttacked(move, moveDamage[i], pokemon) }` (pokemon.ts 941-950). `targetsCopy` holds the target unless the last hit
  -- went to a Substitute (null) or its damage event failed (false), and `moveDamage[i]` is the last hit's damage, a number here.
  unless lastSub $ modify' $ modifyMon target $ modTurn $ \m -> m
    { mtTimesAttacked = mtTimesAttacked m + (if lastDealt >= 0 then hitCount else 0) -- slice 10 base. battle-actions.ts 1057: `if (typeof moveDamage[i] === 'number') target.timesAttacked += move.smartTarget ? 1 : hit - 1` (smartTarget is false in singles)
    , mtAttackedBy = SV.snoc (mtAttackedBy m) Attacker
        { atSource = user
        , atDamage = max 0 lastDealt -- (slice 10b: `gotAttacked` with a damage that is no number: 0, and `damageValue` is not a number)
        , atNumeric = lastDealt >= 0
        , atThisTurn = True
        , atMove = mvIx mv
        , atSlot = playerOfActor user
        , atPhysical = mvPhysical mv
        }
    }
  -- battle-actions.ts 1062: `if (move.ohko && !targets[0].hp) this.battle.add('-ohko')`
  when (mrOhko rule /= NoOhko) $ do
    bO <- get
    when (monHp (monOf bO target) <= 0) (emit MOhko)
  -- `if (!damage.some(val => !!val || val === 0)) return damage;` guards the next Update: a hit always
  -- yields a numeric damage here (0 counts), so the guard always passes
  eachEvent dx EvUpdate -- second eachEvent('Update')
  -- afterMoveSecondaryEvent: runEvent('AfterMoveSecondary'); frz.onAfterMoveSecondary cures a frozen target of
  -- a thawsTarget move (conditions.ts). The target is passed as a one-element array in Showdown.
  -- slice 7b: `afterMoveSecondaryEvent(targetsCopy.filter(val => !!val), ...)`, and targetsCopy is the last hit's: a last hit that went
  -- to a Substitute left a null there, so the array is empty and no handler (Eject Button, Red Card, frz) runs.
  -- slice 8d: the relay value is @move.totalDamage@ ('RInt'), which Berserk's @onAfterMoveSecondary@ reads from the move; Showdown's event has no
  -- relay value, and no other handler reads it.
  -- (slice 10 base: `if (!this.battle.suppressingSecondaries())` gates the whole of it, battle-actions.ts 1068)
  supSec <- gets (suppressingSecondaries dx)
  unless (lastSub || supSec) (void (runEvent dx EvAfterMoveSecondary target (Just user) (Just mv) (RInt total)))

-- | The steps of @spreadMoveHit@ after the damage, run once per hit: @selfDrops@ (4), @secondaries@ (5), then
-- the @DamagingHit@ event. They run even when the hit fainted the target (its faint is only queued), so the
-- secondary rolls are drawn but a status or flinch cannot be applied to it.
{-# INLINABLE hitEffects #-}
hitEffects :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Bool -> Int -> Eng m ()
hitEffects dx user target mv onSub dealt = do
  let rule = mvRule mv
  -- selfDrops: `self.boosts` always draws random(100) (the chance, when absent, always passes) and applies
  -- to the user. move.selfDropped stops a repeat only for a single hit (`if (!move.multihit)`), so a
  -- multi-hit move draws every hit.
  forM_ (mrSelf rule) $ \e -> case e of
    -- (slice 10j: `typeof moveData.self.chance === 'undefined' || secondaryRoll < moveData.self.chance`, battle-actions.ts 1387-1389: Diamond Storm's 50)
    EBoost bs -> do
      r <- roll 0 100
      when (maybe True (r <) (mrSelfChance rule)) (void (boostMonFlags False True dx (Just user) (Just mv) moveCause user bs))
    -- slice 9d. `self: {volatileStatus: ...}` with no boosts: `moveHit(source, source, move, moveData.self, isSecondary, true)` with no chance draw
    -- (battle-actions.ts 1390-1392), whose runMoveEffects adds the volatile (`target.addVolatile(moveData.volatileStatus, source, move)`, 1294):
    -- the user is the source and the move the effect
    ELockedMove -> void (addVolatileSrc dx user CLockedMove (Just user) (Just mv) moveCause)
    EMustRecharge -> void (addVolatileSrc dx user CMustRecharge (Just user) (Just mv) moveCause)
    -- slice 10 base: the move's own volatile on the user (Glaive Rush, Uproar), the same step through 'moveVolatile'
    EOwnSelfVolatile -> forM_ (moveVolatile (mvId mv)) (\c -> void (addVolatileSrc dx user c (Just user) (Just mv) moveCause))
    _ -> pure ()
  -- slice 10h. a `self` with an `onHit` and no boosts (Double Shock): `moveHit(source, source, move, moveData.self, ...)`, no chance draw (battle-actions.ts 1390-1392),
  -- whose runMoveEffects calls `singleEvent('Hit', moveData.self, {}, source, source, move)`
  moveSelfHit dx user mv
  -- secondaries: for each, random(100); below the chance it hits the target (moveHit with isSecondary), then
  -- its `self` effects (selfDrops with isSecondary draws nothing)
  -- slice 8d, @secondaries@ (battle-actions.ts 1401): `runEvent('ModifySecondaries', target, source, moveData, secondaries.slice())` once per hit,
  -- before the draws, and the loop runs over the list it returns (Shield Dust keeps only the secondaries with a `self` effect). A hit on a
  -- Substitute has a null target, whose own handlers are not collected: the list is whole.
  secs <- if null (mrSecondaries rule) || onSub
    then pure (mrSecondaries rule)
    else do
      res <- runEvent dx EvModifySecondaries target (Just user) (Just mv) (RSecondaries (mrSecondaries rule))
      pure (case res of RSecondaries xs -> xs; _ -> [])
  forM_ secs $ \sec -> do
    r <- roll 0 100
    when (r < secChance sec) $ do
      -- slice 7b: a hit that went to a Substitute has a null target: `secondaries` (1398-1411) still draws and still calls moveHit,
      -- whose runMoveEffects does nothing for a null target, and whose selfDrops still applies the secondary's `self` effects
      unless onSub (forM_ (secTarget sec) (applyEffect dx user mv False target))
      forM_ (secSelf sec) (applyEffect dx user mv True user)
  -- slice 7b: steps 6 and the events after it need a target that took the hit: `forceSwitch` tests `target &&`, and `damagedTargets`
  -- holds only targets with a numeric damage and a Pokemon (battle-actions.ts 1170-1190). A Substitute's hit gives neither.
  unless onSub $ do
   -- spreadMoveHit step 6 (battle-actions.ts 1165): after the secondaries, before DamagingHit
   forceSwitchStep dx user target mv
   -- runEvent('DamagingHit') (after the secondaries, per hit): frz.onDamagingHit cures a frozen target hit by
   -- a damaging Fire move. The target and the damage are one-element arrays in Showdown.
   -- (slice 9f: the relay value is the hit's damage, `damagedDamage[i]`: Counter's and Mirror Coat's volatiles read it)
   -- (slice 10b: `damagedTargets` holds only a target whose damage is a number, battle-actions.ts 1170-1190: a hit with no damage number ('noDamageHit') has no
   -- DamagingHit and no AfterHit)
   when (dealt >= 0) $ do
     void (runEvent dx EvDamagingHit target (Just user) (Just mv) (RInt dealt))
     -- spreadMoveHit (battle-actions.ts 1184-1186): `if (moveData.onAfterHit && pokemon.hp) singleEvent('AfterHit', moveData, {}, t,
     -- pokemon, move)` for each damaged target, after DamagingHit (gen >= 5) and once per hit. The user's HP is read now: a Rocky
     -- Helmet or Rough Skin that has just brought it to 0 stops the move's AfterHit (its faint is only queued).
     userAlive <- gets (\b -> monHp (monOf b user) > 0)
     when userAlive (moveAfterHit dx user target mv)

-- | @spreadMoveHit@ step 6, @forceSwitch@ (battle-actions.ts 1165, 1413-1428): when the target and the user have HP and the target's
-- side can switch, @runEvent('DragOut', target, source, move)@; a truthy result sets the target's @forceSwitchFlag@, which the
-- action tail's 'phazing' consumes. The @canSwitch@ test comes before the event, so a flag is never set for a side with no one to
-- bring in.
-- A @false@ result fails a Status move (`-fail`, damage false); the only @DragOut@ handlers that return false are commanding's and commanded's (LATENT, unreachable in singles:
-- doubles); Suction Cups, Guard Dog, Ingrain and Dynamax return null.
forceSwitchStep :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> Eng m ()
forceSwitchStep dx user target mv = when (mrForceSwitch (mvRule mv)) $ do
  b <- get
  when (monHp (monOf b target) > 0 && monHp (monOf b user) > 0 && canSwitch b (playerOfActor target) > 0) $ do
    r <- runEvent dx EvDragOut target (Just user) (Just mv) RNone
    when (relayTruthy r) (modify' (modifyMon target (\m -> m {monForceSwitchFlag = True})))

-- | One effect of a secondary on a Pokemon (@moveHit@ with @isSecondary@ -> @runMoveEffects@), of the move @mv@ used by @user@.
applyEffect :: MonadEngine m => Dex -> Actor -> MoveData -> Bool -> Actor -> Effect -> Eng m ()
applyEffect dx user mv isSelf a e = case e of
  -- (`moveHit(target, source, move, secondary, true, isSelf)`, battle-actions.ts 1408 and 1387-1391: a secondary's boosts have isSecondary; its `self` ones isSelf too)
  EBoost bs -> void (boostMonFlags True isSelf dx (Just user) (Just mv) moveCause a bs)
  -- (slice 8d: a secondary's status: `target.trySetStatus(moveData.status, source, move)`)
  EStatus st -> void (trySetStatusFxMv dx a st (Just user) moveCause (Just mv))
  -- addVolatile('flinch'): needs HP (no affectsFainted), fails if it is already there; no immunity, no
  -- TryAddVolatile handler, duration 1
  EFlinch -> void (addVolatile dx a CFlinch)
  EHeal _ _ -> pure () -- not executable as a secondary
  -- addVolatile('roost', source, move): `self.volatileStatus` of Roost; needs HP, and Terastallization (not modelled) fails it
  ERoost -> void (addVolatile dx a CRoost)
  -- slice 9c. a secondary's volatile (Psychic Noise's Heal Block, Salt Cure, Throat Chop): `moveHit(target, source, move, secondary, true)` ->
  -- runMoveEffects: `target.addVolatile(moveData.volatileStatus, source, move)` with the user as source and the move as effect. A primary one is run by 'statusMove'.
  EOwnVolatile -> forM_ (moveVolatile (mvId mv)) (\c -> void (addVolatileSrc dx a c (Just user) (Just mv) moveCause))
  EOwnHit -> pure () -- run by 'moveOwnHit', never as a secondary
  EOwnHitField -> pure () -- run by 'moveFieldHit', never as a secondary
  -- slice 9b. `target.addVolatile('confusion', source, move)` (runMoveEffects, battle-actions.ts 1294); the secondary's own onHit (1338)
  EConfuse -> void (addVolatileSrc dx a CConfusion (Just user) (Just mv) moveCause)
  ESecondaryHit -> moveSecondaryHit dx user a mv
  ELockedMove -> pure () -- run by 'hitEffects' (a self effect), never as a secondary
  EMustRecharge -> pure () -- run by 'hitEffects' (a self effect), never as a secondary
  EOwnSelfVolatile -> pure () -- run by 'hitEffects' (a self effect), never as a secondary
  EOwnHitSide -> pure () -- run by 'moveHitSide', never as a secondary

-- | One @spreadMoveHit@ of a damaging move: crit roll, random factor, damage, drain. Returns the damage
-- actually dealt (@move.totalDamage@ accumulates it).
{-# INLINABLE hitMove #-}
hitMove :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Maybe Int, MoveData, Bool)
hitMove fmt dx user target mv = do
  -- spreadMoveHit (battle-actions.ts 1101-1105): singleEvent('TryHit', moveData, {}, target, pokemon, move) opens every hit
  -- (lowkick, grassknot and heavyslam fail against a Dynamaxed target: never here). The hit steps' runEvent('TryHit') already ran.
  -- (Brick Break, Psychic Fangs and Raging Bull shatter the target's screens here, before getDamage: 'moveTryHit')
  moveTryHit dx user target mv
  -- ESCAPE HATCH: substitute (slice 7b). spreadMoveHit step 0 (battle-actions.ts 1115-1119, tryPrimaryHitEvent 1197-1205):
  -- `damage[i] = runEvent('TryPrimaryHit', target, pokemon, moveData)`. HIT_SUBSTITUTE (0) means the Substitute took the hit.
  primary <- runEvent dx EvTryPrimaryHit target (Just user) (Just mv) RNone
  case primary of
    RInt 0 -> hitSubstitute fmt dx user target mv
    _ -> hitTarget fmt dx user target mv

-- | slice 10b. @getDamage@'s @undefined@ (a base power of 0, battle-actions.ts 1678) where the damage is otherwise a number: no damage, and `damage[i]` is no number in the
-- later steps (no @spreadDamage@ event, no @DamagingHit@ or @AfterHit@, no @timesAttacked@). Below every number that a hit can give: a damage callback can answer below 0 (Endeavor's
-- difference of two HPs, where the damage query asks it of a target with less HP than the user).
noDamageHit :: Int
noDamageHit = minBound

-- | The damage of one hit (@getDamage@, battle-actions.ts 1650-1779) of a move on a Pokemon: the damage callback or a fixed damage, which
-- draw nothing, or the full formula.
{-# INLINE hitDamage #-}
hitDamage :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Int, MoveData)
hitDamage fmt dx user target mv = do
  (dmg, mv', _) <- hitDamageSteady fmt dx user target mv
  pure (dmg, mv')

-- | 'hitDamage', and whether no truncation to 32 or 16 bits changed a number of the formula ('steadyBase', 'steadyFrom', 'steadyTo'), or there was no formula. Then the damage of the same hit with a
-- later draw of the roll is steady too, and is not greater. The damage query reads it ('Engine.DamageQuery.damageRange'), the turn loop does not.
{-# INLINABLE hitDamageSteady #-}
hitDamageSteady :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Int, MoveData, Bool)
hitDamageSteady fmt dx user target mv = do
  b <- get
  -- getDamage (battle-actions.ts 1665): `if (move.damageCallback) return move.damageCallback.call(...)`: the damage, with no
  -- crit roll, BasePower, random factor or modifier (and so no draw)
  callback <- damageCallback mv user target
  -- `if (move.damage === 'level') return source.level; else if (move.damage) return move.damage` (1666-1670), right after the
  -- damageCallback line and before the crit roll too: the same early return, so no draw (Seismic Toss, Night Shade)
  -- slice 10f. getDamage (battle-actions.ts 1664): `if (move.ohko) return target.maxhp` (gen 9), after the immunity test and before the damage callback and the crit roll:
  -- no draw
  let um = monOf b user
      fixed = case (callback, mrDamage (mvRule mv)) of
        _ | mrOhko (mvRule mv) /= NoOhko -> Just (monMaxHp (monOf b target))
        (Just d, _) -> Just d
        (_, Just DamageLevel) -> Just (monLevel um)
        (_, Just (DamageFixed n)) -> Just n
        _ -> Nothing
  maybe (getDamage fmt dx user target mv) (\d -> pure (d, mv, True)) fixed

-- | ESCAPE HATCH: substitute (slice 7b). The hit of a damaging move that the Substitute takes: the body of @substitute.condition.
-- onTryPrimaryHit@ (data/moves.ts 18348-18381) after its test ('Engine.Dispatch', 'NSubstituteTryPrimaryHit'), and what
-- @spreadMoveHit@ does for the null target that @HIT_SUBSTITUTE@ leaves (1122-1126).
-- The damage is @getDamage@'s, with its crit roll and random factor, capped at the Substitute's HP. The Substitute loses it and goes at 0.
-- The user takes recoil from the damage to the Substitute (`applyRecoilDamage`: at least 1, and each hit on its own, because the
-- hit loop's total only counts hits on the Pokemon) and heals `ceil(damage * n / d)` of a drain move (spreadDamage rounds; this one
-- rounds up). Then the move's @onAfterSubDamage@ and the @AfterSubDamage@ event. The Pokemon takes nothing: the target is null, so
-- @getSpreadDamage@ and @spreadDamage@ skip it (damage 0), @runMoveEffects@ runs none of its target steps (no onHit, status, boost, ...), but
-- its @selfSwitch@ steps still set the user's flag (the hit counts as having done something: 0 is not falsy there). The self drops and
-- the secondaries still run ('hitEffects'); the force switch, @DamagingHit@, @AfterHit@ and @EmergencyExit@ do not.
-- Protect-like moves block before this (their volatile's `TryHit`, priority 3, runs in the hit steps before the first spreadMoveHit).
{-# INLINABLE hitSubstitute #-}
hitSubstitute :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Maybe Int, MoveData, Bool)
hitSubstitute fmt dx user target mv = do
  (dmg, mv') <- hitDamage fmt dx user target mv
  -- slice 10b. substitute.condition.onTryPrimaryHit: `if (!damage && damage !== 0) { this.add('-fail', source); return null }` for an undefined damage (a base power of 0):
  -- the target is dropped from the later steps like the target of a hit on the Substitute, and the Substitute keeps its HP
  -- (the same `-fail` and `[still]`, data/moves.ts 18353-18357)
  if dmg == noDamageHit then emitB (\bF -> MFail (identOf bF user) [] []) >> attrLastMove [TStill] >> pure (Just 0, mv', True) else hitSubstituteDamage dx user target mv mv' dmg

-- | The rest of 'hitSubstitute' once the damage is a number.
{-# INLINABLE hitSubstituteDamage #-}
hitSubstituteDamage :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> MoveData -> Int -> Eng m (Maybe Int, MoveData, Bool)
hitSubstituteDamage dx user target mv mv' dmg = do
  b <- get
  let rule = mvRule mv
      um = monOf b user
      subHp = fromMaybe 0 (monSubstituteHp (monOf b target))
  let dealt = min dmg subHp -- `if (damage > target.volatiles['substitute'].hp) damage = ...hp`
      left = subHp - dealt
  -- `target.volatiles['substitute'].hp -= damage; ... if (hp <= 0) target.removeVolatile('substitute')` (the End event only logs)
  if left <= 0
    then do
      -- (data/moves.ts 18364: `if (move.ohko) this.add('-ohko')` when the Substitute breaks)
      when (mrOhko rule /= NoOhko) (emit MOhko)
      void (removeVolatileEnd dx target CSubstitute) -- (`target.removeVolatile('substitute')`: the End line)
    else do
      modify' (modifyMon target (\x -> x {monVolatiles = SV.map (\v@(Volatile j st) -> if j == fromEnum CSubstitute then Volatile j st {esA = left} else v) (monVolatiles x)}))
      -- (data/moves.ts 18366-18367: the Substitute holds, `-activate`, `move: Substitute`, `[damage]`)
      emitB (\bF -> MActivate (Just (identOf bF target)) [moveFull dx "substitute"] [TDamage])
  -- `if (damage) this.actions.applyRecoilDamage(damage, move, source)`
  when (dealt > 0) $ case (mvStruggleRecoil mv, mrRecoil rule) of
    (True, _) -> directDamageWith [TFrom (Literal LRecoil)] user (Just user) (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (monMaxHp um) 4))
    (_, Just (n, d)) -> void (damageMon dx user (Just user) Nothing (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (dealt * n) d)))
    _ -> pure ()
  -- slice 9g. applyRecoilDamage's `move.mindBlownRecoil` (Steel Beam): `Math.round(pokemon.maxhp / 2)` of a hit that dealt damage, whatever the amount
  when (dealt > 0 && mrMindBlownRecoil rule) $
    void (damageMon dx user (Just user) Nothing (crashCause mv) (max 1 (roundDiv (monMaxHp um) 2)))
  when (dealt > 0 && mrChloroblastRecoil rule) $ -- slice 10j: Chloroblast's, the effect `recoil`
    void (damageMon dx user (Just user) Nothing (Just (EffectKey EffRecoil 0)) (max 1 (roundDiv (monMaxHp um) 2)))
  -- `if (move.drain) this.heal(Math.ceil(damage * move.drain[0] / move.drain[1]), source, target, 'drain')`
  -- (slice 9 base: through 'battleHeal': target the user, source the target, effect 'drain')
  forM_ (mrDrain rule) $ \(n, d) -> battleHeal dx user (Just target) Nothing drainCause ((dealt * n + d - 1) `quot` d)
  moveAfterSubDamage dx user target mv' dealt
  -- runMoveEffects' selfSwitch steps (1349-1353, 1369-1372): see above
  when (mvSelfSwitch mv') (setSelfSwitchFlag dx user mv')
  pure (Just 0, mv', True)

-- | The rest of 'hitMove' for a hit on the Pokemon itself.
{-# INLINABLE hitTarget #-}
hitTarget :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Maybe Int, MoveData, Bool)
hitTarget fmt dx user target mv = do
  (dmg, mv') <- hitDamage fmt dx user target mv
  -- slice 10b. `getDamage` returned undefined (a base power of 0: Fling with Flower Sweet, battle-actions.ts 1678): `damage[i]` stays undefined through
  -- `spreadDamage` (battle.ts 2118-2121 passes it on: no Damage event) and `runMoveEffects` makes it `true`, so the hit goes on with the effects of the move's own steps
  if dmg == noDamageHit then hitTargetRest dx user target mv mv' noDamageHit else hitTargetDamage dx user target mv mv' dmg

-- | The part of 'hitTarget' that deals the damage (a number): @spreadDamage@, then the rest.
{-# INLINABLE hitTargetDamage #-}
hitTargetDamage :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> MoveData -> Int -> Eng m (Maybe Int, MoveData, Bool)
hitTargetDamage dx user target mv mv' dmg = do
  -- spreadDamage (battle.ts 2107-2154) through 'damageMon': the clamp to at least 1 (unless 0), `runEvent('Damage', target, source,
  -- effect, targetDamage, true)` with the move as the effect (Endure's onDamage leaves the target 1 HP), the second clamp and
  -- Pokemon.damage; `dealt` is the damage returned.
  -- Slice 8c. A falsy result of the event (`damage event failed`) makes the damage array's entry `false` (spreadDamage, battle.ts 2138-2143): `Nothing`,
  -- which drops the target from every later step of the hit (no drain, onHit, selfSwitch, self drops, secondaries or DamagingHit) and which
  -- 'hitLoop' reads as `false` too. No handler returns one for a Move cause: Magic Guard acts on every effect but a Move, Poison Heal on
  -- psn and tox, and Sturdy and Endure return a damage.
  -- A hit on a Substitute ('hitSubstitute') is no spreadDamage (its target is null there: the damage is
  -- `target.volatiles['substitute'].hp -= damage`), so no Damage event runs for it.
  mdealt <- damageMon dx target (Just user) (Just mv') (if mrFutureMove (mvRule mv') then futureMoveCause else moveCause) dmg
  case mdealt of
    Nothing -> pure (Nothing, mv', False)
    Just dealt -> hitTargetRest dx user target mv mv' dealt

-- | The rest of 'hitTarget' once the damage was dealt (@dealt@: at most the target's HP; 0 counts).
{-# INLINABLE hitTargetRest #-}
hitTargetRest :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> MoveData -> Int -> Eng m (Maybe Int, MoveData, Bool)
hitTargetRest dx user target mv mv' dealt = do
  -- slice 10z. runMoveEffects' `moveData.heal` step (battle-actions.ts 1260-1281), the first after the damage, for a move that has a heal and no @heal@ key of its own: Present's
  -- `move.heal = [1, 4]` (a hit with no damage number). A target that is full, or whose heal a handler stops (Heal Block), makes the hit `false`: `damage[i] = combineResults(damage[i], false)`
  -- and `continue`, which skips the move's own steps and gives 'Nothing' here (the loop ends the move, as for a failed first hit). The heal is `round(baseMaxhp * n / d)`.
  healed <- case mrOnHit (mvRule mv) of
    [EHeal n d] -> do
      tm <- gets (`monOf` target)
      if monFainted tm then pure True
        -- (battle-actions.ts 1260-1267: `-fail` and `[still]`)
        else if monHp tm >= monMaxHp tm then emitB (\bF -> MFail (identOf bF target) [Literal LHeal] []) >> attrLastMove [TStill] >> pure False
        else battleHeal dx target (Just user) (Just mv) moveCause (roundDiv (monMaxHp tm * n) d)
    _ -> pure True
  if not healed then pure (Nothing, mv', False) else hitTargetRest' dx user target mv mv' dealt

-- | The rest of 'hitTargetRest' once its heal step (if any) went through.
{-# INLINABLE hitTargetRest' #-}
hitTargetRest' :: MonadEngine m => Dex -> Actor -> Actor -> MoveData -> MoveData -> Int -> Eng m (Maybe Int, MoveData, Bool)
hitTargetRest' dx user target mv mv' dealt = do
  -- spreadDamage, effect.drain (battle.ts ~2187): heal the user round(dealt * n / d); battle.heal turns a
  -- positive amount below 1 into 1 and does nothing for 0, at full HP or when the user is down
  case mrDrain (mvRule mv) of
    -- (slice 9 base: through 'battleHeal': target the user, source the target, effect 'drain')
    Just (n, d) | dealt > 0 -> void (battleHeal dx user (Just target) Nothing drainCause (roundDiv (dealt * n) d))
    _ -> pure ()
  -- runMoveEffects (battle-actions.ts 1338, step 3 of spreadMoveHit): the move's own onHit, after the damage and the drain and
  -- before self drops, secondaries and DamagingHit (Clear Smog clears the target's stages, a fainted target's too).
  -- (A damaging move's onHit that returns false would drop the target from the steps after it: the only ones are Jaw Lock's, where `combineResults` prefers the damage, and
  -- Pollen Puff's on an ally, doubles.)
  -- slice 9c. runMoveEffects (battle-actions.ts 1305-1308), before the move's onHit: `if (moveData.volatileStatus) target.addVolatile(moveData.volatileStatus, source, move)`,
  -- for each hit of a damaging move (Smack Down, the binding moves: 'Engine.Event.moveVolatile'); a result of false changes nothing, the damage stands. A target
  -- that fainted of the hit has no HP: `addVolatile` fails.
  when (mrOnHit (mvRule mv) == [EOwnVolatile]) $
    forM_ (moveVolatile (mvId mv)) (\c -> addVolatileSrc dx target c (Just user) (Just mv) moveCause)
  moved <- if mrOnHit (mvRule mv) == [EOwnHit] then snd <$> moveOwnHit dx user target mv else pure mv
  -- slice 9i. runMoveEffects (battle-actions.ts 1340-1342): `if (!isSelf && !isSecondary) this.battle.runEvent('Hit', target, source, move)`, right
  -- after the move's own onHit: Sticky Barb moves to a contact attacker with no item. A hit on a Substitute has a null target and runs none.
  -- (A status move runs it too ('statusMoveHit'); the barb needs contact and no Gen 9 status move has it: LATENT, unreachable.)
  -- (slice 10i: the move carries the hit's crit, which 'getDamage' put on the copy it returned: Anger Point reads `getMoveHitData(move).crit`)
  -- (slice 10 codex: and the hit's typeMod, for Enigma Berry's `getMoveHitData(move).typeMod`: 0 for a fixed-damage hit, which returns before modifyDamage)
  void (runEvent dx EvHit target (Just user) (Just moved {mvHitCrit = mvHitCrit mv', mvHitTypeMod = mvHitTypeMod mv'}) RNone)
  -- runMoveEffects' selfSwitch steps (1349-1353, 1369-1372): the hit landed, so the move did something (damage is a number)
  when (mvSelfSwitch moved) (setSelfSwitchFlag dx user moved)
  pure (Just dealt, mv', False)

-- | @getDamage@ (battle-actions.ts 1650-1779) of a move with no @damageCallback@ and no fixed @damage@: base power (its callback,
-- the crit roll, @BasePower@), the stats (with the overrides of Body Press, Psyshock, Foul Play and the ignored defensive stage of
-- Sacred Sword), the base damage, then @modifyDamage@.
{-# INLINABLE getDamage #-}
getDamage :: MonadEngine m => Format -> Dex -> Actor -> Actor -> MoveData -> Eng m (Int, MoveData, Bool)
getDamage fmt dx user target mv0 = do
  b <- get
  -- getDamage: `basePower = move.basePowerCallback.call(this.battle, source, target, move)` (1675-1677, before the crit
  -- roll), then `basePower = this.battle.clampIntRange(basePower, 1)`
  -- (slice 9f: the callback can change the move in use, Beat Up's `move.allies.shift()`; the rest of the hit reads that copy, and it is returned)
  (bp0, mv) <- basePowerCallback dx user target mv0
  -- slice 10b. `if (!basePower) return basePower === 0 ? undefined : basePower` (battle-actions.ts 1678): a base power of 0 (Fling with Flower Sweet) is no damage and no
  -- draw, before the crit roll
  -- (only Fling's power can be exactly 0: the other callbacks are floored here where Showdown's are not (Eruption and Water Spout give a fraction below 1, which is
  -- truthy and clamps to 1), and a move with a static power of 0 is a status move, which has no damage)
  -- slice 10z: and a move with no callback whose base power is 0 (Present, once its @onModifyMove@ chose a heal): `basePower = move.basePower`, 0, returns undefined. The test
  -- is made on the move's own power before any callback runs, so a callback's fraction below 1 (Eruption, Water Spout), which the integer arithmetic here floors to 0, is no 0
  let hasCallback = isJust (moveSpec mv POwn EvBasePowerCallback)
  if bp0 == 0 && (isMove mv (dxMvFling dx) || (not hasCallback && mvPower mv == 0)) then pure (noDamageHit, mv, True) else getDamageRest fmt dx user target b bp0 mv

-- | The rest of 'getDamage' once the base power is known and is not 0 (@b@ is the state 'getDamage' began from).
{-# INLINABLE getDamageRest #-}
getDamageRest :: MonadEngine m => Format -> Dex -> Actor -> Actor -> Battle -> Int -> MoveData -> Eng m (Int, MoveData, Bool)
getDamageRest fmt dx user target b bp0 mv = do
  let um = monOf b user
      tm = monOf b target
  -- getDamage (battle-actions.ts 1680-1693, slice 9 base): `critRatio = this.battle.runEvent('ModifyCritRatio', source, target, move,
  -- move.critRatio || 0)`, then `clampIntRange(critRatio, 0, 4)` (gen >= 7: the table @[0, 24, 8, 2, 1]@, which 'critDenominator' indexes and clamps),
  -- before the crit roll
  critRatio <- fromRelay (mvCritRatio mv) <$> runEvent dx EvModifyCritRatio user (Just target) (Just mv) (RInt (mvCritRatio mv))
  -- getDamage: crit roll, then modifyDamage's random(16)
  -- slice 9g: `moveHit.crit = move.willCrit || false; if (move.willCrit === undefined) { if (critRatio) moveHit.crit = randomChance(1, critMult[critRatio]) }`
  -- (battle-actions.ts 1696-1700): a move with `willCrit: true` (Flower Trick) is a critical hit with no roll, and the 'CriticalHit' event below still runs
  crit0 <- if mrWillCrit (mvRule mv) then pure True else case critDenominator critRatio of
    Nothing -> pure False
    Just d -> randomChance 1 d
  -- slice 8c. getDamage (battle-actions.ts 1704-1706): `if (moveHit.crit) moveHit.crit = this.battle.runEvent('CriticalHit', target, null, move)`,
  -- after the roll and so after its draw: a falsy result (Shell Armor's `onCriticalHit: false`) cancels the critical hit
  crit <- if crit0 then relayTruthy <$> runEvent dx EvCriticalHit target Nothing (Just mv) RNone else pure False
  -- getDamage: after the crit roll, runEvent('BasePower', source, target, move, basePower, true) and the same clamp
  -- again. `onEffect` puts the move's own onBasePower first in the list, which is then sorted with the others
  -- ('runEventOnEffect'); Fickle Beam's randomChance is drawn when its handler runs, after the crit roll. A handler only ever
  -- raises the power here, so the `!basePower` early return (damage 0, no further draw) is unreachable
  power1 <- (\r -> case r of RInt p -> max 1 p; _ -> max 1 bp0) <$> runEventOnEffect dx EvBasePower user (Just target) mv (RInt (max 1 bp0))
  -- getDamage (1717-1726): the Terastallized user's 60 base-power floor, after the BasePower event and the clamp
  let power = teraFloor dx um mv power1
  -- getDamage (battle-actions.ts 1729-1756): the Pokemon and the stat each side of the formula reads.
  -- `attacker = move.overrideOffensivePokemon === 'target' ? target : source` (Foul Play: the target's Attack and stage),
  -- `attackStat = move.overrideOffensiveStat || (isPhysical ? 'atk' : 'spa')` (Body Press: Defense), `defenseStat =
  -- move.overrideDefensiveStat || (isPhysical ? 'def' : 'spd')` (Psyshock, Secret Sword: Defense). The defender is the
  -- target (`overrideDefensivePokemon` is not supported). The stage is the one of that Pokemon's own stat.
  let rule = mvRule mv
      attacker = if mrOverrideOffensivePokemon rule then tm else um
      wonder = wonderRoomActive dx b
      swapDef s = if wonder then (case s of BDef -> BSpd; BSpd -> BDef; _ -> s) else s
      atkSel = maybe (if mvPhysical mv then BAtk else BSpa) swapDef (mrOverrideOffensiveStat rule)
      defSel = fromMaybe (if mvPhysical mv then BDef else BSpd) (mrOverrideDefensiveStat rule)
      atkStage0 = boostOf atkSel (monBoosts attacker)
      defStage0 = boostOf defSel (monBoosts tm)
      -- slice 10g. Wonder Room (data/moves.ts 20993-21004, pokemon.ts 590-597): `onModifyMove` swaps an `overrideOffensiveStat` of def or spd (Body Press reads Special Defense), and
      -- `calculateStat` reads the other defense's stored stat for def and for spd, whichever side of the formula asks (the stage and the Modify<Stat> event stay the stat's own)
      -- a critical hit sets ignoreNegativeOffensive / ignorePositiveDefensive: the attacker's negative stage of the stat read
      -- and the defender's positive one count as 0; `move.ignoreDefensive` (Sacred Sword) zeroes the defender's stage
      -- whatever its sign (`ignoreOffensive` has no user)
      atkStage = if crit && atkStage0 < 0 then 0 else atkStage0
      defStage = if mrIgnoreDefensive rule || (crit && defStage0 > 0) then 0 else defStage0
      atkStat = statOf (swapDef atkSel) (monStats attacker)
      defStat = statOf (swapDef defSel) (monStats tm)
      -- `attackStat = (category === 'Physical' ? 'atk' : 'spa')` is assigned again before the events (1763), so the
      -- attacker's event follows the move's category; the defender's follows `defenseStat`, which is not reassigned: Psyshock
      -- (Special, Defense) runs ModifyDef on the target
      atkEv = if mvPhysical mv then EvModifyAtk else EvModifySpA
      defEv = eventOfStat defSel
  -- slice 8b. getDamage (battle-actions.ts 1759-1760): `attacker.calculateStat(attackStat, atkBoosts, 1, source)` and `defender.calculateStat(defenseStat,
  -- defBoosts, 1, target)`. Each runs @ModifyBoost@ on its stat user (pokemon.ts 602: `statUser || this`, so the move's user for the attack and the target
  -- for the defense, even for Foul Play, whose boosts are the target's) with the one stage as the table; the stage then scales the stat.
  atkStageM <- modifyBoost dx user atkSel atkStage
  defStageM <- modifyBoost dx target defSel defStage
  let attack0 = boostedStat atkStat atkStageM
      defense0 = boostedStat defStat defStageM
  -- getDamage: attack = runEvent('ModifyAtk' | 'ModifySpA', source, target, move, attack) and the defender's
  -- runEvent('ModifyDef' | 'ModifySpD', target, source, move, defense)
  -- (slice 9j: a handler can mark the move in use, Vessel of Ruin's `move.ruinedSpA`; the marked copy is the one that is returned)
  (attackR, mvMarked) <- runEventMove dx atkEv user (Just target) (Just mv) (RInt attack0)
  let attack = fromRelay attack0 attackR
  defense <- fromRelay defense0 <$> runEvent dx defEv target (Just user) (Just mv) (RInt defense0)
  let base = baseDamage fmt (monLevel um) power attack defense
  -- modifyDamage (battle-actions.ts 1783-1804): `baseDamage += 2`, then (the spread and Parental Bond modifiers are not
  -- here) the weather modifier, `priorityEvent('WeatherModifyDamage', pokemon, target, move, baseDamage)`, before the
  -- crit multiplier and the random factor. The event draws nothing.
  weathered <- fromRelay (base + 2) <$> runEvent dx EvWeatherModifyDamage user (Just target) (Just mv) (RInt (base + 2))
  r <- roll 0 16
  -- slice 10 base. modifyDamage's STAB step (battle-actions.ts 1826-1847), after the random factor: not for the typeless move (`type !== '???'`), and on the
  -- non-Stellar branch `stab = runEvent('ModifySTAB', pokemon, target, move, stab)`. The relay value is the multiplier scaled by 4096 ('stabModifier').
  -- No listener yet ('Engine.Event.EvModifySTAB'): the event draws nothing without one.
  -- (slice 10a: the branch is the user's being Stellar, not the type being unboosted: an already-boosted type has no ModifySTAB either, and keeps `isSTAB`'s 1.5, which
  -- 'modifyDamage' reads from 'stabModifier'; Adaptability is the first listener that can tell)
  stabMod <- if mvType mv == noType || mvType mv == unknownType || isStellar dx um
    then pure (stabModifier dx um mv)
    else fromRelay (stabModifier dx um mv) <$> runEvent dx EvModifySTAB user (Just target) (Just mv) (RInt (stabModifier dx um mv))
  -- slice 10i. modifyDamage's `target.runEffectiveness(move)` (battle-actions.ts 1854), after the STAB step: Tera Shell's state. A full-HP Terapagos-Terastal
  -- (pokemon.ts 2241-2253) resets `abilityState.resisted` for the first hit (`move.hit === 1`); with it set every hit reads -1; otherwise a damaging move that is not
  -- Struggle, that the target is not immune to (`runImmunity`, with its NegateImmunity event) and that is not already resisted (`totalTypeMod < 0`), against a target at
  -- full HP, sets it (`-activate`, log only) and reads -1. ('Engine.Damage.hitTypeMod' reads the flag for every later reader of the hit's typeMod.)
  bTS <- get
  when (teraShellActive dx bTS target) $ do
    when (mvHit mv == 1) (modify' (modifyMon target (\x -> x {monAbilityState = (monAbilityState x) {esA = -1}})))
    immuneTS <- if mrIgnoreImmunity (mvRule mv) || mvType mv `elem` mvIgnoreImmunityTypes mv then pure False else isImmuneEv dx target (mvType mv)
    bTS2 <- get
    let tmTS = moveTypeMod dx mv (monOf bTS2 target)
        tmon = monOf bTS2 target
    when (esA (monAbilityState tmon) /= 1 && not (mvStatus mv) && not (isMove mv (dxMvStruggle dx)) && not immuneTS && tmTS >= 0 && monHp tmon >= monMaxHp tmon) $ do
      emitB (\bF -> MActivate (Just (identOf bF target)) [abilityFull dx "terashell"] []) -- (pokemon.ts 2250: `-activate`, the target, `ability: Tera Shell`)
      modify' (modifyMon target (\x -> x {monAbilityState = (monAbilityState x) {esA = 1}}))
  -- modifyDamage: ... runEvent('ModifyDamage', pokemon, target, move, baseDamage), then the minimum 1 and the 16-bit truncation
  -- (slice 8b: the burn's halving skips a Guts holder, `!pokemon.hasAbility('guts')`, battle-actions.ts 1874)
  -- (slice 9a: the hit's @typeMod@ is 'hitTypeMod': 0 against an intact Disguise)
  bNow <- get
  -- modifyDamage's type step and critical-hit lines (battle-actions.ts 1853-1872): `-supereffective` or `-resisted` for the (clamped) type modifier, then `-crit`, with the
  -- messages not suppressed (the caller never suppresses them), before the burn halving and the ModifyDamage event
  let typeModNow = hitTypeMod dx bNow target mv
      targetId = identOf bNow target
  when (typeModNow > 0) (emit (MSuperEffective targetId))
  when (typeModNow < 0) (emit (MResisted targetId))
  when crit (emit (MCrit targetId))
  let pre = modifyDamage fmt dx um typeModNow mv crit (hasAbility dx b user (dxAbGuts dx)) stabMod r weathered
  whole <- fromRelay pre <$> runEventCrit dx crit EvModifyDamage user (Just target) (Just mv) (RInt pre)
  let dmg = finalDamage fmt whole
      steady = ((2 * monLevel um) `quot` 5 + 2) * power * attack < 4294967296 && base < steadyBase && weathered < steadyFrom && pre < steadyTo && whole <= 0xFFFF
  -- modifyDamage's STAB step (1835-1841): a Stellar user's boost marks the move in use and pushes its type onto
  -- @stellarBoostedTypes@ (never cleared: pokemon.ts 504 is the constructor). The marker is set where the state is written, the
  -- hit's result is the same either way.
  -- (slice 10i: Terapagos-Stellar does not push (1839: `pokemon.species.name !== 'Terapagos-Stellar'`), so every hit of it is a boosted one)
  -- (slice 9j: the hit data's typeMod stays on the copy of the move for the readers after the damage: 'mvHitTypeMod')
  -- (slice 10i: and the hit's crit, `target.getMoveHitData(move).crit`, for Anger Point's @Hit@: 'mvHitCrit')
  let mvT = (fromMaybe mv mvMarked) {mvHitTypeMod = typeModNow, mvHitCrit = crit}
  if stellarBoosts dx um mv
    then do
      unless (monSpecies um == dxSpTerapagosstellar dx) $
        modify' (modifyMon user (\x -> x {monTypeBits = setBit (monTypeBits x) (mvType mv)}))
      steady `seq` pure (dmg, mvT {mvStellarBoosted = True}, steady)
    else steady `seq` pure (dmg, mvT, steady)

-- | Bounds under which the numbers of the formula stay whole ('hitDamageSteady'). A product is truncated to 32 bits before it is divided again ('Engine.Modifier.modify'), so that
-- a damage of many millions comes out as any number, and a later roll's can be the greater. The product of level, power and attack is compared itself. Below 'steadyBase' the product of the
-- @WeatherModifyDamage@ event, whose modifiers are less than 2, does not reach 2^32. From what comes out of it, below 'steadyFrom', no product of 'modifyDamage' reaches 2^32: 1.5 for a critical
-- hit, 2.25 for STAB at most (Adaptability's), 64 for the types at most (the modifier is clamped to 6 doublings), 2048 for the burn. What comes out of it falls with the roll, each step being
-- a multiplication and a division that keep the order. The @ModifyDamage@ event then multiplies with a modifier that the roll does not change: with less than 64 times 4096, which no chain
-- of its handlers comes near, a value below 'steadyTo' does not reach 2^32 either.
steadyBase, steadyFrom, steadyTo :: Int
steadyBase = 500000
steadyFrom = 8192
steadyTo = 16384

-- | The stat of a Pokemon a stat selector names (only the five stats the overrides can name).
statOf :: BoostStat -> Stats -> Int
statOf sel st = case sel of
  BAtk -> stAtk st
  BDef -> stDef st
  BSpa -> stSpa st
  BSpd -> stSpd st
  _ -> stSpe st

-- | The @Modify<Stat>@ event of @'Modify' + statTable[defenseStat]@ (battle-actions.ts 1767).
eventOfStat :: BoostStat -> EventId
eventOfStat sel = case sel of
  BAtk -> EvModifyAtk
  BDef -> EvModifyDef
  BSpa -> EvModifySpA
  BSpd -> EvModifySpD
  _ -> EvModifySpe

-- | The integer an event returned, or the one it started with.
fromRelay :: Int -> Relay -> Int
fromRelay dflt r = case r of
  RInt v -> v
  _ -> dflt

-- | @Math.round(n / d)@ for non-negative @n@ and positive @d@ (exact: ties round up, as in JavaScript).
roundDiv :: Int -> Int -> Int
roundDiv n d = (2 * n + d) `quot` (2 * d)
