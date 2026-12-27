{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fexpose-all-unfoldings #-}
-- Unfoldings are exposed so that "Engine.Turn" can specialise every engine function to the concrete chance monads
-- ('Engine.Chance.Sample', 'Engine.Log.Logged' 'Engine.Chance.Sample', 'Engine.Log.Logged' 'Engine.Chance.Replay'); without them each call here passes a Monad dictionary.
-- | The action queue (Showdown sim/battle-queue.ts and the sorting parts of battle.ts).
--
-- Actions carry Showdown's sort key (order, priority, speed, subOrder, effectOrder);
-- 'sortQueue' is @queue.sort()@ and 'insertChoice' is @queue.insertChoice()@.
module Engine.Queue
  ( orderOf
  , comparePriority
  , sortQueue
  , insertChoice
  , actionSpeedOf
  , moveInSlot
  , resolveAction
  , cancelAction
  ) where

import qualified Data.Vector.Strict as SV

import Engine.Chance (MonadChance (..), speedSortWith)
import Engine.Log (MonadEngine)
import Engine.Damage (hasAbility)
import Engine.Dex
import Engine.Dispatch (getActionSpeed, movePriorityEvent, runEvent)
import Engine.Event (EventId (..), Relay (..), SortKey (..), compareKey, priorityScale, speedScale)
import Engine.Monad (Eng, get, modify')
import Engine.State

-- | Showdown's @orders@ table (battle-queue.ts @resolveAction@).
orderOf :: ActionKind -> Int
orderOf k = case k of
  KTeam -> 1
  KStart -> 2
  KInstaSwitch -> 3
  KBeforeTurn -> 4
  -- slice 9f. battle-queue.ts 179: beforeTurnMove: 5
  KBeforeTurnMove -> 5
  -- slice 10x. battle-queue.ts 180: revivalblessing: 6
  KRevivalBlessing -> 6
  KRunSwitch -> 101
  KSwitch -> 103
  KTerastallize -> 106
  -- battle-queue.ts 189: priorityChargeMove: 107
  KPriorityChargeMove -> 107
  KMove -> 200
  KResidual -> 300

-- | @battle.comparePriority@ of two actions: order ascending, priority descending, speed descending (subOrder and
-- effectOrder are always 0). 'LT' means the first goes first.
comparePriority :: Action -> Action -> Ordering
comparePriority a b = compareKey (key a) (key b)
  where
    key x = SortKey (acOrder x) (acPriority x) (acSpeed x) 0 0

-- | @queue.sort()@ / @battle.speedSort(queue.list)@.
{-# INLINABLE sortQueue #-}
sortQueue :: MonadEngine m => SV.Vector Action -> m (SV.Vector Action)
sortQueue q = SV.fromList <$> speedSortWith comparePriority (SV.toList q)

-- | @battle.getActionSpeed(action)@: refresh priority (moves) and speed (anything with a Pokemon). Priority is
-- scaled by 'priorityScale' and speed by 'speedScale'.
actionSpeedOf :: MonadEngine m => Dex -> Action -> Eng m Action
actionSpeedOf dx ac = do
  b <- get
  withPriority <- case (acKind ac, acActor ac) of
    (KMove, Just a@(Actor p _)) -> case moveInSlot dx (monOf b a) (acArg ac) of
      -- the priority the action has now (battle.ts 2690-2705): the move's ModifyPriority handler reads the field as it is
      -- (slice 8e: Prankster's handler sets `move.pranksterBoosted` on the action's move whenever it runs, and nothing clears it: the flag is
      -- sticky. The handler runs exactly when the holder has the ability (not ignoring it) and the move is a Status move)
      -- (slice 9h: `action.priority = priority + action.fractionalPriority`, battle.ts 2701)
      Just mv -> (\pr -> ac {acPriority = pr * priorityScale + acFractional ac, acPranksterBoosted = acPranksterBoosted ac || (mvStatus mv && hasAbility dx b a (dxAbPrankster dx))})
        <$> movePriorityEvent dx a (Just (activeActor (other p) b)) mv
      Nothing -> pure ac {acPriority = acFractional ac}
    _ -> pure ac
  case acActor ac of
    Nothing -> pure withPriority {acSpeed = 1 * speedScale}
    Just a -> do
      s <- getActionSpeed dx a
      pure withPriority {acSpeed = s * speedScale}

-- | The move in a slot; Struggle is slot -1. Slot -2 is the lock @recharge@ ('Engine.Turn.choiceActions'): Showdown has no move of that id, so none
-- here (the `recharge` action runs as a placeholder move, 'Engine.Turn.choiceActions').
-- slice 9h: Showdown's getActionSpeed adds the action's fractionalPriority (battle.ts 2701), which 'resolveAction' sets from the FractionalPriority event.
moveInSlot :: Dex -> Mon -> Int -> Maybe MoveData
moveInSlot dx m slot
  | slot == -1 = Just (dxStruggle dx)
  | slot == unknownMove = Nothing
  -- slice 10x: -(3 + index), a move that Instruct queues for a Pokemon with no slot of it ('Engine.Turn')
  | slot <= -3 = Just (moveData dx (negate (slot + 3)))
  | slot < 0 = Nothing
  | otherwise = (\ms -> moveData dx (msMove ms)) <$> monMoves m SV.!? slot

-- | @queue.resolveAction@ for a freshly built action: fill in order, priority and speed,
-- and clear the switch flag of a switching Pokemon.
{-# INLINABLE resolveAction #-}
resolveAction :: MonadEngine m => Dex -> Action -> Eng m Action
resolveAction dx ac0 = do
  b0 <- get
  let ac1' = ac0 {acOrder = orderOf (acKind ac0)}
      -- slice 10z. battle-queue.ts 250-253: `if (typeof action.pokemon.switchFlag === 'string') action.sourceEffect = this.battle.dex.moves.get(action.pokemon.switchFlag)`,
      -- before `action.pokemon.switchFlag = false`: the move whose id the flag holds ('SwitchMove') is the switch's source effect
      ac1 = case (acKind ac1', acActor ac1') of
        (k, Just a) | k == KSwitch || k == KInstaSwitch, SwitchMove ix <- monSwitchFlag (monOf b0 a) -> ac1' {acSource = ix}
        _ -> ac1'
  case (acKind ac1, acActor ac1) of
    (k, Just a) | k == KSwitch || k == KInstaSwitch -> modify' (modifyMon a (\m -> m {monSwitchFlag = NoSwitch}))
    -- slice 10x. side.ts 976-987 (`chooseSwitch`): `pokemon.switchFlag = false` when the revive choice is made
    (KRevivalBlessing, Just a) -> modify' (modifyMon a (\m -> m {monSwitchFlag = NoSwitch}))
    _ -> pure ()
  -- battle-queue.ts 249 (@resolveAction@, for a @move@ choice and not midTurn): `action.fractionalPriority = this.battle.runEvent('FractionalPriority',
  -- action.pokemon, null, action.move, 0)`, after the Terastallization and priority-charge actions have been resolved (they are earlier in the
  -- list) and before `getActionSpeed`. The relay value is 0 (a Pokemon holds one item and Quick Draw is not on the whitelist, so no handler runs
  -- before another). Quick Claw draws here; Custap Berry eats here. The move is the base move of the slot (Struggle is -1; the lock @recharge@, -2,
  -- has none: no handler of the whitelist reads the move).
  ac <- case (acKind ac1, acActor ac1) of
    (KMove, Just a@(Actor _ _)) -> do
      b <- get
      let mv = moveInSlot dx (monOf b a) (acArg ac1)
      r <- runEvent dx EvFractionalPriority a Nothing mv (RInt 0)
      pure ac1 {acFractional = case r of RInt n -> n; _ -> 0}
    _ -> pure ac1
  actionSpeedOf dx ac

-- | @queue.insertChoice@: place a new action where it would have sorted among the existing
-- ones without re-sorting them; a tie draws the position uniformly.
{-# INLINABLE insertChoice #-}
insertChoice :: MonadEngine m => Action -> SV.Vector Action -> m (SV.Vector Action)
insertChoice new queue = do
  let list = SV.toList queue
      compared = [(i, comparePriority new cur) | (i, cur) <- zip [0 ..] list]
      firstIndex = case [i | (i, c) <- compared, c /= GT] of
        (i : _) -> Just i
        [] -> Nothing
      -- the loop stops at the first strictly-earlier element
      lastIndex = case [i | (i, c) <- compared, c == LT] of
        (i : _) -> Just i
        [] -> Nothing
  case firstIndex of
    Nothing -> pure (SV.snoc queue new)
    Just f -> do
      let l = maybe (length list) id lastIndex
      idx <- if f == l then pure f else roll f (l + 1)
      let (before, after) = splitAt idx list
      pure (SV.fromList (before ++ new : after))

-- | @queue.cancelAction(pokemon)@: drop every queued action of a Pokemon except @runSwitch@.
cancelAction :: Actor -> SV.Vector Action -> SV.Vector Action
cancelAction a = SV.filter (\ac -> acActor ac /= Just a || acKind ac == KRunSwitch)
