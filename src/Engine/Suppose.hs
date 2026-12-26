{-# LANGUAGE OverloadedStrings #-}
-- (the engine's functions are used as "Engine.Turn" specialised them; nothing here is worth copies of its own)
{-# OPTIONS_GHC -fno-specialise #-}
-- | A battle as one of its players can suppose it to be: the other side with sets that the player takes for possible, and with what the battle holds only because of the sets it is really played with
-- worked out again from the supposed ones. A client that holds a whole battle uses it to ask what a player would do who does not know the other side's sets.
--
-- 'Engine.DamageQuery.replaceSets' changes the sets and keeps everything else, which is right for a question about damage. A battle that is played on needs more, for four things would still be the real
-- sets' and not the supposed ones':
--
--   * the lock of a Choice item, and the moves that an item or a lock disables ('supposeTeam');
--   * whether the Pokemon can leave the field, which its own item can decide ('supposeTeam');
--   * at a switch request in the middle of a turn, the move that the side has chosen and not made yet ('queuedMoves', 'queueMove');
--   * the turns that a weather, a terrain or a screen has left, which the item of the Pokemon that set it decided ('setTurnsLeft'; the battle does not say which Pokemon that was, so the caller does).
--
-- What stays as it is: the exact HP, the lengths that were drawn (sleep, confusion, a binding move, Outrage), an Illusion, and a transformed Pokemon with all of its state.
module Engine.Suppose
  ( supposeTeam
  , queuedMoves
  , queuedMove
  , queueMove
  , Lasting (..)
  , setTurnsLeft
  ) where

import Control.Monad (void, when)
import Data.Bits (complement, shiftL, (.&.), (.|.))
import Data.Maybe (isJust)
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import System.Random.SplitMix (mkSMGen)

import Engine.Chance (Sample, runSample)
import Engine.Choice (hardLocked, mustStruggle)
import Engine.Damage (ignoringItem)
import Engine.DamageQuery (replaceSets)
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import qualified Engine.Monad as EM
import Engine.Monad (get, gets, modify')
import Engine.Queue (actionSpeedOf)
import Engine.Rule
import Engine.State
import Engine.Team (SetSpec (..), Team, teamSets)
import Engine.Turn ()

-- | The battle with a side's sets replaced ('replaceSets') and with what follows from a set worked out again for the side's active Pokemon:
--
--   * a Choice lock: a Pokemon whose supposed item is a Choice item, and counts now (no Magic Room, no Klutz), is locked into the move it used last since it came in, and any other is not locked. Where the battle has taken or
--     changed the item, which both players saw, the lock stays as it is, and so does the lock of a Pokemon that used a move that is none of its own last (Struggle: which move it is locked into is not to
--     be read from that), as long as its item is a Choice item;
--   * the disabled moves and, at a move request, whether it is trapped, by the events that the end of a turn runs, and its speed;
--   * the volatiles that no line of the log shows: Unburden's goes where the ability is another, the item Metronome's where the item is (neither is made where the battle has none), and Counter's, Mirror
--     Coat's and Chilly Reception's, which are there from the turn's start once the move is chosen, go;
--   * its move that is still queued: a move that is known (it is locked into it, or a Focus Punch or Beak Blast has said so) stays, any other becomes the first of 'queuedMoves', until 'queueMove' says
--     which.
--
-- The Pokemon of the side that are not on the field have no move disabled, and neither has an active one that has fainted; the move that such a one had queued never comes, and which it was is not kept.
-- Not seen in the battle, and so a limit: whether the item counted when the move was used (a Magic Room or a Klutz that has gone since), whether a Choice item was swapped for another of its kind, and
-- whether an ability other than Unburden would have been Unburden when the item went. No random draw is made that could matter: the events ask for one only to order handlers whose order changes nothing.
supposeTeam :: Dex -> Player -> Team -> Battle -> Battle
supposeTeam dx p t b0
  | not (sHasActive s0) || monTransformed m0 = b1
  | gone m0 = modifyMon a (enable . unseen) b1 {bQueue = SV.map (\ac -> if chosenBy a ac then ac {acArg = 0, acPriority = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1} else ac) (bQueue b1)}
  | otherwise = requeue (run settle b1) {bField = bField b1}
  -- (the events mark the field's states as seen, 'esHasTarget', and change nothing else there)
  where
    s0 = sideOf p b0
    a = activeActor p b0
    m0 = monOf b0 a
    asSet o = monItem (monOf b0 (Actor p o)) == sSetItems s0 U.! o
    b1 = modifySide p bench (if p == P1 then replaceSets dx (Just t) Nothing b0 else replaceSets dx Nothing (Just t) b0)
    -- (a side's own items as its sets had them, for the items that are still those)
    bench s = s { sSetItems = U.imap (\o old -> case drop o (teamSets t) of { x : _ | asSet o -> ssItem x; _ -> old }) (sSetItems s)
                , sMons = SV.map (\m -> if monActive m || not (SV.any msDisabled (monMoves m)) then m else enable m) (sMons s) }
    enable m = m {monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)}

    settle :: EM.Eng Sample ()
    settle = do
      modify' (modifyMon a unseen)
      let used = monLastMove m0
          known = SV.any ((== used) . msMove) (monMoves m0)
      when (asSet (activeOrig s0) && (used < 0 || known)) $ do
        modify' (modifyMon a (removeVolatile dx (fromEnum CChoiceLock)))
        b <- get
        let m = monOf b a
        when (choiceItem m && not (ignoringItem dx b m) && known) $ do
          added <- addVolatile dx a CChoiceLock
          when added $ modify' $ modifyMon a (\x -> x {monVolatiles = SV.map (\v@(Volatile i st) -> if i == fromEnum CChoiceLock then Volatile i st {esA = used} else v) (monVolatiles x)})
      disable
      b <- get
      when (bRequest b == ReqMove) trap
      -- (always, and not only where the set changed it: the speed that the battle holds may be from before a paralysis, and would tell the two apart)
      speed <- getActionSpeed dx a
      modify' (modifyMon a (\m -> m {monSpeed = speed}))
    choiceItem m = monItem m /= noItem && monItem m `elem` [dxItChoiceband dx, dxItChoicescarf dx, dxItChoicespecs dx]
    -- without the volatiles that no line of the log shows, as far as the set does not say that they are there
    unseen m = foldl (\x c -> if holds c x then removeVolatile dx (fromEnum c) x else x) m
      ([CCounter, CMirrorCoat, CChillyReception] ++ [CUnburden | abilityId dx (monAbility m) /= "unburden"] ++ [CMetronome | monItem m /= dxItMetronome dx])

    -- 'Engine.Turn.endTurn', battle.ts 1702-1715: every slot enabled, the DisableMove event, then the moves that disable themselves (a change there is a change here)
    disable = do
      modify' $ modifyMon a (modTurn (\tn -> tn {mtHidden = mtHidden tn .&. complement (255 .|. (reqMaybeDisabled `shiftL` 8))}) . enable)
      void (runEvent dx EvDisableMove a Nothing Nothing RNone)
      modify' $ modifyMon a $ \m ->
        let cantUse ms = mrCantUseTwice (mvRule (moveData dx (msMove ms))) && monLastMove m == msMove ms || moveOwnDisable dx m (moveData dx (msMove ms))
        in if SV.any cantUse (monMoves m) then disableSlots cantUse m else m
    -- the same, battle.ts 1742-1748 and the lock of @getMoveRequestData@
    trap = do
      modify' $ modifyMon a (\m -> modTurn (\tn -> tn {mtHidden = mtHidden tn .&. complement ((reqMaybeTrapped .|. reqTrapHidden) `shiftL` 8)}) m {monTrapped = False})
      void (runEvent dx EvTrapPokemon a Nothing Nothing RNone)
      void (runEvent dx EvMaybeTrapPokemon a Nothing Nothing RNone)
      locked <- getLockedMove dx a
      when (isJust locked) (modify' (modifyMon a (setTrapState True (.&. complement (reqMaybeDisabled .|. reqMaybeTrapped .|. reqTrapHidden)))))

    requeue b = case SV.find (chosenBy a) (bQueue b0) of
      Nothing -> b
      Just ac
        | knownMove m0 ac -> setSlot b (if acArg ac < 0 then acArg ac else slotOf (monOf b a) (msMove (monMoves m0 SV.! acArg ac)))
        | slot : _ <- candidates dx p b -> queueMove dx p slot b
        | otherwise -> b
    -- (a move that the supposed set does not have is named by its id, as a move that is in no slot: 'Engine.Turn.choiceActions')
    slotOf m mv = maybe (negate (3 + mv)) id (SV.findIndex ((== mv) . msMove) (monMoves m))
    setSlot b slot = b {bQueue = SV.map (\ac -> if chosenBy a ac then ac {acArg = slot} else ac) (bQueue b)}

-- | Whether a Pokemon has fainted.
gone :: Mon -> Bool
gone m = monFainted m || monHp m <= 0

-- | Whether an action is the move that a Pokemon has chosen.
chosenBy :: Actor -> Action -> Bool
chosenBy a ac = acKind ac == KMove && acActor ac == Just a

-- | Whether a volatile is there.
holds :: CondId -> Mon -> Bool
holds c m = SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)

-- | Whether the other player knows the move that the Pokemon has chosen for this turn, the queued action, before it is made: it had no other (a lock that has gone since is still seen in an action that
-- names no slot, 'Engine.Turn.choiceActions'), or the move has said so at the turn's start.
knownMove :: Mon -> Action -> Bool
knownMove m ac = acArg ac < -1 || hardLocked m || holds CFocusPunch m || holds CBeakBlast m

-- | The moves that a side's active Pokemon may have chosen when it has not made its move of the turn yet, at a switch request that the other side is asked in the middle of the turn (a pivot's): the
-- 0-based slots, or @[-1]@ for a Pokemon that must Struggle. They are its usable moves, without those that would have come before the move the other side has just made (by priority alone), and without the
-- moves that prepare themselves at the turn's start (Counter, Mirror Coat) or that the log would have told of before the other side's move (Focus Punch, Beak Blast), unless nothing else is left.
-- @[]@ where no such move waits, where it is known which ('supposeTeam'), and for a Pokemon that has fainted.
queuedMoves :: Dex -> Player -> Battle -> [Int]
queuedMoves dx p b = case SV.find (chosenBy (activeActor p b)) (bQueue b) of
  Just ac | sHasActive (sideOf p b) && not (gone (activeMon p b)) && not (knownMove (activeMon p b) ac) -> candidates dx p b
  _ -> []

candidates :: Dex -> Player -> Battle -> [Int]
candidates dx p b
  | mustStruggle b p = [-1]
  | otherwise = foldr narrow usable [slower, unprepared, silent]
  where
    a = activeActor p b
    them = activeActor (other p) b
    moves = monMoves (activeMon p b)
    usable = [i | (i, ms) <- zip [0 ..] (SV.toList moves), msPP ms > 0, not (msDisabled ms)]
    narrow keep xs = case filter keep xs of { [] -> xs; ys -> ys }
    move i = moveData dx (msMove (moves SV.! i))
    unprepared i = holdsNo (moveSpec (move i) POwn EvBeforeTurnCallback)
    -- (Chilly Reception says nothing until it is used)
    silent i = theirs < 0 || holdsNo (moveSpec (move i) POwn EvPriorityChargeCallback) || mvId (move i) == "chillyreception"
    holdsNo = maybe True (const False)
    priority from to mv = fst (fst (runSample (mkSMGen 0) (EM.runEng (movePriorityEvent dx from (Just to) mv) b)))
    theirs = monLastMove (activeMon (other p) b)
    slower i = theirs < 0 || priority a them (move i) <= priority them a (moveData dx theirs)

-- | The slot of the move that a side's active Pokemon has chosen and not made yet (-1 for Struggle; below that a move that is in no slot, or the turn after a Hyper Beam), if there is one.
queuedMove :: Player -> Battle -> Maybe Int
queuedMove p b = acArg <$> SV.find (chosenBy (activeActor p b)) (bQueue b)

-- | The battle with the move that a side's active Pokemon has chosen and not made yet replaced by the move in a slot (one of 'queuedMoves'), with the priority and the speed it has now.
queueMove :: Dex -> Player -> Int -> Battle -> Battle
queueMove dx p slot b = case SV.findIndex (chosenBy a) (bQueue b) of
  Nothing -> b
  Just i -> run (do
    ac <- actionSpeedOf dx (bQueue b SV.! i) {acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1}
    modify' (\x -> x {bQueue = bQueue x SV.// [(i, ac)]})) b
  where
    a = activeActor p b

-- | An effect that lasts for some turns: the weather, the terrain, or a condition of a side (by its id in the snapshot, "Engine.Snapshot").
data Lasting = LastingWeather | LastingTerrain | LastingSide !Player !Int
  deriving (Eq, Show)

-- | The battle with the turns that some effects have left (the durations of the snapshot) set; an effect that is not there, or that has no end, is left alone.
setTurnsLeft :: [(Lasting, Int)] -> Battle -> Battle
setTurnsLeft xs b0 = foldl (\b (e, n) -> set (max 1 n) e b) b0 xs
  where
    lasts n st = if esDuration st > 0 then st {esDuration = n} else st
    set n e b = case e of
      LastingWeather -> b {bField = (bField b) {fWeatherState = lasts n (fWeatherState (bField b))}}
      LastingTerrain -> b {bField = (bField b) {fTerrainState = lasts n (fTerrainState (bField b))}}
      LastingSide p i -> modifySide p (\s -> s {sConds = SV.map (\x@(CondEntry j st) -> if j == i then CondEntry j (lasts n st) else x) (sConds s)}) b

-- | Run an engine action. Its draws, if any, are those of a fixed generator.
run :: EM.Eng Sample () -> Battle -> Battle
run act b = snd (fst (runSample (mkSMGen 0) (EM.runEng act b)))
