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
--   * whether the Pokemon can leave the field, which its own item can decide, and what its ability and its moves do to the other side at a move request: whether that one can leave, and the moves that Imprison
--     disables ('supposeTeam');
--   * at a switch request in the middle of a turn, the move that the side has chosen and not made yet, with what a move like Counter or Focus Punch has prepared ('queuedMoves', 'queueMove');
--   * the turns that a weather, a terrain or a screen has left, which the item of the Pokemon that set it decided ('setTurnsLeft'; the battle does not say which Pokemon that was, so the caller does).
--
-- What stays as it is: the exact HP, the lengths that were drawn (sleep, confusion, a binding move, Outrage), an Illusion, a transformed Pokemon with all of its state but the move it has chosen, a stat of the
-- active Pokemon that a move has changed (Speed Swap, Guard Split), a Substitute that was passed on (a battle built from a description does not say so: there it is taken for the Pokemon's own unless it has more than a quarter of its HP), and a switch that the side has chosen and not made yet (the other side's switch came first, and an Eject Pack asks it for another).
--
-- What a battle does not say is taken from what it says now. An ability or an item that the side did not have has seen nothing of the turns before: it is as one that has just come in (Truant, Cud Chew, the item
-- Metronome but for the last move), or as a battle built from a description takes it to be ("Engine.World": Slow Start by the turns in play, Supreme Overlord by the fainted). Whether an item counted when a move was used is what it
-- does now.
--
-- That the sets agree with what the players have seen is for the caller to see to. No event of a switch-in is run: a supposed Drought brings no sun, and Unburden is not made where the item has gone already.
module Engine.Suppose
  ( supposeTeam
  , queuedMoves
  , queuedMove
  , queueMove
  , Lasting (..)
  , setTurnsLeft
  ) where

import Control.Monad (forM_, unless, void, when)
import Data.Bits (complement, setBit, shiftL, testBit, (.&.), (.|.))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import System.Random.SplitMix (mkSMGen)

import Engine.Chance (Sample, runSample)
import Engine.Choice (Request (..), RequestKind (..), hardLocked, request)
import Engine.Damage (hasItemNamed, ignoringItem)
import Engine.DamageQuery (beingReplaced, damageBatchFits, replaceSets)
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import Engine.Heard (refreshMonHeard)
import qualified Engine.Monad as EM
import Engine.Monad (get, gets, modify')
import Engine.Queue (actionSpeedOf, orderOf)
import Engine.Rule
import Engine.State
import Engine.Team (SetSpec (..), Team, spreadStats, teamSets)
import Engine.Turn (moveTypeInUse)
import Engine.World (startedAbility)

-- | The battle with a side's sets replaced (set @i@ is that of the side's Pokemon @i@, as in 'Engine.DamageQuery.damageBatch') and with what follows from a set worked out again for the side's active Pokemon.
-- 'Nothing' for a team of another size than the side.
--
--   * a Choice lock: a Pokemon whose supposed item is a Choice item, and counts now (no Magic Room, no Klutz), is locked into the move it used last since it came in, and any other is not locked. Where the battle has taken or
--     changed the item, which both players saw, the lock stays as it is, and so does the lock of a Pokemon that used a move that is none of its own last (Struggle: which move it is locked into is not to
--     be read from that) or that is locked into another (one that Dancer made it copy), as long as its item is a Choice item;
--   * the disabled moves and, at a move request, whether it is trapped, by the events that the end of a turn runs, and the speed of both sides' active Pokemon;
--   * at a move request the same two of the other side's active Pokemon, which the supposed ability (Magnet Pull) and moves (Imprison) can decide. What a rejected choice has told that side of them stays in its
--     request as far as it is still so; what one has told the supposed side goes, for the other player does not know of it. At a switch request the traps of both and the moves that the last request did not tell
--     that side of go, as those of the Pokemon that are not on the field do: they are worked out again before the next move request;
--   * the state that a new ability starts with, and the item Metronome's volatile for a new Metronome;
--   * what was measured by its maximum HP: the HP of a Substitute that it has made, the damage it has taken this turn, and, for every Pokemon of the side, the HP that a Wish of its will give;
--   * the damage of its binding move, which a Binding Band raises, the type of the move it used last, which a Pixilate changes, and the slot that Mimic has filled, which stays filled (in the place of the set's
--     Mimic, or of the copied move where the set names that);
--   * the volatiles that no line of the log shows: Unburden's and Truant's go where the ability is another, the item Metronome's where the item is, and Counter's, Mirror
--     Coat's and Chilly Reception's, which are there from the turn's start once the move is chosen, go;
--   * its move that is still queued: a move that is known (it is locked into it, or a Focus Punch or Beak Blast has said so) stays, any other becomes the first of 'queuedMoves', until 'queueMove' says
--     which. A Terastallization that was chosen with the move and has not come yet goes.
--
-- The Pokemon of the side that are not on the field have no move disabled, and neither has an active one that has fainted; the move that such a one had queued never comes, and which it was is not kept.
-- Whether a Choice item was swapped for another of its kind is not seen in the battle either. No random draw is made that could matter: the events ask for one only to order handlers whose order changes nothing.
supposeTeam :: Dex -> Player -> Team -> Battle -> Maybe Battle
supposeTeam dx p t b0
  | not (damageBatchFits b0 (if p == P1 then Just t else Nothing) (if p == P2 then Just t else Nothing)) = Nothing
  | not (sHasActive s0) = Just b1
  | gone m0 = Just (forget (modifyMon a (enable . unseen) b2))
  | monTransformed m0 = Just (requeue (modifyMon a (without dx [CCounter, CMirrorCoat, CChillyReception]) b2))
  | otherwise = Just (requeue (run settle (modifyMon a (\m -> mimicked (measured m {monStats = changed (monStats m)})) b2)))
  where
    s0 = sideOf p b0
    a = activeActor p b0
    m0 = monOf b0 a
    them = activeActor (other p) b0
    asSet o = let m = monOf b0 (Actor p o) in monItem m == sSetItems s0 U.! o && not (monTransformed m)
    b1 = (if sHasActive s0 then modifyMon a (if bRequest b0 == ReqMove then request (const 0) else free) else id)
      . (if bRequest b0 /= ReqMove && sHasActive (sideOf (other p) b0) then modifyMon them (free . shown) else id) $
      (modifySide (other p) benched $ modifySide p (benched . bench) (if p == P1 then replaceSets dx (Just t) Nothing b0 else replaceSets dx Nothing (Just t) b0))
    b2 = b1 {bQueue = SV.filter (\ac -> not (readies a ac || acKind ac == KTerastallize && acActor ac == Just a)) (bQueue b1)}
    -- (what rejected choices have changed in a request, 'reqUpdateBits')
    request f m = let r = reqOf m .&. reqUpdateBits in if f r == r then m else modTurn (modReq (\x -> x .&. complement reqUpdateBits .|. f r)) m
    -- (a side's own items as its sets had them, for the items that are still those)
    -- (and its own moves, which the Endless Battle Clause reads)
    bench s = s { sSetItems = U.imap (\o old -> case drop o (teamSets t) of { x : _ | asSet o -> ssItem x; _ -> old }) (sSetItems s)
                , sSetSpreads = SV.imap (\o sp -> case drop o (teamSets t) of { x : _ | not (monTransformed (monOf b0 (Actor p o))) -> sp {spMoves = U.fromList (ssMoves x)}; _ -> sp }) (sSetSpreads s)
                , sSlotConds = SV.map (wish (sMons s)) (sSlotConds s)
                }
    -- (a Pokemon that has left the field keeps the flags of the moves that were disabled there and of the trap that held it, the other side's those of an Imprison and of a Magnet Pull)
    benched s = s {sMons = SV.map (\m -> if monActive m then m else free (if SV.any msDisabled (monMoves m) then enable m else m)) (sMons s)}
    -- (no trap, and nothing of what the last request hid, all worked out again before the next move request)
    free m = if monTrapped m || r /= mtHidden (monTurn m) then modTurn (\tn -> tn {mtHidden = r}) m {monTrapped = False} else m
      where r = mtHidden (monTurn m) .&. (reqTypeUnknown `shiftL` 8)
    shown m = if monHiddenDisabled m == 0 then m else m {monMoves = SV.imap (\i ms -> if testBit (monHiddenDisabled m) i then ms {msDisabled = False} else ms) (monMoves m)}
    -- (half the wisher's maximum HP, with the wisher above it: 'Engine.Dispatch', wish.condition.onStart)
    wish new c@(CondEntry i st)
      | fmap cnId (dxFieldConds dx V.!? i) == Just "wish", (o, hp) <- esA st `divMod` 1024, o >= 0, o < SV.length new, hp == half (sMons s0) o = CondEntry i st {esA = 1024 * o + half new o}
      | otherwise = c
    half ms o = max 1 (monMaxHp (ms SV.! o) `quot` 2)
    -- (what is measured in HP, in the measure of the supposed maximum)
    measured m
      | monMaxHp m == monMaxHp m0 = m
      | otherwise =
          let hp n = if n <= 0 then n else max 1 (n * monMaxHp m `quot` max 1 (monMaxHp m0))
              -- (as 'replaceSets' does for the HP: rounded up, and below full where it was)
              left n | n <= 0 = n
                     | n >= monMaxHp m0 = monMaxHp m
                     | otherwise = max 1 (min (monMaxHp m - 1) ((n * monMaxHp m + monMaxHp m0 - 1) `quot` max 1 (monMaxHp m0)))
              -- (one that no hit has touched has a quarter of the maximum, rounded down)
              substitute n = if n == monMaxHp m0 `quot` 4 then monMaxHp m `quot` 4 else hp n
          in modTurn (\tn -> tn {mtAttackedBy = SV.map (\at -> at {atDamage = hp (atDamage at), atHp = left (atHp at)}) (mtAttackedBy tn), mtHurtThisTurn = left (mtHurtThisTurn tn)})
               (volatile CSubstitute (\st -> if esOrder st == 0 || esA st > monMaxHp m0 `quot` 4 then st else st {esA = substitute (esA st)}) m)
    -- (the slots that Mimic has filled, which 'replaceSets' empties with a new list of moves: 'Engine.State.baseMoveSlotsOf')
    mimicked m
      | mtMimicMask (monTurn m) /= 0 = m
      | otherwise = foldl fill m [(saved, now) | (i, (saved, now)) <- zip [0 ..] (zip (SV.toList (mtBaseMoves (monTurn m0))) (SV.toList (monMoves m0))), testBit (mtMimicMask (monTurn m0)) i]
    fill m (saved, now) = case [i | mv <- [msMove saved, msMove now], Just i <- [SV.findIndex ((== mv) . msMove) (monMoves m)]] of
      i : _ -> modTurn (\tn -> tn {mtBaseMoves = (if SV.null (mtBaseMoves tn) then monMoves m else mtBaseMoves tn) SV.// [(i, saved)], mtMimicMask = setBit (mtMimicMask tn) i}) m {monMoves = monMoves m SV.// [(i, now)]}
      [] -> m
    -- (a value that the battle holds and that the real sets still give becomes that of the supposed ones; another has been made otherwise, and stays)
    again held f b = if held == f b0 then f b else held
    band b = if hasItemNamed dx b (dxItBindingband dx) (monOf b a) then 6 else 8
    usedType b = reading b (moveTypeInUse dx a them (moveData dx (monLastMoveUsed m0)))
    -- (a stat that is not the one that the real set gives has been changed)
    changed new =
      let given = (if holds CPowerTrick m0 then \s -> s {stAtk = stDef s, stDef = stAtk s} else id) (snd (spreadStats (bFormat b0) dx (setSpreadOf b0 a) (speciesData dx (monSpecies m0))))
          stat f = f (if f (monStats m0) /= f given then monStats m0 else new)
      in Stats {stAtk = stat stAtk, stDef = stat stDef, stSpa = stat stSpa, stSpd = stat stSpd, stSpe = stat stSpe}

    settle :: EM.Eng Sample ()
    settle = do
      -- (at a request in the middle of a turn the residual phase, which counts Slow Start, is still queued)
      modify' (\b -> modifyMon a (\m -> if monAbility m == monAbility m0 then m else startedAbility dx (bRequest b == ReqSwitch && not (SV.any ((== KResidual) . acKind) (bQueue b))) (sTotalFainted (sideOf p b)) m) b)
      modify' (modifyMon a unseen)
      new <- gets (`monOf` a)
      whole <- get
      -- (an item that is ignored as its holder comes in is not started: 'Engine.Dispatch.singleEvent', battle.ts 614, exempts Start, and this is a SwitchIn. The move that the volatile keeps is the one that
      -- was made, not a Sleep Talk that called it: NMetronomeTryMove)
      let moved = monLastMoveUsed m0
      when (monItem new == dxItMetronome dx) $
        if ignoringItem dx whole new
          then modify' (modifyMon a (without dx [CMetronome]))
          else unless (holds CMetronome new) $ do
            added <- addVolatile dx a CMetronome
            when added $ modify' $ modifyMon a (volatile CMetronome (\st -> st {esB = if moved == dxMvStruggle dx then -2 else moved}))
      -- (first in the list, where the switch-in puts it, for one that was there and for a new one)
      modify' (modifyMon a (\m -> m {monVolatiles = let (xs, ys) = SV.partition (\(Volatile i _) -> i == fromEnum CMetronome) (monVolatiles m) in xs <> ys}))
      when (sHasActive (sideOf (other p) b0)) $ do
        when (monLastMoveUsed m0 >= 0) $ modify' (modifyMon a (\m -> m {monLastMoveUsedType = again (monLastMoveUsedType m0) usedType whole}))
        modify' (modifyMon them (volatile CPartiallyTrapped (\st -> if esA st == actorCode a then st {esB = esB st - esB st .&. 15 + again (esB st .&. 15) band whole} else st)))
      let used = monLastMove m0
          known = SV.any ((== used) . msMove) (monMoves m0)
          copied = or [esA st /= used | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock]
      when (asSet (activeOrig s0) && (used < 0 || known) && not copied) $ do
        modify' (modifyMon a (removeVolatile dx (fromEnum CChoiceLock)))
        b <- get
        let m = monOf b a
        when (choiceItem m && not (ignoringItem dx b m) && known) $ do
          added <- addVolatile dx a CChoiceLock
          when added $ modify' $ modifyMon a (volatile CChoiceLock (\st -> st {esA = used}))
      disable a
      b <- get
      when (bRequest b == ReqMove) $ do
        trap a
        when (sHasActive (sideOf (other p) b)) $ do
          disable them
          trap them
          modify' (modifyMon them (\m -> request (stillSo m) m))
      -- (always, and not only where the set changed it: the speed that the battle holds may be from before a paralysis, and would tell the two apart)
      forM_ (a : [them | sHasActive (sideOf (other p) b0)]) $ \x -> do
        speed <- getActionSpeed dx x
        modify' (modifyMon x (\m -> m {monSpeed = speed}))
    -- the changes of a request that its Pokemon's state still bears out: trapped, a disabled slot, no "maybe locked" (the mark that there was a change goes with the last of them)
    stillSo m r =
      let slots = sum [reqSlotDisabled i | (i, ms) <- zip [0 ..] (SV.toList (monMoves m)), msDisabled ms]
          kept = r .&. ((if monTrapped m then reqTrappedNow else 0) .|. (if monMaybeDisabled m then reqLockedGone .|. slots else 0))
      in if kept == 0 then 0 else kept .|. (r .&. reqUpdated)
    choiceItem m = monItem m /= noItem && monItem m `elem` [dxItChoiceband dx, dxItChoicescarf dx, dxItChoicespecs dx]
    -- without the volatiles that no line of the log shows, as far as the set does not say that they are there
    unseen m = without dx ([CCounter, CMirrorCoat, CChillyReception] ++ [c | (c, ab) <- [(CUnburden, "unburden"), (CTruant, "truant")], abilityId dx (monAbility m) /= ab] ++ [CMetronome | monItem m /= dxItMetronome dx]) m

    disable = disableMoves dx
    -- the same, battle.ts 1742-1748 and the lock of @getMoveRequestData@
    trap x = do
      modify' $ modifyMon x (\m -> modTurn (\tn -> tn {mtHidden = mtHidden tn .&. complement ((reqMaybeTrapped .|. reqTrapHidden) `shiftL` 8)}) m {monTrapped = False})
      void (runEvent dx EvTrapPokemon x Nothing Nothing RNone)
      void (runEvent dx EvMaybeTrapPokemon x Nothing Nothing RNone)
      locked <- getLockedMove dx x
      when (isJust locked) (modify' (modifyMon x (setTrapState True (.&. complement (reqMaybeDisabled .|. reqMaybeTrapped .|. reqTrapHidden)))))

    -- (the move of a Pokemon that is leaving never comes, nor one of a battle that is over)
    forget b = b {bQueue = SV.map (\ac -> if chosenBy a ac then ac {acArg = 0, acPriority = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1} else ac) (bQueue b)}
    requeue b = case SV.find (chosenBy a) (bQueue b0) of
      Nothing -> b
      Just ac
        | not (awaits p b0) -> forget b
        | knownMove m0 ac -> setSlot b (known b ac)
        | slot : _ <- candidates dx p b -> queueMove dx p slot b
        | otherwise -> b
    known b ac
      | acArg ac >= 0 = slotOf (monOf b a) (msMove (monMoves m0 SV.! acArg ac))
      -- (a move that was in no slot of the real set may be in one of the supposed)
      | acArg ac < -2 = slotOf (monOf b a) (negate (acArg ac) - 3)
      | acArg ac == -1 = -1
      -- (which it is, for a battle that was built from a description: what the Pokemon says that it prepares, or is locked into. The turn after a Hyper Beam is no move of the dex)
      | otherwise = case [ix | (c, name) <- [(CFocusPunch, "focuspunch"), (CBeakBlast, "beakblast")], holds c m0, Just ix <- [M.lookup name (dxMoveIx dx)]] ++ [ix | Just lk <- [reading b0 (getLockedMove dx a)], Just ix <- [M.lookup lk (dxMoveIx dx)]] of
          ix : _ -> slotOf (monOf b a) ix
          [] -> -2
    -- (a move that the supposed set does not have is named by its id, as a move that is in no slot: 'Engine.Turn.choiceActions')
    slotOf m mv = maybe (negate (3 + mv)) id (SV.findIndex ((== mv) . msMove) (monMoves m))
    setSlot b slot = b {bQueue = SV.map (\ac -> if chosenBy a ac then ac {acArg = slot} else ac) (bQueue b)}

-- | Whether a Pokemon has fainted.
gone :: Mon -> Bool
gone m = monFainted m || monHp m <= 0

-- | Whether an action is the move that a Pokemon has chosen.
chosenBy :: Actor -> Action -> Bool
chosenBy a ac = acKind ac == KMove && acActor ac == Just a

-- | The disabled moves of a Pokemon as the end of a turn works them out ('Engine.Turn.endTurn', battle.ts 1702-1715): every slot enabled, the DisableMove event, then the moves that disable themselves (a change
-- there is a change here).
disableMoves :: Dex -> Actor -> EM.Eng Sample ()
disableMoves dx x = do
  modify' $ modifyMon x (modTurn (\tn -> tn {mtHidden = mtHidden tn .&. complement (255 .|. (reqMaybeDisabled `shiftL` 8))}) . enable)
  void (runEvent dx EvDisableMove x Nothing Nothing RNone)
  modify' $ modifyMon x $ \m ->
    let cantUse ms = mrCantUseTwice (mvRule (moveData dx (msMove ms))) && monLastMove m == msMove ms || moveOwnDisable dx m (moveData dx (msMove ms))
    in if SV.any cantUse (monMoves m) then disableSlots cantUse m else m

enable :: Mon -> Mon
enable m = m {monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)}

-- | Whether an action prepares the move that a Pokemon has chosen (Focus Punch's and Chilly Reception's charge, Counter's before the turn).
readies :: Actor -> Action -> Bool
readies a ac = acKind ac `elem` [KPriorityChargeMove, KBeforeTurnMove] && acActor ac == Just a

-- | A Pokemon without some volatiles.
without :: Dex -> [CondId] -> Mon -> Mon
without dx cs m0 = foldl (\m c -> if holds c m then removeVolatile dx (fromEnum c) m else m) m0 cs

-- | A Pokemon with a volatile's state changed, if it has the volatile.
volatile :: CondId -> (EffectState -> EffectState) -> Mon -> Mon
volatile c f m = m {monVolatiles = SV.map (\v@(Volatile i st) -> if i == fromEnum c then Volatile i (f st) else v) (monVolatiles m)}

-- | Whether a volatile is there.
holds :: CondId -> Mon -> Bool
holds c m = SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles m)

-- | Whether the other player knows the move that the Pokemon has chosen for this turn, the queued action, before it is made: it had no other (a lock that has gone since is still seen in an action that
-- names no slot, 'Engine.Turn.choiceActions'), or the move has said so at the turn's start. (-2 is the turn after a Hyper Beam, and also what a battle built from a description has for a move that it does not know.)
knownMove :: Mon -> Action -> Bool
knownMove m ac = acArg ac < -2 || acArg ac == -2 && holds CMustRecharge m || hardLocked m || holds CFocusPunch m || holds CBeakBlast m

-- | The moves that a side's active Pokemon may have chosen when it has not made its move of the turn yet, at a switch request that the other side is asked in the middle of the turn (a pivot's): the
-- 0-based slots, or @[-1]@ for a Pokemon that must Struggle. They are its usable moves, without those that would have come before the move the other side has just made (by priority alone), and without those
-- that the log would have told of before that move (Focus Punch, Beak Blast), unless nothing else is left.
-- @[]@ where no such move waits, where it is known which ('supposeTeam'), and for a Pokemon that has fainted or is itself asked to leave (its Eject Button), whose move never comes.
queuedMoves :: Dex -> Player -> Battle -> [Int]
queuedMoves dx p b = case SV.find (chosenBy (activeActor p b)) (bQueue b) of
  Just ac | awaits p b && not (knownMove (activeMon p b) ac) -> candidates dx p b
  _ -> []

-- | Whether a side's active Pokemon may still make a move of this turn: the battle asks for a switch, and not that it leaves itself.
awaits :: Player -> Battle -> Bool
awaits p b = case request b of
  Awaiting SwitchRequest _ _ -> sHasActive (sideOf p b) && not (beingReplaced (activeMon p b))
  _ -> False

candidates :: Dex -> Player -> Battle -> [Int]
candidates dx p b
  | null usable = [-1]
  | otherwise = foldr narrow usable [slower, silent]
  where
    a = activeActor p b
    them = activeActor (other p) b
    moves = monMoves (activeMon p b)
    usable = [i | (i, ms) <- zip [0 ..] (SV.toList moves), msPP ms > 0, any (\x -> not (msDisabled (monMoves (monOf x a) SV.! i))) asked]
    -- (the moves that could be chosen: not disabled by what the hit has brought, a Throat Chop's silence, whose two turns have not begun to run; with the berry that a Stuff Cheeks needs and the Pokemon has
    -- eaten since, and without the Belch that this one allows, if it was the first. Whether an item that may have been taken by the hit was there is not known, nor, in a battle built from a description,
    -- whether it was used this turn)
    asked | monItem m /= noItem = [if null brought then b else as id]
          | mtUsedItemThisTurn (monTurn m) = as (holding False (mtLastItem (monTurn m))) : [as (holding True (mtLastItem (monTurn m))) | another]
          | any (\h -> atHp h < 0 || mvId (moveData dx (atMove h)) `elem` ["knockoff", "thief", "covet", "bugbite", "pluck", "incinerate"]) hits = [as id, as (holding False (itemOf p))]
          | otherwise = [if null brought then b else as id]
    holding ate it x = (if isBerryItem dx it then modTurn (\t -> t {mtAteBerry = ate}) else id) x {monItem = it}
    -- (it may have eaten one before)
    another = mtLastItem (monTurn m) /= itemOf p || abilityId dx (monAbility m) `elem` ["harvest", "cudchew"] || SV.any ((== "recycle") . mvId . moveData dx . msMove) moves
    itemOf q = let s = sideOf q b in sSetItems s U.! activeOrig s
    as f = run (disableMoves dx a) (modifyMon a (refreshMonHeard dx . f . without dx brought) b)
    brought = [c | c <- [CThroatChop, CHealBlock], not (null hits), or [esDuration st == 2 | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum c]]
    narrow keep xs = case filter keep xs of { [] -> xs; ys -> ys }
    move i = moveData dx (msMove (moves SV.! i))
    -- (Chilly Reception says nothing until it is used, and Counter and Mirror Coat never do)
    silent i = not (underway p b) || not (charges (move i)) || isChilly (move i)
    priority x from to mv = reading x (movePriorityEvent dx from (Just to) mv)
    -- (the move of the turn: the last one of the Pokemon that it makes leave, which a battle built from a description may name only as what does that, or, where that Pokemon has left and the one that came in
    -- has made none, a pivot that brought in an Eject Pack on Sticky Web, the last one that worked)
    active' = activeMon (other p) b
    made = case monSwitchFlag active' of
      _ | monLastMove active' >= 0 -> monLastMove active'
      SwitchMove ix -> ix
      SwitchRevive -> M.findWithDefault (-1) "revivalblessing" (dxMoveIx dx)
      _ -> -1
    left = made < 0
    -- (which a battle built from a description names only as what has hit)
    theirs | not left = made
           | bLastSuccessfulMoveThisTurn b >= 0 || null (takenNow m) = bLastSuccessfulMoveThisTurn b
           | otherwise = atMove (last (takenNow m))
    slower i = theirs < 0 || or [priority y a them (move i) <= priority y them a mv | x <- ordered, (y, mvs) <- first x, mv <- mvs]
    -- the battle as the moves were ordered, for a Pokemon that may have made the first one, and that move. One that has left had its own ability there (Prankster, or a Neutralizing Gas for both), and the
    -- battle keeps of a move that another one called the called one, which came with the priority of its caller
    first x | left = [(modifyMon them (\v -> refreshMonHeard dx (startedAbility dx False (sTotalFainted (sideOf (other p) x)) v {monAbility = monAbility u, monAbilityState = noEffectState})) x, moveData dx theirs : calls u) | u <- leavers]
            | otherwise = [(x, [moveData dx theirs])]
    calls u = [mv | ms <- SV.toList (monMoves u), let mv = moveData dx (msMove ms), mrCallsMove (mvRule mv)]
    -- (the one that hit the Pokemon that waits, or else any that has such a move, the one that is there now too: it may have left and come back)
    leavers = case [monOf b (atSource at) | at <- hits] of
      [] -> [u | u <- SV.toList (sMons (sideOf (other p) b)), not (gone u), SV.any ((== theirs) . msMove) (monMoves u) || not (null (calls u))]
      us -> [last us]
    -- (the moves were ordered before the other side's was made. Its hit has taken HP, and it may have cost its user some, which Gale Wings asks about; and Grassy Glide may have its priority only since: a terrain at
    -- its full length may have come with that move, by a Seed Sower that it hit, or with the Pokemon that a pivot brought in, and the Pokemon may have come to the ground by it)
    ordered = [y | x0 <- before, x <- x0 : [x0 {bField = (bField b) {fTerrain = noCond, fTerrainState = noEffectState}} | esDuration (fTerrainState (bField b)) `elem` [5, 8] && sown || grounded], y <- [x, modifyMon them (\u -> u {monHp = monMaxHp u}) x]]
    -- (in a battle built from a description, the HP after the damage and the damage, unless what the Pokemon has eaten since has given some back)
    before = case hits of
      [] -> [b]
      at : _ | atHp at >= 0 -> [had (atHp at)]
             | otherwise -> had (min (monMaxHp m) (monHp m + sum (map atDamage hits))) : [b | monItem m == noItem]
    had n = modifyMon a (\x -> x {monHp = n}) b
    sown = not (null hits) && abilityId dx (monAbility m) == "seedsower" || left && SV.any ((== "grassysurge") . abilityId dx . monAbility) (sMons (sideOf (other p) b))
    hits = hitsNow m
    -- (a balloon bursts behind a Substitute too, which leaves no record of the hit)
    grounded = not (null hits) && holds CSmackDown m
      || (not (null hits) || theirs >= 0 && not (mvStatus (moveData dx theirs))) && monItem m == noItem && itemId dx (sSetItems (sideOf p b) U.! activeOrig (sideOf p b)) == "airballoon"
    m = activeMon p b

-- | Whether a move has a charge that comes before every move of the turn (Focus Punch, Beak Blast, Chilly Reception).
charges :: MoveData -> Bool
charges mv = isJust (moveSpec mv POwn EvPriorityChargeCallback)

isChilly :: MoveData -> Bool
isChilly mv = mvId mv == "chillyreception"

-- | At a switch request in the middle of a turn, for the side whose move waits: whether the turn has come to the moves. It has not where the other side's switch asked for another one (an Eject Pack on Sticky Web).
underway :: Player -> Battle -> Bool
underway p b = bLastSuccessfulMoveThisTurn b >= 0 || not (null (takenNow (activeMon p b))) || monLastMove m >= 0 || case monSwitchFlag m of { SwitchMove _ -> True; SwitchRevive -> True; _ -> False }
  where m = activeMon (other p) b

-- | The moves that a Pokemon has taken this turn, and those of them that hurt it: only those are always recorded (a status move is for a Pokemon that has some moves, 'Engine.Turn.gotAttackedNoDamage').
takenNow, hitsNow :: Mon -> [Attacker]
takenNow m = [at | at <- SV.toList (monAttackedBy m), atThisTurn at]
hitsNow = filter atNumeric . takenNow

-- | The slot of the move that a side's active Pokemon has chosen and not made yet (-1 for Struggle; below that a move that is in no slot, or the turn after a Hyper Beam), if there is one: none of a Pokemon that
-- has fainted or is itself asked to leave, whose move never comes.
queuedMove :: Player -> Battle -> Maybe Int
queuedMove p b = if not (awaits p b) then Nothing else acArg <$> SV.find (chosenBy (activeActor p b)) (bQueue b)

-- | The battle with the move that a side's active Pokemon has chosen and not made yet replaced by the move in a slot (one of 'queuedMoves'), with the priority (and Prankster's mark) and the speed it has now, and with what the move
-- has prepared by now, or prepares later in the turn, in place of what the other one has: Counter and Mirror Coat remember the hit that the Pokemon has taken this turn, and a charge is queued until the turn
-- comes to the moves. (A Focus Punch or Beak Blast that the log has ruled out is made without its charge: the hit that the Pokemon has taken does not stop it.) The battle as it is for a slot that is none of
-- 'queuedMoves'.
queueMove :: Dex -> Player -> Int -> Battle -> Battle
queueMove dx p slot b0
  | slot `notElem` queuedMoves dx p b0 = b0
  | otherwise = run (do
      queue <- mapM (\ac -> if chosenBy a ac then actionSpeedOf dx ac {acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1} else pure ac) (bQueue b1)
      modify' (\b -> b {bQueue = queue})
      forM_ (if slot < 0 then Nothing else monMoves (monOf b1 a) SV.!? slot) (ready . moveData dx . msMove)) b1
  where
    a = activeActor p b0
    b1 = modifyMon a (without dx [CCounter, CMirrorCoat, CChillyReception, CFocusPunch, CBeakBlast]) b0 {bQueue = SV.filter (not . readies a) (bQueue b0)}
    ready mv
      | charges mv && underway p b0 = when (isChilly mv) (movePriorityCharge dx a mv)
      | charges mv = do
          ac <- actionSpeedOf dx Action {acKind = KPriorityChargeMove, acOrder = orderOf KPriorityChargeMove, acPriority = 0, acSpeed = 0, acActor = Just a, acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1}
          modify' (\b -> let (before, after) = SV.span ((<= acOrder ac) . acOrder) (bQueue b) in b {bQueue = before <> SV.cons ac after})
      | isJust (moveSpec mv POwn EvBeforeTurnCallback) = do
          moveBeforeTurn dx a mv
          modify' (modifyMon a (remember (if mvId mv == "mirrorcoat" then CMirrorCoat else CCounter)))
      | otherwise = pure ()
    -- ('Engine.Dispatch', @counter.condition.onDamagingHit@: the last hit of its category, twice its damage)
    remember c m = case [at | at <- SV.toList (monAttackedBy m), atThisTurn at, atNumeric at, atSlot at /= p, let mv = moveData dx (atMove at), not (mvStatus mv), atPhysical at == (c == CCounter)] of
      [] -> m
      ats -> volatile c (\st -> st {esA = 2 * atDamage (last ats), esB = playerIx (atSlot (last ats))}) m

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

-- | What an engine action finds in a battle, with the draws of a fixed generator.
reading :: Battle -> EM.Eng Sample r -> r
reading b act = fst (fst (runSample (mkSMGen 0) (EM.runEng act b)))

-- | Run an engine action. Its draws, if any, are those of a fixed generator. (The events mark the field's states as seen, 'esHasTarget', and change nothing else there.)
run :: EM.Eng Sample () -> Battle -> Battle
run act b = (snd (fst (runSample (mkSMGen 0) (EM.runEng act b)))) {bField = bField b}
