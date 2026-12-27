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
--   * at a switch request in the middle of a turn, the move that the side has chosen and not made yet, with what a move like Counter or Focus Punch has prepared ('queuedMoves', 'queueMove', which ask for the battle at the turn's start too);
--   * the turns that a weather, a terrain, a screen or a binding move has left, which the item of the Pokemon that set it decided ('setTurnsLeft'; the battle does not say which Pokemon that was, or how long ago it
--     used a binding move, so the caller does).
--
-- What stays as it is: the exact HP, the lengths that were drawn (sleep, confusion, a binding move, Outrage), an Illusion, a transformed Pokemon with all of its state but the move it has chosen, a stat of the
-- active Pokemon that a move has changed (Speed Swap, Guard Split), a Substitute that was passed on (a battle built from a description does not say so: there it is taken for the Pokemon's own unless it has more than a quarter of its HP), and a switch that the side has chosen and not made yet (the other side's switch came first, and an Eject Pack asks it for another).
--
-- What a battle does not say is taken from what it says now. An ability or an item that the side did not have has seen nothing of the turns before: it is as one that has just come in (Cud Chew, the item
-- Metronome but for the last move), or as a battle built from a description takes it to be ("Engine.World": Slow Start by the turns in play, Supreme Overlord by the fainted). Whether an item counted when a move was used is what it
-- does now: a Metronome that a Magic Room has kept from counting the last move counts it once the room is gone, also where the Pokemon really holds one, for that its count is missing would tell that it does.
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
import Data.Foldable (toList)
import Data.Function (on)
import Data.List (nubBy)
import Data.Maybe (isJust, isNothing, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import System.Random.SplitMix (mkSMGen, unseedSMGen)

import Engine.Chance (Sample, runSample)
import Engine.Choice (Choice (..), Request (..), RequestKind (..), hardLocked, legalChoices, mustStruggle, request)
import Engine.Damage (hasItemNamed, ignoringAbility, ignoringItem)
import Engine.DamageQuery (beingReplaced, damageBatchFits, replaceSets)
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import Engine.Heard (refreshHeard)
import qualified Engine.Monad as EM
import Engine.Monad (get, gets, modify')
import Engine.Queue (actionSpeedOf, moveInSlot, orderOf)
import Engine.Rule
import Engine.State
import Engine.Team (SetSpec (..), Team, spreadStats, teamSets)
import Engine.Turn (choiceActions, moveTypeInUse, terastallize)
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
--   * the damage of its binding move, which a Binding Band raises (by whether the item counts now; where the battle has taken or changed the item it stays), the type of the move it used last, which a Pixilate changes, and the slot that Mimic has filled, which stays filled (in the place of the set's
--     Mimic, or of the copied move where the set names that);
--   * the volatiles that no line of the log shows: Unburden's and Truant's go where the ability is another, the item Metronome's where the item is, and Counter's, Mirror
--     Coat's and Chilly Reception's, which are there from the turn's start once the move is chosen, go, and so does a flinch of either side that has not told yet (a pivot with a King's Rock), which the set
--     may keep away or not have caused. Truant's is there for a supposed Truant whose Pokemon has just made a move: it loafs next.
--     (The hit that Counter remembers is worked out again from the hits that the Pokemon has taken, so a description of a battle has to name them, @attacked_by@, for a side that is supposed);
--   * its move that is still queued, which is not known any more (as in a battle built from a description), until 'queueMove' says which it is; 'Engine.Turn.step' refuses to play on before that. A Terastallization that was chosen with the move and has not come
--     yet goes.
--
-- The Pokemon of the side that are not on the field have no move disabled, and neither has an active one that has fainted.
-- Whether a Choice item was swapped for another of its kind is not seen in the battle either. No random draw is made that could matter: the events ask for one only to order handlers whose order changes nothing.
supposeTeam :: Dex -> Player -> Team -> Battle -> Maybe Battle
supposeTeam dx p t b0
  | not (damageBatchFits b0 (if p == P1 then Just t else Nothing) (if p == P2 then Just t else Nothing)) = Nothing
  | not (sHasActive s0) = Just b1
  | gone m0 = Just (unknown (modifyMon a (enable . unseen) b2))
  | monTransformed m0 = Just (unknown (modifyMon a (without dx [CCounter, CMirrorCoat, CChillyReception, CFlinch]) b2))
  | otherwise = Just (unknown (run settle (modifyMon a (\m -> mimicked (measured m {monStats = changed (monStats m)})) b2)))
  where
    s0 = sideOf p b0
    a = activeActor p b0
    m0 = monOf b0 a
    them = activeActor (other p) b0
    asSet o = let m = monOf b0 (Actor p o) in monItem m == sSetItems s0 U.! o && not (monTransformed m)
    b1 = (if sHasActive s0 then modifyMon a (if bRequest b0 == ReqMove then request (const 0) else free) else id)
      . (if bRequest b0 /= ReqMove && sHasActive (sideOf (other p) b0) then modifyMon them (free . shown . without dx [CFlinch]) else id) $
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
          in modTurn (\tn -> tn {mtAttackedBy = SV.map (\at -> at {atDamage = hp (atDamage at)}) (mtAttackedBy tn), mtHurtThisTurn = left (mtHurtThisTurn tn)})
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
    changed new0 =
      let plain = snd (spreadStats (bFormat b0) dx (setSpreadOf b0 a) (speciesData dx (monSpecies m0)))
          exchanged st = st {stAtk = stDef st, stDef = stAtk st}
          -- (a change of forme gives both stats again and leaves the volatile of a Power Trick, by which 'replaceSets' exchanges them: 'Engine.Dispatch.setSpeciesMon')
          undone = holds CPowerTrick m0 && stAtk plain /= stDef plain && (stAtk (monStats m0), stDef (monStats m0)) == (stAtk plain, stDef plain)
          given = if holds CPowerTrick m0 && not undone then exchanged plain else plain
          new = if undone then snd (spreadStats (bFormat b0) dx (setSpreadOf b1 a) (speciesData dx (monSpecies m0))) else new0
          stat f = f (if f (monStats m0) /= f given then monStats m0 else new)
      in Stats {stAtk = stat stAtk, stDef = stat stDef, stSpa = stat stSpa, stSpd = stat stSpd, stSpe = stat stSpe}

    settle :: EM.Eng Sample ()
    settle = do
      -- (at a request in the middle of a turn the residual phase, which counts Slow Start, is still queued)
      modify' (\b -> modifyMon a (\m -> if monAbility m == monAbility m0 then reshielded b m else startedAbility dx (bRequest b == ReqSwitch && not (SV.any ((== KResidual) . acKind) (bQueue b))) (sTotalFainted (sideOf p b)) b a m) b)
      modify' (modifyMon a unseen)
      new <- gets (`monOf` a)
      whole <- get
      when (abilityId dx (monAbility new) == "truant") $ do
        modify' (modifyMon a (without dx [CTruant]))
        when (not (ignoringAbility dx whole a) && loafs new) $ void (addVolatile dx a CTruant)
      -- (a Trace opposite looks for an ability unless it faces No Ability, which a battle built from a description may have named for one that it was not told)
      when (monAbility new /= monAbility m0 && dxAbNoability dx `elem` [monAbility new, monAbility m0] && sHasActive (sideOf (other p) b0) && not (gone (monOf b0 them)) && abilityId dx (monAbility (monOf b0 them)) == "trace") $
        modify' (\b -> modifyMon them (startedAbility dx False 0 b them) b)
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
        modify' (modifyMon them (volatile CPartiallyTrapped (\st -> if esA st == actorCode a then st {esB = esB st - esB st .&. 15 + (if asSet (activeOrig s0) then band whole else esB st .&. 15)} else st)))
      let used = monLastMove m0
          -- (a battle built from a description may not name the move among the Pokemon's own, and the set does)
          known = SV.any ((== used) . msMove) (monMoves new)
          given = SV.any ((== used) . msMove) (monMoves m0)
          copied = or [esA st /= used | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock]
      -- (used, then: Last Resort asks)
      when (used >= 0 && known && not given) $ modify' (modifyMon a (\m -> m {monMoves = SV.map (\ms -> if msMove ms == used then ms {msUsed = True} else ms) (monMoves m)}))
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
    -- Whether a Pokemon with Truant loses its next move ('Engine.Dispatch', truant.onBeforeMove: every move that it begins, and that no sleep or ice has stopped before, costs it the next). One that had the
    -- ability is as it is; for any other the moves say it, and a first one that failed is taken to have been begun unless it still sleeps or is still frozen.
    loafs m
      | monAbility m0 == monAbility m = holds CTruant m0
      | begunMoves == 0 = False
      | not several = monLastMoveUsed m0 >= 0 || awake
      -- (a move that failed was begun too, and so was the charge of a Solar Beam; the turn after a Hyper Beam is none, and takes the volatile away)
      | otherwise = case if monMoveThisTurnResult m0 == MoveUndefined then monMoveLastTurnResult m0 else monMoveThisTurnResult m0 of
          MoveUndefined -> False
          MoveTrue -> True
          MoveNull | monLastMove m0 >= 0, mvId (moveData dx (monLastMove m0)) `elem` recharging -> False
          _ -> awake
    awake = monStatus m0 `notElem` [StatusSlp, StatusFrz]
    recharging = ["blastburn", "eternabeam", "frenzyplant", "gigaimpact", "hydrocannon", "hyperbeam", "meteorassault", "prismaticlaser", "roaroftime", "rockwrecker"]
    begunMoves = monActiveMoveActions m0
    -- (the turns in play count the one that it came in, or the battle's start; a turn that goes on is not counted, and it may have made its move there)
    several = begunMoves >= 2 || monActiveTurns m0 - (if bRequest b0 == ReqMove || SV.any (chosenBy a) (bQueue b0) then 1 else 0) >= 2
    -- (an Ability Shield keeps a Trace from looking for an ability, and lets an Unnerve start under a Neutralizing Gas)
    reshielded b m
      | abilityId dx (monAbility m) `elem` ["trace", "unnerve", "asoneglastrier", "asonespectrier"], shielded b m /= shielded b0 m0 = startedAbility dx False 0 b a m {monAbilityState = (monAbilityState m) {esA = -1}}
      | otherwise = m
    shielded b = hasItemNamed dx b (dxItAbilityshield dx)
    -- the changes of a request that its Pokemon's state still bears out: trapped, a disabled slot, no "maybe locked" (the mark that there was a change goes with the last of them)
    stillSo m r =
      let slots = sum [reqSlotDisabled i | (i, ms) <- zip [0 ..] (SV.toList (monMoves m)), msDisabled ms]
          kept = r .&. ((if monTrapped m then reqTrappedNow else 0) .|. (if monMaybeDisabled m then reqLockedGone .|. slots else 0))
      in if kept == 0 then 0 else kept .|. (r .&. reqUpdated)
    choiceItem m = monItem m /= noItem && monItem m `elem` [dxItChoiceband dx, dxItChoicescarf dx, dxItChoicespecs dx]
    -- without the volatiles that no line of the log shows, as far as the set does not say that they are there
    unseen m = without dx ([CCounter, CMirrorCoat, CChillyReception, CFlinch] ++ [c | (c, ab) <- [(CUnburden, "unburden"), (CTruant, "truant")], abilityId dx (monAbility m) /= ab] ++ [CMetronome | monItem m /= dxItMetronome dx]) m

    disable = disableMoves dx
    trap = trapped dx

    -- (which move it has chosen is for 'queueMove' to say)
    unknown b = b {bQueue = SV.map (\ac -> if chosenBy a ac then ac {acArg = unknownMove, acOrder = orderOf KMove, acPriority = 0, acSpeed = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1} else ac) (bQueue b)}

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

-- | Whether a Pokemon is trapped, the same way (battle.ts 1742-1748, and the lock of @getMoveRequestData@).
trapped :: Dex -> Actor -> EM.Eng Sample ()
trapped dx x = do
  modify' $ modifyMon x (\m -> modTurn (\tn -> tn {mtHidden = mtHidden tn .&. complement ((reqMaybeTrapped .|. reqTrapHidden) `shiftL` 8)}) m {monTrapped = False})
  void (runEvent dx EvTrapPokemon x Nothing Nothing RNone)
  void (runEvent dx EvMaybeTrapPokemon x Nothing Nothing RNone)
  locked <- getLockedMove dx x
  when (isJust locked) (modify' (modifyMon x (setTrapState True (.&. complement (reqMaybeDisabled .|. reqMaybeTrapped .|. reqTrapHidden)))))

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

-- | The moves that a side's active Pokemon may have chosen when it has not made its move of the turn yet, at a switch request that the other side is asked in the middle of the turn (a pivot's): the
-- 0-based slots, @-1@ for a Pokemon that had to Struggle, @-2@ for the turn after a Hyper Beam, and @-(3 + i)@ for a move of the dex, the @i@-th, that it is locked into and has in no slot.
--
-- What a side could choose is not to be read from the middle of the turn, where a hit has taken HP or an item and a Pokemon has left. So the function asks for the battle at the move request that the turn began
-- with, supposed with the same sets ('supposeTeam'), and for the choice that the other side made there; the last argument is the battle now, supposed too. The moves are those that were legal, without those that
-- would have come before the other side's move (by the priorities alone, as they are after the Terastallizations of the turn, with the fraction of a Lagging Tail or a Custap Berry and with one that is drawn, a
-- Quick Claw's, as it may have been) and without those that the log would have told of before it (Focus Punch, Beak
-- Blast), unless nothing else is left. Where the log has told of one, it is that one, or none if the supposed set could not have chosen it.
--
-- __Precondition__: the two battles are of the same game, the one at the move request that this turn began with and the other at a switch request in the middle of the turn, both supposed with the same sets for
-- this side, and the choice is the one that the other side made there. Nothing checks this in full, and for battles of two games, or a choice that was not made, the answer means nothing. (Battles that differ in the
-- turn, the species or the moves of the Pokemon that waits, and a choice that was not to be had, are recognized and give @[]@.)
--
-- @[]@ too where no such move waits, and for a Pokemon that has fainted or is itself asked to leave (its Eject Button), whose move never comes.
queuedMoves :: Dex -> Player -> Battle -> Choice -> Battle -> [Int]
queuedMoves dx p start theirs b
  | bTurn start /= bTurn b || or [roster x start /= roster x b | x <- [P1, P2]] || not (awaits p b) || not (SV.any (chosenBy a) (bQueue b)) || not (sHasActive (sideOf p start)) || activeActor p start /= a || slotsOf (monOf start a) /= slotsOf m || not (sHasActive (sideOf (other p) start)) || isNothing played = []
  | Just mv <- announced dx m = [acArg ac | ac <- could, fmap mvIx (moveInSlot dx (monOf start a) (acArg ac)) == Just mv]
  | otherwise = map acArg (narrow silent (narrow behind could))
  where
    a = activeActor p b
    m = monOf b a
    roster x w = (SV.length (sMons (sideOf x w)), map spSpecies (SV.toList (sSetSpreads (sideOf x w))))
    slotsOf = map msMove . SV.toList . monMoves
    played = playedBy dx (other p) start b theirs
    could = nubBy ((==) `on` acArg) (concatMap (moveActions dx p start) (legalChoices start p))
    theirMove = concat played
    narrow keep xs = case filter keep xs of { [] -> xs; ys -> ys }
    behind ac = all (\x -> priority ac + minimum (fractions ac) <= priority x + maximum (fractions x)) theirMove
    -- (Chilly Reception says nothing until it is used, and Counter and Mirror Coat never do; and before the first move of the turn none has said anything)
    silent ac = null theirMove || acArg ac < 0 || not (charges mv) || isChilly mv
      where mv = moveData dx (msMove (monMoves (monOf start a) SV.! acArg ac))
    priority ac = acPriority (reading ordered (actionSpeedOf dx ac))
    -- ('Engine.Queue.resolveAction': as the choices are made, before a Terastallization)
    fractions ac = [case r of { RInt n -> n; _ -> 0 } | a' <- toList (acActor ac), r <- outcomes start (runEvent dx EvFractionalPriority a' Nothing (moveInSlot dx (monOf start a') (acArg ac)) (RInt 0))]
    -- (a Terastallization comes before every move, and may end the terrain that Grassy Glide asks about)
    ordered = foldl (\x q -> if turned q then after (terastallize dx (activeActor q start)) x else x) start [P1, P2]
    turned q = let x = activeActor q start in monTerastallized (monOf b x) && not (monTerastallized (monOf start x))

-- | The move that a side's choice queued at the turn's start, if it was one; 'Nothing' for a choice that the side did not have. What the other side's supposed sets alone would have forbidden (by an Imprison, or an
-- ability that traps) is taken for allowed, and played as if they had not: that the sets agree with what was played is for the caller to see to.
-- (A side with no move left may give any move choice, and Struggles: whether it did is what the battle now says, the second one.)
playedBy :: Dex -> Player -> Battle -> Battle -> Choice -> Maybe [Action]
playedBy dx q start now c
  | c `elem` legalChoices allowed q && not struggled = Just (moveActions dx q allowed c)
  | c `elem` legalChoices start q || c == TestFight && (hardLocked (monOf start mine) || mustStruggle start q) = Just (moveActions dx q start c)
  | c `elem` legalChoices allowed q = Just (moveActions dx q allowed c)
  | otherwise = Nothing
  where
    mine = activeActor q start
    struggled = dxMvStruggle dx `elem` [bLastSuccessfulMoveThisTurn now, monLastMove (monOf now mine)]
    foe = monOf start (activeActor (other q) start)
    imprisons = holds CImprison foe
    traps = abilityId dx (monAbility foe) `elem` ["shadowtag", "arenatrap", "magnetpull"]
    -- (as if the one had no Imprison and no such ability: what they forbid, and nothing else, is free)
    allowed
      | not (sHasActive (sideOf (other q) start) && (imprisons || traps)) = start
      | otherwise = modifyMon mine (\m -> m {monMoves = SV.zipWith (\ms ms' -> if imprisons && SV.any ((== msMove ms) . msMove) (monMoves foe) then ms {msDisabled = msDisabled ms && msDisabled ms'} else ms) (monMoves m) (monMoves m'), monTrapped = monTrapped m && (monTrapped m' || not traps)}) start
    m' = monOf (run (disableMoves dx mine >> trapped dx mine) (refreshHeard dx (modifyMon (activeActor (other q) start) free start))) mine
    free m = let x = without dx [CImprison] m in if traps then x {monAbility = dxAbNoability dx} else x

-- | The move that a side's choice at a move request queues, if it is one.
moveActions :: Dex -> Player -> Battle -> Choice -> [Action]
moveActions dx p b c = case request b of
  Awaiting MoveRequest _ _ -> filter ((== KMove) . acKind) (concat (choiceActions dx b MoveRequest (reading b (getLockedMove dx (activeActor p b))) p (if c == TestFight then Move 1 else c)))
  _ -> []

-- | The move that a Pokemon has said it prepares, before the turn's moves (Focus Punch, Beak Blast).
announced :: Dex -> Mon -> Maybe Int
announced dx m = listToMaybe [ix | (c, name) <- [(CFocusPunch, "focuspunch"), (CBeakBlast, "beakblast")], holds c m, Just ix <- [M.lookup name (dxMoveIx dx)]]

-- | Whether a side's active Pokemon may still make a move of this turn: the battle asks for a switch, and not that it leaves itself.
awaits :: Player -> Battle -> Bool
awaits p b = case request b of
  Awaiting SwitchRequest _ _ -> sHasActive (sideOf p b) && not (beingReplaced (activeMon p b))
  _ -> False

-- | Whether a move has a charge that comes before every move of the turn (Focus Punch, Beak Blast, Chilly Reception).
charges :: MoveData -> Bool
charges mv = isJust (moveSpec mv POwn EvPriorityChargeCallback)

isChilly :: MoveData -> Bool
isChilly mv = mvId mv == "chillyreception"

-- | The move that a side's active Pokemon has chosen and not made yet, numbered as in 'queuedMoves' (@-9999@ is a move that is not known, as 'supposeTeam' and a battle built from a description have it), if
-- there is one: none of a Pokemon that has fainted or is itself asked to leave, whose move never comes.
queuedMove :: Player -> Battle -> Maybe Int
queuedMove p b = if not (awaits p b) then Nothing else acArg <$> SV.find (chosenBy (activeActor p b)) (bQueue b)

-- | The battle with the move that a side's active Pokemon has chosen and not made yet replaced by one of 'queuedMoves' (whose arguments the first four are), with the priority (and Prankster's mark) and the
-- speed it has now, and with what the move has prepared by now, or prepares later in the turn: Counter and Mirror Coat remember the hit that the Pokemon has taken this turn, and a charge is queued until the
-- turn comes to the moves; and a Round after the other side's comes next, at twice its power. The battle as it is for a move that is none of 'queuedMoves'.
queueMove :: Dex -> Player -> Battle -> Choice -> Int -> Battle -> Battle
queueMove dx p start theirs slot b0
  | slot `notElem` queuedMoves dx p start theirs b0 = b0
  | otherwise = run (do
      queue <- mapM (\ac -> if chosenBy a ac then actionSpeedOf dx ac {acArg = slot, acOrder = orderOf KMove, acPranksterBoosted = False, acFractional = 0, acSource = -1} else pure ac) (bQueue b1)
      -- ('Engine.Dispatch', @round.onTry@: a Round makes one that waits come next, at twice its power)
      let (called, rest) = SV.partition (chosenBy a) queue
      modify' (\b -> b {bQueue = if inRound then SV.map (\ac -> ac {acOrder = 3, acSource = dxMvRound dx}) called <> rest else queue})
      -- (a battle built from a description does not say which move succeeded last this turn, but for the hit: Fusion Flare and Fusion Bolt ask)
      modify' (\b -> if bLastSuccessfulMoveThisTurn b >= 0 then b else maybe b (\at -> b {bLastSuccessfulMoveThisTurn = atMove at}) (listToMaybe (reverse (struck (monOf b0 a)))))
      forM_ (if slot < 0 then Nothing else monMoves (monOf b1 a) SV.!? slot) (ready . moveData dx . msMove)) b1
  where
    a = activeActor p b0
    b1 = modifyMon a (without dx [CCounter, CMirrorCoat, CChillyReception]) b0 {bQueue = SV.filter (not . readies a) (bQueue b0)}
    theirMove = concat (playedBy dx (other p) start b0 theirs)
    begun = not (null theirMove)
    inRound = isRound (moveInSlot dx (monOf b0 a) slot) && (or [isRound (moveInSlot dx (monOf start (activeActor (other p) start)) (acArg ac)) | ac <- theirMove] || bLastSuccessfulMoveThisTurn b0 == dxMvRound dx || any ((== dxMvRound dx) . atMove) (struck (monOf b0 a)))
    isRound = maybe False ((== dxMvRound dx) . mvIx)
    ready mv
      | charges mv && begun = do
          -- (nobody has seen a Chilly Reception's, and a description may leave out the others')
          when (isChilly mv || isNothing (announced dx (monOf b0 a))) (movePriorityCharge dx a mv)
          -- ('Engine.Dispatch', @focuspunch.condition.onHit@: a hit by a move that is not Status)
          when (mvId mv == "focuspunch" && any (not . mvStatus . moveData dx . atMove) (hits (monOf b0 a))) $ modify' (modifyMon a (volatile CFocusPunch (\st -> st {esA = 1})))
      | charges mv = do
          ac <- actionSpeedOf dx Action {acKind = KPriorityChargeMove, acOrder = orderOf KPriorityChargeMove, acPriority = 0, acSpeed = 0, acActor = Just a, acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1}
          modify' (\b -> let (before, rest) = SV.span ((<= acOrder ac) . acOrder) (bQueue b) in b {bQueue = before <> SV.cons ac rest})
      | isJust (moveSpec mv POwn EvBeforeTurnCallback) = do
          moveBeforeTurn dx a mv
          modify' (modifyMon a (remember (if mvId mv == "mirrorcoat" then CMirrorCoat else CCounter)))
      | otherwise = pure ()
    struck m = [at | at <- SV.toList (monAttackedBy m), atThisTurn at, atSlot at /= p]
    hits = filter atNumeric . struck
    -- ('Engine.Dispatch', @counter.condition.onDamagingHit@: the last hit of its category, twice its damage)
    remember c m = case [at | at <- hits m, let mv = moveData dx (atMove at), not (mvStatus mv), atPhysical at == (c == CCounter)] of
      -- (no hit that the battle tells of but in the volatile itself: a description that has no @attacked_by@)
      [] -> foldl (\x st -> volatile c (\new -> new {esA = esA st, esB = esB st}) x) m [st | Volatile i st <- SV.toList (monVolatiles (monOf b0 a)), i == fromEnum c]
      ats -> volatile c (\st -> st {esA = 2 * atDamage (last ats), esB = playerIx (atSlot (last ats))}) m

-- | An effect that lasts for some turns: the weather, the terrain, a condition of a side (by its id in the snapshot, "Engine.Snapshot"), or the binding move that holds a side's active Pokemon.
data Lasting = LastingWeather | LastingTerrain | LastingSide !Player !Int | LastingBind !Player
  deriving (Eq, Show)

-- | The battle with the turns that some effects have left (the durations of the snapshot) set; an effect that is not there, or that has no end, is left alone.
setTurnsLeft :: [(Lasting, Int)] -> Battle -> Battle
setTurnsLeft xs b0 = foldl (\b (e, n) -> set (max 1 n) e b) b0 xs
  where
    lasts n st = if esDuration st > 0 then st {esDuration = n} else st
    set n e b = case e of
      LastingWeather -> b {bField = (bField b) {fWeatherState = lasts n (fWeatherState (bField b))}}
      LastingTerrain -> b {bField = (bField b) {fTerrainState = lasts n (fTerrainState (bField b))}}
      LastingBind p | sHasActive (sideOf p b) -> modifyMon (activeActor p b) (volatile CPartiallyTrapped (lasts n)) b
                    | otherwise -> b
      LastingSide p i -> modifySide p (\s -> s {sConds = SV.map (\x@(CondEntry j st) -> if j == i then CondEntry j (lasts n st) else x) (sConds s)}) b

-- | What an engine action finds in a battle, with the draws of a fixed generator.
reading :: Battle -> EM.Eng Sample r -> r
reading b act = fst (fst (runSample (mkSMGen 0) (EM.runEng act b)))

-- | What an engine action finds, as its draws may fall.
outcomes :: Battle -> EM.Eng Sample r -> [r]
outcomes b act
  | unseedSMGen (snd (at 0)) == unseedSMGen (mkSMGen 0) = [one 0]
  | otherwise = map one [0 .. 63]
  where
    at seed = runSample (mkSMGen seed) (EM.runEng act b)
    one = fst . fst . at

-- | Run an engine action. Its draws, if any, are those of a fixed generator.
after :: EM.Eng Sample () -> Battle -> Battle
after act b = snd (fst (runSample (mkSMGen 0) (EM.runEng act b)))

-- | The same for one that leaves the field as it is. (The events mark the field's states as seen, 'esHasTarget'.)
run :: EM.Eng Sample () -> Battle -> Battle
run act b = (after act b) {bField = bField b}
