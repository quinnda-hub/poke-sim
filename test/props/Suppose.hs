{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle that a player supposes ("Engine.Suppose"). There is no referee for such a state, so the reference is the battle itself: with the sets that a side really has nothing changes
-- (what is worked out again is what the engine had), and what comes out does not depend on what the side really has where the other player cannot know it.
module Suppose (supposeProps, supposeCovered) where

import Control.Monad (when)
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import Data.Bits (complement, (.&.))
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Text as T
import Data.String (fromString)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog hiding (Action)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (mkSMGen)

import Engine
import Engine.DamageQuery (beingReplaced)
import Engine.Dex (Condition (..), Dex (..), abilityId, itemId, moveData, mvId, supportedAbilities, supportedItems)
import Engine.Dispatch (getActionSpeed, movePriorityEvent)
import Engine.Event (CondId (..), condName)
import Engine.Heard (refreshHeard)
import qualified Engine.Monad as EM
import Engine.State
import Engine.Team (SetSpec (..), mapSets, teamSets)
import DamageQuery (Where (..), ejectButtonTeams, genPointUntil, genPointWith, kitTeams, ownSetJson, pivotTeams, teamsGen)
import Playout (genLockTeams, genTenITeams, genTrapTeams, genVolatileTeams, startBattle)
import Engine.World (startedAbility)
import World (describe, excluded, stateDiff)

supposeProps :: Dex -> (Property -> Property) -> [(PropertyName, Property)]
supposeProps dex stat = [(fromString name, stat prop) | (name, prop) <- supposeCovered dex]

supposeCovered :: Dex -> [(String, Property)]
supposeCovered dex =
  [ ("a side supposed to have the sets it has is as it is, at every request: the Choice lock, the disabled moves, the trapping, the speeds, and the queued move, which is one of 'queuedMoves' unless it was known or prepares itself", ownSets dex)
  , ("a supposed side does not depend on what the side holds where the other player cannot know it: with other items, abilities and Tera types before, and with another move queued, it comes out the same", blind dex)
  , ("a battle supposed with some sets is the battle that was played with them: the lock, the disabled moves and the trapping of both sides, Imprison's too, and the requests offer every legal choice", played dex)
  , ("the moves that may be waiting behind a switch request are those that could not have gone before the other side's, by the priorities at the turn's start (or any, where none could wait), and the same for the battle built from its description", ordering dex)
  , ("the turns an effect has left are those that were set, for the effects that were there and that end, and nothing else changes", turnsSet dex)
  ]

-- | Teams with Choice items and the moves whose lock or disabling matters, beside the usual ones, the pivots and the trappers. (In battles with
-- the moves and abilities of 'unsure' the lock is not compared: a Choice item that is swapped for another of its kind, or comes back, takes the lock away, one that did not count when a move was used never
-- made it, and the battle does not say so afterwards.)
genTeamsFor :: Dex -> Gen (Team, Team)
genTeamsFor dex = Gen.choice
  [ choiceTeams dex, choiceTeams dex, choiceTeams dex, teamsGen dex, pivotTeams dex, ejectButtonTeams dex, genLockTeams dex, genTrapTeams dex, genVolatileTeams dex, genTenITeams dex ]

choiceTeams :: Dex -> Gen (Team, Team)
choiceTeams dex = kitTeams
  [ (ab, it, Gen.subsequence pool >>= \ms -> take 4 <$> Gen.shuffle (if length ms < 2 then take 4 pool else ms))
  | it <- ["choicescarf", "choiceband", "choicespecs", "assaultvest", "leftovers", "shedshell", "lightclay", "metronome", "whiteherb"], ab <- ["pressure", "magnetpull", "prankster", "unburden", "klutz", "dancer"] ] [] dex
  where
    pool = ["uturn", "voltswitch", "earthquake", "gigatonhammer", "taunt", "encore", "disable", "torment", "knockoff", "sleeptalk", "outrage", "focuspunch", "counter", "reflect", "suckerpunch", "stuffcheeks", "partingshot", "protect", "swordsdance", "imprison"]

-- | Teams whose Pokemon come in on Sticky Web with an Eject Pack, so that one side is asked to switch again before the other's move and its charge; and moves that prepare themselves.
earlyTeams :: Dex -> Gen (Team, Team)
earlyTeams = kitTeams [(ab, "ejectpack", (\m n -> ["stickyweb", m, n]) <$> Gen.element ["focuspunch", "beakblast", "chillyreception", "counter", "mirrorcoat"] <*> Gen.element ["earthquake", "terablast", "uturn", "quickattack"]) | ab <- ["pressure", "prankster", "neutralizinggas"]] []

-- | Pivots, and moves that prepare themselves before the turn's moves; Pokemon that transform as they come in; a terrain that comes with the pivot's hit and changes a priority.
readyTeams :: Dex -> Gen (Team, Team)
readyTeams = kitTeams ([(ab, "leftovers", (\m n -> [m, n, "earthquake"]) <$> Gen.element ["uturn", "voltswitch"] <*> Gen.element ["focuspunch", "beakblast", "chillyreception", "counter", "mirrorcoat", "grassyglide", "bravebird"]) | ab <- ["pressure", "pressure", "imposter", "seedsower", "galewings"]]
  -- (a move that is physical or special by the stats, whose contact makes its user leave)
  <> [("gooey", "ejectpack", (\m -> ["shellsidearm", m, "terablast"]) <$> Gen.element ["counter", "mirrorcoat"])]) []

-- | A decision point: any, or a switch request that one side is asked while the other's move waits; at a move request now and then after a choice that was rejected.
genAt :: Dex -> PropertyT IO Battle
genAt dex = do
  kind <- forAll (Gen.frequency [(8, pure (0 :: Int)), (4, pure 1), (2, pure 2), (8, pure 3), (1, pure 4)])
  case kind of
    0 -> genPointUntil dex (genTeamsFor dex) waiting
    1 -> forAll Gen.bool >>= \second -> genPointUntil dex (earlyTeams dex) (if second then twice else early)
    2 -> genPointUntil dex (readyTeams dex) waiting
    4 -> genPointUntil dex (kitTeams [("pressure", "leftovers", Gen.element [["imprison", "earthquake", "surf"], ["uturn", "earthquake", "surf"], ["uturn", "surf"]])] [] dex) untold
    _ -> forAll (Gen.element [AtMove, AtMove, AtSwitch, AtAny]) >>= genPointWith dex (genTeamsFor dex) >>= rejected dex

waiting, early, twice, untold :: Battle -> Bool
-- (a switch request at which a side has a move that is disabled and does not know it)
untold b = bRequest b == ReqSwitch && any (\p -> sHasActive (sideOf p b) && monHiddenDisabled (activeMon p b) /= 0) [P1, P2]
waiting b = bRequest b == ReqSwitch && any (\p -> hasQueued p b) [P1, P2]
-- (the Pokemon that a pivot brought in is asked to leave again)
twice b = waiting b && bLastSuccessfulMoveThisTurn b >= 0 && any (\p -> not (hasQueued p b) && monLastMove (activeMon p b) < 0) [P1, P2]
early b = waiting b && bLastSuccessfulMoveThisTurn b < 0 && all (\p -> monLastMove (activeMon p b) < 0 || hasQueued p b) [P1, P2]

-- | The battle after a choice that a request offers and that is not legal (a switch out of a hidden trap, a move that Imprison disables, @testfight@), if there is one and half the time.
rejected :: Dex -> Battle -> PropertyT IO Battle
rejected dex b = case request b of
  Awaiting MoveRequest True True | not (null refused) -> do
    (p, c) <- forAll (Gen.element refused)
    try' <- forAll Gen.bool
    let answer q = if q == p then Just c else case legalChoices b q of { x : _ -> Just x; _ -> Nothing }
    if not try' then pure b else case fst (runSample (mkSMGen 1) (step dex b (answer P1, answer P2))) of
      Left (ChoiceRejected r) -> pure (rejBattle r)
      other' -> annotateShow (either show (const "played") other') >> failure
  _ -> pure b
  where refused = [(p, c) | p <- [P1, P2], c <- offeredChoices (requestView dex b p), c `notElem` legalChoices b p, not (mustStruggle b p)]

-- | The battle supposed with a team of the side's size.
suppose :: Dex -> Player -> Team -> Battle -> Battle
suppose dex p t b = fromMaybe (error "supposeTeam: the team has the side's size") (supposeTeam dex p t b)

-- | A battle without what rejected choices have changed in a side's request.
unasked :: Player -> Battle -> Battle
unasked p b = if sHasActive (sideOf p b) then modifyMon (activeActor p b) (\m -> m {monTurn = modReq (.&. complement reqUpdateBits) (monTurn m)}) b else b

hasQueued :: Player -> Battle -> Bool
hasQueued p b = SV.any (mine p b) (bQueue b)

mine :: Player -> Battle -> Action -> Bool
mine p b ac = acKind ac == KMove && acActor ac == Just (activeActor p b)

-- | The side's sets as the battle holds them, if they make a team (a Sketch can leave a set that does not).
setsNow :: Dex -> Battle -> Player -> Maybe Team
setsNow dex b p = either (const Nothing) (Just . mapSets now) (parseTeam dex (Array (V.fromList [ownSetJson dex b p o | o <- [0 .. SV.length (sMons (sideOf p b)) - 1]])))
  where now o s = let m = monOf b (Actor p o) in s {ssItem = monItem m, ssAbility = monSetAbility m, ssMoves = map msMove (SV.toList (monMoves m)), ssTeraType = Just (monTeraType m)}

-- | What the comparisons leave out: the order of the volatiles and of the effects, the flags of the Pokemon on the bench, the stored event masks (compared as recomputed), and, at a switch request, the
-- disabled moves and the traps (they are worked out again before the next move request); and the cached speeds, which the engine refreshes before it goes on.
plain :: Dex -> Player -> Battle -> Battle
plain dex p b = refreshHeard dex (modifySide p (\s -> s {sMons = SV.map mon (sMons s)}) b {bEffectOrder = 0})
  where
    mon m = let m1 = if monActive m && bRequest b == ReqMove then m else m {monTrapped = False, monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m), monTurn = (monTurn m) {mtHidden = mtHidden (monTurn m) .&. (reqTypeUnknown * 256)}}
            in m1 {monSpeed = 0, monVolatiles = SV.fromList (sortOn (\(Volatile i _) -> i) (SV.toList (monVolatiles m)))}

-- | Whether the battle has something by which an item may have been swapped, or not have counted, when a move was used: what the lock is then is not worked out.
unsure :: Dex -> Battle -> Bool
unsure = unsureBut []

-- | The same without some abilities.
unsureBut :: [T.Text] -> Dex -> Battle -> Bool
unsureBut but dex b = or [ mvId (moveData dex (msMove ms)) `elem` moves | m <- mons, ms <- SV.toList (monMoves m) ] || or [ abilityId dex x `elem` filter (`notElem` but) abilities | m <- mons, x <- [monSetAbility m, monAbility m] ]
  || or [ monTerastallized m && abilityId dex (monSetAbility m) == "klutz" | m <- mons ]
  where
    mons = [m | p <- [P1, P2], m <- SV.toList (sMons (sideOf p b))]
    moves = ["trick", "switcheroo", "magicroom", "embargo", "skillswap", "gastroacid", "worryseed", "simplebeam", "entrainment", "doodle", "roleplay", "coreenforcer", "corrosivegas", "transform", "metronome", "copycat", "sketch"]
    abilities = ["neutralizinggas", "mummy", "lingeringaroma", "wanderingspirit", "trace", "imposter", "receiver", "powerofalchemy", "symbiosis", "magician", "pickpocket"]

vols :: Mon -> [Int]
vols m = [i | Volatile i _ <- SV.toList (monVolatiles m)]

ownSets :: Dex -> Property
ownSets dex = property $ do
  b <- genAt dex
  p <- forAll (Gen.element ([q | q <- [P1, P2], bRequest b == ReqSwitch, hasQueued q b] ++ [P1, P2]))
  t <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b p)
  let b1 = suppose dex p t b
      m0 = activeMon p b
      dead = sHasActive (sideOf p b) && (beingReplaced m0 || case request b of { Finished _ -> True; _ -> False })
      loose = unsure dex b
      -- (a lock into Struggle goes at the turn's end, here at once)
      ignored = (bRequest b /= ReqMove && monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0))) 
      queued = [acArg ac | ac <- SV.toList (bQueue b), mine p b ac]
      options = queuedMoves dex p b1
      -- (a Taunt that ended since the choice, say: the moves are those that it could choose now)
      flags x = map msDisabled (SV.toList (monMoves (activeMon p x)))
      prepares = or [mvId (moveData dex (msMove ms)) `elem` ["counter", "mirrorcoat", "chillyreception", "focuspunch", "beakblast"] | slot <- queued, slot >= 0, Just ms <- [monMoves m0 SV.!? slot]]
      gas = or [abilityId dex x == "neutralizinggas" | q <- [P1, P2], m <- SV.toList (sMons (sideOf q b)), x <- [monSetAbility m, monAbility m]]
      knownFor m = any ((`elem` vols m) . fromEnum) [CLockedMove, CTwoTurnMove]
      b2 = case queued of
        slot : _ | not (null options) -> queueMove dex p slot b1
        _ -> b1
      -- (what the function says it drops: the volatiles of a move that prepared itself and waits no more, those that an item or an ability has left behind, a Terastallization to come, what a rejected choice
      -- told the side; a lock goes with the item at the turn's end, here at once)
      -- (and a Sketch changes the moves of the Pokemon, not those of its set)
      strip = sketched . strip'
      sketched x = modifySide p (\s -> s {sSetSpreads = SV.imap (\o sp -> let m = monOf x (Actor p o) in if monTransformed m then sp else sp {spMoves = U.fromList (map msMove (SV.toList (monMoves m)))}) (sSetSpreads s)}) x
      strip' x = if sHasActive (sideOf p x) then modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum ((if null options then [CCounter, CMirrorCoat, CChillyReception] else []) ++ [CChoiceLock | itemId dex (monItem m) `notElem` ["choiceband", "choicescarf", "choicespecs"]] ++ [CMetronome | itemId dex (monItem m) /= "metronome"] ++ [CUnburden | abilityId dex (monAbility m) /= "unburden"] ++ [CTruant | abilityId dex (monAbility m) /= "truant"])) (monVolatiles m)}) (unasked p x) {bQueue = SV.filter (\ac -> not (acKind ac == KTerastallize && acActor ac == Just (activeActor p x))) (bQueue x)} else x
      -- (a queued move's priority and speed are what they are now, and the engine refreshes them before it goes on)
      -- (and Prankster's mark on it counts while the Pokemon has the ability, and is not compared where a Neutralizing Gas may have come or gone since the moves were ordered; which move a Pokemon that has fainted had queued is not kept)
      -- (nor is what it prepares, of one that leaves)
      still x = x {bQueue = SV.filter (\ac -> not (dead && acKind ac `elem` [KPriorityChargeMove, KBeforeTurnMove] && acActor ac == Just (activeActor p x))) $ SV.map (\ac -> if acKind ac == KPriorityChargeMove && acActor ac == Just (activeActor p x) then ac {acSpeed = 0} else if mine p x ac then ac {acPriority = 0, acSpeed = 0, acFractional = 0, acArg = if dead then 0 else acArg ac, acPranksterBoosted = acPranksterBoosted ac && not dead && not gas && abilityId dex (monAbility m0) == "prankster"} else ac) (bQueue x)}
      unlocked x = if not (loose && sHasActive (sideOf p x)) then x else modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum [CChoiceLock, CMetronome]) (monVolatiles m), monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)}) x
      same x = plain dex p (plain dex (if p == P1 then P2 else P1) (still (unlocked x)))
  annotateShow (map (condName . toEnum) (vols m0), itemId dex (monItem m0), abilityId dex (monAbility m0), queued, options)
  annotateShow ([(mvId (moveData dex (msMove ms)), msPP ms) | ms <- SV.toList (monMoves m0)], monLastMove m0, [(i, esA st) | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock])
  let them = activeMon (if p == P1 then P2 else P1) b
  annotateShow ("the other side" :: String, itemId dex (monItem them), abilityId dex (monAbility them), if monLastMove them < 0 then "" else mvId (moveData dex (monLastMove them)), monSwitchFlag them, monActiveTurns them, map (condName . toEnum) (vols them), bTurn b)
  -- (a move that could not be chosen now is not put back)
  let kept = null options || all (`elem` options) queued
  if ignored || not kept then label "excluded: a Struggle in the middle of a turn, or a waiting move that could not be chosen now" else stateDiff (same (strip b)) (same b2) === []
  annotate "the queued move is one of those it may be"
  -- (a Neutralizing Gas that has left since the moves were ordered had taken Prankster's priority away)
  assert (null options || unsureBut ["neutralizinggas"] dex b || flags b /= flags b1 || all (`elem` options) queued)
  annotate "nothing that the other side has not been told is left at a switch request, nor on the bench"
  when (bRequest b /= ReqMove) $
    assert (and [monHiddenDisabled m == 0 && not (monTrapped m) && (monActive m || not (SV.any msDisabled (monMoves m))) | m <- SV.toList (sMons (sideOf (if p == P1 then P2 else P1) b1))])
  annotate "a move that waits and that the battle does not know, as in one built from a description, is one of the same"
  when (not (null queued) && kept) $ stateDiff (plain dex p (suppose dex p t b {bQueue = SV.map (\ac -> if mine p b ac then ac {acArg = -2} else ac) (bQueue b)})) (plain dex p b1) === []
  annotate "a move that it is locked into, and that was in no slot, is the one in the slot where the supposed set has it"
  when (kept && not (monTransformed m0)) $ case [ac | ac <- SV.toList (bQueue b), mine p b ac, acArg ac >= 0, knownFor m0] of
    ac : _ | Just ms <- monMoves m0 SV.!? acArg ac ->
      stateDiff (plain dex p (suppose dex p t b {bQueue = SV.map (\x -> if mine p b x then x {acArg = negate (3 + msMove ms)} else x) (bQueue b)})) (plain dex p b1) === []
    _ -> pure ()
  annotate "the speeds are those that the engine works out"
  when (not dead && not (monTransformed m0)) $
    [monSpeed (activeMon s b1) | s <- [P1, P2], sHasActive (sideOf s b1)] === [sp | s <- [P1, P2], sHasActive (sideOf s b1), let (sp, _) = fst (runSample (mkSMGen 0) (EM.runEng (getActionSpeed dex (activeActor s b1)) b1))]
  annotate "a set with other HP alone leaves the stats as they are, those that a move has changed too"
  when (sHasActive (sideOf p b)) $ monStats (activeMon p (suppose dex p (mapSets (\_ s -> s {ssEvs = ssEvs s U.// [(0, 0)]}) t) b)) === monStats m0
  let locked = fromEnum CChoiceLock `elem` vols m0
  cover 2 "a Choice lock that was compared" (locked && not loose)
  cover 2 "a move was disabled at a move request" (bRequest b == ReqMove && SV.any msDisabled (monMoves m0))
  cover 10 "a move waited" (not (null queued))
  cover 5 "there was more than one move it could be" (length options > 1)
  cover 2 "a move that prepares itself waited, and was put back" (prepares && not (null options))
  cover 1 "a switch request before the turn's moves" (early b)
  cover 0.5 "a second switch request after a pivot" (twice b)
  cover 0.5 "a move that the other side did not know to be disabled, at a switch request" (bRequest b /= ReqMove && monHiddenDisabled them /= 0)

blind :: Dex -> Property
blind dex = property $ do
  b <- genAt dex
  p <- forAll (Gen.element ([q | q <- [P1, P2], bRequest b == ReqSwitch, hasQueued q b] ++ [P1, P2]))
  own <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b p)
  let side = sideOf p b
      o0 = activeOrig side
      kept o = monItem (monOf b (Actor p o)) == sSetItems side U.! o
      blank st = esA st == -1 && esB st == -1
      -- other items where the item is still the set's, other abilities where the ability is, both where they have done nothing that they remember, other Tera types before the Terastallization, and other
      -- EVs but the HP's (a share of the HP is rounded)
      other' (o, s) = do
        let m = monOf b (Actor p o)
        it <- if kept o && blank (monItemState m) && fromEnum CMetronome `notElem` vols m then Gen.maybe (Gen.element (supportedItems dex)) else pure Nothing
        ab <- if monAbility m == monSetAbility m && monBaseAbility m == monSetAbility m && blank (monAbilityState m) && all ((`notElem` vols m) . fromEnum) [CUnburden, CTruant, CMetronome] && monAbilityState (startedAbility dex False (sTotalFainted side) m) == monAbilityState m then Gen.maybe (Gen.element (supportedAbilities dex)) else pure Nothing
        ty <- Gen.maybe (Gen.int (Range.linear 0 17))
        ev <- Gen.maybe ((,) <$> Gen.int (Range.linear 1 5) <*> Gen.element [0, 252])
        pure s { ssEvs = maybe (ssEvs s) (\e -> ssEvs s U.// [e]) ev, ssItem = maybe (ssItem s) (ix (dxItemIx dex)) it, ssAbility = maybe (ssAbility s) (ix (dxAbilityIx dex)) ab, ssTeraType = if monTerastallized m then ssTeraType s else maybe (ssTeraType s) Just ty }
      redrawn = (\sets -> mapSets (\o _ -> sets !! o) own) <$> traverse other' (zip [0 ..] (teamSets own))
  tA <- forAllWith (const "the supposed sets") redrawn
  tB <- forAllWith (const "the real sets") redrawn
  let names t = [(itemId dex (ssItem s), abilityId dex (ssAbility s)) | s <- teamSets t]
      real = suppose dex p tB b
      other2 = case queuedMoves dex p real of
        [] -> real
        slots -> queueMove dex p (last slots) real
      m0 = activeMon p b
      -- (a transformed Pokemon stays as it is but for the move it has chosen; so does the lock of one that used Struggle last, or that Dancer made copy the move)
      waits x = (queuedMoves dex p x, queuedMove p x, [(acKind ac, acActor ac, acArg ac) | ac <- SV.toList (bQueue x)])
      copied = or [esA st /= monLastMove m0 | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock]
      excluded = not (sHasActive side) || copied || (monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0)))
  annotateShow (names tA, names tB, o0)
  if monTransformed m0 then waits (suppose dex p tA b) === waits (suppose dex p tA other2) else if excluded then label "excluded: no active Pokemon, or one that used a move that is not its own" else do
    -- (what a rejected choice told the other player goes where the sets in between do not bear it out)
    let x = unasked (other p) (suppose dex p tA b)
        y = unasked (other p) (suppose dex p tA other2)
    stateDiff (states (plain dex p x)) (states (plain dex p y)) === []
    vols (activeMon p x) === vols (activeMon p y)
    queuedMoves dex p x === queuedMoves dex p y
  cover 40 "another item before" (any (\(a, c) -> ssItem a /= ssItem c) (zip (teamSets tB) (teamSets own)))
  cover 2 "a lock in the supposed battle or in the real one, and not in both" ((fromEnum CChoiceLock `elem` vols (activeMon p (suppose dex p tA b))) /= (fromEnum CChoiceLock `elem` vols m0))
  where
    states = id
    ix table name = M.findWithDefault noItem name table

-- | Pivots and moves that make their user leave, moves with priorities and moves whose priority an ability changes; holders of an Eject Pack that Sticky Web makes leave again.
orderTeams :: Dex -> Gen (Team, Team)
orderTeams = kitTeams
  ([ (ab, it, (\m ms -> m : "stickyweb" : take 2 ms) <$> Gen.element pivots <*> Gen.shuffle others)
  | ab <- ["prankster", "galewings", "triage", "neutralizinggas", "gluttony", "gooey"], it <- ["ejectpack", "ejectpack", "leftovers", "sitrusberry"] ]
  -- (moves that need the berry which a hit may have made its user eat, or that it has been eaten)
  <> [ (ab, "sitrusberry", (\m o -> [m, o] <> ["stuffcheeks" | o /= "stuffcheeks"] <> ["belch" | o /= "belch"]) <$> Gen.element pivots <*> Gen.element others) | ab <- ["prankster", "gluttony", "gooey", "gooey"] ]
  -- (a move that the hit silences, whose contact makes its user leave)
  <> [ ("gooey", "ejectpack", (\o -> ["throatchop", "hypervoice", o]) <$> Gen.element (filter (/= "hypervoice") others)) | _ <- [1 .. 3 :: Int] ]) []
  where
    pivots = ["uturn", "flipturn", "partingshot", "scaleshot", "closecombat", "chillyreception", "teleport", "throatchop"]
    others = ["hypervoice", "belch", "quickattack", "bravebird", "aerialace", "drainingkiss", "swordsdance", "focuspunch", "beakblast", "counter", "earthquake", "suckerpunch", "dragontail", "extremespeed", "knockoff"]

-- (a move request with Sticky Web on a side)
webbed :: Dex -> Battle -> Bool
webbed dex b = bRequest b == ReqMove && or [(cnId <$> dxFieldConds dex V.!? cnd) == Just "stickyweb" | p <- [P1, P2], CondEntry cnd _ <- SV.toList (sConds (sideOf p b))]

-- | A turn from a move request: at each switch request behind which a side's move waits, the moves that it may be against those that the priorities before the turn allow.
ordering :: Dex -> Property
ordering dex = withDiscards 1000000 $ property $ do
  webs <- forAll Gen.bool
  b0 <- if webs then genPointUntil dex (orderTeams dex) (webbed dex) else genPointWith dex (orderTeams dex) AtMove
  when (bRequest b0 /= ReqMove || request b0 /= Awaiting MoveRequest True True) discard
  p <- forAll (Gen.element [P1, P2])
  when (mustStruggle b0 p) discard
  let q = if p == P1 then P2 else P1
      moves s = [c | c@(Move _) <- legalChoices b0 s]
  when (null (moves p)) discard
  cP <- forAll (Gen.element (moves p))
  cQ <- forAll (Gen.element (moves q ++ moves q ++ [c | c@(Switch _) <- legalChoices b0 q]))
  seed <- forAll (Gen.word64 Range.linearBounded)
  let answer c d = if p == P1 then (c, d) else (d, c)
      behind n b
        | bRequest b /= ReqSwitch || not (hasQueued p b) || beingReplaced (activeMon p b) = []
        | n == 0 = [b]
        | otherwise = b : case legalChoices b q of
            [] -> []
            cs -> either (const []) (behind (n - 1 :: Int)) (run n (step dex b (answer Nothing (Just (cs !! (fromIntegral (seed `quot` 7) `mod` length cs))))))
      run n = fst . runSample (mkSMGen (seed + fromIntegral n))
      points = either (const []) (behind 2) (run (9 :: Int) (step dex b0 (answer (Just cP) (Just cQ))))
      prio from to mv = fst (fst (runSample (mkSMGen 0) (EM.runEng (movePriorityEvent dex from (Just to) mv) b0)))
      (a, them) = (activeActor p b0, activeActor q b0)
      foe = case cQ of
        Move j | Just ms <- monMoves (activeMon q b0) SV.!? (j - 1) -> Just (moveData dex (msMove ms))
        _ -> Nothing
      called = maybe "a switch" mvId foe
  annotate "none waits once the battle is over"
  case run (9 :: Int) (step dex b0 (answer (Just cP) (Just cQ))) of
    Right b | Finished _ <- request b -> [(queuedMoves dex s b, queuedMove s b) | s <- [P1, P2]] === [([], Nothing), ([], Nothing)]
    _ -> pure ()
  when (null points) discard
  -- (nor the HP that a Pokemon of Gale Wings had before its own move cost it some)
  let sure = not (abilityId dex (monAbility (activeMon q b0)) == "galewings" && called `elem` ["bravebird", "aerialace"])
  oks <- mapM (check sure p a (fmap (\mv -> prio them a mv) foe) called (prio a them) (monItem (activeMon p b0) == noItem) [i - 1 | Move i <- moves p]) (zip [0 :: Int ..] points)
  cover 5 "a second request" (length points > 1)
  cover 2 "a switch, and not a move, came first" (isNothing foe)
  cover 5 "a move is ruled out by its priority" (or oks)
  cover 0.5 "a berry that a Stuff Cheeks needs, eaten since the turn's start" (or [monItem (activeMon p b) == noItem && monItem (activeMon p b0) /= noItem && SV.any ((== "stuffcheeks") . mvId . moveData dex . msMove) (monMoves (activeMon p b)) | b <- points])
  cover 0.1 "a move that a Throat Chop has silenced since" (or [any ((== fromEnum CThroatChop) . (\(Volatile i _) -> i)) (SV.toList (monVolatiles (activeMon p b))) && SV.any ((== "hypervoice") . mvId . moveData dex . msMove) (monMoves (activeMon p b)) | called == "throatchop", b <- points])
  cover 0.5 "a Neutralizing Gas" (any (\s -> abilityId dex (monAbility (activeMon s b0)) == "neutralizinggas") [P1, P2])
  where
    check sure p a foe called prio bare eligible (n, b) = case setsNow dex b p of
      Nothing -> pure False
      Just t -> do
        let own = suppose dex p t b
            options = queuedMoves dex p own
            slots = SV.toList (monMoves (activeMon p own))
            -- (what it could choose at the turn's start)
            usable = eligible
            mv i = moveData dex (msMove (slots !! i))
            narrow keep xs = case filter keep xs of { [] -> xs; ys -> ys }
            fits i = maybe True (prio (mv i) <=) foe
            quiet i = foe == Nothing || mvId (mv i) `notElem` ["focuspunch", "beakblast"]
            expected = narrow fits (narrow quiet usable)
            hit = or [atThisTurn at && atNumeric at | at <- SV.toList (monAttackedBy (activeMon p b))]
            stuffs = any ((`elem` ["stuffcheeks", "belch"]) . mvId . mv) [0 .. length slots - 1]
            exact = sure && (n == 0 || hit || foe == Nothing) && not (bare && stuffs)
        annotateShow (n, called, foe, [(mvId (mv i), prio (mv i)) | i <- usable], abilityId dex (monAbility (activeMon p b)), monHp (monOf b a), hit)
        annotate "a set with another spread is the same here"
        queuedMoves dex p (suppose dex p (mapSets (\_ s -> s {ssEvs = ssEvs s U.// [(0, if ssEvs s U.! 0 > 100 then 0 else 252)]}) t) b) === options
        when (not (null options)) $ do
          -- (which Pokemon made a move that did not hit, and has left, is not known: any that may have is taken for it)
          if exact then options === expected else assert (all (`elem` options) expected)
          when (called /= "scaleshot" && isNothing (excluded b)) $ do
            view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex b))))
            built <- evalEither (buildBattle dex view)
            let again = queuedMoves dex p (suppose dex p t built)
            annotate "the battle built from the description"
            -- (nor what an eaten berry gave back, there)
            if exact && monItem (activeMon p b) /= noItem then again === options else assert (all (`elem` again) options)
        pure (length options < length usable && any (not . fits) usable)

-- | The same Pokemon with two choices of sets for one side, and a few turns in which both sides use their first move (Splash or Imprison, which draw nothing and hurt nobody): the battle of the one, supposed with the
-- other's sets, is the battle of the other.
played :: Dex -> Property
played dex = withDiscards 100000 $ property $ do
  teams <- forAllWith (const "the Pokemon") (kitTeams [("pressure", "leftovers", pure ["splash", "earthquake"])] [] dex)
  p <- forAll (Gen.element [P1, P2])
  -- (not both Imprison: one would disable the other)
  (firstP, firstQ) <- forAll (Gen.element [("imprison", "splash"), ("imprison", "splash"), ("splash", "imprison"), ("splash", "splash"), ("wish", "splash"), ("infestation", "splash"), ("tackle", "splash")])
  let kit first = do
        ms <- take 3 . filter (/= first) <$> Gen.shuffle ["tackle", "surf", "protect", "earthquake", "gigatonhammer", "thunderbolt"]
        -- (none that leaves something behind in the turns played, as Pressure does in the PP)
        ab <- Gen.element ["magnetpull", "shadowtag", "arenatrap", "innerfocus", "unnerve", "gluttony", "slowstart", "pixilate"]
        it <- Gen.element ["leftovers", "shedshell", "airballoon", "choiceband", "choicespecs", "metronome", "bindingband", "bindingband"]
        hp <- Gen.element [0, 252]
        pure (ab, it, hp, first : ms) :: Gen (T.Text, T.Text, Int, [T.Text])
      kits first t = Gen.list (Range.singleton (length (teamSets t))) (kit first)
      -- (of a type that Magnet Pull and Arena Trap ask about, as the species is)
      dress ks t = mapSets (\o s -> let (ab, it, hp, ms) = ks !! o in s {ssAbility = dxAbilityIx dex M.! ab, ssItem = dxItemIx dex M.! it, ssEvs = ssEvs s U.// [(0, hp)], ssMoves = map (dxMoveIx dex M.!) ms}) t
      (mineT, theirsT) = if p == P1 then teams else (snd teams, fst teams)
  ksA <- forAll (kits firstP mineT)
  ksB <- forAll (kits firstP mineT)
  ksQ <- forAll (kits firstQ theirsT)
  -- (the other side leaves the field in the last turn, where that hides no damage and an Imprison was there before)
  leaves <- if firstP == "imprison" then forAll Gen.bool else pure False
  turns <- forAll (Gen.int (Range.linear (fromEnum leaves) 2))
  let q = if p == P1 then P2 else P1
      start ks = let (x, y) = (dress ks mineT, dress ksQ theirsT) in if p == P1 then startBattle dex x y else startBattle dex y x
      first b = case legalChoices b P1 of { c : _ -> Just c; _ -> Nothing }
      first' b = case legalChoices b P2 of { c : _ -> Just c; _ -> Nothing }
      go n b | n <= 0 = pure (Right b)
             | leaves, n == 1, c : _ <- [c | c@(Switch _) <- legalChoices b q] = step dex b (if q == P1 then (Just c, first' b) else (first b, Just c)) >>= either (pure . Left) (go 0)
             | otherwise = step dex b (first b, first' b) >>= either (pure . Left) (go (n - 1 :: Int))
      play ks = evalEither (fst (runSample (mkSMGen 7) (start ks >>= go (turns + 1))))
  bA <- play ksA
  bB <- play ksB
  -- (a speed tie is drawn, and which draw it is differs)
  when (monSpeed (activeMon P1 bA) == monSpeed (activeMon P2 bA)) discard
  b <- rejected dex bB
  -- (a side's HP falls by what its item and ability do, and one may have fainted)
  when (any ((/= Awaiting MoveRequest True True) . request) [bA, b]) discard
  -- (nor may it be immune in one of them)
  when (mtTimesAttacked (monTurn (activeMon q bA)) /= mtTimesAttacked (monTurn (activeMon q b)) || any ((> 0) . sTotalFainted . sideOf q) [bA, b]) discard
  -- (nor may it have been trapped in one of them)
  when (activeOrig (sideOf q bA) /= activeOrig (sideOf q b)) discard
  let tA = dress ksA mineT
      x = suppose dex p tA b
      -- (the damage that was done was seen, and is that of the battle; so are the uses that the item Metronome has counted)
      plain' = plain dex p . plain dex q . unasked P1 . unasked P2 . hurt q . modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.map (\(Volatile i st) -> Volatile i (if i == fromEnum CMetronome then st {esA = 0} else st)) (monVolatiles m)})
      -- (and which side's move came last, which a halved Speed decides, and with it what was drawn for the length of a binding move)
      hurt s y = (\z -> z {bLastMove = -1, bLastSuccessfulMoveThisTurn = -1, bSpeedOrder = U.fromList [0, 1]}) $ modifyMon (activeActor s y) (\m -> m {monHp = 1, monTurn = (monTurn m) {mtAttackedBy = SV.empty, mtHurtThisTurn = -1}, monVolatiles = SV.map (\(Volatile i st) -> Volatile i (if i == fromEnum CPartiallyTrapped then st {esDuration = 0} else st)) (monVolatiles m)}) y
      volatileOf c m = [st | Volatile i st <- SV.toList (monVolatiles m), i == fromEnum c]
      (themA, themB) = (activeMon q bA, activeMon q b)
  stateDiff (plain' x) (plain' bA) === []
  legalChoices x P1 === legalChoices bA P1
  legalChoices x P2 === legalChoices bA P2
  annotate "the requests offer what is legal, and a rejected choice is told of only while it is so"
  assert (and [c `elem` offeredChoices (requestView dex x s) | s <- [P1, P2], not (mustStruggle x s), c <- legalChoices x s])
  annotate "no Pokemon that is not in play tells which moves were disabled for it"
  assert (not (or [msDisabled ms | s <- [P1, P2], m <- SV.toList (sMons (sideOf s x)), not (monActive m), ms <- SV.toList (monMoves m)]))
  annotate "a team of another size is refused"
  assert (and [isNothing (supposeTeam dex p t' x) | Right t' <- [parseTeam dex (Array (V.fromList sets)) | let own = [ownSetJson dex x p o | o <- [0 .. length ksA - 1]], sets <- [drop 1 own, own ++ take 1 own]]])
  cover 5 "the other side is trapped in one of the battles only" (monTrapped themA /= monTrapped themB)
  cover 2 "a move of the other side's is disabled in one of the battles only" (monHiddenDisabled themA /= monHiddenDisabled themB)
  cover 5 "a lock in one of the battles only" ((fromEnum CChoiceLock `elem` vols (activeMon p bA)) /= (fromEnum CChoiceLock `elem` vols (activeMon p b)))
  cover 2 "a Wish of a Pokemon with another maximum HP" (firstP == "wish" && monMaxHp (activeMon p bA) /= monMaxHp (activeMon p b))
  cover 0.5 "a Binding Band in one of the battles only" (map esB (volatileOf CPartiallyTrapped themA) /= map esB (volatileOf CPartiallyTrapped themB))
  cover 0.5 "a type of the last move that an ability gave" (monLastMoveUsedType (activeMon p bA) /= monLastMoveUsedType (activeMon p b))
  cover 1 "a Pokemon that has left had a move disabled" (or [msDisabled ms | m <- SV.toList (sMons (sideOf q b)), not (monActive m), ms <- SV.toList (monMoves m)])
  cover 3 "after a rejected choice" (any (\s -> hasReq reqUpdateBits (activeMon s b)) [P1, P2])

turnsSet :: Dex -> Property
turnsSet dex = property $ do
  b <- genAt dex
  n <- forAll (Gen.int (Range.linear 1 8))
  let f = bField b
      sideIds p = [i | CondEntry i _ <- SV.toList (sConds (sideOf p b))]
      effects = [LastingWeather | fWeather f >= 0] ++ [LastingTerrain | fTerrain f >= 0] ++ [LastingSide p i | p <- [P1, P2], i <- sideIds p]
      left x e = case e of
        LastingWeather -> esDuration (fWeatherState (bField x))
        LastingTerrain -> esDuration (fTerrainState (bField x))
        LastingSide p i -> sum [esDuration st | CondEntry j st <- SV.toList (sConds (sideOf p x)), j == i]
  e <- forAllWith show (Gen.element (LastingWeather : effects))
  let b1 = setTurnsLeft [(e, n)] b
  [left b1 x | x <- effects] === [if x == e && left b x > 0 then n else left b x | x <- effects]
  setTurnsLeft [(e, left b e)] b1 === (if left b e > 0 then b else b1)
  cover 5 "an effect with an end" (left b e > 0)
