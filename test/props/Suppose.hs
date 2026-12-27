{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle that a player supposes ("Engine.Suppose"). There is no referee for such a state, so the reference is the battle itself: with the sets that a side really has nothing changes
-- (what is worked out again is what the engine had), and what comes out does not depend on what the side really has where the other player cannot know it.
module Suppose (supposeProps, supposeCovered) where

import Control.Monad (forM, forM_, unless, when)
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import Data.Bits (complement, (.&.))
import qualified Data.ByteString.Lazy as BL
import Data.List (sort, sortOn)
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
import Engine.Choice (hardLocked)
import Engine.Damage (ignoringAbility)
import Engine.DamageQuery (beingReplaced)
import Engine.Dex (Condition (..), Dex (..), abilityId, itemId, moveData, mvId, mvStatus, spId, speciesData, supportedAbilities, supportedItems)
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
  [ ("a side supposed to have the sets it has is as it is, at every request: the Choice lock, the disabled moves, the trapping and the speeds; which move is queued is not kept", ownSets dex)
  , ("a supposed side does not depend on what the side holds where the other player cannot know it: with other items, abilities and Tera types before, and with another move queued, it comes out the same", blind dex)
  , ("a battle supposed with some sets is the battle that was played with them: the lock, the disabled moves and the trapping of both sides, Imprison's too, and the requests offer every legal choice", played dex)
  , ("the moves that may be waiting behind a switch request are those that could not have gone before the other side's, by the priorities at the turn's start: the one that was chosen, which put back gives the battle again, and any that waits when it is played instead; and the same for the battles built from their descriptions", ordering dex)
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
  | it <- ["choicescarf", "choiceband", "choicespecs", "assaultvest", "leftovers", "shedshell", "lightclay", "metronome", "whiteherb"], ab <- ["pressure", "magnetpull", "prankster", "unburden", "klutz", "dancer", "truant"] ] [] dex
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
  kind <- forAll (Gen.frequency [(8, pure (0 :: Int)), (4, pure 1), (2, pure 2), (8, pure 3), (1, pure 4), (1, pure 5)])
  case kind of
    0 -> genPointUntil dex (genTeamsFor dex) waiting
    1 -> forAll Gen.bool >>= \second -> genPointUntil dex (earlyTeams dex) (if second then twice else early)
    2 -> genPointUntil dex (readyTeams dex) waiting
    -- (two that trace nothing, for each has Trace)
    5 -> forAll (Gen.element [AtMove, AtSwitch]) >>= genPointWith dex (kitTeams [("trace", "leftovers", Gen.shuffle ["uturn", "solarbeam", "surf"])] [] dex)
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
  b' <- genAt dex
  -- (the battle built from its description too)
  fromView <- forAll (Gen.frequency [(4, pure False), (1, pure True)])
  b <- if fromView && bTurn b' >= 1 && isNothing (excluded b') && (case request b' of { Finished _ -> False; _ -> True }) then evalEither (parseView dex (BL.toStrict (A.encode (describe dex b')))) >>= evalEither . buildBattle dex else pure b'
  p <- forAll (Gen.element ([q | q <- [P1, P2], bRequest b == ReqSwitch, hasQueued q b] ++ [P1, P2]))
  t <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b p)
  let b1 = suppose dex p t b
      m0 = activeMon p b
      dead = sHasActive (sideOf p b) && (beingReplaced m0 || case request b of { Finished _ -> True; _ -> False })
      loose = unsure dex b
      -- (a lock into Struggle goes at the turn's end, here at once)
      ignored = (bRequest b /= ReqMove && monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0))) 
      queued = [acArg ac | ac <- SV.toList (bQueue b), mine p b ac]
      -- (what the function says it drops: the volatiles of a move that prepared itself and waits no more, those that an item or an ability has left behind, a Terastallization to come, what a rejected choice
      -- told the side; a lock goes with the item at the turn's end, here at once)
      -- (and a Sketch changes the moves of the Pokemon, not those of its set)
      strip = sketched . strip' . calm
      -- (a flinch that no line has told, of the other side too; and what a Truant would do next, while no ability counts)
      calm x = foldl (\y s -> if sHasActive (sideOf s y) then modifyMon (activeActor s y) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CFlinch && not (s == p && i == fromEnum CTruant && ignoringAbility dex y (activeActor s y))) (monVolatiles m)}) y else y) x [P1, P2]
      sketched x = modifySide p (\s -> s {sSetSpreads = SV.imap (\o sp -> let m = monOf x (Actor p o) in if monTransformed m then sp else sp {spMoves = U.fromList (map msMove (SV.toList (monMoves m)))}) (sSetSpreads s)}) x
      strip' x = if sHasActive (sideOf p x) then modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum ([CCounter, CMirrorCoat, CChillyReception, CFlinch] ++ [CChoiceLock | itemId dex (monItem m) `notElem` ["choiceband", "choicescarf", "choicespecs"]] ++ [CMetronome | itemId dex (monItem m) /= "metronome"] ++ [CUnburden | abilityId dex (monAbility m) /= "unburden"] ++ [CTruant | abilityId dex (monAbility m) /= "truant"])) (monVolatiles m)}) (unasked p x) {bQueue = SV.filter (\ac -> not (acKind ac == KTerastallize && acActor ac == Just (activeActor p x))) (bQueue x)} else x
      -- (which move is queued, and what prepares it, is for 'queueMove' to say)
      still x = x {bQueue = SV.map (\ac -> if mine p x ac then ac {acPriority = 0, acSpeed = 0, acFractional = 0, acArg = unknownMove, acOrder = 200, acPranksterBoosted = False, acSource = -1} else ac) (SV.filter (\ac -> not (acKind ac `elem` [KPriorityChargeMove, KBeforeTurnMove] && acActor ac == Just (activeActor p x))) (bQueue x))}
      unlocked x = if not (loose && sHasActive (sideOf p x)) then x else modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum [CChoiceLock, CMetronome]) (monVolatiles m), monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)}) x
      -- (whether a Binding Band counted when the move was used)
      unbound x = let q = if p == P1 then P2 else P1 in if not (loose && sHasActive (sideOf q x)) then x else modifyMon (activeActor q x) (\m -> m {monVolatiles = SV.map (\(Volatile i st) -> Volatile i (if i == fromEnum CPartiallyTrapped then st {esB = esB st .&. complement 15} else st)) (monVolatiles m)}) x
      -- (a description does not say what a request hid)
      told x = if fromView then foldl (\y s -> if sHasActive (sideOf s y) then modifyMon (activeActor s y) (\m -> m {monTurn = (monTurn m) {mtHidden = 0}}) y else y) x [P1, P2] else x
      same x = told (plain dex p (plain dex (if p == P1 then P2 else P1) (still (unbound (unlocked x)))))
  annotateShow (map (condName . toEnum) (vols m0), itemId dex (monItem m0), abilityId dex (monAbility m0), queued)
  annotateShow ([(mvId (moveData dex (msMove ms)), msPP ms) | ms <- SV.toList (monMoves m0)], monLastMove m0, [(i, esA st) | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock])
  let them = activeMon (if p == P1 then P2 else P1) b
  annotateShow ("the other side" :: String, itemId dex (monItem them), abilityId dex (monAbility them), if monLastMove them < 0 then "" else mvId (moveData dex (monLastMove them)), monSwitchFlag them, monActiveTurns them, map (condName . toEnum) (vols them), bTurn b)
  if ignored then label "excluded: a Struggle in the middle of a turn" else stateDiff (same (strip b)) (same b1) === []
  annotate "the queued move is not known"
  [(acArg ac, acPriority ac, acSpeed ac) | ac <- SV.toList (bQueue b1), mine p b1 ac] === [(unknownMove, 0, 0) | _ <- queued]
  queuedMove p b1 === (if null queued || dead then Nothing else Just unknownMove)
  annotate "a Trace opposite looks for an ability as soon as one is supposed where none was described"
  let tracing = not dead && sHasActive (sideOf p b) && sHasActive (sideOf (if p == P1 then P2 else P1) b) && not (monTransformed m0) && abilityId dex (monAbility them) == "trace" && not (monFainted them || monHp them <= 0) && monAbility m0 == monSetAbility m0 && monBaseAbility m0 == monSetAbility m0
      q' = if p == P1 then P2 else P1
      bare = modifyMon (activeActor q' b) (\m -> m {monAbilityState = (monAbilityState m) {esA = 0}}) (modifyMon (activeActor p b) (\m -> m {monAbility = dxAbNoability dex, monSetAbility = dxAbNoability dex, monBaseAbility = dxAbNoability dex}) b)
  when tracing $ monAbilityState (activeMon q' (suppose dex p t bare)) === monAbilityState them
  classify "a Trace opposite" tracing
  annotate "an Ability Shield that was there or not does not matter for a Trace"
  let shield = mapSets (\_ s -> s {ssItem = dxItAbilityshield dex}) t
  when (sHasActive (sideOf p b) && not dead && abilityId dex (monAbility m0) `elem` ["trace", "unnerve"]) $ monAbilityState (activeMon p (suppose dex p t (suppose dex p shield b))) === monAbilityState (activeMon p b1)
  annotate "when a Truant loafs is what its moves say"
  let given ab = mapSets (\_ s -> s {ssAbility = M.findWithDefault 0 ab (dxAbilityIx dex)}) t
      ownAbility = sHasActive (sideOf p b) && not dead && not (monTransformed m0) && monAbility m0 == monSetAbility m0 && monBaseAbility m0 == monSetAbility m0 && not (ignoringAbility dex b (activeActor p b))
      loafs x = fromEnum CTruant `elem` vols (activeMon p x)
      lastResult = if monMoveThisTurnResult m0 == MoveUndefined then monMoveLastTurnResult m0 else monMoveThisTurnResult m0
      truant = ownAbility && abilityId dex (monAbility m0) == "truant" && not fromView && monLastMoveUsed m0 >= 0 && (monActiveMoveActions m0 == 1 || lastResult == MoveTrue)
      charging = ownAbility && fromEnum CTwoTurnMove `elem` vols m0 && monActiveMoveActions m0 >= 1 && not (hasQueued p b)
  when truant $ loafs (suppose dex p t (suppose dex p (given "pressure") b)) === loafs b
  when (charging && abilityId dex (monAbility m0) /= "truant") $ assert (loafs (suppose dex p (given "truant") b))
  classify "a Truant whose phase its moves say" truant
  classify "a charge" charging
  annotate "a lock into a move that the battle does not name among the Pokemon's own"
  let nameless = modifyMon (activeActor p b) (\m -> m {monMoves = SV.filter ((/= monLastMove m) . msMove) (monMoves m), monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CChoiceLock) (monVolatiles m)}) b
      ownLock = sHasActive (sideOf p b) && not dead && not loose && not ignored && not (monTransformed m0) && monItem m0 == sSetItems (sideOf p b) U.! activeOrig (sideOf p b) && [esA st | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock] == [monLastMove m0] && SV.any ((== monLastMove m0) . msMove) (monMoves m0) && SV.length (monMoves m0) > 1
      lockOf x = [(i, esA st) | Volatile i st <- SV.toList (monVolatiles (activeMon p x)), i == fromEnum CChoiceLock]
      usedOf x = [msUsed ms | ms <- SV.toList (monMoves (activeMon p x)), msMove ms == monLastMove m0]
  classify "a lock into a move that is not named" ownLock
  when ownLock $ (lockOf (suppose dex p t nameless), usedOf (suppose dex p t nameless)) === (lockOf b1, usedOf b)
  classify "a battle built from a description" (fromView && bTurn b >= 1)
  annotate "nothing that the other side has not been told is left at a switch request, nor on the bench"
  when (bRequest b /= ReqMove) $
    assert (and [monHiddenDisabled m == 0 && not (monTrapped m) && (monActive m || not (SV.any msDisabled (monMoves m))) | m <- SV.toList (sMons (sideOf (if p == P1 then P2 else P1) b1))])
  annotate "the speeds are those that the engine works out"
  when (not dead && not (monTransformed m0)) $
    [monSpeed (activeMon s b1) | s <- [P1, P2], sHasActive (sideOf s b1)] === [sp | s <- [P1, P2], sHasActive (sideOf s b1), let (sp, _) = fst (runSample (mkSMGen 0) (EM.runEng (getActionSpeed dex (activeActor s b1)) b1))]
  annotate "a set with other HP alone leaves the stats as they are, those that a move has changed too"
  when (sHasActive (sideOf p b)) $ monStats (activeMon p (suppose dex p (mapSets (\_ s -> s {ssEvs = ssEvs s U.// [(0, 0)]}) t) b)) === monStats m0
  annotate "a Power Trick that a change of forme has undone is not done again"
  let bulky = mapSets (\_ s -> s {ssEvs = ssEvs s U.// [(1, 4), (2, 252)]}) t
      tricked = modifyMon (activeActor p b) (\m -> m {monVolatiles = SV.snoc (monVolatiles m) (Volatile (fromEnum CPowerTrick) noEffectState)}) b
      statsOf t' w = monStats (activeMon p (suppose dex p t' w))
      plainStats = sHasActive (sideOf p b) && not dead && not (monTransformed m0) && fromEnum CPowerTrick `notElem` vols m0 && statsOf bulky b /= monStats m0 && stAtk (monStats m0) /= stDef (monStats m0) && stDef (statsOf bulky b) /= stDef (monStats m0) && stAtk (statsOf bulky b) /= stAtk (monStats m0)
  when plainStats $ statsOf bulky tricked === statsOf bulky b
  classify "a Power Trick undone" plainStats
  let locked = fromEnum CChoiceLock `elem` vols m0
  -- (at a rate about 1 in 100, which 400 cases may miss: told, and not asked for)
  classify "a Truant that loafs next" (sHasActive (sideOf p b) && fromEnum CTruant `elem` vols m0)
  cover 1 "a Choice lock that was compared" (locked && not loose)
  cover 1 "a move was disabled at a move request" (bRequest b == ReqMove && SV.any msDisabled (monMoves m0))
  cover 10 "a move waited" (not (null queued))
  cover 1 "a switch request before the turn's moves" (early b)
  classify "a second switch request after a pivot" (twice b)
  classify "a move that the other side did not know to be disabled, at a switch request" (bRequest b /= ReqMove && monHiddenDisabled them /= 0)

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
        ab <- if monAbility m == monSetAbility m && monBaseAbility m == monSetAbility m && blank (monAbilityState m) && all ((`notElem` vols m) . fromEnum) [CUnburden, CMetronome] &&
          -- (one that has loafed has told of its Truant)
          not (abilityId dex (monAbility m) == "truant" && (monActiveMoveActions m > 1 || monActiveTurns m > 1)) && monAbilityState (startedAbility dex False (sTotalFainted side) b (Actor p o) m) == monAbilityState m then Gen.maybe (Gen.frequency [(9, Gen.element (supportedAbilities dex)), (1, pure "truant")]) else pure Nothing
        ty <- Gen.maybe (Gen.int (Range.linear 0 17))
        ev <- Gen.maybe ((,) <$> Gen.int (Range.linear 1 5) <*> Gen.element [0, 252])
        pure s { ssEvs = maybe (ssEvs s) (\e -> ssEvs s U.// [e]) ev, ssItem = maybe (ssItem s) (ix (dxItemIx dex)) it, ssAbility = maybe (ssAbility s) (ix (dxAbilityIx dex)) ab, ssTeraType = if monTerastallized m then ssTeraType s else maybe (ssTeraType s) Just ty }
      redrawn = (\sets -> mapSets (\o _ -> sets !! o) own) <$> traverse other' (zip [0 ..] (teamSets own))
  tA <- forAllWith (const "the supposed sets") redrawn
  tB <- forAllWith (const "the real sets") redrawn
  let names t = [(itemId dex (ssItem s), abilityId dex (ssAbility s)) | s <- teamSets t]
      real = suppose dex p tB b
      -- (with another move queued)
      other2 = real {bQueue = SV.map (\ac -> if mine p real ac then ac {acArg = 1, acPriority = 1} else ac) (bQueue real)}
      m0 = activeMon p b
      -- (a transformed Pokemon stays as it is but for the move it has chosen; so does the lock of one that used Struggle last, or that Dancer made copy the move)
      waits x = (queuedMove p x, [(acKind ac, acActor ac, acArg ac) | ac <- SV.toList (bQueue x)])
      copied = or [esA st /= monLastMove m0 | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock]
      excluded = not (sHasActive side) || copied || (monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0)))
  annotateShow (names tA, names tB, o0)
  if monTransformed m0 then waits (suppose dex p tA b) === waits (suppose dex p tA other2) else if excluded then label "excluded: no active Pokemon, or one that used a move that is not its own" else do
    -- (what a rejected choice told the other player goes where the sets in between do not bear it out)
    let x = unasked (other p) (suppose dex p tA b)
        y = unasked (other p) (suppose dex p tA other2)
    stateDiff (states (plain dex p x)) (states (plain dex p y)) === []
    vols (activeMon p x) === vols (activeMon p y)
    waits x === waits y
  cover 0.5 "a supposed Truant that loafs next" (sHasActive side && fromEnum CTruant `elem` vols (activeMon p (suppose dex p tA b)))
  cover 40 "another item before" (any (\(a, c) -> ssItem a /= ssItem c) (zip (teamSets tB) (teamSets own)))
  cover 1 "a lock in the supposed battle or in the real one, and not in both" ((fromEnum CChoiceLock `elem` vols (activeMon p (suppose dex p tA b))) /= (fromEnum CChoiceLock `elem` vols m0))
  where
    states = id
    ix table name = M.findWithDefault noItem name table

-- | Pivots and moves that make their user leave, moves with priorities and moves whose priority an ability changes; holders of an Eject Pack that Sticky Web makes leave again.
orderTeams :: Dex -> Gen (Team, Team)
orderTeams = kitTeams
  ([ (ab, it, (\m ms -> m : "stickyweb" : take 2 ms) <$> Gen.element pivots <*> Gen.shuffle others)
  | ab <- ["prankster", "galewings", "triage", "neutralizinggas", "gluttony", "gooey"], it <- ["ejectpack", "ejectpack", "leftovers", "sitrusberry"] ]
  -- (a flinch behind a pivot)
  <> [ (ab, "kingsrock", (\m -> ["uturn", "flipturn", m]) <$> Gen.element others) | ab <- ["serenegrace", "stench"] ]
  -- (fractions of a priority)
  <> [ (ab, it, (\ms -> "uturn" : "tackle" : take 2 ms) <$> Gen.shuffle ["swordsdance", "counter", "quickattack", "partingshot"]) | (ab, it) <- [("pressure", "laggingtail"), ("stall", ""), ("myceliummight", ""), ("pressure", "quickclaw"), ("gluttony", "custapberry")] ]
  -- (what the hit changes of what could be chosen: a berry that a Stuff Cheeks needs, or that allows a Belch once it is eaten; a move that a Throat Chop silences, whose contact makes its user leave; an item that a
  -- Pickpocket takes from the user; and an Imprison that leaves)
  <> concat (replicate 3 (
     [ (ab, "sitrusberry", (\m o -> [m, o] <> ["stuffcheeks" | o /= "stuffcheeks"] <> ["belch" | o /= "belch"]) <$> Gen.element pivots <*> Gen.element others) | ab <- ["prankster", "gluttony", "gooey"] ]
  <> [ ("gooey", "ejectpack", (\o -> ["throatchop", "hypervoice", o]) <$> Gen.element (filter (/= "hypervoice") others)) ]
  <> [ (ab, it, Gen.shuffle ["uturn", "swordsdance", "quickattack", "imprison"]) | (ab, it) <- [("pickpocket", ""), ("pickpocket", "airballoon"), ("pressure", "assaultvest"), ("pressure", "ejectpack")] ]))) []
  where
    pivots = ["uturn", "flipturn", "partingshot", "scaleshot", "closecombat", "chillyreception", "teleport", "throatchop"]
    others = ["hypervoice", "belch", "quickattack", "bravebird", "aerialace", "drainingkiss", "swordsdance", "focuspunch", "beakblast", "counter", "earthquake", "suckerpunch", "dragontail", "extremespeed", "knockoff"]

-- (a move request with Sticky Web on a side)
webbed :: Dex -> Battle -> Bool
webbed dex b = bRequest b == ReqMove && or [(cnId <$> dxFieldConds dex V.!? cnd) == Just "stickyweb" | p <- [P1, P2], CondEntry cnd _ <- SV.toList (sConds (sideOf p b))]

-- | A turn from a move request: at each switch request behind which a side's move waits, the moves that it may be.
ordering :: Dex -> Property
ordering dex = withDiscards 1000000 $ property $ do
  b0 <- forAll (Gen.frequency [(4, pure (0 :: Int)), (4, pure 1), (3, pure 2), (2, pure 3), (3, pure 4), (3, pure 5), (1, pure 6), (2, pure 7), (1, pure 8)]) >>= \kind -> case kind of
    0 -> genPointWith dex (orderTeams dex) AtMove
    1 -> genPointUntil dex (orderTeams dex) (webbed dex)
    2 -> genPointUntil dex (earlyTeams dex) (webbed dex)
    3 -> genPointWith dex (readyTeams dex) AtMove
    8 -> genPointUntil dex (kitTeams [("prankster", "leftovers", (\ms -> "imprison" : take 3 ms) <$> Gen.shuffle ["uturn", "partingshot", "quickattack", "tackle", "voltswitch"])] [] dex) (\b -> bRequest b == ReqMove && any (\s -> sHasActive (sideOf s b) && fromEnum CImprison `elem` vols (activeMon s b)) [P1, P2])
    4 -> genPointUntil dex (lockTeams dex) (\b -> bRequest b == ReqMove && any (\s -> sHasActive (sideOf s b) && hardLocked (activeMon s b)) [P1, P2])
    6 -> genPointUntil dex (roundTeams dex) (\b -> bRequest b == ReqMove && any (\s -> sHasActive (sideOf s b) && spId (speciesData dex (monSpecies (activeMon s b))) == "cramorantgulping") [P1, P2])
    7 -> genPointWith dex (kitTeams [("serenegrace", "kingsrock", pure ["uturn", "flipturn", "voltswitch"])] [] dex) AtMove
    _ -> genPointWith dex (genTeamsFor dex) AtMove
  when (request b0 /= Awaiting MoveRequest True True) discard
  p <- forAll (Gen.element [P1, P2])
  let q = if p == P1 then P2 else P1
      moves s = [c | c <- legalChoices b0 s, case c of { Switch _ -> False; _ -> True }]
      idOf s c = case c of { Move j -> named s j; MoveTera j -> named s j; _ -> "a switch" }
      named s j = if mustStruggle b0 s then "struggle" else maybe "" (mvId . moveData dex . msMove) (monMoves (activeMon s b0) SV.!? (j - 1))
      leaving = [c | c <- moves q, idOf q c `elem` ["uturn", "voltswitch", "flipturn", "partingshot", "teleport", "chillyreception", "batonpass"]]
  cP <- forAll (Gen.element (moves p))
  cQ <- forAll (Gen.element (moves q <> concat (replicate 4 leaving) <> [c | c@(Switch _) <- legalChoices b0 q]))
  seed <- forAll (Gen.word64 Range.linearBounded)
  let answer c d = if p == P1 then (c, d) else (d, c)
      behind n b
        | bRequest b /= ReqSwitch || not (hasQueued p b) || beingReplaced (activeMon p b) = []
        | n == 0 = [b]
        | otherwise = b : case legalChoices b q of
            [] -> []
            cs -> either (const []) (behind (n - 1 :: Int)) (run n (step dex b (answer Nothing (Just (cs !! (fromIntegral (seed `quot` 7) `mod` length cs))))))
      run n = fst . runSample (mkSMGen (seed + fromIntegral n))
      turn n c = run (n :: Int) (step dex b0 (answer (Just c) (Just cQ)))
      points = either (const []) (behind 2) (turn 9 cP)
      begun = case cQ of { Switch _ -> False; _ -> True }
  annotate "none waits once the battle is over"
  case turn 9 cP of
    Right b | Finished _ <- request b -> [(queuedMoves dex s b0 cQ b, queuedMove s b) | s <- [P1, P2]] === [([], Nothing), ([], Nothing)]
    _ -> pure ()
  when (null points) discard
  t0 <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b0 p)
  let start = suppose dex p t0 b0
      m0 = activeMon p b0
      a = activeActor p b0
      them = activeActor q b0
      told = begun && idOf p cP `elem` ["focuspunch", "beakblast"]
      forced = hardLocked m0 || mustStruggle b0 p
      -- (the moves that wait when they are played instead of the one that was chosen, with a Terastallization or without as that one, for both players see it)
      other' = [slot | c <- moves p, turned c == turned cP, n <- [9 .. 12], Right b <- [turn n c], not (null (behind 0 b)), not (begun && idOf p c `elem` ["focuspunch", "beakblast"]), slot <- slotsOf p b]
      -- (the priorities at the turn's start; an Ogerpon and a Terapagos change their ability as they Terastallize, which may end a gas or a terrain, and one that comes to the ground by its new type may use a Grassy Glide first)
      prio x y mv = 10 * fst (fst (runSample (mkSMGen 0) (EM.runEng (movePriorityEvent dex x (Just y) mv) b0))) - (if tails x || abilityOf x == "myceliummight" && mvStatus mv then 1 else 0)
      abilityOf x = abilityId dex (monAbility (monOf b0 x))
      itemOf x = itemId dex (monItem (monOf b0 x))
      tails x = itemOf x `elem` ["laggingtail", "fullincense"] || abilityOf x == "stall"
      -- (a fraction that is drawn or that a low HP gives, and one that a gas may keep away)
      drawn x = itemOf x `elem` ["quickclaw", "custapberry"] || abilityOf x == "quickdraw" || (tails x || abilityOf x == "myceliummight") && (abilityOf x == "klutz" || any (\y -> abilityOf y == "neutralizinggas") [a, them])
      foe = if not begun then Nothing else M.lookup (idOf q cQ) (dxMoveIx dex)
      sure = not (any drawn [a, them]) && not (any (\s -> hardLocked (activeMon s b0) || mustStruggle b0 s || (turned (if s == p then cP else cQ) && (any (`T.isPrefixOf` spId (speciesData dex (monSpecies (activeMon s b0)))) ["ogerpon", "terapagos"] || SV.any ((== "grassyglide") . mvId . moveData dex . msMove) (monMoves (activeMon s b0))))) [p, q])
      turned c = case c of { MoveTera _ -> True; _ -> False }
      slots0 = [j - 1 | Move j <- moves p]
      mv i = moveData dex (msMove (monMoves m0 SV.! i))
      narrow keep xs = case filter keep xs of { [] -> xs; ys -> ys }
      fits i = maybe True (\f -> prio a them (mv i) <= prio them a (moveData dex f)) foe
      quiet i = not begun || mvId (mv i) `notElem` ["focuspunch", "beakblast"]
      expected = narrow quiet (narrow fits slots0)
  annotateShow (idOf p cP, idOf q cQ, abilityId dex (monAbility m0), abilityId dex (monAbility (activeMon q b0)), itemId dex (monItem m0), itemId dex (monItem (activeMon q b0)))
  forM_ points $ \b -> do
    t <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b p)
    let x = suppose dex p t b
        options = queuedMoves dex p start cQ x
        real = slotsOf p b
    annotateShow (options, real, other', expected)
    annotate "it cannot be played on before the move is known, and can be then; and no flinch that nobody has seen is left"
    let on w = [run 13 (step dex w (answer Nothing (Just c))) | c : _ <- [legalChoices w q]]
        refused r = case r of { Left (MissingChoice s) -> s == p; _ -> False }
    assert (all refused (on x))
    assert (not (any refused (on (foldr (\slot _ -> queueMove dex p start cQ slot x) x real))))
    [s | s <- [P1, P2], sHasActive (sideOf s x), fromEnum CFlinch `elem` vols (activeMon s x)] === []
    annotate "the move that was chosen is one of them, and put back gives the battle again"
    assert (all (`elem` options) real)
    forM_ real $ \slot -> prepared p (queueMove dex p start cQ slot x) === prepared p b
    annotate "and so does a battle that has the hit in the volatile alone"
    forM_ real $ \slot -> prepared p (queueMove dex p start cQ slot (modifyMon a (\m -> m {monTurn = (monTurn m) {mtAttackedBy = SV.empty}}) b)) === prepared p b
    annotate "or that has it in the hits alone, for a Focus Punch"
    forM_ real $ \slot -> prepared p (queueMove dex p start cQ slot (modifyMon a (\m -> m {monVolatiles = SV.map (\(Volatile i st) -> Volatile i (if i == fromEnum CFocusPunch then st {esA = -1} else st)) (monVolatiles m)}) b)) === prepared p b
    annotate "and with the charge left out, where the move is the only one"
    when (options == real) $ forM_ real $ \slot -> do
      let silentB = modifyMon a (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum [CFocusPunch, CBeakBlast]) (monVolatiles m)}) b
      when (slot `elem` queuedMoves dex p start cQ silentB) $ prepared p (queueMove dex p start cQ slot silentB) === prepared p b
    annotate "a charge that a description leaves out is ruled out only where another move could have waited"
    let untold = modifyMon a (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum [CFocusPunch, CBeakBlast]) (monVolatiles m)}) x
    when (sure && not forced) $ queuedMoves dex p start cQ untold === expected
    annotate "a charge that the log has told of, and that the set does not have or has no PP for, is none of its moves"
    when (told && not forced) $ do
      let charging mv' = mvId (moveData dex mv') `elem` ["focuspunch", "beakblast"]
          otherSet = mapSets (\_ s -> s {ssMoves = [if charging mv' then dxMoveIx dex M.! "splash" else mv' | mv' <- ssMoves s]})
          spent = modifyMon a (\m -> m {monMoves = SV.map (\ms -> if charging (msMove ms) then ms {msPP = 0} else ms) (monMoves m)}) start
      -- (one that has transformed has the moves that it copied, whatever its set)
      unless (monTransformed m0) $ queuedMoves dex p (suppose dex p (otherSet t0) b0) cQ (suppose dex p (otherSet t) b) === []
      when (length slots0 > 1) $ queuedMoves dex p spent cQ x === []
    annotate "one that is none of them changes nothing"
    stateDiff (queueMove dex p start cQ 99 x) x === []
    annotate "what an Imprison of its own forbids the other side changes nothing of what it may have queued"
    let theirs = map msMove (SV.toList (monMoves (activeMon q b0)))
        copying = mapSets (\o s -> if o == activeOrig (sideOf p b0) then s {ssMoves = theirs} else s)
        freed w = modifyMon a (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CImprison) (monVolatiles m)}) w
        imprisons = fromEnum CImprison `elem` vols m0
    when imprisons $ queuedMoves dex p (suppose dex p (copying t0) b0) cQ (suppose dex p (copying t) b) === queuedMoves dex p (suppose dex p (copying t0) (freed b0)) cQ (suppose dex p (copying t) (freed b))
    classify "an Imprison" imprisons
    annotate "nor does a choice of a move that is disabled with nothing of this side to blame"
    let slotQ = case cQ of { Move j -> j - 1; MoveTera j -> j - 1; _ -> -1 }
        barred = modifyMon them (\m -> m {monMoves = SV.imap (\i ms -> if i == slotQ then ms {msDisabled = True} else ms) (monMoves m)}) start
    when (not imprisons && slotQ >= 0 && cQ `notElem` legalChoices barred q) $ queuedMoves dex p barred cQ x === []
    annotate "nor does a battle of another turn or of other teams, or of other moves"
    let turnedRound = modifyMon a (\m -> m {monMoves = SV.reverse (monMoves m)}) start
    when (map msMove (SV.toList (monMoves (monOf turnedRound a))) /= map msMove (SV.toList (monMoves (monOf start a)))) $ queuedMoves dex p turnedRound cQ x === []
    queuedMoves dex p start {bTurn = bTurn start - 1} cQ x === []
    queuedMoves dex p (modifySide q (\s -> s {sMons = sMons s <> SV.take 1 (sMons s)}) start) cQ x === []
    queuedMoves dex p (modifySide q (\s -> s {sSetSpreads = SV.map (\sp -> sp {spSpecies = spSpecies sp + 1}) (sSetSpreads s)}) start) cQ x === []
    annotate "nor does a choice of the other side that names no move"
    let impossible = [Move (-10000), Move 0, MoveTera 9, Switch 0, Switch 99, Team [1 .. SV.length (sMons (sideOf q b0))]] <> [TestFight | not (hardLocked (activeMon q b0)), not (mustStruggle b0 q)]
            -- (a move that is disabled with nothing of this side to blame)
            <> [Move i | not (mustStruggle b0 q), not (hardLocked (activeMon q b0)), fromEnum CImprison `notElem` vols m0, (i, ms) <- zip [1 ..] (SV.toList (monMoves (activeMon q b0))), msDisabled ms]
    forM_ impossible $ \c -> (queuedMoves dex p start c x, stateDiff (queueMove dex p start c (head (options <> [0])) x) x) === ([], [])
    annotate "a move that the log has told of, or that was the only one, is known"
    when (told || forced) $ options === real
    annotate "any that waits when it is played instead is one of them"
    unless told $ assert (all (`elem` options) other')
    annotate "and they are those that the priorities allow"
    when (sure && not told && not forced) $ options === expected
    annotate "which move is queued does not matter"
    forM_ options $ \slot -> do
      let y = queueMove dex p start cQ slot x
      queuedMove p y === Just slot
      stateDiff (plain dex p (suppose dex p t y)) (plain dex p x) === []
      queuedMoves dex p start cQ y === options
    annotate "a set with another spread is the same here"
    let spread = mapSets (\_ s -> s {ssEvs = ssEvs s U.// [(0, if ssEvs s U.! 0 > 100 then 0 else 252)]})
    queuedMoves dex p (suppose dex p (spread t0) b0) cQ (suppose dex p (spread t) b) === options
    annotate "the battles built from the descriptions"
    when (isNothing (excluded b0) && isNothing (excluded b)) $ do
      built <- forM [(t0, b0), (t, b)] $ \(sets, w) -> do
        view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex w))))
        suppose dex p sets <$> evalEither (buildBattle dex view)
      case built of
        [start', x'] -> do
          queuedMoves dex p start' cQ x' === options
          -- (the category of a hit is worked out from the stats as they are now, which the hit may have changed)
          unless (any (\at -> mvId (moveData dex (atMove at)) `elem` ["photongeyser", "terablast", "terastarstorm", "shellsidearm"] && any (\y -> monBoosts (activeMon y b) /= monBoosts (activeMon y b0)) [p, q]) (SV.toList (monAttackedBy (activeMon p b)))) $
            forM_ real $ \slot -> do
              let y' = queueMove dex p start' cQ slot x'
              prepared p y' === prepared p b
              unless (null [() | at <- SV.toList (monAttackedBy (activeMon p b)), atThisTurn at]) $ bLastSuccessfulMoveThisTurn y' === bLastSuccessfulMoveThisTurn b
        _ -> failure
  let changed = or [map msDisabled (SV.toList (monMoves (activeMon p (suppose dex p t b)))) /= map msDisabled (SV.toList (monMoves m0)) | b <- points, Just t <- [setsNow dex b p]]
  cover 5 "a second request" (length points > 1)
  cover 2 "a switch, and not a move, came first" (not begun)
  cover 5 "a move is ruled out by its priority" (begun && any (not . fits) slots0)
  cover 10 "there is more than one move it could be" (not told && not forced && length expected > 1)
  cover 2 "a move that prepares itself, and that the log does not tell of" (not told && idOf p cP `elem` ["counter", "mirrorcoat", "chillyreception", "focuspunch", "beakblast"])
  cover 0.5 "a move that the log has told of" told
  cover 0.5 "a locked move" (hardLocked m0)
  -- (at a rate about 1 in 100, which 400 cases may miss: told, and not asked for)
  classify "what could be chosen has changed since the turn's start" changed
  classify "a flinch that nobody has seen" (or [fromEnum CFlinch `elem` vols (activeMon s b) | b <- points, s <- [P1, P2], sHasActive (sideOf s b)])
  cover 0.1 "a Round after a Round" (any (\b -> or [acSource ac >= 0 | ac <- SV.toList (bQueue b), mine p b ac]) points)
  cover 0.2 "a fraction of a priority" (sure && any (\x -> tails x || abilityOf x == "myceliummight") [a, them])
  cover 0.5 "a Neutralizing Gas" (any (\s -> abilityId dex (monAbility (activeMon s b0)) == "neutralizinggas") [P1, P2])

-- | The moves that a side has queued, as 'queuedMoves' numbers them.
slotsOf :: Player -> Battle -> [Int]
slotsOf p b = [acArg ac | ac <- SV.toList (bQueue b), mine p b ac]

-- | What a queued move is and has prepared: the queue without a Terastallization to come, and the volatiles of the moves that prepare themselves.
prepared :: Player -> Battle -> ([(ActionKind, Maybe Actor, Int, Int, Int)], [(Int, Int, Int, Int)])
prepared p b =
  ( [(acKind ac, acActor ac, acArg ac, acOrder ac, acSource ac) | ac <- SV.toList (bQueue b), acKind ac /= KTerastallize]
  , sort [(i, esA st, esB st, esDuration st) | Volatile i st <- SV.toList (monVolatiles (activeMon p b)), i `elem` map fromEnum [CCounter, CMirrorCoat, CChillyReception, CFocusPunch, CBeakBlast]] )

-- | A Round after a Round, and a switch request between them: a Cramorant with its catch lowers the Defense of a foe that holds an Eject Pack.
roundTeams :: Dex -> Gen (Team, Team)
roundTeams dex = (,) <$> team "cramorant" "gulpmissile" "" ["surf", "round"] <*> team "garchomp" "roughskin" "ejectpack" ["round", "swordsdance"]
  where
    team species ability item moves = do
      sets <- Gen.list (Range.singleton 3) (Gen.shuffle moves)
      either (error . show) pure (parseTeam dex (Array (V.fromList [A.object
        [ "species" A..= (species :: T.Text), "ability" A..= (ability :: T.Text), "item" A..= (item :: T.Text), "moves" A..= (ms :: [T.Text]), "nature" A..= ("hardy" :: T.Text), "level" A..= (100 :: Int)
        , "evs" A..= A.object [k A..= (0 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]], "ivs" A..= A.object [k A..= (31 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]], "gender" A..= ("M" :: T.Text) ] | ms <- sets])))

-- | Pivots, and moves that lock their user in or cost it a turn.
lockTeams :: Dex -> Gen (Team, Team)
lockTeams = kitTeams [(ab, "leftovers", (\m n -> [m, n]) <$> Gen.element ["uturn", "voltswitch", "partingshot"] <*> Gen.element ["outrage", "petaldance", "hyperbeam", "gigaimpact", "solarbeam", "dig", "sleeptalk"]) | ab <- ["pressure", "dancer"]] []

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
      bound p = [st | sHasActive (sideOf p b), Volatile j st <- SV.toList (monVolatiles (activeMon p b)), j == fromEnum CPartiallyTrapped]
      effects = [LastingBind p | p <- [P1, P2], not (null (bound p))] ++ [LastingWeather | fWeather f >= 0] ++ [LastingTerrain | fTerrain f >= 0] ++ [LastingSide p i | p <- [P1, P2], i <- sideIds p]
      left x e = case e of
        LastingWeather -> esDuration (fWeatherState (bField x))
        LastingTerrain -> esDuration (fTerrainState (bField x))
        LastingBind p -> sum [esDuration st | Volatile j st <- SV.toList (monVolatiles (activeMon p x)), j == fromEnum CPartiallyTrapped]
        LastingSide p i -> sum [esDuration st | CondEntry j st <- SV.toList (sConds (sideOf p x)), j == i]
  e <- forAllWith show (Gen.element (LastingWeather : effects))
  let b1 = setTurnsLeft [(e, n)] b
  [left b1 x | x <- effects] === [if x == e && left b x > 0 then n else left b x | x <- effects]
  setTurnsLeft [(e, left b e)] b1 === (if left b e > 0 then b else b1)
  cover 5 "an effect with an end" (left b e > 0)
