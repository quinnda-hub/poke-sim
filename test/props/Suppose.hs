{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle that a player supposes ("Engine.Suppose"). There is no referee for such a state, so the reference is the battle itself: with the sets that a side really has nothing changes
-- (what is worked out again is what the engine had), and what comes out does not depend on what the side really has where the other player cannot know it.
module Suppose (supposeProps, supposeCovered) where

import Data.Aeson (Value (..))
import Data.Bits (complement, (.&.))
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.String (fromString)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog hiding (Action)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Engine
import Engine.Dex (Dex (..), abilityId, itemId, moveData, mvId, supportedAbilities, supportedItems)
import Engine.Event (CondId (..), condName)
import Engine.Heard (refreshHeard)
import Engine.State
import Engine.Team (SetSpec (..), mapSets, teamSets)
import DamageQuery (Where (..), ejectButtonTeams, genPointUntil, genPointWith, kitTeams, ownSetJson, pivotTeams, teamsGen)
import Playout (genLockTeams, genTrapTeams, genVolatileTeams)
import World (stateDiff)

supposeProps :: Dex -> (Property -> Property) -> [(PropertyName, Property)]
supposeProps dex stat = [(fromString name, stat prop) | (name, prop) <- supposeCovered dex]

supposeCovered :: Dex -> [(String, Property)]
supposeCovered dex =
  [ ("a side supposed to have the sets it has is as it is, at every request: the Choice lock, the disabled moves, the trapping, the speeds, and the queued move, which is one of 'queuedMoves' unless it was known or prepares itself", ownSets dex)
  , ("a supposed side does not depend on what the side holds where the other player cannot know it: with other items, abilities and Tera types before, and with another move queued, it comes out the same", blind dex)
  , ("the turns an effect has left are those that were set, for the effects that were there and that end, and nothing else changes", turnsSet dex)
  ]

-- | Teams with Choice items and the moves whose lock or disabling matters, beside the usual ones, the pivots and the trappers. (In battles with
-- the moves and abilities of 'unsure' the lock is not compared: a Choice item that is swapped for another of its kind, or comes back, takes the lock away, one that did not count when a move was used never
-- made it, and the battle does not say so afterwards.)
genTeamsFor :: Dex -> Gen (Team, Team)
genTeamsFor dex = Gen.choice
  [ choiceTeams dex, choiceTeams dex, choiceTeams dex, teamsGen dex, pivotTeams dex, ejectButtonTeams dex, genLockTeams dex, genTrapTeams dex, genVolatileTeams dex ]

choiceTeams :: Dex -> Gen (Team, Team)
choiceTeams dex = kitTeams
  [ (ab, it, Gen.subsequence pool >>= \ms -> take 4 <$> Gen.shuffle (if length ms < 2 then take 4 pool else ms))
  | it <- ["choicescarf", "choiceband", "choicespecs", "assaultvest", "leftovers", "shedshell", "lightclay", "metronome", "whiteherb"], ab <- ["pressure", "magnetpull", "prankster", "unburden", "klutz"] ] [] dex
  where
    pool = ["uturn", "voltswitch", "earthquake", "gigatonhammer", "taunt", "encore", "disable", "torment", "knockoff", "sleeptalk", "outrage", "focuspunch", "counter", "reflect", "suckerpunch", "stuffcheeks", "partingshot", "protect"]

-- | A decision point: any, or a switch request that one side is asked while the other's move waits.
genAt :: Dex -> PropertyT IO Battle
genAt dex = do
  mid <- forAll Gen.bool
  if mid then genPointUntil dex (genTeamsFor dex) waiting else forAll (Gen.element [AtMove, AtMove, AtSwitch, AtAny]) >>= genPointWith dex (genTeamsFor dex)

waiting :: Battle -> Bool
waiting b = bRequest b == ReqSwitch && any (\p -> hasQueued p b) [P1, P2]

hasQueued :: Player -> Battle -> Bool
hasQueued p b = SV.any (mine p b) (bQueue b)

mine :: Player -> Battle -> Action -> Bool
mine p b ac = acKind ac == KMove && acActor ac == Just (activeActor p b)

-- | The side's sets as the battle holds them, if they make a team (a Sketch can leave a set that does not).
setsNow :: Dex -> Battle -> Player -> Maybe Team
setsNow dex b p = either (const Nothing) (Just . mapSets now) (parseTeam dex (Array (V.fromList [ownSetJson dex b p o | o <- [0 .. SV.length (sMons (sideOf p b)) - 1]])))
  where now o s = let m = monOf b (Actor p o) in s {ssItem = monItem m, ssAbility = monSetAbility m, ssMoves = map msMove (SV.toList (monMoves m)), ssTeraType = Just (monTeraType m)}

-- | What the comparisons leave out: the order of the volatiles and of the effects, the flags of the Pokemon on the bench, the stored event masks (compared as recomputed), and, at a switch request, the
-- disabled moves (they are worked out again before the next move request); and the cached speeds, which the engine refreshes before it goes on.
plain :: Dex -> Player -> Battle -> Battle
plain dex p b = refreshHeard dex (modifySide p (\s -> s {sMons = SV.map mon (sMons s)}) b {bEffectOrder = 0})
  where
    mon m = let m1 = if monActive m && bRequest b == ReqMove then m else m {monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m), monTurn = (monTurn m) {mtHidden = mtHidden (monTurn m) .&. complement 511}}
            in m1 {monSpeed = 0, monVolatiles = SV.fromList (sortOn (\(Volatile i _) -> i) (SV.toList (monVolatiles m)))}

-- | Whether the battle has something by which an item may have been swapped, or not have counted, when a move was used: what the lock is then is not worked out.
unsure :: Dex -> Battle -> Bool
unsure dex b = or [ mvId (moveData dex (msMove ms)) `elem` moves | m <- mons, ms <- SV.toList (monMoves m) ] || or [ abilityId dex x `elem` abilities | m <- mons, x <- [monSetAbility m, monAbility m] ]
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
  let b1 = supposeTeam dex p t b
      m0 = activeMon p b
      dead = sHasActive (sideOf p b) && (monFainted m0 || monHp m0 <= 0)
      loose = unsure dex b
      -- (a lock into Struggle goes at the turn's end, here at once)
      ignored = (bRequest b /= ReqMove && monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0))) 
      queued = [acArg ac | ac <- SV.toList (bQueue b), mine p b ac]
      options = queuedMoves dex p b1
      -- (a Taunt that ended since the choice, say: the moves are those that it could choose now)
      flags x = map msDisabled (SV.toList (monMoves (activeMon p x)))
      prepares = or [mvId (moveData dex (msMove ms)) `elem` ["counter", "mirrorcoat"] | slot <- queued, slot >= 0, Just ms <- [monMoves m0 SV.!? slot]]
      b2 = case queued of
        slot : _ | not (null options) -> queueMove dex p slot b1
        _ -> b1
      -- (what the function says it drops: the volatiles of a move that prepared itself, and those that an item or an ability has left behind; a lock goes with the item at the turn's end, here at once)
      strip x = if sHasActive (sideOf p x) then modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` map fromEnum ([CCounter, CMirrorCoat, CChillyReception] ++ [CChoiceLock | itemId dex (monItem m) `notElem` ["choiceband", "choicescarf", "choicespecs"]] ++ [CMetronome | itemId dex (monItem m) /= "metronome"] ++ [CUnburden | abilityId dex (monAbility m) /= "unburden"])) (monVolatiles m)}) x else x
      -- (a queued move's priority and speed are what they are now, and the engine refreshes them before it goes on)
      -- (and Prankster's mark on it counts while the Pokemon has the ability; which move a Pokemon that has fainted had queued is not kept)
      still x = x {bQueue = SV.map (\ac -> if mine p x ac then ac {acPriority = 0, acSpeed = 0, acFractional = 0, acArg = if dead then 0 else acArg ac, acPranksterBoosted = acPranksterBoosted ac && not dead && abilityId dex (monAbility m0) == "prankster"} else ac) (bQueue x)}
      unlocked x = if not (loose && sHasActive (sideOf p x)) then x else modifyMon (activeActor p x) (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CChoiceLock) (monVolatiles m), monMoves = SV.map (\ms -> ms {msDisabled = False}) (monMoves m)}) x
      same x = plain dex p (still (unlocked x))
  annotateShow (map (condName . toEnum) (vols m0), itemId dex (monItem m0), abilityId dex (monAbility m0), queued, options)
  annotateShow ([(mvId (moveData dex (msMove ms)), msPP ms) | ms <- SV.toList (monMoves m0)], monLastMove m0, [(i, esA st) | Volatile i st <- SV.toList (monVolatiles m0), i == fromEnum CChoiceLock])
  let them = activeMon (if p == P1 then P2 else P1) b
  annotateShow ("the other side" :: String, itemId dex (monItem them), abilityId dex (monAbility them), if monLastMove them < 0 then "" else mvId (moveData dex (monLastMove them)), monSwitchFlag them, monActiveTurns them, map (condName . toEnum) (vols them), bTurn b)
  if ignored then label "excluded: a Struggle in the middle of a turn" else stateDiff (same (strip b)) (same b2) === []
  annotate "the queued move is one of those it may be"
  assert (null options || prepares || loose || flags b /= flags b1 || all (`elem` options) queued)
  let locked = fromEnum CChoiceLock `elem` vols m0
  cover 3 "a Choice lock that was compared" (locked && not loose)
  cover 2 "a move was disabled at a move request" (bRequest b == ReqMove && SV.any msDisabled (monMoves m0))
  cover 10 "a move waited" (not (null queued))
  cover 5 "there was more than one move it could be" (length options > 1)

blind :: Dex -> Property
blind dex = property $ do
  b <- genAt dex
  p <- forAll (Gen.element ([q | q <- [P1, P2], bRequest b == ReqSwitch, hasQueued q b] ++ [P1, P2]))
  own <- maybe (label "excluded: the sets are not a team" >> discard) pure (setsNow dex b p)
  let side = sideOf p b
      o0 = activeOrig side
      kept o = monItem (monOf b (Actor p o)) == sSetItems side U.! o
      blank st = esA st == -1 && esB st == -1
      -- other items where the item is still the set's, other abilities where the ability is, both where they have done nothing that they remember, and other Tera types before the Terastallization
      other' (o, s) = do
        let m = monOf b (Actor p o)
        it <- if kept o && blank (monItemState m) && fromEnum CMetronome `notElem` vols m then Gen.maybe (Gen.element (supportedItems dex)) else pure Nothing
        ab <- if monAbility m == monSetAbility m && monBaseAbility m == monSetAbility m && blank (monAbilityState m) && fromEnum CUnburden `notElem` vols m then Gen.maybe (Gen.element (supportedAbilities dex)) else pure Nothing
        ty <- Gen.maybe (Gen.int (Range.linear 0 17))
        pure s { ssItem = maybe (ssItem s) (ix (dxItemIx dex)) it, ssAbility = maybe (ssAbility s) (ix (dxAbilityIx dex)) ab, ssTeraType = if monTerastallized m then ssTeraType s else maybe (ssTeraType s) Just ty }
      redrawn = (\sets -> mapSets (\o _ -> sets !! o) own) <$> traverse other' (zip [0 ..] (teamSets own))
  tA <- forAllWith (const "the supposed sets") redrawn
  tB <- forAllWith (const "the real sets") redrawn
  let names t = [(itemId dex (ssItem s), abilityId dex (ssAbility s)) | s <- teamSets t]
      real = supposeTeam dex p tB b
      other2 = case queuedMoves dex p real of
        [] -> real
        slots -> queueMove dex p (last slots) real
      m0 = activeMon p b
      -- (a transformed Pokemon stays as it is, and so does the lock of one that used Struggle last)
      excluded = not (sHasActive side) || monTransformed m0 || (monLastMove m0 >= 0 && not (SV.any ((== monLastMove m0) . msMove) (monMoves m0)))
  annotateShow (names tA, names tB, o0)
  if excluded then label "excluded: no active Pokemon, a transformed one, or one that used a move that is not its own" else do
    let x = supposeTeam dex p tA b
        y = supposeTeam dex p tA other2
    stateDiff (states (plain dex p x)) (states (plain dex p y)) === []
    queuedMoves dex p x === queuedMoves dex p y
  cover 40 "another item before" (any (\(a, c) -> ssItem a /= ssItem c) (zip (teamSets tB) (teamSets own)))
  cover 3 "a lock in the supposed battle or in the real one, and not in both" ((fromEnum CChoiceLock `elem` vols (activeMon p (supposeTeam dex p tA b))) /= (fromEnum CChoiceLock `elem` vols m0))
  where
    states = id
    ix table name = M.findWithDefault noItem name table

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
