{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle built from a view ('Engine.World'): a battle described as a client of one side would describe it, built again, answers the damage batch as the original does.
--
-- There is no referee for a built state, so the reference is the original battle: 'describe' writes the description of a battle at a move decision point (the true sets of both sides,
-- exact HP, and what each field of the format carries), 'buildBattle' builds it, and every cell of 'genCells' is answered the same by both, with no side replaced and with sides replaced by
-- generated teams. A battle holding state the description does not carry is set aside only by a named predicate ('excluded'), and the cases it set aside are counted.
module World (worldProps, worldCovered, describe, excluded, atWhereIs, genSnapshot, stateDiff) where

import Control.Monad (forM_, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Bits (testBit)
import Data.List (isPrefixOf, nub)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Engine
import Engine.Dex (Dex (..), Condition (..), MoveData (..), SpeciesData (..), abilityId, itemId, moveData, speciesData, supportedItems)
import Engine.Event (CondId (..), condName)
import Engine.Heard (refreshHeard)
import Engine.DamageQuery (replaceSets)
import Engine.World (StateKind (..), namedSlotKeys)
import Engine.State
import Engine.Team (SetSpec (..), spreadStats, teamSets)
import DamageQuery (Where (..), ejectButtonTeams, forcedTeams, genCells, genPointUntil, genPointWith, genReplacements, kitTeams, ownSetJson, pivotTeams, reviveTeams, slowPivotTeams, teamsGen)
import Playout (checkBattle, genLockTeams)

worldProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
worldProps dex n stat =
  [ ( fromString "a battle built from the description of a move decision point or a switch request (a replacement, or one in the middle of a turn: a pivot's, an Eject Button's or Pack's, Revival Blessing's) answers the damage batch as the original does, with no side replaced and with sides replaced, and holds every invariant of a decision point"
    , stat (roundTrip dex) )
  , ( fromString "a description that cannot be taken is refused with a reason and builds nothing: a bad version or format, an unknown id or key, a pokemon list of another length than the team, a fainted active Pokemon, a transformed or disguised Pokemon, an active index out of the team; a duplicate condition, layers where there are none, a contradiction (fnt with HP, fainted with HP, two Terastallized Pokemon, tera_used false with one), stats, types or boosts on a benched Pokemon, a Tera type that is ???"
    , withTests (fromIntegral n) (refusals dex) )
  , ( fromString "a description of a switch request in the middle of a turn that Showdown cannot produce is refused with a reason: its keys at a move request, a flag on a fainted Pokemon, a move's flag with no move or with a move that sets none, a flag of a move with no residual queued, a flag with no bench to switch to, Revival Blessing's with no slot condition, two flags that moves set, a pending move on a flagged Pokemon or without the residual, a queue behind a request that flags no side"
    , withTests (fromIntegral n) (midTurnRefusals dex) )
  , ( fromString "a description with the mid-turn keys written as false (or left out) builds the battle it builds without them, at move requests and replacement switch requests"
    , withTests (fromIntegral n) (absentKeys dex) )
  , ( fromString "a description of a request between turns without what the docs say may be left out (every duration, and every key of a Wish, a future move, a Substitute, a status and a Supreme Overlord's default count) builds a battle that answers the damage batch as the full description does, with and without the sides replaced"
    , stat (strippedDefaults dex) )
  , ( fromString "the same for teams that make the states of which everything is left out"
    , stat (strippedIdle dex) )
  , ( fromString "a replaced set that changes an active Pokemon's item gives the item the state of a battle built from a description with that item (Booster Energy started), and the damage batch answers with sets replaced as it does on the battle described with the new items, at move requests and switch requests"
    , stat (replacedItemStarts dex) )
  , ( fromString "an HP given as a fraction is the HP it stands for (the exact HP when the denominator is the maximum HP, the largest HP that Showdown shows as that percentage for a denominator of 100, else the nearest, at least 1 unless the numerator is 0), and a Pokemon is fainted exactly when its HP is 0"
    , withTests (fromIntegral n) (fractions dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
worldCovered :: Dex -> [(String, Property)]
worldCovered dex = [("a battle built from a view against the original", roundTrip dex), ("a battle built from a view without what may be left out", strippedDefaults dex), ("the same with the states that are left out", strippedIdle dex), ("a replaced set's new item on an active Pokemon", replacedItemStarts dex)]

-- ---------------------------------------------------------------------------
-- The description of a battle

-- | The description of a battle at a decision point, as the format carries it: the true sets of both sides (the sets as they were built), exact HP, and for each field
-- of the format the value the battle holds where it differs from what the builder takes for a description that leaves it out. At a switch request in the middle of a turn it
-- gives what is queued and why each side is asked: the flag of an active Pokemon that is alive and the move that set it, the side whose move is still queued, and the residual.
describe :: Dex -> Battle -> Value
describe dx b = object
  ( [ "version" .= (1 :: Int)
    , "format" .= ("gen9ou" :: T.Text)
    , "turn" .= bTurn b
    , "request" .= (if bRequest b == ReqSwitch then "switch" else "move" :: T.Text)
    , "last_move" .= (if bLastMove b < 0 then Null else String (mvId (moveData dx (bLastMove b))))
    , "field" .= fieldJson
    , "sides" .= [sideJson P1, sideJson P2]
    ]
    ++ ["residual_pending" .= True | midResidual] )
  where
    gone p = let a = activeMon p b in monFainted a || monHp a <= 0
    -- (what the queue holds behind a switch request; a flagged Pokemon's own queued move is cancelled by its switch, a fainted one's by its faint)
    flagOf p = case monSwitchFlag (activeMon p b) of
      SwitchForced | not (gone p) -> [("switch_flag" :: K.Key, String "forced")]
      SwitchMove ix | not (gone p) -> [("switch_flag", String "move"), ("switch_move", String (mvId (moveData dx ix)))]
      SwitchRevive | not (gone p) -> [("switch_flag", String "revive")]
      _ -> []
    pending p = not (gone p) && null (flagOf p) && SV.any (\ac -> acKind ac == KMove && acActor ac == Just (activeActor p b)) (bQueue b)
    midResidual = bRequest b == ReqSwitch && SV.any ((== KResidual) . acKind) (bQueue b)
    f = bField b
    fcName i = maybe "" cnId (dxFieldConds dx V.!? i)
    fieldJson = object
      [ "weather" .= (if fWeather f == noCond then "" else fcName (fWeather f))
      , "weather_turns" .= esDuration (fWeatherState f)
      , "terrain" .= (if fTerrain f == noCond then "" else fcName (fTerrain f))
      , "terrain_turns" .= esDuration (fTerrainState f)
      , "pseudo" .= [state StateCondition (fcName i) st | CondEntry i st <- SV.toList (fPseudo f)]
      ]
    sideJson p = object
      ( [ "team" .= [setJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      , "active" .= activeOrig s
      , "slots" .= U.toList (sSlots s)
      , "conditions" .= [state StateCondition (fcName i) st | CondEntry i st <- SV.toList (sConds s)]
      , "slot_conditions" .= [state StateCondition (fcName i) st | CondEntry i st <- SV.toList (sSlotConds s)]
      , "tera_used" .= sTeraUsed s
      , "total_fainted" .= sTotalFainted s
      , "fainted_last_turn" .= sFaintedLastTurn s
      , "pokemon" .= [monJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      ]
      ++ (if bRequest b == ReqSwitch then flagOf p ++ ["move_pending" .= True | pending p] else []) )
      where s = sideOf p b
    -- the state of a condition: its duration, and the engine's two slots where the state has them
    state :: StateKind -> T.Text -> EffectState -> Value
    state kind i st = object ("id" .= i : stateFields kind i st)
    -- the state's keys as a client writes them: the duration, the named keys that stand for a slot, and a raw slot only where no name stands for it
    stateFields :: StateKind -> T.Text -> EffectState -> [Pair]
    stateFields kind i st =
      ["turns" .= esDuration st]
        -- (an ability's or an item's state is given in full: a client cannot say -1, "not started", and 0 is the same to every reader, but the default of an absent key is what the ability's start would leave)
        ++ [ fromString (T.unpack k) .= namedValue kd (max 0 v) | kind `elem` [StateAbility, StateItem], (k, sl, kd) <- named, let v = slot sl, v == -1 ]
        ++ [ fromString (T.unpack k) .= namedValue kd v | (k, sl, kd) <- named, let v = slot sl, v /= -1 ]
        ++ ["a" .= esA st | esA st /= -1, 0 `notElem` [sl | (_, sl, _) <- named]]
        ++ ["b" .= esB st | esB st /= -1, 1 `notElem` [sl | (_, sl, _) <- named]]
      where
        named = namedSlotKeys kind i
        slot sl = if sl == 0 then esA st else esB st
        namedValue :: Int -> Int -> A.Value
        namedValue kd v = case kd of
          1 -> A.toJSON (v == 1)
          2 -> A.toJSON (if v == -2 then "struggle" else mvId (moveData dx v)) -- (the Metronome item's volatile keeps Struggle as -2)
          3 -> A.toJSON (["atk", "def", "spa", "spd", "spe"] !! v :: T.Text)
          _ -> A.toJSON v
    typeName t = if t == -2 then "???" else dxTypeNames dx V.! t
    setJson p i =
      let m = monOf b (Actor p i)
          s = sideOf p b
          sp = sSetSpreads s SV.! i
          stats v = object [fromString k .= x | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] (U.toList v)]
      in object
          [ "species" .= spId (speciesData dx (spSpecies sp))
          , "moves" .= [mvId (moveData dx mv) | mv <- U.toList (spMoves sp)]
          , "nature" .= natureName (spNature sp)
          , "evs" .= stats (spEvs sp)
          , "ivs" .= stats (spIvs sp)
          , "level" .= spLevel sp
          , "ability" .= abilityId dx (monSetAbility m)
          , "item" .= itemId dx (sSetItems s U.! i)
          , "teraType" .= typeName (monTeraType m)
          , "gender" .= (case monGender m of GenderM -> "M"; GenderF -> "F"; GenderNone -> "N" :: T.Text)
          ]
    natureName ix = fromMaybe "hardy" (listToMaybe [k | (k, j) <- natures, j == ix])
    natures = M.toList (dxNatureIx dx)
    monJson p i =
      let m = monOf b (Actor p i)
          s = sideOf p b
          sp = sSetSpreads s SV.! i
          active = monActive m
          setSpecies = spSpecies sp
          expectedStats =
            let plain = snd (spreadStats (bFormat b) dx sp (speciesData dx (monSpecies m)))
            in if any (\(Volatile v _) -> v == fromEnum CPowerTrick) (SV.toList (monVolatiles m)) then plain {stAtk = stDef plain, stDef = stAtk plain} else plain
          st = monStats m
          setMoves = U.toList (spMoves sp)
          movesDefault = SV.toList (SV.map msMove (monMoves m)) == setMoves && all (\ms -> msPP ms == msMaxPP ms && not (msDisabled ms)) (SV.toList (monMoves m))
          spec = speciesData dx (monSpecies m)
          fields =
            [ "species" .= spId spec | monSpecies m /= setSpecies ]
            ++ [ "base_species" .= spId (speciesData dx (monBaseSpecies m)) | monBaseSpecies m /= setSpecies ]
            ++ [ "hp" .= [monHp m, monMaxHp m] ]
            ++ [ "status" .= statusName (monStatus m) | monStatus m /= StatusNone ]
            ++ [ "status_state" .= object (stateFields StateStatus (statusName (monStatus m)) (monStatusState m)) | monStatus m `notElem` [StatusNone, StatusFainted] ]
            ++ [ "terastallized" .= typeName (monTeraType m) | monTerastallized m ]
            ++ [ "item" .= itemId dx (monItem m) | monItem m /= sSetItems s U.! i ]
            ++ [ "item_state" .= object (stateFields StateItem (itemId dx (monItem m)) (monItemState m)) | monItem m /= noItem ]
            ++ [ "ability" .= abilityId dx (monAbility m) | monAbility m /= monSetAbility m ]
            ++ [ "base_ability" .= abilityId dx (monBaseAbility m) | monBaseAbility m /= monSetAbility m ]
            ++ [ "ability_state" .= object (stateFields StateAbility (abilityId dx (monAbility m)) (monAbilityState m)) ]
            ++ [ "boosts" .= boostsJson (monBoosts m) | active ]
            ++ [ "volatiles" .= [state StateVolatile (condName (toEnum v)) vs | Volatile v vs <- SV.toList (monVolatiles m)] | active ]
            ++ [ "moves" .= [object ["id" .= mvId (moveData dx (msMove ms)), "pp" .= msPP ms, "max_pp" .= msMaxPP ms, "disabled" .= msDisabled ms] | ms <- SV.toList (monMoves m)] | not movesDefault ]
            ++ [ "types" .= (typeName (monType1 m) : [typeName (monType2 m) | monType2 m /= -1]) | (monType1 m, monType2 m) /= (spType1 spec, spType2 spec) ]
            ++ [ "added_type" .= typeName (monAddedType m) | monAddedType m >= 0 ]
            ++ [ "stats" .= object ["atk" .= stAtk st, "def" .= stDef st, "spa" .= stSpa st, "spd" .= stSpd st, "spe" .= stSpe st] | st /= expectedStats ]
            ++ [ "active_turns" .= monActiveTurns m ]
            ++ [ "times_attacked" .= monTimesAttacked m | monTimesAttacked m /= 0 ]
            ++ [ "stats_lowered_this_turn" .= True | monStatsLoweredThisTurn m ]
            ++ [ "trapped" .= monTrapped m ]
            ++ [ "this_turn_result" .= (case monMoveThisTurnResult m of MoveTrue -> "true"; MoveFalse -> "false"; _ -> "null" :: T.Text) | active && bRequest b == ReqSwitch && monMoveThisTurnResult m /= MoveUndefined ]
            ++ [ "attacked_by" .= [ object (["source" .= (case atSource at of Actor _ src -> src), "move" .= mvId (moveData dx (atMove at)), "this_turn" .= atThisTurn at] ++ ["damage" .= atDamage at | atNumeric at]) | at <- SV.toList (monAttackedBy m) ]
               | active && not (SV.null (monAttackedBy m)) ]
            ++ [ "last_turn_result" .= (case monMoveLastTurnResult m of MoveTrue -> "true"; MoveFalse -> "false"; _ -> "null" :: T.Text) | monMoveLastTurnResult m /= MoveUndefined ]
            ++ [ "triggered" .= ([n | (n, True) <- [("dauntlessshield", monShieldBoost m), ("intrepidsword", monSwordBoost m), ("battlebond", monBondTriggered m), ("supersweetsyrup", monSyrupTriggered m)]] :: [T.Text])
               | monShieldBoost m || monSwordBoost m || monBondTriggered m || monSyrupTriggered m ]
            ++ [ "last_move" .= mvId (moveData dx (monLastMove m)) | monLastMove m >= 0 ]
            ++ [ "stellar_boosted" .= [typeName t | t <- [0 .. 31], testBit (monStellarBoosted m) t] | monStellarBoosted m /= 0 ]
      in object fields
    boostsJson bs = object
      [ "atk" .= bsAtk bs, "def" .= bsDef bs, "spa" .= bsSpa bs, "spd" .= bsSpd bs, "spe" .= bsSpe bs, "accuracy" .= bsAccuracy bs, "evasion" .= bsEvasion bs ]
    statusName s = case s of
      StatusNone -> "" :: T.Text
      StatusFainted -> "fnt"
      StatusBrn -> "brn"
      StatusPar -> "par"
      StatusPsn -> "psn"
      StatusTox -> "tox"
      StatusFrz -> "frz"
      StatusSlp -> "slp"

atWhereIs :: Where -> Battle -> Bool
atWhereIs w b = case (w, request b) of
  (AtMove, Awaiting MoveRequest True True) -> True
  (AtSwitch, Awaiting SwitchRequest _ _) -> True
  _ -> False

-- | Whether the description cannot carry the battle, by name: the state it holds is one the format refuses (a Pokemon that has transformed, one under Illusion).
-- (Gaps that only some cells or choices read are 'gapCell' and 'gapChoices'.)
excluded :: Battle -> Maybe String
excluded b
  | any (\m -> monTransformed m) mons = Just "a Pokemon has transformed (refused)"
  | any (\m -> monIllusion m >= 0) mons = Just "a Pokemon is under Illusion (refused)"
  | any (\m -> not (monActive m) && not (monFainted m) && not (SV.null (monAttackedBy m))) mons = Just "a Pokemon on the bench remembers a hit (a revived one: a documented gap)"
  | bRequest b == ReqSwitch && SV.any (\ac -> acKind ac `notElem` [KMove, KResidual]) (bQueue b) = Just "a switch request with an action queued that a description has no key for (a switch)"
  | otherwise = Nothing
  where mons = [m | p <- [P1, P2], m <- SV.toList (sMons (sideOf p b))]

-- | Whether a cell may read what the description cannot carry (docs/ffi.md, "Documented gaps"), the moves, abilities and items being those of the sets asked about.
-- At a request in the middle of a turn: what the turn's moves did (Assurance, Payback, Retaliate after a second replacement, Fusion Bolt and Fusion Flare), and a berry that Harvest or an item
-- that Pickup gives back in the Residual still to run. At any request: whether a Pokemon that has eaten a berry may use Belch, and so Terastallize where it has nothing else.
gapCell :: Dex -> Battle -> Maybe Team -> Maybe Team -> DamageCell -> Bool
gapCell dex b t1 t2 (DamageCell p i slot tera j) = case (sMons (sideOf p b') SV.!? i, sMons (sideOf (other p) b') SV.!? j) of
  (Just user, Just target) ->
    let moves = [mvId (moveData dex (msMove ms)) | ms <- SV.toList (monMoves user)]
        move = if slot < 0 then Nothing else listToMaybe (drop slot moves)
        regains m = abilityId dex (monAbility m) `elem` ["harvest", "pickup"] && monItem m < 0
     in (midTurn && (maybe False (`elem` ["assurance", "payback", "retaliate", "fusionbolt", "fusionflare"]) move || any regains [user, target]))
          || (tera && "belch" `elem` moves && monAteBerry user)
  _ -> False
  where
    b' = replaceSets dex t1 t2 b
    midTurn = bRequest b == ReqSwitch

-- | Whether what a player may choose reads what the description cannot carry: that Imprison's disable is a secret, where it leaves the Pokemon no move.
gapChoices :: Battle -> Player -> Bool
gapChoices b p = let m = activeMon p b in monHiddenDisabled m /= 0 && not (SV.any (\ms -> msPP ms > 0 && not (msDisabled ms)) (monMoves m))

-- | Teams that reach those gaps, so that the round trip shows that they are the only ones: pivots with the moves that read the turn, berries eaten and given back, Belch, Imprison.
gapTeams :: Dex -> Gen (Team, Team)
gapTeams dex = Gen.choice
  [ kitTeams [("pressure", "", pure ["uturn", m]) | m <- ["assurance", "payback", "retaliate", "fusionbolt", "fusionflare"]] ["tackle"] dex
  , kitTeams [("harvest", "sitrusberry", pure ["sunnyday", "uturn"]), ("pressure", "", pure ["uturn", "knockoff"]), ("pickup", "sitrusberry", pure ["uturn", "knockoff"])] ["tackle"] dex
  , kitTeams [("pressure", "sitrusberry", pure ["belch"]), ("pressure", "", pure ["earthquake", "bodyslam"])] [] dex
  , kitTeams [("pressure", "", pure ["imprison", "psychic", "shadowball"]), ("pressure", "", pure ["psychic", "shadowball"])] [] dex ]

-- ---------------------------------------------------------------------------
-- The round trip

-- | A battle at a decision point of the kinds the descriptions are for: a move request, a switch request (a replacement, or one in the middle of a turn: a pivot's, an Eject Button's or Pack's)
-- or a Revival Blessing request, with the kind asked for (the battle may have ended first, which 'atWhereIs' says).
genSnapshot :: Dex -> PropertyT IO (Where, Battle)
genSnapshot dex = do
  -- (a request that a Revival Blessing user makes needs a fainted teammate and the move chosen: the playout is run to the first such request, which a plain stop at a switch request reaches too rarely)
  (w, revive) <- forAll (Gen.frequency [(6, pure (AtMove, False)), (3, pure (AtSwitch, False)), (1, pure (AtSwitch, True))])
  b <- if revive
    then genPointUntil dex (reviveTeams dex) (\x -> bRequest x == ReqSwitch && any (\p -> monSwitchFlag (activeMon p x) == SwitchRevive) [P1, P2])
    else genPointWith dex (if w == AtSwitch then switchTeams dex else Gen.frequency [(5, teamsGen dex), (1, genLockTeams dex), (1, gapTeams dex)]) w
  pure (w, b)

roundTrip :: Dex -> Property
roundTrip dex = property $ do
  (w, b) <- genSnapshot dex
  if not (atWhereIs w b)
    then label "the battle ended before the request"
    else case excluded b of
      Just why -> label (fromString ("set aside: " ++ why))
      Nothing -> do
        let json = BL.toStrict (A.encode (describe dex b))
        view <- evalEither (parseView dex json)
        b' <- evalEither (buildBattle dex view)
        -- the invariants of a decision point, the heard-cache invariant among them
        -- (but for the moves offered where Imprison has left none, which 'gapChoices' names)
        case checkBattle dex b' of
          Left e | not (any (gapChoices b) [P1, P2]) -> footnote e >> failure
          _ -> pure ()
        refreshHeard dex b' === b'
        -- what each player is asked and what the engine accepts
        forM_ [p | p <- [P1, P2], not (gapChoices b p)] $ \p -> do
          legalChoices b' p === legalChoices b p
        cells0 <- forAll (genCells b)
        (r1, r2) <- forAll (genReplacements dex b)
        let -- (and every move of a Pokemon that the request brings in or that stays, on the foe's active one)
            cells = cells0 ++ [DamageCell p i sl tera (activeOrig (sideOf (other p) b)) | w == AtSwitch, p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1], sl <- [0 .. 3], tera <- [False, True]]
            answers x t1 t2 = [r | (c, r) <- zip cells (SV.toList (damageBatch dex x t1 t2 (SV.fromList cells))), not (gapCell dex b t1 t2 c)]
            gaps = length (filter (gapCell dex b Nothing Nothing) cells)
        footnote (unlines [show p ++ " volatiles: " ++ show [condName (toEnum v) | Volatile v _ <- SV.toList (monVolatiles (activeMon p b))] ++ " ability " ++ show (monAbility (activeMon p b)) ++ " item " ++ show (monItem (activeMon p b)) | p <- [P1, P2]])
        footnote (unlines ("the built battle differs from the original in:" : stateDiff b b'))
        answers b' Nothing Nothing === answers b Nothing Nothing
        answers b' r1 r2 === answers b r1 r2
        -- how often the keys that stand in for state a client reads from the log are written (the stats of a Pokemon whose stats were altered, a species it was before a permanent forme change)
        let someMon k = or [KM.member (K.fromText k) m | Object sd <- sidesOf (describe dex b), Array ms <- maybe [] pure (KM.lookup "pokemon" sd), Object m <- V.toList ms]
            sidesOf v = case v of Object o | Just (Array xs) <- KM.lookup "sides" o -> V.toList xs; _ -> []
        label (if someMon "stats" then "a stats key written" else "no stats key written")
        label (if someMon "base_species" then "a base_species key written" else "no base_species key written")
        cover 50 "built and compared" True
        cover 1 "a cell set aside that reads what a description cannot carry" (gaps > 0)
        let midTurn = w == AtSwitch && (any (\p -> monSwitchFlag (activeMon p b) /= NoSwitch && not (monFainted (activeMon p b))) [P1, P2] || not (SV.null (bQueue b)))
            flagged k = w == AtSwitch && or [monSwitchFlag (activeMon p b) == k && not (monFainted (activeMon p b)) | p <- [P1, P2]]
            queuedMove = w == AtSwitch && SV.any ((== KMove) . acKind) (bQueue b)
        cover 5 "a switch request built and compared" (w == AtSwitch)
        cover 2 "a switch request in the middle of a turn built and compared" midTurn
        cover 1 "a move's flag (a pivot's) built and compared" (any (\p -> case monSwitchFlag (activeMon p b) of SwitchMove _ -> not (monFainted (activeMon p b)); _ -> False) [P1, P2] && w == AtSwitch)
        cover 1 "a forced flag on a living Pokemon (an Eject Button's or Pack's) built and compared" (flagged SwitchForced)
        cover 3 "a Revival Blessing request built and compared" (flagged SwitchRevive)
        cover 4 "a move queued behind the request, built and compared" queuedMove

-- | The teams for a switch request: the usual ones, and kits whose Pokemon pivot (U-turn, fast and slow), or hold an Eject Button or an Eject Pack with Intimidate across the field.
-- (The requests of a Revival Blessing user come from 'reviveTeams', in 'roundTrip'.)
switchTeams :: Dex -> Gen (Team, Team)
switchTeams dex = Gen.frequency
  [ (3, teamsGen dex), (1, genLockTeams dex), (3, pivotTeams dex), (2, slowPivotTeams dex), (2, ejectButtonTeams dex), (1, forcedTeams dex), (2, gapTeams dex) ]

-- ---------------------------------------------------------------------------
-- Refusals

-- | The states of which a description of a request between turns may leave out every key without changing what a damage query answers (docs/ffi.md, "What changes a damage answer"): a Wish, a future move, a
-- Substitute, a status (the name that 'stripStatesExcept' gives the one of a Pokemon), and the count of a Supreme Overlord that is the default. Of every other state only the duration may be left out: the client gives
-- what else it knows of it.
idleStates :: [T.Text]
idleStates = ["wish", "futuremove", "substitute", "status", "supremeoverlord"]

-- | The description without what it may leave out: the durations (the weather's and the terrain's too) and the keys of the 'idleStates'. A description with @residual_pending@ stays whole: the Residual
-- still to run counts the durations down and ends what has one turn left before the turn that is read after it, a Wish and a future move may come true in it, and what it takes of the HP (Toxic by its
-- stage) is what the hit then reads.
stripStates :: Dex -> Battle -> Value -> Value
stripStates dx b = stripStatesExcept dx b (const False)

-- | 'stripStates' leaving the named units whole (for finding which state an answer reads): @field@, @side0 conditions@, @side1 slot_conditions@, @side0 pokemon 2 volatiles@, and so on.
stripStatesExcept :: Dex -> Battle -> (T.Text -> Bool) -> Value -> Value
stripStatesExcept dx b whole v0 = if pending then v0 else (editKey "field" (unless "field" (dropKeys ["weather_turns", "terrain_turns"] . editKey "pseudo" stripList)) . editKey "sides" (\v -> case v of
  Array xs -> Array (V.imap side xs)
  o -> o)) v0
  where
    pending = case v0 of Object o -> KM.lookup "residual_pending" o == Just (Bool True); _ -> False
    unless name f = if whole name then id else f
    sideName si = "side" <> T.pack (show (si :: Int))
    pokeName si j k = sideName si <> " pokemon " <> T.pack (show (j :: Int)) <> " " <> k
    keep i k = k /= "turns" && i `notElem` idleStates
    dropKeys ks (Object o) = Object (foldr (KM.delete . K.fromText) o ks)
    dropKeys _ v = v
    idOf o = case KM.lookup "id" o of Just (String t) -> t; _ -> ""
    stripEntry (Object o) = Object (KM.filterWithKey (\k _ -> K.toText k == "id" || keep (idOf o) (K.toText k)) o)
    stripEntry v = v
    stripList (Array es) = Array (V.map stripEntry es)
    stripList v = v
    stripOwned i (Object o) = Object (KM.filterWithKey (\k _ -> keep i (K.toText k)) o)
    stripOwned _ v = v
    -- an active Booster Energy holder's `started` is left out too when it is set, so that the build's default (started) is what is tested; a holder that has not started it (its item was taken
    -- and put back by a Trick that failed: `takeItem` clears the state and a plain assignment restores the item) keeps the key
    stripItem mon v = (if itemId dx (monItem mon) == "boosterenergy" && monActive mon && esA (monItemState mon) == 1 then dropKeys ["started"] else id) (stripOwned (itemId dx (monItem mon)) v)
    -- a Supreme Overlord that came in under a Neutralizing Gas has not counted its fallen allies: its `fallen` is not the default, and is given; so is that of one on the bench, which a stand-in row reads
    stripAbility p mon v
      | abilityId dx (monAbility mon) == "supremeoverlord" && (not (monActive mon) || max 0 (esA (monAbilityState mon)) /= min 5 (sTotalFainted (sideOf p b))) = v
      | otherwise = stripOwned (abilityId dx (monAbility mon)) v
    side si sd = editKey "conditions" (unless (sideName si <> " conditions") stripList) (editKey "slot_conditions" (unless (sideName si <> " slot_conditions") stripList) (editKey "pokemon" (pokemon si (if si == 0 then P1 else P2)) sd))
    pokemon si p v = case v of
      Array ms -> Array (V.imap (\j m ->
        let mon = monOf b (Actor p j)
            nm = pokeName si j
        in editKey "volatiles" (unless (nm "volatiles") stripList) (editKey "status_state" (unless (nm "status_state") (stripOwned "status")) (editKey "item_state" (unless (nm "item_state") (stripItem mon)) (editKey "ability_state" (unless (nm "ability_state") (stripAbility p mon)) m)))) ms)
      o -> o

-- | The teams of 'strippedTeams', and any.
strippedDefaults :: Dex -> Property
strippedDefaults dex = property $ strippedCase dex (Gen.frequency [(2, teamsGen dex), (3, strippedTeams dex)]) $ \b -> do
  let ab p = abilityId dex (monAbility (activeMon p b))
      sideHas p names = or [fcId i `elem` names | CondEntry i _ <- SV.toList (sConds (sideOf p b))]
      fcId i = maybe "" cnId (dxFieldConds dex V.!? i)
  cover 1 "a Supreme Overlord holder in play with a fallen ally" (or [ab p == "supremeoverlord" && sTotalFainted (sideOf p b) > 0 | p <- [P1, P2]])
  cover 1 "a Protean or Libero holder that has changed type" (or [ab p `elem` ["protean", "libero"] && esA (monAbilityState (activeMon p b)) == 1 | p <- [P1, P2]])
  cover 1 "Spikes or Toxic Spikes on a side" (or [sideHas p ["spikes", "toxicspikes"] | p <- [P1, P2]])
  cover 1 "Echoed Voice in play" (or [fcId i == "echoedvoice" | CondEntry i _ <- SV.toList (fPseudo (bField b))])
  cover 1 "a Slow Start holder in play" (or [ab p == "slowstart" | p <- [P1, P2]])
  cover 1 "a Gluttony holder in play" (or [ab p == "gluttony" | p <- [P1, P2]])
  cover 1 "a Booster Energy holder in play" (or [itemId dex (monItem (activeMon p b)) == "boosterenergy" | p <- [P1, P2]])
  cover 1 "a Metronome item holder in play" (or [itemId dex (monItem (activeMon p b)) == "metronome" | p <- [P1, P2]])
  cover 1 "built and compared" True

-- | The same for the states of which everything is left out.
strippedIdle :: Dex -> Property
strippedIdle dex = property $ strippedCase dex teams $ \b -> do
  let actives = [activeMon p b | p <- [P1, P2]]
      slotHas i' = or [fmap cnId (dxFieldConds dex V.!? i) == Just i' | p <- [P1, P2], CondEntry i _ <- SV.toList (sSlotConds (sideOf p b))]
  cover 1 "a Wish" (slotHas "wish")
  cover 1 "a future move" (slotHas "futuremove")
  cover 1 "a Substitute" (or [i == fromEnum CSubstitute | m <- actives, Volatile i _ <- SV.toList (monVolatiles m)])
  cover 1 "a Toxic past its first stage" (or [monStatus m == StatusTox && esA (monStatusState m) > 1 | m <- actives])
  cover 1 "a sleeper" (or [monStatus m == StatusSlp | m <- actives])
  cover 30 "built and compared" True
  where
    teams = kitTeams
      [ ("pressure", "", pure ["substitute", "wish"])
      , ("intimidate", "", pure ["futuresight", "doomdesire"])
      , ("drought", "", pure ["toxic", "flamethrower"])
      , ("electricsurge", "", pure ["toxic", "thunderbolt"])
      , ("pressure", "", pure ["rest", "earthquake"]) ]
      ["tackle"] dex

-- | One case of the two: a battle of the teams at a request, the cells asked of the battle built from the full description and of that from the reduced one, and then the caller's coverage.
strippedCase :: Dex -> Gen (Team, Team) -> (Battle -> PropertyT IO ()) -> PropertyT IO ()
strippedCase dex teams covers = do
  w <- forAll (Gen.frequency [(3, pure AtMove), (1, pure AtSwitch)])
  b <- genPointWith dex teams w
  if not (atWhereIs w b)
    then label "the battle ended before the request"
    else case excluded b of
      Just why -> label (fromString ("set aside: " ++ why))
      Nothing -> do
        let full = describe dex b
            built v = evalEither (parseView dex (BL.toStrict (A.encode v)) >>= buildBattle dex)
        bFull <- built full
        bStripped <- built (stripStates dex b full)
        cells <- forAll (genCells b)
        (r1, r2) <- forAll (genReplacements dex b)
        let answers x t1 t2 = SV.toList (damageBatch dex x t1 t2 (SV.fromList cells))
        -- a stand-in row is on the stored state of a Pokemon that is not on the field, and the ability state it reads is what is left of the Pokemon's last turn in play: no description
        -- carries it, so a stand-in row whose entering Pokemon has an ability with a state is compared by its status alone (the sets of the replaced sides are the ones that come in)
        -- (the abilities with a named state, and Neutralizing Gas, whose `ending` flag a benched holder keeps from its last turn in play: no key stands for it)
        -- (of the sets that the answers are for)
        let stateful t1 t2 p j = (let ab' = abilityId dex (monAbility (monOf (replaceSets dex t1 t2 b) (Actor p j))) in not (null (namedSlotKeys StateAbility ab')) || ab' == "neutralizinggas") && j /= activeOrig (sideOf p b)
            comparable rs t1 t2 = [ if brStatus r == BatchStandIn && (stateful t1 t2 (dcPlayer c) (dcMon c) || stateful t1 t2 (other (dcPlayer c)) (dcFoe c)) then r {brHigh = 0, brLow = 0} else r
                                  | (c, r) <- zip cells (rs t1 t2) ]
        footnote (unlines ("the battle built from the reduced description differs from the full one's in:" : stateDiff bFull bStripped))
        let units = ["field"] ++ concat [[sideName' si <> " conditions", sideName' si <> " slot_conditions"] ++ [sideName' si <> " pokemon " <> T.pack (show j) <> " " <> k | j <- [0 .. 5 :: Int], k <- ["volatiles", "status_state", "item_state", "ability_state"]] | si <- [0, 1 :: Int]]
            sideName' si = "side" <> T.pack (show si)
            culprits = [u | u <- units, let v = stripStatesExcept dex b (== u) full, Right x <- [parseView dex (BL.toStrict (A.encode v)) >>= buildBattle dex], comparable (answers x) Nothing Nothing == comparable (answers bFull) Nothing Nothing, comparable (answers bStripped) Nothing Nothing /= comparable (answers bFull) Nothing Nothing]
        footnote ("keeping one of these whole makes the answers equal: " ++ show culprits)
        footnote ("the full description: " ++ T.unpack (T.take 6000 (T.pack (show (A.encode full)))))
        comparable (answers bStripped) Nothing Nothing === comparable (answers bFull) Nothing Nothing
        comparable (answers bStripped) r1 r2 === comparable (answers bFull) r1 r2
        -- an active Booster Energy holder has started the item (its Start runs at every switch-in, ignored or not: battle.ts 614, 881), or has not been given the state back (a failed Trick); the build's
        -- default is that: a holder whose `started` the reduced description leaves out has it as the full description says
        assert (and [esA (monItemState m) `elem` [-1, 1] | p <- [P1, P2], let m = activeMon p b, monActive m, itemId dex (monItem m) == "boosterenergy"])
        assert (and [esA (monItemState (activeMon p bStripped)) == esA (monItemState (activeMon p bFull)) | p <- [P1, P2], let m = activeMon p b, monActive m, itemId dex (monItem m) == "boosterenergy"])
        covers b

-- | Teams with the abilities whose state a damage answer may read, and the moves that make the conditions with a state (the hazards, Echoed Voice).
strippedTeams :: Dex -> Gen (Team, Team)
strippedTeams dex = kitTeams
  [ ("supremeoverlord", "", pure ["closecombat", "flamethrower", "explosion"])
  , ("protean", "", Gen.element [["flamethrower", "earthquake"], ["surf", "uturn"], ["spikes", "earthquake"]])
  , ("libero", "", Gen.element [["flamethrower", "earthquake"], ["surf", "uturn"], ["toxicspikes", "closecombat"]])
  , ("slowstart", "", pure ["earthquake", "doubleedge"])
  , ("protosynthesis", "boosterenergy", pure ["closecombat", "earthquake"])
  , ("quarkdrive", "boosterenergy", pure ["closecombat", "earthquake"])
  , ("pressure", "", Gen.element [["spikes", "echoedvoice"], ["toxicspikes", "echoedvoice"], ["echoedvoice", "tackle"], ["spikes", "toxicspikes"]])
  , ("pressure", "", pure ["rollout", "furycutter"])
  , ("gluttony", "", pure ["earthquake", "flamethrower"])
  , ("intimidate", "metronome", pure ["earthquake", "closecombat"]) ]
  ["tackle"] dex

-- | Teams whose Pokemon make Booster Energy matter once it is held: Protosynthesis and Quark Drive with no item (a replaced set gives one) or with the item, and what ends their activation
-- (Neutralizing Gas leaving, the sun or the terrain ending).
boosterTeams :: Dex -> Gen (Team, Team)
boosterTeams dex = Gen.frequency [(1, mixed), (3, gasAgainstHolders)]
  where
    mixed = kitTeams
      [ ("neutralizinggas", "", pure ["earthquake", "flamethrower"])
      , ("protosynthesis", "", pure ["closecombat", "earthquake"])
      , ("quarkdrive", "", pure ["closecombat", "earthquake"])
      , ("protosynthesis", "boosterenergy", pure ["closecombat", "earthquake"])
      , ("drought", "", pure ["earthquake", "flamethrower"])
      , ("electricsurge", "", pure ["earthquake", "closecombat"])
      , ("pressure", "", pure ["earthquake", "closecombat"]) ]
      ["tackle"] dex
    -- a side with a Neutralizing Gas holder among its Pokemon, against one of Pokemon that Booster Energy would start (the leads are the first of each team, drawn at random)
    gasAgainstHolders = do
      gas <- fst <$> kitTeams [("neutralizinggas", "", pure ["earthquake", "flamethrower"]), ("neutralizinggas", "", pure ["closecombat", "earthquake"]), ("pressure", "", pure ["earthquake", "closecombat"])] ["tackle"] dex
      holders <- snd <$> kitTeams [("protosynthesis", "", pure ["closecombat", "earthquake"]), ("quarkdrive", "", pure ["closecombat", "earthquake"]), ("pressure", "", pure ["earthquake", "closecombat"])] ["tackle"] dex
      Gen.element [(gas, holders), (holders, gas)]

putKey :: T.Text -> Value -> Value -> Value
putKey k v = editKey k (const v)

withoutKey :: T.Text -> Value -> Value
withoutKey k (Object o) = Object (KM.delete (K.fromText k) o)
withoutKey _ v = v

-- | A side's own sets with the items redrawn (Booster Energy most often, the item it has, none, or any), and nothing else changed.
genItemReplacement :: Dex -> Battle -> Player -> Gen Team
genItemReplacement dex b p = do
  sets <- traverse one [0 .. SV.length (sMons (sideOf p b)) - 1]
  either (\e -> error ("a generated replacement team was rejected: " ++ e)) pure (parseTeam dex (Array (V.fromList sets)))
  where
    one o = do
      it <- Gen.frequency [(2, pure (itemId dex (monItem (monOf b (Actor p o))))), (5, pure "boosterenergy"), (1, pure ""), (1, Gen.element (supportedItems dex))]
      pure (case ownSetJson dex b p o of
        Object x -> Object (KM.insert "item" (String it) (KM.mapWithKey (\k v -> case v of Array ms | k == "moves" -> Array (V.fromList (nub (V.toList ms))); _ -> v) x))
        v -> v)

-- | A replaced set that changes the item of an active Pokemon that is alive gives it the state that a battle built from a description with that item has (Booster Energy started: its Start
-- runs at every switch-in), and with the sets replaced the damage batch answers as the battle described with the new items does, where the description leaves the item's state out. The
-- coverage statements ask for the case where it matters: an active holder that the replacement gives Booster Energy, and a cell that reads a different answer when that holder has not started it.
replacedItemStarts :: Dex -> Property
replacedItemStarts dex = property $ do
  w <- forAll (Gen.frequency [(3, pure AtMove), (1, pure AtSwitch)])
  b <- genPointWith dex (boosterTeams dex) w
  if not (atWhereIs w b) || isJust (excluded b)
    then label "no point to describe"
    else do
      cells0 <- forAll (genCells b)
      r1 <- forAll (Gen.frequency [(1, pure Nothing), (4, Just <$> genItemReplacement dex b P1)])
      r2 <- forAll (Gen.frequency [(1, pure Nothing), (4, Just <$> genItemReplacement dex b P2)])
      let -- (and every move of each active Pokemon against each Pokemon of the foe, which the cells drawn at random reach too rarely: the switch of a foe that takes the Neutralizing Gas away is one)
          cells = cells0 ++ [DamageCell p (activeOrig (sideOf p b)) sl False f | p <- [P1, P2], sl <- [0 .. 3], f <- [0 .. SV.length (sMons (sideOf (other p) b)) - 1]]
          bSets = replaceSets dex r1 r2 b
          replaced = [(si, p, j, s) | (si, p, mt) <- [(0, P1, r1), (1, P2, r2)], Just t <- [mt], (j, s) <- zip [0 ..] (teamSets t)]
          changed (_, p, j, s) = ssItem s /= monItem (monOf b (Actor p j))
          live p j = let m = monOf b (Actor p j) in monActive m && not (monFainted m) && monHp m > 0
          booster s = itemId dex (ssItem s) == "boosterenergy"
          -- the battle described with the new items (and no state for them), with the replaced holders' `started` false in the other
          describedWith unstarted = foldl (\v r@(si, p, j, s) -> if changed r
              then editSide si (editMon j ((if unstarted && live p j && booster s then putKey "item_state" (object ["started" .= False]) else withoutKey "item_state") . putKey "item" (String (itemId dex (ssItem s))))) v
              else v) (describe dex b) replaced
          built unstarted = evalEither (parseView dex (BL.toStrict (A.encode (describedWith unstarted))) >>= buildBattle dex)
      bFresh <- built False
      bUnstarted <- built True
      let answers x t1 t2 = SV.toList (damageBatch dex x t1 t2 (SV.fromList cells))
          started x p j = esA (monItemState (monOf x (Actor p j)))
          holders = [r | r@(_, p, j, s) <- replaced, changed r, live p j, booster s]
      forM_ [r | r@(_, p, j, _) <- replaced, changed r, live p j] $ \(_, p, j, _) -> started bSets p j === started bFresh p j
      answers bFresh Nothing Nothing === answers b r1 r2
      cover 20 "an active Pokemon that is alive was given Booster Energy by a replaced set" (not (null holders))
      let differs = answers bUnstarted Nothing Nothing /= answers bFresh Nothing Nothing
          gasFacing = or [abilityId dex (monAbility (activeMon (other p) b)) == "neutralizinggas" | (_, p, _, _) <- holders]
      cover 2 "an active Pokemon given Booster Energy by a replaced set, and a cell answering differently when it has not started it" (not (null holders) && differs)
      -- (the case a consistent guess meets: the holder faces a Neutralizing Gas holder, whose leaving lets the started item act)
      cover 1 "the same, with the holder facing an active Neutralizing Gas holder" (not (null holders) && differs && gasFacing)

refusals :: Dex -> Property
refusals dex = property $ do
  b <- genPointWith dex (teamsGen dex) AtMove
  if request b /= Awaiting MoveRequest True True || isJust (excluded b)
    then label "no move request to describe"
    else do
      let good = describe dex b
          tweak :: (Value -> Value) -> Either T.Text Battle
          tweak f = parseView dex (BL.toStrict (A.encode (f good))) >>= buildBattle dex
      case tweak id of
        Right _ -> pure ()
        Left e -> footnote (T.unpack e) >> failure
      let refused what r = case r of
            Left why -> assert (not (T.null why))
            Right _ -> footnote ("not refused: " ++ what) >> failure
      refused "version 2" (tweak (setKey "version" (Number 2)))
      refused "another format" (tweak (setKey "format" (String "gen9ubers")))
      refused "an unknown key" (tweak (setKey "colour" (String "red")))
      refused "a switch request with no fainted Pokemon" (tweak (setKey "request" (String "switch")))
      refused "an unknown request" (tweak (setKey "request" (String "team")))
      refused "no sides" (tweak (setKey "sides" (Array V.empty)))
      refused "a turn of 0" (tweak (setKey "turn" (Number 0)))
      forM_ [0, 1 :: Int] $ \side -> do
        refused "an active index out of the team" (tweak (editSide side (setKey "active" (Number 9))))
        refused "a pokemon list of another length" (tweak (editSide side (editKey "pokemon" (\v -> case v of Array xs -> Array (V.drop 1 xs); o -> o))))
        refused "an unknown species" (tweak (editSide side (editMon 0 (setKey "species" (String "notapokemon")))))
        refused "an unknown item" (tweak (editSide side (editMon 0 (setKey "item" (String "notanitem")))))
        refused "an unknown volatile" (tweak (editSide side (editActive b side (setKey "volatiles" (Array (V.fromList [object ["id" .= ("notavolatile" :: T.Text)]]))))))
        forM_ [("partiallytrapped", "a", 7), ("partiallytrapped", "a", 15), ("attract", "a", 16), ("yawn", "a", -1), ("syrupbomb", "a", 7), ("lockon", "a", 7), ("trapped", "b", 7), ("leechseed", "a", 2), ("counter", "b", 2), ("mirrorcoat", "b", 5), ("choicelock", "a", 99999), ("lockedmove", "b", 99999), ("twoturnmove", "a", -1)] $ \(name, key, v) ->
          refused ("a " <> T.unpack name <> " that points at nothing") (tweak (editSide side (editActive b side (setKey "volatiles" (Array (V.fromList [object ["id" .= (name :: T.Text), fromString key .= (v :: Int)]]))))))
        refused "a transformed Pokemon" (tweak (editSide side (editActive b side (setKey "volatiles" (Array (V.fromList [object ["id" .= ("transform" :: T.Text)]]))))))
        refused "a Pokemon under Illusion" (tweak (editSide side (editActive b side (setKey "illusion" (Number 1)))))
        refused "a fainted active Pokemon" (tweak (editSide side (editActive b side (setKey "hp" (Array (V.fromList [Number 0, Number 100]))))))
        refused "a result of this turn at a move request" (tweak (editSide side (editActive b side (setKey "this_turn_result" (String "true")))))
        refused "an attacker that is not in the foe's team" (tweak (editSide side (editActive b side (setKey "attacked_by" (Array (V.fromList [object ["source" .= (99 :: Int), "move" .= ("tackle" :: T.Text), "this_turn" .= False]]))))))
        refused "a negative count of hits taken" (tweak (editSide side (editActive b side (setKey "times_attacked" (Number (-1))))))
        refused "an unknown key of a Pokemon" (tweak (editSide side (editMon 0 (setKey "mood" (String "calm")))))
        let ids x = Array (V.fromList [object ["id" .= (i :: T.Text)] | i <- x])
            sideOfIx = sideOf (if side == 0 then P1 else P2) b
            benched = [o | o <- [0 .. SV.length (sMons sideOfIx) - 1], o /= activeOrig sideOfIx, monHp (sMons sideOfIx SV.! o) > 0]
        refused "a volatile listed twice" (tweak (editSide side (editActive b side (setKey "volatiles" (ids ["confusion", "confusion"])))))
        refused "a side condition listed twice" (tweak (editSide side (setKey "conditions" (ids ["reflect", "reflect"]))))
        refused "layers on a condition with none" (tweak (editSide side (setKey "conditions" (Array (V.fromList [object ["id" .= ("reflect" :: T.Text), "layers" .= (2 :: Int)]])))))
        refused "four layers of Spikes" (tweak (editSide side (setKey "conditions" (Array (V.fromList [object ["id" .= ("spikes" :: T.Text), "layers" .= (4 :: Int)]])))))
        refused "a raw slot of 0 layers on Spikes" (tweak (editSide side (setKey "conditions" (Array (V.fromList [object ["id" .= ("spikes" :: T.Text), "a" .= (0 :: Int)]])))))
        refused "a raw slot of 4 layers on Toxic Spikes" (tweak (editSide side (setKey "conditions" (Array (V.fromList [object ["id" .= ("toxicspikes" :: T.Text), "a" .= (4 :: Int)]])))))
        refused "a raw multiplier of 0 on Echoed Voice" (tweak (setKey "field" (object ["pseudo" .= [object ["id" .= ("echoedvoice" :: T.Text), "b" .= (0 :: Int)]]])))
        let nFainted = length (filter ((<= 0) . monHp) (SV.toList (sMons sideOfIx)))
        when (nFainted > 0) (refused "a total_fainted below the fainted Pokemon the side shows" (tweak (editSide side (setKey "total_fainted" (Number (fromIntegral nFainted - 1))))))
        refused "the status fnt with HP left" (tweak (editSide side (editActive b side (setKey "status" (String "fnt")))))
        refused "fainted with HP left" (tweak (editSide side (editActive b side (setKey "fainted" (Bool True)))))
        refused "a negative total_fainted" (tweak (editSide side (setKey "total_fainted" (Number (-1)))))
        refused "a negative active_turns" (tweak (editSide side (editActive b side (setKey "active_turns" (Number (-1))))))
        refused "tera_used false with a Terastallized Pokemon" (tweak (editSide side (setKey "tera_used" (Bool False) . editActive b side (setKey "terastallized" (String "Fire")))))
        refused "a Tera type that is ???" (tweak (editSide side (editActive b side (setKey "terastallized" (String "???")))))
        refused "a Stellar-boosted type that is ???" (tweak (editSide side (editActive b side (setKey "stellar_boosted" (Array (V.fromList [String "???"]))))))
        refused "an item_state key of another item" (tweak (editSide side (editActive b side (setKey "item" (String "leftovers") . setKey "item_state" (object ["started" .= True])))))
        refused "an ability_state key of another ability" (tweak (editSide side (editActive b side (setKey "ability" (String "pressure") . setKey "ability_state" (object ["fallen" .= (2 :: Int)])))))
        case benched of
          o : _ -> do
            refused "stats on a benched Pokemon" (tweak (editSide side (editMon o (setKey "stats" (object ["atk" .= (100 :: Int)])))))
            refused "types on a benched Pokemon" (tweak (editSide side (editMon o (setKey "types" (Array (V.fromList [String "Fire"]))))))
            refused "boosts on a benched Pokemon" (tweak (editSide side (editMon o (setKey "boosts" (object ["atk" .= (1 :: Int)])))))
          [] -> pure ()
        case benched of
          o : _ -> refused "two Terastallized Pokemon" (tweak (editSide side (setKey "tera_used" (Bool True) . editMon o (setKey "terastallized" (String "Fire")) . editActive b side (setKey "terastallized" (String "Fire")))))
          [] -> pure ()
      where
        setKey k v = editKey k (const v)

-- | Whether a description is refused, with a reason.
refusedWith :: Dex -> Value -> Either T.Text ()
refusedWith dex v = case parseView dex (BL.toStrict (A.encode v)) >>= buildBattle dex of
  Left e | not (T.null e) -> Right ()
  Left _ -> Left "refused with no reason"
  Right _ -> Left "not refused"

midTurnRefusals :: Dex -> Property
midTurnRefusals dex = property $ do
  revive <- forAll (Gen.frequency [(3, pure False), (1, pure True)])
  b <- if revive
    then genPointUntil dex (reviveTeams dex) (\x -> bRequest x == ReqSwitch && any (\p -> monSwitchFlag (activeMon p x) == SwitchRevive) [P1, P2])
    else genPointWith dex (Gen.frequency [(3, pivotTeams dex), (2, slowPivotTeams dex), (2, ejectButtonTeams dex), (1, forcedTeams dex)]) AtSwitch
  let flagged = [p | p <- [P1, P2], monSwitchFlag (activeMon p b) /= NoSwitch, not (monFainted (activeMon p b))]
      replacement = null flagged && SV.null (bQueue b) && any (\p -> monFainted (activeMon p b)) [P1, P2]
  if not (atWhereIs AtSwitch b) || isJust (excluded b)
    then label "no switch request to describe"
    else if replacement
      then do
        -- the slot condition of Revival Blessing goes with its flag: at a replacement request there is none
        let good = describe dex b
        refused "the slot condition revivalblessing with no flag" (editSide 0 addRevivalSlot good)
        cover 3 "a replacement request" True
      else if null flagged
        then label "no mid-turn switch request to describe"
        else do
          let good = describe dex b
              ix p = if p == P1 then 0 else 1 :: Int
              hasKey k v = case v of Object o -> KM.member (K.fromText k) o; _ -> False
              sideAt p = case good of
                Object o | Just (Array xs) <- KM.lookup "sides" o -> xs V.! ix p
                _ -> Null
              dropKey k = editKey' (\o -> KM.delete (K.fromText k) o)
              setK k v = editKey' (KM.insert (K.fromText k) v)
              fp = case flagged of
                f : _ -> f
                [] -> P1  -- (not reached: the case of no flagged side is set aside above)
              other' = other fp
              move = hasKey "switch_move" (sideAt fp)
              residual = hasKey "residual_pending" good
              sides = [P1, P2]
              reviveFlag = monSwitchFlag (activeMon fp b) == SwitchRevive
              setsByMove = move || reviveFlag
          case parseView dex (BL.toStrict (A.encode good)) >>= buildBattle dex of
            Right _ -> pure ()
            Left e -> footnote (T.unpack e) >> failure
          refused "keys at a move request" (setK "request" (String "move") good)
          refused "an unknown flag" (editSide (ix fp) (setK "switch_flag" (String "pass")) good)
          refused "a flag of no name" (editSide (ix fp) (setK "switch_flag" (String "")) good)
          refused "a move with no flag" (editSide (ix fp) (dropKey "switch_flag") good)
          refused "a flag on a fainted Pokemon" (editSide (ix fp) (editMon (activeOrig (sideOf fp b)) (setKey "hp" (Number 0))) good)
          refused "a pending move on the flagged Pokemon" (editSide (ix fp) (setK "move_pending" (Bool True)) good)
          when setsByMove (refused "a flag that a move set, with the residual left out" (dropKey "residual_pending" good))
          if reviveFlag
            then do
              -- Revival Blessing fails with no fainted teammate, and its flag goes with its slot condition
              let healed v = foldr (\o -> editSide (ix fp) (editMon o (setKey "hp" (Number 1)))) v [o | (o, m) <- zip [0 ..] (SV.toList (sMons (sideOf fp b))), monFainted m]
              refused "revive with no fainted teammate" (healed good)
              refused "revive with no slot condition" (editSide (ix fp) (dropKey "slot_conditions") good)
              refused "a move named for the flag of Revival Blessing" (editSide (ix fp) (setK "switch_move" (String "uturn")) good)
              refused "a move's flag on the user of Revival Blessing, with its slot condition" (editSide (ix fp) (setK "switch_flag" (String "move") . setK "switch_move" (String "uturn")) good)
              refused "two flags that moves set" (editSide (ix other') (setK "switch_flag" (String "move") . setK "switch_move" (String "uturn")) good)
            else do
              refused "the flag of Revival Blessing with no slot condition" (editSide (ix fp) (setK "switch_flag" (String "revive") . dropKey "switch_move") good)
              refused "the slot condition revivalblessing with a forced or move flag" (editSide (ix fp) addRevivalSlot good)
          if move
            then do
              refused "a move's flag with no move" (editSide (ix fp) (dropKey "switch_move") good)
              refused "a move that sets no flag" (editSide (ix fp) (setK "switch_move" (String "tackle")) good)
              refused "Revival Blessing as a move's flag" (editSide (ix fp) (setK "switch_move" (String "revivalblessing")) good)
              refused "two flags that moves set" (editSide (ix other') (setK "switch_flag" (String "move") . setK "switch_move" (String "uturn")) good)
            else when (not reviveFlag) $
              refused "a move named for a flag that is not a move's" (editSide (ix fp) (setK "switch_move" (String "uturn")) good)
          -- no bench Pokemon to switch to
          let benchless v = foldr (\o -> editSide (ix fp) (editMon o (setKey "hp" (Number 0)))) v [o | o <- [0 .. SV.length (sMons (sideOf fp b)) - 1], o /= activeOrig (sideOf fp b)]
          when (not reviveFlag) (refused "a flag with no bench" (benchless good))
          -- a queue behind a request that flags no side (a fainted Pokemon alone is replaced when the queue is empty: with no residual that is a replacement request, which is valid)
          let unflagged v = foldr (\p -> editSide (ix p) (dropKey "switch_flag" . dropKey "switch_move")) v sides
              fainted = any (\p -> monFainted (activeMon p b)) sides
          when (residual || not fainted) $
            refused "a request that flags no side (with a queue, or with no fainted Pokemon)" (unflagged good)
          when (not residual) $
            refused "a pending move with no residual" (editSide (ix other') (setK "move_pending" (Bool True)) good)
          label (if residual then "a residual queued" else "no residual queued")
          cover 5 "the flag of Revival Blessing" reviveFlag
          label (if reviveFlag then "the flag of Revival Blessing" else if move then "a move's flag" else "a forced flag")
  where
    refused what v = case refusedWith dex v of
      Right () -> pure ()
      Left why -> footnote (what ++ ": " ++ T.unpack why) >> failure
    -- the slot condition that goes with Revival Blessing's flag, added to a side's description
    addRevivalSlot = editKey' (\o -> KM.insert "slot_conditions" (Array (V.fromList [object ["id" .= ("revivalblessing" :: T.Text)]])) o)
    setKey k v = editKey k (const v)
    editKey' f v = case v of Object o -> Object (f o); _ -> v

-- | The mid-turn keys written as false (a client that always writes them) or left out build the same battle, at the requests that did not have them.
absentKeys :: Dex -> Property
absentKeys dex = property $ do
  w <- forAll (Gen.element [AtMove, AtSwitch])
  b <- genPointWith dex (teamsGen dex) w
  if not (atWhereIs w b) || isJust (excluded b) || not (SV.null (bQueue b)) || any (\p -> monSwitchFlag (activeMon p b) /= NoSwitch && not (monFainted (activeMon p b))) [P1, P2]
    then label "a request with mid-turn keys, or none to describe"
    else do
      let good = describe dex b
          built v = evalEither (parseView dex (BL.toStrict (A.encode v)) >>= buildBattle dex)
          explicit = editKey "residual_pending" (const (Bool False)) (editSide 0 (editKey "move_pending" (const (Bool False))) (editSide 1 (editKey "move_pending" (const (Bool False))) good))
      b1 <- built good
      b2 <- built explicit
      b1 === b2
      assert (SV.null (bQueue b1))

fractions :: Dex -> Property
fractions dex = property $ do
  b <- genPointWith dex (teamsGen dex) AtMove
  if request b /= Awaiting MoveRequest True True || isJust (excluded b)
    then label "no move request to describe"
    else do
      -- a fraction for the Pokemon of both sides that are not the active one (an active Pokemon at 0 is refused)
      let mons p = [0 .. SV.length (sMons (sideOf p b)) - 1]
      den <- forAll (Gen.element [1, 2, 7, 48, 100, 100, 100, 100, 100, 1000])
      -- (one in five is the denominator less one: 99 percent is where the rounding of the percentage shown changes the answer)
      fracs <- forAll (Gen.list (Range.singleton 12) (Gen.frequency [(4, Gen.int (Range.linear 0 1000)), (1, pure (den - 1))]))
      let pick i = let k = fracs !! (i `mod` 12) in min den (k `mod` (den + 1))
          assignments = [(p, o, pick (i + 6 * fromEnum (p == P2))) | p <- [P1, P2], (i, o) <- zip [0 ..] (mons p), o /= activeOrig (sideOf p b)]
          -- (the Pokemon at 0 are fainted: the side's count of fainted Pokemon is at least theirs)
          fainted p = length [() | (q, _, n) <- assignments, q == p, n == 0] + length [() | o <- mons p, monHp (monOf b (Actor p o)) <= 0, (p, o) `notElem` [(q, x) | (q, x, _) <- assignments]]
          edits v = foldr (\(p, o, n) -> editSide (if p == P1 then 0 else 1) (editKey "total_fainted" (\t -> case t of Number x -> Number (max x (fromIntegral (fainted p))); u -> u)) . editSide (if p == P1 then 0 else 1) (editMon o (\m -> editKey "hp" (const (Array (V.fromList [Number (fromIntegral n), Number (fromIntegral den)]))) (foldr (\k -> editKey k (const Null)) m ["fainted", "status", "status_state"])))) v assignments
      cover 10 "a Pokemon at 99 percent" (den == 100 && any (\(_, _, n) -> n == 99) assignments)
      built <- evalEither (parseView dex (BL.toStrict (A.encode (edits (describe dex b)))) >>= buildBattle dex)
      forM_ assignments $ \(p, o, n) -> do
        let m = monOf built (Actor p o)
            mx = monMaxHp m
            hp = monHp m
        assert (hp >= 0 && hp <= mx)
        assert ((n == 0) == (hp == 0))
        assert (monFainted m == (hp == 0))
        if den == mx
          then hp === n
          else if den == 100
            -- a percentage: the largest HP that Showdown shows as n (ceil(100 * hp / maxhp), and 99 for a Pokemon that is not at full HP), at least 1 and, below 100, at most max - 1
            then hp === (if n == 0 then 0 else if n >= 100 then mx else last (1 : [h | h <- [1 .. mx - 1], shown h mx <= n]))
            else assert (n == 0 || abs (2 * hp * den - 2 * n * mx) <= den || hp == 1)

-- | The percentage of a Pokemon's HP that Showdown's client shows its foe: the rounded-up percentage, 99 at most for a Pokemon that is not at full HP.
shown :: Int -> Int -> Int
shown hp mx
  | hp <= 0 = 0
  | hp >= mx = 100
  | otherwise = min 99 ((100 * hp + mx - 1) `quot` mx)

-- | An object with a key set (added if absent).
editKey :: T.Text -> (Value -> Value) -> Value -> Value
editKey k f (Object o) = Object (KM.insert (K.fromText k) (f (fromMaybe Null (KM.lookup (K.fromText k) o))) o)
editKey _ _ v = v

editSide :: Int -> (Value -> Value) -> Value -> Value
editSide i f = editKey "sides" (\v -> case v of
  Array xs -> Array (V.imap (\j x -> if j == i then f x else x) xs)
  o -> o)

editMon :: Int -> (Value -> Value) -> Value -> Value
editMon i f = editKey "pokemon" (\v -> case v of
  Array xs -> Array (V.imap (\j x -> if j == i then f x else x) xs)
  o -> o)

editActive :: Battle -> Int -> (Value -> Value) -> Value -> Value
editActive b side f = editMon (activeOrig (sideOf (if side == 0 then P1 else P2) b)) f

-- | Where two battles differ, apart from the effect orders (for a failure's footnote): the field names before the first tokens that differ in the text of each Pokemon, side and the rest.
stateDiff :: Battle -> Battle -> [String]
stateDiff x y =
  wordsDiff "battle" (show (x {bP1 = noSide, bP2 = noSide})) (show (y {bP1 = noSide, bP2 = noSide}))
    ++ concat [wordsDiff (show p) (show ((sideOf p x) {sMons = SV.empty})) (show ((sideOf p y) {sMons = SV.empty})) | p <- [P1, P2]]
    ++ concat [wordsDiff (show p ++ " " ++ show i) (show (monOf x (Actor p i))) (show (monOf y (Actor p i))) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p x)) - 1]]
  where
    noSide = sideOf P1 x
    wordsDiff what a c =
      let ta = tokens a
          tc = tokens c
      in if length ta /= length tc then [what ++ ": the shapes differ"] else [what ++ ": " ++ k ++ " " ++ u ++ " / " ++ v | (k, u, v) <- zip3 (keys ta) ta tc, u /= v]
    keys ts = drop 1 (scanl (\k (t, nxt) -> if nxt == ("=" :: String) then t else k) "" (zip ts (drop 1 ts ++ [""])))
    tokens = filter (not . null) . words . map (\c -> if c `elem` (",{}[]()" :: String) then ' ' else c) . dropOrders
    pre = "esOrder = " :: String
    -- (nor the category of a hit taken, which a description does not give)
    category = "atPhysical = " :: String
    dropOrders str = case str of
      [] -> []
      _ | category `isPrefixOf` str -> category ++ "True" ++ dropOrders (dropWhile (`elem` ['A' .. 'z']) (drop (length category) str))
      _ | pre `isPrefixOf` str -> "esOrder = 0" ++ dropOrders (dropWhile (`elem` ['0' .. '9']) (drop (length pre) str))
      (c : cs) -> c : dropOrders cs
