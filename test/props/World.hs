{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle built from a view ('Engine.World'): a battle described as a client of one side would describe it, built again, answers the damage batch as the original does.
--
-- There is no referee for a built state, so the reference is the original battle: 'describe' writes the description of a battle at a move decision point (the true sets of both sides,
-- exact HP, and what each field of the format carries), 'buildBattle' builds it, and every cell of 'genCells' is answered the same by both, with no side replaced and with sides replaced by
-- generated teams. A battle holding state the description does not carry is set aside only by a named predicate ('excluded'), and the cases it set aside are counted.
module World (worldProps, worldCovered, describe, excluded, atWhereIs) where

import Control.Monad (forM_, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Bits (testBit)
import Data.List (isPrefixOf)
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
import Engine.Dex (Dex (..), Condition (..), MoveData (..), SpeciesData (..), abilityId, itemId, moveData, speciesData)
import Engine.Event (CondId (..), condName)
import Engine.Heard (refreshHeard)
import Engine.DamageQuery (DamageCell (..), replaceSets)
import Engine.World (StateKind (..), namedSlotKeys)
import Engine.State
import Engine.Team (spreadStats)
import DamageQuery (Where (..), genCells, genPointWith, genReplacements, kitTeams, teamsGen)
import Playout (checkBattle, genLockTeams)

worldProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
worldProps dex n stat =
  [ ( fromString "a battle built from the description of a move decision point or a replacement switch request answers the damage batch as the original does, with no side replaced and with sides replaced, and holds every invariant of a decision point"
    , stat (roundTrip dex) )
  , ( fromString "a description that cannot be taken is refused with a reason and builds nothing: a bad version or format, an unknown id or key, a pokemon list of another length than the team, a fainted active Pokemon, a transformed or disguised Pokemon, an active index out of the team; a duplicate condition, layers where there are none, a contradiction (fnt with HP, fainted with HP, two Terastallized Pokemon, tera_used false with one), stats, types or boosts on a benched Pokemon, a Tera type that is ???"
    , withTests (fromIntegral n) (refusals dex) )
  , ( fromString "a description whose every state is reduced to its id (no duration, no raw slot, no optional key) except the keys that the docs list as changing a damage answer builds a battle that answers the damage batch as the full description does, with and without the sides replaced"
    , stat (strippedDefaults dex) )
  , ( fromString "an HP given as a fraction is the HP it stands for (the exact HP when the denominator is the maximum HP, the largest HP that Showdown shows as that percentage for a denominator of 100, else the nearest, at least 1 unless the numerator is 0), and a Pokemon is fainted exactly when its HP is 0"
    , withTests (fromIntegral n) (fractions dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
worldCovered :: Dex -> [(String, Property)]
worldCovered dex = [("a battle built from a view against the original", roundTrip dex), ("a battle built from a view with its states reduced to their defaults", strippedDefaults dex)]

-- ---------------------------------------------------------------------------
-- The description of a battle

-- | The description of a battle at a move decision point, as the format carries it: the true sets of both sides (the sets as they were built), exact HP, and for each field
-- of the format the value the battle holds where it differs from what the builder takes for a description that leaves it out.
describe :: Dex -> Battle -> Value
describe dx b = object
  [ "version" .= (1 :: Int)
  , "format" .= ("gen9ou" :: T.Text)
  , "turn" .= bTurn b
  , "request" .= (if bRequest b == ReqSwitch then "switch" else "move" :: T.Text)
  , "last_move" .= (if bLastMove b < 0 then Null else String (mvId (moveData dx (bLastMove b))))
  , "field" .= fieldJson
  , "sides" .= [sideJson P1, sideJson P2]
  ]
  where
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
      [ "team" .= [setJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      , "active" .= activeOrig s
      , "slots" .= U.toList (sSlots s)
      , "conditions" .= [state StateCondition (fcName i) st | CondEntry i st <- SV.toList (sConds s)]
      , "slot_conditions" .= [state StateCondition (fcName i) st | CondEntry i st <- SV.toList (sSlotConds s)]
      , "tera_used" .= sTeraUsed s
      , "total_fainted" .= sTotalFainted s
      , "fainted_last_turn" .= sFaintedLastTurn s
      , "pokemon" .= [monJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      ]
      where s = sideOf p b
    -- the state of a condition: its duration, and the engine's two slots where the state has them
    state :: StateKind -> T.Text -> EffectState -> Value
    state kind i st = object ("id" .= i : stateFields kind i st)
    -- the state's keys as a client writes them: the duration, the named keys that stand for a slot, and a raw slot only where no name stands for it
    stateFields :: StateKind -> T.Text -> EffectState -> [Pair]
    stateFields kind i st =
      ["turns" .= esDuration st]
        -- (an ability's state is given in full: a client cannot say -1, "not started", and 0 is the same to every reader, but the default of an absent key is what the ability's start would leave)
        ++ [ fromString (T.unpack k) .= namedValue kd (max 0 v) | kind == StateAbility, (k, sl, kd) <- named, let v = slot sl, v == -1 ]
        ++ [ fromString (T.unpack k) .= namedValue kd v | (k, sl, kd) <- named, let v = slot sl, v /= -1 ]
        ++ ["a" .= esA st | esA st /= -1, 0 `notElem` [sl | (_, sl, _) <- named]]
        ++ ["b" .= esB st | esB st /= -1, 1 `notElem` [sl | (_, sl, _) <- named]]
      where
        named = namedSlotKeys kind i
        slot sl = if sl == 0 then esA st else esB st
        namedValue :: Int -> Int -> A.Value
        namedValue kd v = case kd of
          1 -> A.toJSON (v == 1)
          2 -> A.toJSON (mvId (moveData dx v))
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
            ++ [ "item_state" .= object (stateFields StateCondition (itemId dx (monItem m)) (monItemState m)) | monItem m /= noItem ]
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
excluded :: Battle -> Maybe String
excluded b
  | any (\m -> monTransformed m) mons = Just "a Pokemon has transformed (refused)"
  | any (\m -> monIllusion m >= 0) mons = Just "a Pokemon is under Illusion (refused)"
  | bRequest b == ReqSwitch && not (SV.null (bQueue b)) = Just "a switch request with an action still queued behind it (a pivot's: refused)"
  | bRequest b == ReqSwitch && any (\p -> let a = activeMon p b in monSwitchFlag a /= NoSwitch && not (monFainted a && monSwitchFlag a == SwitchForced)) [P1, P2] = Just "a switch request that is not the replacement of a fainted Pokemon (a pivot, an Eject Button or Pack, Revival Blessing: refused)"
  | otherwise = Nothing
  where mons = [m | p <- [P1, P2], m <- SV.toList (sMons (sideOf p b))]

-- ---------------------------------------------------------------------------
-- The round trip

roundTrip :: Dex -> Property
roundTrip dex = property $ do
  w <- forAll (Gen.frequency [(3, pure AtMove), (1, pure AtSwitch)])
  b <- genPointWith dex (Gen.frequency [(5, teamsGen dex), (1, genLockTeams dex)]) w
  if not (atWhereIs w b)
    then label "the battle ended before the request"
    else case excluded b of
      Just why -> label (fromString ("set aside: " ++ why))
      Nothing -> do
        let json = BL.toStrict (A.encode (describe dex b))
        view <- evalEither (parseView dex json)
        b' <- evalEither (buildBattle dex view)
        -- the invariants of a decision point, the heard-cache invariant among them
        case checkBattle dex b' of
          Left e -> footnote e >> failure
          Right () -> pure ()
        refreshHeard dex b' === b'
        -- what each player is asked and what the engine accepts
        forM_ [P1, P2] $ \p -> do
          legalChoices b' p === legalChoices b p
        cells <- forAll (genCells b)
        (r1, r2) <- forAll (genReplacements dex b)
        let answers x t1 t2 = SV.toList (damageBatch dex x t1 t2 (SV.fromList cells))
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
        cover 5 "a replacement switch request built and compared" (w == AtSwitch)

-- ---------------------------------------------------------------------------
-- Refusals

-- | The keys of a state that change what a damage query answers, which a client therefore gives where it knows them: (the id of the condition, volatile or ability, the key). Every other key
-- of every state (the durations, the raw slots, the named keys not listed) has a default that gives the same answers; 'strippedDefaults' checks it. The list is the one in docs/ffi.md, "What
-- changes a damage answer".
damageKeys :: [(T.Text, T.Text)]
damageKeys =
  [ ("protosynthesis", "stat"), ("protosynthesis", "from_booster"), ("quarkdrive", "stat"), ("quarkdrive", "from_booster"), ("slowstart", "counter"), ("protean", "used"), ("libero", "used"), ("rollout", "hit_count"), ("furycutter", "multiplier"), ("metronome", "count"), ("metronome", "move")
  , ("spikes", "layers"), ("toxicspikes", "layers"), ("echoedvoice", "multiplier") ]

-- | The description with every state reduced to its id, and what 'damageKeys' lists kept: no duration (nor the weather's and the terrain's), no raw slot, no other named key.
stripStates :: Dex -> Battle -> Value -> Value
stripStates dx b = stripStatesExcept dx b (const False)

-- | 'stripStates' leaving the named units whole (for finding which state an answer reads): @field@, @side0 conditions@, @side1 slot_conditions@, @side0 pokemon 2 volatiles@, and so on.
stripStatesExcept :: Dex -> Battle -> (T.Text -> Bool) -> Value -> Value
stripStatesExcept dx b whole = editKey "field" (unless "field" (dropKeys ["weather_turns", "terrain_turns"] . editKey "pseudo" stripList)) . editKey "sides" (\v -> case v of
  Array xs -> Array (V.imap side xs)
  o -> o)
  where
    unless name f = if whole name then id else f
    sideName si = "side" <> T.pack (show (si :: Int))
    pokeName si j k = sideName si <> " pokemon " <> T.pack (show (j :: Int)) <> " " <> k
    keep i k = (i, k) `elem` damageKeys
    dropKeys ks (Object o) = Object (foldr (KM.delete . K.fromText) o ks)
    dropKeys _ v = v
    idOf o = case KM.lookup "id" o of Just (String t) -> t; _ -> ""
    stripEntry (Object o) = Object (KM.filterWithKey (\k _ -> K.toText k == "id" || keep (idOf o) (K.toText k)) o)
    stripEntry v = v
    stripList (Array es) = Array (V.map stripEntry es)
    stripList v = v
    stripOwned i (Object o) = Object (KM.filterWithKey (\k _ -> keep i (K.toText k)) o)
    stripOwned _ v = v
    side si sd = editKey "conditions" (unless (sideName si <> " conditions") stripList) (editKey "slot_conditions" (unless (sideName si <> " slot_conditions") stripList) (editKey "pokemon" (pokemon si (if si == 0 then P1 else P2)) sd))
    pokemon si p v = case v of
      Array ms -> Array (V.imap (\j m ->
        let mon = monOf b (Actor p j)
            nm = pokeName si j
        in editKey "volatiles" (unless (nm "volatiles") stripList) (editKey "status_state" (unless (nm "status_state") (stripOwned "")) (editKey "item_state" (unless (nm "item_state") (stripOwned "")) (editKey "ability_state" (unless (nm "ability_state") (stripOwned (abilityId dx (monAbility mon)))) m)))) ms)
      o -> o

strippedDefaults :: Dex -> Property
strippedDefaults dex = property $ do
  w <- forAll (Gen.frequency [(3, pure AtMove), (1, pure AtSwitch)])
  b <- genPointWith dex (Gen.frequency [(2, teamsGen dex), (3, strippedTeams dex)]) w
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
            ab p = abilityId dex (monAbility (activeMon p b))
            sideHas p names = or [fcId i `elem` names | CondEntry i _ <- SV.toList (sConds (sideOf p b))]
            fcId i = maybe "" cnId (dxFieldConds dex V.!? i)
        -- a stand-in row is on the stored state of a Pokemon that is not on the field, and the ability state it reads is what is left of the Pokemon's last turn in play: no description
        -- carries it, so a stand-in row whose entering Pokemon has an ability with a state is compared by its status alone (the sets of the replaced sides are the ones that come in)
        -- (the abilities with a named state, and Neutralizing Gas, whose `ending` flag a benched holder keeps from its last turn in play: no key stands for it)
        let stateful p j = (let ab' = abilityId dex (monAbility (monOf bSets (Actor p j))) in not (null (namedSlotKeys StateAbility ab')) || ab' == "neutralizinggas") && j /= activeOrig (sideOf p b)
            bSets = replaceSets dex r1 r2 b
            comparable rs t1 t2 = [ if brStatus r == BatchStandIn && (stateful (dcPlayer c) (dcMon c) || stateful (other (dcPlayer c)) (dcFoe c)) then r {brHigh = 0, brLow = 0} else r
                                  | (c, r) <- zip cells (rs t1 t2) ]
        footnote (unlines ("the battle built from the reduced description differs from the full one's in:" : stateDiff bFull bStripped))
        let units = ["field"] ++ concat [[sideName' si <> " conditions", sideName' si <> " slot_conditions"] ++ [sideName' si <> " pokemon " <> T.pack (show j) <> " " <> k | j <- [0 .. 5], k <- ["volatiles", "status_state", "item_state", "ability_state"]] | si <- [0, 1 :: Int]]
            sideName' si = "side" <> T.pack (show si)
            culprits = [u | u <- units, let v = stripStatesExcept dex b (== u) full, Right x <- [parseView dex (BL.toStrict (A.encode v)) >>= buildBattle dex], comparable (answers x) Nothing Nothing == comparable (answers bFull) Nothing Nothing, comparable (answers bStripped) Nothing Nothing /= comparable (answers bFull) Nothing Nothing]
        footnote ("keeping one of these whole makes the answers equal: " ++ show culprits)
        footnote ("the full description: " ++ T.unpack (T.take 6000 (T.pack (show (A.encode full)))))
        comparable (answers bStripped) Nothing Nothing === comparable (answers bFull) Nothing Nothing
        comparable (answers bStripped) r1 r2 === comparable (answers bFull) r1 r2
        cover 1 "a Supreme Overlord holder in play with a fallen ally" (or [ab p == "supremeoverlord" && sTotalFainted (sideOf p b) > 0 | p <- [P1, P2]])
        cover 1 "a Protean or Libero holder that has changed type" (or [ab p `elem` ["protean", "libero"] && esA (monAbilityState (activeMon p b)) == 1 | p <- [P1, P2]])
        cover 1 "Spikes or Toxic Spikes on a side" (or [sideHas p ["spikes", "toxicspikes"] | p <- [P1, P2]])
        cover 1 "Echoed Voice in play" (or [fcId i == "echoedvoice" | CondEntry i _ <- SV.toList (fPseudo (bField b))])
        cover 1 "a Slow Start holder in play" (or [ab p == "slowstart" | p <- [P1, P2]])
        cover 1 "a Gluttony holder in play" (or [ab p == "gluttony" | p <- [P1, P2]])
        cover 1 "a Metronome item holder in play" (or [itemId dex (monItem (activeMon p b)) == "metronome" | p <- [P1, P2]])
        cover 1 "built and compared" True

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
    dropOrders str = case str of
      [] -> []
      _ | pre `isPrefixOf` str -> "esOrder = 0" ++ dropOrders (dropWhile (`elem` ['0' .. '9']) (drop (length pre) str))
      (c : cs) -> c : dropOrders cs
