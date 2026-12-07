{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle built from a view ('Engine.World'): a battle described as a client of one side would describe it, built again, answers the damage batch as the original does.
--
-- There is no referee for a built state, so the reference is the original battle: 'describe' writes the description of a battle at a move decision point (the true sets of both sides,
-- exact HP, and what each field of the format carries), 'buildBattle' builds it, and every cell of 'genCells' is answered the same by both, with no side replaced and with sides replaced by
-- generated teams. A battle holding state the description does not carry is set aside only by a named predicate ('excluded'), and the cases it set aside are counted.
module World (worldProps, worldCovered, describe, excluded, atWhereIs) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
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
import Engine.State
import Engine.Team (spreadStats)
import DamageQuery (Where (..), genCells, genPointWith, genReplacements, teamsGen)
import Playout (checkBattle, genLockTeams)

worldProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
worldProps dex n stat =
  [ ( fromString "a battle built from the description of a move decision point or a replacement switch request answers the damage batch as the original does, with no side replaced and with sides replaced, and holds every invariant of a decision point"
    , stat (roundTrip dex) )
  , ( fromString "a description that cannot be taken is refused with a reason and builds nothing: a bad version or format, an unknown id or key, a pokemon list of another length than the team, a fainted active Pokemon, a transformed or disguised Pokemon, an active index out of the team"
    , withTests (fromIntegral n) (refusals dex) )
  , ( fromString "an HP given as a fraction is the nearest HP to it, at least 1 unless the numerator is 0 and the exact HP when the denominator is the maximum HP, and a Pokemon is fainted exactly when its HP is 0"
    , withTests (fromIntegral n) (fractions dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
worldCovered :: Dex -> [(String, Property)]
worldCovered dex = [("a battle built from a view against the original", roundTrip dex)]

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
      , "pseudo" .= [state (fcName i) st | CondEntry i st <- SV.toList (fPseudo f)]
      ]
    sideJson p = object
      [ "team" .= [setJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      , "active" .= activeOrig s
      , "slots" .= U.toList (sSlots s)
      , "conditions" .= [state (fcName i) st | CondEntry i st <- SV.toList (sConds s)]
      , "slot_conditions" .= [state (fcName i) st | CondEntry i st <- SV.toList (sSlotConds s)]
      , "tera_used" .= sTeraUsed s
      , "total_fainted" .= sTotalFainted s
      , "fainted_last_turn" .= sFaintedLastTurn s
      , "pokemon" .= [monJson p i | i <- [0 .. SV.length (sMons s) - 1]]
      ]
      where s = sideOf p b
    -- the state of a condition: its duration, and the engine's two slots where the state has them
    state :: T.Text -> EffectState -> Value
    state i st = object (["id" .= i, "turns" .= esDuration st] ++ ["a" .= esA st | esA st /= -1] ++ ["b" .= esB st | esB st /= -1])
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
            ++ [ "status_state" .= stateObject (monStatusState m) | monStatus m `notElem` [StatusNone, StatusFainted] ]
            ++ [ "terastallized" .= typeName (monTeraType m) | monTerastallized m ]
            ++ [ "item" .= itemId dx (monItem m) | monItem m /= sSetItems s U.! i ]
            ++ [ "item_state" .= stateObject (monItemState m) | monItem m /= noItem ]
            ++ [ "ability" .= abilityId dx (monAbility m) | monAbility m /= monSetAbility m ]
            ++ [ "base_ability" .= abilityId dx (monBaseAbility m) | monBaseAbility m /= monSetAbility m ]
            ++ [ "ability_state" .= stateObject (monAbilityState m) ]
            ++ [ "boosts" .= boostsJson (monBoosts m) | active ]
            ++ [ "volatiles" .= [state (condName (toEnum v)) vs | Volatile v vs <- SV.toList (monVolatiles m)] | active ]
            ++ [ "moves" .= [object ["id" .= mvId (moveData dx (msMove ms)), "pp" .= msPP ms, "max_pp" .= msMaxPP ms, "disabled" .= msDisabled ms] | ms <- SV.toList (monMoves m)] | not movesDefault ]
            ++ [ "types" .= (typeName (monType1 m) : [typeName (monType2 m) | monType2 m /= -1]) | (monType1 m, monType2 m) /= (spType1 spec, spType2 spec) ]
            ++ [ "added_type" .= typeName (monAddedType m) | monAddedType m >= 0 ]
            ++ [ "stats" .= object ["atk" .= stAtk st, "def" .= stDef st, "spa" .= stSpa st, "spd" .= stSpd st, "spe" .= stSpe st] | st /= expectedStats ]
            ++ [ "active_turns" .= monActiveTurns m ]
            ++ [ "times_attacked" .= monTimesAttacked m | monTimesAttacked m /= 0 ]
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
    stateObject st = object (["turns" .= esDuration st] ++ ["a" .= esA st | esA st /= -1] ++ ["b" .= esB st | esB st /= -1])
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
        cover 50 "built and compared" True
        cover 5 "a replacement switch request built and compared" (w == AtSwitch)

-- ---------------------------------------------------------------------------
-- Refusals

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
      den <- forAll (Gen.element [1, 2, 7, 48, 100, 1000])
      fracs <- forAll (Gen.list (Range.singleton 12) (Gen.int (Range.linear 0 1000)))
      let pick i = let k = fracs !! (i `mod` 12) in min den (k `mod` (den + 1))
          assignments = [(p, o, pick (i + 6 * fromEnum (p == P2))) | p <- [P1, P2], (i, o) <- zip [0 ..] (mons p), o /= activeOrig (sideOf p b)]
          edits v = foldr (\(p, o, n) -> editSide (if p == P1 then 0 else 1) (editMon o (\m -> editKey "hp" (const (Array (V.fromList [Number (fromIntegral n), Number (fromIntegral den)]))) (editKey "fainted" (const Null) m)))) v assignments
      built <- evalEither (parseView dex (BL.toStrict (A.encode (edits (describe dex b)))) >>= buildBattle dex)
      forM_ assignments $ \(p, o, n) -> do
        let m = monOf built (Actor p o)
            mx = monMaxHp m
            hp = monHp m
        assert (hp >= 0 && hp <= mx)
        assert ((n == 0) == (hp == 0))
        assert (monFainted m == (hp == 0))
        if den == mx then hp === n else assert (n == 0 || abs (2 * hp * den - 2 * n * mx) <= den || hp == 1)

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
