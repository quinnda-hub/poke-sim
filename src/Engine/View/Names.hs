{-# LANGUAGE OverloadedStrings #-}
-- | Showdown's names for the things a message refers to, both ways: an index to the text a line writes, and the text
-- back to the index (view slice). The tables are 'Engine.Dex.dxNames'.
module Engine.View.Names
  ( -- * Names of indices
    speciesName
  , moveName
  , abilityName
  , itemName
  , typeName
  , condText
  , fieldName
  , refName
  , statText
  , statusText
    -- * Names to indices
  , speciesIx
  , moveIx
  , abilityIx
  , itemIx
  , typeIx
  , lookupBare
  , parseStat
  , parseStatus
    -- * Effects
  , effectText
  , parseEffect
  , parseTypeList
  , litText
  , isLitText
    -- * The formes a line hides
  , detailsSpecies
  , previewSpecies
  , baseSpeciesName
    -- * Free text lines
  , berryLoses
  , berryBoth
  ) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Read as TR
import qualified Data.Vector as V

import Engine.Dex
import Engine.Event (CondId)
import Engine.Rule (BoostStat (..), StatusId (..))
import Engine.View.Msg

-- ---------------------------------------------------------------------------
-- Indices to names

nameAt :: V.Vector T.Text -> Int -> T.Text
nameAt v i = fromMaybe "" (v V.!? i)

speciesName, moveName, abilityName, itemName, typeName, fieldName :: Dex -> Int -> T.Text
speciesName dx = nameAt (dnSpecies (dxNames dx))
moveName dx = nameAt (dnMoves (dxNames dx))
abilityName dx = nameAt (dnAbilities (dxNames dx))
itemName dx = nameAt (dnItems (dxNames dx))
typeName dx = nameAt (dxTypeNames dx)
fieldName dx = nameAt (dnFields (dxNames dx))

condText :: Dex -> CondId -> T.Text
condText dx c = nameAt (dnConds (dxNames dx)) (fromEnum c)

-- | The display name of what an 'EffectRef' refers to.
refName :: Dex -> EffectRef -> T.Text
refName dx r = case r of
  EMove i -> moveName dx i
  EAbility i -> abilityName dx i
  EItem i -> itemName dx i
  ECond c -> condText dx c
  EField i -> fieldName dx i
  EType i -> typeName dx i
  ESpecies i -> speciesName dx i

statText :: BoostStat -> T.Text
statText s = case s of
  BAtk -> "atk"
  BDef -> "def"
  BSpa -> "spa"
  BSpd -> "spd"
  BSpe -> "spe"
  BAccuracy -> "accuracy"
  BEvasion -> "evasion"

statusText :: StatusId -> T.Text
statusText s = case s of
  Brn -> "brn"
  Par -> "par"
  Psn -> "psn"
  Tox -> "tox"
  Frz -> "frz"
  Slp -> "slp"

parseStat :: T.Text -> Maybe BoostStat
parseStat t = lookup t [(statText s, s) | s <- allStats]

allStats :: [BoostStat]
allStats = [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion]

parseStatus :: T.Text -> Maybe StatusId
parseStatus t = lookup t [(statusText s, s) | s <- [Brn, Par, Psn, Tox, Frz, Slp]]

-- ---------------------------------------------------------------------------
-- Names to indices

speciesIx, moveIx, abilityIx, itemIx, typeIx :: Dex -> T.Text -> Maybe Int
speciesIx dx t = M.lookup t (dnSpeciesBy (dxNames dx))
moveIx dx t = M.lookup t (dnMovesBy (dxNames dx))
abilityIx dx t = M.lookup t (dnAbilitiesBy (dxNames dx))
itemIx dx t = M.lookup t (dnItemsBy (dxNames dx))
typeIx dx t = M.lookup t (dnTypesBy (dxNames dx))

-- | What a bare name (written with no kind prefix) refers to. A name can be several things (a move and the condition it
-- adds, a weather and the move that sets it): the first of condition, field condition, move, ability, item, type.
-- 'Engine.View.Canon' rewrites a message to the reading this gives, so that a parsed message equals the emitted one.
lookupBare :: Dex -> T.Text -> Maybe EffectRef
lookupBare dx t =
  listToMaybe $
    concat
      [ [ECond c | Just i <- [M.lookup t (dnCondsBy n)], Just c <- [condOfIx i]]
      , [EField i | Just i <- [M.lookup t (dnFieldsBy n)]]
      , [EMove i | Just i <- [M.lookup t (dnMovesBy n)]]
      , [EAbility i | Just i <- [M.lookup t (dnAbilitiesBy n)]]
      , [EItem i | Just i <- [M.lookup t (dnItemsBy n)]]
      , [EType i | Just i <- [M.lookup t (dnTypesBy n)]]
      ]
  where
    n = dxNames dx

condOfIx :: Int -> Maybe CondId
condOfIx i
  | i >= fromEnum (minBound :: CondId) && i <= fromEnum (maxBound :: CondId) = Just (toEnum i)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Effects

-- | The text of an effect argument.
effectText :: Dex -> EffectName -> T.Text
effectText dx e = case e of
  Full r -> prefix r <> refName dx r
  Bare r -> refName dx r
  Literal l -> litText dx l
  Poke _ -> "" -- a Pokemon needs the roster: 'Engine.View.Render' writes it
  where
    prefix r = case r of
      EMove _ -> "move: "
      EAbility _ -> "ability: "
      EItem _ -> "item: "
      ESpecies _ -> "pokemon: "
      _ -> ""

-- | The text of a literal.
litText :: Dex -> Lit -> T.Text
litText dx l = case l of
  LRecoil -> "recoil"
  LRecoilCap -> "Recoil"
  LDrain -> "drain"
  LStealEat -> "stealeat"
  LBoost -> "boost"
  LUnboost -> "unboost"
  LHeal -> "heal"
  LAsOne -> "As One"
  LRecharge -> "recharge"
  LNoPp -> "nopp"
  LTypeChange -> "typechange"
  LTypeAdd -> "typeadd"
  LTrapped -> "trapped"
  LTwoTurnMove -> "twoturnmove"
  LPartiallyTrapped -> "partiallytrapped"
  LHealReplacement -> "healreplacement"
  LStat s -> statText s
  LFallen n -> "fallen" <> showT n
  LPerish n -> "perish" <> showT n
  LStockpile n -> "stockpile" <> showT n
  LProtosynthesis s -> "protosynthesis" <> statText s
  LQuarkDrive s -> "quarkdrive" <> statText s
  LTypes ts -> T.intercalate "/" (map (maybe "???" (typeName dx)) ts)
  LNum n -> showT n
  LEmpty -> ""
  LMoveId i -> toId (moveName dx i)

showT :: Int -> T.Text
showT = T.pack . show

-- | The literals that are one fixed word.
fixedLits :: [(T.Text, Lit)]
fixedLits =
  [ ("recoil", LRecoil), ("Recoil", LRecoilCap), ("drain", LDrain), ("stealeat", LStealEat), ("boost", LBoost)
  , ("unboost", LUnboost), ("heal", LHeal), ("As One", LAsOne), ("recharge", LRecharge), ("nopp", LNoPp)
  , ("typechange", LTypeChange), ("typeadd", LTypeAdd), ("trapped", LTrapped), ("twoturnmove", LTwoTurnMove)
  , ("partiallytrapped", LPartiallyTrapped), ("healreplacement", LHealReplacement)
  ]

-- | Whether the text is one of the literal words (not a name of the dex).
isLitText :: Dex -> T.Text -> Bool
isLitText dx t = either (const False) (const True) (parseLit dx t)

-- | A literal from its text, if it is one.
parseLit :: Dex -> T.Text -> Either () Lit
parseLit dx t
  | Just l <- lookup t fixedLits = Right l
  | T.null t = Right LEmpty
  | Just s <- parseStat t = Right (LStat s)
  | Just n <- family "fallen" = Right (LFallen n)
  | Just n <- family "perish" = Right (LPerish n)
  | Just n <- family "stockpile" = Right (LStockpile n)
  | Just s <- T.stripPrefix "protosynthesis" t, Just st <- parseStat s = Right (LProtosynthesis st)
  | Just s <- T.stripPrefix "quarkdrive" t, Just st <- parseStat s = Right (LQuarkDrive st)
  | T.all isDigit t, Right (n, "") <- TR.decimal t = Right (LNum n)
  | "/" `T.isInfixOf` t || t == "???", Just ts <- parseTypeList dx t = Right (LTypes ts)
  | Just i <- M.lookup t moveIds = Right (LMoveId i)
  | otherwise = Left ()
  where
    family p = case T.stripPrefix p t of
      Just d | not (T.null d), T.all isDigit d, Right (n, "") <- TR.decimal d -> Just n
      _ -> Nothing
    moveIds = M.fromList [(toId nm, i) | (i, nm) <- zip [0 ..] (V.toList (dnMoves (dxNames dx)))]

-- | A list of types joined by @/@ (@Fire/Flying@, @???/Fighting@; @???@ is the unknown type, 'Nothing').
parseTypeList :: Dex -> T.Text -> Maybe [Maybe Int]
parseTypeList dx t = traverse one (T.splitOn "/" t)
  where
    one p = if p == "???" then Just Nothing else Just <$> typeIx dx p

-- | An effect argument from its text.
parseEffect :: Dex -> T.Text -> Maybe EffectName
parseEffect dx t
  | Just n <- T.stripPrefix "move: " t, Just i <- moveIx dx n = Just (Full (EMove i))
  | Just n <- T.stripPrefix "ability: " t, Just i <- abilityIx dx n = Just (Full (EAbility i))
  | Just n <- T.stripPrefix "item: " t, Just i <- itemIx dx n = Just (Full (EItem i))
  | Just n <- T.stripPrefix "pokemon: " t, Just i <- speciesIx dx n = Just (Full (ESpecies i))
  | Just r <- lookupBare dx t = Just (Bare r)
  | Right l <- parseLit dx t = Just (Literal l)
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Hidden formes

-- | The base species' name of a species (@baseSpecies@).
baseSpeciesName :: Dex -> Int -> T.Text
baseSpeciesName dx i = maybe "" spBaseSpecies (dxSpecies dx V.!? i)

-- | The species a details string writes (pokemon.ts getUpdatedDetails 557-559): Greninja-Bond and Rockruff-Dusk are written
-- as their base species.
detailsSpecies :: Dex -> Int -> Int
detailsSpecies dx i
  | speciesName dx i `elem` ["Greninja-Bond", "Rockruff-Dusk"] = fromMaybe i (speciesIx dx (baseSpeciesName dx i))
  | otherwise = i

-- | The species a team preview @|poke|@ line writes (data/rulesets.ts 645-653): Zacian and Zamazenta (not Crowned) and
-- every forme of Greninja, Gourgeist, Pumpkaboo, Xerneas, Silvally, Urshifu and Dudunsparce as @Name-*@; it is the
-- species of that name, the base species of the family.
previewSpecies :: Dex -> Int -> Int
previewSpecies dx i0 = fromMaybe i (family >>= speciesIx dx)
  where
    i = detailsSpecies dx i0
    nm = speciesName dx i
    family
      | nm == "Zacian" || nm == "Zamazenta" = Just nm
      | otherwise = listToMaybe [f | f <- families, nm == f || (f <> "-") `T.isPrefixOf` nm]
    families = ["Greninja", "Gourgeist", "Pumpkaboo", "Xerneas", "Silvally", "Urshifu", "Dudunsparce"]

-- | The Endless Battle Clause's berry-cycling messages (sim/battle.ts 1912, 1916): the part after the loser's name, and the whole line when both sides had the means.
berryLoses, berryBoth :: T.Text
berryLoses = "'s team started with the rudimentary means to perform restorative berry-cycling and thus loses."
berryBoth = "Each side's team started with the rudimentary means to perform restorative berry-cycling."
