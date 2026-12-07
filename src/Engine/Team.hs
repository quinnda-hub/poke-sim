{-# LANGUAGE OverloadedStrings #-}
-- | Validated team descriptions (Showdown @PokemonSet@) and construction of Pokemon.
--
-- A 'Team' can only be obtained from 'parseTeam', which rejects anything outside slice 0, so the
-- engine never sees an unknown id, an empty team or an unsupported move.
module Engine.Team
  ( Team
  , SetSpec (ssName, ssShiny, ssSpecies, ssMoves, ssNature, ssEvs, ssIvs, ssLevel, ssAbility, ssItem, ssGender, ssTeraType)
  , parseTeam
  , teamSets
  , mapSets
  , buildSide
  -- slice 10 base
  , spreadStats
  ) where

import Data.Aeson (Value (..))
import Data.Bits (bit)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Chance (MonadChance (..))
import Engine.Log (MonadEngine)
import Engine.Dex
import Engine.Format (Format)
import Engine.Heard (refreshMonHeard)
import Engine.State
import Engine.Stats (hpStat, otherStat)

-- | One validated team member (ids index the 'Dex').
data SetSpec = SetSpec
  { ssSpecies :: !Int
  , ssMoves :: [Int]
  , ssNature :: !Int
  , ssEvs :: !(U.Vector Int)
  -- ^ hp, atk, def, spa, spd, spe.
  , ssIvs :: !(U.Vector Int)
  -- ^ hp, atk, def, spa, spd, spe.
  , ssLevel :: !Int
  , ssAbility :: !Int
  -- ^ An index into the ability table ('Engine.Dex.dxAbilities').
  , ssItem :: !Int
  -- ^ An index into the item table, or 'noItem'.
  , ssGender :: !(Maybe Gender)
  -- ^ 'Nothing' lets the engine draw it, as Showdown does.
  , ssTeraType :: !(Maybe Int)
  -- ^ The set's @teraType@, a type id; 'Nothing' takes the species' first type (pokemon.ts 473).
  , ssName :: !T.Text
  -- ^ The Pokemon's name as the protocol writes it (@pokemon.name@, pokemon.ts 343-355): the set's @name@ cut to 20 UTF-16 code units, or the base
  -- species' name when the set has none or it equals the set's @species@. Not battle state: the view's 'Engine.View.Roster' holds it.
  , ssShiny :: !Bool
  -- ^ The set's @shiny@ flag (shown in the details string of the protocol).
  }
  deriving (Eq, Show)

-- | A validated team (1 to 6 members) in team-preview order.
newtype Team = Team [SetSpec]
  deriving (Eq, Show)

-- | The members of a team.
teamSets :: Team -> [SetSpec]
teamSets (Team xs) = xs

-- | The team with each member replaced by the function of its index and the member (the world builder fixes the genders a set leaves open).
mapSets :: (Int -> SetSpec -> SetSpec) -> Team -> Team
mapSets f (Team xs) = Team (zipWith f [0 ..] xs)

-- | Parse and validate a Showdown @PokemonSet@ JSON array.
parseTeam :: Dex -> Value -> Either String Team
parseTeam dx (Array xs)
  | n < 1 = Left "team is empty"
  | n > 6 = Left ("team has " ++ show n ++ " Pokemon (at most 6)")
  | otherwise = Team <$> traverse (\(i, v) -> either (Left . ctx i) Right (parseSet dx v)) (zip [1 :: Int ..] (V.toList xs))
  where
    n = V.length xs
    ctx i e = "Pokemon " ++ show i ++ ": " ++ e
parseTeam _ _ = Left "team is not an array"

statKeys :: [T.Text]
statKeys = ["hp", "atk", "def", "spa", "spd", "spe"]

parseSet :: Dex -> Value -> Either String SetSpec
parseSet dx (Object o) = do
  speciesName <- str "species"
  species <- lookupIx "species" (dxSpeciesIx dx) (toId speciesName)
  if spSupported (speciesData dx species) then Right () else Left ("unsupported species " ++ T.unpack speciesName)
  moveNames <- case KM.lookup "moves" o of
    Just (Array ms) -> traverse (\m -> case m of String t -> Right t; _ -> Left "move is not a string") (V.toList ms)
    _ -> Left "missing moves"
  moves <- traverse (\t -> lookupIx "move" (dxMoveIx dx) (toId t)) moveNames
  let nm = length moves
  if nm < 1 || nm > 4 then Left ("has " ++ show nm ++ " moves (need 1 to 4)") else Right ()
  if length (nub moves) /= nm then Left "duplicate moves" else Right ()
  mapM_ (\(t, m) -> if mvSupported (moveData dx m) then Right () else Left ("unsupported move " ++ T.unpack t))
        (zip moveNames moves)
  -- the set's nature is optional: Random Battle sets carry none, and 'Pokemon.getNature' (pokemon.ts 1987-1989) is @natures.get(this.set.nature)@, which for
  -- an undefined or empty name is the empty nature with no plus and no minus stat ('statModify' battle.ts 2377-2386 and the confusion berries,
  -- items.ts 178 and 2076, compare against them and match nothing). Hardy, like the other four neutral natures, has neither: same stats, same berries.
  nature <- case KM.lookup "nature" o of
    Nothing -> lookupIx "nature" (dxNatureIx dx) "hardy"
    Just Null -> lookupIx "nature" (dxNatureIx dx) "hardy"
    Just (String t) | T.null (toId t) -> lookupIx "nature" (dxNatureIx dx) "hardy"
    Just (String t) -> lookupIx "nature" (dxNatureIx dx) (toId t)
    Just _ -> Left "nature must be a string"
  -- pokemon.ts 358: `set.level = clampIntRange(set.adjustLevel || set.level || 100, 1, 9999)`: an absent or zero level is 100 (levels above 100 stay rejected)
  level <- case KM.lookup "level" o of
    Nothing -> Right 100
    Just Null -> Right 100
    Just (Number n) | (toBoundedInteger n :: Maybe Int) == Just 0 -> Right 100
    Just (Number n) | Just l <- toBoundedInteger n, l >= 1, l <= 100 -> Right l
    Just _ -> Left "level must be an integer in 1..100"
  -- pokemon.ts 405-421: a missing stat takes 0 (EVs) or 31 (IVs) and a given one is clamped into 0..255 (EVs) and 0..31 (IVs)
  evs <- statTable "evs" 0 255
  ivs <- statTable "ivs" 31 31
  -- an absent or empty ability is "No Ability"
  ability <- case KM.lookup "ability" o of
    Nothing -> effectIx "ability" (dxAbilityIx dx) (dxAbilities dx) "noability"
    Just Null -> effectIx "ability" (dxAbilityIx dx) (dxAbilities dx) "noability"
    Just (String t) -> effectIx "ability" (dxAbilityIx dx) (dxAbilities dx) (if T.null (toId t) then "noability" else toId t)
    Just _ -> Left "ability must be a string"
  item <- case KM.lookup "item" o of
    Nothing -> Right noItem
    Just Null -> Right noItem
    Just (String t) | T.null (toId t) -> Right noItem
    Just (String t) -> effectIx "item" (dxItemIx dx) (dxItems dx) (toId t)
    Just _ -> Left "item must be a string"
  gender <- case KM.lookup "gender" o of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just (String "") -> Right Nothing
    Just (String "M") -> Right (Just GenderM)
    Just (String "F") -> Right (Just GenderF)
    Just (String "N") -> Right (Just GenderNone)
    Just _ -> Left "gender must be M, F, N or empty"
  -- pokemon.ts 473: `this.teraType = this.set.teraType || this.types[0]`; any type name, Stellar included
  teraType <- case KM.lookup "teraType" o of
    Nothing -> Right Nothing
    Just Null -> Right Nothing
    Just (String "") -> Right Nothing
    Just (String t) -> maybe (Left ("unknown teraType " ++ T.unpack t)) (Right . Just) (V.elemIndex t (dxTypeNames dx))
    Just _ -> Left "teraType must be a string"
  -- pokemon.ts 343-355: `if (set.name === set.species || !set.name) set.name = this.baseSpecies.baseSpecies`, then `this.name = set.name.substr(0, 20)`
  -- (UTF-16 code units; a cut through a surrogate pair leaves a lone surrogate, which the UTF-8 log writes as U+FFFD)
  name <- case KM.lookup "name" o of
    Just (String t) | not (T.null t), t /= speciesName -> Right (utf16Prefix 20 t)
    _ -> Right (spBaseSpecies (speciesData dx species))
  -- acceptance is unchanged: a name or shiny flag of another JSON type reads as absent
  let shiny = case KM.lookup "shiny" o of
        Just (Bool b) -> b
        _ -> False
  pure (SetSpec species moves nature evs ivs level ability item gender teraType name shiny)
  where
    str k = case KM.lookup k o of
      Just (String t) -> Right t
      _ -> Left ("missing string field " ++ show k)
    -- evs / ivs: an object over the six stat keys; missing keys take the default (Showdown), others are rejected
    statTable k dflt hi = case KM.lookup k o of
      Nothing -> Right (U.replicate 6 dflt)
      Just Null -> Right (U.replicate 6 dflt)
      Just (Object e) -> do
        case [K.toText x | x <- KM.keys e, K.toText x `notElem` statKeys] of
          [] -> Right ()
          (bad : _) -> Left (K.toString k ++ " has unknown stat " ++ T.unpack bad)
        U.fromList <$> traverse (\s -> case KM.lookup (K.fromText s) e of
          Nothing -> Right dflt
          Just Null -> Right dflt
          Just (Number n) | Just v <- toBoundedInteger n -> Right (max 0 (min hi v))
          Just _ -> Left (K.toString k ++ "." ++ T.unpack s ++ " must be an integer")) statKeys
      Just _ -> Left (K.toString k ++ " must be an object")
parseSet _ _ = Left "set is not an object"

-- | JavaScript's @substr(0, n)@ of a string: its first @n@ UTF-16 code units. A character outside the BMP counts two; one that would be cut
-- in half becomes U+FFFD (the lone surrogate JavaScript keeps, as UTF-8 writes it).
utf16Prefix :: Int -> T.Text -> T.Text
utf16Prefix n = T.pack . go n . T.unpack
  where
    go left (c : cs)
      | left <= 0 = []
      | units c <= left = c : go (left - units c) cs
      | otherwise = ['\xFFFD']
    go _ [] = []
    units c = if fromEnum c > 0xFFFF then 2 else 1 :: Int

-- | @battle.spreadModify(species.baseStats, set)@ (battle.ts 2362-2395) for a species and a set's spread: the HP stat and the other five, as
-- @statModify@ computes them. 'Engine.Team.buildMon' (the constructor's @setSpecies@) and @Engine.Dispatch.setSpecies@ both use it.
spreadStats :: Format -> Dex -> SetSpread -> SpeciesData -> (Int, Stats)
spreadStats fmt dx sp s0 = (hpStat fmt (base 0) (iv 0) (ev 0) level, Stats (other' 1) (other' 2) (other' 3) (other' 4) (other' 5))
  where
    level = spLevel sp
    base i = spBase s0 U.! i
    iv i = spIvs sp U.! i
    ev i = spEvs sp U.! i
    nat = dxNatures dx V.! spNature sp
    other' i = otherStat fmt (base i) (iv i) (ev i) level
                 (if natPlus nat == i - 1 then 1 else if natMinus nat == i - 1 then -1 else 0)

-- | An ability or item by id; it must be supported ('Engine.Dex.cnSupported').
effectIx :: String -> M.Map T.Text Int -> V.Vector Condition -> T.Text -> Either String Int
effectIx what ix table k = do
  i <- lookupIx what ix k
  case table V.!? i of
    Just c | cnSupported c -> Right i
    Just c -> Left ("unsupported " ++ what ++ " " ++ T.unpack k ++ ": " ++ maybe "" T.unpack (cnReject c))
    Nothing -> Left ("unknown " ++ what ++ " " ++ T.unpack k)

lookupIx :: String -> M.Map T.Text Int -> T.Text -> Either String Int
lookupIx what m k = maybe (Left ("unknown " ++ what ++ " " ++ T.unpack k)) Right (M.lookup k m)

-- | Construct one side's Pokemon (Showdown @new Side@ / @new Pokemon@), drawing genders where unset.
-- The side starts with every Pokemon in original order and nobody active.
{-# INLINABLE buildSide #-}
buildSide :: MonadEngine m => Format -> Dex -> Team -> m Side
buildSide fmt dx (Team team) = do
  mons <- traverse (buildMon fmt dx) team
  pure Side
    { sMons = SV.fromList mons
    , sSlots = U.fromList [0 .. length mons - 1]
    , sLeft = length mons
    , sHasActive = False
    , sConds = SV.empty
    , sTeraUsed = False
    -- slice 8b
    , sTotalFainted = 0
    -- slice 9 base
    , sSetItems = U.fromList (map ssItem team)
    -- slice 10 base
    , sSetSpreads = SV.fromList [SetSpread (ssLevel t) (ssNature t) (ssEvs t) (ssIvs t) (ssSpecies t) (U.fromList (ssMoves t)) | t <- team]
    , sFaintedThisTurn = -1
    , sFaintedLastTurn = -1
    -- slice 9e
    , sSlotConds = SV.empty
    -- speed pass 2: no conditions yet
    , sCondsHeard = EvMask 0 0
    , sSlotHeard = EvMask 0 0
    , sReach = EvMask 0 0 -- nobody active, no conditions: 'sideUnion' of this side
    }

{-# INLINABLE buildMon #-}
buildMon :: MonadEngine m => Format -> Dex -> SetSpec -> m Mon
buildMon fmt dx s = do
  let sp = speciesData dx (ssSpecies s)
  gender <- case ssGender s of
    Just g -> pure g
    Nothing -> case spGender sp of
      FixedMale -> pure GenderM
      FixedFemale -> pure GenderF
      FixedGenderless -> pure GenderNone
      GenderFree -> (\r -> if r == 0 then GenderM else GenderF) <$> roll 0 2
  let level = ssLevel s
      (hpS, stats) = spreadStats fmt dx (SetSpread level (ssNature s) (ssEvs s) (ssIvs s) (ssSpecies s) (U.fromList (ssMoves s))) sp
      -- pokemon.ts setSpecies: `if (this.species.maxHP) stats.hp = this.species.maxHP`
      maxHp = if spMaxHp sp /= 0 then spMaxHp sp else hpS
      slot m =
        let md = moveData dx m
            pp = if mvNoPPBoosts md || mvId md == "trumpcard" then mvPP md else mvPP md * 8 `quot` 5
         in MoveSlot m pp pp False False
  pure $ refreshMonHeard dx Mon
    { monSpecies = ssSpecies s
    , monLevel = level
    , monGender = gender
    , monMaxHp = maxHp
    , monHp = maxHp
    , monStats = stats
    , monBoosts = noBoosts
    , monType1 = spType1 sp
    , monType2 = spType2 sp
    , monTeraType = fromMaybe (spType1 sp) (ssTeraType s)
    , monTerastallized = False
    , monTypeBits = 0
    , monMoves = SV.fromList (map slot (ssMoves s))
    , monSpeed = stSpe stats
    , monFainted = False
    , monFaintQueued = False
    , monActive = False
    , monSwitchFlag = NoSwitch
    , monForceSwitchFlag = False
    , monStatus = StatusNone
    , monAbility = ssAbility s
    , monBaseAbility = ssAbility s
    , monSetAbility = ssAbility s
    , monAbilityState = noEffectState
    , monItem = ssItem s
    , monItemState = noEffectState
    , monStatusState = noEffectState
    , monVolatiles = SV.empty
    , monLastMove = -1
    , monActiveTurns = 0
    -- slice 8a
    , monShieldBoost = False
    -- slice 9 base: pokemon.ts 479-496 (the constructor), then `this.clearVolatile()` (525) sets `newlySwitched`, `moveThisTurnResult` and
    -- `moveLastTurnResult` (1565-1573); `trapped` and `usedItemThisTurn` start false, `staleness` fields undefined
    , monTrapped = False
    -- slice 10 base: pokemon.ts 469, 485, 1428 (setSpecies at construction: baseSpecies is the species, baseStoredStats its stats)
    , monBaseSpecies = ssSpecies s
    , monBaseStoredStats = stats
    , monLastMoveUsed = -1
    , monLastMoveUsedType = noType
    , monAddedType = -1
    -- slice 10i: pokemon.ts 279-284, 499-503, 1478
    , monBondTriggered = False
    , monSyrupTriggered = False
    , monSwordBoost = False
    , monFormeFlags = if ssShiny s then bit 2 else 0
    , monHeard = EvMask 0 0 -- speed pass 2: refreshed from the ability and item by 'refreshMonHeard'
    , monTurn = freshTurn
    }
