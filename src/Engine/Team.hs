{-# LANGUAGE OverloadedStrings #-}
-- | Validated team descriptions (Showdown @PokemonSet@) and construction of Pokemon.
--
-- A 'Team' can only be obtained from 'parseTeam', which rejects anything outside slice 0, so the
-- engine never sees an unknown id, an empty team or an unsupported move.
module Engine.Team
  ( Team
  , SetSpec
  , parseTeam
  , teamSets
  , buildSide
  -- slice 10 base
  , spreadStats
  , checkFormeItem
  ) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.List (nub)
import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Chance (MonadChance (..))
import Engine.Dex
import Engine.Format (Format)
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
  }
  deriving (Eq, Show)

-- | A validated team (1 to 6 members) in team-preview order.
newtype Team = Team [SetSpec]
  deriving (Eq, Show)

-- | The members of a team.
teamSets :: Team -> [SetSpec]
teamSets (Team xs) = xs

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
  nature <- str "nature" >>= \t -> lookupIx "nature" (dxNatureIx dx) (toId t)
  level <- case KM.lookup "level" o of
    Nothing -> Right 100
    Just (Number n) | Just l <- toBoundedInteger n, l >= 1, l <= 100 -> Right l
    Just _ -> Left "level must be an integer in 1..100"
  evs <- statTable "evs" 0 252
  ivs <- statTable "ivs" 31 31
  -- an absent or empty ability is "No Ability"
  ability <- case KM.lookup "ability" o of
    Nothing -> effectIx "ability" (dxAbilityIx dx) (dxAbilities dx) "noability"
    Just (String t) -> effectIx "ability" (dxAbilityIx dx) (dxAbilities dx) (if T.null (toId t) then "noability" else toId t)
    Just _ -> Left "ability must be a string"
  item <- case KM.lookup "item" o of
    Nothing -> Right noItem
    Just (String t) | T.null (toId t) -> Right noItem
    Just (String t) -> effectIx "item" (dxItemIx dx) (dxItems dx) (toId t)
    Just _ -> Left "item must be a string"
  gender <- case KM.lookup "gender" o of
    Nothing -> Right Nothing
    Just (String "") -> Right Nothing
    Just (String "M") -> Right (Just GenderM)
    Just (String "F") -> Right (Just GenderF)
    Just (String "N") -> Right (Just GenderNone)
    Just _ -> Left "gender must be M, F, N or empty"
  -- pokemon.ts 473: `this.teraType = this.set.teraType || this.types[0]`; any type name, Stellar included
  teraType <- case KM.lookup "teraType" o of
    Nothing -> Right Nothing
    Just (String "") -> Right Nothing
    Just (String t) -> maybe (Left ("unknown teraType " ++ T.unpack t)) (Right . Just) (V.elemIndex t (dxTypeNames dx))
    Just _ -> Left "teraType must be a string"
  -- slice 10 base: a set the validator would change is not a team member ('checkFormeItem'). NOT APPLIED YET: 264 recorded traces (167 of slice 9a, 97 of
  -- slice 9j) hold teams it refuses (Ogerpon-Wellspring or -Cornerstone without its mask, an Ogerpon holding a mask, Arceus holding a plate), so the lead
  -- decides between re-recording those sets and a narrower rule. A property tests the function itself. To apply it, add `checkFormeItem dx species item` here;
  -- the team generators of test/props/Playout.hs then need consistent species and item pairs.
  pure (SetSpec species moves nature evs ivs level ability item gender teraType)
  where
    str k = case KM.lookup k o of
      Just (String t) -> Right t
      _ -> Left ("missing string field " ++ show k)
    -- evs / ivs: an object over the six stat keys; missing keys take the default (Showdown), others are rejected
    statTable k dflt hi = case KM.lookup k o of
      Nothing -> Right (U.replicate 6 dflt)
      Just (Object e) -> do
        case [K.toText x | x <- KM.keys e, K.toText x `notElem` statKeys] of
          [] -> Right ()
          (bad : _) -> Left (K.toString k ++ " has unknown stat " ++ T.unpack bad)
        U.fromList <$> traverse (\s -> case KM.lookup (K.fromText s) e of
          Nothing -> Right dflt
          Just (Number n) | Just v <- toBoundedInteger n, v >= 0, v <= hi -> Right v
          Just _ -> Left (K.toString k ++ "." ++ T.unpack s ++ " must be an integer in 0.." ++ show (hi :: Int))) statKeys
      Just _ -> Left (K.toString k ++ " must be an object")
parseSet _ _ = Left "set is not an object"

-- | slice 10 base. Team acceptance: the validator forces formes and items, and the parity of several entries depends on the pairing, so a set that
-- the validator (team-validator.ts, @validateSet@) would change is refused:
--
-- * a forme with @requiredItems@ must hold one of them (1663-1666: Arceus holding its plate, a Genesect holding its drive, Ogerpon's masks, Dialga-Origin's
--   crystal; the validator rejects the others, "needs to hold ...");
-- * a set of a base species holding an item whose @forcedForme@ is a forme of it is changed to that forme (1709-1710, @item.forcedForme && species.name ===
--   dex.species.get(item.forcedForme).baseSpecies@), so is refused: Arceus holding a plate, Dialga holding the Adamant Crystal. A forme holding the
--   item that is not the base is the first case's, and an item with no @forcedForme@ (the Rusted Sword: Zacian's change is in battle) never refuses.
--
-- The battle-only formes of the validator's @species.battleOnly@ branch (1630-1662) are not team members ('Engine.Dex.speciesOf').
checkFormeItem :: Dex -> Int -> Int -> Either String ()
checkFormeItem dx species item = do
  let sp = speciesData dx species
      held = if item == noItem then "" else maybe "" cnId (dxItems dx V.!? item)
  if null (spRequiredItems sp) || held `elem` spRequiredItems sp
    then Right ()
    else Left (T.unpack (spId sp) ++ " needs to hold " ++ T.unpack (T.intercalate " or " (spRequiredItems sp)))
  case dxItems dx V.!? item of
    Just c | not (T.null (cnForcedForme c))
           , Just fi <- M.lookup (cnForcedForme c) (dxSpeciesIx dx)
           , T.filter isAlphaNum (T.toLower (spBaseSpecies (speciesData dx fi))) == spId sp ->
      Left (T.unpack (spId sp) ++ " holding " ++ T.unpack (cnId c) ++ " would become " ++ T.unpack (cnForcedForme c))
    _ -> Right ()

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
buildSide :: MonadChance m => Format -> Dex -> Team -> m Side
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
    , sSetSpreads = SV.fromList [SetSpread (ssLevel t) (ssNature t) (ssEvs t) (ssIvs t) | t <- team]
    , sFaintedThisTurn = -1
    , sFaintedLastTurn = -1
    -- slice 9e
    , sSlotConds = SV.empty
    }

{-# INLINABLE buildMon #-}
buildMon :: MonadChance m => Format -> Dex -> SetSpec -> m Mon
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
      (hpS, stats) = spreadStats fmt dx (SetSpread level (ssNature s) (ssEvs s) (ssIvs s)) sp
      -- pokemon.ts setSpecies: `if (this.species.maxHP) stats.hp = this.species.maxHP`
      maxHp = if spMaxHp sp /= 0 then spMaxHp sp else hpS
      slot m =
        let md = moveData dx m
            pp = if mvNoPPBoosts md || mvId md == "trumpcard" then mvPP md else mvPP md * 8 `quot` 5
         in MoveSlot m pp pp False False
  pure Mon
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
    , monStellarBoosted = 0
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
    , monAddedType = -1
    , monTurn = freshTurn
    }
