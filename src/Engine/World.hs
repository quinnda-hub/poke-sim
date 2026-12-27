{-# LANGUAGE OverloadedStrings #-}
-- | A battle built from the view of one side (docs/ffi.md, "A battle from a view").
--
-- A client that holds one side's view of a battle at a move decision point describes it: both sides' sets (its own real ones; for the other side any sets it
-- supplies, such as guesses) and the public state of the battle as a Showdown client sees it. 'parseView' reads the description (JSON, version 1) and
-- refuses what it cannot take; 'buildBattle' makes the 'Battle' at the move request of that turn. Both are pure and make no random draw: the monad of the build
-- ('Build') fails on any draw, and every gender a set leaves open is fixed first. A switch request is built too: the replacement of a fainted Pokemon, and with
-- the optional keys @switch_flag@, @switch_move@, @move_pending@ and @residual_pending@ the request in the middle of a turn (a pivot's, an Eject Button's, ...):
-- the flags go on the active Pokemon, and the queue holds a never-run stand-in move action for each side whose move is pending, then the residual.
-- Limit: 'bLastSuccessfulMoveThisTurn' is always -1 in a built battle, as the move a flagged Pokemon just used is not described (see the field's comment at the build).
--
-- The built battle answers the read-only queries ('Engine.DamageQuery.damageBatch' above all) as the original would wherever the description carries what the answer depends on.
-- It can also be played forward (the FFI's seeded call), with the gaps that the docs list ("Playing a view forward" in docs/ffi.md): nothing in it records how the state came about
-- (the log, the queue's history, Showdown's counters of the turn) beyond what 'buildMon' derives from the description's keys ('steppableRefusal' says which descriptions are refused:
-- a request with a move still pending, whose move is not in the description). The FFI's read-only call does not step it.
--
-- == What is derived, and what is taken from the description
--
-- Taken: the turn, the field (weather, terrain, pseudo-weathers), each side's conditions and slot conditions, and for each Pokemon its HP, status, forme, item,
-- ability, Terastallization, and for the active one its boosts and volatiles. Derived and never taken: the stats and maximum HP (from the set and the forme), 'sLeft',
-- 'sSetItems', 'sSetSpreads', 'monSetAbility', the cached speeds and 'bSpeedOrder', the effect orders (the order the description lists the states in) and
-- 'bEffectOrder', and every cache of "Engine.Heard" ('refreshHeard'). Whatever the description leaves out takes the defaults of 'defaults' in the docs.
module Engine.World
  ( View
  , parseView
  , buildBattle
  , viewTurn
  , viewTeams
  , steppableRefusal
  , StateKind (..)
  , namedSlotKeys
  , startedItem
  , startedAbility
  ) where

import Control.Monad (forM, forM_, unless, when, zipWithM)
import qualified Data.Aeson as A
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.Bits (setBit)
import Data.Char (isAlphaNum, toLower)
import Data.List (sortBy)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (comparing)
import Data.Scientific (toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Chance (MonadChance (..))
import Engine.Damage (hasItemNamed, ignoringAbility)
import Engine.Dex
import Engine.Dispatch (bestStatIx, canSwitch, getActionSpeed, singleMoveEvent)
import Engine.Event (CondId (..), condName, speedScale, EventId (..))
import Engine.Format (Format, gen9ou)
import Engine.Heard (refreshHeard)
import Engine.Log (MonadLog (..))
import qualified Engine.Monad as EM
import Engine.State
import Engine.Team (SetSpec (..), Team, buildSide, mapSets, parseTeam, spreadStats, teamSets)
import Engine.Turn (moveTypeInUse)

-- ---------------------------------------------------------------------------
-- The monad of the build: no draws

-- | A chance monad that has no draws: a range of one outcome is that outcome, any other draw fails the build.
newtype Build a = Build {runBuild :: Either T.Text a}

instance Functor Build where
  fmap f (Build x) = Build (fmap f x)

instance Applicative Build where
  pure = Build . Right
  Build f <*> Build x = Build (f <*> x)

instance Monad Build where
  Build x >>= k = Build (x >>= runBuild . k)

instance MonadChance Build where
  roll lo hi
    | hi - lo == 1 = pure lo
    | otherwise = Build (Left ("a random draw of range [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> ")"))

instance MonadLog Build where
  emit _ = pure ()
  emitMsgs _ = pure ()

-- ---------------------------------------------------------------------------
-- The description

-- | The slots of an effect's state that a description gave: the duration and the two effect-specific integers ('esA', 'esB'). A key left out takes the default.
data Slots = Slots
  { slDuration :: !(Maybe Int)
  , slA :: !(Maybe Int)
  , slB :: !(Maybe Int)
  , slNamed :: ![(T.Text, Int)] -- ^ the named keys that were given, with their values (the ones that stand for 'slA' and 'slB' are in those too)
  }
  deriving (Eq, Show)

noSlots :: Slots
noSlots = Slots Nothing Nothing Nothing []

-- | A condition (a volatile, a side condition, a slot condition or a pseudo-weather) with its state.
data WEffect = WEffect !Int !Slots
  deriving (Eq, Show)

-- | A Pokemon's HP as given: exact, or a fraction of the maximum.
data WHp = WHpExact !Int | WHpFraction !Int !Int
  deriving (Eq, Show)

-- | A move slot as given.
data WMove = WMove
  { wvMove :: !(Maybe Int)
  , wvPP :: !(Maybe Int)
  , wvMaxPP :: !(Maybe Int)
  , wvDisabled :: !Bool
  }
  deriving (Eq, Show)

-- | An entry of @pokemon.attackedBy@ as given: the foe's team index, the move, the damage when a number (Counter and Mirror Coat read it), whether it was this turn.
data WAttacker = WAttacker
  { waSource :: !Int
  , waMove :: !Int
  , waDamage :: !(Maybe Int)
  , waThisTurn :: !Bool
  }
  deriving (Eq, Show)

-- | One Pokemon of a description: every field optional.
data WMon = WMon
  { wmSpecies :: !(Maybe Int)
  , wmBaseSpecies :: !(Maybe Int)
  , wmHp :: !(Maybe WHp)
  , wmStatus :: !(Maybe MonStatus)
  , wmStatusState :: !Slots
  , wmTera :: !(Maybe Int)
  , wmItem :: !(Maybe Int)
  , wmItemState :: !Slots
  , wmAbility :: !(Maybe Int)
  , wmBaseAbility :: !(Maybe Int)
  , wmAbilityState :: !Slots
  , wmBoosts :: !Boosts
  , wmVolatiles :: ![WEffect]
  , wmMoves :: !(Maybe [WMove])
  , wmTypes :: !(Maybe (Int, Int))
  , wmAddedType :: !(Maybe Int)
  , wmStats :: !(Maybe [(Int, Int)])
  , wmGender :: !(Maybe Gender)
  , wmActiveTurns :: !(Maybe Int)
  , wmTrapped :: !Bool
  , wmLastMove :: !(Maybe Int)
  , wmStellar :: ![Int]
  , wmLastTurnResult :: !MoveResult
  , wmTriggered :: ![T.Text]
  , wmThisTurnResult :: !MoveResult
  , wmAttackedBy :: ![WAttacker]
  , wmTimesAttacked :: !Int
  , wmStatsLowered :: !Bool
  }
  deriving (Eq, Show)

-- | The switch flag a description gave a side's active Pokemon: what set it, as Showdown's @pokemon.switchFlag@ tells it (@true@ for an item's or an ability's, a move's id for a
-- move's, @revivalblessing@ for Revival Blessing's).
data WFlag
  = WFlagForced
  | WFlagMove !Int -- ^ the dex index of the move that set the flag
  | WFlagRevive
  deriving (Eq, Show)

data WSide = WSide
  { wsTeam :: !Team
  , wsActive :: !Int
  , wsSlots :: !(Maybe [Int])
  , wsConds :: ![WEffect]
  , wsSlotConds :: ![WEffect]
  , wsTeraUsed :: !(Maybe Bool)
  , wsTotalFainted :: !(Maybe Int)
  , wsFaintedLastTurn :: !(Maybe Int)
  , wsMons :: ![WMon]
  , wsFlag :: !(Maybe WFlag) -- ^ @switch_flag@ (with @switch_move@): the active Pokemon's switch flag at a mid-turn switch request
  , wsMovePending :: !Bool -- ^ @move_pending@: this side's move action of the turn is still to run
  }
  deriving (Eq, Show)

-- | A description of a battle at a move decision point, as 'parseView' reads it.
data View = View
  { vTurn :: !Int
  , vSwitch :: !Bool
  , vLastMove :: !(Maybe Int)
  , vWeather :: !(Maybe WEffect)
  , vTerrain :: !(Maybe WEffect)
  , vPseudo :: ![WEffect]
  , vResidualPending :: !Bool -- ^ @residual_pending@: the turn's residual action is still to run
  , vSides :: !(WSide, WSide)
  }
  deriving (Eq, Show)

-- | The turn of the description.
viewTurn :: View -> Int
viewTurn = vTurn

-- | The two teams of the description, in team order (the sets the client gave for each side).
viewTeams :: View -> (Team, Team)
viewTeams v = (wsTeam (fst (vSides v)), wsTeam (snd (vSides v)))

-- | Why a description cannot be played forward ('Nothing' when it can): the side whose move of the turn is still to run (@move_pending@) has queued a move that the description does not name,
-- and playing the turn on needs it (the built queue holds a stand-in that never runs). Nothing is invented for it: the description is refused for stepping, and still builds the read-only
-- battle that the damage queries read. (A request in the middle of a turn that has only @residual_pending@ is played forward: the queue holds the residual, which is all of it.)
steppableRefusal :: View -> Maybe T.Text
steppableRefusal v = case [p | (p, w) <- [(1 :: Int, fst (vSides v)), (2, snd (vSides v))], wsMovePending w] of
  [] -> Nothing
  ps -> Just ("cannot step a mid-turn switch view with move_pending (side " <> T.intercalate ", " (map (T.pack . show) ps) <> "): the move it has queued is unknown")

-- ---------------------------------------------------------------------------
-- Reading JSON

type P a = Either T.Text a

failP :: T.Text -> P a
failP = Left

inCtx :: T.Text -> P a -> P a
inCtx c = either (\e -> Left (c <> ": " <> e)) Right

objectOf :: Value -> P A.Object
objectOf (Object o) = Right o
objectOf _ = failP "must be an object"

-- | The keys an object may have; any other is refused (a misspelt key would silently take its default).
allowKeys :: [T.Text] -> A.Object -> P ()
allowKeys ks o = case [K.toText k | k <- KM.keys o, K.toText k `notElem` ks] of
  [] -> Right ()
  (bad : _) -> failP ("unknown key " <> bad)

-- | A key's value, null as absent.
field :: A.Object -> T.Text -> Maybe Value
field o k = case KM.lookup (K.fromText k) o of
  Just Null -> Nothing
  v -> v

intOf :: Value -> P Int
intOf (Number n) | Just i <- toBoundedInteger n = Right i
intOf _ = failP "must be an integer"

textOf :: Value -> P T.Text
textOf (String t) = Right t
textOf _ = failP "must be a string"

boolOf :: Value -> P Bool
boolOf (Bool b) = Right b
boolOf _ = failP "must be true or false"

listOf :: Value -> P [Value]
listOf (Array xs) = Right (V.toList xs)
listOf _ = failP "must be an array"

optional :: A.Object -> T.Text -> (Value -> P a) -> P (Maybe a)
optional o k f = case field o k of
  Nothing -> Right Nothing
  Just v -> Just <$> inCtx k (f v)

-- | The id of a name: lower case letters and digits only (Showdown's @toID@).
idOf :: T.Text -> T.Text
idOf = T.map toLower . T.filter isAlphaNum

lookupId :: T.Text -> M.Map T.Text Int -> T.Text -> P Int
lookupId what ix name = maybe (failP ("unknown " <> what <> " " <> quoted name)) Right (M.lookup (idOf name) ix)

quoted :: T.Text -> T.Text
quoted t = "\"" <> t <> "\""

-- | A species by name (any species the dex has, a battle-only forme included).
speciesIdx :: Dex -> T.Text -> P Int
speciesIdx dx = lookupId "species" (dxSpeciesIx dx)

moveIdx :: Dex -> T.Text -> P Int
moveIdx dx name = do
  i <- lookupId "move" (dxMoveIx dx) name
  if mvSupported (moveData dx i) then Right i else failP ("unsupported move " <> name)

-- | An ability or item by name; the empty name is none ('noItem' for an item; the ability table's own @noability@ for an ability).
abilityIdx :: Dex -> T.Text -> P Int
abilityIdx dx name = effectIdx "ability" (dxAbilityIx dx) (dxAbilities dx) (if T.null (idOf name) then "noability" else name)

itemIdx :: Dex -> T.Text -> P Int
itemIdx dx name
  | T.null (idOf name) = Right noItem
  | otherwise = effectIdx "item" (dxItemIx dx) (dxItems dx) name

effectIdx :: T.Text -> M.Map T.Text Int -> V.Vector Condition -> T.Text -> P Int
effectIdx what ix table name = do
  i <- lookupId what ix name
  case table V.!? i of
    Just c | cnSupported c -> Right i
    _ -> failP ("unsupported " <> what <> " " <> name)

typeIdx :: Dex -> T.Text -> P Int
typeIdx dx name = case V.findIndex ((== idOf name) . idOf) (dxTypeNames dx) of
  Just i -> Right i
  Nothing
    | name == "???" -> Right (-2) -- the type @???@ that Roost leaves a pure Flying type with ('Engine.Damage.unknownType')
    | otherwise -> failP ("unknown type " <> quoted name)

-- | A type a Pokemon can have as its Tera type or have boosted by Stellar: not @???@.
realTypeIdx :: Dex -> T.Text -> P Int
realTypeIdx dx name = do
  i <- typeIdx dx name
  if i < 0 then failP ("the type " <> quoted name <> " is not one a Pokemon can Terastallize to") else Right i

-- ---------------------------------------------------------------------------
-- Effect states

-- | The slot a named key stands for in an effect's state, and what kind of value it holds.
data KeyKind = KInt | KBool | KMoveKey | KStat
  deriving (Eq)

-- | Where a named key lands: in 'esA', in 'esB', or in neither (a key that several slots are computed from: Wish's and a future move's).
data Slot = SlotA | SlotB | SlotNone
  deriving (Eq)

-- | The Showdown names of the keys of an effect's state that the engine keeps in 'esA' and 'esB', by the effect's id ('namedKeys'). The other states take the raw keys @a@ and @b@ only.
namedKeys :: T.Text -> [(T.Text, Slot, KeyKind)]
namedKeys i = case i of
  "stall" -> [("counter", SlotA, KInt)]
  "substitute" -> [("hp", SlotA, KInt)]
  "encore" -> [("move", SlotA, KMoveKey)]
  "choicelock" -> [("move", SlotA, KMoveKey)]
  "disable" -> [("move", SlotA, KMoveKey)]
  "twoturnmove" -> [("move", SlotA, KMoveKey)]
  "confusion" -> [("time", SlotA, KInt)]
  "stockpile" -> [("layers", SlotA, KInt)]
  "lockedmove" -> [("true_duration", SlotA, KInt), ("move", SlotB, KMoveKey)]
  "allyswitch" -> [("counter", SlotA, KInt)]
  "tox" -> [("stage", SlotA, KInt)]
  "slp" -> [("time", SlotA, KInt), ("start_time", SlotB, KInt)]
  "rollout" -> [("hit_count", SlotA, KInt), ("contact_hit_count", SlotB, KInt)]
  "protosynthesis" -> [("stat", SlotA, KStat), ("from_booster", SlotB, KBool)]
  "quarkdrive" -> [("stat", SlotA, KStat), ("from_booster", SlotB, KBool)]
  "metronome" -> [("count", SlotA, KInt), ("move", SlotB, KMoveKey)]
  "furycutter" -> [("multiplier", SlotA, KInt)]
  _ -> []

-- | The named keys of an ability's state, by the ability's id: what the engine keeps in 'esA' (the count of fallen allies, Protean's and Libero's flag that the Pokemon has changed type since it
-- came in, Slow Start's counter, Gluttony's flag).
abilityKeys :: T.Text -> [(T.Text, Slot, KeyKind)]
abilityKeys i = case i of
  "supremeoverlord" -> [("fallen", SlotA, KInt)]
  "protean" -> [("used", SlotA, KBool)]
  "libero" -> [("used", SlotA, KBool)]
  "slowstart" -> [("counter", SlotA, KInt)]
  "gluttony" -> [("gluttony", SlotA, KBool)]
  _ -> []

-- | Every named key of an ability's state (the entry of a Pokemon is read before its ability is known; the build checks the key belongs to the ability).
allAbilityKeys :: [(T.Text, Slot, KeyKind)]
allAbilityKeys = [("fallen", SlotA, KInt), ("used", SlotA, KBool), ("counter", SlotA, KInt), ("gluttony", SlotA, KBool)]

-- | The named keys of an item's state, by the item's id: Booster Energy's flag that its start has run.
itemKeys :: T.Text -> [(T.Text, Slot, KeyKind)]
itemKeys i = case i of
  "boosterenergy" -> [("started", SlotA, KBool)]
  _ -> []

-- | Every named key of an item's state (the entry of a Pokemon is read before its item is known; the build checks the key belongs to the item).
allItemKeys :: [(T.Text, Slot, KeyKind)]
allItemKeys = [("started", SlotA, KBool)]

-- | The named keys of a side condition, a slot condition or a pseudo-weather, by its id: the layers of the hazards that have layers, Echoed Voice's multiplier, and the keys that
-- Wish's and a future move's two slots are made of.
condKeys :: T.Text -> [(T.Text, Slot, KeyKind)]
condKeys i = case i of
  "spikes" -> [("layers", SlotA, KInt)]
  "toxicspikes" -> [("layers", SlotA, KInt)]
  "echoedvoice" -> [("multiplier", SlotB, KInt)]
  "wish" -> [("amount", SlotNone, KInt), ("source", SlotNone, KInt), ("used_turn", SlotNone, KInt)]
  "futuremove" -> [("used_turn", SlotNone, KInt), ("source", SlotNone, KInt), ("move", SlotNone, KMoveKey)]
  _ -> []

-- | The kinds of state a description gives, for 'namedSlotKeys'.
data StateKind = StateVolatile | StateAbility | StateStatus | StateCondition | StateItem
  deriving (Eq, Show)

-- | The named keys of a state that stand for one of its two slots, by the effect's id: the key, the slot (0 for 'esA', 1 for 'esB') and the kind of value (0 a number, 1 a flag, 2 a move,
-- 3 a stat). For the tests, which write descriptions with the names a client would use.
namedSlotKeys :: StateKind -> T.Text -> [(T.Text, Int, Int)]
namedSlotKeys kind i = [(k, if sl == SlotA then 0 else 1, code kd) | (k, sl, kd) <- table, sl /= SlotNone]
  where
    table = case kind of
      StateVolatile -> namedKeys i
      StateAbility -> abilityKeys i
      StateStatus -> namedKeys i
      StateCondition -> condKeys i
      StateItem -> itemKeys i
    code kd = case kd of KInt -> 0; KBool -> 1; KMoveKey -> 2; KStat -> 3

-- | The state object of an effect, with the named keys of 'namedKeys' @named@ and the common ones.
slotsOf :: Dex -> [(T.Text, Slot, KeyKind)] -> A.Object -> P Slots
slotsOf dx named o = do
  dur <- optional o "turns" intOf
  a <- optional o "a" intOf
  b <- optional o "b" intOf
  vals <- forM named $ \(k, s, kind) -> do
    v <- optional o k (case kind of KInt -> intOf; KBool -> fmap (\x -> if x then 1 else 0) . boolOf; KMoveKey -> moveKey dx; KStat -> statIx)
    pure (s, k, v)
  let named' s = [(k, v) | (s', k, Just v) <- vals, s' == s]
      pick s raw key = case (named' s, raw) of
        ([], r) -> Right r
        ([(_, v)], Nothing) -> Right (Just v)
        ([(k, _)], Just _) -> failP ("both " <> k <> " and " <> key <> " give the same slot")
        _ -> failP "two keys give the same slot"
  (\x y -> Slots dur x y [(k, v) | (_, k, Just v) <- vals]) <$> pick SlotA a "a" <*> pick SlotB b "b"

-- | A stat by its name, as the engine numbers them in a Protosynthesis or Quark Drive state (0 atk to 4 spe).
statIx :: Value -> P Int
statIx v = do
  t <- textOf v
  maybe (failP "must be atk, def, spa, spd or spe") Right (lookup (idOf t) (zip ["atk", "def", "spa", "spd", "spe"] [0 ..]))

-- | A move named in a state (@struggle@ is Struggle's dex index, 'dxMvStruggle'; the Metronome volatile's own -2 is made from it in 'volatileState').
moveKey :: Dex -> Value -> P Int
moveKey dx v = do
  n <- textOf v
  if idOf n == "struggle" then Right (dxMvStruggle dx) else moveIdx dx n

stateKeys :: [(T.Text, Slot, KeyKind)] -> [T.Text]
stateKeys named = ["turns", "a", "b"] ++ [k | (k, _, _) <- named]

-- | A list of entries, as an array of objects with an @id@ (the order given is the order of the effects), or as an object from id to the entry's state (the keys in sorted order: JSON
-- objects carry none). An entry's value may be null for no state.
entriesOf :: (Value -> P a) -> Value -> P [a]
entriesOf f (Array xs) = traverse f (V.toList xs)
entriesOf f (Object o) = traverse one (KM.toAscList o)
  where
    one (k, Null) = f (Object (KM.fromList [("id", String (K.toText k))]))
    one (k, Object st) = f (Object (KM.insert "id" (String (K.toText k)) st))
    one (k, _) = failP (K.toText k <> ": the state must be an object")
entriesOf _ _ = failP "must be an array of entries or an object from id to state"

nonNegative :: Int -> P Int
nonNegative n = if n < 0 then failP "must not be negative" else Right n

-- | The name of a volatile (its condition's) and of a field, side or slot condition, for a message.
conditionName :: Dex -> Int -> T.Text
conditionName _ i = condName (toEnum i)

fieldCondName :: Dex -> Int -> T.Text
fieldCondName dx i = maybe "?" cnId (dxFieldConds dx V.!? i)

-- | A list of conditions that names none twice (Showdown's states are keyed by id).
distinct :: (Int -> T.Text) -> [WEffect] -> P [WEffect]
distinct name es = case [i | (k, WEffect i _) <- zip [0 :: Int ..] es, any (\(WEffect j _) -> j == i) (take k es)] of
  [] -> Right es
  (i : _) -> failP ("the condition " <> quoted (name i) <> " is listed twice")

-- | A condition of a list: an object with @id@ and the keys of its state.
effectOf' :: Dex -> (T.Text -> P Int) -> [T.Text] -> (T.Text -> [(T.Text, Slot, KeyKind)]) -> Value -> P WEffect
effectOf' dx resolve extra named v = do
  o <- objectOf v
  name <- maybe (failP "an entry needs an id") (inCtx "id" . textOf) (field o "id")
  let i = idOf name
      keys = named i
  allowKeys ("id" : extra ++ stateKeys keys) o
  idx <- resolve name
  WEffect idx <$> inCtx name (slotsOf dx keys o)

-- | A volatile (Pokemon-level conditions). A volatile that cannot be described is refused by name.
volatileOf :: Dex -> Value -> P WEffect
volatileOf dx = effectOf' dx resolve [] namedKeys
  where
    resolve name
      | idOf name == "transform" = failP "a Pokemon that has transformed cannot be described (the volatile transform)"
      | idOf name == "illusion" = failP "a Pokemon under Illusion cannot be described (the volatile illusion)"
      | otherwise = case [fromEnum c | c <- [minBound .. maxBound], condName c == idOf name, c `notElem` statusIds] of
          (i : _) -> Right i
          [] -> failP ("unknown volatile " <> quoted name)
    statusIds = [CBrn, CPar, CPsn, CTox, CFrz, CSlp]

-- | A side condition, a slot condition or a pseudo-weather: the id must be one of its kind.
fieldCondOf :: Dex -> FieldKind -> Value -> P WEffect
fieldCondOf dx kind v = do
  e@(WEffect i (Slots _ a b named)) <- effectOf' dx resolve [] condKeys v
  let n = fieldCondName dx i
      st = fieldState dx e
      -- (the effective value, a raw slot or a default included)
      within k v lo hi
        | v < lo || v > hi = failP (k <> " must be from " <> T.pack (show lo) <> " to " <> T.pack (show hi))
        | otherwise = Right ()
  case n of
    "spikes" -> within "layers (a)" (esA st) 1 3
    "toxicspikes" -> within "layers (a)" (esA st) 1 2
    "echoedvoice" -> within "multiplier (b)" (esB st) 1 5
    _ -> Right ()
  when (n `elem` ["wish", "futuremove"] && (isJust a || isJust b) && not (null named)) (failP "give the named keys or the raw slots a and b, not both")
  pure e
  where
    resolve name = do
      i <- lookupId "condition" (dxFieldIx dx) name
      let n = idOf name
          ok = case kind of
            KindSide -> n `notElem` (weatherIds ++ terrainIds ++ pseudoIds ++ slotIds)
            KindSlot -> n `elem` slotIds
            KindPseudo -> n `elem` pseudoIds
            KindWeather -> n `elem` weatherIds
            KindTerrain -> n `elem` terrainIds
      if ok then Right i else failP (quoted name <> " is not a " <> kindName kind)

data FieldKind = KindSide | KindSlot | KindPseudo | KindWeather | KindTerrain
  deriving (Eq)

kindName :: FieldKind -> T.Text
kindName k = case k of
  KindSide -> "side condition"
  KindSlot -> "slot condition"
  KindPseudo -> "pseudo-weather"
  KindWeather -> "weather"
  KindTerrain -> "terrain"

weatherIds, terrainIds, pseudoIds, slotIds :: [T.Text]
weatherIds = ["raindance", "primordialsea", "sunnyday", "desolateland", "sandstorm", "hail", "snowscape", "deltastream"]
terrainIds = ["electricterrain", "grassyterrain", "mistyterrain", "psychicterrain"]
pseudoIds = ["trickroom", "gravity", "magicroom", "wonderroom", "mudsport", "watersport", "iondeluge", "fairylock", "echoedvoice"]
slotIds = ["wish", "healingwish", "lunardance", "futuremove", "revivalblessing"]

-- ---------------------------------------------------------------------------
-- Parsing a description

-- | Read a description (JSON, version 1). Refused with the reason: a text that is not JSON of this shape, an unknown id or key, a version other than 1, a format other than gen9ou, a
-- side whose @pokemon@ list is not as long as its team, an active index out of the team, a Pokemon that has transformed or is under Illusion.
parseView :: Dex -> BS.ByteString -> Either T.Text View
parseView dx bytes = case A.eitherDecodeStrict' bytes of
  Left e -> failP ("not JSON: " <> T.pack e)
  Right v -> viewOf dx v

viewOf :: Dex -> Value -> P View
viewOf dx v = do
  o <- objectOf v
  allowKeys ["version", "format", "turn", "request", "last_move", "field", "residual_pending", "sides"] o
  ver <- maybe (failP "version is missing") (inCtx "version" . intOf) (field o "version")
  when (ver /= 1) (failP ("version " <> T.pack (show ver) <> " is not supported (only 1)"))
  fmt <- optional o "format" textOf
  case fmt of
    Just f | idOf f /= "gen9ou" -> failP ("format " <> quoted f <> " is not supported (only gen9ou)")
    _ -> pure ()
  turn <- maybe (failP "turn is missing") (inCtx "turn" . intOf) (field o "turn")
  switch <- optional o "request" (\x -> textOf x >>= \t -> case t of
    "move" -> Right False
    "switch" -> Right True
    _ -> failP "must be \"move\" or \"switch\"")
  -- (turn 0 is the battle's start: a lead's Intimidate can leave an Eject Pack's switch request there; an Eject Button needs a move's hit)
  when (turn < (if switch == Just True then 0 else 1)) (failP ("turn must be at least " <> (if switch == Just True then "0 at a switch request" else "1")))
  lastMove <- optional o "last_move" (moveKey dx)
  residualPending <- maybe (Right False) (inCtx "residual_pending" . boolOf) (field o "residual_pending")
  (weather, terrain, pseudo) <- maybe (Right (Nothing, Nothing, [])) (inCtx "field" . fieldOf dx) (field o "field")
  sides <- case field o "sides" of
    Just (Array xs) | [a, b] <- V.toList xs -> do
      s1 <- inCtx "sides[0]" (parseSide dx a)
      s2 <- inCtx "sides[1]" (parseSide dx b)
      pure (s1, s2)
    Just _ -> failP "sides must be an array of two"
    Nothing -> failP "sides is missing"
  pure (View turn (fromMaybe False switch) lastMove weather terrain pseudo residualPending sides)

fieldOf :: Dex -> Value -> P (Maybe WEffect, Maybe WEffect, [WEffect])
fieldOf dx v = do
  o <- objectOf v
  allowKeys ["weather", "weather_turns", "terrain", "terrain_turns", "pseudo"] o
  w <- one o "weather" "weather_turns" KindWeather
  t <- one o "terrain" "terrain_turns" KindTerrain
  ps <- maybe (Right []) (inCtx "pseudo" . (\x -> entriesOf (fieldCondOf dx KindPseudo) x >>= distinct (fieldCondName dx))) (field o "pseudo")
  pure (w, t, ps)
  where
    one o k dk kind = case field o k of
      Nothing -> Right Nothing
      Just val -> do
        name <- inCtx k (textOf val)
        if T.null (idOf name)
          then Right Nothing
          else do
            WEffect i s <- inCtx k (fieldCondOf dx kind (Object (KM.fromList [(K.fromText "id", String name)])))
            dur <- optional o dk intOf
            pure (Just (WEffect i s {slDuration = dur}))

parseSide :: Dex -> Value -> P WSide
parseSide dx v = do
  o <- objectOf v
  allowKeys ["team", "active", "slots", "conditions", "slot_conditions", "tera_used", "total_fainted", "fainted_last_turn", "switch_flag", "switch_move", "move_pending", "pokemon"] o
  team <- case field o "team" of
    Nothing -> failP "team is missing"
    Just t -> either (failP . ("team: " <>) . T.pack) Right (parseTeam dx t)
  let n = length (teamSets team)
  active <- maybe (failP "active is missing") (inCtx "active" . intOf) (field o "active")
  when (active < 0 || active >= n) (failP ("active " <> T.pack (show active) <> " is not a member of a team of " <> T.pack (show n)))
  slots <- optional o "slots" (\x -> listOf x >>= traverse intOf)
  case slots of
    Just xs | length xs /= n || any (\i -> i < 0 || i >= n) xs || length (dedup xs) /= n -> failP "slots must list every team member once"
    Just (a : _) | a /= active -> failP "slots must start with the active Pokemon"
    _ -> pure ()
  conds <- maybe (Right []) (inCtx "conditions" . (\x -> entriesOf (fieldCondOf dx KindSide) x >>= distinct (fieldCondName dx))) (field o "conditions")
  slotConds <- maybe (Right []) (inCtx "slot_conditions" . (\x -> entriesOf (fieldCondOf dx KindSlot) x >>= distinct (fieldCondName dx))) (field o "slot_conditions")
  teraUsed <- optional o "tera_used" boolOf
  totalFainted <- optional o "total_fainted" (\x -> intOf x >>= nonNegative)
  faintedLast <- optional o "fainted_last_turn" intOf
  case faintedLast of
    Just i | i < -1 || i >= n -> failP "fainted_last_turn is not a member of the team (or -1)"
    _ -> pure ()
  flag <- switchFlagOf dx o
  movePending <- maybe (Right False) (inCtx "move_pending" . boolOf) (field o "move_pending")
  mons <- case field o "pokemon" of
    Nothing -> Right (replicate n noMon)
    Just (Array xs)
      | V.length xs /= n -> failP ("pokemon has " <> T.pack (show (V.length xs)) <> " entries, the team has " <> T.pack (show n))
      | otherwise -> sequence [inCtx ("pokemon[" <> T.pack (show i) <> "]") (parseMon dx x) | (i, x) <- zip [0 :: Int ..] (V.toList xs)]
    Just _ -> failP "pokemon must be an array"
  pure (WSide team active slots conds slotConds teraUsed totalFainted faintedLast mons flag movePending)
  where
    dedup = M.keys . M.fromList . map (\i -> (i, ()))

-- | The side's @switch_flag@ and @switch_move@. A move's flag names the move (@switch_move@, which any move that Showdown gives a @selfSwitch@ can be, Revival Blessing's own flag aside), the
-- other two flags name none.
switchFlagOf :: Dex -> A.Object -> P (Maybe WFlag)
switchFlagOf dx o = do
  kind <- optional o "switch_flag" textOf
  mv <- optional o "switch_move" (\x -> textOf x >>= moveIdx dx)
  case (kind, mv) of
    (Nothing, Nothing) -> Right Nothing
    (Nothing, Just _) -> failP "switch_move needs switch_flag \"move\""
    (Just "forced", Nothing) -> Right (Just WFlagForced)
    (Just "revive", Nothing) -> Right (Just WFlagRevive)
    (Just "move", Nothing) -> failP "switch_flag \"move\" needs switch_move (the move that set it)"
    (Just k, Just _) | k `elem` ["forced", "revive"] -> failP ("switch_move belongs to switch_flag \"move\" only, not \"" <> k <> "\"")
    (Just "move", Just m)
      | not (mvSelfSwitch (moveData dx m)) || m == dxMvRevivalblessing dx -> failP ("switch_move: " <> quoted (mvId (moveData dx m)) <> " does not set a switch flag (a move with selfSwitch does: U-turn, Volt Switch, Flip Turn, Parting Shot, Teleport, Baton Pass, Chilly Reception, Shed Tail; Revival Blessing is \"revive\")")
      | otherwise -> Right (Just (WFlagMove m))
    (Just k, _) -> failP ("switch_flag " <> quoted k <> " is not forced, move or revive")

noMon :: WMon
noMon = WMon Nothing Nothing Nothing Nothing noSlots Nothing Nothing noSlots Nothing Nothing noSlots noBoosts [] Nothing Nothing Nothing Nothing Nothing Nothing False Nothing [] MoveUndefined [] MoveUndefined [] 0 False

parseMon :: Dex -> Value -> P WMon
parseMon dx v = do
  o <- objectOf v
  when (isJust (field o "illusion")) (failP "a Pokemon under Illusion cannot be described")
  when (isJust (field o "transformed")) (failP "a Pokemon that has transformed cannot be described")
  allowKeys
    [ "species", "base_species", "hp", "status", "status_state", "fainted", "terastallized", "item", "item_state", "ability", "base_ability", "ability_state"
    , "boosts", "volatiles", "moves", "types", "added_type", "stats", "gender", "active_turns", "trapped", "last_move", "stellar_boosted", "last_turn_result", "this_turn_result", "triggered", "attacked_by", "times_attacked", "stats_lowered_this_turn" ] o
  species <- optional o "species" (\x -> textOf x >>= speciesIdx dx)
  baseSpecies <- optional o "base_species" (\x -> textOf x >>= speciesIdx dx)
  hp <- optional o "hp" hpOf
  fainted <- optional o "fainted" boolOf
  status <- optional o "status" statusOf
  statusSt <- case field o "status_state" of
    Nothing -> Right noSlots
    Just x -> inCtx "status_state" (objectOf x >>= \so -> allowKeys (stateKeys (statusKeys status)) so >> slotsOf dx (statusKeys status) so)
  tera <- optional o "terastallized" (\x -> textOf x >>= \t -> if T.null t then Right (-1) else realTypeIdx dx t)
  item <- optional o "item" (\x -> textOf x >>= itemIdx dx)
  itemSt <- case field o "item_state" of
    Nothing -> Right noSlots
    Just x -> inCtx "item_state" (objectOf x >>= \so -> allowKeys (stateKeys allItemKeys) so >> slotsOf dx allItemKeys so)
  ability <- optional o "ability" (\x -> textOf x >>= abilityIdx dx)
  baseAbility <- optional o "base_ability" (\x -> textOf x >>= abilityIdx dx)
  abilitySt <- case field o "ability_state" of
    Nothing -> Right noSlots
    Just x -> inCtx "ability_state" (objectOf x >>= \so -> allowKeys (stateKeys allAbilityKeys) so >> slotsOf dx allAbilityKeys so)
  boosts <- maybe (Right noBoosts) (inCtx "boosts" . boostsOf) (field o "boosts")
  vols <- maybe (Right []) (inCtx "volatiles" . (\x -> entriesOf (volatileOf dx) x >>= distinct (conditionName dx))) (field o "volatiles")
  moves <- optional o "moves" (\x -> listOf x >>= traverse (moveSlotOf dx))
  types <- optional o "types" (\x -> listOf x >>= \ts -> traverse (\t -> textOf t >>= typeIdx dx) ts >>= \is -> case is of
    [a] -> Right (a, -1)
    [a, b] -> Right (a, b)
    _ -> failP "must list one or two types")
  added <- optional o "added_type" (\x -> textOf x >>= \t -> if T.null t then Right (-1) else typeIdx dx t)
  stats <- optional o "stats" (statsOf)
  gender <- optional o "gender" genderOf
  turns <- optional o "active_turns" (\x -> intOf x >>= nonNegative)
  trapped <- maybe (Right False) (inCtx "trapped" . boolOf) (field o "trapped")
  lastMove <- optional o "last_move" (moveKey dx)
  lastResult <- maybe (Right MoveUndefined) (inCtx "last_turn_result" . resultOf) (field o "last_turn_result")
  thisResult <- maybe (Right MoveUndefined) (inCtx "this_turn_result" . resultOf) (field o "this_turn_result")
  attackedBy <- maybe (Right []) (inCtx "attacked_by" . (\x -> listOf x >>= traverse (attackerOf dx))) (field o "attacked_by")
  statsLowered <- maybe (Right False) (inCtx "stats_lowered_this_turn" . boolOf) (field o "stats_lowered_this_turn")
  timesAttacked <- maybe (Right 0) (inCtx "times_attacked" . (\x -> intOf x >>= \n -> if n < 0 then failP "must not be negative" else Right n)) (field o "times_attacked")
  triggered <- maybe (Right []) (inCtx "triggered" . (\x -> listOf x >>= traverse (\t -> textOf t >>= \n -> if idOf n `elem` triggerIds then Right (idOf n) else failP ("unknown ability " <> quoted n <> " (one of " <> T.intercalate ", " triggerIds <> ")")))) (field o "triggered")
  stellar <- maybe (Right []) (inCtx "stellar_boosted" . (\x -> listOf x >>= traverse (\t -> textOf t >>= realTypeIdx dx))) (field o "stellar_boosted")
  hp' <- case (fainted, hp) of
    (Just True, Nothing) -> Right (Just (WHpExact 0))
    (Just True, Just (WHpExact 0)) -> Right hp
    (Just True, Just (WHpFraction 0 _)) -> Right hp
    (Just True, Just _) -> failP "fainted is true but hp is not 0"
    (Just False, Just (WHpExact 0)) -> failP "fainted is false but hp is 0"
    (Just False, Just (WHpFraction 0 _)) -> failP "fainted is false but hp is 0"
    _ -> Right hp
  let status' = status
  pure (WMon species baseSpecies hp' status' statusSt tera item itemSt ability baseAbility abilitySt boosts vols moves types added stats gender turns trapped lastMove stellar lastResult triggered thisResult attackedBy timesAttacked statsLowered)

-- | @pokemon.moveLastTurnResult@ by its JavaScript value: a move that succeeded, one that failed (Stomping Tantrum reads it), one that did nothing (a Protect-blocked move: @null@); a
-- Pokemon that used no move the turn before is the key left out (@undefined@).
resultOf :: Value -> P MoveResult
resultOf v = do
  t <- textOf v
  case t of
    "true" -> Right MoveTrue
    "false" -> Right MoveFalse
    "null" -> Right MoveNull
    _ -> failP "must be \"true\", \"false\" or \"null\""

attackerOf :: Dex -> Value -> P WAttacker
attackerOf dx v = do
  o <- objectOf v
  allowKeys ["source", "move", "damage", "this_turn"] o
  src <- maybe (failP "source is missing (the attacker's team index)") (inCtx "source" . intOf) (field o "source")
  mv <- maybe (failP "move is missing") (inCtx "move" . moveKey dx) (field o "move")
  dmg <- optional o "damage" intOf
  tt <- maybe (Right False) (inCtx "this_turn" . boolOf) (field o "this_turn")
  when (maybe False (< 0) dmg || src < 0) (failP "source and damage must not be negative")
  pure (WAttacker src mv dmg tt)

-- | The abilities that fire once per battle for a Pokemon, by id: the key @triggered@ lists the ones that have.
triggerIds :: [T.Text]
triggerIds = ["dauntlessshield", "intrepidsword", "battlebond", "supersweetsyrup"]

statusKeys :: Maybe MonStatus -> [(T.Text, Slot, KeyKind)]
statusKeys s = case s of
  Just StatusTox -> namedKeys "tox"
  Just StatusSlp -> namedKeys "slp"
  _ -> []

statusOf :: Value -> P MonStatus
statusOf v = do
  t <- textOf v
  case idOf t of
    "" -> Right StatusNone
    "brn" -> Right StatusBrn
    "par" -> Right StatusPar
    "psn" -> Right StatusPsn
    "tox" -> Right StatusTox
    "frz" -> Right StatusFrz
    "slp" -> Right StatusSlp
    "fnt" -> Right StatusFainted
    _ -> failP ("unknown status " <> quoted t)

hpOf :: Value -> P WHp
hpOf (Array xs) | [a, b] <- V.toList xs = do
  n <- intOf a
  d <- intOf b
  when (n < 0 || d < 1 || n > d) (failP "must be [numerator, denominator] with 0 <= numerator <= denominator")
  Right (WHpFraction n d)
hpOf v = do
  n <- intOf v
  when (n < 0) (failP "must not be negative")
  Right (WHpExact n)

boostsOf :: Value -> P Boosts
boostsOf v = do
  o <- objectOf v
  allowKeys ["atk", "def", "spa", "spd", "spe", "accuracy", "evasion"] o
  let g k = maybe (Right 0) (\x -> inCtx k (intOf x >>= \i -> if i < -6 || i > 6 then failP "must be between -6 and 6" else Right i)) (field o k)
  Boosts <$> g "atk" <*> g "def" <*> g "spa" <*> g "spd" <*> g "spe" <*> g "accuracy" <*> g "evasion"

moveSlotOf :: Dex -> Value -> P WMove
moveSlotOf dx v = do
  o <- objectOf v
  allowKeys ["id", "pp", "max_pp", "disabled"] o
  m <- optional o "id" (\x -> textOf x >>= moveIdx dx)
  pp <- optional o "pp" intOf
  maxPP <- optional o "max_pp" intOf
  dis <- maybe (Right False) (inCtx "disabled" . boolOf) (field o "disabled")
  when (maybe False (< 0) pp || maybe False (< 1) maxPP) (failP "pp must not be negative and max_pp must be positive")
  pure (WMove m pp maxPP dis)

statsOf :: Value -> P [(Int, Int)]
statsOf v = do
  o <- objectOf v
  allowKeys ["atk", "def", "spa", "spd", "spe"] o
  sequence [ (,) i <$> inCtx k (maybe (failP "is missing") intOf (field o k)) | (i, k) <- zip [0 ..] ["atk", "def", "spa", "spd", "spe"] ]

genderOf :: Value -> P Gender
genderOf v = do
  t <- textOf v
  case t of
    "M" -> Right GenderM
    "F" -> Right GenderF
    "N" -> Right GenderNone
    _ -> failP "must be M, F or N"

-- ---------------------------------------------------------------------------
-- Building the battle

-- | The battle at the move request of the description's turn. Refused (with the reason) where the description is not a position the engine can be in: an active Pokemon that
-- has fainted, a side with no Pokemon left alive.
buildBattle :: Dex -> View -> Either T.Text Battle
buildBattle dx view = do
  let (w1, w2) = vSides view
      fmt = gen9ou
  sides <- zipWithM (buildSideOf fmt dx view) [P1, P2] [w1, w2]
  (s1, s2) <- case sides of
    [a, b] -> Right (a, b)
    _ -> failP "two sides"
  let field0 = noField
        { fWeather = maybe noCond (\(WEffect i _) -> i) (vWeather view)
        , fWeatherState = maybe noEffectState (fieldState dx) (vWeather view)
        , fTerrain = maybe noCond (\(WEffect i _) -> i) (vTerrain view)
        , fTerrainState = maybe noEffectState (fieldState dx) (vTerrain view)
        , fPseudo = SV.fromList [CondEntry i (fieldState dx e) | e@(WEffect i _) <- vPseudo view]
        }
      b0 = Battle
        { bFormat = fmt
        , bTurn = vTurn view
        , bRequest = if vSwitch view then ReqSwitch else ReqMove
        , bResult = Ongoing
        , bMidTurn = vSwitch view
        , bQueue = SV.empty
        , bFaintQueue = SV.empty
        , bActiveMove = Nothing
        , bSpeedOrder = U.empty
        , bField = field0
        , bEffectOrder = 0
        , bLastMove = fromMaybe (-1) (vLastMove view)
        -- (-1 always. A battle in the middle of a turn holds the move that the flagged Pokemon used just now, which Fusion Flare and Fusion Bolt read, when a move is pending: only an
        -- ability that switches its holder out after the hit, Emergency Exit, Wimp Out or Cotton Down, could reach that in a request, and the engine supports none. A limit; no key)
        , bLastSuccessfulMoveThisTurn = -1
        , bP1 = s1
        , bP2 = s2
        }
      -- (what an ability that has just started finds in the battle, unless the description gives its state)
      noted b p
        | not (monFainted (monOf b a)), [Nothing] <- [slA (wmAbilityState wm) | wm <- take 1 (drop (wsActive ws) (wsMons ws))] = modifyMon a (startedAgainst dx b a) b
        | otherwise = b
        where
          a = activeActor p b
          ws = if p == P1 then w1 else w2
      b1 = refreshHeard dx (assignOrders (foldl noted b0 [P1, P2]))
  let dead p = let a = activeMon p b1 in monFainted a || monHp a <= 0
      wside p = if p == P1 then w1 else w2
      flagOf = wsFlag . wside
      flagged = [p | p <- [P1, P2], isJust (flagOf p)]
      pendingMove = [p | p <- [P1, P2], wsMovePending (wside p)]
      pending = vResidualPending view
      -- (something is queued behind the request: a fainted active Pokemon is flagged for replacement by @checkFainted@ only when the queue is empty, so it is not asked yet)
      queued = pending || not (null pendingMove)
      whoOf p = "side " <> T.pack (show (playerIx p + 1)) <> ": "
  forM_ [P1, P2] $ \p -> do
    let s = sideOf p b1
        who = whoOf p
    when (dead p && not (vSwitch view)) (failP (who <> "the active Pokemon has fainted (a move decision point has none; a replacement is described with \"request\": \"switch\")"))
    when (sLeft s < 1) (failP (who <> "no Pokemon left"))
  when (vSwitch view && not (dead P1 || dead P2 || not (null flagged))) (failP "a switch request needs a side whose active Pokemon has fainted or has a switch_flag")
  when (not (vSwitch view) && or [wmThisTurnResult wm /= MoveUndefined | ws <- [w1, w2], wm <- wsMons ws]) (failP "this_turn_result belongs to a switch request (a move decision point has no move of the turn yet)")
  midTurnChecks dx view b1 (dead P1, dead P2)
  -- a replacement request: the fainted active Pokemon is the one to be replaced, and the turn it fainted in is this one (with the turn's queue not empty it is not flagged yet: a pivot
  -- that knocked out the foe asks its own side first). A mid-turn switch request: the switch flag of the active Pokemon
  -- that was flagged to leave (what set it decides what its switch copies, and whether the foe's move queued behind it is read in this turn)
  let b1' = foldl (\b p -> if dead p
                      then (if queued then id else modifyMon (activeActor p b) (\m -> m {monSwitchFlag = SwitchForced})) (modifySide p (\s -> s {sFaintedThisTurn = activeOrig s}) b)
                      else case flagOf p of
                        Just f -> modifyMon (activeActor p b) (\m -> m {monSwitchFlag = switchFlagOfW f}) b
                        Nothing -> b) b1 [P1, P2]
  -- the speeds of the Pokemon in play, as the engine refreshes them (the Speed stat where that would draw)
  let b2 = case runBuild (EM.runEng (mapM_ speed [p | p <- [P1, P2], not (dead p)]) b1') of
        Right ((), b') -> b'
        Left _ -> b1'
      speed p = do
        b <- EM.get
        let a = activeActor p b
        sp <- getActionSpeed dx a
        EM.modify' (modifyMon a (\m -> m {monSpeed = sp}))
      -- the rest of the turn's queue at a mid-turn switch request: the move of a side that has not moved yet, then the residual (the engine's order: moves are order 200, the residual 300)
      standIn p = let a = activeActor p b2 in Action
        { acKind = KMove, acOrder = orderMove, acPriority = 0, acSpeed = monSpeed (monOf b2 a) * speedScale, acActor = Just a
        , acArg = unknownMove, acPranksterBoosted = False, acFractional = 0, acSource = -1 }
      residual = Action {acKind = KResidual, acOrder = orderResidual, acPriority = 0, acSpeed = 1 * speedScale, acActor = Nothing, acArg = 0, acPranksterBoosted = False, acFractional = 0, acSource = -1}
      queue = SV.fromList (map standIn pendingMove ++ [residual | pending])
      -- (the type that the last move ended with, as it would be used now: Pixilate, Weather Ball)
      usedType b p
        | dead p || moved < 0 || mvId (moveData dx moved) == "struggle" = b
        | Right (ty, _) <- runBuild (EM.runEng (moveTypeInUse dx a (activeActor (other p) b) (moveData dx moved)) b) = modifyMon a (\m -> m {monLastMoveUsedType = ty}) b
        | otherwise = b
        where
          a = activeActor p b
          moved = monLastMoveUsed (monOf b a)
      -- (whether a hit of this turn was physical, for the moves whose user's stats decide it, as it would be now: Counter and Mirror Coat ask)
      hitAs b p
        | dead p = b
        | otherwise = modifyMon a (\m -> m {monTurn = (monTurn m) {mtAttackedBy = SV.map asUsed (monAttackedBy m)}}) b
        where
          a = activeActor p b
          varies mv = mvId (moveData dx mv) `elem` ["photongeyser", "shellsidearm", "terablast", "terastarstorm"]
          -- (a Counter or a Mirror Coat that remembers a hit says which it was)
          remembers c = or [i == fromEnum c && esB st >= 0 | Volatile i st <- SV.toList (monVolatiles (monOf b a))]
          asUsed at
            | atThisTurn at, varies (atMove at), remembers CCounter /= remembers CMirrorCoat = at {atPhysical = remembers CCounter}
            | atThisTurn at, foe@(Actor q _) <- atSource at, q /= p, varies (atMove at), weighed, Right (used, _) <- runBuild (EM.runEng (singleMoveEvent dx EvModifyType foe (Just a) mv >>= singleMoveEvent dx EvModifyMove foe (Just a)) b) = at {atPhysical = mvPhysical used}
            | otherwise = at
            where
              mv = moveData dx (atMove at)
              -- (Shell Side Arm divides by both defenses, which a description may give as anything: 0, one of which six stages leave nothing, or one too large to multiply)
              weighed = mvId mv /= "shellsidearm" || let st = monStats (monOf b a) in all (\x -> x >= 4 && x < 1000000) [stDef st, stSpd st]
  Right ((foldl hitAs (foldl usedType b2 [P1, P2]) [P1, P2]) {bSpeedOrder = speedOrder b2, bQueue = queue})
  where
    switchFlagOfW f = case f of
      WFlagForced -> SwitchForced
      WFlagMove ix -> SwitchMove ix
      WFlagRevive -> SwitchRevive
    -- (the orders of 'Engine.Queue.orderOf')
    orderMove = 200
    orderResidual = 300
    -- the slot of the stand-in move action is 'unknownMove': a description does not know which move the side chose, and the stand-in
    -- is never run ('Engine.Turn.step' refuses to). No damage query reads the identity, the priority or the speed of a queued move ('Engine.DamageQuery' never runs @onTry@, where Sucker Punch, Thunderclap, Upper Hand and
    -- Round read the queue); the readers of the queue that a query does reach read only whether a move of the Pokemon is queued (Payback, Analytic, Zoom Lens, Cud Chew's empty-queue
    -- test, the re-sort of the queue), and the stand-in answers them as the real move does

-- | What a description of a mid-turn switch request must satisfy, from Showdown's own rules (battle.ts @runAction@, @checkFainted@, @makeRequest@; battle-actions.ts @runMoveEffects@; side.ts):
-- the keys @switch_flag@, @move_pending@ and @residual_pending@ belong to a switch request; a flag is on a living active Pokemon (a fainted one is flagged by @checkFainted@, and only when the queue is
-- empty); a request is made only for a flagged side, so a queue with anything left in it has a flagged side, and a queued move implies the queued residual; a flag that is an item's or an
-- ability's (forced) or a move's needs a bench Pokemon to switch to (@canSwitch@; a flag is cleared otherwise), Revival Blessing's needs the slot condition and a fainted teammate; the flags of
-- moves (a pivot's, Revival Blessing's) are set by the move in use, which is followed at once by the request: one side at most, and while the residual is still queued.
midTurnChecks :: Dex -> View -> Battle -> (Bool, Bool) -> P ()
midTurnChecks dx view b (dead1, dead2) = do
  let (w1, w2) = vSides view
      sides = [(P1, w1, dead1), (P2, w2, dead2)]
      who p = "side " <> T.pack (show (playerIx p + 1)) <> ": "
      keyed = [who p <> k | (p, w, _) <- sides, (k, True) <- [("switch_flag", isJust (wsFlag w)), ("move_pending", wsMovePending w)]] ++ ["residual_pending" | vResidualPending view]
  when (not (vSwitch view) && not (null keyed)) (failP (T.intercalate ", " keyed <> ": belongs to a switch request (\"request\": \"switch\")"))
  forM_ sides $ \(p, w, dead) -> do
    let revivalCond = any (\(CondEntry i _) -> fieldCondName dx i == "revivalblessing") (SV.toList (sSlotConds (sideOf p b)))
        faintedMates = length [() | m <- SV.toList (sMons (sideOf p b)), monFainted m || monHp m <= 0]
    case wsFlag w of
      Nothing -> when (vSwitch view && revivalCond) (failP (who p <> "a slot condition revivalblessing at a switch request needs switch_flag \"revive\" (the request is the choice of the Pokemon to revive)"))
      Just f -> do
        when dead (failP (who p <> "switch_flag on a fainted active Pokemon (a fainted one is replaced without a flag: leave it out)"))
        case f of
          WFlagRevive -> do
            when (not revivalCond) (failP (who p <> "switch_flag \"revive\" needs the slot condition revivalblessing"))
            when (faintedMates == 0) (failP (who p <> "switch_flag \"revive\" needs a fainted Pokemon on the side (Revival Blessing fails without one)"))
          _ -> do
            when (canSwitch b p == 0) (failP (who p <> "switch_flag needs a Pokemon on the bench that can switch in (Showdown clears the flag otherwise)"))
            when revivalCond (failP (who p <> "a slot condition revivalblessing needs switch_flag \"revive\""))
        when (isMoveFlag f && not (vResidualPending view)) (failP (who p <> "a switch flag that a move set (\"move\", \"revive\") needs residual_pending: the residual action of the turn comes after every move"))
    when (wsMovePending w) $ do
      when dead (failP (who p <> "move_pending on a fainted active Pokemon (its move is cancelled)"))
      when (isJust (wsFlag w)) (failP (who p <> "move_pending on a Pokemon that is flagged to switch (its switch cancels its move; leave it out)"))
  -- (turn 0 is the battle's start, before any move and with no residual queued: a request there is a switch-in effect's, an Eject Pack's after a lead's Intimidate)
  when (vTurn view == 0 && (vResidualPending view || any (\(_, w, _) -> wsMovePending w || maybe False isMoveFlag (wsFlag w)) sides))
    (failP "residual_pending, move_pending and a switch flag that a move set describe a request after a move, which turn 0 (the battle's start) has none of")
  when (length [() | (_, w, _) <- sides, maybe False isMoveFlag (wsFlag w)] > 1) (failP "both sides have a switch flag that a move set (the request follows the move at once)")
  when (any (\(_, w, _) -> wsMovePending w) sides && not (vResidualPending view)) (failP "move_pending needs residual_pending: the residual action of the turn comes after every move")
  when ((vResidualPending view || any (\(_, w, _) -> wsMovePending w) sides) && all (\(_, w, _) -> isNothing (wsFlag w)) sides)
    (failP "residual_pending and move_pending describe a request in the middle of a turn, which is made for a side with a switch_flag (a fainted Pokemon is replaced when the turn's queue is empty)")
  where
    isMoveFlag f = case f of
      WFlagForced -> False
      _ -> True

-- | @battle.speedOrder@ of the pair in play: the player indexes by cached speed, the faster first, a tie in the order P1, P2 (Showdown breaks it with a draw; nothing at a decision
-- point reads the order: the switch-in event sets it before it is read).
speedOrder :: Battle -> U.Vector Int
speedOrder b = U.fromList (map fst (sortBy (comparing (negate . snd)) [(playerIx p, monSpeed (activeMon p b)) | p <- [P1, P2]]))

-- | A field state of the description: its duration (the condition's own when it gave none), no order, and the target Showdown's field states have once an event has run one of their callbacks.
fieldState :: Dex -> WEffect -> EffectState
fieldState dx (WEffect i (Slots dur a b _)) =
  noEffectState
    { esDuration = fromMaybe (if fieldCondName dx i == "echoedvoice" then 1 else maybe 0 cnDuration (dxFieldConds dx V.!? i)) dur
    , esA = fromMaybe dfltA a
    , esB = fromMaybe dfltB b
    , esHasTarget = True
    }
  where
    -- what the condition's own start leaves: one layer of Spikes or Toxic Spikes, an Echoed Voice multiplier of 1
    (dfltA, dfltB) = case fieldCondName dx i of
      "spikes" -> (1, -1)
      "toxicspikes" -> (1, -1)
      "echoedvoice" -> (-1, 1)
      _ -> (-1, -1)

-- | The effect orders: the states of a side's conditions and slot conditions, then those of its active Pokemon, in the order the description lists them, take the next order each
-- ('bEffectOrder' counts them), as @initEffectState@ does for a state whose target is a side or a Pokemon in play. A Pokemon that comes in later takes a higher one.
assignOrders :: Battle -> Battle
assignOrders b0 = foldl side b0 [P1, P2]
  where
    side b p =
      let s0 = sideOf p b
          (n1, conds) = number (bEffectOrder b) (\(CondEntry i st) -> (st, \o -> CondEntry i o)) (SV.toList (sConds s0))
          (n2, slotConds) = number n1 (\(CondEntry i st) -> (st, \o -> CondEntry i o)) (SV.toList (sSlotConds s0))
          a = activeOrig s0
          m0 = sMons s0 SV.! a
          (n3, abSt) = take1 n2 (monAbilityState m0)
          (n4, itSt) = if monItem m0 /= noItem then take1 n3 (monItemState m0) else (n3, monItemState m0)
          (n5, stSt) = if monStatus m0 `elem` [StatusNone, StatusFainted] then (n4, monStatusState m0) else take1 n4 (monStatusState m0)
          (n6, vols) = number n5 (\(Volatile i st) -> (st, \o -> Volatile i o)) (SV.toList (monVolatiles m0))
          m1 = m0 {monAbilityState = abSt, monItemState = itSt, monStatusState = stSt, monVolatiles = SV.fromList vols}
          s1 = s0 {sConds = SV.fromList conds, sSlotConds = SV.fromList slotConds, sMons = sMons s0 SV.// [(a, m1)]}
       in (modifySide p (const s1) b) {bEffectOrder = n6}
    take1 n st = (n + 1, st {esOrder = n})
    number n f xs = foldl (\(k, acc) x -> let (st, mk) = f x in (k + 1, acc ++ [mk st {esOrder = k}])) (n, []) xs

-- | One side of the battle.
buildSideOf :: Format -> Dex -> View -> Player -> WSide -> P Side
buildSideOf fmt dx view p ws = do
  let team0 = wsTeam ws
      sets = teamSets team0
      n = length sets
      who = "side " <> T.pack (show (playerIx p + 1)) <> ": "
      genderOfSet i s = case (wmGender (wsMons ws !! i), ssGender s) of
        (Just g, _) -> Just g
        (Nothing, Just g) -> Just g
        (Nothing, Nothing) -> Just (case spGender (speciesData dx (ssSpecies s)) of
          FixedFemale -> GenderF
          FixedGenderless -> GenderNone
          _ -> GenderM)
      team = mapSets (\i s -> s {ssGender = genderOfSet i s}) team0
  side0 <- either (failP . (who <>)) Right (runBuild (buildSide fmt dx team))
  mons <- zipWithM (\i (s, wm) -> inCtx (who <> "pokemon[" <> T.pack (show i) <> "]") (buildMon fmt dx view p (sSetSpreads side0 SV.! i) s (i == wsActive ws) wm (SV.toList (sMons side0) !! i))) [0 :: Int ..] (zip sets (wsMons ws))
  let slots = fromMaybe (wsActive ws : [i | i <- [0 .. n - 1], i /= wsActive ws]) (wsSlots ws)
      fainted = length (filter monFainted mons)
      alive = n - fainted
      totalFainted = fromMaybe fainted (wsTotalFainted ws)
      -- (a side's states are made with their target, and no reader looks at the bit: the engine's own side conditions have it clear)
      cond (WEffect i st) = CondEntry i ((fieldState dx (WEffect i st)) {esHasTarget = False})
      teras = length (filter monTerastallized mons)
  when (maybe False (< fainted) (wsTotalFainted ws)) (failP (who <> "total_fainted is below the number of fainted Pokemon the side shows"))
  when (teras > 1) (failP (who <> "more than one Pokemon is Terastallized"))
  when (wsTeraUsed ws == Just False && teras > 0) (failP (who <> "tera_used is false and a Pokemon is Terastallized"))
  slotConds <- traverse (\e@(WEffect i _) -> either (failP . (who <>) . ("slot_conditions: " <>)) (Right . CondEntry i) (slotState dx view p ws mons e)) (wsSlotConds ws)
  pure side0
    { sMons = SV.fromList (zipWith (\i x -> itemDefault dx (wsActive ws) i (abilityDefault dx (afterResidual view) (wsActive ws) totalFainted i x) (snd x)) [0 ..] (zip mons (wsMons ws)))
    , sSlots = U.fromList slots
    , sLeft = alive
    , sHasActive = True
    , sConds = SV.fromList (map cond (wsConds ws))
    , sSlotConds = SV.fromList slotConds
    , sTeraUsed = fromMaybe (any monTerastallized mons) (wsTeraUsed ws)
    , sTotalFainted = totalFainted
    , sFaintedLastTurn = fromMaybe (-1) (wsFaintedLastTurn ws)
    }

-- | Whether the turn's residual action has run: at a switch request whose description does not say it is still queued (a replacement at the end of a turn, or a request made by the residual itself).
afterResidual :: View -> Bool
afterResidual view = vSwitch view && not (vResidualPending view)

-- | The state of a slot condition. Wish's two slots hold the amount it heals, the wisher and the turn it was used; a future move's hold the turn it ends on and its user and move; the
-- description gives those as @amount@, @source@, @used_turn@ and @move@ and the defaults are those of a condition made on the turn before (on this turn at a replacement request) (the wisher is the side's active Pokemon, the future
-- move's user the foe's), unless the raw slots are given.
slotState :: Dex -> View -> Player -> WSide -> [Mon] -> WEffect -> P EffectState
slotState dx view p ws mons e@(WEffect i (Slots _ a b named)) = case fieldCondName dx i of
  "wish" | raw -> do
    let src = fromMaybe (wsActive ws) (get "source")
        used = fromMaybe usedDefault (get "used_turn")
    when (src < 0 || src >= length mons) (failP "wish: source is not a member of the team")
    let amount = fromMaybe (max 1 (monMaxHp (mons !! src) `quot` 2)) (get "amount")
    when (amount < 1 || amount >= 1024) (failP "wish: amount must be from 1 to 1023")
    Right base {esA = amount + 1024 * src, esB = (used - 1) `mod` 256}
  "futuremove" | raw -> do
    let foe = (if p == P1 then snd else fst) (vSides view)
        foeSize = length (teamSets (wsTeam foe))
        src = fromMaybe (wsActive foe) (get "source")
        used = fromMaybe usedDefault (get "used_turn")
    when (src < 0 || src >= foeSize) (failP "futuremove: source is not a member of the foe's team")
    doom <- case get "move" of
      Nothing -> Right False
      Just m | m == dxMvDoomdesire dx -> Right True
             | m == dxMvFuturesight dx -> Right False
             | otherwise -> failP "futuremove: move must be futuresight or doomdesire"
    Right base {esA = used + 1, esB = playerIx (other p) * 8 + src + (if doom then 16 else 0)}
  _ -> Right base
  where
    base = (fieldState dx e) {esHasTarget = False} -- (a slot condition is a side's state: as above)
    -- (made on the turn before at a move decision point; at a replacement request the residual of this turn has run, and it was made on this one)
    usedDefault = if afterResidual view then vTurn view else vTurn view - 1
    raw = isNothing a && isNothing b
    get k = lookup k named

-- | An ability's state for the Pokemon in play when the description gave none of it (the active Pokemon has had its ability start): what the ability's own start leaves in the state.
-- Supreme Overlord counts the fainted allies (at most 5), as it did when the Pokemon came in; Protean and Libero are used up when the Pokemon's types are no longer its species' (the type
-- change they make: Soak and the like would give the same evidence); Slow Start has the counter it has left after the turns in play (5 less the turns at a replacement request, 6 less at a move request, from 0 to 5); Gluttony has its flag, and so do Unnerve and As One; Trace looks for an ability.
abilityDefault :: Dex -> Bool -> Int -> Int -> Int -> (Mon, WMon) -> Mon
abilityDefault dx atSwitch active totalFainted i (m, wm)
  | i /= active || monFainted m || isJust (slA (wmAbilityState wm)) = m
  | otherwise = startedAlone dx atSwitch totalFainted m

-- | Whether a Pokemon came in under a Neutralizing Gas that is still there, so that its ability has not started: the gas's holder has been in play for as long at least.
underGas :: Dex -> Battle -> Actor -> Bool
underGas dx b a@(Actor p _) =
  sHasActive (sideOf (other p) b) && monAbility foe == dxAbNeutralizinggas dx && not (ignoringAbility dx b (activeActor (other p) b)) && ignoringAbility dx b a && monActiveTurns (monOf b a) <= monActiveTurns foe
  where foe = activeMon (other p) b

-- | The Pokemon in play with the state that its ability's Start leaves ('abilityDefault'), for a battle that it is in: one supposed to have a new ability ("Engine.Suppose"). It runs no Start event.
startedAbility :: Dex -> Bool -> Int -> Battle -> Actor -> Mon -> Mon
startedAbility dx atSwitch totalFainted b a = startedAgainst dx b a . startedAlone dx atSwitch totalFainted

-- | The part of it that reads the battle: Unnerve's flag (`unnerved`: the foe's berries are kept from it only while this is set) and Trace's (`seek`: a Pokemon that still has Trace has found no ability that
-- it can copy, and looks at the next that comes in; not opposite No Ability nor with an Ability Shield, 'NTraceStart'). Neither for a Pokemon whose ability has not started.
startedAgainst :: Dex -> Battle -> Actor -> Mon -> Mon
startedAgainst dx b a@(Actor p _) m = case abilityId dx (monAbility m) of
  _ | underGas dx b a -> m
  ab | ab `elem` ["unnerve", "asoneglastrier", "asonespectrier"] -> set 1
  "trace" -> set (if noAbility || hasItemNamed dx b (dxItAbilityshield dx) m then 0 else 1)
  _ -> m
  where
    set v = m {monAbilityState = (monAbilityState m) {esA = v}}
    foe = activeMon (other p) b
    noAbility = sHasActive (sideOf (other p) b) && monHp foe > 0 && monAbility foe == dxAbNoability dx

-- | The part of it that the Pokemon itself says.
startedAlone :: Dex -> Bool -> Int -> Mon -> Mon
startedAlone dx atSwitch totalFainted m = case abilityId dx (monAbility m) of
      "supremeoverlord" | totalFainted /= 0 -> set (min totalFainted 5)
      "protean" | changed -> set 1
      "libero" | changed -> set 1
      -- (the counter starts at 5 and the residual takes one off for each turn the Pokemon has been in play; at a replacement request the residual has run and the turn counter,
      -- which goes up as the next turn begins, has not)
      "slowstart" -> set (max 0 (min 5 ((if atSwitch then 5 else 6) - monActiveTurns m)))
      "gluttony" -> set 1
      _ -> m
  where
    set v = m {monAbilityState = (monAbilityState m) {esA = v}}
    sd = speciesData dx (monSpecies m)
    changed = not (monTerastallized m) && (monType1 m, monType2 m) /= (spType1 sd, spType2 sd)

-- | An item's state for the Pokemon in play when the description gave none of it: Booster Energy has started, as the Start that Showdown runs at every switch-in leaves it (`onStart` sets
-- `effectState.started`, data/items.ts 641-653). The Start runs ignored items too (battle.ts 614, 881); only an item that a failed Trick or Switcheroo took and put back (a cleared state) has not started it: the description says `started: false`.
-- A Pokemon on the bench keeps the state of a new item (not started): Showdown deletes the flag at switch-out, nothing reads it there, and its Start runs when it comes in.
itemDefault :: Dex -> Int -> Int -> Mon -> WMon -> Mon
itemDefault dx active i m wm
  | i /= active || monFainted m || isJust (slA (wmItemState wm)) = m
  | otherwise = startedItem dx m

-- | The Pokemon in play with the state that its item's Start leaves: Booster Energy has started. The one place that says it, for a battle built from a description ('itemDefault') and
-- for a Pokemon that a replaced set gives a new item ("Engine.DamageQuery"). It runs no Start event.
startedItem :: Dex -> Mon -> Mon
startedItem dx m
  | itemId dx (monItem m) == "boosterenergy" = m {monItemState = (monItemState m) {esA = 1}}
  | otherwise = m

-- | One Pokemon, from the Pokemon the engine builds from its set and the description's entry.
buildMon :: Format -> Dex -> View -> Player -> SetSpread -> SetSpec -> Bool -> WMon -> Mon -> P Mon
buildMon fmt dx view p spread set active wm m0 = do
  moves <- case wmMoves wm of
    Nothing -> Right (SV.map (\ms -> ms {msUsed = active && msMove ms == lastMove}) (monMoves m0))
    Just ws -> do
      when (null ws || length ws > 4) (failP "moves must list 1 to 4 slots")
      SV.fromList <$> sequence [moveSlotFor j w | (j, w) <- zip [0 :: Int ..] ws]
  when (not active && (not (null (wmVolatiles wm)) || wmBoosts wm /= noBoosts)) (failP "volatiles and boosts belong to the active Pokemon only (a Pokemon that left the field has none)")
  -- (a Pokemon that left the field has its own stats and types back; a fainted one may keep the Tera type it Terastallized to as its type, in the recorded state of Showdown's)
  when (not active && hp > 0 && (isJust (wmStats wm) || isJust (wmTypes wm) || isJust (wmAddedType wm))) (failP "stats, types and added_type belong to the active Pokemon only (a Pokemon that left the field has its own back)")
  when (active && hp <= 0 && (not (null (wmVolatiles wm)) || wmBoosts wm /= noBoosts)) (failP "a fainted Pokemon has no volatiles and no boosts")
  when (status == StatusFainted && hp > 0) (failP "the status fnt needs an HP of 0")
  -- (a Pokemon that fainted in the residual keeps its status until the check of the switch requests, `checkFainted`, writes fnt: the fainted Pokemon in the active slot may have any)
  when (hp <= 0 && not active && status `notElem` [StatusNone, StatusFainted]) (failP "a fainted Pokemon that is not in the active slot has no status but fnt")
  forM_ (slNamed (wmAbilityState wm)) $ \(k, _) ->
    when (k `notElem` [n | (n, _, _) <- abilityKeys (abilityId dx ability)]) (failP ("ability_state: the key " <> k <> " does not belong to the ability " <> quoted (abilityId dx ability)))
  forM_ (slNamed (wmItemState wm)) $ \(k, _) ->
    when (k `notElem` [n | (n, _, _) <- itemKeys (itemId dx item)]) (failP ("item_state: the key " <> k <> " does not belong to the item " <> quoted (itemId dx item)))
  let foeSize = length (teamSets (wsTeam ((if p == P1 then snd else fst) (vSides view))))
      foeActive = wsActive ((if p == P1 then snd else fst) (vSides view))
  when (not active && not (null (wmAttackedBy wm))) (failP "attacked_by belongs to the active Pokemon only")
  forM_ (wmAttackedBy wm) $ \a -> do
    when (waSource a >= foeSize) (failP ("attacked_by: source " <> T.pack (show (waSource a)) <> " is not a member of the foe's team"))
    when (not (vSwitch view) && (waSource a /= foeActive || waThisTurn a)) (failP "attacked_by: at a move decision point an entry names the foe's active Pokemon and is not of this turn")
  -- (what a volatile points at is there: the events look it up without asking)
  forM_ (SV.toList volatiles) $ \(Volatile i st) -> do
    let c = toEnum i :: CondId
        foes x = x `div` 8 == playerIx (other p) && x `mod` 8 < foeSize
        isMove x = x >= 0 && x < V.length (dxMoves dx)
        needs what ok = unless ok (failP ("the volatile " <> quoted (condName c) <> " points at no " <> what))
    when (c `elem` [CPartiallyTrapped, CAttract, CYawn, CSyrupBomb, CLockOn]) $ needs "Pokemon of the foe's team" (foes (esA st))
    when (c `elem` [CTrapped, CTrapper]) $ needs "Pokemon of the foe's team" (esB st == -1 || foes (esB st))
    when (c `elem` [CCounter, CMirrorCoat]) $ needs "side of the foe" (esB st `elem` [-1, playerIx (other p)])
    when (c == CLeechSeed) $ needs "side" (esA st `elem` [0, 1])
    when (c `elem` [CEncore, CDisable, CChoiceLock, CTwoTurnMove]) $ needs "move" (isMove (esA st))
    when (c == CLockedMove) $ needs "move" (isMove (esB st))
    when (c == CMetronome) $ needs "move" (esB st `elem` [-2, -1] || isMove (esB st))
  pure m0
    { monSpecies = sp
    , monBaseSpecies = baseSp
    , monMaxHp = maxHp
    , monHp = hp
    , monStats = stats
    , monBaseStoredStats = statsBase
    , monBoosts = wmBoosts wm
    , monType1 = t1
    , monType2 = t2
    , monAddedType = fromMaybe (-1) (wmAddedType wm)
    , monTerastallized = isJust teraNow
    , monTeraType = fromMaybe (monTeraType m0) teraNow
    , monMoves = moves
    , monSpeed = stSpe stats
    , monFormeFlags = (if formeRegression then (`setBit` 0) else id) ((if heroShown then (`setBit` 1) else id) (monFormeFlags m0))
    , monFainted = fainted
    , monFaintQueued = fainted -- (`faintQueued` is set when a faint is queued and goes only with Revival Blessing's revive, as `fainted` does)
    , monActive = active && not fainted -- (Showdown's faintMessages sets isActive false: a fainted active Pokemon still sits in the first slot)
    , monStatus = status
    , monStatusState = statusState
    , monAbility = ability
    , monBaseAbility = fromMaybe (ssAbility set) (wmBaseAbility wm)
    , monAbilityState = fromSlots 0 (wmAbilityState wm)
    , monItem = item
    , monItemState = fromSlots 0 (wmItemState wm)
    , monVolatiles = volatiles
    , monActiveTurns = fromMaybe (if active then 1 else 0) (wmActiveTurns wm)
    , monTrapped = wmTrapped wm
    , monLastMove = lastMove
    , monLastMoveUsed = lastMove
    , monLastMoveUsedType = if lastMove >= 0 && mvId (moveData dx lastMove) /= "struggle" then mvType (moveData dx lastMove) else noType {- (Struggle's onModifyType makes it '???', data/moves.ts) -}
    , monShieldBoost = "dauntlessshield" `elem` wmTriggered wm
    , monSwordBoost = "intrepidsword" `elem` wmTriggered wm
    , monBondTriggered = "battlebond" `elem` wmTriggered wm
    , monSyrupTriggered = "supersweetsyrup" `elem` wmTriggered wm
    , monTypeBits = foldl setBit 0 (wmStellar wm)
    -- (`ateBerry` (Belch, data/moves.ts 1207-1210) from the slot's flag: Belch is disabled by `onDisableMove` at the start of each turn when no berry has been eaten, so a Belch that is not disabled
    -- means one was. A disabled Belch is read as no berry, which is wrong at a request in the middle of a turn after a berry eaten in that turn: the docs list it)
    , monTurn = (monTurn m0) {mtActiveMoveActions = if active && moved then 1 else 0, mtNewlySwitched = not active || fainted {- (a fainted Pokemon in the first slot has had `clearVolatile` set it, battle.ts 2612, pokemon.ts 1573) -}, mtAteBerry = active && any (\ms -> mvId (moveData dx (msMove ms)) == "belch" && not (msDisabled ms)) (SV.toList moves), mtMoveLastTurnResult = wmLastTurnResult wm, mtMoveThisTurnResult = wmThisTurnResult wm, mtTimesAttacked = wmTimesAttacked wm, mtStatsLoweredThisTurn = wmStatsLowered wm, mtAttackedBy = SV.fromList [Attacker (Actor (other p) (waSource a)) (fromMaybe 0 (waDamage a)) (isJust (waDamage a)) (waThisTurn a) (waMove a) (other p) (mvPhysical (moveData dx (waMove a))) | a <- wmAttackedBy wm]}
    }
  where
    setSp = ssSpecies set
    sp = fromMaybe setSp (wmSpecies wm)
    baseSp = fromMaybe setSp (wmBaseSpecies wm)
    spData = speciesData dx sp
    baseData = speciesData dx baseSp
    statsCur = snd (spreadStats fmt dx spread spData)
    hpStatBase = fst (spreadStats fmt dx spread baseData)
    -- (`setSpecies` writes baseStoredStats for every change that is not a Transform, a non-permanent one included: they are the current species' stats)
    statsBase = statsCur
    -- the maximum HP is the base species' (a permanent forme change updates it; a temporary one leaves it)
    maxHp = if spMaxHp baseData /= 0 then spMaxHp baseData else hpStatBase
    stats = case wmStats wm of
      Nothing -> if any (\(WEffect i _) -> i == fromEnum CPowerTrick) (wmVolatiles wm) then swapAtkDef statsCur else statsCur
      Just xs -> overrideStats statsCur xs
    hp = case wmHp wm of
      Nothing -> maxHp
      Just (WHpExact h) -> min maxHp h
      Just (WHpFraction h d)
        | d == maxHp -> h
        | h == 0 -> 0
        -- a percentage, as Showdown shows it to the other side (ceil(100 * hp / maxhp), 99 for a Pokemon that is not at full HP): the largest HP that shows as h
        | d == 100 -> if h >= 100 then maxHp else max 1 (if h >= 99 then maxHp - 1 else h * maxHp `quot` 100)
        | otherwise -> max 1 (min maxHp ((2 * h * maxHp + d) `quot` (2 * d)))
    fainted = hp <= 0
    -- (a fainted Pokemon that is still in the active slot has the status fnt; one that was replaced has none: turn 3 of 'switchIn', `oldActive.status = ''`)
    -- (with the residual still queued, a fainted active Pokemon has not been flagged by @checkFainted@, which sets the status: it has the one it fainted with)
    status = fromMaybe (if fainted && active && not (vResidualPending view) then StatusFainted else StatusNone) (wmStatus wm)
    statusDefault = case status of
      StatusTox -> noEffectState {esA = 1}
      StatusSlp -> noEffectState {esA = 2, esB = 3}
      _ -> noEffectState
    Slots sDur sA sB _ = wmStatusState wm
    statusState = statusDefault {esDuration = fromMaybe 0 sDur, esA = fromMaybe (esA statusDefault) sA, esB = fromMaybe (esB statusDefault) sB}
    volatiles = SV.fromList [Volatile i (volatileState i st) | WEffect i st <- wmVolatiles wm]
    -- the state a volatile has when the description gives none of it, as the engine's own start of that volatile leaves it for a Pokemon in this position (the defaults of the docs)
    foeSide = (if p == P1 then snd else fst) (vSides view)
    foeCode = playerIx (other p) * 8 + wsActive foeSide
    wonderRoom = any (\(WEffect i _) -> maybe False ((== "wonderroom") . cnId) (dxFieldConds dx V.!? i)) (vPseudo view)
    asMon = m0 {monStats = stats, monBoosts = wmBoosts wm}
    lockedWith = case wmLastMove wm of
      Just mv | mv >= 0 -> mv
      _ -> case (wmMoves wm, ssMoves set) of
        (Just (w : _), _) | Just i <- wvMove w -> i
        (_, x : _) -> x
        _ -> -1
    volatileState i (Slots dur a b _) =
      let c = toEnum i :: CondId
          one = [CLockedMove, CMustRecharge, CTwoTurnMove, CPhantomForce, CShadowForce, CFly, CBounce, CDig, CDive]
          dflt = if c `elem` one then 1 else maybe 0 cnDuration (dxConditions dx V.!? i)
          (da, db) = case c of
            CSubstitute -> (maxHp `quot` 4, -1)
            CConfusion -> (3, -1)
            CLeechSeed -> (playerIx (other p), -1)
            CPartiallyTrapped -> (foeCode, 8)
            CAttract -> (foeCode, -1)
            CYawn -> (foeCode, -1)
            CSyrupBomb -> (foeCode, -1)
            CLockOn -> (foeCode, -1)
            CTrapper -> (-1, foeCode)
            CProtosynthesis -> (bestStatIx wonderRoom asMon, 0)
            CQuarkDrive -> (bestStatIx wonderRoom asMon, 0)
            CStockpile -> (1, -1)
            CEncore -> (lockedWith, -1)
            CDisable -> (lockedWith, -1)
            CChoiceLock -> (lockedWith, -1)
            CLockedMove -> (2, lockedWith)
            CTwoTurnMove -> (lockedWith, -1)
            CRollout -> (0, -1)
            CMetronome -> (0, -1)
            CFuryCutter -> (1, -1)
            CAllySwitch -> (3, -1)
            CStall -> (3, -1)
            _ -> (-1, -1)
          a' = fromMaybe da a
          b' = case (b, c) of
            -- (the Metronome item's volatile keeps Struggle as -2, and a move's index otherwise: the engine's own start of it, `NMetronomeTryMove`)
            (Just v, CMetronome) | v == dxMvStruggle dx -> -2
            (Just v, _) -> v
            (Nothing, CRollout) -> a'
            (Nothing, CStockpile) -> a' * 5
            _ -> db
      in noEffectState {esDuration = fromMaybe dflt dur, esA = a', esB = b'}
    item = fromMaybe (ssItem set) (wmItem wm)
    ability = fromMaybe (ssAbility set) (wmAbility wm)
    lastMove = fromMaybe (-1) (wmLastMove wm)
    -- `pokemon.formeRegression` (set by a permanent forme change with no source, pokemon.ts 1471-1473, or with an Item source, 1490; by Power Construct, abilities.ts 3394; by Morpeko's Terastallization,
    -- battle-actions.ts 2018-2021) puts the base species back when the Pokemon faints (battle.ts 2607-2623). An ability's or a status's permanent change sets none (Disguise, Zero to Hero, Ice Face,
    -- Terapagos's Tera Shift, Shaymin's thaw), so the flag is taken from the base species, and only for what sets it: Zygarde-Complete (Power Construct); the Tera formes of Ogerpon and
    -- Terapagos-Stellar and a Morpeko whose base species is not its set's, each on a Terastallized Pokemon (the Terastallization is what changes them)
    -- `pokemon.heroMessageDisplayed` (abilities.ts 5631-5642): Zero to Hero's switch-in line has been shown for a Palafin in play in its Hero forme, and a Palafin that fainted in it keeps the flag
    -- (a faint clears none, and it was in play as the Hero); one on the bench that left alive has it cleared at the switch-out
    heroShown = (active || fainted) && spId spData == "palafinhero"
    formeRegression = baseSp /= setSp && case () of
      _ | spId baseData == "zygardecomplete" -> True
        | isJust teraNow -> spBaseSpecies baseData `elem` ["Ogerpon", "Morpeko"] || spId baseData == "terapagosstellar"
        | otherwise -> False
    -- (what stepping reads of the Pokemon's history that the description does not carry, derived from what it does: see "Playing a view forward" in docs/ffi.md)
    -- `pokemon.activeMoveActions` (battle-actions.ts 274: one for every move action that starts, a prevented one too; Fake Out's and First Impression's `> 1` reads it) is 0 from the switch-in.
    -- `active_turns` is the number of turn ends since then (battle.ts 1782), and a lead has been through the end of turn 0, so a lead at turn 1 has 1. A Pokemon has no move in the turn it came in,
    -- so it had `active_turns - 1` turns to run a move before the turn of the request, and one that has had one has run it (the first test below: 2 or more). In the turn of a request in the
    -- middle of a turn it may have run its move already: `last_move` is set if the move did something, and `this_turn_result` if it ran at all (a move not yet run leaves it undefined, and
    -- a flagged Pokemon's queued move has not run). The one that was prevented in an earlier turn and has no `last_move` is read as one that did not run (a gap in docs/ffi.md). Only whether
    -- the count is above 0 is read
    moved = lastMove >= 0 || fromMaybe 1 (wmActiveTurns wm) >= 2 || wmThisTurnResult wm /= MoveUndefined
    (t1, t2) = fromMaybe (spType1 spData, spType2 spData) (wmTypes wm)
    teraNow = case wmTera wm of
      Just t | t >= 0 -> Just t
      _ -> Nothing
    -- a move slot of the description: the set's move of that index unless it names one; full PP unless it gives it
    moveSlotFor j w = do
      mv <- case (wvMove w, drop j (ssMoves set)) of
        (Just i, _) -> Right i
        (Nothing, i : _) -> Right i
        (Nothing, []) -> failP ("move slot " <> T.pack (show j) <> " is beyond the set's moves and names none")
      let md = moveData dx mv
          -- (a slot that Mimic or Sketch filled has the copied move's own PP and no PP Ups: `maxpp: move.pp`, moves.ts; the description says so with @max_pp@)
          derived = if mvNoPPBoosts md || mvId md == "trumpcard" then mvPP md else mvPP md * 8 `quot` 5
          full = fromMaybe derived (wvMaxPP w)
      -- (`moveSlot.used`, which Last Resort reads (data/moves.ts 10073-10090), is set by a deduction of PP and reset at every switch-in, while the PP stays spent, so the PP does not say it. The slot
      -- of the active Pokemon's `last_move` has it, since last_move is cleared at the switch-out too; the other slots are a gap, docs/ffi.md)
      Right (MoveSlot mv (min full (fromMaybe full (wvPP w))) full (wvDisabled w) (active && mv == lastMove))

fromSlots :: Int -> Slots -> EffectState
fromSlots dflt (Slots dur a b _) = noEffectState {esDuration = fromMaybe dflt dur, esA = fromMaybe (-1) a, esB = fromMaybe (-1) b}

swapAtkDef :: Stats -> Stats
swapAtkDef st = st {stAtk = stDef st, stDef = stAtk st}

-- | The stats with the ones the description gave (index 0 is Atk to 4 is Spe).
overrideStats :: Stats -> [(Int, Int)] -> Stats
overrideStats st xs = foldl set st xs
  where
    set s (i, v) = case i of
      0 -> s {stAtk = v}
      1 -> s {stDef = v}
      2 -> s {stSpa = v}
      3 -> s {stSpd = v}
      _ -> s {stSpe = v}
