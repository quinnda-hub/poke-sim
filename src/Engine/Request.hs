{-# LANGUAGE OverloadedStrings #-}
-- | The request each player is sent (view slice, lane v-f): Showdown's @side.activeRequest@ (sim/side.ts @getRequestData@ and
-- sim/pokemon.ts @getMoveRequestData@, @getMoves@, @getSwitchRequestData@, sim/battle.ts @getRequests@) as a typed value, rendered to
-- Showdown's JSON and parsed back; and the choices a request offers.
--
-- A 'RequestView' is a function of one player's side of the battle and of nothing else Showdown withholds from that player:
-- 'requestView' reads the player's own Pokemon, the fields of the active one that @endTurn@ computed for the request ('Engine.State.reqOf':
-- @maybeDisabled@, @maybeTrapped@, whether the trap is hidden), and what rejected choices have changed in the request already
-- ('Engine.State.reqUpdated'). The foe's hidden facts (its moves, item, ability, exact HP) never enter: the one place Showdown lets the foe
-- shape a request is @maybeTrapped@ and @maybeDisabled@, which come from public facts (a visible Imprison, written by @endTurn@; the foe's
-- displayed species, read here by 'speciesMaybeTrap'). Properties check that nothing else of the foe reaches the view.
--
-- Like a 'Engine.View.Msg.Msg', the view holds no names: a Pokemon is its team index (the roster gives its nickname), a move its dex
-- index, an ability, item or type its index. 'renderRequest' needs the roster and the dex; 'parseRequest' needs them to give the names
-- back their indices.
--
-- There is no @rqid@: Showdown's simulator does not write one (the server adds it, room-battle.ts), and the recorded requests have none.
module Engine.Request
  ( RequestView (..)
  , SideView (..)
  , MonView (..)
  , ActiveView (..)
  , ReqMove (..)
  , ReqDisabled (..)
  , ReqTarget (..)
  , requestView
  , offeredChoices
  , rejection
  , renderRequest
  , parseRequest
  , renderChoiceError
  ) where

import Control.Monad (forM, when)
import Data.Aeson (Value (..), object)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair)
import Data.Bits (testBit, (.|.))
import Data.Maybe (isJust)
import Data.Scientific (toBoundedInteger)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import System.Random.SplitMix (mkSMGen)

import Engine.Chance (runSample)
import Engine.Choice
import Engine.Damage (hasTypeId)
import Engine.Dex
import Engine.Dispatch (getLockedMove, speciesMaybeTrap)
import Engine.Emit (healthOf)
import Engine.Event (CondId (..))
import Engine.Monad (evalEng)
import Engine.State
import Engine.View.Msg (Details (..), Health (..))
import Engine.View.Names (detailsSpecies, moveName, speciesName, typeIx, typeName)
import Engine.View.Parse (newParseState, parseDetails, parseHealth)
import qualified Engine.View.Msg as Msg
import Engine.View.Render (detailsText, healthText)
import Engine.View.Roster (PlayerInfo (..), Roster (..), SideRoster (..), monName, MonInfo (..))
import qualified Engine.View.Roster as Ro

-- ---------------------------------------------------------------------------
-- The view

-- | A player's request. The constructors are Showdown's request shapes in a singles battle (side.ts 130-165): @{teamPreview: true}@, @{active: [..]}@,
-- @{forceSwitch: [true]}@ (the player whose Pokemon must be replaced), @{wait: true}@ (the other one) and no request (@null@: the battle is over).
data RequestView
  = RqNone
  | RqWait !SideView
  | RqTeamPreview !SideView
  | -- | A switch request. @noCancel@ is set when the foe has no request of its own (battle.ts 1472: with @supportCancel@ on, which the Standard ruleset does, 'rulesets.ts' 1358).
    RqSwitch !Bool !SideView
  | -- | A move request: the active Pokemon's data, whether a rejected choice has updated the request (@update: true@, side.ts 523-526), the side.
    RqMove !ActiveView !Bool !SideView
  deriving (Eq, Show)

-- | @request.side@ (side.ts @getRequestData@): the player and the team in current slot order (the order @switch N@ indexes).
data SideView = SideView
  { svPlayer :: !Player
  , svMons :: ![MonView]
  }
  deriving (Eq, Show)

-- | A team member as @getSwitchRequestData@ writes it (pokemon.ts 1174-1208). Its @ident@ is @p1: <nickname>@ ('mvTeam' is the team index, the roster has the nickname).
data MonView = MonView
  { mvTeam :: !Int
  , mvDetails :: !Details
  -- ^ @pokemon.details@: no Tera suffix, no Illusion (the player's own Pokemon are shown as they are).
  , mvHealth :: !Health
  -- ^ @condition@: @getHealth().secret@, exact.
  , mvActive :: !Bool
  -- ^ @position < side.active.length@: the first slot, fainted or not.
  , mvStats :: !Stats
  -- ^ @baseStoredStats@.
  , mvMoves :: ![Int]
  -- ^ @moves@: the dex index of each move slot's move. (Hidden Power, Return and Frustration would be written with their type or power: none is a gen9 move the engine accepts.)
  , mvBaseAbility :: !Int
  , mvItem :: !Int
  -- ^ A dex item index, 'Engine.State.noItem' for @''@.
  , mvAbility :: !Int
  , mvReviving :: !Bool
  -- ^ @isActive && slotConditions[position]['revivalblessing']@. (@commanding@ is false in singles.)
  , mvTeraType :: !Int
  , mvTerastallized :: !(Maybe Int)
  -- ^ @terastallized || ''@.
  }
  deriving (Eq, Show)

-- | @request.active[0]@ (pokemon.ts 1104-1170).
data ActiveView = ActiveView
  { avMoves :: ![ReqMove]
  , avTrapped :: !Bool
  , avMaybeTrapped :: !Bool
  , avMaybeDisabled :: !Bool
  , avMaybeLocked :: !Bool
  , avCanTerastallize :: !(Maybe Int)
  -- ^ The Tera type, when the request carries @canTerastallize@.
  }
  deriving (Eq, Show)

-- | One entry of the request's @moves@ (pokemon.ts @getMoves@ 1002-1060).
data ReqMove
  = -- | A move slot: the move, PP, max PP, target, and whether the request shows it disabled (a hidden disable shows as enabled).
    RmSlot !Int !Int !Int !ReqTarget !ReqDisabled
  | -- | A locked move (@getMoves(lockedMove)@: only @move@ and @id@).
    RmLocked !Int
  | -- | @Recharge@.
    RmRecharge
  | -- | @Struggle@, when no slot is usable (@{move: 'Struggle', id: 'struggle', target: 'randomNormal', disabled: false}@).
    RmStruggle
  deriving (Eq, Show)

-- | What a move entry says about being disabled.
data ReqDisabled
  = Enabled
  | Disabled
  | -- | Disabled by a rejected choice (side.ts 755-766): @disabled: true@ and an empty @disabledSource@.
    DisabledByRejection
  deriving (Eq, Show)

-- | A move's @target@ as the request writes it (the 15 values of the pinned dex).
data ReqTarget
  = TgNormal | TgSelf | TgAllAdjacentFoes | TgAdjacentFoe | TgAny | TgAll | TgAllAdjacent | TgAllySide | TgRandomNormal
  | TgAdjacentAlly | TgScripted | TgAllies | TgFoeSide | TgAllyTeam | TgAdjacentAllyOrSelf
  deriving (Eq, Show, Enum, Bounded)

targetText :: ReqTarget -> T.Text
targetText t = case t of
  TgNormal -> "normal"
  TgSelf -> "self"
  TgAllAdjacentFoes -> "allAdjacentFoes"
  TgAdjacentFoe -> "adjacentFoe"
  TgAny -> "any"
  TgAll -> "all"
  TgAllAdjacent -> "allAdjacent"
  TgAllySide -> "allySide"
  TgRandomNormal -> "randomNormal"
  TgAdjacentAlly -> "adjacentAlly"
  TgScripted -> "scripted"
  TgAllies -> "allies"
  TgFoeSide -> "foeSide"
  TgAllyTeam -> "allyTeam"
  TgAdjacentAllyOrSelf -> "adjacentAllyOrSelf"

parseTarget :: T.Text -> Maybe ReqTarget
parseTarget t = case [x | x <- [minBound .. maxBound], targetText x == t] of
  x : _ -> Just x
  [] -> Nothing

-- ---------------------------------------------------------------------------
-- Building it

-- | The request a player has at the battle's current decision point (@side.activeRequest@): 'Nothing' of it once the battle is over. A player who is not asked
-- (the foe of a switch request) gets the @wait@ request.
requestView :: Dex -> Battle -> Player -> RequestView
requestView dx b p = case request b of
  Finished _ -> RqNone
  Awaiting TeamPreview _ _ -> RqTeamPreview side
  Awaiting MoveRequest _ _ -> RqMove (activeView dx b p) (hasReq reqUpdated (activeMon p b)) side
  Awaiting SwitchRequest a1 a2
    | asked -> RqSwitch (not (if p == P1 then a2 else a1)) side
    | otherwise -> RqWait side
    where
      asked = if p == P1 then a1 else a2
  where
    side = sideView dx b p

sideView :: Dex -> Battle -> Player -> SideView
sideView dx b p = SideView p [monView dx b p slot orig | (slot, orig) <- zip [0 :: Int ..] (U.toList (sSlots s))]
  where
    s = sideOf p b

monView :: Dex -> Battle -> Player -> Int -> Int -> MonView
monView dx b p slot orig = MonView
  { mvTeam = orig
  , mvDetails = Details (detailsSpecies dx (monBaseSpecies m)) (monLevel m) (monGender m) (monShiny m) Nothing
  , mvHealth = healthOf m
  , mvActive = slot == 0
  , mvStats = monBaseStoredStats m
  , mvMoves = [msMove ms | ms <- SV.toList (monMoves m)]
  , mvBaseAbility = monBaseAbility m
  , mvItem = monItem m
  , mvAbility = monAbility m
  , mvReviving = slot == 0 && monActive m && monSwitchFlag m == SwitchRevive
  , mvTeraType = monTeraType m
  , mvTerastallized = if monTerastallized m then Just (monTeraType m) else Nothing
  }
  where
    m = monOf b (Actor p orig)

-- | @getMoveRequestData@ (pokemon.ts 1104-1170) for the side's active Pokemon, with the changes the side's rejected choices made (side.ts 740-770, 861-872, 996-1004).
activeView :: Dex -> Battle -> Player -> ActiveView
activeView dx b p = ActiveView
  { avMoves = if isJust locked then [lockedEntry] else if usable then map slotEntry (zip [0 ..] slots) else [RmStruggle]
  , avTrapped = trapped
  , avMaybeTrapped = not trapped && switchable && (monMaybeTrapped am || speciesMaybeTrap dx b actor) && not hard
  , avMaybeDisabled = not hard && monMaybeDisabled am
  , avMaybeLocked = not hard && monMaybeDisabled am && not (hasReq reqLockedGone am)
  , avCanTerastallize = if isJust locked || not usable || sTeraUsed s || monNoTera am then Nothing else Just (monTeraType am)
  }
  where
    s = sideOf p b
    am = activeMon p b
    slots = SV.toList (monMoves am)
    actor = activeActor p b
    -- `getLockedMove()` (pokemon.ts 965-968): the event draws nothing, and only a Pokemon that holds a lock volatile gets one
    locked = fst (runSample (mkSMGen 0) (evalEng (getLockedMove dx actor) b))
    hard = isJust locked
    -- `canSwitchIn = this.battle.canSwitch(this.side) > 0` (pokemon.ts 1113): a member behind the active one that has not fainted
    switchable = or [monHp m > 0 | i <- [1 .. U.length (sSlots s) - 1], Just m <- [slotMon s i]]
    -- 1107-1109, 1134-1138, 1149-1153: a hard lock sets `trapped` and the request shows it; otherwise `trapped` is shown for a visible trap (`=== true`), and a rejected switch makes
    -- it so (side.ts 996-1004: `req.trapped = true`, `delete req.maybeTrapped`)
    trapped = hard || (switchable && monTrapped am && not (monTrapHidden am)) || hasReq reqTrappedNow am
    lockedEntry = case locked of
      Just "recharge" -> RmRecharge
      Just lk -> maybe RmRecharge RmLocked (moveIxById dx lk)
      Nothing -> RmRecharge
    -- `getMoves(null, true)` (1034-1059): out of PP is disabled, a hidden disable shows as enabled; no usable move gives an empty list, and the request says Struggle
    shownDisabled i ms = msPP ms <= 0 || (msDisabled ms && not (testBit (monHiddenDisabled am) i))
    usable = or [not (shownDisabled i ms) | (i, ms) <- zip [0 ..] slots]
    slotEntry (i, ms) = RmSlot (msMove ms) (msPP ms) (msMaxPP ms) (targetOf (msMove ms))
      (if hasReq (reqSlotDisabled i) am then DisabledByRejection else if shownDisabled i ms then Disabled else Enabled)
    -- 1009-1030: Curse's target is Normal's for a Ghost and Self's otherwise, Pollen Puff's `adjacentFoe` under Heal Block, Terapagos-Stellar's Tera Starstorm `allAdjacentFoes`
    targetOf ix = case moveId ix of
      "curse" | not (hasTypeId dx (dxTyGhost dx) am) -> TgSelf
      "pollenpuff" | SV.any (\(Volatile i _) -> i == fromEnum CHealBlock) (monVolatiles am) -> TgAdjacentFoe
      "terastarstorm" | speciesName dx (monSpecies am) == "Terapagos-Stellar" -> TgAllAdjacentFoes
      _ -> maybe TgNormal id (parseTarget (dnMoveTargets (dxNames dx) V.! ix))
    moveId ix = mvId (moveData dx ix)

moveIxById :: Dex -> T.Text -> Maybe Int
moveIxById dx i = M.lookup i (dxMoveIx dx)

lookupMoveIx, lookupAbilityIx, lookupItemIx :: Dex -> T.Text -> Maybe Int
lookupMoveIx dx i = M.lookup i (dxMoveIx dx)
lookupAbilityIx dx i = M.lookup i (dxAbilityIx dx)
lookupItemIx dx i = M.lookup i (dxItemIx dx)

-- ---------------------------------------------------------------------------
-- What a request offers

-- | The choices a request offers a client, in the order of 'legalChoices' (the moves with a Tera variant each while @canTerastallize@ holds, then the switches),
-- and @testfight@ last when the request says @maybeLocked@: a move the request shows enabled, a switch to a member that has not fainted unless the request says
-- @trapped@ (@maybeTrapped@ does not stop it). A forced switch offers the members that can come in (the fainted ones for a Revival Blessing), a team preview the lead choices, a wait
-- request nothing. 'legalChoices' is a subset (the choices Showdown accepts) except for the one case where Showdown reads a hidden disable as no disable at all (every slot
-- disabled: @move N@ is Struggle).
offeredChoices :: RequestView -> [Choice]
offeredChoices rq = case rq of
  RqNone -> []
  RqWait _ -> []
  RqTeamPreview s -> let n = length (svMons s) in [Team (k : [i | i <- [1 .. n], i /= k]) | k <- [1 .. n]]
  RqSwitch _ s
    | any mvReviving (svMons s) -> [Switch i | (i, m) <- zip [1 ..] (svMons s), fainted m]
    | otherwise -> [Switch i | (i, m) <- zip [1 ..] (svMons s), not (mvActive m), not (fainted m)]
  RqMove a _ s -> moves a ++ [TestFight | avMaybeLocked a] ++ [Switch i | not (avTrapped a), (i, m) <- zip [1 ..] (svMons s), not (mvActive m), not (fainted m)]
  where
    fainted m = case mvHealth m of
      Health Msg.HpFainted _ -> True
      _ -> False
    moves a = concat [withTera a i | (i, mv) <- zip [1 ..] (avMoves a), offered mv]
    withTera a i = Move i : [MoveTera i | isJust (avCanTerastallize a)]
    offered mv = case mv of
      RmSlot _ pp _ _ d -> d == Enabled && pp > 0
      _ -> True

-- | What @Side.choose@ does with a choice that the player's request offers (side.ts 740-770, 996-1004, 719-729), when 'Engine.Choice.isLegal' has refused it: the 'Rejection' (the
-- battle with the request updated as @updateRequestForPokemon@ leaves it, and the @|error|@ line), or 'Nothing' for a choice the request does not offer (an invalid choice).
--
-- * a switch out of a trap the request hides (@trapped@ is @'hidden'@: the request shows at most @maybeTrapped@): @Can't switch: The active Pokémon is trapped@, and the request
--   shows @trapped@ and no @maybeTrapped@;
-- * a move the request shows enabled but Imprison disables: @Can't move: <name>'s <move> is disabled@, the request shows that move disabled (with an empty @disabledSource@) and
--   no @maybeLocked@ (side.ts 861-868);
-- * @testfight@: no error line, and the request has no @maybeLocked@. @chooseMove@ recomputes the Pokemon's @maybeLocked@ from its @maybeDisabled@ at every call (@getMoveRequestData@,
--   pokemon.ts 1142), so the probe is answered again after a rejection that already took @maybeLocked@ out of the request; it is no probe (Showdown accepts it) for a Pokemon that is
--   hard-locked or must Struggle ('Engine.Turn.step' reads it as @move 1@ then).
rejection :: Dex -> Battle -> Player -> Choice -> Maybe Rejection
rejection dx b p c = case request b of
  Awaiting MoveRequest _ _ -> case c of
    Switch _ | offered -> Just (made (Just TrappedSwitch) (reqUpdated .|. reqTrappedNow))
    Move n | offered -> disabledMove n
    MoveTera n | offered -> disabledMove n
    TestFight | monMaybeDisabled am && not (hardLocked am) && not (mustStruggle b p) -> Just (made Nothing (reqUpdated .|. reqLockedGone))
    _ -> Nothing
  _ -> Nothing
  where
    am = activeMon p b
    offered = c `elem` offeredChoices (requestView dx b p)
    made err bits = Rejection p c err (modifyMon (activeActor p b) (setReqFlag bits True) b)
    -- the first slot of that move (side.ts 755-766 marks the first entry of `req.moves` with the id)
    disabledMove n = case SV.toList (monMoves am) of
      slots | n >= 1, n <= length slots ->
        let mv = msMove (slots !! (n - 1))
            first = length (takeWhile ((/= mv) . msMove) slots)
        in Just (made (Just (DisabledMove (activeOrig (sideOf p b)) mv)) (reqUpdated .|. reqLockedGone .|. reqSlotDisabled first))
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- JSON

-- | Showdown's JSON for a request, as a value (the recorded @requests@ and @rejected[].request@ are equal to it as values).
renderRequest :: Roster -> Dex -> RequestView -> Value
renderRequest r dx rq = case rq of
  RqNone -> Null
  RqWait s -> object ["wait" .= Bool True, "side" .= side s]
  RqTeamPreview s -> object ["teamPreview" .= Bool True, "side" .= side s]
  RqSwitch nc s -> object (["forceSwitch" .= Array (V.singleton (Bool True)), "side" .= side s] ++ ["noCancel" .= Bool True | nc])
  RqMove a upd s -> object (["active" .= Array (V.singleton (active a)), "side" .= side s] ++ ["update" .= Bool True | upd])
  where
    (.=) :: Key -> Value -> Pair
    k .= v = (k, v)
    str = String
    num :: Int -> Value
    num = Number . fromIntegral
    playerText P1 = "p1"
    playerText P2 = "p2"
    side s = object
      [ "name" .= str (piName (srInfo (Ro.sideOf (svPlayer s) r)))
      , "id" .= str (playerText (svPlayer s))
      , "pokemon" .= Array (V.fromList (map (mon (svPlayer s)) (svMons s)))
      ]
    mon p m = object
      [ "ident" .= str (playerText p <> ": " <> maybe ("#" <> T.pack (show (mvTeam m))) id (monName r p (mvTeam m)))
      , "details" .= str (detailsText dx (mvDetails m))
      , "condition" .= str (healthText (mvHealth m))
      , "active" .= Bool (mvActive m)
      , "stats" .= object ["atk" .= num (stAtk st), "def" .= num (stDef st), "spa" .= num (stSpa st), "spd" .= num (stSpd st), "spe" .= num (stSpe st)]
      , "moves" .= Array (V.fromList [str (mvId (moveData dx i)) | i <- mvMoves m])
      , "baseAbility" .= str (abilityId dx (mvBaseAbility m))
      , "item" .= str (if mvItem m == noItem then "" else itemId dx (mvItem m))
      , "pokeball" .= str "pokeball"
      , "ability" .= str (abilityId dx (mvAbility m))
      , "commanding" .= Bool False
      , "reviving" .= Bool (mvReviving m)
      , "teraType" .= str (typeName dx (mvTeraType m))
      , "terastallized" .= str (maybe "" (typeName dx) (mvTerastallized m))
      ]
      where
        st = mvStats m
    active a = object $
      ["moves" .= Array (V.fromList (map move (avMoves a)))]
        ++ ["trapped" .= Bool True | avTrapped a]
        ++ ["maybeTrapped" .= Bool True | avMaybeTrapped a]
        ++ ["maybeDisabled" .= Bool True | avMaybeDisabled a]
        ++ ["maybeLocked" .= Bool True | avMaybeLocked a]
        ++ ["canTerastallize" .= str (typeName dx t) | Just t <- [avCanTerastallize a]]
    move mv = case mv of
      RmSlot i pp mx tg d -> object $
        [ "move" .= str (moveName dx i), "id" .= str (mvId (moveData dx i)), "pp" .= num pp, "maxpp" .= num mx
        , "target" .= str (targetText tg), "disabled" .= Bool (d /= Enabled) ]
          ++ ["disabledSource" .= str "" | d == DisabledByRejection]
      RmLocked i -> object ["move" .= str (moveName dx i), "id" .= str (mvId (moveData dx i))]
      RmRecharge -> object ["move" .= str "Recharge", "id" .= str "recharge"]
      RmStruggle -> object ["move" .= str "Struggle", "id" .= str "struggle", "target" .= str "randomNormal", "disabled" .= Bool False]

-- | The request as a value of 'RequestView'. The roster gives each @ident@'s nickname its team index (the first member of that name not already taken: nicknames that
-- repeat are told apart by their order), so it must hold the player's own team.
parseRequest :: Roster -> Dex -> Value -> Either String RequestView
parseRequest r dx v0 = case v0 of
  Null -> Right RqNone
  Object o
    | Just _ <- KM.lookup "wait" o -> RqWait <$> (field "side" o >>= side)
    | Just _ <- KM.lookup "teamPreview" o -> RqTeamPreview <$> (field "side" o >>= side)
    | Just _ <- KM.lookup "forceSwitch" o -> RqSwitch (isJust (KM.lookup "noCancel" o)) <$> (field "side" o >>= side)
    | Just (Array as) <- KM.lookup "active" o, [a] <- V.toList as -> RqMove <$> active a <*> pure (isJust (KM.lookup "update" o)) <*> (field "side" o >>= side)
  _ -> Left "not a request"
  where
    field :: Key -> KM.KeyMap Value -> Either String Value
    field k o = maybe (Left ("missing " ++ K.toString k)) Right (KM.lookup k o)
    obj what v = case v of
      Object o -> Right o
      _ -> Left (what ++ ": not an object")
    arr what v = case v of
      Array xs -> Right (V.toList xs)
      _ -> Left (what ++ ": not an array")
    text what v = case v of
      String t -> Right t
      _ -> Left (what ++ ": not a string")
    int what v = case v of
      Number n | Just i <- toBoundedInteger n -> Right i
      _ -> Left (what ++ ": not an integer")
    bool what v = case v of
      Bool x -> Right x
      _ -> Left (what ++ ": not a boolean")
    flag k o = maybe (Right False) (bool (K.toString k)) (KM.lookup k o)
    side v = do
      o <- obj "side" v
      pid <- field "id" o >>= text "side id"
      p <- case pid of
        "p1" -> Right P1
        "p2" -> Right P2
        _ -> Left ("side id " ++ T.unpack pid)
      ms <- field "pokemon" o >>= arr "pokemon"
      mons <- goMons p [] ms
      pure (SideView p mons)
    goMons _ _ [] = Right []
    goMons p taken (m : rest) = do
      (mv, ix) <- mon p taken m
      (mv :) <$> goMons p (ix : taken) rest
    mon p taken v = do
      o <- obj "pokemon" v
      ident <- field "ident" o >>= text "ident"
      nick <- maybe (Left ("ident " ++ T.unpack ident)) Right (T.stripPrefix (if p == P1 then "p1: " else "p2: ") ident)
      let names = srMons (Ro.sideOf p r)
          cands = [i | i <- [0 .. V.length names - 1], Just nick == miName (names V.! i), i `notElem` taken]
      ix <- case cands of
        i : _ -> Right i
        [] -> Left ("no team member named " ++ T.unpack nick)
      details <- field "details" o >>= text "details" >>= parseDetails dx
      cond <- field "condition" o >>= text "condition" >>= parseHealth (newParseState (Msg.ForPlayer p) r) p
      act <- field "active" o >>= bool "active"
      st <- field "stats" o >>= obj "stats"
      let stat k = field k st >>= int (K.toString k)
      stats <- Stats <$> stat "atk" <*> stat "def" <*> stat "spa" <*> stat "spd" <*> stat "spe"
      mvs <- field "moves" o >>= arr "moves"
      moves <- forM mvs $ \x -> text "move id" x >>= \t -> maybe (Left ("move " ++ T.unpack t)) Right (lookupMoveIx dx t)
      ba <- field "baseAbility" o >>= text "baseAbility" >>= abilityIxOf
      itemT <- field "item" o >>= text "item"
      it <- if T.null itemT then Right noItem else maybe (Left ("item " ++ T.unpack itemT)) Right (lookupItemIx dx itemT)
      ab <- field "ability" o >>= text "ability" >>= abilityIxOf
      rev <- flag "reviving" o
      tt <- field "teraType" o >>= text "teraType" >>= typeOf
      tzT <- field "terastallized" o >>= text "terastallized"
      tz <- if T.null tzT then Right Nothing else Just <$> typeOf tzT
      pure (MonView ix details cond act stats moves ba it ab rev tt tz, ix)
    abilityIxOf t = maybe (Left ("ability " ++ T.unpack t)) Right (lookupAbilityIx dx t)
    typeOf t = maybe (Left ("type " ++ T.unpack t)) Right (typeIx dx t)
    active v = do
      o <- obj "active" v
      ms <- field "moves" o >>= arr "moves"
      moves <- traverse move ms
      tr <- flag "trapped" o
      mt <- flag "maybeTrapped" o
      md <- flag "maybeDisabled" o
      ml <- flag "maybeLocked" o
      ct <- case KM.lookup "canTerastallize" o of
        Just (String t) -> Just <$> typeOf t
        Just _ -> Left "canTerastallize"
        Nothing -> Right Nothing
      pure (ActiveView moves tr mt md ml ct)
    move v = do
      o <- obj "move" v
      i <- field "id" o >>= text "move id"
      case i of
        "recharge" -> Right RmRecharge
        "struggle" -> Right RmStruggle
        _ -> do
          ix <- maybe (Left ("move " ++ T.unpack i)) Right (lookupMoveIx dx i)
          case KM.lookup "pp" o of
            Nothing -> Right (RmLocked ix)
            Just ppv -> do
              pp <- int "pp" ppv
              mx <- field "maxpp" o >>= int "maxpp"
              tgT <- field "target" o >>= text "target"
              tg <- maybe (Left ("target " ++ T.unpack tgT)) Right (parseTarget tgT)
              dis <- field "disabled" o >>= bool "disabled"
              let src = isJust (KM.lookup "disabledSource" o)
              when (src && not dis) (Left "disabledSource on an enabled move")
              pure (RmSlot ix pp mx tg (if not dis then Enabled else if src then DisabledByRejection else Disabled))

-- ---------------------------------------------------------------------------
-- The error line

-- | The @|error|@ line Showdown sends for an update-carrying rejection (side.ts 529-539): @|error|[Unavailable choice] Can't switch: The active Pokémon is trapped@
-- or @|error|[Unavailable choice] Can't move: <nickname>'s <move> is disabled@.
renderChoiceError :: Roster -> Dex -> Player -> ChoiceError -> T.Text
renderChoiceError r dx p e = "|error|[Unavailable choice] " <> case e of
  TrappedSwitch -> "Can't switch: The active Pok\233mon is trapped"
  DisabledMove team mv -> "Can't move: " <> maybe ("#" <> T.pack (show team)) id (monName r p team) <> "'s " <> moveName dx mv <> " is disabled"
