{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the request each player is sent (view slice, lane v-f): the offered choices, the rejected-choice outcome, the JSON, and above all
-- the hidden-information rule: nothing in a player's 'RequestView' or 'offeredChoices' may depend on what Showdown does not tell that player.
-- The agreement with Showdown's own requests is the parity test's (every recorded request and rejection); these check the engine against itself on
-- battles no recording holds.
module Request (requestProps, requestCovered) where

import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as K
import Data.Bits (complement, xor, shiftR, (.&.))
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import Data.Word (Word64)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (mkSMGen)

import Engine
import Engine.Dex (Dex (..), SpeciesData (..), speciesData, supportedAbilities, supportedItems, supportedMoves, supportedSpecies)
import Engine.Request (parseRequest)
import Engine.State
import Engine.Team (SetSpec (ssName), teamSets)

-- ---------------------------------------------------------------------------
-- Properties

-- | The properties; @stat@ runs the ones with coverage statements until those are decided (the suite's @statistical@).
requestProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
requestProps dex n stat =
  [ ( fromString "the request offers every legal choice (but the moves of a Pokemon that must Struggle); each other offered choice is rejected without draws, messages or state change, the request then says so, and the side chooses again as before; a choice not offered is illegal"
    , stat (offeredAndRejected dex) )
  , ( fromString "a request renders to Showdown's JSON and parses back to itself, and no accepted move is written with a type or power (Hidden Power, Return, Frustration)"
    , withTests (fromIntegral n) (requestRoundTrip dex) )
  , ( fromString "hidden information: the foe's items, abilities, moves, stats, Tera type and bench never reach a player's request view or offered choices"
    , withTests (fromIntegral n) (foeHiddenFields dex) )
  , ( fromString "hidden information: two battles that differ in the foe's hidden ability and item give a player the same request view and offered choices at every point where that player has been told the same"
    , stat (toldTheSame dex) )
  ]

-- | The two properties with coverage statements, for the long tier's full count with the statements set aside.
requestCovered :: Dex -> [(String, Property)]
requestCovered dex = [("the offered and rejected choices", offeredAndRejected dex), ("the foe's hidden ability and item", toldTheSame dex)]

-- ---------------------------------------------------------------------------
-- Teams

-- | Teams for the request properties: one to four sets whose moves come from a short kit, so that the foe's Imprison meets the moves its foe has, over the
-- species the request reads (the holders of the three trapping abilities, Steel, Ghost and Flying types for the Magnet Pull and Arena Trap conditions, Ditto and
-- Mew for Transform, Zoroark for Illusion), the items that matter to it (Shed Shell, a Choice item) and the moves that lock (Outrage, Hyper Beam, Solar Beam).
genRequestTeams :: Dex -> Gen (Team, Team)
genRequestTeams dx = (,) <$> genTeamOf dx kit <*> genTeamOf dx kit
  where
    kit = [m | m <- ["imprison", "imprison", "imprison", "protect", "splash", "tackle", "swordsdance", "recover", "outrage", "hyperbeam", "solarbeam", "transform", "uturn", "reflecttype", "taunt"], m `elem` supportedMoves dx]

-- | A team of one to four sets with moves from the kit and any ability and item (a species' own ability three times in five).
genTeamOf :: Dex -> [T.Text] -> Gen Team
genTeamOf dx kit = do
  k <- Gen.int (Range.linear 1 4)
  sets <- Gen.list (Range.singleton k) (genSetOf dx kit)
  pure (teamFrom dx sets)

teamFrom :: Dex -> [Value] -> Team
teamFrom dx sets = either (\e -> error ("the request properties' team was rejected: " ++ e)) id (parseTeam dx (Array (V.fromList sets)))

genSetOf :: Dex -> [T.Text] -> Gen Value
genSetOf dx kit = do
  sp <- Gen.frequency [(5, Gen.element [s | s <- requestSpecies, s `elem` supportedSpecies dx]), (3, Gen.element (supportedSpecies dx))]
  ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.element kit)
  ab <- Gen.frequency [(3, Gen.element (ownAbilities dx sp)), (3, Gen.element (trapperOf dx sp ++ ownAbilities dx sp)), (1, Gen.element (supportedAbilities dx))]
  it <- Gen.frequency [(3, Gen.element ["", "shedshell", "choicescarf", "leftovers"]), (1, Gen.element (supportedItems dx))]
  tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
  nat <- Gen.element (M.keys (dxNatureIx dx))
  pure (object ["species" .= sp, "teraType" .= tera, "moves" .= ms, "nature" .= nat, "level" .= (100 :: Int), "ability" .= ab, "item" .= it
               , "evs" .= object [K.fromText k .= (0 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]]])

requestSpecies :: [T.Text]
requestSpecies =
  ["ditto", "mew", "zoroark", "magnezone", "magneton", "probopass", "dugtrio", "gothitelle", "skarmory", "corviknight", "gengar", "ferrothorn", "excadrill", "klefki", "dragapult", "gliscor"]

trapAbilities :: [T.Text]
trapAbilities = ["shadowtag", "arenatrap", "magnetpull"]

speciesOf :: Dex -> T.Text -> SpeciesData
speciesOf dx s = maybe (error ("no species " ++ T.unpack s)) (speciesData dx) (M.lookup s (dxSpeciesIx dx))

-- | The trapping abilities among a species' own.
trapperOf :: Dex -> T.Text -> [T.Text]
trapperOf dx sp = [a | (_, a) <- spAbilitySlots (speciesOf dx sp), a `elem` trapAbilities, a `elem` supportedAbilities dx]

-- | A species' own abilities that the engine accepts (the ids of its slots).
ownAbilities :: Dex -> T.Text -> [T.Text]
ownAbilities dx sp = case [a | (_, a) <- spAbilitySlots (speciesOf dx sp), a `elem` supportedAbilities dx] of
  [] -> supportedAbilities dx
  as -> as

-- ---------------------------------------------------------------------------
-- Playouts

-- | The decision points of a random playout of at most 'cap' steps: the battle at each, from team preview on.
points :: Dex -> Int -> Team -> Team -> Sample [Battle]
points dx cap t1 t2 = newBattle dx gen9ou t1 t2 >>= go (0 :: Int)
  where
    go i b
      | i > cap = pure [b]
      | otherwise = case request b of
          Finished _ -> pure [b]
          Awaiting _ a1 a2 -> do
            cs <- (,) <$> pick b P1 a1 <*> pick b P2 a2
            r <- step dx b cs
            case r of
              Right b' -> (b :) <$> go (i + 1) b'
              Left _ -> pure [b]
    pick _ _ False = pure Nothing
    pick b p True = do
      let cs = legalChoices b p
      j <- roll 0 (length cs)
      pure (case drop j cs of (c : _) -> Just c; [] -> Nothing)

-- | The input that has side @p@ choose @c@ and the other side, if asked, choose its first legal choice.
inputFor :: Battle -> Player -> Choice -> (Maybe Choice, Maybe Choice)
inputFor b p c = case p of
  P1 -> (Just c, other' P2)
  P2 -> (other' P1, Just c)
  where
    other' q = case request b of
      Awaiting _ a1 a2 | (if q == P1 then a1 else a2) -> listToMaybe' (legalChoices b q)
      _ -> Nothing
    listToMaybe' xs = case xs of x : _ -> Just x; [] -> Nothing

-- | A 'MonadChance' that counts its draws, and a 'MonadLog' that counts its messages.
newtype Meter a = Meter (State (Int, Int) a)

instance Functor Meter where fmap f (Meter m) = Meter (fmap f m)
instance Applicative Meter where
  pure = Meter . pure
  Meter f <*> Meter x = Meter (f <*> x)
instance Monad Meter where Meter m >>= k = Meter (m >>= \a -> let Meter m' = k a in m')
instance MonadChance Meter where roll lo _ = Meter (modify' (\(d, e) -> (d + 1, e)) >> pure lo)
instance MonadLog Meter where emit _ = Meter (modify' (\(d, e) -> (d, e + 1)))

-- | The result of a computation with the number of draws and of messages it made.
metered :: Meter a -> (a, (Int, Int))
metered (Meter m) = runState m (0, 0)

-- ---------------------------------------------------------------------------
-- The offered choices and the rejections

offeredAndRejected :: Dex -> Property
offeredAndRejected dex = property $ do
  (t1, t2) <- forAll (genRequestTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  let bs = fst (runSample (mkSMGen seed) (points dex 400 t1 t2))
  annotate ("decision points: " ++ show (length bs))
  let report = concatMap (checkPoint dex seed) bs
  case report of
    (e : _) -> footnote e >> failure
    [] -> success
  let rejections = sum [length (rejectable dex b p) | b <- bs, p <- [P1, P2]]
  cover 10 "some offered choice was rejected" (rejections > 0)
  cover 5 "a switch out of a hidden trap was offered" (or [TrappedSwitch' `elem` kinds dex b p | b <- bs, p <- [P1, P2]])
  cover 2 "a move that Imprison disables was offered" (or [DisabledMove' `elem` kinds dex b p | b <- bs, p <- [P1, P2]])
  cover 5 "a testfight was offered" (or [TestFight `elem` offeredChoices (requestView dex b p) | b <- bs, p <- [P1, P2]])

data RejKind = TrappedSwitch' | DisabledMove'
  deriving (Eq)

-- | The offered choices that are not legal, except the probe.
rejectable :: Dex -> Battle -> Player -> [Choice]
rejectable dex b p = [c | c <- offeredChoices (requestView dex b p), c /= TestFight, c `notElem` legalChoices b p]

kinds :: Dex -> Battle -> Player -> [RejKind]
kinds dex b p = [case c of Switch _ -> TrappedSwitch'; _ -> DisabledMove' | c <- rejectable dex b p]

-- | The checks at one decision point, for both players: the empty list when they hold.
checkPoint :: Dex -> Word64 -> Battle -> [String]
checkPoint dex seed b = concatMap one [P1, P2]
  where
    one p = concat
      [ [ "legal choice " ++ show c ++ " of " ++ show p ++ " is not offered: " ++ show off
        | c <- legal, c `notElem` off
        -- a Pokemon that must Struggle takes every `move N` as Struggle, however the request shows the slot (side.ts 719-728)
        , not (mustStruggle b p && isMove c) ]
      , [ show p ++ ": offered choices have a duplicate: " ++ show off | length (nub off) /= length off ]
      , concat [rejectionChecks p c | c <- off, c `notElem` legal, c /= TestFight]
      , probeChecks p
      -- a Pokemon that must Struggle: a Tera variant is Struggle without a Terastallization (side.ts 706-716), the same step as the plain choice
      , [ show p ++ ": " ++ show c ++ " of a Pokemon that must Struggle goes differently from the plain choice"
        | asked p, mustStruggle b p, MoveTera i <- legal, c <- [MoveTera i]
        , fst (runSample (mkSMGen seed) (step dex b (inputFor b p c))) /= fst (runSample (mkSMGen seed) (step dex b (inputFor b p (Move i)))) ]
      , [ show p ++ ": " ++ show c ++ " is neither offered nor legal yet not illegal: " ++ show r
        | c <- [Move 0, Move 9, MoveTera 9, Switch 0, Switch 9], c `notElem` off, c `notElem` legal, asked p
        , r <- [fst (runSample (mkSMGen seed) (step dex b (inputFor b p c)))], not (isIllegal p c r) ]
      ]
      where
        rv = requestView dex b p
        off = offeredChoices rv
        legal = legalChoices b p
    asked p = case request b of Awaiting _ a1 a2 -> if p == P1 then a1 else a2; Finished _ -> False
    isMove c = case c of Move _ -> True; MoveTera _ -> True; _ -> False
    isIllegal p c r = case r of Left (IllegalChoice q d) -> q == p && d == c; _ -> False
    stepOn bb p c = metered (runLoggedMeter (step dex bb (inputFor bb p c)))
    -- Meter has no Logged wrapper: its 'emit' counts the messages directly
    runLoggedMeter m = m
    -- an offered choice that is not legal: the outcome, then what the request says, then that the side's choice goes on as before
    rejectionChecks p c = case stepOn b p c of
      (Left (ChoiceRejected r), (draws, msgs))
        | rejPlayer r /= p || rejChoice r /= c -> [show p ++ " " ++ show c ++ ": rejected as " ++ show (rejPlayer r, rejChoice r)]
        | draws /= 0 -> [show p ++ " " ++ show c ++ ": the rejection drew " ++ show draws]
        | msgs /= 0 -> [show p ++ " " ++ show c ++ ": the rejection emitted " ++ show msgs ++ " message(s)"]
        | clearUpdates (rejBattle r) /= b -> [show p ++ " " ++ show c ++ ": the rejection changed more than the request"]
        | legalChoices (rejBattle r) p /= legalChoices b p -> [show p ++ " " ++ show c ++ ": the rejection changed the legal choices"]
        | c `elem` offeredChoices (requestView dex (rejBattle r) p) -> [show p ++ " " ++ show c ++ ": the updated request still offers it"]
        | any (`notElem` offeredChoices (requestView dex b p)) (offeredChoices (requestView dex (rejBattle r) p)) -> [show p ++ " " ++ show c ++ ": the updated request offers more"]
        | otherwise ->
            -- the side chooses again, the battle goes on as if nothing had been asked: the same step from the updated battle as from the original
            let rb = rejBattle r
                cs = inputFor b p (case legalChoices b p of x : _ -> x; [] -> c)
                after bb = fst (runSample (mkSMGen seed) (step dex bb cs))
            in [show p ++ " " ++ show c ++ ": a legal choice after the rejection goes differently" | after rb /= after b]
              -- and the rest of what it offers is rejected in turn, one by one, until the request offers only what is legal
              ++ drain p rb
      (res, _) -> [show p ++ " " ++ show c ++ " is offered, not legal, and was answered " ++ shortRes res]
    shortRes res = case res of
      Left (ChoiceRejected _) -> "a rejection"
      Left e -> show e
      Right _ -> "success"
    -- successive rejections: each offered, not legal choice of the updated request is rejected, until none is left; the updated request then offers exactly the legal
    -- choices (the probe, which only takes @maybeLocked@ away, aside)
    drain p bb =
      case [c | c <- offeredChoices (requestView dex bb p), c /= TestFight, c `notElem` legalChoices bb p] of
        [] -> let offered = filter (/= TestFight) (offeredChoices (requestView dex bb p))
              in [show p ++ ": after every rejection the request offers " ++ show offered ++ " but the legal choices are " ++ show (legalChoices bb p)
                 | not (all (`elem` legalChoices bb p) offered && all (`elem` offered) [c | c <- legalChoices bb p, not (mustStruggle bb p && isMove c)])]
        c : _ -> case stepOn bb p c of
          (Left (ChoiceRejected r), (0, 0)) -> drain p (rejBattle r)
          (res, _) -> [show p ++ " " ++ show c ++ " (a later rejection) was answered " ++ shortRes res]
    -- the probe: offered exactly when the request says @maybeLocked@; answered with a silent rejection whose request no longer says it, unless the Pokemon must
    -- Struggle or is locked, which Showdown accepts as a move
    probeChecks p
      | not (asked p) = []
      | TestFight `elem` off = case stepOn b p TestFight of
          (Left (ChoiceRejected r), (0, 0))
            | isJust (rejError r) -> [show p ++ ": the probe has an error line"]
            | TestFight `elem` offeredChoices (requestView dex (rejBattle r) p) -> [show p ++ ": the probe is still offered after it"]
            | otherwise -> []
          (Right _, _) | mustStruggle b p -> []
          (res, _) -> [show p ++ ": the probe was answered " ++ shortRes res]
      | otherwise = []
      where
        off = offeredChoices (requestView dex b p)

clearUpdates :: Battle -> Battle
clearUpdates b = foldr clear b [P1, P2]
  where clear p = modifyMon (activeActor p b) (\m -> m {monTurn = modReq (.&. complement reqUpdateBits) (monTurn m)})

-- ---------------------------------------------------------------------------
-- JSON

requestRoundTrip :: Dex -> Property
requestRoundTrip dex = property $ do
  (t1, t2) <- forAll (genRequestTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  let bs = fst (runSample (mkSMGen seed) (points dex 200 t1 t2))
      roster = mkRoster dex gen9ou (PlayerInfo "P1" "" "", t1) (PlayerInfo "P2" "" "", t2)
      names t = [ssName s | s <- teamSets t]
      distinct t = length (nub (names t)) == length (names t)
  assert (all (`notElem` ["hiddenpower", "return", "frustration"]) (supportedMoves dex))
  let bad = [ (p, rv, back) | b <- bs, p <- [P1, P2], let rv = requestView dex b p
            , let back = parseRequest roster dex (renderRequest roster dex rv)
            , distinct (if p == P1 then t1 else t2), back /= Right rv ]
  case bad of
    (p, rv, back) : _ -> footnote (show p ++ ": " ++ show rv ++ "\n  parsed back as " ++ show back) >> failure
    [] -> success
  -- a rejection line names the Pokemon and the move as the roster and the dex do
  let lines' = [ renderChoiceError roster dex P1 (DisabledMove 0 0), renderChoiceError roster dex P1 TrappedSwitch ]
  assert (all (T.isPrefixOf "|error|[Unavailable choice] Can't ") lines')

-- ---------------------------------------------------------------------------
-- Hidden information

-- | The foe's hidden fields change: a decision point of a random playout, with every Pokemon of the other side given another item, ability, moves and PP, stats, Tera
-- type (while it has not Terastallized), and (for a Pokemon on the bench, whose HP nobody was told) another HP. What is left alone is what the
-- player is told: species, level, gender, status, boosts, volatiles, whether it is fainted, and the active one's HP (the player is told it as a percentage). The request
-- view and the offered choices must not change, for either player (the other player's own request is the one of its own side, so it changes with its own fields:
-- only the view of the player whose foe it is, is compared).
foeHiddenFields :: Dex -> Property
foeHiddenFields dex = property $ do
  (t1, t2) <- forAll (genRequestTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  pick <- forAll (Gen.int (Range.linear 0 400))
  muts <- forAll (Gen.list (Range.singleton 6) (genMutation dex))
  let bs = fst (runSample (mkSMGen seed) (points dex 400 t1 t2))
      b = bs !! (pick `mod` length bs)
  mapM_ (\p -> do
          let b' = mutateFoe dex muts p b
              rv = requestView dex b p
              rv' = requestView dex b' p
          rv === rv'
          offeredChoices rv === offeredChoices rv') [P1, P2]

data Mutation = Mutation
  { muItem :: Int
  , muAbility :: Int
  , muMoves :: [Int]
  , muPP :: Int
  , muStat :: Int
  , muTera :: Int
  , muHpPart :: Int
  }
  deriving (Show)

genMutation :: Dex -> Gen Mutation
genMutation dx = Mutation
  <$> Gen.int (Range.linear (-1) (V.length (dxItems dx) - 1))
  -- (not Neutralizing Gas: it announces itself when it comes in, so a holder that was never announced is a state no battle reaches; its gas would silence the foe species'
  -- trapper in the player's `maybeTrapped` without any line telling the player)
  <*> Gen.filter (/= dxAbNeutralizinggas dx) (Gen.int (Range.linear 0 (V.length (dxAbilities dx) - 1)))
  <*> Gen.list (Range.singleton 4) (Gen.int (Range.linear 0 (V.length (dxMoves dx) - 1)))
  <*> Gen.int (Range.linear 1 40)
  <*> Gen.int (Range.linear 1 400)
  <*> Gen.int (Range.linear 0 (typeCountOf dx - 1))
  <*> Gen.int (Range.linear 1 100)
  where
    typeCountOf d = V.length (dxTypeNames d)

-- | The other side of @p@, its hidden fields replaced.
mutateFoe :: Dex -> [Mutation] -> Player -> Battle -> Battle
mutateFoe dex muts p = modifySide foe (\s -> s {sMons = SV.imap mut (sMons s)})
  where
    foe = other p
    mut i m = case drop i muts of
      mu : _ -> mutateMon dex mu m
      [] -> m

mutateMon :: Dex -> Mutation -> Mon -> Mon
mutateMon dx mu m = m
  { monItem = muItem mu
  -- (a Neutralizing Gas holder keeps its ability: the gas announced itself when it came in, so it is not hidden, and taking it away would bring back the player's own
  -- Pokemon's ability, which the species loop of `maybeTrapped` reads: battle.ts 619, a victim whose ability is ignored gets nothing from it)
  , monAbility = if gas then monAbility m else muAbility mu
  , monBaseAbility = if gas then monBaseAbility m else muAbility mu
  , monMoves = SV.fromList [MoveSlot mv (muPP mu) (muPP mu) (msDisabled s) False | (mv, s) <- zip (muMoves mu) (SV.toList (monMoves m))]
  , monStats = (monStats m) {stAtk = muStat mu}
  , monBaseStoredStats = (monBaseStoredStats m) {stAtk = muStat mu}
  , monTeraType = if monTerastallized m then monTeraType m else muTera mu
  , monHp = if monActive m || monHp m <= 0 then monHp m else 1 + (muHpPart mu * monMaxHp m `div` 101) `min` (monMaxHp m - 1)
  }
  where gas = monAbility m == dxAbNeutralizinggas dx

-- | Two battles that differ in what the foe's request would reveal only if Showdown leaked it: the foe's hidden ability and its item. They are played in
-- lockstep with the same choices (both sides choose among the choices that both battles accept, so neither player is ever told "no" in one and not in the
-- other); the player's 'RequestView' and 'offeredChoices' must agree at every point at which the player's channel has so far shown the same lines in both. (When the
-- lines differ the player has been told something different, and the views may differ: the comparison stops there.)
--
-- How the differences are chosen: the foe's sets are of species that can hold a trapping ability (Magnet Pull, Arena Trap, Shadow Tag: the three places where
-- the foe's ability reaches a request at all, through @maybeTrapped@), with an ability drawn from the species' own list and another drawn from the same list,
-- so the two battles are two possibilities of the same public species; its items are drawn from the ones that do nothing visible (none, Focus Sash, Shed Shell,
-- Leftovers while undamaged), and its moves are status moves, so that the lines stay the same for long. The abilities exclude Arena Trap and Shadow Tag: gen9ou bans
-- them, and Showdown's request then tells a player that one is across (its loop over the foe species' abilities skips a banned one, so only the actual ability raises
-- @maybeTrapped@), a leak no format-legal team can cause, mirrored here. Magnet Pull, which the format allows, must not leak: a Steel-type player sees @maybeTrapped@ whether
-- the foe's ability is Magnet Pull or its Sturdy.
toldTheSame :: Dex -> Property
toldTheSame dex = property $ do
  mine <- forAll (genTeamOf dex statusKit)
  foes <- forAll (Gen.list (Range.linear 1 3) ((,,,,) <$> Gen.frequency [(4, Gen.element (magnetPullSpecies dex)), (1, Gen.element (trapSpecies dex))] <*> Gen.int (Range.linear 0 7) <*> Gen.int (Range.linear 0 7) <*> Gen.element inertItems <*> Gen.element inertItems))
  moves <- forAll (Gen.list (Range.singleton (length foes)) (nub <$> Gen.list (Range.linear 1 3) (Gen.element statusKit)))
  seed <- forAll (Gen.word64 Range.linearBounded)
  let abilityChoices sp = case [a | (_, a) <- spAbilitySlots (speciesOf dex sp), a `notElem` ["arenatrap", "shadowtag"], a `elem` supportedAbilities dex] of
        [] -> ["pressure"]
        as -> as
      nth xs i = xs !! (i `mod` length xs)
      foeTeam which = teamFrom dex
        [ plainSet sp ms (nth (abilityChoices sp) (if which then a else b)) (if which then i1 else i2)
        | ((sp, a, b, i1, i2), ms) <- zip foes moves ]
      outcome = lockstep dex seed mine (foeTeam True) (foeTeam False)
      disagreements = [msg | Left msg <- outcome]
  annotate ("points compared: " ++ show (length outcome))
  case disagreements of
    msg : _ -> footnote msg >> failure
    [] -> success
  cover 30 "at least ten points were compared" (length outcome >= 10)
  cover 3 "a compared view had maybeTrapped" (or [m | Right m <- outcome])
  where
    statusKit = [m | m <- ["imprison", "protect", "splash", "swordsdance", "recover", "transform", "reflecttype", "substitute", "taunt", "encore", "agility", "calmmind", "bulkup"], m `elem` supportedMoves dex]
    inertItems = ["", "focussash", "shedshell", "leftovers"]

-- | A set with the given species, moves, ability and item, and Hardy, level 100, no EVs.
plainSet :: T.Text -> [T.Text] -> T.Text -> T.Text -> Value
plainSet sp ms ab it = object
  [ "species" .= sp, "teraType" .= ("Normal" :: T.Text), "moves" .= ms, "nature" .= ("Hardy" :: T.Text), "level" .= (100 :: Int), "ability" .= ab, "item" .= it
  , "evs" .= object [K.fromText k .= (0 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]] ]

-- | The species with Magnet Pull among their abilities: the one trapper gen9ou allows, whose request must not tell a Steel-type player more than its species does.
magnetPullSpecies :: Dex -> [T.Text]
magnetPullSpecies dex = [s | s <- supportedSpecies dex, any ((== "magnetpull") . snd) (spAbilitySlots (speciesOf dex s))]

-- | The foe species that the property draws: those whose own abilities include a trapper the engine accepts.
trapSpecies :: Dex -> [T.Text]
trapSpecies dex = [s | s <- supportedSpecies dex, any ((`elem` trapAbilities) . snd) (spAbilitySlots (speciesOf dex s))]

-- | The two battles side by side from team preview, choosing the same, at each point: a failure (the views of the first player differ although its channel is the same
-- so far) or, for a point compared and equal, whether the view says @maybeTrapped@. The list ends where the channels first differ, or the choices stop being accepted by both,
-- or the battle ends.
lockstep :: Dex -> Word64 -> Team -> Team -> Team -> [Either String Bool]
lockstep dex seed mine foeA foeB = go (0 :: Int) gA0 gB0 bA0 bB0 (project' mA0) (project' mB0)
  where
    start t g = let (((b, ms), g')) = runSample g (runLogged (const 0) (newBattle dex gen9ou mine t)) in (b, ms, g')
    (bA0, mA0, gA0) = start foeA (mkSMGen seed)
    (bB0, mB0, gB0) = start foeB (mkSMGen seed)
    project' = projectChannel (ForPlayer P1)
    go i gA gB bA bB logA logB
      | i > 300 = []
      | logA /= logB = []
      -- The one thing a request tells that no log line does: a Pokemon's current ability, which Transform and Imposter copy from the foe (side.pokemon's `ability`, pokemon.ts
      -- getSwitchRequestData). The player has been told it by the request itself, so the views may differ from there on and the comparison stops.
      | ownAbilitiesIn bA /= ownAbilitiesIn bB = []
      | requestOf bA /= requestOf bB = [Left ("the two battles are at different requests: " ++ show (request bA) ++ " and " ++ show (request bB))]
      | otherwise =
          let rvA = requestView dex bA P1
              rvB = requestView dex bB P1
              here
                | rvA /= rvB = Left ("the player's request differs although it has been told the same (step " ++ show i ++ "):\n  " ++ show rvA ++ "\n  " ++ show rvB ++ "\n  the player's channel so far: " ++ show logA)
                | offeredChoices rvA /= offeredChoices rvB = Left ("the offered choices differ: " ++ show (offeredChoices rvA) ++ " and " ++ show (offeredChoices rvB))
                | otherwise = Right (maybeTrappedIn rvA)
          in case (here, request bA) of
               (Left e, _) -> [Left e]
               (_, Finished _) -> [here]
               (_, Awaiting _ a1 a2) ->
                 case (choice P1 a1 i bA bB, choice P2 a2 i bA bB) of
                   (Just c1, Just c2) ->
                     let ((rA, msA), gA') = runSample gA (runLogged (const 0) (step dex bA (c1, c2)))
                         ((rB, msB), gB') = runSample gB (runLogged (const 0) (step dex bB (c1, c2)))
                     in case (rA, rB) of
                          (Right bA', Right bB') -> here : go (i + 1) gA' gB' bA' bB' (logA ++ project' msA) (logB ++ project' msB)
                          _ -> [here]
                   _ -> [here]
    requestOf = request
    ownAbilitiesIn b = [monAbility m | m <- SV.toList (sMons (bP1 b))]
    -- a choice both battles accept, picked by a hash of the seed and the step; none when no choice is common (or the side is not asked)
    choice _ False _ _ _ = Just Nothing
    choice p True i bA bB = case [c | c <- legalChoices bA p, c `elem` legalChoices bB p] of
      [] -> Nothing
      cs -> Just (Just (cs !! (fromIntegral (mix seed (fromIntegral i * 2 + (if p == P1 then 0 else 1))) `mod` length cs)))
    maybeTrappedIn rv = case rv of
      RqMove a _ _ -> avMaybeTrapped a
      _ -> False

-- | A cheap mixing of two words (splitmix's finaliser), for choices that must not depend on how many draws a battle made.
mix :: Word64 -> Word64 -> Word64
mix a b = let x = (a `xor` (b * 0x9e3779b97f4a7c15)) in let y = (x `xor` (x `shiftR` 30)) * 0xbf58476d1ce4e5b9 in y `xor` (y `shiftR` 27)
