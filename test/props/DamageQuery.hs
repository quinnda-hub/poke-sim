{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the damage query ('damageQuery'): its answer against the engine's own hit, and its invariants.
--
-- The reference for the numbers is the engine's real hit ('Engine.Turn.runMove' on the same decision point, with the draws the query assumed), which the
-- parity test checks against Showdown; nothing here is a hand-written expected damage.
module DamageQuery (damageProps, damageCovered, Where (..), teamsGen, genPointWith, genCells, genReplacements, ownSetJson) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Key (fromText)
import Data.Bits (shiftR)
import Data.List (find, nub)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Read (readMaybe)
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (SMGen, mkSMGen, nextWord64)

import Engine
import Engine.Damage (hasAbilityByName, hasItemByName, monTypes, moveTypeMod)
import Engine.DamageQuery (DamageRange (..), damageRange, damageRangeAt, hypotheticalSwitch, replaceSets)
import Engine.Team (SetSpec (..), teamSets)
import Engine.Dex (Dex (..), MoveData (..), SpeciesData (..), abilityId, itemId, moveData, speciesData, supportedAbilities, supportedItems, supportedMoves, supportedSpecies)
import Engine.Emit (identOf)
import Engine.Event (CondId (..))
import Engine.Rule (MoveRule (..))
import Engine.State
import qualified Engine.Monad as EM
import Engine.Turn (runMove, terastallize)
import Playout (advanceWhile, genLockTeams, genOneOffTeamsWith, genPivotTeams, genStatTeams, genTeams, genTeams10d, startBattle)

-- | The properties; @stat@ runs the ones with coverage statements until those are decided (the suite's @statistical@).
damageProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
damageProps dex n stat =
  [ ( fromString "the damage query agrees with a real hit: with the crit and roll draws it assumed, the target loses min(the query's entry, its HP), and an immune or damage-free answer deals no damage"
    , stat (agreesWithRealHit dex) )
  , ( fromString "the damage query's rolls never increase along the roll draw, a crit is at least a plain hit unless the crit chance is certain, a status move deals none, and it is invalid exactly when its conditions fail"
    , withTests (fromIntegral n) (queryInvariants dex) )
  , ( fromString "the damage range is entries 0 and 15 of the damage query's rolls, with the same outcome otherwise"
    , withTests (fromIntegral n) (rangeIsEndsOfRolls dex) )
  , ( fromString "damage batch: the cells of the two active Pokemon at a move request, with no set replaced, are the damage range (and entries 0 and 15 of the damage query's rolls)"
    , withTests (fromIntegral n) (batchActivePairIsRange dex) )
  , ( fromString "damage batch: a Pokemon on the bench that the foe's move then hits after a real switch to it takes the damage of its cell (the roll pinned), where the turn draws nothing else before the roll"
    , stat (benchTargetRealHit dex) )
  , ( fromString "damage batch: a bench Pokemon's cell is the damage range of its side's next move request after a real switch to it, where the turn changed nothing the formula reads"
    , stat (benchAttackerNextTurn dex) )
  , ( fromString "damage batch: replacing a side by its own sets (as the battle holds them now) changes no cell, at every request kind"
    , withTests (fromIntegral n) (ownSetsChangeNothing dex) )
  , ( fromString "damage batch: at team preview a side with replaced sets answers as a fresh battle built from the replacement teams (same species, genders and seed)"
    , withTests (fromIntegral n) (replacedIsFreshAtPreview dex) )
  , ( fromString "damage batch: at every request kind (replaced sets too) it is total, a row has lowest <= highest and zeros outside the statuses with damage, a status move is none, a bad index, slot, fainted Pokemon or finished battle or wrong-sized team is invalid, and the rows are the cells asked one at a time"
    , withTests (fromIntegral n) (batchInvariants dex) )
  , ( fromString "damage batch: every cell is the damage range of the state the engine's switch builds from the replaced battle ('hypotheticalSwitch'), or of the stand-in state when that switch would draw, which is the Pokemon placed in the active slots with no event run"
    , stat (batchIsSwitchedRange dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
damageCovered :: Dex -> [(String, Property)]
damageCovered dex =
  [ ("the damage query against a real hit", agreesWithRealHit dex)
  , ("the damage batch against a real switch and hit", benchTargetRealHit dex)
  , ("the damage batch of a bench attacker against the next move request", benchAttackerNextTurn dex)
  , ("the damage batch against the state the engine's switch builds", batchIsSwitchedRange dex) ]

-- ---------------------------------------------------------------------------
-- A chance monad that draws from a seeded generator and overrides chosen draws

data PinState = PinState
  { pinGen :: SMGen
  , pinIx :: !Int
  , pinOver :: M.Map Int Int
  , pinSeen :: [(Int, Int, Int)]
  -- ^ every draw so far, newest first: low, high, result
  }

-- | Draws as the sampling interpreter does, from the seed; the draws whose index is in the override map answer the value in it instead (the generator still
-- advances, so the draws that follow are the ones of the run that overrides nothing).
newtype Pin a = Pin (State PinState a)

instance Functor Pin where
  fmap f (Pin m) = Pin (fmap f m)

instance Applicative Pin where
  pure = Pin . pure
  Pin f <*> Pin a = Pin (f <*> a)

instance Monad Pin where
  Pin m >>= f = Pin (m >>= \a -> let Pin r = f a in r)

instance MonadChance Pin where
  roll lo hi = Pin $ state $ \s ->
    let (w, g') = nextWord64 (pinGen s)
        r0 = lo + fromIntegral (((w `shiftR` 32) * fromIntegral (hi - lo)) `shiftR` 32)
        r = M.findWithDefault r0 (pinIx s) (pinOver s)
    in (r, s {pinGen = g', pinIx = pinIx s + 1, pinSeen = (lo, hi, r) : pinSeen s})

instance MonadLog Pin where
  emit _ = pure ()

-- | Run from a seed with overrides; the result and the draws made, in order.
runPin :: M.Map Int Int -> SMGen -> Pin a -> (a, [(Int, Int, Int)])
runPin over g (Pin m) = case runState m (PinState g 0 over []) of (a, s) -> (a, reverse (pinSeen s))

-- ---------------------------------------------------------------------------
-- The decision points

-- | A battle at a decision point where both players choose a move, after at least one step, or 'Nothing' if the battle ended first.
genMovePoint :: Dex -> PropertyT IO (Maybe Battle)
genMovePoint dex = do
  -- the usual teams, teams of the moves that lock or charge, and teams of the moves a damage query handles specially (willCrit, selfdestruct, a draw of its own)
  (t1, t2) <- forAll (Gen.frequency [(4, genTeams dex), (1, genLockTeams dex), (1, genOneOffTeamsWith queryKit dex)])
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 1 16))
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps isMovePoint)))
  pure (if isMovePoint b0 then Just b0 else Nothing)

queryKit :: [T.Text]
queryKit = ["present", "ficklebeam", "meteorbeam", "electroshot", "solarbeam", "phantomforce", "dive", "flowertrick", "surgingstrikes", "explosion", "mistyexplosion", "bellydrum"]

isMovePoint :: Battle -> Bool
isMovePoint b = request b == Awaiting MoveRequest True True

-- | The game's own conditions of the query, restated from the request and the choices the engine offers (not from the query's code).
conditionsHold :: Battle -> Player -> Int -> Bool -> Bool
conditionsHold b p slot tera =
  isMovePoint b
    && all (\q -> sHasActive (sideOf q b) && not (monFainted (activeMon q b)) && monHp (activeMon q b) > 0) [P1, P2]
    && slot >= 0 && slot < SV.length (monMoves (activeMon p b))
    && (not tera || canTera)
  where
    -- the request offers a Tera variant of some move, and the Pokemon neither Struggles nor is locked
    canTera = any isTeraChoice (legalChoices b p) && not (mustStruggle b p)
    isTeraChoice c = case c of MoveTera _ -> True; _ -> False

-- ---------------------------------------------------------------------------
-- Agreement with a real hit

-- | The messages of the real use after the user's @|move|@ line that report damage to the target from the move itself: a @-damage@ line with no @[from]@.
moveDamageLines :: Ident -> [Msg] -> [Health]
moveDamageLines target msgs = [h | MDamage i h tags <- afterMove, i == target, null [() | TFrom _ <- tags]]
  where afterMove = drop 1 (dropWhile (not . isMoveLine) msgs)
        isMoveLine m = case m of MMove {} -> True; _ -> False

hpOfHealth :: Health -> Int
hpOfHealth (Health s _) = case s of
  HpExact hp _ -> hp
  _ -> 0

-- | What a case of "the damage query agrees with a real hit" turned out to be, for the coverage statements.
data Flags = Flags
  { fLanded :: Bool
  , fCritHit :: Bool
  , fSuper :: Bool
  , fResisted :: Bool
  , fStab :: Bool
  , fTera :: Bool
  , fCharge :: Bool
  -- ^ the real use charged first and the hit checked is the second turn's
  , fReason :: Maybe String
  -- ^ the named reason the case was set aside, if it was (the exclusions below)
  }

noFlags :: Flags
noFlags = Flags False False False False False False False Nothing

excluded :: String -> Flags
excluded why = noFlags {fReason = Just why}

-- | The checks of "the damage query agrees with a real hit". The exclusions, each a named condition under which the damage the query returns is not the HP the target
-- loses, because of what the query leaves out on purpose (see "Engine.DamageQuery"). An excluded case is counted, one label per reason (the names below), never dropped:
--
-- * @didNotLand@: the real use dealt no damage from the move to the target. Whether the hit lands is not the query's: a stop before the move (sleep, paralysis, freeze, a
--   flinch, confusion), a miss, Protect and the absorbing abilities, a Substitute taking the hit, Disguise and Ice Face, a move that fails. A hit that did
--   land is checked against the answer in full, so an answer of 'DamageImmune', 'DamageNone' or 'DamageInvalid' for it fails.
-- * @survives@: the query's damage would knock the target out and the target holds Focus Sash (at full HP) or Focus Band, or has Sturdy at full HP, or the move is False
--   Swipe or Hold Back: surviving at 1 HP belongs to the application of the damage, which the query leaves out.
-- * @substitute@: the target has a Substitute when the use begins. The first hit that reaches it goes to the Substitute (no damage line for the target), and a multi-hit
--   move's later hits do reach the target, so the first damage line seen is not the first hit's. A Substitute taking the hit is a @TryPrimaryHit@ step, which the query
--   does not run.
-- * @gemHolder@: the attacker holds a Gem; its boost is a @TryPrimaryHit@ step, which the query does not run.
-- * @overridden@: the first move line of the real use is not the slot's move: Encore (or a lock) replaces the choice at @runMove@, which the query does not run.
-- * @unsupported@: the answer is 'DamageUnsupported'. Where the real use dealt damage, the range of the draw the answer names must be a draw it made, so a wrong
--   Unsupported fails (an Unsupported use that dealt no damage is @didNotLand@).
-- * @ogerpon@: the Terastallization of an Ogerpon whose Tera type crashes the game, which the query answers 'DamageInvalid'.
-- * @callsAnother@ (for 'DamageNone'): the use is followed by another move line: a status move that calls another one (Metronome, Sleep Talk, Copycat, ...), or the target's Dancer
--   repeating a dance move.
--
-- A move that only charges on its first use is run on to the next turn's hit: the real use is 'runMove' again from the state the charge left, with the crit and roll
-- pinned there (the query answers the hit after the charge).
--
-- Anything else that differs fails the property.
agreesWithRealHit :: Dex -> Property
agreesWithRealHit dex = property $ do
  mb <- genMovePoint dex
  who <- forAll Gen.enumBounded
  teraWanted <- forAll (Gen.frequency [(2, pure False), (1, pure True)])
  wantCrit <- forAll Gen.bool
  r <- forAll (Gen.int (Range.linear 0 15))
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  flags <- case mb of
    Nothing -> pure noFlags
    Just b0 -> do
      let user = activeActor who b0
          target = activeActor (other who) b0
          am = activeMon who b0
          slots = [0 .. SV.length (monMoves am) - 1]
          moveAt i = moveData dex (msMove (monMoves am SV.! i))
          (a1, a2, a3) = monTypes dex am
          damaging = [i | i <- slots, mrDamaging (mvRule (moveAt i))]
          stabbing = [i | i <- damaging, mvType (moveAt i) `elem` [a1, a2, a3]]
          superEffective = [i | i <- damaging, moveTypeMod dex (moveAt i) (monOf b0 target) > 0]
          teraStabbing = [i | i <- damaging, mvType (moveAt i) == monTeraType am]
      -- the slot: any, one that damages, one with STAB, one of the Tera type or one that is super effective (random moves seldom are, so these are asked for)
      slot <- forAll (Gen.frequency [(w, Gen.element xs) | (w, xs) <- [(1, slots), (3, damaging), (2, stabbing), (2, teraStabbing), (3, superEffective)], not (null xs)])
      -- a Terastallization is only asked for where it can happen (the invariants property asks for the others)
      let tera = teraWanted && conditionsHold b0 who slot True
          result = damageQuery dex b0 who slot tera
          -- the state the real use starts from: Terastallized first, as the turn's own Terastallization action does
          bUse | tera = snd (fst (runPin M.empty (mkSMGen 0) (EM.runEng (terastallize dex user) b0)))
               | otherwise = b0
          hpBefore = monHp (monOf b0 target)
          g = mkSMGen genSeed
          fmt = bFormat bUse
          charging b = SV.any (\(Volatile i _) -> i == fromEnum CTwoTurnMove) (monVolatiles (monOf b user))
          realUse = do
            runMove fmt dex user slot
            c <- EM.gets charging
            when c (runMove fmt dex user slot)
          real over = runPin over g (runLogged (const 0) (EM.runEng realUse bUse))
          (((_, _), msgs0), draws0) = real M.empty
          targetId = identOf b0 target
          -- the damage roll is the first draw of range [0, 16); the draw before it is the crit draw when its range is one of the crit table's
          rollIx = fst <$> find (\(_, (lo, hi, _)) -> lo == 0 && hi == 16) (zip [0 :: Int ..] draws0)
          -- (a move with willCrit makes no crit draw)
          willCritMove = mrWillCrit (mvRule (moveData dex (msMove (monMoves am SV.! slot))))
          critDraw k = case drop (k - 1) draws0 of
            ((lo, hi, _) : _) | k >= 1, lo == 0, hi `elem` [1, 2, 8, 24 :: Int], not willCritMove -> Just hi
            _ -> Nothing
          calledAnother = length [() | MMove {} <- msgs0] > 1
          -- the move the real use announced is not the slot's: Encore (or a lock) overrides the choice
          overridden = case [ix | MMove _ ix _ _ <- msgs0] of
            (ix : _) -> ix /= mvIx (moveData dex (msMove (monMoves (monOf b0 user) SV.! slot)))
            [] -> False
      annotate ("result: " ++ show result)
      annotate ("draws: " ++ show draws0)
      annotate ("log: " ++ show msgs0)
      annotate ("move: " ++ T.unpack (mvId (moveData dex (msMove (monMoves (monOf b0 user) SV.! slot)))) ++ ", tera " ++ show tera)
      case result of
          -- the one Terastallization the turn loop refuses: an Ogerpon whose Tera type is none of Fire, Grass, Rock and Water (the invariants property states the rest)
          DamageInvalid why
            | tera && spBaseSpecies (speciesData dex (monSpecies (monOf b0 user))) == "Ogerpon" && not (teraTypeOk dex (monOf b0 user)) -> pure (excluded "ogerpon")
            | otherwise -> footnote (T.unpack why) >> failure >> pure noFlags
          _ | overridden -> pure (excluded "overridden")
          DamageUnsupported why -> case moveDamageLines targetId msgs0 of
            [] -> pure (excluded "didNotLand")
            _ -> do
              -- the draw the answer names is one the real use made
              case unsupportedRange why of
                Just (lo, hi) -> assert (any (\(l, h, _) -> (l, h) == (lo, hi)) draws0)
                Nothing -> footnote (T.unpack why) >> failure
              pure (excluded "unsupported")
          DamageNone
            | calledAnother -> pure (excluded "callsAnother")
            | otherwise -> moveDamageLines targetId msgs0 === [] >> pure noFlags
          DamageImmune -> moveDamageLines targetId msgs0 === [] >> pure noFlags
          DamageRolls rolls critRolls (cn, cd) -> do
            let certain = (cn, cd) == (1, 1)
                possible = isJust critRolls
                tm = monOf b0 target
                atk = monOf bUse user
                moveTy = mvType (moveData dex (msMove (monMoves atk SV.! slot)))
                (u1, u2, u3) = monTypes dex atk
                gemHolder = "gem" `T.isSuffixOf` itemId dex (monItem atk)
                behindSubstitute = SV.any (\(Volatile i _) -> i == fromEnum CSubstitute) (monVolatiles tm)
                survives expected = expected >= hpBefore
                  && (hasItemByName dex b0 "focusband" tm || (hasItemByName dex b0 "focussash" tm && hpBefore == monMaxHp tm)
                      || (hasAbilityByName dex b0 target "sturdy" && hpBefore == monMaxHp tm)
                      || mvId (moveData dex (msMove (monMoves atk SV.! slot))) `elem` ["falseswipe", "holdback"])
                flagsOf msgsB = Flags
                  { fLanded = True
                  , fCritHit = not (null [() | MCrit _ <- msgsB])
                  , fSuper = not (null [() | MSuperEffective _ <- msgsB])
                  , fResisted = not (null [() | MResisted _ <- msgsB])
                  , fStab = moveTy `elem` [u1, u2, u3]
                  , fTera = tera
                  , fCharge = length [() | MMove i ix _ _ <- msgsB, i == identOf bUse user, ix == mvIx (moveData dex (msMove (monMoves atk SV.! slot)))] > 1
                  , fReason = Nothing }
            case rollIx of
              -- no damage roll is drawn: a fixed damage or a damage callback, which the query answers with 16 equal entries and no crit
              Nothing -> case moveDamageLines targetId msgs0 of
                [] -> pure (excluded "didNotLand")
                (h : _) -> do
                  let expected = fromMaybe 0 (listToMaybe rolls)
                  assert (all (== expected) rolls)
                  critRolls === Nothing
                  if behindSubstitute then pure (excluded "substitute") else if survives expected then pure (excluded "survives") else if gemHolder then pure (excluded "gem") else do
                    hpBefore - hpOfHealth h === min expected hpBefore
                    pure (flagsOf msgs0)
              Just k -> do
                let crit = wantCrit
                    entries = if certain || (crit && possible) then fromMaybe rolls critRolls else rolls
                    expected = entries !! r
                    -- the crit draw: 0 hits, 1 does not (a draw of range 1 is always 0)
                    over = M.fromList ((k, r) : [(k - 1, if crit || hi == 1 then 0 else 1) | Just hi <- [critDraw k]])
                    (((_, _), msgsB), _) = real over
                case moveDamageLines targetId msgsB of
                  [] -> pure (excluded "didNotLand") -- (a confused user's hit on itself has a damage roll too: the draw found is that one)
                  (h : _) -> do
                    -- the crit draw's range is the query's crit chance, when a crit is possible and uncertain
                    when (possible && not certain) (fmap (\d -> (1, d)) (critDraw k) === Just (cn, cd))
                    if behindSubstitute then pure (excluded "substitute") else if survives expected then pure (excluded "survives") else if gemHolder then pure (excluded "gem") else do
                      hpBefore - hpOfHealth h === min expected hpBefore
                      pure (flagsOf msgsB)
  -- one label per reason a case was set aside
  mapM_ (label . fromString . ("excluded: " ++)) (fReason flags)
  when (fCharge flags) (label "a charge move's second-turn hit was checked")
  -- the shares reached are about twice these floors (landed 53%, a crit 26%, super effective 8%, resisted 12%, STAB 7%, Terastallized 7%); the cases that are
  -- none of them are the battles that ended first, the answers with no damage and the exclusions above (about 9%)
  cover 30 "the use landed and its damage was checked" (fLanded flags)
  cover 10 "critical hit" (fCritHit flags)
  cover 4 "super effective" (fSuper flags)
  cover 5 "resisted" (fResisted flags)
  cover 3 "STAB" (fStab flags)
  cover 3 "Terastallized" (fTera flags)

-- | Whether a Pokemon's Tera type is one an Ogerpon can Terastallize into (Fire, Grass, Rock, Water), which the turn loop accepts.
teraTypeOk :: Dex -> Mon -> Bool
teraTypeOk dex m = dxTypeNames dex V.! monTeraType m `elem` ["Fire", "Grass", "Rock", "Water"]

-- | The range a 'DamageUnsupported' reason names (\"a random draw of range [lo, hi) ...\").
unsupportedRange :: T.Text -> Maybe (Int, Int)
unsupportedRange why = do
  rest <- T.stripPrefix "a random draw of range [" why
  let (lo, r1) = T.breakOn ", " rest
      hi = T.takeWhile (/= ')') (T.drop 2 r1)
  (,) <$> readMaybe (T.unpack lo) <*> readMaybe (T.unpack hi)

-- ---------------------------------------------------------------------------
-- Invariants

queryInvariants :: Dex -> Property
queryInvariants dex = property $ do
  mb <- genMovePoint dex
  who <- forAll Gen.enumBounded
  slot <- forAll (Gen.int (Range.linear (-1) 4))
  tera <- forAll Gen.bool
  case mb of
    Nothing -> success
    Just b0 -> do
      let result = damageQuery dex b0 who slot tera
          valid = conditionsHold b0 who slot tera
          am = activeMon who b0
          ogerponCrash = tera && spBaseSpecies (speciesData dex (monSpecies am)) == "Ogerpon" && not (teraTypeOk dex am)
      annotate (show result)
      -- invalid exactly when the conditions fail (an Ogerpon whose Tera type crashes the game is the one Terastallization the turn loop refuses)
      case result of
        DamageInvalid _ -> assert (not valid || ogerponCrash)
        _ -> assert valid
      -- invalid at anything but a move point, whatever the arguments
      let notPoint = damageQuery dex (b0 {bRequest = ReqTeamPreview}) who 0 False
      case notPoint of
        DamageInvalid _ -> success
        _ -> footnote "a team preview request answered a query" >> failure
      case result of
        DamageRolls rolls critRolls (cn, cd) -> do
          length rolls === 16
          assert (and (zipWith (>=) rolls (drop 1 rolls))) -- entry 0 is the highest roll: the engine's roll index scales the damage by (100 - index) / 100
          assert (all (>= 0) rolls) -- a damage callback gives 0 when there is nothing to return (Counter before a hit)
          case critRolls of
            Nothing -> (cn, cd) === (0, 1)
            Just cs -> do
              length cs === 16
              assert (and (zipWith (>=) cs (drop 1 cs)))
              cn === 1
              assert (cd `elem` [1, 2, 8, 24])
              -- the rolls of a critical hit are at least the plain ones, except where the crit chance is certain and `rolls` already are the critical hit's
              when (cd /= 1) (assert (and (zipWith (>=) cs rolls)))
              when (cd == 1) (cs === rolls)
        DamageNone -> success
        _ -> success
      -- a status move deals none
      when (valid && not ogerponCrash) $ do
        let mv = moveData dex (msMove (monMoves am SV.! slot))
        when (not (mrDamaging (mvRule mv))) (result === DamageNone)

-- ---------------------------------------------------------------------------
-- The range function

-- | 'damageRange' answers the highest and the lowest roll without a critical hit, which are entries 0 and 15 of 'damageQuery''s @dmgRolls@ (the critical hit's when it
-- is certain, as there); every other answer has the same constructor (and the same reason, for an invalid query). The asks are those of the invariants property: any
-- slot (out of range too) and any Tera flag, at random move decision points.
rangeIsEndsOfRolls :: Dex -> Property
rangeIsEndsOfRolls dex = property $ do
  mb <- genMovePoint dex
  who <- forAll Gen.enumBounded
  slot <- forAll (Gen.int (Range.linear (-1) 4))
  tera <- forAll Gen.bool
  case mb of
    Nothing -> success
    Just b0 -> do
      let full = damageQuery dex b0 who slot tera
          range = damageRange dex b0 who slot tera
      annotate (show full)
      annotate (show range)
      case (full, range) of
        (DamageRolls rolls _ _, RangeRolls hi lo) -> (take 1 rolls, take 1 (drop 15 rolls)) === ([hi], [lo])
        (DamageNone, RangeNone) -> success
        (DamageImmune, RangeImmune) -> success
        (DamageUnsupported _, RangeUnsupported _) -> success
        (DamageInvalid a, RangeInvalid b) -> a === b
        _ -> footnote "the outcomes differ" >> failure

-- ---------------------------------------------------------------------------
-- The batch: generators

-- | The request kinds a generated point may be at.
data Where = AtPreview | AtMove | AtSwitch | AtAny
  deriving (Eq, Show, Enum, Bounded)

atWhere :: Where -> Battle -> Bool
atWhere w b = case (w, request b) of
  (AtPreview, Awaiting TeamPreview _ _) -> True
  (AtMove, Awaiting MoveRequest True True) -> True
  (AtSwitch, Awaiting SwitchRequest _ _) -> True
  (AtAny, _) -> True
  _ -> False

-- | The usual teams, two thirds of them with the abilities and items that act when their holder comes in (Intimidate, the weather and terrain setters, the Ruin abilities, Download, the
-- Paradox abilities and their Booster Energy, the Seeds) on nearly every set ('entryTeams'), so that a switch-in changes the damage often enough to test.
teamsGen :: Dex -> Gen (Team, Team)
teamsGen dex = Gen.frequency [(1, baseTeams dex), (2, entryTeams dex)]

baseTeams :: Dex -> Gen (Team, Team)
baseTeams dex = Gen.frequency [(3, genTeams dex), (3, genStatTeams dex), (2, genPivotTeams dex), (1, genTeams10d dex)]

-- | The usual teams with those abilities and items on nearly every set.
entryTeams :: Dex -> Gen (Team, Team)
entryTeams = entryTeamsWith
  ["intimidate", "drought", "drizzle", "sandstream", "snowwarning", "electricsurge", "grassysurge", "psychicsurge", "mistysurge", "vesselofruin", "swordofruin", "tabletsofruin", "beadsofruin", "download", "protosynthesis", "quarkdrive", "orichalcumpulse", "hadronengine", "supremeoverlord", "neutralizinggas", "intrepidsword", "dauntlessshield", "pressure"]
  ["boosterenergy", "boosterenergy", "electricseed", "grassyseed", "mistyseed", "psychicseed", "heavydutyboots", "airballoon"]

-- | 'entryTeams' for the abilities whose effect on the damage of the Pokemon's own moves needs its switch-in event (Download, Intrepid Sword, the weather and terrain setters and the
-- Paradox abilities with Booster Energy; a Ruin ability works whenever its holder is on the field), which a cell of a Pokemon that is not on the field reads.
startTeams :: Dex -> Gen (Team, Team)
startTeams = entryTeamsWith
  ["download", "intrepidsword", "drought", "drizzle", "electricsurge", "grassysurge", "psychicsurge", "mistysurge", "orichalcumpulse", "hadronengine", "protosynthesis", "quarkdrive", "supremeoverlord"]
  ["boosterenergy", "boosterenergy", "boosterenergy", "electricseed", "grassyseed", "mistyseed", "psychicseed"]

entryTeamsWith :: [T.Text] -> [T.Text] -> Dex -> Gen (Team, Team)
entryTeamsWith wanted wantedItems dex = baseTeams dex >>= \(t1, t2) -> (,) <$> entry t1 <*> entry t2
  where
    abilities = [a | a <- wanted, a `elem` supportedAbilities dex]
    items = [i | i <- wantedItems, i `elem` supportedItems dex]
    entry t = do
      sets <- traverse reset (teamSets t)
      either (\e -> error ("an entry team was rejected: " ++ e)) pure (parseTeam dex (Array (V.fromList sets)))
    reset s = do
      let o = case setJson dex s of Object x -> x; _ -> KM.empty
      ab <- Gen.frequency ([(9, String <$> Gen.element abilities) | not (null abilities)] ++ [(1, pure (fromMaybe (String "") (KM.lookup (fromText "ability") o)))])
      it <- Gen.frequency ([(2, String <$> Gen.element items) | not (null items)] ++ [(2, pure (fromMaybe (String "") (KM.lookup (fromText "item") o)))])
      pure (Object (KM.insert (fromText "ability") ab (KM.insert (fromText "item") it o)))

-- | Teams of two to four Pokemon whose sets are built from kits: an ability, an item and the moves that ability touches (a draw from the kit's moves), with the species and the level
-- drawn. A kit whose ability or moves the engine does not accept is left out. Used where the cases that matter are a switch-in effect on a move that it changes.
kitTeams :: [(T.Text, T.Text, Gen [T.Text])] -> [T.Text] -> Dex -> Gen (Team, Team)
kitTeams kits needed dex = (,) <$> team <*> team
  where
    usable = [(ab, it, ms) | (ab, it, ms) <- kits, ab `elem` supportedAbilities dex, it `elem` supportedItems dex]
    ok = filter (`elem` supportedMoves dex)
    team = do
      n <- Gen.int (Range.linear 2 4)
      sets <- Gen.list (Range.singleton n) set
      either (\e -> error ("a kit team was rejected: " ++ e)) pure (parseTeam dex (Array (V.fromList sets)))
    set = do
      (ab, it, genMoves) <- Gen.element usable
      ms <- ok <$> genMoves
      sp <- Gen.element (supportedSpecies dex)
      lvl <- Gen.int (Range.linear 50 100)
      let evs = Object (KM.fromList [(fromText "hp", Number 252), (fromText "atk", Number 252), (fromText "spa", Number 252)])
      pure (Object (KM.fromList
        [ (fromText "species", String sp), (fromText "moves", Array (V.fromList (map String (ms ++ [m | m <- needed, m `elem` supportedMoves dex, m `notElem` ms] ))))
        , (fromText "ability", String ab), (fromText "item", String it), (fromText "level", Number (fromIntegral lvl)), (fromText "evs", evs) ]))

-- | Entering attackers whose switch-in effect changes their own damage for good (Download and Intrepid Sword boost a stat, a weather or terrain setter and Orichalcum Pulse or Hadron
-- Engine change the field, Protosynthesis and Quark Drive with Booster Energy), each with two damaging moves that the effect touches, and the one move that does nothing ("splash") that a
-- foe uses so that the next request still reads the entry's state. The sets of the foe's side are of the same kinds.
attackerTeams :: Dex -> Gen (Team, Team)
attackerTeams = kitTeams
  [ ("download", "", pure ["earthquake", "flamethrower"])
  , ("intrepidsword", "", pure ["earthquake", "closecombat"])
  , ("drought", "", pure ["flamethrower", "earthquake"])
  , ("drizzle", "", pure ["surf", "earthquake"])
  , ("electricsurge", "", pure ["thunderbolt", "earthquake"])
  , ("grassysurge", "", pure ["energyball", "earthquake"])
  , ("psychicsurge", "", pure ["psychic", "earthquake"])
  , ("orichalcumpulse", "", pure ["earthquake", "bodyslam"])
  , ("hadronengine", "", pure ["thunderbolt", "flamethrower"])
  , ("protosynthesis", "boosterenergy", pure ["earthquake", "flamethrower"])
  , ("quarkdrive", "boosterenergy", pure ["earthquake", "flamethrower"]) ]
  ["splash"]

-- | Entering defenders whose switch-in effect changes the damage of the foe's moves (Intimidate on a physical move, a weather or terrain setter on a move of the type it boosts), with
-- a foe that has such moves among four drawn from a pool.
defenderTeams :: Dex -> Gen (Team, Team)
defenderTeams dex = kitTeams [(ab, "", pool) | (w, ab) <- [(3, "intimidate"), (1, "drizzle"), (1, "drought"), (1, "electricsurge"), (1, "grassysurge"), (1, "psychicsurge")], _ <- [1 .. w :: Int]] [] dex
  where
    pool = take 4 <$> Gen.shuffle ["earthquake", "closecombat", "bodyslam", "flamethrower", "surf", "thunderbolt", "energyball", "psychic"]

-- | A set as the JSON of a PokemonSet (the set's own species, spread, ability, item, moves, Tera type and, where it names one, gender).
setJson :: Dex -> SetSpec -> Value
setJson dex s = Object (KM.fromList (
  [ (fromText "species", String (spId (speciesData dex (ssSpecies s))))
  , (fromText "moves", Array (V.fromList [String (mvId (moveData dex m)) | m <- ssMoves s]))
  , (fromText "nature", String (fromMaybe "hardy" (listToMaybe [k | (k, i) <- M.toList (dxNatureIx dex), i == ssNature s])))
  , (fromText "evs", stats (ssEvs s))
  , (fromText "ivs", stats (ssIvs s))
  , (fromText "level", Number (fromIntegral (ssLevel s)))
  , (fromText "ability", String (abilityId dex (ssAbility s)))
  , (fromText "item", String (itemId dex (ssItem s)))
  ]
  ++ [(fromText "teraType", String (dxTypeNames dex V.! t)) | Just t <- [ssTeraType s]]
  ++ [(fromText "gender", String (case g of GenderM -> "M"; GenderF -> "F"; GenderNone -> "N")) | Just g <- [ssGender s]]))
  where
    stats v = Object (KM.fromList [(fromText k, Number (fromIntegral x)) | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] (U.toList v)])

-- | A battle at a request of the kind asked for after a random number of random steps; the battle as it ends when it ends first (a finished battle is a point for the
-- invariants too).
genPointWith :: Dex -> Gen (Team, Team) -> Where -> PropertyT IO Battle
genPointWith dex teams w = do
  (t1, t2) <- forAll teams
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 24))
  evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex (if w == AtPreview then 0 else steps) (atWhere w))))

genPointAt :: Dex -> Where -> PropertyT IO Battle
genPointAt dex = genPointWith dex (teamsGen dex)

-- | Cells over a battle's teams, with the indexes, slots and flags a little out of range as well.
genCells :: Battle -> Gen [DamageCell]
genCells b = Gen.list (Range.linear 1 40) cell
  where
    size p = SV.length (sMons (sideOf p b))
    cell = do
      p <- Gen.enumBounded
      DamageCell p <$> Gen.int (Range.linear (-1) (size p)) <*> Gen.int (Range.linear (-1) 4) <*> Gen.bool <*> Gen.int (Range.linear (-1) (size (other p)))

-- | The answer a range gives in a cell's terms.
rangeCell :: DamageRange -> BatchResult
rangeCell r = case r of
  RangeRolls hi lo -> BatchResult BatchOk hi lo
  RangeNone -> BatchResult BatchNone 0 0
  RangeImmune -> BatchResult BatchImmune 0 0
  RangeUnsupported _ -> BatchResult BatchUnsupported 0 0
  RangeInvalid _ -> BatchResult BatchInvalid 0 0

batchOf :: Dex -> Battle -> Maybe Team -> Maybe Team -> [DamageCell] -> [BatchResult]
batchOf dex b t1 t2 = SV.toList . damageBatch dex b t1 t2 . SV.fromList

-- | A set of a side's Pokemon as the battle holds it now, as the JSON of a PokemonSet: the species it was built with, the spread, its current ability, item and moves, its Tera type and
-- its gender (so that a battle built from the set draws none).
ownSetJson :: Dex -> Battle -> Player -> Int -> Value
ownSetJson dex b p o = Object (KM.fromList
  [ (fromText "species", String (spId (speciesData dex (spSpecies sp))))
  , (fromText "moves", Array (V.fromList [String (mvId (moveData dex (msMove ms))) | ms <- SV.toList (monMoves m)]))
  , (fromText "nature", String (fromMaybe "hardy" (listToMaybe [k | (k, i) <- M.toList (dxNatureIx dex), i == spNature sp])))
  , (fromText "evs", stats (spEvs sp))
  , (fromText "ivs", stats (spIvs sp))
  , (fromText "level", Number (fromIntegral (spLevel sp)))
  , (fromText "ability", String (abilityId dex (monAbility m)))
  , (fromText "item", String (itemId dex (monItem m)))
  , (fromText "teraType", String (dxTypeNames dex V.! monTeraType m))
  , (fromText "gender", String (case monGender m of GenderM -> "M"; GenderF -> "F"; GenderNone -> "N"))
  ])
  where
    m = monOf b (Actor p o)
    sp = sSetSpreads (sideOf p b) SV.! o
    stats v = Object (KM.fromList [(fromText k, Number (fromIntegral x)) | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] (U.toList v)])

ownTeam :: Dex -> Battle -> Player -> Either String Team
ownTeam dex b p = parseTeam dex (Array (V.fromList [ownSetJson dex b p o | o <- [0 .. SV.length (sMons (sideOf p b)) - 1]]))

-- | A set with some of its fields drawn anew (each with probability a half): nature, level, EVs, IVs, ability, item, Tera type and moves; the species stays.
mutateSet :: Dex -> Value -> Gen Value
mutateSet dex (Object o) = do
  let sometimes k g o' = Gen.bool >>= \b -> if b then (\v -> KM.insert (fromText k) v o') <$> g else pure o'
      evTable hi = Object . KM.fromList . zip (map fromText ["hp", "atk", "def", "spa", "spd", "spe"]) . map (Number . fromIntegral) <$> Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 hi))
  o1 <- sometimes "nature" (String <$> Gen.element (M.keys (dxNatureIx dex))) o
  o2 <- sometimes "level" (Number . fromIntegral <$> Gen.frequency [(3, pure 100), (1, Gen.int (Range.linear 1 100))]) o1
  o3 <- sometimes "evs" (evTable 255) o2
  o4 <- sometimes "ivs" (evTable 31) o3
  o5 <- sometimes "ability" (String <$> Gen.element (supportedAbilities dex)) o4
  o6 <- sometimes "item" (String <$> Gen.element ("" : supportedItems dex)) o5
  o7 <- sometimes "teraType" (String <$> Gen.element [t | t <- V.toList (dxTypeNames dex), t `notElem` ["Stellar", "???"]]) o6
  o8 <- sometimes "moves" (Array . V.fromList . map String <$> (Gen.int (Range.linear 1 4) >>= \k -> take k . nub <$> Gen.list (Range.singleton 8) (Gen.element (supportedMoves dex)))) o7
  pure (Object o8)
mutateSet _ v = pure v

-- | A team of as many sets as the side has Pokemon, each its own set with some fields redrawn.
genReplacement :: Dex -> Battle -> Player -> Gen Team
genReplacement dex b p = do
  sets <- traverse (mutateSet dex) [ownSetJson dex b p o | o <- [0 .. SV.length (sMons (sideOf p b)) - 1]]
  -- (the moves of a set that kept its own may repeat after a Sketch or Mimic: drop the repeats)
  let dedup (Object o) = Object (KM.insert (fromText "moves") (case KM.lookup (fromText "moves") o of Just (Array ms) -> Array (V.fromList (nub (V.toList ms))); Just x -> x; Nothing -> Array V.empty) o)
      dedup v = v
  either (\e -> error ("a generated replacement team was rejected: " ++ e)) pure (parseTeam dex (Array (V.fromList (map dedup sets))))

-- | No replacement, a replacement of one side or of both.
genReplacements :: Dex -> Battle -> Gen (Maybe Team, Maybe Team)
genReplacements dex b = do
  which <- Gen.frequency [(3, pure (False, False)), (1, pure (True, False)), (1, pure (False, True)), (2, pure (True, True))]
  t1 <- if fst which then Just <$> genReplacement dex b P1 else pure Nothing
  t2 <- if snd which then Just <$> genReplacement dex b P2 else pure Nothing
  pure (t1, t2)

-- | Whether a Pokemon has transformed (a cell of one on a replaced side is answered unsupported).
transformedIn :: Battle -> Player -> Int -> Bool
transformedIn b p i = maybe False monTransformed (sMons (sideOf p b) SV.!? i)

-- ---------------------------------------------------------------------------
-- The batch: the active pair, and the cells that bring a Pokemon in

-- | At a move request, the cells of the two active Pokemon (every slot and Tera flag, out of range slots included) are the damage range, and where the answer has rolls they are
-- entries 0 and 15 of the damage query's.
batchActivePairIsRange :: Dex -> Property
batchActivePairIsRange dex = property $ do
  mb <- genMovePoint dex
  case mb of
    Nothing -> success
    Just b0 -> do
      let orig p = activeOrig (sideOf p b0)
          cells = [DamageCell p (orig p) s t (orig (other p)) | p <- [P1, P2], s <- [-1 .. 4], t <- [False, True]]
          expected c = rangeCell (damageRange dex b0 (dcPlayer c) (dcSlot c) (dcTera c))
          got = batchOf dex b0 Nothing Nothing cells
      got === map expected cells
      forM_ (zip cells got) $ \(c, r) -> when (brStatus r == BatchOk) $
        case damageQuery dex b0 (dcPlayer c) (dcSlot c) (dcTera c) of
          DamageRolls rolls _ _ -> (take 1 rolls, take 1 (drop 15 rolls)) === ([brHigh r], [brLow r])
          other' -> footnote ("the query answered " ++ show other') >> failure

-- | The log of a turn up to the residual (which opens with a blank line after the first move): what the moves did, without the damage of weather, status and the like that follows.
beforeResidual :: [Msg] -> [Msg]
beforeResidual msgs = pre ++ takeWhile (not . isBlank) post
  where
    (pre, post) = break isMoveLine msgs
    isMoveLine m = case m of MMove {} -> True; _ -> False
    isBlank m = case m of MBlank -> True; _ -> False

-- | The one-line summary of what a hit's real use did to a Pokemon: the HP it had before the move line, from the last health the log showed for it.
healthBeforeMove :: Ident -> [Msg] -> Maybe Int
healthBeforeMove target msgs = listToMaybe (reverse (mapMaybe shown (takeWhile (not . isMoveLine) msgs)))
  where
    isMoveLine m = case m of MMove {} -> True; _ -> False
    shown m = case m of
      MSwitch i _ h _ | i == target -> Just (hpOfHealth h)
      MDamage i h _ | i == target -> Just (hpOfHealth h)
      MHeal i h _ | i == target -> Just (hpOfHealth h)
      _ -> Nothing

-- | A bench Pokemon of one side is the foe's target: that side switches to it and the other side uses a move of its active Pokemon, in a real 'step' (the log of the omniscient channel;
-- at a move request both choose, at a switch request, such as a pivot's, only the side that must switch does and the foe's move is the one queued behind it);
-- the damage the move deals to it is the damage of the cell (the attacker's slot against that bench Pokemon) at the roll drawn, with the draws of the turn pinned to the hit that
-- the cell assumes.
--
-- The hypotheses, each a counted exclusion and not a discard: the case has a switch and a move to choose; the cell answers with damage (not the stand-in, not none, immune or
-- unsupported); the first damage roll of the step is preceded only by accuracy draws (range 100, pinned to a hit) and the critical-hit draw immediately before it (pinned to
-- no crit, or to the certain one); the move is the slot's (no lock or Struggle overrides it) and lands on the new Pokemon; the target neither holds a Focus Sash or Band nor has
-- Sturdy where the hit would take it to 0; the attacker holds no Gem; no Substitute stands. The HP the target had at the move is read from the log (hazards and a berry on
-- entry included), and the damage taken is min(the cell's roll, that HP).
benchTargetRealHit :: Dex -> Property
benchTargetRealHit dex = property $ do
  w <- forAll (Gen.element [AtMove, AtMove, AtSwitch])
  b0 <- genPointWith dex (Gen.frequency [(1, entryTeams dex), (3, defenderTeams dex)]) w
  who <- forAll Gen.enumBounded
  let -- the side that switches (at a move request either, at a switch request the one asked) and the foe's moves, each with the choice that makes it (at a switch request the foe's
      -- move is queued, and none is chosen)
      switcher = case request b0 of
        Awaiting MoveRequest True True -> Just who
        Awaiting SwitchRequest True False -> Just P1
        Awaiting SwitchRequest False True -> Just P2
        _ -> Nothing
      s = fromMaybe who switcher
      o = other s
      switches = [n | Switch n <- legalChoices b0 s]
      queuedFor kind = [ac | ac <- SV.toList (bQueue b0), acKind ac == kind, acActor ac == Just (activeActor o b0)]
      allMoves = [c | c@(Move k) <- legalChoices b0 o, k >= 1]
      damaging = [c | c@(Move k) <- allMoves, Just ms <- [monMoves (activeMon o b0) SV.!? (k - 1)], mrDamaging (mvRule (moveData dex (msMove ms)))]
      oMoves = case request b0 of
        Awaiting MoveRequest True True -> [(k - 1, Just c) | c@(Move k) <- if null damaging then allMoves else damaging]
        Awaiting SwitchRequest _ _ | null (queuedFor KTerastallize) -> [(acArg ac, Nothing) | ac <- queuedFor KMove, acArg ac >= 0, isJust (monMoves (activeMon o b0) SV.!? acArg ac)]
        _ -> []
  (checked, mattered) <- if isNothing switcher then label "excluded: not a move request or a switch request of one side" >> pure (False, False) else if null switches || null oMoves then label "excluded: no switch, or no move of the foe" >> pure (False, False) else do
    n <- forAll (Gen.element switches)
    (slotK, oChoice) <- forAll (Gen.element oMoves)
    r <- forAll (Gen.element [0, 15 :: Int])
    genSeed <- forAll (Gen.word64 Range.linearBounded)
    let target = sSlots (sideOf s b0) U.! (n - 1)
        am = activeMon o b0
        cell = DamageCell o (activeOrig (sideOf o b0)) slotK False target
        result = fromMaybe (BatchResult BatchInvalid 0 0) (listToMaybe (batchOf dex b0 Nothing Nothing [cell]))
        choices = if s == P1 then (Just (Switch n), oChoice) else (oChoice, Just (Switch n))
        run over = runPin over (mkSMGen genSeed) (runLogged (const 0) (step dex b0 choices))
        ((_, msgs0), draws0) = run M.empty
        targetId = Ident s target True
        attackerId = Ident o (activeOrig (sideOf o b0)) True
        slotMove = moveData dex (maybe 0 msMove (monMoves am SV.!? slotK))
        rollIx = fst <$> find (\(_, (lo, hi, _)) -> lo == 0 && hi == 16) (zip [0 :: Int ..] draws0)
        isAccuracy (_, (lo, hi, _)) = lo == 0 && hi == 100
        -- what precedes the roll: accuracy draws, and perhaps the crit draw last
        pinning ix =
          let pre = zip [0 :: Int ..] (take ix draws0)
          in case reverse pre of
               ((i, (lo, hi, _)) : rest) | lo == 0, hi `elem` [1, 2, 8, 24], all isAccuracy rest, not (mrWillCrit (mvRule slotMove)) -> Just (M.fromList ((i, if hi == 1 then 0 else 1) : [(j, 0) | (j, _) <- rest]))
               _ | all isAccuracy pre -> Just (M.fromList [(j, 0) | (j, _) <- pre])
               _ -> Nothing
    annotate ("result: " ++ show result)
    case (result, rollIx >>= \ix -> (,) ix <$> pinning ix) of
      (BatchResult BatchOk hi lo, Just (ix, pins)) -> do
        let ((_, msgsFull), drawsB) = run (M.insert ix r pins)
            msgsB = beforeResidual msgsFull
            -- the pinned run makes the same draws up to the roll (pinning a draw that is no accuracy test, an item's chance for one, changes the turn)
            rangesOf = map (\(l, h, _) -> (l, h)) . take (ix + 1)
            sameDraws = rangesOf drawsB == rangesOf draws0
            expectedRoll = if r == 0 then hi else lo
            firstMove = listToMaybe [ix' | MMove i ix' _ _ <- msgsB, i == attackerId]
            overridden = firstMove /= Just (mvIx slotMove)
            hpBefore = healthBeforeMove targetId msgsB
            tm = monOf b0 (Actor s target)
            -- (read from the Pokemon itself: it is on the bench in the battle the cell is asked of)
            survives hp = expectedRoll >= hp
              && (itemId dex (monItem tm) == "focusband" || (itemId dex (monItem tm) == "focussash" && hp == monMaxHp tm) || (abilityId dex (monAbility tm) == "sturdy" && hp == monMaxHp tm)
                  || mvId slotMove `elem` ["falseswipe", "holdback"])
            gemHolder = "gem" `T.isSuffixOf` itemId dex (monItem am)
        annotate ("draws: " ++ show draws0 ++ " " ++ show (length msgs0))
        annotate ("log: " ++ show msgsB)
        case (moveDamageLines targetId msgsB, hpBefore) of
          _ | not sameDraws -> label "excluded: pinning the draws changed the turn" >> pure (False, False)
          _ | overridden -> label "excluded: the first move is not the slot's" >> pure (False, False)
          ([], _) -> label "excluded: the move did not land" >> pure (False, False)
          (_, Nothing) -> label "excluded: no HP shown before the move" >> pure (False, False)
          (h : _, Just hp)
            | survives hp -> label "excluded: the target survives the hit" >> pure (False, False)
            | gemHolder -> label "excluded: a Gem" >> pure (False, False)
            | otherwise -> do
                hp - hpOfHealth h === min expectedRoll hp
                -- whether the switch-in mattered: the cell is not what the Pokemon placed in the slot with no event would give
                let ents = if s == P1 then (target, -1) else (-1, target)
                    bare = rangeCell (damageRangeAt False dex (standInRef b0 ents) o slotK False)
                pure (True, bare /= result)
      (BatchResult BatchOk _ _, Nothing) -> label "excluded: a draw other than accuracy and the crit before the roll" >> pure (False, False)
      (BatchResult st _ _, _) -> label (fromString ("excluded: the cell is " ++ show st)) >> pure (False, False)
  when checked (label (fromString ("checked at a " ++ (if w == AtSwitch then "switch" else "move") ++ " request")))
  cover 10 "the damage taken was checked against the cell" checked
  cover 2 "the damage taken was checked where the switch-in changed the damage" mattered

-- | What the damage formula reads of the two active Pokemon and the field, for 'benchAttackerNextTurn': both sides' active Pokemon (species, level, stats, stages, status, volatile
-- ids, ability, item, types, Tera, HP, whether the side can Terastallize and must Struggle), the side conditions' ids, and the weather, terrain and pseudo-weathers' ids (no durations).
formulaView :: Battle -> [[Int]] 
formulaView b = [monView p | p <- [P1, P2]] ++ [sideConds p | p <- [P1, P2]] ++ [[fWeather f, fTerrain f] ++ [i | CondEntry i _ <- SV.toList (fPseudo f)]]
  where
    f = bField b
    sideConds p = [i | CondEntry i _ <- SV.toList (sConds (sideOf p b))]
    monView p =
      let m = activeMon p b
          st = monStats m
          bo = monBoosts m
      in [ monSpecies m, monLevel m, monMaxHp m, monHp m, stAtk st, stDef st, stSpa st, stSpd st, stSpe st
         , bsAtk bo, bsDef bo, bsSpa bo, bsSpd bo, bsSpe bo, bsAccuracy bo, bsEvasion bo
         , fromEnum (monStatus m == StatusNone), monAbility m, monItem m, monType1 m, monType2 m, monTeraType m, fromEnum (monTerastallized m), monAddedType m
         , fromEnum (sTeraUsed (sideOf p b)), fromEnum (mustStruggle b p), fromEnum (monFainted m)
         ] ++ [i | Volatile i _ <- SV.toList (monVolatiles m)]

-- | A bench Pokemon's cell against the foe's active Pokemon, and a real step in which its side switches to it and the foe uses a status move: at the next move request, when the foe's
-- Pokemon is the same, both are alive and the switch and the status move left everything the formula reads as the cell's own switch does ('formulaView' of the state the cell
-- reads, 'hypotheticalSwitch', against the real one), the cell is the damage range of the attacker's slot there. The exclusions are counted: no switch, no status move, a cell
-- that is a stand-in, a request that is not a move request, and a difference in what the formula reads (the foe's move set a stage, a hazard, a status; a residual changed an HP).
benchAttackerNextTurn :: Dex -> Property
benchAttackerNextTurn dex = property $ do
  b0 <- genPointWith dex (Gen.frequency [(1, startTeams dex), (3, attackerTeams dex)]) AtMove
  s <- forAll Gen.enumBounded
  let o = other s
      switches = [n | Switch n <- legalChoices b0 s]
      statusMoves = [c | c@(Move k) <- legalChoices b0 o, Just ms <- [monMoves (activeMon o b0) SV.!? (k - 1)], not (mrDamaging (mvRule (moveData dex (msMove ms))))]
  (checked, mattered) <- if not (isMovePoint b0) then label "excluded: not a move point" >> pure (False, False) else if null switches || null statusMoves then label "excluded: no switch or no status move" >> pure (False, False) else do
    n <- forAll (Gen.element switches)
    mc <- forAll (Gen.element statusMoves)
    let attackerMon = monOf b0 (Actor s (sSlots (sideOf s b0) U.! (n - 1)))
        damagingSlots = [i | (i, ms) <- zip [0 ..] (SV.toList (monMoves attackerMon)), mrDamaging (mvRule (moveData dex (msMove ms)))]
    slot <- forAll (Gen.frequency ([(3, Gen.element damagingSlots) | not (null damagingSlots)] ++ [(1, Gen.int (Range.linear 0 3))]))
    tera <- forAll Gen.bool
    seed <- forAll (Gen.word64 Range.linearBounded)
    let target = sSlots (sideOf s b0) U.! (n - 1)
        foeOrig = activeOrig (sideOf o b0)
        cell = DamageCell s target slot tera foeOrig
        result = fromMaybe (BatchResult BatchInvalid 0 0) (listToMaybe (batchOf dex b0 Nothing Nothing [cell]))
        choices = if s == P1 then (Just (Switch n), Just mc) else (Just mc, Just (Switch n))
        hyp = if s == P1 then hypotheticalSwitch dex target (-1) b0 else hypotheticalSwitch dex (-1) target b0
    case (fst (runSample (mkSMGen seed) (step dex b0 choices)), hyp) of
      (Right b1, Right bh)
        | brStatus result == BatchStandIn -> label "excluded: stand-in" >> pure (False, False)
        | not (isMovePoint b1) -> label "excluded: the next request is not a move request" >> pure (False, False)
        | activeOrig (sideOf s b1) /= target || activeOrig (sideOf o b1) /= foeOrig -> label "excluded: a Pokemon left the field" >> pure (False, False)
        | formulaView b1 /= formulaView bh -> label "excluded: the turn changed what the formula reads" >> pure (False, False)
        | otherwise -> do
            annotate ("result: " ++ show result)
            result === rangeCell (damageRange dex b1 s slot tera)
            let ents = if s == P1 then (target, -1) else (-1, target)
            pure (True, rangeCell (damageRangeAt False dex (standInRef b0 ents) s slot tera) /= result)
      (Left e, _) -> footnote (show e) >> failure >> pure (False, False)
      (_, Left _) -> label "excluded: the switch draws" >> pure (False, False)
  cover 10 "the cell was checked against the next move request" checked
  cover 5 "the cell was checked where the switch-in changed the damage" mattered

-- ---------------------------------------------------------------------------
-- The batch: replaced sets

-- | A side's sets as the battle holds them now, as the replacement (one side, the other or both), change no cell (at every request kind; a cell of a transformed Pokemon, which a
-- replaced side answers unsupported, is left out).
ownSetsChangeNothing :: Dex -> Property
ownSetsChangeNothing dex = property $ do
  w <- forAll (Gen.element [AtPreview, AtMove, AtSwitch, AtAny])
  b <- genPointAt dex w
  cells0 <- forAll (genCells b)
  which <- forAll (Gen.element [(True, False), (False, True), (True, True)])
  let cells = [c | c <- cells0, not (transformedIn b (dcPlayer c) (dcMon c) || transformedIn b (other (dcPlayer c)) (dcFoe c))]
  case (ownTeam dex b P1, ownTeam dex b P2) of
    (Right t1, Right t2) -> do
      let r1 = if fst which then Just t1 else Nothing
          r2 = if snd which then Just t2 else Nothing
      batchOf dex b r1 r2 cells === batchOf dex b Nothing Nothing cells
    _ -> label "excluded: a side's own sets do not parse as a team"
  cover 50 "the own sets parsed" True

-- | At team preview, a battle replaced by teams that keep each member's species and gender (a fresh battle built from the replacement teams, with the same seed, draws the genders the
-- first one drew, and none where they are given) answers every cell as a fresh battle built from the replacement teams would, with nothing replaced.
replacedIsFreshAtPreview :: Dex -> Property
replacedIsFreshAtPreview dex = property $ do
  (tA1, tA2) <- forAll (teamsGen dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  let start t1 t2 = fst (runSample (mkSMGen seed) (startBattle dex t1 t2))
      bA = start tA1 tA2
  tB1 <- forAll (genReplacement dex bA P1)
  tB2 <- forAll (genReplacement dex bA P2)
  cells <- forAll (genCells bA)
  let bB = start tB1 tB2
  batchOf dex bA (Just tB1) (Just tB2) cells === batchOf dex bB Nothing Nothing cells

-- ---------------------------------------------------------------------------
-- The batch: invariants

batchInvariants :: Dex -> Property
batchInvariants dex = property $ do
  w <- forAll (Gen.element [AtPreview, AtMove, AtSwitch, AtAny])
  b <- genPointAt dex w
  cells <- forAll (genCells b)
  (r1, r2) <- forAll (genReplacements dex b)
  let results = batchOf dex b r1 r2 cells
      replaced = isJust r1 || isJust r2
      finished = case request b of Finished _ -> True; _ -> False
      size p = SV.length (sMons (sideOf p b))
      aliveAt p i = maybe False (\m -> not (monFainted m) && monHp m > 0) (sMons (sideOf p b) SV.!? i)
      badCell c = dcMon c < 0 || dcMon c >= size (dcPlayer c) || dcFoe c < 0 || dcFoe c >= size (other (dcPlayer c)) || dcSlot c < 0 || dcSlot c > 3
        || not (aliveAt (dcPlayer c) (dcMon c)) || not (aliveAt (other (dcPlayer c)) (dcFoe c))
      -- (with nothing replaced the attacker's moves are the battle's)
      slotMissing c = not replaced && maybe False (\m -> dcSlot c >= SV.length (monMoves m)) (sMons (sideOf (dcPlayer c) b) SV.!? dcMon c)
  length results === length cells
  -- one row each, the cells asked one at a time give the same rows
  results === concatMap (\c -> batchOf dex b r1 r2 [c]) cells
  forM_ (zip cells results) $ \(c, r) -> do
    annotate (show c ++ " " ++ show r)
    -- damage only with the statuses that carry it, and the highest roll is not below the lowest
    if brStatus r `elem` [BatchOk, BatchStandIn]
      then assert (brHigh r >= brLow r && brLow r >= 0)
      else (brHigh r, brLow r) === (0, 0)
    when (finished || badCell c || slotMissing c) (brStatus r === BatchInvalid)
    -- with nothing replaced, a status move is none (or invalid, where the Pokemon that comes in has fainted of the hazards)
    unless (replaced || badCell c) $ do
      let m = monOf b (Actor (dcPlayer c) (dcMon c))
          -- (a slot the Pokemon has no move in is an invalid cell)
          statusMove = maybe False (\ms -> not (mrDamaging (mvRule (moveData dex (msMove ms))))) (monMoves m SV.!? dcSlot c)
          bothActive = monActive m && monActive (monOf b (Actor (other (dcPlayer c)) (dcFoe c)))
      when statusMove (assert (brStatus r `elem` [BatchNone, BatchInvalid, BatchUnsupported]))
      when (statusMove && bothActive && not (dcTera c) && atWhere AtMove b) (brStatus r === BatchNone)
  -- a team of another size than the side's makes every cell invalid
  forM_ [P1, P2] $ \p -> when (size p >= 2) $ case parseTeam dex (Array (V.fromList [ownSetJson dex b p o | o <- [0 .. size p - 2]])) of
    Right short -> do
      assert (not (damageBatchFits b (if p == P1 then Just short else Nothing) (if p == P2 then Just short else Nothing)))
      let rs = batchOf dex b (if p == P1 then Just short else Nothing) (if p == P2 then Just short else Nothing) cells
      assert (all ((== BatchInvalid) . brStatus) rs)
    Left _ -> pure ()

-- ---------------------------------------------------------------------------
-- The batch: the switched state, and the stand-in

-- | The state of a side's Pokemon placed in the active slot as it is, with nothing run, written without the engine's own helper: the Pokemon is in slot 0 (the Pokemon there goes to its
-- place), active, the side has an active Pokemon, and the Pokemon it replaces is not active.
standInRef :: Battle -> (Int, Int) -> Battle
standInRef b0 (e1, e2) = foldl place b0 [(P1, e1), (P2, e2)]
  where
    place b (p, e)
      | e < 0 = b
      | otherwise =
          let s = sideOf p b
              slots = U.toList (sSlots s)
              front = case slots of x : _ -> x; [] -> e
              swapped = [if x == e then front else x | x <- drop 1 slots]
              newSlots = e : swapped
              mons = SV.imap (\i m -> if i == e then m {monActive = True} else if sHasActive s && i == front then m {monActive = False} else m) (sMons s)
          in modifySide p (\sd -> sd {sSlots = U.fromList newSlots, sMons = mons, sHasActive = True}) b

-- | Every cell, over battles at every request kind with sets replaced at times, is the damage range ('damageRangeAt') of the state the engine's own switch builds from the replaced
-- battle for the pair that comes in, read as the cell's attacker and defender being the active Pokemon and alive; where that switch would draw (it fails under the chance monad that
-- allows no draw) the state is the stand-in of 'standInRef' and the row's status is the stand-in's. Mirror teams at team preview, whose two leads tie in speed, make the draws.
batchIsSwitchedRange :: Dex -> Property
batchIsSwitchedRange dex = property $ do
  mirror <- forAll (Gen.frequency [(2, pure True), (1, pure False)])
  w <- forAll (Gen.frequency [(if mirror then 4 else 1, pure AtPreview), (2, pure AtMove), (1, pure AtSwitch), (1, pure AtAny)])
  b <- genPointWith dex (if mirror then (\(t, _) -> (t, t)) <$> teamsGen dex else teamsGen dex) w
  (r1, r2) <- forAll (genReplacements dex b)
  let sizeOf p = SV.length (sMons (sideOf p b))
      pairs = [(a, d) | a <- [0 .. sizeOf P1 - 1], d <- [0 .. sizeOf P2 - 1]]
      -- every move slot of the attacker, on both sides, against every foe Pokemon (with a Tera flag at times)
      cells = [DamageCell p (if p == P1 then a else d) s t (if p == P1 then d else a) | (a, d) <- pairs, p <- [P1, P2], s <- [0 .. 3], t <- [False, True], t == (s == 3)]
      b1 = replaceSets dex r1 r2 b
      finished = case request b of Finished _ -> True; _ -> False
      preview = bRequest b == ReqTeamPreview
      enters p i = if preview || not (monActive (monOf b1 (Actor p i))) then i else -1
      alive m = not (monFainted m) && monHp m > 0
      expectedFor c = case () of
        _ | finished -> (BatchResult BatchInvalid 0 0, False, False)
          | not (alive (monOf b1 (Actor p (dcMon c))) && alive (monOf b1 (Actor foe (dcFoe c)))) -> (BatchResult BatchInvalid 0 0, False, False)
          | (isJust (if p == P1 then r1 else r2) && transformedIn b1 p (dcMon c)) || (isJust (if foe == P1 then r1 else r2) && transformedIn b1 foe (dcFoe c)) -> (BatchResult BatchUnsupported 0 0, False, False)
          | otherwise ->
              let e = (if p == P1 then enters P1 (dcMon c) else enters P1 (dcFoe c), if p == P1 then enters P2 (dcFoe c) else enters P2 (dcMon c))
                  (bh, stood)
                    | e == (-1, -1) = (b1, False)
                    | otherwise = case hypotheticalSwitch dex (fst e) (snd e) b1 of
                        Right x -> (x, False)
                        Left _ -> (standInRef b1 e, True)
                  active = activeOrig (sideOf p bh) == dcMon c && activeOrig (sideOf foe bh) == dcFoe c
                  r = rangeCell (damageRangeAt False dex bh p (dcSlot c) (dcTera c))
              in if not active then (BatchResult BatchInvalid 0 0, False, False)
                 else (if stood && brStatus r == BatchOk then r {brStatus = BatchStandIn} else r, stood, e /= (-1, -1) && not stood)
        where p = dcPlayer c
              foe = other p
      got = batchOf dex b r1 r2 cells
      expected = map expectedFor cells
  got === [r | (r, _, _) <- expected]
  cover 3 "a stand-in state was read" (any (\(_, stood, _) -> stood) expected)
  cover 20 "a cell had damage" (any (\r -> brStatus r == BatchOk) got)
  cover 15 "a Pokemon came in by the engine's own switch" (any (\(_, _, switched) -> switched) expected)
