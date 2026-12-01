{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the damage query ('damageQuery'): its answer against the engine's own hit, and its invariants.
--
-- The reference for the numbers is the engine's real hit ('Engine.Turn.runMove' on the same decision point, with the draws the query assumed), which the
-- parity test checks against Showdown; nothing here is a hand-written expected damage.
module DamageQuery (damageProps, damageCovered) where

import Control.Monad (when)
import Control.Monad.Trans.State.Strict (State, runState, state)
import Data.Bits (shiftR)
import Data.List (find)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import Text.Read (readMaybe)
import qualified Data.Vector.Strict as SV
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (SMGen, mkSMGen, nextWord64)

import Engine
import Engine.Damage (hasAbilityByName, hasItemByName, monTypes, moveTypeMod)
import Engine.DamageQuery (DamageRange (..), damageRange)
import Engine.Dex (Dex (..), MoveData (..), SpeciesData (..), itemId, moveData, speciesData)
import Engine.Emit (identOf)
import Engine.Event (CondId (..))
import Engine.Rule (MoveRule (..))
import Engine.State
import qualified Engine.Monad as EM
import Engine.Turn (runMove, terastallize)
import Playout (advanceWhile, genLockTeams, genOneOffTeamsWith, genTeams, startBattle)

-- | The properties; @stat@ runs the ones with coverage statements until those are decided (the suite's @statistical@).
damageProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
damageProps dex n stat =
  [ ( fromString "the damage query agrees with a real hit: with the crit and roll draws it assumed, the target loses min(the query's entry, its HP), and an immune or damage-free answer deals no damage"
    , stat (agreesWithRealHit dex) )
  , ( fromString "the damage query's rolls never increase along the roll draw, a crit is at least a plain hit unless the crit chance is certain, a status move deals none, and it is invalid exactly when its conditions fail"
    , withTests (fromIntegral n) (queryInvariants dex) )
  , ( fromString "the damage range is entries 0 and 15 of the damage query's rolls, with the same outcome otherwise"
    , withTests (fromIntegral n) (rangeIsEndsOfRolls dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
damageCovered :: Dex -> [(String, Property)]
damageCovered dex = [("the damage query against a real hit", agreesWithRealHit dex)]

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
