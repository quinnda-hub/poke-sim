{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the damage query ('damageQuery'): its answer against the engine's own hit, and its invariants.
--
-- The reference for the numbers is the engine's real hit ('Engine.Turn.runMove' on the same decision point, with the draws the query assumed), which the
-- parity test checks against Showdown; nothing here is a hand-written expected damage.
module DamageQuery (damageProps, damageCovered, Where (..), teamsGen, kitTeams, pivotTeams, slowPivotTeams, ejectButtonTeams, forcedTeams, reviveTeams, genPointUntil, genPointWith, genCells, genReplacements, ownSetJson) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, runState, state)
import qualified Data.Aeson as A
import Data.Aeson (Value (..))
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Key (fromText)
import Data.Bits (shiftR)
import Data.List (find, nub)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.String (fromString)
import Data.Word (Word64)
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
import Engine.Choice (hardLocked)
import Engine.Damage (hasAbilityByName, hasItemByName, monTypes, moveTypeMod)
import Engine.DamageQuery (DamageRange (..), damageRange, damageRangeAt, damageSteady, hypotheticalSwitch, beingReplaced, movePending, replaceSets, unsupportedReplaced)
import Engine.Team (SetSpec (..), buildSide, teamSets)
import Engine.Dex (Dex (..), MoveData (..), SpeciesData (..), abilityId, itemId, moveData, moveSpec, speciesData, supportedAbilities, supportedItems, supportedMoves, supportedSpecies)
import Engine.Emit (identOf, moveFull)
import Engine.EmitCond (effText)
import Engine.Event (CondId (..), EventId (..), Prefix (..))
import Engine.Rule (MoveRule (..), Ohko (..))
import Engine.State
import qualified Engine.Monad as EM
import Engine.Turn (runMove, terastallize)
import Playout (advanceWhile, genLockTeams, genOneOffTeamsWith, genPivotTeams, genStatTeams, genTeams, genTeams10d, startBattle)

-- | The properties; @stat@ runs the ones with coverage statements until those are decided (the suite's @statistical@).
damageProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
damageProps dex n stat =
  [ ( fromString "the damage query agrees with a real hit: with the crit and roll draws it assumed, the target loses min(the query's entry, its HP), and an immune or damage-free answer deals no damage"
    , stat (agreesWithRealHit dex) )
  , ( fromString "after Charge, the damage query of Electro Shot is its second-turn hit as the engine makes it (the first turn ends the user's Charge): the check of the real-hit property, from a state where the user has used Charge"
    , stat (agreesAfterCharge dex) )
  , ( fromString "where no truncation changes a number the damage query's rolls do not increase along the roll draw and a crit is at least a plain hit unless the crit chance is certain, a status move deals none, and it is invalid exactly when its conditions fail"
    , withTests (fromIntegral n) (queryInvariants dex) )
  , ( fromString "the damage range is the greatest and the least of the damage query's rolls, with the same outcome otherwise"
    , withTests (fromIntegral n) (rangeIsExtremesOfRolls dex) )
  , ( fromString "hits around and above 65,535: the rolls are the damage's low 16 bits, as a real hit's, and the damage range and the batch are their greatest and least"
    , stat (truncatedHits dex) )
  , ( fromString "hits of millions, whose products pass 32 bits: the damage range and the batch are the greatest and the least of the damage query's rolls, the rolls are a real hit's, and where no truncation changes a number they do not increase"
    , stat (wrappedProducts dex) )
  , ( fromString "Endeavor: the damage query, the range and the batch answer the difference of the HPs, and 0 below it, whatever the difference (-1 too)"
    , stat (endeavorByDifference dex) )
  , ( fromString "a move asked about while its user is locked into another one is answered as if it could be chosen: Moongeist Beam under Electro Shot's lock ignores Shell Armor"
    , withTests 1 (lockedQuestion dex) )
  , ( fromString "damage batch: the cells of the two active Pokemon at a move request, with no set replaced, are the damage range (and the greatest and the least of the damage query's rolls)"
    , withTests (fromIntegral n) (batchActivePairIsRange dex) )
  , ( fromString "damage batch: a Pokemon on the bench that the foe's move then hits after a real switch to it takes at most and at least the damage of its cell, over the sixteen rolls, where the turn draws nothing else before the roll"
    , stat (benchTargetRealHit dex) )
  , ( fromString "damage batch: the check of a switched-in Pokemon's damage sets aside a hit that its Disguise took, one on a Substitute that was passed to it and one with a Gem, and checks the turns next to these"
    , withTests (fromIntegral n) (switchedHitExclusions dex) )
  , ( fromString "damage batch: the Pokemon that a Revival Blessing's request names comes back on the bench and the foe's move hits the user: its cell is invalid"
    , withTests (fromIntegral n) (revivalIsNoSwitch dex) )
  , ( fromString "damage batch: a bench Pokemon's cell is the damage range of its side's next move request after a real switch to it, where the turn changed nothing the formula reads"
    , stat (benchAttackerNextTurn dex) )
  , ( fromString "damage batch: replacing a side by its own sets (as the battle holds them now) changes no cell, at every request kind"
    , withTests (fromIntegral n) (ownSetsChangeNothing dex) )
  , ( fromString "damage batch: at team preview a side with replaced sets answers as a fresh battle built from the replacement teams (same species, genders and seed)"
    , withTests (fromIntegral n) (replacedIsFreshAtPreview dex) )
  , ( fromString "damage batch: at every request kind (replaced sets too) it is total, a row has lowest <= highest and zeros outside the statuses with damage, a status move is none, a bad index, slot, fainted Pokemon or finished battle or wrong-sized team is invalid, and the rows are the cells asked one at a time"
    , withTests (fromIntegral n) (batchInvariants dex) )
  , ( fromString "damage batch: a replaced spread, mid-battle, gives the stats and maximum HP of a Pokemon built fresh from the replacement set for the same species (Power Trick's swap kept, HP by the stated rounding), and a Pokemon whose stored stats were altered otherwise is unsupported in its cells"
    , stat (replacedSpreadMatchesFresh dex) )
  , ( fromString "damage batch: at team preview the cell of leads (i, j) is the damage range at the turn-1 move request of the real battle started with those leads, where the start made no draw"
    , stat (previewLeadsAreTurnOne dex) )
  , ( fromString "damage batch: regression cases (Stakeout at preview and at a replacement, a berry on Stealth Rock, a replaced spread after Power Trick, Trace on the bench, Lash Out on Sticky Web, a pivot's replacement, a Revival Blessing user, two switches at a move request, a slow pivot, an Eject Pack)"
    , withTests 1 (reviewCases dex) )
  , ( fromString "damage batch: at a switch request with no move of the foe queued (a replacement that ends a turn, a slow pivot's residual phase) the cells of the Pokemon that really switch in are the damage range at the next move request, exactly, and invalid where the real turn ends at another request"
    , stat (finishedTurnSwitch dex) )
  , ( fromString "damage batch: both sides really switching at a move request, the cells of the two new Pokemon are the damage range at the next move request, where the turn changed nothing the formula reads"
    , stat (bothSwitchNextTurn dex) )
  , ( fromString "damage batch: the states a replacement and a hypothetical switch build hold each side's stored reach (sReach) as recomputed from the side"
    , withTests (fromIntegral n) (switchedStatesHoldReach dex) )
  , ( fromString "damage batch: cells are grouped into states as stated (which pairs come in, in which turn), each is the damage range of the state 'hypotheticalSwitch' builds from the replaced battle (this restates the construction, calling the same functions) or of the independently written stand-in state when that switch would draw"
    , stat (batchIsSwitchedRange dex) )
  ]

-- | The property with coverage statements, for the long tier's full count with the statements set aside.
damageCovered :: Dex -> [(String, Property)]
damageCovered dex =
  [ ("the damage query against a real hit", agreesWithRealHit dex)
  , ("the damage query against a real hit after Charge", agreesAfterCharge dex)
  , ("the damage query's rolls past 65,535", truncatedHits dex)
  , ("the damage query's rolls where products pass 32 bits", wrappedProducts dex)
  , ("the damage query of Endeavor", endeavorByDifference dex)
  , ("the damage batch against a real switch and hit", benchTargetRealHit dex)
  , ("the damage batch of a bench attacker against the next move request", benchAttackerNextTurn dex)
  , ("the damage batch against the state the engine's switch builds", batchIsSwitchedRange dex)
  , ("the damage batch's replaced spreads against Pokemon built fresh", replacedSpreadMatchesFresh dex)
  , ("the damage batch's leads at team preview against the turn-1 request", previewLeadsAreTurnOne dex)
  , ("the damage batch's switches that finish a turn against the next move request", finishedTurnSwitch dex)
  , ("the damage batch's two switches at a move request against the next move request", bothSwitchNextTurn dex) ]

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

-- | Whether the target's Disguise or Ice Face took the hit of the real use: the ability's @-activate@ line for the target after the user's @|move|@ line. The ability's
-- @onDamage@ returns 0 (abilities.ts, disguise and iceface) and @spreadDamage@ still prints the move's @-damage@ line, with the HP unchanged (battle.ts), so the line is
-- there and reports no damage from the move. The query answers the raw damage, before this: such a use is @didNotLand@.
tookByAbility :: Dex -> Ident -> [Msg] -> Bool
tookByAbility dex target msgs = not (null [() | MActivate (Just i) (Full (EAbility a) : _) _ <- afterMove, i == target, abilityId dex a `elem` ["disguise", "iceface"]])
  where afterMove = drop 1 (dropWhile (not . isMoveLine) msgs)
        isMoveLine m = case m of MMove {} -> True; _ -> False

-- | Whether the first hit of the real use went to a Substitute of the target: the line of the Substitute that holds (`-activate`) or breaks (`-end`) stands before the first damage line. A later
-- hit of the move may reach the target.
tookBySubstitute :: Dex -> Ident -> [Msg] -> Bool
tookBySubstitute dex target msgs = any isSubstitute (saidOfFirstHit target msgs)
  where isSubstitute m = case m of
          MActivate (Just i) es _ -> i == target && es == [moveFull dex "substitute"]
          MEnd i es _ -> i == target && es == [effText dex "Substitute"]
          _ -> False

-- | The lines of the real use between the move line and the first damage line of the target: what was said of its first hit.
saidOfFirstHit :: Ident -> [Msg] -> [Msg]
saidOfFirstHit target msgs = takeWhile (not . isDamage) (drop 1 (dropWhile (not . isMoveLine) msgs))
  where isMoveLine m = case m of MMove {} -> True; _ -> False
        isDamage m = case m of MDamage i _ tags -> i == target && null [() | TFrom _ <- tags]; _ -> False

-- | Whether the target's Sturdy, Focus Sash or Focus Band left it 1 HP of the first hit: the line that each writes.
heldOn :: Dex -> Ident -> [Msg] -> Bool
heldOn dex target msgs = any held (saidOfFirstHit target msgs)
  where held m = case m of
          MAbility i es _ -> i == target && es == [effText dex "Sturdy"]
          MEndItem i ix _ -> i == target && itemId dex ix == "focussash"
          MActivate (Just i) es _ -> i == target && not (null [() | Full (EItem ix) <- es, itemId dex ix == "focusband"])
          _ -> False

-- | Whether the attacker used up a Gem for the first hit.
usedGem :: Dex -> Ident -> Ident -> [Msg] -> Bool
usedGem dex attacker target msgs = not (null [() | MEndItem i ix _ <- saidOfFirstHit target msgs, i == attacker, "gem" `T.isSuffixOf` itemId dex ix])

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
-- * @lockedElsewhere@: the user is locked into another move (Outrage, the second turn of a charge move), so no turn uses the slot's: the query answers as if it could be chosen, and
--   'runMove' would use it as the move of the lock (and take its @ignoreAbility@). 'lockedQuestion' has the case that showed it.
-- * @cured@: the user's status ended as it moved (it woke up, or thawed), before the move line: the query answers for the status as it stands, which Guts and Facade read.
-- * @gulpMissile@: Surf of a Cramorant with Gulp Missile ('gulps').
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
      let target = activeActor (other who) b0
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
      realHitAgrees dex b0 who teraWanted wantCrit r genSeed slot
  reportFlags flags

-- | The checks of the property for one decision point, player, slot, Terastallization asked, crit wanted, roll and seed of the real use's draws (the body of 'agreesWithRealHit', so that
-- a state of its own can be checked: see 'agreesAfterCharge').
realHitAgrees :: Dex -> Battle -> Player -> Bool -> Bool -> Int -> Word64 -> Int -> PropertyT IO Flags
realHitAgrees dex b0 who teraWanted wantCrit r genSeed slot = do
      let user = activeActor who b0
          target = activeActor (other who) b0
          am = activeMon who b0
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
          -- (the second line of a charge move is the move's own)
          calledAnother = or [(i, ix) /= (identOf bUse user, mvIx (moveData dex (msMove (monMoves am SV.! slot)))) | MMove i ix _ _ <- msgs0]
          -- the damage lines of a use that landed: none when the target's Disguise or Ice Face took the hit ('tookByAbility')
          landedLines ms = if tookByAbility dex targetId ms then [] else moveDamageLines targetId ms
          -- the move the real use announced is not the slot's: Encore (or a lock) overrides the choice
          overridden = case [ix | MMove _ ix _ _ <- msgs0] of
            (ix : _) -> ix /= mvIx (moveData dex (msMove (monMoves (monOf b0 user) SV.! slot)))
            [] -> False
          cured = not (null [() | MCureStatus i _ _ <- takeWhile (\m -> case m of MMove {} -> False; _ -> True) msgs0, i == identOf bUse user])
          lockedElsewhere = hardLocked am && monLastMove am /= mvIx (moveData dex (msMove (monMoves am SV.! slot)))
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
          _ | lockedElsewhere -> pure (excluded "lockedElsewhere")
          DamageRolls {} | cured -> pure (excluded "cured")
          DamageRolls {} | gulps dex am (moveData dex (msMove (monMoves am SV.! slot))) -> pure (excluded "gulpMissile")
          DamageUnsupported why -> case landedLines msgs0 of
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
                -- (what it has at the hit: a berry that weakens the hit may heal it first)
                hpAt = fromMaybe hpBefore . healthBeforeHit targetId
                survives hp expected = expected >= hp
                  && (hasItemByName dex b0 "focusband" tm || (hasItemByName dex b0 "focussash" tm && hp == monMaxHp tm)
                      || (hasAbilityByName dex b0 target "sturdy" && hp == monMaxHp tm)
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
              Nothing -> case landedLines msgs0 of
                [] -> pure (excluded "didNotLand")
                (h : _) -> do
                  let expected = fromMaybe 0 (listToMaybe rolls)
                  assert (all (== expected) rolls)
                  critRolls === Nothing
                  if behindSubstitute then pure (excluded "substitute") else if survives (hpAt msgs0) expected then pure (excluded "survives") else if gemHolder then pure (excluded "gem") else do
                    hpAt msgs0 - hpOfHealth h === min expected (hpAt msgs0)
                    pure (flagsOf msgs0)
              Just k -> do
                let crit = wantCrit
                    entries = if certain || (crit && possible) then fromMaybe rolls critRolls else rolls
                    expected = entries !! r
                    -- the crit draw: 0 hits, 1 does not (a draw of range 1 is always 0)
                    over = M.fromList ((k, r) : [(k - 1, if crit || hi == 1 then 0 else 1) | Just hi <- [critDraw k]])
                    (((_, _), msgsB), _) = real over
                case landedLines msgsB of
                  [] -> pure (excluded "didNotLand") -- (a confused user's hit on itself has a damage roll too: the draw found is that one)
                  (h : _) -> do
                    -- the crit draw's range is the query's crit chance, when a crit is possible and uncertain
                    when (possible && not certain) (fmap (\d -> (1, d)) (critDraw k) === Just (cn, cd))
                    if behindSubstitute then pure (excluded "substitute") else if survives (hpAt msgsB) expected then pure (excluded "survives") else if gemHolder then pure (excluded "gem") else do
                      hpAt msgsB - hpOfHealth h === min expected (hpAt msgsB)
                      pure (flagsOf msgsB)

-- | The labels and coverage statements of the cases the property checked.
reportFlags :: Flags -> PropertyT IO ()
reportFlags flags = do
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

-- | Electro Shot's second-turn hit after the user has used Charge. The real use's first turn (a whole 'runMove', whose AfterMove events run when the move only charges) ends the Charge
-- volatile (data/moves.ts 2304-2308: `onAfterMove` removes it after an Electric move that is not Charge), so the hit that follows is not doubled by it; the query answers that hit too.
-- The check is 'realHitAgrees', from the state where Charge has just been used, on teams whose every set has both moves.
agreesAfterCharge :: Dex -> Property
agreesAfterCharge dex = property $ do
  b0 <- genPointUntil dex (kitTeams [("pressure", "", pure ["charge", "electroshot"])] [] dex) isMovePoint
  who <- forAll Gen.enumBounded
  wantCrit <- forAll Gen.bool
  r <- forAll (Gen.int (Range.linear 0 15))
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  let user = activeActor who b0
      slotOf name = find (\i -> mvId (moveData dex (msMove (monMoves (activeMon who b0) SV.! i))) == name) [0 .. SV.length (monMoves (activeMon who b0)) - 1]
      holdsCharge b = SV.any (\(Volatile i _) -> i == fromEnum CCharge) (monVolatiles (monOf b user))
  case (isMovePoint b0, slotOf "charge", slotOf "electroshot") of
    (True, Just chargeSlot, Just shotSlot) -> do
      let bCharged = snd (fst (runPin M.empty (mkSMGen genSeed) (EM.runEng (runMove (bFormat b0) dex user chargeSlot) b0)))
      assert (holdsCharge bCharged)
      flags <- realHitAgrees dex bCharged who False wantCrit r genSeed shotSlot
      -- (the hit lands but for the target's immunity and the like: the kit teams have no ability or item that stops it)
      cover 50 "the second turn's hit landed and was checked" (fLanded flags && fCharge flags)
    _ -> discard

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
          -- entry 0 is the highest roll: the engine's roll index scales the damage by (100 - index) / 100
          let steady crit = damageSteady dex b0 who slot tera crit == Just True
          classify "a hit that no truncation changes" (steady False)
          when (steady False) (assert (descending rolls))
          assert (all (\x -> x >= 0 && x <= 65535) rolls) -- a damage callback gives 0 when there is nothing to return (Counter before a hit)
          case critRolls of
            Nothing -> (cn, cd) === (0, 1)
            Just cs -> do
              length cs === 16
              when (steady True) (assert (descending cs))
              assert (all (\x -> x >= 0 && x <= 65535) cs)
              cn === 1
              assert (cd `elem` [1, 2, 8, 24])
              -- the rolls of a critical hit are at least the plain ones, except where the crit chance is certain and `rolls` already are the critical hit's
              when (cd /= 1 && steady False && steady True) (assert (and (zipWith (>=) cs rolls)))
              when (cd == 1) (cs === rolls)
        DamageNone -> success
        _ -> success
      -- a status move deals none
      when (valid && not ogerponCrash) $ do
        let mv = moveData dex (msMove (monMoves am SV.! slot))
        when (not (mrDamaging (mvRule mv))) (result === DamageNone)

-- ---------------------------------------------------------------------------
-- The range function

-- | Whether a list of rolls does not increase.
descending :: [Int] -> Bool
descending xs = and (zipWith (>=) xs (drop 1 xs))

-- | The same of damages of some hundred thousand, of which the rolls are the low 16 bits: a damage that passes a multiple of 65,536 on the way down leaves a roll that is greater by nearly as much.
descendingLow16 :: [Int] -> Bool
descendingLow16 xs = and (zipWith (\x y -> x >= y || y - x > 32768) xs (drop 1 xs))

-- | 'damageRange' answers the greatest and the least of the rolls without a critical hit, of 'damageQuery''s @dmgRolls@ (the critical hit's when it
-- is certain, as there); every other answer has the same constructor (and the same reason, for an invalid query). The asks are those of the invariants property: any
-- slot (out of range too) and any Tera flag, at random move decision points.
rangeIsExtremesOfRolls :: Dex -> Property
rangeIsExtremesOfRolls dex = property $ do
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
        (DamageRolls rolls _ _, RangeRolls hi lo) -> (maximum rolls, minimum rolls) === (hi, lo)
        (DamageNone, RangeNone) -> success
        (DamageImmune, RangeImmune) -> success
        (DamageUnsupported _, RangeUnsupported _) -> success
        (DamageInvalid a, RangeInvalid b) -> a === b
        _ -> footnote "the outcomes differ" >> failure

-- | A team from its sets' fields, as JSON.
fieldsTeam :: Dex -> [[(T.Text, Value)]] -> Team
fieldsTeam dex sets = either (\e -> error ("a team was rejected: " ++ e)) id (parseTeam dex (Array (V.fromList [Object (KM.fromList [(fromText k, v) | (k, v) <- fields]) | fields <- sets])))

-- | A team of one Pokemon.
soloTeam :: Dex -> [(T.Text, Value)] -> Team
soloTeam dex fields = fieldsTeam dex [fields]

-- | The set's fields: species, ability, moves, level, EVs.
soloSet :: T.Text -> T.Text -> [T.Text] -> Int -> [(T.Text, Int)] -> [(T.Text, Value)]
soloSet sp ab ms lvl evs =
  [ ("species", String sp), ("ability", String ab), ("moves", Array (V.fromList (map String ms))), ("level", Number (fromIntegral lvl))
  , ("evs", Object (KM.fromList [(fromText k, Number (fromIntegral v)) | (k, v) <- evs])) ]

-- | One against one, at the first turn.
soloStart :: Dex -> Word64 -> [(T.Text, Value)] -> [(T.Text, Value)] -> Battle
soloStart dex seed s1 s2 = soloStep dex (fst (runSample (mkSMGen seed) (newBattle dex gen9ou (soloTeam dex s1) (soloTeam dex s2)))) (Team [1]) (Team [1])

soloStep :: Dex -> Battle -> Choice -> Choice -> Battle
soloStep dex b c1 c2 = either (error . show) id (fst (runSample (mkSMGen 7) (step dex b (Just c1, Just c2))))

-- | A strong attacker that has raised its Attack against a Pokemon of a low level: the formula gives more than 16 bits hold (battle-actions.ts 1899: `tr(baseDamage, 16)`). The rolls are held against
-- real hits by what they leave of the target, and against each other: the steps from roll to roll add up to what the damage loses from the first to the last, 15 hundredths of it (but for
-- roundings), which tells how many times 65,536 the first entry is short of it; the same damage must be congruent to the entry.
truncatedHits :: Dex -> Property
truncatedHits dex = property $ do
  lvl <- forAll (Gen.int (Range.constant 1 3))
  foe <- forAll (Gen.element ["geodude", "larvitar", "numel", "rhyhorn"]) -- (Water does four times the damage)
  atk <- forAll (Gen.element [0, 84, 252])
  raises <- forAll (Gen.int (Range.constant 1 3))
  r <- forAll (Gen.int (Range.linear 0 15))
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  let start = soloStart dex 3 (("nature", String "adamant") : soloSet "azumarill" "hugepower" ["waterfall", "swordsdance"] 100 [("atk", atk)]) (soloSet foe "noability" ["splash"] lvl [])
      b0 = iterate (\b -> soloStep dex b (Move 2) (Move 1)) start !! raises
  annotate (show (damageQuery dex b0 P1 0 False))
  case (damageQuery dex b0 P1 0 False, damageRange dex b0 P1 0 False) of
    (DamageRolls rolls (Just crits) _, RangeRolls hi lo) -> do
      (hi, lo) === (maximum rolls, minimum rolls)
      batchOf dex b0 Nothing Nothing [DamageCell P1 0 0 False 0] === [BatchResult BatchOk hi lo]
      assert (all (\x -> x >= 0 && x <= 65535) (rolls ++ crits))
      assert (descendingLow16 rolls && descendingLow16 crits)
      let first = fromMaybe 0 (listToMaybe rolls)
          fall = sum (zipWith (\x y -> (x - y) `mod` 65536) rolls (drop 1 rolls))
          short = [k | k <- [0 .. 40 :: Int], abs (15 * (first + 65536 * k) - 100 * fall) < 4000]
      annotate ("from the first roll to the last the damage falls by " ++ show fall)
      length short === 1
      flags <- realHitAgrees dex b0 P1 False False r genSeed 0
      cover 5 "the first and the last roll are not the greatest and the least" (take 1 rolls /= [hi] || drop 15 rolls /= [lo])
      cover 5 "every roll is truncated" (short /= [0] && take 1 rolls == [hi])
      cover 20 "every roll fits" (short == [0] && take 1 rolls == [hi])
      cover 50 "the real hit landed and was checked" (fLanded flags)
    other' -> footnote ("the query answered " ++ show other') >> failure

-- | The strongest hits there are: Mew raises its Special Attack and lowers the Special Defense of a foe of a low level, and passes the boosts in the turn of the foe's Glaive Rush to a
-- Chandelure that uses Blast Burn in the sun. A product of the formula then passes the 32 bits that it is cut to before it is divided ('Engine.Modifier.modify'), and the rolls are in no
-- order: the greatest and the least may both stand between a first roll and a last one that are in order.
wrappedProducts :: Dex -> Property
wrappedProducts dex = property $ do
  (ups, downs, spa, item, lvl, tera) <- forAll (Gen.frequency
    [ (1, pure (3, 3, 240, "choicespecs", 1, True))
    , (3, (,,,,,) <$> Gen.element [0, 0, 1, 2, 3] <*> Gen.element [0, 0, 1, 2, 3] <*> Gen.element [0, 84, 168, 240] <*> Gen.element ["choicespecs", ""] <*> Gen.element [1, 3, 50, 100] <*> Gen.bool) ])
  wantCrit <- forAll Gen.bool
  r <- forAll (Gen.int (Range.linear 0 15))
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  let mine = fieldsTeam dex
        [ soloSet "mew" "noability" ["nastyplot", "faketears", "batonpass", "splash"] 100 []
        , [("nature", String "hardy"), ("item", String item), ("teraType", String "Fire")] ++ soloSet "chandelure" "solarpower" ["blastburn"] 100 [("spa", spa)] ]
      theirs = soloTeam dex (("nature", String "hardy") : soloSet "snover" "fluffy" ["splash", "sunnyday", "glaiverush"] lvl [])
      play b cs = either (error . show) id (fst (runSample (mkSMGen 7) (step dex b cs)))
      both c1 c2 = (Just c1, Just c2)
      b0 = foldl play (fst (runSample (mkSMGen 3) (newBattle dex gen9ou mine theirs)))
        ([both (Team [1, 2]) (Team [1])] ++ replicate ups (both (Move 1) (Move 1)) ++ replicate downs (both (Move 2) (Move 1))
          ++ [both (Move 4) (Move 2), both (Move 3) (Move 3), (Just (Switch 2), Nothing)])
      full = damageQuery dex b0 P1 0 tera
      steady crit = damageSteady dex b0 P1 0 tera crit == Just True
  annotate (show full)
  case (full, damageRange dex b0 P1 0 tera) of
    (DamageRolls rolls (Just crits) _, RangeRolls hi lo) -> do
      (hi, lo) === (maximum rolls, minimum rolls)
      batchOf dex b0 Nothing Nothing [DamageCell P1 1 0 tera 0] === [BatchResult BatchOk hi lo]
      assert (all (\x -> x >= 0 && x <= 65535) (rolls ++ crits))
      when (steady False) (assert (descending rolls))
      when (steady True) (assert (descending crits))
      when (steady False && steady True) (assert (and (zipWith (>=) crits rolls)))
      flags <- realHitAgrees dex b0 P1 tera wantCrit r genSeed 0
      let (first, final) = (take 1 rolls, drop 15 rolls)
      cover 10 "both ends of the range stand between a first and a last roll that are in order" (first > final && first < [hi] && final > [lo])
      cover 3 "no truncation changes a number" (steady False && steady True)
      cover 40 "the real hit landed and was checked" (fLanded flags)
    other' -> footnote ("the query answered " ++ show other') >> failure

-- | Endeavor (data/moves.ts 4790: `target.getUndynamaxedHP() - pokemon.hp`) asked with every difference around 0. The engine's mark for a hit without a damage is none of them. (A difference
-- below 1 is no real hit: the move's @onTryImmunity@ fails it, which the query does not run.)
endeavorByDifference :: Dex -> Property
endeavorByDifference dex = property $ do
  hp <- forAll (Gen.int (Range.linear 5 300))
  by <- forAll (Gen.int (Range.linearFrom 0 (-4) 4))
  let start = soloStart dex 3 (soloSet "mew" "noability" ["endeavor"] 100 []) (soloSet "mew" "noability" ["splash"] 100 [])
      b0 = modifyMon (activeActor P1 start) (\m -> m {monHp = hp}) (modifyMon (activeActor P2 start) (\m -> m {monHp = hp + by}) start)
      expected = max 0 by
  damageQuery dex b0 P1 0 False === DamageRolls (replicate 16 expected) Nothing (0, 1)
  damageRange dex b0 P1 0 False === RangeRolls expected expected
  batchOf dex b0 Nothing Nothing [DamageCell P1 0 0 False 0] === [BatchResult BatchOk expected expected]
  cover 3 "the target has 1 HP less" (by == -1)

-- | A case that @the damage query agrees with a real hit@ found (hedgehog seed 8327908829188054424 618052522961198251, after 1,174 cases): the user is in the second turn of Electro Shot, and the
-- question is Moongeist Beam against Shell Armor. The query answers the hit that the move makes if it is chosen, which ignores the ability; the property used to hold it against a use of the move
-- under the lock, which no turn makes.
lockedQuestion :: Dex -> Property
lockedQuestion dex = property $ do
  let start = soloStart dex 3 (soloSet "lunala" "noability" ["moongeistbeam", "electroshot", "shadowball", "calmmind"] 100 []) (soloSet "mew" "shellarmor" ["splash"] 100 [])
      locked = soloStep dex start (Move 2) (Move 1)
      free = soloStep dex start (Move 4) (Move 1) -- (Calm Mind raises Special Attack by one stage, as the charge does)
      critChance slot = case damageQuery dex locked P1 slot False of
        DamageRolls _ _ (n, _) -> Just n
        _ -> Nothing
  legalChoices locked P1 === [Move 1] -- (the move of the lock)
  assert (isMovePoint locked && isMovePoint free)
  damageQuery dex locked P1 0 False === damageQuery dex free P1 0 False
  critChance 0 === Just 1
  critChance 1 === Just 0
  critChance 2 === Just 0
  forM_ [False, True] $ \crit -> do
    flags <- realHitAgrees dex locked P1 False crit 0 1 0
    fReason flags === Just "lockedElsewhere"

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
kitTeams = kitTeamsStyled plainStyle plainStyle

-- | How a kit team's sets are drawn: the level, and the fields that replace the usual ones (EVs, IVs, nature).
type Style = (Gen Int, [(T.Text, Value)])

plainStyle :: Style
plainStyle = (Gen.int (Range.linear 50 100), [])

-- | 'kitTeams' with a style for each side's sets.
kitTeamsStyled :: Style -> Style -> [(T.Text, T.Text, Gen [T.Text])] -> [T.Text] -> Dex -> Gen (Team, Team)
kitTeamsStyled style1 style2 kits needed dex = (,) <$> team style1 <*> team style2
  where
    -- (a kit the engine does not accept is an error, not a kit left out: a team generator that quietly drops a kit stops covering it)
    usable = [ if ab `elem` supportedAbilities dex && (T.null it || it `elem` supportedItems dex) then kit else error ("kitTeams: unsupported ability or item in the kit " ++ show (ab, it))
             | kit@(ab, it, _) <- kits ]
    ok ms = case filter (`notElem` supportedMoves dex) ms of
      [] -> ms
      bad -> error ("kitTeams: unsupported moves " ++ show bad)
    team (genLevel, extra) = do
      n <- Gen.int (Range.linear 2 4)
      sets <- Gen.list (Range.singleton n) (set genLevel extra)
      either (\e -> error ("a kit team was rejected: " ++ e)) pure (parseTeam dex (Array (V.fromList sets)))
    set genLevel extra = do
      (ab, it, genMoves) <- Gen.element (foldr seq () usable `seq` usable)
      ms <- ok <$> genMoves
      sp <- Gen.element (supportedSpecies dex)
      lvl <- genLevel
      let evs = Object (KM.fromList [(fromText "hp", Number 252), (fromText "atk", Number 252), (fromText "spa", Number 252), (fromText "spe", Number 252)])
          base = KM.fromList
            [ (fromText "species", String sp), (fromText "moves", Array (V.fromList (map String (ms ++ [m | m <- needed, m `elem` supportedMoves dex, m `notElem` ms] ))))
            , (fromText "ability", String ab), (fromText "item", String it), (fromText "level", Number (fromIntegral lvl)), (fromText "evs", evs) ]
      pure (Object (KM.union (KM.fromList [(fromText k, v) | (k, v) <- extra]) base))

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
defenderTeams dex = kitTeams [(ab, "", pool) | (w, ab) <- [(3, "intimidate"), (1, "drizzle"), (1, "drought"), (1, "electricsurge"), (1, "grassysurge"), (1, "psychicsurge"), (2, "stakeout")], _ <- [1 .. w :: Int]] [] dex
  where
    pool = take 4 <$> Gen.shuffle ["earthquake", "closecombat", "bodyslam", "flamethrower", "surf", "thunderbolt", "energyball", "psychic"]

-- | Sets with an entry ability of the kind above, U-turn and one other damaging move, with the speed EVs the other kits have, so that a side that pivots often moves first and leaves the
-- foe's damaging move queued behind the switch request.
pivotTeams :: Dex -> Gen (Team, Team)
pivotTeams dex = kitTeams [(ab, "", (\m -> ["uturn", m]) <$> Gen.element ["earthquake", "closecombat", "bodyslam", "flamethrower", "surf", "thunderbolt"]) | (w, ab) <- [(3, "intimidate"), (1, "drizzle"), (1, "drought"), (1, "electricsurge"), (1, "stakeout")], _ <- [1 .. w :: Int]] [] dex

-- | Sets that hold a berry or a cure and the hazard moves, so that a Pokemon comes in on Stealth Rock, Spikes or Toxic Spikes with an item that acts on entry.
hazardTeams :: Dex -> Gen (Team, Team)
hazardTeams dex = kitTeams [(ab, it, (\m -> ["stealthrock", "spikes", "toxicspikes", m]) <$> Gen.element ["earthquake", "bodyslam", "flamethrower", "surf"]) | ab <- ["intimidate", "pressure"], it <- ["sitrusberry", "sitrusberry", "lumberry", "aguavberry"]] [] dex

-- | Sets of Lash Out and Sticky Web, with Splash: an attacker that comes in on Sticky Web has its speed lowered in the turn it enters.
webTeams :: Dex -> Gen (Team, Team)
webTeams dex = kitTeams [(ab, "", pure ["lashout", "stickyweb"]) | ab <- ["pressure", "frisk"]] ["splash"] dex

-- | Sets with Stakeout (and Intimidate, a Download or a weather setter) and damaging moves, for leads at team preview.
previewTeams :: Dex -> Gen (Team, Team)
previewTeams dex = Gen.frequency [(1, teamsGen dex), (3, kitTeams [(ab, "", (\m -> [m, "earthquake"]) <$> Gen.element ["bodyslam", "flamethrower", "surf", "thunderbolt", "closecombat"]) | ab <- ["stakeout", "stakeout", "intimidate", "download", "drizzle", "intrepidsword"]] [] dex)]

-- | Sides whose pivot is slow and whose foe is fast, so that the pivot's switch request comes with only the residual phase queued behind it (U-turn and a foe that has moved already).
slowPivotTeams :: Dex -> Gen (Team, Team)
slowPivotTeams dex = kitTeamsStyled slow fast
  [(ab, "", (\m -> ["uturn", m]) <$> Gen.element ["earthquake", "closecombat", "bodyslam", "flamethrower", "surf"]) | (w, ab) <- [(3, "intimidate"), (1, "drizzle"), (1, "drought"), (2, "stakeout")], _ <- [1 .. w :: Int]] [] dex
  where
    slow = (Gen.int (Range.linear 50 100), [("nature", String "brave"), ("evs", stats [252, 252, 252, 252, 252, 0]), ("ivs", stats [31, 31, 31, 31, 31, 0])])
    fast = (Gen.int (Range.linear 50 100), [("nature", String "jolly")])
    stats xs = Object (KM.fromList [(fromText k, Number x) | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] xs])

-- | Sets of a low level with damaging moves and entry abilities, whose Pokemon faint in the turn often, so that replacements come at the end of turns.
frailTeams :: Dex -> Gen (Team, Team)
frailTeams dex = kitTeamsStyled style style
  [(ab, "", (\m -> [m, "earthquake"]) <$> Gen.element ["closecombat", "bodyslam", "flamethrower", "surf", "thunderbolt"]) | (w, ab) <- [(3, "intimidate"), (1, "drizzle"), (1, "drought"), (1, "download"), (1, "stakeout")], _ <- [1 .. w :: Int]] [] dex
  where style = (Gen.int (Range.linear 5 15), [])

-- | Sets with Eject Pack and Intimidate: a Pokemon that comes in makes a switch of its own, which the hit that was assumed cannot follow. (An Emergency Exit kit with hazard moves was
-- here too, and was never generated: the engine does not accept that ability, and 'kitTeams' used to leave such a kit out without a word. Add it back with the ability.)
forcedTeams :: Dex -> Gen (Team, Team)
forcedTeams dex = kitTeams
  [("intimidate", "ejectpack", (\m -> [m, "earthquake"]) <$> Gen.element ["bodyslam", "flamethrower", "surf"]) | _ <- [1 .. 3 :: Int]] [] dex

-- | Sets with an Eject Button on a slow side against a fast one with damaging moves: the holder is hit, and forced out, before it has moved, so its own move is still queued at the
-- switch request (and a fast holder that is hit after it moved leaves only the residual phase queued).
ejectButtonTeams :: Dex -> Gen (Team, Team)
ejectButtonTeams dex = kitTeamsStyled slow fast
  [(ab, "ejectbutton", (\m -> [m, "earthquake"]) <$> Gen.element ["closecombat", "bodyslam", "flamethrower", "surf"]) | (w, ab) <- [(2, "intimidate"), (1, "drizzle"), (3, "stakeout")], _ <- [1 .. w :: Int]] [] dex
  where
    slow = (Gen.int (Range.linear 80 100), [("nature", String "brave"), ("evs", stats [252, 252, 252, 252, 252, 0]), ("ivs", stats [31, 31, 31, 31, 31, 0])])
    fast = (Gen.int (Range.linear 50 70), [("nature", String "jolly")])
    stats xs = Object (KM.fromList [(fromText k, Number x) | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] xs])

-- | Sets of a low level with Revival Blessing and another move, on both sides: Pokemon faint early, and a user that has a fainted teammate chooses the move now and then.
reviveTeams :: Dex -> Gen (Team, Team)
reviveTeams dex = kitTeamsStyled style style
  [(ab, "", (\m -> ["revivalblessing", m]) <$> Gen.element ["earthquake", "bodyslam", "flamethrower", "uturn"]) | ab <- ["intimidate", "pressure", "stakeout"]] [] dex
  where style = (Gen.int (Range.linear 5 15), [])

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

-- | A battle advanced with random legal choices to the first decision point where the predicate holds (or to the end of the battle, which a caller sets aside), for the points
-- that 'genPointWith' reaches too rarely: a request with a given flag, say.
genPointUntil :: Dex -> Gen (Team, Team) -> (Battle -> Bool) -> PropertyT IO Battle
genPointUntil dex teams p = do
  (t1, t2) <- forAll teams
  seed <- forAll (Gen.word64 Range.linearBounded)
  evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex 0 p)))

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
-- the greatest and the least of the damage query's.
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
          DamageRolls rolls _ _ -> (maximum rolls, minimum rolls) === (brHigh r, brLow r)
          other' -> footnote ("the query answered " ++ show other') >> failure

-- | The log of a turn up to the residual (which opens with a blank line after the first move): what the moves did, without the damage of weather, status and the like that follows.
beforeResidual :: [Msg] -> [Msg]
beforeResidual msgs = pre ++ takeWhile (not . isBlank) post
  where
    (pre, post) = break isMoveLine msgs
    isMoveLine m = case m of MMove {} -> True; _ -> False
    isBlank m = case m of MBlank -> True; _ -> False

-- | The log of a turn up to the end of its first use of a move: to the next move line (a move that the first one calls, a dance that a Dancer repeats, a move that Magic Bounce sends back), or to the residual.
firstUse :: [Msg] -> [Msg]
firstUse msgs = case break isMoveLine (beforeResidual msgs) of
  (pre, m : rest) -> pre ++ m : takeWhile (not . isMoveLine) rest
  (pre, []) -> pre
  where isMoveLine m = case m of MMove {} -> True; _ -> False

-- | The lines with the active Pokemon of each side named by these team indexes, in the messages that the checks of a hit read. A side has one active Pokemon, which a line names by its disguise while it is
-- under Illusion.
unmasked :: (Player -> Int) -> [Msg] -> [Msg]
unmasked orig = map line
  where
    name i@(Ident p _ active) = if active then Ident p (orig p) True else i
    line m = case m of
      MSwitch i d h ts -> MSwitch (name i) d h ts
      MMove i ix t ts -> MMove (name i) ix t ts
      MDamage i h ts -> MDamage (name i) h ts
      MHeal i h ts -> MHeal (name i) h ts
      MActivate i es ts -> MActivate (name <$> i) es ts
      MEnd i es ts -> MEnd (name i) es ts
      MAbility i es ts -> MAbility (name i) es ts
      MEndItem i ix ts -> MEndItem (name i) ix ts
      MCureStatus i st ts -> MCureStatus (name i) st ts
      MCant i es ts -> MCant (name i) es ts
      MFaint i -> MFaint (name i)
      _ -> m

-- | What the residual phase of a turn logged: the lines between the blank line that opens it and @upkeep@ (empty when it did nothing that shows, or the turn had none).
residualLines :: [Msg] -> [Msg]
residualLines msgs = case break isUpkeep (reverse msgs) of
  (_, _ : before) -> reverse (takeWhile (not . isBlank) before)
  _ -> []
  where
    isUpkeep m = case m of MUpkeep -> True; _ -> False
    isBlank m = case m of MBlank -> True; _ -> False

-- | The HP that the target had when the first hit of the real use took its damage, from the last health the log showed for it before that (hazards and a berry as it came in, the healing of a berry that weakened
-- the hit).
healthBeforeHit :: Ident -> [Msg] -> Maybe Int
healthBeforeHit target msgs = listToMaybe (reverse (mapMaybe shown (takeWhile (not . isMoveLine) msgs ++ saidOfFirstHit target msgs)))
  where
    isMoveLine m = case m of MMove {} -> True; _ -> False
    shown m = case m of
      MSwitch i _ h _ | i == target -> Just (hpOfHealth h)
      MDamage i h _ | i == target -> Just (hpOfHealth h)
      MHeal i h _ | i == target -> Just (hpOfHealth h)
      _ -> Nothing

-- | Surf of a Cramorant with Gulp Missile: its forme change just before the hit (a @TryPrimaryHit@ step, which the query does not run) computes its stats anew, without what a Power Split made of them.
gulps :: Dex -> Mon -> MoveData -> Bool
gulps dex m mv = mvId mv == "surf" && abilityId dex (monAbility m) == "gulpmissile" && spId (speciesData dex (monSpecies m)) == "cramorant"

-- | A bench Pokemon of one side is the foe's target: that side switches to it and the other side uses a move of its active Pokemon, in a real 'step' (the log of the omniscient channel;
-- at a move request both choose, at a switch request, such as a pivot's, only the side that must switch does and the foe's move is the one queued behind it);
-- the most and the least that the move takes from it, over the sixteen damage rolls, are the cell's (the attacker's slot against that bench Pokemon), with the draws of the turn before the roll
-- pinned to the hit that the cell assumes.
--
-- The hypotheses, each a counted exclusion and not a discard: the case has a switch and a move to choose; the cell answers with damage (not the stand-in, not none, immune or
-- unsupported) of the state after the engine's own switch, which makes no draw; the first damage roll of the step, if it has one, is preceded only by accuracy draws (range 100, pinned to a hit) and the critical-hit draw immediately before it (pinned to
-- no crit, or to the certain one); the move is the slot's (no lock or Struggle overrides it) and lands on the new Pokemon, its first hit neither on a Substitute that was passed to it
-- ('tookBySubstitute') nor taken by its Disguise or Ice Face ('tookByAbility'), and its power not raised by a Gem that it used up ('usedGem'). All of these are read from the log of the turn, as far as the
-- foe's use of its move goes ('firstUse') and with both Pokemon by their own names ('unmasked'). Two things change the foe between what the query reads, the state after the switch, and its hit, and its power
-- may hang on them: an item that it used up as the turn's choices were made (a Custap Berry, before the switch), and a status that ended as it moved (it woke up, or its move thaws it); and so may its stats on
-- Gulp Missile's forme change ('gulps'). These are set aside. The HP the target
-- had at the hit is read from the log too ('healthBeforeHit'); the damage taken is min(the cell's greatest or least, that HP), where a target that an ability or an item left 1 HP ('heldOn') counts as
-- one that lost all. 'switchedHitExclusions' has a turn for each of these.
benchTargetRealHit :: Dex -> Property
benchTargetRealHit dex = property $ do
  w <- forAll (Gen.element [AtMove, AtSwitch])
  b0 <- genPointWith dex (if w == AtSwitch then Gen.frequency [(1, entryTeams dex), (3, pivotTeams dex)] else Gen.frequency [(1, entryTeams dex), (2, defenderTeams dex), (2, hazardTeams dex), (2, forcedTeams dex)]) w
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
      aside why = label (fromString ("excluded: " ++ why)) >> pure (Left why, False, (False, False, False))
  (outcome, mattered, (hazardBerry, stakeoutFoe, invalidPending)) <- if isNothing switcher then aside "not a move request or a switch request of one side" else if null switches || null oMoves then aside "no switch, or no move of the foe" else if monSwitchFlag (activeMon s b0) == SwitchRevive then aside "the request is a revival's" else do
    n <- forAll (Gen.element switches)
    (slotK, oChoice) <- forAll (Gen.element oMoves)
    r <- forAll (Gen.int (Range.constant 0 15)) -- (whose run is looked at; what it took, and the other fifteen's, is compared)
    genSeed <- forAll (Gen.word64 Range.linearBounded)
    switchedHitAgrees dex b0 s n slotK oChoice r genSeed
  let checked = either (const False) (const True) outcome
  when checked (label (fromString ("checked at a " ++ (if w == AtSwitch then "switch" else "move") ++ " request")))
  cover 10 "the damage taken was checked against the cell" checked
  cover 2 "the damage taken was checked where the switch-in changed the damage" mattered
  -- (the classes this property exists for)
  cover 2 "checked at a switch request" (checked && w == AtSwitch)
  cover 1 "checked where the entering Pokemon came in on hazards holding a berry" (checked && hazardBerry)
  cover 0.5 "checked where the foe's Stakeout met the entering Pokemon" (checked && stakeoutFoe)
  cover 0.5 "checked: invalid, the real turn ended at a switch request" (checked && invalidPending)

-- | The checks of 'benchTargetRealHit' for one decision point: player @s@ switches to its @n@-th Pokemon and the foe uses the move of slot @slotK@ with its choice, if it is asked for one. Why the
-- case was set aside, if it was, or else the cell's status; whether the switch-in changed the damage; and the classes of the coverage statements.
switchedHitAgrees :: Dex -> Battle -> Player -> Int -> Int -> Maybe Choice -> Int -> Word64 -> PropertyT IO (Either String BatchStatus, Bool, (Bool, Bool, Bool))
switchedHitAgrees dex b0 s n slotK oChoice r genSeed = do
    let o = other s
        target = sSlots (sideOf s b0) U.! (n - 1)
        am = activeMon o b0
        cell = DamageCell o (activeOrig (sideOf o b0)) slotK False target
        result = fromMaybe (BatchResult BatchInvalid 0 0) (listToMaybe (batchOf dex b0 Nothing Nothing [cell]))
        choices = if s == P1 then (Just (Switch n), oChoice) else (oChoice, Just (Switch n))
        run over = runPin over (mkSMGen genSeed) (runLogged (const 0) (step dex b0 choices))
        -- what the turn said up to the end of the foe's use of its move, the two Pokemon by their own names
        saidOf ((_, ms), _) = unmasked (\p -> if p == s then target else activeOrig (sideOf o b0)) (firstUse ms)
        -- the entry as the query makes it: where it draws (a tie of the speeds), the cell is that of the stand-in
        ents = if s == P1 then (target, -1) else (-1, target)
        entryDraws = either (const True) (const False) (uncurry (hypotheticalSwitch dex) ents False b0)
        bare = rangeCell (damageRangeAt False dex (standInRef b0 ents) o slotK False)
        isEntry m = case m of MSwitch i _ _ _ -> i == targetId; _ -> False
        isAccuracy (_, (lo, hi, _)) = lo == 0 && hi == 100
        -- (a draw among one value, Trace's with one foe, a critical hit's where it is certain: it decides nothing)
        isCertain (_, (lo, hi, _)) = hi - lo == 1
        -- the accuracy draws that come first, pinned to a hit (a miss would end the move before its other draws)
        leading = takeWhile (\d -> isAccuracy d || isCertain d) (zip [0 :: Int ..] (snd (run M.empty)))
        hits = M.fromList [(j, 0) | d@(j, _) <- leading, isAccuracy d]
        (_, draws0) = run hits
        targetId = Ident s target True
        entrant = abilityId dex (monAbility (monOf b0 (Actor s target)))
        attackerId = Ident o (activeOrig (sideOf o b0)) True
        slotMove = moveData dex (maybe 0 msMove (monMoves am SV.!? slotK))
        -- (a move that has its damage from a callback, a number or the target's HP rolls none, and a roll in its turn is another move's: a Future Sight's)
        rolls = not (mrOhko (mvRule slotMove) /= NoOhko || isJust (mrDamage (mvRule slotMove)) || isJust (moveSpec slotMove POwn EvDamageCallback))
        rollIx = if rolls then fst <$> find (\(_, (lo, hi, _)) -> lo == 0 && hi == 16) (zip [0 :: Int ..] draws0) else Nothing
        -- what precedes the roll: accuracy draws, and perhaps the crit draw last
        pinning ix =
          let pre = filter (not . isCertain) (zip [0 :: Int ..] (take ix draws0))
          in case reverse pre of
               ((i, (lo, hi, _)) : rest) | lo == 0, hi `elem` [2, 8, 24], all isAccuracy rest, not (mrWillCrit (mvRule slotMove)) -> Just (M.fromList ((i, 1) : [(j, 0) | (j, _) <- rest]))
               _ | all isAccuracy pre -> Just (M.fromList [(j, 0) | (j, _) <- pre])
               _ -> Nothing
        -- the turn with each of the sixteen rolls, or the one turn of a move that rolls no damage (Seismic Toss)
        turns = case rollIx of
          Just ix -> (\pins -> [M.insert ix k pins | k <- [0 .. 15]]) <$> pinning ix
          Nothing -> Just [hits]
        aside why = label (fromString ("excluded: " ++ why)) >> pure (Left why, False, (False, False, False))
    annotate ("result: " ++ show result)
    case (result, turns) of
      -- (whatever the cell says, it says of the stand-in, which 'batchIsSwitchedRange' checks)
      _ | entryDraws -> aside "the switch draws"
      (BatchResult BatchOk hi lo, Just overs) -> do
        let runs = map run overs
            (_, drawsB) = runs !! (r `mod` length runs)
            msgsB = saidOf (runs !! (r `mod` length runs))
            -- the pinned run makes the same draws up to the roll (pinning a draw that is no accuracy test, an item's chance for one, changes the turn)
            rangesOf = map (\(l, h, _) -> (l, h)) . take (maybe (length leading) (+ 1) rollIx)
            sameDraws = rangesOf drawsB == rangesOf draws0
            firstMove = listToMaybe [ix' | MMove i ix' _ _ <- msgsB, i == attackerId]
            usedUp = [() | MEndItem i _ _ <- takeWhile (not . isEntry) msgsB, i == attackerId]
            cured = [() | MCureStatus i _ _ <- takeWhile (\m -> case m of MMove {} -> False; _ -> True) msgsB, i == attackerId]
            tm = monOf b0 (Actor s target)
        annotate ("draws: " ++ show draws0)
        annotate ("log: " ++ show msgsB)
        case (moveDamageLines targetId msgsB, healthBeforeHit targetId msgsB) of
          _ | not sameDraws -> aside "pinning the draws changed the turn"
          _ | firstMove /= Just (mvIx slotMove) -> aside "the first move is not the slot's"
          ([], _) -> aside "the move did not land"
          _ | not (null usedUp) -> aside "the foe used up an item before the switch"
          _ | not (null cured) -> aside "the foe's status ended as it moved"
          _ | gulps dex am slotMove -> aside "Gulp Missile's forme change"
          _ | tookByAbility dex targetId msgsB -> aside "Disguise or Ice Face took the hit"
          _ | tookBySubstitute dex targetId msgsB -> aside "the first hit went to a Substitute"
          _ | rolls && usedGem dex attackerId targetId msgsB -> aside "a Gem"   -- (it raises the base power, which a damage without a roll has not)
          (_, Nothing) -> aside "no HP shown before the hit"
          (_ : _, Just hp) -> do
            let -- what the hit takes of the HP (a damage of which the low 16 bits are 0 shows no line), and whether an ability or an item left the target the last 1 of it
                outcome turn = let ms = saidOf turn in (heldOn dex targetId ms, maybe 0 ((hp -) . hpOfHealth) (listToMaybe (moveDamageLines targetId ms)))
                outcomes = map outcome runs
                -- a target that held on took a damage of all its HP at least
                losses = [if held then hp else loss | (held, loss) <- outcomes]
                -- (False Swipe and Hold Back leave 1 HP, without a line that says so)
                most = if mvId slotMove `elem` ["falseswipe", "holdback"] then hp - 1 else hp
            nub (map (healthBeforeHit targetId . saidOf) runs) === [Just hp]
            [loss | (True, loss) <- outcomes] === [hp - 1 | (True, _) <- outcomes]
            (maximum losses, minimum losses) === (min hi most, min lo most)
            when (any fst outcomes) (label "checked: an ability or an item left the target 1 HP")
            when (isNothing rollIx) (label "checked: a damage without a roll")
            -- (whether the switch-in mattered: the cell is not what the Pokemon placed in the slot with no event would give)
            pure (Right BatchOk, bare /= result, (itemId dex (monItem tm) `elem` ["sitrusberry", "lumberry", "aguavberry"] && not (SV.null (sConds (sideOf s b0))), abilityId dex (monAbility am) == "stakeout", False))
      (BatchResult BatchOk _ _, Nothing) -> aside "a draw other than accuracy and the crit before the roll"
      -- a cell with no damage to give (none, immune, or invalid: the target fainted of the hazards as it came in) is checked against the real turn too: the foe's move deals the target no damage
      -- (the move itself, not one that it calls: 'firstUse'; with the accuracy pinned to a hit, so that a miss is not taken for a move that does no damage)
      (BatchResult st _ _, _) | st `elem` [BatchNone, BatchImmune, BatchInvalid] -> do
        let turn@((rAfter, _), _) = run hits
            msgsB = saidOf turn
            movesOf = [ix' | MMove i ix' _ _ <- msgsB, i == attackerId]
            -- why a cell is invalid, which the battle before the turn or the entry alone must show, before the foe does anything: the foe had fainted or was to be replaced itself, the target fainted as it came in, or
            -- the turn stopped there at a switch request (a switch the entry forced: Eject Pack, Emergency Exit), or the battle ended
            foeGone = null movesOf && (monFainted am || monHp am <= 0 || beingReplaced am)
            (entry, next) = break (\m -> case m of MMove {} -> True; MCant {} -> True; MBlank -> True; _ -> False) (dropWhile (not . isEntry) msgsB)
            targetFainted = not (null [() | MFaint i <- entry, i == targetId])
            pendingSwitch = null next && either (const False) (\ba -> case request ba of Awaiting SwitchRequest _ _ -> True; Finished _ -> True; _ -> False) rAfter
        annotate ("log: " ++ show msgsB)
        if st /= BatchInvalid && movesOf /= [mvIx slotMove] then aside "the first move is not the slot's"
          -- (a damaging move may do none for a reason that is not the cell's: a miss, a failure (a Sucker Punch against the switch), a hit that is to come (Future Sight, a charge), a Substitute that took it,
          -- or an immunity that the query does not ask for (Dream Eater's against a Pokemon that is awake, Endeavor's against one with no more HP, a one-hit knockout's, one that another ability than Levitate gives, which
          -- the line names: Bulletproof) or may not reach (Present and Shell Side Arm, the two moves whose preparation can draw: unsupported). A damage line is no such case: it contradicts the cell)
          else if st /= BatchInvalid && not (mvStatus slotMove) && null (moveDamageLines targetId msgsB) && null [() | mvId slotMove `notElem` ["dreameater", "endeavor", "present", "shellsidearm"], mrOhko (mvRule slotMove) == NoOhko, MImmune i _ ts <- msgsB, i == targetId, null ts || entrant == "levitate"] then aside "a damaging move without damage that met no immunity"
          else do
            moveDamageLines targetId msgsB === []
            when (st == BatchInvalid) (assert (foeGone || targetFainted || pendingSwitch))
            -- (a status move has no damage to give; a damaging one is here for an immunity that the query asks for)
            when (st /= BatchInvalid) (st === (if mvStatus slotMove then BatchNone else BatchImmune))
            label (fromString ("checked: no damage, the cell is " ++ show st))
            when (st == BatchInvalid && foeGone) (label "checked: invalid, the foe was gone")
            when (st == BatchInvalid && pendingSwitch) (label "checked: invalid, the turn stopped at a switch request as the target came in")
            when (st == BatchInvalid && targetFainted) (label "checked: invalid, the target fainted on entry")
            pure (Right st, False, (False, False, st == BatchInvalid && pendingSwitch))
      (BatchResult st _ _, _) -> aside ("the cell is " ++ show st)

-- | Named turns for the checks of 'benchTargetRealHit': those that it must set aside, each for its reason, and next to them those that it must check. The first damage line is not the first hit's
-- damage where a Disguise takes the hit or where the Pokemon comes in behind the Substitute of a Shed Tail, and the damage is not the cell's where the attacker's Gem is used up. It is, in the same
-- turns without an ability, after a U-turn, and with a Gem of another type; where Sturdy (the Pokemon's own, or one that Imposter copied), a Focus Sash or False Swipe leaves it 1 HP; where
-- Mold Breaker ignores that Sturdy; and for a damage without a roll. (The check of a hit on the Pokemon that is there, 'realHitAgrees', sets the hit of a Pokemon that wakes up aside too.)
switchedHitExclusions :: Dex -> Property
switchedHitExclusions dex = property $ do
  r <- forAll (Gen.int (Range.constant 0 15))
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  let hardy = (("nature", String "hardy") :)
      holding item = (("item", String item) :)
      play b cs = either (error . show) id (fst (runSample (mkSMGen 7) (step dex b cs)))
      start mine theirs = play (fst (runSample (mkSMGen 3) (newBattle dex gen9ou (fieldsTeam dex (map hardy mine)) (fieldsTeam dex (map hardy theirs))))) (Just (Team [1 .. length mine]), Just (Team [1 .. length theirs]))
      mew mv = soloSet "mew" "noability" [mv] 100 []
      mon sp ab = soloSet sp ab ["splash"]
      -- the foe's lead leaves for its second Pokemon at the request for moves
      leaving b = switchedHitAgrees dex b P2 2 0 (Just (Move 1)) r genSeed
      replacing mine theirs = leaving (start mine theirs)
      -- the same after some turns
      -- a Pokemon with Guts that slept for its Rest and wakes up as it moves
      waking theirs = foldl play (withHp 2 (start [soloSet "conkeldurr" "guts" ["drainpunch", "rest"] 100 []] theirs)) [(Just (Move k), Just (Move 1)) | k <- [2, 1, 1]]
      splitten = play (start [soloSet "cramorant" "gulpmissile" ["surf", "splash"] 100 []] [soloSet "smeargle" "noability" ["splash", "powersplit"] 100 [], blissey]) (Just (Move 2), Just (Move 2))
      later mine theirs = leaving . foldl play (start mine theirs) . map (\(k1, k2) -> (Just (Move k1), Just (Move k2)))
      withHp part b = modifyMon (activeActor P1 b) (\m -> m {monHp = monMaxHp m `div` part}) b
      replaced mine theirs = replacing [mine] [mon "snorlax" "noability" 100 [], theirs]
      blissey = mon "blissey" "noability" 100 []
      -- the foe's lead has made way with a move of its own, and the other move is still to come
      madeWay mv = play (start [mew "doublekick"] [soloSet "cyclizar" "noability" [mv] 100 [], mon "chansey" "noability" 100 []]) (Just (Move 1), Just (Move 1))
      why (x, _, _) = x
  request (madeWay "shedtail") === Awaiting SwitchRequest False True
  request (madeWay "uturn") === Awaiting SwitchRequest False True
  aside <- mapM (fmap why)
    [ replaced (mew "earthquake") (mon "mimikyu" "disguise" 100 [])
    , switchedHitAgrees dex (madeWay "shedtail") P2 2 0 Nothing r genSeed
    , replaced (holding "normalgem" (mew "bodyslam")) (mon "chansey" "noability" 100 [])
    -- (equally fast: the order of the two at the switch is drawn. The stand-in Ditto is Normal, and the real one a Gengar)
    , replacing [soloSet "gengar" "noability" ["shadowball"] 100 []] [mon "gengar" "noability" 100 [], mon "ditto" "imposter" 100 []]
    -- Acrobatics after the Custap Berry; and Guts, of one that slept for its Rest
    , leaving (withHp 4 (start [holding "custapberry" (soloSet "talonflame" "flamebody" ["acrobatics"] 100 [])] [mon "snorlax" "noability" 100 [], mon "dondozo" "noability" 100 []]))
    , leaving (waking [mon "snorlax" "noability" 100 [], blissey])
    -- Surf of a Cramorant that had half its Special Attack taken; and a Fake Out after the first turn, which fails before the Ghost's immunity is asked for
    , leaving splitten
    , later [soloSet "mew" "noability" ["fakeout", "splash"] 100 []] [mon "snorlax" "noability" 100 [], mon "gengar" "noability" 100 []] [(2, 1)] ]
  aside === map Left ["Disguise or Ice Face took the hit", "the first hit went to a Substitute", "a Gem", "the switch draws", "the foe used up an item before the switch", "the foe's status ended as it moved"
                     , "Gulp Missile's forme change", "a damaging move without damage that met no immunity"]
  gulping <- realHitAgrees dex splitten P1 False False r genSeed 0
  fReason gulping === Just "gulpMissile"
  awake <- realHitAgrees dex (waking [mon "snorlax" "noability" 100 [], blissey]) P1 False False r genSeed 0
  fReason awake === Just "cured"
  checked <- mapM (fmap why)
    [ replaced (mew "earthquake") (mon "mimikyu" "noability" 100 [])
    , switchedHitAgrees dex (madeWay "uturn") P2 2 0 Nothing r genSeed
    , replaced (holding "normalgem" (mew "earthquake")) (mon "chansey" "noability" 100 [])
    , replaced (mew "earthquake") (mon "geodude" "sturdy" 1 [])
    , replaced (soloSet "excadrill" "moldbreaker" ["earthquake"] 100 []) (mon "geodude" "sturdy" 1 [])
    , replaced (soloSet "donphan" "sturdy" ["earthquake"] 100 []) (holding "choicescarf" (mon "ditto" "imposter" 1 []))
    , replaced (mew "earthquake") (holding "focussash" (mon "pichu" "noability" 1 []))
    , replaced (mew "falseswipe") (mon "geodude" "noability" 1 [])
    , replaced (mew "seismictoss") (mon "chansey" "noability" 100 [])
    -- a Gem used up for a damage that has no base power
    , replaced (holding "normalgem" (mew "superfang")) blissey
    -- and that in the turn in which a Future Sight rolls its damage
    , later [holding "normalgem" (soloSet "maushold" "noability" ["superfang", "splash"] 100 [])] [soloSet "slowking" "noability" ["futuresight", "splash"] 100 [], blissey] [(2, 1), (2, 2)]
    -- a berry that weakens the hit, and heals more than that, of a Pokemon that the rocks hurt
    , later [soloSet "snorlax" "noability" ["bodyslam", "stealthrock"] 100 []] [mon "mew" "noability" 100 [], holding "chilanberry" (mon "greedent" "cheekpouch" 100 [])] [(2, 1)]
    -- each Pokemon in turn under an Illusion that the hit ends, or that stays: the lines name the last of its team
    , replacing [mew "earthquake"] [mon "snorlax" "noability" 100 [], mon "zoroark" "illusion" 100 [], blissey]
    , replacing [soloSet "zoroark" "illusion" ["nightdaze"] 100 [], blissey] [mon "snorlax" "noability" 100 [], mon "chansey" "noability" 100 []]
    -- Trace draws which foe to copy, of one
    , replaced (soloSet "garchomp" "roughskin" ["earthquake"] 100 []) (mon "porygon2" "trace" 100 []) ]
  checked === map (const (Right BatchOk)) checked
  harmless <- mapM (fmap why)
    -- a move without damage that ends the foe's turn with a request for its switch
    [ replacing [soloSet "slowking" "noability" ["chillyreception"] 100 [], blissey] [mon "mew" "noability" 100 [], blissey]
    -- a dance without damage, which the Pokemon that comes in repeats at the cost of its own HP
    , replaced (soloSet "kommoo" "noability" ["clangoroussoul"] 100 []) (mon "oricorio" "dancer" 100 []) ]
  harmless === map (const (Right BatchNone)) harmless
  immune <- mapM (fmap why) [replaced (mew "bodyslam") (mon "gengar" "noability" 100 []), replaced (mew "earthquake") (mon "bronzong" "levitate" 100 [])]
  immune === map (const (Right BatchImmune)) immune
  -- the berry that heals more than it weakens, of the Pokemon that is there
  let hurt = foldl play (start [soloSet "snorlax" "noability" ["bodyslam", "stealthrock", "splash"] 100 []] [mon "mew" "noability" 100 [], holding "chilanberry" (mon "greedent" "cheekpouch" 100 [])])
        [(Just (Move 2), Just (Move 1)), (Just (Move 3), Just (Switch 2))]
  there <- realHitAgrees dex hurt P1 False False r genSeed 0
  (fLanded there, fReason there) === (True, Nothing)

-- | The request of a Revival Blessing is answered with a switch's choice, and is none: the fainted Pokemon comes back on the bench, and the foe's move hits the one that used it. So the cell of the
-- fainted one is invalid, as of any Pokemon that cannot be hit ('benchTargetRealHit' leaves these requests to this property).
revivalIsNoSwitch :: Dex -> Property
revivalIsNoSwitch dex = property $ do
  genSeed <- forAll (Gen.word64 Range.linearBounded)
  let hardy = (("nature", String "hardy") :)
      play b cs = either (error . show) id (fst (runSample (mkSMGen 7) (step dex b cs)))
      b0 = foldl play (fst (runSample (mkSMGen 3) (newBattle dex gen9ou (soloTeam dex (hardy (soloSet "snorlax" "noability" ["splash", "tackle"] 100 [])))
        (fieldsTeam dex (map hardy [soloSet "electrode" "noability" ["explosion"] 50 [], soloSet "pawmot" "noability" ["revivalblessing"] 100 []])))))
        [(Just (Team [1]), Just (Team [1, 2])), (Just (Move 1), Just (Move 1)), (Nothing, Just (Switch 2)), (Just (Move 2), Just (Move 1))]
  request b0 === Awaiting SwitchRequest False True
  monSwitchFlag (activeMon P2 b0) === SwitchRevive
  case legalChoices b0 P2 of
    [Switch n] -> do
      let fainted = sSlots (sideOf P2 b0) U.! (n - 1)
          user = activeOrig (sideOf P2 b0)
          ((after, msgs), _) = runPin M.empty (mkSMGen genSeed) (runLogged (const 0) (step dex b0 (Nothing, Just (Switch n))))
      assert (monFainted (monOf b0 (Actor P2 fainted)))
      map brStatus (batchOf dex b0 Nothing Nothing [DamageCell P1 (activeOrig (sideOf P1 b0)) 1 False fainted]) === [BatchInvalid]
      b1 <- evalEither after
      activeOrig (sideOf P2 b1) === user
      -- the fainted one is back with half its HP and is not hit, and the one that revived it is
      let back = monOf b1 (Actor P2 fainted)
          userNow = monOf b1 (Actor P2 user)
          said = firstUse msgs
      (monFainted back, monHp back) === (False, monMaxHp back `div` 2)
      [dexMove | MMove (Ident P1 _ _) dexMove _ _ <- said] === [msMove (monMoves (activeMon P1 b0) SV.! 1)]
      map hpOfHealth (moveDamageLines (Ident P2 user True) said) === [monHp userNow]
      assert (monHp userNow < monHp (monOf b0 (Actor P2 user)))
    cs -> footnote ("the choices are " ++ show cs) >> failure

-- | What the damage formula reads of the two active Pokemon and the field, for 'benchAttackerNextTurn' (the attacker's side is @att@): both sides' active Pokemon (species, level, stats,
-- stages, status, volatile ids, ability, item, types, Tera, HP, whether the side can Terastallize and must Struggle), the side conditions' ids, the weather, terrain and pseudo-weathers'
-- ids (no durations), and the per-turn state that the handlers read: the turn, each active Pokemon's active turns, whether it is newly switched, its stats raised and lowered this turn, the
-- HP it lost to the last hit, the times it was attacked and the Pokemon that attacked it (Lash Out, Stakeout, Bolt Beak and Fishious Rend, Assurance, Rage Fist, Revenge and Avalanche),
-- the attacker's last two move results (Stomping Tantrum), each side's Pokemon fainted this turn and the last, the number fainted (Retaliate, Last Respects) and the last successful move.
formulaView :: Player -> Battle -> String
formulaView att b = show (map monView [P1, P2], map sideConds [P1, P2], [fWeather f, fTerrain f] ++ [i | CondEntry i _ <- SV.toList (fPseudo f)], perTurn)
  where
    f = bField b
    sideConds p = [i | CondEntry i _ <- SV.toList (sConds (sideOf p b))]
    perTurn =
      ( bTurn b, bLastSuccessfulMoveThisTurn b
      , [ (monActiveTurns m, monNewlySwitched m, monStatsRaisedThisTurn m, monStatsLoweredThisTurn m, monHurtThisTurn m, monTimesAttacked m, SV.length (monAttackedBy m)) | p <- [P1, P2], let m = activeMon p b ]
      , (monMoveLastTurnResult (activeMon att b), monMoveThisTurnResult (activeMon att b))
      , [(sFaintedThisTurn s, sFaintedLastTurn s, sTotalFainted s) | p <- [P1, P2], let s = sideOf p b] )
    monView p =
      let m = activeMon p b
          st = monStats m
          bo = monBoosts m
      in ( [ monSpecies m, monLevel m, monMaxHp m, monHp m, stAtk st, stDef st, stSpa st, stSpd st, stSpe st
           , bsAtk bo, bsDef bo, bsSpa bo, bsSpd bo, bsSpe bo, bsAccuracy bo, bsEvasion bo
           , fromEnum (monStatus m == StatusNone), monAbility m, monItem m, monType1 m, monType2 m, monTeraType m, fromEnum (monTerastallized m), monAddedType m
           , fromEnum (sTeraUsed (sideOf p b)), fromEnum (mustStruggle b p), fromEnum (monFainted m) ]
         , [i | Volatile i _ <- SV.toList (monVolatiles m)] )

-- | A bench Pokemon's cell against the foe's active Pokemon, and a real step in which its side switches to it and the foe uses a status move: the hit is in the next turn, so at the next
-- move request, when the foe's Pokemon is the same, both are alive and the switch and the status move left everything the formula reads as the cell's own switch and end of turn
-- do ('formulaView', with the per-turn state, of the state the cell reads, 'hypotheticalSwitch' with its end of turn, against the real one), the cell is the damage range of the attacker's
-- slot there. The exclusions are counted: no switch, no status move, a cell that is a stand-in, a request that is not a move request, and a difference in what the formula reads (the
-- foe's move set a stage, a hazard, a status; a residual changed an HP). The residual phase is the one thing the cell does not run, which this property therefore does not check.
benchAttackerNextTurn :: Dex -> Property
benchAttackerNextTurn dex = property $ do
  b0 <- genPointWith dex (Gen.frequency [(1, startTeams dex), (2, attackerTeams dex), (2, webTeams dex)]) AtMove
  s <- forAll Gen.enumBounded
  let o = other s
      switches = [n | Switch n <- legalChoices b0 s]
      statusMoves = [c | c@(Move k) <- legalChoices b0 o, Just ms <- [monMoves (activeMon o b0) SV.!? (k - 1)], not (mrDamaging (mvRule (moveData dex (msMove ms))))]
  (checked, mattered, webbed) <- if not (isMovePoint b0) then label "excluded: not a move point" >> pure (False, False, False) else if null switches || null statusMoves then label "excluded: no switch or no status move" >> pure (False, False, False) else do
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
        hyp = if s == P1 then hypotheticalSwitch dex target (-1) True b0 else hypotheticalSwitch dex (-1) target True b0
        lashOutOnWeb = maybe False (\ms -> mvId (moveData dex (msMove ms)) == "lashout") (monMoves attackerMon SV.!? slot) && not (SV.null (sConds (sideOf s b0)))
    case (fst (runSample (mkSMGen seed) (step dex b0 choices)), hyp) of
      (Right b1, Right bh)
        | brStatus result == BatchStandIn -> label "excluded: stand-in" >> pure (False, False, False)
        | not (isMovePoint b1) -> label "excluded: the next request is not a move request" >> pure (False, False, False)
        | activeOrig (sideOf s b1) /= target || activeOrig (sideOf o b1) /= foeOrig -> label "excluded: a Pokemon left the field" >> pure (False, False, False)
        | formulaView s b1 /= formulaView s bh -> label "excluded: the turn changed what the formula reads" >> pure (False, False, False)
        | otherwise -> do
            annotate ("result: " ++ show result)
            result === rangeCell (damageRange dex b1 s slot tera)
            let ents = if s == P1 then (target, -1) else (-1, target)
            pure (True, rangeCell (damageRangeAt False dex (standInRef b0 ents) s slot tera) /= result, lashOutOnWeb)
      (Left e, _) -> footnote (show e) >> failure >> pure (False, False, False)
      (_, Left _) -> label "excluded: the switch draws" >> pure (False, False, False)
  cover 10 "the cell was checked against the next move request" checked
  cover 3 "the cell was checked where the switch-in changed the damage" mattered
  cover 1 "checked: Lash Out on a side with Sticky Web" (checked && webbed)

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
      -- (an Imposter that comes in transforms on entering, and its moves are then the foe's)
      transforms m = abilityId dex (monAbility m) == "imposter" && (not (monActive m) || bRequest b == ReqTeamPreview)
      slotMissing c = not replaced && maybe False (\m -> dcSlot c >= SV.length (monMoves m) && not (transforms m)) (sMons (sideOf (dcPlayer c) b) SV.!? dcMon c)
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
          statusMove = not (transforms m) && maybe False (\ms -> not (mrDamaging (mvRule (moveData dex (msMove ms))))) (monMoves m SV.!? dcSlot c)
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

-- | The grouping of cells and the stand-in. Every cell, over battles at every request kind with sets replaced at times, is the damage range ('damageRangeAt') of the state the engine's own switch
-- builds from the replaced battle for the pair that comes in ('hypotheticalSwitch' on 'replaceSets', with the end of turn where the cell is read in the next turn), read as the cell's
-- attacker and defender being the active Pokemon and alive; where that switch would draw (it fails under the chance monad that allows no draw) the state is the stand-in of 'standInRef' and
-- the row's status is the stand-in's. This restates the construction (it calls the same functions): it checks how cells are grouped into states, which turn each is read in, the statuses
-- and the stand-in, not the states themselves; the real-step properties above check those. Mirror teams at team preview, whose two leads tie in speed, make the draws.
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
      moveQueued = movePending b
      leaves m = monActive m && beingReplaced m
      expectedFor c = case () of
        _ | finished -> (BatchResult BatchInvalid 0 0, False, False)
          | not (alive (monOf b1 (Actor p (dcMon c))) && alive (monOf b1 (Actor foe (dcFoe c)))) -> (BatchResult BatchInvalid 0 0, False, False)
          | leaves (monOf b1 (Actor p (dcMon c))) || leaves (monOf b1 (Actor foe (dcFoe c))) -> (BatchResult BatchInvalid 0 0, False, False)
          | unsupportedReplaced dex r1 r2 b p (dcMon c) || unsupportedReplaced dex r1 r2 b foe (dcFoe c) -> (BatchResult BatchUnsupported 0 0, False, False)
          | otherwise ->
              let e@(e1, e2) = (if p == P1 then enters P1 (dcMon c) else enters P1 (dcFoe c), if p == P1 then enters P2 (dcFoe c) else enters P2 (dcMon c))
                  attackerEnters = (if p == P1 then e1 else e2) >= 0
                  nextTurn = e /= (-1, -1) && (preview || (if bRequest b == ReqSwitch then not moveQueued else attackerEnters))
                  (bh, stood, pending)
                    | e == (-1, -1) = (b1, False, False)
                    | otherwise = case hypotheticalSwitch dex e1 e2 nextTurn b1 of
                        Right x -> (x, False, bRequest x == ReqSwitch)
                        Left _ -> (standInRef b1 e, True, False)
                  active = activeOrig (sideOf p bh) == dcMon c && activeOrig (sideOf foe bh) == dcFoe c && bResult bh == Ongoing && not pending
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

-- | The cache 'sReach' of each side ('sideUnion') in the states the batch builds without the engine's own refreshes at every write: the replaced battle ('replaceSets', which rebuilds
-- a side's Pokemon) and the state after 'hypotheticalSwitch' (which edits the slots and the active flag directly), from any request kind, for any pair that may come in.
switchedStatesHoldReach :: Dex -> Property
switchedStatesHoldReach dex = property $ do
  w <- forAll (Gen.element [AtPreview, AtMove, AtSwitch, AtAny])
  b <- genPointAt dex w
  (r1, r2) <- forAll (genReplacements dex b)
  let b1 = replaceSets dex r1 r2 b
      size p = SV.length (sMons (sideOf p b1))
  e1 <- forAll (Gen.int (Range.linear (-1) (size P1 - 1)))
  e2 <- forAll (Gen.int (Range.linear (-1) (size P2 - 1)))
  nextTurn <- forAll Gen.bool
  let states = b : b1 : [x | Right x <- [hypotheticalSwitch dex e1 e2 nextTurn b1]]
      held x = [(p, sReach (sideOf p x) == sideUnion (sideOf p x)) | p <- [P1, P2]]
  annotateShow [(sReach (sideOf p x), sideUnion (sideOf p x)) | x <- states, p <- [P1, P2]]
  assert (all (all snd . held) states)
  cover 50 "a switch state was built" (length states == 3)

-- ---------------------------------------------------------------------------
-- The batch: a replaced spread mid-battle, and the leads at team preview

-- | A Pokemon built fresh by the engine's own builder from a set's moves and ability with the species it has now and the given level, nature, EVs and IVs; 'Nothing' where the engine
-- does not accept that species as a set.
freshMon :: Dex -> Int -> (Int, Int, U.Vector Int, U.Vector Int) -> SetSpec -> Maybe Mon
freshMon dex species (level, nature, evs, ivs) set = case setJson dex set of
  Object o ->
    let stats v = Object (KM.fromList [(fromText k, Number (fromIntegral x)) | (k, x) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] (U.toList v)])
        o' = KM.insert (fromText "species") (String (spId (speciesData dex species)))
           (KM.insert (fromText "level") (Number (fromIntegral level))
           (KM.insert (fromText "nature") (String (fromMaybe "hardy" (listToMaybe [k | (k, i) <- M.toList (dxNatureIx dex), i == nature])))
           (KM.insert (fromText "evs") (stats evs) (KM.insert (fromText "ivs") (stats ivs) o))))
    in case parseTeam dex (Array (V.fromList [Object o'])) of
         Right t -> listToMaybe (SV.toList (sMons (fst (runSample (mkSMGen 0) (buildSide gen9ou dex t)))))
         Left _ -> Nothing
  _ -> Nothing

powerTrickOn :: Mon -> Bool
powerTrickOn m = any (\(Volatile i _) -> i == fromEnum CPowerTrick) (SV.toList (monVolatiles m))

swapAtkDefRef :: Stats -> Stats
swapAtkDefRef st = st {stAtk = stDef st, stDef = stAtk st}

-- | A spread replaced in the middle of a battle, over battles at any request with Power Trick and altered stored stats (Power Split, Guard Split, Speed Swap leave the stats so) put on some of
-- the Pokemon: for each replaced Pokemon that has not transformed and whose spread differs, either its stored stats are not what its old spread gives for its current species (Power
-- Trick's swap allowed for) and every cell it takes part in is unsupported, or its stats and maximum HP are those of a Pokemon the engine's own builder makes from the replacement set for
-- the same species (with the swap again where it holds Power Trick) and its HP keeps what the docs state: 0 for a Pokemon that fainted, the new maximum for one at full, and for one below
-- full a value of at least 1, below the new maximum and within the old fraction of it rounded down and rounded up. Some Pokemon are put a few HP below full first, so that the rounded-up
-- fraction reaches the new maximum (the case a Pokemon below full must not answer at full in). A Pokemon whose spread is not replaced keeps its stats, maximum HP and HP.
replacedSpreadMatchesFresh :: Dex -> Property
replacedSpreadMatchesFresh dex = property $ do
  w <- forAll (Gen.element [AtMove, AtSwitch, AtAny])
  b0 <- genPointAt dex w
  injects <- forAll (Gen.list (Range.linear 0 3) ((,,) <$> Gen.enumBounded <*> Gen.int (Range.linear 0 5) <*> Gen.element [True, False]))
  losses <- forAll (Gen.list (Range.linear 1 6) ((,,) <$> Gen.enumBounded <*> Gen.int (Range.linear 0 5) <*> Gen.int (Range.linear 1 3)))
  let sizeOf p bb = SV.length (sMons (sideOf p bb))
      inject bb (p, i, trick)
        | i >= sizeOf p bb || monTransformed m = bb
        | trick = if powerTrickOn m then bb else modifyMon a (\x -> x {monStats = swapAtkDefRef (monStats x), monVolatiles = SV.snoc (monVolatiles x) (Volatile (fromEnum CPowerTrick) noEffectState)}) bb
        | otherwise = modifyMon a (\x -> x {monStats = (monStats x) {stSpa = stSpa (monStats x) + 1}}) bb
        where a = Actor p i
              m = monOf bb a
      -- (a living Pokemon put k HP below full)
      lose bb (p, i, k)
        | i >= sizeOf p bb || monHp m <= 0 || monFainted m = bb
        | otherwise = modifyMon (Actor p i) (\x -> x {monHp = max 1 (monMaxHp x - k)}) bb
        where m = monOf bb (Actor p i)
      b = foldl lose (foldl inject b0 injects) losses
      finished = case request b of Finished _ -> True; _ -> False
  (r1, r2) <- forAll (genReplacements dex b)
  let b1 = replaceSets dex r1 r2 b
      alive m = not (monFainted m) && monHp m > 0
      one p mt = case mt of
        Nothing -> pure []
        Just t -> forM (zip [0 ..] (teamSets t)) $ \(i, set) -> do
          let a = Actor p i
              m = monOf b a
              m1 = monOf b1 a
              old = sSetSpreads (sideOf p b) SV.! i
              oldTuple = (spLevel old, spNature old, spEvs old, spIvs old)
              newTuple = (ssLevel set, ssNature set, ssEvs set, ssIvs set)
              respread = oldTuple /= newTuple
              -- (a Pokemon that the request replaces has no cell: it is invalid before it is unsupported)
              stays x = not (monActive x && beingReplaced x)
              foes = [j | j <- [0 .. sizeOf (other p) b - 1], alive (monOf b (Actor (other p) j)), stays (monOf b (Actor (other p) j))]
          case (monTransformed m, respread, freshMon dex (monSpecies m) oldTuple set, freshMon dex (monSpecies m) newTuple set) of
            (True, _, _, _) -> pure (False, False, False, False)
            (_, False, _, _) -> do
              (monStats m1, monMaxHp m1, monHp m1) === (monStats m, monMaxHp m, monHp m)
              pure (False, False, False, False)
            (_, True, Just fOld, Just fNew) -> do
              let expectedOld = if powerTrickOn m then swapAtkDefRef (monStats fOld) else monStats fOld
                  altered = monStats m /= expectedOld
              if altered
                then do
                  -- every cell it takes part in is unsupported (while both Pokemon of the cell are alive and neither is being replaced)
                  when (alive m && stays m && not finished) $ forM_ (take 1 foes) $ \j ->
                    map brStatus (batchOf dex b r1 r2 [DamageCell p i 0 False j]) === [BatchUnsupported]
                  pure (False, True, False, False)
                else do
                  monStats m1 === (if powerTrickOn m then swapAtkDefRef (monStats fNew) else monStats fNew)
                  monMaxHp m1 === monMaxHp fNew
                  let hp = monHp m
                      oldMax = monMaxHp m
                      newMax = monMaxHp fNew
                      hp1 = monHp m1
                      down = hp * newMax `div` oldMax
                      up = (hp * newMax + oldMax - 1) `div` oldMax
                      belowFull = hp > 0 && hp < oldMax
                  if hp <= 0
                    then hp1 === 0
                    else if hp >= oldMax
                      then hp1 === newMax
                      else do
                        footnote ("HP " ++ show hp ++ "/" ++ show oldMax ++ " -> " ++ show hp1 ++ "/" ++ show newMax)
                        assert (hp1 >= 1 && hp1 <= up && hp1 >= min (newMax - 1) down)
                        when (newMax > 1) (assert (hp1 < newMax))
                  pure (True, False, powerTrickOn m, belowFull && up >= newMax)
            _ -> label "excluded: the engine does not accept the Pokemon's species as a set" >> pure (False, False, False, False)
  rs <- (++) <$> one P1 r1 <*> one P2 r2
  cover 15 "a spread was recomputed and checked against a fresh Pokemon" (or [x | (x, _, _, _) <- rs])
  cover 2 "a Pokemon with Power Trick had its spread replaced" (or [x | (_, _, x, _) <- rs])
  cover 2 "a Pokemon with altered stored stats had its spread replaced" (or [x | (_, x, _, _) <- rs])
  cover 2 "a Pokemon below full whose fraction of the new maximum, rounded up, is the new maximum" (or [x | (_, _, _, x) <- rs])

-- | At team preview, for every pair of leads (i, j), the cells of that pair (every slot, both Tera flags, both directions) are the damage range at the turn-1 move request of the real battle
-- started with those leads, where that start made no draw: the leads' switch-in effects and the end of turn that opens turn 1 are the engine's own, and the per-turn state (Stakeout's
-- newly switched, Lash Out's stats lowered) is turn 1's.
previewLeadsAreTurnOne :: Dex -> Property
previewLeadsAreTurnOne dex = property $ do
  (t1, t2) <- forAll (previewTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  let b0 = fst (runSample (mkSMGen seed) (startBattle dex t1 t2))
      size p = SV.length (sMons (sideOf p b0))
  i <- forAll (Gen.int (Range.linear 0 (size P1 - 1)))
  j <- forAll (Gen.int (Range.linear 0 (size P2 - 1)))
  let order n k = (k + 1) : [x | x <- [1 .. n], x /= k + 1]
      choices = (Just (Team (order (size P1) i)), Just (Team (order (size P2) j)))
      ((r, _), draws) = runPin M.empty (mkSMGen 0) (runLogged (const 0) (step dex b0 choices))
      cells = [DamageCell p (if p == P1 then i else j) sl t (if p == P1 then j else i) | p <- [P1, P2], sl <- [0 .. 3], t <- [False, True]]
      stakeout p k = abilityId dex (monAbility (monOf b0 (Actor p k))) == "stakeout"
  checked <- case r of
    Right b1 | null draws && isMovePoint b1 -> do
      batchOf dex b0 Nothing Nothing cells === [rangeCell (damageRange dex b1 (dcPlayer c) (dcSlot c) (dcTera c)) | c <- cells]
      pure True
    Right _ -> label "excluded: the start made a draw" >> pure False
    Left e -> footnote (show e) >> failure >> pure False
  cover 30 "a pair of leads was checked" checked
  cover 5 "checked with a Stakeout lead" (checked && (stakeout P1 i || stakeout P2 j))

-- ---------------------------------------------------------------------------
-- Regression cases

reviewCases :: Dex -> Property
reviewCases dex = property $ do
  let team str = either (\e -> error ("a review team was rejected: " ++ e)) id (parseTeam dex (fromMaybe Null (A.decode (BL.pack str))))
      start t1 t2 = fst (runSample (mkSMGen 1) (newBattle dex gen9ou t1 t2))
      stp b c = either (error . show) id (fst (runSample (mkSMGen 7) (step dex b c)))
      stpLog b c = fst (runSample (mkSMGen 7) (runLogged (const 0) (step dex b c)))
      one b r1 r2 c = fromMaybe (BatchResult BatchInvalid 0 0) (listToMaybe (batchOf dex b r1 r2 [c]))
      real b p slot = rangeCell (damageRange dex b p slot False)
  -- Stakeout at team preview: the turn-1 request's damage, not the entry turn's double
  let st1 = team "[{\"species\":\"garchomp\",\"ability\":\"stakeout\",\"moves\":[\"earthquake\"],\"evs\":{\"atk\":252},\"nature\":\"Adamant\",\"level\":100}]"
      st2 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"softboiled\"],\"level\":100}]"
      sb0 = start st1 st2
      sb1 = stp sb0 (Just (Team [1]), Just (Team [1]))
  one sb0 Nothing Nothing (DamageCell P1 0 0 False 0) === real sb1 P1 0
  -- Stakeout at a replacement that ends a turn
  let rt1 = team "[{\"species\":\"garchomp\",\"ability\":\"stakeout\",\"moves\":[\"earthquake\",\"splash\"],\"evs\":{\"atk\":252},\"nature\":\"Adamant\",\"level\":100}]"
      rt2 = team "[{\"species\":\"pikachu\",\"ability\":\"static\",\"moves\":[\"splash\"],\"level\":50},{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"softboiled\"],\"level\":100}]"
      rb2 = stp (stp (start rt1 rt2) (Just (Team [1]), Just (Team [1, 2]))) (Just (Move 1), Just (Move 1))
      rb3 = stp rb2 (Nothing, Just (Switch 2))
  request rb2 === Awaiting SwitchRequest False True
  one rb2 Nothing Nothing (DamageCell P1 0 0 False 1) === real rb3 P1 0
  -- a Sitrus Berry eaten on entry before Stealth Rock, which the Pokemon then survives
  let v1 = team "[{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"moves\":[\"stealthrock\",\"earthquake\"],\"evs\":{\"atk\":252},\"nature\":\"Adamant\",\"level\":100}]"
      v2 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"softboiled\"],\"level\":100},{\"species\":\"volcarona\",\"ability\":\"flamebody\",\"item\":\"sitrusberry\",\"moves\":[\"quiverdance\"],\"evs\":{\"hp\":252},\"level\":100}]"
      vc2 = stp (stp (start v1 v2) (Just (Team [1]), Just (Team [1, 2]))) (Just (Move 1), Just (Move 1))
      vc3 = modifyMon (Actor P2 1) (\m -> m {monHp = monMaxHp m * 40 `div` 100}) vc2
      (vr, vmsgs) = stpLog vc3 (Just (Move 2), Just (Switch 2))
  brStatus (one vc3 Nothing Nothing (DamageCell P1 0 1 False 1)) === BatchOk
  assert (either (const False) (const True) vr)
  assert (not (null (moveDamageLines (Ident P2 1 True) (beforeResidual vmsgs))))
  -- a replaced spread after Power Trick: only the HP EVs differ, so the Stone Edge cell is the same
  let dz e = team ("[{\"species\":\"dondozo\",\"ability\":\"unaware\",\"moves\":[\"powertrick\",\"stoneedge\"],\"nature\":\"Hardy\",\"evs\":{\"hp\":" ++ show (e :: Int) ++ "},\"level\":100}]")
      db2 = stp (stp (start (dz 252) st2) (Just (Team [1]), Just (Team [1]))) (Just (Move 1), Just (Move 1))
      dcell = DamageCell P1 0 1 False 0
  one db2 (Just (dz 248)) Nothing dcell === one db2 Nothing Nothing dcell
  one db2 (Just (dz 252)) Nothing dcell === one db2 Nothing Nothing dcell
  -- Trace on the bench: the draw among one target is no draw, so the cell is not a stand-in
  let tr1 = team "[{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"moves\":[\"earthquake\"],\"level\":100}]"
      tr2 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"softboiled\"],\"level\":100},{\"species\":\"porygon2\",\"ability\":\"trace\",\"item\":\"eviolite\",\"moves\":[\"recover\"],\"level\":100}]"
      trb = stp (start tr1 tr2) (Just (Team [1]), Just (Team [1, 2]))
  assert (brStatus (one trb Nothing Nothing (DamageCell P1 0 0 False 1)) /= BatchStandIn)
  -- Lash Out entering on Sticky Web: the next request's damage, not the entry turn's double
  let lo1 = team "[{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"moves\":[\"splash\"],\"level\":100},{\"species\":\"grimmsnarl\",\"ability\":\"frisk\",\"moves\":[\"lashout\",\"splash\"],\"level\":100}]"
      lo2 = team "[{\"species\":\"ribombee\",\"ability\":\"shielddust\",\"moves\":[\"stickyweb\",\"splash\"],\"level\":100}]"
      lb2 = stp (stp (start lo1 lo2) (Just (Team [1, 2]), Just (Team [1]))) (Just (Move 1), Just (Move 1))
      lb3 = stp lb2 (Just (Switch 2), Just (Move 2))
  one lb2 Nothing Nothing (DamageCell P1 1 0 False 0) === real lb3 P1 0
  -- a U-turn user's replacement, with the foe's Earthquake queued behind it: Intimidate counts
  let pv1 = team "[{\"species\":\"weavile\",\"ability\":\"pressure\",\"moves\":[\"uturn\"],\"evs\":{\"spe\":252},\"level\":100},{\"species\":\"arcanine\",\"ability\":\"intimidate\",\"moves\":[\"splash\"],\"level\":100}]"
      pv2 = team "[{\"species\":\"clodsire\",\"ability\":\"waterabsorb\",\"moves\":[\"earthquake\"],\"evs\":{\"atk\":252},\"level\":100}]"
      pb2 = stp (stp (start pv1 pv2) (Just (Team [1, 2]), Just (Team [1]))) (Just (Move 1), Just (Move 1))
      pcell = one pb2 Nothing Nothing (DamageCell P2 0 0 False 1)
      (_, pmsgs) = stpLog pb2 (Just (Switch 2), Nothing)
      pmsgs' = beforeResidual pmsgs
      pTarget = Ident P1 1 True
  request pb2 === Awaiting SwitchRequest True False
  assert (brStatus pcell == BatchOk)
  case (moveDamageLines pTarget pmsgs', healthBeforeHit pTarget pmsgs', null [() | MCrit _ <- pmsgs']) of
    (h : _, Just hp, True) -> assert (let d = hp - hpOfHealth h in d >= brLow pcell && d <= brHigh pcell)
    _ -> success
  -- a Revival Blessing user is not replaced by the switch: the Pokemon leaving eats its Sitrus Berry at the Update before it goes (a chosen switch), as it does not when its flag is a
  -- forced one or a move's (a replacement)
  let rv1 = team "[{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"item\":\"sitrusberry\",\"moves\":[\"earthquake\",\"splash\"],\"level\":100},{\"species\":\"arcanine\",\"ability\":\"intimidate\",\"moves\":[\"splash\"],\"level\":100}]"
      rb1 = stp (start rv1 st2) (Just (Team [1, 2]), Just (Team [1]))
      lowered flag = modifyMon (Actor P1 0) (\m -> m {monHp = monMaxHp m * 40 `div` 100, monSwitchFlag = flag}) rb1
      leaverItem flag = either (const Nothing) (\bb -> Just (monItem (monOf bb (Actor P1 0)))) (hypotheticalSwitch dex 1 (-1) False (lowered flag))
  leaverItem SwitchRevive === Just noItem
  leaverItem NoSwitch === Just noItem
  assert (leaverItem SwitchForced /= Just noItem && isJust (leaverItem SwitchForced))
  -- both sides switching at a move request: they come in in the queue's order, and the first one's Intimidate acts on the Pokemon that is beingReplaced, not on the second one
  let sw1 = team "[{\"species\":\"weavile\",\"ability\":\"pressure\",\"moves\":[\"splash\"],\"evs\":{\"spe\":252},\"level\":100},{\"species\":\"arcanine\",\"ability\":\"intimidate\",\"moves\":[\"splash\"],\"level\":100}]"
      sw2 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"splash\"],\"level\":100},{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"moves\":[\"earthquake\"],\"evs\":{\"atk\":252},\"nature\":\"Adamant\",\"level\":100}]"
      swb1 = stp (start sw1 sw2) (Just (Team [1, 2]), Just (Team [1, 2]))
      swb2 = stp swb1 (Just (Switch 2), Just (Switch 2))
  one swb1 Nothing Nothing (DamageCell P2 1 0 False 1) === real swb2 P2 0
  -- a slow pivot: only the residual phase is queued behind the switch, so the hit is read in the next turn (Stakeout does not double)
  let sp1 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"uturn\"],\"level\":100},{\"species\":\"toxapex\",\"ability\":\"regenerator\",\"moves\":[\"splash\"],\"level\":100}]"
      sp2 = team "[{\"species\":\"garchomp\",\"ability\":\"stakeout\",\"moves\":[\"earthquake\",\"splash\"],\"evs\":{\"atk\":252,\"spe\":252},\"nature\":\"Adamant\",\"level\":100}]"
      spb2 = stp (stp (start sp1 sp2) (Just (Team [1, 2]), Just (Team [1]))) (Just (Move 1), Just (Move 2))
      spb3 = stp spb2 (Just (Switch 2), Nothing)
  request spb2 === Awaiting SwitchRequest True False
  assert (all ((/= KMove) . acKind) (SV.toList (bQueue spb2)))
  one spb2 Nothing Nothing (DamageCell P2 0 0 False 1) === real spb3 P2 0
  -- a switch the entry forces: Intimidate sets off the foe's Eject Pack, so the hit that was assumed does not happen and the cell is invalid
  let ej1 = team "[{\"species\":\"blissey\",\"ability\":\"naturalcure\",\"moves\":[\"splash\"],\"level\":100},{\"species\":\"arcanine\",\"ability\":\"intimidate\",\"moves\":[\"flareblitz\"],\"level\":100}]"
      ej2 = team "[{\"species\":\"garchomp\",\"ability\":\"roughskin\",\"item\":\"ejectpack\",\"moves\":[\"splash\"],\"level\":100},{\"species\":\"toxapex\",\"ability\":\"regenerator\",\"moves\":[\"splash\"],\"level\":100}]"
      ejb1 = stp (start ej1 ej2) (Just (Team [1, 2]), Just (Team [1, 2]))
      ejb2 = stp ejb1 (Just (Switch 2), Just (Move 1))
  request ejb2 === Awaiting SwitchRequest False True
  brStatus (one ejb1 Nothing Nothing (DamageCell P1 1 0 False 0)) === BatchInvalid
  -- an Eject Button's holder hit before it moved: its own move is still queued at the switch request, and the switch cancels it, so the turn is finished and the hit is read in the
  -- next turn (Stakeout does not double); the holder itself leaves, so its own cells are invalid
  let eb1 = team "[{\"species\":\"dondozo\",\"ability\":\"unaware\",\"item\":\"ejectbutton\",\"moves\":[\"splash\"],\"evs\":{\"hp\":252,\"def\":252},\"nature\":\"Impish\",\"level\":100},{\"species\":\"toxapex\",\"ability\":\"regenerator\",\"moves\":[\"splash\"],\"level\":100}]"
      ebb1 = stp (stp (start eb1 sp2) (Just (Team [1, 2]), Just (Team [1]))) (Just (Move 1), Just (Move 1))
      ebb2 = stp ebb1 (Just (Switch 2), Nothing)
  request ebb1 === Awaiting SwitchRequest True False
  assert (any (\a -> acKind a == KMove && acActor a == Just (Actor P1 0)) (SV.toList (bQueue ebb1)))
  one ebb1 Nothing Nothing (DamageCell P2 0 0 False 1) === real ebb2 P2 0
  brStatus (one ebb1 Nothing Nothing (DamageCell P2 0 0 False 0)) === BatchInvalid
  brStatus (one ebb1 Nothing Nothing (DamageCell P1 0 0 False 0)) === BatchInvalid

-- ---------------------------------------------------------------------------
-- The batch: switches that finish the turn, and both sides switching

-- | At a switch request with no move of the other side queued behind it (a replacement that ends a turn, a slow pivot's request with only the residual phase queued), the asked sides really
-- switch, and the cells of the Pokemon that come in (every slot, both Tera flags, both directions) are the damage range at the next move request exactly, the residual phase included. The
-- request of a Revival Blessing is none of these: no Pokemon comes in ('revivalIsNoSwitch'). The only other exclusion is a draw: where the switches draw the state the cells read is the stand-in, which is
-- nothing to compare. Where the real turn ends at another switch request (a switch the entry forced,
-- a Pokemon that fainted in the residual phase) or the battle ends, every such cell is invalid (a status move's included).
finishedTurnSwitch :: Dex -> Property
finishedTurnSwitch dex = property $ do
  b0 <- genPointWith dex (Gen.frequency [(1, entryTeams dex), (3, slowPivotTeams dex), (3, frailTeams dex), (1, forcedTeams dex), (2, ejectButtonTeams dex)]) AtSwitch
  let asked = case request b0 of
        Awaiting SwitchRequest a1 a2 -> [p | (p, True) <- [(P1, a1), (P2, a2)]]
        _ -> []
      revival = any (\p -> monSwitchFlag (activeMon p b0) == SwitchRevive) asked
      -- a move still queued for a Pokemon that stays (the other side's, behind a pivot): the turn is not finished by the switch. Decided here from the request, not by the query's
      -- own test: a queued move whose user's side is asked to switch is cancelled by that switch
      moveQueued = any (\a -> acKind a == KMove && maybe False (\(Actor q _) -> q `notElem` asked) (acActor a)) (SV.toList (bQueue b0))
      ownMoveQueued = any (\a -> acKind a == KMove && maybe False (\(Actor q _) -> q `elem` asked) (acActor a)) (SV.toList (bQueue b0))
      options p = [n | Switch n <- legalChoices b0 p]
  (checked, slow, pending) <- if revival then label "excluded: the request of a Revival Blessing" >> pure (False, False, False) else if null asked || moveQueued || any (null . options) asked then label "excluded: not a switch request with nothing of the foe's queued" >> pure (False, False, False) else do
    picks <- forM asked (\p -> forAll (Gen.element (options p)))
    seed <- forAll (Gen.word64 Range.linearBounded)
    let chosen = zip asked picks
        -- a side that is not asked has its active Pokemon unless a switch of its own is still queued (a Pokemon that came in with an Eject Pack ahead of the slower side's chosen switch): that
        -- switch runs when the turn finishes, and the Pokemon it brings in is the one at the next move request
        queuedSwitchTo p = listToMaybe [acArg a | a <- SV.toList (bQueue b0), acKind a == KSwitch, Just (Actor q _) <- [acActor a], q == p]
        newActive p = case lookup p chosen of
          Just n -> sSlots (sideOf p b0) U.! (n - 1)
          Nothing -> fromMaybe (activeOrig (sideOf p b0)) (queuedSwitchTo p)
        choiceOf p = Switch <$> lookup p chosen
        cells = [DamageCell p (newActive p) sl t (newActive (other p)) | p <- [P1, P2], sl <- [0 .. 3], t <- [False, True]]
        got = batchOf dex b0 Nothing Nothing cells
        -- the state the cells read, built as 'damageBatch' builds it (the turn is finished: next turn); a draw makes it the stand-in, which is no state to compare with
        enters p = maybe (-1) (\n -> sSlots (sideOf p b0) U.! (n - 1)) (lookup p chosen)
        hyp = hypotheticalSwitch dex (enters P1) (enters P2) True b0
    case (fst (runSample (mkSMGen seed) (step dex b0 (choiceOf P1, choiceOf P2))), hyp) of
      (Left e, _) -> footnote (show e) >> failure >> pure (False, False, False)
      (_, Left _) -> label "excluded: the switches draw" >> pure (False, False, False)
      (Right b1, Right _)
        | isMovePoint b1 -> do
            annotate (show (zip cells got))
            forM_ (zip cells got) $ \(c, r) -> r === rangeCell (damageRange dex b1 (dcPlayer c) (dcSlot c) (dcTera c))
            when ownMoveQueued (label "checked: the replaced Pokemon's own move was still queued")
            pure (True, not (SV.null (bQueue b0)), False)
        | otherwise -> do
            -- the turn ended at another request or the battle ended: no hit is read
            annotate (show (zip cells got))
            assert (all ((== BatchInvalid) . brStatus) got)
            pure (True, False, True)
  cover 10 "a switch that finishes the turn was checked against the next move request" checked
  cover 3 "checked at a slow pivot's request (the residual phase queued)" (checked && slow)
  cover 1 "checked where the replaced Pokemon's own move was still queued (it was forced out before it moved)" (checked && ownMoveQueued)
  cover 2 "checked: the real turn ended at another request, and the cells are invalid" (checked && pending)

-- | At a move request both sides really switch (the real order is the queue's: the outgoing Pokemon's speed, with the first switch's entry effects acting before the second Pokemon comes
-- in), and the cell of the two new Pokemon, each as the attacker, is the damage range at the next move request, where the turn changed nothing the formula reads (the residual phase is the
-- one thing a cell does not run; the exclusion is a real turn whose residual phase logged anything, read from the real turn's log alone). The generator makes the two entry effects meet: Intimidate against a physical attacker on the other side,
-- a weather setter on each side.
bothSwitchNextTurn :: Dex -> Property
bothSwitchNextTurn dex = property $ do
  b0 <- genPointWith dex (Gen.frequency [(1, entryTeams dex), (3, defenderTeams dex)]) AtMove
  let options p = [n | Switch n <- legalChoices b0 p]
  (checked, orderMattered) <- if not (isMovePoint b0) || null (options P1) || null (options P2) then label "excluded: not a move request, or a side cannot switch" >> pure (False, False) else do
    n1 <- forAll (Gen.element (options P1))
    n2 <- forAll (Gen.element (options P2))
    seed <- forAll (Gen.word64 Range.linearBounded)
    let t1 = sSlots (bP1 b0) U.! (n1 - 1)
        t2 = sSlots (bP2 b0) U.! (n2 - 1)
        cells = [DamageCell p (if p == P1 then t1 else t2) sl t (if p == P1 then t2 else t1) | p <- [P1, P2], sl <- [0 .. 3], t <- [False, True]]
        got = batchOf dex b0 Nothing Nothing cells
        -- the two orders, one Pokemon at a time (the first one's entry effects act before the second comes in): the cell's value when they differ is what the order decides
        inOrder f1 f2 = hypotheticalSwitch dex f1 (-1) False b0 >>= \bb -> hypotheticalSwitch dex (-1) f2 False bb
        s12 = inOrder t1 t2
        s21 = hypotheticalSwitch dex (-1) t2 False b0 >>= \bb -> hypotheticalSwitch dex t1 (-1) False bb
        rangesOf st = either (const []) (\bh -> [rangeCell (damageRangeAt False dex bh (dcPlayer c) (dcSlot c) (dcTera c)) | c <- cells]) st
        orderMatters = rangesOf s12 /= rangesOf s21 && not (null (rangesOf s12)) && not (null (rangesOf s21))
        (real, msgs) = fst (runSample (mkSMGen seed) (runLogged (const 0) (step dex b0 (Just (Switch n1), Just (Switch n2)))))
    case (real, hypotheticalSwitch dex t1 t2 True b0) of
      (Right b1, Right _)
        | any ((== BatchStandIn) . brStatus) got -> label "excluded: stand-in" >> pure (False, False)
        | not (isMovePoint b1) -> label "excluded: the next request is not a move request" >> pure (False, False)
        | activeOrig (bP1 b1) /= t1 || activeOrig (bP2 b1) /= t2 -> label "excluded: a Pokemon left the field" >> pure (False, False)
        -- (the exclusion is decided by the real turn alone, never by the state under test: a wrong order of the two switches must fail, not be excluded)
        | not (null (residualLines msgs)) -> label "excluded: the real turn's residual phase did something" >> pure (False, False)
        | otherwise -> do
            annotate (show (zip cells got))
            forM_ (zip cells got) $ \(c, r) -> r === rangeCell (damageRange dex b1 (dcPlayer c) (dcSlot c) (dcTera c))
            pure (True, orderMatters)
      (Left e, _) -> footnote (show e) >> failure >> pure (False, False)
      (_, Left _) -> label "excluded: the switches draw" >> pure (False, False)
  cover 6 "both sides' switches were checked against the next move request" checked
  cover 2 "checked where the order of the two switches changed the damage" (checked && orderMattered)
