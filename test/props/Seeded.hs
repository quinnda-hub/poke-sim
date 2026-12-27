{-# LANGUAGE OverloadedStrings #-}
-- | Properties of a battle built from a view and played forward (@Engine.World@, @ps_battle_from_view_seeded@).
--
-- The reference is the battle the description was made from: 'describe' writes the description of a battle at a decision point (a move request, a replacement, or a request in the middle
-- of a turn), 'buildBattle' builds it, and the two are stepped with the same choices and the same generator. Nothing here is an expected value written by hand: what the original does is
-- what the built battle must do, and a field in which the two differ is set equal by 'normalise' with the reason (the field the description does not carry, as docs/ffi.md says).
module Seeded (seededProps) where

import Control.Monad (forM_, when)
import Data.Bits ((.&.), (.|.))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as M
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Data.Word (Word64)
import System.Random.SplitMix (mkSMGen)

import Engine
import Engine.Dex (Dex (..), MoveData (..), SpeciesData (..), abilityId, moveData, noType, speciesData, supportedMoves, supportedSpecies)
import qualified Engine.Monad as EM
import Engine.State
import Engine.Turn (moveTypeInUse)
import Playout (advanceWhile, checkBattle, startBattle)
import DamageQuery (Where (..), genPointWith, kitTeams, pivotTeams, slowPivotTeams)
import World (atWhereIs, describe, excluded, genSnapshot, stateDiff)

seededProps :: Dex -> Int -> [(PropertyName, Property)]
seededProps dex n =
  [ ( fromString "a battle built from the description of a move request, a replacement or a request in the middle of a turn, played forward with a seed and random legal choices, ends: every request offers legal choices, every invariant of a decision point holds, and no step is refused or fails; a description with a move still pending is refused for stepping exactly when the original has a live move queued"
    , withTests (fromIntegral n) (playsToTheEnd dex) )
  , ( fromString "a battle built from a description and the battle it describes, stepped with the same choices and the same generator, draw alike, log the same messages and reach the same next decision point, apart from the fields of 'normalise' (the state a description cannot carry)"
    , withTests (fromIntegral n) (sameNextTurn dex) )
  , ( fromString "a pinned case of the long tier: a lead that used its only other move, and chooses Last Resort, draws and hits as the battle built from its description does (the slot of the last move is used)"
    , withTests 1 (pinnedLastResort dex) )
  , ( fromString "a pinned case of the long tier: a Pokemon that a foe's Shadow Tag has made maybeTrapped and trapped hidden, at a switch request of the foe in the same turn, holds the hints in the original and not in the battle built from its description, and the two reach the next move request alike"
    , withTests 1 (pinnedTrapHints dex) )
  ]

-- ---------------------------------------------------------------------------
-- The snapshot

-- | A battle at a decision point and the battle built from its description; 'Nothing' when the battle ended first, holds state the description refuses, or has a move pending (which stepping refuses,
-- and the refusal is checked here).
snapshot :: Dex -> PropertyT IO (Maybe (Battle, Battle))
snapshot dex = do
  -- (the usual snapshots, and two kinds of team that put what the build derives in play: the moves and the berries that read a Pokemon's history, and the species that change forme)
  kind <- forAll (Gen.frequency [(5, pure (0 :: Int)), (2, pure 1), (2, pure 2), (2, pure 3)])
  (w, b) <- case kind of
    0 -> genSnapshot dex
    3 -> do
      -- (a pivot's request in the middle of a turn, with the residual queued)
      b <- genPointWith dex (Gen.frequency [(1, pivotTeams dex), (1, slowPivotTeams dex)]) AtSwitch
      pure (AtSwitch, b)
    _ -> do
      w <- forAll (Gen.frequency [(4, pure AtMove), (1, pure AtSwitch)])
      b <- genPointWith dex (if kind == 1 then historyTeams dex else formeTeams dex) w
      pure (w, b)
  if not (atWhereIs w b)
    then label "the battle ended before the request" >> pure Nothing
    else case excluded b of
      Just why -> label (fromString ("set aside: " ++ why)) >> pure Nothing
      Nothing | Just why <- gapOf dex b -> label (fromString ("set aside: " ++ why)) >> pure Nothing
      Nothing -> do
        view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex b))))
        b' <- evalEither (buildBattle dex view)
        case steppableRefusal view of
          Just why -> do
            -- (the read-only battle is built all the same; only stepping is refused, and for the live move that the description cannot name)
            assert (liveMoveQueued b)
            footnote (show why)
            label "refused for stepping: a move is pending"
            pure Nothing
          Nothing -> do
            assert (not (liveMoveQueued b))
            label (fromString (if bRequest b == ReqSwitch then "a switch request, built and stepped" else "a move request, built and stepped"))
            pure (Just (b, b'))

-- | A side of the original is asked for a switch while the move of the other side is still queued: its Pokemon is neither flagged nor gone, and holds a move action in the queue.
liveMoveQueued :: Battle -> Bool
liveMoveQueued b = bRequest b == ReqSwitch && or
  [ not gone && monSwitchFlag m == NoSwitch && SV.any (\ac -> acKind ac == KMove && acActor ac == Just (activeActor p b)) (bQueue b)
  | p <- [P1, P2]
  , let m = activeMon p b
  , let gone = monFainted m || monHp m <= 0 ]

-- | A uniformly random legal choice for each side being asked.
pickBoth :: Battle -> Bool -> Bool -> Sample (Maybe Choice, Maybe Choice)
pickBoth b a1 a2 = (,) <$> pick P1 a1 <*> pick P2 a2
  where
    pick _ False = pure Nothing
    pick p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)

-- ---------------------------------------------------------------------------
-- Playing to the end

playsToTheEnd :: Dex -> Property
playsToTheEnd dex = property $ do
  m <- snapshot dex
  forM_ m $ \(_, b') -> do
    seed <- forAll (Gen.word64 Range.linearBounded)
    case fst (runSample (mkSMGen seed) (playOut dex (0 :: Int) b')) of
      Left e -> footnote e >> failure
      Right steps -> cover 50 "played to the end" True >> label (if steps <= 1 then "ended within a step" else "played on")

-- | Step with random legal choices to the end of the battle, checking the invariants of every decision point.
playOut :: Dex -> Int -> Battle -> Sample (Either String Int)
playOut dx k b = case checkBattle dx b of
  Left e -> pure (Left ("after " ++ show k ++ " steps: " ++ e))
  Right () -> case request b of
    Finished _ -> pure (Right k)
    Awaiting _ a1 a2
      | k >= 5000 -> pure (Left "the battle did not end in 5000 steps")
      | otherwise -> do
          cs <- pickBoth b a1 a2
          r <- step dx b cs
          case r of
            Left e -> pure (Left ("step refused legal choices " ++ show cs ++ ": " ++ show e))
            Right b2 -> playOut dx (k + 1) b2

-- ---------------------------------------------------------------------------
-- The next decision point

sameNextTurn :: Dex -> Property
sameNextTurn dex = property $ do
  m <- snapshot dex
  forM_ m $ \(b, b') -> do
    -- what the build derives is compared before anything is stepped, with the same exclusions (min 1 of activeMoveActions, ateBerry, bit 0 of monFormeFlags, faintQueued, lastMoveUsed and its type
    -- among them): the stepped comparison below would miss one that the step does not read
    let pre = stateDiff (withoutDeadMoves (normalise dex b b)) (withoutDeadMoves (normalise dex b b'))
    footnote (unlines ("the built battle differs from the original before the step in:" : pre))
    footnote ("species and forme flags: " ++ show [(p, i, spId (speciesData dex (monSpecies mm)), spId (speciesData dex (monBaseSpecies mm)), monFormeFlags mm, monActive mm, monFainted mm) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1], let mm = monOf b (Actor p i)])
    footnote ("before: " ++ show (bRequest b, bTurn b, [(p, monActive am, monFainted am, monActiveTurns am, monLastMove am, mtActiveMoveActions (monTurn am), monSwitchFlag am, monHp am, mtNewlySwitched (monTurn am)) | p <- [P1, P2], let am = activeMon p b], SV.toList (SV.map acKind (bQueue b))))
    forM_ [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p b)) - 1], noOrders (show (monOf (withoutDeadMoves (normalise dex b b)) (Actor p i))) /= noOrders (show (monOf (withoutDeadMoves (normalise dex b b')) (Actor p i)))] $ \(p, i) ->
      footnote (show (p, i) ++ "\n  " ++ around (noOrders (show (monOf (withoutDeadMoves (normalise dex b b)) (Actor p i)))) (noOrders (show (monOf (withoutDeadMoves (normalise dex b b')) (Actor p i)))))
    pre === []
    let inPlay = [activeMon p b | p <- [P1, P2]]
        teamMons = concat [SV.toList (sMons (sideOf p b)) | p <- [P1, P2]]
        midTurn = bRequest b == ReqSwitch && any (\ac -> acKind ac == KResidual) (bQueue b)
    -- (what the stepped comparison covers, so that a run says how often: the kinds of request, and the state that the build derives)
    cover 30 "a move request, built and stepped" (bRequest b /= ReqSwitch)
    cover 2 "a request in the middle of a turn with the residual queued, built and stepped" midTurn
    cover 4 "a replacement request, built and stepped" (bRequest b == ReqSwitch && not midTurn)
    cover 15 "a Terastallized Pokemon in the teams" (any monTerastallized teamMons)
    cover 3 "a species that changes forme in the teams" (any (\mm -> any (`T.isPrefixOf` spId (speciesData dex (monSpecies mm))) formeSpecies) teamMons)
    when (any monFormeRegression teamMons) (label "a Pokemon whose base species is put back at a faint (formeRegression) in the teams")
    cover 1 "a Belch user in play" (any (hasBelch dex) inPlay)
    when (or [monLastMoveUsed mm >= 0 && monLastMoveUsed mm == monLastMove mm && monLastMoveUsedType mm /= derivedUsedType dex b (activeActor p b) | p <- [P1, P2], let mm = activeMon p b, monActive mm && not (monFainted mm)]) (label "a last move that would have another type now than it had (a Weather Ball, and a weather since)")
    cover 15 "an active Pokemon that has run a move (activeMoveActions derived)" (any (\mm -> mtActiveMoveActions (monTurn mm) > 0) inPlay)
    cover 15 "an active Pokemon with a used move slot (Last Resort's flag derived)" (any (\mm -> any msUsed (SV.toList (monMoves mm))) inPlay)
    seed <- forAll (Gen.word64 Range.linearBounded)
    i1 <- forAll (Gen.int (Range.linear 0 1000))
    i2 <- forAll (Gen.int (Range.linear 0 1000))
    sameStep dex b b' seed i1 i2

-- | Step the original and the battle built from its description with the same choice (the i-th legal choice of each side asked, modulo their number) and the same generator, and compare the draws,
-- the messages and the state at the next decision point.
sameStep :: Dex -> Battle -> Battle -> Word64 -> Int -> Int -> PropertyT IO ()
sameStep dex b b' seed i1 i2 = do
  -- (the two battles offer the same choices: the round trip's property)
  let pick bb p ix = case legalChoices bb p of [] -> Nothing; xs -> Just (xs !! (ix `mod` length xs))
      cs = case request b of
        Awaiting _ a1 a2 -> (if a1 then pick b P1 i1 else Nothing, if a2 then pick b P2 i2 else Nothing)
        Finished _ -> (Nothing, Nothing)
      run x = runSample (mkSMGen seed) (runLogged (const 0) (step dex x cs))
      ((r1, msgs1), g1) = run b
      ((r2, msgs2), g2) = run b'
  case (r1, r2) of
    (Right x1, Right x2) -> do
      footnote ("the choices " ++ show cs)
      footnote ("before: " ++ show (bRequest b, bTurn b, [(p, monActiveTurns am, monLastMove am, mtActiveMoveActions (monTurn am), monSwitchFlag am, monHp am) | p <- [P1, P2], let am = activeMon p b], SV.toList (SV.map acKind (bQueue b))))
      -- the same draws
      show g1 === show g2
      -- the same messages (the log of the step)
      msgs2 === msgs1
      let diffs = stateDiff (normalise dex b x1) (normalise dex b x2)
      footnote (unlines ("the stepped battles differ in:" : diffs))
      forM_ [(p, i) | p <- [P1, P2], i <- [0 .. SV.length (sMons (sideOf p x1)) - 1], noOrders (show (monOf (normalise dex b x1) (Actor p i))) /= noOrders (show (monOf (normalise dex b x2) (Actor p i)))] $ \(p, i) ->
        footnote (show (p, i) ++ " before: " ++ show (monActive (monOf b (Actor p i)), monFainted (monOf b (Actor p i)), monTypeBits (monOf b (Actor p i)), [(msMove x, msPP x, msDisabled x) | x <- SV.toList (monMoves (monOf b (Actor p i)))], monHp (monOf b (Actor p i)), mtAttackedBy (monTurn (monOf b (Actor p i)))) ++ " after: " ++ show (bRequest x1, bTurn x1, monActive (monOf x1 (Actor p i))) ++ "\n  " ++ around (noOrders (show (monOf (normalise dex b x1) (Actor p i)))) (noOrders (show (monOf (normalise dex b x2) (Actor p i)))))
      diffs === []
      -- the order the effects were started in, which the state diff leaves out (their numbers are those of a counter over the whole battle): the same order within each group
      map ranks (orderGroups x2) === map ranks (orderGroups x1)
    _ -> do
      footnote (show (fmap (const ()) r1, fmap (const ()) r2))
      failure

-- | The request's hints of the Pokemon that a Shadow Tag foe traps (@maybeTrapped@ and the hidden trap, set by endTurn, battle.ts 1743-1773) are state that a description does not carry, and they
-- are read only when a move request is made, which comes after the next endTurn has cleared and recomputed them: at the switch request that the foe's faint makes in the same turn the
-- original still has them and the built battle has not, and 'normalise' sets them equal there. The two then reach the next move request alike, with nothing set equal ('normalise' clears them
-- only for a battle that has ended).
pinnedTrapHints :: Dex -> Property
pinnedTrapHints dex = property $ do
  let set sp ms ab = A.object ["species" A..= (sp :: T.Text), "moves" A..= (ms :: [T.Text]), "level" A..= (100 :: Int), "item" A..= ("" :: T.Text), "ability" A..= (ab :: T.Text)]
      team ss = either (error . ("pinnedTrapHints: " ++)) id (parseTeam dex (A.Array (V.fromList ss)))
      isMove x = case request x of Awaiting MoveRequest True True -> True; _ -> False
      bothHints m = reqOf m .&. (reqMaybeTrapped .|. reqTrapHidden) == reqMaybeTrapped .|. reqTrapHidden
      pick x p = case legalChoices x p of [] -> Nothing; c : _ -> Just c
      stepBoth x y seed = let run z = fst (runSample (mkSMGen seed) (step dex z (pick x P1, pick x P2))) in (run x, run y)
  b <- evalEither (fst (runSample (mkSMGen 1) (startBattle dex (team [set "floette" ["shadowball"] "flowerveil"]) (team [set "shedinja" ["splash"] "shadowtag", set "shedinja" ["splash"] "shadowtag"]) >>= advanceWhile dex 1 isMove)))
  view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex b))))
  b' <- evalEither (buildBattle dex view)
  assert (bothHints (activeMon P1 b))
  assert (not (bothHints (activeMon P1 b')))
  sameStep dex b b' 5 0 0
  case stepBoth b b' 5 of
    (Right x1, Right x2) -> do
      -- (the foe's Shadow Tag Shedinja fainted: its side is asked for a replacement, and the Pokemon that was trapped is not)
      bRequest x1 === ReqSwitch
      assert (bothHints (activeMon P1 x1))
      assert (not (bothHints (activeMon P1 x2)))
      -- (the next move request: the same draws, the same messages, and nothing left that differs)
      sameStep dex x1 x2 6 0 0
    _ -> footnote "a step was refused" >> failure

-- | The text around the first place where two texts differ (for a failure's footnote).
around :: String -> String -> String
around a c = "original ..." ++ take 200 (drop (k - 60) a) ++ "\n  built    ..." ++ take 200 (drop (k - 60) c)
  where k = length (takeWhile id (zipWith (==) a c))

-- | The text of a state without the numbers of its effect orders.
noOrders :: String -> String
noOrders str = case str of
  [] -> []
  _ | "esOrder = " `isPrefixOf` str -> "esOrder = _" ++ noOrders (dropWhile (`elem` ['0' .. '9']) (drop 10 str))
  (x : xs) -> x : noOrders xs

-- | What the description cannot carry, set equal in both battles before they are compared, each with the reason (docs/ffi.md, "Playing a view forward"). Everything else is compared
-- as it is, and so is every field of a Pokemon on the bench. The first argument is the turn of the battle the two were made at.
--
-- * bLastSuccessfulMoveThisTurn: the move in use after a move that did something this turn (battle.ts 170), which a built battle in the middle of a turn has as -1 ('Engine.World' says so).
--   Fusion Flare and Fusion Bolt read it, and after the request the only actions left of the turn are the switches and the residual (a request with a move pending is refused for stepping);
--   endTurn resets it (battle.ts 1642).
-- * bSpeedOrder: battle.speedOrder is written by every runSwitch (battle-actions.ts 236) before the SwitchIn event reads it (battle.ts 1019), so its value at a decision point reads nowhere;
--   the description derives it with a tie in the order P1, P2, where Showdown draws.
-- * bEffectOrder: the counter of the states started in the whole battle (battle.ts 3381-3392); a new state takes its value, which is above every state's order in both battles. Only the order
--   of the states matters, and 'orderGroups' compares that.
-- * esHasTarget of the field's states: whether runEvent has run one of a field state's callbacks since it began (battle.ts 908-909), which the description cannot say and takes as true. A weather's
--   subOrder is 5 and a terrain's 0 whatever it is, the in-place test of fieldEvent (battle.ts 548-561) matters only for a state replaced or removed while its handler is queued, and a
--   pseudo-weather's fallback subOrder (2, or 5 with a target) orders only the handlers of two pseudo-weathers that have none of their own ('Engine.Dispatch.fieldHandler').
-- * mtActiveMoveActions of a Pokemon in play: the count of the moves it has run since it came in; the build gives 1 to a Pokemon that has run one, and the only readers (Fake Out, First Impression
--   and Mat Block, data/moves.ts 5103, 5489, 11003) ask whether it is above 1 after the next move's increment, which is whether it is above 0 now: the counts are compared as 0 or more.
-- * the Endless Battle Clause's staleness counters (mtStaleness, mtPendingStaleness, mtVolatileStaleness; battle.ts 1683-1790): the description carries none, so a built battle starts them clear.
--   They are read only by the clause, which acts after turn 100 (battle.ts 1853), and a battle built later than that would count from its own start: a tie that Showdown calls
--   earlier or later (documented in docs/ffi.md).
-- * the state of a status that is gone or is `fnt`: Showdown writes a status's state when the status starts and clears the status alone (`pokemon.status = ''`, battle-actions.ts 141 for a Pokemon that fainted
--   and was replaced), and every reader of the state asks for the status first.
-- * mtAteBerry (Belch, data/moves.ts 1207-1210) of the active Pokemon that has Belch, from the move's disabled flag: Belch is disabled at the start of a turn when no berry was eaten (battle.ts
--   1707-1711), so one that is not disabled means a berry was. Compared for those only: a Pokemon without Belch (Metronome can call it) or on the bench has no key for it, and a request in the
--   middle of a turn at which Belch is disabled but a berry was eaten in that turn is set aside by 'gapOf'.
-- * the request fields of the Pokemon (maybeDisabled, maybeTrapped, trapped hidden, the update bits of mtHidden) in a battle that has ended or is at a switch request: endTurn recomputes them
--   (maybeDisabled at battle.ts 1702 before the DisableMove event, the trap hints at 1743-1773; maybeDisabled is read only by a move choice, side.ts 847),
--   so a battle that ended before its next endTurn holds what the turn left and has no request to show it in, and the original at a switch request in the middle of a turn still holds what the
--   turn's start made while the description has no key for them (docs/ffi.md). The fields are read only by a move request (pokemon.ts 1129-1160, side.ts 996-1010 under `requestState === 'move'`;
--   here 'Engine.Request' and 'Engine.Choice'), and every move request follows an endTurn that clears and recomputes them for each Pokemon in play (battle.ts 1743) or a switch-in's fresh
--   Pokemon, so they cannot reach a draw, a message or a later request. The next move request is compared as it is ('pinnedTrapHints').
-- * monLastMoveUsed and its type of a Pokemon whose snapshot has the move other than its last move: `lastMoveUsed` is the move in use (battle-actions.ts 455), which for a move that calls another
--   (Metronome, Sleep Talk, Copycat, Me First, ...), a reflected one (Magic Bounce) and a copied one (Dancer) is not the move that `last_move` names. Conversion 2 is the only reader of it.
-- * monLastMoveUsedType of a Pokemon whose snapshot has a type other than its last move would have now: it is the type of the ActiveMove after ModifyType (battle-actions.ts 455, 1220 of this
--   engine's Turn.hs), which a move that changes its type (Tera Blast, Weather Ball, Ivy Cudgel, Raging Bull, Revelation Dance, Judgment, Terrain Pulse, Aura Wheel) or an ability does (the -ate
--   abilities, Normalize, Liquid Voice). The build derives it from the state as it is, which may have changed since the move (the weather, the ability, a Terastallization). Conversion 2 is the only reader of it.
-- * mtLastItem: pokemon.lastItem (Harvest, Recycle and Pickup read it) is the last item used up or eaten, which no key of the description gives.
-- * msUsed (Last Resort reads it, data/moves.ts 10073-10090): set by a deduction of PP and reset at every switch-in while the PP stays spent, so the PP does not say it and no key does. The slot of
--   the active Pokemon's last move is derived and compared; a slot of the snapshot that has it set and is not that one is not carried, and a Pokemon not in play has it reset at its switch-in. A
--   snapshot in which Last Resort is in play with such a slot is set aside by 'gapOf', since the move then draws and hits in one battle and fails in the other.
-- * the keys of an ability state and an item state that are -1, "not set" (a key that a start did not write): a description writes the keys of the state in full (a client cannot say -1: 'describe'
--   of the test gives them 0), and a reader of such a key tests for the value it sets, never for -1 as the absence of a start (the checks of Protean's and Libero's flag, Slow Start's counter, ...).
-- * mtHurtThisTurn, mtStatsRaisedThisTurn and mtUsedItemThisTurn of a Pokemon that has them set in the snapshot (the description carries stats_lowered_this_turn and no key for these three):
--   at a request in the middle of a turn they are what the turn's moves left, and they stay set until the end of the turn resets them (battle.ts 1693-1699), which the replacement of a Pokemon
--   that fainted in the Residual comes before; at turn 1 the turn end of turn 0 keeps them (`if (this.turn !== 1)`), so what a lead's switch-in did (an Intrepid Sword boost, a Booster Energy
--   used up) is still set in turn 1. Readers: Assurance (data/moves.ts 648, of the foe's hurtThisTurn), Burning Jealousy and Pickup (turn 1 only, since after the request no move runs
--   before the reset). A Pokemon that has them clear in the snapshot is compared.
-- * mtNewlySwitched of a Pokemon in play: true until the end of the turn it came in (battle.ts 1690), so at a switch request the Pokemon that came in this turn have it and the description
--   builds none with it. Payback is its only reader (target.newlySwitched), no move runs between a request that stepping accepts and the end of the turn (a move pending is refused), and endTurn
--   resets it.
-- * the apparent type of a Terastallized Pokemon, and of a fainted one (a faint, battle.ts 2612-2616, leaves it, and a fainted Pokemon is not in play for endTurn's loop): its Tera type (battle-actions.ts 2009), kept while it is Terastallized, which no key of the description gives. It is read by the compare of the
--   real types with the apparent ones that endTurn makes for a Pokemon that is not Terastallized (battle.ts 1729), so for no one here.
-- * mtNewlySwitched, mtAttackedBy and the two move results of a Pokemon that is not in play: clearVolatile (pokemon.ts 1566-1572), which runs on a Pokemon that leaves the field (battle-actions.ts 134)
--   and on one that faints (battle.ts 2612), gives them true, none, undefined and undefined. What happens to a Pokemon after its faint in the same action is not undone, in Showdown as in
--   the engine: a hit that knocked it out is followed by `gotAttacked` (battle-actions.ts 1038, 1055), the end of its own move by `moveThisTurnResult` (438), so a Pokemon that fainted
--   in this turn can hold them (nothing reads them there: a revived or returning Pokemon is set again by its switch-in), and the description carries `attacked_by` for the active Pokemon only.
-- * mtActiveMoveActions of a Pokemon that is not in play: set to 0 at its switch-in (battle-actions.ts 158-159) and read nowhere before, so what a Pokemon that left the field during the step
--   holds in it does not matter.
normalise :: Dex -> Battle -> Battle -> Battle
normalise dx snap b = (onMons mon b)
  {bSpeedOrder = U.empty, bEffectOrder = 0, bLastSuccessfulMoveThisTurn = -1, bField = noTargets (bField b)}
  where
    mon (p, i) m = (modTurn turn (over (if monTerastallized m || monFainted m then setApparentType (-1) m else m)))
      { monStatusState = if monStatus m `elem` [StatusNone, StatusFainted] then noEffectState else monStatusState m
      , monAbilityState = unkeyed (monAbilityState m), monItemState = unkeyed (monItemState m)
      , monMoves = SV.map (\ms -> ms {msUsed = msUsed ms && monActive m && not (notCarried (msMove ms))}) (monMoves m)
      , monLastMoveUsed = if called then -1 else monLastMoveUsed m
      , monLastMoveUsedType = if called || typeChanged then noType else monLastMoveUsedType m }
      where
        over = if bRequest b `elem` [ReqNone, ReqSwitch] then clearReqFlags . setReqFlag reqMaybeDisabled False else id
        sm = monOf snap (Actor p i)
        st = monTurn sm
        called = monLastMoveUsed sm /= monLastMove sm
        typeChanged = monLastMoveUsedType sm /= derivedUsedType dx snap (Actor p i)
        -- (a slot of the snapshot's active Pokemon that has `used` set and is not the slot of its last move)
        notCarried mv = monActive sm && mv /= monLastMove sm && any (\ms -> msMove ms == mv && msUsed ms) (SV.toList (monMoves sm))
        turn t = t
          { mtActiveMoveActions = if monActive m then min 1 (mtActiveMoveActions t) else 0
          , mtLastItem = noItem
          , mtAteBerry = mtAteBerry t && monActive m && hasBelch dx m
          , mtStaleness = StaleNone
          , mtPendingStaleness = StaleNone
          , mtVolatileStaleness = False
          , mtNewlySwitched = not (monActive m)
          , mtAttackedBy = if monActive m then mtAttackedBy t else SV.empty
          , mtStatsRaisedThisTurn = mtStatsRaisedThisTurn t && not (mtStatsRaisedThisTurn st)
          , mtUsedItemThisTurn = mtUsedItemThisTurn t && not (mtUsedItemThisTurn st)
          , mtHurtThisTurn = if mtHurtThisTurn st /= -1 then -1 else mtHurtThisTurn t
          , mtMoveThisTurnResult = if monActive m then mtMoveThisTurnResult t else MoveUndefined
          , mtMoveLastTurnResult = if monActive m then mtMoveLastTurnResult t else MoveUndefined }
    unkeyed st = st {esA = max 0 (esA st), esB = max 0 (esB st)}
    noTargets f = f {fWeatherState = (fWeatherState f) {esHasTarget = False}, fTerrainState = (fTerrainState f) {esHasTarget = False}, fPseudo = SV.map (\(CondEntry i st) -> CondEntry i st {esHasTarget = False}) (fPseudo f)}
    onMons f x = x {bP1 = side P1 f (bP1 x), bP2 = side P2 f (bP2 x)}
    side p f s = s {sMons = SV.imap (\i -> f (p, i)) (sMons s)}

-- | The order numbers of the effects of each group that the description orders by its lists: each side's conditions, the slot conditions, the active Pokemon's volatiles.
-- (The order between groups is not carried: a Pokemon's status or ability may be older or newer than its item and volatiles, which no key says.)
orderGroups :: Battle -> [[Int]]
orderGroups b = concat [[orders (sConds s), orders (sSlotConds s), [esOrder st | Volatile _ st <- SV.toList (monVolatiles (activeMon p b))]] | p <- [P1, P2], let s = sideOf p b]
  where orders cs = [esOrder st | CondEntry _ st <- SV.toList cs]

-- | The ranks of the values of a list in their sorted order, equal values alike: what is left of a counter's numbers when only their order matters.
ranks :: [Int] -> [Int]
ranks xs = [length (takeWhile (< x) sorted) | x <- xs] where sorted = sort (nub xs)

hasBelch :: Dex -> Mon -> Bool
hasBelch dx m = any (\ms -> mvId (moveData dx (msMove ms)) == "belch") (SV.toList (monMoves m))

-- | What the build derives for the type of `lastMoveUsed`: the type of the last move as the events that decide it give it now, for a Pokemon in play (Struggle's is none).
derivedUsedType :: Dex -> Battle -> Actor -> Int
derivedUsedType dx b a@(Actor p _)
  | monLastMove m < 0 || mvId md == "struggle" = noType
  | monActive m && not (monFainted m) = fst (fst (runSample (mkSMGen 0) (EM.runEng (moveTypeInUse dx a (activeActor (if p == P1 then P2 else P1) b) md) b)))
  | otherwise = mvType md
  where
    m = monOf b a
    md = moveData dx (monLastMove m)

-- | A snapshot that holds state the description cannot carry and that changes what a played turn draws, so that the two battles are not expected to agree (set aside, by name, and counted):
-- Last Resort in play with a slot that is used and is not the last move's (it fails in one battle and hits in the other), Conversion 2 against a foe whose `lastMoveUsed` or its type is not what the build derives, an apparent type that is not the Pokemon's own (an Arceus of a type whose plate it does not hold), a slot that Mimic has filled, a Transform into a Terastallized Pokemon (it takes the apparent type, which is the Tera type or, once the Pokemon has left and come back, its species'), a used item that Recycle, Harvest or Pickup may bring back, a request in the middle of a turn at which a Belch is disabled for
-- the turn's start while the Pokemon has eaten a berry since, a Pokemon on the bench with Belch that has eaten one (the build reads no berry), and a Palafin in Hero forme on the bench with its line shown (it left already the Hero, and its flag stays; the build
-- clears it, as for one that became the Hero at the switch-out, which no key tells apart).
gapOf :: Dex -> Battle -> Maybe String
gapOf dx b
  | any lastResortGap actives = Just "Last Resort with a used slot that the description cannot name"
  | bRequest b == ReqSwitch && any belchGap actives = Just "Belch disabled for the turn, a berry eaten since"
  | or [ monActive m && isMove "conversion2" m && (monLastMoveUsed f /= monLastMove f || monLastMoveUsedType f /= derivedUsedType dx b (activeActor q b)) | (m, q) <- zip actives [P2, P1], let f = activeMon q b ] =
      Just "Conversion 2 against a last move used that the description cannot name"
  | any (\m -> not (monTerastallized m) && not (monFainted m) && monApparentType m >= 0) benched = Just "a type that the players have been told apart from the Pokemon's own (Multitype without its plate)"
  | any (\m -> mtMimicMask (monTurn m) /= 0 && not (monFainted m)) benched = Just "a slot that Mimic has filled, whose own move the description cannot name"
  | or [monTerastallized (activeMon q b) && any (\m -> not (monFainted m) && (isMove "transform" m || hasAb "imposter" m)) (SV.toList (sMons (sideOf p b))) | (p, q) <- [(P1, P2), (P2, P1)]] =
      Just "a Transform to come into a Terastallized Pokemon, whose apparent type it takes"
  | any (\m -> mtLastItem (monTurn m) /= noItem && not (monFainted m) && (isMove "recycle" m || hasAb "harvest" m)) benched || any (hasAb "pickup") actives && any (\m -> mtLastItem (monTurn m) /= noItem && mtUsedItemThisTurn (monTurn m)) actives =
      Just "a used item that may come back and that the description cannot name"
  | any (\m -> not (monActive m) && not (monFainted m) && monHeroShown m) benched = Just "a Palafin in Hero forme on the bench that has shown its switch-in line"
  | any (\m -> not (monActive m) && mtAteBerry (monTurn m) && isMove "belch" m) benched = Just "a Pokemon on the bench with Belch that has eaten a berry"
  | otherwise = Nothing
  where
    actives = [activeMon p b | p <- [P1, P2]]
    benched = concat [SV.toList (sMons (sideOf p b)) | p <- [P1, P2]]
    isMove name m = any (\ms -> mvId (moveData dx (msMove ms)) == name) (SV.toList (monMoves m))
    hasAb name m = name `elem` [abilityId dx (monAbility m), abilityId dx (monSetAbility m)]
    lastResortGap m = monActive m && isMove "lastresort" m && any (\ms -> msUsed ms && msMove ms /= monLastMove m) (SV.toList (monMoves m))
    belchGap m = monActive m && mtAteBerry (monTurn m) && any (\ms -> mvId (moveData dx (msMove ms)) == "belch" && msDisabled ms) (SV.toList (monMoves m))

-- | A battle without the move actions of a side whose Pokemon is gone (fainted) or flagged to switch out. The original keeps such an action in its queue at a request, as Showdown does; it is
-- cancelled when the Pokemon switches out (battle-actions.ts 134, `cancelAction`) or skipped when it is run (a fainted Pokemon), so the description has no key for it and the build has none.
-- Used to compare the two before the step only: after it the queues are the same by the step. The cached speed ('monSpeed', `pokemon.speed`) is left out of that comparison, as the
-- world-snapshot suite leaves it out: a request's own state has the speed that `updateSpeed` last wrote, which the build derives from the stats, and every read of it follows an update. The
-- request's hint fields are left out too (`maybeDisabled`, `maybeTrapped` and the hidden trap of pokemon.ts 1129-1160, set by effects that the request hides, Imprison's and the trapping
-- abilities'): the description carries the slots' disabled flags and `trapped`, no key for the hints, which only the request's JSON shows, and the turn's start recomputes them
-- (battle.ts 1702-1773) before the step reads anything.
withoutDeadMoves :: Battle -> Battle
withoutDeadMoves b = onMons' (\m -> clearReqFlags (setReqFlag reqMaybeDisabled False m {monSpeed = 0})) b {bQueue = SV.filter (not . dead) (bQueue b)}
  where
    dead ac = acKind ac == KMove && case acActor ac of
      Just a -> let m = monOf b a in monFainted m || monHp m <= 0 || monSwitchFlag m /= NoSwitch
      Nothing -> False
    onMons' f x = x {bP1 = (bP1 x) {sMons = SV.map f (sMons (bP1 x))}, bP2 = (bP2 x) {sMons = SV.map f (sMons (bP2 x))}}

-- | Teams whose Pokemon hold the moves and the berries that read what the build derives of a Pokemon's history: Belch with a berry to eat, Last Resort with the moves it needs used, the moves that
-- ask whether the user has moved (Fake Out, First Impression), Tera Blast and the abilities that change a move's type, and Conversion 2.
historyTeams :: Dex -> Gen (Team, Team)
historyTeams = kitTeams
  [ ("pressure", "sitrusberry", Gen.element [["belch", "bodyslam"], ["belch", "tackle", "thunderwave"], ["belch", "splash"]])
  , ("pressure", "oranberry", pure ["belch", "bodyslam", "recover"])
  , ("pressure", "", pure ["lastresort", "tackle", "bodyslam"])
  , ("pressure", "", pure ["lastresort", "tackle"])
  , ("pressure", "", pure ["fakeout", "firstimpression", "tackle"])
  , ("pixilate", "", pure ["terablast", "bodyslam", "conversion2", "tackle"])
  , ("pressure", "", pure ["conversion2", "terablast", "weatherball", "sunnyday"])
  , ("pressure", "", pure ["weatherball", "sunnyday"])
  , ("pressure", "", pure ["weatherball", "raindance"])
  , ("pressure", "", pure ["weatherball", "sandstorm"])
  , ("pressure", "", pure ["weatherball", "sunnyday", "raindance"])
  ] []

-- | Teams of the species whose forme changes for good or in the battle (the Tera formes, Morpeko, Zygarde's Power Construct, Disguise, Zero to Hero, Ice Face), each with its own first ability and
-- a few moves that reach a Terastallization or a faint.
formeTeams :: Dex -> Gen (Team, Team)
formeTeams dex = (,) <$> team <*> team
  where
    species = [t | t <- supportedSpecies dex, any (`T.isPrefixOf` t) formeSpecies]
    moves = [m | m <- ["tackle", "bodyslam", "earthquake", "terablast", "recover", "closecombat", "icebeam", "surf"], m `elem` supportedMoves dex]
    team = do
      n <- Gen.int (Range.linear 2 3)
      sets <- Gen.list (Range.singleton n) set
      either (\e -> error ("formeTeams: parseTeam rejected a generated team: " ++ e)) pure (parseTeam dex (A.Array (V.fromList sets)))
    set = do
      sp <- Gen.element species
      ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.element moves)
      lvl <- Gen.frequency [(3, pure (100 :: Int)), (1, Gen.int (Range.linear 1 100))]
      let ab = spAbility0 (speciesData dex (dxSpeciesIx dex M.! sp))
      pure (A.object ["species" A..= sp, "moves" A..= ms, "ability" A..= ab, "level" A..= lvl, "item" A..= ("" :: T.Text)])

-- | The species (by the start of their ids) whose forme changes in the battle or for good.
formeSpecies :: [T.Text]
formeSpecies = ["morpeko", "ogerpon", "terapagos", "zygarde", "mimikyu", "palafin", "eiscue", "aegislash"]

-- | A regression of the long tier (`Seeded.sameNextTurn`, seed 9218543712550244008 10039528882743373873, after 32 tests): the foe had used Absorb in turn 1 and chose Last Resort, which needs every other
-- slot used. The original's slot was used and the built battle's was not, so Last Resort failed in one and drew its accuracy in the other. The teams are the counterexample's (level 1).
pinnedLastResort :: Dex -> Property
pinnedLastResort dex = property $ do
  let set sp ms = A.object ["species" A..= (sp :: T.Text), "moves" A..= (ms :: [T.Text]), "level" A..= (1 :: Int), "item" A..= ("" :: T.Text), "ability" A..= spAbility0 (speciesData dex (dxSpeciesIx dex M.! sp))]
      team ss = either (error . ("pinnedLastResort: " ++)) id (parseTeam dex (A.Array (V.fromList ss)))
      isMove x = case request x of Awaiting MoveRequest True True -> True; _ -> False
  b <- evalEither (fst (runSample (mkSMGen 3330336796108286360) (startBattle dex (team [set "illumise" ["absorb"], set "abomasnow" ["absorb"]]) (team [set "abomasnow" ["absorb", "lastresort"]]) >>= advanceWhile dex 2 isMove)))
  view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex b))))
  b' <- evalEither (buildBattle dex view)
  -- (the foe has moved, so that its slot of that move is used in the original, and the build says so; it has Last Resort among its choices)
  assert (monLastMove (activeMon P2 b) >= 0 && any (\c -> case c of Move 1 -> True; _ -> False) (legalChoices b P2))
  [(msMove ms, msUsed ms) | ms <- SV.toList (monMoves (activeMon P2 b'))] === [(msMove ms, msUsed ms && msMove ms == monLastMove (activeMon P2 b)) | ms <- SV.toList (monMoves (activeMon P2 b))]
  sameStep dex b b' 0 0 7
