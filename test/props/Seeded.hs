{-# LANGUAGE OverloadedStrings #-}
-- | Properties of a battle built from a view and played forward (@Engine.World@, @ps_battle_from_view_seeded@).
--
-- The reference is the battle the description was made from: 'describe' writes the description of a battle at a decision point (a move request, a replacement, or a request in the middle
-- of a turn), 'buildBattle' builds it, and the two are stepped with the same choices and the same generator. Nothing here is an expected value written by hand: what the original does is
-- what the built battle must do, and a field in which the two differ is set equal by 'normalise' with the reason (the field the description does not carry, as docs/ffi.md says).
module Seeded (seededProps) where

import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.List (isPrefixOf, nub, sort)
import Data.String (fromString)
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (mkSMGen)

import Engine
import Engine.Dex (MoveData (..), moveData, noType)
import Engine.State
import Playout (checkBattle)
import World (atWhereIs, describe, excluded, genSnapshot, stateDiff)

seededProps :: Dex -> Int -> [(PropertyName, Property)]
seededProps dex n =
  [ ( fromString "a battle built from the description of a move request, a replacement or a request in the middle of a turn, played forward with a seed and random legal choices, ends: every request offers legal choices, every invariant of a decision point holds, and no step is refused or fails; a description with a move still pending is refused for stepping exactly when the original has a live move queued"
    , withTests (fromIntegral n) (playsToTheEnd dex) )
  , ( fromString "a battle built from a description and the battle it describes, stepped with the same choices and the same generator, draw alike, log the same messages and reach the same next decision point, apart from the fields of 'normalise' (the state a description cannot carry)"
    , withTests (fromIntegral n) (sameNextTurn dex) )
  ]

-- ---------------------------------------------------------------------------
-- The snapshot

-- | A battle at a decision point and the battle built from its description; 'Nothing' when the battle ended first, holds state the description refuses, or has a move pending (which stepping refuses,
-- and the refusal is checked here).
snapshot :: Dex -> PropertyT IO (Maybe (Battle, Battle))
snapshot dex = do
  (w, b) <- genSnapshot dex
  if not (atWhereIs w b)
    then label "the battle ended before the request" >> pure Nothing
    else case excluded b of
      Just why -> label (fromString ("set aside: " ++ why)) >> pure Nothing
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
    seed <- forAll (Gen.word64 Range.linearBounded)
    i1 <- forAll (Gen.int (Range.linear 0 1000))
    i2 <- forAll (Gen.int (Range.linear 0 1000))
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
-- * the state of a status that is gone: Showdown writes a status's state when the status starts and clears the status alone (`pokemon.status = ''`, battle-actions.ts 141 for a Pokemon that fainted
--   and was replaced), and every reader of the state asks for the status first.
-- * mtAteBerry (Belch, data/moves.ts 1207-1210) is for the active Pokemon with Belch only, from the move's disabled flag (Belch is disabled for the turn when no berry was eaten, battle.ts 1707-1711,
--   and the flag is what the description carries); a Pokemon on the bench that ate a berry has no key, so it counts as one that did not (a gap that stepping meets only when it comes in with Belch).
-- * the request fields of the Pokemon (maybeTrapped, trapped hidden, the update bits of mtHidden) in a battle that has ended: endTurn recomputes them (battle.ts 1743-1773), so a battle that ended
--   before its next endTurn holds what the turn left and has no request to show it in.
-- * monLastMoveUsed and its type of a Pokemon whose snapshot has them other than its last move: `lastMoveUsed` is the move in use (battle-actions.ts 455), which for a move that calls another
--   (Metronome, Sleep Talk, Copycat, ...) is the called one, and `last_move` and its build give the calling move. Conversion 2 is the only reader.
-- * mtLastItem: pokemon.lastItem (Harvest, Recycle and Pickup read it) is the last item used up or eaten, which no key of the description gives.
-- * msUsed: moveSlot.used (Last Resort reads it) is set by a deduction of PP and reset at every switch-in while the PP stays spent, so the PP does not say it and no key does.
-- * the keys of an ability state and an item state that are -1, "not set" (a key that a start did not write): a description writes the keys of the state in full (a client cannot say -1: 'describe'
--   of the test gives them 0), and a reader of such a key tests for the value it sets, never for -1 as the absence of a start (the checks of Protean's and Libero's flag, Slow Start's counter, ...).
-- * mtHurtThisTurn: the HP a Pokemon was left with by the last damage of the turn (battle.ts 2155), read only by Assurance of the Pokemon's foe (data/moves.ts 648). The description carries no key
--   for it. After a request that stepping accepts no move runs before the end of the turn resets it (battle.ts 1699; not at the end of turn 0, which the next item says), so a request in the
--   middle of a turn does not need it, and a move request at turn 2 or later has it clear in both.
-- * mtStatsRaisedThisTurn, mtUsedItemThisTurn in turn 1 (or 0), and mtHurtThisTurn then: the turn end of turn 0 keeps them (battle.ts 1693-1699: `if (this.turn !== 1)`), so what the lead's switch-in did
--   (an Intrepid Sword boost, a Booster Energy used up, ...) is still set in turn 1 and ends with it; the description carries stats_lowered_this_turn and no key for these (Burning Jealousy
--   and Pickup read them, in turn 1 only).
-- * mtNewlySwitched of a Pokemon in play: true until the end of the turn it came in (battle.ts 1690), so at a switch request the Pokemon that came in this turn have it and the description
--   builds none with it. Payback is its only reader (target.newlySwitched), no move runs between a request that stepping accepts and the end of the turn (a move pending is refused), and endTurn
--   resets it.
-- * the apparent type of a Terastallized Pokemon: its Tera type (battle-actions.ts 2009), kept while it is Terastallized, which no key of the description gives. It is read by the compare of the
--   real types with the apparent ones that endTurn makes for a Pokemon that is not Terastallized (battle.ts 1729), so for no one here.
-- * mtNewlySwitched, mtAttackedBy and the two move results of a Pokemon that is not in play: clearVolatile (pokemon.ts 1566-1572), which runs on a Pokemon that leaves the field (battle-actions.ts 134)
--   and on one that faints (battle.ts 2612), gives them true, none, undefined and undefined. The engine's own state of a Pokemon that fainted in this turn keeps what it had (nothing reads it there: a revived or returning Pokemon is
--   set again by its switch-in), and the description carries `attacked_by` for the active Pokemon only.
-- * mtActiveMoveActions of a Pokemon that is not in play: set to 0 at its switch-in (battle-actions.ts 158-159) and read nowhere before, so what a Pokemon that left the field during the step
--   holds in it does not matter.
normalise :: Dex -> Battle -> Battle -> Battle
normalise dx snap b = (onMons mon b)
  {bSpeedOrder = U.empty, bEffectOrder = 0, bLastSuccessfulMoveThisTurn = -1, bField = noTargets (bField b)}
  where
    turn0 = bTurn snap
    mon (p, i) m = (modTurn turn (over (if monTerastallized m then setApparentType (-1) m else m)))
      { monStatusState = if monStatus m == StatusNone then noEffectState else monStatusState m
      , monAbilityState = unkeyed (monAbilityState m), monItemState = unkeyed (monItemState m), monMoves = SV.map (\ms -> ms {msUsed = False}) (monMoves m)
      , monLastMoveUsed = if called then -1 else monLastMoveUsed m
      , monLastMoveUsedType = if called then noType else monLastMoveUsedType m }
      where
        over = if bRequest b == ReqNone then clearReqFlags else id
        called = let sm = monOf snap (Actor p i) in monLastMoveUsed sm /= monLastMove sm
        turn t = t
          { mtActiveMoveActions = if monActive m then min 1 (mtActiveMoveActions t) else 0
          , mtLastItem = noItem
          , mtAteBerry = mtAteBerry t && monActive m && any (\ms -> mvId (moveData dx (msMove ms)) == "belch") (SV.toList (monMoves m))
          , mtStaleness = StaleNone
          , mtPendingStaleness = StaleNone
          , mtVolatileStaleness = False
          , mtNewlySwitched = not (monActive m)
          , mtAttackedBy = if monActive m then mtAttackedBy t else SV.empty
          , mtStatsRaisedThisTurn = mtStatsRaisedThisTurn t && turn0 > 1
          , mtUsedItemThisTurn = mtUsedItemThisTurn t && turn0 > 1
          , mtHurtThisTurn = -1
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
