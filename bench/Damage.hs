{-# LANGUAGE BangPatterns, OverloadedStrings #-}
-- | Fixed-work benchmark of the damage query: random playouts on the benchmark's teams, and at every move decision point a query for
-- each of both players' move slots (without Terastallization, and with it where the request offers it).
--
-- Environment: @POKESIM_TRACES@, @POKESIM_DEX@ and @POKESIM_BENCH_TEAMS@ as in @bench/Main.hs@; @POKESIM_BENCH_BATTLES@ (default
-- 1000) the number of battles played from the fixed seed; @POKESIM_BENCH_MODE@ what is asked at a decision point: @off@ (nothing:
-- the playouts alone, to subtract), @full@ ('damageQuery'; the default), @range@ ('damageRange': the highest and the lowest roll), @batch@ and @field@ (below). The
-- @range checksum@ of the exact line covers the two numbers of each answer with rolls, so a full run and a range run repeat it.
--
-- The @batch@ mode asks 'damageBatch' for a full view at every decision point of the playouts, of every request kind (team preview and switch requests too): every move
-- of every Pokemon of each side that has not fainted against every foe Pokemon that has not, 288 cells at most. It does so with the sides as they are, and again with each
-- side's sets replaced by its own with the nature and EVs of every set, the item of every set and the ability of a third of them changed by a rule of the pair and the member.
-- It times both, and, alone, the engine's switch ('hypotheticalSwitch') for each pair of entering Pokemon that a view has.
--
-- The @field@ mode is the @batch@ mode for a caller that asks only for the pairs in which the attacker or the defender is on the field (is its side's active Pokemon; at team
-- preview, where nothing is active yet, each side's lead: the Pokemon its slot order brings in first, as 'damageBatch' does). Every move of the attacker, both directions of each
-- such pair, twice per decision point as in @batch@, and the figures are per call. Outside the timed regions it also asks the full view and checks that every row of a call is the
-- full view's row of the same cell.
--
-- The playout of a battle and the cells to ask are made first, outside the timed region; the timed region is the queries alone
-- (seconds, allocated bytes), accumulated over the battles. The playouts do not depend on the mode (the queries do not touch the
-- generator), so a run with queries and one without play the same battles, and @perf stat@ on both, subtracted, gives the
-- instructions of the queries (docs/profiling.md). The @exact:@ line (counts and checksums of every number returned) repeats to
-- the digit for the same battles and mode.
module Main (main) where

import Data.Aeson (Value (..), eitherDecodeFileStrict')
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Bits (xor)
import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.IORef
import Data.List (isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import Data.Word (Word64)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.CPUTime (getCPUTime)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (die, exitSuccess)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Random.SplitMix (SMGen, mkSMGen)
import Text.Printf (printf)

import Engine
import Engine.DamageQuery (DamageRange (..), damageRange, hypotheticalSwitch, beingReplaced, movePending)
import Engine.Dex (Dex (..), abilityId, moveData, mvId, speciesData, spId, supportedAbilities, supportedItems)
import Engine.State (Battle (..), RequestState (..), activeMon, activeOrig, monActive, monFainted, monHp, monMoves, other, sMons, sideOf)
import Engine.Team (SetSpec (..), teamSets)
import Trace (Trace (..))
import Trace.V2 (decodeV2)

-- | A query to ask at a decision point: the attacker, the move slot, Terastallization.
type Cell = (Player, Int, Bool)

data Mode = AskOff | AskFull | AskRange | AskBatch
  deriving (Eq)

-- | Counts by outcome and the checksums of the numbers returned.
data Acc = Acc
  { aRolls :: !Int
  , aCritPossible :: !Int
  , aCritCertain :: !Int
  , aNone :: !Int
  , aImmune :: !Int
  , aUnsupported :: !Int
  , aInvalid :: !Int
  , aSum :: !Word64
  -- ^ every number of the answers (the full query only)
  , aHiLo :: !Word64
  -- ^ the highest and the lowest roll of each answer with rolls, which the range function's answers give too
  }

zeroAcc :: Acc
zeroAcc = Acc 0 0 0 0 0 0 0 0 0

-- | Play one battle to the end with uniformly random legal choices; the decision points where both players choose a move, with the
-- cells to ask there, newest first.
playout :: Dex -> Team -> Team -> Sample [(Battle, [Cell])]
playout dx t1 t2 = do
  b0 <- newBattle dx gen9ou t1 t2
  go b0 []
  where
    go b acc = case request b of
      Finished _ -> pure acc
      Awaiting kind a1 a2 -> do
        c1 <- pick b P1 a1
        c2 <- pick b P2 a2
        r <- step dx b (c1, c2)
        let cs = cellsOf b
            acc' = if kind == MoveRequest && a1 && a2 then forceCells cs `seq` ((b, cs) : acc) else acc
        case r of
          Right b' -> go b' acc'
          Left e -> error ("bench: step rejected its input: " ++ show e)
    pick _ _ False = pure Nothing
    pick b p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)
    forceCells = foldl' (\n (_, s, t) -> n + s + fromEnum t) 0

-- | Every move slot of both players, and its Tera variant where the request offers one.
cellsOf :: Battle -> [Cell]
cellsOf b =
  [ (p, s, t)
  | p <- [P1, P2]
  , let n = SV.length (monMoves (activeMon p b))
        canTera = not (mustStruggle b p) && any isTera (legalChoices b p)
  , s <- [0 .. n - 1]
  , t <- [False] ++ [True | canTera]
  ]
  where
    isTera c = case c of MoveTera _ -> True; _ -> False

hiLo :: Word64 -> [Int] -> Word64
hiLo = foldl' mix

mix :: Word64 -> Int -> Word64
mix h x = (h `xor` fromIntegral x) * 1099511628211

-- | Ask every cell of a decision point and fold the answers into the accumulator.
askAll :: Mode -> Dex -> Acc -> (Battle, [Cell]) -> Acc
askAll mode dx acc0 (b, cells) = foldl' one acc0 cells
  where
    one !acc (p, s, t) = case mode of
      AskOff -> acc
      AskBatch -> acc
      AskFull -> case damageQuery dx b p s t of
        DamageRolls rs cs (cn, cd) ->
          let h1 = foldl' mix (mix (mix (aSum acc) cn) cd) rs
              h2 = maybe (mix h1 (-1)) (foldl' mix h1) cs
          in acc { aRolls = aRolls acc + 1
                 , aCritPossible = aCritPossible acc + fromEnum (cn == 1 && cd /= 1)
                 , aCritCertain = aCritCertain acc + fromEnum (cn == 1 && cd == 1)
                 , aSum = h2
                 , aHiLo = hiLo (aHiLo acc) (take 1 rs ++ drop 15 rs) }
        DamageNone -> acc { aNone = aNone acc + 1, aSum = mix (aSum acc) 1 }
        DamageImmune -> acc { aImmune = aImmune acc + 1, aSum = mix (aSum acc) 2 }
        DamageUnsupported why -> acc { aUnsupported = aUnsupported acc + 1, aSum = T.foldl' (\h c -> mix h (fromEnum c)) (mix (aSum acc) 3) why }
        DamageInvalid why -> acc { aInvalid = aInvalid acc + 1, aSum = T.foldl' (\h c -> mix h (fromEnum c)) (mix (aSum acc) 4) why }
      AskRange -> case damageRange dx b p s t of
        RangeRolls hi lo -> acc { aRolls = aRolls acc + 1, aHiLo = hiLo (aHiLo acc) [hi, lo] }
        RangeNone -> acc { aNone = aNone acc + 1 }
        RangeImmune -> acc { aImmune = aImmune acc + 1 }
        RangeUnsupported _ -> acc { aUnsupported = aUnsupported acc + 1 }
        RangeInvalid _ -> acc { aInvalid = aInvalid acc + 1 }

-- ---------------------------------------------------------------------------
-- The batch mode

-- | Every decision point of a playout with uniformly random legal choices, of every request kind, newest first.
playoutAll :: Dex -> Team -> Team -> Sample [Battle]
playoutAll dx t1 t2 = newBattle dx gen9ou t1 t2 >>= \b0 -> go b0 []
  where
    go b acc = case request b of
      Finished _ -> pure acc
      Awaiting _ a1 a2 -> do
        c1 <- pick b P1 a1
        c2 <- pick b P2 a2
        r <- step dx b (c1, c2)
        case r of
          Right b' -> go b' (b : acc)
          Left e -> error ("bench: step rejected its input: " ++ show e)
    pick _ _ False = pure Nothing
    pick b p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)

-- | A team's own sets with nature, EVs and item changed by a rule of the pair's index, the side and the member, and the ability of every third member.
replaceTeam :: Dex -> Int -> Int -> Team -> Either String Team
replaceTeam dx k side t = parseTeam dx (Array (V.fromList (zipWith set [0 :: Int ..] (teamSets t))))
  where
    natures = M.keys (dxNatureIx dx)
    items = [i | i <- ["leftovers", "lifeorb", "choicescarf", "assaultvest", "boosterenergy", "focussash", "heavydutyboots", ""], i `elem` supportedItems dx]
    abilities = [a | a <- ["intimidate", "drought", "download", "pressure", "swordofruin", "intrepidsword", "levitate"], a `elem` supportedAbilities dx]
    pickFrom xs n = xs !! (n `mod` length xs)
    stat k' v = (K.fromString k', Number (fromIntegral (v :: Int)))
    set i s =
      let n = k * 7 + side * 3 + i
          physical = even n
          evs = Object (KM.fromList [stat "hp" 4, stat (if physical then "atk" else "spa") 252, stat "spe" 252])
          ability = if i `mod` 3 == 0 then pickFrom abilities n else abilityId dx (ssAbility s)
      in Object (KM.fromList
           ([ (K.fromString "species", String (spId (speciesData dx (ssSpecies s))))
            , (K.fromString "moves", Array (V.fromList [String (mvId (moveData dx m)) | m <- ssMoves s]))
            , (K.fromString "nature", String (pickFrom natures n))
            , (K.fromString "evs", evs)
            , (K.fromString "level", Number (fromIntegral (ssLevel s)))
            , (K.fromString "ability", String ability)
            , (K.fromString "item", String (pickFrom items n))
            ]
            ++ [(K.fromString "teraType", String (dxTypeNames dx V.! tt)) | Just tt <- [ssTeraType s]]
            ++ [(K.fromString "gender", String (case g of GenderM -> "M"; GenderF -> "F"; GenderNone -> "N")) | Just g <- [ssGender s]]))

-- | The cells of a full view: every move of every living Pokemon of each side against every living Pokemon of the other.
viewCells :: Battle -> [DamageCell]
viewCells b =
  [ DamageCell p a s False d
  | p <- [P1, P2]
  , a <- living p
  , s <- [0 .. SV.length (monMoves (sMons (sideOf p b) SV.! a)) - 1]
  , d <- living (other p)
  ]
  where
    living p = [i | (i, m) <- zip [0 :: Int ..] (SV.toList (sMons (sideOf p b))), not (monFainted m), monHp m > 0]

-- | The states 'damageBatch' builds for a view: each pair of entering Pokemon (P1's, P2's; -1 for none) with whether the hit is read in the next turn (the turn is finished after the
-- switches): at team preview, at a switch request with no move of the other side queued behind it (the engine finishes the turn, a slow pivot's residual phase included), and where the
-- attacker comes in at a move request (the engine's end of turn, no residual), so a pair with one Pokemon coming in at a move request has a state for each direction.
viewSwitches :: Battle -> [(Int, Int, Bool)]
viewSwitches b = S.toList (S.fromList [(e1, e2, nt) | a <- living P1, d <- living P2, let e1 = enters P1 a, let e2 = enters P2 d, (e1, e2) /= (-1, -1), nt <- [next e1 e2 e1, next e1 e2 e2]])
  where
    preview = bRequest b == ReqTeamPreview
    moveQueued = movePending b
    next e1 e2 attacker = (e1, e2) /= (-1, -1) && (preview || (if bRequest b == ReqSwitch then not moveQueued else attacker >= 0))
    -- (a Pokemon that the request replaces has no state: its cells are invalid)
    living p = [i | (i, m) <- zip [0 :: Int ..] (SV.toList (sMons (sideOf p b))), not (monFainted m), monHp m > 0, not (monActive m && beingReplaced m)]
    enters p i = if preview || not (monActive (sMons (sideOf p b) SV.! i)) then i else -1

-- | The cells of a call that asks only for the pairs in which the attacker or the defender is on the field (at team preview, its side's lead): the cells of 'viewCells' that are such.
fieldCells :: Battle -> [DamageCell]
fieldCells b = filter (onField b) (viewCells b)

-- | Whether a cell's attacker or defender is the active Pokemon of its side ('activeOrig': the lead at team preview).
onField :: Battle -> DamageCell -> Bool
onField b (DamageCell p a _ _ d) = a == activeOrig (sideOf p b) || d == activeOrig (sideOf (other p) b)

-- | The states 'damageBatch' builds for these cells, as 'viewSwitches' does for a full view: each pair of entering Pokemon (P1's, P2's; -1 for none) with whether the hit is read in the
-- next turn, for the cells that reach a state (neither Pokemon fainted or being replaced).
cellSwitches :: Battle -> [DamageCell] -> [(Int, Int, Bool)]
cellSwitches b cs = S.toList (S.fromList [st | c <- cs, let p = dcPlayer c, let am = mon p (dcMon c), let fm = mon (other p) (dcFoe c), usable am, usable fm, let st = entering c, let (e1, e2, _) = st, (e1, e2) /= (-1, -1)])
  where
    preview = bRequest b == ReqTeamPreview
    moveQueued = movePending b
    mon p i = sMons (sideOf p b) SV.! i
    usable m = not (monFainted m) && monHp m > 0 && not (monActive m && beingReplaced m)
    need p i = if preview || not (monActive (mon p i)) then i else -1
    entering c =
      let p = dcPlayer c
          (a, d) = (need p (dcMon c), need (other p) (dcFoe c))
          nextTurn = (a >= 0 || d >= 0) && (preview || (if bRequest b == ReqSwitch then not moveQueued else a >= 0))
      in if p == P1 then (a, d, nextTurn) else (d, a, nextTurn)

-- | What a batch of views came to.
data BatchAcc = BatchAcc
  { bViews :: !Int
  , bCells :: !Int
  , bSwitches :: !Int
  , bOk :: !Int
  , bStandIn :: !Int
  , bNone :: !Int
  , bImmune :: !Int
  , bUnsupported :: !Int
  , bInvalid :: !Int
  , bSum :: !Word64
  }

addRows :: BatchAcc -> SV.Vector BatchResult -> BatchAcc
addRows acc rows = SV.foldl' one acc rows
  where
    one a (BatchResult st hi lo) =
      let h = mix (mix (mix (bSum a) (fromEnum' st)) hi) lo
          a' = a { bCells = bCells a + 1, bSum = h }
      in case st of
           BatchOk -> a' { bOk = bOk a' + 1 }
           BatchStandIn -> a' { bStandIn = bStandIn a' + 1 }
           BatchNone -> a' { bNone = bNone a' + 1 }
           BatchImmune -> a' { bImmune = bImmune a' + 1 }
           BatchUnsupported -> a' { bUnsupported = bUnsupported a' + 1 }
           BatchInvalid -> a' { bInvalid = bInvalid a' + 1 }
    fromEnum' st = case st of BatchOk -> 0; BatchStandIn -> 1; BatchNone -> 2; BatchImmune -> 3; BatchUnsupported -> 4; BatchInvalid -> 5

-- | A strict computation timed: its value, the cpu picoseconds and the bytes allocated.
timedRegion :: Bool -> a -> IO (a, Integer, Integer)
timedRegion statsOn x = do
  s0 <- if statsOn then Just <$> getRTSStats else pure Nothing
  c0 <- getCPUTime
  r <- evaluate x
  c1 <- getCPUTime
  s1 <- if statsOn then Just <$> getRTSStats else pure Nothing
  let db = case (s0, s1) of
        (Just a, Just b) -> fromIntegral (allocated_bytes b - allocated_bytes a)
        _ -> 0
  pure (r, c1 - c0, db)

-- | Everything a batch run adds up.
data Totals = Totals
  { tPoints :: !Int
  , tReal :: !BatchAcc
  , tRepl :: !BatchAcc
  , tSwitches :: !Int
  , tSwitchDraws :: !Int
  , tSwitchSum :: !Word64
  , tSwitchEnds :: !Int
  , tSwitchResiduals :: !Int
  , tSwitchPending :: !Int
  , tCpuReal :: !Integer
  , tCpuRepl :: !Integer
  , tCpuSwitch :: !Integer
  , tBytesReal :: !Integer
  , tBytesRepl :: !Integer
  , tMismatch :: !Int
  -- ^ (field mode) rows that differ from the full view's row of the same cell
  }

batchMain :: Bool -> Dex -> Int -> V.Vector (Team, Team) -> Int -> IORef SMGen -> Bool -> IO ()
batchMain field dex nSources matchups battlesWanted genRef statsOn = do
  replaced <- V.imapM (\k (t1, t2) -> either (die . ("bench: a replacement team was rejected: " ++)) pure ((,) <$> replaceTeam dex k 0 t1 <*> replaceTeam dex k 1 t2)) matchups
  let zeroBatch = BatchAcc 0 0 0 0 0 0 0 0 0 0
      loop !i !tot
        | i >= battlesWanted = pure tot
        | otherwise = do
            g <- readIORef genRef
            let k = i `mod` V.length matchups
                (t1, t2) = matchups V.! k
                (r1, r2) = replaced V.! k
                (pts, g') = runSample g (playoutAll dex t1 t2)
                views = if field then [(b, SV.fromList cs, cellSwitches b cs) | b <- pts, let cs = fieldCells b] else [(b, SV.fromList (viewCells b), viewSwitches b) | b <- pts]
            writeIORef genRef g'
            -- the cells and switch lists are made outside the timed regions
            _ <- evaluate (sum [SV.length cs + length sw | (_, cs, sw) <- views])
            (real, cpuR, bytesR) <- timedRegion statsOn (foldl' (\a (b, cs, sw) -> (addRows a (damageBatch dex b Nothing Nothing cs)) { bViews = bViews a + 1, bSwitches = bSwitches a + length sw }) (tReal tot) views)
            (repl, cpuP, bytesP) <- timedRegion statsOn (foldl' (\a (b, cs, sw) -> (addRows a (damageBatch dex b (Just r1) (Just r2) cs)) { bViews = bViews a + 1, bSwitches = bSwitches a + length sw }) (tRepl tot) views)
            -- (the full view's rows of the same cells, untimed)
            let mismatches = if field then sum [ length [() | (x, y) <- zip (SV.toList (damageBatch dex b mt1 mt2 cs)) [r | (c, r) <- zip full (SV.toList (damageBatch dex b mt1 mt2 (SV.fromList full))), onField b c], x /= y]
                                                   | (b, cs, _) <- views, let full = viewCells b, (mt1, mt2) <- [(Nothing, Nothing), (Just r1, Just r2)] ] else 0
            _ <- evaluate mismatches
            ((nSw, nDraw, sumHp, nEnd, nRes, nPend), cpuS, _) <- timedRegion statsOn (foldl' (\acc (b, _, sw) -> foldl' (switchOne b) acc sw) (tSwitches tot, tSwitchDraws tot, tSwitchSum tot, tSwitchEnds tot, tSwitchResiduals tot, tSwitchPending tot) views)
            loop (i + 1) tot
              { tPoints = tPoints tot + length pts, tReal = real, tRepl = repl, tSwitches = nSw, tSwitchDraws = nDraw, tSwitchSum = sumHp, tSwitchEnds = nEnd, tSwitchResiduals = nRes, tSwitchPending = nPend, tMismatch = tMismatch tot + mismatches
              , tCpuReal = tCpuReal tot + cpuR, tCpuRepl = tCpuRepl tot + cpuP, tCpuSwitch = tCpuSwitch tot + cpuS
              , tBytesReal = tBytesReal tot + bytesR, tBytesRepl = tBytesRepl tot + bytesP }
      -- (the end of turn ran where the turn counter moved; the residual phase ran at a switch request with something queued that was not a move of the other side; a state that the
      -- switch left at a switch request of its own is the cells' invalid one)
      switchOne b (!n, !d, !h, !e, !r, !pn) (e1, e2, nt) = case hypotheticalSwitch dex e1 e2 nt b of
        Left _ -> (n + 1, d + 1, h, e, r, pn)
        Right b' -> ( n + 1, d, mix h (sum [monHp m | p <- [P1, P2], m <- SV.toList (sMons (sideOf p b'))]), e + fromEnum (bTurn b' /= bTurn b)
                    , r + fromEnum (nt && bRequest b == ReqSwitch && not (SV.null (bQueue b))), pn + fromEnum (bRequest b' == ReqSwitch) )
  tot <- loop 0 (Totals 0 zeroBatch zeroBatch 0 0 0 0 0 0 0 0 0 0 0 0)
  let secs c = fromIntegral c / 1e12 :: Double
      real = tReal tot
      repl = tRepl tot
      views = bViews real
      perView c = secs c * 1e6 / fromIntegral views
      unit = if field then "call" else "view" :: String
      outcomes a = printf "outcomes: ok %d, stand-in %d, none %d, immune %d, unsupported %d, invalid %d\n" (bOk a) (bStandIn a) (bNone a) (bImmune a) (bUnsupported a) (bInvalid a) :: IO ()
  printf "damage %s, 1 core, %d trace team pairs, -O2\n" (if field then "field" else "batch" :: String) nSources
  printf "battles: %d, decision points (%s, of every request kind): %d, cells: %d per run (%.1f per %s), switch states: %d (%.1f per %s, %d of them drew: stand-ins, %d ran the end of turn, %d of those with the residual phase, %d ended at a switch request)\n"
    battlesWanted (if field then "a call for the pairs with a Pokemon on the field, twice" else "a full view each" :: String) views (bCells real) (fromIntegral (bCells real) / fromIntegral views :: Double) unit (tSwitches tot) (fromIntegral (tSwitches tot) / fromIntegral views :: Double) unit (tSwitchDraws tot) (tSwitchEnds tot) (tSwitchResiduals tot) (tSwitchPending tot)
  putStr "real sets, "
  outcomes real
  putStr "replaced sets, "
  outcomes repl
  printf "real sets:     cpu %.3fs, us/%s: %.1f, us/cell: %.3f%s\n" (secs (tCpuReal tot)) unit (perView (tCpuReal tot)) (secs (tCpuReal tot) * 1e6 / fromIntegral (bCells real)) (bytesPer unit statsOn (tBytesReal tot) views)
  printf "replaced sets: cpu %.3fs, us/%s: %.1f, us/cell: %.3f%s\n" (secs (tCpuRepl tot)) unit (perView (tCpuRepl tot)) (secs (tCpuRepl tot) * 1e6 / fromIntegral (bCells repl)) (bytesPer unit statsOn (tBytesRepl tot) views)
  printf "switches alone (hypotheticalSwitch): cpu %.3fs, us/switch: %.2f\n" (secs (tCpuSwitch tot)) (secs (tCpuSwitch tot) * 1e6 / fromIntegral (tSwitches tot))
  printf "exact: battles %d, views %d, cells %d, switches %d, switch draws %d, end of turn %d, residual %d, pending %d, switch checksum %d, real: ok %d standin %d none %d immune %d unsupported %d invalid %d checksum %d, replaced: ok %d standin %d none %d immune %d unsupported %d invalid %d checksum %d, allocated bytes %d %d\n"
    battlesWanted views (bCells real) (tSwitches tot) (tSwitchDraws tot) (tSwitchEnds tot) (tSwitchResiduals tot) (tSwitchPending tot) (tSwitchSum tot)
    (bOk real) (bStandIn real) (bNone real) (bImmune real) (bUnsupported real) (bInvalid real) (bSum real)
    (bOk repl) (bStandIn repl) (bNone repl) (bImmune repl) (bUnsupported repl) (bInvalid repl) (bSum repl)
    (tBytesReal tot) (tBytesRepl tot)
  when field $ do
    printf "rows that differ from the full view's row of the same cell (real and replaced sets): %d\n" (tMismatch tot)
    when (tMismatch tot /= 0) (die "bench: a field row differs from the full view's")
  where
    bytesPer unit on b n = if on then printf ", allocated %.0f bytes/%s" (fromIntegral b / fromIntegral n :: Double) (unit :: String) else "" :: String

main :: IO ()
main = do
  dir <- fromMaybe "local/traces/slice0" <$> lookupEnv "POKESIM_TRACES"
  dexDir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  battlesWanted <- maybe 1000 read <$> lookupEnv "POKESIM_BENCH_BATTLES" :: IO Int
  nTeams <- maybe 20 read <$> lookupEnv "POKESIM_BENCH_TEAMS"
  modeName <- fromMaybe "full" <$> lookupEnv "POKESIM_BENCH_MODE"
  mode <- case modeName of
    "off" -> pure AskOff
    "full" -> pure AskFull
    "range" -> pure AskRange
    "batch" -> pure AskBatch
    "field" -> pure AskBatch
    _ -> die ("bench: POKESIM_BENCH_MODE is off, full, range, batch or field, not " ++ modeName)
  exists <- doesDirectoryExist dir
  names <- if exists then listDirectory dir else pure []
  let packedTeams = dir </> "teams.json"
      files = take nTeams (sort [dir </> n | n <- names, isTraceFile n])
  hasPacked <- doesFileExist packedTeams
  sources <- if hasPacked then packedSources nTeams packedTeams else pure (map (\f -> (f, loadTeamsOf f)) files)
  if null sources then die ("bench: no trace files in " ++ dir) else pure ()
  dex <- loadDex dexDir
  teams <- mapM (\(f, load) -> load >>= \ts -> teamsOf dex f ts) sources
  performMajorGC
  let matchups = V.fromList teams
  genRef <- newIORef (mkSMGen 20240601)
  statsOn <- getRTSStatsEnabled
  when (mode == AskBatch) (batchMain (modeName == "field") dex (length sources) matchups battlesWanted genRef statsOn >> exitSuccess)
  let loop :: Int -> Int -> Acc -> Integer -> Integer -> IO (Int, Acc, Integer, Integer)
      loop !i !points !acc !cpu !bytes
        | i >= battlesWanted = pure (points, acc, cpu, bytes)
        | otherwise = do
            g <- readIORef genRef
            let (t1, t2) = matchups V.! (i `mod` V.length matchups)
                (pts, g') = runSample g (playout dex t1 t2)
            writeIORef genRef g'
            length pts `seq` pure ()
            s0 <- if statsOn then Just <$> getRTSStats else pure Nothing
            c0 <- getCPUTime
            let !acc' = foldl' (askAll mode dex) acc pts
            c1 <- getCPUTime
            s1 <- if statsOn then Just <$> getRTSStats else pure Nothing
            let db = case (s0, s1) of
                  (Just a, Just b) -> fromIntegral (allocated_bytes b - allocated_bytes a)
                  _ -> 0
            loop (i + 1) (points + length pts) acc' (cpu + (c1 - c0)) (bytes + db)
  (points, acc, cpuPs, bytes) <- loop 0 0 zeroAcc 0 0
  let queries = aRolls acc + aNone acc + aImmune acc + aUnsupported acc + aInvalid acc
      cpu = fromIntegral cpuPs / 1e12 :: Double
  printf "damage queries (%s), 1 core, %d trace team pairs, -O2\n" modeName (length sources)
  printf "battles: %d, move decision points: %d, queries: %d\n" battlesWanted points queries
  printf "outcomes: rolls %d (crit possible %d, crit certain %d, no crit %d), none %d, immune %d, unsupported %d, invalid %d\n"
    (aRolls acc) (aCritPossible acc) (aCritCertain acc) (aRolls acc - aCritPossible acc - aCritCertain acc)
    (aNone acc) (aImmune acc) (aUnsupported acc) (aInvalid acc)
  printf "queries: cpu %.3fs (timed region only)\n" cpu
  if queries > 0 && mode /= AskOff
    then do
      printf "queries/s: %.0f   us/query: %.2f\n" (fromIntegral queries / cpu) (cpu * 1e6 / fromIntegral queries)
      if statsOn then printf "allocated: %.1f bytes/query\n" (fromIntegral bytes / fromIntegral queries :: Double) else pure ()
    else pure ()
  printf "exact: battles %d, points %d, queries %d, rolls %d, none %d, immune %d, unsupported %d, invalid %d, checksum %d, range checksum %d, allocated bytes %d\n"
    battlesWanted points queries (aRolls acc) (aNone acc) (aImmune acc) (aUnsupported acc) (aInvalid acc) (aSum acc) (aHiLo acc) bytes
  where
    isTraceFile n = (".json" `isSuffixOf` n && not ("-moves.json" `isSuffixOf` n)) || ".trace" `isSuffixOf` n
    packedSources k f = do
      r <- eitherDecodeFileStrict' f
      case r of
        Left e -> die (f ++ ": " ++ e)
        Right (Array es) -> pure [(f ++ " (" ++ show i ++ ")", pure (teamsEntry e)) | (i, e) <- take k (zip [0 :: Int ..] (V.toList es))]
        Right _ -> die (f ++ ": not an array")
    teamsEntry (Object o) = maybe Null id (KM.lookup (K.fromString "teams") o)
    teamsEntry _ = Null
    loadTeamsOf f
      | ".trace" `isSuffixOf` f = do
          r <- decodeV2 <$> BL.readFile f
          either (die . ((f ++ ": ") ++)) (pure . trTeams) r
      | otherwise = do
          r <- eitherDecodeFileStrict' f
          case r of
            Left e -> die (f ++ ": " ++ e)
            Right (Object o) -> pure (maybe Null id (KM.lookup (K.fromString "teams") o))
            Right _ -> die (f ++ ": not an object")
    teamsOf dex f ts = case ts of
      Array xs | [a, b] <- V.toList xs ->
        either (die . ((f ++ ": ") ++)) pure ((,) <$> parseTeam dex a <*> parseTeam dex b)
      _ -> die (f ++ ": no teams")
