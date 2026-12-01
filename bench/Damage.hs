{-# LANGUAGE BangPatterns, OverloadedStrings #-}
-- | Fixed-work benchmark of the damage query: random playouts on the benchmark's teams, and at every move decision point a query for
-- each of both players' move slots (without Terastallization, and with it where the request offers it).
--
-- Environment: @POKESIM_TRACES@, @POKESIM_DEX@ and @POKESIM_BENCH_TEAMS@ as in @bench/Main.hs@; @POKESIM_BENCH_BATTLES@ (default
-- 1000) the number of battles played from the fixed seed; @POKESIM_BENCH_MODE@ what is asked at a decision point: @off@ (nothing:
-- the playouts alone, to subtract), @full@ ('damageQuery'; the default), @range@ ('damageRange': the highest and the lowest roll). The
-- @range checksum@ of the exact line covers the two numbers of each answer with rolls, so a full run and a range run repeat it.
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
import System.Exit (die)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Random.SplitMix (mkSMGen)
import Text.Printf (printf)

import Engine
import Engine.DamageQuery (DamageRange (..), damageRange)
import Engine.State (activeMon, monMoves)
import Trace (Trace (..))
import Trace.V2 (decodeV2)

-- | A query to ask at a decision point: the attacker, the move slot, Terastallization.
type Cell = (Player, Int, Bool)

data Mode = AskOff | AskFull | AskRange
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
    _ -> die ("bench: POKESIM_BENCH_MODE is off, full or range, not " ++ modeName)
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
