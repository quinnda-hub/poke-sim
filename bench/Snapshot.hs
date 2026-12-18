{-# LANGUAGE BangPatterns #-}
-- | Fixed-work benchmark of 'writeSnapshot': random playouts on the benchmark's teams, then the snapshot of every decision point written into one buffer, repeated.
-- The playouts are made first, and a warm-up pass writes every snapshot once (so that the battles are fully evaluated); the timed region is the writes alone.
--
-- Environment: @POKESIM_TRACES@ (default @local/traces/campaign@; its @teams.json@), @POKESIM_DEX@, @POKESIM_BENCH_TEAMS@ (default 20 pairs),
-- @POKESIM_BENCH_BATTLES@ (default 200 battles played from a fixed seed), @POKESIM_BENCH_REPEAT@ (default 20 passes over the decision points).
-- Prints nanoseconds and bytes allocated per call (@-T@ is on). Pin it: @taskset -c 1 cabal bench snapshot@ or run the binary under taskset.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Aeson (Value (..), eitherDecodeFileStrict')
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Int (Int32)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import System.Random.SplitMix (mkSMGen)
import Text.Printf (printf)

import Engine
import Engine.Snapshot (snapshotWords, writeSnapshot)

playout :: Dex -> Team -> Team -> Sample [Battle]
playout dx t1 t2 = newBattle dx gen9ou t1 t2 >>= \b0 -> go b0 []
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

-- | A call that writes nothing and takes the same arguments, kept out of line.
noWrite :: Dex -> Battle -> Ptr Int32 -> IO ()
noWrite _ b p = pokeElemOff p 0 (fromIntegral (bTurnOf b))
{-# NOINLINE noWrite #-}

bTurnOf :: Battle -> Int
bTurnOf _ = 1
{-# NOINLINE bTurnOf #-}

main :: IO ()
main = do
  dir <- fromMaybe "local/traces/campaign" <$> lookupEnv "POKESIM_TRACES"
  dexDir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  nTeams <- maybe 20 read <$> lookupEnv "POKESIM_BENCH_TEAMS" :: IO Int
  battles <- maybe 200 read <$> lookupEnv "POKESIM_BENCH_BATTLES" :: IO Int
  repeats <- maybe 20 read <$> lookupEnv "POKESIM_BENCH_REPEAT" :: IO Int
  dex <- loadDex dexDir
  entries <- eitherDecodeFileStrict' (dir </> "teams.json") >>= either die pure
  pairs <- case entries of
    Array es -> mapM (entry dex) (take nTeams (V.toList es))
    _ -> die "bench: teams.json is not an array"
  let go !i g acc
        | i >= battles = (acc, g)
        | otherwise =
            let (t1, t2) = pairs !! (i `mod` length pairs)
                (pts, g') = runSample g (playout dex t1 t2)
             in go (i + 1) g' (pts ++ acc)
      (points, _) = go (0 :: Int) (mkSMGen 20240601) []
  _ <- evaluate (length points)
  statsOn <- getRTSStatsEnabled
  allocaArray snapshotWords $ \buf -> do
    forM_ points $ \b -> writeSnapshot dex b buf
    _ <- peekElemOff buf 0 :: IO Int32
    performMajorGC
    -- the same loop with a call that does nothing, to see what the loop itself costs
    z0 <- if statsOn then Just <$> getRTSStats else pure Nothing
    zt0 <- getMonotonicTimeNSec
    forM_ [1 .. repeats] $ \_ -> forM_ points $ \b -> noWrite dex b buf
    zt1 <- getMonotonicTimeNSec
    z1 <- if statsOn then Just <$> getRTSStats else pure Nothing
    s0 <- if statsOn then Just <$> getRTSStats else pure Nothing
    t0 <- getMonotonicTimeNSec
    forM_ [1 .. repeats] $ \_ -> forM_ points $ \b -> writeSnapshot dex b buf
    t1 <- getMonotonicTimeNSec
    s1 <- if statsOn then Just <$> getRTSStats else pure Nothing
    let calls = fromIntegral (repeats * length points) :: Double
        ns = fromIntegral (t1 - t0) / calls :: Double
    printf "writeSnapshot, %d words, %d decision points of %d battles, %d passes\n" snapshotWords (length points) battles repeats
    printf "ns/call: %.0f (an empty call in the same loop: %.0f)\n" ns (fromIntegral (zt1 - zt0) / calls :: Double)
    case (s0, s1) of
      (Just a, Just b) -> printf "allocated: %.1f bytes/call%s\n" (fromIntegral (allocated_bytes b - allocated_bytes a) / calls :: Double)
        (case (z0, z1) of
           (Just za, Just zb) -> printf " (an empty call in the same loop: %.1f)" (fromIntegral (allocated_bytes zb - allocated_bytes za) / calls :: Double) :: String
           _ -> "")
      _ -> when statsOn (pure ())
  where
    entry dex e = case e of
      Object o | Just (Array xs) <- KM.lookup (K.fromString "teams") o, [a, b] <- V.toList xs ->
        either die pure ((,) <$> parseTeam dex a <*> parseTeam dex b)
      _ -> die "bench: an entry of teams.json has no teams"
