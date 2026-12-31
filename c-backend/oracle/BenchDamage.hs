{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
-- | The reference's side of @bench_damage@ (c-backend/bench): the same positions, the same questions and the same checksum. The positions are every decision point at which both
-- players choose a move, in battles of uniformly random choices as @bench/Main.hs@ plays them. They are made before the clock starts.
module BenchDamage (benchDamage) where

import Control.Exception (evaluate)
import Control.Monad (when)
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import Data.Word (Word64)
import System.CPUTime (getCPUTime)
import System.Exit (die)
import System.Mem (performMajorGC)
import System.Random.SplitMix (mkSMGen)

import Engine.Chance (Sample, roll, runSample)
import Engine.Choice
import Engine.DamageQuery
import Engine.Dex (Dex)
import Engine.Format (gen9ou)
import Engine.State
import Engine.Team (Team)
import Engine.Turn (newBattle, step)

import Ask (viewCells)

positions :: Dex -> (Team, Team) -> Sample [Battle]
positions dx (t1, t2) = newBattle dx gen9ou t1 t2 >>= go []
  where
    go acc b = case request b of
      Finished _ -> pure acc
      Awaiting kind a1 a2 -> do
        c1 <- pick b P1 a1
        c2 <- pick b P2 a2
        r <- step dx b (c1, c2)
        case r of
          Right b' -> go (if kind == MoveRequest && a1 && a2 then b : acc else acc) b'
          Left e -> error ("the engine refused its own legal choice: " ++ show e)
    pick _ _ False = pure Nothing
    pick b p True = let cs = legalChoices b p in (\i -> Just (cs !! i)) <$> roll 0 (length cs)

add :: Word64 -> Int -> Word64
add h x = h * 31 + fromIntegral x

-- | The 16 queries of the two active Pokemon: every move slot, without and with Terastallization.
active, range, batch :: Dex -> Word64 -> Battle -> Word64
active dx h0 b = foldl' one h0 [(p, s, t) | p <- [P1, P2], s <- [0 .. 3], t <- [False, True]]
  where
    one !h (p, s, t) = case damageQuery dx b p s t of
      DamageRolls rs cs (n, d) -> maybe id (flip (foldl' add)) cs (foldl' add (add (add (add h 0) n) d) rs)
      DamageNone -> add h 1
      DamageImmune -> add h 2
      DamageUnsupported _ -> add h 3
      DamageInvalid _ -> add h 4
range dx h0 b = foldl' one h0 [(p, s, t) | p <- [P1, P2], s <- [0 .. 3], t <- [False, True]]
  where
    one !h (p, s, t) = case damageRange dx b p s t of
      RangeRolls hi lo -> add (add (add h 0) hi) lo
      RangeNone -> add h 1
      RangeImmune -> add h 2
      RangeUnsupported _ -> add h 3
      RangeInvalid _ -> add h 4
-- | Every move of every Pokemon of each side against every Pokemon of the other (288 cells for full teams), and the active pair's eight with Terastallization.
batch dx h0 b = SV.foldl' one h0 (damageBatch dx b Nothing Nothing cells)
  where
    cells = SV.fromList (viewCells b ++ [DamageCell p (activeOrig (sideOf p b)) s True (activeOrig (sideOf (other p) b)) | p <- [P1, P2], s <- [0 .. 3]])
    one !h (BatchResult st hi lo) = add (add (add h (case st of { BatchOk -> 0; BatchNone -> 1; BatchImmune -> 2; BatchUnsupported -> 3; BatchInvalid -> 4; BatchStandIn -> 5 })) hi) lo

benchDamage :: Dex -> [(Team, Team)] -> String -> Int -> IO ()
benchDamage dx teams mode battles = do
  ask <- case mode of
    "active" -> pure active
    "range" -> pure range
    "batch" -> pure batch
    "off" -> pure (\_ h _ -> h)
    _ -> die "damage-bench: the mode is active, range, batch or off"
  let pairs = V.fromList teams
      play g i | i == battles = []
               | otherwise = let (bs, g') = runSample g (positions dx (pairs V.! (i `mod` V.length pairs))) in reverse bs ++ play g' (i + 1)
      points = V.fromList (play (mkSMGen 20240601) 0)
  when (V.null pairs) (die "damage-bench: no teams")
  _ <- evaluate (V.foldl' (\n b -> n + bTurn b) 0 points)
  performMajorGC
  t0 <- getCPUTime
  h <- evaluate (V.foldl' (ask dx) 0 points)
  t1 <- getCPUTime
  let us = fromIntegral (t1 - t0) / 1e6 / fromIntegral (max 1 (V.length points)) :: Double
  putStrLn ("haskell " ++ mode ++ ": " ++ show us ++ " us per position")
  putStrLn ("exact: battles " ++ show battles ++ ", positions " ++ show (V.length points) ++ ", checksum " ++ show h)
