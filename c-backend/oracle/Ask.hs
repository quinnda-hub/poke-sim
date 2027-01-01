{-# LANGUAGE OverloadedStrings #-}
-- | The reference's answers to damage queries ("Engine.DamageQuery") at one decision point, as the numbers of a record that @ps_replay@ compares
-- (c-backend/test/asks.h reads them): every query of both players, range queries, batches with and without replaced sets, and the states a batch builds.
module Ask
  ( asks
  , teamInts
  , queryInts
  , rangeInts
  , hashOf
  , viewCells
  ) where

import Data.Bits (shiftR, xor)
import Data.List (nub, sort, unfoldr)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import System.Random.SplitMix (SMGen, nextWord64, splitSMGen)

import Engine.Choice (Request (..), RequestKind (..), request)
import Engine.DamageQuery
import Engine.Dex
import Engine.State
import Engine.Team

import Canon (sections)

-- | A team as @read_team@ (psco.h) reads it.
teamInts :: Team -> [Int]
teamInts t = length (teamSets t) : concatMap set (teamSets t)
  where
    set s = [ssSpecies s, ssAbility s, ssItem s, ssLevel s, ssNature s, maybe (-1) gender (ssGender s), fromMaybe (-1) (ssTeraType s), fromEnum (ssShiny s)]
      ++ U.toList (ssEvs s) ++ U.toList (ssIvs s) ++ length (ssMoves s) : ssMoves s
    gender g = case g of { GenderM -> 0; GenderF -> 1; GenderNone -> 2 }

ok, none, immune, unexpected, invalidS, standIn' :: Int
(ok, none, immune, unexpected, invalidS, standIn') = (0, 1, 2, 3, 4, 5)

-- | The range that an unsupported draw's reason names, (0, 0) for the other reasons.
drawOf :: T.Text -> [Int]
drawOf why = case T.stripPrefix "a random draw of range [" why of
  Just rest | [lo, hi] <- map (read . T.unpack) (T.splitOn ", " (T.takeWhile (/= ')') rest)) -> [lo, hi]
            | otherwise -> error ("Ask.drawOf: " ++ T.unpack why)
  Nothing -> [0, 0]

reasonOf :: T.Text -> Int
reasonOf why = case [i | (i, start) <- zip [1 ..] starts, start `T.isPrefixOf` why] of
  [i] -> i
  _ -> error ("Ask.reasonOf: " ++ T.unpack why)
  where starts = ["not at a move decision point", "an active Pokemon is missing", "the attacker has no move slot", "the attacker cannot Terastallize now", "the attacker's Terastallization"]

-- | @ps_damage_out@: status, reason, the unexpected draw's range, the critical hit's odds, the rolls and the critical hit's rolls.
queryInts :: DamageResult -> [Int]
queryInts r = case r of
  DamageRolls rs cs (n, d) | length rs == 16, maybe True ((== 16) . length) cs -> [ok, 0, 0, 0, n, d] ++ rs ++ fromMaybe zeros cs
                           | otherwise -> error "Ask.queryInts: not 16 rolls"
  DamageNone -> only none 0 [0, 0]
  DamageImmune -> only immune 0 [0, 0]
  DamageUnsupported why -> only unexpected 0 (drawOf why)
  DamageInvalid why -> only invalidS (reasonOf why) [0, 0]
  where
    zeros = replicate 16 0
    only s why draw = [s, why] ++ draw ++ [0, 0] ++ zeros ++ zeros

rangeInts :: DamageRange -> [Int]
rangeInts r = case r of
  RangeRolls hi lo -> [ok, hi, lo]
  RangeNone -> [none, 0, 0]
  RangeImmune -> [immune, 0, 0]
  RangeUnsupported _ -> [unexpected, 0, 0]
  RangeInvalid _ -> [invalidS, 0, 0]

rowInts :: BatchResult -> [Int]
rowInts (BatchResult s hi lo) = [case s of { BatchOk -> ok; BatchStandIn -> standIn'; BatchNone -> none; BatchImmune -> immune; BatchUnsupported -> unexpected; BatchInvalid -> invalidS }, hi, lo]

mix :: Word64 -> Int -> Word64
mix h x = (h `xor` fromIntegral x) * 1099511628211

-- | A checksum of the canonical state.
hashOf :: Dex -> Battle -> Int
hashOf dx b = fromIntegral (foldl (\h s -> foldl mix (mix h (length s)) s) 14695981039346656037 (sections dx b))

-- | Every move slot of every Pokemon of each side against every Pokemon of the other: 288 cells for two teams of six.
viewCells :: Battle -> [DamageCell]
viewCells b = [DamageCell p a s False d | p <- [P1, P2], a <- team p, s <- [0 .. 3], d <- team (other p)]
  where team p = [0 .. SV.length (sMons (sideOf p b)) - 1]

-- | The states that a batch builds for a full view, by who comes in on each side (-1 for none) and whether the hit is read in the next turn.
pairsOf :: Battle -> [(Int, Int, Bool)]
pairsOf b = nub [(e1, e2, nt) | a <- usable P1, d <- usable P2, let { e1 = enters P1 a; e2 = enters P2 d }, (e1, e2) /= (-1, -1), nt <- [next e1, next e2]]
  where
    preview = bRequest b == ReqTeamPreview
    next attacker = preview || (if bRequest b == ReqSwitch then not (movePending b) else attacker >= 0)
    usable p = [i | (i, m) <- zip [0 ..] (SV.toList (sMons (sideOf p b))), not (monFainted m), monHp m > 0, not (monActive m && beingReplaced m)]
    enters p i = if preview || not (monActive (sMons (sideOf p b) SV.! i)) then i else -1

-- | An endless list of numbers from a generator, and one of them below a bound.
numbers :: SMGen -> [Word64]
numbers = unfoldr (Just . nextWord64)

below :: Int -> Word64 -> Int
below n w = fromIntegral (((w `shiftR` 32) * fromIntegral n) `shiftR` 32)

-- | Another set for the same Pokemon: each part of it changed or not.
variant :: Dex -> [Word64] -> SetSpec -> SetSpec
variant dx rs0 s = case rs0 of
  keep : nat : natAt : ev : evAt : iv : lv : lvAt : ab : abAt : it : itAt : te : teAt : mo : moAt : rest
    | below 100 keep < 12 -> s
    | otherwise -> s
        { ssNature = if below 2 nat == 0 then below (V.length (dxNatures dx)) natAt else ssNature s
        , ssEvs = case below 5 ev of
            0 -> U.fromList (map (below 256) (take 6 rest))
            1 -> U.generate 6 (\i -> if i == below 6 evAt then ssEvs s U.! i `xor` 1 else ssEvs s U.! i) -- another spread with the same stats
            2 -> U.fromList [if i == below 6 evAt || i == 5 then 252 else 0 | i <- [0 .. 5]]
            _ -> ssEvs s
        , ssIvs = if below 5 iv == 0 then U.fromList (map (below 32) (take 6 (drop 6 rest))) else ssIvs s
        , ssLevel = if below 8 lv == 0 then 1 + below 100 lvAt else ssLevel s
        , ssAbility = if below 5 ab < 2 then supported dxAbilityIx supportedAbilities abAt else ssAbility s
        , ssItem = case below 8 it of { 0 -> noItem; n | n < 4 -> supported dxItemIx supportedItems itAt; _ -> ssItem s }
        , ssTeraType = case below 6 te of { 0 -> Nothing; 1 -> Just (below (V.length (dxTypeNames dx)) teAt); _ -> ssTeraType s }
        , ssMoves = case below 8 mo of
            0 -> take 4 (nub (supported dxMoveIx supportedMoves moAt : ssMoves s))
            1 -> reverse (ssMoves s)
            2 -> take (1 + below 4 moAt) (nub (ssMoves s ++ [supported dxMoveIx supportedMoves (rest !! 12)]))
            _ -> ssMoves s
        }
  _ -> s
  where
    supported ix names r = let v = V.fromList (mapMaybe (`M.lookup` ix dx) (sort (names dx))) in v V.! below (V.length v) r

-- | The record of one decision point: @t1@ and @t2@ are the teams the battle was built from, the generator decides what else is asked.
asks :: Dex -> SMGen -> (Team, Team) -> Battle -> [Int]
asks dx g0 (t1, t2) b = queries ++ [2] ++ batch g1 Nothing Nothing plain ++ batch g2 (new sides [0, 2] v1) (new sides [1, 2] v2) (some (numbers g3))
  where
    (ga, gb) = splitSMGen g0
    (g1, g2) = splitSMGen ga
    (g3, g4) = splitSMGen gb
    movePoint = case request b of { Awaiting MoveRequest True True -> True; _ -> False }
    asked = [(p, s, t) | p <- [P1, P2], s <- [-1 .. 4], t <- [False, True]]
    -- (where both players do not choose a move every query answers that: one is enough)
    queries = let qs = if movePoint then asked else take 1 asked
               in length qs : concat [[fromEnum (p == P2), s, fromEnum t] ++ queryInts (damageQuery dx b p s t) ++ rangeInts (damageRange dx b p s t) | (p, s, t) <- qs]
    sides = maybe 0 (below 3) (listToMaybe (numbers g4))
    (gv1, gv2) = splitSMGen g4
    v1 = mapSets (\i -> variant dx (drop (40 * i) (numbers gv1))) t1
    v2 = mapSets (\i -> variant dx (drop (40 * i) (numbers gv2))) t2
    new k which v = if k `elem` which then Just v else Nothing
    active p = activeOrig (sideOf p b)
    plain = viewCells b ++ [DamageCell p (active p) s True (active (other p)) | p <- [P1, P2], s <- [0 .. 3]]
      ++ [DamageCell P1 (-1) 0 False 0, DamageCell P2 0 0 False (-1), DamageCell P1 6 0 False 0, DamageCell P2 0 0 False 6, DamageCell P1 0 4 False 0, DamageCell P2 0 (-1) True 0]
    some rs = [c {dcTera = below 4 r == 0} | (c, r) <- zip (viewCells b) rs]
    batch g m1 m2 cells =
      let rows = damageBatch dx b m1 m2 (SV.fromList cells)
          b1 = replaceSets dx m1 m2 b
          pairs = case request b of { Finished _ -> []; _ -> pairsOf b1 }
          chosen = map snd (take 8 (sort (zip (numbers g) pairs)))
          state (e1, e2, nt) = [e1, e2, fromEnum nt] ++ case hypotheticalSwitch dx e1 e2 nt b1 of { Left why -> 0 : drawOf why ++ [0]; Right bh -> [1, 0, 0, hashOf dx bh] }
       in [fromEnum (maybe False (const True) m1), fromEnum (maybe False (const True) m2)] ++ maybe [] teamInts m1 ++ maybe [] teamInts m2 ++ [hashOf dx b1]
            ++ length cells : concat [[fromEnum (dcPlayer c == P2), dcMon c, dcSlot c, dcFoe c, fromEnum (dcTera c)] ++ rowInts r | (c, r) <- zip cells (SV.toList rows)]
            ++ length chosen : concatMap state chosen
