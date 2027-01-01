{-# LANGUAGE OverloadedStrings #-}
-- | Writes what the C backend reads instead of the JSON data: @ps_dex.bin@ (the loaded 'Dex' as tables of 32-bit integers) and @ps_ids.h@ (every id as a
-- C constant, and the column numbers of the tables). Both carry the same hash, which the C loader checks. The output depends on the data alone.
--
-- Ids are the engine's own: the index of a species, move, ability, item, field condition or type in its 'Dex' table, and 'fromEnum' of a 'CondId' or an
-- 'EventId'. Text that the engine compares at run time (the 'RText' relays, immunity keys) becomes a symbol: an index into one table of distinct strings.
module Export (exportDex, dexHash, natives, mangle) where

import Control.Monad (forM_, unless)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isUpper)
import Data.Int (Int32)
import Data.List (elemIndex, nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import Numeric (showHex)

import Engine.Dex
import Engine.Event
import Engine.Rule

-- | A table's name, its number of columns and its rows.
data Table = Table String Int [[Int]]

-- | The name of a native handler in C: its constructor and its constructor-like arguments (a log-only argument is text and is left out).
mangle :: NativeId -> String
mangle (NAfterFaintBoost st (Just neigh)) = mangle (NAfterFaintBoost st Nothing) ++ "_" ++ T.unpack neigh
mangle n = 'N' : '_' : drop 1 (foldr1 (\a b -> a ++ "_" ++ b) (filter keep (words (unparen (show n)))))
  where
    keep w = case w of
      (c : cs) -> isUpper c && all isAlphaNum cs && w `notElem` ["Just", "Nothing"]
      [] -> False
    unparen = filter (`notElem` ("()" :: String)) . dropText
    dropText s = case break (== '"') s of
      (a, _ : r) -> a ++ dropText (drop 1 (dropWhile (/= '"') r))
      (a, []) -> a

allEffects :: Dex -> [Condition]
allEffects dx = concatMap V.toList [dxConditions dx, dxAbilities dx, dxItems dx, dxFieldConds dx] ++ map mvEffect (V.toList (dxMoves dx)) ++ [mvEffect (dxStruggle dx)]

-- | Every native handler that some effect of the dex names, by its C name, sorted.
natives :: Dex -> M.Map String [String]
natives dx = M.map (nub . sort) (M.fromListWith (++) [(mangle n, [show n]) | cn <- allEffects dx, (_, _, h) <- cnHandlers cn, Just (BNative n) <- [hsBody h]])

boostIx :: BoostStat -> Int
boostIx s = fromMaybe 0 (elemIndex s [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion])

statusIx :: StatusId -> Int
statusIx s = fromMaybe 0 (elemIndex s [Brn, Par, Psn, Tox, Frz, Slp])

targetIx :: RuleTarget -> Int
targetIx t = fromMaybe 0 (elemIndex t [TargetFoe, TargetSelf, TargetFoeSide, TargetAllySide, TargetAll, TargetAllyTeam, TargetNone])

-- | Kind, two integers, the number of boosts, then up to seven (stat, amount) pairs.
effectRow :: Effect -> [Int]
effectRow e = case e of
  EHeal n d -> row 0 n d []
  EBoost bs -> row 1 0 0 bs
  EStatus st -> row 2 (statusIx st) 0 []
  EFlinch -> row 3 0 0 []
  ERoost -> row 4 0 0 []
  EOwnHit -> row 5 0 0 []
  EOwnVolatile -> row 6 0 0 []
  EOwnHitField -> row 7 0 0 []
  EConfuse -> row 8 0 0 []
  ESecondaryHit -> row 9 0 0 []
  ELockedMove -> row 10 0 0 []
  EMustRecharge -> row 11 0 0 []
  EOwnSelfVolatile -> row 12 0 0 []
  EOwnHitSide -> row 13 0 0 []
  where
    row k a b bs = [k, a, b, length bs] ++ pairs 7 [(boostIx s, v) | (s, v) <- bs]

effectKinds :: [String]
effectKinds = ["Heal", "Boost", "Status", "Flinch", "Roost", "OwnHit", "OwnVolatile", "OwnHitField", "Confuse", "SecondaryHit", "LockedMove", "MustRecharge", "OwnSelfVolatile", "OwnHitSide"]

-- | A boost list in the room the C struct has for it: a longer one is an error, not a shorter list under the old count.
pairs :: Int -> [(Int, Int)] -> [Int]
pairs room xs
  | length xs > room = error ("a list of " ++ show (length xs) ++ " boosts, where ps_dex.c has room for " ++ show room)
  | otherwise = take (2 * room) (concat [[s, v] | (s, v) <- xs] ++ repeat 0)

-- | A list that must fit the room that the C struct has for it.
atMost :: Int -> String -> [a] -> [a]
atMost room what xs
  | length xs > room = error (show (length xs) ++ " " ++ what ++ ", where ps_dex.c has room for " ++ show room)
  | otherwise = xs

fromB :: Bool -> Int
fromB = fromEnum

-- | A pool that lists are appended to; a list is its start and length.
type Pool = ([[Int]], Int)

addList :: [[Int]] -> Pool -> ((Int, Int), Pool)
addList xs (acc, n) = ((if null xs then 0 else n, length xs), (reverse xs ++ acc, n + length xs))

-- | The hash that the data file, the id header and every recorded stream carry: two Dexes that differ in anything that the engine reads have different ones ('records').
dexHash :: Dex -> Word64
dexHash dx = let (h, _, _, _) = render dx in h

exportDex :: Dex -> FilePath -> FilePath -> IO ()
exportDex dx binPath headerPath = do
  let (_, bin, header, summary) = render dx
  let clashes = [(k, v) | (k, v) <- M.toList (natives dx), length v > 1, not (any (`T.isInfixOf` T.pack k) ["_SingleTurnLog", "_ActivateLog", "_SingleMoveLog", "_FieldLog"])]
  unless (null clashes) (fail ("native handlers that share a C name: " ++ show clashes))
  forM_ (V.toList (dxMoves dx) ++ [dxStruggle dx]) $ \m ->
    unless (null (mvAllies m) && null (mvIgnoreImmunityTypes m)) (fail ("move with a default the export does not carry: " ++ T.unpack (mvId m)))
  B.writeFile binPath bin
  writeFile headerPath header
  putStrLn summary

-- | The hash, the data file, the header and a line that says what they hold.
render :: Dex -> (Word64, B.ByteString, String, String)
render dx = (hash, bin, header, "ps_dex.bin: " ++ show (B.length bin) ++ " bytes, " ++ show (length tables) ++ " tables, " ++ show nativeCount ++ " native handlers, " ++ show (length syms) ++ " symbols")
  where
    nTypes = typeCount dx
    nativeNames = M.keys (natives dx)
    nativeCount = length nativeNames
    nativeIx = M.fromList (zip nativeNames [0 :: Int ..])
    speciesList = V.toList (dxSpecies dx)
    movesList = V.toList (dxMoves dx)
    -- the dex's Struggle, which the engine takes from its own field, is the row after the last move
    allMoves = movesList ++ [dxStruggle dx]
    conds = V.toList (dxConditions dx)
    abilities = V.toList (dxAbilities dx)
    items = V.toList (dxItems dx)
    fields = V.toList (dxFieldConds dx)

    -- symbols: the empty string is 0
    syms :: [T.Text]
    syms = "" : M.keys (M.fromList [(t, ()) | t <- extra ++ map cnId (conds ++ abilities ++ items ++ fields) ++ map condName [minBound .. maxBound] ++ map mvId allMoves
                                             ++ V.toList (dxTypeNames dx) ++ concat (V.toList (dxTypeImmune dx)) ++ constTexts, not (T.null t)])
    extra = ["recharge", "trapped", "powder", "prankster", "sandstorm", "hail", "brn", "par", "psn", "tox", "frz", "slp", "confused"]
    constTexts = [t | cn <- allEffects dx, (_, _, h) <- cnHandlers cn, Just (BConst (RText t)) <- [hsBody h]]
    symIx = M.fromList (zip syms [0 :: Int ..])
    sym t = M.findWithDefault (error ("no symbol " ++ T.unpack t)) t symIx

    -- the engine tests flags by name on abilities only ('cnHasFlag'); a flag that no ability has is not exported
    cnFlagNames = M.keys (M.fromList [(f, ()) | cn <- abilities, f <- cnFlags cn])
    flagBit = M.fromList (zip cnFlagNames [0 :: Int ..])
    flagsOf cn = foldl' (\acc b -> acc .|. (1 `shiftL` b)) (0 :: Int) [b | f <- cnFlags cn, Just b <- [M.lookup f flagBit]]

    speciesIx t = M.findWithDefault (-1) (toId t) (dxSpeciesIx dx)

    -- the pools, filled in one pass over the moves and one over the effects
    (moveRows, effectPool, secPool) =
      let step (rows, ep0, sp0) m =
            let r = mvRule m
                (onHit, ep1) = addList (map effectRow (mrOnHit r)) ep0
                (self, ep2) = addList (map effectRow (mrSelf r)) ep1
                (selfBoost, ep3) = addList [effectRow (EBoost (mrSelfBoost r)) | not (null (mrSelfBoost r))] ep2
                (secRows, ep4) = foldl' (\(acc, ep) s ->
                  let (t, epA) = addList (map effectRow (secTarget s)) ep
                      (sf, epB) = addList (map effectRow (secSelf s)) epA
                   in (acc ++ [[secChance s, fst t, snd t, fst sf, snd sf]], epB)) ([], ep3) (mrSecondaries r)
                (secs, sp1) = addList secRows sp0
             in (map (\(_, f) -> f m onHit self selfBoost secs) moveCols : rows, ep4, sp1)
          (revRows, (epAcc, _), (spAcc, _)) = foldl' step ([], ([], 0), ([], 0)) allMoves
       in (reverse revRows, reverse epAcc, reverse spAcc)

    moveCols :: [(String, MoveData -> (Int, Int) -> (Int, Int) -> (Int, Int) -> (Int, Int) -> Int)]
    moveCols =
      [ ("ix", s mvIx), ("sym", s (sym . mvId)), ("type", s mvType), ("physical", b mvPhysical), ("status", b mvStatus), ("power", s mvPower)
      , ("accuracy", s mvAccuracy), ("priority", s mvPriority), ("crit_ratio", s mvCritRatio), ("pp", s mvPP), ("no_pp_boosts", b mvNoPPBoosts)
      , ("struggle_recoil", b mvStruggleRecoil), ("supported", b mvSupported), ("self_switch", b mvSelfSwitch), ("stellar_boosted", b mvStellarBoosted)
      , ("ignore_ability", b mvIgnoreAbility), ("ignore_evasion", b mvIgnoreEvasion), ("infiltrates", b mvInfiltrates), ("prankster_boosted", b mvPranksterBoosted)
      , ("has_bounced", b mvHasBounced), ("ruined_spa", s mvRuinedSpA), ("hit", s mvHit), ("flung_item", s mvFlungItem), ("hit_type_mod", s mvHitTypeMod)
      , ("type_changer_boosted", s mvTypeChangerBoosted), ("ruined_atk", s mvRuinedAtk), ("ruined_def", s mvRuinedDef), ("ruined_spd", s mvRuinedSpD)
      , ("has_sheer_force", b mvHasSheerForce), ("total_damage", s mvTotalDamage), ("hit_crit", b mvHitCrit), ("source_effect", s mvSourceEffect), ("external", b mvExternal)
      , ("damaging", r mrDamaging), ("hits", s (hitsOf . mrHits . mvRule)), ("target", s (targetIx . mrTarget . mvRule))
      , ("on_hit", \_ (a, _) _ _ _ -> a), ("on_hit_n", \_ (_, n) _ _ _ -> n), ("self", \_ _ (a, _) _ _ -> a), ("self_n", \_ _ (_, n) _ _ -> n)
      , ("self_boost", \_ _ _ (a, n) _ -> if n == 0 then -1 else a), ("secondaries", \_ _ _ _ (a, _) -> a), ("secondaries_n", \_ _ _ _ (_, n) -> n)
      , ("drain_n", s (maybe 0 fst . mrDrain . mvRule)), ("drain_d", s (maybe 0 snd . mrDrain . mvRule)), ("recoil_n", s (maybe 0 fst . mrRecoil . mvRule)), ("recoil_d", s (maybe 0 snd . mrRecoil . mvRule))
      , ("thaws_target", r mrThawsTarget), ("defrost", r mrDefrost), ("ignore_immunity", r mrIgnoreImmunity), ("contact", r mrContact), ("protect", r mrProtect), ("powder", r mrPowder)
      , ("side_condition", s (fromMaybe (-1) . mrSideCondition . mvRule)), ("weather", s (fromMaybe (-1) . mrWeather . mvRule)), ("terrain", s (fromMaybe (-1) . mrTerrain . mvRule)), ("pseudo_weather", s (fromMaybe (-1) . mrPseudoWeather . mvRule))
      , ("damage", s (damageOf . mrDamage . mvRule)), ("override_off_stat", s (maybe (-1) boostIx . mrOverrideOffensiveStat . mvRule)), ("override_def_stat", s (maybe (-1) boostIx . mrOverrideDefensiveStat . mvRule))
      , ("override_off_pokemon", r mrOverrideOffensivePokemon), ("ignore_defensive", r mrIgnoreDefensive), ("rule_ignore_evasion", r mrIgnoreEvasion), ("rule_self_switch", r mrSelfSwitch), ("force_switch", r mrForceSwitch)
      , ("fail_encore", r mrFailEncore), ("bypass_sub", r mrBypassSub), ("slicing", r mrSlicing), ("sound", r mrSound), ("bullet", r mrBullet), ("must_pressure", r mrMustPressure), ("reflectable", r mrReflectable)
      , ("breaks_protect", r mrBreaksProtect), ("sleep_usable", r mrSleepUsable), ("charge", r mrCharge), ("no_sleep_talk", r mrNoSleepTalk), ("calls_move", r mrCallsMove), ("heal", r mrHeal)
      , ("slot_condition", s (fromMaybe (-1) . mrSlotCondition . mvRule)), ("future_move", r mrFutureMove), ("multi_accuracy", r mrMultiAccuracy), ("will_crit", r mrWillCrit), ("cant_use_twice", r mrCantUseTwice)
      , ("crash_damage", r mrCrashDamage), ("mind_blown_recoil", r mrMindBlownRecoil), ("self_destruct", s (destructOf . mrSelfDestruct . mvRule)), ("punch", r mrPunch), ("flags", s (fromIntegral . mrFlags . mvRule))
      , ("ohko", s (ohkoOf . mrOhko . mvRule)), ("rule_ignore_ability", r mrIgnoreAbility), ("sheer_force_boost", r mrSheerForceBoost), ("spread_target", r mrSpreadTarget), ("self_chance", s (fromMaybe (-1) . mrSelfChance . mvRule)), ("chloroblast_recoil", r mrChloroblastRecoil)
      , ("own_volatile", s (maybe (-1) fromEnum . moveVolatile . mvId)), ("accuracy_on_user", s (\m -> fromB (mvIx m `elem` dxMvAccuracyOnUser dx))), ("type_unknown_maker", s (\m -> fromB (mvIx m >= 0 && dxTypeUnknownMakers dx U.! mvIx m)))
      ]
      where
        s f m _ _ _ _ = f m
        b f m _ _ _ _ = fromB (f m)
        r f m _ _ _ _ = fromB (f (mvRule m))
    hitsOf h = case h of { OneHit -> 0; FixedHits n -> n; TwoToFive -> -1 }
    damageOf d = case d of { Nothing -> 0; Just DamageLevel -> -1; Just (DamageFixed n) -> n }
    destructOf d = case d of { NoSelfDestruct -> 0; SelfDestructAlways -> 1; SelfDestructIfHit -> 2 }
    ohkoOf o = case o of { NoOhko -> 0; OhkoAny -> 1; OhkoImmuneType t -> 2 + fromMaybe (-1) (V.elemIndex t (dxTypeNames dx)) }

    speciesCols :: [(String, SpeciesData -> Int)]
    speciesCols =
      [ ("type1", spType1), ("type2", spType2), ("hp", base 0), ("atk", base 1), ("def", base 2), ("spa", base 3), ("spd", base 4), ("spe", base 5)
      , ("gender", \x -> case spGender x of { FixedMale -> 0; FixedFemale -> 1; FixedGenderless -> 2; GenderFree -> 3 }), ("max_hp", spMaxHp), ("supported", fromB . spSupported)
      , ("weight", spWeight), ("paradox", fromB . spParadox), ("base_species", speciesIx . spBaseSpecies), ("ability0", \x -> M.findWithDefault (-1) (spAbility0 x) (dxAbilityIx dx))
      , ("battle_only", \x -> M.findWithDefault (-1) (spBattleOnly x) (dxSpeciesIx dx)), ("nfe", fromB . spNfe), ("trap_n", length . atMost 3 "trapping abilities" . spTrapAbilities)
      , ("trap0", trap 0), ("trap1", trap 1), ("trap2", trap 2) ]
      where
        base i x = spBase x U.! i
        trap i x = case drop i (spTrapAbilities x) of { (a : _) -> a; [] -> -1 }

    -- effects: the conditions, abilities, items, field conditions and moves (Struggle's last), one table; the handlers of each are a run of the handler table
    effectRows :: ([[Int]], [[Int]], [[Int]])
    effectRows =
      let step (rows, hAcc, hN, cAcc, cN) cn =
            let (hs, cAcc', cN') = foldl' handler ([], cAcc, cN) (cnHandlers cn)
             in (row cn hN (length (cnHandlers cn)) : rows, hs ++ hAcc, hN + length (cnHandlers cn), cAcc', cN')
          (r, h, _, c, _) = foldl' step ([], [], 0, [], 0) (conds ++ abilities ++ items ++ fields ++ map mvEffect allMoves)
          -- a condition's symbol is the name the engine passes for it ('condName'), whatever entry of the data it was built from
          named = [take 12 rw ++ [sym (condName n)] ++ drop 13 rw | (n, rw) <- zip [minBound .. maxBound] (take (length conds) (reverse r))]
       in (named ++ drop (length conds) (reverse r), reverse h, reverse c)
    row cn start n =
      [ cnDuration cn, start, n, fromB (cnSupported cn), fromB (cnBreakable cn), fromB (cnCantSuppress cn), fromB (cnFailSkillSwap cn), fromB (cnIsBerry cn), fromB (cnIgnoreKlutz cn)
      , fromB (cnSuppressWeather cn), fromB (cnNoCopy cn), flagsOf cn, M.findWithDefault 0 (cnId cn) symIx
      , maybe (-1) flPower (cnFling cn), maybe 0 (maybe 0 sym . flStatus) (cnFling cn), maybe 0 (maybe 0 sym . flVolatile) (cnFling cn), maybe 0 (fromB . flEffect) (cnFling cn)
      , length (cnItemBoosts cn) ] ++ pairs 5 [(boostIx st, v) | (st, v) <- cnItemBoosts cn]
    effectColNames = ["duration", "handlers", "handlers_n", "supported", "breakable", "cant_suppress", "fail_skill_swap", "is_berry", "ignore_klutz", "suppress_weather", "no_copy", "flags", "sym"
      , "fling_power", "fling_status", "fling_volatile", "fling_effect", "boosts_n", "boosts"]
    handler (hs, cAcc, cN) (p, e, h) =
      let (kind, a, b', condRows) = case hsBody h of
            Nothing -> (0, 0, 0, [])
            Just (BRule (RChainModify n d cs)) -> (1, n, d, map condRow cs)
            Just (BRule (RUseItem cs)) -> (2, 0, 0, map condRow cs)
            Just (BNative n) -> (3, nativeIx M.! mangle n, 0, [])
            Just (BConst r) -> (4, relayTag r, relayValue r, [])
       in ([fromEnum p, fromEnum e, hsOrder h, hsPriority h, hsSubOrder h, fromB (hsSubDefault h), kind, a, b', cN, length condRows] : hs, reverse condRows ++ cAcc, cN + length condRows)
    condRow c = case c of
      CMoveType t -> [0, t, 0, 0, 0, 0]
      CHolderHpAtMost n d -> [1, n, d, 0, 0, 0]
      CWeather xs -> 2 : length xs : pad4 xs
      CTerrain xs -> 3 : length xs : pad4 xs
    pad4 xs | length xs <= 4 = take 4 (xs ++ repeat (-1))
            | otherwise = error "a rule condition with more than four ids"
    relayTag r = case r of { RNone -> 1; RBool _ -> 2; RInt _ -> 3; RText _ -> 4; RNull -> 8; RFutureMoveDue -> 9; RBounce -> 10; _ -> error "a constant relay the export does not carry" }
    relayValue r = case r of { RBool v -> fromB v; RInt n -> n; RText t -> sym t; _ -> 0 }

    (effRows, handlerRows, condRows') = effectRows

    tables =
      [ Table "species" (length speciesCols) [map (\(_, f) -> f x) speciesCols | x <- speciesList]
      , Table "moves" (length moveCols) moveRows
      , Table "natures" 2 [[natPlus n, natMinus n] | n <- V.toList (dxNatures dx)]
      , Table "typechart" nTypes [[typeEffect dx d a | a <- [0 .. nTypes - 1]] | d <- [0 .. nTypes - 1]]
      , Table "typeimmune" 9 [let ks = atMost 8 "immunities of a type" (dxTypeImmune dx V.! t) in length ks : take 8 (map sym ks ++ repeat 0) | t <- [0 .. nTypes - 1]]
      , Table "typesyms" 1 [[sym t] | t <- V.toList (dxTypeNames dx)]
      , Table "effects" 28 effRows
      , Table "handlers" 11 handlerRows
      , Table "ruleconds" 6 condRows'
      , Table "moveeffects" 18 effectPool
      , Table "secondaries" 5 secPool
      , Table "platetype" 1 [[t] | t <- V.toList (dxPlateType dx)]
      , Table "metronome" 1 [[m] | m <- U.toList (dxMetronome dx)]
      , Table "umbrella" 1 [[w] | w <- dxUmbrellaWeathers dx]
      , names "n_species" (map spId speciesList), names "n_moves" (map mvId allMoves), names "n_abilities" (map cnId abilities), names "n_items" (map cnId items)
      , names "n_fields" (map cnId fields), names "n_conds" (map condName [minBound .. maxBound]), names "n_types" (V.toList (dxTypeNames dx)), names "n_syms" syms
      , names "n_natives" (map T.pack nativeNames), names "n_events" (map (T.pack . drop 2 . show) [minBound .. maxBound :: EventId]), names "n_natures" natureNames
      ]
    natureNames = map fst (sortSnd (M.toList (dxNatureIx dx)))
    sortSnd xs = [(k, i) | (i, k) <- M.toList (M.fromList [(i, k) | (k, i) <- xs])]
    -- names: one row of 48 bytes (12 words) each, padded with zeros
    names n xs = Table n 12 (map packName xs)
    packName t =
      let bs = B.unpack (B.take 47 (TE.encodeUtf8 t))
          padded = map fromIntegral bs ++ replicate (48 - length bs) (0 :: Int)
          word (a : b' : c : d : rest) = (a .|. (b' `shiftL` 8) .|. (c `shiftL` 16) .|. (d `shiftL` 24)) : word rest
          word _ = []
       in word padded

    body = BL.toStrict (BB.toLazyByteString (foldMap tableBytes tables))
    tableBytes (Table n c rs)
      | any ((/= c) . length) rs = error ("table " ++ n ++ " has a row of the wrong width")
      | otherwise = BB.byteString (B.take 16 (TE.encodeUtf8 (T.pack n) <> B.replicate 16 0)) <> BB.int32LE (fromIntegral (length rs)) <> BB.int32LE (fromIntegral c) <> foldMap (foldMap (BB.int32LE . toI32)) rs
    toI32 v | v >= -2147483648 && v <= 4294967295 = fromIntegral v :: Int32
            | otherwise = error ("value out of range: " ++ show v)
    hash = fnv (body <> TE.encodeUtf8 (T.pack constants) <> TE.encodeUtf8 (T.pack records))
    -- The loaded data as it is, for the hash alone. The tables say less: they have an index where the engine compares a text ("Pikachu" and "pikachu" are one base species there), -1 for any name that is not
    -- in the data, and the first 47 bytes of a name. (Left out: the display names, which only the log has, and the ids that 'loadDex' looks up by name, which follow from the rest.)
    records = concat
      [ show speciesList, show allMoves, show (V.toList (dxNatures dx)), show (map V.toList [dxConditions dx, dxAbilities dx, dxItems dx, dxFieldConds dx]), show (V.toList (dxTypeNames dx))
      , show (U.toList (dxTypeChart dx)), show (V.toList (dxTypeImmune dx)), show (V.toList (dxPlateType dx)), show (U.toList (dxMetronome dx)), show (dxUmbrellaWeathers dx), show (dxMvAccuracyOnUser dx)
      , show (U.toList (dxTypeUnknownMakers dx)), show (map M.toList [dxFieldIx dx, dxAbilityIx dx, dxItemIx dx, dxSpeciesIx dx, dxMoveIx dx, dxNatureIx dx]) ]
    fnv = B.foldl' (\h w -> (h `xor` fromIntegral w) * 1099511628211) (14695981039346656037 :: Word64)
    -- the header of eight words ('ps_dex.c'): the hash says which data this is, the size and the checksum of the body that the file is whole
    bin = BL.toStrict (BB.toLazyByteString (BB.byteString "PSDX" <> BB.word32LE 2 <> BB.word64LE hash <> BB.word32LE (fromIntegral (length tables))
      <> BB.word32LE (fromIntegral (B.length body)) <> BB.word64LE (fnv body))) <> body

    -- the events that each native handler is bound to, by its N_ id: the loader refuses any other binding
    nativeEvents = M.fromListWith (.|.) [(mangle n, 1 `shiftL` fromEnum e :: Integer) | cn <- allEffects dx, (_, e, h) <- cnHandlers cn, Just (BNative n) <- [hsBody h]]
    eventMasks = "#define PS_NATIVE_EVENTS { \\\n" ++ concat ["  {" ++ word m ++ ", " ++ word (m `shiftR` 64) ++ "}, \\\n" | n <- nativeNames, let m = M.findWithDefault 0 n nativeEvents] ++ "}\n"
      where word w = "0x" ++ showHex (w .&. 0xFFFFFFFFFFFFFFFF) "ull"

    header = unlines
      [ "/* Generated by c-backend/oracle (the `dex` command). Do not edit: run `make dex` instead. */"
      , "#ifndef PS_IDS_H", "#define PS_IDS_H", ""
      , "#define PS_DEX_HASH_HI " ++ show (hash `shiftR` 32) ++ "u", "#define PS_DEX_HASH_LO " ++ show (hash .&. 0xFFFFFFFF) ++ "u", "" ] ++ constants ++ "\n" ++ eventMasks ++ "\n#endif\n"
    constants = unlines $
      enum "EV" "COUNT" (map (drop 2 . show) [minBound .. maxBound :: EventId])
        ++ enum "PFX" "COUNT" (map (drop 1 . show) [minBound .. maxBound :: Prefix])
        ++ enum "C" "COUNT" (map (drop 1 . show) [minBound .. maxBound :: CondId])
        ++ enum "TY" "COUNT" (V.toList (V.map T.unpack (dxTypeNames dx)))
        ++ enum "NAT" "COUNT" (map T.unpack natureNames)
        ++ enum "FC" "COUNT" (map (T.unpack . cnId) fields)
        ++ enum "AB" "COUNT" (map (T.unpack . cnId) abilities)
        ++ enum "IT" "COUNT" (map (T.unpack . cnId) items)
        ++ enum "MV" "COUNT" (map (T.unpack . mvId) movesList)
        ++ enum "SP" "COUNT" (map (T.unpack . spId) speciesList)
        ++ enum "CF" "COUNT" (map T.unpack cnFlagNames)
        ++ enum "MF" "COUNT" (map (drop 2 . show) [minBound .. maxBound :: MoveFlag])
        ++ enum "EK" "COUNT" effectKinds
        ++ enum "SYM" "COUNT" (map (\t -> if T.null t then "EMPTY" else T.unpack (T.filter isAlphaNum t)) syms)
        ++ enum "N" "COUNT" (map (drop 2) nativeNames)
        ++ enum "MCOL" "COUNT" (map fst moveCols) ++ enum "SCOL" "COUNT" (map fst speciesCols) ++ enum "ECOL" "COUNT" effectColNames
    enum p end xs = ("enum {") : ["  " ++ p ++ "_" ++ x ++ " = " ++ show i ++ "," | (i, x) <- zip [0 :: Int ..] xs] ++ ["  " ++ p ++ "_" ++ end ++ " = " ++ show (length xs), "};", ""]
