{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the battle snapshot ("Engine.Snapshot"): invariants of every word at the decision points of random playouts and of battles
-- built from a view, agreement with the requests the players are sent, that a snapshot is a function of the battle alone, that the C ABI's
-- functions give the same words as the module, and that the static tables are consistent with their counts and names. Nothing here is a
-- hand-written expected value: the layout is read by name from 'snapshotLayout', and a property compares that list with the header.
module Snapshot (snapshotProps) where

import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int32)
import Data.IORef (newIORef)
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.String (fromString)
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr (newStablePtr, freeStablePtr)
import Foreign.Storable (peekElemOff)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (mkSMGen)

import Engine
import Engine.Dex (Dex (..), typeCount, typeEffect)
import Engine.Event (CondId (CSubstitute))
import qualified Engine.Snapshot as S
import Engine.Damage (monTypes)
import Engine.State (Actor (..), Battle (..), FaintEntry (..), Mon (..), Side (..))
import PokeSim.FFI (Cell (..), newCell, psBattleSnapshot, psDexName, psDexTable, psErrArg, psOk)
import Playout (advanceWhile, genLockTeams, genOneOffTeams, genPivotTeams, genSlotTeams, genStatTeams, genTeams, genVolatileTeams, pickBoth, startBattle, stepCap)
import World (atWhereIs, describe, excluded, genSnapshot)

snapshotProps :: Dex -> Int -> [(PropertyName, Property)]
snapshotProps dex n =
  [ ( fromString "snapshot: at every decision point of random playouts every word is in range, the lists are consistent with their counts, the slots are a permutation, hp is 0 exactly when fainted (or, in a battle that is over, when the faint is still queued), and the own side's words agree with the requests the players are sent (hp, status, item, ability, moves, pp, trapped)"
    , withTests (fromIntegral n) (playoutInvariants dex) )
  , ( fromString "snapshot: the same invariants and agreements hold for a battle built from a view"
    , withTests (fromIntegral n) (viewBuiltInvariants dex) )
  , ( fromString "snapshot: it is a function of the battle: the buffer's earlier contents change no word, and the same battle (a playout run again from its seed) gives the same words"
    , withTests (fromIntegral n) (functionOfTheBattle dex) )
  , ( fromString "snapshot: ps_battle_snapshot writes the words of the cell's battle, refuses a buffer that is too small (and a NULL one) without writing, and ps_dex_table and ps_dex_name give the tables and names of the module"
    , withTests (fromIntegral n) (cAbiAgrees dex) )
  , ( fromString "snapshot: the static tables have as many rows as their counts, the type chart is the engine's own, and every id below a count has a name and the count has none"
    , withTests 1 (tablesAreConsistent dex) )
  , ( fromString "snapshot: the offsets and codes of include/pokesim_snapshot.h are exactly the names and values of snapshotLayout"
    , withTests 1 headerMatchesLayout )
  ]

-- ---------------------------------------------------------------------------
-- The layout by name

layout :: M.Map String Int
layout = M.fromList S.snapshotLayout

l :: String -> Int
l k = fromMaybe (error ("snapshot layout has no " ++ k)) (M.lookup k layout)

-- ---------------------------------------------------------------------------
-- Points to check

-- | Every decision point of a random playout (the battle at each request, including team preview), up to a cap on steps.
playoutPoints :: Dex -> Gen (Team, Team) -> PropertyT IO [Battle]
playoutPoints dex teams = do
  (t1, t2) <- forAll teams
  seed <- forAll (Gen.word64 Range.linearBounded)
  pure (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= walk (0 :: Int))))
  where
    walk i b
      | i >= 400 || i >= stepCap = pure [b]
      | otherwise = case request b of
          Finished _ -> pure [b]
          Awaiting _ a1 a2 -> do
            cs <- pickBoth b a1 a2
            r <- step dex b cs
            case r of
              Left _ -> pure [b]
              Right b' -> (b :) <$> walk (i + 1) b'

teamGens :: Dex -> Gen (Team, Team)
teamGens dex = Gen.frequency
  [ (4, genTeams dex), (2, genPivotTeams dex), (2, genStatTeams dex), (2, genVolatileTeams dex), (2, genSlotTeams dex), (1, genLockTeams dex), (1, genOneOffTeams dex) ]

playoutInvariants :: Dex -> Property
playoutInvariants dex = property $ do
  pts <- playoutPoints dex (teamGens dex)
  forM_ pts $ \b -> case checkSnapshot dex b of
    Left e -> footnote (e ++ "\n" ++ show b) >> failure
    Right () -> pure ()
  -- what the words held, so that a run shows whether the lists and flags were ever non-empty
  forM_ (nub (concatMap (featuresOf dex) pts)) (label . fromString)

viewBuiltInvariants :: Dex -> Property
viewBuiltInvariants dex = property $ do
  (w, b) <- genSnapshot dex
  if not (atWhereIs w b) || excluded b /= Nothing
    then label "set aside: the battle ended before the request, or its state is one that a description cannot carry"
    else do
      view <- evalEither (parseView dex (BL.toStrict (A.encode (describe dex b))))
      b' <- evalEither (buildBattle dex view)
      case checkSnapshot dex b' of
        Left e -> footnote e >> failure
        Right () -> pure ()
      -- the words that a description carries, read back from the built battle, are those of the described battle (a transposed word would differ)
      carried dex b' === carried dex b

functionOfTheBattle :: Dex -> Property
functionOfTheBattle dex = property $ do
  (t1, t2) <- forAll (teamGens dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 40))
  let play = fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True)))
  b1 <- evalEither play
  b2 <- evalEither play
  b1 === b2
  S.snapshot dex b1 === S.snapshot dex b2
  -- the buffer's earlier contents change nothing
  fresh <- evalIO (withBuffer 0 (S.writeSnapshot dex b1))
  forM_ [-1, 0x5a5a5a5a, 0x7fffffff] $ \junk -> do
    dirty <- evalIO (withBuffer junk (S.writeSnapshot dex b1))
    dirty === fresh
  VS.toList (S.snapshot dex b1) === fresh
  where
    withBuffer :: Int32 -> (Ptr Int32 -> IO ()) -> IO [Int32]
    withBuffer junk act = allocaArray S.snapshotWords $ \p -> do
      pokeArray p (replicate S.snapshotWords junk)
      act p
      peekArray S.snapshotWords p

-- ---------------------------------------------------------------------------
-- The C ABI functions

cAbiAgrees :: Dex -> Property
cAbiAgrees dex = property $ do
  (t1, t2) <- forAll (teamGens dex)
  pts <- playoutPoints dex (pure (t1, t2))
  k <- forAll (Gen.int (Range.linear 0 (length pts - 1)))
  let b = pts !! k
      cell = (newCell dex t1 t2 0 "p1" "p2") {cBattle = b}
  ref <- evalIO (newIORef cell)
  sp <- evalIO (newStablePtr ref)
  spd <- evalIO (newStablePtr dex)
  -- the whole snapshot
  words' <- evalIO (allocaArray S.snapshotWords $ \p -> do
    pokeArray p (replicate S.snapshotWords (-77))
    r <- psBattleSnapshot sp p (fromIntegral S.snapshotWords)
    ws <- peekArray S.snapshotWords p
    pure (r, ws))
  fst words' === psOk
  snd words' === VS.toList (S.snapshot dex b)
  -- a buffer too small, and a NULL one: refused, nothing written
  small <- evalIO (allocaArray S.snapshotWords $ \p -> do
    pokeArray p (replicate S.snapshotWords (-77))
    r <- psBattleSnapshot sp p (fromIntegral S.snapshotWords - 1)
    ws <- peekArray S.snapshotWords p
    pure (r, ws))
  fst small === psErrArg
  snd small === replicate S.snapshotWords (-77)
  rn <- evalIO (psBattleSnapshot sp nullPtr (fromIntegral S.snapshotWords))
  rn === psErrArg
  -- the tables: sized by a first call, then written
  let tabs = S.dexTables dex
  forM_ [0 .. 5] $ \kind -> do
    Just t <- pure (S.tableOfKind tabs kind)
    let want = U.toList (S.tabData t)
    size <- evalIO (psDexTable spd (fromIntegral kind) nullPtr 0)
    size === fromIntegral (length want)
    got <- evalIO (allocaArray (max 1 (length want)) $ \p -> do
      r <- psDexTable spd (fromIntegral kind) p (fromIntegral (length want))
      ws <- peekArray (length want) p
      pure (r, ws))
    got === (fromIntegral (length want), want)
    short <- evalIO (allocaArray (max 1 (length want)) $ \p -> do
      pokeArray p (replicate (max 1 (length want)) (-77))
      r <- psDexTable spd (fromIntegral kind) p (fromIntegral (length want) - 1)
      first <- peekElemOff p 0
      pure (r, first))
    when (not (null want)) (short === (fromIntegral (length want), -77))
  rk <- evalIO (psDexTable spd 99 nullPtr 0)
  rk === psErrArg
  -- the names
  forM_ [1 .. 8] $ \kind -> do
    let count = nameCount dex kind
    i <- forAll (Gen.int (Range.linear 0 (count - 1)))
    let want = S.dexName dex kind i
    Just name <- pure want
    len <- evalIO (psDexName spd (fromIntegral kind) (fromIntegral i) nullPtr 0)
    let nb = BS.length (TE.encodeUtf8 name)
    len === fromIntegral nb
    bytes <- evalIO (allocaArray (nb + 1) $ \p -> do
      r <- psDexName spd (fromIntegral kind) (fromIntegral i) p (fromIntegral nb + 1)
      ws <- peekArray (nb + 1) p
      pure (r, ws))
    fst bytes === fromIntegral nb
    TE.decodeUtf8 (BS.pack (init (snd bytes))) === name
    last (snd bytes) === 0
    outside <- evalIO (psDexName spd (fromIntegral kind) (fromIntegral count) nullPtr 0)
    outside === psErrArg
  evalIO (freeStablePtr sp >> freeStablePtr spd)

nameCount :: Dex -> Int -> Int
nameCount dx k = case k of
  1 -> V.length (dxSpecies dx)
  2 -> V.length (dxMoves dx)
  3 -> V.length (dxItems dx)
  4 -> V.length (dxAbilities dx)
  5 -> typeCount dx
  6 -> V.length (dxConditions dx)
  7 -> V.length (dxFieldConds dx)
  _ -> V.length (dxNatures dx)

-- ---------------------------------------------------------------------------
-- The tables and the header

tablesAreConsistent :: Dex -> Property
tablesAreConsistent dex = property $ do
  let t = S.dexTables dex
      counts = map fromIntegral (U.toList (S.tabData (S.dtCounts t))) :: [Int]
      rows k = maybe (-1) S.tabRows (S.tableOfKind t k)
      nSpeciesT = V.length (dxSpecies dex)
  S.tabRows (S.dtCounts t) === 1
  counts === map (nameCount dex) [1, 2, 3, 4, 5, 6, 7, 8]
  [rows 1, rows 2, rows 3, rows 4, rows 5] === [counts !! 0, counts !! 1, typeCount dex, counts !! 2, counts !! 3]
  forM_ [0 .. 5] $ \k -> do
    Just tab <- pure (S.tableOfKind t k)
    U.length (S.tabData tab) === S.tabRows tab * S.tabCols tab
  [S.tabCols (S.dtCounts t), S.tabCols (S.dtSpecies t), S.tabCols (S.dtMoves t), S.tabCols (S.dtItems t), S.tabCols (S.dtAbilities t)]
    === map l ["PS_DEX_COUNTS_COLS", "PS_DEX_SPECIES_COLS", "PS_DEX_MOVES_COLS", "PS_DEX_ITEMS_COLS", "PS_DEX_ABILITIES_COLS"]
  counts === [fromIntegral (S.tabData (S.dtCounts t) U.! l n) | n <- ["PS_DEX_COUNT_SPECIES", "PS_DEX_COUNT_MOVES", "PS_DEX_COUNT_ITEMS", "PS_DEX_COUNT_ABILITIES", "PS_DEX_COUNT_TYPES", "PS_DEX_COUNT_CONDS", "PS_DEX_COUNT_FIELD_CONDS", "PS_DEX_COUNT_NATURES"]]
  S.tableOfKind t 6 === Nothing
  -- the chart is the engine's: (defender, attacker)
  let chart = S.dtTypeChart t
  forM_ [(d, a) | d <- [0 .. typeCount dex - 1], a <- [0 .. typeCount dex - 1]] $ \(d, a) ->
    (fromIntegral (S.tabData chart U.! (d * typeCount dex + a)) :: Int) === typeEffect dex d a
  -- the species' base species ids are species, types are types or -1
  let sp = S.dtSpecies t
      col c = [fromIntegral (S.tabData sp U.! (r * S.tabCols sp + c)) :: Int | r <- [0 .. S.tabRows sp - 1]]
  assert (all (\x -> x >= 0 && x < nSpeciesT) (col (l "PS_DEX_SPECIES_BASE_SPECIES")))
  assert (all (\x -> x >= -1 && x < typeCount dex) (col (l "PS_DEX_SPECIES_TYPE1") ++ col (l "PS_DEX_SPECIES_TYPE2")))
  -- the moves: category, target and hits are in their ranges, the flags fit their 16 bits
  let mv = S.dtMoves t
      mcol c = [fromIntegral (S.tabData mv U.! (r * S.tabCols mv + c)) :: Int | r <- [0 .. S.tabRows mv - 1]]
  assert (all (`elem` map l ["PS_MOVE_PHYSICAL", "PS_MOVE_SPECIAL", "PS_MOVE_STATUS"]) (mcol (l "PS_DEX_MOVE_CATEGORY")))
  assert (all (\x -> x >= 0 && x < 2 ^ (16 :: Int)) (mcol (l "PS_DEX_MOVE_FLAGS")))
  assert (all (\x -> x >= -1 && x <= 14) (mcol (l "PS_DEX_MOVE_TARGET")))
  assert (and (zipWith (<=) (mcol (l "PS_DEX_MOVE_HITS_MIN")) (mcol (l "PS_DEX_MOVE_HITS_MAX"))) && all (>= 1) (mcol (l "PS_DEX_MOVE_HITS_MIN")))
  assert (all (\x -> x >= -1 && x < typeCount dex) (mcol (l "PS_DEX_MOVE_TYPE")))
  -- every id has a name and the first id past the count has none; names are unique within a kind that is a table of entries
  forM_ [1 .. 8] $ \k -> do
    let c = nameCount dex k
    forM_ [0 .. c - 1] $ \i -> assert (S.dexName dex k i /= Nothing)
    S.dexName dex k c === Nothing
    S.dexName dex k (-1) === Nothing
  S.dexName dex 0 0 === Nothing
  S.dexName dex 9 0 === Nothing
  let speciesNames = mapMaybe (S.dexName dex 1) [0 .. nSpeciesT - 1]
  length (nub speciesNames) === length speciesNames

-- | The @#define@ lines of the header with an integer (possibly in parentheses) value, by name.
headerMatchesLayout :: Property
headerMatchesLayout = withTests 1 . property $ do
  text <- evalIO (readFile "include/pokesim_snapshot.h")
  let defines = M.fromList [(name, read (filter (`notElem` ("()" :: String)) v) :: Int) | ln <- lines text, "#define" `isPrefixOf` ln, name : v : _ <- [drop 1 (words ln)], isNumber v]
      isNumber v = case filter (`notElem` ("()" :: String)) v of
        '-' : ds@(_ : _) -> all (`elem` ['0' .. '9']) ds
        ds@(_ : _) -> all (`elem` ['0' .. '9']) ds
        [] -> False
  defines === layout
  M.lookup "PS_SNAP_WORDS" defines === Just S.snapshotWords
  M.lookup "PS_SNAP_VERSION" defines === Just S.snapshotVersion

-- ---------------------------------------------------------------------------
-- The invariants of one snapshot

-- | The words of a snapshot that a description of the battle carries: the weather, the terrain, the pseudo-weathers and, for each side, the active slot, each Pokemon's hp, status, stages and
-- volatile ids, the side conditions (id and layers) and the slot conditions' ids; as sets where the order of a list is not part of the description.
carried :: Dex -> Battle -> ([Int], [[Int]])
carried dx b = (header, [sideWords si | si <- [0, 1]])
  where
    v = S.snapshot dx b
    at i = fromIntegral (v VS.! i) :: Int
    header = [at (l "PS_SNAP_H_WEATHER"), at (l "PS_SNAP_H_TERRAIN"), at (l "PS_SNAP_H_PSEUDO_COUNT")] ++ sort [at (l "PS_SNAP_H_PSEUDO" + 4 * i) | i <- [0 .. l "PS_SNAP_PSEUDO_CAP" - 1]]
    sideWords si =
      let sb = l "PS_SNAP_SIDE1" + si * l "PS_SNAP_SIDE_WORDS"
          entries start cap k = sort [(at (sb + start + 4 * i), if k then at (sb + start + 4 * i + 2) else 0) | i <- [0 .. cap - 1]]
          mon o = let mb = sb + l "PS_SNAP_S_MONS" + o * l "PS_SNAP_MON_WORDS"
                   in [at (mb + l "PS_SNAP_M_HP"), at (mb + l "PS_SNAP_M_STATUS")] ++ [at (mb + l "PS_SNAP_M_BOOSTS" + i) | i <- [0 .. 6]]
                        ++ [at (mb + l "PS_SNAP_M_VOLATILE_COUNT")] ++ sort [at (mb + l "PS_SNAP_M_VOLATILES" + 4 * i) | i <- [0 .. l "PS_SNAP_M_VOLATILE_CAP" - 1]]
       in [at (sb + l "PS_SNAP_S_ACTIVE"), at (sb + l "PS_SNAP_S_COND_COUNT")] ++ concat [[a, c] | (a, c) <- entries (l "PS_SNAP_S_CONDS") (l "PS_SNAP_S_COND_CAP") True]
            ++ concat [[a] | (a, _) <- entries (l "PS_SNAP_S_SLOT_CONDS") (l "PS_SNAP_S_SLOT_COND_CAP") False] ++ concatMap mon [0 .. 5]

-- | Which of the words that carry state a snapshot has set: a status, a volatile, a side condition, a slot condition, a pseudo-weather, a weather, a Terastallized Pokemon, a trapped one, a Substitute.
featuresOf :: Dex -> Battle -> [String]
featuresOf dx b =
  [name | (name, on) <- [("a status", any monWord [l "PS_SNAP_M_STATUS"]), ("a volatile", any monWord [l "PS_SNAP_M_VOLATILE_COUNT"]), ("a side condition", any sideWord [l "PS_SNAP_S_COND_COUNT"]),
                         ("a slot condition", any sideWord [l "PS_SNAP_S_SLOT_COND_COUNT"]), ("a pseudo-weather", at (l "PS_SNAP_H_PSEUDO_COUNT") > 0), ("a weather", at (l "PS_SNAP_H_WEATHER") >= 0),
                         ("a terrain", at (l "PS_SNAP_H_TERRAIN") >= 0), ("a Terastallized Pokemon", any monWord [l "PS_SNAP_M_TERASTALLIZED"]), ("a trapped Pokemon", any monWord [l "PS_SNAP_M_TRAPPED"]),
                         ("a Substitute", any monWord [l "PS_SNAP_M_SUBSTITUTE_HP"]), ("a boosted stat", or [at (sideStart si + l "PS_SNAP_S_MONS" + o * l "PS_SNAP_MON_WORDS" + l "PS_SNAP_M_BOOSTS" + i) /= 0 | si <- [0, 1], o <- [0 .. 5], i <- [0 .. 6]]),
                         ("a fainted Pokemon", any monWord [l "PS_SNAP_M_FAINTED"])], on]
  where
    v = S.snapshot dx b
    at i = fromIntegral (v VS.! i) :: Int
    sideStart si = l "PS_SNAP_SIDE1" + si * l "PS_SNAP_SIDE_WORDS"
    monWord k = or [at (sideStart si + l "PS_SNAP_S_MONS" + o * l "PS_SNAP_MON_WORDS" + k) > 0 | si <- [0, 1], o <- [0 .. 5]]
    sideWord k = or [at (sideStart si + k) > 0 | si <- [0, 1]]

-- | What a snapshot of the battle must satisfy, and what it must agree with in the requests the players are sent.
checkSnapshot :: Dex -> Battle -> Either String ()
checkSnapshot dx b
  | VS.length v /= S.snapshotWords = Left "wrong length"
  | otherwise = case [m | (False, m) <- conds] of
      [] -> Right ()
      ms -> Left (unlines (take 12 ms))
  where
    v = S.snapshot dx b
    at :: Int -> Int
    at i = fromIntegral (v VS.! i)
    tabs = S.dexTables dx
    counts = map fromIntegral (U.toList (S.tabData (S.dtCounts tabs))) :: [Int]
    count i = counts !! i
    (nSpecies, nMoves, nItems, nAbilities, nTypes, nConds, nFields) = (count 0, count 1, count 2, count 3, count 4, count 5, count 6)
    kind = at (l "PS_SNAP_H_REQUEST")
    preview = kind == l "PS_SNAP_REQ_PREVIEW"
    inRange lo hi x = x >= lo && x < hi
    subId = fromEnum CSubstitute
    conds = headerConds ++ concat [sideConds p si | (p, si) <- [(P1, 0), (P2, 1)]]
    headerConds =
      [ (at (l "PS_SNAP_H_VERSION") == S.snapshotVersion, "version")
      , (at (l "PS_SNAP_H_TURN") == bTurn b, "turn")
      , (at (l "PS_SNAP_H_MID_TURN") `elem` [0, 1], "mid turn")
      , (inRange 0 4 kind, "request kind")
      , (at (l "PS_SNAP_H_ASKED_P1") `elem` [0, 1] && at (l "PS_SNAP_H_ASKED_P2") `elem` [0, 1], "asked")
      , ((at (l "PS_SNAP_H_RESULT") /= 0) == (kind == 0), "the result is set exactly when the battle is over")
      , (inRange 0 4 (at (l "PS_SNAP_H_RESULT")), "result")
      , (agreesWithRequest, "the request kind and the askers agree with 'request'")
      , (at (l "PS_SNAP_H_WEATHER") == -1 || inRange 0 nFields (at (l "PS_SNAP_H_WEATHER")), "weather id")
      , (at (l "PS_SNAP_H_TERRAIN") == -1 || inRange 0 nFields (at (l "PS_SNAP_H_TERRAIN")), "terrain id")
      , ((at (l "PS_SNAP_H_WEATHER") == -1) <= (at (l "PS_SNAP_H_WEATHER_DURATION") == 0), "no weather, no duration")
      ]
        ++ entryConds "pseudo-weathers" (l "PS_SNAP_H_PSEUDO_COUNT") (l "PS_SNAP_H_PSEUDO") (l "PS_SNAP_PSEUDO_CAP") nFields
    agreesWithRequest = case request b of
      Finished _ -> kind == 0 && at (l "PS_SNAP_H_ASKED_P1") == 0 && at (l "PS_SNAP_H_ASKED_P2") == 0
      Awaiting k a1 a2 ->
        kind == (case k of TeamPreview -> 1; MoveRequest -> 2; SwitchRequest -> 3)
          && (at (l "PS_SNAP_H_ASKED_P1") == 1) == a1 && (at (l "PS_SNAP_H_ASKED_P2") == 1) == a2
    -- a list of entries of 4 words: the true count, at most `cap` entries written, the ids of the rest -1, the written ids in range
    entryConds what countAt start cap hi =
      let cnt = at countAt
          ids = [at (start + 4 * i) | i <- [0 .. cap - 1]]
       in [ (cnt >= 0, what ++ ": count")
          , (take (min cnt cap) ids == filter (>= 0) (take (min cnt cap) ids) && all (== -1) (drop (min cnt cap) ids), what ++ ": entries are written first, the rest are -1 (" ++ show ids ++ ", count " ++ show cnt ++ ")")
          , (all (inRange 0 hi) (take (min cnt cap) ids), what ++ ": ids in range")
          ]
    sideBase si = l "PS_SNAP_SIDE1" + si * l "PS_SNAP_SIDE_WORDS"
    sideConds p si =
      let sb = sideBase si
          s = if p == P1 then bP1 b else bP2 b
          n = length (sMons s)
          sw k = at (sb + l k)
          slots = [at (sb + l "PS_SNAP_S_SLOTS" + i) | i <- [0 .. 5]]
          slot0 = at (sb + l "PS_SNAP_S_SLOTS")
          monBase o = sb + l "PS_SNAP_S_MONS" + o * l "PS_SNAP_MON_WORDS"
          mw o k = at (monBase o + l k)
          alive = [o | o <- [0 .. n - 1], mw o "PS_SNAP_M_HP" > 0]
          -- once the battle has a winner no faint is made any more (Showdown's faintMessages returns at once): one that lost its last HP after that, to the Life Orb of the hit that won, stays queued with 0 HP
          queued = case request b of
            Finished _ -> [o | (o, m) <- zip [0 ..] (SV.toList (sMons s)), any (\f -> feTarget f == Actor p o) (bFaintQueue b), not (monFainted m)]
            _ -> []
          actives = [o | o <- [0 .. n - 1], mw o "PS_SNAP_M_ACTIVE" == 1]
          who = show p ++ ": "
          typesWords o = let q = monBase o + l "PS_SNAP_M_TYPES" in (at q, at (q + 1), at (q + 2))
       in [ (sort (take n slots) == [0 .. n - 1] && all (== -1) (drop n slots), who ++ "slots are a permutation: " ++ show slots)
          , (sw "PS_SNAP_S_ACTIVE" == slot0 || (sw "PS_SNAP_S_ACTIVE" == -1 && preview), who ++ "the active orig is slot 0's")
          , (sw "PS_SNAP_S_LEFT" == length alive + length queued && sw "PS_SNAP_S_LEFT" == sLeft s, who ++ "left counts the Pokemon with hp")
          , (all (\o -> (mw o "PS_SNAP_M_HP", mw o "PS_SNAP_M_FAINTED") == (0, 0)) queued, who ++ "a Pokemon whose faint is queued has no hp and has not fainted")
          , (sw "PS_SNAP_S_TERA_USED" `elem` [0, 1], who ++ "tera used")
          , (length [() | o <- [0 .. n - 1], mw o "PS_SNAP_M_TERASTALLIZED" == 1] <= 1, who ++ "at most one terastallized")
          , (sw "PS_SNAP_S_TOTAL_FAINTED" >= 0 && sw "PS_SNAP_S_FAINTED_LAST_TURN" `inRangeOr` n, who ++ "faint counters")
          , (all (== sw "PS_SNAP_S_ACTIVE") actives && length actives <= 1, who ++ "only the active orig is on the field: " ++ show actives)
          ]
            ++ entryConds (who ++ "side conditions") (sb + l "PS_SNAP_S_COND_COUNT") (sb + l "PS_SNAP_S_CONDS") (l "PS_SNAP_S_COND_CAP") nFields
            ++ entryConds (who ++ "slot conditions") (sb + l "PS_SNAP_S_SLOT_COND_COUNT") (sb + l "PS_SNAP_S_SLOT_CONDS") (l "PS_SNAP_S_SLOT_COND_CAP") nFields
            ++ concat [monConds who (o `elem` queued) o mw (monBase o) | o <- [0 .. n - 1]]
            ++ [(mw o "PS_SNAP_M_SPECIES" == -1, who ++ "a block past the team has no species") | o <- [n .. 5]]
            ++ [ (typesWords o == monTypes dx m, who ++ "mon " ++ show o ++ ": the type words are Engine.Damage.monTypes: " ++ show (typesWords o, monTypes dx m)) | (o, m) <- zip [0 ..] (SV.toList (sMons s)) ]
            ++ requestAgrees p s sb
    inRangeOr x hi = x >= -1 && x < hi
    monConds who isQueued o mw base =
      let w k = mw o k
          hp = w "PS_SNAP_M_HP"
          mx = w "PS_SNAP_M_MAX_HP"
          at' k i = at (base + l k + i)
          mon = who ++ "mon " ++ show o ++ ": "
          moveCount = w "PS_SNAP_M_MOVE_COUNT"
          mslot i = [at (base + l "PS_SNAP_M_MOVES" + l "PS_SNAP_M_MOVE_WORDS" * i + j) | j <- [0 .. 4]]
          slotsW = map mslot [0 .. l "PS_SNAP_M_MOVE_CAP" - 1]
          vcnt = w "PS_SNAP_M_VOLATILE_COUNT"
          vids = [at (base + l "PS_SNAP_M_VOLATILES" + 4 * i) | i <- [0 .. l "PS_SNAP_M_VOLATILE_CAP" - 1]]
       in [ (inRange 0 nSpecies (w "PS_SNAP_M_SPECIES") && inRange 0 nSpecies (w "PS_SNAP_M_BASE_SPECIES"), mon ++ "species")
          , (w "PS_SNAP_M_LEVEL" >= 1 && w "PS_SNAP_M_LEVEL" <= 100, mon ++ "level")
          , (w "PS_SNAP_M_GENDER" `elem` [0, 1, 2], mon ++ "gender")
          , (hp >= 0 && hp <= mx && mx >= 1, mon ++ "hp " ++ show hp ++ "/" ++ show mx)
          , ((hp == 0) == (w "PS_SNAP_M_FAINTED" == 1 || isQueued), mon ++ "hp is 0 exactly when fainted")
          , (inRange 0 7 (w "PS_SNAP_M_STATUS"), mon ++ "status")
          , (w "PS_SNAP_M_FAINTED" == 0 || (w "PS_SNAP_M_STATUS", w "PS_SNAP_M_STATUS_DURATION", w "PS_SNAP_M_STATUS_A", w "PS_SNAP_M_STATUS_B") == (0, 0, 0, 0), mon ++ "a fainted Pokemon has no status and no state")
          , (w "PS_SNAP_M_STATUS" /= 0 || (w "PS_SNAP_M_STATUS_DURATION", w "PS_SNAP_M_STATUS_A", w "PS_SNAP_M_STATUS_B") == (0, 0, 0), mon ++ "no status, no state")
          , (w "PS_SNAP_M_ACTIVE" `elem` [0, 1] && w "PS_SNAP_M_TRAPPED" `elem` [0, 1] && w "PS_SNAP_M_TERASTALLIZED" `elem` [0, 1], mon ++ "flags")
          , (w "PS_SNAP_M_TRAPPED" == 0 || w "PS_SNAP_M_ACTIVE" == 1, mon ++ "only a Pokemon on the field is trapped")
          , (inRange 0 nTypes (w "PS_SNAP_M_TERA_TYPE"), mon ++ "tera type")
          , (all (\k -> let t = at' "PS_SNAP_M_TYPES" k in t == -1 || t == -2 || inRange 0 nTypes t) [0, 1, 2], mon ++ "types")
          , (inRange (-1) nItems (w "PS_SNAP_M_ITEM"), mon ++ "item")
          , (inRange 0 nAbilities (w "PS_SNAP_M_ABILITY") && inRange 0 nAbilities (w "PS_SNAP_M_BASE_ABILITY"), mon ++ "ability")
          , (inRange (-1) nMoves (w "PS_SNAP_M_LAST_MOVE"), mon ++ "last move")
          , (all (> 0) [at' "PS_SNAP_M_STATS" i | i <- [0 .. 4]] && w "PS_SNAP_M_SPEED" >= 0, mon ++ "stats (the cached speed can be 0: a paralysed Pokemon with a base speed of 6 at -6)")
          , (all (\i -> let x = at' "PS_SNAP_M_BOOSTS" i in x >= -6 && x <= 6) [0 .. 6], mon ++ "boosts")
          , (inRange 0 5 moveCount, mon ++ "move count")
          , (and [ (i < min moveCount (l "PS_SNAP_M_MOVE_CAP")) == (s !! 0 >= 0) | (i, s) <- zip [0 :: Int ..] slotsW ], mon ++ "move slots are written first: " ++ show slotsW)
          , (and [ inRange 0 nMoves m && pp >= 0 && pp <= mxpp && mxpp > 0 && dis `elem` [0, 1] && used `elem` [0, 1] | [m, pp, mxpp, dis, used] <- slotsW, m >= 0 ], mon ++ "move slots in range")
          , (and [ s == [-1, 0, 0, 0, 0] | s <- slotsW, s !! 0 < 0 ], mon ++ "unused move slots")
          , (vcnt >= 0, mon ++ "volatile count")
          , (take (min vcnt (l "PS_SNAP_M_VOLATILE_CAP")) vids == filter (>= 0) (take (min vcnt (l "PS_SNAP_M_VOLATILE_CAP")) vids) && all (== -1) (drop (min vcnt (l "PS_SNAP_M_VOLATILE_CAP")) vids), mon ++ "volatiles are written first")
          , (all (inRange 0 nConds) (filter (>= 0) vids), mon ++ "volatile ids")
          , (w "PS_SNAP_M_SUBSTITUTE_HP" >= 0 && (subId `elem` vids || vcnt > l "PS_SNAP_M_VOLATILE_CAP" || w "PS_SNAP_M_SUBSTITUTE_HP" == 0), mon ++ "substitute hp")
          , (w "PS_SNAP_M_ACTIVE_TURNS" >= 0, mon ++ "active turns")
          ]
    -- the own side's words against the request that side is sent
    requestAgrees p s sb =
      let rv = requestView dx b p
          sideOfView = case rv of
            RqWait sv -> Just sv
            RqTeamPreview sv -> Just sv
            RqSwitch _ sv -> Just sv
            RqMove _ _ sv -> Just sv
            RqNone -> Nothing
          monBase o = sb + l "PS_SNAP_S_MONS" + o * l "PS_SNAP_MON_WORDS"
          mw o k = at (monBase o + l k)
          slotsW = [at (sb + l "PS_SNAP_S_SLOTS" + i) | i <- [0 .. 5]]
          who = show p ++ " request: "
          agreeMon (slot, mv) =
            let o = mvTeam mv
                moves = [at (monBase o + l "PS_SNAP_M_MOVES" + l "PS_SNAP_M_MOVE_WORDS" * i) | i <- [0 .. min 4 (mw o "PS_SNAP_M_MOVE_COUNT") - 1]]
                healthOk = case mvHealth mv of
                  Health (HpExact hp mx) st -> hp == mw o "PS_SNAP_M_HP" && mx == mw o "PS_SNAP_M_MAX_HP" && statusWord st == mw o "PS_SNAP_M_STATUS"
                  Health HpFainted _ -> mw o "PS_SNAP_M_HP" == 0 && mw o "PS_SNAP_M_FAINTED" == 1
                  Health (HpPercent _) _ -> False
             in [ (slotsW !! slot == o, who ++ "slot " ++ show slot ++ " holds team member " ++ show o)
                , (healthOk, who ++ "health of " ++ show o ++ " " ++ show (mvHealth mv))
                , (mvItem mv == mw o "PS_SNAP_M_ITEM", who ++ "item")
                , (mvAbility mv == mw o "PS_SNAP_M_ABILITY" && mvBaseAbility mv == mw o "PS_SNAP_M_BASE_ABILITY", who ++ "ability")
                , (mvMoves mv == moves, who ++ "moves " ++ show (mvMoves mv) ++ " against " ++ show moves)
                , (mvTeraType mv == mw o "PS_SNAP_M_TERA_TYPE", who ++ "tera type")
                , ((mvTerastallized mv /= Nothing) == (mw o "PS_SNAP_M_TERASTALLIZED" == 1), who ++ "terastallized")
                , (mvActive mv == (slot == 0), who ++ "active slot")
                ]
          activeAgrees = case rv of
            RqMove av _ _ ->
              let o = at (sb + l "PS_SNAP_S_SLOTS")
                  trappedOk = avTrapped av == (mw o "PS_SNAP_M_TRAPPED" == 1)
                  slotOk (i, rm) = case rm of
                    RmSlot m pp mx _ _ -> let q = monBase o + l "PS_SNAP_M_MOVES" + l "PS_SNAP_M_MOVE_WORDS" * i in at q == m && at (q + 1) == pp && at (q + 2) == mx
                    _ -> True
               in [(trappedOk, who ++ "trapped " ++ show (avTrapped av) ++ " against " ++ show (mw o "PS_SNAP_M_TRAPPED"))]
                    ++ [(all slotOk (zip [0 ..] (avMoves av)), who ++ "pp of the move slots")]
            _ -> []
          _ = s
       in maybe [] (\sv -> concatMap agreeMon (zip [0 ..] (svMons sv))) sideOfView ++ activeAgrees
    statusWord st = case st of
      Nothing -> 0
      Just s' -> case show s' of
        "Brn" -> 1
        "Par" -> 2
        "Psn" -> 3
        "Tox" -> 4
        "Frz" -> 5
        _ -> 6 :: Int
