{-# LANGUAGE OverloadedStrings #-}
-- | The reference side of the C backend's differential test. It plays battles through the Haskell engine and writes, for every decision point, the state, the
-- request, the legal choices, the choices made and the draws the step made. @ps_replay@ (c-backend/test) plays the same battles through the C engine and
-- compares everything. Nothing here changes the engine; it only calls it.
--
-- Usage:
--   c-oracle dex OUT.bin OUT.h [DEXDIR]          write the C backend's data file and id header
--   c-oracle traces [--every N] [--limit N] PATH..   recorded Showdown battles (a set directory or trace files), to standard output
--   c-oracle fuzz PROFILE SEED COUNT [FIRST] [--moves a,b] [--abilities a,b] [--items a,b] [--species a,b] [--long]
--                                                random battles under SplitMix64, to standard output; PROFILE is ou, wild, mixed or uniform.
--                                                With --long the players nearly always switch and no battle is cut short: most reach the turn limit
--                                                With --asks N (traces too), every N-th decision point also has the answers of the damage query ("Ask")
--   c-oracle scenarios                           named situations for the damage query ("Scenarios"), with every decision point asked, to standard output
--   c-oracle damage-bench MODE BATTLES PATH      the damage query's speed on the teams of the first 100 traces of PATH; MODE is active, range, batch or off (bench/bench_damage.c)
--   c-oracle freq                                native handlers by their weight in the Gen 9 OU usage data
module Main (main) where

import Control.Exception (Exception, SomeException, evaluate, throw, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Aeson (Value (..), eitherDecodeFileStrict')
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.List (isSuffixOf, sort, sortBy)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Scientific (toRealFloat)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hPutStrLn, hSetBinaryMode, stderr, stdout)
import System.Random.SplitMix (SMGen, mkSMGen, nextWord64, unseedSMGen)

import Engine.Chance (MonadChance (..))
import Engine.Choice
import Engine.DamageQuery (BatchResult (..), BatchStatus (..), DamageResult (..), damageBatch, damageQuery)
import Engine.Dex
import Engine.Event (Body (..), HandlerSpec (..))
import Engine.Format (gen9ou)
import Engine.Log (MonadLog (..))
import Engine.State (Battle, Player (..), activeMon)
import qualified Engine.State as S
import Engine.Team
import Engine.Turn (newBattle, step)
import Trace (Step (..), TDraw (..), Trace (..), fromV1)
import Trace.V2 (decodeV2)

import Ask (asks, teamInts)
import BenchDamage (benchDamage)
import Canon
import Export
import Scenarios

-- ---------------------------------------------------------------------------
-- A chance monad that keeps every draw it makes

data D = D !Int !Int !Int

-- | Where the draws come from: a generator, or a recording.
data Source = Gen !SMGen | Tape [D]

data TS = TS !Source [D]

newtype Rec a = Rec (TS -> (a, TS))

runRec :: TS -> Rec a -> (a, TS)
runRec s (Rec f) = f s

instance Functor Rec where
  fmap f (Rec g) = Rec (\s -> case g s of (a, s') -> (f a, s'))

instance Applicative Rec where
  pure a = Rec (\s -> (a, s))
  Rec mf <*> Rec mx = Rec (\s -> case mf s of (f, s') -> case mx s' of (x, s'') -> (f x, s''))

instance Monad Rec where
  Rec m >>= k = Rec (\s -> case m s of (a, s') -> runRec s' (k a))

newtype TapeError = TapeError String deriving (Show)

instance Exception TapeError

instance MonadChance Rec where
  roll lo hi = Rec (\(TS src acc) -> case src of
    -- the same arithmetic as 'Engine.Chance.Sample'
    Gen g ->
      let (w, g') = nextWord64 g
          r = lo + fromIntegral (((w `shiftR` 32) * fromIntegral (hi - lo)) `shiftR` 32)
       in r `seq` (r, TS (Gen g') (D lo hi r : acc))
    Tape (D l h r : rest)
      | l == lo && h == hi -> (r, TS (Tape rest) (D lo hi r : acc))
      | otherwise -> throw (TapeError ("the recording drew " ++ show (l, h) ++ ", the engine asked " ++ show (lo, hi)))
    Tape [] -> throw (TapeError ("the recording has no more draws, the engine asked " ++ show (lo, hi))))

instance MonadLog Rec where
  emit _ = pure ()

-- ---------------------------------------------------------------------------
-- The stream

varint :: Int -> BB.Builder
varint n = go (fromIntegral ((n `shiftL` 1) `xor` (n `shiftR` 63)) :: Word64)
  where
    go w | w < 128 = BB.word8 (fromIntegral w)
         | otherwise = BB.word8 (fromIntegral (w .&. 127) .|. 128) <> go (w `shiftR` 7)

ints :: [Int] -> BB.Builder
ints xs = varint (length xs) <> foldMap varint xs

text :: String -> BB.Builder
text s = let bs = TE.encodeUtf8 (T.pack s) in varint (B.length bs) <> BB.byteString bs

draws :: [D] -> BB.Builder
draws ds = varint (length ds) <> foldMap (\(D l h r) -> varint l <> varint h <> varint r) ds

teamB :: Team -> BB.Builder
teamB = foldMap varint . teamInts

-- | What a step that ended a turn added to 'attackedBy' of each side's active Pokemon, for ps_replay to hold the C engine's kept and forgotten entries against: whether
-- that Pokemon stayed in over the step (then the entries that it had and whose source is still active come first in its list, and are not written) and the
-- entries after those. A step that ended no turn: one 0.
attackedB :: Maybe Battle -> Battle -> BB.Builder
attackedB (Just a) b | S.bTurn b > S.bTurn a = BB.word8 1 <> foldMap side [P1, P2]
  where
    side p
      | not (S.sHasActive (S.sideOf p b)) = BB.word8 0 <> varint 0
      | otherwise = BB.word8 (fromIntegral (fromEnum stayed)) <> varint (length new) <> foldMap (foldMap varint . entry) new
      where
        o = S.activeOrig (S.sideOf p b)
        m = S.sMons (S.sideOf p b) SV.! o
        m0 = S.sMons (S.sideOf p a) SV.! o
        stayed = o == S.activeOrig (S.sideOf p a) && S.monActive m0 && not (S.monFainted m) && S.monActiveTurns m == S.monActiveTurns m0 + 1
        list_ = SV.toList (S.mtAttackedBy (S.monTurn m))
        survivors = [x | x <- SV.toList (S.mtAttackedBy (S.monTurn m0)), S.monActive (S.monOf b (S.atSource x))]
        new
          | not stayed = list_
          | map entry survivors == map entry (take (length survivors) list_) = drop (length survivors) list_
          | otherwise = error "the entries of 'attackedBy' that should have stayed are not the first of the list"
    entry x = [actorCode (S.atSource x), S.atDamage x, fromEnum (S.atNumeric x), S.atMove x, fromEnum (S.atPhysical x)]
attackedB _ _ = BB.word8 0

-- | The sections that differ from the previous decision point's: an empty marker for one that does not.
stateB :: [[Int]] -> [[Int]] -> BB.Builder
stateB prev cur = mconcat [if p == c then BB.word8 0 else BB.word8 1 <> ints c | (p, c) <- zip (prev ++ repeat [-1]) cur]

requestB :: Battle -> BB.Builder
requestB b = foldMap varint (case request b of
  Finished (Winner P1) -> [1, 0, 0]
  Finished (Winner P2) -> [2, 0, 0]
  Finished Tie -> [3, 0, 0]
  Awaiting TeamPreview x y -> [4, fromEnum x, fromEnum y]
  Awaiting MoveRequest x y -> [5, fromEnum x, fromEnum y]
  Awaiting SwitchRequest x y -> [6, fromEnum x, fromEnum y])

-- | How the choices of a battle are made: given the decision index and the battle, the choices, or the end of the recording.
type Chooser s = s -> Int -> Battle -> Rec (Maybe ((Maybe Choice, Maybe Choice), s))

-- | Which decision points get a record of damage queries: every n-th, from one that depends on the battle's name on.
type Asks = Maybe Int

-- | One battle's record. The draws of a step are those the chooser made (kept apart, before them) and those of the engine. At its end, how much of a recording is left:
-- the draws of the tape, and the choices that @left@ counts. A whole recording leaves none.
playB :: Dex -> Asks -> String -> Maybe Word64 -> TS -> (Team, Team) -> Chooser s -> (s -> Int) -> s -> (BB.Builder, Int, Int)
playB dx every name seed ts0 (t1, t2) choose left s0 =
  let (b0, TS src1 ds0) = runRec ts0 (newBattle dx gen9ou t1 t2)
      header = BB.word8 1 <> text name <> (case seed of { Nothing -> BB.word8 0; Just s -> let (a, c) = unseedSMGen (mkSMGen s) in BB.word8 1 <> BB.word64LE s <> BB.word64LE a <> BB.word64LE c })
        <> teamB t1 <> teamB t2 <> draws (reverse ds0)
      named = foldl (\h c -> (h `xor` fromIntegral (fromEnum c)) * 1099511628211) 14695981039346656037 name :: Word64
      asksB i b = case every of
        Just n | (i + fromIntegral (named `shiftR` 40)) `mod` n == 0 -> BB.word8 4 <> ints (asks dx (mkSMGen (named + fromIntegral i)) (t1, t2) b)
        _ -> mempty
      go was b src prev i s acc0 nd =
        let cur = sections dx b
            here = stateB prev cur <> requestB b <> attackedB was b
            acc = acc0 <> asksB i b
            legal = ints (map (choiceCode . Just) (legalChoices b P1)) <> ints (map (choiceCode . Just) (legalChoices b P2))
              <> BB.word8 (sum ([n | (p, n) <- [(P1, 1), (P2, 2)], probes b p] ++ [n | (p, n) <- [(P1, 4), (P2, 8)], mustStruggle b p]))
            end = (acc <> BB.word8 3 <> here <> legal <> varint (unread src) <> varint (left s), i, nd)
         in case request b of
              Finished _ -> end
              _ -> case runRec (TS src []) (choose s i b) of
                (Nothing, _) -> end
                (Just ((c1, c2), s'), TS src' picks) ->
                  case runRec (TS src' []) (step dx b (c1, c2)) of
                    (Left e, _) -> throw (TapeError ("the engine refused the choices at decision " ++ show i ++ ": " ++ show e))
                    (Right b', TS src'' ds) ->
                      let rec' = BB.word8 2 <> here <> legal
                            <> varint (choiceCode c1) <> varint (choiceCode c2) <> varint (length picks) <> draws (reverse ds)
                       in go (Just b) b' src'' cur (i + 1) s' (acc <> rec') (nd + length ds)
      unread src = case src of { Tape ds -> length ds; Gen _ -> 0 }
   in go Nothing b0 src1 [] (0 :: Int) s0 header (length ds0)

-- | Write one battle, or say why the reference could not play it.
emitBattle :: String -> (BB.Builder, Int, Int) -> IO (Int, Int, Int)
emitBattle name r = do
  x <- try (let (b, n, d) = r; bytes = BB.toLazyByteString b in evaluate (BL.length bytes) >> pure (bytes, n, d))
  case x of
    Left e -> hPutStrLn stderr ("c-oracle: " ++ name ++ ": " ++ show (e :: SomeException)) >> pure (0, 0, 0)
    Right (bytes, n, d) -> BL.putStr bytes >> pure (1, n, d)

-- ---------------------------------------------------------------------------
-- Recorded battles

loadTrace :: FilePath -> IO Trace
loadTrace f
  | ".trace" `isSuffixOf` f = BL.readFile f >>= either (die . ((f ++ ": ") ++)) pure . decodeV2
  | otherwise = eitherDecodeFileStrict' f >>= either (die . ((f ++ ": ") ++)) pure . (>>= fromV1)

parseChoice :: Maybe T.Text -> Maybe Choice
parseChoice mt = mt >>= \t -> case words (T.unpack t) of
  ["testfight"] -> Just TestFight
  ["team", ds] | all isDigit ds -> Just (Team (map (\c -> fromEnum c - fromEnum '0') ds))
  ["move", n] -> Just (Move (read n))
  ["move", n, "terastallize"] -> Just (MoveTera (read n))
  ["switch", n] -> Just (Switch (read n))
  _ -> throw (TapeError ("unknown choice " ++ T.unpack t))

traceB :: Dex -> Asks -> FilePath -> Trace -> (BB.Builder, Int, Int)
traceB dx every name tr = case trTeams tr of
  Array xs | [a, b] <- V.toList xs, Right t1 <- parseTeam dx a, Right t2 <- parseTeam dx b ->
    playB dx every name Nothing (TS (Tape [D l h r | TDraw l h r <- concatMap stDraws (trSteps tr) ++ trFinalDraws tr]) []) (t1, t2) follow length (trSteps tr)
  _ -> throw (TapeError "teams the engine does not accept")
  where
    follow [] _ _ = pure Nothing
    follow (s : rest) _ _ = pure (Just ((parseChoice (fst (stChosen s)), parseChoice (snd (stChosen s))), rest))

-- ---------------------------------------------------------------------------
-- Scenarios

-- | A scenario's two battles, checked to show its mechanic in the reference's answers.
scenarioB :: Dex -> Int -> Scenario -> Either String [(String, (BB.Builder, Int, Int))]
scenarioB dx i sc = do
  (a, with) <- side "with" (scWith sc)
  (b, without) <- side "without" (scWithout sc)
  maybe (Right [with, without]) (Left . ((scName sc ++ ": ") ++)) (holds (scRelation sc, a, b))
  where
    side what pl = do
      let seed = fromIntegral i
          gen = mkSMGen seed
          name = "scenario " ++ scName sc ++ ", " ++ what
          (slot, tera) = plAsk pl
          choices = [(choiceIn c1, choiceIn c2) | (c1, c2) <- plChoices pl]
          choiceIn c = if T.null c then Nothing else parseChoice (Just c)
          follow [] _ _ = pure Nothing
          follow (c : rest) _ _ = pure (Just (c, rest))
          end ts (t1, t2) = let (b0, ts0) = runRec ts (newBattle dx gen9ou t1 t2) in go b0 ts0 choices
          go b _ [] = Right b
          go b ts (c : cs) = case runRec ts (step dx b c) of
            (Left e, _) -> Left (name ++ ": " ++ show e)
            (Right b', ts') -> go b' ts' cs
          -- a cell's answer in the form of a query's: its two ends, where the state is a stand-in's
          cell b c = case SV.toList (damageBatch dx b Nothing Nothing (SV.singleton c)) of
            [BatchResult BatchStandIn hi lo] -> DamageRolls (replicate 15 hi ++ [lo]) Nothing (0, 1)
            rows -> DamageUnsupported (T.pack (show rows))
      t1 <- parseTeam dx (fst (plTeams pl))
      t2 <- parseTeam dx (snd (plTeams pl))
      b <- end (TS (Gen gen) []) (t1, t2)
      pure (maybe (damageQuery dx b P1 slot tera) (cell b) (plCell pl), (name, playB dx (Just 1) name (Just seed) (TS (Gen gen) []) (t1, t2) follow length choices))

-- ---------------------------------------------------------------------------
-- Random battles

type Weighted a = [(a, Double)]

data Pools = Pools
  { plUsage :: [(Int, Double, (Weighted Int, Weighted Int, Weighted Int, Weighted Int))] -- species, usage, abilities, items, moves, Tera types
  , plSpecies, plMoves, plAbilities, plItems :: U.Vector Int
  , plFocus :: ([Int], [Int], [Int], [Int]) -- moves, abilities, items, species that a run is about
  }

pool :: Dex -> Value -> ([T.Text], [T.Text], [T.Text], [T.Text]) -> Pools
pool dx usage (fm, fa, fi, fs) = Pools
  { plUsage = [ (sp, num (KM.lookup "usage" o), (weights (dxAbilityIx dx) okAbility "abilities" o, weights (dxItemIx dx) okItem "items" o, weights (dxMoveIx dx) okMove "moves" o, weights typeIx (const True) "teraTypes" o))
              | Object top <- [usage], Just (Object ss) <- [KM.lookup "species" top], (k, Object o) <- KM.toAscList ss, Just sp <- [M.lookup (K.toText k) (dxSpeciesIx dx)], spSupported (speciesData dx sp) ]
  , plSpecies = U.fromList (mapMaybe (`M.lookup` dxSpeciesIx dx) (sort (supportedSpecies dx)))
  , plMoves = U.fromList (mapMaybe (`M.lookup` dxMoveIx dx) (sort (supportedMoves dx)))
  , plAbilities = U.fromList (mapMaybe (`M.lookup` dxAbilityIx dx) (sort (supportedAbilities dx)))
  , plItems = U.fromList (mapMaybe (`M.lookup` dxItemIx dx) (sort (supportedItems dx)))
  , plFocus = (named "move" (dxMoveIx dx) fm, named "ability" (dxAbilityIx dx) fa, named "item" (dxItemIx dx) fi, named "species" (dxSpeciesIx dx) fs)
  }
  where
    typeIx = M.fromList [(T.toLower t, i) | (i, t) <- zip [0 ..] (V.toList (dxTypeNames dx))]
    okAbility i = cnSupported (dxAbilities dx V.! i)
    okItem i = cnSupported (dxItems dx V.! i)
    okMove i = mvSupported (moveData dx i)
    num v = case v of { Just (Number n) -> toRealFloat n; _ -> 0 }
    weights ix ok k o = case KM.lookup k o of
      Just (Object es) -> [(i, num (Just v)) | (n, v) <- KM.toAscList es, Just i <- [M.lookup (K.toText n) ix], ok i]
      _ -> []
    named what ix ns = [M.findWithDefault (error ("unknown " ++ what ++ " " ++ T.unpack n)) n ix | n <- ns]

-- The team and the policy have a generator of their own, so that the battle's draws are the engine's alone.

upTo :: Int -> SMGen -> (Int, SMGen)
upTo n g = let (w, g') = nextWord64 g in (fromIntegral (((w `shiftR` 32) * fromIntegral n) `shiftR` 32), g')

chance :: Int -> SMGen -> (Bool, SMGen)
chance percent g = let (x, g') = upTo 100 g in (x < percent, g')

weighted :: Weighted a -> a -> SMGen -> (a, SMGen)
weighted xs dflt g =
  let total = sum (map snd xs)
      (r, g') = upTo 1000000 g
      go _ [] = dflt
      go _ [(a, _)] = a
      go t ((a, w) : rest) | t < w = a
                           | otherwise = go (t - w) rest
   in (if total <= 0 then dflt else go (fromIntegral r / 1000000 * total) xs, g')

oneOf :: U.Vector Int -> SMGen -> (Int, SMGen)
oneOf v g = let (i, g') = upTo (U.length v) g in (v U.! i, g')

distinct :: Int -> (SMGen -> (Int, SMGen)) -> SMGen -> ([Int], SMGen)
distinct n f = go n (200 :: Int) []
  where
    go 0 _ acc g = (reverse acc, g)
    go _ 0 acc g = (reverse acc, g)
    go k tries acc g = let (x, g') = f g in if x `elem` acc then go k (tries - 1) acc g' else go (k - 1) (tries - 1) (x : acc) g'

data Profile = Ou | Wild | Mixed | Uniform deriving (Eq)

randomTeam :: Dex -> Pools -> Profile -> SMGen -> (Value, SMGen)
randomTeam dx pl prof g0 =
  let (size, g1) = let (short, g) = chance 15 g0 in if short then let (k, g') = upTo 6 g in (k + 1, g') else (6, g)
      go 0 _ acc g = (Array (V.fromList (reverse acc)), g)
      go n used acc g = let (sp, v, g') = member used g in go (n - 1 :: Int) (sp : used) (v : acc) g'
   in go size [] [] g1
  where
    (focusMoves, focusAbilities, focusItems, focusSpecies) = plFocus pl
    focused = not (null focusMoves && null focusAbilities && null focusItems && null focusSpecies)
    member used g0' =
      let (wildOne, g1) = case prof of { Ou -> (False, g0'); Wild -> (True, g0'); _ -> chance 50 g0' }
          (sp0, g2) = if wildOne then oneOf (plSpecies pl) g1 else weighted [(s, w) | (s, w, _) <- plUsage pl, s `notElem` used] 0 g1
          -- what a run is about: in every team, as its first Pokemon has it, and by chance in the others
          often percent = if null used then 100 else percent
          (sp, g3) = swapIn (often 60) focusSpecies sp0 g2
          known = [x | (s, _, x) <- plUsage pl, s == sp]
          (as, is, ms, ts) = case known of { (x : _) | not wildOne -> x; _ -> ([], [], [], []) }
          own = [i | (_, a) <- spAbilitySlots (speciesData dx sp), Just i <- [M.lookup (toId a) (dxAbilityIx dx)], cnSupported (dxAbilities dx V.! i)]
          (useOwn, g4) = chance 40 g3
          (ab0, g5) | not (null as) = weighted as 0 g4
                    | useOwn && not (null own) = oneOf (U.fromList own) g4
                    | otherwise = oneOf (plAbilities pl) g4
          (ab, g6) = swapIn (often 50) focusAbilities ab0 g5
          (it0, g7) = if null is then oneOf (if U.null (plItems pl) then U.singleton (-1) else plItems pl) g6 else weighted is (-1) g6
          (it, g8) = swapIn (often 50) focusItems it0 g7
          (ms0, g9) = if null ms then distinct 4 (oneOf (plMoves pl)) g8 else distinct 4 (weighted ms 0) g8
          (ms1, g10) = focusOn ms0 g9
          (tera, g11) = if null ts then upTo (V.length (dxTypeNames dx)) g10 else weighted ts 0 g10
          (nature, g12) = upTo (V.length (dxNatures dx)) g11
          (evs, g13) = spread g12
          (oddLevel, g14) = chance (if wildOne then 20 else 0) g13
          (level, g15) = if oddLevel then (\(x, g) -> (x + 1, g)) (upTo 100 g14) else (100, g14)
          (weakIvs, g16) = chance 10 g15
          natureName = fromMaybe "hardy" (listToMaybe [n | (n, i) <- M.toList (dxNatureIx dx), i == nature])
          v = Object (KM.fromList
            [ ("species", String (spId (speciesData dx sp))), ("ability", String (cnId (dxAbilities dx V.! ab))), ("item", String (if it < 0 then "" else cnId (dxItems dx V.! it)))
            , ("moves", Array (V.fromList [String (mvId (moveData dx m)) | m <- ms1])), ("nature", String natureName), ("level", Number (fromIntegral level))
            , ("teraType", String (dxTypeNames dx V.! tera)), ("evs", stats evs), ("ivs", stats (if weakIvs then [0, 0, 0, 0, 0, 0] else [31, 31, 31, 31, 31, 31])) ])
       in (sp, v, g16)
    stats vs = Object (KM.fromList (zip ["hp", "atk", "def", "spa", "spd", "spe"] (map (Number . fromIntegral) (vs :: [Int]))))
    spread g = let (a, g') = upTo 6 g
                   (c, g'') = upTo 5 g'
                   d = if c >= a then c + 1 else c
                in ([if i == a || i == d then 252 else if i == (d + 1) `mod` 6 && (d + 1) `mod` 6 /= a then 4 else 0 | i <- [0 .. 5]], g'')
    swapIn percent xs x g
      | null xs = (x, g)
      | otherwise = let (yes, g') = chance percent g in if yes then oneOf (U.fromList xs) g' else (x, g')
    -- a run about some moves gives each Pokemon one or two of them
    focusOn ms g
      | not focused || null focusMoves = (ms, g)
      | otherwise = let (k, g') = upTo 2 g
                        (fs, g'') = distinct (min (k + 1) (length focusMoves)) (oneOf (U.fromList focusMoves)) g'
                     in (take 4 (fs ++ [m | m <- ms, m `notElem` fs]), g'')

-- | Uniform over the legal choices with the battle's own generator, as bench/Main.hs plays, or weighted by kind with the policy's.
policy :: Bool -> Profile -> Chooser SMGen
policy long Uniform g i b
  | i >= decisionLimit long = pure Nothing
  | otherwise = do
      let (a1, a2) = asked b
      c1 <- pickU P1 a1
      c2 <- pickU P2 a2
      pure (Just ((c1, c2), g))
  where
    pickU _ False = pure Nothing
    pickU p True = let cs = legalChoices b p in (\k -> Just (cs !! k)) <$> roll 0 (length cs)
policy long _ g0 i b
  | i >= decisionLimit long = pure Nothing
  | otherwise =
      let (a1, a2) = asked b
          (c1, g1) = pickW P1 a1 g0
          (c2, g2) = pickW P2 a2 g1
       in pure (Just ((c1, c2), g2))
  where
    pickW _ False g = (Nothing, g)
    pickW p True g =
      let cs = legalChoices b p
          moves = [c | c@(Move _) <- cs]
          teras = [c | c@(MoveTera _) <- cs]
          switches = [c | c@(Switch _) <- cs]
          (r, g') = upTo 100 g
          choose xs h = let (k, h') = upTo (length xs) h in (Just (xs !! k), h')
       in if null moves then choose cs g'
          -- accepted in place of the one move there is (Engine.Turn, 'validate'), though 'legalChoices' does not list it
          else if even r && probes b p then (Just TestFight, snd (choose moves g'))
          else if r < (if long then 99 else 12) && not (null switches) then choose switches g'
          else if r < 20 && not (null teras) then choose teras g'
          else choose moves g'

-- | Whether a player may choose 'TestFight', which 'legalChoices' does not list (Engine.Turn, 'validate').
probes :: Battle -> Player -> Bool
probes b p = case request b of
  Awaiting MoveRequest _ _ -> hardLocked (activeMon p b) || mustStruggle b p
  _ -> False

decisionLimit :: Bool -> Int
decisionLimit long = if long then 20000 else 400

asked :: Battle -> (Bool, Bool)
asked b = case request b of { Awaiting _ x y -> (x, y); Finished _ -> (False, False) }

-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args0 <- getArgs
  let (args, asking) = askArg args0
  dir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  case args of
    "dex" : bin : hdr : rest -> loadDex (case rest of { (d : _) -> d; [] -> dir }) >>= \dx -> exportDex dx bin hdr
    "traces" : rest -> do
      let (every, limit, paths) = traceArgs rest (1, maxBound, [])
      dx <- loadDex dir
      files <- fmap concat (forM paths (\p -> do
        isDir <- doesDirectoryExist p
        if isDir then (\ns -> [p </> n | n <- sort ns, isTrace n]) <$> listDirectory p else pure [p]))
      hSetBinaryMode stdout True
      putHeader dx
      let chosen = take limit [f | (i, f) <- zip [0 :: Int ..] files, i `mod` every == 0]
      r <- foldM (\acc f -> do { tr <- loadTrace f; x <- emitBattle f (traceB dx asking f tr); pure (plus acc x) }) (0, 0, 0) chosen
      report (length chosen) r
    "fuzz" : prof : seed : count : rest0 -> do
      let long = "--long" `elem` rest0
          rest = filter (/= "--long") rest0
      profile <- case prof of { "ou" -> pure Ou; "wild" -> pure Wild; "mixed" -> pure Mixed; "uniform" -> pure Uniform; _ -> die ("unknown profile " ++ prof) }
      let (first, focus) = case rest of { n : opts | all isDigit n -> fuzzArgs opts (read n, ([], [], [], [])); opts -> fuzzArgs opts (0, ([], [], [], [])) }
      dx <- loadDex dir
      usage <- eitherDecodeFileStrict' "data/usage/gen9ou.json" >>= either die pure
      let pl = pool dx usage focus
          (fMoves, fAbilities, fItems, fSpecies) = plFocus pl   -- (every name is looked up before a battle is made: one that no team happens to ask for would pass unseen)
      forM_ [("move", fMoves, plMoves), ("ability", fAbilities, plAbilities), ("item", fItems, plItems), ("species", fSpecies, plSpecies)] $ \(what, named, known) ->
        unless (all (`U.elem` known pl) named) (die ("a focus " ++ what ++ " is not one that teams are made of"))
      hSetBinaryMode stdout True
      putHeader dx
      r <- foldM (\acc i -> do
        let s = fromIntegral (read seed * 1000003 + i :: Int) :: Word64
            gen = mkSMGen s
            (v1, p1) = randomTeam dx pl profile (mkSMGen (s `xor` 0x5bd1e9955bd1e995))
            (v2, p2) = randomTeam dx pl profile p1
            name = "fuzz " ++ prof ++ " " ++ seed ++ " 1 " ++ show i ++ concat [' ' : a | a <- focusArgs rest ++ ["--long" | long]]
        case (parseTeam dx v1, parseTeam dx v2) of
          (Right t1, Right t2) -> plus acc <$> emitBattle name (playB dx asking name (Just s) (TS (Gen gen) []) (t1, t2) (policy long profile) (const 0) p2)
          (Left e, _) -> hPutStrLn stderr (name ++ ": " ++ e) >> pure acc
          (_, Left e) -> hPutStrLn stderr (name ++ ": " ++ e) >> pure acc) (0, 0, 0) [first .. first + read count - 1 :: Int]
      report (read count) r
    ["scenarios"] -> do
      dx <- loadDex dir
      hSetBinaryMode stdout True
      putHeader dx
      let made = zipWith (scenarioB dx) [1 ..] scenarios
          wrong = [e | Left e <- made]
      forM_ wrong (hPutStrLn stderr . ("c-oracle: " ++))
      when (not (null wrong)) (die ("c-oracle: " ++ show (length wrong) ++ " scenarios do not show their mechanic"))
      r <- foldM (\acc (name, b) -> plus acc <$> emitBattle name b) (0, 0, 0) (concat [bs | Right bs <- made])
      hPutStrLn stderr ("c-oracle: " ++ show (length made) ++ " scenarios, each with and without its mechanic")
      report (2 * length scenarios) r
    ["damage-bench", mode, battles, path] -> do
      dx <- loadDex dir
      found <- listDirectory path
      trs <- mapM (loadTrace . (path </>)) (take 100 (sort (filter isTrace found)))
      benchDamage dx [(t1, t2) | tr <- trs, Array xs <- [trTeams tr], [a, b] <- [V.toList xs], Right t1 <- [parseTeam dx a], Right t2 <- [parseTeam dx b]] mode (read battles)
    ["freq"] -> do
      dx <- loadDex dir
      usage <- eitherDecodeFileStrict' "data/usage/gen9ou.json" >>= either die pure
      let pl = pool dx usage ([], [], [], [])
          of' cn w = [(mangle n, (w, [cnId cn])) | (_, _, h) <- cnHandlers cn, Just (BNative n) <- [hsBody h]]
          rows = concat [ concat [of' (dxAbilities dx V.! a) (u * w) | (a, w) <- as] ++ concat [of' (dxItems dx V.! i) (u * w) | (i, w) <- is] ++ concat [of' (mvEffect (moveData dx m)) (u * w) | (m, w) <- ms]
                        | (_, u, (as, is, ms, _)) <- plUsage pl ]
          table = M.fromListWith (\(a, x) (b, y) -> (a + b, take 4 (x ++ [z | z <- y, z `notElem` x]))) rows
          silent = [n | n <- M.keys (natives dx), M.notMember n table]
      forM_ (sortBy (comparing (Down . fst . snd)) (M.toList table)) $ \(n, (w, who)) -> putStrLn (show (fromIntegral (round (w * 100000) :: Int) / 1000 :: Double) ++ "\t" ++ n ++ "\t" ++ T.unpack (T.intercalate "," who))
      forM_ silent (\n -> putStrLn ("0\t" ++ n ++ "\t"))
    _ -> die "usage: c-oracle dex OUT.bin OUT.h | traces [--every N] [--limit N] PATH.. | fuzz PROFILE SEED COUNT [FIRST] [--moves a,b] .. | scenarios | damage-bench MODE BATTLES PATH | freq"
  where
    askArg xs = case break (== "--asks") xs of
      (before, _ : n : rest) -> (before ++ rest, Just (read n))
      _ -> (xs, Nothing)
    putHeader dx = BL.putStr (BB.toLazyByteString (BB.byteString "PSCO" <> BB.word32LE 6 <> BB.word64LE (dexHash dx) <> BB.word32LE (fromIntegral sectionCount)))
    plus (a, b, c) (x, y, z) = let { a' = a + x; b' = b + y; c' = c + z } in a' `seq` b' `seq` c' `seq` (a', b', c')
    -- every battle asked for, or a failure: one that the reference could not play has said why above
    report want (n, s, d) = do
      hPutStrLn stderr ("c-oracle: " ++ show (n :: Int) ++ " battles, " ++ show (s :: Int) ++ " decision points, " ++ show (d :: Int) ++ " draws")
      when (n == 0) (die "c-oracle: no battle was written")
      when (n /= want) (die ("c-oracle: " ++ show n ++ " battles written of " ++ show (want :: Int)))
      -- (the end of a whole stream: one that stopped before, whatever the reason, has none)
      BL.putStr (BB.toLazyByteString (BB.word8 5 <> varint n))
    isTrace n = ".trace" `isSuffixOf` n || (".json" `isSuffixOf` n && not (any (`isSuffixOf` n) ["-moves.json", "-species.json", "-abilities.json", "-items.json", "teams.json"]))
    traceArgs xs (e, l, ps) = case xs of
      "--every" : n : rest -> traceArgs rest (read n, l, ps)
      "--limit" : n : rest -> traceArgs rest (e, read n, ps)
      p : rest -> traceArgs rest (e, l, ps ++ [p])
      [] -> (e, l, ps)
    fuzzArgs xs (f, (m, a, i, s)) = case xs of
      "--moves" : v : rest | null m -> fuzzArgs rest (f, (names v, a, i, s))
      "--abilities" : v : rest | null a -> fuzzArgs rest (f, (m, names v, i, s))
      "--items" : v : rest | null i -> fuzzArgs rest (f, (m, a, names v, s))
      "--species" : v : rest | null s -> fuzzArgs rest (f, (m, a, i, names v))
      o : _ -> error ("an unknown argument, one given twice, or one without a name: " ++ o)
      [] -> (f, (m, a, i, s))
    focusArgs xs = case xs of { (n : rest) | all isDigit n -> rest; _ -> xs }
    names v = case filter (not . T.null) (T.splitOn "," (T.pack v)) of { [] -> error "a list without a name"; ns -> ns }
