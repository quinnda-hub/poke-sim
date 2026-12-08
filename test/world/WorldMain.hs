{-# LANGUAGE OverloadedStrings #-}
-- | A battle built from a description (@Engine.World@) against Showdown's recorded state.
--
-- For every decision point of a recorded battle that is a move request or a switch request (the replacement of a fainted active Pokemon, or one in the middle of a turn: a pivot's, an
-- Eject Button's, Eject Pack's, Emergency Exit's or Wimp Out's, Revival Blessing's), the snapshot Showdown recorded there is turned into a description of the battle as a client of one
-- side would give it (the trace's teams and what the snapshot shows of each Pokemon), the battle is built from it, and 'diffState' (the parity test's comparison, "Compare", unchanged)
-- compares the built battle with the snapshot. The fields a description does not carry are named in 'excludedFields', with the reason.
--
-- A snapshot does not say what is queued in a turn or why a Pokemon is asked to switch (Showdown's @switchFlag@ and its queue are not recorded). A switch request's description takes those
-- from the engine's battle at the point, replayed from the trace's recorded draws and choices (the replay is checked against the snapshot first): the flag of each side's active Pokemon
-- (and the move that set it), the side whose move of the turn is still queued, and whether the residual is. The choices the built battle offers at a switch request are then
-- compared with the ones Showdown recorded as offered. (The damage batch of a built battle is not compared with the engine's here: a description made from a snapshot lacks what
-- a client reads from its log, such as a Pokemon's turns in play and the hits it has taken, and the damage of the bench depends on them. The hedgehog properties of
-- @test/props/World.hs@ compare it, from descriptions that carry those.)
--
-- Environment: @POKESIM_TRACES@ (default @local/traces@), @POKESIM_DEX@ (default @data/gen9@), @POKESIM_TIER@ (@fast@: every 10th trace of each set; @long@, the default: all),
-- @POKESIM_JOBS@ (threads).
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities, setNumCapabilities)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (filterM, forM, forM_, replicateM, replicateM_, unless, when)
import Data.Aeson (Value (..), eitherDecodeFileStrict', encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.List (isInfixOf, isSuffixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import GHC.Conc (getNumProcessors)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (dropExtension, takeDirectory, takeFileName, (</>))
import System.IO (hFlush, hPutStrLn, stderr)

import qualified Data.Vector.Strict as SV

import Engine
import Engine.Chance (Draw (..), runReplay, replayStateOf)
import Engine.Dex
import Engine.State (Action (..), ActionKind (..), SwitchFlag (..), activeActor, activeMon, bQueue, monFainted, monHp, monSwitchFlag)
import Engine.Team (SetSpec (..), teamSets)

import Compare
import Trace
import Trace.V2

-- | The diffs 'diffState' reports that the description does not carry, by name, with the reason. A field named here is compared nowhere in this test.
excludedFields :: [(String, String, Snap -> Diff -> Bool)]
excludedFields =
  [ ( "speed"
    , "pokemon.speed is the value Showdown cached at its last updateSpeed, which can predate a change of the Pokemon's state in the same turn, and for a Pokemon on the bench is stale; the description derives it fresh from the Speed stat, the boosts, the status and the field"
    , \_ (path, _, _) -> ".speed" `isSuffixOf` path )
  , ( "statusState of a Pokemon with no status that keeps one"
    , "a Pokemon cured of Toxic or Sleep, or fainted from either, keeps its status state's stage or time as a plain assignment leaves it; nothing shows it to a client"
    , \st (path, _, _) -> ".statusState." `isInfixOf` path && maybe False (\m -> mStatus m `notElem` ["tox", "slp"]) (monAt st path) )
  ]

-- | The snapshot of the Pokemon a diff's path names (@sides[i].pokemon[j]...@: the slot j of side i).
monAt :: Snap -> String -> Maybe MonSnap
monAt st path = case path of
  's' : 'i' : 'd' : 'e' : 's' : '[' : i : ']' : '.' : 'p' : 'o' : 'k' : 'e' : 'm' : 'o' : 'n' : '[' : rest
    | (js, ']' : _) <- span isDigit rest, not (null js), i `elem` ['0', '1'] ->
        let sd = if i == '0' then snP1 st else snP2 st
            j = read js :: Int
        in if j < length (ssMons sd) then Just (ssMons sd !! j) else Nothing
  _ -> Nothing

-- | A diff that an exclusion names.
excluded :: Snap -> Diff -> Bool
excluded st d = any (\(_, _, f) -> f st d) excludedFields

data Counts = Counts
  { cPoints :: !Int
  , cSwitch :: !Int
  , cSkipped :: !Int
  , cRefused :: !Int
  , cStats :: !Int
  , cFormes :: !Int
  , cCopied :: !Int
  , cMid :: !(M.Map String Int)
  -- ^ the mid-turn switch requests, by what they hold (built and compared, with a damage comparison) and by why one was not described
  }

instance Semigroup Counts where
  Counts a b c d e f g h <> Counts a' b' c' d' e' f' g' h' = Counts (a + a') (b + b') (c + c') (d + d') (e + e') (f + f') (g + g') (M.unionWith (+) h h')

instance Monoid Counts where
  mempty = Counts 0 0 0 0 0 0 0 M.empty

count :: String -> Counts
count k = mempty {cMid = M.singleton k 1}

main :: IO ()
main = do
  root <- fromMaybe "local/traces" <$> lookupEnv "POKESIM_TRACES"
  dexDir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  exists <- doesDirectoryExist root
  entries <- if exists then sort <$> listDirectory root else pure []
  sets <- filterM (doesDirectoryExist . (root </>)) entries
  when (null sets) $ hPutStrLn stderr ("world: no trace sets found in " ++ show root) >> exitFailure
  tier <- lookupEnv "POKESIM_TIER" >>= \t -> case t of
    Nothing -> pure "long"
    Just "long" -> pure "long"
    Just "fast" -> pure "fast"
    Just o -> hPutStrLn stderr ("world: POKESIM_TIER must be fast or long, got " ++ show o) >> exitFailure
  dex <- loadDex dexDir
  work <- fmap concat $ forM sets $ \set -> do
    names <- listDirectory (root </> set)
    let files = [root </> set </> n | (_, n) <- sort [(dropExtension n, n) | n <- names, isTraceName ".json" n || isTraceName ".trace" n]]
        sampled = if tier == "fast" then [f | (i, f) <- zip [0 :: Int ..] files, i `mod` 10 == 0] else files
    pure sampled
  jobs <- worldJobs
  putStrLn ("world: tier " ++ tier ++ ", " ++ show (length work) ++ " traces on " ++ show jobs ++ " thread(s)")
  results <- inOrder jobs (checkFile dex) work $ \f r -> do
    case r of
      Left e -> hPutStrLn stderr ("FAIL " ++ takeFileName (takeDirectory f) ++ "/" ++ takeFileName f ++ "\n    " ++ e) >> hFlush stderr
      Right _ -> pure ()
    pure r
  let ok = [c | Right c <- results]
      bad = length [() | Left _ <- results]
      total = mconcat ok
  putStrLn
    ( "world: " ++ show (length ok) ++ "/" ++ show (length results) ++ " traces passed; " ++ show (cPoints total) ++ " decision points built and compared ("
        ++ show (cSwitch total) ++ " switch requests), " ++ show (cSkipped total) ++ " not described (team preview, an ended battle), "
        ++ show (cRefused total) ++ " refused (a Pokemon that transformed or is under Illusion); "
        ++ show (cStats total) ++ " decision points given the stats of the Pokemon in play (a stat-altering move, or one that calls a move, was chosen before), " ++ show (cFormes total) ++ " Pokemon given a base_species (their species is not their set's) and " ++ show (cCopied total) ++ " move slots given a max_pp (their move is not their set's at that index)" )
  putStrLn ("world: switch requests by kind: " ++ show (M.toList (cMid total)))
  putStrLn ("world: fields not compared: " ++ unwords [show n | (n, _, _) <- excludedFields])
  when (bad > 0) $ putStrLn ("world: " ++ show bad ++ " trace(s) FAILED") >> exitFailure
  where
    isTraceName ext n = ext `isSuffixOf` n && case reverse (take (length n - length ext) n) of
      c : _ -> isDigit c
      [] -> False

worldJobs :: IO Int
worldJobs = do
  procs <- getNumProcessors
  env <- lookupEnv "POKESIM_JOBS"
  n <- case env of
    Nothing -> pure (max 1 (min 8 (procs `div` 2)))
    Just t | not (null t), all isDigit t, read t > (0 :: Int) -> pure (read t)
    Just t -> hPutStrLn stderr ("world: POKESIM_JOBS must be a positive number, got " ++ show t) >> exitFailure
  caps <- getNumCapabilities
  when (caps < n) (setNumCapabilities n)
  pure n

-- | Run @act@ over the items on @n@ threads, handing each result to @done@ in the items' order.
inOrder :: Int -> (a -> IO b) -> [a] -> (a -> b -> IO c) -> IO [c]
inOrder n act xs done
  | n <= 1 = mapM (\x -> act x >>= done x) xs
  | otherwise = do
      slots <- replicateM (length xs) (newEmptyMVar :: IO (MVar (Either SomeException b)))
      queue <- newMVar (zip xs slots)
      let worker = do
            next <- modifyMVar queue (\q -> pure (case q of [] -> ([], Nothing); j : js -> (js, Just j)))
            case next of
              Nothing -> pure ()
              Just (x, slot) -> do
                r <- try (act x)
                putMVar slot r
                worker
      replicateM_ n (forkIO worker)
      mapM (\(x, slot) -> takeMVar slot >>= either throwIO (done x)) (zip xs slots)

loadTrace :: FilePath -> IO (Either String Trace)
loadTrace f
  | ".trace" `isSuffixOf` f = decodeV2 <$> BL.readFile f
  | otherwise = (>>= fromV1) <$> eitherDecodeFileStrict' f

checkFile :: Dex -> FilePath -> IO (Either String Counts)
checkFile dex f = do
  res <- try (do
    r <- loadTrace f
    case r of
      Left e -> pure (Left ("load: " ++ e))
      Right t -> evaluate (forceResult (checkTrace dex t)))
  pure (either (\e -> Left ("Haskell exception: " ++ show (e :: SomeException))) id res)
  where
    forceResult x = case x of
      Right c -> cPoints c `seq` cSwitch c `seq` cSkipped c `seq` cRefused c `seq` cStats c `seq` cFormes c `seq` cCopied c `seq` x
      Left e -> length e `seq` x

-- | The moves whose use alters the stats of the Pokemon in play (Power Split, Guard Split and Speed Swap; Power Trick's swap the build derives from the volatile), and the moves that call
-- a move (Metronome, Sleep Talk, Copycat, Assist, Me First), which can call them: the stats are given from the first decision point after one of these was chosen. This suite has no
-- log, so the choices the trace records stand for what a client saw used.
statMoves :: [T.Text]
statMoves = ["powersplit", "guardsplit", "speedswap", "metronome", "sleeptalk", "copycat", "assist", "mefirst"]

-- | The move a recorded choice of a side's active Pokemon (the first of its Pokemon) uses: the id of the slot it names, in the snapshot taken before it.
chosenMove :: SideSnap -> Maybe T.Text -> [T.Text]
chosenMove sd c = case fmap T.words c of
  Just ("move" : n : _) | T.all isDigit n, not (T.null n), (m : _) <- ssMons sd -> [moId mv | mv <- take 1 (drop (read (T.unpack n) - 1) (mMoves m))]
  _ -> []

-- | Whether a recorded choice terastallizes.
isTera :: Maybe T.Text -> Bool
isTera = maybe False (T.isSuffixOf " terastallize")

-- | What a mid-turn switch request holds that a snapshot does not carry, read from the engine's battle at the point (replayed from the trace's recorded draws and choices): the switch
-- flag of each side's active Pokemon that is alive (the move that set it, for a move's), the side whose move of the turn is queued behind (a Pokemon that is itself flagged or fainted has
-- a queued move that its switch or its faint cancels: not one), whether the residual is queued, and the other kinds of action queued (a description has no key for them).
data Mid = Mid
  { miFlags :: [(Int, Flag)]
  , miMoves :: [Int]
  , miResidual :: Bool
  , miOther :: [String]
  , miStale :: [String]
  , miQueue :: [String]
  }

data Flag = FlagForced | FlagMove T.Text | FlagRevive
  deriving (Eq)

-- | The facts a description carries (the queued actions of a flagged or fainted Pokemon are left out of the built battle).
sameMid :: Mid -> Mid -> Bool
sameMid a b = (miFlags a, miMoves a, miResidual a, miOther a) == (miFlags b, miMoves b, miResidual b, miOther b)

flagName :: Flag -> String
flagName f = case f of FlagForced -> "forced"; FlagMove _ -> "move"; FlagRevive -> "revive"

-- | The mid-turn facts of the engine's battle at a switch request.
midOf :: Dex -> Battle -> Mid
midOf dex b = Mid
  { miFlags = flags
  , miMoves = [i | (i, p) <- sides, not (gone p), i `notElem` map fst flags, SV.any (\ac -> acKind ac == KMove && acActor ac == Just (activeActor p b)) (bQueue b)]
  , miResidual = SV.any ((== KResidual) . acKind) (bQueue b)
  , miOther = nub [show (acKind ac) | ac <- SV.toList (bQueue b), acKind ac `notElem` [KMove, KResidual], not (staleAction ac)]
  , miStale = nub [show (acKind ac) | ac <- SV.toList (bQueue b), acKind ac `notElem` [KMove, KResidual], staleAction ac]
  , miQueue = [show (acKind ac) ++ maybe "" (\a -> concat [" " ++ show p ++ (if staleAction ac then " (flagged or fainted)" else " (live)") | (_, p) <- sides, activeActor p b == a]) (acActor ac) | ac <- SV.toList (bQueue b)]
  }
  where
    sides = [(0 :: Int, P1), (1, P2)]
    gone p = let a = activeMon p b in monFainted a || monHp a <= 0
    -- an action of a Pokemon that is flagged to switch out or has fainted is cancelled by its switch or its faint (queue.cancelAction), like its queued move
    staleAction ac = case acActor ac of
      Just a -> any (\(_, p) -> activeActor p b == a && (gone p || monSwitchFlag (activeMon p b) /= NoSwitch)) sides
      Nothing -> False
    flags = [(i, f) | (i, p) <- sides, not (gone p), Just f <- [flagOf (monSwitchFlag (activeMon p b))]]
    flagOf f = case f of
      NoSwitch -> Nothing
      SwitchForced -> Just FlagForced
      SwitchMove ix -> Just (FlagMove (mvId (moveData dex ix)))
      SwitchRevive -> Just FlagRevive

-- | The engine's battle before each step's choices, from the trace's recorded draws and choices, up to the step @upTo@ (the choices of that one are not applied).
replayBattles :: Dex -> Trace -> (Value, Value) -> Int -> Either String [Battle]
replayBattles dex tr (v1, v2) upTo = do
  t1 <- parseTeam dex v1
  t2 <- parseTeam dex v2
  let draws = [Draw lo hi r | s <- trSteps tr, TDraw lo hi r <- stDraws s] ++ [Draw lo hi r | TDraw lo hi r <- trFinalDraws tr]
      failed d = Left ("the replay diverged: " ++ show d)
  (b0, rs0) <- either failed Right (runReplay (replayStateOf draws) (newBattle dex gen9ou t1 t2))
  go b0 rs0 (take (upTo + 1) (trSteps tr))
  where
    go _ _ [] = Right []
    go b rs (s : rest)
      | null rest = Right [b]
      | otherwise = do
          c1 <- choice (fst (stChosen s))
          c2 <- choice (snd (stChosen s))
          (r, rs') <- either (\d -> Left ("the replay diverged: " ++ show d)) Right (runReplay rs (step dex b (c1, c2)))
          b' <- either (\e -> Left ("the replay's step was refused: " ++ show e)) Right r
          (b :) <$> go b' rs' rest
    choice Nothing = Right Nothing
    choice (Just t) = case words (T.unpack t) of
      ["testfight"] -> Right (Just TestFight)
      ["team", ds] | all isDigit ds -> Right (Just (Team (map (\c -> fromEnum c - fromEnum '0') ds)))
      ["move", n] | all isDigit n -> Right (Just (Move (read n)))
      ["move", n, "terastallize"] | all isDigit n -> Right (Just (MoveTera (read n)))
      ["switch", n] | all isDigit n -> Right (Just (Switch (read n)))
      _ -> Left ("cannot parse the recorded choice " ++ show t)

-- | Every decision point of the trace that a description can stand for: built, and compared with its snapshot.
checkTrace :: Dex -> Trace -> Either String Counts
checkTrace dex tr = do
  teams <- case trTeams tr of
    Array xs | [a, b] <- V.toList xs -> Right (a, b)
    _ -> Left "the trace does not have two teams"
  -- what a client has seen by each decision point, from the choices the trace records: whether a move that alters the stats of the Pokemon in play was used (or one that calls a move),
  -- and whether each side has Terastallized
  let seen = scanl seenAfter (False, False, False) (trSteps tr)
      seenAfter (w, t1, t2) s =
        let (c1, c2) = stChosen s
            called = concat [chosenMove sd c | (sd, c) <- [(snP1 (stState s), c1), (snP2 (stState s), c2)]]
        in (w || any (`elem` statMoves) called, t1 || isTera c1, t2 || isTera c2)
      switchSteps = [i | (i, s) <- zip [0 :: Int ..] (trSteps tr), snRequest (stState s) == "switch", not (snEnded (stState s))]
  -- the engine's battle at each switch request, for what the snapshot does not record
  replayed <- if null switchSteps then Right [] else replayBattles dex tr teams (maximum switchSteps)
  let battles = M.fromList (zip [0 :: Int ..] replayed)
  mconcat <$> mapM (point teams battles) (zip3 [0 :: Int ..] (trSteps tr) seen)
  where
    point teams battles (i, s, (withStats, tera1, tera2))
      | snRequest st == "switch", not (snEnded st) = case M.lookup i battles of
          Nothing -> Left (here ++ ": no replayed battle")
          Just engineB -> case diffState dex engineB st ++ unmodelled st of
            (d : _) -> Left (here ++ ": the replay differs from the snapshot at " ++ showDiff d)
            [] ->
              let mid = midOf dex engineB
              in if not (null (miOther mid))
                   then Right (count ("not described: the queue holds " ++ show (miQueue mid) ++ ", flags " ++ show (map (flagName . snd) (miFlags mid))))
                   else described (Just (mid, engineB))
      | otherwise = described Nothing
      where
        st = stState s
        switch = snRequest st == "switch"
        here = "step " ++ show i ++ " (turn " ++ show (snTurn st) ++ ", " ++ (if switch then "switch" else "move") ++ " request)"
        described engine = case describeSnap dex teams withStats (tera1, tera2) (fmap fst engine) st of
          Nothing -> Right mempty {cSkipped = 1}
          Just (desc, _) -> do
            let attempt d = case parseView dex (BL.toStrict (encode d)) >>= buildBattle dex of
                  Left e -> Left (here ++ ": the description was refused: " ++ T.unpack e ++ "\n" ++ T.unpack (T.take 3000 (T.pack (show d))))
                  Right b -> Right b
                refusedByName d = case parseView dex (BL.toStrict (encode d)) >>= buildBattle dex of
                  Left e -> any (`T.isInfixOf` e) ["transform", "Illusion", "illusion"]
                  Right _ -> False
            if refusedByName desc || any (transformed dex) (zip [fst teams, snd teams] [snP1 st, snP2 st])
              then Right mempty {cRefused = 1}
              else do
                -- the description is the whole of what a client gives: the build is not corrected from the snapshot (what the build derives differently is a failure)
                b <- attempt desc
                case filter (not . excluded st) (diffState dex b st ++ unmodelled st) of
                  (d@(path, _, _) : _) -> Left (here ++ ": the built battle differs from the snapshot at " ++ showDiff d ++ maybe "" (\m -> "\n    the Pokemon: " ++ show m) (monAt st path))
                  [] -> do
                    when switch (legalAgrees b)
                    -- the built battle holds what was described: the same flags, the same queue
                    forM_ engine $ \(mid, _) -> unless (sameMid (midOf dex b) mid) (Left (here ++ ": the built battle's flags and queue are not the described ones"))
                    let kinds = maybe mempty (kindsOf . fst) engine
                    Right (mempty {cPoints = 1, cSwitch = fromEnum switch, cStats = fromEnum withStats, cFormes = length formes, cCopied = length copied} <> kinds)
        -- what Showdown offered each side at a switch request, which it recorded (the parity test compares the engine's own list with it): the built battle offers the same, so that
        -- it asks the sides that Showdown asked (a flagged Pokemon, a fainted one) and offers the Pokemon to switch to, or to revive
        legalAgrees built =
          let recorded = [map T.unpack (fst (stLegal s)), map T.unpack (snd (stLegal s))]
              offered = [nub (map renderLegal (legalChoices built p)) | p <- [P1, P2]]
              renderLegal c = case c of Team _ -> "team"; _ -> renderChoice c
          in if recorded == offered then Right () else Left (here ++ ": the built battle offers " ++ show offered ++ ", Showdown offered " ++ show recorded)
        isMidTurn mid = not (null (miFlags mid)) || not (null (miMoves mid)) || miResidual mid
        formes = [m | (t, sd) <- sides, m <- ssMons sd, speciesChanged dex t m]
        copied = [() | (t, sd) <- sides, m <- ssMons sd, _ <- copiedSlots dex t m]
        sides = [(fst teams, snP1 st), (snd teams, snP2 st)]
        -- the labels of a switch request: what it holds, and how many of its damage rows are damage (a comparison of rows that are all invalid proves little)
        kindsOf mid =
          let midTurn = isMidTurn mid
              fainted = [k | (k, sd) <- zip [0 :: Int ..] [snP1 st, snP2 st], any mFainted (take 1 (ssMons sd))]
          in mconcat $
               [count (if midTurn then "mid-turn switch request" else "replacement switch request")]
                 ++ [count ("flag " ++ flagName f) | (_, f) <- miFlags mid]
                 ++ [count "move pending" | not (null (miMoves mid))]
                 ++ [count "residual pending" | miResidual mid]
                 ++ [count ("queued action of a flagged or fainted Pokemon, left out: " ++ unwords (miStale mid)) | not (null (miStale mid))]
                 ++ [count "flagged side and a fainted active Pokemon" | not (null (miFlags mid)), not (null fainted)]

-- | Whether a side shows a Pokemon that has transformed (the snapshot records no @transform@ volatile; a client saw the @-transform@ line). The description refuses it. A Pokemon has
-- transformed when it is of another species family than its set's, or when every move it has is a copy: Transform copies each move with the lesser of 5 and the move's PP as its PP and
-- maximum, and a move of a set has at least 8 (a Pokemon that transformed into one of its own species, with the same moves, shows it by the 5 alone).
transformed :: Dex -> (Value, SideSnap) -> Bool
transformed dex (team, sd) = case parseTeam dex team of
  Left _ -> False
  Right t -> or
    [ familyDiffers || copiedMoves
    | m <- ssMons sd
    , set <- take 1 (drop (mOrig m) (teamSets t))
    , let familyDiffers = spBaseSpecies (speciesData dex (ssSpecies set)) /= maybe "" (spBaseSpecies . speciesData dex) (M.lookup (T.filter (`elem` (['a' .. 'z'] ++ ['0' .. '9'])) (T.toLower (mSpecies m))) (dxSpeciesIx dex))
    , let copiedMoves = not (null (mMoves m)) && all ((<= 5) . moMaxPP) (mMoves m) ]

-- | The set a Pokemon was built from, in the trace's team.
setOf :: Dex -> Value -> MonSnap -> Maybe SetSpec
setOf dex team m = case parseTeam dex team of
  Right t -> listToMaybe (drop (mOrig m) (teamSets t))
  Left _ -> Nothing

-- | A Pokemon whose species is not its set's: a forme change. A client that saw a permanent one (@detailschange@) gives the species the Pokemon was before as @base_species@; this suite
-- cannot tell a permanent change from a temporary one, so it gives the current species wherever it differs from the set's.
speciesChanged :: Dex -> Value -> MonSnap -> Bool
speciesChanged dex team m = maybe False (\set -> spId (speciesData dex (ssSpecies set)) /= T.filter (`elem` (['a' .. 'z'] ++ ['0' .. '9'])) (T.toLower (mSpecies m))) (setOf dex team m)

-- | The slots of a Pokemon whose move is not its set's move at that index: a move that Mimic or Sketch put there, which has its own maximum PP.
copiedSlots :: Dex -> Value -> MonSnap -> [Int]
copiedSlots dex team m = case setOf dex team m of
  Nothing -> []
  Just set -> [j | (j, mv) <- zip [0 :: Int ..] (mMoves m), take 1 (drop j [mvId (moveData dex x) | x <- ssMoves set]) /= [moId mv]]

-- | The description of the battle at a snapshot, as a client of one side would give it: the trace's teams and what the snapshot shows of each Pokemon. 'Nothing' for a snapshot no
-- description stands for (team preview, an ended battle, a switch request with no mid-turn facts given). The mid-turn facts of a switch request ('Mid') are the keys the snapshot cannot
-- supply: the switch flag of an active Pokemon that is alive and the move that set it, the side whose move is queued, and the residual.
describeSnap :: Dex -> (Value, Value) -> Bool -> (Bool, Bool) -> Maybe Mid -> Snap -> Maybe (Value, Bool)
describeSnap dex (t1, t2) withStats (tera1, tera2) mid st
  | snEnded st = Nothing
  | snRequest st == "move" = Just (build False)
  | snRequest st == "switch", Just m <- mid = Just (build' True m)
  | otherwise = Nothing
  where
    build switch = build' switch (Mid [] [] False [] [] [])
    build' switch m =
      let d1 = side 0 t1 tera1 (snP1 st) m
          d2 = side 1 t2 tera2 (snP2 st) m
      in ( object
             ( [ "version" .= (1 :: Int)
               , "format" .= ("gen9ou" :: T.Text)
               , "turn" .= snTurn st
               , "request" .= (if switch then "switch" else "move" :: T.Text)
               , "field" .= fieldJson (snField st)
               , "sides" .= [d1, d2]
               ]
               ++ ["residual_pending" .= True | miResidual m] )
         , switch )
    cond (name, c) = (K.fromText name, object (["turns" .= fromMaybe 0 (cDuration c)] ++ ["layers" .= l | Just l <- [cLayers c]]))
    fieldJson f = object
      [ "weather" .= fsWeather f
      , "weather_turns" .= fromMaybe 0 (fsWeatherDuration f)
      , "terrain" .= fsTerrain f
      , "terrain_turns" .= fromMaybe 0 (fsTerrainDuration f)
      , "pseudo" .= KM.fromList (map cond (M.toList (fsPseudo f)))
      ]
    side :: Int -> Value -> Bool -> SideSnap -> Mid -> Value
    side si team teraUsed sd m =
      let mons = sortOn mOrig (ssMons sd)
          activeOrig = case ssMons sd of
            (a : _) -> mOrig a
            [] -> 0
      in object
           ( [ "team" .= team
           , "active" .= activeOrig
           , "slots" .= map mOrig (ssMons sd)
           , "tera_used" .= teraUsed
           , "conditions" .= KM.fromList (map cond (M.toList (ssConds sd)))
           , "pokemon" .= map (mon si) mons
           ]
           ++ concat [["switch_flag" .= flagName f] ++ ["switch_move" .= mv | FlagMove mv <- [f]] | (i, f) <- miFlags m, i == si]
           -- (a snapshot has no slot conditions: Revival Blessing's request carries the condition that goes with its flag)
           ++ ["slot_conditions" .= KM.fromList [("revivalblessing" :: K.Key, object [])] | (i, FlagRevive) <- miFlags m, i == si]
           ++ ["move_pending" .= True | si `elem` miMoves m] )
    mon :: Int -> MonSnap -> Value
    mon si m =
      let isFirst x = mActive x
          speciesTypes = case M.lookup (idOf (mSpecies m)) (dxSpeciesIx dex) of
            Just ix -> [dxTypeNames dex V.! t | t <- [spType1 (speciesData dex ix), spType2 (speciesData dex ix)], t >= 0]
            Nothing -> []
          -- the snapshot has getTypes: the stored types, then the added one (Forest's Curse, Trick-or-Treat). A list that is the species' types and one more has an added type.
          (storedTypes, addedType)
            | not (null speciesTypes) && length (mTypes m) == length speciesTypes + 1 && take (length speciesTypes) (mTypes m) == speciesTypes = (speciesTypes, Just (last (mTypes m)))
            | length (mTypes m) == 3 = (take 2 (mTypes m), Just (mTypes m !! 2))
            | otherwise = (mTypes m, Nothing)
          scalar (SInt i) = toJSONInt i
          scalar (SText t) = String t
          stateKey k = case k of "startTime" -> "start_time"; _ -> k
          vols = KM.fromList
            [ (K.fromText name, object (["turns" .= (case M.lookup "duration" ks of Just (SInt d) -> d; _ -> 0)] ++ [K.fromText k .= scalar v | (k, v) <- M.toList ks, k /= "duration"]))
            | (name, ks) <- M.toList (mVolatiles m) ]
      in object
          ( [ "species" .= mSpecies m
            , "hp" .= [mHp m, mMaxHp m]
            , "status" .= mStatus m
            , "status_state" .= KM.fromList [(K.fromText (stateKey k), scalar v) | mStatus m `elem` ["tox", "slp"], (k, v) <- M.toList (mStatusState m)]
            , "terastallized" .= mTerastallized m
            , "item" .= mItem m
            , "ability" .= mAbility m
            , "gender" .= (case mGender m of "" -> "N"; g -> g)
            , "moves" .= [object (["id" .= moId mv, "pp" .= moPP mv, "disabled" .= moDisabled mv] ++ ["max_pp" .= moMaxPP mv | j `elem` copiedSlots dex (if si == 0 then t1 else t2) m]) | (j, mv) <- zip [0 :: Int ..] (mMoves m)]
            ]
            -- (a Terastallized Pokemon's getTypes is its Tera type: the description says it with `terastallized`)
            ++ ["types" .= storedTypes | storedTypes /= speciesTypes, T.null (mTerastallized m) || mTerastallized m == "Stellar"]
            ++ ["added_type" .= t | Just t <- [addedType]]
            ++ [ "stats" .= object ["atk" .= a, "def" .= d, "spa" .= sa, "spd" .= sd, "spe" .= se] | withStats, isFirst m, let StatsSnap a d sa sd se = mStats m ]
            ++ ["base_species" .= mSpecies m | speciesChanged dex (if si == 0 then t1 else t2) m]
            ++ ["boosts" .= boostsJson (mBoosts m) | isFirst m]
            ++ ["volatiles" .= vols | isFirst m] )
    toJSONInt = Number . fromIntegral
    boostsJson (BoostsSnap a d sa sd se ac ev) = object ["atk" .= a, "def" .= d, "spa" .= sa, "spd" .= sd, "spe" .= se, "accuracy" .= ac, "evasion" .= ev]
    idOf = T.filter (`elem` (['a' .. 'z'] ++ ['0' .. '9'])) . T.toLower
