{-# LANGUAGE OverloadedStrings #-}
-- | A battle built from a description (@Engine.World@) against Showdown's recorded state.
--
-- For every decision point of a recorded battle that is a move request or the replacement of a fainted active Pokemon, the snapshot Showdown recorded there is turned
-- into a description of the battle as a client of one side would give it (the trace's teams and what the snapshot shows of each Pokemon), the battle is built from it, and
-- 'diffState' (the parity test's comparison, "Compare", unchanged) compares the built battle with the snapshot. The fields a description does not carry are named in
-- 'excludedFields', with the reason.
--
-- Environment: @POKESIM_TRACES@ (default @local/traces@), @POKESIM_DEX@ (default @data/gen9@), @POKESIM_TIER@ (@fast@: every 10th trace of each set; @long@, the default: all),
-- @POKESIM_JOBS@ (threads).
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities, setNumCapabilities)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (filterM, forM, replicateM, replicateM_, when)
import Data.Aeson (Value (..), eitherDecodeFileStrict', encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.List (isInfixOf, isSuffixOf, sort, sortOn)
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

import Engine
import Engine.Dex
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
  }

instance Semigroup Counts where
  Counts a b c d e f g <> Counts a' b' c' d' e' f' g' = Counts (a + a') (b + b') (c + c') (d + d') (e + e') (f + f') (g + g')

instance Monoid Counts where
  mempty = Counts 0 0 0 0 0 0 0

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
        ++ show (cSwitch total) ++ " replacement switch requests), " ++ show (cSkipped total) ++ " not described (team preview, an ended battle, a switch request with its Pokemon alive: a pivot's), "
        ++ show (cRefused total) ++ " refused (a Pokemon that transformed or is under Illusion); "
        ++ show (cStats total) ++ " decision points given the stats of the Pokemon in play (a stat-altering move, or one that calls a move, was chosen before), " ++ show (cFormes total) ++ " Pokemon given a base_species (their species is not their set's) and " ++ show (cCopied total) ++ " move slots given a max_pp (their move is not their set's at that index)" )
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
  mconcat <$> mapM (point teams) (zip3 [0 :: Int ..] (trSteps tr) seen)
  where
    point teams (i, s, (withStats, tera1, tera2)) = case describeSnap dex teams withStats (tera1, tera2) st of
      Nothing -> Right mempty {cSkipped = 1}
      Just (desc, switch) -> do
        let here = "step " ++ show i ++ " (turn " ++ show (snTurn st) ++ ", " ++ (if switch then "switch" else "move") ++ " request)"
            attempt d = case parseView dex (BL.toStrict (encode d)) >>= buildBattle dex of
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
              [] -> Right mempty {cPoints = 1, cSwitch = fromEnum switch, cStats = fromEnum withStats, cFormes = length formes, cCopied = length copied}
      where
        st = stState s
        sides = [(fst teams, snP1 st), (snd teams, snP2 st)]
        formes = [m | (t, sd) <- sides, m <- ssMons sd, speciesChanged dex t m]
        copied = [() | (t, sd) <- sides, m <- ssMons sd, _ <- copiedSlots dex t m]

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
-- description stands for (team preview, an ended battle, a switch request whose active Pokemon are alive: a pivot's, with a move of the turn still queued).
describeSnap :: Dex -> (Value, Value) -> Bool -> (Bool, Bool) -> Snap -> Maybe (Value, Bool)
describeSnap dex (t1, t2) withStats (tera1, tera2) st
  | snEnded st = Nothing
  | snRequest st == "move" = Just (build False)
  | snRequest st == "switch" && any activeFainted [snP1 st, snP2 st] = Just (build True)
  | otherwise = Nothing
  where
    -- (the Pokemon in the first slot is the active one; a fainted one is no longer flagged active, as Showdown's faintMessages sets isActive false)
    activeFainted sd = any mFainted (take 1 (ssMons sd))
    build switch =
      let d1 = side 0 t1 tera1 (snP1 st)
          d2 = side 1 t2 tera2 (snP2 st)
      in ( object
             [ "version" .= (1 :: Int)
             , "format" .= ("gen9ou" :: T.Text)
             , "turn" .= snTurn st
             , "request" .= (if switch then "switch" else "move" :: T.Text)
             , "field" .= fieldJson (snField st)
             , "sides" .= [d1, d2]
             ]
         , switch )
    cond (name, c) = (K.fromText name, object (["turns" .= fromMaybe 0 (cDuration c)] ++ ["layers" .= l | Just l <- [cLayers c]]))
    fieldJson f = object
      [ "weather" .= fsWeather f
      , "weather_turns" .= fromMaybe 0 (fsWeatherDuration f)
      , "terrain" .= fsTerrain f
      , "terrain_turns" .= fromMaybe 0 (fsTerrainDuration f)
      , "pseudo" .= KM.fromList (map cond (M.toList (fsPseudo f)))
      ]
    side :: Int -> Value -> Bool -> SideSnap -> Value
    side si team teraUsed sd =
      let mons = sortOn mOrig (ssMons sd)
          activeOrig = case ssMons sd of
            (a : _) -> mOrig a
            [] -> 0
      in object
           [ "team" .= team
           , "active" .= activeOrig
           , "slots" .= map mOrig (ssMons sd)
           , "tera_used" .= teraUsed
           , "conditions" .= KM.fromList (map cond (M.toList (ssConds sd)))
           , "pokemon" .= map (mon si) mons
           ]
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
