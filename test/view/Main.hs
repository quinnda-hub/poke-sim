{-# LANGUAGE OverloadedStrings #-}
-- | The protocol vocabulary against real Showdown output (view slice, lane A1).
--
-- Fixtures (written from the pinned Showdown by the gitignored script local/view-fixtures/gen-logs.js, a copy of
-- tools/oracle/gen-campaign.js and record.js that also writes each battle's log, the four channels cut by
-- Showdown's extractChannelMessages, nicknames, shiny flags, player names, avatars, ratings and a constant clock): for each battle @b<N>@ in
-- @POKESIM_VIEW_LOGS@ (default @local/view-fixtures/logs@), the omniscient channel @b<N>.omni@, the spectator's @b<N>.spec@
-- and each player's @b<N>.p1@, @b<N>.p2@, one line each. Optional real replays: @*.log@ in @POKESIM_VIEW_REPLAYS@ (default
-- @local/view-fixtures/replays@).
--
-- For every line of every channel of the simulator fixtures: it parses (threading the 'ParseState'), to a message that is
-- neither 'MUnknown' nor 'MServer', and renders back byte for byte. Projecting the parsed omniscient messages to a channel gives
-- that channel's parsed lines. For the replays: every line parses, and every line that parsed to a typed message renders back.
--
-- @POKESIM_TIER@ = @fast@ takes every 10th battle; @long@ (the default) takes all.
module Main (main) where

import Control.Monad (forM, unless, when)
import Data.IORef
import Data.List (isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (dropExtension, (</>))
import System.IO (hPutStrLn, stderr)

import Engine.Dex (Dex, loadDex)
import Engine.State (Player (..))
import Engine.View.Msg
import Engine.View.Parse
import Engine.View.Project (project)
import Engine.View.Render (render)
import Engine.View.Roster (emptyRoster)

main :: IO ()
main = do
  logs <- fromMaybe "local/view-fixtures/logs" <$> lookupEnv "POKESIM_VIEW_LOGS"
  replays <- fromMaybe "local/view-fixtures/replays" <$> lookupEnv "POKESIM_VIEW_REPLAYS"
  dexDir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  tier <- (lookupEnv "POKESIM_TIER" :: IO (Maybe String)) >>= \t -> case t of
    Nothing -> pure "long"
    Just "long" -> pure "long"
    Just "fast" -> pure "fast"
    Just o -> hPutStrLn stderr ("view-lines: POKESIM_TIER must be fast or long, got " ++ show o) >> exitFailure
  dx <- loadDex dexDir
  exists <- doesDirectoryExist logs
  battles <- if exists then sort . map dropExtension . filter (".omni" `isSuffixOf`) <$> listDirectory logs else pure []
  when (null battles) $ do
    hPutStrLn stderr ("view-lines: no fixture logs in " ++ show logs ++ " (b<N>.omni, .spec, .p1, .p2; see this file's header)")
    exitFailure
  let chosen = if tier == "fast" then [b | (i, b) <- zip [0 :: Int ..] battles, i `mod` 10 == 0] else battles
  failures <- newIORef (0 :: Int)
  linesSeen <- newIORef (M.empty :: M.Map String Int)
  kindsSeen <- newIORef (M.empty :: M.Map String Int)
  let report msg = do
        n <- readIORef failures
        when (n < 25) (hPutStrLn stderr msg)
        modifyIORef' failures (+ 1)
      count k n = modifyIORef' linesSeen (M.insertWith (+) k n)
  mapM_
    ( \b -> do
        parsed <- forM channels $ \(ext, ch) -> do
          ls <- readLines (logs </> b ++ ext)
          count ext (length ls)
          (msgs, errs) <- checkChannel dx ch ls
          when (ch == Omniscient) $ mapM_ (\m -> modifyIORef' kindsSeen (M.insertWith (+) (takeWhile (/= ' ') (show m)) 1)) msgs
          mapM_ (\e -> report (b ++ ext ++ ": " ++ e)) errs
          pure (ch, msgs)
        -- projecting the omniscient messages gives each channel's messages
        case lookup Omniscient parsed of
          Nothing -> pure ()
          Just omni ->
            mapM_
              ( \(ch, msgs) -> when (ch /= Omniscient) $ do
                  let projected = project ch omni
                  unless (projected == msgs) $ report (b ++ ": projection to " ++ show ch ++ " differs: " ++ firstDiff projected msgs)
              )
              parsed
    )
    chosen
  -- replays
  rexists <- doesDirectoryExist replays
  rfiles <- if rexists then sort . filter (".log" `isSuffixOf`) <$> listDirectory replays else pure []
  when (not rexists || null rfiles) $ hPutStrLn stderr ("view-lines: no replays in " ++ show replays ++ " (skipped)")
  unknowns <- newIORef (M.empty :: M.Map T.Text Int)
  replayErrs <- newIORef (M.empty :: M.Map String Int)
  mapM_
    ( \f -> do
        ls <- readLines (replays </> f)
        count "replay lines" (length ls)
        let go _ [] = pure ()
            go st (l : rest) = case parse dx st l of
              Left e -> do
                modifyIORef' replayErrs (M.insertWith (+) (take 90 (peReason e)) 1)
                go st rest
              Right (m, st') -> do
                case m of
                  MUnknown t -> modifyIORef' unknowns (M.insertWith (+) (kindOf t) 1)
                  MServer {} -> count "replay server lines" 1
                  _ -> do
                    count "replay typed lines" 1
                    let back = render (psRoster st') dx m
                    unless (back == l) $ report (f ++ ": replay line renders back differently: " ++ T.unpack l ++ " => " ++ T.unpack back)
                go st' rest
        go (newParseState Spectator emptyRoster) ls
    )
    rfiles
  us <- readIORef unknowns
  es <- readIORef replayErrs
  seen <- readIORef linesSeen
  kinds <- readIORef kindsSeen
  hPutStrLn stderr ("view-lines (" ++ tier ++ "): " ++ show (length chosen) ++ " battles; lines " ++ show (M.toList seen))
  hPutStrLn stderr ("message kinds in the omniscient channels: " ++ show (M.size kinds) ++ ": " ++ unwords (M.keys kinds))
  unless (null rfiles) $ do
    hPutStrLn stderr ("replays: " ++ show (length rfiles) ++ " files; unknown kinds " ++ show (M.toList us) ++ "; unparsed known lines " ++ show (M.toList es))
  n <- readIORef failures
  if n == 0 then hPutStrLn stderr "view-lines: ok" else hPutStrLn stderr ("view-lines: " ++ show n ++ " failures") >> exitFailure
  where
    channels = [(".omni", Omniscient), (".spec", Spectator), (".p1", ForPlayer P1), (".p2", ForPlayer P2)]
    kindOf t = case T.splitOn "|" t of
      (_ : k : _) -> k
      _ -> t

readLines :: FilePath -> IO [T.Text]
readLines f = filter (not . T.null) . T.splitOn "\n" <$> TIO.readFile f

-- | Parse every line of a channel, threading the state; the messages, and the failures.
checkChannel :: Dex -> Channel -> [T.Text] -> IO ([Msg], [String])
checkChannel dx ch = pure . go (newParseState ch emptyRoster) (1 :: Int) [] []
  where
    go _ _ ms es [] = (reverse ms, reverse es)
    go st n ms es (l : rest) = case parse dx st l of
      Left e -> go st (n + 1) ms (("line " ++ show n ++ ": " ++ peReason e ++ ": " ++ T.unpack l) : es) rest
      Right (m, st') ->
        let back = render (psRoster st') dx m
            es1 = case m of
              MUnknown _ -> ("line " ++ show n ++ ": unknown: " ++ T.unpack l) : es
              MServer {} -> ("line " ++ show n ++ ": server line: " ++ T.unpack l) : es
              _ | back /= l -> ("line " ++ show n ++ ": renders back as " ++ T.unpack back ++ " from " ++ T.unpack l) : es
              _ -> es
         in go st' (n + 1) (m : ms) es1 rest

firstDiff :: [Msg] -> [Msg] -> String
firstDiff a b = case [(i, x, y) | (i, x, y) <- zip3 [0 :: Int ..] a b, x /= y] of
  ((i, x, y) : _) -> "message " ++ show i ++ ": " ++ show x ++ " /= " ++ show y
  [] -> "lengths " ++ show (length a) ++ " and " ++ show (length b)
