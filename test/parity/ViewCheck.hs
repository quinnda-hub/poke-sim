{-# LANGUAGE OverloadedStrings #-}
-- | The parity test's check of what the protocol tells each player (the per-player view slice): the battle log lines
-- of each channel and each player's request, against what the engine renders.
--
-- A trace that carries a @log@ and @requests@ (trace format v3) gives, at every decision point, the omniscient log lines
-- since the previous decision point and each side's request. 'expectedView' cuts the four channels out of the log with
-- "Trace.Channel" (Showdown's own extraction); 'compareView' sets them against the engine's side ('ViewActual'). Every
-- line of every channel is compared, whatever its kind, and so is every request.
module ViewCheck
  ( lineKind
  , ViewExpected (..)
  , expectedView
  , ViewActual (..)
  , noView
  , compareView
  , ViewCount (..)
  , countView
  , showKindCounts
  , showViewCount
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.List (intercalate)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

import Trace
import Trace.Channel

-- | A protocol line's kind: the word between its first two bars (@|move|p1a: X|...@ is @move@); the empty string for
-- a blank line and for text that does not start with a bar.
lineKind :: Text -> Text
lineKind l = case T.splitOn "|" l of
  "" : k : _ -> k
  _ -> ""

-- | What the recording says at a decision point.
data ViewExpected = ViewExpected
  { veLines :: Channel -> [Text]
  -- ^ The channel's lines since the previous decision point.
  , veRequests :: Maybe (Value, Value)
  -- ^ Each side's request ('Null' for a side with none); 'Nothing' when the trace did not record them.
  }

-- | The expectation from a step's omniscient log lines and requests.
expectedView :: [Text] -> Maybe (Value, Value) -> ViewExpected
expectedView lg = ViewExpected (\c -> extractChannel c lg)

-- | What the engine renders at the same point: each channel's lines since the previous decision point, and each
-- player's request as JSON.
data ViewActual = ViewActual
  { vaLines :: Channel -> [Text]
  , vaRequests :: (Value, Value)
  }

-- | The engine's side while it emits nothing.
noView :: ViewActual
noView = ViewActual (const []) (Null, Null)

-- | Compare every line of every channel, then the requests when the trace recorded them. The label (the trace and the
-- step) opens the failure message, which names the channel, the first differing line and both versions.
compareView :: String -> ViewExpected -> ViewActual -> Either String ()
compareView label ex ac = mapM_ channel allChannels >> requests
  where
    channel c = case firstDifference (veLines ex c) (vaLines ac c) of
      Nothing -> Right ()
      Just (i, e, a) ->
        Left (label ++ ": channel " ++ channelName c ++ ", line " ++ show i ++ " differs\n      expected " ++ shown e
          ++ "\n      engine   " ++ shown a)
    shown = maybe "(no line)" (show . T.unpack)
    requests
      | Just (e1, e2) <- veRequests ex = do
          one "p1" e1 (fst (vaRequests ac))
          one "p2" e2 (snd (vaRequests ac))
      | otherwise = Right ()
    one who e a
      | e == a = Right ()
      | otherwise = Left (label ++ ": request of " ++ who ++ " differs\n      expected " ++ json e ++ "\n      engine   " ++ json a)
    json = BLC.unpack . encode

-- | The first index at which two lists differ, with the elements there ('Nothing' past the end of the shorter).
firstDifference :: Eq a => [a] -> [a] -> Maybe (Int, Maybe a, Maybe a)
firstDifference = go 0
  where
    go _ [] [] = Nothing
    go i (x : xs) (y : ys) | x == y = go (i + 1 :: Int) xs ys
    go i xs ys = Just (i, headMay xs, headMay ys)
    headMay (x : _) = Just x
    headMay [] = Nothing

-- | What a trace's view fields hold, for the summary line: how many steps carry a log, the lines each channel sees, the
-- requests and the rejected choices (of each kind).
data ViewCount = ViewCount
  { vcSteps :: !Int
  , vcLines :: ![Int]
  -- ^ Total lines per channel, in 'allChannels' order, over the steps' logs and the end log.
  , vcRequests :: !Int
  , vcRejected :: !Int
  , vcTrappedSwitch :: !Int
  , vcDisabledMove :: !Int
  , vcTestfight :: !Int
  , vcKinds :: !(Map.Map Text Int)
  -- ^ Lines of each kind ('lineKind') in the omniscient channel, over the steps' logs and the end log.
  }

instance Semigroup ViewCount where
  ViewCount a b c d e f g h <> ViewCount a' b' c' d' e' f' g' h' =
    ViewCount (a + a') (zipLong b b') (c + c') (d + d') (e + e') (f + f') (g + g') (Map.unionWith (+) h h')
    where
      zipLong (x : xs) (y : ys) = x + y : zipLong xs ys
      zipLong xs [] = xs
      zipLong [] ys = ys

instance Monoid ViewCount where
  mempty = ViewCount 0 [] 0 0 0 0 0 Map.empty

-- | Count a trace's view fields, deriving every channel from every log (so that decoding and extraction run over the whole
-- corpus). The counts are forced.
countView :: Trace -> ViewCount
countView t = forceCount (foldMap step (trSteps t) <> ending)
  where
    step s =
      let lg = maybe [] id (stLog s)
          rejected = maybe [] id (stRejected s)
      in ViewCount
           { vcSteps = if isJust (stLog s) then 1 else 0
           , vcLines = [length (extractChannel c lg) | c <- allChannels]
           , vcRequests = maybe 0 (const 2) (stRequests s)
           , vcRejected = length rejected
           , vcTrappedSwitch = length [() | r <- rejected, "switch" `T.isPrefixOf` rjChoice r]
           , vcDisabledMove = length [() | r <- rejected, "move" `T.isPrefixOf` rjChoice r]
           , vcTestfight = length [() | r <- rejected, rjChoice r == "testfight"]
           , vcKinds = kindsOf lg
           }
    ending = mempty
      { vcLines = [length (extractChannel c (maybe [] id (trEndLog t))) | c <- allChannels]
      , vcKinds = kindsOf (maybe [] id (trEndLog t))
      }
    kindsOf lg = Map.fromListWith (+) [(lineKind l, 1) | l <- extractChannel Omniscient lg]
    forceCount c = sum (vcLines c) `seq` Map.foldl' (+) 0 (vcKinds c) `seq` c

-- | The summary of a set's view fields, or 'Nothing' when no trace of it has any.
showViewCount :: ViewCount -> Maybe String
showViewCount c
  | vcSteps c == 0 && vcRejected c == 0 = Nothing
  | otherwise = Just $
      show (vcSteps c) ++ " decision points with logs (lines per channel: "
        ++ intercalate ", " [channelName ch ++ " " ++ show n | (ch, n) <- zip allChannels (vcLines c ++ repeat 0)]
        ++ "), " ++ show (vcRequests c) ++ " requests, " ++ show (vcRejected c) ++ " rejected choices ("
        ++ show (vcTrappedSwitch c) ++ " trapped-switch, " ++ show (vcDisabledMove c) ++ " disabled-move, "
        ++ show (vcTestfight c) ++ " testfight)"

-- | The lines of each kind, as @kind n@ pairs in kind order.
showKindCounts :: Map.Map Text Int -> String
showKindCounts m = unwords [(if T.null k then "(blank)" else T.unpack k) ++ " " ++ show n | (k, n) <- Map.toList m]
