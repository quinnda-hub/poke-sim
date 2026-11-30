{-# LANGUAGE OverloadedStrings #-}
-- | The lines each channel of a battle sees, derived from the omniscient log a trace records.
--
-- Showdown keeps one log, with each private line followed by its public counterpart under a @|split|pN@ marker, and
-- cuts a channel out of it with @extractChannelMessages@ (sim/battle.ts 33-58):
--
-- > const splitRegex = /^\|split\|p([1234])\n(.*)\n(.*)|.+/gm;
-- > for (const [lineMatch, playerMatch, secretMessage, sharedMessage] of message.matchAll(splitRegex)) {
-- >   const player = playerMatch ? parseInt(playerMatch) : 0;
-- >   for (const channelId of channelIdSet) {
-- >     let line = lineMatch;
-- >     if (player) {
-- >       line = channelId === -1 || player === channelId ? secretMessage : sharedMessage;
-- >       if (!line) continue;
-- >     }
-- >     channelMessages[channelId].push(line);
-- >   }
-- > }
--
-- 'extractChannel' is that function over a list of lines (the log joined with @\\n@, as every caller passes it), for the
-- channels of a two-player battle: omniscient (-1), spectator (0), players 1 and 2. A line that is not part of a
-- split, and is not empty, goes to every channel; a split gives its secret line to its player and to the omniscient
-- channel and its shared line to the rest, and an empty line of a split is skipped.
--
-- The regexp's @.@ does not match a line terminator (@\\n@, @\\r@, U+2028, U+2029), so a log line holding one of
-- the last three falls apart into several matches there; this function does the same. Gen 9 OU logs hold none.
module Trace.Channel
  ( Channel (..)
  , allChannels
  , channelName
  , extractChannel
  ) where

import Data.Text (Text)
import qualified Data.Text as T

-- | A channel of a two-player battle.
data Channel
  = Omniscient
  -- ^ Channel -1: sees every secret line.
  | Spectator
  -- ^ Channel 0: sees every shared line.
  | Player1
  | Player2
  deriving (Eq, Ord, Show, Enum, Bounded)

allChannels :: [Channel]
allChannels = [minBound .. maxBound]

-- | A channel's name in a failure message.
channelName :: Channel -> String
channelName c = case c of
  Omniscient -> "omniscient"
  Spectator -> "spectator"
  Player1 -> "p1"
  Player2 -> "p2"

-- | The Showdown channel number: -1, 0, 1, 2.
channelId :: Channel -> Int
channelId c = case c of
  Omniscient -> -1
  Spectator -> 0
  Player1 -> 1
  Player2 -> 2

-- | A regexp's line terminators besides the newline.
isTerminator :: Char -> Bool
isTerminator c = c == '\n' || c == '\r' || c == '\x2028' || c == '\x2029'

-- | The text cut at every terminator: each run of non-terminators (possibly empty) with the terminator after it.
tokens :: Text -> [(Text, Maybe Char)]
tokens t =
  let (a, b) = T.break isTerminator t
  in case T.uncons b of
       Nothing -> [(a, Nothing)]
       Just (c, rest) -> (a, Just c) : tokens rest

-- | A match of the regexp: a plain line (one run of non-terminators), or a split with its player, secret and shared lines.
data Match = Plain Text | Split Int Text Text

-- | @matchAll@ over the log joined with newlines. Every match starts at a line start (the text's start or after a
-- terminator), because the previous match ends before a terminator or at the end.
matches :: [Text] -> [Match]
matches ls = go (tokens (T.intercalate "\n" ls))
  where
    go ((l, Just '\n') : (secret, Just '\n') : (shared, _) : rest)
      | Just p <- splitPlayer l = Split p secret shared : go rest
    go ((l, _) : rest) = [Plain l | not (T.null l)] ++ go rest
    go [] = []
    splitPlayer l = case T.stripPrefix "|split|p" l of
      Just d | [c] <- T.unpack d, c >= '1', c <= '4' -> Just (fromEnum c - fromEnum '0')
      _ -> Nothing

-- | The lines a channel sees of the omniscient log lines @ls@.
extractChannel :: Channel -> [Text] -> [Text]
extractChannel ch ls = concatMap pick (matches ls)
  where
    me = channelId ch
    pick (Plain l) = [l]
    pick (Split player secret shared) =
      let l = if me == -1 || player == me then secret else shared
      in [l | not (T.null l)]
