{-# LANGUAGE OverloadedStrings #-}
-- | The parity test's check of what the protocol tells each player (the per-player view slice): the battle log lines
-- of each channel and each player's request, against what the engine renders.
--
-- A trace that carries a @log@ and @requests@ (trace format v3) gives, at every decision point, the omniscient log lines
-- since the previous decision point and each side's request. 'expectedView' cuts the four channels out of the log with
-- "Trace.Channel" (Showdown's own extraction); 'compareView' sets them against the engine's side ('ViewActual').
--
-- Inside the per-player view stack the comparison is staged: it takes a set of /claimed/ message kinds and compares
-- only the lines of a claimed kind (the word after the first @|@: @move@, @-damage@, ...; @request@ stands for the
-- requests), so a phase of the stack checks exactly the kinds its engine emits. The last phase of the stack deletes the set
-- and compares every line.
module ViewCheck
  ( Claimed
  , claimedKinds
  , claimedVF
  , lineKind
  , ViewExpected (..)
  , expectedView
  , ViewActual (..)
  , noView
  , compareView
  , ViewCount (..)
  , countView
  , showViewCount
  ) where

import Data.Aeson (Value (..), encode)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.List (intercalate)
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Trace
import Trace.Channel

-- | The message kinds compared.
type Claimed = Set.Set Text

-- | Lane v-f: the requests (@request@: both players' requests at every decision point, and after each rejected choice) and the rejected choices' @|error|@ lines
-- (@error@). Neither is a line of the battle log: they are what Showdown sends a side alone (@sideupdate@).
claimedVF :: Claimed
claimedVF = Set.fromList ["request", "error"]

-- | The kinds the engine emits and the parity test therefore compares (lane A4, the battle frame): the blank line (kind @""@), the header
-- and team preview lines, the turn structure, switching, moves (every @|move|@ line and the edits Showdown makes to it), HP changes and faints.
-- A claimed kind is compared on every line of that kind, whatever adds it.
claimedKinds :: Claimed
claimedKinds = claimedVA <> claimedVB <> claimedVC <> claimedVD <> claimedVE <> claimedVF

-- | Lane A4's kinds (see 'claimedKinds').
claimedVA :: Claimed
claimedVA = Set.fromList
  [ "", "t:", "gametype", "player", "teamsize", "gen", "tier", "rated", "rule", "clearpoke", "poke", "teampreview", "start", "turn", "upkeep"
  , "win", "tie", "switch", "drag", "move", "-damage", "-heal", "-sethp", "faint"
  ]

-- | Lane v-b's kinds, the outcomes of moves: why a Pokemon cannot move, misses, critical hits, type effectiveness, immunity, failure and
-- blocking, hit counts, OHKO and nothing-happened lines, charging and recharging, and the animation of a move that is not the move line.
claimedVB :: Claimed
claimedVB = Set.fromList
  [ "cant", "-miss", "-crit", "-supereffective", "-resisted", "-immune", "-fail", "-block", "-hitcount", "-ohko", "-nothing", "-prepare"
  , "-mustrecharge", "-anim"
  ]

-- | Lane v-c's kinds, stages and conditions: every stage change (@-boost@ and its family), status and volatile condition line, from any source.
claimedVC :: Claimed
claimedVC = Set.fromList
  [ "-boost", "-unboost", "-setboost", "-swapboost", "-copyboost", "-clearboost", "-clearallboost", "-clearpositiveboost", "-clearnegativeboost", "-invertboost"
  , "-status", "-curestatus", "-start", "-end"
  ]

-- | Lane v-d's kinds, the field and the activations: side and field conditions starting and ending, the weather, what lasts a turn or a
-- move, and the activations of moves, abilities and items.
claimedVD :: Claimed
claimedVD = Set.fromList
  [ "-sidestart", "-sideend", "-swapsideconditions", "-fieldstart", "-fieldend", "-fieldactivate", "-weather", "-singleturn", "-singlemove"
  , "-activate"
  ]

-- | Lane v-e's kinds, items, abilities, formes and text: an item given, used up or taken, an ability announced, changed or ended, Transform, forme and
-- details changes, Illusion ending, Terastallization, and the hints and messages the sim adds. @message@ and @bigerror@ (the turn limit's lines) are
-- the server-style lines the sim adds when a battle reaches turn 500 and 1000.
claimedVE :: Claimed
claimedVE = Set.fromList
  [ "-item", "-enditem", "-ability", "-endability", "-transform", "-formechange", "detailschange", "replace", "-terastallize", "-hint", "-message"
  , "message", "bigerror"
  ]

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

-- | Compare the lines of the claimed kinds, channel by channel, then the requests when @request@ is claimed. The
-- label (the trace and the step) opens the failure message, which names the channel, the first differing line and both
-- versions. With no claimed kind it compares nothing.
compareView :: Claimed -> String -> ViewExpected -> ViewActual -> Either String ()
compareView claimed label ex ac = mapM_ channel allChannels >> requests
  where
    kept = filter ((`Set.member` claimed) . lineKind)
    channel c = case firstDifference (kept (veLines ex c)) (kept (vaLines ac c)) of
      Nothing -> Right ()
      Just (i, e, a) ->
        Left (label ++ ": channel " ++ channelName c ++ ", line " ++ show i ++ " of the claimed kinds differs\n      expected " ++ shown e
          ++ "\n      engine   " ++ shown a)
    shown = maybe "(no line)" (show . T.unpack)
    requests
      | "request" `Set.member` claimed, Just (e1, e2) <- veRequests ex = do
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
  }

instance Semigroup ViewCount where
  ViewCount a b c d e f g <> ViewCount a' b' c' d' e' f' g' =
    ViewCount (a + a') (zipLong b b') (c + c') (d + d') (e + e') (f + f') (g + g')
    where
      zipLong (x : xs) (y : ys) = x + y : zipLong xs ys
      zipLong xs [] = xs
      zipLong [] ys = ys

instance Monoid ViewCount where
  mempty = ViewCount 0 [] 0 0 0 0 0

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
           }
    ending = mempty {vcLines = [length (extractChannel c (maybe [] id (trEndLog t))) | c <- allChannels]}
    forceCount c = sum (vcLines c) `seq` c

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
