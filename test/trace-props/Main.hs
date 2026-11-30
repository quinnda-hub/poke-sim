{-# LANGUAGE OverloadedStrings #-}
-- | Properties of the trace library: the channels cut out of a log ("Trace.Channel"), and trace formats v2 and v3
-- ("Trace", "Trace.V2"). They need no recorded trace, only generated ones.
--
-- Environment: @POKESIM_TIER@ = @fast@ (100 tests per property) or @long@ (2000; the default).
module Main (main) where

import Control.Monad (unless)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson (Value (..))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Scientific (fromFloatDigits)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Environment (lookupEnv)
import System.Exit (die, exitFailure)

import Trace
import Trace.Channel
import Trace.V2

main :: IO ()
main = do
  tier <- lookupEnv "POKESIM_TIER" >>= \t -> case t of
    Nothing -> pure "long"
    Just "long" -> pure "long"
    Just "fast" -> pure "fast"
    Just o -> die ("trace-props: POKESIM_TIER must be fast or long, got " ++ show o)
  let n = if tier == "fast" then 100 else 2000 :: Int
  putStrLn ("trace-props: tier " ++ tier ++ ", " ++ show n ++ " tests per property")
  ok <- checkParallel $ Group "trace"
    [ ("each channel gets Showdown's lines of a generated log: plain lines to all, a split's secret line to its player and the omniscient channel, its shared line to the rest, empty lines skipped"
      , withTests (fromIntegral n) channelsFollowTheSplits)
    , ("a log with no split marker is the same non-empty lines in every channel", withTests (fromIntegral n) noSplitsNoSecrets)
    , ("channel extraction: the pinned cases of Showdown's regexp (a split cut short, a terminator inside a line, a player outside 1 and 2)"
      , withTests 1 pinnedChannels)
    , ("a trace with log, requests, rejected and endLog fields survives JSON, and packing as v3, and unpacking", withTests (fromIntegral n) v3RoundTrip)
    , ("a trace without those fields is still written as v2, and survives packing", withTests (fromIntegral n) v2RoundTrip)
    , ("a JSON trace with a malformed new field is refused, naming the path", withTests 1 refusals)
    ]
  unless ok exitFailure

-- ---------------------------------------------------------------------------
-- Channels

-- | One thing in a generated log: its lines.
data Item
  = PlainItem Text
  | EmptyItem
  | SplitItem Int Text Text
  deriving (Show)

itemLines :: Item -> [Text]
itemLines (PlainItem t) = [t]
itemLines EmptyItem = [""]
itemLines (SplitItem p s h) = ["|split|p" <> T.pack (show p), s, h]

-- | What Showdown's regexp gives a channel for one item.
expectedFor :: Channel -> Item -> [Text]
expectedFor _ (PlainItem t) = [t]
expectedFor _ EmptyItem = []
expectedFor c (SplitItem p s h) =
  let seesSecret = c == Omniscient || (c == Player1 && p == 1) || (c == Player2 && p == 2)
      l = if seesSecret then s else h
  in [l | not (T.null l)]

-- | A line with no terminator; may be empty.
genLine :: Gen Text
genLine = Gen.choice
  [ pure ""
  , Gen.text (Range.linear 1 14) (Gen.element ("abcXYZ019 |:-[]/," :: String))
  , Gen.element ["|split|p1", "|split|p2", "|move|p1a: A|Tackle|p2a: B", "|-damage|p2a: B|50/100", "|"]
  ]

-- | A line that is not a split marker and not empty.
genPlain :: Gen Text
genPlain = Gen.filter (\t -> not (T.null t) && not ("|split|p" `T.isPrefixOf` t)) genLine

genItem :: Gen Item
genItem = Gen.frequency
  [ (6, PlainItem <$> genPlain)
  , (1, pure EmptyItem)
  , (4, SplitItem <$> Gen.element [1, 2, 3, 4] <*> genLine <*> genLine)
  ]

channelsFollowTheSplits :: Property
channelsFollowTheSplits = property $ do
  items <- forAll (Gen.list (Range.linear 0 30) genItem)
  let lg = concatMap itemLines items
  mapM_ (\c -> extractChannel c lg === concatMap (expectedFor c) items) allChannels

noSplitsNoSecrets :: Property
noSplitsNoSecrets = property $ do
  lg <- forAll (Gen.list (Range.linear 0 30) (Gen.choice [genPlain, pure ""]))
  let nonEmpty = filter (not . T.null) lg
  mapM_ (\c -> extractChannel c lg === nonEmpty) allChannels

-- | Cases worked out from the regexp @/^\|split\|p([1234])\n(.*)\n(.*)|.+/gm@ by hand.
pinnedChannels :: Property
pinnedChannels = property $ do
  -- a split with its shared line missing at the end of the log is not a split: the marker is a plain line
  extractChannel Player1 ["|split|p1", "secret"] === ["|split|p1", "secret"]
  -- the shared line may be the empty end of the text
  extractChannel Player1 ["|split|p1", "secret", ""] === ["secret"]
  extractChannel Spectator ["|split|p1", "secret", ""] === []
  -- a terminator that `.` does not match ends a line
  extractChannel Omniscient ["a\rb"] === ["a", "b"]
  extractChannel Omniscient ["a\x2028\&b\x2029\&c"] === ["a", "b", "c"]
  -- the secret line must hold no such terminator, or the marker falls back to a plain line
  extractChannel Omniscient ["|split|p2", "x\ry", "z"] === ["|split|p2", "x", "y", "z"]
  -- players 3 and 4 get no channel of their own here: everyone but the omniscient channel sees the shared line
  extractChannel Omniscient ["|split|p3", "s", "h"] === ["s"]
  extractChannel Player1 ["|split|p3", "s", "h"] === ["h"]
  extractChannel Player2 ["|split|p4", "s", "h"] === ["h"]
  -- a marker for a player that does not exist is a plain line
  extractChannel Omniscient ["|split|p5", "a", "b"] === ["|split|p5", "a", "b"]
  -- the line after a split starts afresh
  extractChannel Player2 ["|split|p1", "s", "h", "|split|p2", "s2", "h2"] === ["h", "s2"]

-- ---------------------------------------------------------------------------
-- Trace formats

genSmallText :: Gen Text
genSmallText = Gen.text (Range.linear 0 10) Gen.unicode

genKey :: Gen Text
genKey = Gen.element ["rqid", "active", "side", "moves", "id", "hp", "ident", "details", "condition", "trapped", "update"]

-- | A JSON value of the kinds a request holds, and a few it does not (non-integers, big integers).
genValue :: Int -> Gen Value
genValue depth = Gen.frequency $
  [ (2, pure Null)
  , (2, Bool <$> Gen.bool)
  , (4, Number . fromIntegral <$> Gen.int (Range.linearFrom 0 (-100000) 100000))
  , (1, Number . fromIntegral <$> Gen.int (Range.constantFrom 0 minBound maxBound))
  , (1, Number . fromFloatDigits <$> Gen.double (Range.linearFracFrom 0 (-1000) 1000))
  , (1, pure (Number 1.0e40))
  , (4, String <$> genSmallText)
  ] ++
  [ x
  | depth > 0
  , x <- [ (2, Array . V.fromList <$> Gen.list (Range.linear 0 4) (genValue (depth - 1)))
         , (3, Object . KM.fromList <$> Gen.list (Range.linear 0 4) ((,) . K.fromText <$> genKey <*> genValue (depth - 1))) ]
  ]

genRequestObject :: Gen Value
genRequestObject = Object . KM.fromList <$> Gen.list (Range.linear 0 5) ((,) . K.fromText <$> genKey <*> genValue 3)

genRequest :: Gen Value
genRequest = Gen.frequency [(1, pure Null), (5, genRequestObject)]

genLateEdit :: Gen LateEdit
genLateEdit = LateEdit <$> Gen.int (Range.linear 0 200) <*> genLogLine

genRejected :: Gen Rejected
genRejected = Rejected <$> Gen.element ["p1", "p2"] <*> genSmallText <*> Gen.maybe genSmallText <*> genRequestObject

-- | A line from a small vocabulary, so that the string table is exercised (lines repeat), or arbitrary text.
genLogLine :: Gen Text
genLogLine = Gen.choice [Gen.element ["|", "|turn|1", "|move|p1a: A|Tackle|p2a: B", "|split|p1", "|-damage|p2a: B|50/100"], genSmallText]

genLog :: Gen [Text]
genLog = Gen.list (Range.linear 0 12) genLogLine

monSnap :: Int -> MonSnap
monSnap o = MonSnap
  { mOrig = o, mSpecies = "pikachu", mLevel = 100, mGender = "M", mHp = 100, mMaxHp = 200, mStatus = "", mStatusState = M.empty
  , mFainted = False, mActive = o == 0, mStats = StatsSnap 1 2 3 4 5, mBoosts = BoostsSnap 0 0 0 0 0 0 0, mSpeed = 50, mTypes = ["Electric"]
  , mTeraType = "Electric", mTerastallized = "", mAbility = "static", mItem = "", mMoves = [MoveSnap "thunderbolt" 24 24 False]
  , mVolatiles = M.empty }

-- | A snapshot, so that the deltas between steps have something to share.
genSnap :: Gen Snap
genSnap = do
  turn <- Gen.int (Range.linear 0 40)
  n1 <- Gen.int (Range.linear 0 3)
  n2 <- Gen.int (Range.linear 0 3)
  pure emptySnap
    { snTurn = turn
    , snP1 = (snP1 emptySnap) {ssId = "p1", ssMons = map monSnap [0 .. n1 - 1]}
    , snP2 = (snP2 emptySnap) {ssId = "p2", ssMons = map monSnap [0 .. n2 - 1]}
    }

genStep :: Bool -> Gen Step
genStep withView = do
  draws <- Gen.list (Range.linear 0 3) (TDraw 0 <$> Gen.int (Range.linear 1 100) <*> pure 0)
  st <- genSnap
  legal <- (,) <$> Gen.list (Range.linear 0 3) genSmallText <*> Gen.list (Range.linear 0 3) genSmallText
  chosen <- (,) <$> Gen.maybe genSmallText <*> Gen.maybe genSmallText
  lg <- if withView then Gen.maybe genLog else pure Nothing
  rq <- if withView then Gen.maybe ((,) <$> genRequest <*> genRequest) else pure Nothing
  rj <- if withView then Gen.maybe (Gen.list (Range.linear 0 3) genRejected) else pure Nothing
  le <- if withView then Gen.maybe (Gen.list (Range.linear 0 3) genLateEdit) else pure Nothing
  pure (Step draws st legal chosen lg rq rj le)

genTrace :: Bool -> Gen Trace
genTrace withView = do
  steps <- Gen.list (Range.linear 0 5) (genStep withView)
  tera <- Gen.maybe Gen.bool
  endLog <- if withView then Gen.maybe genLog else pure Nothing
  teams <- genRequestObject
  fin <- genSnap
  fd <- Gen.list (Range.linear 0 3) (TDraw 0 <$> Gen.int (Range.linear 1 100) <*> pure 0)
  pure Trace
    { trVersion = if withView then 2 else 1, trShowdownVersion = "0.11.11", trFormat = "gen9ou", trSeed = "gen5,0001000200030004"
    , trPolicySeed = 1, trTera = tera, trTruncated = False, trTeams = teams, trSteps = steps, trFinalDraws = fd, trFinal = fin
    , trEndLog = endLog }

hasView :: Trace -> Bool
hasView t = trEndLog t /= Nothing || any (\s -> stLog s /= Nothing || stRequests s /= Nothing || stRejected s /= Nothing || stLateEdits s /= Nothing) (trSteps t)

-- | The version byte of a packed file.
versionByte :: BL.ByteString -> Int
versionByte b = fromIntegral (BL.index b 4)

v3RoundTrip :: Property
v3RoundTrip = property $ do
  t <- forAll (genTrace True)
  -- as JSON: the model rebuilds the JSON it was read from
  fromV1 (toV1 t) === Right t
  fmap toV1 (fromV1 (toV1 t)) === Right (toV1 t)
  -- as a file: the version says whether the new fields are there, and nothing is lost
  let bytes = encodeV2 t
  versionByte bytes === (if hasView t then 3 else 2)
  decodeV2 bytes === Right t
  fmap toV1 (decodeV2 bytes) === Right (toV1 t)

v2RoundTrip :: Property
v2RoundTrip = property $ do
  t <- forAll (genTrace False)
  let bytes = encodeV2 t
  versionByte bytes === 2
  decodeV2 bytes === Right t
  fmap toV1 (decodeV2 bytes) === Right (toV1 t)

-- | A minimal trace as JSON, to damage.
refusals :: Property
refusals = property $ do
  base <- forAll (Gen.constant (toV1 (Trace 2 "v" "gen9ou" "s" 1 Nothing False (Object KM.empty) [Step [] emptySnap ([], []) (Nothing, Nothing) (Just []) (Just (Null, Null)) (Just []) (Just [])] [] emptySnap (Just []))))
  fmap toV1 (fromV1 base) === Right base
  let withStep k v = case base of
        Object o | Just (Array ss) <- KM.lookup "steps" o, [Object s] <- V.toList ss ->
          Object (KM.insert "steps" (Array (V.singleton (Object (KM.insert k v s)))) o)
        _ -> base
      refused v frag = case fromV1 v of
        Left e -> assert (frag `T.isInfixOf` T.pack e)
        Right _ -> failure
  refused (withStep "log" (String "x")) "trace.steps[0].log"
  refused (withStep "log" (Array (V.fromList [Number 1]))) "trace.steps[0].log[0]"
  refused (withStep "requests" (Array (V.fromList [Null]))) "trace.steps[0].requests"
  refused (withStep "requests" (Array (V.fromList [Null, String "x"]))) "trace.steps[0].requests[1]"
  refused (withStep "rejected" (Array (V.fromList [Object KM.empty]))) "trace.steps[0].rejected[0].player: missing key"
  refused (withStep "rejected" (Array (V.fromList [Object (KM.fromList [("player", String "p3"), ("choice", String "x"), ("error", Null), ("request", Object KM.empty)])]))) "p1 or p2"
  refused (withStep "lateEdits" (Array (V.fromList [Object KM.empty]))) "trace.steps[0].lateEdits[0].line: missing key"
  refused (withStep "logs" (Array V.empty)) "unexpected key"
  refused (case base of Object o -> Object (KM.insert "endlog" (Array V.empty) o); _ -> base) "unexpected key"
