{-# LANGUAGE ScopedTypeVariables, OverloadedStrings #-}
-- | The C ABI of the engine as plain Haskell functions (include/pokesim.h is the contract; docs/ffi.md the description).
-- The exports themselves are in the shared library's one module, @PokeSim.Export@, each a call into the @ps*@ functions
-- here, so that another library can link this module into its own shared object with exports of its own.
--
-- Three layers:
--
-- * 'Cell', the value a battle handle holds, and pure functions over it ('newCell', 'stepChoices', 'stepActions',
--   'offeredMask', 'logText', ...): what the properties check against the engine;
-- * 'psStep' and the other @ps*@ functions: the C ABI over 'StablePtr's and raw buffers. Each catches every exception, keeps it
--   for 'psLastError' and returns 'psErrInternal', and leaves the handle as it was;
-- * the handle: an 'IORef' of a 'Cell', so a fork is a copy of one immutable value.
--
-- Only the public modules "Engine" and "Engine.Snapshot" are used.
module PokeSim.FFI
  ( -- * Status codes and the action space
    psOk, psRejectedP1, psRejectedP2
  , psDamageNone, psDamageImmune, psDamageUnsupported, psDamageInvalid, psDamageOkStandIn
  , psErrIllegal, psErrFinished, psErrMissing, psErrUnexpected, psErrArg, psErrParse, psErrReadOnly, psErrInternal
  , numActions
  , actionChoice
  , choiceAction
  , maskOf
    -- * The value a battle handle holds
  , Cell (..)
  , Pending (..)
  , BattleRef
  , newCell
  , viewCell
  , stepChoices
  , stepActions
  , stepTeamOrders
  , setLogging
  , reseed
  , offeredMask
  , legalMask
  , damageOf
  , damageBuffer
  , batchCell
  , batchRow
  , requestSummary
  , requestJsonBytes
  , channelOf
  , visibleMsgs
  , logText
  , logBinary
  , rejectionLine
    -- * The protocol parser
  , ParserCell (..)
  , ParserRef
  , newParserCell
  , parserFeed
    -- * The C ABI
  , psLastError
  , psDexLoad
  , psTeamParse
  , psBattleNew
  , psBattleFromView
  , psBattleFromViewSeeded
  , psBattleFork
  , psBattleReseed
  , psBattleSetLogging
  , psBattleSetTime
  , psRequest
  , psRequestJson
  , psOfferedMask
  , psLegalMask
  , psDamage
  , psDamageBatch
  , psBattleSnapshot
  , psDexTable
  , psDexName
  , psStep
  , psStepTeam
  , psStepMany
  , psRequestMany
  , psOfferedMaskMany
  , psLegalMaskMany
  , psLogText
  , psLogBinary
  , psLogClear
  , psMsgSchema
  , psBattleDebug
  , psParserNew
  , psParserFeed
  , psParserFork
  , psParserFree
  , psDexFree
  , psTeamFree
  , psBattleFree
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (SomeException, catch, evaluate, try)
import Control.Monad (forM_, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as BU
import Data.Int (Int32, Int64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Strict as SV
import Data.Word (Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CSize (..))
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.StablePtr (StablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (Storable, peekElemOff, poke, pokeElemOff)
import qualified Data.Vector.Unboxed as U
import System.IO.Unsafe (unsafePerformIO)
import System.Random.SplitMix (SMGen, mkSMGen)

import Engine
import Engine.Snapshot (Table (..), dexName, dexTables, snapshotWords, tableOfKind, writeSnapshot)

import PokeSim.FFI.Wire (encodeMsgs, msgSchema)

-- ---------------------------------------------------------------------------
-- Status codes and the action space

psOk, psRejectedP1, psRejectedP2, psErrIllegal, psErrFinished, psErrMissing, psErrUnexpected, psErrArg, psErrParse, psErrReadOnly, psErrInternal :: Int32
psOk = 0
psRejectedP1 = 1
psRejectedP2 = 2
psErrIllegal = -1
psErrFinished = -2
psErrMissing = -3
psErrUnexpected = -4
psErrArg = -5
psErrParse = -6
psErrReadOnly = -7
psErrInternal = -100

-- | The statuses of @ps_damage@ besides 'psOk' (rolls written): not errors, so the battle is as it was and the call is made again with another question.
-- @ps_damage_batch@ writes them in its rows, with 'psOk' and 'psDamageOkStandIn' for a row with damage.
psDamageNone, psDamageImmune, psDamageUnsupported, psDamageInvalid, psDamageOkStandIn :: Int32
psDamageNone = 3
psDamageImmune = 4
psDamageUnsupported = 5
psDamageInvalid = 6
psDamageOkStandIn = 7

-- | @PS_NUM_ACTIONS@: moves 1-4 (0-3), the same with Terastallization (4-7), switches 1-6 (8-13).
numActions :: Int
numActions = 14

-- | The choice of an action index, as "Engine.Choice" defines it.
actionChoice :: Int -> Maybe Choice
actionChoice i
  | i >= 0 && i <= 3 = Just (Move (i + 1))
  | i >= 4 && i <= 7 = Just (MoveTera (i - 3))
  | i >= 8 && i <= 13 = Just (Switch (i - 7))
  | otherwise = Nothing

-- | The action index of a choice; 'Nothing' for the choices outside the action space (team preview, the @testfight@ probe).
choiceAction :: Choice -> Maybe Int
choiceAction c = case c of
  Move i | i >= 1 && i <= 4 -> Just (i - 1)
  MoveTera i | i >= 1 && i <= 4 -> Just (i + 3)
  Switch i | i >= 1 && i <= 6 -> Just (i + 7)
  _ -> Nothing

-- | The mask of a list of choices: byte @i@ is 1 when action @i@ is among them.
maskOf :: [Choice] -> [Word8]
maskOf cs = [if i `elem` idxs then 1 else 0 | i <- [0 .. numActions - 1]]
  where idxs = [i | Just i <- map choiceAction cs]

-- ---------------------------------------------------------------------------
-- The cell

-- | One pending log entry: a message and the player it is for, if only one player's channel (and the omniscient one) shows it.
data Pending = Pending
  { pFor :: !(Maybe Player)
  , pMsg :: !Msg
  }
  deriving (Eq, Show)

-- | What a battle handle holds. Immutable: forking a handle copies it.
data Cell = Cell
  { cDex :: !Dex
  , cRoster :: !Roster
  , cBattle :: !Battle
  , cGen :: !SMGen
  , cLog :: !Bool
  , cTime :: !Int64
  -- ^ the value of the @|t:|@ lines of later steps
  , cPending :: ![Pending]
  -- ^ newest first
  , cReadOnly :: !Bool
  -- ^ a battle built from a description ('psBattleFromView'): it answers every read and refuses to step (a fork of it is one too)
  }

-- | A battle handle.
type BattleRef = IORef Cell

-- | A battle at team preview. Its creation messages (the header, the players, the team sizes, the preview) are pending, whether
-- logging is on or not; 'setLogging' off drops them.
newCell :: Dex -> Team -> Team -> Word64 -> T.Text -> T.Text -> Cell
newCell dx t1 t2 seed n1 n2 = case runSample (mkSMGen seed) (runLogged (const 0) (newBattle dx gen9ou t1 t2)) of
  ((b, msgs), g) -> Cell
    { cDex = dx
    , cRoster = mkRoster dx gen9ou (PlayerInfo n1 "" "", t1) (PlayerInfo n2 "" "", t2)
    , cBattle = b
    , cGen = g
    , cLog = False
    , cTime = 0
    , cPending = foldl' (\acc m -> Pending Nothing m : acc) [] msgs
    , cReadOnly = False
    }

-- | A battle built from a description ('buildBattle'): its roster is the one of the teams the description gave, it has no log, and it refuses to step ('viewCellSeeded' is the one
-- that steps).
viewCell :: Dex -> (Team, Team) -> Battle -> Cell
viewCell dx (t1, t2) b = Cell
  { cDex = dx
  , cRoster = mkRoster dx gen9ou (PlayerInfo "P1" "" "", t1) (PlayerInfo "P2" "" "", t2)
  , cBattle = b
  , cGen = mkSMGen 0
  , cLog = False
  , cTime = 0
  , cPending = []
  , cReadOnly = True
  }

-- | A battle built from a description that can be played forward: 'viewCell' with the generator seeded as 'newCell' seeds its own, and the handle not read-only.
viewCellSeeded :: Dex -> (Team, Team) -> Battle -> Word64 -> Cell
viewCellSeeded dx teams b seed = (viewCell dx teams b) {cGen = mkSMGen seed, cReadOnly = False}

-- | Force what a step built: the battle, the generator, and every pending entry (an engine bug that the lazy parts of it would
-- hide until a read must surface at the call that made it, where it is caught).
forceCell :: Cell -> IO Cell
forceCell c = do
  _ <- evaluate (length (cPending c))
  mapM_ (evaluate . pMsg) (cPending c)
  evaluate c

-- | Turn the log on (it logs from the next step) or off (the pending entries are dropped).
setLogging :: Bool -> Cell -> Cell
setLogging on c = if on then c {cLog = True} else c {cLog = False, cPending = []}

-- | Replace the generator.
reseed :: Word64 -> Cell -> Cell
reseed seed c = c {cGen = mkSMGen seed}

-- | The error line of a rejection, in the player's channel: @|error|[Unavailable choice] ...@ as an 'MServer' message.
rejectionLine :: Cell -> Rejection -> [Pending]
rejectionLine c rej = case rejError rej of
  Nothing -> []
  Just e ->
    let line = renderChoiceError (cRoster c) (cDex c) (rejPlayer rej) e
    in [Pending (Just (rejPlayer rej)) (MServer "error" [maybe line id (T.stripPrefix "|error|" line)])]

-- | Step with the choices of the two sides. A 'Left' is an error that leaves the cell as it was: the status code and the message.
-- The 'Right' is the status ('psOk', or 'psRejectedP1' / 'psRejectedP2' when that side's choice was offered but not accepted)
-- and the new cell. A rejection draws nothing, changes the battle only by that side's request, and logs the error line for that
-- side; the other side's choice is not stored (the caller sends both again).
stepChoices :: Cell -> (Maybe Choice, Maybe Choice) -> Either (Int32, String) (Int32, Cell)
stepChoices c _ | cReadOnly c = Left (psErrReadOnly, "step: the battle was built from a description and cannot be stepped")
stepChoices c cs = case outcome of
  Right b' -> Right (psOk, c {cBattle = b', cGen = g', cPending = if cLog c then push (map (Pending Nothing) msgs) else cPending c})
  Left (ChoiceRejected rej) ->
    Right ( if rejPlayer rej == P1 then psRejectedP1 else psRejectedP2
          , c {cBattle = rejBattle rej, cPending = if cLog c then push (rejectionLine c rej) else cPending c} )
  Left BattleFinished -> Left (psErrFinished, "step: the battle is over")
  Left (MissingChoice p) -> Left (psErrMissing, "step: " ++ show p ++ " must choose and gave no action")
  Left (IllegalChoice p ch) -> Left (psErrIllegal, "step: " ++ show ch ++ " is not offered to " ++ show p)
  Left (UnexpectedChoice p ch) -> Left (psErrUnexpected, "step: " ++ show p ++ " is not asked but gave " ++ show ch)
  where
    dx = cDex c
    b = cBattle c
    push new = foldl' (flip (:)) (cPending c) new
    (outcome, msgs, g')
      | cLog c = case runSample (cGen c) (runLogged (const (fromIntegral (cTime c))) (step dx b cs)) of ((r, ms), g) -> (r, ms, g)
      | otherwise = case runSample (cGen c) (step dx b cs) of (r, g) -> (r, [], g)

-- | An action index for 'stepChoices': -1 is no choice, 0-13 the action space; anything else is a bad argument.
decodeAction :: Int32 -> Maybe (Maybe Choice)
decodeAction a
  | a == -1 = Just Nothing
  | otherwise = Just <$> actionChoice (fromIntegral a)

-- | 'stepChoices' by action indices.
stepActions :: Cell -> Int32 -> Int32 -> Either (Int32, String) (Int32, Cell)
stepActions c a1 a2 = case (decodeAction a1, decodeAction a2) of
  (Just x, Just y) -> stepChoices c (x, y)
  _ -> Left (psErrArg, "step: action out of range (" ++ show a1 ++ ", " ++ show a2 ++ ")")

-- | 'stepChoices' with each side's team preview order (1-based); an empty order is no choice.
stepTeamOrders :: Cell -> [Int] -> [Int] -> Either (Int32, String) (Int32, Cell)
stepTeamOrders c o1 o2 = stepChoices c (order o1, order o2)
  where order xs = if null xs then Nothing else Just (Team xs)

-- ---------------------------------------------------------------------------
-- Reading a cell

playerOf :: Int32 -> Maybe Player
playerOf 1 = Just P1
playerOf 2 = Just P2
playerOf _ = Nothing

-- | The mask of what the player's request offers.
offeredMask :: Cell -> Player -> [Word8]
offeredMask c p = maskOf (offeredChoices (requestView (cDex c) (cBattle c) p))

-- | The mask of what the engine accepts.
legalMask :: Cell -> Player -> [Word8]
legalMask c p = maskOf (legalChoices (cBattle c) p)

-- | The damage query ('damageQuery') of a move slot (0-3) of a player's active Pokemon, with or without Terastallizing first.
damageOf :: Cell -> Player -> Int -> Bool -> DamageResult
damageOf c = damageQuery (cDex c) (cBattle c)

-- | The status of a damage answer, the 34 integers of @ps_damage@'s buffer (16 rolls, 16 critical-hit rolls or -1 each when no critical hit can happen, the critical
-- chance's numerator and denominator; all zero but for 'psOk'), and the reason that 'psDamageUnsupported' and 'psDamageInvalid' carry.
damageBuffer :: DamageResult -> (Int32, [Int32], String)
damageBuffer r = case r of
  DamageRolls rs cs (n, d) -> (psOk, map fromIntegral rs ++ maybe (replicate 16 (-1)) (map fromIntegral) cs ++ [fromIntegral n, fromIntegral d], "")
  DamageNone -> (psDamageNone, zeros, "")
  DamageImmune -> (psDamageImmune, zeros, "")
  DamageUnsupported why -> (psDamageUnsupported, zeros, "ps_damage: unsupported: " ++ T.unpack why)
  DamageInvalid why -> (psDamageInvalid, zeros, "ps_damage: invalid: " ++ T.unpack why)
  where zeros = replicate 34 0

-- | The cell of a row of @ps_damage_batch@'s @cells@ (player, attacker's team index, move slot, tera, defender's team index). A player other than 1 or 2 and a Terastallization
-- flag other than 0 and 1 make a cell that no Pokemon has (a team index of -1), which the batch answers 'psDamageInvalid'.
batchCell :: [Int32] -> DamageCell
batchCell row = case row of
  [pl, a, sl, t, d] -> batchCellOf pl a sl t d
  _ -> DamageCell P1 (-1) 0 False 0

-- | 'batchCell' of the five integers of a row, which the wrapper reads straight from the caller's array.
batchCellOf :: Int32 -> Int32 -> Int32 -> Int32 -> Int32 -> DamageCell
batchCellOf pl a sl t d = case (playerOf pl, t) of
  (Just p, 0) -> DamageCell p (fromIntegral a) (fromIntegral sl) False (fromIntegral d)
  (Just p, 1) -> DamageCell p (fromIntegral a) (fromIntegral sl) True (fromIntegral d)
  (Just p, _) -> DamageCell p (-1) (fromIntegral sl) False (fromIntegral d)
  (Nothing, _) -> DamageCell P1 (-1) (fromIntegral sl) False (fromIntegral d)

-- | The row of @ps_damage_batch@'s @out@ for an answer: status, the greatest and the least damage of the 16 rolls.
batchRow :: BatchResult -> [Int32]
batchRow (BatchResult st hi lo) = [batchCode st, fromIntegral hi, fromIntegral lo]

-- | The status code of a row of @ps_damage_batch@'s @out@.
batchCode :: BatchStatus -> Int32
batchCode st = case st of
  BatchOk -> psOk
  BatchStandIn -> psDamageOkStandIn
  BatchNone -> psDamageNone
  BatchImmune -> psDamageImmune
  BatchUnsupported -> psDamageUnsupported
  BatchInvalid -> psDamageInvalid

-- | Kind (0 preview, 1 move, 2 switch, 3 finished), p1 asked, p2 asked, winner (0 none, 1 p1, 2 p2, 3 tie).
requestSummary :: Cell -> [Int32]
requestSummary c = case request (cBattle c) of
  Awaiting k a1 a2 -> [case k of TeamPreview -> 0; MoveRequest -> 1; SwitchRequest -> 2, flag a1, flag a2, 0]
  Finished w -> [3, 0, 0, case w of Winner P1 -> 1; Winner P2 -> 2; Tie -> 3]
  where flag x = if x then 1 else 0

-- | The player's request as Showdown's JSON (@null@ once the battle is over).
requestJsonBytes :: Cell -> Player -> BS.ByteString
requestJsonBytes c p = BL.toStrict (A.encode (renderRequest (cRoster c) (cDex c) (requestView (cDex c) (cBattle c) p)))

-- | The channel of an index: 0 omniscient, 1 spectator, 2 player 1, 3 player 2.
channelOf :: Int32 -> Maybe Channel
channelOf i = case i of
  0 -> Just Omniscient
  1 -> Just Spectator
  2 -> Just (ForPlayer P1)
  3 -> Just (ForPlayer P2)
  _ -> Nothing

-- | The pending messages as a channel sees them, oldest first.
visibleMsgs :: Cell -> Channel -> [Msg]
visibleMsgs c ch = projectChannel ch [pMsg e | e <- reverse (cPending c), shown e]
  where
    shown e = case (pFor e, ch) of
      (Nothing, _) -> True
      (_, Omniscient) -> True
      (Just p, ForPlayer q) -> p == q
      (Just _, Spectator) -> False

-- | The pending messages of a channel as Showdown's lines, joined by newlines (UTF-8).
logText :: Cell -> Channel -> BS.ByteString
logText c ch = TE.encodeUtf8 (T.intercalate "\n" (map (renderMsg (cRoster c) (cDex c)) (visibleMsgs c ch)))

-- | The same messages in the binary encoding of "PokeSim.FFI.Wire".
logBinary :: Cell -> Channel -> BS.ByteString
logBinary c ch = BL.toStrict (encodeMsgs (visibleMsgs c ch))

-- ---------------------------------------------------------------------------
-- The protocol parser

-- | What a parser handle holds: the dex and the state after the lines fed so far. Immutable: forking a handle copies it.
data ParserCell = ParserCell
  { pcDex :: !Dex
  , pcState :: !ParseState
  }

-- | A parser handle.
type ParserRef = IORef ParserCell

-- | A parser of one channel's lines. A side whose team is given has the roster 'mkSideRoster' builds (its player info empty until a
-- @|player|@ line gives it); a side without one is learned from the lines (team preview's @|poke|@ lines, then nicknames at the first switch-in).
newParserCell :: Dex -> Channel -> Maybe Team -> Maybe Team -> ParserCell
newParserCell dx ch t1 t2 = ParserCell dx (newParseState ch (Roster gen9ou (side t1) (side t2)))
  where
    side = maybe (rP1 emptyRoster) (mkSideRoster dx (PlayerInfo "" "" ""))

-- | Parse the lines of a text (UTF-8, separated by @\\n@; a trailing @\\r@ and the empty lines are ignored): the messages and the state after them.
-- A line of a known kind that does not parse is a 'Left' with its 1-based line number (counting the empty lines), the line and the reason.
parserFeed :: ParserCell -> BS.ByteString -> Either String ([Msg], ParserCell)
parserFeed pc bs = go (pcState pc) (1 :: Int) [] (T.splitOn "\n" (TE.decodeUtf8With TE.lenientDecode bs))
  where
    go st _ acc [] = Right (reverse acc, pc {pcState = st})
    go st n acc (raw : rest)
      | T.null line = go st (n + 1) acc rest
      | otherwise = case parseMsg (pcDex pc) st line of
          Left e -> Left ("line " ++ show n ++ ": " ++ peReason e ++ ": " ++ T.unpack (peLine e))
          Right (m, st') -> go st' (n + 1) (m : acc) rest
      where line = fromMaybe raw (T.stripSuffix "\r" raw)

-- ---------------------------------------------------------------------------
-- The C ABI: errors

-- | The message of the last error in this process (one for the whole process, not per thread or handle).
lastErrorVar :: MVar T.Text
lastErrorVar = unsafePerformIO (newMVar "")
{-# NOINLINE lastErrorVar #-}

-- | Keep a message for 'psLastError', forced here: a message that is itself a bottom (a @show@ of a broken value) must not escape later, from
-- the read or from the handler that stores it.
setLastError :: String -> IO ()
setLastError msg = do
  t <- try (evaluate (T.pack msg))
  let kept = case t of
        Right x -> x
        Left (_ :: SomeException) -> "(the error message could not be built)"
  modifyMVar_ lastErrorVar (const (pure kept))

-- | Run an action that returns a status; an exception becomes 'psErrInternal' and the message for 'psLastError'.
guarded :: IO Int32 -> IO Int32
guarded act = (act >>= evaluate) `catch` \(e :: SomeException) -> do
  setLastError ("internal error: " ++ show e)
  pure psErrInternal

-- | Whether a @size_t@ fits an 'Int' (a larger one is a bad argument, not something to wrap).
fitsInt :: CSize -> Bool
fitsInt n = toInteger n <= toInteger (maxBound :: Int)

-- | An error status with its message.
failWith :: Int32 -> String -> IO Int32
failWith code msg = setLastError msg >> pure code

-- | Dereference a handle; NULL is a bad argument.
withHandle :: String -> StablePtr a -> (a -> IO Int32) -> IO Int32
withHandle what sp k
  | castStablePtrToPtr sp == nullPtr = failWith psErrArg (what ++ ": NULL handle")
  | otherwise = deRefStablePtr sp >>= k

-- | A handle that is only checked for NULL.
nonNull :: String -> StablePtr a -> IO Int32 -> IO Int32
nonNull what sp k
  | castStablePtrToPtr sp == nullPtr = failWith psErrArg (what ++ ": NULL handle")
  | otherwise = k

-- | Update the cell of a handle with a function that may fail; the handle is written only when it succeeds.
withCell :: StablePtr BattleRef -> (Cell -> IO (Either (Int32, String) (Int32, Cell))) -> IO Int32
withCell sp f = withHandle "battle" sp $ \ref -> do
  c <- readIORef ref
  r <- f c
  case r of
    Left (code, msg) -> failWith code msg
    Right (code, c') -> do
      c'' <- forceCell c'
      writeIORef ref c''
      pure code

-- | Read a cell.
readCell :: StablePtr BattleRef -> (Cell -> IO Int32) -> IO Int32
readCell sp f = withHandle "battle" sp (\ref -> readIORef ref >>= f)

-- | @ps_last_error@: the last message, NUL-terminated and truncated to fit.
psLastError :: Ptr Word8 -> CSize -> IO Int32
psLastError buf len
  | buf == nullPtr || len == 0 = pure psErrArg
  | otherwise = guarded $ do
      msg <- readMVar lastErrorVar
      let room = fromIntegral (min (len - 1) (fromIntegral (maxBound :: Int))) :: Int
          bs = BS.take room (TE.encodeUtf8 msg)
      putRaw bs buf
      pokeElemOff buf (BS.length bs) 0
      pure psOk

-- | Copy bytes to a buffer the caller has checked.
putRaw :: BS.ByteString -> Ptr Word8 -> IO ()
putRaw bs buf = BU.unsafeUseAsCStringLen bs (\(src, n) -> copyBytes buf (castPtr src) n)

-- | The @buf, len, needed@ convention: @needed@ is always written (the size, without the NUL of a text); the bytes (and the NUL, for
-- a text) are written only when @len@ is large enough, and otherwise the result is 'psErrArg'.
putBytes :: Bool -> BS.ByteString -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
putBytes nul bs buf len needed
  | needed == nullPtr = failWith psErrArg "buffer: NULL needed"
  | otherwise = do
      let n = BS.length bs
          total = if nul then n + 1 else n
      poke needed (fromIntegral n)
      if toInteger len < toInteger total || (buf == nullPtr && total > 0)
        then failWith psErrArg ("buffer too small: " ++ show total ++ " bytes needed, " ++ show len ++ " given")
        else do
          when (n > 0) (putRaw bs buf)
          when nul (pokeElemOff buf n 0)
          pure psOk

-- | The text of a C string (UTF-8).
peekText :: CString -> IO T.Text
peekText s = TE.decodeUtf8With TE.lenientDecode <$> BS.packCString s

-- ---------------------------------------------------------------------------
-- The C ABI: handles

psDexLoad :: CString -> Ptr (StablePtr Dex) -> IO Int32
psDexLoad dir out
  | dir == nullPtr || out == nullPtr = failWith psErrArg "ps_dex_load: NULL argument"
  | otherwise = guarded $ do
      path <- T.unpack <$> peekText dir
      r <- try (loadDex path)
      case r of
        Left (e :: IOError) -> failWith psErrArg ("ps_dex_load: " ++ show e)
        Right dx -> do
          sp <- newStablePtr dx
          poke out sp
          pure psOk

psTeamParse :: StablePtr Dex -> CString -> CSize -> Ptr (StablePtr Team) -> IO Int32
psTeamParse sdx json len out
  | json == nullPtr || out == nullPtr = failWith psErrArg "ps_team_parse: NULL argument"
  | not (fitsInt len) = failWith psErrArg "ps_team_parse: length too large"
  | otherwise = guarded $ withHandle "dex" sdx $ \dx -> do
      bs <- BS.packCStringLen (json, fromIntegral len)
      case A.eitherDecodeStrict' bs of
        Left e -> failWith psErrParse ("ps_team_parse: invalid JSON: " ++ e)
        Right v -> case parseTeam dx v of
          Left e -> failWith psErrParse ("ps_team_parse: " ++ e)
          Right t -> do
            _ <- evaluate t
            sp <- newStablePtr t
            poke out sp
            pure psOk

psBattleNew :: StablePtr Dex -> StablePtr Team -> StablePtr Team -> Word64 -> CString -> CString -> Ptr (StablePtr BattleRef) -> IO Int32
psBattleNew sdx st1 st2 seed name1 name2 out
  | out == nullPtr = failWith psErrArg "ps_battle_new: NULL out"
  | otherwise = guarded $ withHandle "dex" sdx $ \dx -> withHandle "team 1" st1 $ \t1 -> withHandle "team 2" st2 $ \t2 -> do
      n1 <- nameOr "P1" name1
      n2 <- nameOr "P2" name2
      c <- forceCell (newCell dx t1 t2 seed n1 n2)
      ref <- newIORef c
      sp <- newStablePtr ref
      poke out sp
      pure psOk
  where
    nameOr d p = if p == nullPtr then pure d else peekText p

psBattleFork :: StablePtr BattleRef -> Ptr (StablePtr BattleRef) -> IO Int32
psBattleFork sp out
  | out == nullPtr = failWith psErrArg "ps_battle_fork: NULL out"
  | otherwise = guarded $ withHandle "battle" sp $ \ref -> do
      c <- readIORef ref
      ref' <- newIORef c
      sp' <- newStablePtr ref'
      poke out sp'
      pure psOk

-- | Change a handle's cell by a total function.
modifyCell :: StablePtr BattleRef -> (Cell -> Cell) -> IO Int32
modifyCell sp f = guarded (withCell sp (\c -> pure (Right (psOk, f c))))

psBattleReseed :: StablePtr BattleRef -> Word64 -> IO Int32
psBattleReseed sp seed = modifyCell sp (reseed seed)

psBattleSetLogging :: StablePtr BattleRef -> Int32 -> IO Int32
psBattleSetLogging sp on = modifyCell sp (setLogging (on /= 0))

psBattleSetTime :: StablePtr BattleRef -> Int64 -> IO Int32
psBattleSetTime sp t = modifyCell sp (\c -> c {cTime = t})

psLogClear :: StablePtr BattleRef -> IO Int32
psLogClear sp = modifyCell sp (\c -> c {cPending = []})

-- ---------------------------------------------------------------------------
-- The C ABI: reading

-- | Write a list of values into a caller's array.
pokeList :: Storable a => Ptr a -> [a] -> IO ()
pokeList p xs = forM_ (zip [0 ..] xs) (\(i, x) -> pokeElemOff p i x)

psRequest :: StablePtr BattleRef -> Ptr Int32 -> IO Int32
psRequest sp out
  | out == nullPtr = failWith psErrArg "ps_request: NULL out"
  | otherwise = guarded $ readCell sp $ \c -> pokeList out (requestSummary c) >> pure psOk

psRequestJson :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psRequestJson sp player buf len needed = guarded $ readCell sp $ \c -> case playerOf player of
  Nothing -> failWith psErrArg ("player must be 1 or 2, got " ++ show player)
  Just p -> putBytes True (requestJsonBytes c p) buf len needed

-- | A mask function over a handle, into the caller's array.
maskCall :: (Cell -> Player -> [Word8]) -> StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32
maskCall f sp player out
  | out == nullPtr = failWith psErrArg "mask: NULL out"
  | otherwise = guarded $ readCell sp $ \c -> case playerOf player of
      Nothing -> failWith psErrArg ("player must be 1 or 2, got " ++ show player)
      Just p -> pokeList out (f c p) >> pure psOk

psOfferedMask :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32
psOfferedMask = maskCall offeredMask

psLegalMask :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32
psLegalMask = maskCall legalMask

-- | @ps_damage@: the damage a move slot of a player's active Pokemon would deal, see "Engine.DamageQuery". Writes 34 integers to @out@ only for 'psOk'; the reason of
-- 'psDamageUnsupported' and 'psDamageInvalid' is kept for 'psLastError'. A player other than 1 or 2, a slot outside 0 to 3 and a NULL @out@ are 'psErrArg'.
psDamage :: StablePtr BattleRef -> Int32 -> Int32 -> Int32 -> Ptr Int32 -> IO Int32
psDamage sp player slot tera out
  | out == nullPtr = failWith psErrArg "ps_damage: NULL out"
  | slot < 0 || slot > 3 = failWith psErrArg ("ps_damage: slot must be 0 to 3, got " ++ show slot)
  | otherwise = guarded $ readCell sp $ \c -> case playerOf player of
      Nothing -> failWith psErrArg ("player must be 1 or 2, got " ++ show player)
      Just p -> do
        (code, vals, why) <- evaluate (damageBuffer (damageOf c p (fromIntegral slot) (tera /= 0)))
        -- every value is forced before the first is written, so a value that throws leaves `out` as it was
        when (code == psOk) (evaluate (foldl' (+) 0 vals) >> pokeList out vals)
        when (code == psDamageUnsupported || code == psDamageInvalid) (setLastError why)
        pure code

-- | @ps_damage_batch@: the answers of 'damageBatch' to @n@ cells (5 integers each: see 'batchCell') into @n@ rows of 3 ('batchRow'). A team handle that is NULL leaves its side as
-- it is; a team of another size than its side has, a negative @n@, and a NULL @cells@ or @out@ with @n@ above 0 are 'psErrArg' and write nothing. A bad cell is an answer
-- ('psDamageInvalid'), not an error. Every row is computed before the first is written.
psDamageBatch :: StablePtr BattleRef -> StablePtr Team -> StablePtr Team -> Int32 -> Ptr Int32 -> Ptr Int32 -> IO Int32
psDamageBatch sp st1 st2 n cells out
  | n < 0 = failWith psErrArg ("ps_damage_batch: n must not be negative, got " ++ show n)
  | n > 0 && (cells == nullPtr || out == nullPtr) = failWith psErrArg "ps_damage_batch: NULL cells or out"
  | otherwise = guarded $ readCell sp $ \c -> do
      t1 <- optionalHandle st1
      t2 <- optionalHandle st2
      if not (damageBatchFits (cBattle c) t1 t2)
        then failWith psErrArg "ps_damage_batch: a team does not have as many sets as its side has Pokemon"
        else do
          let count = fromIntegral n :: Int
          rows <- SV.generateM count $ \i -> do
            let at j = peekElemOff cells (5 * i + j)
            batchCellOf <$> at 0 <*> at 1 <*> at 2 <*> at 3 <*> at 4
          -- the answers are strict in their elements, so every row is computed before the first is written
          answers <- evaluate (damageBatch (cDex c) (cBattle c) t1 t2 rows)
          SV.iforM_ answers $ \i (BatchResult st hi lo) -> do
            pokeElemOff out (3 * i) (batchCode st)
            pokeElemOff out (3 * i + 1) (fromIntegral hi)
            pokeElemOff out (3 * i + 2) (fromIntegral lo)
          pure psOk

-- | @ps_battle_snapshot@: the flat image of the battle ("Engine.Snapshot", include/pokesim_snapshot.h) into @n@ words at @out@, which must hold at least
-- 'snapshotWords' of them: a NULL @out@ or a smaller @n@ is 'psErrArg' and writes nothing. It reads the handle and changes nothing, for a battle that steps and for a
-- battle built from a view alike.
psBattleSnapshot :: StablePtr BattleRef -> Ptr Int32 -> Int32 -> IO Int32
psBattleSnapshot sp out n
  | out == nullPtr = failWith psErrArg "ps_battle_snapshot: NULL out"
  | fromIntegral n < snapshotWords = failWith psErrArg ("ps_battle_snapshot: " ++ show snapshotWords ++ " words needed, " ++ show n ++ " given")
  | otherwise = guarded $ readCell sp $ \c -> writeSnapshot (cDex c) (cBattle c) out >> pure psOk

-- | @ps_dex_table@: a static table of the dex (a @PS_DEX_*@ kind) as row-major int32 words. Returns the number of words the table has; writes them to @out@ only when
-- @n@ is at least that (@out@ may be NULL, with @n@ 0, to ask the size). A kind that is no table is 'psErrArg'. The tables are rebuilt by each call: ask once and keep them.
psDexTable :: StablePtr Dex -> Int32 -> Ptr Int32 -> Int32 -> IO Int32
psDexTable sdx kind out n = guarded $ withHandle "dex" sdx $ \dx -> case tableOfKind (dexTables dx) (fromIntegral kind) of
  Nothing -> failWith psErrArg ("ps_dex_table: no table of kind " ++ show kind)
  Just t -> do
    let vals = tabData t
        len = U.length vals
    if n < 0 || (len > 0 && fromIntegral n >= len && out == nullPtr)
      then failWith psErrArg "ps_dex_table: NULL out or negative n"
      else do
        when (fromIntegral n >= len) (U.iforM_ vals (pokeElemOff out))
        pure (fromIntegral len)

-- | @ps_dex_name@: the @toID@ name of an entry (a @PS_DEXNAME_*@ kind and an id) as a NUL-terminated string. Returns the length in bytes without the NUL; writes the
-- name and the NUL to @buf@ only when @n@ is at least the length plus 1. A kind that has no names or an id outside its table is 'psErrArg'.
psDexName :: StablePtr Dex -> Int32 -> Int32 -> Ptr Word8 -> Int32 -> IO Int32
psDexName sdx kind ident buf n = guarded $ withHandle "dex" sdx $ \dx -> case dexName dx (fromIntegral kind) (fromIntegral ident) of
  Nothing -> failWith psErrArg ("ps_dex_name: no entry " ++ show ident ++ " of kind " ++ show kind)
  Just name -> do
    let bs = TE.encodeUtf8 name
        len = BS.length bs
    if n < 0 || (fromIntegral n >= len + 1 && buf == nullPtr)
      then failWith psErrArg "ps_dex_name: NULL buf or negative n"
      else do
        when (fromIntegral n >= len + 1) (putRaw bs buf >> pokeElemOff buf len 0)
        pure (fromIntegral len)

-- | @ps_battle_from_view@: the battle at the move request that a description (JSON, see "Engine.World") gives, as a handle that reads and does not step. A description that
-- cannot be taken is 'psErrParse', with the reason for 'psLastError'.
psBattleFromView :: StablePtr Dex -> CString -> CSize -> Ptr (StablePtr BattleRef) -> IO Int32
psBattleFromView = fromView "ps_battle_from_view" Nothing

-- | @ps_battle_from_view_seeded@: the same description, as a handle that steps: its generator is seeded with @seed@ as @ps_battle_new@'s is. A description whose turn cannot be played on
-- ('steppableRefusal') is 'psErrParse' too.
psBattleFromViewSeeded :: StablePtr Dex -> CString -> CSize -> Word64 -> Ptr (StablePtr BattleRef) -> IO Int32
psBattleFromViewSeeded sdx json len seed = fromView "ps_battle_from_view_seeded" (Just seed) sdx json len

fromView :: String -> Maybe Word64 -> StablePtr Dex -> CString -> CSize -> Ptr (StablePtr BattleRef) -> IO Int32
fromView name seed sdx json len out
  | json == nullPtr || out == nullPtr = failWith psErrArg (name ++ ": NULL argument")
  | not (fitsInt len) = failWith psErrArg (name ++ ": length too large")
  | otherwise = guarded $ withHandle "dex" sdx $ \dx -> do
      bs <- BS.packCStringLen (json, fromIntegral len)
      let built = do
            v <- parseView dx bs
            r <- (,) v <$> buildBattle dx v
            -- (after the build, so that a description that is not valid reports its own reason first)
            forM_ (seed >> steppableRefusal v) Left
            pure r
      case built of
        Left e -> failWith psErrParse (name ++ ": " ++ T.unpack e)
        Right (v, b) -> do
          c <- forceCell (maybe (viewCell dx (viewTeams v) b) (viewCellSeeded dx (viewTeams v) b) seed)
          ref <- newIORef c
          sp <- newStablePtr ref
          poke out sp
          pure psOk

-- | A handle that may be NULL: 'Nothing' for NULL.
optionalHandle :: StablePtr a -> IO (Maybe a)
optionalHandle sp
  | castStablePtrToPtr sp == nullPtr = pure Nothing
  | otherwise = Just <$> deRefStablePtr sp

-- | A log read: the channel's index and the bytes.
logCall :: Bool -> (Cell -> Channel -> BS.ByteString) -> StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
logCall nul f sp channel buf len needed = guarded $ readCell sp $ \c -> case channelOf channel of
  Nothing -> failWith psErrArg ("channel must be 0 to 3, got " ++ show channel)
  Just ch -> do
    bs <- evaluate (f c ch)
    putBytes nul bs buf len needed

psLogText :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psLogText = logCall True logText

psLogBinary :: StablePtr BattleRef -> Int32 -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psLogBinary = logCall False logBinary

psMsgSchema :: Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psMsgSchema buf len needed = guarded $ do
  bs <- evaluate (BL.toStrict (A.encode msgSchema))
  putBytes True bs buf len needed

psBattleDebug :: StablePtr BattleRef -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psBattleDebug sp buf len needed = guarded $ readCell sp $ \c -> do
  bs <- evaluate (TE.encodeUtf8 (T.pack (show (cBattle c))))
  putBytes True bs buf len needed

-- ---------------------------------------------------------------------------
-- The C ABI: the parser

-- | @ps_parser_new@: a team handle that is NULL is a side learned from the log.
psParserNew :: StablePtr Dex -> Int32 -> StablePtr Team -> StablePtr Team -> Ptr (StablePtr ParserRef) -> IO Int32
psParserNew sdx channel st1 st2 out
  | out == nullPtr = failWith psErrArg "ps_parser_new: NULL out"
  | otherwise = guarded $ withHandle "dex" sdx $ \dx -> case channelOf channel of
      Nothing -> failWith psErrArg ("channel must be 0 to 3, got " ++ show channel)
      Just ch -> do
        t1 <- optional st1
        t2 <- optional st2
        ref <- newIORef =<< evaluate (newParserCell dx ch t1 t2)
        sp <- newStablePtr ref
        poke out sp
        pure psOk
  where
    optional sp
      | castStablePtrToPtr sp == nullPtr = pure Nothing
      | otherwise = Just <$> deRefStablePtr sp

-- | @ps_parser_feed@: the parser's state is written only when the messages are (a parse error, or a buffer too small, leaves it as it was).
psParserFeed :: StablePtr ParserRef -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO Int32
psParserFeed sp text tlen buf len needed
  | text == nullPtr && tlen > 0 = failWith psErrArg "ps_parser_feed: NULL text"
  | not (fitsInt tlen) = failWith psErrArg "ps_parser_feed: length too large"
  | otherwise = guarded $ withHandle "parser" sp $ \ref -> do
      pc <- readIORef ref
      bs <- if tlen == 0 then pure BS.empty else BS.packCStringLen (castPtr text, fromIntegral tlen)
      case parserFeed pc bs of
        Left e -> failWith psErrParse ("ps_parser_feed: " ++ e)
        Right (msgs, pc') -> do
          out <- evaluate (BL.toStrict (encodeMsgs msgs))
          pc'' <- evaluate pc'
          r <- putBytes False out buf len needed
          when (r == psOk) (writeIORef ref pc'')
          pure r

psParserFork :: StablePtr ParserRef -> Ptr (StablePtr ParserRef) -> IO Int32
psParserFork sp out
  | out == nullPtr = failWith psErrArg "ps_parser_fork: NULL out"
  | otherwise = guarded $ withHandle "parser" sp $ \ref -> do
      pc <- readIORef ref
      ref' <- newIORef pc
      sp' <- newStablePtr ref'
      poke out sp'
      pure psOk

-- ---------------------------------------------------------------------------
-- The C ABI: stepping

-- | The dex argument of a step is only checked for NULL, and is not dereferenced (so a freed dex does no harm): the battle steps with the dex
-- it was created with, the one its masks, requests and log are made with.
psStep :: StablePtr Dex -> StablePtr BattleRef -> Int32 -> Int32 -> IO Int32
psStep sdx sp a1 a2 = guarded $ nonNull "dex" sdx $ withCell sp (\c -> pure (stepActions c a1 a2))

psStepTeam :: StablePtr Dex -> StablePtr BattleRef -> Ptr Int32 -> CSize -> Ptr Int32 -> CSize -> IO Int32
psStepTeam sdx sp o1 n1 o2 n2
  | (o1 == nullPtr && n1 > 0) || (o2 == nullPtr && n2 > 0) || n1 > 24 || n2 > 24 = failWith psErrArg "ps_step_team: bad order"
  | otherwise = guarded $ nonNull "dex" sdx $ do
      xs <- orderOf o1 n1
      ys <- orderOf o2 n2
      withCell sp (\c -> pure (stepTeamOrders c xs ys))
  where
    orderOf p n = mapM (fmap fromIntegral . peekElemOff p) [0 .. fromIntegral n - 1]

-- | The handles of an array of @n@.
handleAt :: Ptr (StablePtr a) -> Int -> IO (StablePtr a)
handleAt = peekElemOff

-- | The first non-OK status of a list, else OK.
firstError :: [Int32] -> Int32
firstError xs = case [x | x <- xs, x < 0] of (x : _) -> x; [] -> psOk

psStepMany :: StablePtr Dex -> Ptr (StablePtr BattleRef) -> Ptr Int32 -> Ptr Int32 -> Ptr Int32 -> CSize -> IO Int32
psStepMany sdx bs a1 a2 status n
  | n > 0 && (bs == nullPtr || a1 == nullPtr || a2 == nullPtr || status == nullPtr) = failWith psErrArg "ps_step_many: NULL array"
  | not (fitsInt n) = failWith psErrArg "ps_step_many: n too large"
  | otherwise = guarded $ do
      rs <- mapM one [0 .. fromIntegral n - 1]
      pure (firstError (map (\r -> if r == psErrInternal then r else psOk) rs))
  where
    one i = do
      sp <- handleAt bs i
      x <- peekElemOff a1 i
      y <- peekElemOff a2 i
      r <- psStep sdx sp x y
      pokeElemOff status i r
      pure r

-- | A read over an array of handles into an array of rows of @rowBytes@ bytes each: a row is zeroed and then written by the
-- single-handle call. Every handle is read; the result is the first error, if any.
manyCall :: Int -> (StablePtr BattleRef -> Ptr a -> IO Int32) -> Ptr (StablePtr BattleRef) -> Ptr a -> CSize -> IO Int32
manyCall rowBytes one bs out n
  | n > 0 && (bs == nullPtr || out == nullPtr) = failWith psErrArg "NULL array"
  | not (fitsInt n) || (n > 0 && toInteger n * toInteger rowBytes > toInteger (maxBound :: Int)) = failWith psErrArg "n too large"
  | otherwise = guarded $ do
      rs <- mapM row [0 .. fromIntegral n - 1]
      pure (firstError rs)
  where
    row i = do
      sp <- handleAt bs i
      let p = out `plusPtr` (rowBytes * i)
      fillBytes p 0 rowBytes
      one sp p

psRequestMany :: Ptr (StablePtr BattleRef) -> Ptr Int32 -> CSize -> IO Int32
psRequestMany bs out n = manyCall (4 * 4) psRequest bs out n

psOfferedMaskMany :: Ptr (StablePtr BattleRef) -> Int32 -> Ptr Word8 -> CSize -> IO Int32
psOfferedMaskMany bs player out n = manyCall numActions (\sp row -> psOfferedMask sp player row) bs out n

psLegalMaskMany :: Ptr (StablePtr BattleRef) -> Int32 -> Ptr Word8 -> CSize -> IO Int32
psLegalMaskMany bs player out n = manyCall numActions (\sp row -> psLegalMask sp player row) bs out n

-- ---------------------------------------------------------------------------
-- The C ABI: freeing

freeHandle :: StablePtr a -> IO ()
freeHandle sp = when (castStablePtrToPtr sp /= nullPtr) (freeStablePtr sp)

psDexFree :: StablePtr Dex -> IO ()
psDexFree = freeHandle

psTeamFree :: StablePtr Team -> IO ()
psTeamFree = freeHandle

psBattleFree :: StablePtr BattleRef -> IO ()
psBattleFree = freeHandle

psParserFree :: StablePtr ParserRef -> IO ()
psParserFree = freeHandle
