{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- | Properties of the C ABI's Haskell layer (@PokeSim.FFI@), called through its @StablePtr@ and buffer functions as C would call them: the masks,
-- stepping by action index, rejections, errors that change nothing, forks and reseeding, and the log (text and binary, per channel).
--
-- Every expected value comes from the engine (@legalChoices@, @offeredChoices@, @step@, @renderMsg@, @projectChannel@, @show@ of the messages) or from
-- the properties' own reading of the action space; none is written by hand.
module FFI (ffiProps, ffiCovered) where

import Control.Exception (IOException, finally, try)
import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Bits (shiftL, (.|.))
import Data.Int (Int32, Int64)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import Data.Word (Word64, Word8)
import Foreign.C.String (withCString)
import Foreign.C.Types (CSize)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (peekArray, withArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.StablePtr (StablePtr, castPtrToStablePtr, deRefStablePtr, newStablePtr)
import Foreign.Storable (peek, poke, pokeByteOff)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Random.SplitMix (SMGen, mkSMGen, nextWord64)
import Text.Show (showListWith)

import Engine
import Engine.Team (SetSpec (ssName), teamSets)
import Engine.State (sMons, sideOf)
import Engine.Dex (Dex (..), supportedAbilities, supportedMoves, supportedSpecies)

import PokeSim.FFI
import PokeSim.FFI.Wire (msgSchema)
import DamageQuery (Where (..), genCells, genPointWith, genReplacements, ownSetJson, teamsGen)
import World (atWhereIs, describe, excluded, genSnapshot)
import Playout (checkBattle, genTeams)

-- ---------------------------------------------------------------------------
-- The properties

-- | The properties; @stat@ runs the ones with coverage statements until those are decided (the suite's @statistical@).
ffiProps :: Dex -> Int -> (Property -> Property) -> [(PropertyName, Property)]
ffiProps dex n stat =
  [ ( fromString "C ABI: each mask is exactly the encoding of offeredChoices and legalChoices, decoding an index gives the choice back, and a step by index reaches the battle and generator of step by Choice; a rejected step is the engine's rejection, and an action not offered or out of range is the matching error and changes nothing"
    , stat (stepsAndMasks dex) )
  , ( fromString "C ABI: a fork stepped with the same actions stays equal to its original; after a reseed of one, both keep every invariant and end with a result"
    , withTests (fromIntegral n) (forksAndReseeds dex) )
  , ( fromString "C ABI parser: the text of each channel fed to a new parser (both teams known, the channel owner's only, neither) gives the bytes of ps_log_binary, whatever the chunking of the lines or their line endings"
    , withTests (fromIntegral n) (parserRoundTrip dex (genTeams dex) False) )
  , ( fromString "C ABI parser: over teams with Illusion users, a stream in which one faints disguised gives the bytes of ps_log_binary on every channel and roster case"
    , stat (parserRoundTrip dex (genIllusionTeams dex) True) )
  , ( fromString "C ABI parser: a malformed line or a buffer too small leaves the parser as it was, and a fork evolves independently of its original"
    , withTests (fromIntegral n) (parserAtomicity dex) )
  , ( fromString "C ABI: ps_damage_batch writes exactly the rows of damageBatch for any cells (bad players, indexes, slots and Tera flags included), with the sides' sets replaced or not, at every request kind, and leaves the handle as it was; a bad argument (a negative count, a NULL array or handle, a team of the wrong size) is PS_ERR_ARG and writes nothing"
    , withTests (fromIntegral n) (damageBatchCall dex) )
  , ( fromString "C ABI: ps_battle_from_view makes the battle buildBattle makes from the description, answers ps_damage_batch as damageBatch does, refuses every step (ps_step, ps_step_team, ps_step_many) and keeps that in a fork, and a description it cannot take is PS_ERR_PARSE with a reason, a NULL argument PS_ERR_ARG"
    , withTests (fromIntegral n) (fromViewCall dex) )
  , ( fromString "C ABI: ps_battle_from_view_seeded makes the battle buildBattle makes, with the generator of its seed and not read-only; each step through the handle is the engine's step, a fork keeps the flag and stays equal when stepped alike, a reseed is the new generator, and a description whose pending move is unknown, a bad one, or a NULL argument is refused (PS_ERR_PARSE with the reason, PS_ERR_ARG) with no handle made"
    , withTests (fromIntegral n) (fromViewSeededCall dex) )
  , ( fromString "C ABI: logging on or off gives the same battles and draws, and the text of every channel is renderMsg of projectChannel of the messages and the binary encoding decodes (by the schema) to the same messages"
    , withTests (fromIntegral n) (logging dex) )
  ]

-- | The property with a coverage statement, for the long tier's full count with the statement set aside.
ffiCovered :: Dex -> [(String, Property)]
ffiCovered dex = [("the C ABI's steps, masks and rejections", stepsAndMasks dex), ("the C ABI parser over Illusion teams", parserRoundTrip dex (genIllusionTeams dex) True)]

-- ---------------------------------------------------------------------------
-- Teams

-- | Teams from the engine's usual generator, and teams built to be rejected from: Imprison, and the trapping abilities, on species for which the foe's request
-- hides them (the kit of the request properties, written again here so as not to depend on their module).
genFfiTeams :: Dex -> Gen (Team, Team)
genFfiTeams dx = Gen.frequency [(2, genTeams dx), (3, (,) <$> genRejectTeam dx <*> genRejectTeam dx)]

genRejectTeam :: Dex -> Gen Team
genRejectTeam dx = do
  k <- Gen.int (Range.linear 1 4)
  sets <- Gen.list (Range.singleton k) set
  pure (either (\e -> error ("the C ABI properties' team was rejected: " ++ e)) id (parseTeam dx (Array (V.fromList sets))))
  where
    species = [s | s <- ["ditto", "mew", "gengar", "magnezone", "dugtrio", "gothitelle", "skarmory", "corviknight", "ferrothorn", "excadrill", "klefki", "gliscor", "zoroark"], s `elem` supportedSpecies dx]
    kit = [m | m <- ["imprison", "imprison", "protect", "splash", "tackle", "swordsdance", "recover", "outrage", "hyperbeam", "solarbeam", "uturn", "taunt", "earthquake", "thunderbolt"], m `elem` supportedMoves dx]
    abilities = [a | a <- ["shadowtag", "arenatrap", "magnetpull", "pressure", "levitate", "sturdy"], a `elem` supportedAbilities dx]
    set = do
      sp <- Gen.element (species ++ take 1 (supportedSpecies dx))
      ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.element (kit ++ take 1 (supportedMoves dx)))
      ab <- Gen.element (abilities ++ take 1 (supportedAbilities dx))
      it <- Gen.element ["", "shedshell", "leftovers"]
      tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
      nat <- Gen.element (M.keys (dxNatureIx dx))
      pure (A.object ["species" A..= (sp :: T.Text), "teraType" A..= tera, "moves" A..= (ms :: [T.Text]), "nature" A..= nat, "level" A..= (100 :: Int), "ability" A..= (ab :: T.Text)
                     , "item" A..= (it :: T.Text), "evs" A..= A.object [(fromString k) A..= (0 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]]])

-- ---------------------------------------------------------------------------
-- Handles and failures

-- | A failed expect: its message.
expect :: Bool -> String -> IO ()
expect ok msg = unless ok (ioError (userError msg))

-- | Run a expect-heavy action: a failed expect or an unexpected exception is the property's failure, with its message.
verdict :: IO () -> PropertyT IO ()
verdict act = do
  r <- evalIO (try act)
  case r of
    Left (e :: IOException) -> footnote (show e) >> failure
    Right () -> success

-- ---------------------------------------------------------------------------
-- ps_battle_from_view

-- | The handle of a described battle: the battle of 'buildBattle', read-only, the same answers to a damage batch, and the errors.
fromViewCall :: Dex -> Property
fromViewCall dex = property $ do
  b <- genPointWith dex (teamsGen dex) AtMove
  case (atWhereIs AtMove b, excluded b) of
    (False, _) -> label "the battle ended before the request"
    (_, Just _) -> label "set aside"
    _ -> do
      teams <- forAll (genTeams dex)
      cells <- forAll (genCells b)
      let json = BL.toStrict (A.encode (describe dex b))
      expected <- evalEither (parseView dex json >>= buildBattle dex)
      let rows = [[if dcPlayer c == P1 then 1 else 2, fromIntegral (dcMon c), fromIntegral (dcSlot c), if dcTera c then 1 else 0, fromIntegral (dcFoe c)] | c <- cells] :: [[Int32]]
          n = length rows
          expectedOut = concatMap batchRow (SV.toList (damageBatch dex expected Nothing Nothing (SV.fromList (map batchCell rows))))
          nullTeam = castPtrToStablePtr nullPtr :: StablePtr Team
      verdict (withWorld dex teams $ \wd -> do
        let fromView bytes = BS.useAsCStringLen bytes (\(ptr, len) -> alloca $ \out -> do
              r <- psBattleFromView (wSDex wd) ptr (fromIntegral len) out
              h <- peek out
              pure (r, h))
        (r, sp) <- fromView json
        expect (r == psOk) ("ps_battle_from_view returned " ++ show r)
        _ <- register wd sp
        c0 <- cellOf sp
        expect (cBattle c0 == expected) "the handle's battle is not the one buildBattle makes"
        -- the damage batch
        allocaBytes (4 * max 1 (3 * n)) $ \outRaw -> do
          let out = castPtr outRaw :: Ptr Int32
          rb <- withArray (concat rows) (\cellPtr -> psDamageBatch sp nullTeam nullTeam (fromIntegral n) cellPtr out)
          expect (rb == psOk) ("ps_damage_batch on the handle returned " ++ show rb)
          got <- peekArray (3 * n) out
          expect (got == expectedOut) "the rows differ from damageBatch's on the built battle"
        -- every step is refused, whatever the actions, and changes nothing
        fk <- forkH wd sp
        forM_ [sp, fk] $ \h -> do
          before <- snapshot <$> cellOf h
          r1 <- psStep (wSDex wd) h 0 0
          expect (r1 == psErrReadOnly) ("ps_step returned " ++ show r1)
          r2 <- withArray [1, 2, 3, 4, 5, 6] (\o -> psStepTeam (wSDex wd) h o 6 o 6)
          expect (r2 == psErrReadOnly) ("ps_step_team returned " ++ show r2)
          r3 <- withArray [h] (\hs -> withArray [0] (\a1 -> withArray [0] (\a2 -> allocaBytes 4 (\st -> do
            rr <- psStepMany (wSDex wd) hs a1 a2 st 1
            sv <- peek (castPtr st :: Ptr Int32)
            pure (rr, sv)))))
          expect (snd r3 == psErrReadOnly) ("ps_step_many gave the battle the status " ++ show (snd r3))
          after <- snapshot <$> cellOf h
          expect (after == before) "a refused step changed the handle"
          msg <- allocaBytes 256 $ \buf -> fillBytes buf 0 256 >> psLastError buf 256 >> BS.packCString (castPtr buf)
          expect (not (BS.null msg)) "no error message after a refused step"
        -- a description that cannot be taken
        forM_ ["not json", "{}", "{\"version\": 2}", BS.take (BS.length json `div` 2) json] $ \bad -> do
          (rbad, _) <- fromView bad
          expect (rbad == psErrParse) ("a bad description returned " ++ show rbad)
          msg <- allocaBytes 512 $ \buf -> fillBytes buf 0 512 >> psLastError buf 512 >> BS.packCString (castPtr buf)
          expect ("ps_battle_from_view" `BS.isPrefixOf` msg && BS.length msg > BS.length "ps_battle_from_view: ") ("the reason is missing: " ++ show msg)
        rnull <- alloca $ \out -> psBattleFromView (wSDex wd) nullPtr 0 out
        expect (rnull == psErrArg) ("a NULL description returned " ++ show rnull)
        rnull2 <- BS.useAsCStringLen json (\(ptr, len) -> psBattleFromView (wSDex wd) ptr (fromIntegral len) nullPtr)
        expect (rnull2 == psErrArg) ("a NULL out returned " ++ show rnull2))

-- | The seeded handle of a described battle: the battle of 'buildBattle' with the generator of the seed, steps that are the engine's, forks and reseeds as for any battle; and the refusals.
fromViewSeededCall :: Dex -> Property
fromViewSeededCall dex = property $ do
  (w, b) <- genSnapshot dex
  case (atWhereIs w b, excluded b) of
    (False, _) -> label "the battle ended before the request"
    (_, Just _) -> label "set aside"
    _ -> do
      teams <- forAll (genTeams dex)
      seed <- forAll (Gen.word64 Range.linearBounded)
      pickSeed <- forAll (Gen.word64 Range.linearBounded)
      newSeed <- forAll (Gen.word64 Range.linearBounded)
      let json = BL.toStrict (A.encode (describe dex b))
      view <- evalEither (parseView dex json)
      expected <- evalEither (buildBattle dex view)
      verdict (withWorld dex teams $ \wd -> do
        let fromSeeded bytes = BS.useAsCStringLen bytes (\(ptr, len) -> alloca $ \out -> do
              r <- psBattleFromViewSeeded (wSDex wd) ptr (fromIntegral len) seed out
              h <- peek out
              pure (r, h))
            lastError = allocaBytes 512 $ \buf -> fillBytes buf 0 512 >> psLastError buf 512 >> BS.packCString (castPtr buf)
            -- steps with random legal actions to the end, each checked against the engine's step by 'probe'
            playOn h g i = do
              c <- cellOf h
              expect (either id (const "") (checkBattle dex (cBattle c)) == "") ("invariant: " ++ either id (const "") (checkBattle dex (cBattle c)))
              case pointOf c of
                Nothing -> pure ()
                Just pt -> do
                  expect (i < (5000 :: Int)) "the playout did not end"
                  (a1, a2, g') <- actionsFor wd h pt g
                  r <- probe wd h (a1, a2)
                  expect (r == psOk) ("a legal step through the seeded handle returned " ++ show r)
                  playOn h g' (i + 1)
        case steppableRefusal view of
          Just _ -> do
            -- the live move that the description cannot name: refused with the reason, nothing made; the read-only call takes it
            (r, _) <- fromSeeded json
            expect (r == psErrParse) ("a description with a pending move returned " ++ show r)
            msg <- lastError
            expect ("ps_battle_from_view_seeded: " `BS.isPrefixOf` msg && "move_pending" `BS.isInfixOf` msg) ("the reason is missing: " ++ show msg)
            ro <- BS.useAsCStringLen json (\(ptr, len) -> alloca $ \out -> psBattleFromView (wSDex wd) ptr (fromIntegral len) out)
            expect (ro == psOk) ("ps_battle_from_view returned " ++ show ro)
          Nothing -> do
            (r, sp) <- fromSeeded json
            expect (r == psOk) ("ps_battle_from_view_seeded returned " ++ show r)
            _ <- register wd sp
            c0 <- cellOf sp
            expect (cBattle c0 == expected) "the handle's battle is not the one buildBattle makes"
            expect (show (cGen c0) == show (mkSMGen seed)) "the handle's generator is not the seed's"
            expect (not (cReadOnly c0)) "the seeded handle is read-only"
            -- a fork keeps the flag and the generator, and stays equal to its original when stepped with the same actions
            fk <- forkH wd sp
            cf <- cellOf fk
            expect (snapshot cf == snapshot c0 && not (cReadOnly cf)) "a fork of a seeded handle is not its equal and steppable"
            playOn sp (mkSMGen pickSeed) 0
            playOn fk (mkSMGen pickSeed) 0
            ca <- cellOf sp
            cb <- cellOf fk
            expect (snapshot ca == snapshot cb) "a fork stepped with the same actions differs from its original"
            -- a reseed is the new generator, and the handle goes on being the engine's
            again <- fromSeeded json >>= register wd . snd
            cAgain <- cellOf again
            forM_ (pointOf cAgain) $ \pt -> do
              (a1, a2, _) <- actionsFor wd again pt (mkSMGen pickSeed)
              r1 <- probe wd again (a1, a2)
              expect (r1 == psOk) ("a legal step through the seeded handle returned " ++ show r1)
            rr <- psBattleReseed again newSeed
            expect (rr == psOk) "reseed failed"
            cr <- cellOf again
            expect (show (cGen cr) == show (mkSMGen newSeed)) "a reseed did not set the seed's generator"
            playOn again (mkSMGen pickSeed) 0
        -- a description that cannot be taken, and NULL arguments
        forM_ ["not json", "{}", "{\"version\": 2}", BS.take (BS.length json `div` 2) json] $ \bad -> do
          (rbad, _) <- fromSeeded bad
          expect (rbad == psErrParse) ("a bad description returned " ++ show rbad)
          msg <- lastError
          expect ("ps_battle_from_view_seeded" `BS.isPrefixOf` msg && BS.length msg > BS.length "ps_battle_from_view_seeded: ") ("the reason is missing: " ++ show msg)
        rnull <- alloca $ \out -> psBattleFromViewSeeded (wSDex wd) nullPtr 0 seed out
        expect (rnull == psErrArg) ("a NULL description returned " ++ show rnull)
        rnull2 <- BS.useAsCStringLen json (\(ptr, len) -> psBattleFromViewSeeded (wSDex wd) ptr (fromIntegral len) seed nullPtr)
        expect (rnull2 == psErrArg) ("a NULL out returned " ++ show rnull2))

-- | The handles of a run: the dex and the two teams, and every battle made, freed at the end.
data World = World
  { wDex :: Dex
  , wSDex :: StablePtr Dex
  , wT1 :: StablePtr Team
  , wT2 :: StablePtr Team
  , wBattles :: IORef [StablePtr BattleRef]
  , wParsers :: IORef [StablePtr ParserRef]
  }

withWorld :: Dex -> (Team, Team) -> (World -> IO a) -> IO a
withWorld dx (t1, t2) k = do
  sdx <- newStablePtr dx
  s1 <- newStablePtr t1
  s2 <- newStablePtr t2
  reg <- newIORef []
  preg <- newIORef []
  k (World dx sdx s1 s2 reg preg) `finally` (readIORef preg >>= mapM_ psParserFree >> readIORef reg >>= mapM_ psBattleFree >> psDexFree sdx >> psTeamFree s1 >> psTeamFree s2)

register :: World -> StablePtr BattleRef -> IO (StablePtr BattleRef)
register w sp = modifyIORef' (wBattles w) (sp :) >> pure sp

newBattleH :: World -> Word64 -> IO (StablePtr BattleRef)
newBattleH w seed = alloca $ \out -> do
  r <- psBattleNew (wSDex w) (wT1 w) (wT2 w) seed nullPtr nullPtr out
  expect (r == psOk) ("ps_battle_new returned " ++ show r)
  peek out >>= register w

forkH :: World -> StablePtr BattleRef -> IO (StablePtr BattleRef)
forkH w sp = alloca $ \out -> do
  r <- psBattleFork sp out
  expect (r == psOk) ("ps_battle_fork returned " ++ show r)
  peek out >>= register w

cellOf :: StablePtr BattleRef -> IO Cell
cellOf sp = deRefStablePtr sp >>= readIORef

-- | What a cell is, to compare two of them (the generator by its @show@).
snapshot :: Cell -> (Battle, String, Bool, Int64, [Pending])
snapshot c = (cBattle c, show (cGen c), cLog c, cTime c, cPending c)

-- ---------------------------------------------------------------------------
-- Reading through the buffers

-- | A @buf, len, needed@ call: sized by a first call with no room, then made with exactly the room it said.
readBytes :: Bool -> (Ptr Word8 -> CSize -> Ptr CSize -> IO Int32) -> IO BS.ByteString
readBytes nul f = alloca $ \needed -> do
  r0 <- f nullPtr 0 needed
  n <- fromIntegral <$> peek needed :: IO Int
  let room = n + (if nul then 1 else 0)
  expect (r0 == (if room == 0 then psOk else psErrArg)) ("a call with no room returned " ++ show r0 ++ ", needing " ++ show room)
  allocaBytes (room + 1) $ \buf -> do
    r <- f buf (fromIntegral room) needed
    expect (r == psOk) ("a call with the room it asked for returned " ++ show r)
    n' <- fromIntegral <$> peek needed
    expect (n' == n) "the size changed between the two calls"
    BS.packCStringLen (castPtr buf, n)

cMask :: (StablePtr BattleRef -> Int32 -> Ptr Word8 -> IO Int32) -> StablePtr BattleRef -> Player -> IO [Word8]
cMask f sp p = allocaBytes numActions $ \buf -> do
  r <- f sp (if p == P1 then 1 else 2) buf
  expect (r == psOk) ("a mask call returned " ++ show r)
  peekArray numActions buf

-- | One step through the ABI, by action index.
cStep :: World -> StablePtr BattleRef -> Int32 -> Int32 -> IO Int32
cStep w sp = psStep (wSDex w) sp

-- ---------------------------------------------------------------------------
-- The action space as the properties read it

-- | The mask of a list of choices by the definition of the action space: action @i@ is set when @i@ decodes to one of them.
specMask :: [Choice] -> [Word8]
specMask cs = [if any (\c -> actionChoice i == Just c) cs then 1 else 0 | i <- [0 .. numActions - 1]]

setIndices :: [Word8] -> [Int32]
setIndices m = [i | (i, 1) <- zip [0 ..] m]

-- | A uniformly random member, and the next generator.
pickFrom :: SMGen -> [a] -> (Maybe a, SMGen)
pickFrom g xs
  | null xs = (Nothing, g)
  | otherwise = let (r, g') = nextWord64 g in (case drop (fromIntegral (r `mod` fromIntegral (length xs))) xs of (x : _) -> Just x; [] -> Nothing, g')

-- | A random permutation of 1..k.
shuffled :: SMGen -> Int -> ([Int], SMGen)
shuffled g k = (map snd (sortOn fst keys), g')
  where (keys, g') = foldl (\(acc, g1) i -> let (r, g2) = nextWord64 g1 in ((r, i) : acc, g2)) ([], g) [1 .. k]

-- | The status the ABI must return for an engine outcome.
expectedStatus :: Either StepError Battle -> Int32
expectedStatus r = case r of
  Right _ -> psOk
  Left (ChoiceRejected rej) -> if rejPlayer rej == P1 then 1 else 2
  Left BattleFinished -> -2
  Left (IllegalChoice _ _) -> -1
  Left (MissingChoice _) -> -3
  Left (UnexpectedChoice _ _) -> -4

-- | The choices an action pair stands for, or 'Nothing' when an action is out of the space (-1 is no choice).
choicesOf :: (Int32, Int32) -> Maybe (Maybe Choice, Maybe Choice)
choicesOf (a, b) = (,) <$> one a <*> one b
  where one x = if x == -1 then Just Nothing else Just <$> actionChoice (fromIntegral x)

-- | Step @sp@ with an action pair and expect the result against the engine's: the status, and the cell (the battle and the generator of a step, the rejection's
-- battle with the generator unchanged, or the cell untouched by an error). Returns the status.
probe :: World -> StablePtr BattleRef -> (Int32, Int32) -> IO Int32
probe w sp acts = do
  c <- cellOf sp
  r <- cStep w sp (fst acts) (snd acts)
  c' <- cellOf sp
  let ctx = " (actions " ++ show acts ++ ", status " ++ show r ++ ")"
  case choicesOf acts of
    Nothing -> do
      expect (r == psErrArg) ("an action out of range did not return PS_ERR_ARG" ++ ctx)
      expect (snapshot c' == snapshot c) ("an action out of range changed the handle" ++ ctx)
    Just cs -> do
      let (out, g') = runSample (cGen c) (step (wDex w) (cBattle c) cs)
      expect (r == expectedStatus out) ("the status is not the engine's outcome " ++ show (either show (const "ok") out) ++ ctx)
      case out of
        Right b' -> do
          expect (cBattle c' == b') ("the battle after a step is not the engine's" ++ ctx)
          expect (show (cGen c') == show g') ("the generator after a step is not the engine's" ++ ctx)
          unless (cLog c) (expect (cPending c' == cPending c) ("a step logged with logging off" ++ ctx))
        Left (ChoiceRejected rej) -> do
          expect (cBattle c' == rejBattle rej) ("a rejected step did not reach the engine's rejection battle" ++ ctx)
          expect (show (cGen c') == show (cGen c)) ("a rejected step drew" ++ ctx)
        Left _ -> expect (snapshot c' == snapshot c) ("an error changed the handle" ++ ctx)
  pure r

-- | The decoded request at a decision point.
data Point = Point { pBattle :: Battle, pAsked :: (Bool, Bool), pKind :: RequestKind }

pointOf :: Cell -> Maybe Point
pointOf c = case request (cBattle c) of
  Awaiting k a1 a2 -> Just (Point (cBattle c) (a1, a2) k)
  Finished _ -> Nothing

asked :: Point -> Player -> Bool
asked pt p = if p == P1 then fst (pAsked pt) else snd (pAsked pt)

-- | The checks of one decision point: the masks of both players against the engine's lists (and the player argument, the summary and the request JSON).
checkPoint :: World -> StablePtr BattleRef -> IO ()
checkPoint w sp = do
  c <- cellOf sp
  let b = cBattle c
      dx = wDex w
      roster = cRoster c
  forM_ [0 .. numActions - 1] $ \i -> expect (fmap choiceAction (actionChoice i) == Just (Just i)) ("action " ++ show i ++ " does not decode to a choice that encodes back")
  expect (actionChoice numActions == Nothing && actionChoice (-1) == Nothing) "the action space has more than its actions"
  forM_ [P1, P2] $ \p -> do
    off <- cMask psOfferedMask sp p
    leg <- cMask psLegalMask sp p
    let offered = offeredChoices (requestView dx b p)
        legal = legalChoices b p
    expect (off == specMask offered) (show p ++ ": the offered mask " ++ show off ++ " is not the encoding of " ++ show offered)
    expect (leg == specMask legal) (show p ++ ": the legal mask " ++ show leg ++ " is not the encoding of " ++ show legal)
    forM_ (offered ++ legal) $ \ch -> case choiceAction ch of
      Nothing -> expect (isOutside ch) (show ch ++ " has no action index but belongs to the space")
      Just i -> expect (actionChoice i == Just ch) (show ch ++ " does not decode back from " ++ show i)
    j <- readBytes True (\buf len needed -> psRequestJson sp (if p == P1 then 1 else 2) buf len needed)
    expect (A.decodeStrict' j == Just (renderRequest roster dx (requestView dx b p))) (show p ++ ": the request JSON is not renderRequest's")
  forM_ [0, 3, -1, 100] $ \bad -> alloca $ \(_ :: Ptr CSize) -> allocaBytes numActions $ \buf -> do
    r1 <- psOfferedMask sp bad buf
    r2 <- psLegalMask sp bad buf
    expect (r1 == psErrArg && r2 == psErrArg) ("player " ++ show bad ++ " is not a bad argument")
  summary <- allocaBytes 16 $ \buf -> do
    r <- psRequest sp buf
    expect (r == psOk) "ps_request failed"
    peekArray 4 buf
  let expected = case request b of
        Awaiting k a1 a2 -> [case k of TeamPreview -> 0; MoveRequest -> 1; SwitchRequest -> 2, fromEnum' a1, fromEnum' a2, 0]
        Finished w' -> [3, 0, 0, case w' of Winner P1 -> 1; Winner P2 -> 2; Tie -> 3]
  expect (summary == expected) ("the request summary " ++ show summary ++ " is not " ++ show expected)
  where
    isOutside ch = case ch of TestFight -> True; Team _ -> True; _ -> False
    fromEnum' x = if x then 1 else 0

-- ---------------------------------------------------------------------------
-- Property 1: masks, steps, rejections and errors

-- | What one side has at a decision point: whether it is asked, and its two masks.
data Side = Side { sAsked :: Bool, sOff :: [Word8], sLeg :: [Word8] }

sideAt :: World -> StablePtr BattleRef -> Point -> Player -> IO Side
sideAt _ sp pt p = Side (asked pt p) <$> cMask psOfferedMask sp p <*> cMask psLegalMask sp p

-- | A legal action of a side (the first), or -1 when it is not asked.
firstLegal :: Side -> Int32
firstLegal s = if sAsked s then (case setIndices (sLeg s) of i : _ -> i; [] -> -1) else -1

-- | A random legal action of a side, or -1 when it is not asked.
randomLegal :: Side -> SMGen -> (Int32, SMGen)
randomLegal s g
  | sAsked s = case pickFrom g (setIndices (sLeg s)) of (Just i, g') -> (i, g'); (Nothing, g') -> (-1, g')
  | otherwise = (-1, g)

-- | The action pair with the first side's action @x@ for player @p@ and the other side's @y@.
pairFor :: Player -> Int32 -> Int32 -> (Int32, Int32)
pairFor p x y = if p == P1 then (x, y) else (y, x)

stepsAndMasks :: Dex -> Property
stepsAndMasks dex = property $ do
  teams <- forAll (genFfiTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  pickSeed <- forAll (Gen.word64 Range.linearBounded)
  rejected <- evalIO (newIORef (0 :: Int))
  verdict (withWorld dex teams $ \w -> do
    sp <- newBattleH w seed
    edges w
    play w sp (mkSMGen pickSeed) rejected)
  rs <- evalIO (readIORef rejected)
  cover 10 "some step was rejected" (rs > 0)
  where
    -- sizes that do not fit an Int are bad arguments (not wrapped into a negative length), and the last error is readable, truncated, and NUL-ended
    edges w = do
      r <- withCString "[]" $ \json -> alloca $ \out -> psTeamParse (wSDex w) json maxBound out
      expect (r == psErrArg) ("ps_team_parse with a length above maxBound :: Int returned " ++ show r)
      msg <- allocaBytes 256 $ \buf -> do
        fillBytes buf 0xAA 256
        rc <- psLastError buf 256
        expect (rc == psOk) "ps_last_error failed"
        BS.packCString (castPtr buf)
      expect (not (BS.null msg)) "the last error is empty after an error"
      short <- allocaBytes 4 $ \buf -> do
        rc <- psLastError buf 4
        expect (rc == psOk) "ps_last_error into a small buffer failed"
        BS.packCString (castPtr buf)
      expect (short == BS.take 3 msg) "ps_last_error does not truncate to len - 1 bytes"
      z <- psLastError nullPtr 0
      expect (z == psErrArg) "ps_last_error with no room did not return PS_ERR_ARG"

    play :: World -> StablePtr BattleRef -> SMGen -> IORef Int -> IO ()
    play w sp g0 rejected = go g0 (0 :: Int)
      where
        go g i = do
          c <- cellOf sp
          checkPoint w sp
          case pointOf c of
            Nothing -> do
              -- a finished battle: no action is available and a step is PS_ERR_FINISHED, unchanged
              r <- probe w sp (-1, -1)
              expect (r == psErrFinished) "a step of a finished battle did not return PS_ERR_FINISHED"
              forM_ [P1, P2] $ \p -> do
                o <- cMask psOfferedMask sp p
                l <- cMask psLegalMask sp p
                expect (all (== 0) (o ++ l)) "a finished battle offers an action"
            Just pt -> do
              expect (i < 5000) "the playout did not end"
              s1 <- sideAt w sp pt P1
              s2 <- sideAt w sp pt P2
              probes w sp pt (s1, s2) rejected
              case pKind pt of
                TeamPreview -> do
                  let (o1, ga) = shuffled g (previewSize w pt P1)
                      (o2, gb) = shuffled ga (previewSize w pt P2)
                  stepTeam w sp (pBattle pt) o1 o2
                  go gb (i + 1)
                _ -> do
                  let (a1, ga) = randomLegal s1 g
                      (a2, gb) = randomLegal s2 ga
                  r <- probe w sp (a1, a2)
                  expect (r == psOk) ("a legal action of each side returned " ++ show r)
                  go gb (i + 1)

    -- the probes of a decision point: the rejections (on a fork), the actions neither offered nor legal, the actions out of range, a missing action and an
    -- action for a side that is not asked
    probes w sp pt (s1, s2) rejected = do
      let sideOfP p = if p == P1 then s1 else s2
          l1 = firstLegal s1
          l2 = firstLegal s2
          move = pKind pt /= TeamPreview
      when move $ forM_ [P1, P2] $ \p -> when (sAsked (sideOfP p)) $ do
        let mine = sideOfP p
            theirs = firstLegal (sideOfP (if p == P1 then P2 else P1))
            offeredNotLegal = [i | (i, o, l) <- zip3 [0 ..] (sOff mine) (sLeg mine), o == 1, l == 0]
            neither = [i | (i, o, l) <- zip3 [0 ..] (sOff mine) (sLeg mine), o == 0, l == 0]
        forM_ offeredNotLegal $ \i -> do
          -- each on a fork of its own: a rejection changes the request, which may stop offering the others
          f <- forkH w sp
          r <- probe w f (pairFor p i theirs)
          when (r == psRejectedP1 || r == psRejectedP2) (modifyIORef' rejected (+ 1))
          expect (r == psRejectedP1 || r == psRejectedP2 || r == psOk) ("an offered action returned " ++ show r)
        forM_ (take 2 neither) $ \i -> do
          r <- probe w sp (pairFor p i theirs)
          expect (r == psErrIllegal) ("an action neither offered nor legal returned " ++ show r)
        r <- probe w sp (pairFor p (-1) theirs)
        expect (r == psErrMissing) ("a missing action returned " ++ show r)
      when move $ forM_ [P1, P2] $ \p -> unless (sAsked (sideOfP p)) $ do
        r <- probe w sp (pairFor p 0 (firstLegal (sideOfP (if p == P1 then P2 else P1))))
        expect (r == psErrUnexpected) ("an action for a side that is not asked returned " ++ show r)
      forM_ [(fromIntegral numActions, l2), (l1, -2), (minBound, l2), (l1, maxBound)] $ \a -> do
        r <- probe w sp a
        expect (r == psErrArg) ("an action out of range returned " ++ show r)
      -- a move at team preview is not a choice there; whatever the engine says is the status
      unless move (void' (probe w sp (0, 0)))

    void' act = act >>= \_ -> pure ()

    stepTeam w sp b o1 o2 = do
      c <- cellOf sp
      r <- withArray (map fromIntegral o1) $ \p1 -> withArray (map fromIntegral o2) $ \p2 -> psStepTeam (wSDex w) sp p1 (fromIntegral (length o1)) p2 (fromIntegral (length o2))
      c' <- cellOf sp
      let (out, g') = runSample (cGen c) (step (wDex w) b (Just (Team o1), Just (Team o2)))
      expect (r == expectedStatus out) ("ps_step_team returned " ++ show r)
      case out of
        Right b' -> expect (cBattle c' == b' && show (cGen c') == show g') "ps_step_team did not reach the engine's battle"
        Left _ -> expect (snapshot c' == snapshot c) "a failed ps_step_team changed the handle"
      expect (r == psOk) ("a team preview order returned " ++ show r)

-- | The number of Pokemon a side has at team preview.
previewSize :: World -> Point -> Player -> Int
previewSize w pt p = case requestView (wDex w) (pBattle pt) p of
  RqTeamPreview s -> length (svMons s)
  _ -> 0

-- ---------------------------------------------------------------------------
-- Property 2: forks and reseeds

forksAndReseeds :: Dex -> Property
forksAndReseeds dex = property $ do
  teams <- forAll (genFfiTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  pickSeed <- forAll (Gen.word64 Range.linearBounded)
  forkAfter <- forAll (Gen.int (Range.linear 0 30))
  reseedAfter <- forAll (Gen.int (Range.linear 0 30))
  newSeed <- forAll (Gen.word64 Range.linearBounded)
  logOn <- forAll Gen.bool
  verdict (withWorld dex teams $ \w -> do
    a <- newBattleH w seed
    when logOn (psBattleSetLogging a 1 >>= \r -> expect (r == psOk) "set_logging failed")
    g1 <- advance w [a] (mkSMGen pickSeed) forkAfter
    b <- forkH w a
    ca <- cellOf a
    cb <- cellOf b
    expect (snapshot ca == snapshot cb) "a fork is not equal to its original"
    -- the same actions on both: they stay equal
    g2 <- lockstep w a b g1 reseedAfter
    -- reseed the fork: both go on alone, keeping every invariant, and end
    r <- psBattleReseed b newSeed
    expect (r == psOk) "reseed failed"
    finish w a g2
    finish w b (mkSMGen (pickSeed + 1)))
  where
    -- steps of one handle with random legal actions, until the battle ends or the count is up
    advance w hs g k = foldM (\gen _ -> stepRandom w hs gen) g [1 .. k]
    stepRandom w hs g = do
      c <- cellOf (head' hs)
      case pointOf c of
        Nothing -> pure g
        Just pt -> do
          (a1, a2, g') <- actionsFor w (head' hs) pt g
          forM_ hs $ \h -> stepAny w h pt a1 a2
          pure g'
    head' xs = case xs of x : _ -> x; [] -> error "forksAndReseeds: no handle"
    lockstep w a b g k = do
      g' <- foldM (\gen _ -> do
        g2 <- stepRandom w [a, b] gen
        ca <- cellOf a
        cb <- cellOf b
        expect (snapshot ca == snapshot cb) "a fork stepped with the same actions differs from its original"
        pure g2) g [1 .. k]
      pure g'
    finish w h g0 = go g0 (0 :: Int)
      where
        go g i = do
          c <- cellOf h
          expect (either id (const "") (checkBattle dex (cBattle c)) == "") ("invariant: " ++ either id (const "") (checkBattle dex (cBattle c)))
          case pointOf c of
            Nothing -> case request (cBattle c) of
              Finished _ -> pure ()
              _ -> expect False "the battle did not end with a result"
            Just pt -> do
              expect (i < 5000) "the playout did not end"
              g' <- stepRandom w [h] g
              _ <- pure pt
              go g' (i + 1)

-- | Random legal actions for the sides asked at a point (team preview: -1, -1 and the orders are given by 'stepAny').
actionsFor :: World -> StablePtr BattleRef -> Point -> SMGen -> IO (Int32, Int32, SMGen)
actionsFor _ sp pt g = do
  legs <- mapM (cMask psLegalMask sp) [P1, P2]
  let pick p l gen = if asked pt p then (case pickFrom gen (setIndices l) of (Just i, g') -> (i, g'); (Nothing, g') -> (-1, g')) else (-1, gen)
      (a1, ga) = pick P1 (legs !! 0) g
      (a2, gb) = pick P2 (legs !! 1) ga
  pure (a1, a2, gb)

-- | A step through the ABI that must succeed: by action index, or the lead choices at team preview.
stepAny :: World -> StablePtr BattleRef -> Point -> Int32 -> Int32 -> IO ()
stepAny w sp pt a1 a2 = do
  r <- case pKind pt of
    TeamPreview -> do
      let n1 = previewSize w pt P1
          n2 = previewSize w pt P2
      withArray (map fromIntegral [1 .. n1]) $ \p1 -> withArray (map fromIntegral [1 .. n2]) $ \p2 -> psStepTeam (wSDex w) sp p1 (fromIntegral n1) p2 (fromIntegral n2)
    _ -> cStep w sp a1 a2
  expect (r == psOk) ("a legal step returned " ++ show r)

-- ---------------------------------------------------------------------------
-- Property 3: the log

logging :: Dex -> Property
logging dex = property $ do
  teams@(t1, t2) <- forAll (genFfiTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  pickSeed <- forAll (Gen.word64 Range.linearBounded)
  times <- forAll (Gen.list (Range.linear 0 3) (Gen.int64 (Range.linear 0 100000)))
  clearAt <- forAll (Gen.int (Range.linear 0 40))
  verdict (withWorld dex teams $ \w -> do
    off <- newBattleH w seed
    on <- newBattleH w seed
    r1 <- psBattleSetLogging off 0
    expect (r1 == psOk) "set_logging failed"
    r0 <- psBattleSetLogging on 1
    expect (r0 == psOk) "set_logging failed"
    let roster = mkRoster dex gen9ou (PlayerInfo "P1" "" "", t1) (PlayerInfo "P2" "" "", t2)
        -- the messages of creation, as the engine emits them
        (( _, created), _) = runSample (mkSMGen seed) (runLogged (const 0) (newBattle dex gen9ou t1 t2))
    schemaOk <- schemaFromLibrary
    expectedRef <- newIORef [(Nothing, m) | m <- created] :: IO (IORef [(Maybe Player, Msg)])
    timeRef <- newIORef (0 :: Int64)
    let checkAll = do
          exp' <- readIORef expectedRef
          forM_ [(0, Omniscient), (1, Spectator), (2, ForPlayer P1), (3, ForPlayer P2)] $ \(ci, ch) -> do
            let visible = [m | (f, m) <- exp', shownTo ch f]
                msgs = projectChannel ch visible
                expectedText = TE.encodeUtf8 (T.intercalate "\n" (map (renderMsg roster dex) msgs))
            txt <- readBytes True (\buf len needed -> psLogText on ci buf len needed)
            expect (txt == expectedText) ("the text of channel " ++ show ci ++ " is not renderMsg of projectChannel of the messages:\n" ++ show txt ++ "\n" ++ show expectedText)
            bin <- readBytes False (\buf len needed -> psLogBinary on ci buf len needed)
            decoded <- either (\e -> expect False ("the binary log of channel " ++ show ci ++ " does not decode: " ++ e) >> pure []) pure (decodeLog schemaOk bin)
            expect (decoded == map show msgs) ("the binary log of channel " ++ show ci ++ " decodes to other messages:\n" ++ show (take 3 (filter (uncurry (/=)) (zip decoded (map show msgs)))))
            -- off the end of the room: PS_ERR_ARG, and nothing written
            when (BS.length txt > 0) $ allocaBytes (BS.length txt + 1) $ \buf -> alloca $ \needed -> do
              fill (BS.length txt) buf
              r <- psLogText on ci buf (fromIntegral (BS.length txt)) needed
              n <- peek needed
              expect (r == psErrArg && fromIntegral n == BS.length txt) "a text buffer one byte short was not PS_ERR_ARG with needed set"
              untouched <- peekArray (BS.length txt + 1) buf
              expect (all (== 0xAA) untouched) "a buffer that was too small was written"
    checkAll
    let loop g i = do
          c <- cellOf off
          cOn <- cellOf on
          expect (cBattle c == cBattle cOn && show (cGen c) == show (cGen cOn)) "logging on or off gave different battles or draws"
          expect (null (cPending c)) "a handle with logging off holds messages"
          when (i == clearAt) $ do
            r <- psLogClear on
            expect (r == psOk) "clear failed"
            writeIORef' expectedRef []
            checkAll
          case pointOf c of
            Nothing -> pure ()
            Just pt -> do
              expect (i < 5000) "the playout did not end"
              -- the clock changes at times
              when (i `mod` 7 == 0) $ forM_ (take 1 (drop (i `div` 7) times)) $ \t -> do
                r <- psBattleSetTime on t
                expect (r == psOk) "set_time failed"
                writeIORef' timeRef t
              t <- readIORef timeRef
              legs <- mapM (cMask psLegalMask off) [P1, P2]
              offs <- mapM (cMask psOfferedMask off) [P1, P2]
              let pick p l gen = if asked pt p then (case pickFrom gen (setIndices l) of (Just k, g') -> (k, g'); (Nothing, g') -> (-1, g')) else (-1, gen)
                  (a1, ga) = pick P1 (legs !! 0) g
                  (a2, gb) = pick P2 (legs !! 1) ga
                  -- sometimes an offered action that is not legal, so as to see the error line
                  rej = [(p, k) | p <- [P1, P2], asked pt p, k <- [i' | (i', o, l) <- zip3 [0 :: Int32 ..] (offs !! fromEnum p) (legs !! fromEnum p), o == 1, l == 0]]
                  (tryRej, gc) = nextWord64 gb
              case (pKind pt, rej) of
                (TeamPreview, _) -> do
                  stepAny w off pt a1 a2
                  stepAny w on pt a1 a2
                  modifyExpected expectedRef t (pBattle pt) (cGen cOn) Nothing
                  loop gc (i + 1)
                (_, (p, k) : _) | even tryRej -> do
                  let acts = if p == P1 then (k, a2) else (a1, k)
                  _ <- cStep w off (fst acts) (snd acts)
                  r <- cStep w on (fst acts) (snd acts)
                  expect (r == psRejectedP1 || r == psRejectedP2) "an offered illegal action was not rejected"
                  modifyExpected expectedRef t (pBattle pt) (cGen cOn) (Just acts)
                  loop gc (i + 1)
                _ -> do
                  _ <- cStep w off a1 a2
                  r <- cStep w on a1 a2
                  expect (r == psOk) "a legal step failed"
                  modifyExpected expectedRef t (pBattle pt) (cGen cOn) (Just (a1, a2))
                  loop gc (i + 1)
        modifyExpected ref t b g acts = do
          let cs = case acts of
                Just a -> maybe (Nothing, Nothing) id (choicesOf a)
                Nothing -> (Nothing, Nothing)
          case acts of
            Nothing -> do
              -- team preview: the engine's own step with the identity orders
              let size p = length (case requestView dex b p of RqTeamPreview sv -> svMons sv; _ -> [])
                  ((_, ms), _) = runSample g (runLogged (const (fromIntegral t)) (step dex b (Just (Team [1 .. size P1]), Just (Team [1 .. size P2]))))
              modifyIORef' ref (++ [(Nothing, m) | m <- ms])
            Just _ -> do
              let ((out, ms), _) = runSample g (runLogged (const (fromIntegral t)) (step dex b cs))
              case out of
                Right _ -> modifyIORef' ref (++ [(Nothing, m) | m <- ms])
                Left (ChoiceRejected rej) -> case rejError rej of
                  Just e -> modifyIORef' ref (++ [(Just (rejPlayer rej), MServer "error" [maybe "" id (T.stripPrefix "|error|" (renderChoiceError (rosterOf dex t1 t2) dex (rejPlayer rej) e))])])
                  Nothing -> pure ()
                Left e -> expect False ("the engine refused a step: " ++ show e)
    loop (mkSMGen pickSeed) (0 :: Int)
    checkAll)
  where
    writeIORef' ref v = modifyIORef' ref (const v)
    rosterOf dx a b = mkRoster dx gen9ou (PlayerInfo "P1" "" "", a) (PlayerInfo "P2" "" "", b)
    shownTo ch f = case (f, ch) of
      (Nothing, _) -> True
      (_, Omniscient) -> True
      (Just p, ForPlayer q) -> p == q
      (Just _, Spectator) -> False
    fill n buf = pokeArray' n buf
    pokeArray' n buf = mapM_ (\i -> pokeByteOff buf i (0xAA :: Word8)) [0 .. n]

-- ---------------------------------------------------------------------------
-- The parser

-- | A parser of a channel; the sides given as 'True' are known (their team handles), the others learned from the log (a NULL team).
parserH :: World -> Int32 -> (Bool, Bool) -> IO (StablePtr ParserRef)
parserH w ch (k1, k2) = alloca $ \out -> do
  let nullT = castPtrToStablePtr nullPtr
  r <- psParserNew (wSDex w) ch (if k1 then wT1 w else nullT) (if k2 then wT2 w else nullT) out
  expect (r == psOk) ("ps_parser_new returned " ++ show r)
  sp <- peek out
  modifyIORef' (wParsers w) (sp :)
  pure sp

forkParser :: World -> StablePtr ParserRef -> IO (StablePtr ParserRef)
forkParser w sp = alloca $ \out -> do
  r <- psParserFork sp out
  expect (r == psOk) ("ps_parser_fork returned " ++ show r)
  p <- peek out
  modifyIORef' (wParsers w) (p :)
  pure p

-- | One feed with @len@ bytes of room: the status, @needed@ (as written, 0 if never written) and the bytes written (empty unless the status is OK).
-- A call that is not OK must leave the buffer as it was.
feedRaw :: StablePtr ParserRef -> BS.ByteString -> Int -> IO (Int32, Int, BS.ByteString)
feedRaw sp text len = BS.useAsCStringLen text $ \(tp, tl) -> alloca $ \needed -> allocaBytes (len + 1) $ \buf -> do
  poke needed (maxBound :: CSize)
  fillBytes buf 0xAA (len + 1)
  r <- psParserFeed sp (castPtr tp) (fromIntegral tl) buf (fromIntegral len) needed
  n <- peek needed
  bytes <- BS.packCStringLen (castPtr buf, len + 1)
  let written = if r == psOk then fromIntegral n else 0
  expect (BS.all (== 0xAA) (BS.drop written bytes)) "a feed wrote past what it returned"
  pure (r, if n == maxBound then 0 else fromIntegral n, BS.take written bytes)

lastErrorText :: IO String
lastErrorText = allocaBytes 4096 $ \buf -> psLastError buf 4096 >> (T.unpack . TE.decodeUtf8 <$> BS.packCString (castPtr buf))

-- | A feed with the room it asks for (sized by a call with no room, as a C caller would); the bytes.
feedOk :: StablePtr ParserRef -> BS.ByteString -> IO BS.ByteString
feedOk sp text = do
  (r0, n, _) <- feedRaw sp text 0
  why <- if r0 == psErrParse then lastErrorText else pure ""
  expect (r0 == psOk && n == 0 || r0 == psErrArg && n > 0) ("a feed with no room returned " ++ show r0 ++ " " ++ why)
  (r, n', out) <- feedRaw sp text n
  expect (r == psOk && n' == n) ("a feed with the room it asked for returned " ++ show r)
  pure out

-- | A played battle with logging on: a seeded random playout with legal actions.
playLogged :: World -> Word64 -> Word64 -> IO (StablePtr BattleRef)
playLogged w seed pickSeed = do
  sp <- newBattleH w seed
  r <- psBattleSetLogging sp 1
  expect (r == psOk) "set_logging failed"
  let loop g i = do
        c <- cellOf sp
        case pointOf c of
          Nothing -> pure ()
          Just pt -> do
            expect (i < (5000 :: Int)) "the playout did not end"
            (a1, a2, g') <- actionsFor w sp pt g
            stepAny w sp pt a1 a2
            loop g' (i + 1)
  loop (mkSMGen pickSeed) 0
  pure sp

logLines :: BS.ByteString -> [BS.ByteString]
logLines = filter (not . BS.null) . BS.split 10

-- | Split a list at the given positions (sorted, in range): the pieces, none lost.
chunksAt :: [Int] -> [a] -> [[a]]
chunksAt cuts xs = go 0 cuts xs
  where
    go _ [] rest = [rest]
    go at (c : cs) rest = let (a, b) = splitAt (c - at) rest in a : go c cs b

-- | The round trip over the teams a generator gives; with @illusion@, over teams with Illusion users, and the run must reach a stream in which one faints
-- disguised (the illusion ends with no line, and the next line names the user: `|move|...|p1: Zorua|[notarget]`, a Pokemon the reader has not seen).
parserRoundTrip :: Dex -> Gen (Team, Team) -> Bool -> Property
parserRoundTrip dex genT illusion = property $ do
  teams@(t1, t2) <- forAll genT
  seed <- forAll (Gen.word64 Range.linearBounded)
  pickSeed <- forAll (Gen.word64 Range.linearBounded)
  crlf <- forAll Gen.bool
  cutSeeds <- forAll (Gen.list (Range.linear 0 6) (Gen.int (Range.linear 0 100000)))
  -- (a team that names two Pokemon alike cannot be read back by name: the species clause of the format rules such a team out)
  let names t = [ssName set | set <- teamSets t]
      distinct = length (nub (names t1)) == length (names t1) && length (nub (names t2)) == length (names t2)
  when (not distinct) discard
  r <- evalIO (try (withWorld dex teams $ \w -> do
    sp <- playLogged w seed pickSeed
    schemaOk <- schemaFromLibrary
    omni <- readBytes True (\buf len needed -> psLogText sp 0 buf len needed)
    forM_ [0 .. 3 :: Int32] $ \ci -> do
      txt <- readBytes True (\buf len needed -> psLogText sp ci buf len needed)
      bin <- readBytes False (\buf len needed -> psLogBinary sp ci buf len needed)
      expect (BS.length txt > 0) "an empty log"
      let ls = logLines txt
          wire = BS.intercalate (if crlf then "\r\n" else "\n") ls
          cases = [(True, True), (False, False)] ++ [(True, False) | ci == 2] ++ [(False, True) | ci == 3]
      expected <- either (\e -> expect False ("the engine's binary log does not decode: " ++ e) >> pure []) pure (decodeLog schemaOk bin)
      -- the engine writes no unknown message, so a parsed stream has none either (the bytes below are equal): no line is left unread
      expect (not (any ("MUnknown" `isPrefixOf`) expected)) "the engine's own log holds an unknown message"
      forM_ cases $ \known -> do
        let ctx = " (channel " ++ show ci ++ ", known " ++ show known ++ ")"
        do
          -- one feed: exactly the bytes of ps_log_binary
          p <- parserH w ci known
          one <- feedOk p wire
          expect (one == bin) ("a parser fed the whole text of a channel did not give ps_log_binary's bytes" ++ ctx ++ ":\n" ++ show (take 3 (filter (uncurry (/=)) (zip (either (const []) id (decodeLog schemaOk one)) expected))))
          -- the same text in chunks at line boundaries, each fed in turn
          let cuts = sort (nub [c `mod` (length ls + 1) | c <- cutSeeds])
              pieces = chunksAt cuts ls
          q <- parserH w ci known
          got <- forM pieces $ \ps -> do
            out <- feedOk q (BS.intercalate (if crlf then "\r\n" else "\n") ps <> (if null ps then "" else "\n"))
            either (\e -> expect False ("a chunk's binary does not decode: " ++ e) >> pure []) pure (decodeLog schemaOk out)
          expect (concat got == expected) ("the chunks of a text did not give ps_log_binary's messages" ++ ctx)
          -- a parser fed nothing, and blank lines, gives no messages
          e <- feedOk q "\n\r\n"
          expect (BS.length e == 4 && BS.all (== 0) e) ("blank lines gave messages" ++ ctx)
    pure (isDisguisedTarget (logLines omni))))
  case r of
    Left (e :: IOException) -> footnote (show e) >> failure
    Right reached -> when illusion (cover 3 "a disguised Illusion user fainted, and the next line named it" reached)
  where
    -- a Pokemon named by a move line's target (written `pN: Name`, no slot letter) that has not appeared for its side in an earlier switch, drag or replace
    -- line: what `resolve` of "Engine.View.Parse" handles for a side learned from the log (a move at a fainted foe names a Pokemon that appeared)
    isDisguisedTarget ls = go [] (map (BS.split 124) ls)
      where
        go _ [] = False
        go seen (f : rest) = case f of
          (_ : kind : who : _) | kind `elem` ["switch", "drag", "replace"] -> go (ident who : seen) rest
          (_ : "move" : _ : _ : tg : _) | ": " `BS.isPrefixOf` BS.drop 2 tg, ident tg `notElem` seen -> True
          _ -> go seen rest
        -- the side and the name of `p1a: Name` or `p1: Name`
        ident t = let (pre, post) = BS.breakSubstring ": " t in (BS.take 2 pre, BS.drop 2 post)

-- | Teams with Illusion users: Zorua and Zoroark with Illusion, moves that make them faint (Memento, Explosion) and hit, and a bench of ordinary sets.
genIllusionTeams :: Dex -> Gen (Team, Team)
genIllusionTeams dx = (,) <$> team <*> team
  where
    has xs = [x | x <- xs, x `elem` supportedSpecies dx]
    illusionSpecies = has ["zorua", "zoroark", "zoruahisui", "zoroarkhisui"]
    others = has ["abomasnow", "diglett", "gengar", "magnezone", "skarmory", "ferrothorn", "grubbin", "araquanid", "mew", "dugtrio"]
    kit = [m | m <- ["memento", "explosion", "tackle", "facade", "reflecttype", "splash", "protect", "uturn", "partingshot"], m `elem` supportedMoves dx]
    abilityFor sp = if sp `elem` illusionSpecies then "illusion" else ""
    team = do
      k <- Gen.int (Range.linear 2 4)
      -- distinct species (the species clause), at least one an Illusion user
      ill <- Gen.element illusionSpecies
      moreIll <- Gen.element ([] : [[x] | x <- illusionSpecies, T.take 5 x /= T.take 5 ill])
      rest <- Gen.shuffle others
      sps <- Gen.shuffle (ill : take (k - 1) (moreIll ++ rest))
      sets <- mapM set (zip [0 :: Int ..] sps)
      pure (either (\e -> error ("the illusion teams were rejected: " ++ e)) id (parseTeam dx (Array (V.fromList sets))))
    set (_, sp) = do
      ms <- nub <$> Gen.list (Range.linear 1 4) (Gen.element kit)
      tera <- Gen.element [t | t <- V.toList (dxTypeNames dx), t `notElem` ["Stellar", "???"]]
      pure (A.object ["species" A..= (sp :: T.Text), "teraType" A..= tera, "moves" A..= (ms :: [T.Text]), "nature" A..= ("hardy" :: T.Text), "level" A..= (100 :: Int)
                     , "ability" A..= (abilityFor sp :: T.Text), "item" A..= ("" :: T.Text), "evs" A..= A.object [(fromString k) A..= (0 :: Int) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]]])

parserAtomicity :: Dex -> Property
parserAtomicity dex = property $ do
  teams <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  pickSeed <- forAll (Gen.word64 Range.linearBounded)
  ci <- forAll (Gen.element [0, 1, 2, 3 :: Int32])
  known <- forAll (Gen.element [(True, True), (False, False), (True, False), (False, True)])
  cutAt <- forAll (Gen.int (Range.linear 0 100000))
  verdict (withWorld dex teams $ \w -> do
    sp <- playLogged w seed pickSeed
    txt <- readBytes True (\buf len needed -> psLogText sp ci buf len needed)
    let ls = logLines txt
    -- a fork evolves independently of its original: the fork is fed a different text first (the later half of the lines, whatever its status), and
    -- the original then gives what a parser that never had a fork gives; a second fork, made before the original is fed, gives the same after it
    do
      p0 <- parserH w ci known
      f0 <- forkParser w p0
      f1 <- forkParser w p0
      ref0 <- parserH w ci known
      _ <- feedRaw f0 (BS.intercalate "\n" (drop (length ls `div` 2) ls)) 100000
      a0 <- feedOk p0 (BS.intercalate "\n" ls)
      r0 <- feedOk ref0 (BS.intercalate "\n" ls)
      expect (a0 == r0) "a parser whose fork was fed another text gave other messages than a parser without a fork"
      b0 <- feedOk f1 (BS.intercalate "\n" ls)
      expect (a0 == b0) "a fork fed the same lines as its original gave other messages"
      let -- a `|turn|` line corrupted in the number the parser checks
          turns = [i | (i, l) <- zip [0 ..] ls, "|turn|" `BS.isPrefixOf` l]
      case turns of
        [] -> expect False "a log without a turn line"
        _ -> do
          let j = turns !! (cutAt `mod` length turns)
              k = cutAt `mod` (j + 1)
              (before, rest) = splitAt k ls
              join' = BS.intercalate "\n"
              bad = join' (take (j - k) rest ++ ["|turn|x1"] ++ drop (j - k + 1) rest)
          p <- parserH w ci known
          _ <- feedOk p (join' before)
          ref <- forkParser w p
          -- the malformed line: PS_ERR_PARSE, with the line number and the line, and nothing written
          (r, _, out) <- feedRaw p bad 100000
          expect (r == psErrParse && BS.null out) ("a malformed line returned " ++ show r)
          msg <- lastError
          expect (("line " ++ show (j - k + 1) ++ ": ") `isInfixOf` msg && "|turn|x1" `isInfixOf` msg) ("the error does not name the line: " ++ msg)
          -- afterwards the parser is as a parser that never saw it
          let good = join' rest
          want <- feedOk ref good
          (rn, needed, _) <- feedRaw p good 0
          expect (rn == (if needed == 0 then psOk else psErrArg) && needed == BS.length want) "after an error, the size of the rest is not what a parser that never saw it gives"
          -- too little room: PS_ERR_ARG with `needed` set, and the state does not advance
          when (needed > 0) $ do
            (rs, ns, _) <- feedRaw p good (needed - 1)
            expect (rs == psErrArg && ns == needed) "a buffer one byte short was not PS_ERR_ARG with needed set"
          again <- feedOk p good
          expect (again == want) "after an error and a buffer too small, the rest gave other bytes than a parser that never saw them"
          pure ())
  where
    lastError = lastErrorText

-- ---------------------------------------------------------------------------
-- A decoder written from the schema (and only from it)

data TyD = TInt | TBool | TText | TList TyD | TMaybe TyD | TNamed T.Text

instance FromJSON TyD where
  parseJSON v = case v of
    String "int" -> pure TInt
    String "bool" -> pure TBool
    String "text" -> pure TText
    Object o
      | Just x <- KM.lookup "list" o -> TList <$> parseJSON x
      | Just x <- KM.lookup "maybe" o -> TMaybe <$> parseJSON x
      | Just x <- KM.lookup "named" o -> TNamed <$> parseJSON x
    _ -> fail "a type of the schema"

data ConD = ConD T.Text [(Maybe T.Text, TyD)]

instance FromJSON ConD where
  parseJSON = withObject "constructor" $ \o -> do
    name <- o .: "name"
    fs <- o .: "fields"
    ConD name <$> forM fs (withObject "field" (\f -> (,) <$> f .: "name" <*> f .: "type"))

data SchemaD = SchemaD T.Text (M.Map T.Text [ConD])

instance FromJSON SchemaD where
  parseJSON = withObject "schema" $ \o -> do
    root <- o .: "root"
    ts <- o .: "types"
    SchemaD root . M.fromList <$> forM ts (withObject "type" (\t -> (,) <$> t .: "name" <*> t .: "constructors"))

-- | The schema as the library gives it.
schemaFromLibrary :: IO SchemaD
schemaFromLibrary = do
  bs <- readBytes True (\buf len needed -> psMsgSchema buf len needed)
  expect (A.decodeStrict' bs == Just msgSchema) "ps_msg_schema is not the schema of the Haskell layer"
  either (\e -> ioError (userError ("the schema does not parse: " ++ e))) pure (A.eitherDecodeStrict' bs)

-- | A decoded value: the shape of Haskell's derived 'Show'.
data D = DCon T.Text [(Maybe T.Text, D)] | DInt Int64 | DBool Bool | DText T.Text | DList [D] | DMaybe (Maybe D)

type Parser = StateT BS.ByteString (Either String)

takeBytes :: Int -> Parser BS.ByteString
takeBytes n = do
  s <- get
  when (BS.length s < n) (lift (Left "the buffer ends inside a value"))
  let (a, b) = BS.splitAt n s
  put b
  pure a

byteOf :: BS.ByteString -> Word8
byteOf = BS.foldl' (\_ x -> x) 0

leWord :: BS.ByteString -> Word64
leWord = BS.foldr (\x acc -> (acc `shiftL` 8) .|. fromIntegral x) 0

parseTy :: M.Map T.Text [ConD] -> TyD -> Parser D
parseTy ts ty = case ty of
  TInt -> DInt . fromIntegral . leWord <$> takeBytes 8
  TBool -> (\b -> DBool (byteOf b /= 0)) <$> takeBytes 1
  TText -> do
    n <- fromIntegral . leWord <$> takeBytes 4
    t <- takeBytes n
    either (lift . Left . show) (pure . DText) (TE.decodeUtf8' t)
  TList t -> do
    n <- fromIntegral . leWord <$> takeBytes 4
    DList <$> mapM (const (parseTy ts t)) [1 .. (n :: Int)]
  TMaybe t -> do
    tag <- byteOf <$> takeBytes 1
    case tag of
      0 -> pure (DMaybe Nothing)
      1 -> DMaybe . Just <$> parseTy ts t
      _ -> lift (Left "a Maybe tag that is neither 0 nor 1")
  TNamed name -> do
    cons <- maybe (lift (Left ("no type " ++ T.unpack name))) pure (M.lookup name ts)
    i <- fromIntegral . leWord <$> takeBytes 2
    case drop i cons of
      ConD cname fs : _ -> DCon cname <$> mapM (\(fname, t) -> (,) fname <$> parseTy ts t) fs
      [] -> lift (Left ("constructor " ++ show i ++ " of " ++ T.unpack name ++ " does not exist"))

-- | The messages of a binary log, each as the text of its derived @show@.
decodeLog :: SchemaD -> BS.ByteString -> Either String [String]
decodeLog (SchemaD root ts) bs = flip evalStateT bs $ do
  n <- fromIntegral . leWord <$> takeBytes 4
  ms <- mapM (const (parseTy ts (TNamed root))) [1 .. (n :: Int)]
  rest <- get
  unless (BS.null rest) (lift (Left "bytes after the last message"))
  pure [showD 0 m "" | m <- ms]

-- | Haskell's derived 'Show' for the value: a record with its field names, a constructor with its arguments at precedence 11, a negative number in parentheses.
showD :: Int -> D -> ShowS
showD d v = case v of
  DInt n -> showsPrec d n
  DBool b -> shows b
  DText t -> shows t
  DList xs -> showListWith (showD 0) xs
  DMaybe Nothing -> showString "Nothing"
  DMaybe (Just x) -> showParen (d >= 11) (showString "Just " . showD 11 x)
  DCon n [] -> showString (T.unpack n)
  DCon n fs
    | all (isJust . fst) fs -> showParen (d >= 11) (showString (T.unpack n) . showString " {" . showString (intercalate ", " [maybe "" T.unpack f ++ " = " ++ showD 0 x "" | (f, x) <- fs]) . showString "}")
    | otherwise -> showParen (d >= 11) (showString (T.unpack n) . foldr (\(_, x) k -> showString " " . showD 11 x . k) id fs)

-- ---------------------------------------------------------------------------
-- ps_damage_batch

-- | The call against 'damageBatch' on the handle's battle, at a request of any kind, with replacement teams as handles, and the argument errors.
damageBatchCall :: Dex -> Property
damageBatchCall dex = property $ do
  w <- forAll (Gen.element [AtPreview, AtMove, AtSwitch, AtAny])
  b <- genPointWith dex (teamsGen dex) w
  cells <- forAll (genCells b)
  (r1, r2) <- forAll (genReplacements dex b)
  -- the teams of the handle (its battle is replaced by the point below), and cells the generator does not make: a player or a Tera flag that is not 0, 1 or 2, and indexes far out of range
  teams <- forAll (genTeams dex)
  extra <- forAll (Gen.list (Range.linear 0 4) (Gen.list (Range.singleton 5) (Gen.int32 (Range.linear (-3) 9))))
  let rows = [[if dcPlayer c == P1 then 1 else 2, fromIntegral (dcMon c), fromIntegral (dcSlot c), if dcTera c then 1 else 0, fromIntegral (dcFoe c)] | c <- cells] ++ extra
      n = length rows
      flat = concat rows
      expectedOut = concatMap batchRow (SV.toList (damageBatch dex b r1 r2 (SV.fromList (map batchCell rows))))
      sentinel = 0x5A5A5A5A :: Int32
      sizeOf p = SV.length (sMons (sideOf p b))
      nullTeam = castPtrToStablePtr nullPtr :: StablePtr Team
  verdict (withWorld dex teams $ \wd -> do
    sp <- newBattleH wd 1
    ref <- deRefStablePtr sp
    modifyIORef' ref (\c -> c {cBattle = b})
    before <- snapshot <$> cellOf sp
    s1 <- traverse newStablePtr r1
    s2 <- traverse newStablePtr r2
    let h1 = fromMaybe nullTeam s1
        h2 = fromMaybe nullTeam s2
    allocaBytes (4 * max 1 (3 * n)) $ \outRaw -> do
      let out = castPtr outRaw :: Ptr Int32
          clear = forM_ [0 .. 3 * n - 1] (\i -> pokeByteOff out (4 * i) sentinel)
          untouched what = do
            vals <- peekArray (3 * n) out
            expect (all (== sentinel) vals) (what ++ " wrote to out")
      clear
      -- the rows are the engine's
      r <- withArray flat (\cellPtr -> psDamageBatch sp h1 h2 (fromIntegral n) cellPtr out)
      expect (r == psOk) ("ps_damage_batch returned " ++ show r)
      got <- peekArray (3 * n) out
      expect (got == expectedOut) ("the rows differ from damageBatch's: " ++ show (take 12 got) ++ " against " ++ show (take 12 expectedOut))
      after <- snapshot <$> cellOf sp
      expect (after == before) "ps_damage_batch changed the handle"
      -- bad arguments are PS_ERR_ARG and write nothing
      clear
      rn <- withArray flat (\cellPtr -> psDamageBatch sp h1 h2 (-1) cellPtr out)
      expect (rn == psErrArg) ("a negative n returned " ++ show rn)
      when (n > 0) $ do
        rc <- psDamageBatch sp h1 h2 (fromIntegral n) nullPtr out
        expect (rc == psErrArg) ("NULL cells returned " ++ show rc)
        ro <- withArray flat (\cellPtr -> psDamageBatch sp h1 h2 (fromIntegral n) cellPtr nullPtr)
        expect (ro == psErrArg) ("NULL out returned " ++ show ro)
      rb <- withArray flat (\cellPtr -> psDamageBatch (castPtrToStablePtr nullPtr) h1 h2 (fromIntegral n) cellPtr out)
      expect (rb == psErrArg) ("a NULL battle returned " ++ show rb)
      untouched "a call with a bad argument"
      -- no cells need no arrays
      r0 <- psDamageBatch sp h1 h2 0 nullPtr nullPtr
      expect (r0 == psOk) ("n of 0 with NULL arrays returned " ++ show r0)
      -- a team of another size than the side's
      forM_ [P1, P2] $ \p -> when (sizeOf p >= 2) $ case parseTeam dex (Array (V.fromList [ownSetJson dex b p o | o <- [0 .. sizeOf p - 2]])) of
        Left _ -> pure ()
        Right short -> do
          ss <- newStablePtr short
          rw <- withArray flat (\cellPtr -> psDamageBatch sp (if p == P1 then ss else nullTeam) (if p == P2 then ss else nullTeam) (fromIntegral n) cellPtr out)
          psTeamFree ss
          expect (rw == psErrArg) ("a team of the wrong size returned " ++ show rw)
          untouched "a team of the wrong size"
          msg <- allocaBytes 256 $ \buf -> fillBytes buf 0 256 >> psLastError buf 256 >> BS.packCString (castPtr buf)
          expect (not (BS.null msg)) "no error message after a bad argument"
    mapM_ psTeamFree (maybe [] pure s1 ++ maybe [] pure s2))
