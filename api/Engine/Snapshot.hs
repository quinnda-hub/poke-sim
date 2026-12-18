{-# LANGUAGE BangPatterns, OverloadedStrings #-}
-- | A flat, versioned, read-only image of a 'Battle' as 32-bit integers, and the static tables its ids index.
--
-- Any consumer that wants the battle state as numbers (a vectorising reader, a native one over the C ABI) reads this instead of
-- the Haskell types: every word is a field of the engine's own state, with ids in the engine's own id spaces (the species, move, item,
-- ability, type, condition and field-condition tables of the 'Dex', which 'dexTables' exports as integers and 'dexName' names).
-- Nothing is derived beyond what the engine itself computes (the current types, the speed it sorts by, whether the active Pokemon is
-- trapped as its request says at a move request).
--
-- The layout is version 1 ('snapshotVersion'): 'snapshotWords' words, a header, then side 1 and side 2, each a block of side fields
-- and six Pokemon blocks in team (original) order. The offsets and codes are in @include/pokesim_snapshot.h@ as @#define@s, and
-- 'snapshotLayout' lists the same names and values (a test compares the two); 'docs/ffi.md' describes each word. A value of -1 is
-- "none" unless a word says otherwise. A list that has a fixed capacity keeps the engine's insertion order; entries beyond the
-- capacity are dropped, and the word that counts the list holds the true count.
--
-- Writing a snapshot changes nothing in the battle and draws nothing.
module Engine.Snapshot
  ( -- * The snapshot
    snapshotVersion
  , snapshotWords
  , writeSnapshot
  , snapshot
    -- * The static tables
  , DexTables (..)
  , Table (..)
  , dexTables
  , tableOfKind
  , dexName
    -- * The layout, by name
  , snapshotLayout
  ) where

import Control.Monad (when)
import Data.Bits (shiftL, (.|.))
import Data.Int (Int32)
import qualified Data.Map.Strict as M
import qualified Data.List as L
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import Foreign.ForeignPtr (mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff)
import System.IO.Unsafe (unsafePerformIO)

import Engine.Choice (Request (..), RequestKind (..), request)
import Engine.Damage (monTypes)
import Engine.Dex
import Engine.Event (CondId (CSubstitute), lockVolatiles)
import Engine.Rule (Hits (..), MoveRule (..))
import Engine.State

-- ---------------------------------------------------------------------------
-- The layout

-- | The layout version, word 0 of every snapshot.
snapshotVersion :: Int
snapshotVersion = 1

-- | The number of 32-bit words of a snapshot: the header, then two sides.
snapshotWords :: Int
snapshotWords = headerWords + 2 * sideWords

headerWords, sideWords, monWords, entryWords :: Int
headerWords = 48
sideWords = soMons0 + 6 * monWords
monWords = 112
entryWords = 4

-- Header words.
hVersion, hTurn, hMidTurn, hRequest, hAsked1, hAsked2, hResult, hWeather, hWeatherDur, hTerrain, hTerrainDur, hPseudoCount, hPseudo :: Int
hVersion = 0
hTurn = 1
hMidTurn = 2
hRequest = 3
hAsked1 = 4
hAsked2 = 5
hResult = 6
hWeather = 7
hWeatherDur = 8
hTerrain = 9
hTerrainDur = 10
hPseudoCount = 11
hPseudo = 16

pseudoCap, sideCondCap, slotCondCap, volatileCap, moveCap :: Int
pseudoCap = 8
sideCondCap = 12
slotCondCap = 4
volatileCap = 12
moveCap = 4

-- Side words (relative to the start of the side block).
soActive, soSlots0, soLeftW, soTeraUsedW, soTotalFaintedW, soFaintedLastW, soSideCondCount, soSlotCondCount, soSideConds, soSlotConds, soMons0 :: Int
soActive = 0
soSlots0 = 1
soLeftW = 7
soTeraUsedW = 8
soTotalFaintedW = 9
soFaintedLastW = 10
soSideCondCount = 11
soSlotCondCount = 12
soSideConds = 16
soSlotConds = 64
soMons0 = 80

-- Pokemon words (relative to the start of the Pokemon block).
mSpecies, mBaseSpecies, mLevel, mGender, mHp, mMaxHp, mStatus, mStatusDur, mStatusA, mStatusB, mFainted, mActive, mActiveTurns, mTrapped, mTera, mTeraType,
  mType1, mType2, mType3, mItem, mAbility, mBaseAbility, mLastMove, mItemA, mStats, mSpeed, mBoosts, mMoveCount, mMoves, mVolatileCount, mSubHp, mVolatiles :: Int
mSpecies = 0
mBaseSpecies = 1
mLevel = 2
mGender = 3
mHp = 4
mMaxHp = 5
mStatus = 6
mStatusDur = 7
mStatusA = 8
mStatusB = 9
mFainted = 10
mActive = 11
mActiveTurns = 12
mTrapped = 13
mTera = 14
mTeraType = 15
mType1 = 16
mType2 = 17
mType3 = 18
mItem = 19
mAbility = 20
mBaseAbility = 21
mLastMove = 22
mItemA = 23
mStats = 24
mSpeed = 29
mBoosts = 30
mMoveCount = 37
mMoves = 38
mVolatileCount = 58
mSubHp = 59
mVolatiles = 64

moveSlotWords :: Int
moveSlotWords = 5

-- Dex table kinds, name kinds and move flag bits.
kindCounts, kindSpecies, kindMoves, kindTypeChart, kindItems, kindAbilities :: Int
kindCounts = 0
kindSpecies = 1
kindMoves = 2
kindTypeChart = 3
kindItems = 4
kindAbilities = 5

nameSpecies, nameMoves, nameItems, nameAbilities, nameTypes, nameConds, nameFieldConds, nameNatures :: Int
nameSpecies = 1
nameMoves = 2
nameItems = 3
nameAbilities = 4
nameTypes = 5
nameConds = 6
nameFieldConds = 7
nameNatures = 8

-- | Every named constant of the layout, in the order of @include/pokesim_snapshot.h@: the name of the @#define@ and its value.
snapshotLayout :: [(String, Int)]
snapshotLayout =
  [ ("PS_SNAP_VERSION", snapshotVersion)
  , ("PS_SNAP_WORDS", snapshotWords)
  , ("PS_SNAP_HEADER_WORDS", headerWords)
  , ("PS_SNAP_SIDE_WORDS", sideWords)
  , ("PS_SNAP_MON_WORDS", monWords)
  , ("PS_SNAP_ENTRY_WORDS", entryWords)
  , ("PS_SNAP_SIDE1", headerWords)
  , ("PS_SNAP_SIDE2", headerWords + sideWords)
  , ("PS_SNAP_H_VERSION", hVersion)
  , ("PS_SNAP_H_TURN", hTurn)
  , ("PS_SNAP_H_MID_TURN", hMidTurn)
  , ("PS_SNAP_H_REQUEST", hRequest)
  , ("PS_SNAP_H_ASKED_P1", hAsked1)
  , ("PS_SNAP_H_ASKED_P2", hAsked2)
  , ("PS_SNAP_H_RESULT", hResult)
  , ("PS_SNAP_H_WEATHER", hWeather)
  , ("PS_SNAP_H_WEATHER_DURATION", hWeatherDur)
  , ("PS_SNAP_H_TERRAIN", hTerrain)
  , ("PS_SNAP_H_TERRAIN_DURATION", hTerrainDur)
  , ("PS_SNAP_H_PSEUDO_COUNT", hPseudoCount)
  , ("PS_SNAP_H_PSEUDO", hPseudo)
  , ("PS_SNAP_PSEUDO_CAP", pseudoCap)
  , ("PS_SNAP_S_ACTIVE", soActive)
  , ("PS_SNAP_S_SLOTS", soSlots0)
  , ("PS_SNAP_S_LEFT", soLeftW)
  , ("PS_SNAP_S_TERA_USED", soTeraUsedW)
  , ("PS_SNAP_S_TOTAL_FAINTED", soTotalFaintedW)
  , ("PS_SNAP_S_FAINTED_LAST_TURN", soFaintedLastW)
  , ("PS_SNAP_S_COND_COUNT", soSideCondCount)
  , ("PS_SNAP_S_SLOT_COND_COUNT", soSlotCondCount)
  , ("PS_SNAP_S_CONDS", soSideConds)
  , ("PS_SNAP_S_COND_CAP", sideCondCap)
  , ("PS_SNAP_S_SLOT_CONDS", soSlotConds)
  , ("PS_SNAP_S_SLOT_COND_CAP", slotCondCap)
  , ("PS_SNAP_S_MONS", soMons0)
  , ("PS_SNAP_M_SPECIES", mSpecies)
  , ("PS_SNAP_M_BASE_SPECIES", mBaseSpecies)
  , ("PS_SNAP_M_LEVEL", mLevel)
  , ("PS_SNAP_M_GENDER", mGender)
  , ("PS_SNAP_M_HP", mHp)
  , ("PS_SNAP_M_MAX_HP", mMaxHp)
  , ("PS_SNAP_M_STATUS", mStatus)
  , ("PS_SNAP_M_STATUS_DURATION", mStatusDur)
  , ("PS_SNAP_M_STATUS_A", mStatusA)
  , ("PS_SNAP_M_STATUS_B", mStatusB)
  , ("PS_SNAP_M_FAINTED", mFainted)
  , ("PS_SNAP_M_ACTIVE", mActive)
  , ("PS_SNAP_M_ACTIVE_TURNS", mActiveTurns)
  , ("PS_SNAP_M_TRAPPED", mTrapped)
  , ("PS_SNAP_M_TERASTALLIZED", mTera)
  , ("PS_SNAP_M_TERA_TYPE", mTeraType)
  , ("PS_SNAP_M_TYPES", mType1)
  , ("PS_SNAP_M_ITEM", mItem)
  , ("PS_SNAP_M_ABILITY", mAbility)
  , ("PS_SNAP_M_BASE_ABILITY", mBaseAbility)
  , ("PS_SNAP_M_LAST_MOVE", mLastMove)
  , ("PS_SNAP_M_ITEM_A", mItemA)
  , ("PS_SNAP_M_STATS", mStats)
  , ("PS_SNAP_M_SPEED", mSpeed)
  , ("PS_SNAP_M_BOOSTS", mBoosts)
  , ("PS_SNAP_M_MOVE_COUNT", mMoveCount)
  , ("PS_SNAP_M_MOVES", mMoves)
  , ("PS_SNAP_M_MOVE_WORDS", moveSlotWords)
  , ("PS_SNAP_M_MOVE_CAP", moveCap)
  , ("PS_SNAP_M_VOLATILE_COUNT", mVolatileCount)
  , ("PS_SNAP_M_SUBSTITUTE_HP", mSubHp)
  , ("PS_SNAP_M_VOLATILES", mVolatiles)
  , ("PS_SNAP_M_VOLATILE_CAP", volatileCap)
  , ("PS_SNAP_REQ_NONE", 0)
  , ("PS_SNAP_REQ_PREVIEW", 1)
  , ("PS_SNAP_REQ_MOVE", 2)
  , ("PS_SNAP_REQ_SWITCH", 3)
  , ("PS_SNAP_RESULT_ONGOING", 0)
  , ("PS_SNAP_RESULT_P1", 1)
  , ("PS_SNAP_RESULT_P2", 2)
  , ("PS_SNAP_RESULT_TIE", 3)
  , ("PS_SNAP_STATUS_NONE", 0)
  , ("PS_SNAP_STATUS_BRN", 1)
  , ("PS_SNAP_STATUS_PAR", 2)
  , ("PS_SNAP_STATUS_PSN", 3)
  , ("PS_SNAP_STATUS_TOX", 4)
  , ("PS_SNAP_STATUS_FRZ", 5)
  , ("PS_SNAP_STATUS_SLP", 6)
  , ("PS_DEX_COUNTS", kindCounts)
  , ("PS_DEX_SPECIES", kindSpecies)
  , ("PS_DEX_MOVES", kindMoves)
  , ("PS_DEX_TYPE_CHART", kindTypeChart)
  , ("PS_DEX_ITEMS", kindItems)
  , ("PS_DEX_ABILITIES", kindAbilities)
  , ("PS_DEX_COUNTS_COLS", 8)
  , ("PS_DEX_COUNT_SPECIES", 0)
  , ("PS_DEX_COUNT_MOVES", 1)
  , ("PS_DEX_COUNT_ITEMS", 2)
  , ("PS_DEX_COUNT_ABILITIES", 3)
  , ("PS_DEX_COUNT_TYPES", 4)
  , ("PS_DEX_COUNT_CONDS", 5)
  , ("PS_DEX_COUNT_FIELD_CONDS", 6)
  , ("PS_DEX_COUNT_NATURES", 7)
  , ("PS_DEX_SPECIES_COLS", 11)
  , ("PS_DEX_SPECIES_BASE_HP", 0)
  , ("PS_DEX_SPECIES_BASE_ATK", 1)
  , ("PS_DEX_SPECIES_BASE_DEF", 2)
  , ("PS_DEX_SPECIES_BASE_SPA", 3)
  , ("PS_DEX_SPECIES_BASE_SPD", 4)
  , ("PS_DEX_SPECIES_BASE_SPE", 5)
  , ("PS_DEX_SPECIES_TYPE1", 6)
  , ("PS_DEX_SPECIES_TYPE2", 7)
  , ("PS_DEX_SPECIES_WEIGHT", 8)
  , ("PS_DEX_SPECIES_BASE_SPECIES", 9)
  , ("PS_DEX_SPECIES_SUPPORTED", 10)
  , ("PS_DEX_MOVES_COLS", 16)
  , ("PS_DEX_MOVE_POWER", 0)
  , ("PS_DEX_MOVE_ACCURACY", 1)
  , ("PS_DEX_MOVE_PRIORITY", 2)
  , ("PS_DEX_MOVE_CATEGORY", 3)
  , ("PS_DEX_MOVE_TYPE", 4)
  , ("PS_DEX_MOVE_PP", 5)
  , ("PS_DEX_MOVE_CRIT_RATIO", 6)
  , ("PS_DEX_MOVE_FLAGS", 7)
  , ("PS_DEX_MOVE_TARGET", 8)
  , ("PS_DEX_MOVE_DRAIN_NUM", 9)
  , ("PS_DEX_MOVE_DRAIN_DEN", 10)
  , ("PS_DEX_MOVE_RECOIL_NUM", 11)
  , ("PS_DEX_MOVE_RECOIL_DEN", 12)
  , ("PS_DEX_MOVE_HITS_MIN", 13)
  , ("PS_DEX_MOVE_HITS_MAX", 14)
  , ("PS_DEX_MOVE_SUPPORTED", 15)
  , ("PS_DEX_ITEMS_COLS", 2)
  , ("PS_DEX_ITEM_SUPPORTED", 0)
  , ("PS_DEX_ITEM_FLING_POWER", 1)
  , ("PS_DEX_ABILITIES_COLS", 1)
  , ("PS_DEX_ABILITY_SUPPORTED", 0)
  , ("PS_MOVE_PHYSICAL", 0)
  , ("PS_MOVE_SPECIAL", 1)
  , ("PS_MOVE_STATUS", 2)
  , ("PS_DEXNAME_SPECIES", nameSpecies)
  , ("PS_DEXNAME_MOVES", nameMoves)
  , ("PS_DEXNAME_ITEMS", nameItems)
  , ("PS_DEXNAME_ABILITIES", nameAbilities)
  , ("PS_DEXNAME_TYPES", nameTypes)
  , ("PS_DEXNAME_CONDS", nameConds)
  , ("PS_DEXNAME_FIELD_CONDS", nameFieldConds)
  , ("PS_DEXNAME_NATURES", nameNatures)
  ]
    ++ [ (n, i) | (n, i) <- zip moveFlagNames [0 ..] ]
  where
    moveFlagNames =
      [ "PS_MOVE_FLAG_CONTACT", "PS_MOVE_FLAG_PROTECT", "PS_MOVE_FLAG_SOUND", "PS_MOVE_FLAG_BULLET", "PS_MOVE_FLAG_SLICING"
      , "PS_MOVE_FLAG_POWDER", "PS_MOVE_FLAG_SELF_SWITCH", "PS_MOVE_FLAG_FORCE_SWITCH", "PS_MOVE_FLAG_HEALS"
      , "PS_MOVE_FLAG_SIDE_CONDITION", "PS_MOVE_FLAG_WEATHER", "PS_MOVE_FLAG_TERRAIN", "PS_MOVE_FLAG_SELF_BOOST"
      , "PS_MOVE_FLAG_BREAKS_PROTECT", "PS_MOVE_FLAG_BYPASS_SUBSTITUTE", "PS_MOVE_FLAG_REFLECTABLE"
      ]

-- ---------------------------------------------------------------------------
-- Writing a snapshot

put :: Ptr Int32 -> Int -> Int -> IO ()
put p i v = pokeElemOff p i (fromIntegral v)
{-# INLINE put #-}

putB :: Ptr Int32 -> Int -> Bool -> IO ()
putB p i v = pokeElemOff p i (if v then 1 else 0)
{-# INLINE putB #-}

-- | Write 'snapshotWords' words at the pointer, which must have room for them. The 'Dex' is needed for the current types of each
-- Pokemon ('Engine.Damage.monTypes' reads Arceus's plate and the Terastallized Stellar test from it); no other word reads it.
--
-- A word that no rule fills is 0, and the entries of a list beyond its length start with -1 (the id) and then hold 0s.
writeSnapshot :: Dex -> Battle -> Ptr Int32 -> IO ()
writeSnapshot dx b p = do
  fillBytes p 0 (4 * snapshotWords)
  put p hVersion snapshotVersion
  put p hTurn (bTurn b)
  putB p hMidTurn (bMidTurn b)
  case request b of
    Finished _ -> pure ()
    Awaiting k a1 a2 -> do
      put p hRequest (case k of TeamPreview -> 1; MoveRequest -> 2; SwitchRequest -> 3)
      putB p hAsked1 a1
      putB p hAsked2 a2
  put p hResult $ case bResult b of
    Ongoing -> 0
    Won P1 -> 1
    Won P2 -> 2
    Tied -> 3
  let f = bField b
  put p hWeather (fWeather f)
  when (fWeather f /= noCond) (put p hWeatherDur (esDuration (fWeatherState f)))
  put p hTerrain (fTerrain f)
  when (fTerrain f /= noCond) (put p hTerrainDur (esDuration (fTerrainState f)))
  condEntries p hPseudoCount hPseudo pseudoCap (fPseudo f)
  writeSide dx p headerWords (bP1 b)
  writeSide dx p (headerWords + sideWords) (bP2 b)

-- | A list of condition entries: the true count at @countAt@, then up to @cap@ entries of 4 words (id, duration, esA, esB) from @at@;
-- the unused entries' ids are -1.
condEntries :: Ptr Int32 -> Int -> Int -> Int -> SV.Vector CondEntry -> IO ()
condEntries p countAt at cap v = do
  let n = SV.length v
      k = min n cap
  put p countAt n
  let go !i
        | i >= cap = pure ()
        | i < k = do
            let CondEntry c st = SV.unsafeIndex v i
                o = at + entryWords * i
            put p o c
            put p (o + 1) (esDuration st)
            put p (o + 2) (esA st)
            put p (o + 3) (esB st)
            go (i + 1)
        | otherwise = put p (at + entryWords * i) (-1) >> go (i + 1)
  go 0

writeSide :: Dex -> Ptr Int32 -> Int -> Side -> IO ()
writeSide dx p o s = do
  let slots = sSlots s
      nSlots = U.length slots
  put p (o + soActive) (if sHasActive s && nSlots > 0 then U.unsafeIndex slots 0 else -1)
  let goSlot !i
        | i >= 6 = pure ()
        | otherwise = put p (o + soSlots0 + i) (if i < nSlots then U.unsafeIndex slots i else -1) >> goSlot (i + 1)
  goSlot 0
  put p (o + soLeftW) (sLeft s)
  putB p (o + soTeraUsedW) (sTeraUsed s)
  put p (o + soTotalFaintedW) (sTotalFainted s)
  put p (o + soFaintedLastW) (sFaintedLastTurn s)
  condEntries p (o + soSideCondCount) (o + soSideConds) sideCondCap (sConds s)
  condEntries p (o + soSlotCondCount) (o + soSlotConds) slotCondCap (sSlotConds s)
  let mons = sMons s
      n = min 6 (SV.length mons)
      !activeO = if sHasActive s && nSlots > 0 then U.unsafeIndex slots 0 else -1
      !switchable = anySwitchable s
      goMon !i
        | i >= 6 = pure ()
        | i < n = writeMon dx p (o + soMons0 + monWords * i) (i == activeO) switchable (SV.unsafeIndex mons i) >> goMon (i + 1)
        | otherwise = put p (o + soMons0 + monWords * i + mSpecies) (-1) >> goMon (i + 1)
  goMon 0

-- | A member behind the active one that has not fainted: what the request's @canSwitchIn@ is (pokemon.ts 1113).
anySwitchable :: Side -> Bool
anySwitchable s = go 1
  where
    slots = sSlots s
    mons = sMons s
    go !i
      | i >= U.length slots = False
      | otherwise =
          let o = U.unsafeIndex slots i
           in (o < SV.length mons && monHp (SV.unsafeIndex mons o) > 0) || go (i + 1)

writeMon :: Dex -> Ptr Int32 -> Int -> Bool -> Bool -> Mon -> IO ()
writeMon dx p o isActiveSlot switchable m = do
  put p (o + mSpecies) (monSpecies m)
  put p (o + mBaseSpecies) (monBaseSpecies m)
  put p (o + mLevel) (monLevel m)
  put p (o + mGender) (case monGender m of GenderNone -> 0; GenderM -> 1; GenderF -> 2)
  put p (o + mHp) (monHp m)
  put p (o + mMaxHp) (monMaxHp m)
  let st = monStatus m
      code = case st of
        StatusNone -> 0
        StatusFainted -> 0
        StatusBrn -> 1
        StatusPar -> 2
        StatusPsn -> 3
        StatusTox -> 4
        StatusFrz -> 5
        StatusSlp -> 6 :: Int
      fainted = monFainted m || st == StatusFainted
  put p (o + mStatus) (if fainted then 0 else code)
  when (code /= 0 && not fainted) $ do
    let ss = monStatusState m
    put p (o + mStatusDur) (esDuration ss)
    put p (o + mStatusA) (esA ss)
    put p (o + mStatusB) (esB ss)
  putB p (o + mFainted) fainted
  putB p (o + mActive) (monActive m)
  put p (o + mActiveTurns) (monActiveTurns m)
  putB p (o + mTrapped) (isActiveSlot && monActive m && trappedAsRequested switchable m)
  putB p (o + mTera) (monTerastallized m)
  put p (o + mTeraType) (monTeraType m)
  if plainTypes dx m
    then put p (o + mType1) (monType1 m) >> put p (o + mType2) (monType2 m) >> put p (o + mType3) noType
    else do
      let !(t1, t2, t3) = monTypes dx m
      put p (o + mType1) t1
      put p (o + mType2) t2
      put p (o + mType3) t3
  put p (o + mItem) (monItem m)
  put p (o + mAbility) (monAbility m)
  put p (o + mBaseAbility) (monBaseAbility m)
  put p (o + mLastMove) (monLastMove m)
  put p (o + mItemA) (esA (monItemState m))
  let Stats a d sa sd sp = monStats m
  put p (o + mStats) a
  put p (o + mStats + 1) d
  put p (o + mStats + 2) sa
  put p (o + mStats + 3) sd
  put p (o + mStats + 4) sp
  put p (o + mSpeed) (monSpeed m)
  let Boosts ba bd bsa bsd bsp bacc bev = monBoosts m
  put p (o + mBoosts) ba
  put p (o + mBoosts + 1) bd
  put p (o + mBoosts + 2) bsa
  put p (o + mBoosts + 3) bsd
  put p (o + mBoosts + 4) bsp
  put p (o + mBoosts + 5) bacc
  put p (o + mBoosts + 6) bev
  let moves = monMoves m
      nm = SV.length moves
  put p (o + mMoveCount) nm
  let goMove !i
        | i >= moveCap = pure ()
        | i < nm = do
            let ms = SV.unsafeIndex moves i
                q = o + mMoves + moveSlotWords * i
            put p q (msMove ms)
            put p (q + 1) (msPP ms)
            put p (q + 2) (msMaxPP ms)
            putB p (q + 3) (msDisabled ms)
            putB p (q + 4) (msUsed ms)
            goMove (i + 1)
        | otherwise = put p (o + mMoves + moveSlotWords * i) (-1) >> goMove (i + 1)
  goMove 0
  let vols = monVolatiles m
      nv = SV.length vols
      subId = fromEnum CSubstitute
  put p (o + mVolatileCount) nv
  let goVol !i
        | i >= volatileCap = pure ()
        | i < nv = do
            let Volatile c es = SV.unsafeIndex vols i
                q = o + mVolatiles + entryWords * i
            put p q c
            put p (q + 1) (esDuration es)
            put p (q + 2) (esA es)
            put p (q + 3) (esB es)
            when (c == subId) (put p (o + mSubHp) (esA es))
            goVol (i + 1)
        | otherwise = put p (o + mVolatiles + entryWords * i) (-1) >> goVol (i + 1)
  goVol 0
  -- a Substitute beyond the capacity is still counted in the convenience word
  when (nv > volatileCap) $ case SV.find (\(Volatile c _) -> c == subId) vols of
    Just (Volatile _ es) -> put p (o + mSubHp) (esA es)
    Nothing -> pure ()

-- | The move request's formula for @trapped@ (pokemon.ts 1105-1138, as 'Engine.Request.requestView' reads it), applied at every decision point to the Pokemon on the field in slot 0: a hard lock, a visible trap
-- while a member can come in, or a rejected switch. It equals the request's @trapped@ at a move request; elsewhere no request carries it. It reads the Pokemon's volatiles for the lock ('Engine.Choice.hardLocked') instead of running the event.
trappedAsRequested :: Bool -> Mon -> Bool
trappedAsRequested switchable am =
  holdsLock am || (switchable && monTrapped am && not (monTrapHidden am)) || hasReq reqTrappedNow am

-- | Whether 'Engine.Damage.monTypes' gives the stored types and no third one: not Terastallized, no volatile (Roost is the only listener of the @Type@ event), no added type, and not Multitype on the
-- field (the Arceus condition). Then the answer is the stored pair, which is read without the boxed triple that 'monTypes' returns. A property compares every word with 'monTypes'.
plainTypes :: Dex -> Mon -> Bool
plainTypes dx m =
  not (monTerastallized m) && SV.null (monVolatiles m) && monAddedType m == noType && not (monActive m && monAbility m == dxMultitype dx)
{-# INLINE plainTypes #-}

-- | 'Engine.Choice.hardLocked' (the Pokemon holds a volatile that @LockMove@ listens to), over the same list of volatiles, without boxing an id for each volatile it reads.
holdsLock :: Mon -> Bool
holdsLock m = go 0
  where
    vols = monVolatiles m
    n = SV.length vols
    go !i
      | i >= n = False
      | otherwise = let Volatile c _ = SV.unsafeIndex vols i in U.elem c lockIds || go (i + 1)

lockIds :: U.Vector Int
lockIds = U.fromList (map fromEnum lockVolatiles)
{-# NOINLINE lockIds #-}

-- | The snapshot as a vector of 'snapshotWords' words (for tests and bindings; 'writeSnapshot' writes into a caller's buffer).
snapshot :: Dex -> Battle -> VS.Vector Int32
snapshot dx b = unsafePerformIO $ do
  fp <- mallocForeignPtrArray snapshotWords
  withForeignPtr fp (writeSnapshot dx b)
  pure (VS.unsafeFromForeignPtr0 fp snapshotWords)
{-# NOINLINE snapshot #-}

-- ---------------------------------------------------------------------------
-- The static tables

-- | A table of 32-bit words, row-major.
data Table = Table
  { tabRows :: !Int
  , tabCols :: !Int
  , tabData :: !(U.Vector Int32)
  }
  deriving (Eq, Show)

-- | The tables a snapshot's ids index, built once from a 'Dex'.
--
-- * counts: one row of species, moves, items, abilities, types, conditions ('Engine.Event.CondId'), field conditions, natures;
-- * species: base hp, atk, def, spa, spd, spe, type 1, type 2 (-1 for none), weight in tenths of a kilogram, base species id (-1 if the base species is not in the table), supported;
-- * moves: power, accuracy (-1 never misses), priority, category (0 physical, 1 special, 2 status), type, pp, critical-hit ratio, flag bits (@PS_MOVE_FLAG_*@), target code (the index of
--   Showdown's @target@ in: normal, self, allAdjacentFoes, adjacentFoe, any, all, allAdjacent, allySide, randomNormal, adjacentAlly, scripted, allies, foeSide, allyTeam,
--   adjacentAllyOrSelf; -1 for any other), drain numerator and denominator, recoil numerator and denominator (0, 0 for none), fewest and most hits, supported;
-- * type chart: types by types, the engine's code for (defender row, attacker column): 0 neutral, 1 super effective, 2 resisted, 3 immune;
-- * items: supported, fling power (0 for an item that cannot be flung);
-- * abilities: supported.
data DexTables = DexTables
  { dtCounts :: !Table
  , dtSpecies :: !Table
  , dtMoves :: !Table
  , dtTypeChart :: !Table
  , dtItems :: !Table
  , dtAbilities :: !Table
  }

-- | The table of a kind (@PS_DEX_*@, 0 to 5).
tableOfKind :: DexTables -> Int -> Maybe Table
tableOfKind t k = case k of
  0 -> Just (dtCounts t)
  1 -> Just (dtSpecies t)
  2 -> Just (dtMoves t)
  3 -> Just (dtTypeChart t)
  4 -> Just (dtItems t)
  5 -> Just (dtAbilities t)
  _ -> Nothing

-- | Showdown's move targets, in the order of the target code.
targetNames :: [T.Text]
targetNames =
  [ "normal", "self", "allAdjacentFoes", "adjacentFoe", "any", "all", "allAdjacent", "allySide", "randomNormal", "adjacentAlly", "scripted", "allies", "foeSide", "allyTeam"
  , "adjacentAllyOrSelf" ]

mkTable :: Int -> [[Int]] -> Table
mkTable cols rows = Table (length rows) cols (U.fromList (map fromIntegral (concat rows)))

b2i :: Bool -> Int
b2i x = if x then 1 else 0

-- | The tables of a 'Dex'. Each is built when first read.
dexTables :: Dex -> DexTables
dexTables dx = DexTables
  { dtCounts = mkTable 8
      [ [ V.length (dxSpecies dx), V.length (dxMoves dx), V.length (dxItems dx), V.length (dxAbilities dx), typeCount dx
        , V.length (dxConditions dx), V.length (dxFieldConds dx), V.length (dxNatures dx) ] ]
  , dtSpecies = mkTable 11 (map speciesRow (V.toList (dxSpecies dx)))
  , dtMoves = mkTable 16 (map moveRow (V.toList (dxMoves dx)))
  , dtTypeChart = Table (typeCount dx) (typeCount dx) (U.map fromIntegral (dxTypeChart dx))
  , dtItems = mkTable 2 [[b2i (cnSupported c), maybe 0 flPower (cnFling c)] | c <- V.toList (dxItems dx)]
  , dtAbilities = mkTable 1 [[b2i (cnSupported c)] | c <- V.toList (dxAbilities dx)]
  }
  where
    speciesRow sd =
      U.toList (spBase sd)
        ++ [ spType1 sd, spType2 sd, spWeight sd
           , fromMaybe (-1) (M.lookup (toId (spBaseSpecies sd)) (dxSpeciesIx dx))
           , b2i (spSupported sd) ]
    moveRow mv =
      let r = mvRule mv
          (dn, dd) = fromMaybe (0, 0) (mrDrain r)
          (rn, rd) = fromMaybe (0, 0) (mrRecoil r)
          (h0, h1) = case mrHits r of
            OneHit -> (1, 1)
            FixedHits n -> (n, n)
            TwoToFive -> (2, 5)
          flags =
            foldr (\(i, on) acc -> if on then acc .|. (1 `shiftL` i) else acc) (0 :: Int) (zip [0 ..]
              [ mrContact r, mrProtect r, mrSound r, mrBullet r, mrSlicing r, mrPowder r, mrSelfSwitch r, mrForceSwitch r
              , mrHeal r || mrDrain r /= Nothing, mrSideCondition r /= Nothing, mrWeather r /= Nothing, mrTerrain r /= Nothing
              , not (null (mrSelfBoost r)), mrBreaksProtect r, mrBypassSub r, mrReflectable r ])
          target = maybe (-1) (fromMaybe (-1) . (`L.elemIndex` targetNames)) (dnMoveTargets (dxNames dx) V.!? mvIx mv)
       in [ mvPower mv, mvAccuracy mv, mvPriority mv, if mvStatus mv then 2 else if mvPhysical mv then 0 else 1, mvType mv, mvPP mv
          , mvCritRatio mv, flags, target, dn, dd, rn, rd, h0, h1, b2i (mvSupported mv) ]

-- | The @toID@ name of an entry, by name kind (@PS_DEXNAME_*@: 1 species, 2 moves, 3 items, 4 abilities, 5 types, 6 conditions, 7 field conditions, 8 natures), if the id is in the table.
dexName :: Dex -> Int -> Int -> Maybe T.Text
dexName dx k i = case k of
  1 -> spId <$> dxSpecies dx V.!? i
  2 -> mvId <$> dxMoves dx V.!? i
  3 -> cnId <$> dxItems dx V.!? i
  4 -> cnId <$> dxAbilities dx V.!? i
  5 -> toId <$> dxTypeNames dx V.!? i
  6 -> cnId <$> dxConditions dx V.!? i
  7 -> cnId <$> dxFieldConds dx V.!? i
  8 -> toId <$> dnNatures (dxNames dx) V.!? i
  _ -> Nothing
