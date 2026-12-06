{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- | Speed pass, work package 2: the stored event masks, and 'eventHeard', which reads them.
--
-- 'eventHeard' answers "does any effect that @findEventHandlers@ reads have a handler for this event, under any prefix"
-- ('Engine.Dex.cnEvents'). The answer is a function of the effects in reach, so it is kept where the effects are:
--
-- * 'monHeard' of a Pokemon: the union over its status condition, volatiles, ability and item;
-- * 'sCondsHeard' and 'sSlotHeard' of a side: the union over its side conditions, and over its slot conditions (which only the
--   Pokemon standing in the slot reads);
-- * 'fHeard' of the field: the union over the pseudo-weathers, the weather and the terrain.
--
-- A mask changes exactly when the set of effects changes, so every write of 'monStatus', 'monVolatiles', 'monAbility', 'monItem',
-- 'sConds', 'sSlotConds', 'fPseudo', 'fWeather' or 'fTerrain' is followed by the matching @refresh@ here (a removal cannot be
-- subtracted from a union, and a holder has few effects, so each recomputes from scratch). A mask that is wrongly empty would
-- skip handlers and diverge; one that is wrongly full only costs time, so a site that is unsure refreshes. Changing an
-- 'EffectState' (a duration, a counter) changes no mask. A property checks every mask at every decision point of the random
-- playouts, and the @checkmemo@ cabal flag makes every call of 'eventHeard' compare its answer with 'eventHeardScan'.
module Engine.Heard
  ( statusCond
    -- * The test
  , eventHeard
  , eventHeardScan
    -- * Refreshing the masks
  , refreshMonHeard
  , refreshSideConds
  , refreshSlotConds
  , refreshFieldHeard
  , refreshHeard
    -- * Recomputing them (what the stored ones must equal)
  , monHeardMask
  , sideCondsHeardMask
  , slotCondsHeardMask
  , fieldHeardMask
  ) where

import Data.Bits ((.&.), (.|.))
import qualified Data.Vector.Strict as SV
import Data.Word (Word64)

import Engine.Dex
import Engine.Event
import Engine.State

-- | The condition of a status, if it has one ('StatusNone' and the @fnt@ marker have no handlers).
statusCond :: MonStatus -> Maybe CondId
statusCond s = case s of
  StatusBrn -> Just CBrn
  StatusPar -> Just CPar
  StatusPsn -> Just CPsn
  StatusTox -> Just CTox
  StatusFrz -> Just CFrz
  StatusSlp -> Just CSlp -- slice 9b
  StatusNone -> Nothing
  StatusFainted -> Nothing

-- ---------------------------------------------------------------------------
-- The masks

noMask :: EvMask
noMask = EvMask 0 0

evMaskUnion :: EvMask -> EvMask -> EvMask
evMaskUnion (EvMask a b) (EvMask c d) = EvMask (a .|. c) (b .|. d)
{-# INLINE evMaskUnion #-}

-- | The events an effect has a handler for under any prefix; none for an effect the dex does not have.
effectMask :: Dex -> EffectKey -> EvMask
effectMask dx key = maybe noMask cnEvents (effectOf dx key)
{-# INLINE effectMask #-}

-- | The union over a Pokemon's status condition, volatiles, ability and item (not its slot conditions).
monHeardMask :: Dex -> Mon -> EvMask
monHeardMask dx m =
  let st = maybe noMask (effectMask dx . EffectKey EffStatus . fromEnum) (statusCond (monStatus m))
      vs = SV.foldl' (\acc (Volatile i _) -> evMaskUnion acc (effectMask dx (EffectKey EffVolatile i))) st (monVolatiles m)
      ab = evMaskUnion vs (effectMask dx (EffectKey EffAbility (monAbility m)))
   in if monItem m /= noItem then evMaskUnion ab (effectMask dx (EffectKey EffItem (monItem m))) else ab

-- | The union over a side's conditions.
sideCondsHeardMask :: Dex -> Side -> EvMask
sideCondsHeardMask dx s = SV.foldl' (\acc (CondEntry i _) -> evMaskUnion acc (effectMask dx (EffectKey EffSideCond i))) noMask (sConds s)

-- | The union over a side's slot conditions.
slotCondsHeardMask :: Dex -> Side -> EvMask
slotCondsHeardMask dx s = SV.foldl' (\acc (CondEntry i _) -> evMaskUnion acc (effectMask dx (EffectKey EffSlotCond i))) noMask (sSlotConds s)

-- | The union over the field's pseudo-weathers, weather and terrain.
fieldHeardMask :: Dex -> Field -> EvMask
fieldHeardMask dx f =
  let ps = SV.foldl' (\acc (CondEntry i _) -> evMaskUnion acc (effectMask dx (EffectKey EffPseudoWeather i))) noMask (fPseudo f)
      w = if fWeather f /= noCond then evMaskUnion ps (effectMask dx (EffectKey EffWeather (fWeather f))) else ps
   in if fTerrain f /= noCond then evMaskUnion w (effectMask dx (EffectKey EffTerrain (fTerrain f))) else w

-- | Recompute the stored mask after a write of the Pokemon's status, volatiles, ability or item.
refreshMonHeard :: Dex -> Mon -> Mon
refreshMonHeard dx m = m {monHeard = monHeardMask dx m}

-- | Recompute the stored mask after a write of 'sConds'.
refreshSideConds :: Dex -> Side -> Side
refreshSideConds dx s = s {sCondsHeard = sideCondsHeardMask dx s}

-- | Recompute the stored mask after a write of 'sSlotConds'.
refreshSlotConds :: Dex -> Side -> Side
refreshSlotConds dx s = s {sSlotHeard = slotCondsHeardMask dx s}

-- | Recompute the stored mask after a write of 'fPseudo', 'fWeather' or 'fTerrain'.
refreshFieldHeard :: Dex -> Field -> Field
refreshFieldHeard dx f = f {fHeard = fieldHeardMask dx f}

-- | Every mask of the battle, recomputed. For a state that was built or edited without the refreshes (a test's setup).
refreshHeard :: Dex -> Battle -> Battle
refreshHeard dx b = b {bP1 = side (bP1 b), bP2 = side (bP2 b), bField = refreshFieldHeard dx (bField b)}
  where
    side s = refreshSlotConds dx (refreshSideConds dx s {sMons = SV.map (refreshMonHeard dx) (sMons s)})

-- ---------------------------------------------------------------------------
-- The test

-- | Whether 'findEventHandlers' can find anything: whether any effect it reads (those of the target, of the source and of
-- the Pokemon in play, the side conditions of both sides and the field's conditions) has a handler for the event under
-- any prefix ('cnEvents'). False means the list is empty; true only means it has to be built.
-- It ORs the stored masks of what the scan ('eventHeardScan') reads, and tests the event's bit once. A Pokemon's reach is its
-- own mask and, when it is the one in its side's slot, the side's slot conditions. A side contributes its conditions, and its
-- active Pokemon once it has one (the target and the source are read whether or not they are active, as the scan does).
-- The dex is read only by the @checkmemo@ build, which compares the answer with the scan's at every call.
eventHeard :: Dex -> Battle -> EventId -> Actor -> Maybe Actor -> Bool
#ifdef CHECKMEMO
eventHeard dx b ev target source
  | stored == scan = stored
  | otherwise = error ("checkmemo: eventHeard " ++ show ev ++ " for " ++ show target ++ " (source " ++ show source ++ "): the stored masks say " ++ show stored ++ ", the scan says " ++ show scan)
  where
    stored = eventHeardMasks b ev target source
    scan = eventHeardScan dx b ev target source
#else
eventHeard _ b ev target source = eventHeardMasks b ev target source
{-# INLINE eventHeard #-}
#endif

-- Each side's reach is read once. The union is the same as reading the target's and the source's reach as well: 'sideReach' of a
-- side holds 'reachOf' of the Pokemon @Actor p (activeOrig s)@ exactly when 'sHasActive' is set, so a target or source @Actor p o@
-- with @sHasActive s && activeOrig s == o@ is already in the union, and its own reach is left out. Every other one adds its
-- own reach: a benched or fainted Pokemon (its own mask only), a Pokemon of a side without an active one (whose 'reachOf' still
-- adds the slot conditions when its orig is the slot's, which 'sideReach' does not), and so on. A target and a source that are the same Pokemon, or on the
-- same side, only repeat a term of the union. No source adds nothing.
eventHeardMasks :: Battle -> EventId -> Actor -> Maybe Actor -> Bool
eventHeardMasks b ev target source =
  let !(EvMask qlo qhi) = evBit (fromEnum ev)
      !(EvMask l1 h1) = extraReach b target
      !(EvMask l2 h2) = case source of
        Just a -> extraReach b a
        Nothing -> noMask
      !(EvMask l3 h3) = sideReach b P1
      !(EvMask l4 h4) = sideReach b P2
      !(EvMask l5 h5) = fHeard (bField b)
   in ((l1 .|. l2 .|. l3 .|. l4 .|. l5) .&. qlo) .|. ((h1 .|. h2 .|. h3 .|. h4 .|. h5) .&. qhi) /= 0

-- | 'reachOf' of a Pokemon that 'sideReach' does not already hold: none for its side's active Pokemon.
extraReach :: Battle -> Actor -> EvMask
extraReach b a@(Actor p o) =
  let !s = sideOf p b
   in if sHasActive s && activeOrig s == o then noMask else reachOf b a
{-# INLINE extraReach #-}

-- | What 'pokemonHandlersOnto' reads for a Pokemon: its own effects and, when it is in the slot, the slot conditions.
reachOf :: Battle -> Actor -> EvMask
reachOf b (Actor p o) =
  let !s = sideOf p b
      !(EvMask l h) = monHeard (sMons s SV.! o)
   in if activeOrig s == o
        then let !(EvMask sl sh) = sSlotHeard s in EvMask (l .|. sl) (h .|. sh)
        else EvMask l h
{-# INLINE reachOf #-}

-- | A side's conditions, and its active Pokemon once it has one.
sideReach :: Battle -> Player -> EvMask
sideReach b p =
  let !s = sideOf p b
      !(EvMask cl ch) = sCondsHeard s
   in if sHasActive s
        then let !(EvMask l h) = reachOf b (Actor p (activeOrig s)) in EvMask (cl .|. l) (ch .|. h)
        else EvMask cl ch
{-# INLINE sideReach #-}

-- | The scan the masks stand for: the effects are loaded from the dex and their 'cnEvents' tested one by one. Kept for the
-- property and the @checkmemo@ build.
-- A Pokemon is scanned once: the target and the source come first, and a side's active Pokemon that is one of them is
-- already known to hold nothing (the scan stops at the first that does), so it is not scanned again.
eventHeardScan :: Dex -> Battle -> EventId -> Actor -> Maybe Actor -> Bool
eventHeardScan dx b ev target source =
  let !(EvMask qlo qhi) = evBit (fromEnum ev)
   in monHeardScan dx b qlo qhi target
        || maybe False (monHeardScan dx b qlo qhi) source
        || sideHeardScan dx b qlo qhi target source P1
        || sideHeardScan dx b qlo qhi target source P2
        || fieldHeardScan dx b qlo qhi

-- | Whether the effect has a handler for the queried event (its 'cnEvents' has the bit).
effectHeardScan :: Dex -> Word64 -> Word64 -> EffectKey -> Bool
effectHeardScan dx !qlo !qhi key = case effectOf dx key of
  Just cn -> evMaskHas (cnEvents cn) (EvMask qlo qhi)
  Nothing -> False
{-# INLINE effectHeardScan #-}

-- | The effects 'pokemonHandlersOnto' reads for a Pokemon: its status, volatiles, ability, item and slot conditions.
monHeardScan :: Dex -> Battle -> Word64 -> Word64 -> Actor -> Bool
monHeardScan dx b !qlo !qhi a@(Actor p o) =
  let !m = monOf b a
      !s = sideOf p b
   in maybe False (effectHeardScan dx qlo qhi . EffectKey EffStatus . fromEnum) (statusCond (monStatus m))
        || SV.any (\(Volatile i _) -> effectHeardScan dx qlo qhi (EffectKey EffVolatile i)) (monVolatiles m)
        || effectHeardScan dx qlo qhi (EffectKey EffAbility (monAbility m))
        || (monItem m /= noItem && effectHeardScan dx qlo qhi (EffectKey EffItem (monItem m)))
        -- slice 9e: the slot conditions of the slot the Pokemon is in ('slotHandlersOnto')
        || (not (SV.null (sSlotConds s)) && activeOrig s == o && SV.any (\(CondEntry i _) -> effectHeardScan dx qlo qhi (EffectKey EffSlotCond i)) (sSlotConds s))

-- | A side's active Pokemon and its conditions. The active Pokemon is skipped when it is the event's target or source: 'eventHeardScan' has
-- scanned those two first and got False.
sideHeardScan :: Dex -> Battle -> Word64 -> Word64 -> Actor -> Maybe Actor -> Player -> Bool
sideHeardScan dx b !qlo !qhi target source p =
  let !s = sideOf p b
      a = Actor p (activeOrig s)
   in (sHasActive s && a /= target && maybe True (/= a) source && monHeardScan dx b qlo qhi a)
        || SV.any (\(CondEntry i _) -> effectHeardScan dx qlo qhi (EffectKey EffSideCond i)) (sConds s)

-- | The field's pseudo-weathers, weather and terrain.
fieldHeardScan :: Dex -> Battle -> Word64 -> Word64 -> Bool
fieldHeardScan dx b !qlo !qhi =
  let !f = bField b
   in SV.any (\(CondEntry i _) -> effectHeardScan dx qlo qhi (EffectKey EffPseudoWeather i)) (fPseudo f)
        || (fWeather f /= noCond && effectHeardScan dx qlo qhi (EffectKey EffWeather (fWeather f)))
        || (fTerrain f /= noCond && effectHeardScan dx qlo qhi (EffectKey EffTerrain (fTerrain f)))
