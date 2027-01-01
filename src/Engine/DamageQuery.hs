{-# OPTIONS_GHC -fspecialise-aggressively #-}
-- The query runs the engine's own code (the preparation and 'hitDamage') under chance monads of its own, which "Engine.Turn" does not specialise for. With the flag this
-- module compiles the engine functions it reaches once for each of them ('Prep', 'Script'), instead of calling them through dictionaries ("Engine.Dispatch" and
-- "Engine.Queue" expose their unfoldings for this). Compiling this module takes about a minute because of it.
{-# LANGUAGE MagicHash, OverloadedStrings, RankNTypes, UnboxedSums, UnboxedTuples #-}
-- The result's one record constructor has named fields, which makes their selectors partial: they document the three numbers, and are not meant for use on the other constructors.
{-# OPTIONS_GHC -Wno-partial-fields #-}
-- | The damage query: what a move would deal, for every damage roll, with and without a critical hit, computed without a random draw and without
-- changing the battle.
--
-- @'damageQuery' dex battle player slot tera@ asks for the damage that @player@'s active Pokemon's move in move slot @slot@ (0 to 3) would deal to the
-- opposing active Pokemon if that hit happened now, as the first hit of the move, with nothing else happening first. With @tera@ the attacker
-- Terastallizes first ('terastallize' of the turn loop).
--
-- It is valid only at a decision point (the move request both players are asked, between 'Engine.step's), with both active Pokemon present and not
-- fainted, and @slot@ a move slot of the attacker; and, with @tera@, only while the attacker can Terastallize (the request would offer it: the side has not
-- Terastallized, the Pokemon did not transform into Ogerpon or Terapagos, and it is neither locked into a move nor made to Struggle). A slot with no PP left or a
-- disabled move is a move slot all the same: the query answers what the move would do, not whether it can be chosen.
--
-- == What runs
--
-- Everything runs on a copy of the battle that is dropped, so nothing a handler writes (a log line, Tera Shell, a Stellar boost, an item used) leaks. In
-- the order of a use of the move (@useMoveInner@, @trySpreadMoveHit@, @spreadMoveHit@ of battle-actions.ts):
--
-- 1. the optional Terastallization;
-- 2. the move as the turn loop builds it, @setActiveMove@, the @ModifyType@ and @ModifyMove@ events and Struggle's own ('Engine.Turn.prepareMoveInUse'), so
--    that Tera Blast, the -ate abilities, Weather Ball, Hidden Power and kin have the type and power the real use gives them;
-- 3. the @TryMove@ events ('Engine.Dispatch.moveTryMove'): Echoed Voice's chain, the Metronome item's count of consecutive uses, and the moves that fail here
--    (Double Shock and Burn Up without their type: 'DamageNone'). A charge move (Solar Beam, Meteor Beam, Phantom Force, Dive, Electro Shot, ...) answers the
--    hit that follows its charge: the charge turn runs (Meteor Beam's and Electro Shot's Special Attack boost, Power Herb, and the @AfterMove@ events of a use that
--    only charged: the user's Charge ends after Electro Shot), then the second turn's @TryMove@, which removes the charge's volatiles again. A move of `selfdestruct: always` (Explosion, Misty Explosion) then takes the user's HP, as the use does before its
--    hit steps;
-- 4. Fling's @PrepareHit@ (its power comes from the item), then the move's own @PrepareHit@ event and the @PrepareHit@ event of the user's handlers (Protean
--    and Libero change the user's type here, which decides STAB);
-- 5. the type immunity test of the move's type ('Engine.Dispatch.isImmuneEv': type charts, Levitate and the other grounding handlers, Ring Target; a move
--    with @ignoreImmunity@ skips it), which is its own outcome, 'DamageImmune';
-- 6. the move's own @TryHit@ ('Engine.Dispatch.moveTryHit': Brick Break and kin break the target's screens before the damage is read);
-- 7. @getDamage@ ('Engine.Turn.hitDamage': the damage callback, a fixed or level damage, an OHKO move's maximum HP, or the full formula) with @move.hit = 1@.
--
-- What is not run, because it belongs to whether the hit lands or happens at all: the @BeforeMove@ events, PP and Pressure,
-- the move's @onTry@ and @onTryImmunity@ (Sucker Punch, Fake Out and the other moves that fail, which the query answers as if the hit happened), the powder and Prankster immunities, @Invulnerability@, accuracy and a miss, Protect and the other @TryHit@
-- handlers of the target's side (the absorbing abilities such as Water Absorb and Flash Fire, Soundproof, Bulletproof, Psychic Terrain), @TryPrimaryHit@ (a
-- Substitute taking the hit, a type Gem's boost), the level and Ice-type tests of an OHKO move, and the hit count of a multi-hit move. The query sees the decision
-- point's battle, whose turn queue is empty: Bolt Beak and Fishious Rend do not double (unless the target switched in this turn), Payback always doubles (the target
-- has not moved), Avalanche, Revenge and Assurance read the turn as it stands, and Future Sight and Doom Desire are answered as an immediate hit.
--
-- == What the numbers are
--
-- The damage is the raw value @getDamage@ returns: before it is capped at the target's HP, and before every effect of applying it (Focus Sash, Sturdy,
-- Endure, Disguise and Ice Face, a Substitute, the sum of a multi-hit move, Parental Bond). A 'DamageRolls' lists the 16 values for the random factor
-- @random(16)@ in the engine's own order: entry @i@ is the damage when that draw is @i@, which scales the damage by @(100 - i) / 100@, so the list does not
-- increase (entry 0 is the highest roll, entry 15 the lowest) as long as the damage is below 65,536. From there on Showdown keeps the low 16 bits (battle-actions.ts 1899), and a
-- lower roll just below a multiple of 65,536 follows a higher one just above it: the strongest hits on a Pokemon of a low level. (A base damage of some hundred thousand also passes the 32
-- bits to which a product is cut before it is divided, 'Engine.Modifier.modify', and the 16 entries are then in no order.) The range is the greatest and the least of the 16 entries, wherever they stand. A move of fixed damage, or the damage of a callback, has 16 equal entries. A damage is never
-- below 0: a callback that gives less (Endeavor against a target with less HP than the user, a move that then fails in its @onTryImmunity@) gives 0 here.
--
-- The question may be one that the next turn cannot ask: a move of a Pokemon that is locked into another one (Outrage, the second turn of a charge move, a recharge). The answer is the
-- hit that the move would make if it were chosen and the lock did not stand in its way, in the state that the lock leaves. What a use under a lock does to the move of the lock, it does
-- not do to this one: @runMove@ takes away @ignoreAbility@ from a locked use (battle-actions.ts 488), and Moongeist Beam asked about here still ignores the target's ability.
--
-- The critical hit is the draw @randomChance(1, d)@ with @d@ read from the draw's own range, so that @critChance@ is @(1, d)@. A hit that is certain to
-- crit (@willCrit@, or a crit stage of 3 and more, whose denominator is 1) is @(1, 1)@, and its @rolls@ are the rolls of the critical hit, the same as
-- @critRolls@: the only outcome. A critical hit that cannot happen is @(0, 1)@ with @critRolls = Nothing@: the move has no crit draw (a fixed damage, a
-- callback), or the target cancels the hit (Shell Armor, Battle Armor: the draw succeeds and the @CriticalHit@ event drops it).
--
-- A move whose path makes any other draw (Present, Fickle Beam, a speed tie between two handlers, ...) is 'DamageUnsupported', with the draw's range.
--
-- == The batch
--
-- 'damageBatch' answers many questions at once, each a 'DamageCell': the move of one Pokemon against a Pokemon of the other side, both named by their place in the team, on the field
-- or not, and with either side's sets optionally replaced. It answers the greatest and the least of the 16 rolls ('damageRange'), and it is valid at every request but the end of the battle.
-- A cell of the two active Pokemon is the range query's. A Pokemon that is not on the field comes in first, by the engine's own switch on a copy ('hypotheticalSwitch'), made as a turn
-- makes its switches (two Pokemon that both come in follow the queue's order), with the foe's Intimidate, the weather and terrain that come in with it, the hazards and the rest of what a
-- switch-in does, and at team preview both are leads. The hit is the one right after it in the same turn where the defender alone comes in at a move request or behind a pivot's switch request
-- with the foe's move still queued (the entering Pokemon's own attacking cells there are read in the turn as it stands, an approximation), and in the next turn otherwise: after the engine's end
-- of turn at team preview and at a move request where the attacker comes in (no residual phase), and after the turn is finished as the engine finishes it at a switch request with no move of the
-- other side queued. The state of each pair of entering Pokemon is made once for a call. A switch that would draw (a speed tie) is not run: the Pokemon are put in the active slots as they are
-- on the bench, and the cell answers 'BatchStandIn' where it would answer 'BatchOk'. A switch that leaves the battle at a switch request of its own (an Eject Pack, an Emergency Exit) gives
-- 'BatchInvalid'.
--
-- There is no referee for these states: Showdown has no such question. What the module guarantees is that a cell is the engine's own formula and handlers on a state that
-- the engine's own switch builds from the battle (and the replaced sets: 'replaceMember'), and that where a real turn makes that switch the damage it deals is the cell's (the properties
-- check both against 'Engine.Turn.step').
module Engine.DamageQuery
  ( DamageResult (..)
  , damageQuery
    -- the range function: internal to the package, not exported from "Engine"
  , DamageRange (..)
  , damageRange
    -- the batch
  , DamageCell (..)
  , BatchStatus (..)
  , BatchResult (..)
  , damageBatch
  , damageBatchFits
  , damageRangeAt
  , damageSteady
  , replaceSets
  , unsupportedReplaced
  , beingReplaced
  , movePending
  , hypotheticalSwitch
  ) where

import Control.Monad (forM, forM_, unless, void, when)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import GHC.Exts (Int (I#), Int#, andI#, uncheckedIShiftL#, uncheckedIShiftRA#, (+#))

import Engine.Chance (MonadChance (..))
import Engine.Choice (Request (..), RequestKind (..), hardLocked, mustStruggle, request)
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import Engine.Heard (refreshMonHeard)
import Engine.Log (MonadLog (..))
import qualified Engine.Monad as EM
import Engine.Monad (get, gets, modify')
import Engine.Rule
import Engine.State
import Engine.Team (SetSpec (..), Team, spreadStats, teamSets)
import Engine.World (startedItem)
import Engine.DamageQuery.Finish (finishTurn)
import Engine.Queue (resolveAction, sortQueue)
import Engine.Turn (SwitchHow (..), afterAction, endTurn, hitDamageSteady, noDamageHit, prepareMoveInUse, runSwitch, startAction, switchInWith, terastallize)

-- | The answer of a damage query.
data DamageResult
  = -- | The damage for each of the 16 values of the random factor, and the same for a critical hit.
    DamageRolls
      { dmgRolls :: [Int]
      -- ^ 16 values, entry @i@ for the draw @i@ (the highest first, but where a truncation comes between); the damage of the critical hit when it is certain
      , dmgCritRolls :: Maybe [Int]
      -- ^ the 16 values of a critical hit; 'Nothing' when no critical hit can happen
      , dmgCritChance :: (Int, Int)
      -- ^ the chance of a critical hit as numerator and denominator: @(1, d)@, @(1, 1)@ for a certain one, @(0, 1)@ for none
      }
  | -- | No damage: a status move, a move with no base power in this use (Fling with an item of no power), a move that fails before the hit (Fling without an item,
    -- a move a @ModifyMove@ handler stops).
    DamageNone
  | -- | The target is immune to the move's type.
    DamageImmune
  | -- | The path makes a random draw other than the critical hit and the damage roll; the reason names it.
    DamageUnsupported T.Text
  | -- | The query's conditions fail (not a decision point, a Pokemon missing or fainted, a bad slot, a Terastallization that cannot happen); the reason names the one.
    DamageInvalid T.Text
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The chance monad

-- | What the draws of a hit answer: the critical hit draw a hit or a miss, the damage roll draw forks the run, once for each value in the list; the last flag is the
-- move's @willCrit@, which makes no crit draw, so that a draw of a crit range is something else.
data Hit = Hit !Bool !Bool [Int]

-- | How far the damage's draws have come: none yet, the critical hit draw (with the denominator it asked), the damage roll (with the critical denominator, if any).
data Seen = Seen !Int !(Maybe Int)

-- | 'Seen' packed into the one word a 'Script' passes along: the stage in the bits above the fifth, the critical denominator (1, 2, 8 or 24; 0 for none) in the low five.
packSeen :: Int -> Int -> Int#
packSeen (I# stage) (I# crit) = (stage `uncheckedIShiftL#` 5#) +# crit

seenStage :: Int# -> Int
seenStage s = I# (s `uncheckedIShiftRA#` 5#)

seenCrit :: Int# -> Int
seenCrit s = I# (s `andI#` 31#)

unpackSeen :: Int# -> Seen
unpackSeen s = Seen (seenStage s) (if seenCrit s == 0 then Nothing else Just (seenCrit s))

-- | The answers of a run: one for each value of the damage roll that the run forked over, in order, or a single failure.
type Answers x = [Either T.Text x]

-- | A chance monad that answers exactly the two draws of @getDamage@ and fails on any other, in continuation-passing style: at the damage roll draw it runs the rest
-- of the computation once for each value it was given, so that everything before the draw (the crit ratio, @BasePower@, the stat events, the weather) runs once
-- for all the rolls of a pass. A computation takes the mode, the packed 'Seen' and the continuation that receives its result and the new 'Seen'.
newtype Script a = Script (forall x. Hit -> Int# -> (a -> Int# -> Answers x) -> Answers x)

instance Functor Script where
  fmap f (Script g) = Script (\m s c -> g m s (\a s' -> c (f a) s'))
  {-# INLINE fmap #-}

instance Applicative Script where
  pure a = Script (\_ s c -> c a s)
  {-# INLINE pure #-}
  Script f <*> Script g = Script (\m s c -> f m s (\h s' -> g m s' (\a s'' -> c (h a) s'')))
  {-# INLINE (<*>) #-}

instance Monad Script where
  Script g >>= k = Script (\m s c -> g m s (\a s' -> case k a of Script h -> h m s' c))
  {-# INLINE (>>=) #-}

-- | The draws of @getDamage@ are told apart by their range alone: the critical hit draw is @random(d)@ for a denominator @d@ of the crit table (1, 2, 8 or 24)
-- and comes first; the damage roll is @random(16)@ and comes after it. The first draw with a range of the table is taken for the crit draw, so the draws before
-- @getDamage@ are not asked of it ('NoDraws'), and any later one fails.
instance MonadChance Script where
  roll lo hi = Script (\(Hit isCrit willCrit rolls) s c -> case () of
    _ | lo == 0 && hi == 16 && seenStage s < 2 -> let s' = packSeen 2 (seenCrit s) in concatMap (\r -> c r s') rolls
      | lo == 0 && isCritDenominator hi && seenStage s == 0 && not willCrit -> c (if isCrit || hi == 1 then 0 else 1) (packSeen 1 hi)
      | otherwise -> [Left (unexpectedDraw lo hi)])
    where
      isCritDenominator d = d == 1 || d == 2 || d == 8 || d == 24
  {-# INLINE roll #-}

unexpectedDraw :: Int -> Int -> T.Text
unexpectedDraw a b = "a random draw of range [" <> T.pack (show a) <> ", " <> T.pack (show b) <> ") besides the critical hit and the damage roll"

-- | The battle's messages are of no use here.
instance MonadLog Script where
  emit _ = pure ()
  emitMsgs _ = pure ()

-- | Run an engine action under a mode: its answers, one for each roll the damage roll draw forked over.
runScript :: Hit -> EM.Eng Script a -> Battle -> Answers ((a, Battle), Seen)
runScript mode act b = case EM.runEng act b of
  Script f -> f mode 0# (\ab s -> [Right (ab, unpackSeen s)])

-- | The chance monad of the preparation, which may make no draw at all: a function from nothing to an unboxed sum (the reason it failed, or the result), in direct
-- style, which allocates less than the forking monad's continuations where nothing forks.
newtype Prep a = Prep ((# #) -> (# T.Text | a #))

instance Functor Prep where
  fmap f (Prep g) = Prep (\v -> case g v of
    (# e | #) -> (# e | #)
    (# | a #) -> (# | f a #))
  {-# INLINE fmap #-}

instance Applicative Prep where
  pure a = Prep (\_ -> (# | a #))
  {-# INLINE pure #-}
  Prep f <*> Prep g = Prep (\v -> case f v of
    (# e | #) -> (# e | #)
    (# | h #) -> case g v of
      (# e | #) -> (# e | #)
      (# | a #) -> (# | h a #))
  {-# INLINE (<*>) #-}

instance Monad Prep where
  Prep g >>= k = Prep (\v -> case g v of
    (# e | #) -> (# e | #)
    (# | a #) -> case k a of Prep h -> h v)
  {-# INLINE (>>=) #-}

-- | A draw with one outcome (a range of size 1: Trace choosing among one target) is that outcome and no draw; any other fails the run.
instance MonadChance Prep where
  roll lo hi = Prep (\_ -> if hi - lo == 1 then (# | lo #) else (# unexpectedDraw lo hi | #))
  {-# INLINE roll #-}

instance MonadLog Prep where
  emit _ = pure ()
  emitMsgs _ = pure ()

-- | Run an engine action that may draw nothing.
runPrep :: EM.Eng Prep a -> Battle -> Either T.Text (a, Battle)
runPrep act b = case EM.runEng act b of
  Prep f -> case f (# #) of
    (# why | #) -> Left why
    (# | r #) -> Right r

-- ---------------------------------------------------------------------------
-- The query

-- | The move as the use leaves it for the hit, or why there is no damage to ask for.
data Prepared = PrepInvalid T.Text | PrepNone | PrepImmune | PrepReady MoveData

-- | What the preparation of a query found: an answer already, or the hit to run for a crit draw's answer and the rolls to fork over (the answers in the order of the rolls).
data Outcome
  = OutDone DamageResult
  | OutHit (Bool -> [Int] -> Answers (Int, Bool, Bool, Seen)) -- the damage, a critical hit, 'hitDamageSteady'

-- | The answer of a damage query; see the module comment.
damageQuery :: Dex -> Battle -> Player -> Int -> Bool -> DamageResult
damageQuery dx b0 p slot tera = case prepareQuery True dx b0 p slot tera of
  OutDone r -> r
  OutHit hit -> rollsOf hit
  where
    -- the first answer is the probe (roll 0): its path tells whether the hit draws at all, which then holds for every roll
    rollsOf hit = case hit False allRolls of
      [] -> DamageUnsupported "the run gave no answer"
      (Left why : _) -> DamageUnsupported why
      plainRuns@(Right (d0, _, _, Seen stage critD) : _)
        | d0 == noDamageHit -> DamageNone
        -- no draw at all: a fixed damage or a damage callback, the same whatever the roll
        | stage == 0 -> DamageRolls (replicate 16 (max 0 d0)) Nothing (0, 1)
        | stage == 1 -> DamageUnsupported "the damage has no random factor"
        | otherwise -> case (rollsOfRuns plainRuns, critD) of
            (Left why, _) -> DamageUnsupported why
            (Right plain, Just d) | d >= 2 -> case rollsOfRuns (hit True allRolls) of
              Left why -> DamageUnsupported why
              Right crits -> DamageRolls (map fst plain) (critOf crits) (critChanceOf crits d)
            -- a critical hit that is certain (the draw's range is 1, or `willCrit` makes no draw): the only outcome, which `rolls` holds
            (Right plain, _) -> DamageRolls (map fst plain) (critOf plain) (critChanceOf plain 1)
      where
        allRolls = [0 .. 15]
        rollsOfRuns = traverse (fmap (\(d, c, _, _) -> (d, c)))
        -- the hit was a critical one in every run (a Shell Armor target drops it after its draw)
        critOf runs = if all snd runs then Just (map fst runs) else Nothing
        critChanceOf runs d = if all snd runs then (1, d) else (0, 1)

-- | The answer of a range query: the greatest and the least damage of the 16 rolls without a critical hit.
data DamageRange
  = -- | The greatest and the least; the critical hit's, when it is certain.
    RangeRolls !Int !Int
  | RangeNone
  | RangeImmune
  | RangeUnsupported T.Text
  | RangeInvalid T.Text
  deriving (Eq, Show)

-- | The greatest and the least entry of 'damageQuery''s @dmgRolls@, and the same outcome otherwise, from the preparation and two runs of the hit instead of
-- 33: draws 0 and 15 have them where no truncation can come between ('hitDamageSteady'), and else all 16 are run. The critical hit's rolls are not run, so a move whose only unsupported draw comes after a critical hit's draw is answered here where 'damageQuery' says
-- 'DamageUnsupported'.
damageRange :: Dex -> Battle -> Player -> Int -> Bool -> DamageRange
damageRange = damageRangeAt True
{-# INLINE damageRange #-}

-- | 'damageRange' for a battle that is not at a move decision point (the batch's hypothetical states) when the first argument is 'False': every other condition of the
-- query is kept.
damageRangeAt :: Bool -> Dex -> Battle -> Player -> Int -> Bool -> DamageRange
damageRangeAt atPoint dx b0 p slot tera = case prepareQuery atPoint dx b0 p slot tera of
  OutDone r -> case r of
    DamageNone -> RangeNone
    DamageImmune -> RangeImmune
    DamageUnsupported why -> RangeUnsupported why
    DamageInvalid why -> RangeInvalid why
    -- (the preparation does not answer with rolls)
    DamageRolls {} -> RangeUnsupported "a range query's preparation answered with rolls"
  OutHit hit -> case hit False [0, 15] of
    [] -> RangeUnsupported "the run gave no answer"
    (Left why : _) -> RangeUnsupported why
    runs@(Right (d0, _, steady, Seen stage _) : _)
      | d0 == noDamageHit -> RangeNone
      | stage == 0 -> RangeRolls (max 0 d0) (max 0 d0)
      | stage == 1 -> RangeUnsupported "the damage has no random factor"
      | otherwise -> case runs of
          [_, Right (d15, _, _, _)]
            | steady -> RangeRolls d0 d15
            | otherwise -> case traverse (fmap (\(d, _, _, _) -> d)) (hit False [0 .. 15]) of
                Right ds@(_ : _) -> RangeRolls (maximum ds) (minimum ds)
                Right [] -> RangeUnsupported "the run gave no answer"
                Left why -> RangeUnsupported why
          [_, Left why] -> RangeUnsupported why
          _ -> RangeUnsupported "the run gave no answer for the lowest roll"

-- | For the tests: whether the hit of a query, a critical one or not, is 'hitDamageSteady' at its greatest roll (Nothing where the query does not get to a hit). 'damageRange' relies on it: the 16
-- damages do not increase with the draw then.
damageSteady :: Dex -> Battle -> Player -> Int -> Bool -> Bool -> Maybe Bool
damageSteady dx b0 p slot tera crit = case prepareQuery True dx b0 p slot tera of
  OutHit hit | Right (_, _, steady, _) : _ <- hit crit [0] -> Just steady
  _ -> Nothing

-- | The preparation, steps 1 to 5 of the module comment, on a copy of the battle, and the hit of step 6 as a function of the draws. With @atPoint@ 'False' the
-- battle need not be at a move decision point.
prepareQuery :: Bool -> Dex -> Battle -> Player -> Int -> Bool -> Outcome
prepareQuery atPoint dx b0 p slot tera = case invalid of
  Just why -> OutDone (DamageInvalid why)
  Nothing -> case runPrep prepare b0 of
    Left why -> OutDone (DamageUnsupported why)
    Right (PrepInvalid why, _) -> OutDone (DamageInvalid why)
    Right (PrepNone, _) -> OutDone DamageNone
    Right (PrepImmune, _) -> OutDone DamageImmune
    Right (PrepReady mv, bPrep) -> OutHit (hitWith bPrep mv)
  where
    fmt = bFormat b0
    foe = other p
    user = activeActor p b0
    target = activeActor foe b0
    am = activeMon p b0
    canTera = not (sTeraUsed (sideOf p b0) || monNoTera am || hardLocked am || mustStruggle b0 p)
    invalid
      | atPoint && request b0 /= Awaiting MoveRequest True True = Just "not at a move decision point"
      | not (all (\q -> sHasActive (sideOf q b0) && alive (activeMon q b0)) [p, foe]) = Just "an active Pokemon is missing or has fainted"
      | slot < 0 || slot >= SV.length (monMoves am) = Just ("the attacker has no move slot " <> T.pack (show slot))
      | tera && not canTera = Just "the attacker cannot Terastallize now"
      | otherwise = Nothing
    alive m = not (monFainted m) && monHp m > 0

    -- steps 1 to 5 of the module comment, with no draw allowed
    prepare :: EM.Eng Prep Prepared
    prepare = do
      when tera (terastallize dx user)
      teraNow <- gets (monTerastallized . (`monOf` user))
      if tera && not teraNow then pure (PrepInvalid "the attacker's Terastallization has no effect (an Ogerpon whose Tera type crashes the game)") else do
        let mv0 = (moveData dx (msMove (monMoves am SV.! slot))) {mvExternal = False, mvSourceEffect = -1}
        if not (mrDamaging (mvRule mv0)) then pure PrepNone else do
          (mv1, modifyRelay) <- prepareMoveInUse dx user target mv0
          stillThere <- gets (\b -> not (monFainted (monOf b user)))
          -- useMovePressure: the TryMove events, for their state (Echoed Voice's pseudo-weather, the Metronome item's volatile, a charge move's Special Attack boost and
          -- Power Herb). A charge move's turn 1 answers null ('RNull'): the hit is the one after the charge, so go on; and the volatiles the charge added are removed
          -- again by the second turn's own TryMove (`removeVolatile(move.id)`), which is run here too. Any other falsy result fails the move (Double Shock without
          -- Electric, which is null as well).
          let charges = case moveSpec mv1 POwn EvTryMove >>= hsBody of
                Just (BNative n) -> n `elem` [NSolarTryMove, NMeteorBeamTryMove, NPhantomForceTryMove, NElectroShotTryMove]
                _ -> False
          tried0 <- moveTryMove dx user target mv1
          -- The charge turn is a whole use of the move (runMove, battle-actions.ts 366-368): after `useMove` returns, `singleEvent('AfterMove', move, ...)` and
          -- `runEvent('AfterMove', pokemon, target, move)` run whatever the move did, so the charge turn's AfterMove handlers act before the second turn: Charge's
          -- `onAfterMove` (data/moves.ts 2304-2308) ends the user's Charge volatile on the first turn of an Electric charge move (Electro Shot), and the hit that follows
          -- is not doubled by it. (`runMove` does the same, in 'Engine.Turn'; the type is the one the use ended with, 'mv1''s.)
          when (charges && tried0 == RNull) $ do
            void (singleMoveEvent dx EvAfterMove user (Just target) mv1)
            moveAfterMove dx user target mv1
            void (runEvent dx EvAfterMove user (Just target) (Just mv1) RNone)
          tried <- if charges && tried0 == RNull then moveTryMove dx user target mv1 else pure tried0
          if modifyRelay == RBool False || not stillThere || not (mrDamaging (mvRule mv1)) || not (relayTruthy tried) then pure PrepNone else do
            -- useMoveInner (568-570): `selfdestruct === 'always'` (Explosion, Misty Explosion) takes the user's HP before any hit step, so the hit is the one of a user at 0 HP
            when (mrSelfDestruct (mvRule mv1) == SelfDestructAlways) (modify' (faintMon user (Just user) moveCause))
            -- useMoveWith': Fling's PrepareHit gives the move its power from the item, and fails it without one
            mv2 <- case moveSpec mv1 POwn EvPrepareHit >>= hsBody of
              Just (BNative NFlingPrepareHit) -> flingPrepare dx user mv1
              _ -> pure (Just mv1)
            case mv2 of
              Nothing -> pure PrepNone
              Just mv -> do
                -- useMoveHit, TargetFoe: the move's own PrepareHit, then the user's handlers'
                _ <- singleMoveEvent dx EvPrepareHit target (Just user) mv
                prepared <- relayTruthy <$> runEvent dx EvPrepareHit user (Just target) (Just mv) RNone
                if not prepared then pure PrepNone else do
                  let rule = mvRule mv
                  immune <- if mrIgnoreImmunity rule || mvType mv `elem` mvIgnoreImmunityTypes mv then pure False else isImmuneEv dx target (mvType mv)
                  if immune then pure PrepImmune else do
                    -- the first hit of the loop (`move.hit = 1`); then hitMove's TryHit
                    let mvHit1 = mv {mvHit = 1}
                    moveTryHit dx user target mvHit1
                    pure (PrepReady mvHit1)

    -- step 6, once for each draw the real hit could make
    hitWith bPrep mv crit rolls = map (fmap (\(((d, mv', steady), _), seen) -> (d, mvHitCrit mv', steady, seen)))
      (runScript (Hit crit (mrWillCrit (mvRule mv)) rolls) (hitDamageSteady fmt dx user target mv) bPrep)

-- ---------------------------------------------------------------------------
-- The switch of a hypothetical state

-- | The battle as it stands when the Pokemon with team index @e1@ of P1 and @e2@ of P2 (-1 for none) come in, by the engine's own switch, or why it cannot be had (a draw).
--
-- The switches are made as a turn makes them. Each entering side gets the action that its choice makes (a chosen switch, or a replacement when its active Pokemon has fainted or its switch
-- flag is a forced one or a move's: a Revival Blessing user's flag is not one; the source effect of a move's flag passes on what Baton Pass and Shed Tail pass on), resolved and sorted as
-- @commitChoices@ does (the cached speeds refreshed first, the switch flags cleared, the actions sorted by the speed of the Pokemon that leaves, a tie being a draw) in front of what is
-- queued. They run in the queue's order, each as @runAction@ runs it: @switchInWith@, then the action's tail ('afterAction': the faints, and the @Update@ event with the new Pokemon in the
-- slot, which is not run when a replacement follows), and then the @runSwitch@ the switch queued, which sorts before the other side's switch action: of two chosen switches the first one's
-- entry effects act before the second Pokemon comes in, and two replacements come in together. At team preview the leads are in order, and the battle's start runs.
--
-- With @nextTurn@ the hit is read in the next turn. At a replacement request the turn is then finished as the engine finishes it, whatever is still queued behind the switch (a slow
-- pivot's residual phase), by the steps of @commitChoices@ ('finishTurn'), which ends with @endTurn@. At team preview and at a move request (where what the other side does is not known, so no residual runs)
-- the engine's @endTurn@ runs after the switches. Either way the per-turn state (newly switched, active turns, the stats raised and lowered this turn, the Pokemon that fainted this turn)
-- is the next turn's. Without @nextTurn@ only the switches and the @runSwitch@ actions run, and the actions of the turn stay queued.
--
-- The end of turn is not run over a pending request, an entering Pokemon that has fainted, or an ended battle. The state may be left at a switch request, which the switch itself made
-- (an Eject Pack, an Emergency Exit, a Pokemon that fainted in the residual phase): 'damageBatch' reads no hit from such a state.
--
-- 'Prep' allows no draw, so a speed tie anywhere in it fails the whole.
hypotheticalSwitch :: Dex -> Int -> Int -> Bool -> Battle -> Either T.Text Battle
hypotheticalSwitch dx e1 e2 nextTurn b0 = snd <$> runPrep act b0
  where
    entering = [(p, e) | (p, e) <- [(P1, e1), (P2, e2)], e >= 0]
    preview = bRequest b0 == ReqTeamPreview
    act :: EM.Eng Prep ()
    act
      | preview = do
          updateSpeedAll dx
          forM_ entering (\(p, e) -> modify' (modifySide p (\s -> s {sSlots = U.cons e (U.filter (/= e) (sSlots s))})))
          modify' (\b -> b {bRequest = ReqNone})
          runQueued
          finish
      | bRequest b0 == ReqSwitch && nextTurn = switchActions >>= finishTurn dx
      | otherwise = do
          updateSpeedAll dx
          acs <- switchActions >>= mapM (resolveAction dx)
          sorted <- sortQueue (SV.fromList acs)
          modify' (\b -> b {bQueue = sorted SV.++ bQueue b, bRequest = ReqNone})
          runQueued
          finish
    -- the action of each entering side's choice (battle.ts and side.ts: @choiceActions@)
    switchActions = forM entering $ \(p, o) -> do
      b <- get
      let old = activeMon p b
          replacement = beingReplaced old
      pure Action {acKind = if replacement then KInstaSwitch else KSwitch, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Just (activeActor p b), acArg = o, acPranksterBoosted = False, acFractional = 0, acSource = -1}
    -- the switch actions, the start and the @runSwitch@ actions at the head of the queue, as 'runAction' runs them; the turn's own actions stay queued
    runQueued = do
      q <- gets bQueue
      case SV.uncons q of
        Just (a, rest) | acKind a `elem` [KStart, KRunSwitch, KSwitch, KInstaSwitch] -> do
          modify' (\b -> b {bQueue = rest})
          case acKind a of
            KStart -> startAction dx
            KRunSwitch -> forM_ (acActor a) (runSwitch dx)
            k -> forM_ (acActor a) (\(Actor p _) -> switchInWith dx (if k == KSwitch then HowSwitch else HowInsta) (acSource a) p (acArg a))
          afterAction dx a
          -- (the turn loop stops after an action that ends the battle or leaves a request)
          stop <- gets (\b -> bResult b /= Ongoing || bRequest b /= ReqNone)
          unless stop runQueued
        _ -> pure ()
    finish = when nextTurn $ do
      b <- get
      let alive (p, o) = let m = monOf b (Actor p o) in monActive m && not (monFainted m) && monHp m > 0
      when (bResult b == Ongoing && bRequest b /= ReqSwitch && SV.null (bQueue b) && all alive entering) (endTurn dx)

-- | The state of a pair that comes in when the switch draws: each entering Pokemon in the active slot of its side as it is on the bench (the slots swapped, the Pokemon
-- active), no event run.
standIn :: Int -> Int -> Battle -> Battle
standIn e1 e2 b0 = foldl place b0 [(P1, e1), (P2, e2)]
  where
    place b (p, e)
      | e < 0 = b
      | otherwise =
          let s = sideOf p b
              slots = case U.elemIndex e (sSlots s) of
                Just i | i /= 0 -> sSlots s U.// [(0, e), (i, U.head (sSlots s))]
                _ -> sSlots s
              leaving = if sHasActive s then modifyMon (activeActor p b) (\m -> m {monActive = False}) else id
          in modifySide p (\sd -> sd {sSlots = slots, sHasActive = True}) (modifyMon (Actor p e) (\m -> m {monActive = True}) (leaving b))

-- ---------------------------------------------------------------------------
-- The batch

-- | One question of a batch: the move in slot 'dcSlot' (0 to 3) of the Pokemon with team index 'dcMon' of 'dcPlayer', hitting the Pokemon with team index 'dcFoe' of the other
-- side, with the attacker Terastallizing first when 'dcTera'. Both Pokemon are named by their place in the team, on the field or not.
data DamageCell = DamageCell
  { dcPlayer :: !Player
  , dcMon :: !Int
  , dcSlot :: !Int
  , dcTera :: !Bool
  , dcFoe :: !Int
  }
  deriving (Eq, Show)

-- | How a cell was answered.
data BatchStatus
  = -- | the greatest and the least damage of the 16 rolls
    BatchOk
  | -- | as 'BatchOk', on the stand-in state: a switch that would have drawn did not run (the Pokemon that come in are placed in the active slot as they are)
    BatchStandIn
  | BatchNone
  | BatchImmune
  | BatchUnsupported
  | BatchInvalid
  deriving (Eq, Show)

-- | The answer to a cell: the status and, for 'BatchOk' and 'BatchStandIn', the greatest and the least damage of the 16 rolls without a critical hit (the critical hit's when that is
-- certain: 'damageRange'); both 0 otherwise.
data BatchResult = BatchResult
  { brStatus :: !BatchStatus
  , brHigh :: !Int
  , brLow :: !Int
  }
  deriving (Eq, Show)

-- | Whether the replacement teams have as many sets as the sides have Pokemon, which 'damageBatch' needs.
damageBatchFits :: Battle -> Maybe Team -> Maybe Team -> Bool
damageBatchFits b mt1 mt2 = fits P1 mt1 && fits P2 mt2
  where fits p = maybe True (\t -> length (teamSets t) == SV.length (sMons (sideOf p b)))

-- | The answers to many cells over one battle, which it leaves as it is. With @Just team@ for a side, the team's set @i@ replaces the set of the side's Pokemon @i@ first (see
-- 'replaceMember'); a team of another size than the side leaves every cell 'BatchInvalid'. A cell whose two Pokemon are the active ones answers as 'damageRange' does; a Pokemon that is not on the
-- field comes in by the engine's own switch on a copy ('hypotheticalSwitch'), and the cell reads the state after it. The state is made once for each pair of entering Pokemon. Every cell
-- is 'BatchInvalid' for a finished battle, a bad index, slot or Terastallization flag, a fainted Pokemon (one that fainted of the hazards as it came in included), an active Pokemon that the request replaces (a pivot's user, an Eject Button's holder: it leaves before any hit), a state that the switch itself left at a switch request and for
-- what 'damageRange' calls invalid; it is 'BatchUnsupported' where a Pokemon of a replaced side has transformed.
damageBatch :: Dex -> Battle -> Maybe Team -> Maybe Team -> SV.Vector DamageCell -> SV.Vector BatchResult
damageBatch dx b0 mt1 mt2 cells
  | finished || not (damageBatchFits b0 mt1 mt2) = SV.map (const invalidRow) cells
  | otherwise = SV.map answer cells
  where
    finished = case request b0 of Finished _ -> True; _ -> False
    preview = bRequest b0 == ReqTeamPreview
    -- a switch request with a move of the other side still queued behind it (a pivot's): the hit is read in the turn as it stands. A move of a Pokemon that is itself being replaced
    -- (an Eject Button's holder that was hit before it moved) is not one: its switch cancels it
    moveQueued = movePending b0
    b1 = replaceSets dx mt1 mt2 b0
    invalidRow = BatchResult BatchInvalid 0 0
    -- (once for each Pokemon: the check recomputes a spread; each side's table is made when a cell first needs it)
    unsupported1 = SV.generate (SV.length (sMons (sideOf P1 b0))) (unsupportedReplaced dx mt1 mt2 b0 P1)
    unsupported2 = SV.generate (SV.length (sMons (sideOf P2 b0))) (unsupportedReplaced dx mt1 mt2 b0 P2)
    unsupportedMon p i = (if p == P1 then unsupported1 else unsupported2) SV.! i
    -- the state of each pair that comes in, made when a cell first needs it: a lazy vector over the keys (a side has at most 6 Pokemon, so an entering index is -1 to 5 and the
    -- key is below 128; a key outside it, which no valid cell has, finds nothing)
    states = V.generate 128 (\k -> build (k `quot` 16 - 1) (k `quot` 2 `rem` 8 - 1) (odd k))
    key e1 e2 nt = ((e1 + 1) * 8 + (e2 + 1)) * 2 + fromEnum nt
    -- (the state, whether it is the stand-in, whether the switch itself left a switch request pending: no hit is read from that)
    build e1 e2 nt
      | e1 < 0 && e2 < 0 = (b1, False, False)
      | otherwise = case hypotheticalSwitch dx e1 e2 nt b1 of
          Right bh -> (bh, False, bRequest bh == ReqSwitch)
          Left _ -> (standIn e1 e2 b1, True, False)
    validIndexes c =
      let p = dcPlayer c
      in dcMon c >= 0 && dcMon c < SV.length (sMons (sideOf p b1)) && dcFoe c >= 0 && dcFoe c < SV.length (sMons (sideOf (other p) b1))
    -- the team index entering on each side (P1's, P2's), -1 for none: a Pokemon that is not active comes in, and at team preview each side's Pokemon is its lead; and whether the hit
    -- is read in the next turn: at team preview, at a switch request with no move of the other side queued behind it (the turn is finished: a replacement that ends it, or a slow pivot's
    -- residual phase), and at a move request when the attacker comes in (the defender alone comes in in the turn the attacker moves). At a switch request with a move queued the
    -- turn is the one as it stands, for the entering attacker's cells too.
    entering c =
      let p = dcPlayer c
          need q i = if preview || not (monActive (monOf b1 (Actor q i))) then i else -1
          (a, d) = (need p (dcMon c), need (other p) (dcFoe c))
          nextTurn = (a >= 0 || d >= 0) && (preview || (if bRequest b0 == ReqSwitch then not moveQueued else a >= 0))
      in if p == P1 then (a, d, nextTurn) else (d, a, nextTurn)
    answer c
      | not (validIndexes c) || dcSlot c < 0 || dcSlot c > 3 = invalidRow
      | not (alive am0 && alive fm0) = invalidRow
      -- (a Pokemon that the request replaces leaves before any hit)
      | (monActive am0 && beingReplaced am0) || (monActive fm0 && beingReplaced fm0) = invalidRow
      | unsupportedMon p (dcMon c) || unsupportedMon foe (dcFoe c) = BatchResult BatchUnsupported 0 0
      | otherwise = case states V.!? key e1 e2 nt of
          Nothing -> invalidRow
          Just (bh, stood, pending)
            | pending || bResult bh /= Ongoing -> invalidRow
            | activeOrig (sideOf p bh) /= dcMon c || activeOrig (sideOf foe bh) /= dcFoe c -> invalidRow
            | otherwise -> case damageRangeAt False dx bh p (dcSlot c) (dcTera c) of
                RangeRolls hi lo -> BatchResult (if stood then BatchStandIn else BatchOk) hi lo
                RangeNone -> BatchResult BatchNone 0 0
                RangeImmune -> BatchResult BatchImmune 0 0
                RangeUnsupported _ -> BatchResult BatchUnsupported 0 0
                RangeInvalid _ -> invalidRow
      where
        p = dcPlayer c
        foe = other p
        am0 = monOf b1 (Actor p (dcMon c))
        fm0 = monOf b1 (Actor foe (dcFoe c))
        (e1, e2, nt) = entering c
    alive m = not (monFainted m) && monHp m > 0

-- | A side's active Pokemon that its request replaces: it has fainted, or a forced switch or a move's set its switch flag (a Revival Blessing user's flag is not one: it stays).
beingReplaced :: Mon -> Bool
beingReplaced m = monFainted m || monHp m <= 0 || case monSwitchFlag m of SwitchForced -> True; SwitchMove _ -> True; _ -> False

-- | A move is queued for a Pokemon that stays on the field: at a switch request, the other side's move that waits behind a pivot's switch.
movePending :: Battle -> Bool
movePending b = SV.any (\a -> acKind a == KMove && maybe False (\(Actor p _) -> not (beingReplaced (activeMon p b))) (acActor a)) (bQueue b)

-- | Whether a Pokemon of a replaced side has no answer: it has transformed, or its spread is replaced while the stats it stores are not what its old spread gives for its current species
-- (a Power Trick's swap aside, which a replaced spread keeps): Power Split, Guard Split and Speed Swap rewrite them, and what the new spread gives would not be what the Pokemon has. Takes the
-- battle as it was before the replacement.
unsupportedReplaced :: Dex -> Maybe Team -> Maybe Team -> Battle -> Player -> Int -> Bool
unsupportedReplaced dx mt1 mt2 b p i = case (if p == P1 then mt1 else mt2) of
  Nothing -> False
  Just t -> case drop i (teamSets t) of
    s : _ -> monTransformed m || (spreadOf s /= old && storedStatsAltered dx b (Actor p i))
    [] -> False
  where
    m = monOf b (Actor p i)
    old = setSpreadOf b (Actor p i)
    spreadOf s = old {spLevel = ssLevel s, spNature = ssNature s, spEvs = ssEvs s, spIvs = ssIvs s}

-- | The stats of a Pokemon differ from what its set's spread gives for its current species, once Power Trick's swap (the volatile) is allowed for.
storedStatsAltered :: Dex -> Battle -> Actor -> Bool
storedStatsAltered dx b a = monStats m /= expected
  where
    m = monOf b a
    plain = snd (spreadStats (bFormat b) dx (setSpreadOf b a) (speciesData dx (monSpecies m)))
    expected = if hasPowerTrick m then swapAtkDef plain else plain

hasPowerTrick :: Mon -> Bool
hasPowerTrick m = SV.any (\(Volatile i _) -> i == fromEnum CPowerTrick) (monVolatiles m)

swapAtkDef :: Stats -> Stats
swapAtkDef st = st {stAtk = stDef st, stDef = stAtk st}

-- | The battle with the teams' sets in place of the sides' own, member by member ('replaceMember'). The cached speed of an active Pokemon whose stats, ability or item the set
-- changed is refreshed (when that draws, it is left as it was); every other Pokemon keeps the speed the battle cached.
replaceSets :: Dex -> Maybe Team -> Maybe Team -> Battle -> Battle
replaceSets dx mt1 mt2 b0 = case [(p, t) | (p, Just t) <- [(P1, mt1), (P2, mt2)]] of
  [] -> b0
  ts -> refresh [p | (p, _) <- ts] (foldl (\b (p, t) -> foldl (\bb (o, s) -> replaceMember dx p o s bb) b (zip [0 ..] (teamSets t))) b0 ts)
  where
    refresh ps b = case runPrep (forM_ [a | p <- ps, sHasActive (sideOf p b), let a = activeActor p b, monActive (monOf b a), changed a b] speed) b of
      Right (_, b') -> b'
      Left _ -> b
    inputs m = (monStats m, monAbility m, monItem m)
    changed a b = inputs (monOf b a) /= inputs (monOf b0 a)
    speed a = getActionSpeed dx a >>= \sp -> modify' (modifyMon a (\m -> m {monSpeed = sp}))

-- | One member of a side with its set replaced, as 'damageBatch' documents it. From the set: nature, EVs, IVs and level (the stats and the maximum HP are those of the
-- Pokemon's current species with them, HP the same fraction of the new maximum rounded up, at least 1 for a Pokemon alive and below the new maximum for one below full), the ability and item (the set's own; the state of
-- an ability or item that stays the same is kept, a new one starts fresh), the Tera type (unless the Pokemon has Terastallized), and the moves (in the set's order: a move the Pokemon
-- has keeps its slot's PP and flags, another starts at full PP). Everything else is the battle's. The ability the set names is the Pokemon's base ability; the current ability follows it
-- unless the battle changed it (a Pokemon whose set names the ability it was built with is left as it is). A transformed Pokemon is left alone.
replaceMember :: Dex -> Player -> Int -> SetSpec -> Battle -> Battle
replaceMember dx p o s b
  | monTransformed m = b
  | otherwise = modifySide p (\sd -> sd {sSetSpreads = sSetSpreads sd SV.// [(o, new)]}) (modifyMon a update bItem)
  where
    fmt = bFormat b
    a = Actor p o
    m = monOf b a
    old = setSpreadOf b a
    new = old {spLevel = ssLevel s, spNature = ssNature s, spEvs = ssEvs s, spIvs = ssIvs s}
    respread = new /= old
    cur = speciesData dx (monSpecies m)
    (hpStat', stats) = spreadStats fmt dx new cur
    maxHp'
      | not respread = monMaxHp m
      | spMaxHp cur /= 0 = spMaxHp cur
      | otherwise = hpStat'
    hp'
      | monHp m <= 0 = 0
      | maxHp' == monMaxHp m = monHp m
      | monHp m >= monMaxHp m = maxHp'
      -- (below full stays below full: rounding up alone can turn a Pokemon that has lost HP into one at full HP, and Multiscale, Shadow Shield, Tera Shell, Sturdy and
      -- the other checks of a full HP would then answer for a state the battle does not have. A maximum of 1 HP has no state below full, and gives 1)
      | otherwise = max 1 (min (maxHp' - 1) ((monHp m * maxHp' + monMaxHp m - 1) `quot` max 1 (monMaxHp m)))
    -- the ability: the set's, as the base ability; the current one follows unless the battle changed it
    ab = ssAbility s
    sameAbility = ab == monSetAbility m
    abilityNow
      | sameAbility || monAbility m /= monBaseAbility m = monAbility m
      | otherwise = ab
    freshAbility = abilityNow /= monAbility m
    item' = ssItem s
    freshItem = item' /= monItem m
    -- a fresh state of an active Pokemon takes the next effect order, as the switch-in's does
    active = monActive m
    (abilityOrder, bAbility) = if active && freshAbility && abilityId dx abilityNow /= "" then takeEffectOrder b else (0, b)
    (itemOrder, bItem) = if active && freshItem && item' /= noItem then takeEffectOrder bAbility else (0, bAbility)
    tera
      | monTerastallized m = monTeraType m
      | otherwise = fromMaybe (spType1 (speciesData dx (spSpecies old))) (ssTeraType s)
    sameMoves = SV.map msMove (monMoves m) == SV.fromList (ssMoves s)
    slotFor mv = case SV.find ((== mv) . msMove) (monMoves m) of
      Just sl -> sl
      Nothing ->
        let md = moveData dx mv
            pp = if mvNoPPBoosts md || mvId md == "trumpcard" then mvPP md else mvPP md * 8 `quot` 5
        in MoveSlot mv pp pp False False
    -- a new item of an active Pokemon has the state that its Start leaves, as a battle built from a description gives it (the Start itself runs no event here)
    startNew = if active && freshItem && not (monFainted m) then startedItem dx else id
    update x =
      refreshMonHeard dx (startNew ((if sameMoves then id else modTurn (\t -> t {mtBaseMoves = SV.empty, mtMimicMask = 0})) x
        { monLevel = ssLevel s
        , monMaxHp = maxHp'
        , monHp = hp'
        , monStats = if respread then (if hasPowerTrick x then swapAtkDef stats else stats) else monStats x
        -- (a Pokemon that is not on the field has its cached speed as the engine makes it for one: the Speed stat)
        , monSpeed = if respread && not (monActive x) then stSpe stats else monSpeed x
        -- (of the species that it is now, as @setSpecies@ writes them for a temporary forme too)
        , monBaseStoredStats = if respread then stats else monBaseStoredStats x
        , monTeraType = tera
        , monMoves = if sameMoves then monMoves x else SV.fromList (map slotFor (ssMoves s))
        , monSetAbility = ab
        , monBaseAbility = if sameAbility then monBaseAbility x else ab
        , monAbility = abilityNow
        , monAbilityState = if freshAbility then noEffectState {esOrder = abilityOrder} else monAbilityState x
        , monItem = item'
        , monItemState = if freshItem then noEffectState {esOrder = itemOrder} else monItemState x
        }))
