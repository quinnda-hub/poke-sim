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
--    hit that follows its charge: the charge turn runs (Meteor Beam's and Electro Shot's Special Attack boost, Power Herb), then the second turn's @TryMove@,
--    which removes the charge's volatiles again. A move of `selfdestruct: always` (Explosion, Misty Explosion) then takes the user's HP, as the use does before its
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
-- @random(16)@ in the engine's own order: entry @i@ is the damage when that draw is @i@, which scales the damage by @(100 - i) / 100@, so the list never
-- increases (entry 0 is the highest roll, entry 15 the lowest). A move of fixed damage, or the damage of a callback, has 16 equal entries. A damage is never
-- below 0: a callback that gives less (Endeavor against a target with less HP than the user, a move that then fails in its @onTryImmunity@) gives 0 here.
--
-- The critical hit is the draw @randomChance(1, d)@ with @d@ read from the draw's own range, so that @critChance@ is @(1, d)@. A hit that is certain to
-- crit (@willCrit@, or a crit stage of 3 and more, whose denominator is 1) is @(1, 1)@, and its @rolls@ are the rolls of the critical hit, the same as
-- @critRolls@: the only outcome. A critical hit that cannot happen is @(0, 1)@ with @critRolls = Nothing@: the move has no crit draw (a fixed damage, a
-- callback), or the target cancels the hit (Shell Armor, Battle Armor: the draw succeeds and the @CriticalHit@ event drops it).
--
-- A move whose path makes any other draw (Present, Fickle Beam, a speed tie between two handlers, ...) is 'DamageUnsupported', with the draw's range.
module Engine.DamageQuery
  ( DamageResult (..)
  , damageQuery
    -- the range function: internal to the package, not exported from "Engine"
  , DamageRange (..)
  , damageRange
  ) where

import Control.Monad (when)
import qualified Data.Text as T
import qualified Data.Vector.Strict as SV
import GHC.Exts (Int (I#), Int#, andI#, uncheckedIShiftL#, uncheckedIShiftRA#, (+#))

import Engine.Chance (MonadChance (..))
import Engine.Choice (Request (..), RequestKind (..), hardLocked, mustStruggle, request)
import Engine.Dex
import Engine.Dispatch
import Engine.Event
import Engine.Log (MonadLog (..))
import qualified Engine.Monad as EM
import Engine.Monad (gets, modify')
import Engine.Rule
import Engine.State
import Engine.Turn (hitDamage, noDamageHit, prepareMoveInUse, terastallize)

-- | The answer of a damage query.
data DamageResult
  = -- | The damage for each of the 16 values of the random factor, and the same for a critical hit.
    DamageRolls
      { dmgRolls :: [Int]
      -- ^ 16 values, entry @i@ for the draw @i@ (never increasing); the damage of the critical hit when it is certain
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

instance MonadChance Prep where
  roll lo hi = Prep (\_ -> (# unexpectedDraw lo hi | #))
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
  | OutHit (Bool -> [Int] -> Answers (Int, Bool, Seen))

-- | The answer of a damage query; see the module comment.
damageQuery :: Dex -> Battle -> Player -> Int -> Bool -> DamageResult
damageQuery dx b0 p slot tera = case prepareQuery dx b0 p slot tera of
  OutDone r -> r
  OutHit hit -> rollsOf hit
  where
    -- the first answer is the probe (roll 0): its path tells whether the hit draws at all, which then holds for every roll
    rollsOf hit = case hit False allRolls of
      [] -> DamageUnsupported "the run gave no answer"
      (Left why : _) -> DamageUnsupported why
      plainRuns@(Right (d0, _, Seen stage critD) : _)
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
        rollsOfRuns = traverse (fmap (\(d, c, _) -> (max 0 d, c)))
        -- the hit was a critical one in every run (a Shell Armor target drops it after its draw)
        critOf runs = if all snd runs then Just (map fst runs) else Nothing
        critChanceOf runs d = if all snd runs then (1, d) else (0, 1)

-- | The answer of a range query: the damage of the highest and the lowest roll without a critical hit.
data DamageRange
  = -- | The highest roll (the damage roll draw 0) and the lowest (draw 15); the critical hit's, when it is certain.
    RangeRolls !Int !Int
  | RangeNone
  | RangeImmune
  | RangeUnsupported T.Text
  | RangeInvalid T.Text
  deriving (Eq, Show)

-- | The two ends of 'damageQuery''s @dmgRolls@ (entries 0 and 15), and the same outcome otherwise, from the preparation and two runs of the hit instead of
-- 33. The critical hit's rolls are not run, so a move whose only unsupported draw comes after a critical hit's draw is answered here where 'damageQuery' says
-- 'DamageUnsupported'.
damageRange :: Dex -> Battle -> Player -> Int -> Bool -> DamageRange
damageRange dx b0 p slot tera = case prepareQuery dx b0 p slot tera of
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
    runs@(Right (d0, _, Seen stage _) : _)
      | d0 == noDamageHit -> RangeNone
      | stage == 0 -> RangeRolls (max 0 d0) (max 0 d0)
      | stage == 1 -> RangeUnsupported "the damage has no random factor"
      | otherwise -> case runs of
          [_, Right (d15, _, _)] -> RangeRolls (max 0 d0) (max 0 d15)
          [_, Left why] -> RangeUnsupported why
          _ -> RangeUnsupported "the run gave no answer for the lowest roll"

-- | The preparation, steps 1 to 5 of the module comment, on a copy of the battle, and the hit of step 6 as a function of the draws.
prepareQuery :: Dex -> Battle -> Player -> Int -> Bool -> Outcome
prepareQuery dx b0 p slot tera = case invalid of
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
      | request b0 /= Awaiting MoveRequest True True = Just "not at a move decision point"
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
    hitWith bPrep mv crit rolls = map (fmap (\(((d, mv'), _), seen) -> (d, mvHitCrit mv', seen)))
      (runScript (Hit crit (mrWillCrit (mvRule mv)) rolls) (hitDamage fmt dx user target mv) bPrep)
