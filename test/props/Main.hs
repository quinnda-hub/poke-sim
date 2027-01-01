{-# LANGUAGE OverloadedStrings #-}
-- | Property suite (hedgehog). Properties check invariants and agreement with JavaScript arithmetic; the
-- expected result of a battle comes only from the Showdown traces (see the parity test).
--
-- Environment: @POKESIM_TIER@ = @fast@ (about 100 tests per property) or @long@ (about 2000; the default),
-- @POKESIM_DEX@ (default @data/gen9@).
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.Aeson (Value (..), eitherDecodeFileStrict')
import Data.Bits (shiftR)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Control.Monad (foldM, void)
import Control.Monad.Trans.State.Strict (State, modify', runState, state)
import Data.Either (isLeft)
import Data.List (group, isInfixOf, nub, sort, sortOn, (\\))
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.String (fromString)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Strict as SV
import qualified Data.Text as T
import Hedgehog
import Control.Monad.Trans.Except (ExceptT (..))
import qualified Control.Monad.Trans.Writer.Lazy as Lazy
import Hedgehog.Internal.Property (Journal (..), Log (..), Property (..), PropertyConfig (..), PropertyName (..), PropertyT (..), TerminationCriteria (..), TestT (..), runTestT, wilsonBounds)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Main as H
import qualified Hedgehog.Range as Range
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.Random.SplitMix (SMGen, mkSMGen)

import Engine
import Engine.Chance (speedSortWith)
import Engine.Dex (Condition (..), Dex (..), FlingData (..), EvMask (..), MoveData (..), SpeciesData (..), noType, abilityId, evBit, evMaskHas, moveSpec, prefixMask, dexCondLookup, itemId, supportedAbilities, supportedItems, supportedMoves, supportedSpecies)
import Engine.Dispatch (HitResult (..), getActionSpeed, damageCallback, runEvent, addVolatile, addVolatileSrc, drainCause, trySetStatusFx, addSideCondition, applyDamage, basePowerCallback, battleHeal, damageMon, moveAfterHit, moveCause, moveFieldHit, moveOwnHit, moveTry, resolveFaints, skillSwap, addSlotCondition, fieldEvent, fieldEventWith, futureSightTry, eatItem, flingOf, futureMoveCause, mirrorBoostsOf, mirrorPack)
import Engine.Queue (resolveAction)
import Engine.Choice (hardLocked)
import Engine.Effects (abilityBodies, fieldCondBodies, itemBodies, moveBodies)
import Engine.Damage (hasAbilityByName, hasItemByName, hasTypeNamed, ignoringAbility, ignoringItem, isGrounded, isImmune, monTypes, moveTypeMod, typeIsNamed)
import Engine.Event (CondId (..), EffectKey (..), EffectKind (..), EventId (..), HandlerSpec (..), Prefix (..), Relay (..), condByName, condName, parseHandlerName, pendingCondIds, lockVolatiles, priorityScale)
import Engine.Format (trunc, truncBits)
import Engine.Rule (BoostStat (..), DamageKind (..), Effect (..), Hits (..), MoveRule (..), Ohko (..), MoveFlag (..), RuleTarget (..), SelfDestruct (..), Secondary (..), StatusId (..), VolRow (..), VolSite (..), executable, moveFlagName, moveHasFlag, moveRule, volatileRows)
import Engine.State
import Engine.Modifier (baseMod, chain, chainModify, finalModify, modify, modifyBy)
import Engine.Stats (actionSpeed, boostedStat, finalSpeed, parSpe)
import Engine.Turn (copyVolatileFrom, endlessBattleClause, getDamage, roundDiv, runMove, stagedAccuracy)
import Engine.Heard (monHeardMask, refreshHeard, refreshMonHeard)
import qualified Engine.Monad as EM
import Playout
import DamageQuery (damageCovered, damageProps)
import World (worldCovered, worldProps)
import Suppose (supposeCovered, supposeProps)
import Seeded (seededProps)
import Snapshot (snapshotProps)
import FFI (ffiCovered, ffiProps)
import Request (requestCovered, requestProps)
import View (viewProps)
-- slice 9a
import Engine.Dispatch (eachEvent, revertForme, setSpeciesMon, setSpreadOf, updateMaxHpMon)
import Engine.Team (SetSpec (ssName), spreadStats, teamSets)
import Engine.Dex (speciesData)
-- slice 10x
import Engine.Damage (isStellar)
import Engine.Dex (condSpec)
import Data.Maybe (isJust)
import Engine.Dispatch (transformInto)
import qualified Data.Set as Set
-- slice 10c
import Engine.Dex (NatureData (..))
-- slice 10h
import Engine.Dex (moveData, typeEffect)
import Engine.Dispatch (moveStatusTryHit, singleEvent, Owner (..))
import Engine.Damage (monTypesStored, unknownType)

-- | The unit tests build states by writing the fields of a Pokemon, a side or the field directly (@modifyMon a (\\m -> m {monAbility = ..})@), which leaves the stored event
-- masks (speed pass, work package 2: 'Engine.Heard') as they were. These run an engine action from the state with every mask recomputed first, and check the engine's
-- own writes on the way out: the battle the action returns must hold every mask as recomputed ('fresh'), or the test fails. So every unit test is also a check that the
-- engine refreshes what it writes; 'checkBattle' checks the same at every decision point of the playouts, and the checkmemo build compares every event point with the scan.
runEng :: Functor m => Dex -> EM.Eng m a -> Battle -> m (a, Battle)
runEng dex act = fmap (\(a, b) -> let b' = fresh dex b in b' `seq` (a, b')) . EM.runEng act . refreshHeard dex

evalEng :: Monad m => Dex -> EM.Eng m a -> Battle -> m a
evalEng dex act = fmap fst . runEng dex act

execEng :: Monad m => Dex -> EM.Eng m a -> Battle -> m Battle
execEng dex act = fmap snd . runEng dex act

-- | The battle, if each of its stored event masks equals the mask recomputed from its effects; an error naming the difference otherwise.
fresh :: Dex -> Battle -> Battle
fresh dex b
  | b' == b = b
  | otherwise = error ("stale event masks after an engine action:\n  stored     " ++ show (masks b) ++ "\n  recomputed " ++ show (masks b'))
  where
    b' = refreshHeard dex b
    masks x = (fHeard (bField x), [(sCondsHeard s, sSlotHeard s, sReach s, map monHeard (SV.toList (sMons s))) | s <- [bP1 x, bP2 x]])

main :: IO ()
main = do
  tier <- lookupEnv "POKESIM_TIER" >>= \t -> case t of
    Nothing -> pure "long"
    Just "long" -> pure "long"
    Just "fast" -> pure "fast"
    Just o -> die ("props: POKESIM_TIER must be fast or long, got " ++ show o)
  dexDir <- fromMaybe "data/gen9" <$> lookupEnv "POKESIM_DEX"
  -- POKESIM_ONLY=text runs only the properties whose name contains the text (a debugging aid)
  only <- lookupEnv "POKESIM_ONLY"
  let sel ps = maybe ps (\s -> [p | p@(PropertyName nm, _) <- ps, s `isInfixOf` nm]) only
  dex <- loadDex dexDir
  movesJson <- eitherDecodeFileStrict' (dexDir </> "moves.json") >>= either die pure
  conditionsJson <- eitherDecodeFileStrict' (dexDir </> "conditions.json") >>= either die pure
  abilitiesJson <- eitherDecodeFileStrict' (dexDir </> "abilities.json") >>= either die pure
  itemsJson <- eitherDecodeFileStrict' (dexDir </> "items.json") >>= either die pure
  speciesJson <- eitherDecodeFileStrict' (dexDir </> "species.json") >>= either die pure -- slice 9a
  let n = if tier == ("fast" :: String) then 100 else 2000 :: Int
      -- the properties with `cover` thresholds on rare events decide them statistically, not at a fixed count: 'stat'.
      stat = statistical 400
      -- the long tier keeps all n cases of these properties, as before, with the coverage statements set aside: the runs above decide those,
      -- and stop once they have (see 'statistical')
      allCases = if tier == ("fast" :: String) then [] else
        [ (fromString ("every case of: " ++ name), withTests (fromIntegral n) (withoutCovers prop))
        | (name, prop) <-
            [ ("random playouts over the pivot teams", pivotPlayouts dex), ("random playouts over the stat teams", statPlayouts dex)
            , ("Substitute", substituteCost dex), ("Magic Bounce", magicBounceHolds dex), ("Sucker Punch and Thunderclap", punchMoves dex)
            , ("damage abilities", damageAbilities dex), ("random playouts over the guard teams", guardPlayouts dex)
            , ("Magic Guard, Sturdy and Poison Heal", damageGuards dex), ("the immunity abilities", immunityAbilities dex)
            , ("Shell Armor", shellArmor dex), ("random playouts over the ability teams", abilityPlayouts dex)
            -- slice 9a
            , ("random playouts over the forme teams", formePlayouts dex), ("Disguise", disguiseDamage dex)
            -- slice 9b
            , ("random playouts over the sleep teams", sleepPlayouts dex)
            -- slice 10f
            , ("random playouts over the slice 10f teams", tenFPlayouts dex)
            -- slice 9d
            , ("random playouts over the lock teams", lockPlayouts dex)
            -- slice 9e
            , ("random playouts over the slot teams", slotPlayouts dex)
            , ("random playouts over the callback teams", callbackPlayouts dex) {- slice 9f -}
            , ("Endeavor, Counter and Mirror Coat", callbackMoves dex) {- slice 9f -}
            -- slice 9g
            , ("random playouts over the one-off teams", oneOffPlayouts dex), ("Belly Drum and Clangorous Soul", selfCostMoves dex)
            -- slice 9h
            , ("random playouts over the berry teams", berryPlayouts dex)
            -- slice 10c
            , ("random playouts over the eating teams", eatingPlayouts dex), ("Update berries", updateTriggers dex)
            -- the Endless Battle Clause's coverage of a berry-cycling tie on both sides is rare: decided by the run above, all cases here
            , ("Endless Battle Clause", endlessClause dex)
            -- slice 9i
            , ("random playouts over the item teams", itemPlayouts dex)
            -- slice 10a
            , ("random playouts over the modifier teams", modifierPlayouts dex), ("modifier abilities", modifierAbilities dex)
            , ("a revived member dragged in the same turn", reviveDragged dex)
            -- slice 10b
            , ("random playouts over the slice 10b item teams", items10bPlayouts dex)
            -- slice 10e
            , ("random playouts over the edit teams", editPlayouts dex), ("Sheer Force, Serene Grace, Skill Link and the flinch edits", moveEdits dex), ("Focus Band", focusBand dex), ("Big Root", bigRoot dex)
            , ("Grip Claw and Binding Band", bindingItems dex)
            -- slice 10g
            , ("random playouts over the trap teams", trapPlayouts dex)
            -- slice 10h
            , ("random playouts over the rewrite teams", rewritePlayouts dex)
            -- slice 10i
            , ("random playouts over the teams of slice 10i", tenIPlayouts dex)
            , ("random playouts over the item teams", itemPlayouts dex)
            -- slice 10j
            , ("random playouts over the 10j teams", tenJPlayouts dex), ("Fillet Away", filletAwayCost dex), ("moves with no target in singles", noTargetMoves dex)
            , ("False Swipe", falseSwipeLeaves dex)
            -- slice 10k
            , ("random playouts over the slice 10k teams", tenKPlayouts dex)
            -- slice 10x
            , ("random playouts over the caller teams", callerPlayouts dex) ]
            -- view slice, lane v-f
            ++ requestCovered dex
            -- the C ABI (lane c-abi)
            ++ ffiCovered dex
            -- the damage query
            ++ damageCovered dex
            -- the battle built from a view
            ++ worldCovered dex
            -- the battle a player supposes
            ++ supposeCovered dex ]
  putStrLn ("props: tier " ++ tier ++ ", " ++ show n ++ " tests per property (at least that many, and until the coverage statements are verified, for the playouts with coverage thresholds)")
  let
   groups =
    [ Group "engine" $ sel $
        [ ("random playouts keep the decision-point and state invariants", withTests (fromIntegral n) (playouts dex))
        -- view slice: the logging class
        , ("a playout under Logged Sample reaches the same battle at every step, with the same draws, as one under Sample, and logs a well-formed, canonical battle frame that parses back",
            withTests (fromIntegral n) (loggedPlayouts dex))
        , ("an edit of the last move line made after a decision point reaches no line before it; made without one it reaches the last move line",
            withTests (fromIntegral n) editsStopAtDecisionPoint)
        , ("random playouts over teams heavy in self-switch moves, Rocky Helmet, Shedinja, Regenerator, Natural Cure, Eject Button, Red Card and Eject Pack keep the invariants, switch flags and mid-turn requests included",
            stat (pivotPlayouts dex))
        -- slice 8a
        , ("random playouts over teams heavy in the stage and switch-in abilities (Intimidate, Dauntless Shield, Defiant, Contrary, Clear Body, Guard Dog, Inner Focus, Big Pecks, Mirror Armor, Keen Eye, Weak Armor, Justified, Gooey, Speed Boost) and the moves that change stages keep the invariants, the stage range and the once-only Dauntless Shield boost included",
            stat (statPlayouts dex))
        -- slice 7b
        , ("Substitute: a successful use costs exactly a quarter of the maximum HP and leaves a substitute of that size; a failed one changes nothing",
            stat (substituteCost dex))
        -- slice 9d
        , ("random playouts over teams heavy in the locked and charging moves (Outrage and kin, Hyper Beam and kin, Solar Beam, Solar Blade, Meteor Beam, Phantom Force), Power Herb, the Choice items and the moves that meet them keep the invariants: a recharging Pokemon spends nothing, a locked move costs no PP, and a charge ends with its second turn",
            stat (lockPlayouts dex))
        , ("bad input is rejected without draws", withTests (fromIntegral n) (badInput dex))
        -- campaign round 2
        , ("the optional fields of a set take Showdown's defaults, however they are left out: the same battle, and a set with no nature has a neutral spread", withTests (fromIntegral n) (setDefaults dex))
        , ("no effect the dex accepts listens to LockMove except the volatiles of lockVolatiles, so the event is only run for a Pokemon that holds one",
            withTests 1 (lockListeners dex))
        -- slice 9 base
        , ("a trapped Pokemon is offered the same moves and no switch, a hard-locked one move 1 alone, and a forced-switch request is neither",
            withTests (fromIntegral n) (trapAndLock dex))
        , ("battle.heal: with no TryHeal listener it restores up to the maximum HP of a Pokemon in play and changes nothing else, and draws nothing",
            withTests (fromIntegral n) (healPath dex))
        , ("Endless Battle Clause: nothing before turn 101, a tie after turn 1000, and from turn 101 it triggers exactly when every side is stale, one externally, and some side is trapped or has no live non-stale Pokemon to switch to, and a side loses by a cycler of its set (Harvest, Pickup, or Recycle in its set moves, not its current slots) with a restorative berry",
            stat (endlessClause dex))
        -- slice 9a
        , ("random playouts over teams heavy in the formes (Mimikyu with Disguise, Ogerpon with its masks, Arceus with its plates, Hoopa, Latios, Pikachu) and the item and protection moves that meet them keep the invariants, the forme changes and the untakeable masks and plates included",
            stat (formePlayouts dex))
        -- slice 10i
        , ("random playouts over teams heavy in the formes and boost abilities of slice 10i (Shields Down, Zero to Hero, Tera Shift and Tera Shell, Ice Face, Hunger Switch, Gulp Missile, Relic Song, Battle Bond, Intrepid Sword, Supersweet Syrup, As One, Chilling and Grim Neigh, Truant, Slow Start, Stall and the rest) keep the invariants: the species, stats and maximum HP of every forme, the once-only flags and the abilities' states",
            stat (tenIPlayouts dex))
        , ("Disguise: a Move's damage to an intact Mimikyu deals nothing and sets busted, any other damage and any other holder is unchanged; the Update that follows busts it into its Busted forme for exactly an eighth of its HP, once",
            stat (disguiseDamage dex))
        , ("the species gate: a battle-only forme is not a team member, nor one whose required item is unsupported nor Shaymin-Sky, and every other forme is",
            withTests 1 (speciesGate dex speciesJson))
        -- slice 10 base
        , ("a non-permanent forme change is undone by clearVolatile: the species, types, stats and speed are the base species' again, and setSpecies's stats are the set's spread on the species",
            withTests (fromIntegral n) (revertFormeUndoes dex))
        -- slice 9e
        , ("random playouts over teams heavy in Wish, Healing Wish, Lunar Dance and Future Sight, and in what meets them, keep the invariants, the slot conditions included",
            stat (slotPlayouts dex))
        , ("Wish: it lands at the first residual after its turn by half of the user's maximum HP, and never when the turn count wraps past it",
            withTests (fromIntegral n) (wishTiming dex))
        , ("Future Sight: the hit is made once, by the user that set it, at the first residual two turns on, on the Pokemon in the slot if it has not fainted, and never past turn 255",
            withTests (fromIntegral n) (futureTiming dex))
        , ("Healing Wish and Lunar Dance: a switch-in that needs it is fully healed and cured (PP too for Lunar Dance) and the condition ends; one that does not leaves it waiting",
            withTests (fromIntegral n) (healingWishSwap dex))
        , ("every move translates to Right or Left and supported moves are executable",
            withTests 1 (translation dex movesJson))
        -- slice 10z
        , ("a Baton Pass or Shed Tail copy carries exactly the volatiles that are not noCopy (Shed Tail: the Substitute alone), with their states and effectOrder 0, and the boosts of Baton Pass, and draws nothing",
            withTests (fromIntegral n) (copyVolatiles dex conditionsJson movesJson abilitiesJson itemsJson))
        , ("Metronome's list is the export's moves with the metronome flag and no nonstandard mark but Unobtainable, by number, and the engine accepts every one of them",
            withTests 1 (metronomeList dex movesJson))
        , ("every condition the engine runs is supported: a body for each handler the export lists",
            withTests 1 (conditionsSupported dex conditionsJson abilitiesJson movesJson itemsJson))
        -- slice 10 base
        , ("slice 10 rules: a move's flags, singles target, ohko and ignoreAbility are the export's, and a rule that uses what no phase runs yet is never accepted",
            withTests 1 (sliceTenRules dex movesJson))
        , ("every constant handler (a non-function on<Event> key) of a supported ability or item is a handler of it, with a constant body",
            withTests 1 (constantHandlers dex abilitiesJson itemsJson))
        , ("every row of the volatile table names a condition and, for a move's key, the move has that volatileStatus at that site",
            withTests 1 (volatileTable dex movesJson))
        , ("a field condition is supported exactly when it has bodies, one for each handler the export lists and no others",
            withTests 1 (fieldConditionsSupported dex))
        , ("an ability or item is supported exactly when it has bodies, one for each handler the export lists and no others",
            withTests 1 (effectsSupported dex))
        , ("a move is supported only with bodies, one for each handler of its own that the export lists and no others",
            withTests 1 (movesSupported dex movesJson))
        , ("no ability, item, condition or field condition listens to an event only moves' own handlers run",
            withTests 1 (moveEventsOnlyOfMoves dex))
        , ("only the Roost volatile listens to the Type event, so the types the state holds are getTypes()",
            withTests 1 (onlyRoostListensToType dex))
        , ("a fixed-damage move has no base power, and the damage-formula fields and the self boost belong to damaging moves",
            withTests 1 (damageFields dex))
        , ("a move's own BasePower handler sorts after every other BasePower handler, so it never ties with one",
            withTests 1 (moveBasePowerSortsLast dex))
        , ("speedSort: a sorted permutation, drawing exactly Showdown's shuffle ranges over each tie run in order",
            withTests (fromIntegral n) speedSortDraws)
        , ("every effect's event mask, and its mask per prefix, is exactly the events its handler list names, and every event fits the 128-bit mask",
            withTests 1 (eventMasksExact dex))
        , ("Court Change and Haze: the sides exchange the listed conditions with their states and nothing else changes; Haze clears the stages in play",
            withTests (fromIntegral n) (fieldMoves dex))
        , ("Knock Off, Thief and Trick: an item removal never creates an item, a refusal keeps it, and a swap hands each item over whole",
            withTests (fromIntegral n) (itemMoves dex))
        -- slice 8f
        , ("Magic Bounce: a reflectable status move aimed at an unsuppressed holder changes nothing on the holder or its side, and does land on the user",
            stat (magicBounceHolds dex))
        -- slice 9b
        , ("random playouts over teams heavy in Rest, Sleep Talk, the moves that confuse, Attract, Cute Charm, Poison Puppeteer, Bad Dreams and Sweet Veil keep the invariants, the sleep counter, the confusion counter and the attraction's source included",
            stat (sleepPlayouts dex))
        -- slice 9f
        , ("Endeavor, Counter and Mirror Coat: Endeavor leaves the target with the user's HP, or does nothing when the user has as much or more; Counter and Mirror Coat give back the damage a recorded hit set, or fail when none was recorded",
            stat (callbackMoves dex))
        -- slice 7d
        , ("Sucker Punch and Thunderclap: other queued actions never change whether onTry passes, and a failed move makes no accuracy, crit or damage draw and changes no HP",
            stat (punchMoves dex))
        , ("a weight-based base power never decreases as the target gets heavier or the user lighter",
            withTests (fromIntegral n) (weightBands dex))
        , ("a base-power callback never lowers the move's own base power below what its condition adds",
            withTests (fromIntegral n) (callbacksRaise dex))
        -- slice 8b
        , ("damage abilities: each one only raises or only lowers the damage of the hits it names and leaves every other hit alone, Supreme Overlord rises with the fallen count, and Unaware equals zeroed stages",
            stat (damageAbilities dex))
        -- slice 8c
        , ("random playouts over teams heavy in the immunity and guard abilities, their items and their moves keep the invariants, and reach what they guard against",
            stat (guardPlayouts dex))
        , ("Magic Guard, Sturdy and Poison Heal change a damage only where their handler acts: every other damage is the one a holder with no ability takes",
            stat (damageGuards dex))
        , ("Good as Gold, Water Absorb, Sap Sipper, Soundproof, Bulletproof and Levitate block a move before any other effect: the move changes nothing but the holder's HP (Water Absorb) or Attack (Sap Sipper)",
            stat (immunityAbilities dex))
        , ("Shell Armor: a move deals no more to its holder than to a Pokemon with no ability, whatever the crit roll, and draws the same",
            stat (shellArmor dex))
        -- slice 10e
        , ("random playouts over small teams heavy in the abilities and items of slice 10e (Sheer Force, Serene Grace, Stench, Skill Link, Scrappy, Mind's Eye, Unseen Fist, Strong Jaw, Galvanize, Pixilate, King's Rock, Razor Fang, the stat items, Room Service, White Herb, Normal Gem, Focus Band, Big Root, Shell Bell, Destiny Knot, Binding Band, Grip Claw) keep the invariants, and no item is ever created",
            stat (editPlayouts dex))
        , ("Focus Band draws once for every damage its holder takes, and leaves 1 HP exactly when the draw succeeds for a Move's damage that would have fainted it",
            stat (focusBand dex))
        , ("Big Root multiplies a drain, Leech Seed, Ingrain, Aqua Ring or Strength Sap heal by 5324/4096 and no other", stat (bigRoot dex))
        , ("Grip Claw makes a binding last 8 turns with no draw, Binding Band makes its divisor 6", stat (bindingItems dex))
        , ("Sheer Force, Serene Grace, Skill Link, Stench, King's Rock and Razor Fang against a holder of none: Sheer Force takes away exactly the draws of the secondaries and the self boost and never lowers the damage, Serene Grace changes no draw, Skill Link makes a 2-5 move hit five times, and the flinch edits add one draw to a damaging move with no flinch secondary",
            stat (moveEdits dex))
        -- slice 9f
        , ("random playouts over teams with the power and damage callback moves (Counter, Mirror Coat, Endeavor, Triple Axel, Population Bomb, Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption, Electro Ball, Beat Up) keep the invariants, the Counter and Mirror Coat volatiles included, and reach each kind of move",
            stat (callbackPlayouts dex))
        -- slice 8d
        , ("random playouts over small teams heavy in Flame Body, Static, Rough Skin, Toxic Chain, Synchronize, Magician, Pickpocket, Berserk, Moxie, Shield Dust and Bad Dreams keep the invariants, and no item is ever created",
            stat (abilityPlayouts dex))
        -- slice 10f
        , ("random playouts over small teams heavy in the moves of slice 10f (the two-turn moves, Gravity, the OHKO moves, Lock-On, Minimize, Glaive Rush, the protect-like moves, Charge, Aqua Ring, Ingrain, Disable and the rest) and what meets them keep the invariants",
            stat (tenFPlayouts dex))
        -- slice 9c
        , ("random playouts over small teams heavy in the volatile moves (Psychic Noise, Curse, Salt Cure, Destiny Bond, the binding moves, Leech Seed, Magnet Rise, Smack Down, Throat Chop, Focus Energy, Stockpile, Fairy Lock, Heal Bell, Skill Swap, Worry Seed) keep the invariants, and reach their volatiles, the traps and a trapped Pokemon",
            stat (volatilePlayouts dex))
        , ("Heal Block: every heal of its holder fails, changes nothing and draws nothing",
            withTests (fromIntegral n) (healBlockHolds dex))
        , ("Smack Down grounds whatever the types and ability, Magnet Rise (without it) lifts, and with neither a Pokemon is grounded as before",
            withTests (fromIntegral n) (groundedHolds dex))
        , ("Destiny Bond: a Pokemon holding it that is knocked out by a move takes the attacker with it (one faint queued behind the other), and by anything else it takes nothing",
            withTests (fromIntegral n) (destinyBondHolds dex))
        , ("Heal Bell cures every member of the user's team that has HP and a status, and nothing else, and fails exactly when it cured none",
            withTests (fromIntegral n) (healBellHolds dex))
        , ("Skill Swap exchanges the two abilities (leaving the base abilities) or changes neither, fails exactly for a fainted Pokemon or an unswappable ability, and a second swap puts them back",
            withTests (fromIntegral n) (skillSwapHolds dex))
        -- slice 9g
        , ("random playouts over small teams heavy in the one-off moves (the crash, exploding, once-only, self-boosting and burn-curing moves) keep the invariants, and a user of Explosion, Misty Explosion or Self-Destruct has fainted when the step ends",
            stat (oneOffPlayouts dex))
        , ("Belly Drum and Clangorous Soul: a use costs floor(maxhp / 2) or floor(maxhp * 33 / 100) and raises the stages, or, where Showdown's checks fail, changes nothing",
            stat (selfCostMoves dex))
        -- slice 9h
        , ("random playouts over small teams heavy in berries, Quick Claw, Bug Bite, Fling and Recycle keep the invariants (no berry's trigger holds at a decision point, no fling volatile survives one), and reach what the berries do",
            stat (berryPlayouts dex))
        , ("eatItem: a berry that is eaten leaves no item and its state, becomes lastItem, sets usedItemThisTurn and ateBerry, does what its onEat does and draws nothing; one that is refused changes nothing",
            withTests (fromIntegral n) (eatPath dex))
        , ("Recycle restores exactly lastItem to a Pokemon with no item, and fails otherwise; Bug Bite takes a berry from its target and gives it to the user to eat, and does nothing to another item",
            withTests (fromIntegral n) (recycleAndBugBite dex))
        , ("FractionalPriority: Quick Claw draws once for a queued move and adds 0.1, Custap Berry is eaten at a quarter of the HP or less for 0.1 and draws nothing, every other holder gets 0",
            withTests (fromIntegral n) (fractionalPriority dex))
        , ("every item the dex accepts has its Fling data from the export, in a case Fling models",
            withTests 1 (flingData dex))
        -- slice 10c
        , ("random playouts over small teams heavy in berries, Gluttony, Ripen, Cheek Pouch, Cud Chew, Harvest, Unnerve, Anger Shell, Pluck, Incinerate, Belch, Stuff Cheeks and Teatime keep the invariants, and reach what eating does",
            stat (eatingPlayouts dex))
        , ("Update: an onUpdate berry is eaten exactly when its trigger holds (a pinch at a quarter of the HP, or half with Gluttony's flag, a status, confusion, a spent move, half HP), unless a foe's Unnerve, Heal Block or Berserk's and Anger Shell's check refuses it",
            stat (updateTriggers dex))
        , ("eatItem on a berry of slice 10c: the item goes, its onEat's effect (heal, cure, stages, PP, confusion by nature) happens with Ripen's doubling and Cheek Pouch's heal, and the draws are those of Starf Berry and the confusion berries",
            withTests (fromIntegral n) (eatEffects dex))
        -- slice 9j
        -- slice 10b
        , ("random playouts over teams heavy in the items of slice 10b (the plates with Arceus and Multitype, the orbs and crystals, the Rusted Sword and Shield, Iron Ball, Ring Target, Utility Umbrella, Shed Shell, Ability Shield and the rest) keep the invariants: a species-bound item stays with its species, a Rusted holder is Crowned, and an Arceus with Multitype has its plate's type",
            stat (items10bPlayouts dex))
        , ("an Arceus with Multitype in play has the type of its plate (Normal without one) before Roost's Type listener runs, in any other case its forme's own types; Terastallization and a Pokemon out of play skip the Type event",
            stat (multitypeTypes dex))
        , ("Shed Shell: a holder is not trapped by a binding volatile or by Fairy Lock after the TrapPokemon event, whoever else holds the trap, and a holder of anything else is trapped exactly when the binding source is in play and it is no Ghost type",
            stat (shedShellTrap dex))
        , ("the items of slice 10b with no handler of their own are accepted with an empty handler list, and the export has no event key for them",
            withTests 1 (dataItems10b dex itemsJson))
        -- slice 9i
        , ("random playouts over small teams heavy in the held items of slice 9i (Air Balloon, Focus Sash, Weakness Policy, Throat Spray, Mental Herb, Mirror Herb, Sticky Barb, Metronome and the rest) keep the invariants, the items' state included, and no item is ever created",
            stat (itemPlayouts dex))
        , ("a Mirror Herb's packed boost table holds back the boosts that went in, in order", withTests (fromIntegral n) mirrorTable)
        -- slice 10a
        , ("random playouts over small teams heavy in the modifier abilities of slice 10a (the Ruin abilities, Armor Tail and Dazzling, Quick Feet, Hustle, Analytic, Adaptability and the rest) and the moves that meet them keep the invariants, and reach the Ruin, Quick Feet and priority-blocking holders",
            stat (modifierPlayouts dex))
        , ("modifier abilities: each one only raises or only lowers the damage of the hits it names, and leaves every other hit alone",
            stat (modifierAbilities dex))
        , ("Revival Blessing: the step's checks hold when the foe's Dragon Tail drags the revived member in later in the same turn, and when the member stays on the bench",
            stat (reviveDragged dex))
        , ("Quick Feet: a holder with a status is faster than the same Pokemon with no ability, and one with none is as fast",
            withTests (fromIntegral n) (quickFeetSpeed dex))
        , ("Heavy Metal and Light Metal: Low Kick and Grass Knot never give less against a heavier holder, and Heavy Slam never gives more, and the holder of neither is between them",
            withTests (fromIntegral n) (metalWeights dex))
        -- slice 10d
        , ("random playouts over small teams heavy in the abilities of slice 10d (the status and volatile guards, the on-hit reactions, the absorbs and the residual abilities) and the moves and items they meet keep the invariants",
            withTests (fromIntegral n) (playouts10d dex))
        , ("Earth Eater, Lightning Rod and Motor Drive block a move of their type before any other effect: the move changes nothing but the holder's HP (Earth Eater), Special Attack (Lightning Rod) or Speed (Motor Drive), and draws nothing",
            withTests (fromIntegral n) (absorbs10d dex))
        , ("Corrosion: a poisoner with it succeeds wherever one without it does, with the same result, and the two differ only for a Pokemon the type table protects",
            withTests (fromIntegral n) (corrosionHolds dex))
        , ("Immunity, Limber, Magma Armor and Comatose refuse exactly their statuses at SetStatus and change nothing for the others; Own Tempo and Oblivious refuse their volatile; and the Update cures what each one refuses",
            withTests (fromIntegral n) (statusGuards10d dex))
        , ("Liquid Ooze: a drain or Leech Seed heal of its victim damages the healer by the same amount, heals nothing, and changes nothing else; with no Liquid Ooze the healer only gains",
            withTests (fromIntegral n) (liquidOoze10d dex))
        , ("Queenly Majesty stops a move with priority against its holder, and Damp one that explodes (whichever side holds it), before any other effect: the target and the user's HP are unchanged and nothing is drawn",
            withTests (fromIntegral n) (moveStoppers10d dex))
        , ("Rock Head: a move with recoil costs its holder no HP",
            withTests (fromIntegral n) (rockHead10d dex))
        , ("Moody: a Residual raises at most one of the five stats below +6 and lowers at most one other above -6, draws one sample for each candidate list that is not empty, and leaves accuracy and evasion alone",
            withTests (fromIntegral n) (moody10d dex))
        , ("Pickup: a holder with no item takes the foe's last item when the foe used it this turn, with exactly one draw of random(1), and otherwise changes nothing and draws nothing",
            withTests (fromIntegral n) (pickup10d dex))
        -- slice 10g
        , ("random playouts over small teams heavy in the trapping, guard, room and weather entries of slice 10g (Shadow Tag, Arena Trap, Magnet Pull, Mean Look, Spirit Shackle, No Retreat, Perish Song, Yawn, Torment, Uproar, Rollout, Syrup Bomb, Tar Shot, Mist, Safeguard, Quick Guard, Wide Guard, Silk Trap, Magic Room, Wonder Room, Air Lock, Cloud Nine, Dry Skin, Klutz, Wind Rider) keep the invariants: a trapped or trapper volatile is linked to a Pokemon in play that links back, a Pokemon is trapped exactly when a trap holds, and the perish and yawn countdowns end as they should",
            stat (trapPlayouts dex))
        -- slice 10h
        , ("random playouts over small teams heavy in the type, ability, stat and move-slot rewrites (Soak, Forest's Curse, Role Play, Trace, Power Split, Power Trick, Mimic, Sketch and the rest) keep the invariants, and reach them",
            stat (rewritePlayouts dex))
        , ("Soak, Magic Powder, Forest's Curse, Conversion, Conversion 2 and Reflect Type: the types and the added type are what Showdown's setType and addType leave, a refusal changes nothing, and the draws are Conversion 2's one sample",
            withTests (fromIntegral n) (typeMovesHold dex))
        , ("Guard Split, Power Split, Speed Swap, Guard Swap, Heart Swap and Acupressure change exactly the stats or stages they name, as Showdown's formulas say; Power Trick undoes itself on a second use, and a switch-out gives the set's stats back",
            withTests (fromIntegral n) (statMovesHold dex))
        , ("Mimic and Sketch rewrite the user's first slot of the move as the target's last move (Mimic's undone at the switch-out, Sketch's permanent), and fail for exactly the moves Showdown's checks refuse",
            withTests (fromIntegral n) (slotMovesHold dex))
        , ("Role Play, Entrainment, Doodle, Simple Beam, Gastro Acid, Trace and Lingering Aroma copy or set an ability exactly where their checks allow, leave the base ability alone, and Trace draws once",
            withTests (fromIntegral n) (abilityMovesHold dex))
        -- slice 10j
        , ("random playouts over small teams heavy in the one-off moves of slice 10j (the callbacks, Fake Out, Dark Void, Doom Desire, the confusing moves and the moves with no target in singles) keep the invariants",
            stat (tenJPlayouts dex))
        , ("Fillet Away: a use costs floor(maxhp / 2) and raises Attack, Special Attack and Speed by 2, or, where Showdown's checks fail, changes nothing",
            stat (filletAwayCost dex))
        , ("Aromatic Mist, Coaching, Dragon Cheer and Helping Hand have no target in singles: the user spends one PP (no Pressure) and nothing else changes",
            stat (noTargetMoves dex))
        , ("False Swipe leaves its target at 1 HP or more", stat (falseSwipeLeaves dex))
        -- slice 10k
        , ("random playouts over small teams heavy in the moves of slice 10k (the sleep, confusion, binding, ignore-ability, stage-swapping, Stockpile and charge moves, Metal Burst, the power callbacks) keep the invariants and reach them",
            stat (tenKPlayouts dex))
        , ("Power Swap exchanges the Attack and Special Attack stages, Psych Up copies every stage and Focus Energy, Topsy-Turvy negates every stage and fails exactly when none is set",
            withTests (fromIntegral n) (stageMoves dex))
        , ("Reversal never gains power with HP and runs from 200 to 20, Last Respects adds 50 per fainted ally, Spit Up 100 per layer, Triple Kick 10 per hit; Metal Burst returns one and a half times the last damage (floored, at least 1) and 0 with none",
            withTests (fromIntegral n) (powerCallbacks dex))
        , ("Spite takes 4 PP from the slot of the target's last move (to 0 at most) and fails with no such slot or no PP, marking the slot used either way",
            withTests (fromIntegral n) (spiteHolds dex))
        -- slice 10x
        , ("random playouts over small teams heavy in Transform, Imposter, Illusion, Revival Blessing, Imprison, Copycat, Instruct, Fusion Bolt and Fusion Flare keep the invariants (the revive request, the copied state, the masks and the imprisoned slots included), and reach what they do",
            stat (callerPlayouts dex))
        , ("Transform: the user copies the target's species, types, stats, boosts, ability and moves (5 PP at most) exactly when Showdown lets it, a refused one changes nothing, and a switch-out gives the old state back",
            withTests (fromIntegral n) (transformCopies dex))
        , ("Fusion Bolt and Fusion Flare do more damage after the other was the last successful move of the turn, and the same as ever after themselves or nothing",
            withTests (fromIntegral n) (fusionDoubles dex))
        ] ++ allCases
    , Group "arithmetic (against JavaScript semantics)" $ sel
        [ ("roundDiv is Math.round(n / d)", withTests (fromIntegral n) propRoundDiv)
        , ("boostedStat is Math.floor(stat * stage multiplier)", withTests (fromIntegral n) propBoostedStat)
        , ("a paralysed action speed is floor(boosted speed * 50 / 100)", withTests (fromIntegral n) propParalysedSpeed)
        , ("an action speed is a 13-bit value, and Trick Room reverses the order of speeds", withTests (fromIntegral n) propActionSpeed)
        , ("stagedAccuracy is trunc(acc * stage multiplier)", withTests (fromIntegral n) propAccuracy)
        , ("trunc and truncBits are >>> 0 and its masks", withTests (fromIntegral n) propTrunc)
        , ("chain and chainModify are ((a * b + 2048) >> 12) of the scaled modifiers", withTests (fromIntegral n) propChain)
        , ("modify, modifyBy and finalModify are tr((tr(value * modifier) + 2047) / 4096)", withTests (fromIntegral n) propModify)
        , ("the STAB and burn modifiers are modify(value, 1.5) and modify(value, 0.5)", withTests (fromIntegral n) propDamageModifiers)
        ]
    , Group "view (the protocol vocabulary)" $ sel (viewProps dex n)
    , Group "request (the requests, the offered choices and the rejected ones)" $ sel (requestProps dex n stat)
    , Group "ffi (the C ABI over handles: masks, steps, rejections, forks and the log)" $ sel (ffiProps dex n stat)
    , Group "damage query (the damage of a move at a decision point, for every roll)" $ sel (damageProps dex n stat)
    , Group "world (a battle built from the description of one side's view)" $ sel (worldProps dex n stat)
    , Group "supposed battle (a side's sets replaced, and what follows from them)" $ sel (supposeProps dex stat)
    , Group "seeded world (a battle built from a view, played forward)" $ sel (seededProps dex n)
    , Group "snapshot (the flat numeric export of a battle and the static tables)" $ sel (snapshotProps dex n)
    ]
  -- POKESIM_RECHECK="seed1 seed2 skip" with POKESIM_ONLY=name replays one failure printed as `recheckAt (Seed a b) "skip"` (a debugging aid)
  recheckEnv <- lookupEnv "POKESIM_RECHECK"
  case (recheckEnv, concatMap groupProperties groups) of
    (Just r, [(_, prop)]) | [a, c, sk] <- words r -> recheckAt (Seed (read a) (read c)) (fromString sk) prop {propertyConfig = (propertyConfig prop) {propertyTerminationCriteria = NoConfidenceTermination 100000}}
    (Just _, _) -> die "props: POKESIM_RECHECK needs \"seed1 seed2 skip\" and POKESIM_ONLY naming exactly one property"
    _ -> H.defaultMain (map checkSequential groups)

-- | A property with `cover` statements, run until they are decided. Hedgehog's 'verifiedTermination' stops at the first multiple of 100
-- cases at which every cover's interval lies at or above its threshold (confirmed) or some cover's lies below it (refuted, and the
-- property fails). A cover whose true rate sits on its threshold is never decided, so a fixed count would pass or fail it by chance; here the
-- run goes on until it is. The confidence is one wrong verdict in 10^6.
--
-- Two things of hedgehog 1.7 shape the rest. Its 'wilsonBounds' divides the interval's offset by the denominator twice, so the interval is
-- too narrow, most of all at few cases: after 100 cases with no hit it still has a lower bound of 1.9%, which confirms a cover of 1% or less
-- (and the run then fails the cover's plain percentage check). So the cases of a run must not be few: `n` is a floor. And an early-terminating
-- run stops at 100 cases whatever 'withTests' says, so the floor is made by one more statement: an always-true cover whose threshold is the
-- lowest percentage that the interval confirms after exactly @n@ cases, which is confirmed from case @n@ on and never refuted. That works
-- only up to about 600 cases (the same narrow interval has an upper bound below 1 that falls under the threshold earlier for larger
-- ones), so the long tier's 2000 cases are run again beside this, by 'withoutCovers'.
withoutCovers :: Property -> Property
withoutCovers prop = prop {propertyTest = PropertyT (TestT (ExceptT (Lazy.WriterT (strip <$> runTestT (unPropertyT (propertyTest prop))))))}
  where strip (r, Journal logs) = (r, Journal [l | l <- logs, not (isLabel l)])
        isLabel l = case l of Label _ -> True; _ -> False

statistical :: Int -> Property -> Property
statistical n prop =
  withConfidence conf . verifiedTermination . withTests (fromIntegral n) $
    prop {propertyTest = propertyTest prop >> cover (realToFrac floorPct) (fromString ("at least " ++ show n ++ " cases")) True}
  where
    conf = 10 ^ (6 :: Int)
    floorPct = 100 * (fst (wilsonBounds (fromIntegral n) (fromIntegral n) (1 / 10 ^ (6 :: Int))) - 1e-9)

-- ---------------------------------------------------------------------------
-- Engine properties

playouts :: Dex -> Property
playouts dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, _) -> case request b of
      Finished _ -> success
      Awaiting {} -> footnote "playout ended without a result" >> failure

-- | View slice. The same random playout under 'Sample' and under 'Logged' 'Sample' from one seed: the battles after team preview and
-- after every step are equal, and so is the generator at the end (the same draws in the same order). The log the engine kept is
-- well-formed whatever the battle: every message is the canonical form of itself (the engine emits what parsing its text gives), every
-- omniscient line parses back to its message over the battle's roster, the turn lines count up from 1 by one, the log starts with
-- the header and ends with the result, and no Pokemon is named outside its team; and the scope of the log is no matter ('decisionPoint').
loggedPlayouts :: Dex -> Property
loggedPlayouts dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  let g0 = mkSMGen seed
      (plain, gPlain) = runSample g0 (tracePlayout dex t1 t2)
      ((logged, msgs), gLogged) = runSample g0 (runLogged (const 0) (tracePlayout dex t1 t2))
      roster = mkRoster dex gen9ou (PlayerInfo "P1" "" "", t1) (PlayerInfo "P2" "" "", t2)
  assert (not (null plain))
  annotate ("steps: " ++ show (length plain))
  assert (plain == logged)
  assert (show (gPlain :: SMGen) == show gLogged)
  -- the scope of the log is no matter: an edit never reaches behind a decision point, so one `runLogged` over the playout and one per step give the same messages
  fst (runSample g0 (scopedPlayout dex t1 t2)) === msgs
  -- canonical, and parsed back from its own line
  [m | m <- msgs, canonicalMsg dex m /= m] === []
  let parseAll _ [] = Right []
      parseAll st (m : ms) = do
        let line = renderMsg roster dex m
        (back, st') <- either (\e -> Left (show e ++ " on " ++ T.unpack line)) Right (parseMsg dex st line)
        -- (a hint for one side is the plain hint on a channel that reads it: the omniscient projection)
        if [back] == projectChannel Omniscient [m] then (back :) <$> parseAll st' ms else Left ("parsed " ++ show back ++ " from " ++ T.unpack line ++ ", emitted " ++ show m)
  -- (a team that names two Pokemon alike cannot be read back by name: the species clause of the format rules such a team out)
  let names t = [ssName set | set <- teamSets t]
      distinct = length (nub (names t1)) == length (names t1) && length (nub (names t2)) == length (names t2)
  if not distinct then success else case parseAll (newParseState Omniscient roster) msgs of
    Left e -> footnote e >> failure
    Right _ -> success
  -- the turn structure: `turn` lines 1, 2, 3, ...; the header first; the result once, after a blank line, with no turn structure after it.
  -- The move in progress may still add its lines after the result (battle-actions.ts 1038-1042: `resolveFaints({ checkWin: !pokemon.hp })`
  -- declares the winner before a multi-hit move's `-hitcount`).
  let turns = [n | MTurn n <- msgs]
  turns === take (length turns) [1 ..]
  take 4 msgs === [MTime 0, MGameType, MPlayer P1, MPlayer P2]
  let isResult m = case m of MWin _ -> True; MTie -> True; _ -> False
      (beforeResult, fromResult) = break isResult msgs
  case request (last logged) of
    Finished _ -> do
      length (filter isResult msgs) === 1
      take 1 (reverse beforeResult) === [MBlank]
      [m | m <- drop 1 fromResult, case m of MTurn _ -> True; MUpkeep -> True; _ -> False] === []
    Awaiting {} -> filter isResult msgs === []
  -- no reference outside a team, no health beyond its maximum
  let idents m = case m of
        MSwitch i _ _ _ -> [i]
        MDrag i _ _ _ -> [i]
        MMove i _ tg _ -> i : [t | TgtIdent t <- [tg]]
        MDamage i _ _ -> [i]
        MHeal i _ _ -> [i]
        MSetHp i _ _ -> [i]
        MFaint i -> [i]
        _ -> []
      healths m = case m of
        MSwitch _ _ h _ -> [h]
        MDrag _ _ h _ -> [h]
        MDamage _ h _ -> [h]
        MHeal _ h _ -> [h]
        MSetHp _ h _ -> [h]
        _ -> []
  assert (all (\(Ident _ ix _) -> ix >= 0 && ix < 6) (concatMap idents msgs))
  assert (all (\(Health shown _) -> case shown of HpExact hp mx -> hp > 0 && hp <= mx; HpFainted -> True; HpPercent _ -> False) (concatMap healths msgs))

-- | View slice. Under 'Logged', an edit of the last move line ('attrLastMove', 'retargetLastMove') made after a 'decisionPoint' reaches no move line emitted before it,
-- whatever the messages in between; made without one, it reaches the last move line there is.
editsStopAtDecisionPoint :: Property
editsStopAtDecisionPoint = property $ do
  let ident = Ident <$> Gen.element [P1, P2] <*> Gen.int (Range.linear 0 5) <*> Gen.bool
      moveLine = Gen.choice
        [ (\i m -> MMove i m TgtNone []) <$> ident <*> Gen.int (Range.linear 0 50)
        , (\i m -> MAnim i m TgtNone []) <$> ident <*> Gen.int (Range.linear 0 50) ]
      filler = Gen.choice [MFaint <$> ident, pure MBlank, pure MUpkeep]
  before <- forAll (Gen.list (Range.linear 0 8) (Gen.choice [moveLine, filler]))
  between <- forAll (Gen.list (Range.linear 0 4) filler)
  tgt <- forAll ident
  tags <- forAll (Gen.list (Range.linear 1 2) (Gen.element [TStill, TMiss, TNoTarget]))
  let run act = fst (runSample (mkSMGen 1) (fmap snd (runLogged (const 0) act)))
      edits = attrLastMove tags >> retargetLastMove tgt
      emitAll = mapM_ emit
      isMoveLine m = case m of MMove {} -> True; MAnim {} -> True; _ -> False
  run (emitAll before >> decisionPoint >> emitAll between >> edits) === run (emitAll before >> decisionPoint >> emitAll between)
  if any isMoveLine before then assert (run (emitAll before >> edits) /= run (emitAll before)) else success

-- | The same playout as 'tracePlayout', with a 'runLogged' of its own for 'newBattle' and for each 'step': the messages of every scope, in order.
scopedPlayout :: Dex -> Team -> Team -> Sample [Msg]
scopedPlayout dex t1 t2 = do
  (b0, m0) <- runLogged (const 0) (newBattle dex gen9ou t1 t2)
  go 0 b0 m0
  where
    go n b acc
      | n > stepCap = pure acc
      | otherwise = case request b of
          Finished _ -> pure acc
          Awaiting _ a1 a2 -> do
            cs <- (,) <$> pick b P1 a1 <*> pick b P2 a2
            (r, ms) <- runLogged (const 0) (step dex b cs)
            case r of
              Left _ -> pure acc
              Right b' -> go (n + 1 :: Int) b' (acc ++ ms)
    pick _ _ False = pure Nothing
    pick b p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)

-- | The battle after 'newBattle' and after each step of a random playout, whichever the monad.
tracePlayout :: MonadEngine m => Dex -> Team -> Team -> m [Battle]
tracePlayout dex t1 t2 = newBattle dex gen9ou t1 t2 >>= go 0
  where
    go n b
      | n > stepCap = pure [b]
      | otherwise = case request b of
          Finished _ -> pure [b]
          Awaiting _ a1 a2 -> do
            cs <- (,) <$> pick b P1 a1 <*> pick b P2 a2
            r <- step dex b cs
            case r of
              Left _ -> pure [b]
              Right b' -> (b :) <$> go (n + 1 :: Int) b'
    pick _ _ False = pure Nothing
    pick b p True = do
      let cs = legalChoices b p
      i <- roll 0 (length cs)
      pure (case drop i cs of (c : _) -> Just c; [] -> Nothing)
{-# INLINE tracePlayout #-}

-- | 'playouts' over 'genPivotTeams': the switch-flag invariants of 'checkBattle' and the mid-turn ones of 'checkStep' (slice 6a), the
-- force-switch ones (slice 6b) and the switch-out ones (slice 6c: Regenerator, Natural Cure, Eject Button, Red Card) and Eject Pack (6d: a used pack leaves its holder flagged, benched or fainted; `eject` never survives to a decision point), are checked at every state and step, and these teams reach the requests and drags they are about at every
-- few turns (the coverage statement fails the property if they stop doing so).
pivotPlayouts :: Dex -> Property
pivotPlayouts dex = property $ do
  (t1, t2) <- forAll (genPivotTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 10 "a forced switch (drag) happened" (seenDrags seen > 0)
      cover 5 "a Regenerator holder below max HP switched out" (seenRegen seen > 0)
      cover 2 "a statused Natural Cure holder switched out" (seenCure seen > 0)
      cover 2 "an Eject Button was used" (seenEject seen > 0)
      cover 3 "a Red Card was used" (seenRedCard seen > 0)
      cover 3 "an Eject Pack was used" (seenPack seen > 0)
      cover 1 "an Eject Pack was used by a Pokemon as it switched in" (seenPackIn seen > 0)
      -- slice 7a: the protect family succeeded, and again with the stall volatile in place (the counter climbed)
      cover 20 "a protect move succeeded (a stall volatile was held)" (seenStall seen > 0)
      cover 5 "a protect move succeeded with a stall counter of 9 or more" (seenStallClimb seen > 0)
      -- slice 7e
      cover 20 "a Pokemon was locked by a Choice item at a move request" (seenLocked seen > 0)
      cover 1 "a locked Pokemon had no PP left in its move (Struggle)" (seenLockStruggle seen > 0)
      -- slice 7c
      cover 10 "a move request came with an active Pokemon encored" (seenEncore seen > 0)
      cover 10 "a move request came with an active Pokemon taunted" (seenTaunt seen > 0)
      -- slice 7b: a Pokemon that had no Substitute has one after the step, and a substitute that was hit stays or breaks
      cover 10 "a Substitute was made" (seenSub seen > 0)
      cover 2 "a Substitute was hit" (seenSubHit seen > 0)
      -- slice 7f: a move request with a Pokemon under two disabling effects at once (the exact-moves check of checkBattle then combines them)
      cover 7 "a move request came with an active Pokemon under two disabling effects" (seenMultiDisable seen > 0)
      -- slice 8e: a Pokemon lost 2 PP to one move (a Pressure holder on the other side), and a Libero or Protean holder had changed its type
      cover 10 "a move cost 2 PP (Pressure)" (seenPressure seen > 0)
      cover 10 "a Libero or Protean holder changed its type" (seenTypeChange seen > 0)
      -- slice 8f: suppression and reflection
      cover 15 "an unfainted Neutralizing Gas holder was in play beside a foe at the end of a step" (seenGasOn seen > 0)
      cover 8 "a Neutralizing Gas holder left play" (seenGasLeft seen > 0)
      cover 5 "a reflectable status move was chosen into an unsuppressed Magic Bounce holder" (seenBounceTried seen > 0)
      cover 3 "a Mold Breaker user chose a move against an unsuppressed breakable ability" (seenBreaker seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 9b. 'playouts' over 'genSleepTeams': the invariants of 'checkBattle' (the sleep state, the confusion counter and the attraction's source among
-- them) and 'checkStep' (a sleeper's counter never goes up and it loses PP only in Sleep Talk's slot; a confusion goes down by at most one a step)
-- at every state and step. The covers keep the generator reaching what those invariants guard: a sleeper, one that wakes, one that picks Sleep
-- Talk, a confused Pokemon, one that stops being confused, an attracted one.
sleepPlayouts :: Dex -> Property
sleepPlayouts dex = property $ do
  (t1, t2) <- forAll (genSleepTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 20 "a Pokemon was asleep after a step" (seenAsleep seen > 0)
      cover 12 "a sleeper woke up" (seenWoke seen > 0)
      cover 10 "a sleeper chose Sleep Talk" (seenSleepTalk seen > 0)
      cover 8 "a Pokemon was confused after a step" (seenConfused seen > 0)
      cover 4 "a confusion ended" (seenConfusionEnded seen > 0)
      cover 10 "a Pokemon was attracted after a step" (seenAttracted seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 8a: 'playouts' over 'genStatTeams'. 'checkBattle' and 'checkStep' hold every stage in -6..6 and a Dauntless Shield boost to a
-- holder of the ability that never goes back; the coverage statements fail the property if these teams stop reaching the abilities.
statPlayouts :: Dex -> Property
statPlayouts dex = property $ do
  (t1, t2) <- forAll (genStatTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 5 "a Dauntless Shield holder spent its boost" (seenShieldBoost seen > 0)
      cover 5 "an Intimidate holder switched in" (seenIntimidateIn seen > 0)
      cover 10 "a holder of Clear Body, Guard Dog, Inner Focus, Big Pecks, Mirror Armor, Defiant or Contrary ended a step with a stage change" (seenDropAbility seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 9f. Endeavor, Counter and Mirror Coat through 'runMove' on a state from a random playout: the two Pokemon in play lose their statuses,
-- volatiles, abilities, items and stages, so that nothing but the move changes an HP. The user knows only the move, and for Counter and Mirror
-- Coat holds the volatile with a recorded hit (twice some damage, and the attacker's side) or one with none (or no volatile at all).
--
-- * Endeavor leaves a target that it can hit (not a Ghost) with exactly the user's HP when the user has less, and does nothing otherwise;
-- * Counter and Mirror Coat take the recorded damage from a target that can be hit (not a Ghost for Counter, a Dark type for Mirror Coat), at most
--   all its HP, and do nothing when no hit was recorded;
-- * none of them changes the user's HP.
callbackMoves :: Dex -> Property
callbackMoves dex = property $ do
  (t1, t2) <- forAll (genCallbackTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  name <- forAll (Gen.element ["endeavor", "counter", "mirrorcoat" :: T.Text])
  recorded <- forAll (Gen.maybe ((,) <$> Gen.int (Range.linear 1 300) <*> Gen.element [0, 1 :: Int]))
  hasVolatile <- forAll Gen.bool
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      ix = fromMaybe (-1) (M.lookup name (dxMoveIx dex))
      mv = dxMoves dex V.! ix
      condId = if name == "counter" then CCounter else CMirrorCoat
      stripped m = m {monStatus = StatusNone, monVolatiles = SV.empty, monAbility = fromMaybe 0 (M.lookup "noability" (dxAbilityIx dex)), monItem = noItem, monBoosts = noBoosts}
      state0 = case (name, recorded, hasVolatile) of
        ("endeavor", _, _) -> []
        (_, Just (d, s), True) -> [Volatile (fromEnum condId) (EffectState 0 1 (2 * d) s False)]
        (_, Nothing, True) -> [Volatile (fromEnum condId) (EffectState 0 1 0 (-1) False)]
        _ -> []
      bA = modifyMon user (\m -> (stripped m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False), monVolatiles = SV.fromList state0}) (modifyMon target stripped b0)
      u = monHp (monOf bA user)
      t = monHp (monOf bA target)
      immune = isImmune dex bA target (mvType mv)
      gap = case (name, recorded, hasVolatile) of
        ("endeavor", _, _) -> if u < t && not immune then t - u else 0
        (_, Just (d, _), True) -> if immune then 0 else min (2 * d) t
        _ -> 0
  case request b0 of
    Finished _ -> success
    Awaiting {} | not (monActive (monOf b0 user) && monActive (monOf b0 target) && u > 0 && t > 0) -> success
    Awaiting {} -> do
      let b' = fst (runSample (mkSMGen seed) (execEng dex (runMove (bFormat bA) dex user 0) bA))
      cover 10 "the move took HP from the target" (gap > 0)
      cover 15 "the move did nothing" (gap == 0)
      monHp (monOf b' user) === u
      monHp (monOf b' target) === t - gap

-- | slice 9f: 'playouts' over 'genCallbackTeams'. 'checkBattle' holds the Counter and Mirror Coat volatiles to their shape (duration 1, gone at every move
-- request, a state that is either blank or a recorded hit's even damage and attacker side) at every state; the covers keep the generator reaching a
-- successful use of each group of moves (a step that ends at a move request with the move as a Pokemon's last move and its result true).
callbackPlayouts :: Dex -> Property
callbackPlayouts dex = property $ do
  (t1, t2) <- forAll (genCallbackTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 2 "Counter or Mirror Coat dealt its damage" (seenCounterOk seen > 0)
      cover 2 "Endeavor dealt its damage" (seenEndeavorOk seen > 0)
      cover 4 "Triple Axel or Population Bomb was used" (seenMultiAccOk seen > 0)
      cover 14 "Payback, Temper Flare, Stomping Tantrum, Avalanche, Eruption, Electro Ball or Beat Up was used" (seenPowerOk seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 8d. 'playouts' over 'genAbilityTeams': the invariants of 'checkBattle' (Berserk's flag among them) and 'checkStep' (no step creates an
-- item: Magician, Pickpocket, Thief and Trick only move them) at every state and step. The covers keep the generator reaching the events of
-- the abilities: a Moxie holder boosted after a knockout, an item taken by Magician or Pickpocket (or Thief, Trick) into an empty hand, and a
-- Berserk holder that lost HP and had its Special Attack rise.
abilityPlayouts :: Dex -> Property
abilityPlayouts dex = property $ do
  (t1, t2) <- forAll (genAbilityTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 1 "a Moxie holder's Attack rose in a step where the foe fainted" (seenMoxie seen > 0)
      cover 1 "a Magician or Pickpocket holder with no item had one after the step" (seenThief seen > 0)
      cover 2 "a Berserk holder lost HP and its Special Attack rose" (seenBerserk seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 9c. 'playouts' over 'genVolatileTeams': the invariants of 'checkBattle' (the volatiles' states and durations, the trap at a request) and 'checkStep' at every state and
-- step. The covers keep the generator reaching the volatiles of the phase, a trapped Pokemon at a request (a binding move or Fairy Lock) and a Destiny Bond faint.
volatilePlayouts :: Dex -> Property
volatilePlayouts dex = property $ do
  (t1, t2) <- forAll (genVolatileTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      -- (the thresholds sit well under the rates the generator reaches: about 6, 15, 38, 18, 11 and 44 percent; a Smack Down is held in about 1 percent of the playouts, too few to cover)
      cover 3 "a Heal Block was held after a step" (seenHealBlock seen > 0)
      cover 8 "a Leech Seed was held after a step" (seenLeechSeed seen > 0)
      cover 15 "a partiallytrapped volatile was held after a step" (seenBound seen > 0)
      cover 5 "a Stockpile was held after a step" (seenStockpile seen > 0)
      cover 5 "a Magnet Rise was held after a step" (seenRisen seen > 0)
      cover 20 "a Pokemon was trapped (and not locked) at a move request" (seenTrappedAtRequest seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10f. 'playouts' over 'genTenFTeams': 'checkBattle' holds each volatile of the phase to its state (the semi-invulnerable turn pairs with its twoturnmove, the
-- one-turn volatiles are gone at a move request, Disable names a move the holder knows and has disabled, Gravity leaves no Pokemon in Fly, Bounce or Magnet Rise and disables
-- the moves with the `gravity` flag, ...). The covers keep the generator reaching them.
tenFPlayouts :: Dex -> Property
tenFPlayouts dex = property $ do
  (t1, t2) <- forAll (genTenFTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      -- (the thresholds sit under half of the lowest rates the generator reached in samples of 40 to 100 playouts: about 11, 17, 11, 5, 6, 5 and 13 percent)
      cover 6 "Gravity was up after a step" (seenGravityUp seen > 0)
      cover 8 "a Pokemon was in the semi-invulnerable turn of Fly, Bounce, Dig or Dive after a step" (seenSemiHeld seen > 0)
      cover 6 "a Pokemon held Aqua Ring or Ingrain after a step" (seenRingHeld seen > 0)
      cover 3 "a Pokemon held Disable after a step" (seenDisableHeld seen > 0)
      cover 3 "a Pokemon held Lock-On after a step" (seenLockOnHeld seen > 0)
      cover 3 "a Pokemon held Glaive Rush after a step" (seenGlaiveHeld seen > 0)
      cover 6 "a side chose an OHKO move" (seenOhkoChosen seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 9c. Heal Block (data/moves.ts 8279): a Pokemon in play with the volatile is never healed through @battle.heal@, whatever the amount, its HP, the source or the effect
-- (@onTryHeal@ returns false: the Z-power and Pollen Puff exceptions are not supported), and the call changes nothing and draws nothing.
healBlockHolds :: Dex -> Property
healBlockHolds dex = property $ do
  b00 <- someBattle dex
  who <- forAll Gen.enumBounded
  let a = activeActor who b00
      m0 = monOf b00 a
  hp <- forAll (Gen.int (Range.linear 1 (max 1 (monMaxHp m0))))
  amount <- forAll (Gen.int (Range.linear 0 (2 * monMaxHp m0)))
  withSource <- forAll Gen.bool
  -- (a played battle may already hold one: `volatiles` is a map, so the volatile is replaced, never doubled, which would make a second TryHeal listener and a speed tie)
  let blocked = Volatile (fromEnum CHealBlock) noEffectState {esDuration = 3}
      b = refreshHeard dex $ modifyMon a (\x -> x {monHp = if monFainted x then monHp x else hp, monVolatiles = SV.snoc (SV.filter (\(Volatile i _) -> i /= fromEnum CHealBlock) (monVolatiles x)) blocked}) b00
      source = if withSource then Just (activeActor (if who == P1 then P2 else P1) b) else Nothing
      (((ok, b'), draws)) = runCounter (runEng dex (battleHeal dex a source Nothing Nothing amount) b)
  ok === False
  b' === b
  draws === 0

-- | slice 9c. @isGrounded@ (pokemon.ts 2170): a Smack Down volatile grounds whatever the Pokemon's types and ability (the clause comes first), a Magnet Rise volatile without one lifts
-- it, and with neither the answer is the one the Pokemon gives without them (the Flying type and Levitate decide it).
groundedHolds :: Dex -> Property
groundedHolds dex = property $ do
  b00 <- someBattle dex
  who <- forAll Gen.enumBounded
  smack <- forAll Gen.bool
  rise <- forAll Gen.bool
  -- (a played battle may already hold either volatile on the Pokemon, and a volatile is added once: `volatiles` is a map, and a Smack Down already there grounds before
  -- anything the property adds, pokemon.ts 2172. The base has neither, so that `plain` is the answer without them.)
  let a = activeActor who b00
      b0 = modifyMon a (\x -> x {monVolatiles = SV.filter (\(Volatile i _) -> i `notElem` [fromEnum CSmackDown, fromEnum CMagnetRise]) (monVolatiles x)}) b00
      with c = modifyMon a (\x -> x {monVolatiles = SV.snoc (monVolatiles x) (Volatile (fromEnum c) noEffectState)})
      plain = isGrounded dex b0 a
      b1 = (if smack then with CSmackDown else id) ((if rise then with CMagnetRise else id) b0)
      -- pokemon.ts 2170-2182 asks Smack Down (`'smackdown' in this.volatiles`: also one the playout already put on the Pokemon, which made this property flaky) and then Iron Ball
      -- (slice 10b: `item === 'ironball'` while the item counts) before Magnet Rise's `return false`: both ground a Pokemon whatever else lifts it
      grounded0 = any (\(Volatile i _) -> i == fromEnum CSmackDown) (monVolatiles (monOf b0 a)) || hasItemByName dex b0 "ironball" (monOf b0 a)
      -- (pokemon.ts 2170-2173: Gravity and Ingrain ground a Pokemon before Smack Down, Magnet Rise or the types are asked (slice 10f): a played battle can hold either)
      fieldGrounds = (dxGravity dex >= 0 && any (\(CondEntry gi _) -> gi == dxGravity dex) (SV.toList (fPseudo (bField b0))))
        || any (\(Volatile i _) -> i == fromEnum CIngrain) (SV.toList (monVolatiles (monOf b0 a)))
      expected | smack || grounded0 || fieldGrounds = True
               | rise = False
               | otherwise = plain
  isGrounded dex b1 a === expected

-- | slice 9c. Destiny Bond (data/moves.ts 3485) through the faint queue: the holder knocked out by a Move whose source is a Pokemon of the other side with HP queues a faint of that
-- source, which 'resolveFaints' takes in the same call (so both are fainted and the queue is empty); knocked out by anything else (an effect that is no move, or no source), it takes nothing.
destinyBondHolds :: Dex -> Property
destinyBondHolds dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      -- the cause: nothing, a move (twice as likely, so the first cover below holds at 100 tests), or a future move's delayed hit (its `futuremove` flag makes
      -- Destiny Bond ignore it, moves.ts 3505)
      cause <- forAll (Gen.element [Nothing, moveCause, moveCause, futureMoveCause])
      withSource <- forAll (Gen.frequency [(3, pure True), (1, pure False)])
      let target = activeActor who b0
          src = activeActor (if who == P1 then P2 else P1) b0
          bond = Volatile (fromEnum CDestinyBond) noEffectState
          b1 = modifyMon target (\x -> x {monVolatiles = SV.snoc (monVolatiles x) bond}) b0 {bQueue = SV.empty}
          queued = applyDamage target (if withSource then Just src else Nothing) cause (monHp (monOf b1 target)) b1
          (((), b')) = fst (runCounter (runEng dex (resolveFaints dex False True) queued))
          srcAfter = monOf b' src
          takes = cause == moveCause && withSource && monHp (monOf b1 src) > 0
      assert (monFainted (monOf b' target))
      assert (SV.null (bFaintQueue b'))
      monFainted srcAfter === takes
      cover 8 "Destiny Bond took the attacker" takes
      cover 20 "Destiny Bond took nothing" (not takes)

-- | slice 9c. Heal Bell (data/moves.ts 8246): through the move's own hit, every member of the user's team with HP and a status is cured (the benched ones too: a benched Pokemon has no
-- ability in play to protect it, and the user is exempt from the check; a sleeper has its sleep state, which the cure resets), nothing else on either side changes, and the result is a failure exactly when none was cured.
healBellHolds :: Dex -> Property
healBellHolds dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  statuses <- forAll (Gen.list (Range.singleton 6) (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz, StatusSlp]))
  let user = activeActor who b0
      Actor up _ = user
      n = SV.length (sMons (sideOf up b0))
      b1 = refreshHeard dex $ foldl (\bb (o, st) -> modifyMon (Actor up o) (\x -> if monFainted x then x else x {monStatus = st, monStatusState = if st == StatusSlp then noEffectState {esA = 2, esB = 3} else noEffectState}) bb) b0 (zip [0 .. n - 1] statuses)
      mv = fromMaybe (error "healbell is not in the dex") (V.find ((== "healbell") . mvId) (dxMoves dex))
      (((res, _), b')) = fst (runCounter (runEng dex (moveOwnHit dex user user mv) b1))
      before o = monOf b1 (Actor up o)
      after o = monOf b' (Actor up o)
      curable o = monHp (before o) > 0 && monStatus (before o) /= StatusNone
      expectedAfter o = if curable o then refreshMonHeard dex (before o) {monStatus = StatusNone, monStatusState = noEffectState} else before o
  mapM_ (\o -> after o === expectedAfter o) [0 .. n - 1]
  sideOf (if up == P1 then P2 else P1) b' === sideOf (if up == P1 then P2 else P1) b1
  (res == HitOk) === any curable [0 .. n - 1]

-- | slice 9c. @battle.skillSwap@ (battle.ts 1325): it fails exactly when a Pokemon has fainted or an ability has @failskillswap@, and changes nothing then; otherwise the two abilities are
-- exchanged (the base abilities stay), and a second swap puts them back. Slice 10b: an Ability Shield holder on either side blocks it.
skillSwapHolds :: Dex -> Property
skillSwapHolds dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      ab1 <- forAll (Gen.element (V.toList (V.findIndices (const True) (dxAbilities dex))))
      ab2 <- forAll (Gen.element (V.toList (V.findIndices (const True) (dxAbilities dex))))
      let source = activeActor who b0
          target = activeActor (if who == P1 then P2 else P1) b0
          b1 = modifyMon target (\x -> x {monAbility = ab2}) (modifyMon source (\x -> x {monAbility = ab1}) b0) {bQueue = SV.empty}
          fails i = maybe False cnFailSkillSwap (dxAbilities dex V.!? i)
          -- (slice 10b: Ability Shield's onSetAbility returns null (items.ts 2-20), and skillSwap runs `SetAbility` on the target and then on the source (battle.ts 1337-1349), so a
          -- holder on either side that has the item (`hasItem`: not ignored) fails the swap)
          shielded x = hasItemByName dex b1 "abilityshield" (monOf b1 x)
          expectOk = not (monFainted (monOf b1 source) || monFainted (monOf b1 target) || fails ab1 || fails ab2 || shielded source || shielded target)
          run bb = fst (runCounter (runEng dex (skillSwap dex source target) bb))
          (ok, b2) = run b1
          (ok2, b3) = run b2
      ok === expectOk
      monBaseAbility (monOf b2 source) === monBaseAbility (monOf b1 source)
      monBaseAbility (monOf b2 target) === monBaseAbility (monOf b1 target)
      -- (slice 10h: a Pokemon that Skill Swap gives Trace runs Trace's Start, which copies the foe's ability at once, abilities.ts 5122-5153: the exchange is then not the end state)
      let traceIx = abilityIx dex "trace"
      if expectOk && ab1 /= traceIx && ab2 /= traceIx
        then do
          monAbility (monOf b2 source) === ab2
          monAbility (monOf b2 target) === ab1
          ok2 === True
          monAbility (monOf b3 source) === ab1
          monAbility (monOf b3 target) === ab2
        else if expectOk then success else do
          monAbility (monOf b2 source) === ab1
          monAbility (monOf b2 target) === ab2
      cover 10 "a swap happened" expectOk
      cover 3 "a swap failed" (not expectOk)


-- ---------------------------------------------------------------------------
-- slice 10h: type, ability, stat and move-slot rewrites

-- | slice 10h. 'playouts' over 'genRewriteTeams': 'checkBattle' and 'checkStep' hold every invariant (the exemptions for the rewrites are in "Playout", each cited), and the
-- covers keep the generator reaching each kind of rewrite.
rewritePlayouts :: Dex -> Property
rewritePlayouts dex = property $ do
  (t1, t2) <- forAll (genRewriteTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 25 "a Pokemon used a type move (Soak, Magic Powder, Conversion, Conversion 2, Reflect Type, Double Shock, Forest's Curse)" (seenTypeMove seen > 0)
      cover 20 "a Pokemon used an ability move (Role Play, Entrainment, Doodle, Simple Beam, Gastro Acid)" (seenAbilityMove seen > 0)
      cover 25 "a Pokemon used a stat move (Guard Split, Power Split, Speed Swap, Power Trick, Guard Swap, Heart Swap, Acupressure)" (seenStatMove seen > 0)
      cover 15 "a Pokemon used Mimic, Sketch or Last Resort" (seenSlotMove seen > 0)
      cover 20 "a Pokemon used Rage Fist, Retaliate, Tera Blast or Tera Starstorm" (seenPowerMove seen > 0)
      cover 2.5 "a Pokemon in play held an added type after a step" (seenAddedType seen > 0)
      cover 1.5 "a Pokemon had a Mimic slot after a step" (seenMimicked seen > 0)
      cover 12 "a Pokemon in play held stored stats other than its set's after a step" (seenStatsRewritten seen > 0)
      cover 5 "a Pokemon whose ability is Trace held another ability after a step" (seenTraced seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10h. The state of a rewrite test: a played battle with both Pokemon in play and nothing queued, the user (the player to move) and its target (the foe).
rewriteSetup :: Dex -> PropertyT IO (Maybe (Battle, Actor, Actor))
rewriteSetup dex = do
  r <- reachedBattle dex
  pure (case r of
    Nothing -> Nothing
    Just (b, who) -> Just (b {bQueue = SV.empty}, activeActor who b, activeActor (other who) b))

-- | A move of the dex by id.
dexMoveNamed :: Dex -> T.Text -> MoveData
dexMoveNamed dex name = fromMaybe (error (T.unpack name ++ " is not in the dex")) (V.find ((== name) . mvId) (dxMoves dex))

-- | A move's own @onHit@, run on a battle: the result, the draws made and the battle after.
hitOf :: Dex -> Battle -> Actor -> Actor -> MoveData -> (HitResult, Int, Battle)
hitOf dex b user target mv = let (((res, _), b'), draws) = runCounter (runEng dex (moveOwnHit dex user target mv) b) in (res, draws, b')

-- | slice 10h. The type moves against Showdown's @setType@ (pokemon.ts 2131-2151: refused for a Terastallized Pokemon and for Arceus and Silvally, else the types are the list and
-- @addedType@ is cleared), @addType@ (2153-2158: refused when Terastallized) and the moves' own checks (data/moves.ts): a refusal or a failed check changes nothing and draws nothing,
-- and Conversion 2's one @sample@ is the only draw. The expected types come from the type table and the moves' types, never from the engine's handlers.
typeMovesHold :: Dex -> Property
typeMovesHold dex = property $ do
  setup <- rewriteSetup dex
  case setup of
    Nothing -> success
    Just (b00, user, target) -> do
      name <- forAll (Gen.element ["soak", "magicpowder", "forestscurse", "conversion", "conversion2", "reflecttype"])
      tera <- forAll Gen.bool
      withAdded <- forAll Gen.bool
      lastUsed <- forAll (Gen.int (Range.linear (-1) (V.length (dxMoves dex) - 1)))
      -- (slice 10z: the type the last move ended with, which `lastMoveUsed.type` holds: any type, `???` and none included, whatever the move's own)
      lastType <- forAll (Gen.int (Range.linear (-2) (V.length (dxTypeNames dex) - 1)))
      let mv = dexMoveNamed dex name
          ty n = fromMaybe (-1) (V.elemIndex n (dxTypeNames dex))
          grass = ty "Grass"
          subject = if name `elem` ["soak", "magicpowder", "forestscurse"] then target else user
          other' = if subject == target then user else target
          prep x = x {monTerastallized = tera && not (monFainted x), monAddedType = if withAdded && monAddedType x == noType then grass else monAddedType x}
          b0 = modifyMon target (\x -> x {monLastMoveUsed = lastUsed, monLastMoveUsedType = if lastUsed < 0 || mvId (moveData dex lastUsed) == "struggle" then noType else lastType}) (modifyMon subject prep b00)
          before = monOf b0 subject
          (t1, t2, t3) = monTypes dex before
          sp = speciesData dex (monSpecies before)
          refused = monTerastallized before || spId sp `elem` ["arceus", "silvally"] || spBaseSpecies sp `elem` ["Arceus", "Silvally"]
          slot0 = case SV.uncons (monMoves (monOf b0 user)) of Just (ms, _) -> Just (mvType (moveData dex (msMove ms))); Nothing -> Nothing
          -- (Conversion is a move on the user: its hit's target is the user)
          (res, draws, b1) = hitOf dex b0 user (if name == "conversion" then user else target) mv
          after = monOf b1 subject
          typesAfter = monTypes dex after
          unchanged = b1 === b0
          lm = if lastUsed < 0 then Nothing else Just (dexMoveNamed' lastUsed)
          dexMoveNamed' i = moveData dex i
          attackType = case lm of Just m | mvId m /= "struggle" -> lastType; _ -> -1
          possible = [i | attackType >= 0, i <- [0 .. V.length (dxTypeNames dex) - 1], i `notElem` [t1, t2, t3], let c = typeEffect dex i attackType, c == 2 || c == 3]
      case name of
        _ | name == "soak" || name == "magicpowder" -> do
          let want = ty (if name == "soak" then "Water" else "Psychic")
          if (t1, t2, t3) == (want, noType, noType) || refused
            then res === HitFail >> unchanged
            else res === HitOk >> typesAfter === (want, noType, noType) >> monAddedType after === noType
          draws === 0
        "forestscurse" -> do
          let has = grass `elem` [t1, t2, t3]
          if has || monTerastallized before
            then res === HitFail >> unchanged
            else do
              res === HitOk
              (monType1 after, monType2 after) === (monType1 before, monType2 before)
              monAddedType after === grass
          draws === 0
        "conversion" -> case slot0 of
          Just want
            | want `elem` [t1, t2, t3] || refused -> res === HitFail >> unchanged
            | otherwise -> res === HitOk >> typesAfter === (want, noType, noType) >> monAddedType after === noType
          Nothing -> res === HitFail
        "conversion2" -> do
          case possible of
            [] -> res === HitFail >> unchanged >> draws === 0
            firstPossible : _ -> do
              draws === 1
              if refused then res === HitFail >> unchanged else res === HitOk >> typesAfter === (firstPossible, noType, noType)
        _ -> do
          -- reflecttype: the user takes the target's types (without the added one and `???`), Normal when it has only an added type, else fails; the added type is copied
          let targetM = monOf b0 other'
              copied = [t | t <- (let (a, b') = monTypesStored dex targetM {- slice 10z: `getTypes(true)` leaves the added type out, which 'monTypes' puts in the first free slot -} in if monTerastallized targetM && not (typeIsNamed dex (monTeraType targetM) "Stellar") then [monTeraType targetM] else [a | a /= noType] ++ [b' | b' /= noType]), t /= unknownType]
              ts' = if null copied && monAddedType targetM /= noType then [ty "Normal"] else copied
              userM = monOf b0 user
              userRefused = monTerastallized userM || spBaseSpecies (speciesData dex (monSpecies userM)) `elem` ["Arceus", "Silvally"] || spId (speciesData dex (monSpecies userM)) `elem` ["arceus", "silvally"]
          if userRefused || null ts'
            then res === HitFail >> unchanged
            else do
              res === HitOk
              monAddedType (monOf b1 user) === monAddedType targetM
              [t | t <- (let (a, b', _) = typesStored (monOf b1 user) in [a, b']), t /= noType] === take 2 ts'
          draws === 0
  where
    typesStored m = (monType1 m, monType2 m, noType)

-- | slice 10h. The stat moves against their Showdown formulas (data/moves.ts 7955 Guard Split, 13764 Power Split, 17434 Speed Swap, 7978 Guard Swap, 8453 Heart Swap, 137
-- Acupressure, 13816 Power Trick): exactly the named stats or stages change, to the floor of the average or to the other's, a second swap undoes the first, Acupressure's one
-- draw picks the first stat below +6 (the counter's draw is its lowest value), and Power Trick's volatile swaps Attack and Defense and swaps them back; the set's stats return at the
-- switch-out (@setSpecies(baseSpecies)@, pokemon.ts 1581).
statMovesHold :: Dex -> Property
statMovesHold dex = property $ do
  setup <- rewriteSetup dex
  case setup of
    Nothing -> success
    Just (b00, user, target) -> do
      name <- forAll (Gen.element ["guardsplit", "powersplit", "speedswap", "guardswap", "heartswap", "acupressure", "powertrick"])
      let stage = Gen.int (Range.linear (-6) 6)
          genBoosts' = Boosts <$> stage <*> stage <*> stage <*> stage <*> stage <*> stage <*> stage
      bu <- forAll genBoosts'
      bt <- forAll genBoosts'
      let noAbility = fromMaybe (-1) (M.lookup "noability" (dxAbilityIx dex))
          b0 = modifyMon target (\x -> x {monBoosts = bt, monAbility = noAbility, monVolatiles = SV.empty}) (modifyMon user (\x -> x {monBoosts = bu, monAbility = noAbility, monVolatiles = SV.empty}) b00)
          mv = dexMoveNamed dex name
          u0 = monOf b0 user
          t0 = monOf b0 target
          (res, draws, b1) = hitOf dex b0 user target mv
          u1 = monOf b1 user
          t1 = monOf b1 target
          (res2, _, b2) = hitOf dex b1 user target mv
          stats x = [stAtk x, stDef x, stSpa x, stSpd x, stSpe x]
          avg a b' = (a + b') `div` 2
          others keep m0 m1 = [v | (i, v) <- zip [0 :: Int ..] (stats (monStats m1)), i `notElem` keep] === [v | (i, v) <- zip [0 :: Int ..] (stats (monStats m0)), i `notElem` keep]
          boostsList x = [bsAtk x, bsDef x, bsSpa x, bsSpd x, bsSpe x, bsAccuracy x, bsEvasion x]
      case name of
        "guardsplit" -> do
          res === HitOk
          draws === 0
          [stDef (monStats u1), stDef (monStats t1)] === replicate 2 (avg (stDef (monStats u0)) (stDef (monStats t0)))
          [stSpd (monStats u1), stSpd (monStats t1)] === replicate 2 (avg (stSpd (monStats u0)) (stSpd (monStats t0)))
          others [1, 3] u0 u1 >> others [1, 3] t0 t1
          monBoosts u1 === monBoosts u0
        "powersplit" -> do
          res === HitOk
          draws === 0
          [stAtk (monStats u1), stAtk (monStats t1)] === replicate 2 (avg (stAtk (monStats u0)) (stAtk (monStats t0)))
          [stSpa (monStats u1), stSpa (monStats t1)] === replicate 2 (avg (stSpa (monStats u0)) (stSpa (monStats t0)))
          others [0, 2] u0 u1 >> others [0, 2] t0 t1
        "speedswap" -> do
          res === HitOk
          draws === 0
          stSpe (monStats u1) === stSpe (monStats t0)
          stSpe (monStats t1) === stSpe (monStats u0)
          others [4] u0 u1 >> others [4] t0 t1
          -- the cached speed is not refreshed (pokemon.speed is the cache; updateSpeed does it)
          monSpeed u1 === monSpeed u0
          res2 === HitOk
          monStats (monOf b2 user) === monStats u0
          monStats (monOf b2 target) === monStats t0
        "guardswap" -> do
          res === HitOk
          draws === 0
          (bsDef (monBoosts u1), bsSpd (monBoosts u1)) === (bsDef bt, bsSpd bt)
          (bsDef (monBoosts t1), bsSpd (monBoosts t1)) === (bsDef bu, bsSpd bu)
          [boostsList (monBoosts u1) !! i | i <- [0, 2, 4, 5, 6]] === [boostsList bu !! i | i <- [0, 2, 4, 5, 6]]
          monStats u1 === monStats u0
        "heartswap" -> do
          res === HitOk
          draws === 0
          monBoosts u1 === bt
          monBoosts t1 === bu
          monBoosts (monOf b2 user) === bu
          monBoosts (monOf b2 target) === bt
        "acupressure" -> do
          let below = [i | (i, v) <- zip [0 :: Int ..] (boostsList bu), v < 6]
              (resA, drawsA, bA) = hitOf dex b0 user user mv
              uA = monOf bA user
          case below of
            [] -> resA === HitFail >> drawsA === 0 >> bA === b0
            i : _ -> do
              resA === HitOk
              drawsA === 1
              boostsList (monBoosts uA) === [if j == i then min 6 (v + 2) else v | (j, v) <- zip [0 ..] (boostsList bu)]
        _ -> do
          -- powertrick: the volatile's start swaps Attack and Defense, a second use removes it and swaps them back; a switch-out gives the set's stats back
          let runV bb = fst (runCounter (runEng dex (addVolatile dex user CPowerTrick) bb))
              (okV, bV1) = runV b0
              uV1 = monOf bV1 user
              (_, bV2) = runV bV1
              reverted = revertForme (bFormat bV1) dex (setSpreadOf bV1 user) uV1
          okV === True
          (stAtk (monStats uV1), stDef (monStats uV1)) === (stDef (monStats u0), stAtk (monStats u0))
          monVolatiles (monOf bV2 user) === monVolatiles u0
          monStats (monOf bV2 user) === monStats u0
          monStats reverted === monBaseStoredStats uV1

-- | slice 10h. Mimic (data/moves.ts 11848) and Sketch (16557): the target's last move is copied into the user's first slot of the move (`source.moves.indexOf('mimic')`) when it is
-- not null, not a move the user knows, and has no @failmimic@ (@nosketch@): the slot has the move's own PP (`pp: move.pp, maxpp: move.pp`) and is not disabled or used. Mimic's slot goes
-- back at the switch-out, with the slots as they were (`this.moveSlots = this.baseMoveSlots.slice()`, pokemon.ts 1541); Sketch's stays (it writes @baseMoveSlots@ too).
slotMovesHold :: Dex -> Property
slotMovesHold dex = property $ do
  setup <- rewriteSetup dex
  case setup of
    Nothing -> success
    Just (b00, user, target) -> do
      name <- forAll (Gen.element ["mimic", "sketch"])
      let n = SV.length (monMoves (monOf b00 user))
          candidates = [i | (i, m) <- zip [0 ..] (V.toList (dxMoves dex)), mvSupported m, mvId m /= name]
      slot <- forAll (Gen.int (Range.linear 0 (n - 1)))
      lm <- forAll (Gen.frequency [(1, pure (-1)), (8, Gen.element candidates)])
      let mv = dexMoveNamed dex name
          moveIx = fromMaybe (-1) (M.lookup name (dxMoveIx dex))
          flag = if name == "mimic" then FlFailMimic else FlNoSketch
          setSlot x = x {monMoves = monMoves x SV.// [(slot, (monMoves x SV.! slot) {msMove = moveIx})], monTurn = (monTurn x) {mtBaseMoves = SV.empty, mtMimicMask = 0}}
          b0 = modifyMon target (\x -> x {monLastMove = lm}) (modifyMon user setSlot b00)
          u0 = monOf b0 user
          (res, draws, b1) = hitOf dex b0 user target mv
          u1 = monOf b1 user
          known = SV.any ((== lm) . msMove) (monMoves u0)
          firstSlot = fromMaybe (-1) (SV.findIndex ((== moveIx) . msMove) (monMoves u0))
          -- (slice 10x, stacking: a transformed user fails both, `source.transformed`, moves.ts 11862, 16572)
          copies = lm >= 0 && not known && not (moveHasFlag flag (mvRule (moveData dex lm))) && not (monTransformed u0)
          restored = clearVolatileTurnState u1
      draws === 0
      if copies
        then do
          res === HitOk
          let new = monMoves u1 SV.! firstSlot
          (msMove new, msPP new, msMaxPP new, msDisabled new, msUsed new) === (lm, mvPP (moveData dex lm), mvPP (moveData dex lm), False, False)
          [ms | (i, ms) <- zip [0 ..] (SV.toList (monMoves u1)), i /= firstSlot] === [ms | (i, ms) <- zip [0 ..] (SV.toList (monMoves u0)), i /= firstSlot]
          if name == "mimic"
            then do
              monMoves restored === monMoves u0
              (SV.null (mtBaseMoves (monTurn restored)), mtMimicMask (monTurn restored)) === (True, 0)
            else do
              monMoves restored === monMoves u1
              SV.length (mtBaseMoves (monTurn restored)) === 0
        else res === HitFail >> (b1 === b0)

-- | slice 10h. The ability moves and abilities against their Showdown checks (data/moves.ts 15328 Role Play, 4865 Entrainment, 3819 Doodle, 16486 Simple Beam, 6432 Gastro Acid;
-- data/abilities.ts 5120 Trace, 2388 Lingering Aroma; pokemon.ts 1930 setAbility): each fails exactly where a check says (same ability, @failroleplay@, @cantsuppress@, @noentrain@, Truant,
-- Simple; setAbility refuses a @cantsuppress@ ability on either side), changes nothing then, and otherwise sets the ability and leaves the base ability. Gastro Acid's volatile makes the
-- ability ignored; Trace samples once among the foes it can copy; Lingering Aroma spreads to a contact attacker.
abilityMovesHold :: Dex -> Property
abilityMovesHold dex = property $ do
  setup <- rewriteSetup dex
  case setup of
    Nothing -> success
    Just (b00, user, target) -> do
      name <- forAll (Gen.element ["roleplay", "entrainment", "doodle", "simplebeam", "gastroacid", "trace", "lingeringaroma"])
      abU <- forAll (Gen.element [0 .. V.length (dxAbilities dex) - 1])
      abT <- forAll (Gen.element [0 .. V.length (dxAbilities dex) - 1])
      let flagOf i f = maybe False (\cn -> f `elem` cnFlags cn) (dxAbilities dex V.!? i)
          idOf i = abilityId dex i
          ix n = fromMaybe (-1) (M.lookup n (dxAbilityIx dex))
          clean x = x {monItem = noItem, monVolatiles = SV.empty, monTerastallized = False}
          b0 = modifyMon target (\x -> (clean x) {monAbility = abT, monAbilityState = noEffectState}) (modifyMon user (\x -> (clean x) {monAbility = abU, monAbilityState = noEffectState}) b00)
          abilityOnly = name `elem` ["trace", "lingeringaroma"]
          mv = dexMoveNamed dex (if abilityOnly then "protect" else name)
          u0 = monOf b0 user
          t0 = monOf b0 target
          alive = monHp u0 > 0 && monHp t0 > 0
          -- the move's @onTryHit@ first (a falsy result fails the move before its hit), then its @onHit@
          tryOk = fst (fst (fst (runCounter (runEng dex (moveStatusTryHit dex user target mv) b0))))
          (res, draws, b1) = hitOf dex b0 user target mv
          (resF, _, bF) = if abilityOnly then (HitOk, 0, b0) else if tryOk then (res, draws, b1) else (HitFail, 0, b0)
          u1 = monOf bF user
          t1 = monOf bF target
          cant i = flagOf i "cantsuppress"
      -- (no draw is asserted for the moves: the ability that lands may start something that sorts a tie, as Drizzle's rain does)
      monBaseAbility u1 === monBaseAbility u0
      monBaseAbility t1 === monBaseAbility t0
      case name of
        "roleplay" -> do
          let ok = abU /= abT && not (flagOf abT "failroleplay") && not (cant abU) && not (cant abT) && alive
          if ok then resF === HitOk >> monAbility u1 === abT >> monAbility t1 === abT else (monAbility u1, monAbility t1) === (abU, abT)
        "entrainment" -> do
          let ok = abU /= abT && not (cant abT) && idOf abT /= "truant" && not (flagOf abU "noentrain") && not (cant abU) && alive
          if ok
            then resF === HitOk >> monAbility t1 === abU >> monAbility u1 === abU >> assert (monVolatileStaleness t1)
            else (monAbility u1, monAbility t1) === (abU, abT)
        "doodle" -> do
          -- (the move has no onTryHit: the whole of it is its onHit, which `-fail`s with NOT_FAIL)
          let (resD, _, bD) = hitOf dex b0 user target mv
              ok = not (flagOf abT "failroleplay") && abU /= abT && not (cant abU) && not (cant abT) && alive
          if ok then resD === HitOk >> monAbility (monOf bD user) === abT else resD === HitNotFail >> (monAbility (monOf bD user), monAbility (monOf bD target)) === (abU, abT)
        "simplebeam" -> do
          let ok = not (cant abT) && idOf abT /= "simple" && idOf abT /= "truant" && alive
          if ok then resF === HitOk >> monAbility t1 === ix "simple" >> monAbility u1 === abU else (monAbility u1, monAbility t1) === (abU, abT)
        "gastroacid" -> do
          let blocked = cant abT
          tryOk === not blocked
          if blocked
            then bF === b0
            else do
              let (added, bG) = runCounter' (addVolatile dex target CGastroAcid) b0
                  runCounter' act bb = fst (runCounter (runEng dex act bb))
              added === True
              ignoringAbility dex bG target === True
              hasAbilityByName dex bG target (idOf abT) === False
              monAbility (monOf bG target) === abT
        "trace" -> do
          -- the holder is the user; its ability state's seek flag is set by the Start event, which runs Update at once
          let b2 = modifyMon user (\x -> x {monAbility = ix "trace"}) b0
              ((_, b3), d) = runCounter (runEng dex (singleEvent dex EvStart (EffectKey EffAbility (ix "trace")) (OwnMon user) Nothing Nothing RNone) b2)
              possible = alive && not (flagOf abT "notrace") && idOf abT /= "noability"
              u3 = monOf b3 user
          -- (the copied ability's own Start may draw too: at least the one sample)
          -- (`setAbility` refuses a @cantsuppress@ ability, pokemon.ts 1938, after the sample: Trace keeps itself against Gulp Missile or Disguise)
          if possible
            then assert (d >= 1) >> monAbility u3 === (if cant abT then ix "trace" else abT)
            else d === 0 >> monAbility u3 === ix "trace"
          monBaseAbility u3 === monBaseAbility u0
        _ -> do
          -- lingeringaroma: the holder is the target, hit by a contact move of the user
          let b2 = modifyMon target (\x -> x {monAbility = ix "lingeringaroma", monAbilityState = noEffectState}) b0
              contacts = [m | m <- V.toList (dxMoves dex), mvSupported m, mrContact (mvRule m), not (mvStatus m)]
          cm <- forAll (Gen.element (if null contacts then [mv] else contacts))
          let ((_, b3), _) = runCounter (runEng dex (runEvent dex EvDamagingHit target (Just user) (Just cm) (RInt 1)) b2)
              u3 = monOf b3 user
              -- (an attacker with Neutralizing Gas makes the holder's ability ignored, `ignoringAbility` pokemon.ts 891, so its handler does not run)
              spreads = not (cant abU) && idOf abU /= "lingeringaroma" && idOf abU /= "neutralizinggas" && mrContact (mvRule cm) && monHp u0 > 0
          if spreads then monAbility u3 === ix "lingeringaroma" else monAbility u3 === abU

-- | slice 9d. 'playouts' over 'genLockTeams': 'checkBattle' holds each lock volatile to its state (durations, the move it names, a charge's pairing of
-- @twoturnmove@ with its move's volatile, a hard lock that traps) and 'checkStep' ('lockStepOk') the turns of a locked Pokemon (a recharging one spends
-- no PP and has a @null@ move result; a locked move and a charge's second turn cost no PP; a charge is gone at the next move request). The covers keep
-- the generator reaching them.
lockPlayouts :: Dex -> Property
lockPlayouts dex = property $ do
  (t1, t2) <- forAll (genLockTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 5 "a move request came with an active Pokemon locked by lockedmove" (seenLockedMove seen > 0)
      cover 8 "a move request came with an active Pokemon that must recharge" (seenRecharge seen > 0)
      cover 4 "a move request came with an active Pokemon charging a two-turn move" (seenCharge seen > 0)
      cover 5 "a Pokemon spent a turn locked into its move" (seenLockedRan seen > 0)
      cover 8 "a Pokemon spent a turn recharging" (seenRechargeRan seen > 0)
      cover 4 "a Pokemon spent the second turn of a two-turn move" (seenChargeRan seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure
-- | slice 9g. 'playouts' over 'genOneOffTeams': the invariants of 'checkBattle' (the per-turn state, the disabled slots among them: a `cantusetwice`
-- move is offered no more than the disabling effects allow) and of 'checkStep' (a user of Explosion, Misty Explosion or Self-Destruct has
-- fainted when the step ends: `selfdestruct: 'always'`). The covers keep the generator reaching the moves.
oneOffPlayouts :: Dex -> Property
oneOffPlayouts dex = property $ do
  (t1, t2) <- forAll (genOneOffTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 12 "a Pokemon used Explosion, Misty Explosion or Self-Destruct" (seenBoom seen > 0)
      cover 7 "a Pokemon used Belly Drum or Clangorous Soul" (seenSelfCost seen > 0)
      cover 10 "a Pokemon used High Jump Kick, Supercell Slam or Steel Beam" (seenCrashMove seen > 0)
      cover 5 "a move request came with a cantusetwice move disabled after its use" (seenHammerOff seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 9g. Belly Drum and Clangorous Soul used with the foe switching (so that nothing else hits the user), as 'substituteCost' does for
-- Substitute. Showdown's rules, from data/moves.ts: Belly Drum (1216) fails at half HP or less (`hp <= maxhp / 2`), with Attack at +6 or more, or with a
-- maximum of 1; else it costs `directDamage(maxhp / 2)` (floored, at least 1) and raises Attack by 12 (Contrary: lowers it by 12), capped at -6..6.
-- Clangorous Soul (2501) fails at 33% or less (`hp <= maxhp * 33 / 100`) or with a maximum of 1; its onTryHit then raises all five stats by 1 (Contrary:
-- lowers), and fails (null) with nothing changed when none moves; else it costs `directDamage(maxhp * 33 / 100)` (floored, at least 1).
-- The checks hold only when nothing else changes the user's HP or stages in the step: no status, no residual item, no weather or terrain before or
-- after, no Speed Boost, and no foe that could bring Intimidate or Neutralizing Gas in.
selfCostMoves :: Dex -> Property
selfCostMoves dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith ["bellydrum", "clangoroussoul", "bellydrum", "clangoroussoul", "recover", "swordsdance", "tackle", "substitute"] dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 12))
  let reached = fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True)))
  b <- evalEither reached
  let moveIdOf p j = [mvId (dxMoves dex V.! msMove ms) | Just ms <- [monMoves (monOf b (activeActor p b)) SV.!? (j - 1)]]
      usableOf p j = maybe False (\ms -> not (msDisabled ms) && msPP ms > 0) (monMoves (monOf b (activeActor p b)) SV.!? (j - 1))
      costOf p = [(c, mid) | c@(Move j) <- legalChoices b p, [mid] <- [moveIdOf p j], mid `elem` ["bellydrum", "clangoroussoul"], usableOf p j]
  case request b of
    Awaiting MoveRequest True True | sides@(_ : _) <- [q | q <- [P1, P2], not (null (costOf q))] -> do
      p <- forAll (Gen.element sides)
      let foe = if p == P1 then P2 else P1
          a = activeActor p b
          m = monOf b a
          costChoices = costOf p
          switches = [c | c@(Switch _) <- legalChoices b foe]
          -- (a hard lock (Outrage, Raging Fury, a charge) is offered `move 1` for the move it forces, so `move 1` is not the move that runs)
          residualItem = itemId dex (monItem m) `elem` ["leftovers", "blacksludge", "flameorb", "toxicorb", "stickybarb"]
          -- a berry the cost can trigger eats in the same step (items.ts 5768 sitrusberry onUpdate, hp <= maxhp / 2; 5510 salacberry and 3265 lansatberry, hp <= maxhp / 4)
          -- (slice 10c: every Update berry, by its own trigger once the cost is paid: Belly Drum's is half the maximum HP, Clangorous Soul's 33%)
          triggerBerry = case costChoices of
            (_, mid) : _ -> berryMayEat dex m (if mid == "bellydrum" then max 1 (monMaxHp m `quot` 2) else max 1 (monMaxHp m * 33 `quot` 100))
            [] -> False
          -- a confused or infatuated holder may not move at all: confusion's onBeforeMove hurts it 1 time in 3 instead (conditions.ts 179-196), attract's stops it half the time
          -- (moves.ts 706); its HP is then not the move's cost
          mayBeStopped = any (\(Volatile i _) -> i `elem` map fromEnum [CConfusion, CAttract]) (SV.toList (monVolatiles m))
          -- the volatiles with a Residual that takes HP from the holder: the step compares the HP after the whole turn, like the items above
          -- (moves.ts 10209 leechseed, 3269 curse, 15636 saltcure; conditions.ts 233-234 partiallytrapped)
          -- a slot condition of the holder's side acts in the same step: Wish heals, Healing Wish and Lunar Dance heal and cure, Future Sight hits (moves.ts 20922, 8354, 10570,
          -- conditions.ts 379-420)
          slotPending = not (SV.null (sSlotConds (sideOf p b)))
          -- (slice 10f: Aqua Ring and Ingrain heal baseMaxhp / 16 at their Residual, moves.ts 480-483 and 9627-9629)
          residualVolatile = any (\(Volatile i _) -> i `elem` map fromEnum [CLeechSeed, CSaltCure, CCurse, CPartiallyTrapped, CAquaRing, CIngrain, CConfusion {- slice 10f: a confused user may hit itself instead of moving (conditions.ts confusion onBeforeMove, 33%), which a long run reached -}]) (SV.toList (monVolatiles m))
          foeBench = SV.toList (sMons (sideOf foe b))
          -- (a foe that switches in with Mirror Armor reflects a drop back at the holder: the Sticky Web on its side lowers the incoming Pokemon's Speed with the holder as the source,
          -- abilities.ts mirrorarmor `onTryBoost`, moves.ts stickyweb `onSwitchIn`)
          foeDisturbs = any (\x -> abilityId dex (monAbility x) `elem` (["intimidate", "neutralizinggas", "mirrorarmor", "supersweetsyrup"] ++ [ab | itemId dex (monItem m) == "mirrorherb" || abilityId dex (monAbility m) == "opportunist" {- slice 10z: abilities.ts 3042-3053 -}, ab <- ["moody", "speedboost", "dauntlessshield", "intrepidsword", "download" {- slice 10z: abilities.ts download onStart -}]])) foeBench
            -- (slice 10z: an Imposter foe that switches in takes the user's ability, whose Start runs for the copy: an Intimidate user's copy lowers the user's Attack first, abilities.ts
            -- imposter onSwitchIn, pokemon.ts 1373)
            || (any (\x -> abilityId dex (monAbility x) == "imposter") foeBench && abilityId dex (monAbility m) `elem` ["intimidate", "supersweetsyrup"])
          -- (a Mirror Herb holder copies the stage a foe raises as it switches in, Dauntless Shield's Defense or Intrepid Sword's Attack: items.ts mirrorherb `onFoeAfterBoost`)
          -- (slice 10i: Supersweet Syrup lowers the foe's evasion at its switch-in, which a Competitive or Defiant user answers: abilities.ts 4713-4730)
          quiet x = fWeather (bField x) == noCond && fTerrain (bField x) == noCond
      case (costChoices, switches) of
        -- (slice 10i: a Truant holder with the volatile loses the move at BeforeMove: abilities.ts 5193-5202)
        ((c, mid) : _, sw : _) | monStatus m == StatusNone, not (hardLocked m), not residualItem, not residualVolatile, not triggerBerry, not slotPending, not mayBeStopped, abilityId dex (monAbility m) /= "speedboost", abilityId dex (monAbility m) /= "moody" {- slice 10d: Moody moves two stages at the Residual, abilities.ts 2702-2727 -}, not foeDisturbs, not (hasVolatileOf CTruant m), not (hasVolatileOf CEncore m {- slice 10i: moves.ts 4760, Encore's onOverrideAction swaps the chosen move for the encored one -}) -> do
          let cs = if p == P1 then (Just c, Just sw) else (Just sw, Just c)
          b' <- evalEither (either (Left . show) Right (fst (runSample (mkSMGen seed) (step dex b cs))))
          let m' = monOf b' (activeActor p b')
              contrary = hasAbilityByName dex b a "contrary"
              atk0 = boostOf BAtk (monBoosts m)
              -- (slice 10a: Simple doubles every change, data/abilities.ts 4285-4297: Clangorous Soul's +1 is +2; Belly Drum's +12 is capped at +6 either way)
              simple = hasAbilityByName dex b a "simple"
              stepStage s = if contrary then max (-6) (s - 1) else if simple then min 6 (s + 2) else min 6 (s + 1)
              stats = [BAtk, BDef, BSpa, BSpd, BSpe]
              stages x = [boostOf st (monBoosts x) | st <- stats]
              -- (slice 10e: a White Herb holder that the cost leaves with a negative stage, a Contrary holder's, resets it at the move's AfterMove: items.ts 7682-7740,
              -- onAnyAfterMove)
              herb = hasItemByName dex b "whiteherb" m
              hpHalf = monMaxHp m `quot` 2
              hpSoul = max 1 (monMaxHp m * 33 `quot` 100)
              (works, cost, expected)
                | mid == "bellydrum" =
                    ( 2 * monHp m > monMaxHp m && atk0 < 6 && monMaxHp m /= 1, max 1 hpHalf
                    , [if contrary then max (-6) (atk0 - 12) else 6] ++ drop 1 (stages m) )
                | otherwise =
                    -- a Throat Spray holder uses the item after the sound move Clangorous Soul: its `boosts` (spa 1) go through the same boost (items.ts 6333-6347, moves.ts 2509)
                    -- (slice 10g: an ignored item (Klutz, Magic Room, Embargo) has no handler run, battle.ts 881: no Throat Spray boost then)
                    let throat = itemId dex (monItem m) == "throatspray" && not (ignoringItem dex b m)
                        next = [if throat && st == BSpa then stepStage (stepStage v) else stepStage v | (st, v) <- zip stats (stages m)]
                     in (100 * monHp m > 33 * monMaxHp m && monMaxHp m /= 1 && next /= stages m, hpSoul, next)
          cover 5 "Belly Drum or Clangorous Soul was tried in isolation" True
          footnote ("the user's ability, item, moves, then the foe's members' abilities, items and moves: " ++ show (abilityId dex (monAbility m), itemId dex (monItem m), [mvId (moveData dex (msMove ms)) | ms <- SV.toList (monMoves m)], monHp m, monHp m')
            ++ show [(abilityId dex (monAbility x), itemId dex (monItem x), [mvId (moveData dex (msMove ms)) | ms <- SV.toList (monMoves x)]) | x <- foeBench])
          -- (and only when the turn was played out: a foe whose incoming Pokemon a hazard knocks out asks for its replacement before the holder's move, battle.ts runAction)
          -- (slice 10z: and whose ability is the one it began with: a Trace holder copies the incoming foe's ability when that foe switches in, abilities.ts trace onStart, and a copied Contrary or
          -- Simple changes what the move does, as in 'filletAwayCost')
          if quiet b && quiet b' && bTurn b' > bTurn b && activeActor p b' == a && monActive m' && monHp m' > 0 && monStatus m' == StatusNone && abilityId dex (monAbility m') == abilityId dex (monAbility m)
          -- (slice 10j: the Pokemon that paid is still the one in the slot)
            then
              if works
                then (monHp m' === monHp m - cost) >> (stages m' === (if herb then map (max 0) expected else expected))
                else (monHp m' === monHp m) >> (stages m' === stages m)
            else success
        _ -> success
    _ -> success

-- | slice 9i. 'playouts' over 'genItemTeams': the invariants of 'checkBattle' (the items' state among them) and 'checkStep' (no step creates an
-- item: Sticky Barb, Trick, Thief, Magician and Pickpocket only move them) at every state and step. The covers keep the generator reaching the
-- events of the items: a pop of an Air Balloon, a Focus Sash that left 1 HP, a Weakness Policy, a Throat Spray, a Mental Herb, a Mirror Herb, a
-- Sticky Barb that changed hands, and a Metronome holder's second consecutive use.
-- | slice 10g. 'playouts' over 'genTrapTeams': the invariants of 'checkBattle' (a linked trapped or trapper volatile names a Pokemon in play that links back; a Pokemon is
-- trapped at a move request exactly when a lock, a Fairy Lock, a binding move, the @trapped@ volatile or a foe's Shadow Tag, Arena Trap or Magnet Pull holds) and the
-- countdowns of 'trapStep' (Perish Song and Yawn) at every state and step. The covers keep the generator reaching the entries.
trapPlayouts :: Dex -> Property
trapPlayouts dex = property $ do
  (t1, t2) <- forAll (genTrapTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playTraps dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, TrapSeen seen) -> do
      let n name = M.findWithDefault 0 name seen
      cover 2 "a Pokemon was trapped at a move request with a trapping foe" (n "a Pokemon trapped at a move request with a trapping foe" > 0)
      cover 2 "a trapped volatile was linked to a trapper" (n "a linked trapped volatile" > 0)
      cover 1 "a No Retreat user held a trapped volatile with no link" (n "a trapped volatile with no link (No Retreat)" > 0)
      cover 1 "a perishsong volatile was in play at a decision point" (n "a perishsong volatile" > 0)
      cover 0.5 "a Pokemon with one perish turn left had fainted by the next decision point" (n "a Pokemon with one perish turn left had fainted by the next decision point" > 0)
      cover 1 "a yawn volatile was in play at a decision point" (n "a yawn volatile" > 0)
      cover 1 "a torment volatile was in play at a decision point" (n "a torment volatile" > 0)
      cover 1 "an uproar volatile was in play at a decision point" (n "an uproar volatile" > 0)
      cover 1 "a Pokemon was locked into Rollout at a decision point" (n "a rollout volatile" > 0)
      cover 1 "Mist was up at a decision point" (n "Mist up" > 0)
      cover 1 "Safeguard was up at a decision point" (n "Safeguard up" > 0)
      cover 1 "Magic Room was up at a decision point" (n "Magic Room up" > 0)
      cover 1 "Wonder Room was up at a decision point" (n "Wonder Room up" > 0)
      cover 1 "a weather was suppressed by Air Lock or Cloud Nine at a decision point" (n "a weather suppressed by Air Lock or Cloud Nine" > 0)
      cover 0.5 "a tarshot volatile was in play at a decision point" (n "a tarshot volatile" > 0)
      cover 0.5 "a syrupbomb volatile was in play at a decision point" (n "a syrupbomb volatile" > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

itemPlayouts :: Dex -> Property
itemPlayouts dex = property $ do
  (t1, t2) <- forAll (genItemTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      -- (the rates of a playout, measured: an Air Balloon 5%, a Metronome count of 2 4%, a Mirror Herb 2%, the other items 0.3 to 1% each and 12% all together;
      -- each threshold is a third of its rate or less, so that none sits near it)
      cover 4 "an item of the phase (Air Balloon, Focus Sash, Weakness Policy, Throat Spray, Mental Herb, Mirror Herb, Sticky Barb) was used up or changed hands in a step"
        (sum [seenBalloon seen, seenSash seen, seenPolicy seen, seenSpray seen, seenMental seen, seenMirror seen, seenBarb seen] > 0)
      cover 1.5 "an Air Balloon was gone after a step" (seenBalloon seen > 0)
      cover 1.5 "a Metronome holder's count of consecutive uses reached 2" (seenMetronome seen > 0)
      cover 0.5 "a Mirror Herb raised its holder's stages" (seenMirror seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10a. 'playouts' over 'genModifierTeams': the invariants of 'checkBattle' and 'checkStep' at every state and step, on small teams that hold the
-- modifier abilities of the phase and the moves that meet them. The covers keep the generator reaching the rarer holders (a Ruin ability with a foe in play,
-- a Quick Feet holder with a status, an Armor Tail or Dazzling holder with a foe in play).
modifierPlayouts :: Dex -> Property
modifierPlayouts dex = property $ do
  (t1, t2) <- forAll (genModifierTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 3 "a Beads, Sword or Tablets of Ruin holder was in play beside a Pokemon of the other side at the end of a step" (seenRuin seen > 0)
      cover 1 "a Quick Feet holder was in play with a status at the end of a step" (seenQuickFeet seen > 0)
      cover 2 "an Armor Tail or Dazzling holder was in play beside a Pokemon of the other side at the end of a step" (seenPriorityBlock seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | Revival Blessing, then a drag of the revived member in the same turn. P1 leads Giratina (Revival Blessing) with a level-5 Abomasnow behind it, both holding a Flame Orb; P2's lone Abomasnow
-- knows Dragon Tail (or, in the control, Growl). The script: Abomasnow comes in and is knocked out by Dragon Tail, Giratina replaces it, and next turn Giratina uses Revival Blessing (it moves
-- first: Dragon Tail's priority is -6) and revives the Abomasnow. Where Dragon Tail then hits, it drags the revived member in (`getRandomSwitchable` samples the unfainted benched members,
-- battle.ts 1584-1597 `possibleSwitches`) and the member's own Flame Orb burns it at the Residual (items.ts 2163-2165): Showdown's log of the sequence, 21 of 24 recorded seeds, is
-- `|-heal|p1: Abomasnow|12/25|[from] move: Revival Blessing`, `|drag|p1a: Abomasnow|...|12/25`, `|-status|p1a: Abomasnow|brn|[from] item: Flame Orb`, and the engine's logs matched it line by line.
-- The property states no result of its own: it drives the battle down this path, where the step's checks ('checkStep', the revive invariants among them) must hold, and covers the drag.
reviveDragged :: Dex -> Property
reviveDragged dex = property $ do
  drag <- forAll Gen.bool
  seed <- forAll (Gen.word64 Range.linearBounded)
  let set sp it mvs lvl = Object (KM.fromList
        [ (K.fromText "name", String sp), (K.fromText "species", String sp), (K.fromText "item", String it), (K.fromText "ability", String "No Ability")
        , (K.fromText "moves", Array (V.fromList (map String mvs))), (K.fromText "nature", String "Hardy"), (K.fromText "level", Number lvl), (K.fromText "gender", String "M") ])
      team sets = either (\e -> error ("reviveDragged: " ++ e)) id (parseTeam dex (Array (V.fromList sets)))
      t1 = team [set "Giratina" "Flame Orb" ["Dark Pulse", "Revival Blessing", "Quick Attack"] 100, set "Abomasnow" "Flame Orb" ["Quick Attack"] 5]
      t2 = team [set "Abomasnow" "Custap Berry" ["Growl", "Dynamic Punch", "Dragon Tail"] 100]
      foeMove = if drag then Move 3 else Move 1
      script = [(Just (Team [1, 2]), Just (Team [1])), (Just (Switch 2), Just (Move 3)), (Just (Switch 2), Nothing), (Just (Move 2), Just foeMove), (Just (Switch 2), Nothing)]
  case fst (runSample (mkSMGen seed) (playScript dex t1 t2 script)) of
    Left e -> footnote e >> failure
    Right Nothing -> label "the script was cut short (a choice not accepted, or the battle over): the steps it ran were checked" >> success
    Right (Just (b, msgs)) -> do
      let revived = monOf b (Actor P1 1)
          draggedIn = not (null [() | MDrag i _ _ _ <- msgs, idPlayer i == P1, idTeam i == 1])
      cover 30 "Dragon Tail dragged the revived member in" (drag && draggedIn)
      cover 30 "the control: Growl, the revived member left on the bench" (not drag && not (monActive revived))
      success

-- | slice 10a. As 'damageAbilities' (slice 8b): a random state, one hit with the move, and an ability on one Pokemon against the damage without it, over
-- the abilities whose handler is a plain modifier. Each only raises or only lowers the hits it names, and the others come out the same:
--
-- * on the attacker, Tough Claws (a contact move), Iron Fist (a punch), Mega Launcher (a pulse move), Punk Rock (a sound move), Reckless (a recoil or crash
--   move), Dragon's Maw, Rocky Payload and Steely Spirit (a move of their type), Flare Boost (a burned attacker, a Special move), Toxic Boost (a poisoned
--   one, a Physical move), Hustle (a Physical move), Stakeout (a target that has not ended a turn in play), Rivalry (raises against the same gender,
--   lowers against the other, and does nothing with a genderless one), and Adaptability and Analytic (never lower);
-- * on the target, Fluffy (a Fire move that does not make contact raises; a contact move that is not Fire lowers; the rest are as they were), Ice Scales
--   (a Special move), Punk Rock (a sound move), Thick Fat (an Ice or Fire move), Fur Coat (a Physical move), Marvel Scale (a Physical move with a
--   status), Shadow Shield (a hit on a holder at full HP);
-- * the Ruin abilities on the other Pokemon: Sword of Ruin raises a Physical hit, Beads of Ruin a Special one, and Tablets of Ruin on the target lowers a Physical one.
--
-- (a move that reads another stat than its own category's, Body Press, Foul Play and Psyshock, is left out of the stat-based ones.)
modifierAbilities :: Dex -> Property
modifierAbilities dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  moveIx <- forAll (Gen.element damaging)
  draws <- forAll (Gen.list (Range.singleton 8) (Gen.int (Range.linear 0 1000)))
  status <- forAll (Gen.element [StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz])
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      mv = dxMoves dex V.! moveIx
      ix name = fromMaybe (-1) (M.lookup name (dxAbilityIx dex))
      clean m = m {monAbility = ix "noability", monAbilityState = noEffectState, monItem = noItem, monItemState = noEffectState, monStatus = StatusNone, monStatusState = noEffectState, monVolatiles = SV.empty, monBoosts = noBoosts}
      base = modifyMon target clean (modifyMon user clean b0)
      dmg st = (\(d, _, _) -> d) (fst (runTape draws (evalEng dex (getDamage (bFormat st) dex user target mv) st {bActiveMove = Just (MoveInUse user False (-1) False False noType)})))
      with a name = modifyMon a (\m -> m {monAbility = ix name})
      full = modifyMon target (\m -> m {monHp = monMaxHp m})
      below = modifyMon target (\m -> m {monHp = max 1 (monMaxHp m - 1)})
      statusOn a st = modifyMon a (\m -> m {monStatus = st})
      isT t = typeIsNamed dex (mvType mv) t
      physical = mvPhysical mv
      rule = mvRule mv
      -- the stat of the move's own category is the one read (no Body Press, Foul Play or Psyshock)
      plainStats = mrOverrideOffensiveStat rule == Nothing && mrOverrideDefensiveStat rule == Nothing && not (mrOverrideOffensivePokemon rule)
      atLeast st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> assert (d1 >= d0)
      atMost st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> assert (d1 <= d0)
      same st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> d1 === d0
      only cond dir st a name = if cond then dir st a name else same st a name
      gu = monGender (monOf base user)
      gt = monGender (monOf base target)
      gendered = gu /= GenderNone && gt /= GenderNone
  case request b0 of
    Finished _ -> success
    Awaiting {} | user == target || not (all (\a -> monActive (monOf b0 a) && monHp (monOf b0 a) > 0) [user, target]) -> success
    Awaiting {} -> do
      -- on the attacker
      only (mrContact rule) atLeast base user "toughclaws"
      only (mrPunch rule) atLeast base user "ironfist"
      only (moveHasFlag FlPulse rule) atLeast base user "megalauncher"
      only (mrSound rule) atLeast base user "punkrock"
      only ((mrRecoil rule /= Nothing || mrCrashDamage rule) && mvId mv /= "struggle") atLeast base user "reckless"
      only (isT "Dragon") atLeast base user "dragonsmaw"
      only (isT "Rock") atLeast base user "rockypayload"
      only (isT "Steel") atLeast base user "steelyspirit"
      only (not physical) atLeast (statusOn user StatusBrn base) user "flareboost"
      only (physical && status `elem` [StatusPsn, StatusTox]) atLeast (statusOn user status base) user "toxicboost"
      if plainStats then only physical atLeast base user "hustle" else success
      only (monActiveTurns (monOf base target) == 0) atLeast base user "stakeout"
      atLeast base user "adaptability"
      atLeast base user "analytic"
      if not gendered then same base user "rivalry"
        else if gu == gt then atLeast base user "rivalry" else atMost base user "rivalry"
      -- on the target
      let fire = isT "Fire"
          contact = mrContact rule
      if fire && not contact then atLeast base target "fluffy" else if contact && not fire then atMost base target "fluffy" else same base target "fluffy"
      only (not physical) atMost base target "icescales"
      only (mrSound rule) atMost base target "punkrock"
      only (isT "Ice" || isT "Fire") atMost base target "thickfat"
      if plainStats then only physical atMost base target "furcoat" else success
      if plainStats then only physical atMost (statusOn target status base) target "marvelscale" else success
      only True atMost (full base) target "shadowshield"
      if monMaxHp (monOf base target) > 1 then same (below base) target "shadowshield" else success
      -- the Ruin abilities: the holder is the other Pokemon, and a holder that is the target of its own stat is not lowered
      if plainStats then do
          only (not physical) atLeast base user "beadsofruin"
          only physical atLeast base user "swordofruin"
          only physical atMost base target "tabletsofruin"
        else success
      cover 20 "a modifier ability changed the damage of a hit" (or [dmg (with user n base) /= dmg base | n <- ["toughclaws", "ironfist", "adaptability", "hustle", "stakeout", "rivalry", "analytic"]]
        || or [dmg (with target n base) /= dmg base | n <- ["fluffy", "icescales", "furcoat", "thickfat", "shadowshield"]])
  where
    damaging =
      [ i
      | (i, m) <- zip [0 ..] (V.toList (dxMoves dex))
      , mvSupported m, mrDamaging (mvRule m), mrDamage (mvRule m) == Nothing, mvPower m > 0
      , moveSpec m POwn EvDamageCallback == Nothing
      ]

-- | slice 10a. Quick Feet (data/abilities.ts 3749, conditions.ts 31-37): a Pokemon with a status that has the ability is faster than the same one with no
-- ability (the paralysis halves the other, and Quick Feet's 1.5 is chained before it), and a Pokemon with no status is as fast with the ability as without.
quickFeetSpeed :: Dex -> Property
quickFeetSpeed dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  draws <- forAll (Gen.list (Range.singleton 8) (Gen.int (Range.linear 0 1000)))
  status <- forAll (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz])
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let a = activeActor who b0
      ix name = fromMaybe (-1) (M.lookup name (dxAbilityIx dex))
      -- (no Trick Room: it turns the speed round, battle.ts getActionSpeed)
      prep ab st0 = let st1 = modifyMon a (\m -> m {monAbility = ix ab, monAbilityState = noEffectState, monItem = noItem, monStatus = status, monVolatiles = SV.empty}) st0
                     in st1 {bField = (bField st1) {fPseudo = SV.empty}}
      speed st = fst (runTape draws (evalEng dex (getActionSpeed dex a) st))
      (plain, quick) = (speed (prep "noability" b0), speed (prep "quickfeet" b0))
  footnote (show status ++ ": " ++ show plain ++ " -> " ++ show quick)
  case request b0 of
    Awaiting {} | sHasActive (sideOf who b0) && monHp (monOf b0 a) > 0 -> if status == StatusNone then quick === plain else assert (quick >= plain)
    _ -> success
  cover 20 "a Pokemon with a status was faster with Quick Feet" (status /= StatusNone && quick > plain)

-- | slice 10a. Heavy Metal doubles and Light Metal halves @weighthg@ (data/abilities.ts 1859, 2335; pokemon.ts 706-709): against a heavier target a weight-based
-- base power never falls for Low Kick and Grass Knot, nor rises for Heavy Slam, whichever of the three a target has, and the target with Heavy Metal is at
-- least as heavy as the one with no ability, which is at least as heavy as the one with Light Metal.
metalWeights :: Dex -> Property
metalWeights dex = property $ do
  let species = [spId sp | sp <- V.toList (dxSpecies dex), spSupported sp]
  user <- forAll (Gen.element species)
  tgt <- forAll (Gen.element species)
  -- (one step past team preview: a Pokemon not in play has its ability ignored, 'Engine.Damage.ignoringAbility')
  case oneVsOne dex user tgt of
    Nothing -> footnote "a supported species was not accepted as a team" >> failure
    Just b0 -> do
      b <- evalEither (fst (runSample (mkSMGen 1) (advanceWhile dex 1 (const True) b0)))
      let ix name = fromMaybe (-1) (M.lookup name (dxAbilityIx dex))
          withAb name = modifyMon (Actor P2 0) (\m -> m {monAbility = ix name}) b
          power name st = callbackPower dex name st
          (heavy, plain, light) = (withAb "heavymetal", withAb "noability", withAb "lightmetal")
      mapM_ (\mvName -> do
        footnote (T.unpack mvName)
        assert (power mvName heavy >= power mvName plain)
        assert (power mvName plain >= power mvName light)) ["lowkick", "grassknot"]
      assert (power "heavyslam" heavy <= power "heavyslam" plain)
      assert (power "heavyslam" plain <= power "heavyslam" light)
      cover 5 "Heavy Metal raised a weight-based base power" (power "lowkick" heavy > power "lowkick" plain)
      cover 5 "Light Metal lowered a weight-based base power" (power "lowkick" light < power "lowkick" plain)

-- | slice 10e. 'playouts' over 'genEditTeams': the invariants of 'checkBattle' (a Room Service holder with Trick Room up, or a White Herb holder with a negative stage, is
-- never at a decision point; the gem and binding volatiles' state) and 'checkStep' (no item is created: the one-use items only go) at every state and step. The covers keep
-- the generator reaching what the items do: a Normal Gem boost, a stat item that a hit or a drop used, a White Herb that reset stages, a Shell Bell heal.
editPlayouts :: Dex -> Property
editPlayouts dex = property $ do
  (t1, t2) <- forAll (genEditTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 0.7 "a Normal Gem was used up in a step" (seenGem seen > 0)
      cover 2 "an Absorb Bulb, Cell Battery, Luminous Moss, Snowball, Adrenaline Orb, Blunder Policy or Room Service was used up in a step" (seenReactive seen > 0)
      cover 0.6 "a White Herb reset the stages of its holder" (seenWhite seen > 0)
      cover 2 "a Shell Bell holder gained HP in a step" (seenBell seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10j. The moves of the phase that a team is weighted toward ('genOneOffTeamsWith'), for the playouts and the isolated-step properties below.
tenJKit :: [T.Text]
tenJKit =
  [ "afteryou", "aromaticmist", "assurance", "bind", "celebrate", "chloroblast", "coaching", "collisioncourse", "comeuppance", "confuseray", "covet", "crushgrip", "darkvoid"
  , "diamondstorm", "direclaw", "doomdesire", "dragoncheer", "dragonenergy", "dreameater", "eeriespell", "electrodrift", "fakeout", "falseswipe", "fellstinger", "filletaway"
  , "finalgambit", "firepledge", "flail", "flatter", "floralhealing", "grasspledge", "gyroball", "happyhour", "hardpress", "healpulse", "heatcrash", "helpinghand", "hypnosis"
  , "infernalparade", "judgment", "lashout" ]

-- | slice 10j. 'playouts' over 'genOneOffTeamsWith' 'tenJKit': the invariants of 'checkBattle' and 'checkStep' at every state and step of battles that use the moves of
-- the phase. The cover keeps the generator putting them on the teams.
tenJPlayouts :: Dex -> Property
tenJPlayouts dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith tenJKit dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, _) -> do
      cover 30 "a team holds a move of the phase" (any (\t -> any (\m -> any (\ms -> mvId (dxMoves dex V.! msMove ms) `elem` tenJKit) (SV.toList (monMoves m))) (SV.toList (sMons t))) [sideOf P1 b, sideOf P2 b])
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10j. A use of a move of the kit in isolation: a decision point where @p@ is offered one of the moves, the foe is offered a switch (so that nothing else hits the user),
-- and nothing else changes the user's HP or stages in the step (no status, no residual item or volatile, no weather or terrain, no Speed Boost, no Intimidate or Neutralizing Gas
-- on the foe's bench, no slot condition). 'Nothing' unless the state is one.
isolatedUse :: Dex -> [T.Text] -> Battle -> Maybe (Player, Choice, Choice, T.Text)
isolatedUse dex kit b = case request b of
  Awaiting MoveRequest True True
    | (p, c, sw, mid) : _ <- [(q, c', sw', mid') | q <- [P1, P2], let foe = other q, c'@(Move j) <- legalChoices b q, let m = monOf b (activeActor q b)
                                                 , Just ms <- [monMoves m SV.!? (j - 1)], not (msDisabled ms), msPP ms > 0, let mid' = mvId (dxMoves dex V.! msMove ms), mid' `elem` kit
                                                 , not (hardLocked m), monStatus m == StatusNone
                                                 , not (itemId dex (monItem m) `elem` ["leftovers", "blacksludge", "flameorb", "toxicorb", "stickybarb", "sitrusberry", "salacberry", "lansatberry"])
                                                 -- (confusion and infatuation may stop the move at its BeforeMove: 33% self-hit, 50% immobilised: conditions.ts 163-196, moves.ts 706-750)
                                                 , not (any (\(Volatile i _) -> i `elem` map fromEnum [CLeechSeed, CSaltCure, CCurse, CPartiallyTrapped, CConfusion, CAttract, CAquaRing, CIngrain {- slice 10z: their Residual heals a sixteenth of the max HP, data/moves.ts 478-482, 9626-9630 -}, CYawn {- slice 10z: its second Residual puts the holder to sleep, moves.ts yawn onEnd -}]) (SV.toList (monVolatiles m)))
                                                 , SV.null (sSlotConds (sideOf q b)), abilityId dex (monAbility m) /= "speedboost"
                                                 , not (any (\x -> abilityId dex (monAbility x) `elem` ["intimidate", "neutralizinggas"]) (SV.toList (sMons (sideOf foe b))))
                                                 -- (a berry that Unnerve or As One holds back is eaten at the Update after the holder switches out, which the foe's switch here can be:
                                                 -- abilities.ts unnerve onFoeTryEatItem, asoneglastrier 249-272; items.ts figyberry onUpdate)
                                                 , not ("berry" `T.isSuffixOf` itemId dex (monItem m) && any (\x -> abilityId dex (monAbility x) `elem` ["unnerve", "asoneglastrier", "asonespectrier"]) (SV.toList (sMons (sideOf foe b))))
                                                 , fWeather (bField b) == noCond, fTerrain (bField b) == noCond
                                                 , sw'@(Switch _) <- take 1 [x | x@(Switch _) <- legalChoices b foe]]
    -> Just (p, c, sw, mid)
  _ -> Nothing

-- | slice 10j. A Pokemon that Bad Dreams holders on the other side sit across from: its Residual takes an eighth of the victim's base maximum HP from every foe that is asleep or has
-- Comatose (abilities.ts 320-330 `onResidual`: `target.status === 'slp' || target.hasAbility('comatose')`, `damage(target.baseMaxhp / 8, target, pokemon)`). The isolated-use
-- properties that read the HP of a Pokemon that stays in play across the step leave this out: the foe's replacement or the user itself can be the sleeper (a Comatose user can move).
badDreamsOver :: Dex -> Battle -> Player -> Bool
badDreamsOver dex b q = any (\x -> abilityId dex (monAbility x) == "baddreams") (SV.toList (sMons (sideOf (other q) b)))
  && any (\x -> monStatus x == StatusSlp || abilityId dex (monAbility x) == "comatose") (SV.toList (sMons (sideOf q b)))

-- | slice 10j. Fillet Away (data/moves.ts 5280): it fails at half HP or less (`hp <= maxhp / 2`) or with a maximum of 1 (onTry), and when no stat can move (`!this.boost()`: onTryHit
-- returns null); else it raises Attack, Special Attack and Speed by 2 (Contrary: lowers them by 2) and costs `directDamage(maxhp / 2)` (floored, at least 1).
filletAwayCost :: Dex -> Property
filletAwayCost dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith ["filletaway", "filletaway", "recover", "tackle", "substitute"] dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 12))
  b <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True))))
  case isolatedUse dex ["filletaway"] b of
    Just (p, c, sw, _) -> do
      let a = activeActor p b
          m = monOf b a
          cs = if p == P1 then (Just c, Just sw) else (Just sw, Just c)
      b' <- evalEither (either (Left . show) Right (fst (runSample (mkSMGen seed) (step dex b cs))))
      let m' = monOf b' (activeActor p b')
          contrary = hasAbilityByName dex b a "contrary"
          -- (slice 10a, stacking: Simple doubles every change, abilities.ts 4285-4297, as in 'selfCostMoves')
          simple = hasAbilityByName dex b a "simple"
          move s v = let v' = if simple then 2 * v else v in if contrary then max (-6) (s - v') else min 6 (s + v')
          before = [boostOf st (monBoosts m) | st <- [BAtk, BSpa, BSpe]]
          after = [boostOf st (monBoosts m') | st <- [BAtk, BSpa, BSpe]]
          -- (slice 10z: a White Herb that works restores every lowered stage to 0 at the Update after the move, items.ts whiteherb onUpdate: Contrary's lowering is undone at once)
          herb = monItem m /= noItem && itemId dex (monItem m) == "whiteherb" && not (ignoringItem dex b m)
          raised = map (\s -> if herb then max 0 s else s) (map (`move` 2) before)
          works = 2 * monHp m > monMaxHp m && monMaxHp m /= 1 && map (`move` 2) before /= before
          quiet x = fWeather (bField x) == noCond && fTerrain (bField x) == noCond
      cover 5 "Fillet Away was tried in isolation" True
      -- (slice 10c, stacking: an Update berry whose trigger holds once the half is paid eats in the same step and heals or boosts, items.ts onUpdate: 'berryMayEat', as 'selfCostMoves')
      if quiet b' && activeActor p b' == a && monActive m' && monHp m' > 0 && monStatus m' == StatusNone && abilityId dex (monAbility m') == abilityId dex (monAbility m) && not (berryMayEat dex m (max 1 (monMaxHp m `quot` 2)))
        -- (slice 10i, stacking: a Truant holder with the volatile loses the move at BeforeMove, abilities.ts 5191-5196; slice 10d: a Moody holder's Residual moves two stages, 2702-2727)
        && not (hasVolatileOf CTruant m) && abilityId dex (monAbility m) /= "moody"
        -- (slice 10z: and an Imposter foe copies an Intimidate user's ability at its switch-in, whose Start lowers the user's Attack: abilities.ts imposter onSwitchIn, pokemon.ts 1373)
        && not (any (\x -> abilityId dex (monAbility x) == "imposter") (SV.toList (sMons (sideOf (other p) b))) && abilityId dex (monAbility m) `elem` ["intimidate", "supersweetsyrup"])
        -- (slice 10i, stacking: and a foe that brings Intimidate or Supersweet Syrup in lowers a stage of the user at its switch-in, which Defiant or Competitive answers: abilities.ts 4713-4730; a Mirror Armor holder reflects the Sticky Web's Speed drop back, as in 'selfCostMoves')
        && not (any (\x -> abilityId dex (monAbility x) `elem` (["intimidate", "supersweetsyrup", "mirrorarmor"] ++ [ab | itemId dex (monItem m) == "mirrorherb" || abilityId dex (monAbility m) == "opportunist" {- slice 10z: abilities.ts 3042-3053, the same copy -}, ab <- ["download", "dauntlessshield", "intrepidsword", "moody", "speedboost" {- slice 10z: a foe's Residual raise, abilities.ts moody, speedboost -}]])) (SV.toList (sMons (sideOf (other p) b)))) {- slice 10z: a Mirror Herb holder copies a foe's switch-in raise, items.ts mirrorherb onFoeAfterBoost -}
        -- (slice 10z: and a bench Pokemon that holds Eject Pack, switching in over the user's Sticky Web, takes a Speed drop that sets its `eject`, and its own onAnySwitchIn
        -- (priority -4) uses the item at once, which sets its switchFlag: the turn stops at that side's switch request before the user's move runs: items.ts 1723-1738, moves.ts 17959)
        && not (any (\x -> itemId dex (monItem x) == "ejectpack") (SV.toList (sMons (sideOf (other p) b))))
        -- (slice 10z: and a foe's Bad Dreams over a Comatose user: its Residual takes an eighth of the user's maximum HP, abilities.ts 320-330)
        && not (badDreamsOver dex b p)
        then
          if works
            then (monHp m' === monHp m - max 1 (monMaxHp m `quot` 2)) >> (after === raised)
            else (monHp m' === monHp m) >> (after === before)
        else success
    Nothing -> success

-- | slice 10j. `adjacentAlly` moves have no target in singles (Aromatic Mist, Coaching, Dragon Cheer and Helping Hand: `getRandomTarget` returns null, battle-actions.ts 529-532): the
-- move spends its PP (once: Pressure is asked of a target, and there is none) and fails, and nothing of the user's changes (its stages, HP, status, volatiles).
noTargetMoves :: Dex -> Property
noTargetMoves dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith ["aromaticmist", "coaching", "dragoncheer", "helpinghand", "aromaticmist", "coaching", "dragoncheer", "helpinghand", "tackle"] dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 12))
  b <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True))))
  case isolatedUse dex ["aromaticmist", "coaching", "dragoncheer", "helpinghand"] b of
    Just (p, c@(Move j), sw, _) -> do
      let m = monOf b (activeActor p b)
          cs = if p == P1 then (Just c, Just sw) else (Just sw, Just c)
      b' <- evalEither (either (Left . show) Right (fst (runSample (mkSMGen seed) (step dex b cs))))
      let m' = monOf b' (activeActor p b')
          ppOf x = [msPP ms | Just ms <- [monMoves x SV.!? (j - 1)]]
          quiet x = fWeather (bField x) == noCond && fTerrain (bField x) == noCond
      cover 5 "a move with no target was tried in isolation" True
      -- (the Pokemon that moved is still the one in play: a Pokemon that is not asked for a move cannot have used it)
      -- (slice 10i, stacking: a Truant holder with the volatile loses the move at BeforeMove before it spends the PP, abilities.ts 5191-5196)
      if quiet b' && activeActor p b' == activeActor p b && monActive m' && monSpecies m' == monSpecies m && length (ppOf m') == 1 && not (hasVolatileOf CTruant m)
        -- (slice 10z: and a foe's Bad Dreams over a Comatose user, which takes an eighth of its maximum HP at the Residual: abilities.ts 320-330)
        && not (badDreamsOver dex b p)
        then do
          ppOf m' === map (subtract 1) (ppOf m)
          monHp m' === monHp m
          -- (slice 10d, stacking: a Moody holder's Residual raises one stat by 2 and lowers another by 1, abilities.ts 2702-2727)
          -- (slice 10i, stacking: and a foe that brings Intimidate or Supersweet Syrup in lowers the user's Attack or evasion at its switch-in, abilities.ts Intimidate, 4713-4730)
          -- (slice 10z: and a Mirror Herb holder copies the stage that a foe's Download raises as it switches in, abilities.ts download onStart, items.ts mirrorherb onFoeAfterBoost)
          let foeLowers = any (\x -> abilityId dex (monAbility x) `elem` (["intimidate", "supersweetsyrup", "mirrorarmor"] ++ [ab | itemId dex (monItem m) == "mirrorherb" || abilityId dex (monAbility m) == "opportunist" {- slice 10z: abilities.ts 3042-3053, the same copy -}, ab <- ["download", "dauntlessshield", "intrepidsword", "moody", "speedboost" {- slice 10z: a foe's Residual raise, abilities.ts moody, speedboost -}]])) (SV.toList (sMons (sideOf (other p) b)))
          footnote ("the user's ability and item, then the foe's members' abilities, items and moves: " ++ show (abilityId dex (monAbility m), itemId dex (monItem m))
            ++ show [(abilityId dex (monAbility x), itemId dex (monItem x), [mvId (moveData dex (msMove ms)) | ms <- SV.toList (monMoves x)]) | x <- SV.toList (sMons (sideOf (other p) b))])
          -- (slice 10z: and an Imposter foe that switches in transforms into the user and takes its ability, whose Start then runs for the copy: an Intimidate user's copy lowers the
          -- user's Attack (abilities.ts imposter onSwitchIn, pokemon.ts 1373 `setAbility(pokemon.ability, this, null, true, true)`; the 10x set has it as `copiedAbilityStarted`))
          let copiedStart = any (\x -> abilityId dex (monAbility x) == "imposter") (SV.toList (sMons (sideOf (other p) b))) && abilityId dex (monAbility m) `elem` ["intimidate", "supersweetsyrup"]
          if abilityId dex (monAbility m) == "moody" || foeLowers || copiedStart then success else monBoosts m' === monBoosts m
          monStatus m' === monStatus m
          -- (a Choice item's @onModifyMove@ adds the choicelock volatile while the move's ModifyMove event runs, before the no-target failure: battle-actions.ts 495, 529-532; items.ts 971-1040)
          -- (a volatile with a duration, Taunt's or Encore's, counts it down in the step's residual and may end in it: battle.ts @endTurn@ / @residualEvent@, so only the ones with none are held)
          -- (slice 10g, stacking: and the linked trapped and trapper volatiles, which go with the foe's switch-out, pokemon.ts 1548-1552 `removeLinkedVolatiles`)
          -- (slice 10i, stacking: and Truant's volatile, which its holder's BeforeMove adds when the move is attempted, abilities.ts 5191-5196: `pokemon.addVolatile('truant')`, before the no-target failure)
          let volatileIds x = [i | Volatile i st <- SV.toList (monVolatiles x), i /= fromEnum CChoiceLock, i /= fromEnum CTruant, i `notElem` map fromEnum [CTrapped, CTrapper], esDuration st == 0]
          -- (slice 10z: and a Glaive Rush user's volatile, which its BeforeMove removes: data/moves.ts 6676-6679 `onBeforeMove` (priority 100) `removeVolatile('glaiverush')`, before the no-target failure)
          -- (slice 10z: and a Destiny Bond user's, which its BeforeMove removes for any move but Destiny Bond itself: moves.ts 3514-3519, and MoveAborted 3520-3522)
          volatileIds m' === filter (`notElem` map fromEnum [CGlaiveRush, CDestinyBond]) (volatileIds m)
        else success
    _ -> success

-- | slice 10j. False Swipe (data/moves.ts 5145: `onDamage` returns `target.hp - 1` for a damage of the target's HP or more): the Pokemon it hits is left with 1 HP or more by it.
-- The foe is the one that switches in, so that nothing else but the replacement's entry (hazards, weather, status) can hurt it: with none of them in the step, the
-- replacement has HP at the end of it unless it was at 0 (Showdown never switches in a fainted Pokemon).
falseSwipeLeaves :: Dex -> Property
falseSwipeLeaves dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith ["falseswipe", "falseswipe", "tackle", "closecombat", "earthquake"] dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 12))
  b <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True))))
  case isolatedUse dex ["falseswipe"] b of
    Just (p, c, sw, _) | SV.null (sConds (sideOf (other p) b)), SV.null (sConds (sideOf p b)) -> do
      let foe = other p
          cs = if p == P1 then (Just c, Just sw) else (Just sw, Just c)
      b' <- evalEither (either (Left . show) Right (fst (runSample (mkSMGen seed) (step dex b cs))))
      let n' = monOf b' (activeActor foe b')
      cover 5 "False Swipe was tried in isolation" True
      -- (a replacement that holds a Focus Sash, a Substitute or an ability that blocks the move is simply not hit: the check is only that it is alive)
      if fTerrain (bField b') == noCond && fWeather (bField b') == noCond && monStatus n' == StatusNone && monActive n'
        -- (slice 10z: and the user's Bad Dreams over a Comatose replacement, which takes an eighth of its base maximum HP at the Residual and can faint from the 1 HP that False Swipe left: abilities.ts 320-330)
        && not (badDreamsOver dex b foe)
        then assert (monHp n' >= 1)
        else success
    _ -> success

-- | slice 10x. 'playouts' over 'genCallerTeams': the invariants of 'checkBattle' (the revive flag and slot condition, the transformed state, the masks, the move
-- slots that Imprison covers) and 'checkStep' (the member a revive named is alive with half its HP, the PP of an instructed move, the slots a transform replaced) at every
-- state and step. The covers keep the generator reaching what the entries do (rates measured on this generator, each threshold a third of its rate or less).
callerPlayouts :: Dex -> Property
callerPlayouts dex = property $ do
  (t1, t2) <- forAll (genCallerTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 6 "a fainted member was revived" (seenRevived seen > 0)
      cover 1 "a Blessing user with no other live member revived someone" (seenReviveLast seen > 0)
      cover 15 "a Pokemon transformed in a step" (seenTransformed seen > 0)
      cover 5 "a Pokemon transformed as it came in (Imposter)" (seenImposterIn seen > 0)
      cover 10 "a transformed Pokemon left the field or fainted, and had its own state back" (seenReverted seen > 0)
      cover 10 "a Pokemon in play wore an Illusion mask after a step" (seenMasked seen > 0)
      cover 4 "an Illusion mask broke while its holder stayed in play" (seenUnmasked seen > 0)
      cover 6 "a move request had a move that the foe's Imprison covers" (seenImprisoned seen > 0)
      cover 4 "a Copycat user ended a step with a move last used that is in none of its slots" (seenCopied seen > 0)
      cover 3 "a move slot lost PP twice in a step against an Instruct user" (seenInstructed seen > 0)
      cover 6 "a Fusion Bolt or Fusion Flare was the move last used by a Pokemon after a step" (seenFusion seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10x. @pokemon.transformInto(target)@ (pokemon.ts 1291-1405) between the two Pokemon in play of a random battle. It fails exactly when the target has fainted, either
-- has an Illusion, the target has a Substitute or has transformed, the user has transformed, either is Terastallized and the target an Ogerpon or Terapagos, or the user is
-- Stellar (1293-1303), and then changes nothing. Otherwise the user has the target's species, types, added type, stored stats, boosts (unless the copied ability starts and
-- changes them), ability and move slots (each at `min(5, pp)` PP, unused and enabled), keeps its HP and its own base stats, base species and base slots (kept in
-- @baseMoveSlots@), cannot Terastallize when the target is Ogerpon or Terapagos and its side still could, and the switch-out's @clearVolatile@ (species, stats and slots) gives
-- everything of its own back.
transformCopies :: Dex -> Property
transformCopies dex = property $ do
  (t1, t2) <- forAll (genCallerTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      m0 = monOf b0 user
      t0 = monOf b0 target
  case request b0 of
    Finished _ -> success
    Awaiting {} | not (monActive m0 && monActive t0) -> success
    Awaiting {} -> do
      let (r, b1) = fst (runSample (mkSMGen seed) (runEng dex (transformInto dex user target Nothing) b0))
          tsp = speciesData dex (monSpecies t0)
          hasVol c m = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))
          bigTera = spBaseSpecies tsp `elem` ["Ogerpon", "Terapagos"]
          mustFail = monFainted t0 || monIllusion m0 /= -1 || monIllusion t0 /= -1 || hasVol CSubstitute t0 || monTransformed t0 || monTransformed m0
            || (bigTera && (monTerastallized m0 || monTerastallized t0)) || isStellar dex m0
          m1 = monOf b1 user
          starts = maybe False (\cn -> isJust (condSpec cn POwn EvStart) || isJust (condSpec cn POwn EvSwitchIn)) (dxAbilities dex V.!? monAbility t0)
          spread = setSpreadOf b0 user
          m2 = clearVolatileTurnState (revertForme (bFormat b0) dex spread m1)
      cover 12 "the transform worked" (not mustFail)
      cover 4 "the transform was refused" mustFail
      cover 0.5 "the target had stages to copy" (not mustFail && monBoosts t0 /= noBoosts)
      r === not mustFail
      if mustFail then b1 === b0 else do
        monSpecies m1 === monSpecies t0
        (monType1 m1, monType2 m1, monAddedType m1) === (monType1 t0, monType2 t0, monAddedType t0)
        monStats m1 === monStats t0
        (monHp m1, monMaxHp m1) === (monHp m0, monMaxHp m0)
        (monBaseSpecies m1, monBaseStoredStats m1) === (monBaseSpecies m0, monBaseStoredStats m0)
        monAbility m1 === monAbility t0
        if starts then success else monBoosts m1 === monBoosts t0
        monTransformed m1 === True
        -- (slice 10h, stacking: the base slots are `baseMoveSlots`, in which a slot Mimic replaced is the original one: 'baseMoveSlotsOf')
        monBaseMoves m1 === baseMoveSlotsOf m0
        [msMove ms | ms <- SV.toList (monMoves m1)] === [msMove ms | ms <- SV.toList (monMoves t0)]
        assert (and [msPP ms == msMaxPP ms && msMaxPP ms == min 5 (mvPP (dxMoves dex V.! msMove ms)) && not (msDisabled ms) && not (msUsed ms) | ms <- SV.toList (monMoves m1)])
        monNoTera m1 === (bigTera && not (sTeraUsed (sideOf who b0)))
        -- the switch-out's `clearVolatile` gives back what was the user's own
        -- (slice 10z: `this.moveSlots = this.baseMoveSlots.slice()` (pokemon.ts 1541): a slot that Mimic replaced comes back as the original one, as for the base slots above)
        monMoves m2 === baseMoveSlotsOf m0
        -- (slice 10z: `clearVolatile` calls `setSpecies(baseSpecies)` (pokemon.ts 1581), which computes the stats of the base species from the set (1424, `spreadModify`). The user's
        -- `baseStoredStats` are the stats of the last species that `setSpecies` ran for without `isTransform` (1428), which a formeChange of its own (a Minior's Shields Down:
        -- abilities.ts shieldsdown, a non-permanent one) made another one than its base species'. So a user that wears a forme gets the base species' stats from the set, and the others their `baseStoredStats`)
        -- (slice 10z, LATENT, unreachable in singles: a user that wore a forme and transformed into a Pokemon of its own base species is 'monSpecies m == monBaseSpecies m' at the switch-out, so
        -- 'revertForme' keeps its `baseStoredStats` (the forme's), where `setSpecies(baseSpecies)` recomputes the base species' (pokemon.ts 1581, 1424-1428). No legal Pokemon has both a non-permanent
        -- forme change (Shields Down, Stance Change, Schooling, Zen Mode, Disguise, Hero) and Transform or Imposter: the species is compared and the stats are not)
        if monSpecies t0 == monBaseSpecies m0 && monSpecies m0 /= monBaseSpecies m0
          then monSpecies m2 === monBaseSpecies m0
          else (monSpecies m2, monStats m2) === (monBaseSpecies m0, if monSpecies m0 == monBaseSpecies m0 then monBaseStoredStats m0 else snd (spreadStats (bFormat b0) dex spread (speciesData dex (monBaseSpecies m0))))
        (monTransformed m2, monNoTera m2, SV.null (monBaseMoves m2)) === (False, False, True)

-- | slice 10x. Fusion Bolt and Fusion Flare (data/moves.ts 6368-6373, 6387-6392) double their power when the battle's last successful move this turn was the other of the pair:
-- from one state and one seed, with the user's only move the one under test, the target loses at least as much HP after the partner's, exactly as much after its own or
-- none, and strictly more when the plain hit did 10 HP or more and the target's HP leaves room to double it.
fusionDoubles :: Dex -> Property
fusionDoubles dex = property $ do
  (t1, t2) <- forAll (genCallerTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  name <- forAll (Gen.element ["fusionbolt", "fusionflare" :: T.Text])
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      ixOf n = fromMaybe (-1) (M.lookup n (dxMoveIx dex))
      ix = ixOf name
      partner = ixOf (if name == "fusionbolt" then "fusionflare" else "fusionbolt")
      stripped m = m {monStatus = StatusNone, monVolatiles = SV.empty, monAbility = fromMaybe 0 (M.lookup "noability" (dxAbilityIx dex)), monItem = noItem, monBoosts = noBoosts}
      bA = (modifyMon user (\m -> (stripped m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) (modifyMon target stripped b0)) {bQueue = SV.empty}
      hp0 = monHp (monOf bA target)
      loss l = hp0 - monHp (monOf (fst (runSample (mkSMGen seed) (execEng dex (runMove (bFormat bA) dex user 0) bA {bLastSuccessfulMoveThisTurn = l}))) target)
  case request b0 of
    Finished _ -> success
    Awaiting {} | not (monActive (monOf b0 user) && monActive (monOf b0 target) && monHp (monOf b0 user) > 0 && hp0 > 0) -> success
    Awaiting {} -> do
      let plain = loss (-1)
          after = loss partner
      cover 20 "the plain hit did damage" (plain > 0)
      cover 15 "the partner's hit did more" (after > plain)
      loss ix === plain
      assert (after >= plain)
      -- (a plain hit of a few HP is the damage formula's floor, which a doubled power does not move: 2 + floor(x / 50) with x under 25 is 2 either way)
      -- (slice 10z: and the base damage must not be at its floor: `floor(floor(floor(2 * level / 5 + 2) * power * attack / defense) / 50) + 2` is 2 whatever the power while the quotient is under
      -- 50 (battle-actions.ts 1776, `modifyDamage` 1789), which a level 1 user against a level 100 target has, its damage then coming from the multipliers (4x effectiveness, STAB: a plain hit of
      -- 12 with the doubled one equal). From level 50 up the attack and defense stats leave the quotient far above it: attack at least 40, defense at most about 600, so x >= 22 * 100 * 40 / 600)
      if plain >= 10 && hp0 > 2 * plain + 2 && monLevel (monOf bA user) >= 50 then assert (after > plain) else success

-- | slice 9i. A Mirror Herb's item state is a packed table of stat totals in the order the stats were added ('mirrorPack', 'mirrorBoostsOf'):
-- reading back what was packed gives the table, for any distinct stats with totals that a battle can reach (1 to 63), and an empty table is the
-- absent key (-1, -1).
mirrorTable :: Property
mirrorTable = property $ do
  stats <- forAll (Gen.shuffle [BAtk, BDef, BSpa, BSpd, BSpe, BAccuracy, BEvasion])
  k <- forAll (Gen.int (Range.linear 0 7))
  vals <- forAll (Gen.list (Range.singleton k) (Gen.int (Range.linear 1 63)))
  let table = zip stats vals
      st = mirrorPack table (EffectState 7 0 5 5 False)
  mirrorBoostsOf st === table
  if null table then (esA st, esB st) === (-1, -1) else assert (esB st >= 0)

-- | ESCAPE HATCH: substitute (slice 7b). A Pokemon that uses Substitute with the foe switching (so that nothing else hits it) loses
-- exactly @floor(maxhp / 4)@ and has a substitute with that HP, or, when the move fails (it has one already, its HP is at most a quarter
-- of the maximum, or its maximum is 1), nothing changes. The rest of the turn must not touch its HP: no status, no weather or terrain at
-- the end of the step (set by the replacement's ability), no residual-healing or residual-damage item, and it stays in play.
substituteCost :: Dex -> Property
substituteCost dex = property $ do
  (t1, t2) <- forAll (genPivotTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  k <- forAll (Gen.int (Range.linear 0 40))
  let reached = fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex k (const True)))
  b <- evalEither reached
  case request b of
    Awaiting MoveRequest True True -> do
      p <- forAll (Gen.element [P1, P2])
      let foe = if p == P1 then P2 else P1
          m = monOf b (activeActor p b)
          moveId j = [mvId (dxMoves dex V.! msMove ms) | Just ms <- [monMoves m SV.!? (j - 1)]]
          -- (a Move choice is Struggle, not the move in that slot, when every move is disabled or out of PP, as for a Substitute user that
          -- is Taunted (slice 7c): Struggle's recoil is a quarter of the maximum HP too, so only a slot that is usable counts)
          usable j = maybe False (\ms -> not (msDisabled ms) && msPP ms > 0) (monMoves m SV.!? (j - 1))
          subChoices = [c | c@(Move j) <- legalChoices b p, moveId j == ["substitute"], usable j]
          switches = [c | c@(Switch _) <- legalChoices b foe]
          residualItem = itemId dex (monItem m) `elem` ["leftovers", "blacksludge", "flameorb", "toxicorb", "stickybarb"]
          -- (slice 10c: an Update berry whose trigger holds once the quarter is paid eats in the same step and heals or boosts)
          triggersBerry = berryMayEat dex m (monMaxHp m `quot` 4)
          -- the volatiles with a Residual that takes HP from the holder: the step compares the HP after the whole turn, like the items above
          -- (moves.ts 10209 leechseed, 3269 curse, 15636 saltcure; conditions.ts 233-234 partiallytrapped)
          -- (slice 10f: Aqua Ring and Ingrain heal baseMaxhp / 16 at their Residual, moves.ts 480-483 and 9627-9629)
          residualVolatile = any (\(Volatile i _) -> i `elem` map fromEnum [CLeechSeed, CSaltCure, CCurse, CPartiallyTrapped, CAquaRing, CIngrain, CConfusion {- slice 10f: a confused user may hit itself instead of moving (conditions.ts confusion onBeforeMove, 33%), which a long run reached -}]) (SV.toList (monVolatiles m))
          hasSub x = any (\(Volatile i _) -> i == fromEnum CSubstitute) (SV.toList (monVolatiles x))
          -- as for Belly Drum: a berry the cost can trigger eats in the same step (items.ts 5768, 5510, 3265); a slot condition on the holder's side acts in it (Wish, Healing Wish,
          -- Lunar Dance, Future Sight); a hard lock offers `move 1` for the move it forces, which is not the Substitute
          slotPending = not (SV.null (sSlotConds (sideOf p b)))
          -- a confused or infatuated holder may be stopped before the move (conditions.ts 179-196; moves.ts 706)
          mayBeStopped = any (\(Volatile i _) -> i `elem` map fromEnum [CConfusion, CAttract]) (SV.toList (monVolatiles m))
      case (subChoices, switches) of
        -- (slice 10i: a Truant holder that carries the volatile loses its move at BeforeMove, so no Substitute is made: abilities.ts 5193-5202)
        -- (slice 10j: a foe that could bring Intimidate or Neutralizing Gas in, as 'selfCostMoves' leaves out: Intimidate can set off an Eject Pack, Adrenaline Orb or Mirror Armor
        -- before the move, so the user never pays)
        (c : _, sw : _) | monStatus m == StatusNone, not residualItem, not residualVolatile, not triggersBerry, not slotPending, not (hardLocked m), not mayBeStopped, not (hasVolatileOf CTruant m), not (hasVolatileOf CEncore m {- slice 10i: moves.ts 4760, Encore's onOverrideAction swaps the chosen move for the encored one -})
                        , not (any (\x -> abilityId dex (monAbility x) `elem` ["intimidate", "neutralizinggas"]) (SV.toList (sMons (sideOf foe b)))) -> do
          let cs = if p == P1 then (Just c, Just sw) else (Just sw, Just c)
          b' <- evalEither (either (Left . show) Right (fst (runSample (mkSMGen seed) (step dex b cs))))
          let m' = monOf b' (activeActor p b')
              -- (a weather or terrain that was up before the step and ended at its Residual still hurt or healed the user there:
              -- Grassy Terrain's heal, a sandstorm's chip: so none may be up before the step either)
              fieldQuiet = all (\x -> fWeather (bField x) == noCond && fTerrain (bField x) == noCond) [b, b']
              q = monMaxHp m `quot` 4
              works = not (hasSub m) && 4 * monHp m > monMaxHp m && monMaxHp m /= 1
              subHp = [esA st | Volatile i st <- SV.toList (monVolatiles m'), i == fromEnum CSubstitute]
          cover 1 "a Substitute was tried in isolation" True
          -- (slice 10j: the Pokemon that paid is still in play: an Eject Pack that an Intimidate switch-in set off, or any other switch-out in the step, leaves another one in the slot)
          if fieldQuiet && bTurn b' > bTurn b && activeActor p b' == activeActor p b && monActive m' && monHp m' > 0
            then if works then (monHp m' === monHp m - q) >> (subHp === [q]) else (monHp m' === monHp m) >> (hasSub m' === hasSub m)
            else success
        _ -> success
    _ -> success

data BadKind = Illegal | Missing | Unexpected
  deriving (Eq, Show, Enum, Bounded)

badInput :: Dex -> Property
badInput dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 400))
  kind <- forAll Gen.enumBounded
  pickSide <- forAll Gen.bool
  let oneSided b = case request b of
        Awaiting _ a1 a2 -> a1 /= a2
        Finished _ -> True
      stop = if kind == Unexpected then oneSided else const True
      reached = fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps stop))
  b <- evalEither reached
  let legal p = case legalChoices b p of (c : _) -> Just c; [] -> Nothing
      candidates p = [c | c <- [Move 0, Move 1, Move 4, Move 5, Switch 0, Switch 1, Switch 2, Switch 6, Switch 7, Team [], Team [1, 1], Team [1 .. 7]]
                        , not (isLegal b p c)]
  inputs <- case request b of
    Finished _ -> pure (Just (Just (Move 1), Just (Move 1)))
    Awaiting _ a1 a2 -> case kind of
      Illegal -> do
        let p = if a1 && (pickSide || not a2) then P1 else P2
        c <- forAll (Gen.element (candidates p))
        pure (Just (if p == P1 then (Just c, legal P2) else (legal P1, Just c)))
      Missing ->
        let p = if a1 && (pickSide || not a2) then P1 else P2
         in pure (Just (if p == P1 then (Nothing, legal P2) else (legal P1, Nothing)))
      Unexpected
        | a1 && not a2 -> pure (Just (legal P1, Just (Move 1)))
        | a2 && not a1 -> pure (Just (Just (Move 1), legal P2))
        | otherwise -> pure Nothing
  case inputs of
    Nothing -> success
    Just cs -> do
      let (r, draws) = runCounter (step dex b cs)
      footnote ("inputs " ++ show cs ++ " in request " ++ show (request b))
      assert (isLeft r)
      draws === 0

translation :: Dex -> Value -> Property
translation dex movesJson = withTests 1 $ property $ do
  entries <- case movesJson of
    Object o -> pure (KM.toList o)
    _ -> footnote "moves.json is not an object" >> failure
  -- the move's own handlers rejection, as "Engine.Dex" builds it
  let ownReject name = case V.find ((== name) . mvId) (dxMoves dex) of
        Just m -> cnReject (mvEffect m)
        Nothing -> Nothing
  mapM_ (\(k, v) -> do
    r <- evalIO (try (evaluate (forceResult (moveRule (dexCondLookup dex) (ownReject (K.toText k)) v)))) :: PropertyT IO (Either SomeException Int)
    case r of
      Left ex -> footnote (show (K.toText k) ++ ": " ++ show ex) >> failure
      Right _ -> success) entries
  mapM_ (\name -> case [v | (k, v) <- entries, K.toText k == name] of
    [v] -> case moveRule (dexCondLookup dex) (ownReject name) v of
      Right rule -> assert (executable rule) >> pure ()
      Left why -> footnote (T.unpack name ++ " is supported but does not translate: " ++ T.unpack why) >> failure
    _ -> footnote (T.unpack name ++ ": not exactly one entry in moves.json") >> failure) (supportedMoves dex)
  where
    forceResult = either (length . T.unpack) (length . show)

-- | slice 10z. Metronome calls any move with the @metronome@ flag whose @isNonstandard@ is empty or @Unobtainable@, sampled by number (data/moves.ts 11804-11811), whatever the
-- engine accepts. The dex's list ('dxMetronome') is that list as the export gives it (no hand-written ids), in that order, and every move on it is accepted (a Metronome that
-- could call a move the engine cannot run would diverge): Metronome is accepted exactly when all of them are, and it is.
metronomeList :: Dex -> Value -> Property
metronomeList dex movesJson = withTests 1 $ property $ do
  entries <- case movesJson of
    Object o -> pure (KM.toList o)
    _ -> footnote "moves.json is not an object" >> failure
  let callable v = case v of
        Object o ->
          (case KM.lookup "isNonstandard" o of Nothing -> True; Just Null -> True; Just (String "Unobtainable") -> True; _ -> False)
            && (case KM.lookup "flags" o of Just (Object fl) -> maybe False (\x -> x /= Number 0 && x /= Bool False && x /= Null) (KM.lookup "metronome" fl); _ -> False)
        _ -> False
      numOf v = case v of
        Object o | Just (Number n) <- KM.lookup "num" o -> round n :: Int
        _ -> -1
      listed = [(numOf v, K.toText k) | (k, v) <- entries, callable v]
      expected = map snd (sortOn fst listed)
      engine = [mvId (dxMoves dex V.! i) | i <- U.toList (dxMetronome dex)]
  -- no two share a number, so the sort has one order
  assert (length (group (sort (map fst listed))) == length listed)
  assert (not (null expected))
  footnote "the list of the dex against the list of the export"
  engine === expected
  let supported name = any (\m -> mvId m == name && mvSupported m) (V.toList (dxMoves dex))
      unaccepted = [name | name <- expected, not (supported name)]
  footnote ("moves Metronome can call that the engine does not accept: " ++ show unaccepted)
  unaccepted === []
  assert (supported "metronome")
  -- and Metronome cannot call itself (it has no metronome flag), nor a move the export marks Past or Future
  assert ("metronome" `notElem` expected)

-- | slice 10z. @copyVolatileFrom@ (pokemon.ts 1267-1289), which a Baton Pass or Shed Tail switch runs: whatever volatiles the old Pokemon holds (any ids, any states), the
-- replacement ends up with exactly the ones that its condition does not mark @noCopy@ (read off the export, the way @dex.conditions.getByID@ finds a condition: conditions.json,
-- then a move's @condition@ block, an ability's, an item's), in order, with the same state but a fresh @effectOrder@ of 0, and the old Pokemon's boosts. Shed Tail copies the
-- Substitute alone and no boosts. A Gastro Acid copied onto a holder of an ability that cannot be suppressed is removed again. Nothing is drawn and nothing else of either
-- Pokemon changes, except the stored Attack and Defense that a copied Power Trick swaps.
copyVolatiles :: Dex -> Value -> Value -> Value -> Value -> Property
copyVolatiles dex conditionsV movesV abilitiesV itemsV = property $ do
  -- (a team of one has no bench to switch to: the teams are drawn with a member to spare, so that the case is not discarded)
  (t1, t2) <- forAll (Gen.filter teamsHaveBench (genTeams dex))
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 1 12))
  b <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  shed <- forAll Gen.bool
  let benchOf q = [Actor q o | o <- U.toList (sSlots (sideOf q b)), Actor q o /= activeActor q b, not (monFainted (monOf b (Actor q o)))]
      players = [q | q <- [P1, P2], not (null (benchOf q))]
  if null players then discard else do
    who <- forAll (Gen.element players)
    let old = activeActor who b
        bench = benchOf who
    copyCase b who old bench shed

  where
   copyCase b who old bench shed = do
    new <- forAll (Gen.element (map (\(Actor _ o) -> o) bench))
    let newA = Actor who new
    ids <- forAll (Gen.subsequence [minBound .. maxBound :: CondId])
    sts <- forAll (Gen.list (Range.singleton (length ids)) ((\o d x y -> EffectState o d x y False) <$> Gen.int (Range.linear 0 40) <*> Gen.int (Range.linear 0 5) <*> Gen.int (Range.linear (-1) 20) <*> Gen.int (Range.linear (-1) 20)))
    atkB <- forAll (Gen.int (Range.linear (-6) 6))
    speB <- forAll (Gen.int (Range.linear (-6) 6))
    let vols = SV.fromList (zipWith (\i st -> Volatile (fromEnum i) st) ids sts)
        oldMon = refreshMonHeard dex (monOf b old) {monVolatiles = vols, monBoosts = noBoosts {bsAtk = atkB, bsSpe = speB}}
        newMon = refreshMonHeard dex (monOf b newA) {monVolatiles = SV.empty, monBoosts = noBoosts}
        b0 = modifyMon old (const oldMon) (modifyMon newA (const newMon) b)
        (res, draws) = runCounter (execEng dex (copyVolatileFrom dex shed old newA) b0)
    b1 <- pure res
    draws === 0
    -- Showdown's lookup of a condition by id
    let objectAt v k = case v of
          Object o -> KM.lookup (K.fromText k) o
          _ -> Nothing
        noCopy c =
          let name = condName c
              flag v = case v of
                Just (Object o) -> case KM.lookup "noCopy" o of Just (Bool x) -> x; _ -> False
                _ -> False
              inBlock tbl = flag (objectAt tbl name >>= \e -> objectAt e "condition")
           in case objectAt conditionsV name of
                Just e -> flag (Just e)
                Nothing | Just e <- objectAt movesV name, Just _ <- objectAt e "condition" -> inBlock movesV
                        | Just e <- objectAt abilitiesV name, Just _ <- objectAt e "condition" -> inBlock abilitiesV
                        | otherwise -> inBlock itemsV
        carried = [Volatile (fromEnum i) st {esOrder = 0} | (i, st) <- zip ids sts, if shed then i == CSubstitute else not (noCopy i)]
        gastro = maybe False cnCantSuppress (dxAbilities dex V.!? monAbility newMon)
        expected = [v | v@(Volatile i _) <- carried, not (gastro && i == fromEnum CGastroAcid)]
        newAfter = monOf b1 newA
        swapped = CPowerTrick `elem` [i | (i, _) <- zip ids sts, not (noCopy i), not shed]
        expectedStats = if swapped then (monStats newMon) {stAtk = stDef (monStats newMon), stDef = stAtk (monStats newMon)} else monStats newMon
    SV.toList (monVolatiles newAfter) === expected
    monBoosts newAfter === (if shed then noBoosts else monBoosts oldMon)
    monStats newAfter === expectedStats
    -- nothing else of the replacement, and nothing of the old Pokemon, changed
    newAfter {monVolatiles = SV.empty, monBoosts = noBoosts, monStats = monStats newMon, monHeard = monHeard newMon} === newMon
    -- speed pass 2: the copy refreshed the replacement's stored event mask
    monHeard newAfter === monHeardMask dex newAfter
    monOf b1 old === oldMon
    cover 20 "a Shed Tail copy" shed
    cover 20 "a Baton Pass copy" (not shed)
    cover 5 "a Substitute among the copied" (CSubstitute `elem` ids)
    cover 5 "a Power Trick copied" (CPowerTrick `elem` ids && not shed)
    cover 5 "a Gastro Acid copied" (CGastroAcid `elem` ids && not shed)

-- | slice 10 base. The rule vocabulary of the phases is translated from the export: the flags of 'MoveFlag' are the move's own (`flags[flag]`), a singles target is
-- the one Showdown gives (`adjacentAlly` none, `adjacentAllyOrSelf` the user, `adjacentFoe` the foe), `ohko` and `ignoreAbility` are the export's and the move in
-- use starts with the latter. And a rule that uses what no phase runs yet (an OHKO or ignore-ability move, a sleep status, no target) is not executable, so no move is
-- accepted without a trace that has it.
sliceTenRules :: Dex -> Value -> Property
sliceTenRules dex movesJson = withTests 1 $ property $ do
  entries <- case movesJson of
    Object o -> pure (KM.toList o)
    _ -> footnote "moves.json is not an object" >> failure
  mapM_ (\(k, v) -> case (V.find ((== K.toText k) . mvId) (dxMoves dex), v) of
    (Just m, Object o) | mvReject m == Nothing -> do
      let r = mvRule m
          flags = case KM.lookup "flags" o of
            Just (Object fl) -> fl
            _ -> KM.empty
          truthyKey x = case x of
            Just (Bool False) -> False
            Just Null -> False
            Nothing -> False
            Just (Number n) -> n /= 0
            Just (String t) -> not (T.null t)
            Just _ -> True
          name = T.unpack (K.toText k)
      mapM_ (\f -> do
        footnote (name ++ ": flag " ++ T.unpack (moveFlagName f))
        moveHasFlag f r === truthyKey (KM.lookup (K.fromText (moveFlagName f)) flags)) [minBound .. maxBound]
      footnote (name ++ ": target")
      case KM.lookup "target" o of
        Just (String "adjacentAlly") -> mrTarget r === TargetNone
        Just (String "adjacentAllyOrSelf") -> mrTarget r === TargetSelf
        Just (String "adjacentFoe") -> mrTarget r === TargetFoe
        _ -> assert (mrTarget r /= TargetNone)
      footnote (name ++ ": ohko and ignoreAbility")
      (mrOhko r /= NoOhko) === truthyKey (KM.lookup "ohko" o)
      mrIgnoreAbility r === truthyKey (KM.lookup "ignoreAbility" o)
      mvIgnoreAbility m === mrIgnoreAbility r
      footnote (name ++ ": a rule no phase runs is not accepted")
      -- (slice 10k deleted the ignoreAbility and sleep clauses of 'Engine.Rule.executable': those moves have traces)
      let gated = mrTarget r == TargetNone && mrDamaging r
      assert (not (mvSupported m && gated))
      footnote (name ++ ": hasSheerForceBoost") -- slice 10k
      mrSheerForceBoost r === truthyKey (KM.lookup "hasSheerForceBoost" o)
    _ -> success) entries

-- | slice 10 base. A constant handler (@onCriticalHit: false@, @onNegateImmunity: false@, @onFractionalPriority: -0.1@, @onEat: false@, ...) is no function, so the
-- export does not list it under @handlers@, but Showdown runs it ('Engine.Dex.effectFor'): it is a handler of the effect with the body 'BConst', and an entry whose table
-- is @Just []@ cannot silently drop one. Checked for every supported ability and item.
constantHandlers :: Dex -> Value -> Value -> Property
constantHandlers dex abilitiesV itemsV = withTests 1 $ property $ do
  let entries v = case v of
        Object o -> KM.toList o
        _ -> []
      constantsOf e = case e of
        Object o -> [ (K.toText k, pe) | (k, x) <- KM.toList o, isConstantValue x, Just pe <- [parseHandlerName (K.toText k)] ]
        _ -> []
      isConstantValue x = case x of
        Bool _ -> True
        Number _ -> True
        String _ -> True
        _ -> False
      checkKind kind table es = mapM_ (\(k, e) -> case V.find ((== K.toText k) . cnId) table of
        Just cn | cnSupported cn -> mapM_ (\(n, (p, ev)) -> do
          footnote (kind ++ " " ++ T.unpack (K.toText k) ++ ": constant " ++ T.unpack n)
          assert (not (null [() | (p', ev', spec) <- cnHandlers cn, p' == p, ev' == ev, isBody (hsBody spec)]))) (constantsOf e)
        _ -> success) es
      isBody b = case b of
        Just _ -> True
        Nothing -> False
  checkKind "ability" (dxAbilities dex) (entries abilitiesV)
  checkKind "item" (dxItems dex) (entries itemsV)
  -- the property is not vacuous: Shell Armor, Lagging Tail's kin and the Eat-less berries exist in the export
  assert (not (null (concat [constantsOf e | (_, e) <- entries abilitiesV ++ entries itemsV])))

-- | slice 10 base. 'Engine.Rule.volatileRows' is the one table of the volatiles a move's keys add: each row names a condition, and a row for a move's key (@volatileStatus@,
-- @self.volatileStatus@, a secondary's) is there because the move's export has that value at that site.
volatileTable :: Dex -> Value -> Property
volatileTable _ movesV = withTests 1 $ property $ do
  mapM_ (\r -> do
    footnote ("row " ++ show (vrMove r, vrSite r, vrStatus r) ++ " -> " ++ T.unpack (vrCond r))
    assert (condByName (vrCond r) /= Nothing)
    case (vrMove r, vrSite r, movesV) of
      (Just m, site, Object o) | site /= VolHandler -> case KM.lookup (K.fromText m) o of
        Just (Object mv) -> do
          let top = KM.lookup "volatileStatus" mv
              selfV = case KM.lookup "self" mv of
                Just (Object sf) -> KM.lookup "volatileStatus" sf
                _ -> Nothing
              secs = case KM.lookup "secondaries" mv of
                Just (Array xs) -> [x | Object sec <- V.toList xs, Just x <- [KM.lookup "volatileStatus" sec]]
                _ -> []
              want = String (vrStatus r)
          assert (case site of
            VolTop -> top == Just want
            VolSelf -> selfV == Just want
            _ -> want `elem` secs)
        _ -> footnote "no such move" >> failure
      _ -> success) volatileRows

-- ---------------------------------------------------------------------------
-- Arithmetic properties, each against a Rational reference written from the JavaScript expression

-- | A mix of small operands (where ties are common) and large ones.
genNonNeg :: Int -> Gen Int
genNonNeg hi = Gen.choice [Gen.int (Range.linear 0 200), Gen.int (Range.linear 0 hi)]

propRoundDiv :: Property
propRoundDiv = property $ do
  n <- forAll (genNonNeg (2 ^ (40 :: Int)))
  d <- forAll (Gen.choice [Gen.int (Range.linear 1 20), Gen.int (Range.linear 1 (2 ^ (20 :: Int)))])
  -- Math.round(n / d) = floor(n / d + 1/2) for n / d >= 0
  roundDiv n d === floor (toRational n / toRational d + 1 / 2)

propBoostedStat :: Property
propBoostedStat = property $ do
  stat <- forAll (genNonNeg (2 ^ (31 :: Int)))
  s <- forAll (Gen.int (Range.linearFrom 0 (-6) 6))
  -- Math.floor(stat * [1, 1.5, 2, 2.5, 3, 3.5, 4][s]) and, for a negative stage, stat / that
  let table = [1, 3 / 2, 2, 5 / 2, 3, 7 / 2, 4] :: [Rational]
      m = table !! abs s
      expected = if s >= 0 then floor (toRational stat * m) else floor (toRational stat / m) :: Int
  boostedStat stat s === expected

propParalysedSpeed :: Property
propParalysedSpeed = property $ do
  -- Spe stats of level <= 100 Pokemon stay under 1000; a stage up to 6 multiplies by at most 4
  spe <- forAll (Gen.int (Range.linear 1 999))
  s <- forAll (Gen.int (Range.linearFrom 0 (-6) 6))
  let table = [1, 3 / 2, 2, 5 / 2, 3, 7 / 2, 4] :: [Rational]
      m = table !! abs s
      boosted = if s >= 0 then floor (toRational spe * m) else floor (toRational spe / m) :: Int
  -- par.onModifySpe: Math.floor(finalModify(spe) * 50 / 100) after the stage (finalModify is the identity with no
  -- other modifier); the Spe stat is then capped at 10000 (out of reach here) and getActionSpeed truncates to 13 bits
  finalSpeed gen9ou (fst (parSpe gen9ou baseMod boosted)) === boosted * 50 `div` 100 `mod` 8192
  finalSpeed gen9ou boosted === boosted `mod` 8192

-- | Invariants of 'actionSpeed' that do not restate its formula: whatever the Speed stat, the result is a 13-bit value
-- (battle.trunc(speed, 13), with and without Trick Room); and where no wrap or cap intervenes (a Speed of at least 1809 and
-- at most 8191, so that neither the Speed nor its Trick Room value leaves 0..8191) a faster Pokemon is faster
-- without Trick Room and slower under it, which is what Trick Room is.
propActionSpeed :: Property
propActionSpeed = property $ do
  spe <- forAll (Gen.choice [Gen.int (Range.linear 0 999), Gen.int (Range.linear 0 20000)])
  assert (all (\tr -> let v = actionSpeed gen9ou tr spe in v >= 0 && v <= 8191) [False, True])
  a <- forAll (Gen.int (Range.linear 1809 8191))
  b <- forAll (Gen.int (Range.linear 1809 8191))
  let f tr = actionSpeed gen9ou tr
  if a == b
    then f True a === f True b
    else do
      (f False a < f False b) === (a < b)
      (f True a > f True b) === (a < b)

propAccuracy :: Property
propAccuracy = property $ do
  acc <- forAll (Gen.choice [Gen.int (Range.linear 1 100), Gen.element [35, 70, 85, 90, 95]])
  ua <- forAll (Gen.int (Range.linearFrom 0 (-8) 8))
  ev <- forAll (Gen.int (Range.linearFrom 0 (-8) 8))
  -- boost = clamp(accuracy stage, -6, 6); boost = clamp(boost - evasion stage, -6, 6)
  let clampI = max (-6) . min 6
      boost = clampI (clampI ua - ev)
      a = toRational acc
      expected
        | boost > 0 = truncate (a * toRational (3 + boost) / 3)
        | boost < 0 = truncate (a * 3 / toRational (3 - boost))
        | otherwise = acc
  stagedAccuracy gen9ou acc noBoosts {bsAccuracy = ua} noBoosts {bsEvasion = ev} === (expected :: Int)

propTrunc :: Property
propTrunc = property $ do
  -- JavaScript doubles are exact integers up to 2^53; values above 2^32 are the interesting ones
  x <- forAll (Gen.choice
    [ Gen.integral (Range.linearFrom 0 (-(2 ^ (53 :: Int))) (2 ^ (53 :: Int)))
    , Gen.integral (Range.linear 0 (2 ^ (34 :: Int)))
    , Gen.integral (Range.linear (2 ^ (32 :: Int) - 5) (2 ^ (32 :: Int) + 5))
    ]) :: PropertyT IO Int
  bits <- forAll (Gen.element [13, 16])
  let u32 = toInteger x `mod` (2 ^ (32 :: Int)) -- x >>> 0
  toInteger (trunc gen9ou x) === u32
  toInteger (truncBits gen9ou bits x) === u32 `mod` (2 ^ (bits :: Int)) -- (x >>> 0) % 2**bits
  pure ()

-- | @tr@ of a non-negative value (@>>> 0@): floor, modulo 2^32.
tr32 :: Rational -> Integer
tr32 x = floor x `mod` (2 ^ (32 :: Int))

-- | JavaScript's @x >> 12@ of a number that went through ToInt32: wrap to a signed 32-bit integer, then floor.
sar12 :: Integer -> Integer
sar12 x = (((x + 2 ^ (31 :: Int)) `mod` 2 ^ (32 :: Int)) - 2 ^ (31 :: Int)) `div` 4096

propChain :: Property
propChain = property $ do
  -- modifiers are small multiples of 4096, but the product may pass 2^31, where >> wraps
  a <- forAll (Gen.choice [Gen.int (Range.linear 0 40000), Gen.int (Range.linear 0 (2 ^ (17 :: Int)))])
  b <- forAll (Gen.choice [Gen.int (Range.linear 0 40000), Gen.int (Range.linear 0 (2 ^ (17 :: Int)))])
  -- chain: M'' = ((M * M') + 0x800) >> 12
  toInteger (chain a b) === sar12 (toInteger a * toInteger b + 2048)
  n <- forAll (Gen.int (Range.linear 0 60))
  d <- forAll (Gen.int (Range.linear 1 20))
  -- chainModify: previousMod = tr(event.modifier * 4096), nextMod = tr(n * 4096 / d), then the same step
  let next = tr32 (toRational n * 4096 / toRational d)
  toInteger (chainModify gen9ou a (n, d)) === sar12 (toInteger a * next + 2048)

propModify :: Property
propModify = property $ do
  v <- forAll (Gen.choice [Gen.int (Range.linear 0 2000), Gen.int (Range.linear 0 (2 ^ (40 :: Int)))])
  m <- forAll (Gen.choice [Gen.element [2048, 4096, 6144, 8192], Gen.int (Range.linear 0 40000)])
  -- modify: tr((tr(value * modifier) + 2048 - 1) / 4096)
  let ref x md = tr32 ((toRational (tr32 (toRational x * toRational md)) + 2047) / 4096)
  toInteger (modify gen9ou v m) === ref v m
  n <- forAll (Gen.int (Range.linear 0 60))
  d <- forAll (Gen.int (Range.linear 1 20))
  -- modify(value, n, d): the modifier is tr(n * 4096 / d)
  toInteger (modifyBy gen9ou v (n, d)) === ref v (tr32 (toRational n * 4096 / toRational d))
  -- finalModify: modify by the accumulated modifier, then reset it to 1
  finalModify gen9ou v m === (modify gen9ou v m, 4096)

propDamageModifiers :: Property
propDamageModifiers = property $ do
  v <- forAll (Gen.choice [Gen.int (Range.linear 0 2000), Gen.int (Range.linear 0 (2 ^ (24 :: Int)))])
  -- modifyDamage: modify(baseDamage, 1.5) for STAB and modify(baseDamage, 0.5) for a burn; the scaled
  -- modifiers are tr(1.5 * 4096) and tr(0.5 * 4096)
  modify gen9ou v 6144 === modifyBy gen9ou v (3, 2)
  modify gen9ou v 2048 === modifyBy gen9ou v (1, 2)
  toInteger (modify gen9ou v 6144) === tr32 ((toRational (tr32 (toRational v * 6144)) + 2047) / 4096)

-- | Every condition the engine runs has a body for each handler the export lists for it (the support rule of
-- docs/handlers.md section 2), and a duration only where Showdown has one.
conditionsSupported :: Dex -> Value -> Value -> Value -> Value -> Property
conditionsSupported dex conditionsV abilitiesV movesV itemsV = withTests 1 $ property $ do
  mapM_ (\c -> do
    let cn = dxConditions dex V.! fromEnum c
    footnote (T.unpack (condName c) ++ " has a handler without a body")
    assert (cnSupported cn)) [c | c <- [minBound .. maxBound :: CondId], c `notElem` pendingCondIds] -- slice 10 base
  -- the duration of each condition is the export's: `duration` of its entry in conditions.json, or of the `condition`
  -- block of its ability in abilities.json or of its move in moves.json (flinch and roost have 1; the statuses and the
  -- abilities' volatiles have none)
  let exported c = case [d | Object o <- [entry c], Just (Number d) <- [KM.lookup "duration" o]] of
        (d : _) -> round d
        [] -> 0 :: Int
      entry c = case c of
        CProtosynthesis -> abilityCondition "protosynthesis"
        CQuarkDrive -> abilityCondition "quarkdrive"
        CUnburden -> abilityCondition "unburden"
        CRoost -> lookupKey "condition" (lookupKey "roost" movesV)
        CChillyReception -> lookupKey "condition" (lookupKey "chillyreception" movesV)
        -- slice 7a: the volatiles of the protect family are their moves' condition blocks (stall is in conditions.json)
        CProtect -> lookupKey "condition" (lookupKey "protect" movesV)
        CSpikyShield -> lookupKey "condition" (lookupKey "spikyshield" movesV)
        CBanefulBunker -> lookupKey "condition" (lookupKey "banefulbunker" movesV)
        CEndure -> lookupKey "condition" (lookupKey "endure" movesV)
        -- slice 7c
        CEncore -> lookupKey "condition" (lookupKey "encore" movesV)
        CTaunt -> lookupKey "condition" (lookupKey "taunt" movesV)
        CSubstitute -> lookupKey "condition" (lookupKey "substitute" movesV) -- slice 7b
        CFlashFire -> abilityCondition "flashfire" -- slice 8b
        -- slice 9 base: the charge moves' volatiles of 9d have no data (duration 0)
        _ | c `elem` [CMeteorBeam, CSolarBeam, CSolarBlade] -> Null
          | Just mv <- lookup c slice9Moves -> lookupKey "condition" (lookupKey mv movesV)
          -- slice 10 base: the bare ones have no data, an item's is its @condition@ block, a move's is its own
          | c `elem` [CSkyAttack, CFreezeShock, CIceBurn, CElectroShot, CTruant, CLeppaBerry, CSparklingAria] -> Null
          | c == CMicleBerry -> lookupKey "condition" (lookupKey "micleberry" itemsV)
          | c `elem` slice10Moves -> lookupKey "condition" (lookupKey (condName c) movesV)
        _ -> lookupKey (condName c) conditionsV
      abilityCondition name = lookupKey "condition" (lookupKey name abilitiesV)
      slice10Moves = [CAllySwitch {- slice 10f -}, CAquaRing, CBeakBlast, CBounce, CBurningBulwark, CCharge, CDefenseCurl, CDig, CDisable, CDive, CEmbargo, CFly, CFocusPunch, CFollowMe, CFuryCutter, CGastroAcid, CGlaiveRush, CImprison, CIngrain, CLockOn, CMinimize, CNoRetreat, CPerishSong, CPowerTrick, CRagePowder, CRollout, CShadowForce, CSilkTrap, CSkyDrop, CSyrupBomb, CTarShot, CTelekinesis, CTorment, CUproar, CYawn]
      slice9Moves = [(c, condName c) | c <- [CAttract, CHealBlock, CLeechSeed, CSaltCure, CCurse, CDestinyBond, CThroatChop, CSmackDown, CMagnetRise, CFocusEnergy, CStockpile, CPhantomForce, CCounter, CMirrorCoat]]
      lookupKey k v = case v of
        Object o -> fromMaybe Null (KM.lookup (K.fromText k) o)
        _ -> Null
  map (\c -> cnDuration (dxConditions dex V.! fromEnum c)) [minBound .. maxBound :: CondId] === map exported [minBound .. maxBound]

-- | An ability or item is supported exactly when "Engine.Effects" has bodies for it, and then the handlers the
-- engine runs are exactly those bodies: one for each handler the export lists, and no body for a handler the export
-- does not list (which would be dead code under a name Showdown never calls).
effectsSupported :: Dex -> Property
effectsSupported dex = withTests 1 $ property $ do
  let ty name = V.findIndex (== name) (dxTypeNames dex)
      wx name = V.findIndex ((== name) . cnId) (dxFieldConds dex)
      checkTable what bodiesOf table = mapM_ (\c -> case bodiesOf ty (cnId c) of
        Nothing -> do
          footnote (what ++ " " ++ T.unpack (cnId c) ++ " is supported without bodies")
          assert (not (cnSupported c))
        Just bs -> do
          footnote (what ++ " " ++ T.unpack (cnId c) ++ " has bodies but is not supported: "
            ++ maybe "" T.unpack (cnReject c))
          assert (cnSupported c)
          let run = [(p, e) | (p, e, spec) <- cnHandlers c, Just _ <- [hsBody spec]]
              -- an onStart is also run as the onSwitchIn (battle.ts getCallback 1025-1036)
              written = [(p, e) | (p, e, _) <- bs]
              -- (slice 10a: not for an ability with an `onAnySwitchIn`, Commander's: battle.ts 1031, `!effect.onAnySwitchIn`)
              expected = written ++ [(POwn, EvSwitchIn) | (POwn, EvStart) <- written, (POwn, EvSwitchIn) `notElem` written, (PAny, EvSwitchIn) `notElem` written]
               -- (slice 10e: not for an effect with an @onAnySwitchIn@, White Herb's: `callback === undefined && !effect.onAnySwitchIn`, battle.ts 1025-1036)
          footnote (what ++ " " ++ T.unpack (cnId c) ++ ": bodies " ++ show written ++ ", run " ++ show run)
          assert (all (`elem` run) expected && all (`elem` expected) run && length run == length expected))
        (V.toList table)
  checkTable "ability" (\t -> abilityBodies t wx) (dxAbilities dex)
  checkTable "item" (\t -> itemBodies t wx) (dxItems dex)

-- | A field condition (side condition, weather, terrain, pseudo-weather) is supported exactly when "Engine.Effects"
-- has bodies for it, and then the handlers the engine runs are exactly those bodies: one for each handler the export
-- lists (a move's @condition.on...@ entries, or the entry of @conditions.json@), and none the export does not list.
-- A move that names a supported condition translates, and one that names an unsupported condition does not.
fieldConditionsSupported :: Dex -> Property
fieldConditionsSupported dex = withTests 1 $ property $ do
  assert (not (V.null (dxFieldConds dex)))
  mapM_ (\c -> case fieldCondBodies (cnId c) of
    Nothing -> do
      footnote ("field condition " ++ T.unpack (cnId c) ++ " is supported without bodies")
      assert (not (cnSupported c))
    Just bs -> do
      footnote ("field condition " ++ T.unpack (cnId c) ++ " has bodies but is not supported: " ++ maybe "" T.unpack (cnReject c))
      assert (cnSupported c)
      let run = [(p, e) | (p, e, spec) <- cnHandlers c, Just _ <- [hsBody spec]]
          written = [(p, e) | (p, e, _) <- bs]
      footnote ("field condition " ++ T.unpack (cnId c) ++ ": bodies " ++ show written ++ ", run " ++ show run)
      assert (all (`elem` run) written && all (`elem` written) run && length run == length written))
    (V.toList (dxFieldConds dex))

-- | A move's own handlers (the export's @handlers@ except the @condition.*@ ones, which belong to the field condition
-- the move defines): the move is supported only with a body for each, and then the handlers the engine runs are exactly
-- the bodies written: one for each handler the export lists (and none the export does not list). A move with none has no
-- bodies, and a move with some but no entry in "Engine.Effects" has none run.
movesSupported :: Dex -> Value -> Property
movesSupported dex movesV = withTests 1 $ property $ do
  entries <- case movesV of
    Object o -> pure (KM.toList o)
    _ -> footnote "moves.json is not an object" >> failure
  let ownNames nm v = case v of
        -- (slice 9b: `secondaries.0.onHit` is the export's second name for `secondary.onHit`: one handler)
        -- (slice 10k: Metal Burst's `onModifyTarget` (data/moves.ts 11680) is the same: `runEvent('ModifyTarget')` of `useMoveInner` sets the target to the foe that hit the user)
        -- (slice 10j: the handlers that singles never reaches, filtered by name in 'Engine.Dex.effectFor': comeuppance.onModifyTarget, whose slot is the foe's (battle-actions.ts 480);
        -- helpinghand.onTryHit, which needs a target that `adjacentAlly` never finds (529-532); happyhour.onTryHit, never run for a move on `allySide` (1102-1103))
        Object o | Just (Array hs) <- KM.lookup "handlers" o ->
          [ h | String h <- V.toList hs, not ("condition." `T.isPrefixOf` h), h /= "secondaries.0.onHit"
              , not ((nm `elem` ["comeuppance", "metalburst"] && h == "onModifyTarget") || (nm `elem` ["helpinghand", "happyhour"] && h == "onTryHit")
                     -- (slice 10z: `self.onHit` of Baton Pass and Shed Tail only sets `skipPursuit` (data/moves.ts 1108-1112, 16192-16196), which `Engine.Turn.switchRequests` reads off the flag)
                     || (nm `elem` ["batonpass", "shedtail"] && h == "self.onHit")) ]
        _ -> []
      byKey = sortOn (\(p, e) -> (fromEnum p, fromEnum e))
  mapM_ (\(k, v) -> do
    let name = K.toText k
        names = ownNames name v
        listed = byKey [pe | n <- names, Just pe <- [parseHandlerName n]]
    case V.find ((== name) . mvId) (dxMoves dex) of
      Nothing -> footnote (T.unpack name ++ " is not in the dex") >> failure
      Just m -> do
        let run = byKey [(p, e) | (p, e, spec) <- cnHandlers (mvEffect m), Just _ <- [hsBody spec]]
        footnote (T.unpack name ++ ": listed " ++ show names ++ ", run " ++ show run)
        case (names, moveBodies name) of
          ([], _) -> assert (null run)
          (_, Nothing) -> assert (not (cnSupported (mvEffect m)) && null run && not (mvSupported m))
          (_, Just bs) -> do
            let written = byKey [(p, e) | (p, e, _) <- bs]
            -- every handler the export lists has exactly one body, and no body is written for another
            assert (length listed == length names && written == listed)
            assert (run == written)
            assert (cnSupported (mvEffect m))) entries

-- | The fast path of "Engine.Damage".moveTypeMod (no @Effectiveness@ handler: the pure type chart) and the priority and
-- base-power calls are sound only while nothing but a move's own handler listens to these events: an effect is supported
-- only when every handler the export lists for it has a body, so none may have a body for these.
moveEventsOnlyOfMoves :: Dex -> Property
moveEventsOnlyOfMoves dex = withTests 1 $ property $ do
  -- (slice 8e: ModifyPriority and ModifyType left the list: Prankster and Liquid Voice listen, and 'movePriorityEvent' and 'useMove' run both through runEvent)
  -- (slice 9i: AfterSubDamage left the list: Air Balloon's onAfterSubDamage listens, and 'moveAfterSubDamage' runs it through runEvent)
  let moveOnly = [EvEffectiveness, EvBasePowerCallback, EvDamageCallback, EvTry, EvAfterHit, EvHitField, EvTryImmunity] ++ [EvBeforeMoveCallback] -- slice 10f
      tables = [("ability", dxAbilities dex), ("item", dxItems dex), ("condition", dxConditions dex), ("field condition", dxFieldConds dex)]
  mapM_ (\(what, table) -> mapM_ (\c -> do
    footnote (what ++ " " ++ T.unpack (cnId c) ++ " listens to an event only moves run")
    -- (slice 9a: Disguise's @onEffectiveness@ is the one other listener: 'Engine.Damage.hitTypeMod' reads it, so the fast path is sound)
    -- (slice 10b: Iron Ball's @onEffectiveness@ (items.ts 3062-3075, the holder's, for a Ground move) is read there too)
    -- (slice 10g: so is Tar Shot's volatile, data/moves.ts 18964: 'Engine.Damage.moveTypeMod' reads the volatile of the target (typeMod + 1 for a Fire move against its first type))
    -- (slice 10i: and Ice Face's onEffectiveness (abilities.ts 1993-2003), which 'Engine.Damage.hitTypeMod' reads the same way as Disguise's)
    assert (null [() | (_, e, spec) <- cnHandlers c, e `elem` moveOnly, Just _ <- [hsBody spec], not (what == "ability" && cnId c `elem` ["disguise", "iceface"] && e == EvEffectiveness), not (what == "item" && cnId c == "ironball" && e == EvEffectiveness)
                     , not (what == "condition" && cnId c == "tarshot" && e == EvEffectiveness)])) (V.toList table)) tables

-- | @LockMove@ (slice 9 base): 'getLockedMove' and 'hardLocked' skip the event for a Pokemon that holds none of 'lockVolatiles', which is exact only
-- while no other effect the dex accepts has a @LockMove@ handler: no ability, item, field condition or move of its own, and among the conditions
-- only the listed volatiles.
lockListeners :: Dex -> Property
lockListeners dex = withTests 1 $ property $ do
  let listens c = not (null [() | (_, EvLockMove, _) <- cnHandlers c])
      conds = zip [minBound .. maxBound :: CondId] (V.toList (dxConditions dex))
  assert (length conds == V.length (dxConditions dex))
  mapM_ (\(i, c) -> do
    footnote (T.unpack (condName i) ++ " listens to LockMove and is not in lockVolatiles")
    assert (not (listens c) || i `elem` lockVolatiles)) conds
  mapM_ (\(what, cs) -> mapM_ (\c -> do
    footnote (what ++ " " ++ T.unpack (cnId c) ++ " listens to LockMove")
    assert (not (listens c))) cs)
    [ ("ability", V.toList (dxAbilities dex)), ("item", V.toList (dxItems dex)), ("field condition", V.toList (dxFieldConds dex))
    , ("move", map mvEffect (V.toList (dxMoves dex))) ]

-- | @getTypes()@ is @runEvent('Type', ...)@. The engine keeps its result in 'monType1' and 'monType2' (applied when the Roost
-- volatile starts, undone when it ends), which is exact only while the Roost volatile is the one effect with a handler for
-- the event: an effect is supported only when every handler the export lists for it has a body, so no ability, item, field
-- condition or other volatile may have one, and no move of its own. If one does, the types become a function of more state
-- than the volatile and this fails.
-- | A 'MonadChance' that answers from a supplied list of numbers (each reduced into the requested range) and records
-- the ranges asked for.
newtype Tape a = Tape (State ([Int], [(Int, Int)]) a)

instance Functor Tape where
  fmap f (Tape m) = Tape (fmap f m)

instance Applicative Tape where
  pure = Tape . pure
  Tape f <*> Tape a = Tape (f <*> a)

instance Monad Tape where
  Tape m >>= f = Tape (m >>= \a -> let Tape r = f a in r)

instance MonadChance Tape where
  roll lo hi = Tape $ do
    modify' (\(seeds, seen) -> (seeds, (lo, hi) : seen))
    state (\(seeds, seen) -> case seeds of
      (x : xs) -> (lo + x `mod` (hi - lo), (xs, seen))
      [] -> (lo, ([], seen)))

instance MonadLog Tape where
  emit _ = pure ()

runTape :: [Int] -> Tape a -> (a, [(Int, Int)])
runTape seeds (Tape m) = case runState m (seeds, []) of (a, (_, seen)) -> (a, reverse seen)

-- | Showdown's @speedSort@ (battle.ts) on a list with ties: selection sort, then @prng.shuffle(list, start, end)@ over
-- each run of equal elements, which draws @random(s, end)@ for @s = start .. end-2@ (prng.ts @shuffle@). So, whatever
-- the draws are: the output is a permutation of the input, sorted under the comparator, and the ranges asked for are
-- exactly those of the tie runs of the sorted keys, in order.
speedSortDraws :: Property
speedSortDraws = property $ do
  keys <- forAll (Gen.list (Range.linear 0 12) (Gen.int (Range.linear 0 4)))
  seeds <- forAll (Gen.list (Range.singleton 80) (Gen.int (Range.linear 0 1000)))
  let items = zip keys [0 :: Int ..]
      cmp (a, _) (b, _) = compare a b
      runs = map length (group (sort keys))
      expected = concat [[(s + i, s + k) | i <- [0 .. k - 2]] | (s, k) <- zip (scanl (+) 0 runs) runs, k > 1]
      (out, ranges) = runTape seeds (speedSortWith cmp items)
  sort out === sort items
  let ks = map fst out
  ks === sort ks
  ranges === expected

-- | 'cnEvents' is what 'condSpec' and the dispatcher's empty-event skip test before reading 'cnHandlers': it must name
-- exactly the events the list has an entry for, and every 'EventId' must have a bit.
eventMasksExact :: Dex -> Property
eventMasksExact dex = withTests 1 $ property $ do
  footnote ("EventId has " ++ show (fromEnum (maxBound :: EventId) + 1) ++ " constructors")
  assert (fromEnum (maxBound :: EventId) < 128)
  let tables =
        [("condition", dxConditions dex), ("ability", dxAbilities dex), ("item", dxItems dex), ("field condition", dxFieldConds dex)]
      -- bit by bit against the handler list, independently of 'eventBits'
      checkMask what c = do
        let named = [e | (_, e, _) <- cnHandlers c]
            wrong = [e | e <- [minBound .. maxBound :: EventId], evMaskHas (cnEvents c) (evBit (fromEnum e)) /= (e `elem` named)]
        footnote (what ++ " " ++ T.unpack (cnId c) ++ ": events whose bit is wrong: " ++ show wrong)
        wrong === []
        -- the per-prefix masks, bit by bit against the same list
        let wrongBy =
              [ (p, e)
              | p <- [minBound .. maxBound :: Prefix]
              , e <- [minBound .. maxBound :: EventId]
              , evMaskHas (prefixMask c p) (evBit (fromEnum e)) /= any (\(p', e', _) -> p' == p && e' == e) (cnHandlers c)
              ]
        footnote (what ++ " " ++ T.unpack (cnId c) ++ ": (prefix, event) pairs whose bit is wrong: " ++ show wrongBy)
        wrongBy === []
        U.length (cnEventsBy c) === 2 * (fromEnum (maxBound :: Prefix) + 1)
        -- no bit beyond the last event
        let EvMask lo hi = cnEvents c
        assert (hi `shiftR` max 0 (fromEnum (maxBound :: EventId) + 1 - 64) == 0)
        assert (fromEnum (maxBound :: EventId) >= 63 || lo `shiftR` (fromEnum (maxBound :: EventId) + 1) == 0)
        assert (fromEnum (maxBound :: EventId) + 1 > 64 || hi == 0)
  mapM_ (\(what, table) -> mapM_ (checkMask what) (V.toList table)) tables
  mapM_ (checkMask "move" . mvEffect) (V.toList (dxMoves dex))

onlyRoostListensToType :: Dex -> Property
onlyRoostListensToType dex = withTests 1 $ property $ do
  let typeListeners cn = [(p, e) | (p, e, spec) <- cnHandlers cn, e == EvType, Just _ <- [hsBody spec]]
      tables = [("ability", dxAbilities dex), ("item", dxItems dex), ("field condition", dxFieldConds dex)]
  mapM_ (\(what, table) -> mapM_ (\c -> do
    footnote (what ++ " " ++ T.unpack (cnId c) ++ " listens to the Type event")
    assert (null (typeListeners c))) (V.toList table)) tables
  mapM_ (\mv -> do
    footnote ("the move " ++ T.unpack (mvId mv) ++ " has a Type handler")
    assert (null (typeListeners (mvEffect mv)))) (V.toList (dxMoves dex))
  -- among the conditions, only Roost's volatile
  let listening = [c | c <- [minBound .. maxBound :: CondId], not (null (typeListeners (dxConditions dex V.! fromEnum c)))]
  footnote ("conditions with a Type handler: " ++ show (map condName listening))
  listening === [CRoost]
  -- slice 10b. Roost's listener is at priority -1 (moves.ts 15457), after the @arceus@ species condition's (priority 1, conditions.ts 856-870), which
  -- 'Engine.Damage.monTypesPreTera' applies first: the two are the Type event's only listeners in a legal Gen 9 battle (Silvally's, the third, returns the types it
  -- was given: RKS System has no legal holder), and their priorities differ, so the event's speed sort never ties and never draws.
  [hsPriority spec | (_, EvType, spec) <- cnHandlers (dxConditions dex V.! fromEnum CRoost)] === [negate priorityScale]

-- | The fields of "Engine.Rule" that slice 4b added are read by the damage formula, which only a damaging move reaches: a
-- supported move with fixed damage (Seismic Toss, Night Shade, Dragon Rage, Sonic Boom) has no base power in the export (its
-- damage does not depend on it) and is damaging; an override of a stat, a defensive stage ignored or an evasion ignored, and a
-- self boost, belong to damaging moves too.
damageFields :: Dex -> Property
damageFields dex = withTests 1 $ property $
  mapM_ (\mv -> do
    let r = mvRule mv
        damageOnly = mrDamage r /= Nothing || mrOverrideOffensiveStat r /= Nothing || mrOverrideDefensiveStat r /= Nothing
          || mrOverrideOffensivePokemon r || mrIgnoreDefensive r || mrIgnoreEvasion r || not (null (mrSelfBoost r))
    footnote (T.unpack (mvId mv))
    assert (not damageOnly || mrDamaging r)
    assert (case mrDamage r of Nothing -> True; Just DamageLevel -> mvPower mv == 0; Just (DamageFixed _) -> mvPower mv == 0)) (filter mvSupported (V.toList (dxMoves dex)))

-- | @runEvent('BasePower', ..., onEffect)@ puts the move's own @onBasePower@ in the list with order absent, priority 0 and subOrder
-- 0 (docs/handlers.md, "A move's own handlers"). Every other supported BasePower handler has an explicit order or a positive
-- priority, so it sorts strictly before the move's: there is no tie to shuffle (no draw for it) and neither the move's subOrder
-- nor the position at which its @randomChance@ (Fickle Beam) is drawn can change. If a handler with priority 0 and no order is
-- ever supported, this fails and the tie-break (speed of the attacker, subOrder, a shuffle) becomes live and must be recorded.
moveBasePowerSortsLast :: Dex -> Property
moveBasePowerSortsLast dex = withTests 1 $ property $ do
  let tables = [("ability", dxAbilities dex), ("item", dxItems dex), ("condition", dxConditions dex), ("field condition", dxFieldConds dex)]
  mapM_ (\(what, table) -> mapM_ (\c ->
    mapM_ (\(_, e, spec) -> case hsBody spec of
      Just _ | e == EvBasePower -> do
        footnote (what ++ " " ++ T.unpack (cnId c) ++ " has a BasePower handler with no order and no priority")
        -- (slice 10f: Bounce's volatile @onSourceBasePower@ (data/moves.ts 1752) is the one exception. It has no priority, but its subOrder is the Condition's 2 against the
        -- move's own 0, so the two never tie, and the speed order between them is unobservable: Bounce's handler draws nothing, so it cannot move the draw of Fickle Beam's
        -- `randomChance`, the only draw a move's own BasePower handler makes. Only a Lock-On or No Guard hit reaches a Bounce user with such a move.)
        assert (hsOrder spec /= 0 || hsPriority spec > 0 || (what == "condition" && cnId c == "bounce"))
      _ -> pure ()) (cnHandlers c)) (V.toList table)) tables

-- | Two teams of one Pokemon: a battle at team preview whose Pokemon are the given species.
oneVsOne :: Dex -> T.Text -> T.Text -> Maybe Battle
oneVsOne dex a b = do
  t1 <- either (const Nothing) Just (team a)
  t2 <- either (const Nothing) Just (team b)
  pure (fst (runSample (mkSMGen 1) (startBattle dex t1 t2)))
  where
    team sp = parseTeam dex (Array (V.fromList
      [ Object (KM.fromList
          [ ("species", String sp), ("moves", Array (V.fromList [String "tackle"])), ("nature", String "hardy")
          , ("level", Number 100), ("ability", String "noability"), ("item", String "")
          , ("evs", Object (KM.fromList [(K.fromText k, Number 0) | k <- ["hp", "atk", "def", "spa", "spd", "spe"]])) ]) ]))

-- | The base power a callback gives a move used by the first species against the second (team preview state).
callbackPower :: Dex -> T.Text -> Battle -> Int
callbackPower dex move b = case V.find ((== move) . mvId) (dxMoves dex) of
  -- (slice 9f: the callback runs in a chance monad, as Electro Ball's reads the Speed events, and returns the move in use too)
  Just mv -> fst (fst (runSample (mkSMGen 1) (evalEng dex (basePowerCallback dex (Actor P1 0) (Actor P2 0) mv) b)))
  Nothing -> 0

-- | Low Kick, Grass Knot and Heavy Slam compare weights (@weighthg@, tenths of a kilogram): the base power never decreases as
-- the target gets heavier (Low Kick, Grass Knot) and never increases with the target's weight, nor decreases with the user's,
-- for Heavy Slam; and it is one of the move's bands.
weightBands :: Dex -> Property
weightBands dex = property $ do
  let species = [spId sp | sp <- V.toList (dxSpecies dex), spSupported sp]
      weightOf name = maybe 0 spWeight (V.find ((== name) . spId) (dxSpecies dex))
  user <- forAll (Gen.element species)
  t1 <- forAll (Gen.element species)
  t2 <- forAll (Gen.element species)
  let (light, heavy) = if weightOf t1 <= weightOf t2 then (t1, t2) else (t2, t1)
  case (oneVsOne dex user light, oneVsOne dex user heavy) of
    (Just bl, Just bh) -> do
      mapM_ (\mv -> do
        assert (callbackPower dex mv bl <= callbackPower dex mv bh)
        assert (callbackPower dex mv bl `elem` [20, 40, 60, 80, 100, 120])) ["lowkick", "grassknot"]
      -- the user is fixed, the target varies: a heavier target never raises Heavy Slam
      assert (callbackPower dex "heavyslam" bl >= callbackPower dex "heavyslam" bh)
      assert (callbackPower dex "heavyslam" bl `elem` [40, 60, 80, 100, 120])
    _ -> footnote "a supported species was not accepted as a team" >> failure
  -- a heavier user never lowers Heavy Slam against a fixed target
  case (oneVsOne dex light t1, oneVsOne dex heavy t1) of
    (Just bl, Just bh) -> assert (callbackPower dex "heavyslam" bl <= callbackPower dex "heavyslam" bh)
    _ -> footnote "a supported species was not accepted as a team" >> failure

-- | The callbacks that add to a base power (Hex against a status, Acrobatics with no item, Stored Power and Power Trip with
-- boosts, Rising Voltage on a grounded target in Electric Terrain) give at least the move's own power, and give exactly that
-- when nothing of the kind is present (team preview state: no status, a boost of 0, the user's item as given, no terrain).
callbacksRaise :: Dex -> Property
callbacksRaise dex = property $ do
  let species = [spId sp | sp <- V.toList (dxSpecies dex), spSupported sp]
  a <- forAll (Gen.element species)
  b <- forAll (Gen.element species)
  case oneVsOne dex a b of
    Nothing -> footnote "a supported species was not accepted as a team" >> failure
    Just battle -> mapM_ (\name -> case V.find ((== name) . mvId) (dxMoves dex) of
      Just mv -> do
        footnote (T.unpack name)
        -- no status, no boost and no terrain: Hex, Stored Power, Power Trip and Rising Voltage give the move's own power
        -- (Acrobatics holds no item here, so it gives more)
        let got = callbackPower dex name battle
        assert (got >= mvPower mv)
        assert (name == "acrobatics" || got == mvPower mv)
      Nothing -> footnote (T.unpack name ++ " is not in the dex") >> failure)
      -- (slice 9f: at team preview nobody was hit or failed, the user is at full HP, and the first hit is hit 1: each gives the move's own power)
      ["hex", "storedpower", "powertrip", "risingvoltage", "acrobatics", "payback", "temperflare", "stompingtantrum", "avalanche", "eruption", "tripleaxel"]

-- | Court Change (data/moves.ts 3035-3101) and Haze (8162-8181) on states reached by random playouts, with side conditions
-- added through 'addSideCondition' and random stages.
--
-- Court Change takes the conditions of its list out of each side (`delete`), then appends the user's to the foe's side and the foe's
-- to the user's, as the same state objects. So, for each side, the result is the conditions it keeps (those not in the list, in their
-- order) followed by the other side's listed conditions in theirs, every state unchanged (duration, layers and effectOrder, so the
-- battle's effect-order counter is untouched), and the move fails exactly when neither side held a listed condition. It makes no
-- draw and changes nothing else. The list is the one in the source; a supported condition missing from it would stay behind.
-- Haze calls `clearBoosts()` on every Pokemon in play that has not fainted (`getAllActive()`): their stages are 0 afterwards and
-- nothing else, nor any other Pokemon, changes.
fieldMoves :: Dex -> Property
fieldMoves dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 120))
  let sideNames = ["stealthrock", "spikes", "toxicspikes", "stickyweb", "reflect", "lightscreen", "tailwind", "auroraveil"]
      listed = [ "mist", "lightscreen", "reflect", "spikes", "safeguard", "tailwind", "toxicspikes", "stealthrock", "waterpledge", "firepledge"
               , "grasspledge", "stickyweb", "auroraveil", "luckychant", "gmaxsteelsurge", "gmaxcannonade", "gmaxvinelash", "gmaxwildfire"
               , "gmaxvolcalith" ] :: [T.Text]
      ids = [i | n <- sideNames, Just i <- [M.lookup n (dxFieldIx dex)]]
  adds <- forAll (Gen.list (Range.linear 0 14) ((,) <$> Gen.element [P1, P2] <*> Gen.element ids))
  stages <- forAll (Gen.list (Range.singleton 84) (Gen.int (Range.linear (-6) 6)))
  who <- forAll Gen.enumBounded
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let moveNamed name = V.find ((== name) . mvId) (dxMoves dex)
      -- stages for every Pokemon of both sides, from the generated list (7 each, up to 6 per side)
      withStages b = foldr (\p -> modifySide p (\sd -> sd {sMons = SV.imap (\i m -> m {monBoosts = boostsAt (7 * (i + 6 * playerIx p))}) (sMons sd)})) b [P1, P2]
      boostsAt k = case take 7 (drop k stages) of
        [a, b', c, d, e, f, g] -> Boosts a b' c d e f g
        _ -> noBoosts
      user = activeActor who b0
  let ((_, bs), _) = runCounter (runEng dex (foldM (\() (p, i) -> () <$ addSideCondition dex p i (activeActor p b0)) () adds) b0)
  let b = withStages bs
      conds p bb = [(i, st) | CondEntry i st <- SV.toList (sConds (sideOf p bb))]
      listedHere p bb = [e | e@(i, _) <- conds p bb, maybe False (\c -> cnId c `elem` listed) (dxFieldConds dex V.!? i)]
      kept p bb = [e | e <- conds p bb, e `notElem` listedHere p bb]
      foe = other who
  -- Court Change
  case moveNamed "courtchange" of
    Nothing -> footnote "courtchange is not in the dex" >> failure
    Just mv -> do
      let ((res, b'), draws) = runCounter (runEng dex (moveFieldHit dex user mv) b)
      draws === 0
      conds who b' === kept who b ++ listedHere foe b
      conds foe b' === kept foe b ++ listedHere who b
      bEffectOrder b' === bEffectOrder b
      assert ((res == HitFail) == (null (listedHere who b) && null (listedHere foe b)))
      -- nothing else changed
      let reset p src = modifySide p (\sd -> sd {sConds = sConds (sideOf p src), sCondsHeard = sCondsHeard (sideOf p src)})
      reset P1 b (reset P2 b b') === b
  -- Haze
  case moveNamed "haze" of
    Nothing -> footnote "haze is not in the dex" >> failure
    Just mv -> do
      let ((_, b'), draws) = runCounter (runEng dex (moveFieldHit dex user mv) b)
          inPlay = [(a, True) | p <- [P1, P2], sHasActive (sideOf p b), let a = activeActor p b, not (monFainted (monOf b a))]
          cleared bb = foldr (\(a, _) -> modifyMon a (\m -> m {monBoosts = noBoosts})) bb inPlay
      draws === 0
      mapM_ (\(a, _) -> monBoosts (monOf b' a) === noBoosts) inPlay
      -- only those stages: with them cleared, the states are equal
      cleared b' === cleared b
      -- (a Pokemon that is not in play keeps its stages)
      mapM_ (\p -> mapM_ (\i -> let a = Actor p i in
                if a `elem` map fst inPlay then success else monBoosts (monOf b' a) === monBoosts (monOf b a))
              [0 .. SV.length (sMons (sideOf p b)) - 1]) [P1, P2]

-- | Knock Off's @onAfterHit@ (data/moves.ts 9966), Thief's (19309) and Trick's @onHit@ (19872) on states reached by random
-- playouts, with the two Pokemon in play given random species (Paradox ones among them), abilities (Unburden among them) and
-- items (Booster Energy among them). Each is applied alone, from the same state.
--
-- Invariants, from the source and not from any run: none draws; no item is created (the items in play afterwards are among
-- those before); Booster Energy never stays out of, or arrives in, a Paradox Pokemon's hand (@onTakeItem@: it refuses both
-- being taken from one, and, in Trick and Thief's second @TakeItem@, being given to one); a refused removal keeps the item
-- and an allowed one takes it; Knock Off touches nothing of the user, and the target only in its item, the item state and
-- the Unburden volatile (an Unburden holder gets it whenever it had an item: the ability's @onTakeItem@ runs before the
-- refusal is known); Thief does nothing with a full hand; Trick fails exactly when both hands are empty, a take is refused
-- or the receiver refuses, and otherwise each Pokemon holds the other's old item (or nothing, if it used it on arrival).
itemMoves :: Dex -> Property
itemMoves dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 4 120))
  who <- forAll Gen.enumBounded
  let pickSpecies = Gen.frequency [(1, Gen.element [spId s | s <- V.toList (dxSpecies dex), spParadox s, spSupported s]), (3, Gen.element (supportedSpecies dex))]
      pickItem = Gen.frequency [(1, pure "boosterenergy"), (3, Gen.element (supportedItems dex))]
  (spU, spT) <- forAll ((,) <$> pickSpecies <*> pickSpecies)
  (abU, abT) <- forAll ((,) <$> Gen.frequency [(1, pure "unburden"), (3, Gen.element (supportedAbilities dex))] <*> Gen.frequency [(1, pure "unburden"), (3, Gen.element (supportedAbilities dex))])
  (itU, itT) <- forAll ((,) <$> pickItem <*> pickItem)
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      ix m name = fromMaybe (-1) (M.lookup name (m dex))
      -- (slice 10b: the species is worn as a base species too: Showdown's `baseSpecies.num` tests, which the crystals and the Rusted items read, are 'monBaseSpecies')
      setup a sp ab it = modifyMon a (\m -> m {monSpecies = ix dxSpeciesIx sp, monBaseSpecies = ix dxSpeciesIx sp, monAbility = ix dxAbilityIx ab, monItem = if T.null it then noItem else ix dxItemIx it, monItemState = noEffectState})
      b = refreshHeard dex (setup target spT abT itT (setup user spU abU itU b0))
      moveNamed name = V.find ((== name) . mvId) (dxMoves dex)
      itemOf bb a = monItem (monOf bb a)
      isParadox bb a = spParadox (dxSpecies dex V.! monSpecies (monOf bb a))
      booster bb a = itemOf bb a /= noItem && itemId dex (itemOf bb a) == "boosterenergy"
      holdsBoosterParadox bb a = isParadox bb a && booster bb a
      present bb = [itemOf bb a | a <- [user, target], itemOf bb a /= noItem]
      -- (slice 9a: a plate refuses to leave an Arceus or to go to one (items.ts earthplate onTakeItem: `source?.baseSpecies.num === 493 || pokemon.baseSpecies.num === 493`), and a
      -- mask refuses to leave an Ogerpon (`source.baseSpecies.baseSpecies === 'Ogerpon'`, the holder): the property's random species and items can pair them)
      baseSp bb a = spBaseSpecies (dxSpecies dex V.! monSpecies (monOf bb a))
      isPlate bb a = itemOf bb a /= noItem && "plate" `T.isSuffixOf` itemId dex (itemOf bb a)
      isMask bb a = itemOf bb a /= noItem && "mask" `T.isSuffixOf` itemId dex (itemOf bb a)
      -- `singleEvent('TakeItem', item, ..., pokemon, source)`: the handler's `pokemon` is the event's target, its `source` the event's source. Knock Off and Thief take the holder's
      -- item with the holder as the event's target; Trick and Switcheroo check each item with the *other* Pokemon as the event's target (moves.ts trick `onHit`: `TakeItem, myItem,
      -- target.itemState, source, target` and `yourItem, source.itemState, target, source`), so an Ogerpon cannot receive a mask by Trick either
      -- (slice 10b: the crystals, the globe, the core and the Rusted Sword and Shield refuse the same way for their own species: items.ts adamantcrystal 75, lustrousglobe 3614,
      -- griseouscore 2672, rustedsword 5427 and rustedshield `source?.baseSpecies.num === N || pokemon.baseSpecies.num === N`; the table is "Playout".'boundItems10b')
      boundTo bb a = if itemOf bb a == noItem then Nothing else lookup (itemId dex (itemOf bb a)) boundItems10b
      -- (slice 10i: a Sticky Hold holder with HP and no Sticky Barb refuses `takeItem` from another Pokemon, and Knock Off's: abilities.ts 4623-4636 stickyhold.onTakeItem, `source !== pokemon
      -- || this.activeMove.id === 'knockoff'`. It is the holder's ability, which `takeItem` asks as the event's target, so it does not answer the swapped `singleEvent`s of Trick, whose
      -- handler is the item's own)
      stickyHolds bb x = hasAbilityByName dex bb x "stickyhold" && monHp (monOf bb x) > 0 && itemOf bb x /= noItem && itemId dex (itemOf bb x) /= "stickybarb"
      refusesTake bb owner evTarget evSource = (isPlate bb owner && (baseSp bb evTarget == "Arceus" || baseSp bb evSource == "Arceus")) || (isMask bb owner && baseSp bb evTarget == "Ogerpon")
        || maybe False (\sp -> baseSp bb evTarget == sp || baseSp bb evSource == sp) (boundTo bb owner)
        || (evTarget == owner && evSource /= owner && stickyHolds bb owner)
      -- Knock Off calls `target.takeItem()` with no source, which then is the holder itself (pokemon.ts 1873-1874)
      koGuard = refusesTake b target target target || stickyHolds b target
      -- (each item is checked twice: first `target.takeItem(source)` and `source.takeItem()`, the holder as the event's target, then the swapped pair of `singleEvent`s)
      trickGuard bb = or [refusesTake bb target target user, refusesTake bb target user target, refusesTake bb user user user, refusesTake bb user target user]
      -- (slice 9 base: an item taken or set also sets `pendingStaleness`)
      sameButItem a bb = (monOf bb a) {monItem = 0, monItemState = noEffectState, monVolatiles = SV.empty, monHeard = EvMask 0 0, monTurn = (monTurn (monOf bb a)) {mtPendingStaleness = StaleNone}}
      hasUnburden bb a = abilityId dex (monAbility (monOf bb a)) == "unburden"
      unburdenOrder bb a = fromMaybe (-1) (listToMaybe [esOrder st | Volatile i st <- SV.toList (monVolatiles (monOf bb a)), i == fromEnum CUnburden])
      unburdenVolatile bb a = any (\(Volatile i _) -> i == fromEnum CUnburden) (SV.toList (monVolatiles (monOf bb a)))
      active = monActive (monOf b user) && monActive (monOf b target) && monHp (monOf b user) > 0 && monHp (monOf b target) > 0
  case request b0 of
    Finished _ -> success
    Awaiting {} | not active -> success
    Awaiting {} -> do
      -- Knock Off (moves.ts 9983: `target.takeItem()`, so the taker of onTakeItem's `source` is the holder itself: only the holder's species counts, whoever the user is;
      -- slice 10b: with 18 Arceus formes accepted, an Arceus user meeting a plate on another species shows it)
      case moveNamed "knockoff" of
        Nothing -> footnote "knockoff is not in the dex" >> failure
        Just mv -> do
          let koB = b {bActiveMove = Just (MoveInUse user False (M.findWithDefault (-1) "knockoff" (dxMoveIx dex)) False False noType)}
              (((), b'), draws) = runCounter (runEng dex (moveAfterHit dex user target mv) koB)
          draws === 0
          monOf b' user === monOf b user
          assert ((present b' \\ present b) == [])
          if itemOf b target == noItem
            then monOf b' target === monOf b target
            else do
              sameButItem target b' === sameButItem target b
              -- (slice 8f: not while Neutralizing Gas ignores the target's ability: its onTakeItem is skipped)
              if hasUnburden b target && not (ignoringAbility dex b target) && not (koGuard) then assert (unburdenVolatile b' target) else pure ()
              if holdsBoosterParadox b target || koGuard
                then itemOf b' target === itemOf b target
                else itemOf b' target === noItem
              if itemOf b' target == noItem then monItemState (monOf b' target) === noEffectState else pure ()
      -- Thief
      case moveNamed "thief" of
        Nothing -> footnote "thief is not in the dex" >> failure
        Just mv -> do
          let (((), b'), draws) = runCounter (runEng dex (moveAfterHit dex user target mv) b)
          draws === 0
          assert ((present b' \\ present b) == [])
          if itemOf b user /= noItem
            then b' === b
            else do
              assert (itemOf b' target `elem` [itemOf b target, noItem])
              assert (itemOf b' user `elem` [itemOf b target, noItem])
              -- taken whole: an item is never in both hands
              assert (itemOf b' user == noItem || itemOf b' target == noItem)
              -- refused by the holder or by the receiver: nothing moves
              if holdsBoosterParadox b target || (booster b target && isParadox b user)
                then (itemOf b' user, itemOf b' target) === (noItem, itemOf b target)
                else pure ()
      -- Trick and Switcheroo
      mapM_ (\name -> case moveNamed name of
        Nothing -> footnote (T.unpack name ++ " is not in the dex") >> failure
        Just mv -> do
          let ((res, b'), draws) = runCounter (runEng dex (fst <$> moveOwnHit dex user target mv) b)
              noneToSwap = itemOf b user == noItem && itemOf b target == noItem
              refused = holdsBoosterParadox b user || holdsBoosterParadox b target
                || (booster b user && isParadox b target) || (booster b target && isParadox b user) || trickGuard b
          draws === 0
          assert ((present b' \\ present b) == [])
          assert ((res == HitFail) == (noneToSwap || refused))
          if res == HitFail
            then (itemOf b' user, itemOf b' target) === (itemOf b user, itemOf b target)
            else do
              assert (itemOf b' user `elem` [itemOf b target, noItem])
              assert (itemOf b' target `elem` [itemOf b user, noItem])
          mapM_ (\a -> if isParadox b' a && booster b' a then assert (booster b a) else pure ()) [user, target]
          -- the order of the events (pokemon.ts takeItem and setItem, each of which takes the next effectOrder for the state or
          -- volatile it creates): Trick takes the target's item, then the user's, then sets the user's old item on the target, then
          -- the target's old item on the user. So two Unburden holders that both had items get their volatiles in that order, and two
          -- items that both stay in hand have states in that order. The orders are the battle's counter, which only grows.
          if itemOf b user /= noItem && itemOf b target /= noItem && hasUnburden b user && hasUnburden b target
               && not (ignoringAbility dex b user) && not (ignoringAbility dex b target) -- (slice 8f: Neutralizing Gas)
              && not (unburdenVolatile b user) && not (unburdenVolatile b target)
            then assert (unburdenOrder b' target < unburdenOrder b' user)
            else pure ()
          if res == HitOk && itemOf b' user /= noItem && itemOf b' target /= noItem
            then assert (esOrder (monItemState (monOf b' target)) < esOrder (monItemState (monOf b' user)))
            else pure ()) ["trick", "switcheroo"]

-- | ESCAPE HATCH: magicbounce (slice 8f). A move from 'bounceMoves' (reflectable, a status move whose effect is only on its target) that the
-- user of a one-Pokemon team uses against a Magic Bounce holder whose ability nothing suppresses (the user has neither Mold Breaker nor
-- Neutralizing Gas) is sent back at its user: the holder, and the conditions on its side, are exactly as they were (a bounced use
-- never reaches it, and the move cannot bounce twice), whichever side is the user. The bounced use changes the user (a status, a stage, a
-- volatile, a hazard on its side) in a good share of the cases; a move that fails on the user (an immune type, no last move for Encore)
-- changes nothing.
magicBounceHolds :: Dex -> Property
magicBounceHolds dex = property $ do
  (tu, th) <- forAll (genBounceTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  who <- forAll Gen.enumBounded
  let (t1, t2) = if who == P1 then (tu, th) else (th, tu)
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex 1 (const True))))
  let user = activeActor who b0
      holder = activeActor (other who) b0
      slot0 = monMoves (monOf b0 user) SV.!? 0
  case (request b0, slot0) of
    (Awaiting MoveRequest _ _, Just ms)
      | monActive (monOf b0 user) && monActive (monOf b0 holder) && monHp (monOf b0 user) > 0 && monHp (monOf b0 holder) > 0
      , hasAbilityByName dex b0 holder "magicbounce", msMove ms /= -1
      -- slice 9i: the bounced use is the holder's own, which runs AfterMoveSecondarySelf (battle-actions.ts 609-613) and so fires a Throat Spray the holder
      -- carries for a sound move (+1 Special Attack, the item gone): a correct change of the holder, as the abilities banned in 'genBounceTeams' are
      -- and the nested use runs TryMove (battle-actions.ts 555-556), which rewrites a Metronome holder's volatile (its last move and count)
      -- and a stat raise that the bounced move gives its user (Spicy Extract's +2 Attack for the target) is copied by the holder's Mirror Herb
      -- (mirrorherb.onFoeAfterBoost, then its onAnyAfterMove)
      , not (any (\i -> hasItemByName dex b0 i (monOf b0 holder)) ["throatspray", "metronome", "mirrorherb"])
      -- (slice 10z: a bounced Attract that the user's Destiny Knot sends back (items.ts 1402-1410) attracts the holder, whose Mental Herb then cures it and is used up: items.ts mentalherb
      -- `onUpdate`; the 'knot' case below compares the holder without the volatile, and the item's use is a change of its own)
      , not (mvId (dxMoves dex V.! msMove ms) == "attract" && hasItemByName dex b0 "mentalherb" (monOf b0 holder) && hasItemByName dex b0 "destinyknot" (monOf b0 user)) -> do
          let (((), b'), _) = runSample (mkSMGen seed) (runEng dex (runMove (bFormat b0) dex user 0) b0)
              holderSide x = sConds (sideOf (other who) x)
              userSide x = sConds (sideOf who x)
              m0 = monOf b0 user
              m' = monOf b' user
              landed = monStatus m' /= monStatus m0 || monBoosts m' /= monBoosts m0 || monVolatiles m' /= monVolatiles m0 || userSide b' /= userSide b0
                || not (monActive m') || monHp m' /= monHp m0
          -- (slice 9 base: the bounced move is the holder's own use, which writes its `moveThisTurnResult`, battle-actions.ts 434-438)
          -- (slice 10 base: and its `lastMoveUsed`, which `useMoveInner` sets, battle-actions.ts 455)
          let bounced x = (modTurn (\t -> t {mtMoveThisTurnResult = MoveUndefined}) x) {monLastMoveUsed = -1, monLastMoveUsedType = noType}
              -- (slice 10e: the bounced use is the holder's own, whose accuracy step can miss, and a Blunder Policy holder then uses the item for +2 Speed
              -- (battle-actions.ts 814-816). That case, a policy that is gone after the step, is held to the item and the stage alone)
              hBefore = monOf b0 holder
              hAfter = monOf b' holder
              policyUsed = hasItemByName dex b0 "blunderpolicy" hBefore && monItem hAfter == noItem
              -- (slice 10e: a bounced Attract makes the user fall for the holder, and the user's Destiny Knot (items.ts 1402-1410) attracts the holder back: the holder
              -- then carries the one volatile `attract`, and nothing else differs)
              knot = hasItemByName dex b0 "destinyknot" (monOf b0 user) && mvId (dxMoves dex V.! msMove ms) == "attract"
              withoutAttract x = refreshMonHeard dex x {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CAttract) (monVolatiles x)} -- (the stored mask is recomputed for the edit)
          if policyUsed
            then assert (bsSpe (monBoosts hAfter) /= bsSpe (monBoosts hBefore) || abs (bsSpe (monBoosts hBefore)) == 6)
            else if knot then bounced (withoutAttract hAfter) === bounced hBefore
            else bounced hAfter === bounced hBefore
          holderSide b' === holderSide b0
          cover 20 "the bounced move changed the user or its side" landed
          -- (the move's PP is in the holder's Mon: a Pressure user must not take PP from the holder's slot of the bounced move)
          cover 3 "a Pressure user met a Magic Bounce holder that knows the bounced move" (hasAbilityByName dex b0 user "pressure" && any ((== msMove ms) . msMove) (SV.toList (monMoves (monOf b0 holder))))
    _ -> success

-- | A battle taken at random up to a decision point after some steps (slice 9 base).
someBattle :: Dex -> PropertyT IO Battle
someBattle dex = do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 1 60))
  evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))

-- | slice 10k. 'playouts' over teams heavy in the moves of the phase and the moves they meet (Stockpile, Swords Dance, Rain Dance, Electric Terrain, Substitute, Protect):
-- the invariants of 'checkBattle', and the covers that keep the generator reaching the moves.
tenKPlayouts :: Dex -> Property
tenKPlayouts dex = property $ do
  (t1, t2) <- forAll (genOneOffTeamsWith (tenKMoves ++ tenKMoves ++ ["shadowforce", "skyattack", "spitup", "swallow", "powerswap", "psychup", "topsyturvy", "stockpile", "stockpile", "stockpile", "swordsdance", "raindance", "electricterrain", "substitute", "protect", "willowisp", "tackle"]) dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 40 "a Pokemon used a move of the phase" (seenTenKAny seen > 0)
      cover 8 "a Pokemon used Spore, Sleep Powder, Sing or Hypnosis" (seenTenKSleep seen > 0)
      cover 5 "a Pokemon used Power Swap, Psych Up or Topsy-Turvy" (seenTenKStage seen > 0)
      cover 3 "a Pokemon used Spit Up or Swallow" (seenTenKStock seen > 0)
      cover 6 "a Pokemon used Shadow Force or Sky Attack" (seenTenKCharge seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10k. Showdown's stage moves (data/moves.ts 13787 powerswap, 14216 psychup, 19662 topsyturvy) on a user and a target with any stages: Power Swap sets the user's
-- Attack and Special Attack stages to the target's and the target's to the user's, nothing else; Psych Up gives the user every stage of the target and its Focus Energy
-- (the user's own goes first); Topsy-Turvy negates every stage of the target and fails when all are 0. Each does something otherwise.
stageMoves :: Dex -> Property
stageMoves dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  name <- forAll (Gen.element ["powerswap", "psychup", "topsyturvy"])
  let stage = Gen.frequency [(2, pure 0), (3, Gen.int (Range.linear (-6) 6))]
      genBoosts = Boosts <$> stage <*> stage <*> stage <*> stage <*> stage <*> stage <*> stage
  ub <- forAll genBoosts
  tb <- forAll genBoosts
  userFocus <- forAll Gen.bool
  targetFocus <- forAll Gen.bool
  let user = activeActor who b0
      target = activeActor (if who == P1 then P2 else P1) b0
      mv = fromMaybe (error (T.unpack name ++ " is not in the dex")) (V.find ((== name) . mvId) (dxMoves dex))
      setUp a bs focus bb =
        let bb1 = modifyMon a (\x -> x {monBoosts = bs, monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CFocusEnergy) (monVolatiles x)}) bb
         in if focus then snd (fst (runCounter (runEng dex (addVolatile dex a CFocusEnergy) bb1))) else bb1
      b1 = setUp target tb targetFocus (setUp user ub userFocus b0) {bQueue = SV.empty}
      (((res, _), b')) = fst (runCounter (runEng dex (moveOwnHit dex user target mv) b1))
      before a = monOf b1 a
      after a = monOf b' a
      focused a bb = hasVolatileId' CFocusEnergy (monOf bb a)
      hasVolatileId' c x = SV.any (\(Volatile i _) -> i == fromEnum c) (monVolatiles x)
  case name of
    "powerswap" -> do
      res === HitOk
      monBoosts (after user) === (monBoosts (before user)) {bsAtk = bsAtk (monBoosts (before target)), bsSpa = bsSpa (monBoosts (before target))}
      monBoosts (after target) === (monBoosts (before target)) {bsAtk = bsAtk (monBoosts (before user)), bsSpa = bsSpa (monBoosts (before user))}
    "psychup" -> do
      res === HitOk
      monBoosts (after user) === monBoosts (before target)
      monBoosts (after target) === monBoosts (before target)
      focused user b' === (focused target b1 && monHp (before user) > 0) -- addVolatile needs HP (pokemon.ts 2002: `!this.hp && !status.affectsFainted`)
      focused target b' === focused target b1
    _ -> do
      let bs = monBoosts (before target)
          neg = Boosts (negate (bsAtk bs)) (negate (bsDef bs)) (negate (bsSpa bs)) (negate (bsSpd bs)) (negate (bsSpe bs)) (negate (bsAccuracy bs)) (negate (bsEvasion bs))
      (res == HitFail) === (bs == noBoosts)
      monBoosts (after target) === (if bs == noBoosts then bs else neg)
      monBoosts (after user) === monBoosts (before user)

-- | slice 10k. The power callbacks: Reversal (data/moves.ts 15082: `max(floor(hp * 48 / maxhp), 1)` picks 200, 150, 100, 80, 40 or 20 by falling brackets, so the power
-- never rises with the HP, and is 20 at full HP and 200 at 1 HP of a Pokemon with 25 HP or more), Last Respects (10098: `50 + 50 * totalFainted`), Spit Up (17669: 100 per
-- layer), Triple Kick (20044: `10 * move.hit`); and Metal Burst's damage (11665: `(lastDamagedBy.damage * 1.5) || 1`, floored by `clampIntRange`; 0 with no damage on record).
powerCallbacks :: Dex -> Property
powerCallbacks dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  fainted <- forAll (Gen.int (Range.linear 0 100))
  layers <- forAll (Gen.int (Range.linear 1 3))
  hit <- forAll (Gen.int (Range.linear 1 3))
  dealt <- forAll (Gen.int (Range.linear 0 700))
  let user = activeActor who b0
      target = activeActor (if who == P1 then P2 else P1) b0
      Actor up _ = user
      maxhp = monMaxHp (monOf b0 user)
      mvOf name = fromMaybe (error (T.unpack name ++ " is not in the dex")) (V.find ((== name) . mvId) (dxMoves dex))
      powerAt bb mvd = case fst (runCounter (runEng dex (basePowerCallback dex user target mvd) bb)) of ((p, _), _) -> p
      withHp h = modifyMon user (\x -> x {monHp = h})
      reversalAt h = powerAt (withHp h b0) (mvOf "reversal")
  h1 <- forAll (Gen.int (Range.linear 1 maxhp))
  h2 <- forAll (Gen.int (Range.linear 1 maxhp))
  assert (reversalAt h1 `elem` [200, 150, 100, 80, 40, 20 :: Int])
  assert (if h1 <= h2 then reversalAt h1 >= reversalAt h2 else reversalAt h2 >= reversalAt h1)
  reversalAt maxhp === 20
  if maxhp >= 25 then reversalAt 1 === 200 else success
  let bs = modifySide up (\sd -> sd {sTotalFainted = fainted}) b0
  powerAt bs (mvOf "lastrespects") === 50 + 50 * fainted
  let stocked = modifyMon user (\x -> x {monVolatiles = SV.snoc (SV.filter (\(Volatile i _) -> i /= fromEnum CStockpile) (monVolatiles x)) (Volatile (fromEnum CStockpile) (noEffectState {esA = layers}))}) b0
  powerAt stocked (mvOf "spitup") === 100 * layers
  powerAt b0 ((mvOf "triplekick") {mvHit = hit}) === 10 * hit
  -- Metal Burst: with one damaging hit on record, then none
  let attacker = Attacker {atSource = target, atDamage = dealt, atNumeric = True, atThisTurn = True, atMove = 0, atSlot = if up == P1 then P2 else P1, atPhysical = True}
      withHit = modifyMon user (modTurn (\tn -> tn {mtAttackedBy = SV.singleton attacker})) b0
      without = modifyMon user (modTurn (\tn -> tn {mtAttackedBy = SV.empty})) b0
      damageOf bb = fst (runCounter (runEng dex (damageCallback (mvOf "metalburst") user target) bb))
      expected = if dealt == 0 then 1 else floor (fromIntegral dealt * (3 / 2 :: Rational) :: Rational) :: Int
  fst (damageOf withHit) === Just expected
  fst (damageOf without) === Just 0

-- | slice 10k. Spite (data/moves.ts 17646): `target.deductPP(lastMove.id, 4)` takes 4 PP from the slot of the target's last move, down to 0 at most, and marks the slot used before
-- it tests the PP (pokemon.ts 909-923); no last move, no slot or no PP fails the move. No other slot changes.
spiteHolds :: Dex -> Property
spiteHolds dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  let user = activeActor who b0
      target = activeActor (if who == P1 then P2 else P1) b0
      slots = SV.toList (monMoves (monOf b0 target))
  lastIx <- forAll (Gen.element (-1 : map msMove slots))
  pps <- forAll (Gen.list (Range.singleton (length slots)) (Gen.int (Range.linear 0 40)))
  let b1 = modifyMon target (\x -> x {monLastMove = lastIx, monMoves = SV.fromList [ms {msPP = pp, msUsed = False} | (ms, pp) <- zip slots pps]}) b0
      mv = fromMaybe (error "spite is not in the dex") (V.find ((== "spite") . mvId) (dxMoves dex))
      (((res, _), b')) = fst (runCounter (runEng dex (moveOwnHit dex user target mv) b1))
      slotsBefore = SV.toList (monMoves (monOf b1 target))
      slotsAfter = SV.toList (monMoves (monOf b' target))
      -- the first slot of the move: Showdown's getMoveData finds the first by id
      hitIx = case [i | (i, ms) <- zip [0 :: Int ..] slotsBefore, msMove ms == lastIx] of (i : _) | lastIx >= 0 -> Just i; _ -> Nothing
  case hitIx of
    Nothing -> do
      res === HitFail
      slotsAfter === slotsBefore
    Just i -> do
      let ms = slotsBefore !! i
      (res == HitOk) === (msPP ms > 0)
      slotsAfter === [if j == i then x {msUsed = True, msPP = max 0 (msPP x - 4)} else x | (j, x) <- zip [0 ..] slotsBefore]

-- | Trapping and hard locks in the request (slice 9 base; pokemon.ts 1104-1170 and record.js's @legalChoices@). The base has no state that is
-- trapped or locked, so the test sets them: a trapped Pokemon at a move request keeps its moves and loses its switches, and only it; a Pokemon
-- holding a lock volatile is offered @move 1@ alone (no Tera, no switch); a forced-switch request is the same either way.
trapAndLock :: Dex -> Property
trapAndLock dex = property $ do
  b0 <- someBattle dex
  -- slice 10g: the side is drawn among those whose active Pokemon is neither trapped nor hard-locked (see below); the trapping entries of the phase put one or both in the
  -- discarded group often (Shadow Tag, Arena Trap, Magnet Pull and the trapped volatile), so drawing the side first and discarding gave up after 100 discards
  let freeSides = [p | p <- [P1, P2], not (monTrapped (monOf b0 (activeActor p b0)) || hardLocked (monOf b0 (activeActor p b0)))]
  if null freeSides then discard else pure ()
  who <- forAll (Gen.element freeSides)
  let a = activeActor who b0
      isSwitch c = case c of Switch _ -> True; _ -> False
      trapped = modifyMon a (\m -> m {monTrapped = True}) b0
      locked = modifyMon a (\m -> m {monVolatiles = SV.snoc (monVolatiles m) (Volatile (fromEnum CLockedMove) noEffectState)}) b0
  -- slice 9d: a Pokemon that is already trapped or hard-locked (it used Outrage, Hyper Beam or a charge move: the base had none) is left out; its
  -- request is the one the property compares the others with, and the base's premise of a request with neither does not hold for it
  if monTrapped (monOf b0 a) || hardLocked (monOf b0 a) then discard else pure ()
  case request b0 of
    Awaiting MoveRequest True True -> do
      legalChoices trapped who === filter (not . isSwitch) (legalChoices b0 who)
      legalChoices trapped (other who) === legalChoices b0 (other who)
      legalChoices locked who === [Move 1]
      legalChoices locked (other who) === legalChoices b0 (other who)
    Awaiting SwitchRequest _ _ -> do
      legalChoices trapped who === legalChoices b0 who
      legalChoices locked who === legalChoices b0 who
    _ -> success

-- | @battle.heal@ with no @TryHeal@ listener (slice 9 base; battle.ts 2277-2319): a Pokemon in play below its maximum HP restores
-- @min amount (max - hp)@ and the call is true, a Pokemon that is not, or is at full HP, or a heal of 0 changes nothing and is false; the rest of the
-- battle is untouched and nothing is drawn.
healPath :: Dex -> Property
healPath dex = property $ do
  b00 <- someBattle dex
  who <- forAll Gen.enumBounded
  let a = activeActor who b00
      m0 = monOf b00 a
  hp <- forAll (Gen.int (Range.linear 0 (monMaxHp m0)))
  amount <- forAll (Gen.int (Range.linear 0 (2 * monMaxHp m0)))
  -- (no TryHeal listener: a played battle may hold a Heal Block, whose onTryHeal fails every heal, moves.ts 8279)
  let b = refreshHeard dex $ modifyMon a (\x -> (if monFainted x then x else x {monHp = hp}) {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CHealBlock) (monVolatiles x)}) b00
      m = monOf b a
      can = monHp m > 0 && monActive m && monHp m < monMaxHp m && amount > 0
      expected = if can then modifyMon a (\x -> x {monHp = min (monMaxHp x) (monHp x + amount)}) b else b
      (((ok, b'), draws)) = runCounter (runEng dex (battleHeal dex a Nothing Nothing Nothing amount) b)
  ok === can
  b' === expected
  draws === 0

-- | The Endless Battle Clause (slice 9 base; battle.ts 1820-1918). The test gives it a turn, the per-side staleness and trapped flags
-- and a random staleness on the Pokemon of both sides, and holds it to the rule: through turn 100 nothing happens; past turn 1000 it
-- is a tie; between, it ends the battle exactly when all sides are stale, one externally, and a side cannot switch (trapped, or with no
-- Pokemon that is neither fainted nor stale). A winner is only the foe of the one side whose team started with the means to cycle a restorative berry: some
-- Pokemon of it, in team order, has the berry as the set's item and itself or an earlier one has Harvest, Pickup or Recycle; both sides with the means, or neither, is a tie.
-- A played battle's teams almost never have them, so the test writes them in: each side gets a plan (no means; berry and cycler on one Pokemon; cycler then berry; berry then
-- cycler, which is no means; a berry alone; a cycler alone), and the covers say that every outcome is reached.
endlessClause :: Dex -> Property
endlessClause dex = property $ do
  b00 <- someBattle dex
  plans <- forAll ((,) <$> Gen.element [0 .. 5 :: Int] <*> Gen.element [0 .. 5 :: Int])
  -- how each side's cycler cycles: 0 by Harvest; 1 by Recycle in its set and in its current move slots; 2 by Recycle in its set only (the current slots,
  -- as after Transform or Sketch, lack it); 3 by nothing (Recycle only in the current slots, not in the set)
  modes <- forAll ((,) <$> Gen.element [0 .. 3 :: Int] <*> Gen.element [0 .. 3 :: Int])
  let ixOf m n = fromMaybe 0 (M.lookup n (m dex))
      recycleIx = ixOf dxMoveIx "recycle"
      noRecycle = filter (/= recycleIx)
      berryIx = ixOf dxItemIx "sitrusberry"
      cyclerIx = ixOf dxAbilityIx "harvest"
      plainIx = ixOf dxAbilityIx "pressure"
      -- (berry position, cycler position) in the team order; Nothing for none
      positions plan = case plan of
        1 -> (Just 0, Just 0)
        2 -> (Just 1, Just 0)
        3 -> (Just 0, Just 1)
        4 -> (Just 0, Nothing)
        5 -> (Nothing, Just 0)
        _ -> (Nothing, Nothing)
      plant bb (p, plan, mode) =
        let side = sideOf p bb
            slots = U.toList (sSlots side)
            at k = case drop k slots of o : _ -> Just o; [] -> Nothing
            (berryAt, cyclerAt) = positions plan
            berryOrig = berryAt >>= at
            cyclerOrig = cyclerAt >>= at
            items = U.imap (\o _ -> if Just o == berryOrig then berryIx else noItem) (sSetItems side)
            withItems = modifySide p (\sd -> sd {sSetItems = items}) bb
            isCycler o = Just o == cyclerOrig
            -- the set's moves and the current slots, written from the plan: Recycle appears only where the mode puts it
            setMoves o = noRecycle (U.toList (spMoves (sSetSpreads side SV.! o))) ++ [recycleIx | isCycler o, mode `elem` [1, 2]]
            slotsOf o m = SV.filter ((/= recycleIx) . msMove) (monMoves m) <> SV.fromList [MoveSlot recycleIx 16 16 False False | isCycler o, mode `elem` [1, 3]]
            withSpreads = modifySide p (\sd -> sd {sSetSpreads = SV.imap (\o sp -> sp {spMoves = U.fromList (setMoves o)}) (sSetSpreads sd)}) withItems
        in foldl (\acc o -> modifyMon (Actor p o) (\m -> m {monSetAbility = if isCycler o && mode == 0 then cyclerIx else plainIx, monMoves = slotsOf o m}) acc) withSpreads slots
      b0 = foldl plant b00 [(P1, fst plans, fst modes), (P2, snd plans, snd modes)]
  -- (the turns on either side of each rule of the warnings, battle.ts 1863-1870: every 100 from 500, every 10 from 900, every turn from 990; and of the limit)
  turn <- forAll (Gen.element [1, 100, 101, 300, 499, 500, 501, 600, 899, 900, 901, 910, 989, 990, 999, 1000, 1001])
  trapped <- forAll (Gen.list (Range.singleton 2) Gen.bool)
  -- (the stalest sides are the likeliest, so that the clause triggers in a good share of the cases)
  stale <- forAll (Gen.list (Range.singleton 2) (Gen.frequency [(1, pure StaleNone), (2, pure StaleInternal), (3, pure StaleExternal)]))
  marks <- forAll (Gen.list (Range.linear 0 12) (Gen.element [StaleNone, StaleInternal, StaleExternal]))
  let withMarks = foldl (\bb (p, o, st) -> modifyMon (Actor p o) (modTurn (\t -> t {mtStaleness = st})) bb) b0
        [(p, o, st) | ((p, o), st) <- zip [(p', o') | o' <- [0 .. 5], p' <- [P1, P2], o' < SV.length (sMons (sideOf p' b0))] marks]
      b = withMarks {bTurn = turn, bResult = Ongoing}
      sideMons p = SV.toList (sMons (sideOf p b))
      canSwitch' (p, tr) = not tr && any (\m -> not (monFainted m) && monStaleness m == StaleNone && not (monVolatileStaleness m)) (sideMons p)
      triggers = turn > 100 && turn <= 1000 && all (/= StaleNone) stale && StaleExternal `elem` stale && not (all canSwitch' (zip [P1, P2] trapped))
      ended = turn > 1000 || triggers
      (r, b') = fst (runCounter (runEng dex (endlessBattleClause dex trapped stale) b)) -- (a win logs, so the clause needs the log class)
  r === ended
  (bResult b' /= Ongoing) === ended
  if turn > 1000 then bResult b' === Tied else success
  case bResult b' of
    Won _ -> assert (any hasBerry (U.toList (sSetItems (sideOf P1 b)) ++ U.toList (sSetItems (sideOf P2 b))))
    _ -> success
  -- the lines it adds (battle.ts 1857-1870, 1910-1917): the turn limit's `message` once past turn 1000; the `bigerror` warning on the turns that have one, up to turn 1000; the berry-cycling
  -- `-message` naming the loser, and only for a battle that the clause ended by a win for the loser's foe (a tie by the clause names no loser)
  let ((_, msgsRaw), _) = runSample (mkSMGen 0) (runLogged (const 0) (runEng dex (endlessBattleClause dex trapped stale) b))
      msgs = msgsRaw
      warns = [() | MServer "bigerror" _ <- msgs]
      limit = [() | MServer "message" _ <- msgs]
      cycles = [p | MBerryCycling p <- msgs]
      warnTurn = turn > 100 && turn <= 1000 && ((turn >= 500 && turn `mod` 100 == 0) || (turn >= 900 && turn `mod` 10 == 0) || turn >= 990)
      losers = losersOf b
  length warns === (if warnTurn then 1 else 0)
  length limit === (if turn > 1000 then 1 else 0)
  let clauseEnd = triggers
      thatLoses p = p `elem` losers
      planOf p = if p == P1 then fst plans else snd plans
  cover 5 "the clause ended a battle with a win for the foe of the one side that had the means" (clauseEnd && (case losers of [l] -> bResult b' == Won (other l); _ -> False))
  cover 5 "the clause tied a battle in which neither side had the means" (clauseEnd && null losers && bResult b' == Tied)
  cover 1 "the clause tied a battle in which both sides had the means" (clauseEnd && length losers == 2 && bResult b' == Tied)
  -- a side that loses only because its set has Recycle which its current slots lack, and one that does not lose though its current slots have a Recycle its set lacks
  let hasCycler p = (if p == P1 then fst plans else snd plans) `elem` [1, 2, 3]
      modeOf p = if p == P1 then fst modes else snd modes
      losesBy p md = clauseEnd && p `elem` losers && modeOf p == md && hasCycler p
  cover 3 "the clause counted Recycle in the set although the current slots lack it" (or [losesBy p 2 | p <- [P1, P2]])
  cover 3 "the clause ignored Recycle in the current slots that the set lacks" (clauseEnd && or [modeOf p == 3 && hasCycler p && p `notElem` losers | p <- [P1, P2]])
  cover 1 "a side whose berry comes before its cycler did not lose" (clauseEnd && or [planOf p == 3 && not (thatLoses p) && SV.length (sMons (sideOf p b)) > 1 | p <- [P1, P2]])
  case bResult b' of
    Won w | turn <= 1000 -> cycles === [Just (other w)] >> losers === [other w]
    -- a tie by the clause has the shared `-message` exactly when both sides' teams have the means (battle.ts 1912-1914), and none when neither has (a win has one loser)
    Tied | turn <= 1000 -> cycles === [Nothing | length losers == 2]
    _ -> cycles === []
  where
    -- the sides whose teams started with the means to cycle a restorative berry (battle.ts 1888-1903): some Pokemon of the team, in order, has the berry as its set's
    -- item and itself or an earlier one has Harvest, Pickup or Recycle
    losersOf b = [p | p <- [P1, P2], let team = [(itemId dex (sSetItems (sideOf p b) U.! o), cycling b p o (monOf b (Actor p o))) | o <- U.toList (sSlots (sideOf p b))]
                    , or [hasBerry' it | (k, (it, _)) <- zip [0 :: Int ..] team, any snd (take (k + 1) team)]]
    cycling b p o m = abilityId dex (monSetAbility m) `elem` ["harvest", "pickup"] || any ((== "recycle") . mvId . moveData dex) (U.toList (spMoves (sSetSpreads (sideOf p b) SV.! o)))
    hasBerry' n = n `elem` ["leppaberry", "aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "sitrusberry", "wikiberry", "oranberry"]
    hasBerry i = itemId dex i `elem` ["leppaberry", "aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "sitrusberry", "wikiberry", "oranberry"]

-- | Sucker Punch and Thunderclap (slice 7d). The move's @onTry@ reads only the target's queued @move@ actions (@queue.willMove@), so the
-- result of 'moveTry' is the same whatever else the queue holds: the user's own actions, the target's switch or Terastallization, a
-- residual. And a move that fails there stops before the accuracy roll: running it makes no accuracy, crit or damage draw (only the speed-tie shuffles of the events before Try), and no HP changes, on either side.
punchMoves :: Dex -> Property
punchMoves dex = property $ do
  (t1, t2) <- forAll (genPivotTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  name <- forAll (Gen.element ["suckerpunch", "thunderclap" :: T.Text])
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      ix = fromMaybe (-1) (M.lookup name (dxMoveIx dex))
      mv = dxMoves dex V.! ix
      act k a arg = Action {acKind = k, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Just a, acArg = arg, acPranksterBoosted = False, acFractional = 0, acSource = -1}
      nMoves = SV.length (monMoves (monOf b0 target))
  case request b0 of
    Finished _ -> success
    Awaiting {} | not (monActive (monOf b0 user) && monActive (monOf b0 target) && monHp (monOf b0 user) > 0 && monHp (monOf b0 target) > 0) -> success
    Awaiting {} -> do
      -- the actions that count (the target's moves, possibly Struggle) and the ones that must not
      relevant <- forAll (Gen.list (Range.linear 0 2) (act KMove target <$> Gen.int (Range.linear (-1) (nMoves - 1))))
      noise <- forAll (Gen.list (Range.linear 0 4) (Gen.choice
        [ act KMove user <$> Gen.int (Range.linear 0 3)
        , act KSwitch target <$> Gen.int (Range.linear 0 5)
        , pure (act KTerastallize target 0)
        , pure (act KResidual target 0)
        ]))
      interleaved <- forAll (Gen.shuffle (relevant ++ noise))
      let clean m = m {monStatus = StatusNone, monVolatiles = SV.empty}
          withQueue q = (modifyMon user (\m -> (clean m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b0) {bQueue = SV.fromList q}
          bA = withQueue interleaved
          bB = withQueue [a | a <- interleaved, acKind a == KMove, acActor a == Just target]
          tryOf bb = fst (runCounter (evalEng dex (moveTry dex user target mv) bb))
      tryOf bA === tryOf bB
      cover 10 "onTry fails" (not (tryOf bA))
      cover 10 "onTry passes" (tryOf bA)
      if tryOf bA
        then success
        else do
          let (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat bA) dex user 0) bA)
          -- (speed-tie shuffles of the events before Try (BeforeMove, ModifyMove ...) are draws of a few values; the accuracy roll, the
          -- crit roll and the damage roll, random(100), random(24) and random(16), are never made)
          footnote (show draws)
          assert (all (\(lo, hi) -> hi - lo < 16) draws)
          monHp (monOf b' user) === monHp (monOf bA user)
          monHp (monOf b' target) === monHp (monOf bA target)

-- | The damage abilities of slice 8b (Multiscale, Sharpness, Tinted Lens, Guts, Transistor, Sniper, Heatproof, Purifying Salt, Water Bubble, Flash
-- Fire, Supreme Overlord, Vessel of Ruin, Unaware), through 'getDamage' on a state from a random playout: the two Pokemon in play lose their
-- abilities, items, statuses and volatiles, get random stages, and a random damaging move is used with the same draws in every variant. Each
-- ability then joins one Pokemon, and the damage is compared with the damage without it. The invariants are the sign of each ability's
-- modifier (every modifier is a chain of factors at or above 1, or at or below 1, and the damage formula is monotone in them), and that the hits an
-- ability does not name come out unchanged:
--
-- * Multiscale halves a hit on a full-HP holder and leaves one on a holder below full alone; Heatproof, Purifying Salt and Water Bubble only lower
--   the hits of their type (Fire, Ghost, Fire) and Vessel of Ruin a Special hit; Sharpness, Tinted Lens, Transistor, Sniper, Water Bubble's Water
--   boost, Flash Fire's boost and Supreme Overlord only raise a slicing move, a resisted hit, an Electric move, any hit, a Water move, a Fire move
--   and any hit (Guts: a Physical hit by a statused holder, and nothing else);
-- * Supreme Overlord's damage does not fall as the fallen count rises, and is the plain damage with no count;
-- * two Vessel of Ruin holders, or one attacking, leave the damage as it is;
-- * Unaware on the target gives the damage of an attacker whose Attack, Defense and Special Attack stages are 0, and on the user the damage against
--   a target whose Defense and Special Defense stages are 0.
damageAbilities :: Dex -> Property
damageAbilities dex = property $ do
  (t1, t2) <- forAll (genTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  moveIx <- forAll (Gen.element damaging)
  draws <- forAll (Gen.list (Range.singleton 8) (Gen.int (Range.linear 0 1000)))
  boostsU <- forAll genBoosts
  boostsT <- forAll genBoosts
  status <- forAll (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz])
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let user = activeActor who b0
      target = activeActor (other who) b0
      mv = dxMoves dex V.! moveIx
      ix name = fromMaybe (-1) (M.lookup name (dxAbilityIx dex))
      clean m = m {monAbility = ix "noability", monAbilityState = noEffectState, monItem = noItem, monItemState = noEffectState, monStatus = StatusNone, monStatusState = noEffectState, monVolatiles = SV.empty}
      base = modifyMon target (\m -> (clean m) {monBoosts = boostsT}) (modifyMon user (\m -> (clean m) {monBoosts = boostsU}) b0)
      -- the damage of a state, with the move in use set as the move loop does
      dmg st = (\(d, _, _) -> d) (fst (runTape draws (evalEng dex (getDamage (bFormat st) dex user target mv) st {bActiveMove = Just (MoveInUse user False (-1) False False noType)})))
      with a name = modifyMon a (\m -> m {monAbility = ix name})
      -- the target at full HP, and one below it (when it has an HP to lose)
      full = modifyMon target (\m -> m {monHp = monMaxHp m})
      below = modifyMon target (\m -> m {monHp = max 1 (monMaxHp m - 1)})
      statused = modifyMon user (\m -> m {monStatus = status})
      tm = moveTypeMod dex mv (monOf base target)
      isT t = typeIsNamed dex (mvType mv) t
      physical = mvPhysical mv
      rule = mvRule mv
      -- an ability on one Pokemon: the damage is at or above, or at or below, the damage without it
      -- (a damage of 32768 or more may have wrapped: `finalModify` truncates to 16 bits, `tr(baseDamage, 16)`, battle-actions.ts 1899 and 1917, so one that went past 65535 comes out
      -- small while the same hit with a halving ability does not, and the comparison of the two says nothing)
      -- (slice 10z: and the unwrapped damage can pass 65535 while its wrapped value stays small: an offensive stage of +5 or more against a defensive one of -5 or less, 12 times the stat
      -- ratio or more, so that a Sniper critical hit (1.5 times) of 91288 comes out as 25752 -> 5860: the same truncation, `tr(baseDamage, 16)`, battle-actions.ts 1899, 1917)
      extremeStages = max (bsAtk boostsU) (bsSpa boostsU) >= 5 && min (bsDef boostsT) (bsSpd boostsT) <= -5
      -- (and one ability can move the unwrapped damage by more than a factor of two: Guts on a burned holder is 3 times, the Attack at 1.5 times and the burn's halving
      -- gone, so 23570 becomes 70710 and comes out as 5168; so a damage of a quarter of 65536 or more, on either side, may have wrapped on the other)
      wrapRisk d0 d1 = d0 >= 16384 || d1 >= 16384 || extremeStages
      atLeast st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> assert (d1 >= d0 || wrapRisk d0 d1)
      atMost st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> assert (d1 <= d0 || wrapRisk d0 d1)
      same st a name = let (d0, d1) = (dmg st, dmg (with a name st)) in footnote (T.unpack name ++ ": " ++ show d0 ++ " -> " ++ show d1) >> d1 === d0
      -- for each: the hits it names move the damage one way, the others leave it alone
      only cond dir st a name = if cond then dir st a name else same st a name
  case request b0 of
    Finished _ -> success
    Awaiting {} | user == target || not (all (\a -> monActive (monOf b0 a) && monHp (monOf b0 a) > 0) [user, target]) -> success
    Awaiting {} -> do
      -- Multiscale
      only True atMost (full base) target "multiscale"
      if monMaxHp (monOf base target) > 1 then same (below base) target "multiscale" else success
      cover 5 "Multiscale lowered the damage of a hit on a full-HP holder" (dmg (with target "multiscale" (full base)) < dmg (full base))
      -- the plain modifiers by the hit they name
      only (mrSlicing rule) atLeast base user "sharpness"
      only (tm < 0) atLeast base user "tintedlens"
      only (isT "Electric") atLeast base user "transistor"
      atLeast base user "sniper"
      only (isT "Fire") atMost base target "heatproof"
      only (isT "Ghost") atMost base target "purifyingsalt"
      only (isT "Fire") atMost base target "waterbubble"
      only (isT "Water") atLeast base user "waterbubble"
      -- Guts: a Physical hit by a holder with a status; a Special hit, and a holder with none, are as without it
      only (physical && status /= StatusNone) atLeast (statused base) user "guts"
      -- Flash Fire's volatile, on a holder of the ability
      let lit = modifyMon user (\m -> m {monVolatiles = SV.singleton (Volatile (fromEnum CFlashFire) noEffectState)})
      only (isT "Fire") atLeast (lit base) user "flashfire"
      -- Supreme Overlord: no count, or each count from 1 to 5; the damage never falls as the count rises
      let overlord k = modifyMon user (\m -> m {monAbility = ix "supremeoverlord", monAbilityState = noEffectState {esA = k}}) base
          byCount = map (dmg . overlord) [1 .. 5]
      dmg (overlord (-1)) === dmg base
      assert ((and (zipWith (<=) byCount (drop 1 byCount)) && all (>= dmg base) byCount) || wrapRisk (dmg base) (maximum byCount))
      cover 5 "Supreme Overlord raised the damage" (last byCount > dmg base)
      -- Vessel of Ruin: a Special hit on a holder is lowered; a Physical hit is not; a holder that attacks, or two holders, change nothing
      only (not physical) atMost base target "vesselofruin"
      same base user "vesselofruin"
      -- (two holders with the same speed tie in the handler sort, which draws: the draws that follow then differ, as in Showdown)
      if monSpeed (monOf base user) /= monSpeed (monOf base target)
        then dmg (with user "vesselofruin" (with target "vesselofruin" base)) === dmg base else success
      -- Unaware equals the stages it ignores: the target's, the Attack, Defense and Special Attack of the user (and the Attack of the target for
      -- Foul Play, whose Attack is the target's); the user's, the Defense and Special Defense of the target
      let zeroU m = m {monBoosts = (monBoosts m) {bsAtk = 0, bsDef = 0, bsSpa = 0}}
          zeroT m = m {monBoosts = (monBoosts m) {bsDef = 0, bsSpd = 0}}
          zeroTAtk m = m {monBoosts = (monBoosts m) {bsAtk = 0}}
          ignoredByTarget = modifyMon user zeroU (if mrOverrideOffensivePokemon rule then modifyMon target zeroTAtk base else base)
          ignoredByUser = modifyMon target zeroT base
      -- (a base-power callback may read the stages themselves, as Stored Power counts the user's positive ones; Unaware leaves those alone)
      if moveSpec mv POwn EvBasePowerCallback == Nothing
        then dmg (with target "unaware" base) === dmg ignoredByTarget >> dmg (with user "unaware" base) === dmg ignoredByUser
        else success
      cover 5 "Unaware changed the damage of a hit against a boosted attacker" (dmg (with target "unaware" base) /= dmg base)
      cover 5 "Unaware changed the damage of a hit into a boosted target" (dmg (with user "unaware" base) /= dmg base)
  where
    -- the moves 'getDamage' computes the damage of: a damaging move with no fixed damage and no damage callback
    damaging =
      [ i
      | (i, m) <- zip [0 ..] (V.toList (dxMoves dex))
      , mvSupported m, mrDamaging (mvRule m), mrDamage (mvRule m) == Nothing, mvPower m > 0
      , moveSpec m POwn EvDamageCallback == Nothing
      ]
    genBoosts = Boosts <$> stage <*> stage <*> stage <*> stage <*> stage <*> stage <*> stage
    stage = Gen.int (Range.linear (-6) 6)
-- ---------------------------------------------------------------------------
-- slice 8c

-- | 'playouts' over 'genGuardTeams': every state and step is checked as in 'pivotPlayouts', and the teams reach the guard abilities at work
-- (the coverage statement fails the property if they stop doing so).
guardPlayouts :: Dex -> Property
guardPlayouts dex = property $ do
  (t1, t2) <- forAll (genGuardTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 1 "a Magic Guard holder went through a step with burn, poison or toxic" (seenGuarded seen > 0)
      cover 0.3 "a Water Absorb holder gained HP in a step" (seenAbsorbed seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | The state a slice 8c property starts from: a battle a few steps in, with a side's active Pokemon (the target) and its foe (the user) both
-- in play with HP.
reachedBattle :: Dex -> PropertyT IO (Maybe (Battle, Player))
reachedBattle dex = do
  (t1, t2) <- forAll (genPivotTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 40))
  who <- forAll Gen.enumBounded
  b0 <- evalEither (fst (runSample (mkSMGen seed) (startBattle dex t1 t2 >>= advanceWhile dex steps (const True))))
  let inPlay p = sHasActive (sideOf p b0) && monActive (monOf b0 (activeActor p b0)) && monHp (monOf b0 (activeActor p b0)) > 0
  pure (case request b0 of
    Awaiting {} | inPlay who && inPlay (other who) -> Just (b0, who)
    _ -> Nothing)

-- | The ability with this id, as 'monAbility' holds it.
abilityIx :: Dex -> T.Text -> Int
abilityIx dex name = fromMaybe (-1) (M.lookup name (dxAbilityIx dex))

-- | A Pokemon given an ability (as 'hasAbilityByName' reads it), with no volatile or item that has a Damage or TryHit handler.
withAbility :: Dex -> T.Text -> Mon -> Mon
withAbility dex name m = refreshMonHeard dex m {monAbility = abilityIx dex name, monBaseAbility = abilityIx dex name, monVolatiles = SV.empty, monItem = noItem}

-- | @spreadDamage@ (battle.ts 2107-2154), through 'damageMon': what a damage deals to a Pokemon with Magic Guard, Sturdy or Poison Heal
-- differs from what a Pokemon with no ability takes only where the ability's handler (data/abilities.ts) acts:
--
-- * Magic Guard: a damage whose effect is not a Move deals nothing (the event fails); a Move's damage is unchanged.
-- * Sturdy: a Move's damage of at least the HP, at full HP, leaves 1 HP; every other damage is unchanged.
-- * Poison Heal: a damage whose effect is psn or tox deals nothing and heals the holder (never lowers its HP, raises it when it was
--   below the maximum); every other damage is unchanged.
--
-- The effects are every kind of source the engine deals damage from.
damageGuards :: Dex -> Property
damageGuards dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    -- (slice 8 stack: a Neutralizing Gas holder on the foe suppresses the guard, and that is 8g's: such a battle is not tried)
    Just (b0, who) | abilityId dex (monAbility (monOf b0 (activeActor (other who) b0))) == "neutralizinggas" -> success
    Just (b0, who) -> do
      guardName <- forAll (Gen.frequency [(2, pure "magicguard"), (3, pure "sturdy"), (2, pure ("poisonheal" :: T.Text))])
      -- (a move's damage, and psn and tox, weigh more: they are the effects the three abilities act on)
      cause <- forAll (Gen.frequency [(4, pure (EffectKey EffMove 0)), (3, Gen.element (filter (`elem` [EffectKey EffStatus (fromEnum CPsn), EffectKey EffStatus (fromEnum CTox)]) (map fst causes))), (6, Gen.element (map fst causes))])
      full <- forAll Gen.bool
      hpFrac <- forAll (Gen.int (Range.linear 1 100))
      let target = activeActor who b0
          m0 = monOf b0 target
          hp0 = if full then monMaxHp m0 else max 1 (monMaxHp m0 * hpFrac `quot` 100)
      -- (the amount is drawn around the HP, so that it is sometimes less, sometimes exactly, sometimes more)
      amount <- forAll (Gen.frequency [(1, pure 0), (3, Gen.int (Range.linear 1 (max 1 hp0))), (2, pure hp0), (3, Gen.int (Range.linear hp0 (2 * hp0)))])
      let start name = modifyMon target (\m -> (withAbility dex name m) {monHp = hp0}) b0
          run name = let ((res, b'), _) = runCounter (runEng dex (damageMon dex target Nothing Nothing (Just cause) amount) (start name))
                      in (res, monHp (monOf b' target))
          (resG, hpG) = run guardName
          (resN, hpN) = run "noability"
          isMove = cause == EffectKey EffMove 0
          isPoison = cause `elem` [EffectKey EffStatus (fromEnum CPsn), EffectKey EffStatus (fromEnum CTox)]
          clamped = if amount == 0 then 0 else max 1 amount
          savesFromFull = isMove && hp0 == monMaxHp m0 && clamped >= hp0
      footnote ("cause " ++ show cause ++ ", amount " ++ show amount ++ ", hp " ++ show hp0 ++ "/" ++ show (monMaxHp m0) ++ ": " ++ show (resG, hpG) ++ " against " ++ show (resN, hpN))
      case guardName of
        "magicguard"
          | isMove -> (resG, hpG) === (resN, hpN)
          | otherwise -> hpG === hp0
        "sturdy"
          | savesFromFull -> hpG === 1
          | otherwise -> (resG, hpG) === (resN, hpN)
        _
          | isPoison -> do
              assert (hpG >= hp0)
              if hp0 < monMaxHp m0 then assert (hpG > hp0) else hpG === hp0
          | otherwise -> (resG, hpG) === (resN, hpN)
      cover 5 "Magic Guard met a damage that is not a move's" (guardName == "magicguard" && not isMove)
      cover 1 "Sturdy saved a full-HP holder" (guardName == "sturdy" && savesFromFull)
      cover 1 "Sturdy met a move's damage it does not change" (guardName == "sturdy" && isMove && not savesFromFull)
      cover 1 "Poison Heal met psn or tox damage below full HP" (guardName == "poisonheal" && isPoison && hp0 < monMaxHp m0)
      cover 5 "Poison Heal met another damage" (guardName == "poisonheal" && not isPoison)
  where
    item n = EffectKey EffItem (fromMaybe 0 (M.lookup n (dxItemIx dex)))
    field n = EffectKey EffSideCond (fromMaybe 0 (M.lookup n (dxFieldIx dex)))
    weather n = EffectKey EffWeather (fromMaybe 0 (M.lookup n (dxFieldIx dex)))
    causes =
      [ (EffectKey EffMove 0, "a move")
      , (EffectKey EffStatus (fromEnum CBrn), "burn")
      , (EffectKey EffStatus (fromEnum CPsn), "poison")
      , (EffectKey EffStatus (fromEnum CTox), "toxic")
      , (EffectKey EffRecoil 0, "recoil")
      , (item "lifeorb", "Life Orb")
      , (item "rockyhelmet", "Rocky Helmet")
      , (item "blacksludge", "Black Sludge")
      , (field "stealthrock", "Stealth Rock")
      , (field "spikes", "Spikes")
      , (weather "sandstorm", "sandstorm")
      , (EffectKey EffVolatile (fromEnum CSpikyShield), "Spiky Shield")
      ] :: [(EffectKey, T.Text)]

-- | The moves an immunity ability blocks (data/abilities.ts), on a single foe: Good as Gold a Status move, Water Absorb a Water move,
-- Sap Sipper a Grass move, Soundproof a sound move, Bulletproof a bullet move, Levitate a damaging Ground move that does not ignore immunity.
blockedBy :: Dex -> T.Text -> MoveData -> Bool
blockedBy dex ability mv = mvSupported mv && mrTarget (mvRule mv) == TargetFoe && case ability of
  "goodasgold" -> mvStatus mv
  "waterabsorb" -> typeIsNamed dex (mvType mv) "Water"
  "sapsipper" -> typeIsNamed dex (mvType mv) "Grass"
  "soundproof" -> mrSound (mvRule mv)
  "bulletproof" -> mrBullet (mvRule mv)
  "levitate" -> typeIsNamed dex (mvType mv) "Ground" && mrDamaging (mvRule mv) && not (mrIgnoreImmunity (mvRule mv))
  _ -> False

-- | An immunity ability stops a move at @TryHit@ (or, Levitate, at the type-immunity step), before the accuracy roll and every effect
-- of the move: the target is unchanged except for the HP Water Absorb heals and the Attack Sap Sipper raises, the user loses no HP
-- (no recoil, no Life Orb), and no draw at all is made, not even a speed-tie shuffle (the two sides each have one Pokemon in play).
immunityAbilities :: Dex -> Property
immunityAbilities dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      ability <- forAll (Gen.element ["goodasgold", "waterabsorb", "sapsipper", "soundproof", "bulletproof", "levitate" :: T.Text])
      let user = activeActor (other who) b0
          target = activeActor who b0
          -- (slice 9c: Curse by a user that is not a Ghost type is a move on itself (data/moves.ts 3277-3282), which Good as Gold lets through: `target !== source`)
          -- (Ivy Cudgel is Rock, Fire or Water for an Ogerpon forme with a mask, moves.ts ivycudgel `onModifyType` (by species name), so it is no Grass move for those users)
          userSp = speciesData dex (monSpecies (monOf b0 user))
          ivyChanges = spBaseSpecies userSp == "Ogerpon" && spId userSp /= "ogerpon"
          -- (slice 10h: Raging Bull is Fire for Tauros-Paldea-Blaze and Water for Tauros-Paldea-Aqua, moves.ts ragingbull `onModifyType` 14638-14652; Combat keeps Fighting)
          bullChanges = spId userSp `elem` ["taurospaldeablaze", "taurospaldeaaqua"]
          eligible = [(i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), blockedBy dex ability mv, mvId mv /= "curse" || hasTypeNamed dex "Ghost" (monOf b0 user), mvId mv /= "ivycudgel" || not ivyChanges, mvId mv /= "ragingbull" || not bullChanges]
      (ix, mv) <- forAll (Gen.element eligible)
      let -- (slice 10g: the user has no volatiles: a confused or infatuated one has draws and a self-hit of its own before the move runs, conditions.ts confusion and attract onBeforeMove)
          clean m = (withAbility dex "noability" m) {monStatus = StatusNone, monVolatiles = SV.empty}
          b1 = modifyMon target (withAbility dex ability) (modifyMon user (\m -> (clean m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b0) {bQueue = SV.empty}
          (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat b1) dex user 0) b1)
          t0 = monOf b1 target
          t1 = monOf b' target
          atk m = boostOf BAtk (monBoosts m)
          sameButHp x y = x {monHp = 0} == y {monHp = 0}
          -- (slice 9 base: a boost that lands also sets `statsRaisedThisTurn`)
          sameButHpAtk x y = norm x == norm y
          norm x = modTurn (\t -> t {mtStatsRaisedThisTurn = False}) x {monHp = 0, monBoosts = setBoostOf BAtk 0 (monBoosts x)}
      footnote (T.unpack (mvId mv) ++ " into " ++ T.unpack ability ++ ", draws " ++ show draws)
      -- (a Levitate holder that Gravity, Ingrain or Smack Down grounds is hit: the move draws and may hurt its user, pokemon.ts 2170-2173)
      let grounded = ability == "levitate" && isGrounded dex b1 target
      if grounded then success else draws === []
      if grounded then success else monHp (monOf b' user) === monHp (monOf b1 user)
      case ability of
        "waterabsorb" -> assert (sameButHp t0 t1 && monHp t1 >= monHp t0)
        "sapsipper" -> assert (sameButHpAtk t0 t1 && monHp t1 == monHp t0 && atk t1 >= atk t0 && atk t1 <= atk t0 + 1)
        -- (a Levitate holder that Gravity, Ingrain or Smack Down grounds takes a Ground move, pokemon.ts 2170-2173, which the played battle can have set up; any other is untouched)
        "levitate" -> assert (grounded || t0 == t1)
        _ -> assert (t0 == t1)
      cover 5 "Good as Gold blocked a status move" (ability == "goodasgold")
      cover 5 "Water Absorb blocked a Water move" (ability == "waterabsorb")
      cover 5 "Sap Sipper blocked a Grass move" (ability == "sapsipper")
      cover 5 "Soundproof blocked a sound move" (ability == "soundproof")
      cover 5 "Bulletproof blocked a bullet move" (ability == "bulletproof")
      cover 5 "Levitate blocked a Ground move" (ability == "levitate" && not grounded)

-- | Shell Armor cancels a critical hit after the roll (battle-actions.ts 1704-1706), so the draws are the same and the damage never greater.
-- With every draw 0 the crit roll succeeds for a move that has one, so the Pokemon with no ability takes the critical hit.
shellArmor :: Dex -> Property
shellArmor dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let user = activeActor (other who) b0
          target = activeActor who b0
          eligible = [ (i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), mvSupported mv, mrDamaging (mvRule mv), mrTarget (mvRule mv) == TargetFoe
                     , mrDamage (mvRule mv) == Nothing, mvCritRatio mv >= 1 ]
      (ix, mv) <- forAll (Gen.element eligible)
      let -- (slice 10g: the user has no volatiles: a confused or infatuated one has draws and a self-hit of its own before the move runs, conditions.ts confusion and attract onBeforeMove)
          clean m = (withAbility dex "noability" m) {monStatus = StatusNone, monVolatiles = SV.empty}
          prepared name = modifyMon target (\m -> (withAbility dex name m) {monHp = monMaxHp m}) (modifyMon user (\m -> (clean m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b0) {bQueue = SV.empty}
          run name = let b1 = prepared name
                         (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat b1) dex user 0) b1)
                      in (monMaxHp (monOf b1 target) - monHp (monOf b' target), draws, monHp (monOf b' target) > 0)
          (lossShell, drawsShell, aliveShell) = run "shellarmor"
          (lossPlain, drawsPlain, alivePlain) = run "noability"
      footnote (T.unpack (mvId mv) ++ ": " ++ show lossShell ++ " against " ++ show lossPlain)
      -- (a hit that the critical hit would have fainted the target with leaves a multi-hit move no later hit to draw for)
      if aliveShell && alivePlain then drawsShell === drawsPlain else success
      assert (lossShell <= lossPlain)
      cover 15 "the critical hit would have changed the damage" (lossShell < lossPlain)

-- ---------------------------------------------------------------------------
-- slice 10e: move edits

-- | A secondary whose effects draw nothing when they apply (a boost, a status other than sleep, a flinch): the one kind whose draws the move edits change only by
-- the secondary's own @random(100)@.
drawFreeSecondary :: Secondary -> Bool
drawFreeSecondary sec = all ok (secTarget sec ++ secSelf sec)
  where
    ok e = case e of
      EBoost _ -> True
      EStatus st -> st /= Slp
      EFlinch -> True
      _ -> False

-- | slice 10e. The abilities and items that edit the move in use in @ModifyMove@ (data/abilities.ts 4129, 4203, 4298, 4603; data/items.ts 3221, 5125), run on a move
-- through 'runMove' against the same move by a holder with no ability and no item, on the same battle and the same draws (all 0):
--
-- * Sheer Force deletes the secondaries and @self@ of a move that has secondaries (@abilities.ts@ 4205-4212), so each takes its @random(100)@ away, as does each self
--   boost's (battle-actions.ts 1383-1395, 1403); the move's damage is the plain one's times 5325/4096 at most, no less; a move with none is the plain move exactly;
-- * Serene Grace only raises the chances: the draws and the damage are the plain move's;
-- * Skill Link makes a [2, 5] move hit five times (the target alive) and never fewer;
-- * Stench, King's Rock and Razor Fang add a @random(100)@ for the flinch to a damaging move that has no flinch secondary yet, and nothing to any other.
--
-- (Showdown cites: abilities.ts 4205-4212 Sheer Force, 4129-4144 Serene Grace, 4298-4311 Skill Link, 4603-4622 Stench, items.ts 3221-3240 King's Rock.) Moves whose secondaries
-- draw for their own effects (a confusion's duration), moves with handlers and moves that do not hit are left out, as the draw counts are only comparable otherwise.
moveEdits :: Dex -> Property
moveEdits dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let user = activeActor (other who) b0
          target = activeActor who b0
          simple mv = mvSupported mv && mrDamaging (mvRule mv) && mrTarget (mvRule mv) == TargetFoe && mrDamage (mvRule mv) == Nothing
                      && null (cnHandlers (mvEffect mv)) && not (mvSelfSwitch mv) && not (mrForceSwitch (mvRule mv)) && not (mrCharge (mvRule mv))
                      && mrSelfDestruct (mvRule mv) == NoSelfDestruct && not (mrFutureMove (mvRule mv)) && not (mrCallsMove (mvRule mv))
          eligible = [(i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), simple mv]
      -- (a quarter of the cases are the [2, 5] moves, which Skill Link acts on: they are 2% of the eligible moves)
      (ix, mv) <- forAll (Gen.frequency [(3, Gen.element eligible), (1, Gen.element [e | e@(_, m) <- eligible, mrHits (mvRule m) == TwoToFive])])
      let rule = mvRule mv
          secs = mrSecondaries rule
          tm0 = monOf b0 target
          prepared f = modifyMon target (\m -> (withAbility dex "noability" m) {monHp = monMaxHp m})
            (modifyMon user (\m -> f ((withAbility dex "noability" m) {monStatus = StatusNone, monMoves = SV.singleton (MoveSlot ix 5 5 False False)})) b0) {bQueue = SV.empty}
          runD f = let b1 = prepared f
                       (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat b1) dex user 0) b1)
                       hits = monTimesAttacked (monOf b' target) - monTimesAttacked (monOf b1 target)
                    in (monMaxHp (monOf b1 target) - monHp (monOf b' target), draws, hits, monHp (monOf b' target) > 0)
          run f = let (l, ds, h, al) = runD f in (l, length ds, h, al)
          holding name m = m {monAbility = abilityIx dex name, monBaseAbility = abilityIx dex name}
          holdingItem name m = m {monItem = fromMaybe noItem (M.lookup name (dxItemIx dex))}
          (lossP, drawsP, hitsP, alivePlain) = run id
          hit = hitsP > 0
          flinches s = EFlinch `elem` secTarget s
      footnote (T.unpack (mvId mv) ++ ": plain loss " ++ show lossP ++ ", draws " ++ show drawsP ++ ", hits " ++ show hitsP ++ " (target " ++ show (monMaxHp tm0) ++ ")")
      footnote ("the draws of the plain move: " ++ show (let (_, ds, _, _) = runD id in ds) ++ "; with Sheer Force: " ++ show (let (_, ds, _, _) = runD (holding "sheerforce") in ds))
      cover 10 "a move that hits and has a secondary" (hit && not (null secs))
      cover 10 "a move that hits and has none" (hit && null secs)
      cover 3 "a move that hits that Skill Link makes hit five times (a [2, 5] move)" (hit && mrHits rule == TwoToFive)
      cover 5 "a damaging move with no flinch secondary that Stench, King's Rock and Razor Fang add one to" (hit && not (any flinches secs) && all drawFreeSecondary secs && mrHits rule == OneHit)
      -- Sheer Force
      if hit && all drawFreeSecondary secs && mrHits rule == OneHit
        then do
          let (lossS, drawsS, _, aliveS) = run (holding "sheerforce")
              selfDraws = length [() | EBoost _ <- mrSelf rule]
          if null secs
            then (drawsS === drawsP) >> (lossS === lossP)
            else do
              -- (a target that the 1.3 times damage faints, and the plain move leaves standing, has one active Pokemon left for the closing Update, which then draws no
              -- speed tie: the draws are compared when both runs end with the target standing or both with it down)
              if aliveS == alivePlain then drawsP - drawsS === length secs + selfDraws else success
              assert (lossS >= lossP)
        else success
      -- Serene Grace
      if hit && all drawFreeSecondary secs && mrHits rule == OneHit
        then do
          let (lossG, drawsG, _, _) = run (holding "serenegrace")
          drawsG === drawsP
          lossG === lossP
        else success
      -- Skill Link
      if hit && mrHits rule == TwoToFive
        then do
          let (_, _, hitsL, aliveL) = run (holding "skilllink")
          if aliveL then hitsL === 5 else assert (hitsL <= 5 && hitsL >= 1)
          assert (hitsP >= 1 && hitsP <= 5)
        else success
      -- Stench, King's Rock, Razor Fang
      if hit && all drawFreeSecondary secs && mrHits rule == OneHit
        then mapM_ (\(f, isItem) -> do
          let (_, drawsF, hitsF, _) = run f
              -- (slice 10g, stacking: an ignored item (a Magic Room in the played battle, Klutz, Embargo) has no handlers, so a King's Rock or Razor Fang adds no flinch draw: battle.ts 881)
              ignored = isItem && (let b1 = prepared f in ignoringItem dex b1 (monOf b1 user))
              added = if any flinches secs || ignored then 0 else 1
          hitsF === hitsP
          drawsF === drawsP + added) [(holding "stench", False), (holdingItem "kingsrock", True), (holdingItem "razorfang", True)]
        else success

-- | slice 10e. Focus Band (items.ts 2265-2276, @onDamage@ at priority -40): `this.randomChance(1, 10) && damage >= target.hp && effect?.effectType === 'Move'`. The draw
-- comes first, so a holder draws exactly once for every damage it takes, whatever the damage or its cause; the holder is left at 1 HP exactly when the draw succeeded, the
-- damage was a Move's and it would have fainted the holder, and otherwise takes what a holder of nothing takes.
focusBand :: Dex -> Property
focusBand dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let a = activeActor who b0
          src = activeActor (other who) b0
          m0 = monOf b0 a
      hp <- forAll (Gen.int (Range.linear 1 (monMaxHp m0)))
      amount <- forAll (Gen.int (Range.linear 1 (2 * monMaxHp m0)))
      lucky <- forAll Gen.bool
      -- the three kinds of cause: a move's damage, one that is no Move (a crash), and none
      kind <- forAll (Gen.element [0, 1, 2 :: Int])
      let band = fromMaybe noItem (M.lookup "focusband" (dxItemIx dex))
          prepare item = modifyMon a (\m -> (withAbility dex "noability" m) {monHp = hp, monItem = item}) b0
          cause = case kind of
            0 -> moveCause
            1 -> Just (EffectKey EffCrash 0)
            _ -> Nothing
          run item = let b1 = prepare item
                         (((), b'), draws) = runTape [if lucky then 0 else 5] (runEng dex (damageMon dex a (Just src) (Just (dxStruggle dex)) cause amount >>= \_ -> pure ()) b1)
                      in (monHp (monOf b' a), length draws)
          (hpBand, drawsBand) = run band
          (hpPlain, drawsPlain) = run noItem
      footnote ("hp " ++ show hp ++ ", damage " ++ show amount ++ ", kind " ++ show kind ++ ": band " ++ show hpBand ++ ", plain " ++ show hpPlain)
      -- (slice 10g: an ignored item (a Magic Room in the played battle, Klutz, Embargo) has no handlers: battle.ts 881, pokemon.ts 900-907)
      let ignored = ignoringItem dex (prepare band) (monOf (prepare band) a)
          saves = lucky && kind == 0 && amount >= hp && not ignored
      drawsBand === (if ignored then 0 else 1)
      drawsPlain === 0
      if saves then hpBand === 1 else hpBand === hpPlain
      cover 5 "a Focus Band saved its holder" saves

-- | slice 10e. Big Root (items.ts 482-492, @onTryHeal@ at priority 1): a heal whose effect is a drain, Leech Seed, Ingrain, Aqua Ring or Strength Sap is
-- `chainModify([5324, 4096])` of the amount, and any other heal is left as it is.
bigRoot :: Dex -> Property
bigRoot dex = property $ do
  b00 <- someBattle dex
  who <- forAll Gen.enumBounded
  let a = activeActor who b00
      m0 = monOf b00 a
      root = fromMaybe noItem (M.lookup "bigroot" (dxItemIx dex))
  hp <- forAll (Gen.int (Range.linear 1 (max 1 (monMaxHp m0 - 1))))
  amount <- forAll (Gen.int (Range.linear 1 (2 * monMaxHp m0)))
  listed <- forAll Gen.bool
  let cause = if listed then drainCause else Just (EffectKey EffVolatile (fromEnum CFocusEnergy))
      prepare item = modifyMon a (\m -> (withAbility dex "noability" m) {monHp = hp, monItem = item}) b00
      run item = let b1 = prepare item
                     (((), b'), draws) = runTape [] (runEng dex (battleHeal dex a Nothing Nothing cause amount >>= \_ -> pure ()) b1)
                  in (monHp (monOf b' a) - hp, length draws)
      room = monMaxHp m0 - hp
      boosted = modify (bFormat b00) amount (chainModify (bFormat b00) baseMod (5324, 4096)) :: Int
  if monFainted m0 || not (monActive m0) || room <= 0 then success else do
    (gainRoot, drawsRoot) <- pure (run root)
    (gainPlain, _) <- pure (run noItem)
    drawsRoot === 0
    gainPlain === min room amount
    -- (slice 10g: an item that is ignored (a Magic Room in the played battle, Klutz, Embargo) has no handlers: battle.ts 881, pokemon.ts 900-907)
    let ignored = ignoringItem dex (prepare root) (monOf (prepare root) a)
    gainRoot === (if listed && not ignored then min room boosted else min room amount)
    cover 20 "a listed heal went through a Big Root" listed

-- | slice 10e. partiallytrapped (conditions.ts 224-231): a source holding Grip Claw makes it last 8 turns with no draw, any other source draws `random(5, 7)`; the divisor
-- of its damage is 6 for a source holding Binding Band at the start and 8 otherwise.
bindingItems :: Dex -> Property
bindingItems dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let victim = activeActor who b0
          binder = activeActor (other who) b0
      held <- forAll (Gen.element ["", "bindingband", "gripclaw"])
      let item = if T.null held then noItem else fromMaybe noItem (M.lookup held (dxItemIx dex))
          b1 = modifyMon victim (\m -> m {monVolatiles = SV.filter (\(Volatile i _) -> i /= fromEnum CPartiallyTrapped) (monVolatiles m)})
                 (modifyMon binder (\m -> (withAbility dex "noability" m) {monItem = item}) b0)
          ((ok, b'), draws) = runTape [] (runEng dex (addVolatileSrc dex victim CPartiallyTrapped (Just binder) Nothing Nothing) b1)
      if not ok then success else do
        let st = case [x | Volatile i x <- SV.toList (monVolatiles (monOf b' victim)), i == fromEnum CPartiallyTrapped] of { (x : _) -> Just x; [] -> Nothing }
        footnote ("held " ++ show held ++ ", state " ++ show (fmap (\x -> (esA x, esB x, esDuration x)) st) ++ ", draws " ++ show draws)
        -- (slice 10g: an ignored item (a Magic Room in the played battle, Klutz, Embargo) is not held: `source.hasItem` is false, pokemon.ts 900-907 and 1993)
        let eff = if ignoringItem dex b1 (monOf b1 binder) then "" else held
        fmap esB st === Just (if eff == "bindingband" then 6 else 8)
        fmap esDuration st === Just (if eff == "gripclaw" then 8 else 5)
        length draws === (if eff == "gripclaw" then 0 else 1)

-- ---------------------------------------------------------------------------
-- slice 9h: berries and eating

-- | The battle is at a decision point (not over).
awaiting :: Battle -> Bool
awaiting b = case request b of Awaiting {} -> True; _ -> False

-- | 'playouts' over 'genBerryTeams': the invariants of 'checkBattle' (a berry's trigger never holds at a decision point; no fling volatile survives one;
-- a Pokemon with no item has no item state) and 'checkStep' (no step creates an item but Recycle; an item-removing move exempts the Eject Button checks) at
-- every state and step. The covers keep the generator reaching the events: a berry eaten, a resist berry or Custap Berry eaten, Recycle putting an item
-- back, a berry fed to a Pokemon by Bug Bite or Fling, an item flung.
berryPlayouts :: Dex -> Property
berryPlayouts dex = property $ do
  (t1, t2) <- forAll (genBerryTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 12 "a berry was eaten" (seenEaten seen > 0)
      cover 0.5 "a resist berry was eaten" (seenResistEaten seen > 0)
      cover 1 "a Custap Berry was eaten" (seenCustapEaten seen > 0)
      cover 0.6 "Recycle put an item back" (seenRecycled seen > 0)
      cover 3 "a berry was fed to a Pokemon (Bug Bite or Fling)" (seenFedBerry seen > 0)
      cover 6 "a Pokemon flung its item" (seenFlung seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | @pokemon.eatItem@ (pokemon.ts 1790-1831) on an active Pokemon holding a berry of the phase, with a random HP, status, ability, pending staleness and
-- Berserk state. A refused eat (Berserk's @onTryEatItem@ after a single-hit move, for Sitrus Berry only) changes nothing. An eat leaves the Pokemon
-- with no item and no item state, the berry as @lastItem@, @usedItemThisTurn@ and @ateBerry@ set, a pending staleness promoted for a restorative berry
-- and left alone for any other, and draws nothing. Its effect: Sitrus Berry heals a quarter (at least 1) up to the maximum, Lum Berry cures the status,
-- Lansat Berry adds focusenergy, Kee and Salac Berry raise Defense and Speed (for a holder with no stage-changing ability), Unburden holds its volatile.
eatPath :: Dex -> Property
eatPath dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  -- (a refused eat needs Sitrus Berry, Berserk, a flag of 0 and no force: about 13% of the cases, so the coverage threshold below holds at 100 tests)
  berry <- forAll (Gen.frequency [(8, pure "sitrusberry"), (5, Gen.element (filter (/= "quickclaw") (berryItems dex)))])
  ab <- forAll (Gen.frequency [(6, pure "berserk"), (2, pure "unburden"), (1, pure "noability"), (1, pure "levitate"), (1, pure "sturdy")])
  hpPct <- forAll (Gen.frequency [(1, Gen.int (Range.linear 1 25)), (1, Gen.int (Range.linear 26 100))])
  status <- forAll (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn])
  pending <- forAll (Gen.element [StaleNone, StaleInternal, StaleExternal])
  stale <- forAll (Gen.element [StaleNone, StaleInternal, StaleExternal])
  berserkFlag <- forAll (Gen.element [-1, 0, 0, 0, 0, 0, 1])
  force <- forAll (Gen.frequency [(1, pure True), (4, pure False)])
  let a = activeActor who b0
      itemIx = fromMaybe (-1) (M.lookup berry (dxItemIx dex))
      prepare x = (withAbility dex ab x)
        { monHp = max 1 (monMaxHp x * hpPct `quot` 100), monItem = itemIx, monItemState = noEffectState, monStatus = status, monStatusState = noEffectState
        , monAbilityState = noEffectState {esA = berserkFlag}, monBoosts = noBoosts }
      -- (slice 10c: a foe's Unnerve refuses an eat that is not forced, so the foe has none)
      b = refreshHeard dex (modifyMon (activeActor (other who) b0) (withAbility dex "noability") (modifyMon a (modTurn (\t -> t {mtPendingStaleness = pending, mtStaleness = stale}) . prepare) b0))
      m = monOf b a
      ok0 = awaiting b0 && monActive m && not (monFainted m) && monHp m > 0
      -- (slice 10i: a foe with As One refuses every berry, `onFoeTryEatItem`: abilities.ts 249-272)
      refused = not force && ((berry == "sitrusberry" && ab == "berserk" && berserkFlag == 0 && hasAbilityByName dex b a "berserk") || unnervedBy dex b who)
      ((ate, b'), draws) = runCounter (runEng dex (eatItem dex a force (Just a) Nothing) b)
      m' = monOf b' a
      restorative = berry == "sitrusberry"
      stages = ab `elem` ["unburden", "berserk", "noability", "levitate", "sturdy"]
  if not ok0 then success else do
    -- (slice 10i: an As One foe adds a second @TryEatItem@ handler (onFoeTryEatItem), which can tie with the holder's own (Berserk's) and so draws the speedSort shuffle, battle.ts 795-801)
    if unnervedBy dex b who && not force then assert (draws <= 1) else draws === 0
    ate === not refused
    if not ate then b' === b else do
      monItem m' === noItem
      monItemState m' === noEffectState
      monLastItem m' === itemIx
      assert (monUsedItemThisTurn m')
      assert (monAteBerry m')
      -- (pokemon.ts 1810-1820)
      if restorative
        then do
          monPendingStaleness m' === StaleNone
          monStaleness m' === (case pending of
            StaleInternal -> if stale == StaleExternal then StaleExternal else StaleInternal
            StaleExternal -> StaleExternal
            StaleNone -> stale)
        else do
          monPendingStaleness m' === pending
          monStaleness m' === stale
      -- (slice 10g: the berry's own @onEat@ is `singleEvent('Eat', item, ...)`, which refuses the handler of an ignored item (battle.ts 614-617: only Start, TakeItem and
      -- SetAbility are exempt; Magic Room in play, Klutz, Embargo), so none of the effects below happens then; the item is still eaten)
      if ignoringItem dex b m then monHp m' === monHp m else do
       if berry == "sitrusberry"
        then monHp m' === min (monMaxHp m) (monHp m + max 1 (monMaxHp m `quot` 4))
        else monHp m' === monHp m
       if berry == "lumberry" then monStatus m' === StatusNone else if berry == "chestoberry" then monStatus m' === status else success
       if berry == "keeberry" && stages then bsDef (monBoosts m') === 1 else success
       if berry == "salacberry" && stages then bsSpe (monBoosts m') === 1 else success
       if berry == "lansatberry" then assert (any (\(Volatile i _) -> i == fromEnum CFocusEnergy) (SV.toList (monVolatiles m'))) else success
      if ab == "unburden" && hasAbilityByName dex b a "unburden"
        then assert (any (\(Volatile i _) -> i == fromEnum CUnburden) (SV.toList (monVolatiles m')))
        else success
    cover 10 "a berry was eaten" ate
    cover 1.5 "an eat was refused" (not ate)
    cover 3 "a restorative berry promoted a pending staleness" (ate && restorative && pending /= StaleNone)

-- | Recycle's and Bug Bite's @onHit@ (data/moves.ts 14831-14842, 1923-1934). Recycle on a Pokemon with no item and a @lastItem@ sets the item to it
-- and clears @lastItem@ (items whose own @Start@ uses them up are left out: the seeds and Booster Energy); with an item or no @lastItem@ it fails and
-- changes nothing. Bug Bite against a berry takes it from the target (no @lastItem@ for either), leaves the user's item alone, sets its @ateBerry@
-- and runs the berry's @onEat@ on the user; against anything else it changes nothing. Neither draws.
recycleAndBugBite :: Dex -> Property
recycleAndBugBite dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  let user = activeActor who b0
      target = activeActor (other who) b0
      -- (slice 10e: Room Service and White Herb too: Recycle's `setItem` runs their onStart, which uses them at once under Trick Room or with a negative stage: items.ts 5334, 7682)
      startItems = ["boosterenergy", "electricseed", "grassyseed", "mistyseed", "psychicseed", "roomservice", "whiteherb"]
      plainItems = [i | i <- supportedItems dex, i `notElem` startItems, i `notElem` berryItems10c dex] -- (slice 10c: the other berries draw (Starf Berry, the confusion berries): 'eatEffects')
      ixOf name = fromMaybe (-1) (M.lookup name (dxItemIx dex))
      moveNamed name = dxMoves dex V.! fromMaybe 0 (M.lookup name (dxMoveIx dex))
      pickItem = Gen.frequency [(1, pure ""), (4, Gen.element plainItems), (4, Gen.element (filter (/= "quickclaw") (berryItems dex)))]
      pickHeld = Gen.frequency [(3, pure ""), (3, Gen.element plainItems), (3, Gen.element (filter (/= "quickclaw") (berryItems dex)))]
  (uItem, uLast, tItem) <- forAll ((,,) <$> pickHeld <*> Gen.filter (not . T.null) pickItem <*> pickItem)
  let setup a it lastIt = modifyMon a (\m -> m {monItem = if T.null it then noItem else ixOf it, monItemState = noEffectState, monHp = max 1 (monHp m)} )
        . modifyMon a (modTurn (\t -> t {mtLastItem = if T.null lastIt then noItem else ixOf lastIt}))
      b = refreshHeard dex (setup target tItem "" (setup user uItem uLast b0))
      um = monOf b user
      ready = awaiting b0 && monActive um && monActive (monOf b target) && monHp um > 0 && monHp (monOf b target) > 0
  if not ready then success else do
    -- Recycle, on the user
    let recycle = moveNamed "recycle"
        (((res, bR), dR)) = runCounter (runEng dex (moveOwnHit dex user user recycle) b)
        canRecycle = monItem um == noItem && monLastItem um /= noItem
    dR === 0
    if canRecycle
      then do
        fst res === HitOk
        monItem (monOf bR user) === monLastItem um
        monLastItem (monOf bR user) === noItem
      else do
        fst res === HitFail
        bR === b
    -- Bug Bite, from the user at the target
    let bite = moveNamed "bugbite"
        (((_, bB), dB)) = runCounter (runEng dex (moveOwnHit dex user target bite) b)
        tm = monOf b target
        berries = [ixOf i | i <- filter (/= "quickclaw") (berryItems dex)]
        -- (slice 10i: Sticky Hold refuses the taking, `onTakeItem` with a source other than the holder: abilities.ts 4623-4636)
        takes = monItem tm `elem` berries && not (hasAbilityByName dex b target "stickyhold")
    dB === 0
    if takes
      then do
        monItem (monOf bB target) === noItem
        monLastItem (monOf bB target) === monLastItem tm
        assert (monAteBerry (monOf bB user))
      else bB === b
    cover 6 "Recycle restored an item" canRecycle
    cover 10 "Recycle failed" (not canRecycle)
    cover 10 "Bug Bite ate a berry" takes
    cover 10 "Bug Bite found no berry" (not takes)

-- | @queue.resolveAction@'s @FractionalPriority@ (battle-queue.ts 249) for a @move@ action of an active Pokemon: Quick Claw draws once (@randomChance(1, 5)@)
-- and its fraction is 0 or 0.1 ('acFractional' 0 or 1); Custap Berry at a quarter of the HP or less is eaten, with no draw, for 0.1, and above it
-- changes nothing; any other item (or none) draws nothing and adds nothing (slice 10b: Lagging Tail adds -0.1). The action's priority is its move's integer priority times 10 plus the
-- fraction, so it is a multiple of 10 only without one.
fractionalPriority :: Dex -> Property
fractionalPriority dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  -- (only the cases with an active holder count, about 40% of them, so the weights keep every cover below well above its threshold at 100 tests)
  -- (slice 10g: Custap Berry weighs 7 and a half of the HPs are above a quarter, so that "held above a quarter" and "was eaten" both keep their margin as the battles reached
  -- get longer; the covers were within noise of their thresholds)
  item <- forAll (Gen.frequency [(6, pure "quickclaw"), (7, pure "custapberry"), (2, Gen.element (supportedItems dex)), (1, pure ""), (3, pure "laggingtail")])
  -- (slice 10b: an even share above and below a quarter: with the old 2 to 1 the cover below sat at about 6% of the cases against its 1.5% and failed 1 run in 60 at 100 tests)
  -- (slice 10x: the share above a quarter starts at 60%, not 26%: the HP of a low-level Pokemon is a few points, and 26% of them is already a quarter or less, so "held above a quarter" had 1% to 3% of the cases at a threshold of 1.5%)
  hpPct <- forAll (Gen.frequency [(1, Gen.int (Range.linear 1 25)), (1, Gen.int (Range.linear 60 100))])
  let a = activeActor who b0
      nMoves = SV.length (monMoves (monOf b0 a))
  slot <- forAll (Gen.int (Range.linear (-2) (nMoves - 1)))
  let itemIx = if T.null item then noItem else fromMaybe (-1) (M.lookup item (dxItemIx dex))
      -- (slice 10c: a foe's Unnerve refuses Custap Berry's eat, so the foe has none)
      b = refreshHeard dex $ modifyMon (activeActor (other who) b0) (\x -> x {monAbility = abilityIx dex "noability", monBaseAbility = abilityIx dex "noability"})
            (modifyMon a (\x -> x {monItem = itemIx, monItemState = noEffectState, monHp = max 1 (monMaxHp x * hpPct `quot` 100), monAbility = abilityIx dex "noability", monBaseAbility = abilityIx dex "noability"}) b0)
      m = monOf b a
      ac = Action {acKind = KMove, acOrder = 0, acPriority = 0, acSpeed = 0, acActor = Just a, acArg = slot, acPranksterBoosted = False, acFractional = 0, acSource = -1}
      (((ac', b'), draws)) = runCounter (runEng dex (resolveAction dex ac) b)
      -- (slice 10i: a foe with As One keeps the berry uneaten, `onFoeTryEatItem`: abilities.ts 249-272)
      custapEats = item == "custapberry" && monHp m * 4 <= monMaxHp m && not (unnervedBy dex b who)
      ready = awaiting b0 && monActive m && not (monFainted m) && monHp m > 0
  if not ready then success else do
    assert (acFractional ac' `elem` [-1, 0, 1])
    (acPriority ac' - acFractional ac') `mod` priorityScale === 0
    -- (slice 10g: an item that the holder ignores (Klutz, Magic Room, Embargo) has no FractionalPriority handler run, battle.ts 881, so the event draws nothing and changes nothing)
    if ignoringItem dex b m then draws === 0 >> acFractional ac' === 0 >> b' === b else case item of
      "quickclaw" -> draws === 1 >> b' === b
      "custapberry" -> do
        draws === 0
        acFractional ac' === fromEnum custapEats
        if custapEats then monItem (monOf b' a) === noItem >> monLastItem (monOf b' a) === itemIx else b' === b
      -- slice 10b. Lagging Tail's constant `onFractionalPriority: -0.1` (items.ts 3255): a tenth of a bracket below, with no draw and no change
      "laggingtail" -> draws === 0 >> acFractional ac' === (-1) >> b' === b
      _ -> draws === 0 >> acFractional ac' === 0 >> b' === b
    -- (the counting monad draws 0 for every roll, so Quick Claw's chance always passes here: the draw count is what is checked)
    cover 4 "Quick Claw held" (item == "quickclaw")
    cover 4 "Custap Berry was eaten" custapEats
    cover 1.5 "Custap Berry was held above a quarter" (item == "custapberry" && not custapEats)
    cover 1.5 "Lagging Tail held" (item == "laggingtail")

-- | slice 10b. Playouts over 'genItems10bTeams': every state and step is checked as in 'playChecked', and the invariants of 'state10b' and 'step10b' too ("Playout"), and
-- the teams reach what the items do (the coverage statements fail the property if they stop doing so).
items10bPlayouts :: Dex -> Property
items10bPlayouts dex = property $ do
  (t1, t2) <- forAll (genItems10bTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (play10b dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 6 "an Arceus with Multitype had a plate's type" (s10Plated seen > 0)
      cover 1 "an Arceus with Multitype and no plate was Normal" (s10Plateless seen > 0)
      cover 3 "a species-bound item kept its holder against a foe that knows an item-taking move" (s10Kept seen > 0)
      cover 3 "a Zamazenta or Zacian holding its Rusted item was Crowned" (s10Crowned seen > 0)
      cover 2 "a Flying-type Iron Ball holder was in play" (s10IronBall seen > 0)
      cover 1 "an Utility Umbrella holder was in play under a sun or rain" (s10Umbrella seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- ---------------------------------------------------------------------------
-- slice 10c: berries and eating

-- | 'playouts' over 'genEatTeams': the invariants of 'checkBattle' at every state and step (no berry's trigger holds at a decision point, Gluttony's, Ripen's, Unnerve's and Cud
-- Chew's states stay in range, a Micle Berry volatile is in play with its holder) and 'checkStep'. The covers keep the generator reaching what eating does: a berry of the phase
-- eaten, a Gluttony holder eating above a quarter, Harvest bringing a berry back and Cud Chew eating one again.
eatingPlayouts :: Dex -> Property
eatingPlayouts dex = property $ do
  (t1, t2) <- forAll (genEatTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 20 "a berry of slice 10c was eaten" (seenBerry10c seen > 0)
      cover 1 "a Gluttony holder ate a pinch berry above a quarter of its HP" (seenGluttonyHalf seen > 0)
      cover 0.5 "Harvest brought a berry back" (seenHarvest seen > 0)
      cover 0.5 "Cud Chew ate a berry again" (seenCudChewAte seen > 0)
      cover 3 "a berry was fed to a Pokemon (Bug Bite, Pluck or Fling)" (seenFedBerry seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | slice 10b. The @arceus@ species condition (conditions.ts 856-870), the Type event's one listener besides Roost, on a Pokemon made to wear a species, an ability, an item
-- and a volatile. The expected types are Showdown's rule written out ("Playout".'plateTypes10b' is from items.ts): with `pokemon.ability === 'multitype'` and an Arceus
-- as base species, the one type of the item's @onPlate@ or Normal; in any other case the forme's own (gen >= 8 returns the types unchanged). It runs first (priority 1), then
-- Roost removes Flying (an empty result is Normal). Only a Pokemon in play has the listener (battle.ts 1075); Terastallization returns before the event (pokemon.ts 2161).
multitypeTypes :: Dex -> Property
multitypeTypes dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let arceusForms = filter (`M.member` dxSpeciesIx dex) ["arceus", "arceusbug", "arceusdark", "arceusdragon", "arceuselectric", "arceusfairy", "arceusfighting", "arceusfire", "arceusflying"
                                                            , "arceusghost", "arceusgrass", "arceusground", "arceusice", "arceuspoison", "arceuspsychic", "arceusrock", "arceussteel", "arceuswater"]
          others = filter (`M.member` dxSpeciesIx dex) ["pikachu", "garchomp", "rotom", "ogerpon", "dialga", "pidgeot"]
      spName <- forAll (Gen.frequency [(8, Gen.element arceusForms), (1, Gen.element others)])
      ab <- forAll (Gen.frequency [(6, pure "multitype"), (1, pure "noability"), (1, pure "pressure")])
      (plate, roost) <- forAll (Gen.frequency
        [ (2, pure ("skyplate", True)), (2, pure ("skyplate", False)), (6, (\p -> (p, False)) <$> Gen.element (map fst plateTypes10b)), (2, (\p -> (p, True)) <$> Gen.element (map fst plateTypes10b))
        , (2, pure ("", False)), (1, pure ("", True)), (1, (\p -> (p, False)) <$> Gen.element ["leftovers", "souldew", "ironball"]) ])
      inPlay <- forAll (Gen.frequency [(5, pure True), (1, pure False)])
      tera <- forAll (Gen.frequency [(5, pure Nothing), (1, Just <$> Gen.element ["Fire", "Water", "Ghost"])])
      let target = activeActor who b0
          spIx = fromMaybe 0 (M.lookup spName (dxSpeciesIx dex))
          m0 = monOf b0 target
          spread0 = setSpreadOf b0 target
          worn = (setSpeciesMon (bFormat b0) dex spread0 spIx m0) {monBaseSpecies = spIx}
          itemIx = if T.null plate then noItem else fromMaybe noItem (M.lookup plate (dxItemIx dex))
          m = worn
            { monAbility = abilityIx dex ab, monItem = itemIx, monActive = inPlay
            , monTurn = (monTurn worn) {mtTransformed = False} -- (slice 10x, stacking: a Transform leaves the types alone, `pokemon.transformed`, conditions.ts 859; a played battle can hand over a transformed Pokemon)
            , monAddedType = noType -- (slice 10h: `getTypes()` appends an added type, pokemon.ts 2166; a played battle can hand over a Pokemon with one)
            , monVolatiles = if roost then SV.singleton (Volatile (fromEnum CRoost) noEffectState) else SV.empty
            , monTerastallized = tera /= Nothing, monTeraType = maybe (monTeraType worn) (\t -> fromMaybe 0 (V.elemIndex t (dxTypeNames dex))) tera }
          sp = speciesData dex spIx
          stored = [dxTypeNames dex V.! t | t <- [spType1 sp, spType2 sp], t /= noType]
          isArceus = spBaseSpecies sp == "Arceus"
          viaCondition
            | inPlay && ab == "multitype" && isArceus = [fromMaybe "Normal" (lookup plate plateTypes10b)]
            | otherwise = stored
          afterRoost = if roost then (case filter (/= "Flying") viaCondition of [] -> ["Normal"]; ts -> ts) else viaCondition
          expected = maybe afterRoost (: []) tera
          (t1, t2, t3) = monTypes dex m
          got = [dxTypeNames dex V.! t | t <- [t1, t2, t3], t /= noType]
      footnote (T.unpack spName ++ " " ++ T.unpack ab ++ " " ++ show plate ++ ", roost " ++ show roost ++ ", in play " ++ show inPlay ++ ", tera " ++ show tera)
      got === expected
      cover 8 "an Arceus with Multitype had its plate's type, not its forme's"
        (inPlay && ab == "multitype" && isArceus && tera == Nothing && not roost && fmap Just (lookup plate plateTypes10b) /= Nothing && lookup plate plateTypes10b `notElem` map Just (take 1 stored))
      cover 2 "Roost met the plate's type (a Sky Plate's Flying went)" (roost && inPlay && ab == "multitype" && isArceus && plate == "skyplate" && tera == Nothing)
      cover 6 "an Arceus out of play, or with another ability, kept its forme's types" (isArceus && (not inPlay || ab /= "multitype") && tera == Nothing && not roost)

-- | slice 10b. Shed Shell's @onTrapPokemon@ (items.ts 5657-5665, priority -10) runs after the trappers' handlers (priority 0) in the same event and sets @trapped = false@: a
-- binding volatile ('NPartiallyTrappedTrap', whose source is in play) traps a Pokemon that is no Ghost type (pokemon.ts @tryTrap@, @runTrappingImmunity@) and a Shed Shell
-- holder is then free again. The event is the one 'Engine.Turn.endTurn' runs after clearing the flag.
shedShellTrap :: Dex -> Property
shedShellTrap dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      shell <- forAll Gen.bool
      bound <- forAll Gen.bool
      let target = activeActor who b0
          foe = activeActor (other who) b0
          code = (if other who == P2 then 8 else 0) + (case foe of Actor _ o -> o)
          wear m = m { monTrapped = False, monItem = if shell then fromMaybe noItem (M.lookup "shedshell" (dxItemIx dex)) else noItem
                     , monVolatiles = if bound then SV.singleton (Volatile (fromEnum CPartiallyTrapped) noEffectState {esA = code}) else SV.empty }
          b1 = modifyMon target wear b0
          (((), b2), _) = runCounter (runEng dex (void (runEvent dex EvTrapPokemon target Nothing Nothing RNone)) b1)
          ghost = hasTypeNamed dex "Ghost" (monOf b1 target)
          -- Fairy Lock in the field traps too (`onTrapPokemon` of the pseudo-weather, conditions.ts 'fairylock'), whoever holds the item
          fairyUp = any (\(CondEntry i _) -> Just i == M.lookup "fairylock" (dxFieldIx dex)) (SV.toList (fPseudo (bField b0)))
          -- (slice 10g: a foe's Shadow Tag, Arena Trap or Magnet Pull traps it too, `TrapPokemon` (battle.ts 1743-1744), and Shed Shell frees it of those as well, last)
          -- (and an ignored item (a Magic Room in the played battle, Klutz, Embargo) has no handlers, so a Shed Shell then frees nothing: battle.ts 881, pokemon.ts 900-907, as 'checkBattle')
          shellWorks = shell && not (ignoringItem dex b1 (monOf b1 target))
          expected = (bound || fairyUp || foeTrapsByAbility dex b1 who) && not shellWorks && not ghost
      footnote ("shell " ++ show shell ++ ", bound " ++ show bound ++ ", fairy lock " ++ show fairyUp ++ ", ghost " ++ show ghost)
      monTrapped (monOf b2 target) === expected
      cover 10 "a Shed Shell holder was bound and was freed" (shellWorks && bound && not ghost)
      cover 10 "a bound Pokemon without the item was trapped" (not shellWorks && bound && not ghost)

-- | slice 10b. The 68 items that need only @Just []@, from Showdown's items.ts (each has no handler, no @onPlate@, no @forcedForme@ and no @isGem@).
dataItemList10b :: [T.Text]
dataItemList10b =
  [ "auspiciousarmor", "maliciousarmor", "galaricacuff", "galaricawreath", "bottlecap", "goldbottlecap", "bignugget", "rarebone", "prettyfeather", "chippedpot", "crackedpot"
  , "masterpieceteacup", "unremarkableteacup", "dawnstone", "duskstone", "shinystone", "ovalstone", "firestone", "icestone", "leafstone", "moonstone", "sunstone", "thunderstone"
  , "waterstone", "dragonscale", "dubiousdisc", "electirizer", "magmarizer", "protector", "reapercloth", "upgrade", "prismscale", "sweetapple", "syrupyapple", "tartapple"
  , "berrysweet", "cloversweet", "lovesweet", "ribbonsweet", "starsweet", "strawberrysweet", "flowersweet", "metalalloy", "beastball", "diveball", "dreamball", "duskball"
  , "fastball", "friendball", "greatball", "healball", "heavyball", "levelball", "loveball", "lureball", "luxuryball", "masterball", "moonball", "nestball", "netball", "pokeball"
  , "premierball", "quickball", "repeatball", "safariball", "sportball", "timerball", "ultraball" ]

-- | slice 10b. The items of the data sweep (the evolution stones, the balls, the apples, the sweets, the pots and teacups, the armors, cuffs and wreaths, the bottle caps,
-- the nuggets, the bones and feathers, Metal Alloy and the rest: no handler, no mechanic of their own) are accepted with no handler of the engine's, and the export has no
-- @on<Event>@ key for them, no @onPlate@, no @forcedForme@, and is no berry or gem; more generally no accepted item with an empty handler list has such a key (a constant
-- such as Lagging Tail's would be a handler by 'Engine.Dex.effectFor').
dataItems10b :: Dex -> Value -> Property
dataItems10b dex itemsJson = withTests 1 $ property $ do
  let entries = M.fromList [(K.toText k, v) | Object o <- [itemsJson], (k, Object v) <- KM.toList o]
      isEventKey k = "on" `T.isPrefixOf` k && T.length k > 2 && not (any (`T.isSuffixOf` k) ["Priority", "Order", "SubOrder"]) && k `notElem` ["onPlate", "onMemory", "onDrive"]
      truthy v = case v of Just (Bool x) -> x; Just (String t) -> not (T.null t); Just (Null) -> False; Nothing -> False; _ -> True
      supported = Set.fromList (supportedItems dex)
      handlerless = [cnId c | c <- V.toList (dxItems dex), cnSupported c, null (cnHandlers c)]
      noEvent name = case M.lookup name entries of
        Just v -> [k | k <- KM.keys v, isEventKey (K.toText k)] == []
        Nothing -> False
  -- every accepted item with an empty handler list has no event key (the plain ones; Fling, Knock Off and Trick read its data)
  mapM_ (\name -> do
    footnote ("item " ++ T.unpack name ++ " is accepted with no handler")
    assert (noEvent name)) handlerless
  -- the 68 data items: accepted, handler-less, and nothing else in their data
  mapM_ (\name -> do
    footnote ("data item " ++ T.unpack name)
    assert (name `Set.member` supported)
    assert (name `elem` handlerless)
    let v = fromMaybe KM.empty (M.lookup name entries) :: KM.KeyMap Value
    mapM_ (\k -> assert (not (truthy (KM.lookup k v)))) ["onPlate", "forcedForme", "isGem", "isBerry", "zMove"]) dataItemList10b
  assert (length dataItemList10b == 68)
-- | @onUpdate@ berries (data/items.ts) in @runEvent('Update', pokemon)@: eaten exactly when the trigger holds (Sitrus and Oran at half the HP; Lansat, Salac, Ganlon, Liechi,
-- Petaya, Apicot, Starf, Aguav, Figy, Iapapa, Mago and Wiki at a quarter, or at half when the holder has Gluttony, not ignored, with its flag set; Lum with a status or confusion;
-- Chesto asleep; Cheri paralysed; Aspear frozen; Rawst burned; Pecha poisoned; Persim confused; Leppa with a move slot at 0 PP), unless the eat is refused: a foe's Unnerve
-- (abilities.ts 5260-5277: `onFoeTryEatItem` returns `!unnerved`, and `eatItem` asks TryEatItem), Heal Block (the healing berries ask TryHeal: Sitrus, Oran, Aguav, Figy, Iapapa,
-- Mago, Wiki), Berserk's and Anger Shell's `checkedBerserk` (a healing berry, while it is false; abilities.ts 143-170, 415-428).
updateTriggers :: Dex -> Property
updateTriggers dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  berry <- forAll (Gen.element [i | i <- updateBerryNames, i `elem` supportedItems dex])
  hpPct <- forAll (Gen.frequency [(2, Gen.int (Range.linear 1 25)), (2, Gen.int (Range.linear 26 50)), (1, Gen.int (Range.linear 51 100))])
  status <- forAll (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz, StatusSlp])
  confused <- forAll Gen.bool
  ab <- forAll (Gen.element ["gluttony", "gluttony", "noability", "ripen", "berserk", "angershell"])
  flag <- forAll (Gen.element [-1, 0, 1, 1])
  foeAb <- forAll (Gen.frequency [(1, pure "unnerve"), (3, pure "noability")])
  zeroPP <- forAll Gen.bool
  blocked <- forAll (Gen.frequency [(1, pure True), (4, pure False)])
  let a = activeActor who b0
      f = activeActor (other who) b0
      itemIx = fromMaybe (-1) (M.lookup berry (dxItemIx dex))
      volatiles = [Volatile (fromEnum CConfusion) noEffectState {esA = 3} | confused] ++ [Volatile (fromEnum CHealBlock) noEffectState {esDuration = 3} | blocked]
      prepare x = (withAbility dex ab x)
        { monHp = max 1 (monMaxHp x * hpPct `quot` 100), monItem = itemIx, monItemState = noEffectState, monStatus = status
        , monStatusState = if status == StatusSlp then noEffectState {esA = 2, esB = 3} else noEffectState
        , monAbilityState = noEffectState {esA = flag}, monVolatiles = SV.fromList volatiles
        , monMoves = SV.imap (\i ms -> if i == 0 && zeroPP then ms {msPP = 0} else ms {msPP = max 1 (msPP ms)}) (monMoves x) }
      -- (the foe's Unnerve has run its onStart: `unnerved` is its ability state's esA, 1)
      b = modifyMon f (\x -> (withAbility dex foeAb x) {monAbilityState = noEffectState {esA = 1}}) (modifyMon a prepare b0)
      m = monOf b a
      ok0 = awaiting b0 && monActive m && not (monFainted m) && monHp m > 0 && monActive (monOf b f) && not (monFainted (monOf b f)) && monHp (monOf b f) > 0
      gluttonous = ab == "gluttony" && flag == 1
      healing = berry `elem` ["sitrusberry", "oranberry", "aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"]
      -- (slice 10g: an ignored item (Klutz, Magic Room, Embargo) is not eaten: battle.ts 881 skips the handlers of an item that `ignoringItem()`, pokemon.ts 900-907; a played battle can
      -- hold a Magic Room)
      refused = foeAb == "unnerve" || ignoringItem dex b m || (healing && (blocked || (ab `elem` ["berserk", "angershell"] && flag == 0)))
      triggered = updateTrigger berry m gluttonous confused
      ((_, b'), _) = runCounter (runEng dex (runEvent dex EvUpdate a Nothing Nothing RNone) b)
      eaten = monItem (monOf b' a) == noItem
  if not ok0 then success else do
    eaten === (triggered && not refused)
    cover 12 "a berry was eaten" eaten
    cover 5 "a berry held at its trigger was refused" (triggered && refused)
    cover 1 "a pinch berry was eaten at half the HP by Gluttony" (eaten && ab == "gluttony" && monHp m * 4 > monMaxHp m && berry `notElem` ["sitrusberry", "oranberry"])
    cover 20 "a berry was held below its trigger" (not triggered)
  where
    updateBerryNames =
      [ "sitrusberry", "lumberry", "chestoberry", "lansatberry", "salacberry", "oranberry", "ganlonberry", "liechiberry", "petayaberry", "apicotberry", "starfberry", "aguavberry"
      , "figyberry", "iapapaberry", "magoberry", "wikiberry", "cheriberry", "aspearberry", "rawstberry", "pechaberry", "persimberry", "leppaberry" ]

-- | @pokemon.eatItem(true)@ (pokemon.ts 1790-1831) on an active Pokemon holding a berry of 'berryItems10c', with a random HP, status, confusion, stage, first move slot and
-- Ability (none, Ripen, Cheek Pouch, Unburden), and no Unnerve in reach. The berry is eaten, whatever it does: the item and its state go, it is `lastItem`, `usedItemThisTurn` and
-- `ateBerry` are set, a restorative berry promotes the pending staleness. What it does: Oran heals 10 and the confusion berries a third (Ripen doubles the amount before
-- the cap, as its `onTryHeal` does) and confuse a holder whose nature lowers the stat that berry dislikes (aguav spd, figy atk, iapapa def, mago spe, wiki spa); Cheek Pouch heals
-- a third more; Cheri, Aspear, Rawst and Pecha cure their status and Persim confusion; Ganlon, Liechi, Petaya, Apicot and Maranga raise Defense, Attack, Special Attack and
-- Special Defense by one stage (two with Ripen), Starf one random stat by two (four); Leppa 10 PP (20) to the first empty slot. Draws: Starf Berry one (when a stat is below +6), a berry that confuses one,
-- every other none.
eatEffects :: Dex -> Property
eatEffects dex = property $ do
  b0 <- someBattle dex
  who <- forAll Gen.enumBounded
  -- (the confusion berries, Leppa and the stage berries are weighted: a nature that dislikes the berry, a spent slot and Ripen are what they need; slice 10z: Leppa and Ripen more,
  -- their covers were within noise of their thresholds at the fast tier's 100 cases)
  berry <- forAll (Gen.frequency [ (14, Gen.element [i | i <- ["aguavberry", "figyberry", "iapapaberry", "magoberry", "wikiberry"], i `elem` berryItems10c dex])
                                 , (12, pure "leppaberry"), (2, Gen.element ["ganlonberry", "starfberry", "oranberry"]), (5, Gen.element (berryItems10c dex)) ])
  ab <- forAll (Gen.element ["noability", "ripen", "ripen", "ripen", "ripen", "cheekpouch", "cheekpouch", "cheekpouch", "cheekpouch", "unburden"])
  hpPct <- forAll (Gen.int (Range.linear 1 100))
  status <- forAll (Gen.element [StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz])
  confused <- forAll (Gen.frequency [(1, pure True), (3, pure False)])
  stage <- forAll (Gen.int (Range.linear (-6) 6))
  pp0 <- forAll (Gen.element [0, 0, 1, 5])
  natureLikes <- forAll (Gen.frequency [(3, pure True), (1, pure False)])
  natureAny <- forAll (Gen.int (Range.linear 0 (V.length (dxNatures dex) - 1)))
  let a@(Actor aSide aOrig) = activeActor who b0
      dislikedStat = lookup berry [("aguavberry", 3), ("figyberry", 0), ("iapapaberry", 1), ("magoberry", 4), ("wikiberry", 2)]
      -- a nature of the set that lowers the stat the berry dislikes, half of the time, else a random one
      natureIx = case [i | natureLikes, Just st <- [dislikedStat], (i, nd) <- zip [0 ..] (V.toList (dxNatures dex)), natMinus nd == st] of
        i : _ -> i
        [] -> natureAny
      f = activeActor (other who) b0
      itemIx = fromMaybe (-1) (M.lookup berry (dxItemIx dex))
      ripen = ab == "ripen"
      mult = if ripen then 2 else 1 :: Int
      prepare x = (withAbility dex ab x)
        { monHp = max 1 (monMaxHp x * hpPct `quot` 100), monItem = itemIx, monItemState = noEffectState, monStatus = status, monStatusState = noEffectState
        , monAbilityState = noEffectState, monBoosts = noBoosts {bsAtk = stage, bsDef = stage, bsSpa = stage, bsSpd = stage, bsSpe = stage}
        , monVolatiles = SV.fromList [Volatile (fromEnum CConfusion) noEffectState {esA = 3} | confused]
        , monMoves = SV.imap (\i ms -> if i == 0 then ms {msPP = min pp0 (msMaxPP ms)} else ms {msPP = msMaxPP ms}) (monMoves x) }
      -- (no terrain or weather: Misty Terrain refuses a grounded Pokemon's confusion, conditions.ts mistyterrain.onTryAddVolatile)
      b1 = (modifyMon f (withAbility dex "noability") (modifyMon a (modTurn (\t -> t {mtPendingStaleness = StaleInternal, mtStaleness = StaleNone}) . prepare) b0)) {bField = noField}
      b = modifySide aSide (\sd -> sd {sSetSpreads = SV.imap (\i sp -> if i == aOrig then sp {spNature = natureIx} else sp) (sSetSpreads sd)}) b1
      m = monOf b a
      ok0 = awaiting b0 && monActive m && not (monFainted m) && monHp m > 0 && monActive (monOf b f) && not (monFainted (monOf b f))
      minus = natMinus (dxNatures dex V.! spNature (setSpreadOf b a))
      disliked = lookup berry [("aguavberry", 3), ("figyberry", 0), ("iapapaberry", 1), ("magoberry", 4), ("wikiberry", 2)]
      confuses = maybe False (== minus) disliked && not confused
      eatHeal = case berry of
        "oranberry" -> 10 * mult
        _ | isJust' disliked -> max 1 (monMaxHp m `quot` 3) * mult
        _ -> 0
      capHp h = min (monMaxHp m) h
      cheek = if ab == "cheekpouch" then max 1 (monMaxHp m `quot` 3) else 0
      expectedHp = if monHp m >= monMaxHp m then monMaxHp m else
        (let h1 = capHp (monHp m + eatHeal) in if h1 >= monMaxHp m then monMaxHp m else capHp (h1 + cheek))
      expectedDraws = if berry == "starfberry" && stage < 6 then 1 else if confuses then 1 else 0 :: Int
      ((ate, b'), draws) = runCounter (runEng dex (eatItem dex a True (Just a) Nothing) b)
      m' = monOf b' a
      raise st = max (-6) (min 6 (stage + st))
      boostedBy = lookup berry [("ganlonberry", bsDef), ("liechiberry", bsAtk), ("petayaberry", bsSpa), ("apicotberry", bsSpd), ("marangaberry", bsSpd)]
      stages x = [bsAtk x, bsDef x, bsSpa x, bsSpd x, bsSpe x]
      restorative = berry `elem` ["leppaberry", "aguavberry", "enigmaberry", "figyberry", "iapapaberry", "magoberry", "wikiberry", "oranberry"]
  if not ok0 then success else do
    ate === True
    draws === expectedDraws
    monItem m' === noItem
    monItemState m' === noEffectState
    monLastItem m' === itemIx
    assert (monUsedItemThisTurn m' && monAteBerry m')
    monPendingStaleness m' === (if restorative then StaleNone else StaleInternal)
    monStaleness m' === (if restorative then StaleInternal else StaleNone)
    monHp m' === expectedHp
    -- the confusion: a holder whose nature dislikes the berry is confused, one already confused stays; Persim cures it
    let confusedAfter = hasConf m'
    confusedAfter === (if berry == "persimberry" then False else confused || confuses)
    -- the status
    monStatus m' === (case (berry, status) of
      ("cheriberry", StatusPar) -> StatusNone
      ("aspearberry", StatusFrz) -> StatusNone
      ("rawstberry", StatusBrn) -> StatusNone
      ("pechaberry", s') | s' `elem` [StatusPsn, StatusTox] -> StatusNone
      _ -> status)
    -- the stages
    case (boostedBy, berry) of
      (Just sel, _) -> sel (monBoosts m') === raise mult
      (_, "starfberry") -> sum (stages (monBoosts m')) - sum (stages (monBoosts m)) === (if stage < 6 then min (2 * mult) (6 - stage) else 0)
      _ -> monBoosts m' === monBoosts m
    -- Leppa: the first slot has `pp0`
    if berry == "leppaberry"
      then msPP (monMoves m' SV.! 0) === (if msPP (monMoves m SV.! 0) < msMaxPP (monMoves m SV.! 0) then min (msMaxPP (monMoves m SV.! 0)) (msPP (monMoves m SV.! 0) + 10 * mult) else msPP (monMoves m SV.! 0))
      else fmap msPP (monMoves m') === fmap msPP (monMoves m)
    cover 4 "a confusion berry confused its holder" (ate && confuses)
    cover 4 "Ripen doubled a berry" (ripen && (eatHeal > 0 || isJust' boostedBy || berry == "starfberry"))
    cover 3 "Cheek Pouch healed" (ab == "cheekpouch" && cheek > 0 && monHp m < monMaxHp m)
    cover 2 "Leppa restored PP" (berry == "leppaberry" && pp0 < 5)
  where
    hasConf x = any (\(Volatile i _) -> i == fromEnum CConfusion) (SV.toList (monVolatiles x))
    isJust' = maybe False (const True)

-- | Fling's data of every item the dex accepts comes from the export ('Engine.Dex.cnFling'; slice 9j: no table is written by hand), and none is a case Fling does not
-- model: a volatile (King's Rock, Razor Fang: not accepted) or an @effect@ other than Mental Herb's. An item with no data cannot be flung.
flingData :: Dex -> Property
flingData dex = property $ do
  let items = [(i, ix) | i <- supportedItems dex, i /= "", Just ix <- [M.lookup i (dxItemIx dex)]]
      issues :: [(T.Text, String)]
      issues =
        [ (i, "no item") | (i, ix) <- items, Nothing <- [dxItems dex V.!? ix] ] ++
        [ (i, "fling data differs from the export")
        | (i, ix) <- items, Just cn <- [dxItems dex V.!? ix]
        , fmap fst' (flingOf dex ix) /= fmap flPower (cnFling cn) ] ++
        [ (i, "a volatile or an effect Fling does not model")
        | (i, ix) <- items, Just cn <- [dxItems dex V.!? ix], Just fd <- [cnFling cn]
        , maybe False (/= "flinch") (flVolatile fd) || (flEffect fd && i `notElem` ["mentalherb", "whiteherb"]) ]
        -- (slice 10e: the flinch of King's Rock and Razor Fang and White Herb's effect are modelled too: 'FlingVolatile', 'flingEffect')
      fst' (_, p) = p
  footnote ("items whose Fling data is not the Dex's: " ++ show issues)
  issues === []

-- ---------------------------------------------------------------------------
-- slice 9a

-- | 'playouts' over 'genFormeTeams': every state and step is checked as in 'pivotPlayouts', and 'formeStep' holds at each step (a species changes only
-- by a Tera forme change, a Disguise break or a faint's regression; a Busted Mimikyu stays Busted; a mask or plate holder keeps its item). The
-- coverage statements fail the property if the teams stop reaching the mechanics.
formePlayouts :: Dex -> Property
formePlayouts dex = property $ do
  (t1, t2) <- forAll (genFormeTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playFormes dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 2 "a Disguise broke in a step" (fsBusted seen > 0)
      cover 6 "an Ogerpon terastallized into its Tera forme" (fsTera seen > 0)
      cover 4 "a mask or plate holder kept its item against a foe that knows an item-taking move" (fsMaskTaken seen > 0)
      cover 3 "a Hoopa-Unbound used Hyperspace Fury" (fsHyperspace seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- slice 10i

-- | 'playouts' over 'genTenITeams': every state and step is checked as in 'pivotPlayouts', with the state invariants of slice 10i in 'checkBattle' (the formes of the slice are a
-- species and base species the abilities and moves give, the stats and the maximum HP follow the species, the once-only flags and Tera Shell's and Ice Face's states have their
-- owners, the @truant@ volatile its own) and the covers keep the generator reaching each forme change and boost.
tenIPlayouts :: Dex -> Property
tenIPlayouts dex = property $ do
  (t1, t2) <- forAll (genTenITeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playTenI dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 9 "a Minior changed forme" (tsMeteor seen > 0)
      cover 1.5 "a Palafin became Palafin-Hero" (tsHero seen > 0)
      cover 2.5 "a Terapagos became Terastal or Stellar" (tsTera seen > 0)
      cover 0.7 "Tera Shell resisted a hit" (tsShell seen > 0)
      cover 2 "an Ice Face broke or came back" (tsFace seen > 0)
      cover 1.5 "a Morpeko changed forme" (tsHunger seen > 0)
      cover 2.5 "a Gulp Missile forme came or went" (tsGulp seen > 0)
      cover 2.5 "a Meloetta changed forme" (tsRelic seen > 0)
      cover 6 "a once-only flag (Battle Bond, Supersweet Syrup, Intrepid Sword) was set" (tsFlags seen > 0)
      cover 1.5 "a Truant holder gained the volatile" (tsTruant seen > 0)
      cover 5 "a holder of a boost ability gained stages" (tsBoost seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- slice 9e

-- | 'playouts' over 'genSlotTeams': every state and step is checked as in 'pivotPlayouts', the slot-condition invariants of 'checkBattle' and
-- 'checkStep' included, and the teams reach each thing the slot conditions do (the coverage statements fail the property if they stop doing so).
slotPlayouts :: Dex -> Property
slotPlayouts dex = property $ do
  (t1, t2) <- forAll (genSlotTeams dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, seen) -> do
      cover 20 "a slot condition was set" (seenSlotSet seen > 0)
      cover 5 "a Wish landed on a Pokemon that had lost HP" (seenWishLanded seen > 0)
      cover 3 "a Healing Wish or Lunar Dance was used up by a Pokemon that switched in" (seenSlotUsed seen > 0)
      cover 1 "a Healing Wish or Lunar Dance waited through a switch-in that did not need it" (seenSlotWaited seen > 0)
      cover 8 "a Future Sight came due" (seenFutureHit seen > 0)
      cover 1 "a Future Sight came due from a user that had fainted" (seenFutureFromFainted seen > 0)
      cover 0.5 "a Future Sight stood in the slot of a Pokemon that had fainted" (seenFutureEmptySlot seen > 0)
      case request b of
        Finished _ -> success
        Awaiting {} -> footnote "playout ended without a result" >> failure

-- | Disguise (data/abilities.ts 969-1011) on the target of a damage, through 'damageMon' and the Update event, against a Pokemon of the same
-- species with no ability:
--
-- * an intact Mimikyu or Mimikyu-Totem with Disguise takes nothing from a Move's damage (the result is 0) and its ability state is busted; any other
--   effect's damage, and any other species holding Disguise, is the baseline's;
-- * after the Update event a busted one is its Busted forme, has lost exactly an eighth of its maximum HP (rounded down; at most what it had),
--   keeps Disguise, and a second Update changes nothing (the forme change is permanent and no longer a Mimikyu).
disguiseDamage :: Dex -> Property
disguiseDamage dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      spName <- forAll (Gen.frequency [(5, pure "mimikyu"), (1, pure "mimikyutotem"), (2, Gen.element (filter (`M.member` dxSpeciesIx dex) ["rotom", "pikachu", "arceus", "ogerpon"]))])
      cause <- forAll (Gen.frequency [(5, pure (EffectKey EffMove 0)), (3, Gen.element [EffectKey EffStatus (fromEnum CBrn), EffectKey EffStatus (fromEnum CPsn), EffectKey EffRecoil 0])])
      hpFrac <- forAll (Gen.int (Range.linear 1 100))
      let target = activeActor who b0
          spIx = fromMaybe 0 (M.lookup spName (dxSpeciesIx dex))
          m0 = monOf b0 target
          -- (slice 10 base: the species is worn through 'setSpeciesMon' and 'updateMaxHpMon', so the stats and the maximum HP are its own, as a forme change's
          -- `updateMaxHp` reads them from the set)
          spread0 = setSpreadOf b0 target
          -- (slice 10x: the Pokemon is not transformed: a transformed holder's Disguise is ignored, `notransform`, pokemon.ts 883)
          untransformed x = modTurn (\tn -> tn {mtTransformed = False, mtBaseMoves = SV.empty}) x {monMoves = if monTransformed x then monBaseMoves x else monMoves x}
          mk name = let worn = updateMaxHpMon (bFormat b0) dex spread0 ((setSpeciesMon (bFormat b0) dex spread0 spIx (withAbility dex name (untransformed m0))) {monBaseSpecies = spIx})
                     in worn {monHp = max 1 (monMaxHp worn * hpFrac `quot` 100)}
          hp0 = monHp (mk "disguise")
      amount <- forAll (Gen.frequency [(3, Gen.int (Range.linear 1 (max 1 hp0))), (3, Gen.int (Range.linear hp0 (2 * hp0 + 1)))])
      let start name = modifyMon target (const (mk name)) b0
          run name = let (((res, _), b'), _) = runCounter (runEng dex ((,) <$> damageMon dex target Nothing Nothing (Just cause) amount <*> pure ()) (start name))
                      in (res, monOf b' target)
          (resD, mD) = run "disguise"
          (resN, mN) = run "noability"
          intact = spName `elem` ["mimikyu", "mimikyutotem"]
          isMove = cause == EffectKey EffMove 0
      footnote ("species " ++ show spName ++ ", cause " ++ show cause ++ ", amount " ++ show amount ++ ", hp " ++ show hp0 ++ ": " ++ show (resD, monHp mD) ++ " against " ++ show (resN, monHp mN))
      if intact && isMove
        then do
          resD === Just 0
          monHp mD === hp0
          esA (monAbilityState mD) === 1
          -- the Update that follows
          let (((), b2), _) = runCounter (runEng dex (eachEvent dex EvUpdate) (modifyMon target (const mD) (start "disguise")))
              (((), b3), _) = runCounter (runEng dex (eachEvent dex EvUpdate) b2)
              m2 = monOf b2 target
              eighth = monMaxHp (mk "disguise") `quot` 8
              bustedId = if spName == "mimikyutotem" then "mimikyubustedtotem" else "mimikyubusted"
          spId (speciesData dex (monSpecies m2)) === bustedId
          monHp m2 === max 0 (hp0 - eighth)
          abilityId dex (monAbility m2) === "disguise"
          monOf b3 target === m2
        else do
          resD === resN
          (monHp mD, monStatus mD) === (monHp mN, monStatus mN)
          esA (monAbilityState mD) === esA (monAbilityState mN)
      cover 10 "an intact Mimikyu met a move's damage" (intact && isMove)
      cover 6 "an intact Mimikyu met another damage" (intact && not isMove)
      cover 5 "another species held Disguise" (not intact)

-- | slice 10i. Whether the Pokemon holds the volatile.
hasVolatileOf :: CondId -> Mon -> Bool
hasVolatileOf c m = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))

-- | The species gate ('Engine.Dex.speciesOf') against Showdown's species data, for the formes slice 9a lets in: a species with a @battleOnly@ base
-- is not a team member, nor is one whose required item (@requiredItem@, or none of @requiredItems@) is not a supported item (slice 10i: Shaymin-Sky is a team member);
-- every other species with @num > 0@ that is not nonstandard is, whatever its @forme@ (Rotom-Wash, Landorus-Therian, Hoopa-Unbound, ...).
speciesGate :: Dex -> Value -> Property
speciesGate dex speciesJson = withTests 1 $ property $ do
  let supported = Set.fromList (supportedSpecies dex)
      items = Set.fromList (supportedItems dex)
      toId = T.filter (`elem` ['a' .. 'z'] ++ ['0' .. '9']) . T.toLower
      entries = [(K.toText k, v) | Object o <- [speciesJson], (k, Object v) <- KM.toList o]
      field k v = KM.lookup k v
      truthy k v = case field k v of Just (Bool x) -> x; Just (String t) -> not (T.null t); Just (Number n) -> n /= 0; Just (Array _) -> True; Just (Object _) -> True; _ -> False
      required v = [toId n | Just (String n) <- [field "requiredItem" v]]
      requiredAny v = [toId n | Just (Array ns) <- [field "requiredItems" v], String n <- V.toList ns]
      itemsOk v = all (`Set.member` items) (required v) && (null (requiredAny v) || any (`Set.member` items) (requiredAny v))
      isNum v = case field "num" v of Just (Number n) -> n > 0; _ -> False
      candidate v = isNum v && not (truthy "isNonstandard" v) && not (truthy "battleOnly" v)
  mapM_ (\(k, v) -> do
    footnote ("species " ++ T.unpack k)
    if k == "shedinja" then assert (k `Set.member` supported)
    else if candidate v && itemsOk v then assert (k `Set.member` supported)
    else assert (not (k `Set.member` supported))) entries
  -- the formes the whitelist names are team members
  mapM_ (\k -> assert (k `Set.member` supported))
    ["ogerponwellspring", "ogerponcornerstone", "samurotthisui", "slowkinggalar", "landorustherian", "deoxysspeed", "weezinggalar", "tornadustherian", "hoopaunbound"
    , "ninetalesalola", "moltresgalar", "zapdosgalar", "goodrahisui", "rotomwash"]
-- | slice 10 base. @setSpecies@ and @clearVolatile@ (pokemon.ts 1409-1445, 1581): a Pokemon made to wear any species by 'setSpeciesMon' without a permanent change
-- (so its base species stays) has that species' types, the stats of the set's spread on it ('spreadStats') and its Spe as the cached speed, and 'revertForme' gives
-- back everything that the change moved: the Pokemon is as 'revertForme' alone leaves it.
revertFormeUndoes :: Dex -> Property
revertFormeUndoes dex = property $ do
  b <- someBattle dex
  who <- forAll Gen.enumBounded
  ix <- forAll (Gen.int (Range.linear 0 (SV.length (sMons (sideOf who b)) - 1)))
  other' <- forAll (Gen.element (supportedSpecies dex))
  let a = Actor who ix
      m0 = monOf b a
      fmt = bFormat b
      spread = setSpreadOf b a
      ns = M.findWithDefault 0 other' (dxSpeciesIx dex)
      nsp = speciesData dex ns
      m1 = setSpeciesMon fmt dex spread ns m0
      m2 = revertForme fmt dex spread m1
  -- (slice 10x: a transformed Pokemon's stored stats are its target's, not a forme's: pokemon.ts 1319-1322, so the property is about the others)
  if monTransformed m0 then success else do
   monSpecies m1 === ns
   (monType1 m1, monType2 m1) === (spType1 nsp, spType2 nsp)
   monStats m1 === snd (spreadStats fmt dex spread nsp)
   monSpeed m1 === stSpe (monStats m1)
   monBaseSpecies m1 === monBaseSpecies m0
   -- (the Pokemon as clearVolatile alone leaves it: a Libero or Protean type is undone by it too)
   m2 === revertForme fmt dex spread m0
   -- (slice 10h: the cached speed is the reverted stats' Spe; it is not m0's, whose stored stats a Power Split, Guard Split, Speed Swap or Power Trick may have written)
   monSpeed m2 === stSpe (monStats m2)
   cover 30 "another species" (ns /= monSpecies m0)

-- | A battle a few steps in with both active Pokemon in play with HP, for the slot-condition properties, with what could touch the slot conditions'
-- targets taken away: no field, no side conditions, and no ability, item, volatile or status on any Pokemon.
slotBattle :: Dex -> PropertyT IO (Maybe (Battle, Player))
slotBattle dex = fmap (\(b0, who) -> (cleaned b0, who)) <$> reachedBattle dex
  where
    cleaned b0 =
      let strip m = refreshMonHeard dex (withAbility dex "noability" m) {monStatus = if monFainted m then monStatus m else StatusNone, monStatusState = noEffectState}
          side s = s {sConds = SV.empty, sSlotConds = SV.empty, sMons = SV.map strip (sMons s)}
       in refreshHeard dex b0 {bField = noField, bP1 = side (bP1 b0), bP2 = side (bP2 b0)}

-- | The slot condition with this id, as the state holds it for a side: the key of its state.
slotKey :: Dex -> T.Text -> EffectKey
slotKey dex name = EffectKey EffSlotCond (fromMaybe (-1) (M.lookup name (dxFieldIx dex)))

slotStateOf :: Dex -> T.Text -> Player -> Battle -> Maybe EffectState
slotStateOf dex name p b = case slotKey dex name of
  EffectKey _ i -> case [st | CondEntry j st <- SV.toList (sSlotConds (sideOf p b)), j == i] of
    st : _ -> Just st
    [] -> Nothing

-- | Put another living member of a side in its active slot (the slot condition stays where it is): as a switch-in does, without its events.
swapOccupant :: Player -> Int -> Battle -> Battle
swapOccupant p o b =
  let old = activeOrig (sideOf p b)
      slots = sSlots (sideOf p b)
      slots' = case U.elemIndex o slots of
        Just i | i /= 0 -> slots U.// [(0, o), (i, old)]
        _ -> slots
   in modifyMon (Actor p o) (\m -> m {monActive = True}) (modifyMon (Actor p old) (\m -> m {monActive = False}) (modifySide p (\s -> s {sSlots = slots'}) b))

-- | Wish (data/moves.ts 20922-20959). Made on turn t0 by a user, it does nothing at that turn's residual, and lands at the residual of the first later turn
-- t whose overflowed count @(t - 1) mod 256@ is greater than @(t0 - 1) mod 256@ (gen >= 8, @getOverflowedTurnCount@): healing the Pokemon in the slot (whoever
-- it is by then) by half of the user's maximum HP, at least 1, up to its own maximum, and the condition is gone. Made on the 256th turn it never lands (the
-- count wraps to 0). A second Wish on a slot that has one fails and changes nothing. No draw is made.
wishTiming :: Dex -> Property
wishTiming dex = property $ do
  r <- slotBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      t0 <- forAll (Gen.frequency [(3, Gen.int (Range.linear 1 5)), (4, Gen.int (Range.linear 250 262)), (2, Gen.int (Range.linear 1 600))])
      swapIn <- forAll Gen.bool
      let user = activeActor who b0
          bench = [o | (o, m) <- zip [0 ..] (SV.toList (sMons (sideOf who b0))), not (monActive m), monHp m > 0]
          (b1, holder) = case (swapIn, bench) of
            (True, o : _) -> (swapOccupant who o b0, Actor who o)
            _ -> (b0, user)
      hp0 <- forAll (Gen.int (Range.linear 1 (monMaxHp (monOf b1 holder))))
      let key = slotKey dex "wish"
          EffectKey _ wid = key
          setUp = do
            ok1 <- addSlotCondition dex who wid user
            again1 <- addSlotCondition dex who wid user
            pure (ok1, again1)
          start = modifyMon holder (\m -> m {monHp = hp0}) b1 {bTurn = t0}
          ((ok, again), bSet) = fst (runCounter (runEng dex setUp start))
          amount = max 1 (monMaxHp (monOf b0 user) `quot` 2)
          residual b t = runCounter (runEng dex (fieldEvent dex EvResidual Nothing) b {bTurn = t})
          -- the turns after the Wish: when it is due, the first t with (t - 1) mod 256 > (t0 - 1) mod 256
          due t = (t - 1) `mod` 256 > (t0 - 1) `mod` 256
          go _ [] = success
          go (b, landed) (t : ts) = do
            let (((), b'), draws) = residual b t
                landsNow = not landed && due t
                hp = monHp (monOf b holder)
                expectedHp = if landsNow then min (monMaxHp (monOf b holder)) (hp + amount) else hp
            draws === 0
            monHp (monOf b' holder) === expectedHp
            (slotStateOf dex "wish" who b' == Nothing) === (landed || landsNow)
            go (b', landed || landsNow) ts
      ok === True
      again === False
      assert (slotStateOf dex "wish" who bSet /= Nothing)
      go (bSet, False) [t0 .. t0 + 4]

-- | Future Sight (data/moves.ts 6397-6430, data/conditions.ts 379-420). Set on turn t0 against a slot by a user on the other side, its @futuremove@ comes
-- due at the first residual whose overflowed count reaches @t0 + 1@ (`endingTurn = (turn - 1) + 2`): two turns on, and never when @t0 + 1 >= 256@. The
-- hit is then made exactly once, by the user that set it (whether in play or not), on the Pokemon in the slot, unless that Pokemon has fainted; the
-- condition is gone afterwards either way. A second Future Sight on the slot fails and changes nothing. The hit itself (@trySpreadMoveHit@) is given
-- to the Residual event as a stand-in that counts: the source's Attack stage and the target's Speed stage each go up by one.
futureTiming :: Dex -> Property
futureTiming dex = property $ do
  r <- slotBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      t0 <- forAll (Gen.frequency [(3, Gen.int (Range.linear 1 5)), (4, Gen.int (Range.linear 250 262)), (2, Gen.int (Range.linear 1 600))])
      faintedHolder <- forAll (Gen.frequency [(1, pure True), (4, pure False)])
      benchUser <- forAll Gen.bool
      -- slice 10j: Doom Desire (data/moves.ts 3852) sets the same condition with its own move: the hit that comes due is the move that was set
      fm <- forAll (Gen.element ["futuresight", "doomdesire" :: T.Text])
      let user0 = activeActor (other who) b0
          benchedUsers = [o | (o, m) <- zip [0 ..] (SV.toList (sMons (sideOf (other who) b0))), not (monActive m), monHp m > 0]
          (b1, user) = case (benchUser, benchedUsers) of
            -- (a user that is benched or fainted by the time the hit is made: its stats are what the hit reads)
            (True, o : _) -> (b0, Actor (other who) o)
            _ -> (b0, user0)
          holder = activeActor who b1
          b2 = if faintedHolder then modifyMon holder (\m -> m {monFainted = True, monHp = 0, monActive = False}) b1 else b1
          -- (the stand-in raises the source's Attack by 2 for Doom Desire, 1 for Future Sight)
          hit src tgt hm = EM.modify' (modifyMon src (\m -> m {monBoosts = (monBoosts m) {bsAtk = bsAtk (monBoosts m) + (if mvId hm == "doomdesire" then 2 else 1)}}) . modifyMon tgt (\m -> m {monBoosts = (monBoosts m) {bsSpe = bsSpe (monBoosts m) + 1}}))
          setMove = dxMoves dex V.! M.findWithDefault 0 fm (dxMoveIx dex)
          setUp = do
            ok1 <- futureSightTry dex user holder setMove
            again1 <- futureSightTry dex user holder setMove
            pure (ok1, again1)
          ((ok, again), bSet) = fst (runCounter (runEng dex setUp b2 {bTurn = t0}))
          residual b t = runCounter (runEng dex (fieldEventWith dex (Just hit) EvResidual Nothing) b {bTurn = t})
          due t = (t - 1) `mod` 256 >= t0 + 1
          go _ [] = success
          go (b, done) (t : ts) = do
            let (((), b'), draws) = residual b t
                now = not done && due t
                atkOf bb = bsAtk (monBoosts (monOf bb user))
                speOf bb = bsSpe (monBoosts (monOf bb holder))
                hitNow = now && not faintedHolder
            draws === 0
            atkOf b' - atkOf b === (if hitNow then (if fm == "doomdesire" then 2 else 1) else 0)
            speOf b' - speOf b === fromEnum hitNow
            (slotStateOf dex "futuremove" who b' == Nothing) === (done || now)
            go (b', done || now) ts
      ok === True
      again === False
      assert (slotStateOf dex "futuremove" who bSet /= Nothing)
      go (bSet, False) [t0 .. t0 + 4]

-- | Healing Wish and Lunar Dance (data/moves.ts 8354-8387, 10570-10603): when a Pokemon switches into a slot that holds one (the SwitchIn event for
-- it), and has not fainted, a Pokemon below its maximum HP or with a status (or, for Lunar Dance, with a move short of PP) is healed to the maximum,
-- cured, has its PP restored (Lunar Dance only), and the condition ends. A Pokemon that needs none of that leaves it waiting, and one that has fainted
-- too. Nothing else changes, and no draw is made.
healingWishSwap :: Dex -> Property
healingWishSwap dex = property $ do
  r <- slotBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      name <- forAll (Gen.element ["healingwish", "lunardance" :: T.Text])
      let holder = activeActor who b0
          m0 = monOf b0 holder
      fainted <- forAll (Gen.frequency [(1, pure True), (6, pure False)])
      hp <- forAll (Gen.frequency [(2, pure (monMaxHp m0)), (3, Gen.int (Range.linear 1 (monMaxHp m0)))])
      status <- forAll (Gen.element [StatusNone, StatusNone, StatusBrn, StatusPar, StatusPsn, StatusTox, StatusFrz])
      ppUsed <- forAll (Gen.list (Range.singleton (SV.length (monMoves m0))) (Gen.frequency [(3, pure 0), (2, Gen.int (Range.linear 0 8))]))
      let moves' = SV.fromList [ms {msPP = max 0 (msMaxPP ms - used)} | (ms, used) <- zip (SV.toList (monMoves m0)) ppUsed]
          shaped = modifyMon holder (refreshMonHeard dex . \m -> if fainted then m {monFainted = True, monHp = 0, monMoves = moves'} else m {monHp = hp, monStatus = status, monMoves = moves'}) b0
          m1 = monOf shaped holder
          EffectKey _ cid = slotKey dex name
          lunar = name == "lunardance"
          needs = not fainted && (monHp m1 < monMaxHp m1 || monStatus m1 /= StatusNone || (lunar && any (\ms -> msPP ms < msMaxPP ms) (SV.toList (monMoves m1))))
          run = do
            _ <- addSlotCondition dex who cid holder
            fieldEvent dex EvSwitchIn (Just [holder])
          (((), b'), draws) = runCounter (runEng dex run shaped)
          m' = monOf b' holder
      draws === 0
      (slotStateOf dex name who b' == Nothing) === needs
      if needs
        then do
          monHp m' === monMaxHp m1
          monStatus m' === StatusNone
          (if lunar then map msPP (SV.toList (monMoves m')) else map msPP (SV.toList (monMoves m1))) === (if lunar then map msMaxPP (SV.toList (monMoves m1)) else map msPP (SV.toList (monMoves m1)))
        else m' === m1

-- ---------------------------------------------------------------------------
-- slice 10d

-- | A Pokemon with no status, volatile, ability or item, and no types when asked: the clean target of the slice 10d properties.
clean10d :: Dex -> Mon -> Mon
clean10d dex m = refreshMonHeard dex (withAbility dex "noability" m) {monStatus = StatusNone, monStatusState = noEffectState, monTerastallized = False}

-- | A battle with no weather, terrain, pseudo-weather, side condition or slot condition: nothing else has a Residual handler that could tie with the one under test (a tie
-- draws `random(s, e)` in the sort, battle.ts 795-801).
quietField10d :: Battle -> Battle
quietField10d b = modifySide P1 clear (modifySide P2 clear b {bField = noField})
  where clear sd = sd {sConds = SV.empty, sSlotConds = SV.empty, sCondsHeard = EvMask 0 0, sSlotHeard = EvMask 0 0}

-- | Earth Eater (a Ground move), Lightning Rod and Motor Drive (an Electric move) stop a move at @TryHit@ (data/abilities.ts 1133, 2344, 2736), before
-- the accuracy roll and every effect: the target is unchanged except for the HP Earth Eater heals, the Special Attack Lightning Rod raises and the
-- Speed Motor Drive raises (by one stage at most); the user loses no HP; no draw is made.
absorbs10d :: Dex -> Property
absorbs10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      ability <- forAll (Gen.element ["eartheater", "lightningrod", "motordrive" :: T.Text])
      let user = activeActor (other who) b0
          target = activeActor who b0
          ty = if ability == "eartheater" then "Ground" else "Electric"
          stat = if ability == "lightningrod" then BSpa else BSpe
          -- (a move with `hasCrashDamage` (Supercell Slam, data/moves.ts 940, 8913, 9855) hurts its user in `onMoveFail` when it is blocked too: exempt)
          eligible = [(i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), mvSupported mv, mrTarget (mvRule mv) == TargetFoe, typeIsNamed dex (mvType mv) ty, not (mrCrashDamage (mvRule mv))]
      (ix, mv) <- forAll (Gen.element eligible)
      let b1 = modifyMon target (withAbility dex ability) (modifyMon user (\m -> (clean10d dex m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b0) {bQueue = SV.empty}
          (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat b1) dex user 0) b1)
          t0 = monOf b1 target
          t1 = monOf b' target
          norm x = modTurn (\t -> t {mtStatsRaisedThisTurn = False}) x {monHp = 0, monBoosts = setBoostOf stat 0 (monBoosts x)}
      footnote (T.unpack (mvId mv) ++ " into " ++ T.unpack ability ++ ", draws " ++ show draws)
      draws === []
      monHp (monOf b' user) === monHp (monOf b1 user)
      assert (norm t0 == norm t1)
      if ability == "eartheater"
        then assert (monHp t1 >= monHp t0 && monBoosts t1 == monBoosts t0)
        else assert (monHp t1 == monHp t0 && boostOf stat (monBoosts t1) >= boostOf stat (monBoosts t0) && boostOf stat (monBoosts t1) <= boostOf stat (monBoosts t0) + 1)

-- | @setStatus@ (pokemon.ts 1708-1771): `!(source?.hasAbilityByName('corrosion') && ['tox', 'psn'].includes(status.id))` skips the immunity step (the type table
-- and the Immunity event) and nothing else. So where a poisoner with no ability succeeds, one with Corrosion succeeds with the same result; where the target
-- has a type the table protects (Poison, Steel) the first fails; and for any other target the two agree.
corrosionHolds :: Dex -> Property
corrosionHolds dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      st <- forAll (Gen.element [Psn, Tox])
      ty <- forAll (Gen.element ["Poison", "Steel", "Poison", "Steel", "Water", "Fire", "Grass", "Normal" :: T.Text])
      let src = activeActor (other who) b0
          tgt = activeActor who b0
          tIx = fromMaybe (-1) (V.findIndex (== ty) (dxTypeNames dex))
          prep ab = modifyMon src (withAbility dex ab) (modifyMon tgt (\m -> (clean10d dex m) {monType1 = tIx, monType2 = noType}) b0) {bQueue = SV.empty}
          run ab = fst (runTape [] (runEng dex (trySetStatusFx dex tgt st (Just src) Nothing) (prep ab)))
          (okC, bC) = run "corrosion"
          (ok0, bN) = run "noability"
          blocked = ty `elem` ["Poison", "Steel"]
      footnote ("a " ++ T.unpack ty ++ " target: with Corrosion " ++ show okC ++ ", without " ++ show ok0)
      if blocked then ok0 === False else okC === ok0
      if ok0 then (okC === True) >> (monOf bC tgt === monOf bN tgt) else success
      -- (the Corrosion case lets a protected type through unless the field refuses the status: Misty Terrain, or a Pokemon already poisoned)
      if blocked && fTerrain (bField b0) == noCond then okC === True else success

-- | The status and volatile guards (data/abilities.ts 2097, 2369, 2502, 213, 3009, 3145). At @SetStatus@ Immunity refuses psn and tox, Limber par, Magma Armor
-- frz (through the Immunity event) and Comatose every status; every other status goes as it does for a Pokemon with no ability. Own Tempo refuses the
-- confusion volatile and Oblivious attract. Their @Update@ removes what they refuse: the status (not Comatose's: it has no Update), Own Tempo's confusion,
-- Oblivious's attract and taunt.
statusGuards10d :: Dex -> Property
statusGuards10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      (ability, refused, cures) <- forAll (Gen.element
        [ ("immunity" :: T.Text, [Psn, Tox], [Psn, Tox]), ("limber", [Par], [Par]), ("magmaarmor", [Frz], [Frz])
        , ("comatose", [Brn, Par, Psn, Tox, Frz, Slp], []) ])
      st <- forAll (Gen.element [Brn, Par, Psn, Tox, Frz, Slp])
      let src = activeActor (other who) b0
          tgt = activeActor who b0
          untyped m = (clean10d dex m) {monType1 = noType, monType2 = noType}
          prep ab = modifyMon src (withAbility dex "noability") (modifyMon tgt (\m -> withAbility dex ab (untyped m)) b0) {bQueue = SV.empty}
          set ab = fst (runTape [] (runEng dex (trySetStatusFx dex tgt st (Just src) Nothing) (prep ab)))
          (okG, bG) = set ability
          (ok0, bN) = set "noability"
          asMon s = case s of Brn -> StatusBrn; Par -> StatusPar; Psn -> StatusPsn; Tox -> StatusTox; Frz -> StatusFrz; Slp -> StatusSlp
      footnote (T.unpack ability ++ " against " ++ show st ++ ": " ++ show okG ++ ", with no ability " ++ show ok0)
      if st `elem` refused
        then okG === False >> monStatus (monOf bG tgt) === StatusNone
        else okG === ok0 >> withAbility dex "noability" (monOf bG tgt) === withAbility dex "noability" (monOf bN tgt)
      -- Update: a holder that has the status (it got the ability afterwards) is cured of what the ability cures and of nothing else
      let ill ab = modifyMon src (withAbility dex "noability") (modifyMon tgt (\m -> (withAbility dex ab (untyped m)) {monStatus = asMon st}) b0)
          after ab = snd (fst (runTape [] (runEng dex (eachEvent dex EvUpdate) (ill ab) {bQueue = SV.empty})))
          cured = monStatus (monOf (after ability) tgt) == StatusNone
      cured === (st `elem` cures)
      monStatus (monOf (after "noability") tgt) === asMon st
      -- the volatiles
      (vab, vol, vols) <- forAll (Gen.element
        [ ("owntempo" :: T.Text, CConfusion, [CConfusion]), ("oblivious", CAttract, [CAttract, CTaunt]) ])
      held <- forAll (Gen.element vols)
      let vtgt ab = modifyMon src (withAbility dex "noability") (modifyMon tgt (\m -> withAbility dex ab (untyped m)) b0) {bQueue = SV.empty}
          added ab = fst (runTape [] (runEng dex (addVolatile dex tgt vol) (vtgt ab)))
          (vOk, vB) = added vab
          hasVol c m = any (\(Volatile i _) -> i == fromEnum c) (SV.toList (monVolatiles m))
          -- the volatile is added the way a move adds it (with its source: Attract's state names it), by a foe of the opposite gender, before the ability arrives
          withVol ab =
            let b1 = modifyMon tgt (\m -> m {monGender = GenderM}) (modifyMon src (\m -> m {monGender = GenderF}) (vtgt "noability"))
                bV = snd (fst (runTape [] (runEng dex (addVolatileSrc dex tgt held (Just src) Nothing Nothing) b1)))
             in modifyMon tgt (\m -> m {monAbility = abilityIx dex ab, monBaseAbility = abilityIx dex ab}) bV
          afterV ab = snd (fst (runTape [] (runEng dex (eachEvent dex EvUpdate) (withVol ab))))
      footnote (T.unpack vab ++ " against the volatile " ++ show vol ++ ": " ++ show vOk)
      vOk === False
      assert (not (hasVol vol (monOf vB tgt)))
      -- (when the volatile could be added at all: Misty Terrain refuses a confusion)
      if hasVol held (monOf (withVol "noability") tgt)
        then assert (not (hasVol held (monOf (afterV vab) tgt))) >> assert (hasVol held (monOf (afterV "noability") tgt))
        else success

-- | Liquid Ooze (data/abilities.ts 2403): `onSourceTryHeal` with the effect drain, leechseed or strengthsap damages the healer by the heal and returns 0.
-- The event runs before the full-HP test, so the healer is hurt even at full HP. Without the ability the heal only raises the healer's HP.
liquidOoze10d :: Dex -> Property
liquidOoze10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      amount <- forAll (Gen.int (Range.linear 1 400))
      cause <- forAll (Gen.element [drainCause, Just (EffectKey EffVolatile (fromEnum CLeechSeed))])
      ooze <- forAll Gen.bool
      let healer = activeActor (other who) b0
          holder = activeActor who b0
          b1 = modifyMon holder (withAbility dex (if ooze then "liquidooze" else "noability")) (modifyMon healer (clean10d dex) b0) {bQueue = SV.empty}
          ((res, b'), draws) = runTape [] (runEng dex (battleHeal dex healer (Just holder) Nothing cause amount) b1)
          h0 = monHp (monOf b1 healer)
          h1 = monHp (monOf b' healer)
      draws === []
      monOf b' holder === monOf b1 holder
      if ooze
        then do
          res === False
          h0 - h1 === min amount h0
        else assert (h1 >= h0)

-- | Queenly Majesty (data/abilities.ts 3717) and Damp (811) stop the move at @TryMove@, after the PP and before the accuracy roll and every effect: the
-- user's move on the holder (a move with priority above 0.1 for Queenly Majesty; Explosion, Self-Destruct, Misty Explosion and Mind Blown for Damp, whichever
-- Pokemon holds Damp) changes the target not at all, leaves the user's HP alone (no recoil, no self-faint) and draws nothing.
moveStoppers10d :: Dex -> Property
moveStoppers10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      ability <- forAll (Gen.element ["queenlymajesty", "damp" :: T.Text])
      damper <- forAll Gen.bool
      let user = activeActor (other who) b0
          target = activeActor who b0
          holderIs = if ability == "damp" && damper then user else target
          stopped mv = mvSupported mv && mrTarget (mvRule mv) == TargetFoe
            && (if ability == "queenlymajesty" then mvPriority mv > 0 else mvId mv `elem` ["explosion", "selfdestruct", "mistyexplosion", "mindblown"])
          eligible = [(i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), stopped mv]
      if null eligible then success else do
        (ix, mv) <- forAll (Gen.element eligible)
        let prepared m = (clean10d dex m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}
            b1 = modifyMon holderIs (withAbility dex ability) (modifyMon target (clean10d dex) (modifyMon user prepared b0)) {bQueue = SV.empty}
            b2 = refreshHeard dex (if holderIs == user then modifyMon user (\m -> (withAbility dex ability m) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b1 else b1)
            (((), b'), draws) = runTape [] (runEng dex (runMove (bFormat b2) dex user 0) b2)
        footnote (T.unpack (mvId mv) ++ " against " ++ T.unpack ability ++ ", draws " ++ show draws)
        draws === []
        monOf b' target === monOf b2 target
        monHp (monOf b' user) === monHp (monOf b2 user)

-- | Rock Head (data/abilities.ts 3907): `onDamage` with the effect recoil returns null, so a move with recoil costs its holder nothing.
rockHead10d :: Dex -> Property
rockHead10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let user = activeActor (other who) b0
          target = activeActor who b0
          eligible = [(i, mv) | (i, mv) <- zip [0 ..] (V.toList (dxMoves dex)), mvSupported mv, mrRecoil (mvRule mv) /= Nothing, mrTarget (mvRule mv) == TargetFoe]
      if null eligible then success else do
        (ix, mv) <- forAll (Gen.element eligible)
        seeds <- forAll (Gen.list (Range.singleton 40) (Gen.int (Range.linear 0 1000)))
        let b1 = modifyMon target (clean10d dex) (modifyMon user (\m -> (withAbility dex "rockhead" (clean10d dex m)) {monMoves = SV.singleton (MoveSlot ix 5 5 False False)}) b0) {bQueue = SV.empty}
            (((), b'), _) = runTape seeds (runEng dex (runMove (bFormat b1) dex user 0) b1)
        footnote (T.unpack (mvId mv))
        monHp (monOf b' user) === monHp (monOf b1 user)

-- | Moody (data/abilities.ts 2702): at Residual one `sample` over the stats below +6 gives a +2 and a second over the stats above -6 other than that one gives a
-- -1 (accuracy and evasion are never in them). So the draws are `random(k)` for the candidate lists that are not empty, the change has at most one raise and
-- one drop on different stats, and the other stats and accuracy and evasion stay.
moody10d :: Dex -> Property
moody10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      vals <- forAll (Gen.list (Range.singleton 5) (Gen.frequency [(3, Gen.int (Range.linear (-6) 6)), (2, Gen.element [6, -6])]))
      seeds <- forAll (Gen.list (Range.singleton 8) (Gen.int (Range.linear 0 1000)))
      let holder = activeActor who b0
          foe = activeActor (other who) b0
          stats = [BAtk, BDef, BSpa, BSpd, BSpe]
          bs0 = foldl (\bs (s, v) -> setBoostOf s v bs) (monBoosts (monOf b0 holder)) (zip stats vals)
          quiet = quietField10d (b0 {bQueue = SV.empty})
          b1 = modifyMon foe (clean10d dex) (modifyMon holder (\m -> (withAbility dex "moody" (clean10d dex m)) {monBoosts = bs0}) quiet)
          (((), b'), draws) = runTape seeds (runEng dex (fieldEvent dex EvResidual Nothing) b1)
          after = monBoosts (monOf b' holder)
          deltas = [(s, boostOf s after - boostOf s bs0) | s <- stats]
          ups = length [() | s <- stats, boostOf s bs0 < 6]
          downs = length [() | s <- stats, boostOf s bs0 > -6]
          raised = [(s, d) | (s, d) <- deltas, d > 0]
          lowered = [(s, d) | (s, d) <- deltas, d < 0]
      footnote ("boosts " ++ show vals ++ ", draws " ++ show draws ++ ", deltas " ++ show deltas)
      (\m -> (monHp m, monStatus m, monBoosts m, monItem m)) (monOf b' foe) === (\m -> (monHp m, monStatus m, monBoosts m, monItem m)) (monOf b1 foe)
      -- the draws: one per list that is not empty, the second list one shorter when the first stat was also in it
      assert (all ((== 0) . fst) draws)
      case draws of
        [] -> ups === 0 >> downs === 0
        [(0, k1)] -> assert ((ups == 0 && k1 == downs) || (ups > 0 && k1 == ups && downs <= 1))
        [(0, k1), (0, k2)] -> k1 === ups >> assert (k2 == downs || k2 == downs - 1)
        _ -> footnote "more draws than the two samples" >> failure
      assert (length raised <= 1 && length lowered <= 1)
      assert (all (\(_, d) -> d <= 2) raised && all (\(_, d) -> d >= -1) lowered)
      assert (all (\(s, _) -> s `notElem` map fst lowered) raised)
      boostOf BAccuracy after === boostOf BAccuracy bs0
      boostOf BEvasion after === boostOf BEvasion bs0

-- | Pickup (data/abilities.ts 3263): a holder with no item picks the foe's @lastItem@ when the foe @usedItemThisTurn@: one `sample` over the one candidate
-- (a draw of `random(1)`), the foe's lastItem is cleared and the holder holds the item. With an item of its own, or a foe that did not use one, nothing
-- happens and nothing is drawn (the speed-tie draws of the Residual sort are `random(s, e)` with e >= 2, so a `(0, 1)` draw is the sample).
pickup10d :: Dex -> Property
pickup10d dex = property $ do
  r <- reachedBattle dex
  case r of
    Nothing -> success
    Just (b0, who) -> do
      let candidates = [i | n <- ["lifeorb", "rockyhelmet", "focussash", "scopelens", "mentalherb"], Just i <- [M.lookup n (dxItemIx dex)]]
      lastIt <- forAll (Gen.element (noItem : candidates))
      used <- forAll Gen.bool
      holds <- forAll Gen.bool
      let holder = activeActor who b0
          foe = activeActor (other who) b0
          quiet = quietField10d (b0 {bQueue = SV.empty})
          withItem m = if holds then m {monItem = case candidates of (i : _) -> i; [] -> noItem} else m {monItem = noItem}
          b1 = modifyMon foe (\m -> modTurn (\t -> t {mtLastItem = lastIt, mtUsedItemThisTurn = used}) (clean10d dex m))
                 (modifyMon holder (\m -> withItem ((withAbility dex "pickup" (clean10d dex m)) {monItem = noItem})) quiet)
          (((), b'), draws) = runTape [] (runEng dex (fieldEvent dex EvResidual Nothing) b1)
          picks = length [() | d <- draws, d == (0, 1)]
          takes = not holds && used && lastIt /= noItem
      footnote ("last item " ++ show lastIt ++ ", used " ++ show used ++ ", holds " ++ show holds ++ ", draws " ++ show draws)
      picks === (if takes then 1 else 0)
      if takes
        then do
          monItem (monOf b' holder) === lastIt
          monLastItem (monOf b' foe) === noItem
        else do
          monItem (monOf b' holder) === monItem (monOf b1 holder)
          monLastItem (monOf b' foe) === monLastItem (monOf b1 foe)

-- | slice 10d. 'playouts' over 'genTeams10d': the invariants of 'checkBattle' and 'checkStep' at every state and step. It has no cover threshold: the generator gives the abilities
-- most sets, and the properties above check what each one does.
playouts10d :: Dex -> Property
playouts10d dex = property $ do
  (t1, t2) <- forAll (genTeams10d dex)
  seed <- forAll (Gen.word64 Range.linearBounded)
  case fst (runSample (mkSMGen seed) (playChecked dex t1 t2)) of
    Left e -> footnote e >> failure
    Right (b, _) -> case request b of
      Finished _ -> success
      Awaiting {} -> footnote "playout ended without a result" >> failure

-- | The optional fields of a set take Showdown's defaults, whichever way they are left out. `Pokemon`'s constructor (pokemon.ts 351-421, 442-473, 1987-1989) reads an
-- absent, null or empty `nature` as the empty nature (no plus and no minus stat), a missing or zero `level` as 100, missing `evs` and `ivs` (or stats) as 0 and 31,
-- an empty `ability`, `item`, `gender` and `teraType` as none (the species decides the last two), and ignores `name` and `happiness`. So two teams whose sets differ
-- only in how a default is spelled (left out, null, empty, or the default itself, a neutral nature among them) must play the same battle on the same draws and choices,
-- apart from which neutral nature's index a set holds; and a set with no nature must have a spread that raises and lowers no stat. The spellings are Showdown's
-- defaults, not values read off the engine.
setDefaults :: Dex -> Property
setDefaults dex = property $ do
  kits <- forAll (Gen.list (Range.linear 1 6) genKit)
  let n = length kits
  fa <- forAll (Gen.list (Range.singleton n) genSpelling)
  fb <- forAll (Gen.list (Range.singleton n) genSpelling)
  seed <- forAll (Gen.word64 Range.linearBounded)
  steps <- forAll (Gen.int (Range.linear 0 120))
  let team fs = parseTeam dex (Array (V.fromList (zipWith setJson kits fs)))
  ta <- evalEither (team fa)
  tb <- evalEither (team fb)
  let run t = fst (runSample (mkSMGen seed) (startBattle dex t ta >>= advanceWhile dex steps (const True)))
      scrub b = b {bP1 = s' (bP1 b), bP2 = s' (bP2 b)}
      s' sd = sd {sSetSpreads = SV.map (\sp -> sp {spNature = 0}) (sSetSpreads sd)}
  ra <- evalEither (run ta)
  rb <- evalEither (run tb)
  scrub ra === scrub rb
  -- a set whose nature is left out holds a nature with no plus and no minus stat
  b0 <- pure (fst (runSample (mkSMGen seed) (startBattle dex ta ta)))
  sequence_ [ assert (natPlus nd < 0 && natMinus nd < 0)
            | (k, sp) <- zip kits (SV.toList (sSetSpreads (sideOf P1 b0))), listToMaybe (kitUses k) == Just False
            , let nd = dxNatures dex V.! spNature sp ]
  where
    neutral = [nm | (nm, i) <- M.toList (dxNatureIx dex), natPlus (dxNatures dex V.! i) < 0, natMinus (dxNatures dex V.! i) < 0]
    genSpelling = Gen.list (Range.singleton 10) (Gen.int (Range.linear 0 4))
    genKit = do
      sp <- Gen.element (supportedSpecies dex)
      ms <- Gen.list (Range.linear 1 4) (Gen.element (supportedMoves dex))
      ab <- Gen.element (supportedAbilities dex)
      it <- Gen.element (supportedItems dex)
      nat <- Gen.element (M.keys (dxNatureIx dex))
      neu <- Gen.element neutral
      lvl <- Gen.int (Range.linear 1 100)
      evs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 252))
      ivs <- Gen.list (Range.singleton 6) (Gen.int (Range.linear 0 31))
      g <- Gen.element ["M", "F"]
      tera <- Gen.element ["Fire", "Stellar", "Water"]
      uses <- Gen.list (Range.singleton 8) Gen.bool
      pure (SetKit sp (nub ms) ab it nat neu lvl evs ivs g tera uses)

-- | The values of one set that setDefaults varies.
data SetKit = SetKit
  { kitSpecies :: T.Text, kitMoves :: [T.Text], kitAbility :: T.Text, kitItem :: T.Text, kitNature :: T.Text, kitNeutral :: T.Text, kitLevel :: Int
  , kitEvs :: [Int], kitIvs :: [Int], kitGender :: T.Text, kitTera :: T.Text
  , kitUses :: [Bool]
  -- ^ nature, level, evs, ivs, ability, item, gender, teraType: True when the set takes its own value, False when it takes a default spelling
  }
  deriving (Show)

-- | The JSON of a set: a field that takes its default is spelled in the way picked (an index into that field's spellings of the default).
setJson :: SetKit -> [Int] -> Value
setJson k spelling = Object (KM.fromList (concat
  [ [("species", String (kitSpecies k)), ("moves", Array (V.fromList (map String (kitMoves k))))]
  , field "nature" 0 (String (kitNature k)) [Nothing, Just Null, Just (String ""), Just (String (kitNeutral k)), Nothing]
  , field "level" 1 (Number (fromIntegral (kitLevel k))) [Nothing, Just Null, Just (Number 0), Just (Number 100), Nothing]
  , field "evs" 2 (stats (kitEvs k)) [Nothing, Just Null, Just (Object KM.empty), Just (stats (replicate 6 0)), Just (Object (KM.fromList [("atk", Null)]))]
  , field "ivs" 3 (stats (kitIvs k)) [Nothing, Just Null, Just (Object KM.empty), Just (stats (replicate 6 31)), Just (Object (KM.fromList [("spe", Null)]))]
  , field "ability" 4 (String (kitAbility k)) [Nothing, Just Null, Just (String ""), Just (String "noability"), Just (String "No Ability")]
  , field "item" 5 (String (kitItem k)) [Nothing, Just Null, Just (String ""), Just (String ""), Nothing]
  , field "gender" 6 (String (kitGender k)) [Nothing, Just Null, Just (String ""), Just (String ""), Nothing]
  , field "teraType" 7 (String (kitTera k)) [Nothing, Just Null, Just (String ""), Just (String ""), Nothing]
  -- ignored fields: name (pokemon.ts 350-355 overwrites an empty one and caps it) and happiness (255 by default; nothing in Gen 9 reads it)
  , ignored "name" 8 [Nothing, Just (String ""), Just (String (kitSpecies k)), Nothing, Just (String "x")]
  , ignored "happiness" 9 [Nothing, Just (Number 255), Just (Number 0), Nothing, Just (Number 70)]
  ]))
  where
    stats :: [Int] -> Value
    stats vs = Object (KM.fromList [(K.fromText s, Number (fromIntegral v)) | (s, v) <- zip ["hp", "atk", "def", "spa", "spd", "spe"] vs])
    pick i spellings = spellings !! ((spelling !! i) `mod` length spellings)
    field :: T.Text -> Int -> Value -> [Maybe Value] -> [(K.Key, Value)]
    field name i v spellings
      | kitUses k !! min i 7 = [(K.fromText name, v)]
      | otherwise = [(K.fromText name, d) | Just d <- [pick i spellings]]
    ignored name i spellings = [(K.fromText name, d) | Just d <- [pick i spellings]]
