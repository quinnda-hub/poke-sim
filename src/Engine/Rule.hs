{-# LANGUAGE OverloadedStrings #-}
-- | Rules as data (architecture decision 6): a closed, function-free description of what a move does,
-- organised by the slot of Showdown's move pipeline in which each part runs, and the total, conservative
-- translation from the exported move JSON (@data/gen9/moves.json@) into it.
--
-- The vocabulary covers the whole of slice 1 (HP effects, stat stages, status conditions); the part the
-- engine can run so far is selected by 'executable'. A move is supported when it translates and is
-- executable ('Engine.Dex.mvSupported'), so a rule kind that no phase interprets can never reach a battle.
--
-- Translation never guesses. Every truthy key of a move must be translated into the rule, listed as inert
-- (with the reason it cannot matter in this engine), or the move is rejected with a 'Reason'. Handler code
-- (@handlers@) is always a rejection.
module Engine.Rule
  ( MoveRule (..)
  , Hits (..)
  , RuleTarget (..)
  , Effect (..)
  , DamageKind (..)
  , Secondary (..)
  , BoostStat (..)
  , StatusId (..)
  , SelfDestruct (..) -- slice 9g
  , Reason
  , CondLookup
  , conditionField
  , plainRule
  , moveRule
  , executable
  ) where

import Control.Monad (unless, when)
import Data.Char (isAlphaNum)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Scientific (toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V

-- | Why a move is not translated (or not executable).
type Reason = T.Text

-- | How many times the hit loop runs (@move.multihit@, battle-actions.ts @hitStepMoveHitLoop@).
data Hits
  = OneHit
  | FixedHits !Int
  -- ^ @multihit: n@: no draw.
  | TwoToFive
  -- ^ @multihit: [2, 5]@: @battle.sample@ over the 35-35-15-15 table (one @random(20)@ draw).
  deriving (Eq, Show)

-- | Who the move acts on in singles. @allies@ is the user (see 'moveRule'). Spread targets (@allAdjacentFoes@, @allAdjacent@) and @randomNormal@
-- reach the one foe, so they reduce to 'TargetFoe' (pokemon.ts @getMoveTargets@, battle.ts @getRandomTarget@).
-- The side and field targets take @tryMoveHit@ rather than the hit steps of @trySpreadMoveHit@ (battle-actions.ts
-- 573): @foeSide@, @allySide@ and @all@.
data RuleTarget = TargetFoe | TargetSelf | TargetFoeSide | TargetAllySide | TargetAll
  | TargetAllyTeam
  -- ^ slice 9c: @allyTeam@ (Heal Bell). Showdown runs it through @tryMoveHit@ like a side move, but @runMoveEffects@ reaches its own @onHit@ (not @onHitSide@).
  deriving (Eq, Show)

-- | Resolves the key of a field condition (@sideCondition@, @terrain@, @pseudoWeather@, @weather@ of a move) to its
-- id in the @Dex@ field-condition table, or says why the condition is not supported (a handler without a body, or
-- no such condition).
type CondLookup = T.Text -> Either Reason Int

-- | A stat that stages apply to (@BoostID@).
data BoostStat = BAtk | BDef | BSpa | BSpd | BSpe | BAccuracy | BEvasion
  deriving (Eq, Show)

-- | The major statuses of slice 1 (@Pokemon.status@).
data StatusId = Brn | Par | Psn | Tox | Frz
  -- slice 9b
  | Slp
  -- ^ @slp@: put on a Pokemon by Rest ('Engine.Dispatch.setStatusFx'), never by a move's @status@ key ('statusOf' still rejects it: the moves
  -- gen9ou's @Sleep Moves Clause@ bans, config/formats.ts 75 and data/rulesets.ts 1001-1008, are the only ones that carry it).
  deriving (Eq, Show)

-- | slice 9g. @move.selfdestruct@ (battle-actions.ts 568, 1346): @'always'@ (Explosion, Misty Explosion) faints the user in @useMoveInner@ before the
-- hit steps, whether or not the move hits; @'ifHit'@ (Memento) faints it in @runMoveEffects@ once the hit reaches a target.
data SelfDestruct = NoSelfDestruct | SelfDestructAlways | SelfDestructIfHit
  deriving (Eq, Show)

-- | One effect of a move on a Pokemon.
data Effect
  = EHeal !Int !Int
  -- ^ @move.heal@: @round(baseMaxhp * n / d)@ (battle-actions.ts @runMoveEffects@). Phase 1.
  | EBoost ![(BoostStat, Int)]
  -- ^ @boosts@ (battle.ts @boost@). Phase 2.
  | EStatus !StatusId
  -- ^ @status@ (pokemon.ts @trySetStatus@). Phase 3.
  | EFlinch
  -- ^ @volatileStatus: 'flinch'@ (only ever a secondary effect). Phase 3.
  | ERoost
  -- ^ @self.volatileStatus: 'roost'@ (a self effect of the move, @selfDrops@ -> @moveHit(..., moveData.self, isSelf)@).
  | EOwnHit
  -- ^ The move's own @onHit@ handler: @singleEvent('Hit', moveData, {}, target, source, move)@ in @runMoveEffects@, after the
  -- @boosts@, @heal@ and @status@ of the move (battle-actions.ts 1338). Slice 4b.
  | EOwnVolatile
  -- ^ @volatileStatus@ naming the move's own id (slice 7a: Protect, Spiky Shield, Baneful Bunker, Endure): @runMoveEffects@ adds it with
  -- @target.addVolatile(moveData.volatileStatus, source, move)@ (battle-actions.ts 1294), after the move's boosts, heal and status and
  -- before its own @onHit@. The move's @condition@ block is that volatile's.
  | EOwnHitField
  -- ^ The move's own @onHitField@ handler (a move on @all@): @singleEvent('HitField', ...)@ in @runMoveEffects@ (battle-actions.ts
  -- 1328-1331). Slice 4c.
  -- slice 9b
  | EConfuse
  -- ^ @volatileStatus: 'confusion'@ (only ever a secondary effect: Hurricane, Strange Steam): @target.addVolatile('confusion', source, move)@ in
  -- @runMoveEffects@ (battle-actions.ts 1294).
  | ESecondaryHit
  -- ^ The @secondary@'s own @onHit@ handler (Alluring Voice; Burning Jealousy and Throat Chop will use it): @singleEvent('Hit', moveData, {}, target,
  -- source, move)@ where @moveData@ is the secondary (battle-actions.ts 1338). Only ever a secondary effect, and the secondary's only one.
  | ELockedMove
  -- ^ @self.volatileStatus: 'lockedmove'@ (Outrage; slice 9d): a self effect of the move, @selfDrops@ -> @moveHit(..., moveData.self, isSelf)@ ->
  -- @source.addVolatile('lockedmove', source, move)@ (battle-actions.ts 1383-1393, 1294).
  | EMustRecharge
  -- ^ @self.volatileStatus: 'mustrecharge'@ (Hyper Beam; slice 9d): the same, with the volatile @mustrecharge@.
  deriving (Eq, Show)

-- | @move.damage@ (battle-actions.ts 1666-1670): the damage is fixed, and @getDamage@ returns it before the crit roll, the
-- base power and every modifier.
data DamageKind
  = DamageLevel
  -- ^ @damage: 'level'@: the user's level (Seismic Toss, Night Shade).
  | DamageFixed !Int
  -- ^ @damage: n@ (Dragon Rage, Sonic Boom).
  deriving (Eq, Show)

-- | One entry of @move.secondaries@ (battle-actions.ts @secondaries@): Showdown draws @random(100)@ for
-- every secondary of every target and applies it when the roll is below the chance.
data Secondary = Secondary
  { secChance :: !Int
  , secTarget :: ![Effect]
  -- ^ Applied to the move's target (@moveHit(target, ..., secondary)@).
  , secSelf :: ![Effect]
  -- ^ @secondary.self@: applied to the user.
  }
  deriving (Eq, Show)

-- | What a move does, by pipeline slot.
data MoveRule = MoveRule
  { mrDamaging :: !Bool
  -- ^ @category !== 'Status'@: @getDamage@ runs (a move with a @basePowerCallback@ or @damageCallback@ has
  -- @basePower 0@). A status move deals no damage and has no hit effects beyond 'mrOnHit'.
  , mrHits :: !Hits
  , mrTarget :: !RuleTarget
  , mrOnHit :: ![Effect]
  -- ^ @runMoveEffects@ on the move's target: @move.heal@, @move.boosts@, @move.status@.
  , mrSelf :: ![Effect]
  -- ^ @selfDrops@: @move.self@. Showdown draws @random(100)@ for it whenever @self.boosts@ is set.
  , mrSecondaries :: ![Secondary]
  , mrDrain :: !(Maybe (Int, Int))
  -- ^ @move.drain@: battle.ts @spreadDamage@ heals the user @round(damage * n / d)@ on each damaging hit.
  , mrRecoil :: !(Maybe (Int, Int))
  -- ^ @move.recoil@: battle-actions.ts @applyRecoilDamage@ after the hit loop, @round(totalDamage * n / d)@, at least 1.
  , mrThawsTarget :: !Bool
  -- ^ @move.thawsTarget@. Phase 3.
  , mrDefrost :: !Bool
  -- ^ @flags.defrost@: the user thaws when it uses the move (conditions.ts @frz@ @onBeforeMove@). Phase 3.
  , mrIgnoreImmunity :: !Bool
  -- ^ @move.ignoreImmunity === true@: the type-immunity step is skipped (pokemon.ts @runImmunity@).
  , mrContact :: !Bool
  -- ^ @flags.contact@: read by @checkMoveMakesContact@ (Rocky Helmet).
  , mrProtect :: !Bool
  -- ^ @flags.protect@ (slice 7a): @checkMoveBypassesProtect@ (battle.ts 1314) lets a move without it past a Protect-like volatile.
  , mrPowder :: !Bool
  -- ^ @flags.powder@: @hitStepTryImmunity@ gives Grass types a natural immunity (battle-actions.ts 735) and Overcoat's
  -- @onTryHit@ blocks it.
  , mrSideCondition :: !(Maybe Int)
  -- ^ @move.sideCondition@: @side.addSideCondition@ in @runMoveEffects@ (battle-actions.ts ~1300).
  , mrWeather :: !(Maybe Int)
  -- ^ @move.weather@: @field.setWeather@ in @runMoveEffects@.
  , mrTerrain :: !(Maybe Int)
  -- ^ @move.terrain@: @field.setTerrain@ in @runMoveEffects@.
  , mrPseudoWeather :: !(Maybe Int)
  -- ^ @move.pseudoWeather@: @field.addPseudoWeather@ in @runMoveEffects@.
  , mrDamage :: !(Maybe DamageKind)
  -- ^ @move.damage@: 'Engine.Turn' returns it from @getDamage@ before the crit roll (battle-actions.ts 1666-1670).
  , mrOverrideOffensiveStat :: !(Maybe BoostStat)
  -- ^ @move.overrideOffensiveStat@ (Body Press: Defense): the attack stat and its stage are this stat's (getDamage 1730).
  , mrOverrideDefensiveStat :: !(Maybe BoostStat)
  -- ^ @move.overrideDefensiveStat@ (Psyshock, Secret Sword: Defense): the defense stat, its stage and its @Modify<Stat>@ event.
  , mrOverrideOffensivePokemon :: !Bool
  -- ^ @move.overrideOffensivePokemon === 'target'@ (Foul Play): the attack stat and its stage are the target's.
  , mrIgnoreDefensive :: !Bool
  -- ^ @move.ignoreDefensive@: the target's defensive stage counts as 0 (getDamage 1745).
  , mrIgnoreEvasion :: !Bool
  -- ^ @move.ignoreEvasion@: the accuracy check ignores the target's evasion stage (hitStepAccuracy 785).
  , mrSelfBoost :: ![(BoostStat, Int)]
  -- ^ @move.selfBoost.boosts@: applied to the user once, after the hit steps, when the move succeeded (battle-actions.ts 588).
  , mrSelfSwitch :: !Bool
  -- ^ @move.selfSwitch === true@ (U-turn, Flip Turn, Volt Switch, Teleport, Parting Shot, Chilly Reception): after the hit the
  -- user switches out when its side can (battle-actions.ts 1349-1353, 1369-1372). The string values (Baton Pass's
  -- @copyvolatile@, Shed Tail's @shedtail@) are rejected.
  , mrForceSwitch :: !Bool
  -- ^ @move.forceSwitch === true@ (Roar, Whirlwind, Dragon Tail, Circle Throw): the target is dragged out when its side can
  -- switch (battle-actions.ts 1319-1322, 1165, 1413-1428; battle.ts 2866-2873).
  -- slice 7c
  , mrFailEncore :: !Bool
  -- ^ @flags.failencore@: Encore's @onStart@ fails when the target's last move has it (data/moves.ts 4750).
  -- slice 7b
  , mrBypassSub :: !Bool
  -- ^ @flags.bypasssub@ (every sound move, Defog, Roar, Taunt, ...): the Substitute's @onTryPrimaryHit@ lets the move through
  -- (data/moves.ts 18349). @move.infiltrates@ does the same (Infiltrator, slice 8e).
  -- slice 8b
  , mrSlicing :: !Bool
  -- ^ @flags.slicing@: Sharpness's @onBasePower@ (data/abilities.ts 4178).
  -- slice 8c
  , mrSound :: !Bool
  -- ^ @flags.sound@: Soundproof's @onTryHit@ blocks it (8c); Liquid Voice's @onModifyType@ turns it into Water (data/abilities.ts 2419, 8e).
  , mrBullet :: !Bool
  -- ^ @flags.bullet@: Bulletproof's @onTryHit@ blocks it.
  -- slice 8e
  , mrMustPressure :: !Bool
  -- ^ @flags.mustpressure@ (Spikes, Stealth Rock, Toxic Spikes, ...): @getMoveTargets@ makes the foes its Pressure targets
  -- (pokemon.ts 868-870), whatever the move's target.
  -- slice 8f
  , mrReflectable :: !Bool
  -- ^ @flags.reflectable@ (Taunt, Encore, the hazards, Roar, ...): Magic Bounce's @onTryHit@ and @onAllyTryHitSide@ send such a move back (data/abilities.ts 2441).
  -- slice 9a
  , mrBreaksProtect :: !Bool
  -- ^ @move.breaksProtect@ (Hyperspace Fury; 9d's Phantom Force and Shadow Force, Feint and Hyperspace Hole are the others): after the accuracy
  -- check the target loses its protect volatiles and @stall@ (@hitStepBreakProtect@, battle-actions.ts 822-845).
  -- slice 9b
  , mrSleepUsable :: !Bool
  -- ^ @move.sleepUsable@ (Sleep Talk): the @slp@ condition's @onBeforeMove@ lets such a move go on (data/conditions.ts 74-77).
  , mrCharge :: !Bool
  -- ^ @flags.charge@ (slice 9j): Sleep Talk's @onHit@ leaves the move out of the moves it can pick, like @nosleeptalk@ (data/moves.ts 16889), so it never calls a charge move.
  , mrNoSleepTalk :: !Bool
  -- ^ @flags.nosleeptalk@: Sleep Talk's @onHit@ leaves the move out of the moves it can pick (data/moves.ts 16889).
  , mrCallsMove :: !Bool
  -- ^ @move.callsMove@ (Sleep Talk): Libero's and Protean's @onPrepareHit@ ignore it (data/abilities.ts 2319, 3498).
  -- slice 9c
  , mrHeal :: !Bool
  -- ^ @flags.heal@ (Recover, the drain moves, Wish, ...): Heal Block disables such a move and stops it (data/moves.ts healblock @onDisableMove@, @onBeforeMove@, @onModifyMove@).
  -- slice 9e
  , mrSlotCondition :: !(Maybe Int)
  -- ^ @move.slotCondition@ (Wish, Healing Wish, Lunar Dance): @side.addSlotCondition(target, ...)@ in @runMoveEffects@ (battle-actions.ts 1304), after the side
  -- condition and before the weather. The condition is an index into 'Engine.Dex.dxFieldConds'.
  , mrFutureMove :: !Bool
  -- ^ @flags.futuremove@ (Future Sight): Libero, Protean and Eject Button skip it, and @useMoveInner@ runs no @AfterMoveSecondarySelf@ for it (battle-actions.ts 604).
  -- slice 9f
  , mrMultiAccuracy :: !Bool
  -- ^ @move.multiaccuracy@ (Triple Axel, Population Bomb): every hit after the first rolls its own accuracy (battle-actions.ts 977-994, @hitStepMoveHitLoop@),
  -- and a miss ends the loop.
  -- slice 9g
  , mrWillCrit :: !Bool
  -- ^ @move.willCrit === true@ (Flower Trick): @getDamage@ sets the crit without the roll (battle-actions.ts 1696-1700).
  , mrCantUseTwice :: !Bool
  -- ^ @flags.cantusetwice@ (Gigaton Hammer): @endTurn@ disables the slot of the move last used (battle.ts 1712-1714).
  , mrCrashDamage :: !Bool
  -- ^ @move.hasCrashDamage@ (High Jump Kick, Axe Kick, Supercell Slam): read by Reckless only (data/abilities.ts 3803), which is not supported. The
  -- crash itself is the move's @onMoveFail@.
  , mrMindBlownRecoil :: !Bool
  -- ^ @move.mindBlownRecoil@ (Steel Beam): @applyRecoilDamage@ takes @round(maxhp / 2)@ after the hits (battle-actions.ts 1442).
  , mrSelfDestruct :: !SelfDestruct
  -- slice 9i
  , mrPunch :: !Bool
  -- ^ @flags.punch@: Punching Glove's @onBasePower@ and @onModifyMove@ (data/items.ts). Iron Fist, the other reader, is not accepted.
  }
  deriving (Eq, Show)

-- | A plain single-target damaging move: the rule of Tackle, and of Struggle.
plainRule :: MoveRule
plainRule = MoveRule
  { mrDamaging = True
  , mrHits = OneHit
  , mrTarget = TargetFoe
  , mrOnHit = []
  , mrSelf = []
  , mrSecondaries = []
  , mrDrain = Nothing
  , mrRecoil = Nothing
  , mrThawsTarget = False
  , mrDefrost = False
  , mrIgnoreImmunity = False
  , mrContact = False
  , mrProtect = False
  , mrPowder = False
  , mrSideCondition = Nothing
  , mrWeather = Nothing
  , mrTerrain = Nothing
  , mrPseudoWeather = Nothing
  , mrDamage = Nothing
  , mrOverrideOffensiveStat = Nothing
  , mrOverrideDefensiveStat = Nothing
  , mrOverrideOffensivePokemon = False
  , mrIgnoreDefensive = False
  , mrIgnoreEvasion = False
  , mrSelfBoost = []
  , mrSelfSwitch = False
  , mrForceSwitch = False
  -- slice 7c
  , mrFailEncore = False
  -- slice 7b
  , mrBypassSub = False
  -- slice 8b
  , mrSlicing = False
  -- slice 8c
  , mrSound = False
  , mrBullet = False
  -- slice 8e
  , mrMustPressure = False
  -- slice 8f
  , mrReflectable = False
  -- slice 9a
  , mrBreaksProtect = False
  -- slice 9b
  , mrSleepUsable = False
  , mrNoSleepTalk = False
  , mrCharge = False
  , mrCallsMove = False
  -- slice 9c
  , mrHeal = False
  -- slice 9e
  , mrSlotCondition = Nothing
  , mrFutureMove = False
  -- slice 9f
  , mrMultiAccuracy = False
  -- slice 9g
  , mrWillCrit = False
  , mrCantUseTwice = False
  , mrCrashDamage = False
  , mrMindBlownRecoil = False
  , mrSelfDestruct = NoSelfDestruct
  -- slice 9i
  , mrPunch = False
  }

-- | The part of the vocabulary the engine can run in the current phase (phases 1 to 3: HP effects, stat stages
-- and status conditions).
--
-- A damaging move: single or multi-hit, with drain or recoil, @self@ boosts, and boost, status and flinch
-- secondaries, thawing the target (@thawsTarget@) and the user (@defrost@). A status move: exactly one hit
-- effect, a self-targeted heal, or a stat change or a status condition on its target, or a side condition (a
-- hazard, on the foe's side or the user's) and nothing else. Nothing here inflicts sleep (the translation rejects
-- it), and a status or flinch effect on the user is not executable. A pseudo-weather, weather or terrain move is a
-- status move on @all@ with that and nothing else. Slice 4c adds a damaging move with its own @onHit@ alone (Clear Smog) and a
-- status move on @all@ with its own @onHitField@ alone (Court Change, Haze).
executable :: MoveRule -> Bool
executable r
  -- slice 9e: a status move on the user whose only effect is a slot condition (Wish, Healing Wish, Lunar Dance); Healing Wish and Lunar Dance also faint
  -- their user (@selfdestruct: 'ifHit'@). Nothing else may come with it: the cases below read no slot condition.
  | Just _ <- mrSlotCondition r =
      not (mrDamaging r) && mrHits r == OneHit && mrDrain r == Nothing && mrRecoil r == Nothing && null (mrSecondaries r) && mrDamage r == Nothing
        && not (damageStats r) && null (mrSelfBoost r) && null (mrSelf r) && null (mrOnHit r) && mrTarget r == TargetSelf
        && mrSideCondition r == Nothing && mrPseudoWeather r == Nothing && mrWeather r == Nothing && mrTerrain r == Nothing
        && not (mrSelfSwitch r) && not (mrForceSwitch r) && not (mrThawsTarget r)
  | otherwise =
  (not (mrThawsTarget r) || mrDamaging r)
    && all (\s -> all targetEffect (secTarget s) && all boostOnly (secSelf s)) (mrSecondaries r)
    && if mrDamaging r
      -- (Clear Smog: its onHit runs after the damage, in the same hit)
      then all selfOk (mrSelf r) && (null (mrOnHit r) || mrOnHit r == [EOwnHit] || mrOnHit r == [EOwnVolatile] {- slice 9c: Smack Down, the binding moves -}) && (not (mrIgnoreImmunity r) || mrFutureMove r {- slice 9e: Future Sight's setup turn has no immunity step; its delayed hit is built with ignoreImmunity false -}) && mrTarget r == TargetFoe && mrSideCondition r == Nothing
        && mrPseudoWeather r == Nothing && mrWeather r == Nothing && mrTerrain r == Nothing
      else mrHits r == OneHit && mrDrain r == Nothing && mrRecoil r == Nothing
        && null (mrSecondaries r) && mrDamage r == Nothing && not (damageStats r) && null (mrSelfBoost r)
        && (case (mrSelf r, mrOnHit r, mrTarget r, mrSideCondition r, mrPseudoWeather r, mrWeather r, mrTerrain r) of
              ([], [EHeal _ _], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> True
              -- roost: a self-targeted heal, then the volatile
              ([ERoost], [EHeal _ _], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> True
              ([], [EBoost _], t, Nothing, Nothing, Nothing, Nothing) -> t == TargetFoe || t == TargetSelf
              ([], [EStatus _], TargetFoe, Nothing, Nothing, Nothing, Nothing) -> True
              -- slice 7a: the move's own volatile, then its onHit, on the user (Protect, Spiky Shield, Baneful Bunker, Endure)
              ([], [EOwnVolatile, EOwnHit], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> True
              -- slice 9c: the move's own volatile alone, on the user (Focus Energy, Magnet Rise, Stockpile, Destiny Bond); the move's own volatile
              -- then its onHit, on the foe (Curse: Showdown's target is changed for a user that is not a Ghost); the move's own onHit alone, on the
              -- user's team (Heal Bell: `allyTeam`)
              ([], [EOwnVolatile], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> True
              ([], [EOwnVolatile, EOwnHit], TargetFoe, Nothing, Nothing, Nothing, Nothing) -> True
              ([], [EOwnHit], TargetAllyTeam, Nothing, Nothing, Nothing, Nothing) -> True
              -- the move's own onHit alone, on the user or the foe
              ([], [EOwnHit], t, Nothing, Nothing, Nothing, Nothing) -> t == TargetFoe || t == TargetSelf
              -- slice 9g: boosts and then the move's own onHit, on the user (Clangorous Soul: its onTryHit applies the boosts and deletes them)
              ([], [EBoost _, EOwnHit], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> True
              -- slice 7c: encore, taunt: the move's own volatile on the foe and nothing else
              ([], [EOwnVolatile], TargetFoe, Nothing, Nothing, Nothing, Nothing) -> True
              -- a selfSwitch move on the user with nothing else (Teleport: its onTry is its only handler)
              ([], [], TargetSelf, Nothing, Nothing, Nothing, Nothing) -> mrSelfSwitch r
              -- a forceSwitch move on the foe with nothing else (Roar, Whirlwind): it did something only if the foe's side can switch
              ([], [], TargetFoe, Nothing, Nothing, Nothing, Nothing) -> mrForceSwitch r
              -- the move's own onHitField alone (Court Change, Haze)
              ([], [EOwnHitField], TargetAll, Nothing, Nothing, Nothing, Nothing) -> True
              ([], [], t, Just _, Nothing, Nothing, Nothing) -> t == TargetFoeSide || t == TargetAllySide
              ([], [], TargetAll, Nothing, Just _, Nothing, Nothing) -> True
              ([], [], TargetAll, Nothing, Nothing, Just _, Nothing) -> True
              ([], [], TargetAll, Nothing, Nothing, Nothing, Just _) -> True
              _ -> False)
  where
    boostOnly (EBoost _) = True
    boostOnly _ = False
    -- slice 9d: a damaging move's self effects are boosts, or the lock of Outrage or the recharge of Hyper Beam (alone)
    selfOk e = boostOnly e || e == ELockedMove || e == EMustRecharge
    targetEffect e = case e of
      EBoost _ -> True
      EStatus _ -> True
      EFlinch -> True
      EHeal _ _ -> False
      ERoost -> False
      EOwnVolatile -> True -- slice 9c: a secondary that adds the move's own volatile (Psychic Noise, Salt Cure, Throat Chop)
      EOwnHit -> False
      EOwnHitField -> False
      -- slice 9b: a secondary's confusion, and its own onHit
      EConfuse -> True
      ESecondaryHit -> True
      ELockedMove -> False
      EMustRecharge -> False
    -- the damage-formula fields only a damaging move can use
    damageStats m = mrOverrideOffensiveStat m /= Nothing || mrOverrideDefensiveStat m /= Nothing
      || mrOverrideOffensivePokemon m || mrIgnoreDefensive m || mrIgnoreEvasion m

-- ---------------------------------------------------------------------------
-- Translation

-- | Keys read by "Engine.Dex" into the static move data (type, power, accuracy, PP, ...).
dataKeys :: [T.Text]
dataKeys =
  [ "id", "name", "num", "gen", "type", "category", "basePower", "accuracy", "critRatio", "pp"
  , "priority", "noPPBoosts"
  ]

-- | Keys translated into the rule below.
ruleKeys :: [T.Text]
ruleKeys =
  [ "target", "flags", "multihit", "drain", "recoil", "heal", "boosts", "self", "secondary"
  , "secondaries", "status", "thawsTarget", "ignoreImmunity"
  , "sideCondition", "weather", "terrain", "pseudoWeather"
  , "multiaccuracy" -- slice 9f
  , "damage", "overrideOffensiveStat", "overrideDefensiveStat", "overrideOffensivePokemon", "ignoreDefensive", "ignoreEvasion"
  , "selfBoost", "selfSwitch", "forceSwitch"
  -- slice 7a
  , "volatileStatus"
  -- slice 9a
  , "breaksProtect"
  -- slice 9b
  , "sleepUsable", "callsMove"
  -- slice 9e
  , "slotCondition"
  -- slice 9g
  , "willCrit", "hasCrashDamage", "mindBlownRecoil", "selfdestruct"
  ]

-- | Keys that are truthy on moves the engine accepts but cannot change the outcome, and why.
inertKeys :: [(T.Text, T.Text)]
inertKeys =
  [ ("baseMoveType", "copy of type; only read by ModifyType handlers of Hidden Power and Terablast, which are rejected")
  -- slice 7a
  , ("stallingMove", "declared in dex-moves.ts and read by nothing in sim/: the stall logic is the move's own onPrepareHit")
  -- slice 9g
  -- LATENT(9i): Loaded Dice raises the count of a 2-5 move (battle-actions.ts 938-947) and deletes `multiaccuracy`; Dragon Darts' fixed 2 is neither.
  , ("smartTarget", "Dragon Darts: in singles getSmartTargets finds no ally and sets it to false (pokemon.ts 777-780), and the false value (a boolean) changes only log lines")
  ]

-- | Flags that cannot matter while the engine has none of the thing that reads them.
-- REVISIT each entry when the mechanic in its reason is added.
inertFlags :: [(T.Text, T.Text)]
inertFlags =
  [ ("mirror", "read by Mirror Move, which is rejected")
  , ("metronome", "read by Metronome, which is rejected")
  , ("punch", "read by Iron Fist and Punching Glove only")
  , ("bite", "read by Strong Jaw only")
  , ("bullet", "read by Bulletproof only")
  , ("pulse", "read by Mega Launcher only")
  , ("wind", "read by Wind Rider and Wind Power only")
  , ("distance", "only matters for the target choice in triples")
  , ("allyanim", "animation hint")
  , ("noassist", "read by Assist, which is rejected")
  , ("failcopycat", "read by Copycat, which is rejected")
  , ("failmefirst", "read by Me First, which is rejected")
  , ("nosleeptalk", "read by Sleep Talk, which is rejected")
  , ("failinstruct", "read by Instruct, which is rejected")
  , ("failmimic", "read by Mimic, which is rejected")
  , ("nosketch", "read by Sketch, which is rejected")
  , ("noparentalbond", "read by Parental Bond only")
  , ("snatch", "read by Snatch, which is rejected")
  , ("dance", "read by Dancer only")
  , ("nonsky", "only blocks hitting a Pokemon held by Sky Drop, which is rejected")
  , ("heal", "only blocked by Heal Block, which is rejected")
  , ("minimize", "only matters against a Pokemon that used Minimize, which is rejected")
  , ("gravity", "only matters under Gravity, which is rejected")
  -- slice 9d
  , ("recharge", "read by Instruct (rejected) only")
  ]

-- | The field of a move (@sideCondition@, @terrain@ or @pseudoWeather@) whose value is the move's own id: then the
-- move's @condition@ block is that field condition (the way @dex.conditions.get@ finds a condition that
-- data/conditions.ts does not define; dex-conditions.ts 692-699). @weather@ never qualifies: its condition is in
-- @conditions.json@. A move's @condition@ block and @condition.*@ handlers belong to the field condition only
-- then; shared with "Engine.Dex" so the table and the translation agree.
conditionField :: T.Text -> KM.KeyMap Value -> Maybe T.Text
conditionField moveId o = case [f | f <- ["sideCondition", "terrain", "pseudoWeather", "slotCondition" {- slice 9e: Wish's is 'Wish' -}], Just (String x) <- [KM.lookup (K.fromText f) o], T.toLower (T.filter isAlphaNum x) == moveId] of
  (f : _) -> Just f
  [] -> Nothing

-- | Why a move with handlers, or an unknown key, is rejected is reported by the translation; this
-- translates one move. The result is a rule only when every truthy key is accounted for.
--
-- The handlers a move's @condition@ block lists (the export names them @condition.on...@) belong to the field
-- condition that the move's @sideCondition@, @weather@, @terrain@ or @pseudoWeather@ names: the move translates
-- when 'CondLookup' accepts that condition. Every other handler (@onTry@, @onHit@, ...) is a rejection.
--
-- The second argument is why the move's own handlers have no bodies, or 'Nothing' when each has one (or the move
-- has none): "Engine.Dex" builds the move's effect and passes its rejection.
moveRule :: CondLookup -> Maybe Reason -> Value -> Either Reason MoveRule
moveRule condOf ownRejected (Object o) = do
  let handlerNames = case KM.lookup "handlers" o of
        Just (Array xs) -> [t | String t <- V.toList xs]
        _ -> []
      (conditionNames, ownNames) = partitionBy ("condition." `T.isPrefixOf`) handlerNames
  case KM.lookup "handlers" o of
    Just hs | truthy hs, not (null ownNames), Just why <- ownRejected ->
      Left ("has handler code " <> showHandlers (Array (V.fromList (map String ownNames))) <> ": " <> why)
    _ -> Right ()
  let moveId = case KM.lookup "id" o of Just (String i) -> i; _ -> ""
      -- roost: `self.volatileStatus` is the move's own id, so the move's @condition@ block is that volatile's (found the way
      -- @dex.conditions.get@ finds a condition that data/conditions.ts does not define). 'Engine.Dex' checks the volatile is
      -- supported before it accepts the move.
      ownVolatile = case KM.lookup "self" o of
        Just (Object s) | Just (String v) <- KM.lookup "volatileStatus" s -> v == moveId && moveId == "roost"
        -- chillyreception: its priorityChargeCallback adds the volatile named for the move, so the move's @condition@ block is
        -- that volatile's ('Engine.Dex' checks it is supported)
        -- slice 9d: phantomforce's @condition@ block is the volatile its @onTryMove@ adds (`attacker.addVolatile(effect.id)`, conditions.ts twoturnmove @onStart@)
        -- slice 9f: counter and mirrorcoat: their `beforeTurnCallback` adds the volatile named for the move, so the move's @condition@ block is that volatile's
        _ -> moveId == "chillyreception" || moveId == "phantomforce" || moveId `elem` ownVolatileMoves || moveId `elem` ["counter", "mirrorcoat"] -- slice 7a: the move's top-level volatileStatus is its own id
      hasCondField = conditionField moveId o /= Nothing || ownVolatile
  when (not (null conditionNames) && not hasCondField) $
    Left ("has handler code " <> showHandlers (Array (V.fromList (map String conditionNames))))
  mapM_ (checkKey hasCondField) [(K.toText k, v) | (k, v) <- KM.toList o, truthy v, not (moveId `elem` ownVolatileMoves && K.toText k == "volatileStatus")]
  flags <- case KM.lookup "flags" o of
    Just (Object fl) -> Right [K.toText k | (k, v) <- KM.toList fl, truthy v]
    _ -> Right []
  mapM_ checkFlag flags
  -- slice 9f: @multiaccuracy@ (Triple Axel, Population Bomb) is translated ('mrMultiAccuracy'). Its per-hit accuracy in @hitStepMoveHitLoop@
  -- (battle-actions.ts 977-994) uses a floating-point table [1, 4/3, 5/3, 2, 7/3, 8/3, 3], which disagrees with exact integer division
  -- (accuracy 35 at stage -4 is 14 in JavaScript, 15 exact; 70 at -4 is 29, 30 exact). Unlike @hitStepAccuracy@ (~790), the result
  -- reproduces those float semantics: 'Engine.Turn' computes it in 'Double', with the same operations in the same order.
  hits <- case look "multihit" of
    Nothing -> Right OneHit
    Just (Number n) | Just k <- toBoundedInteger n, k >= 2 -> Right (FixedHits k)
    Just (Array xs) | [Number a, Number b] <- V.toList xs, (toBoundedInteger a, toBoundedInteger b) == (Just (2 :: Int), Just (5 :: Int)) -> Right TwoToFive
    Just v -> Left ("multihit " <> showV v)
  target <- case look "target" of
    Just (String t)
      | t `elem` ["normal", "any", "randomNormal", "allAdjacentFoes", "allAdjacent"] -> Right TargetFoe
      -- slice 9f: `scripted` (Counter, Mirror Coat): targetLoc is 0 in singles, `getAtLoc(0)` finds no Pokemon and `getRandomTarget` returns the foe (battle.ts 2453-2503,
      -- pokemon.ts 848); `onRedirectTarget` (pokemon.ts 850) runs only when `activePerHalf > 1`
      | t == "scripted" -> Right TargetFoe
      | t == "self" -> Right TargetSelf
      -- `allies`: useMoveInner sets `target = pokemon` (battle-actions.ts 478) and getMoveTargets gives alliesAndSelf(), which is
      -- the user alone in singles; the move is a self-targeted one. (The `BeforeMove` event gets the foe as its target
      -- argument, where a self move gets the user: no handler reads it.)
      | t == "allies" -> Right TargetSelf
      | t == "foeSide" -> Right TargetFoeSide
      | t == "allySide" -> Right TargetAllySide
      | t == "allyTeam" -> Right TargetAllyTeam -- slice 9c: Heal Bell
      | t == "all" -> Right TargetAll
      | otherwise -> Left ("target " <> t)
    _ -> Left "no target"
  damaging <- case (KM.lookup "basePower" o, KM.lookup "category" o) of
    (Just (Number n), Just (String cat)) | Just _ <- (toBoundedInteger n :: Maybe Int) -> Right (cat /= "Status")
    _ -> Left "no basePower or category"
  drain <- ratio "drain"
  recoil <- ratio "recoil"
  heal <- ratio "heal"
  boosts <- case look "boosts" of
    Nothing -> Right []
    Just v -> (: []) . EBoost <$> boostTable v
  status <- case look "status" of
    Nothing -> Right []
    Just v -> (: []) . EStatus <$> statusOf v
  self <- case look "self" of
    Nothing -> Right []
    Just (Object s) -> selfEffects "self" s
    Just v -> Left ("self " <> showV v)
  -- slice 9b: a secondary that has an @onHit@ of its own (the export lists @secondary.onHit@ and @secondaries.0.onHit@)
  secondaries <- secondariesOf moveId ("secondary.onHit" `elem` ownNames && "secondaries.0.onHit" `elem` ownNames) (look "secondary") (look "secondaries")
  ignoreImm <- case look "ignoreImmunity" of
    Nothing -> Right False
    Just (Bool b) -> Right b
    Just v -> Left ("ignoreImmunity " <> showV v)
  sideCond <- condition "sideCondition"
  weather <- condition "weather"
  terrain <- condition "terrain"
  pseudo <- condition "pseudoWeather"
  -- slice 9e: `slotCondition` is the move's own condition (Wish's value is 'Wish', 'toKey' reads it)
  slot <- condition "slotCondition"
  dmg <- case look "damage" of
    Nothing -> Right Nothing
    Just (String "level") -> Right (Just DamageLevel)
    Just (Number n) | Just k <- toBoundedInteger n, k > 0 -> Right (Just (DamageFixed k))
    Just v -> Left ("damage " <> showV v)
  overOff <- statKey "overrideOffensiveStat"
  overDef <- statKey "overrideDefensiveStat"
  -- `move.overrideOffensivePokemon === 'target'`; the other value (`overrideDefensivePokemon: 'source'`) has no user here
  overPoke <- case look "overrideOffensivePokemon" of
    Nothing -> Right False
    Just (String "target") -> Right True
    Just v -> Left ("overrideOffensivePokemon " <> showV v)
  ignoreDef <- flag "ignoreDefensive"
  ignoreEva <- flag "ignoreEvasion"
  selfBoost <- case look "selfBoost" of
    Nothing -> Right []
    Just (Object sb) -> do
      mapM_ (\(k, _) -> if k == "boosts" then Right () else Left ("not modelled: selfBoost." <> k))
        [(K.toText k, v) | (k, v) <- KM.toList sb, truthy v]
      case KM.lookup "boosts" sb of
        Just v | truthy v -> boostTable v
        _ -> Right []
    Just v -> Left ("selfBoost " <> showV v)
  -- `selfSwitch: true` only (the strings are Baton Pass and Shed Tail, which copy state to the replacement)
  selfSwitch <- case look "selfSwitch" of
    Nothing -> Right False
    Just (Bool True) -> Right True
    Just v -> Left ("selfSwitch " <> showV v)
  -- `forceSwitch: true` only
  forceSwitch <- case look "forceSwitch" of
    Nothing -> Right False
    Just (Bool True) -> Right True
    Just v -> Left ("forceSwitch " <> showV v)
  -- slice 7a: a top-level `volatileStatus` is translated only when it is the move's own id and one of the four (the volatile of
  -- Protect, Spiky Shield, Baneful Bunker and Endure; 'Engine.Dex' checks its condition and the stall condition are supported).
  -- Every other value (taunt, encore, substitute, ...) is a rejection.
  ownVolatile7a <- case look "volatileStatus" of
    Nothing -> Right []
    Just (String v) | v == moveId, v `elem` ownVolatileMoves -> Right [EOwnVolatile]
    -- slice 9c: the binding moves add `partiallytrapped` ('Engine.Event.moveVolatile')
    Just (String "partiallytrapped") | moveId `elem` ["infestation", "whirlpool", "firespin", "magmastorm"] -> Right [EOwnVolatile]
    Just v -> Left ("volatileStatus " <> showV v)
  -- slice 9g
  selfDestruct <- case look "selfdestruct" of
    Nothing -> Right NoSelfDestruct
    Just (String "always") -> Right SelfDestructAlways
    Just (String "ifHit") -> Right SelfDestructIfHit
    Just v -> Left ("selfdestruct " <> showV v)
  willCrit <- case look "willCrit" of
    Nothing -> Right False
    Just (Bool True) -> Right True
    Just v -> Left ("willCrit " <> showV v)
  pure MoveRule
    { mrDamaging = damaging
    , mrHits = hits
    , mrTarget = target
    , mrOnHit = [EHeal a b | Just (a, b) <- [heal]] ++ boosts ++ status ++ ownVolatile7a ++ [EOwnHit | "onHit" `elem` ownNames] ++ [EOwnHitField | "onHitField" `elem` ownNames]
    , mrSelf = self
    , mrSecondaries = secondaries
    , mrDrain = drain
    , mrRecoil = recoil
    , mrThawsTarget = maybe False truthy (look "thawsTarget")
    , mrDefrost = "defrost" `elem` flags
    , mrIgnoreImmunity = ignoreImm
    , mrContact = "contact" `elem` flags
    , mrProtect = "protect" `elem` flags
    , mrPowder = "powder" `elem` flags
    , mrSideCondition = sideCond
    , mrWeather = weather
    , mrTerrain = terrain
    , mrPseudoWeather = pseudo
    , mrDamage = dmg
    , mrOverrideOffensiveStat = overOff
    , mrOverrideDefensiveStat = overDef
    , mrOverrideOffensivePokemon = overPoke
    , mrIgnoreDefensive = ignoreDef
    , mrIgnoreEvasion = ignoreEva
    , mrSelfBoost = selfBoost
    , mrSelfSwitch = selfSwitch
    , mrForceSwitch = forceSwitch
    -- slice 7c
    , mrFailEncore = "failencore" `elem` flags
    -- slice 7b
    , mrBypassSub = "bypasssub" `elem` flags
    -- slice 8b
    , mrSlicing = "slicing" `elem` flags
    -- slice 8c
    , mrSound = "sound" `elem` flags
    , mrBullet = "bullet" `elem` flags
    -- slice 8e
    , mrMustPressure = "mustpressure" `elem` flags
    -- slice 8f
    , mrReflectable = "reflectable" `elem` flags
    -- slice 9a
    , mrBreaksProtect = maybe False truthy (look "breaksProtect")
    -- slice 9b
    , mrSleepUsable = maybe False truthy (look "sleepUsable")
    , mrNoSleepTalk = "nosleeptalk" `elem` flags
    , mrCharge = "charge" `elem` flags
    , mrCallsMove = maybe False truthy (look "callsMove")
    -- slice 9c
    , mrHeal = "heal" `elem` flags
    -- slice 9e
    , mrSlotCondition = slot
    , mrFutureMove = "futuremove" `elem` flags
    -- slice 9f
    , mrMultiAccuracy = maybe False truthy (look "multiaccuracy")
    -- slice 9g
    , mrWillCrit = willCrit
    , mrCantUseTwice = "cantusetwice" `elem` flags
    , mrCrashDamage = maybe False truthy (look "hasCrashDamage")
    , mrMindBlownRecoil = maybe False truthy (look "mindBlownRecoil")
    , mrSelfDestruct = selfDestruct
    -- slice 9i
    , mrPunch = "punch" `elem` flags
    }
  where
    -- a flag that is true or absent
    flag k = case look k of
      Nothing -> Right False
      Just (Bool b) -> Right b
      Just v -> Left (k <> " " <> showV v)
    -- a stat key (atk, def, spa, spd, spe) of an override
    statKey k = case look k of
      Nothing -> Right Nothing
      Just (String t) | Just st <- lookup t [("atk", BAtk), ("def", BDef), ("spa", BSpa), ("spd", BSpd), ("spe", BSpe)] -> Right (Just st)
      Just v -> Left (k <> " " <> showV v)
    condition k = case look k of
      Nothing -> Right Nothing
      Just (String c) -> Just <$> condOf (toKey c)
      Just v -> Left (k <> " " <> showV v)
    toKey = T.toLower . T.filter isAlphaNum
    partitionBy f xs = (filter f xs, filter (not . f) xs)
    look k = case KM.lookup (K.fromText k) o of
      Just v | truthy v -> Just v
      _ -> Nothing
    ratio k = case look k of
      Nothing -> Right Nothing
      Just (Array xs) | [Number a, Number b] <- V.toList xs, Just x <- toBoundedInteger a, Just y <- toBoundedInteger b, y > 0, x > 0 ->
        Right (Just (x, y))
      Just v -> Left (k <> " " <> showV v)
moveRule _ _ _ = Left "move is not an object"

-- | The moves whose top-level @volatileStatus@ is their own id and is translated (slice 7a).
ownVolatileMoves :: [T.Text]
ownVolatileMoves = ["protect", "spikyshield", "banefulbunker", "endure", "encore", "taunt" {- slice 7c -}, "substitute" {- slice 7b -}, "attract" {- slice 9b -}
  -- slice 9c: their volatiles' bodies are the moves' @condition@ blocks; Salt Cure adds its as a secondary, Throat Chop in its secondary onHit
  -- slice 9h: fling's @condition@ block is the fling volatile; the move has no @volatileStatus@ key
  , "fling"
  , "leechseed", "destinybond", "magnetrise", "smackdown", "focusenergy", "stockpile", "curse", "saltcure", "throatchop"]

-- | A key of the move is accounted for. @condition@ is the block of the field condition that the move's
-- @sideCondition@, @weather@, @terrain@ or @pseudoWeather@ names; it is translated into the condition table.
checkKey :: Bool -> (T.Text, Value) -> Either Reason ()
checkKey hasCondField (k, _)
  | k `elem` dataKeys || k `elem` ruleKeys = Right ()
  | k == "condition" && hasCondField = Right ()
  | Just _ <- lookup k inertKeys = Right ()
  | k == "handlers" = Right ()
  | otherwise = Left ("not modelled: " <> k)

checkFlag :: T.Text -> Either Reason ()
checkFlag f
  | f == "defrost" = Right () -- translated: 'mrDefrost'
  | f == "contact" = Right () -- translated: 'mrContact'
  | f == "powder" = Right () -- translated: 'mrPowder'
  | f == "protect" = Right () -- translated: 'mrProtect'
  | f == "failencore" = Right () -- translated: 'mrFailEncore' (slice 7c)
  | f == "bypasssub" = Right () -- translated: 'mrBypassSub' (slice 7b)
  | f == "slicing" = Right () -- translated: 'mrSlicing' (slice 8b)
  -- slice 8c: translated, and so ahead of the 'inertFlags' entries of the same names
  | f == "sound" = Right () -- 'mrSound'
  | f == "bullet" = Right () -- 'mrBullet'
  | f == "mustpressure" = Right () -- translated: 'mrMustPressure' (slice 8e)
  | f == "reflectable" = Right () -- translated: 'mrReflectable' (slice 8f)
  | f == "nosleeptalk" = Right () -- translated: 'mrNoSleepTalk' (slice 9b), ahead of the 'inertFlags' entry of the same name
  | f == "charge" = Right () -- translated: 'mrCharge' (slice 9j); Instruct and Parental Bond, the other readers, are rejected
  | f == "heal" = Right () -- translated: 'mrHeal' (slice 9c)
  | f == "futuremove" = Right () -- translated: 'mrFutureMove' (slice 9e)
  | f == "cantusetwice" = Right () -- translated: 'mrCantUseTwice' (slice 9g)
  | f == "punch" = Right () -- translated: 'mrPunch' (slice 9i), ahead of the 'inertFlags' entry of the same name
  | Just _ <- lookup f inertFlags = Right ()
  | otherwise = Left ("not modelled: flag " <> f)

-- | JavaScript truthiness of an exported value.
truthy :: Value -> Bool
truthy Null = False
truthy (Bool b) = b
truthy (Number n) = n /= 0
truthy (String t) = not (T.null t)
truthy _ = True

showV :: Value -> T.Text
showV (String t) = t
showV (Number n) = T.pack (show n)
showV (Bool b) = if b then "true" else "false"
showV Null = "null"
showV (Array xs) = "[" <> T.intercalate "," (map showV (V.toList xs)) <> "]"
showV (Object _) = "{..}"

showHandlers :: Value -> T.Text
showHandlers (Array xs) = "(" <> T.intercalate "," [t | String t <- V.toList xs] <> ")"
showHandlers _ = ""

boostTable :: Value -> Either Reason [(BoostStat, Int)]
boostTable (Object b) = traverse one [(K.toText k, v) | (k, v) <- KM.toList b]
  where
    one (k, Number n) | Just x <- toBoundedInteger n = (\s -> (s, x)) <$> stat k
    one (k, _) = Left ("boost " <> k <> " is not an integer")
    stat k = case k of
      "atk" -> Right BAtk
      "def" -> Right BDef
      "spa" -> Right BSpa
      "spd" -> Right BSpd
      "spe" -> Right BSpe
      "accuracy" -> Right BAccuracy
      "evasion" -> Right BEvasion
      _ -> Left ("boost stat " <> k)
boostTable v = Left ("boosts " <> showV v)

statusOf :: Value -> Either Reason StatusId
statusOf (String s) = case s of
  "brn" -> Right Brn
  "par" -> Right Par
  "psn" -> Right Psn
  "tox" -> Right Tox
  "frz" -> Right Frz
  _ -> Left ("status " <> s)
statusOf v = Left ("status " <> showV v)

-- | @move.self@ / @secondary.self@: only stat boosts are translated.
selfEffects :: T.Text -> KM.KeyMap Value -> Either Reason [Effect]
selfEffects what s = do
  mapM_ (\(k, _) -> if k == "boosts" || (k == "volatileStatus" && what == "self") then Right () else Left ("not modelled: " <> what <> "." <> k))
    [(K.toText k, v) | (k, v) <- KM.toList s, truthy v]
  boosts <- case KM.lookup "boosts" s of
    Just v | truthy v -> (: []) . EBoost <$> boostTable v
    _ -> Right []
  -- `self.volatileStatus: 'roost'` is the only volatile translated; its condition is checked by 'Engine.Dex'
  volatile <- case KM.lookup "volatileStatus" s of
    Just (String "roost") -> Right [ERoost]
    -- slice 9d: Outrage's lock and Hyper Beam's recharge (their conditions are checked by 'Engine.Dex')
    Just (String "lockedmove") | what == "self" -> Right [ELockedMove]
    Just (String "mustrecharge") | what == "self" -> Right [EMustRecharge]
    Just v | truthy v -> Left ("self.volatileStatus " <> showV v)
    _ -> Right []
  pure (boosts ++ volatile)

-- | @secondaries@, checked against its @secondary@ alias (Showdown's dex copies a lone @secondary@ into
-- @secondaries@).
secondariesOf :: T.Text -> Bool -> Maybe Value -> Maybe Value -> Either Reason [Secondary]
secondariesOf moveId ownHit single many = do
  list <- case many of
    Nothing -> Right []
    Just (Array xs) -> Right (V.toList xs)
    Just v -> Left ("secondaries " <> showV v)
  case single of
    Nothing -> Right ()
    Just s -> unless (list == [s]) (Left "secondary differs from secondaries")
  -- slice 9b: only `secondaries.0.onHit` is accepted as a handler name ('Engine.Dex.effectFor'), so a second secondary is a different move
  when (ownHit && length list /= 1) (Left "secondaries with an onHit of their own: not one")
  traverse one list
  where
    -- `secondary: {}` (Ceaseless Edge, Stone Axe: "Sheer Force-boosted"): no chance, so it always applies, and it does nothing; the
    -- move still draws random(100) for it (battle-actions.ts @secondaries@ 1403). Sheer Force is not supported.
    one (Object s) | KM.null s = pure (Secondary 100 [] [])
    one (Object s) = do
      mapM_ (\(k, _) -> if k `elem` ["chance", "boosts", "status", "volatileStatus", "self"] then Right () else Left ("not modelled: secondary." <> k))
        [(K.toText k, v) | (k, v) <- KM.toList s, truthy v]
      chance <- case KM.lookup "chance" s of
        Just (Number n) | Just c <- toBoundedInteger n, c > 0, c <= 100 -> Right c
        _ -> Left "secondary without a chance"
      boosts <- traverse (fmap (: []) . fmap EBoost . boostTable) (truthyLookup "boosts" s)
      status <- traverse (fmap (: []) . fmap EStatus . statusOf) (truthyLookup "status" s)
      flinched <- traverse flinch (truthyLookup "volatileStatus" s)
      -- slice 9b: the secondary's own onHit (Alluring Voice) is its only effect
      when (ownHit && (not (null (concat (concat [maybe [] (: []) boosts, maybe [] (: []) status, maybe [] (: []) flinched]))) || KM.member "self" s)) $
        Left "secondary with its own onHit and another effect"
      let onTarget = [ESecondaryHit | ownHit] ++ concat (concat [maybe [] (: []) boosts, maybe [] (: []) status, maybe [] (: []) flinched])
      onSelf <- case truthyLookup "self" s of
        Just (Object x) -> selfEffects "secondary.self" x
        Just v -> Left ("secondary.self " <> showV v)
        Nothing -> Right []
      when (null onTarget && null onSelf) (Left "secondary without effect")
      pure (Secondary chance onTarget onSelf)
    one v = Left ("secondary " <> showV v)
    flinch (String "flinch") = Right [EFlinch]
    flinch (String "confusion") = Right [EConfuse] -- slice 9b
    -- slice 9c: the move's own volatile as a secondary: Salt Cure's `saltcure`, Psychic Noise's `healblock` (an alias, 'Engine.Event.moveVolatile')
    flinch (String "saltcure") | moveId == "saltcure" = Right [EOwnVolatile]
    flinch (String "healblock") | moveId == "psychicnoise" = Right [EOwnVolatile]
    -- slice 9g: Sparkling Aria's @volatileStatus: 'sparklingaria'@ is the move's own id (its condition is the bare one 'Engine.Dex' makes)
    flinch (String "sparklingaria") = Right [EOwnVolatile]
    flinch v = Left ("secondary volatileStatus " <> showV v)
    truthyLookup k s = case KM.lookup (K.fromText k) s of
      Just v | truthy v -> Just v
      _ -> Nothing
