{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
-- | The battle state: plain strict data (no functions, names, maps or IO).
--
-- Mirrors the parts of Showdown's @Battle@, @Side@ and @Pokemon@ objects that
-- slice 0 touches. Pokemon are stored by their original team index ("orig");
-- 'sSlots' maps Showdown's current slot order (what @switch N@ indexes) to orig.
module Engine.State
  ( Player (..)
  , other
  , playerIx
  , Gender (..)
  , Stats (..)
  , Boosts (..)
  , noBoosts
  , boostOf
  , setBoostOf
  , MoveSlot (..)
  -- slice 10 base
  , SetSpread (..)
  , monHurtThisTurn
  , monFormeRegression
  , monShiny
  , monHeroShown
  , setFormeRegression
  , setHeroShown
  , monTimesAttacked
  -- slice 10x
  , monTransformed
  , monNoTera
  , monBaseMoves
  , monIllusion
  , monApparentType
  , monStellarBoosted
  , setApparentType
  , monHiddenDisabled
  -- view slice (v-f)
  , monMaybeDisabled
  , monMaybeTrapped
  , monTrapHidden
  , monTypeUnknown
  , reqOf
  , modReq
  , reqMaybeDisabled
  , reqMaybeTrapped
  , reqTrapHidden
  , reqTypeUnknown
  , reqUpdated
  , reqTrappedNow
  , reqLockedGone
  , reqSlotDisabled
  , reqUpdateBits
  , hasReq
  , setReqFlag
  , setTrapState
  , knowType
  , clearReqFlags
  , disableSlots
  , disableSlotsHidden
  , MonStatus (..)
  -- slice 9 base
  , MoveResult (..)
  , Attacker (..)
  , Staleness (..)
  , clearVolatileTurnState
  , baseMoveSlotsOf -- slice 10x
  , MonTurn (..)
  , freshTurn
  , modTurn
  , monMoveThisTurnResult
  , monMoveLastTurnResult
  , monNewlySwitched
  , monStatsRaisedThisTurn
  , monStatsLoweredThisTurn
  , monUsedItemThisTurn
  , monLastItem -- slice 9h
  , monAteBerry
  , monVolatileStaleness
  , monAttackedBy
  , monActiveMoveActions
  , monStaleness
  , monPendingStaleness
  , lastAttackedBy
  , noItem
  , EffectState (..)
  , noEffectState
  , Volatile (..)
  , CondEntry (..)
  , Field (..)
  , noField
  , noCond
  , SwitchFlag (..)
  , Mon (..)
  , Side (..)
  , RequestState (..)
  , Result (..)
  , Actor (..)
  , ActionKind (..)
  , Action (..)
  , MoveInUse (..)
  , FaintEntry (..)
  , Battle (..)
  , takeEffectOrder
  , sideOf
  , modifySide
  , sideUnion
  , withReach
  , monOf
  , modifyMon
  , activeOrig
  , activeMon
  , activeActor
  , slotMon
  , willAct
  , willMove
  ) where

import Data.Bits (clearBit, complement, setBit, shiftL, shiftR, testBit, (.&.), (.|.))
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U
import GHC.Generics (Generic)

import Engine.Dex (EvMask (..))
import Engine.Event (EffectKey)
import Engine.Format (Format)
import Engine.Rule (BoostStat (..))

-- | The two players (Showdown @p1@, @p2@).
data Player = P1 | P2
  deriving (Eq, Ord, Show, Enum, Bounded, Generic)

-- | The opposing player.
other :: Player -> Player
other P1 = P2
other P2 = P1

-- | 0 for 'P1', 1 for 'P2'.
playerIx :: Player -> Int
playerIx P1 = 0
playerIx P2 = 1

-- | Pokemon gender ('GenderNone' renders as the empty string in Showdown).
data Gender = GenderM | GenderF | GenderNone
  deriving (Eq, Show, Generic)

-- | Non-HP stats (Showdown @storedStats@).
data Stats = Stats
  { stAtk :: !Int
  , stDef :: !Int
  , stSpa :: !Int
  , stSpd :: !Int
  , stSpe :: !Int
  }
  deriving (Eq, Show)

-- | Stat stages (Showdown @pokemon.boosts@), each in [-6, 6]. Reset to 0 by @clearVolatile@: on switching
-- out and on fainting.
data Boosts = Boosts
  { bsAtk :: !Int
  , bsDef :: !Int
  , bsSpa :: !Int
  , bsSpd :: !Int
  , bsSpe :: !Int
  , bsAccuracy :: !Int
  , bsEvasion :: !Int
  }
  deriving (Eq, Show)

-- | All stages 0.
noBoosts :: Boosts
noBoosts = Boosts 0 0 0 0 0 0 0

-- | The stage of one stat.
boostOf :: BoostStat -> Boosts -> Int
boostOf s b = case s of
  BAtk -> bsAtk b
  BDef -> bsDef b
  BSpa -> bsSpa b
  BSpd -> bsSpd b
  BSpe -> bsSpe b
  BAccuracy -> bsAccuracy b
  BEvasion -> bsEvasion b
{-# INLINE boostOf #-}

-- | Set the stage of one stat.
setBoostOf :: BoostStat -> Int -> Boosts -> Boosts
setBoostOf s v b = case s of
  BAtk -> b {bsAtk = v}
  BDef -> b {bsDef = v}
  BSpa -> b {bsSpa = v}
  BSpd -> b {bsSpd = v}
  BSpe -> b {bsSpe = v}
  BAccuracy -> b {bsAccuracy = v}
  BEvasion -> b {bsEvasion = v}

-- | A move slot (Showdown @moveSlots@ entry).
data MoveSlot = MoveSlot
  { msMove :: !Int
  , msPP :: !Int
  , msMaxPP :: !Int
  , msDisabled :: !Bool
  -- ^ @moveSlot.disabled@ (true; never @'hidden'@). Set by @DisableMove@ handlers at @endTurn@. The slot object is
  -- shared with @baseMoveSlots@, so @clearVolatile@ does not reset it: a benched Pokemon keeps its flags until it
  -- is active at an @endTurn@.
  , msUsed :: !Bool
  -- ^ slice 10 base. @moveSlot.used@ (pokemon.ts 913): set by every @deductPP@ of the move (before the PP test, so a slot with no PP left sets it too), reset for
  -- each slot of the Pokemon that switches in (battle-actions.ts 159-161). Like 'msDisabled' it lives on the slot object shared with @baseMoveSlots@, so
  -- @clearVolatile@ keeps it. Nothing reads it yet.
  }
  deriving (Eq, Show)

-- | slice 10 base. The set's spread of one team member (Showdown @pokemon.set@'s @level@, @nature@, @evs@ and @ivs@), strict and immutable: what
-- @battle.spreadModify(species.baseStats, set)@ (battle.ts 2402-2419) and @statModify@ read when @setSpecies@ and @updateMaxHp@ recompute the stats.
data SetSpread = SetSpread
  { spLevel :: !Int
  , spNature :: !Int
  -- ^ An index into 'Engine.Dex.dxNatures'.
  , spEvs :: !(U.Vector Int)
  -- ^ hp, atk, def, spa, spd, spe.
  , spIvs :: !(U.Vector Int)
  -- ^ hp, atk, def, spa, spd, spe.
  -- slice 10i
  , spSpecies :: !Int
  -- ^ @pokemon.set.species@: the species the member was built with, which no forme change alters (Beat Up reads it for each ally's base Attack, moves.ts 1150-1165).
  , spMoves :: !(U.Vector Int)
  -- ^ @pokemon.set.moves@ as Dex move indices, in set order: written once at team building and never changed, unlike 'monMoves', which Transform, Sketch and the
  -- like rewrite. The Endless Battle Clause reads it (@pokemon.set.moves.map(toID).includes('recycle')@, battle.ts 1901-1902).
  }
  deriving (Eq, Show)

-- | @pokemon.status@: none, the five major statuses of slice 1 (sleep is not in the slice), and the @fnt@
-- marker Showdown sets in @checkFainted@.
data MonStatus = StatusNone | StatusFainted | StatusBrn | StatusPar | StatusPsn | StatusTox | StatusFrz
  -- slice 9 base
  | StatusSlp
  -- ^ @slp@: no move or rule produces it yet (phase 9b adds the condition and 'Engine.Rule.StatusId' 'Slp'), so nothing sets it; a cure (Lum,
  -- Heal Bell) clears any status by its id.
  deriving (Eq, Show)

-- | @pokemon.moveThisTurnResult@ and @moveLastTurnResult@ (pokemon.ts 221-251): @undefined@, @null@, @false@ or @true@. @false@ is a move that failed
-- (Stomping Tantrum and Temper Flare read it), @null@ one that did not try to do anything (a Protect-blocked move, a failed charge turn),
-- @undefined@ none this turn. Written in battle-actions.ts 319-342, 435-438, 575, 682 and reset by @clearVolatile@ and @endTurn@.
data MoveResult = MoveUndefined | MoveNull | MoveFalse | MoveTrue
  deriving (Eq, Show)

-- | An entry of @pokemon.attackedBy@ (pokemon.ts 941-950, @gotAttacked@): who attacked, for how much, and whether it was this turn.
data Attacker = Attacker
  { atSource :: !Actor
  -- ^ @source@: the attacking Pokemon.
  , atDamage :: !Int
  -- ^ @damage@: the last hit's damage when a number, else 0.
  , atNumeric :: !Bool
  -- ^ @typeof damageValue === 'number'@ (the filter of @getLastDamagedBy@).
  , atThisTurn :: !Bool
  -- ^ @thisTurn@: true when pushed, false from the next @endTurn@ on (battle.ts 1720-1727).
  , atMove :: !Int
  -- ^ @move@: the 'Engine.Dex' index of the move's id.
  , atSlot :: !Player
  -- ^ @slot@ (@source.getSlot()@): the attacker's side; singles has the one position.
  , atPhysical :: !Bool
  -- ^ Whether the move was physical as it was used (Tera Blast and Shell Side Arm can be either). Showdown's entry has none: "Engine.Suppose" reads it for the hit that a Counter remembers. A battle built from a
  -- description has the category of the move's own data.
  , atHp :: !Int
  -- ^ The HP that the Pokemon had before the move, all of its hits ('atDamage' is the last one's alone). Showdown's entry has none: "Engine.Suppose" reads it for the HP with which the turn's moves were
  -- ordered. -1 in a battle built from a description, which does not say.
  }
  deriving (Eq, Show)

-- | @pokemon.staleness@, @pendingStaleness@ (pokemon.ts 308-313): @undefined@, @'internal'@ or @'external'@. @volatileStaleness@ is only ever
-- @'external'@, so it is a 'Bool'.
data Staleness = StaleNone | StaleInternal | StaleExternal
  deriving (Eq, Show)

-- | Showdown's @EffectState@ (the object an effect keeps its data in), as one generic record.
-- A slot that Showdown's object does not have holds -1 ("key absent"); the meaning of 'esA' and 'esB' belongs
-- to the effect (toxic's @stage@ is the status state's 'esA').
data EffectState = EffectState
  { esOrder :: !Int
  -- ^ @effectOrder@ (@battle.initEffectState@, battle.ts 3381): the value of 'bEffectOrder' when the state was created
  -- for an id and a target that is a side or an active Pokemon, else 0.
  , esDuration :: !Int
  -- ^ @duration@; 0 = none.
  , esA :: !Int
  , esB :: !Int
  , esHasTarget :: !Bool
  -- ^ Whether @effectState.target@ is set, for a field state (weather, terrain, pseudo-weather): it has none when
  -- created (field.ts 70, 141, 200) and @runEvent@ sets it to the Field when it runs one of its callbacks
  -- (battle.ts 908-909); @clearEffectState@ keeps it (3394). It changes the in-place check of @fieldEvent@
  -- (battle.ts 548-561). Pokemon and side states are created with their target, and do not read this.
  }
  deriving (Eq, Show)

-- | A fresh @initEffectState({})@: no duration, no keys.
noEffectState :: EffectState
noEffectState = EffectState 0 0 (-1) (-1) False

-- | An entry of @pokemon.volatiles@: the condition id (a 'Engine.Event.CondId' index) and its state. The vector
-- keeps insertion order, as a JavaScript object does.
data Volatile = Volatile !Int !EffectState
  deriving (Eq, Show)

-- | An entry of @side.sideConditions@ or @field.pseudoWeather@: the field-condition id (an index into the @Dex@
-- field-condition table) and its state. The vector keeps insertion order, as a JavaScript object does. Layers (Spikes,
-- Toxic Spikes) are the state's 'esA', -1 when the key is absent.
data CondEntry = CondEntry !Int !EffectState
  deriving (Eq, Show)

-- | No weather, terrain: the id of "no condition".
noCond :: Int
noCond = -1

-- | Showdown's @battle.field@: the weather and terrain with their states (battle.ts @field@, field.ts), and the
-- pseudo-weathers in insertion order. 'noCond' ids mean none (Showdown's @''@).
data Field = Field
  { fWeather :: !Int
  , fWeatherState :: !EffectState
  , fTerrain :: !Int
  , fTerrainState :: !EffectState
  , fPseudo :: !(SV.Vector CondEntry)
  , fHeard :: {-# UNPACK #-} !EvMask
  -- ^ Derived (speed pass, work package 2): the union of 'Engine.Dex.cnEvents' over the pseudo-weathers, the weather and the terrain. 'Engine.Heard.eventHeard' reads
  -- it. Every write of 'fPseudo', 'fWeather' or 'fTerrain' refreshes it ('Engine.Heard.refreshFieldHeard'); a property checks it at every decision point.
  }
  deriving (Eq, Show)

-- | An empty field.
noField :: Field
noField = Field noCond noEffectState noCond noEffectState SV.empty (EvMask 0 0)

-- | @pokemon.item === ''@.
noItem :: Int
noItem = -1

-- | One Pokemon.
data Mon = Mon
  { monSpecies :: !Int
  , monLevel :: !Int
  , monGender :: !Gender
  , monMaxHp :: !Int
  , monHp :: !Int
  , monStats :: !Stats
  , monBoosts :: !Boosts
  , monType1 :: !Int
  , monType2 :: !Int
  -- ^ -1 when single-typed. Showdown's stored @pokemon.types@: nothing changes them yet. Read types through
  -- 'Engine.Damage.monTypes' (@getTypes()@), never from these.
  , monTeraType :: !Int
  -- ^ @pokemon.teraType@: the set's @teraType@, or the species' first type (pokemon.ts 473). A type id; Stellar is one.
  , monTerastallized :: !Bool
  -- ^ @pokemon.terastallized@ is set (to 'monTeraType'). Deleted when the Pokemon faints (battle.ts 2617); a switch
  -- keeps it.
  , monTypeBits :: !Int
  -- ^ Two things in one word (a new field would add a word to every copy of the Pokemon): in the low 32 bits @pokemon.stellarBoostedTypes@ (pokemon.ts 285) as a bit set over type ids, the
  -- types a Stellar Pokemon's boost has been spent on ('monStellarBoosted'); from bit 32 up @pokemon.apparentType@, as 'monApparentType' says.
  , monMoves :: !(SV.Vector MoveSlot)
  , monSpeed :: !Int
  -- ^ Showdown's cached @pokemon.speed@ (refreshed only by @updateSpeed@ / @setSpecies@).
  , monFainted :: !Bool
  , monFaintQueued :: !Bool
  , monActive :: !Bool
  -- ^ @isActive@.
  , monSwitchFlag :: !SwitchFlag
  -- ^ @pokemon.switchFlag@ (pokemon.ts 162: @ID | boolean@).
  , monForceSwitchFlag :: !Bool
  -- ^ @pokemon.forceSwitchFlag@ (pokemon.ts 163): set on the target of a @forceSwitch@ move by @spreadMoveHit@ step 6
  -- (battle-actions.ts 1418-1420), consumed by the action tail's phazing step (battle.ts 2866-2873) in the same action, so it is
  -- never set at a decision point. Red Card (slice 6c) sets it too.
  , monStatus :: !MonStatus
  -- ^ @pokemon.status@: 'StatusFainted' (@fnt@) from @checkFainted@ until the Pokemon is replaced. A Pokemon
  -- that faints keeps its status until then (@faint@ does not touch it).
  , monStatusState :: !EffectState
  -- ^ @pokemon.statusState@. Its 'esA' is @stage@ (toxic's counter), or -1 when the key is absent. @setStatus@
  -- builds a fresh state (absent), toxic's @onStart@ sets the stage to 0, its @onSwitchIn@ resets it to 0 and each
  -- residual increments it. @fnt@ and the @status = ''@ of a replaced faint are plain assignments that leave
  -- @statusState@ alone, so a Pokemon that fainted badly poisoned keeps its stage.
  , monAbility :: !Int
  -- ^ An index into the @Dex@ ability table (@pokemon.ability@).
  , monBaseAbility :: !Int
  -- ^ @pokemon.baseAbility@ (pokemon.ts 442): the set's ability; the Tera forme change sets it to the forme's ability
  -- (1511, unconditionally). @clearVolatile@ restores 'monAbility' from it on a switch-out and on a faint (1544).
  , monSetAbility :: !Int
  -- ^ @toID(set.ability)@, which never changes. The faint path's formeRegression branch resets 'monBaseAbility' to it
  -- (battle.ts 2607-2611), before @clearVolatile@.
  , monAbilityState :: !EffectState
  , monItem :: !Int
  -- ^ An index into the @Dex@ item table, or 'noItem'.
  , monItemState :: !EffectState
  , monVolatiles :: !(SV.Vector Volatile)
  -- ^ @pokemon.volatiles@ in insertion order (flinch, duration 1: set by a flinch secondary, removed by the next
  -- @Residual@ and by @clearVolatile@).
  -- slice 7c
  , monLastMove :: !Int
  -- ^ @pokemon.lastMove@ (pokemon.ts 190): the 'Engine.Dex' move index of the move last used, -1 for @null@. Set by @moveUsed@ in
  -- @runMove@ once the move got past @BeforeMove@ and the PP check (a Struggle sets it too), cleared by @clearVolatile@ (a switch-out
  -- and a faint). Encore reads it.
  , monActiveTurns :: !Int
  -- ^ @pokemon.activeTurns@ (pokemon.ts 264): 0 when the Pokemon switches in (battle-actions.ts 157), +1 at each @endTurn@ while it
  -- is on the field and not fainted (battle.ts 1782). Taunt and Speed Boost read it.
  -- slice 8a
  , monShieldBoost :: !Bool
  -- ^ @pokemon.shieldBoost@ (pokemon.ts 501-502, abilities.ts 855-856): Dauntless Shield has boosted this Pokemon. Set once and never reset,
  -- not by a switch-out nor by a faint, so the ability fires once per battle per Pokemon.
  -- slice 9 base
  , monTrapped :: !Bool
  -- ^ @pokemon.trapped@ (pokemon.ts 1107-1109, battle.ts 1742-1744): reset and recomputed by @endTurn@'s @TrapPokemon@ event, and set by a hard
  -- lock when the move request is made. @legalChoices@ offers no switch while it is set.
  -- slice 10 base
  , monBaseSpecies :: !Int
  -- ^ @pokemon.baseSpecies@ (pokemon.ts 1409-1528): the species 'monSpecies' goes back to at @clearVolatile@ (@setSpecies(baseSpecies)@, 1581). A permanent forme
  -- change sets it, a non-permanent one does not; the faint path's @formeRegression@ sets it back to the set's species (battle.ts 2607-2608).
  , monBaseStoredStats :: !Stats
  -- ^ @pokemon.baseStoredStats@ (pokemon.ts 1428): the stats of 'monBaseSpecies' from the set, which 'monStats' (@storedStats@) takes again at @clearVolatile@.
  -- A transform would not write it (1428: `if (!isTransform)`); nothing transforms yet.
  , monLastMoveUsed :: !Int
  -- ^ @pokemon.lastMoveUsed@ (pokemon.ts 193, battle-actions.ts 455): the 'Engine.Dex' index of the move last used, whether chosen or called, -1 for @null@. Set
  -- at the start of every @useMoveInner@, cleared by @clearVolatile@. Distinct from 'monLastMove', which only @moveUsed@ writes. Conversion 2 reads it.
  , monLastMoveUsedType :: !Int
  -- ^ slice 10z. @pokemon.lastMoveUsed.type@: the type of the ActiveMove that 'monLastMoveUsed' names, as the ModifyType and ModifyMove events left it (`lastMoveUsed` is the same
  -- object that @useMoveInner@ then mutates: Pixilate, Weather Ball, Liquid Voice, Tera Blast, Judgment, Normalize...). 'noType' when 'monLastMoveUsed' is -1. Written beside it
  -- ('Engine.Turn.useMoveInner': the move's own type at the start, then the changed one once the events have run), cleared with it; Conversion 2 reads it.
  , monAddedType :: !Int
  -- ^ @pokemon.addedType@ (pokemon.ts 152): a type id, or -1 for @''@. Cleared by @setType@ (2146), @setSpecies@ (1416) and Terastallization (battle-actions.ts
  -- 2007); set by @addType@ (2156). Nothing sets it yet, and 'Engine.Damage.monTypes' (a pair) does not read it: @getTypes@ appends it (2166), which the phase that sets it must add (the @???@ type is 'Engine.Dex.noType', as
  -- for Struggle).
  -- slice 10i
  , monBondTriggered :: !Bool
  -- ^ @pokemon.bondTriggered@ (pokemon.ts 279, 499): Battle Bond has boosted this Pokemon. Set once and never reset, not by a switch-out nor by a faint, as 'monShieldBoost'.
  , monSyrupTriggered :: !Bool
  -- ^ @pokemon.syrupTriggered@ (pokemon.ts 284, 503): Supersweet Syrup has lowered the foe's evasion. Set once and never reset.
  , monSwordBoost :: !Bool
  -- ^ @pokemon.swordBoost@ (pokemon.ts 282, 501): Intrepid Sword has boosted this Pokemon. Set once and never reset.
  , monFormeFlags :: !Int
  -- ^ Two of Showdown's forme flags and the set's shiny flag in one word (every Pokemon update copies the whole record, so a word is paid by every step): bit 0 is 'monFormeRegression', bit 1 'monHeroShown', bit 2 'monShiny'.
  , monHeard :: {-# UNPACK #-} !EvMask
  -- ^ Derived (speed pass, work package 2): the union of 'Engine.Dex.cnEvents' over the Pokemon's status condition, volatiles, ability and item (not the slot conditions, which
  -- 'sSlotHeard' holds). 'Engine.Heard.eventHeard' reads it. Every write of 'monStatus', 'monVolatiles', 'monAbility' or 'monItem' refreshes it ('Engine.Heard.refreshMonHeard');
  -- a property checks it at every decision point.
  , monTurn :: !MonTurn
  -- ^ The rarely-read per-turn fields below, in one record so that the updates of the hot fields copy fewer words. Read them through the accessors
  -- named as the Showdown fields ('monMoveThisTurnResult' ...), update them with 'modTurn'.
  }
  deriving (Eq, Show)

-- | The slice 9 base's per-turn Pokemon state (docs/handlers.md, 9-base findings), not unpacked into 'Mon'.
data MonTurn = MonTurn
  { mtMoveThisTurnResult :: !MoveResult
  , mtMoveLastTurnResult :: !MoveResult
  -- ^ @moveThisTurnResult@ / @moveLastTurnResult@: the last is the first's value at the previous @endTurn@ (battle.ts 1691-1692).
  , mtNewlySwitched :: !Bool
  -- ^ @pokemon.newlySwitched@: true from @clearVolatile@ (so from construction) until the next @endTurn@ (pokemon.ts 1573; battle.ts 1690).
  , mtAttackedBy :: !(SV.Vector Attacker)
  -- ^ @pokemon.attackedBy@, oldest first. Pushed by @gotAttacked@ after a move's hit loop; @endTurn@ clears @thisTurn@ and drops entries whose
  -- source is no longer active; @clearVolatile@ empties it.
  , mtStatsRaisedThisTurn :: !Bool
  , mtStatsLoweredThisTurn :: !Bool
  -- ^ @statsRaisedThisTurn@ / @statsLoweredThisTurn@ (battle.ts 2102-2103): set by a @boost@ with a positive / negative stage change, reset at @endTurn@
  -- (except at turn 1) and when the Pokemon leaves the field.
  , mtActiveMoveActions :: !Int
  -- ^ @pokemon.activeMoveActions@ (pokemon.ts 496, battle-actions.ts 158, 274): 0 at switch-in, +1 for each @runMove@.
  , mtUsedItemThisTurn :: !Bool
  -- ^ @pokemon.usedItemThisTurn@ (pokemon.ts 1866): set by @useItem@ (and 9h's @eatItem@), reset like the two above.
  , mtStaleness :: !Staleness
  , mtPendingStaleness :: !Staleness
  , mtVolatileStaleness :: !Bool
  -- ^ The three fields of the Endless Battle Clause (pokemon.ts 308-313). @pendingStaleness@ is set by @setItem@ and cleared by @takeItem@;
  -- @volatileStaleness@ (@'external'@) is cleared by @clearVolatile@. Nothing makes a Pokemon stale in the base: @staleness@ is set by the eat
  -- path (9h) and @volatileStaleness@ by Skill Swap (9c).
  -- slice 9h: these two are kept here with the other rarely-read per-Pokemon fields (the design's State table puts them on 'Mon')
  , mtLastItem :: !Int
  -- ^ @pokemon.lastItem@ (pokemon.ts 125, 448): the item index last used or eaten, 'noItem' for none. Set by @useItem@, @eatItem@ and Fling's @fling@
  -- volatile; cleared by Recycle's @onHit@. A switch-out does not clear it (@clearVolatile@ does not touch it; battle-actions.ts 148's move to the
  -- replacement is for @gen <= 4@), so 'clearVolatileTurnState' leaves it.
  , mtHurtThisTurn :: !Int
  -- ^ slice 10 base. @pokemon.hurtThisTurn@ (pokemon.ts 258): the HP after the last damage of @spreadDamage@ (battle.ts 2155), -1 for @null@. Reset at @endTurn@ except
  -- at turn 1 (battle.ts 1699) and by @clearVolatile@ (pokemon.ts 1572). Nothing reads it yet. The direct damage paths (@directDamage@, @pokemon.damage@ called
  -- by an effect) do not write it, as in Showdown.
  , mtTimesAttacked :: !Int
  -- ^ @pokemon.timesAttacked@ (pokemon.ts 261, 492): added by the hit loop after @gotAttacked@ (battle-actions.ts 1055-1058). Not per turn: nothing resets it
  -- (@clearVolatile@ does not touch it). It lives here with the other rarely-read fields. Nothing reads it yet.
  , mtAteBerry :: !Bool
  -- ^ @pokemon.ateBerry@ (pokemon.ts 127, 450): set by @eatItem@, Bug Bite's and Fling's @onHit@. Nothing on the whitelist reads it (Belch is not on it).
  -- slice 10h. @baseMoveSlots@ against @moveSlots@ (pokemon.ts 66, 1541). In Showdown the two arrays share their slot objects, so a PP deduction, a disable or
  -- @used@ on a slot shows in both, and only Mimic (which replaces @moveSlots[i]@ with a new object) and Sketch (which replaces both) make them differ.
  -- 'monMoves' is @moveSlots@. When no slot has been replaced the base is empty (the two are the same objects). When Mimic replaces slot i it saves the Pokemon's
  -- slots here (the replaced slot as it was) and sets bit i of 'mtMimicMask'; the other slots of 'monMoves' stay the live ones. 'clearVolatileTurnState' puts the
  -- saved slot back for every bit and empties both (@this.moveSlots = this.baseMoveSlots.slice()@). Sketch changes 'monMoves' only, plus the base when it is not empty.
  -- slice 10x. A Transform saves here the slots as 'baseMoveSlots' has them ('baseMoveSlotsOf': the Mimic-replaced slots restored), 'mtMimicMask' is then 0 and 'mtTransformed'
  -- makes 'clearVolatileTurnState' give all of them back (`this.moveSlots = this.baseMoveSlots.slice()`, pokemon.ts 1536, 1541); Mimic and Sketch fail on a transformed user.
  , mtBaseMoves :: !(SV.Vector MoveSlot)
  , mtMimicMask :: !Int
  -- slice 10x. Transform's and Illusion's state, with the other rarely-read fields (the design's State table: "Transform's copied state, Illusion's disguise")
  , mtTransformed :: !Bool
  -- ^ @pokemon.transformed@ (pokemon.ts 138, 1312): set by @transformInto@, cleared by @clearVolatile@ (1543). 'Engine.Damage.ignoringAbilityMon', Neutralizing Gas and the
  -- faint's @formeRegression@ read it.
  , mtNoTera :: !Bool
  -- ^ @pokemon.canTerastallize === false@ (pokemon.ts 1399): a Pokemon that transformed into Ogerpon or Terapagos while it could still Terastallize cannot, until @clearVolatile@
  -- gives it its Tera type back (1546). A side that has Terastallized hides every member's choice anyway ('Engine.State.sTeraUsed'), as it nulls @canTerastallize@.
  , mtHidden :: !Int
  -- ^ The move slots whose @disabled@ is @'hidden'@ (Imprison's @disableMove(id, true)@, moves.ts 9512), as a bit set over the slot index (bits 0 to 7): the slot is disabled ('msDisabled') and
  -- its request line shows it enabled (pokemon.ts 1046-1048, in singles the Pokemon is always the last active one). A visible disable overwrites it (`moveSlot.disabled !== true`,
  -- 'disableSlots'), and 'Engine.Turn.endTurn' enables every slot again. Only 'Engine.Choice.legalChoices' reads it.
  -- view slice (v-f): from bit 8 up, the request's own fields ('reqMaybeDisabled' and the rest of this module's @req@ names, in the numbering of 'reqOf': the bits above 8 shifted down), kept
  -- here and not in a field of their own because a 'MonTurn' is copied by every update of the Pokemon's rarely-read state, and one more word was 0.3% of a playout's allocation:
  -- @pokemon.maybeDisabled@ (pokemon.ts 133: Imprison's @onFoeDisableMove@, moves.ts 9514), @pokemon.maybeTrapped@ (132: the @MaybeTrapPokemon@ abilities and the foe-species loop,
  -- battle.ts 1745-1773), whether @pokemon.trapped@ is @'hidden'@ (1629-1634) rather than @true@, @pokemon.knownType === false@ ('reqTypeUnknown'; 153: set by Transform and Reflect Type on a
  -- foe's type, undone by every type or species change, a Terastallization and a hit taken, battle.ts 1718), and what rejected choices have changed in the request ('reqUpdated').
  -- @endTurn@ resets the first three (battle.ts 1702-1743) before it recomputes them; 'monTrapped' stays the truthiness of @trapped@. (@maybeLocked@ is derived: @getMoveRequestData@
  -- sets it to @maybeDisabled@, and nothing else sets it in Gen 9.) A switch-out and a faint clear all of it, which is where @clearVolatile@ makes @knownType@ true.
  , mtIllusion :: !Int
  -- ^ @pokemon.illusion@ (pokemon.ts 137, 458): the orig of the party member the Pokemon looks like, -1 for @null@. Set by Illusion's @onBeforeSwitchIn@, cleared by its @End@ and
  -- @Faint@. It is no part of the trace; Showdown reads it where 'Engine.Dispatch.transformInto', Neutralizing Gas, Terastallization and the faint test it.
  }
  deriving (Eq, Show)

-- | A fresh 'MonTurn' as the constructor and @clearVolatile@ leave it (pokemon.ts 479-496, 1565-1576).
freshTurn :: MonTurn
freshTurn = MonTurn MoveUndefined MoveUndefined True SV.empty False False 0 False StaleNone StaleNone False noItem (-1) 0 False SV.empty 0 False False 0 (-1)

-- | Update the per-turn record of a Pokemon.
modTurn :: (MonTurn -> MonTurn) -> Mon -> Mon
modTurn f m = m {monTurn = f (monTurn m)}
{-# INLINE modTurn #-}

monMoveThisTurnResult, monMoveLastTurnResult :: Mon -> MoveResult
monMoveThisTurnResult = mtMoveThisTurnResult . monTurn
monMoveLastTurnResult = mtMoveLastTurnResult . monTurn

monNewlySwitched, monStatsRaisedThisTurn, monStatsLoweredThisTurn, monUsedItemThisTurn, monVolatileStaleness :: Mon -> Bool
monNewlySwitched = mtNewlySwitched . monTurn
monStatsRaisedThisTurn = mtStatsRaisedThisTurn . monTurn
monStatsLoweredThisTurn = mtStatsLoweredThisTurn . monTurn
monUsedItemThisTurn = mtUsedItemThisTurn . monTurn
monVolatileStaleness = mtVolatileStaleness . monTurn

monAttackedBy :: Mon -> SV.Vector Attacker
monAttackedBy = mtAttackedBy . monTurn

-- slice 9h
monLastItem :: Mon -> Int
monLastItem = mtLastItem . monTurn

-- slice 10x
monTransformed, monNoTera :: Mon -> Bool
monTransformed = mtTransformed . monTurn
monNoTera = mtNoTera . monTurn

monBaseMoves :: Mon -> SV.Vector MoveSlot
monBaseMoves = mtBaseMoves . monTurn

monIllusion :: Mon -> Int
monIllusion = mtIllusion . monTurn

-- | view slice. @pokemon.apparentType@ (pokemon.ts 155, 2148; battle.ts 1733), the types the players were last told: -1 when it is the Pokemon's own stored types (what @setType@ and
-- @setSpecies@ leave), else the pair that Reflect Type kept (`source.apparentType = oldApparentType`, data/moves.ts 14913) or that a Terastallization set, as
-- @(t1 + 2) + 32 * (t2 + 2)@. @endTurn@ tells the players the real types when they differ (battle.ts 1730-1740). It is kept in 'monTypeBits' from bit 32 up, as its value plus one, so that a
-- Pokemon that never meets any of these has 0 there.
monApparentType :: Mon -> Int
monApparentType m = (monTypeBits m `shiftR` 32) - 1

-- | The Pokemon with its apparent types set ('monApparentType'), -1 for its own stored types.
setApparentType :: Int -> Mon -> Mon
setApparentType v m = m {monTypeBits = (monTypeBits m .&. 0xFFFFFFFF) .|. ((v + 1) `shiftL` 32)}

-- | @pokemon.stellarBoostedTypes@ as a bit set over type ids (the low 32 bits of 'monTypeBits').
monStellarBoosted :: Mon -> Int
monStellarBoosted m = monTypeBits m .&. 0xFFFFFFFF

monHiddenDisabled :: Mon -> Int
monHiddenDisabled = (.&. 255) . mtHidden . monTurn

-- | The request fields of a Pokemon (bits 8 and up of 'mtHidden'), from bit 0: the bits named below.
reqOf :: Mon -> Int
reqOf m = mtHidden (monTurn m) `shiftR` 8

-- | Change the request fields of a Pokemon's per-turn record.
modReq :: (Int -> Int) -> MonTurn -> MonTurn
modReq f t = t {mtHidden = (mtHidden t .&. 255) .|. (f (mtHidden t `shiftR` 8) `shiftL` 8)}

-- | The bits of 'reqOf'.
reqMaybeDisabled, reqMaybeTrapped, reqTrapHidden, reqTypeUnknown :: Int
reqMaybeDisabled = 1
reqMaybeTrapped = 2
reqTrapHidden = 4
reqTypeUnknown = 8

-- | What Showdown's rejected choices have changed in the active Pokemon's request (@side.activeRequest.active[0]@) since 'Engine.Turn' made it, as the high bits of 'reqOf': the
-- request's @update@ flag (@emitRequest(.., true)@, side.ts 523-526), @trapped@ set and @maybeTrapped@ dropped (a rejected switch, 996-1004), @maybeLocked@ dropped (every move
-- choice and @testfight@: @updateDisabledRequest@, 861-868), and the move slots marked @disabled@ (a rejected move, 740-770; 'reqSlotDisabled'). They are 0 for a request as made;
-- 'Engine.Turn.step' clears them where the choices are committed (a new request is a new object), and @endTurn@'s reset leaves them alone because it is made before any choice.
-- (They live in the Pokemon, not the side: the update is to that Pokemon's request, and a field of 'Side' is copied by every update of a Pokemon.)
reqUpdated, reqTrappedNow, reqLockedGone :: Int
reqUpdated = 1 `shiftL` 4
reqTrappedNow = 1 `shiftL` 5
reqLockedGone = 1 `shiftL` 6

-- | The bit of a move slot (0-based) that a rejected choice marked @disabled@.
reqSlotDisabled :: Int -> Int
reqSlotDisabled i = 1 `shiftL` (8 + i)

-- | The bits of every request update (all above the four fields).
reqUpdateBits :: Int
reqUpdateBits = complement (1 `shiftL` 4 - 1)

-- | Whether a rejected choice has set any of the bits (@hasReq reqUpdated m@).
hasReq :: Int -> Mon -> Bool
hasReq mask m = reqOf m .&. mask /= 0

monMaybeDisabled, monMaybeTrapped, monTrapHidden, monTypeUnknown :: Mon -> Bool
monMaybeDisabled m = testBit (reqOf m) 0
monMaybeTrapped m = testBit (reqOf m) 1
monTrapHidden m = testBit (reqOf m) 2
monTypeUnknown m = testBit (reqOf m) 3

-- | Set a request field (@setReqFlag reqMaybeTrapped True@) or clear it.
setReqFlag :: Int -> Bool -> Mon -> Mon
setReqFlag bit on m
  | on' == r = m -- (a test first, as 'knowType': the usual write changes nothing and then copies nothing)
  | otherwise = modTurn (modReq (const on')) m
  where
    r = reqOf m
    on' = if on then r .|. bit else r .&. complement bit

-- | Write @pokemon.trapped@ (its truthiness, 'monTrapped') and the request fields in one copy of the Pokemon, and none when both are as they were.
setTrapState :: Bool -> (Int -> Int) -> Mon -> Mon
setTrapState trapped f m
  | monTrapped m == trapped && r' == r = m
  | otherwise = m {monTrapped = trapped, monTurn = if r' == r then monTurn m else modReq (const r') (monTurn m)}
  where
    r = reqOf m
    r' = f r

-- | @pokemon.knownType = true@: every @setSpecies@, @setType@, Terastallization and hit taken (the writes are in 'Engine.Dispatch' and 'Engine.Turn'). A test first, so the usual case
-- (the flag is clear) allocates nothing.
knowType :: Mon -> Mon
knowType m = if monTypeUnknown m then setReqFlag reqTypeUnknown False m else m

-- | @pokemon.trapped = pokemon.maybeTrapped = false@ (battle.ts 1743): the trap fields back to their start. @maybeDisabled@ (reset earlier, 1702) and @knownType@ stay.
clearReqFlags :: Mon -> Mon
clearReqFlags m = modTurn (modReq (.&. (reqMaybeDisabled .|. reqTypeUnknown))) m

-- | @pokemon.disableMove(id)@ (pokemon.ts 1647-1658) on every slot the predicate selects, as the handlers that disable moves call it: the slot is disabled, visibly (`disabled = true`,
-- which also overwrites a hidden disable: `moveSlot.disabled !== true`), so its hidden mark goes.
disableSlots :: (MoveSlot -> Bool) -> Mon -> Mon
disableSlots f m = modTurn (\t -> t {mtHidden = SV.ifoldl' (\acc i ms -> if f ms then clearBit acc i else acc) (mtHidden t) (monMoves m)})
  m {monMoves = SV.map (\ms -> if f ms then ms {msDisabled = True} else ms) (monMoves m)}

-- | @pokemon.disableMove(id, true)@: hidden. A slot that is already disabled visibly stays so (`moveSlot.disabled !== true` fails); any other becomes hidden-disabled.
disableSlotsHidden :: (MoveSlot -> Bool) -> Mon -> Mon
disableSlotsHidden f m = modTurn (\t -> t {mtHidden = SV.ifoldl' (\acc i ms -> if f ms && not (visible t i ms) then setBit acc i else acc) (mtHidden t) (monMoves m)})
  m {monMoves = SV.map (\ms -> if f ms then ms {msDisabled = True} else ms) (monMoves m)}
  where
    visible t i ms = msDisabled ms && not (testBit (mtHidden t) i)

-- slice 10 base
monHurtThisTurn, monTimesAttacked :: Mon -> Int
monHurtThisTurn = mtHurtThisTurn . monTurn
monTimesAttacked = mtTimesAttacked . monTurn

monAteBerry :: Mon -> Bool
monAteBerry = mtAteBerry . monTurn

monActiveMoveActions :: Mon -> Int
monActiveMoveActions = mtActiveMoveActions . monTurn

monStaleness, monPendingStaleness :: Mon -> Staleness
monStaleness = mtStaleness . monTurn
monPendingStaleness = mtPendingStaleness . monTurn

-- | @pokemon.getLastAttackedBy()@ (pokemon.ts 951-954): the newest entry of @attackedBy@, if any.
lastAttackedBy :: Mon -> Maybe Attacker
lastAttackedBy m = monAttackedBy m SV.!? (SV.length (monAttackedBy m) - 1)

-- | The part of @pokemon.clearVolatile@ (pokemon.ts 1530-1582) that is the per-turn record and the move slots: both move results back to @undefined@, @attackedBy@ emptied,
-- @newlySwitched@ true, @hurtThisTurn@ null and @volatileStaleness@ cleared (1566-1576), @transformed@ false and the Tera bar lifted (1543, 1547), and @moveSlots@ the base slots (1541).
-- Used where the engine clears a Pokemon's volatile state: a switch-out and a faint. The rest of @clearVolatile@ is written beside it at both places: the stat stages, the volatiles
-- and their links, the last moves, the ability ('Engine.Dispatch.revertAbility'), the species ('Engine.Dispatch.revertForme') and the item's @started@ flag
-- ('Engine.Dispatch.clearItemStarted'). Fields that @clearVolatile@ does not name stay as they are (@statusState@, @lastItem@, @timesAttacked@, the once-only flags).
clearVolatileTurnState :: Mon -> Mon
clearVolatileTurnState m0 = modTurn (\t -> t
  { mtMoveThisTurnResult = MoveUndefined
  , mtMoveLastTurnResult = MoveUndefined
  , mtAttackedBy = SV.empty
  , mtNewlySwitched = True
  , mtVolatileStaleness = False
  , mtHurtThisTurn = -1 -- slice 10 base: `this.hurtThisTurn = null` (pokemon.ts 1572)
  -- slice 10x: `this.transformed = false` (1543), `if (this.canTerastallize === false) this.canTerastallize = this.teraType` (1546), and `this.moveSlots = this.baseMoveSlots.slice()` (1536, below)
  , mtTransformed = False
  , mtNoTera = False
  , mtHidden = 0
  }) (restoreMoveSlots m0)

-- | Showdown's @baseMoveSlots@ of a Pokemon as the slots it would give back (slice 10h and 10x): while transformed, the saved slots ('mtBaseMoves', all of them: `transformInto` left
-- @baseMoveSlots@ alone and made new @moveSlots@); else the live slots, except the ones Mimic replaced (bit i of 'mtMimicMask'), which are the saved ones. In Showdown the two
-- arrays share their slot objects, so a PP deduction shows in both; the saved vector's other slots are stale and are not read.
baseMoveSlotsOf :: Mon -> SV.Vector MoveSlot
baseMoveSlotsOf m
  | mtTransformed t = base
  | SV.null base && mask == 0 = monMoves m
  | otherwise = SV.imap (\j s -> if testBit mask j then base SV.! j else s) (monMoves m)
  where
    t = monTurn m
    base = mtBaseMoves t
    mask = mtMimicMask t

-- | @this.moveSlots = this.baseMoveSlots.slice()@ (pokemon.ts 1541, 1536): the slots go back to the base ones, and the base is the live slots again.
restoreMoveSlots :: Mon -> Mon
restoreMoveSlots m
  | SV.null (mtBaseMoves t) && mtMimicMask t == 0 = m
  | otherwise = (modTurn (\tn -> tn {mtBaseMoves = SV.empty, mtMimicMask = 0}) m) {monMoves = baseMoveSlotsOf m}
  where
    t = monTurn m

-- | One side.
data Side = Side
  { sMons :: !(SV.Vector Mon)
  -- ^ Indexed by orig (original team position); never reordered.
  , sSlots :: !(U.Vector Int)
  -- ^ Current slot order: slot -> orig. In singles the active Pokemon is slot 0.
  , sLeft :: !Int
  -- ^ @pokemonLeft@.
  , sHasActive :: !Bool
  -- ^ @side.active[0]@ is set (true once the lead has switched in).
  , sConds :: !(SV.Vector CondEntry)
  -- ^ @side.sideConditions@ in insertion order (hazards, screens, Tailwind).
  , sTeraUsed :: !Bool
  -- ^ A member has terastallized, so every member's @canTerastallize@ is null (battle-actions.ts 2004-2006).
  -- @canTerastallize@ itself is not stored: it is @teraType@ unless this is set (battle-actions.ts 1982-1988; no
  -- gen9ou Pokemon can hold a Z-crystal or Mega Evolve).
  -- slice 8b
  , sTotalFainted :: !Int
  -- ^ @side.totalFainted@ (side.ts 263: 0 at the start; battle.ts 2601: +1 for each faint while it is below 100). Supreme Overlord reads it.
  -- slice 9 base
  , sSetItems :: !(U.Vector Int)
  -- ^ @toID(pokemon.set.item)@ of each member, indexed by orig ('noItem' for none): the item the set started with, which never changes. The Endless
  -- Battle Clause's berry-cycling test reads it (battle.ts 1889).
  -- slice 9e
  , sSetSpreads :: !(SV.Vector SetSpread)
  -- ^ slice 10 base. The level, nature, EVs and IVs of each member, indexed by orig: @pokemon.set@'s, which never changes ('sSetItems' keeps the items).
  , sFaintedThisTurn :: !Int
  , sFaintedLastTurn :: !Int
  -- ^ slice 10 base. @side.faintedThisTurn@ and @faintedLastTurn@ (side.ts 192-193): the orig of a member, -1 for @null@. 'Engine.Dispatch.resolveFaints' sets the
  -- first for each faint (battle.ts 2625); @endTurn@ moves it to the second and clears it (1786-1787), in the loop over the sides. (The design lists
  -- @faintedLastTurn@ among the @battle@ fields; Showdown has it on the side.) Nothing reads them yet.
  , sSlotConds :: !(SV.Vector CondEntry)
  -- ^ @side.slotConditions[0]@ (side.ts 466-512) in insertion order: Wish, Healing Wish, Lunar Dance and the @futuremove@ of Future Sight. The
  -- condition id is an index into 'Engine.Dex.dxFieldConds' (one id space with the side and field conditions; the 'Engine.Event.EffectKind' says which
  -- holder). A slot condition stays in its slot whoever stands in it: a switch-out does not clear it. Singles has one slot, so a vector of the
  -- slot's conditions is the whole of @slotConditions@.
  , sCondsHeard :: {-# UNPACK #-} !EvMask
  -- ^ Derived (speed pass, work package 2): the union of 'Engine.Dex.cnEvents' over 'sConds'. Refreshed by every write of 'sConds' ('Engine.Heard.refreshSideConds').
  , sSlotHeard :: {-# UNPACK #-} !EvMask
  -- ^ Derived: the union over 'sSlotConds'. Only the Pokemon in the slot reads them ('Engine.Heard.eventHeard' adds it for the Pokemon whose orig is 'activeOrig'). Refreshed by every
  -- write of 'sSlotConds' ('Engine.Heard.refreshSlotConds').
  , sReach :: {-# UNPACK #-} !EvMask
  -- ^ A cache of 'sideUnion', what 'Engine.Heard.eventHeard' reads of a side: the side's conditions and, once it has an active Pokemon, that Pokemon's own mask and the slot
  -- conditions. A function of 'sCondsHeard', 'sSlotHeard', 'sHasActive', the head of 'sSlots' and 'monHeard' of the Pokemon there. 'modifySide' recomputes it on the side
  -- it returns, 'modifyMon' when the Pokemon it changes is the one in the slot (no other Pokemon enters it), 'Engine.Team.buildSide' and 'Engine.Heard.refreshHeard' set it, so no
  -- other site has to.
  }
  deriving (Eq, Show)

-- | What 'sReach' must equal: the union of the side's condition mask and, when it has an active Pokemon, that Pokemon's mask and the slot conditions' mask.
sideUnion :: Side -> EvMask
sideUnion s =
  let !(EvMask cl ch) = sCondsHeard s
   in if sHasActive s
        then
          let !(EvMask ml mh) = monHeard (sMons s SV.! activeOrig s)
              !(EvMask sl sh) = sSlotHeard s
           in EvMask (cl .|. ml .|. sl) (ch .|. mh .|. sh)
        else EvMask cl ch
{-# INLINE sideUnion #-}

-- | The side with 'sReach' recomputed.
withReach :: Side -> Side
withReach s = s {sReach = sideUnion s}
{-# INLINE withReach #-}


-- | Showdown's @battle.requestState@.
data RequestState = ReqNone | ReqTeamPreview | ReqMove | ReqSwitch
  deriving (Eq, Show)

-- | Outcome of the battle.
data Result = Ongoing | Won !Player | Tied
  deriving (Eq, Show)

-- | @pokemon.switchFlag@: whether the Pokemon is to be replaced at the next switch request. Showdown's value is @true@ after a
-- faint (@checkFainted@, battle.ts 2546) or an item, and the move's id after a self-switch (battle-actions.ts 1372); Eject Button,
-- Eject Pack and Emergency Exit test @=== true@ (slice 6c). Nothing else reads the id: @queue.resolveAction@ turns it into the
-- switch's @sourceEffect@ (battle-queue.ts 251), which only a string @selfSwitch@ (Baton Pass, Shed Tail) uses.
data SwitchFlag
  = NoSwitch
  | -- | @true@: a faint (and, in 6c, an item or ability).
    SwitchForced
  | -- | the move's id (the 'Engine.Dex' index): a @selfSwitch@ move (U-turn, Flip Turn, Volt Switch, Teleport, Parting Shot, Chilly Reception; slice 10z: Baton Pass and
    -- Shed Tail, whose string @selfSwitch@ the switch's @sourceEffect@ reads at @switchIn@).
    SwitchMove !Int
  -- slice 10x
  | -- | @'revivalblessing'@ (battle-actions.ts 1371-1372: `move.id === 'revivalblessing'` is let through even without a switch target): the request that follows is the
    -- revive request of side.ts 943-987, not a switch. Showdown's flag is the id, and the request reads the @revivalblessing@ slot condition; 'Engine.Choice.legalChoices'
    -- has no 'Engine.Dex.Dex' to find that condition's id by name, so the flag says it (the move sets both at the same place and nothing else sets either).
    SwitchRevive
  deriving (Eq, Show)

-- | A Pokemon identified by owner and orig.
data Actor = Actor !Player !Int
  deriving (Eq, Show)

-- | Showdown action choices that appear in the queue (battle-queue.ts).
data ActionKind
  = KTeam
  | KStart
  | KInstaSwitch
  | KBeforeTurn
  | KRunSwitch
  | KSwitch
  | KTerastallize
  | KPriorityChargeMove
  -- ^ @priorityChargeMove@ (order 107): a move's @priorityChargeCallback@, queued ahead of the move (battle-queue.ts 242-247).
  | KBeforeTurnMove
  -- ^ slice 9f. @beforeTurnMove@ (order 5): a move's @beforeTurnCallback@, queued ahead of the move (battle-queue.ts 207-211; Counter, Mirror Coat).
  | KMove
  | KResidual
  -- slice 10x
  | KRevivalBlessing
  -- ^ @revivalblessing@ (order 6, battle-queue.ts 179): the revive choice of a Revival Blessing request, the target (an orig) in 'acArg' (battle.ts 2822-2838).
  deriving (Eq, Show)

-- | A queued action with Showdown's sort key (order, priority, speed; subOrder and effectOrder are 0). Priority is
-- scaled by 10 and speed by 2, so that fractional values stay exact integers.
data Action = Action
  { acKind :: !ActionKind
  , acOrder :: !Int
  , acPriority :: !Int
  -- ^ Scaled by 10 (fractional priority is +-0.1).
  , acSpeed :: !Int
  -- ^ Scaled by 2 (see 'Engine.Event.speedScale').
  , acActor :: !(Maybe Actor)
  -- ^ @action.pokemon@.
  , acArg :: !Int
  -- ^ Move slot (-1 = Struggle) for 'KMove'; target orig for switches; team index for 'KTeam'.
  , acPranksterBoosted :: !Bool
  -- ^ @action.move.pranksterBoosted@ (slice 8e): Prankster's @onModifyPriority@ sets it on the action's move when the priority event runs
  -- ('Engine.Queue.actionSpeedOf'); nothing clears it, and the move in use is that same object ('Engine.Turn.runMovePrio').
  , acFractional :: !Int
  -- ^ slice 9h. @action.fractionalPriority@ (battle-queue.ts 32, 249), scaled by 10 like 'acPriority': the result of @runEvent('FractionalPriority')@ when a
  -- @move@ action was resolved (Quick Claw, Custap Berry: 1, that is 0.1), else 0. @getActionSpeed@ adds it to the move's integer priority every time
  -- it refreshes the action (battle.ts 2701).
  , acSource :: !Int
  -- ^ slice 10z. @action.sourceEffect@ (battle-queue.ts 32, 251, 282-290): the 'Engine.Dex' index of the move that is the action's source effect, -1 for none.
  -- A switch action takes the move whose id was the Pokemon's @switchFlag@ (`action.sourceEffect = getMove(switchFlag)`, 251: Baton Pass and Shed Tail copy the
  -- state at @switchIn@ by it); a move action that @prioritizeAction@ moved (Round's @onTry@) takes the active move. @runMove@ passes it to @useMove@.
  -- The one state-layout addition of slice 10z that the owner approved.
  }
  deriving (Eq, Show)

-- | The whole battle.
-- | The move in use, as @battle.activeMove@ and @battle.activePokemon@ (battle.ts 165, 375-387): the user, and the move's
-- @ignoreAbility@, which 'Engine.Damage.suppressingAbility' reads (Mold Breaker and its kin). The rest of the active move travels
-- as the move-in-use copy of 'Engine.Dex.MoveData'. Transient: it is set where Showdown calls @setActiveMove@ and cleared where
-- it calls @clearActiveMove@, so it is 'Nothing' at every decision point.
data MoveInUse = MoveInUse
  { muUser :: !Actor
  , muIgnoreAbility :: !Bool
  , muMove :: !Int
  -- ^ slice 9j: the dex index of the move set as active, or -1 for a move the dex has under no id of its own (the @recharge@ placeholder). @runMove@'s tail reads
  -- it: `if (this.battle.activeMove) move = this.battle.activeMove` (battle-actions.ts 367), so after Sleep Talk the move there is the one it called.
  , muHasSheerForce :: !Bool
  -- ^ slice 10 base: @activeMove.hasSheerForce@, which Sheer Force's @onModifyMove@ sets (mirrors 'Engine.Dex.mvHasSheerForce', as 'muIgnoreAbility' mirrors
  -- @ignoreAbility@): 'Engine.Damage.suppressingSecondaries' reads it.
  , muExternal :: !Bool
  -- ^ slice 10z: @activeMove.isExternal@ (battle-actions.ts 300), set by @runMove@ for a move Dancer runs (`externalMove: true`); Disable's @onStart@ reads it (Cursed Body).
  -- Mirrors 'Engine.Dex.mvExternal'.
  , muType :: !Int
  -- ^ slice 10z: @activeMove.type@ as the ModifyType events left it (Galvanize and the other -ate abilities, Normalize, Weather Ball, Judgment...): @runMove@'s tail passes the
  -- active move to the AfterMove events (`if (this.battle.activeMove) move = this.battle.activeMove`, battle-actions.ts 367), and Charge's `onAfterMove` reads its type (moves.ts
  -- 2304). Mirrors 'Engine.Dex.mvType'.
  }
  deriving (Eq, Show)

-- | One entry of @battle.faintQueue@ (battle.ts 137-142): the Pokemon that fainted, and the source and effect that @faint(source, effect)@ was
-- given (pokemon.ts 1603). @AfterFaint@ reads the last entry's.
data FaintEntry = FaintEntry
  { feTarget :: !Actor
  , feSource :: !(Maybe Actor)
  , feEffect :: !(Maybe EffectKey)
  }
  deriving (Eq, Show)

data Battle = Battle
  { bFormat :: !Format
  , bTurn :: !Int
  , bRequest :: !RequestState
  , bResult :: !Result
  , bMidTurn :: !Bool
  , bQueue :: !(SV.Vector Action)
  , bFaintQueue :: !(SV.Vector FaintEntry)
  -- ^ @battle.faintQueue@: each entry is Showdown's @{target, source, effect}@, pushed by @pokemon.faint(source, effect)@ (slice 8d).
  , bActiveMove :: !(Maybe MoveInUse)
  -- ^ @battle.activeMove@ with @battle.activePokemon@: transient, 'Nothing' at every decision point (a property checks it).
  , bSpeedOrder :: !(U.Vector Int)
  -- ^ @battle.speedOrder@: the field position values of the Pokemon in play, in speed order, as of the last
  -- @runSwitch@ (battle-actions.ts 236). Empty before the first one (Showdown's is @[]@ too).
  , bField :: !Field
  , bEffectOrder :: !Int
  -- ^ @battle.effectOrder@: the counter of @initEffectState@ (battle.ts 3381-3392). It increments where a state is
  -- created with an id and a target that is a side or an active Pokemon: side conditions, statuses, volatiles, and
  -- the ability and item states of a switch-in.
  , bLastMove :: !Int
  -- ^ slice 10 base. @battle.lastMove@ (battle.ts 258, 384): the move in use when 'Engine.Turn.clearActiveMove' last ran without @failed@ (a 'MoveInUse' index; -1 for
  -- @null@, and for the @recharge@ placeholder, which the dex has under no id). Nothing reads it yet.
  , bLastSuccessfulMoveThisTurn :: !Int
  -- ^ @battle.lastSuccessfulMoveThisTurn@ (battle.ts 170, battle-actions.ts 366, battle.ts 1642): the move in use after the chosen move's @useMove@ when it did
  -- something, else -1 (@null@); reset at the start of @endTurn@. Read by Fusion Flare and Fusion Bolt ('Engine.Dispatch', their base power). A battle built from a view always has -1 ('Engine.World').
  , bP1 :: !Side
  , bP2 :: !Side
  }
  deriving (Eq, Show)

-- | @battle.initEffectState@'s counter: the value for the new state, and the battle with the counter advanced.
takeEffectOrder :: Battle -> (Int, Battle)
takeEffectOrder b = (bEffectOrder b, b {bEffectOrder = bEffectOrder b + 1})

-- | A side of the battle.
sideOf :: Player -> Battle -> Side
sideOf P1 = bP1
sideOf P2 = bP2
{-# INLINE sideOf #-}

-- | Update a side, and recompute its 'sReach' (a cache of what the update may have changed).
modifySide :: Player -> (Side -> Side) -> Battle -> Battle
modifySide P1 f b = b {bP1 = withReach (f (bP1 b))}
modifySide P2 f b = b {bP2 = withReach (f (bP2 b))}
{-# INLINE modifySide #-}

-- | Update a side with an update that keeps 'sReach' right itself ('modifyMon').
modifySideKeep :: Player -> (Side -> Side) -> Battle -> Battle
modifySideKeep P1 f b = b {bP1 = f (bP1 b)}
modifySideKeep P2 f b = b {bP2 = f (bP2 b)}
{-# INLINE modifySideKeep #-}

-- | A Pokemon by owner and orig. Origs are valid by construction.
monOf :: Battle -> Actor -> Mon
monOf b (Actor p o) = sMons (sideOf p b) SV.! o
{-# INLINE monOf #-}

-- | Update a Pokemon. Only the Pokemon in the slot enters its side's 'sReach', so the cache is recomputed for that one and left alone for the others.
modifyMon :: Actor -> (Mon -> Mon) -> Battle -> Battle
modifyMon (Actor p o) f = modifySideKeep p $ \s ->
  let m = f (sMons s SV.! o)
      mons = sMons s SV.// [(o, m)]
   in if sHasActive s && activeOrig s == o
        then
          let !(EvMask cl ch) = sCondsHeard s
              !(EvMask ml mh) = monHeard m
              !(EvMask sl sh) = sSlotHeard s
           in m `seq` s {sMons = mons, sReach = EvMask (cl .|. ml .|. sl) (ch .|. mh .|. sh)}
        else m `seq` s {sMons = mons}
{-# INLINE modifyMon #-}

-- | Orig of the Pokemon in slot 0 of a side.
activeOrig :: Side -> Int
activeOrig s = case U.uncons (sSlots s) of
  Just (o, _) -> o
  Nothing -> 0
{-# INLINE activeOrig #-}

-- | The Pokemon in slot 0 (Showdown @side.active[0]@ once started).
activeActor :: Player -> Battle -> Actor
activeActor p b = Actor p (activeOrig (sideOf p b))
{-# INLINE activeActor #-}

-- | The Pokemon in slot 0.
activeMon :: Player -> Battle -> Mon
activeMon p b = monOf b (activeActor p b)

-- | The Pokemon in a given slot, if any.
slotMon :: Side -> Int -> Maybe Mon
slotMon s i = (sMons s SV.!?) =<< (sSlots s U.!? i)

-- | @queue.willAct()@ (battle-queue.ts 315-322): the first queued @move@, @switch@ or @instaswitch@ action (@shift@ is
-- doubles-only). The running action has already left 'bQueue' (@queue.shift()@ in @battle.go@), as in Showdown, so
-- @Nothing@ means the running action is the last of the turn's actions.
willAct :: Battle -> Maybe Action
willAct b = SV.find (\ac -> acKind ac == KMove || acKind ac == KSwitch || acKind ac == KInstaSwitch) (bQueue b)

-- | @queue.willMove(pokemon)@ (battle-queue.ts 324-332): @Nothing@ for a fainted Pokemon, else its first queued @move@
-- action. A 'KPriorityChargeMove' is Showdown's @priorityChargeMove@ choice, not @move@, so it does not count.
willMove :: Battle -> Actor -> Maybe Action
willMove b a
  | monFainted (monOf b a) = Nothing
  | otherwise = SV.find (\ac -> acKind ac == KMove && acActor ac == Just a) (bQueue b)

-- | @pokemon.formeRegression@ (pokemon.ts 1478-1498, 1480; bit 0 of 'monFormeFlags'): a permanent forme change with no source (the Tera formes of Ogerpon and Terapagos) or an Item
-- source sets it, and Morpeko's Terastallization (battle-actions.ts 2018-2023); the faint path (battle.ts 2607-2623) puts @baseSpecies@ and @baseAbility@ back to the set's and clears it.
-- (Not in the design's list of 10i's fields: the base left the flag to be read from the species, which cannot tell Terapagos-Stellar from Terapagos-Terastal.)
monFormeRegression :: Mon -> Bool
monFormeRegression m = testBit (monFormeFlags m) 0

-- | @pokemon.heroMessageDisplayed@ (pokemon.ts 281, 500; view slice; bit 1 of 'monFormeFlags'): Zero to Hero has told the battle that this Palafin is the Hero. False from the start; Zero to
-- Hero's switch-out sets it false again as it changes the forme (abilities.ts 5632), its switch-in sets it once the line is added. No faint or switch resets it.
monHeroShown :: Mon -> Bool
monHeroShown m = testBit (monFormeFlags m) 1

-- | @pokemon.set.shiny@ (bit 2 of 'monFormeFlags'): the set's shiny flag, which the protocol's details string shows ('Engine.View.Msg.Details'). Never changes after the Pokemon is built.
monShiny :: Mon -> Bool
monShiny m = testBit (monFormeFlags m) 2

setFormeRegression :: Bool -> Mon -> Mon
setFormeRegression v m = m {monFormeFlags = (if v then setBit else clearBit) (monFormeFlags m) 0}

setHeroShown :: Bool -> Mon -> Mon
setHeroShown v m = m {monFormeFlags = (if v then setBit else clearBit) (monFormeFlags m) 1}
