{-# LANGUAGE OverloadedStrings #-}
-- | Immutable static data (species, moves, types, natures) loaded once from
-- @data/gen9/*.json@ (exported from Showdown by @tools/oracle/export-dex.js@).
--
-- Battle state refers to entries only by small integer ids that index these
-- tables; names live here, never in the state.
module Engine.Dex
  ( Dex (..)
  , SpeciesData (..)
  , MoveData (..)
  , NatureData (..)
  , Condition (..)
  , FlingData (..)
  , DisplayNames (..)
  , cnHasFlag
  , conditionOf
  , condSpec
  -- slice 9e
  , bareEffect
  , EvMask (..)
  , evMaskHas
  , evBit
  , prefixMask
  , eventBits
  , prefixBits
  , hasEntry
  , hasEntryIx
  , dexCondLookup
  , moveSpec
  , effectOf
  , abilityId
  , itemId
  , supportedAbilities
  , supportedItems
  , FixedGender (..)
  , supportedMoves
  , supportedSpecies
  , loadDex
  , speciesData
  , moveData
  , typeEffect
  , typeCount
  , noType
  , neverMisses
  , knownId
  , knownIds
  , isMove
  , typeIsId
  , toId
  ) where

import Data.Aeson (Value (..), eitherDecodeFileStrict)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Bits (setBit, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.Char (isAlphaNum, toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Scientific (toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import System.FilePath ((</>))

import Engine.Effects
import Engine.Event
import Engine.Rule

-- | A species' fixed gender, if any (Showdown @species.gender@).
data FixedGender = FixedMale | FixedFemale | FixedGenderless | GenderFree
  deriving (Eq, Show)

-- | Per-species static data.
data SpeciesData = SpeciesData
  { spId :: !T.Text
  , spType1 :: !Int
  , spType2 :: !Int
  -- ^ 'noType' when single-typed.
  , spBase :: !(U.Vector Int)
  -- ^ Base stats in the order hp, atk, def, spa, spd, spe.
  , spGender :: !FixedGender
  , spMaxHp :: !Int
  -- ^ Fixed max HP (Shedinja), or 0 when HP follows the stat formula.
  , spSupported :: !Bool
  -- ^ A species the slice is tested on (same criteria as the species pool in tools/oracle/gen-slice0.js).
  , spWeight :: !Int
  -- ^ @weighthg@: the weight in tenths of a kilogram (@pokemon.weighthg@ before @ModifyWeight@).
  , spParadox :: !Bool
  -- ^ @tags@ includes @"Paradox"@ (data/pokedex.ts), which Booster Energy's @onTakeItem@ reads.
  , spBaseSpecies :: !T.Text
  -- ^ @species.baseSpecies@ (the name, not an id): "Ogerpon" for every Ogerpon forme.
  , spAbility0 :: !T.Text
  -- ^ @toID(species.abilities['0'])@: what a permanent forme change gives.
  , spBattleOnly :: !T.Text
  -- ^ @toID(species.battleOnly)@, or "" (a battle-only forme's base: Ogerpon-Teal-Tera's is "ogerpon").
  -- slice 10 base
  , spNfe :: !Bool
  -- ^ @species.nfe@ (data/pokedex.ts, sim/dex-species.ts): the species can still evolve. Eviolite reads it (10b). The export added the field.
  -- view slice (v-f)
  , spAbilitySlots :: ![(T.Text, T.Text)]
  -- ^ @species.abilities@ (sim/dex-species.ts): the slot key (@0@, @1@, @H@, @S@) and the ability's id, in the export's order. The request's @maybeTrapped@ reads it for the
  -- foe's displayed species (battle.ts 1751-1773, 'Engine.Turn.endTurn'; that loop also skips an @H@ slot of an @unreleasedHidden@ species, and no gen9 species has the flag).
  , spTrapAbilities :: ![Int]
  -- ^ The dex ability indices among 'spAbilitySlots' that have an @onFoeMaybeTrapPokemon@ (Arena Trap, Magnet Pull, Shadow Tag): empty for nearly every species, so the loop of @endTurn@ is a test of one list.
  }
  deriving (Show)

-- | Per-move static data.
data MoveData = MoveData
  { mvId :: !T.Text
  , mvType :: !Int
  , mvPhysical :: !Bool
  , mvStatus :: !Bool
  -- ^ @category === 'Status'@.
  , mvPower :: !Int
  , mvAccuracy :: !Int
  -- ^ Percent, or 'neverMisses' when Showdown's accuracy is @true@.
  , mvPriority :: !Int
  , mvCritRatio :: !Int
  , mvPP :: !Int
  , mvNoPPBoosts :: !Bool
  , mvStruggleRecoil :: !Bool
  -- ^ Showdown @struggleRecoil@: recoil of a quarter of max HP, whatever the damage.
  , mvRule :: !MoveRule
  -- ^ What the move does ('plainRule' when the move did not translate).
  , mvReject :: !(Maybe Reason)
  -- ^ Why the move does not translate ('Engine.Rule.moveRule'), if it does not.
  , mvSupported :: !Bool
  -- ^ The move translates and its rule is 'executable'.
  , mvEffect :: !Condition
  -- ^ The move as an effect (docs/handlers.md, "A move's own handlers"): its own handlers (not its @condition.*@ ones),
  -- with the metadata of the export and the bodies of "Engine.Effects" @moveBodies@. Empty when the move has none or
  -- when a handler has no body ('cnReject').
  --
  , mvSelfSwitch :: !Bool
  -- ^ @move.selfSwitch@ of this use (a copy of the dex move's 'mrSelfSwitch'): Parting Shot's @onHit@ deletes it from the move in
  -- use (data/moves.ts 13182), so only the per-use copy changes. 'Engine.Turn' reads it where @runMoveEffects@ does (battle-actions.ts
  -- 1349, 1369).
  , mvStellarBoosted :: !Bool
  -- ^ @move.stellarBoosted@ (sim/dex-moves.ts 339): a Stellar Pokemon's boost was spent on this use of the move, so its later hits
  -- keep it. Always 'False' in the dex; 'Engine.Turn' sets it on the copy in use.
  -- slice 8 base: the flags Showdown writes on the @ActiveMove@ that the ability phases read. All default in the dex (False, or -1)
  -- and are set only on the copy in use, by the handler that sets them in Showdown.
  , mvIgnoreAbility :: !Bool
  -- ^ @move.ignoreAbility@ (Mold Breaker, Teravolt, Turboblaze set it in @onModifyMove@; a move used by another effect inherits it,
  -- battle-actions.ts 488). 'Engine.State.muIgnoreAbility' mirrors it for @suppressingAbility@.
  , mvIgnoreEvasion :: !Bool
  -- ^ @move.ignoreEvasion@ (Keen Eye).
  , mvInfiltrates :: !Bool
  -- ^ @move.infiltrates@ (Infiltrator).
  , mvPranksterBoosted :: !Bool
  -- ^ @move.pranksterBoosted@ (Prankster).
  , mvHasBounced :: !Bool
  -- ^ @move.hasBounced@ (Magic Bounce).
  , mvRuinedSpA :: !Int
  -- ^ @move.ruinedSpA@: the slot of the Pokemon whose Vessel of Ruin lowers the special attack of this use, or -1.
  -- slice 9f
  , mvHit :: !Int
  -- ^ @move.hit@ (battle-actions.ts 969): the number of the hit in progress, set by the hit loop before each hit (1 in the dex). Triple Axel's
  -- @basePowerCallback@ reads it.
  , mvAllies :: ![Int]
  -- ^ @move.allies@ (Beat Up's @onModifyMove@): the species ids of the allies still to hit, in order; the @basePowerCallback@ takes one for each hit.
  -- slice 9h
  , mvFlungItem :: !Int
  -- ^ The item Fling threw in this use ('Engine.Dispatch' @NFlingPrepareHit@), or -1: a berry's @move.onHit@ (data/moves.ts 5758-5766) eats it on the target,
  -- whatever the user holds by then. Set only on the copy in use.
  -- slice 9j
  , mvHitTypeMod :: !Int
  -- ^ @target.getMoveHitData(move).typeMod@ of the hit in progress (battle-actions.ts 1854-1857): 'Engine.Turn.getDamage' stores it, so a later reader of the
  -- same hit (Weakness Policy at @DamagingHit@, after Disguise broke) sees the value the damage used. 0 in the dex. Set only on the copy in use.
  -- slice 10 base: the move-in-use fields of the move edits ('Engine.Event.MoveEdit'), all default in the dex and set only on the copy in use
  , mvIgnoreImmunityTypes :: ![Int]
  -- ^ @move.ignoreImmunity[type] = true@ (Scrappy, Mind's Eye: Fighting and Normal): the type ids whose immunity this move ignores ('MEIgnoreImmunityType').
  , mvTypeChangerBoosted :: !Int
  -- ^ @move.typeChangerBoosted@ (Aerilate, Galvanize, Pixilate, Refrigerate): the ability index of the type changer that changed this move's type, or -1; its
  -- @onBasePower@ reads whether it is its own (@move.typeChangerBoosted === this.effect@).
  , mvRuinedAtk :: !Int
  , mvRuinedDef :: !Int
  , mvRuinedSpD :: !Int
  -- ^ @move.ruinedAtk@, @ruinedDef@, @ruinedSpD@ (Tablets, Sword and Beads of Ruin) as 'mvRuinedSpA' is Vessel's: the slot of the Pokemon whose ability lowers this use, or -1.
  , mvHasSheerForce :: !Bool
  -- ^ @move.hasSheerForce@ (Sheer Force's @onModifyMove@, 'MESheerForce'): 'Engine.Damage.suppressingSecondaries' and the five moves that read it (Ceaseless Edge, Mortal Spin, Rapid Spin,
  -- Sparkling Aria, Stone Axe).
  -- slice 10e
  , mvTotalDamage :: !Int
  -- ^ @move.totalDamage@ (battle-actions.ts 1015-1017) once the hit loop has run: the sum of the hits' damage. 'Engine.Turn.useMoveHit' sets it on the copy it hands to
  -- @AfterMoveSecondarySelf@ (Shell Bell). 0 in the dex.
  -- slice 10i
  , mvHitCrit :: !Bool
  -- ^ @target.getMoveHitData(move).crit@ of the hit in progress (battle-actions.ts 1696-1706): 'Engine.Turn.getDamage' stores it, as 'mvHitTypeMod', for the readers after the damage
  -- (Anger Point's @onHit@). False in the dex. Set only on the copy in use.
  -- slice 10z
  , mvSourceEffect :: !Int
  -- ^ @move.sourceEffect@ (battle-actions.ts 486-487) when the use was made by a queued action that has a source effect ('Engine.State.acSource'): the dex index of Round
  -- that @prioritizeAction@ gave a Round action, which Round's @basePowerCallback@ reads (`move.sourceEffect === 'round'`); and, from the final 10z round, the caller of a
  -- move that Sleep Talk, Copycat or Metronome called (the dex index of the caller), which twoturnmove's @onStart@ reads (conditions.ts 299). -1 in the dex and for every other
  -- use: the other source effects (a lock, Magic Bounce, Dancer) are read by nothing that sets this field.
  , mvExternal :: !Bool
  -- ^ @move.isExternal@ (battle-actions.ts 300): the move was run by Dancer (`externalMove`). 'Engine.State.muExternal' mirrors it. False in the dex.
  -- speed pass 1c
  , mvIx :: !Int
  -- ^ The move's index in 'dxMoves' (what @M.lookup (mvId mv) (dxMoveIx dx)@ gives), set by 'loadDex'; -1 for a move that is not in the dex. A copy that changes 'mvId' to the id of
  -- a move the dex lacks (the @recharge@ placeholder, the typeless @confused@ move) sets it to -1.
  --
  -- A 'MoveData' is also the move in use (Showdown's @ActiveMove@, a copy made when the move is used): the handlers
  -- that Showdown lets change the move return a changed copy, and every later step of the use reads the copy. It is never
  -- stored in the battle state.
  }
  deriving (Show)

-- | A nature's boosted and lowered stat (index into atk, def, spa, spd, spe), or -1.
data NatureData = NatureData
  { natPlus :: !Int
  , natMinus :: !Int
  }
  deriving (Show)

-- | Static data of an effect: a condition the engine runs (conditions.json, data/conditions.ts), an ability or an
-- item (abilities.json, items.json).
data Condition = Condition
  { cnDuration :: !Int
  -- ^ @condition.duration@; 0 when it has none.
  , cnHandlers :: ![(Prefix, EventId, HandlerSpec)]
  -- ^ The handlers the engine runs, with their metadata from the export.
  , cnSupported :: !Bool
  -- ^ The engine implements the effect and every handler the export lists for it has a body.
  , cnReject :: !(Maybe T.Text)
  -- ^ Why not, when 'cnSupported' is false.
  , cnBreakable :: !Bool
  -- ^ @flags.breakable@ (Mold Breaker suppresses the effect's handlers).
  , cnId :: !T.Text
  , cnItemBoosts :: ![(BoostStat, Int)]
  -- ^ An item's @boosts@ (the seeds): the stages @useItem@ raises (pokemon.ts 1857).
  , cnEvents :: {-# UNPACK #-} !EvMask
  -- ^ The events 'cnHandlers' has an entry for, under any prefix, as a bit set over 'fromEnum' of the 'EventId'
  -- ('eventBits'). Derived from 'cnHandlers'; it lets 'condSpec' and the dispatcher answer "no handler" with one bit test.
  , cnEventsBy :: {-# UNPACK #-} !(U.Vector Word64)
  -- ^ 'cnEvents' per prefix: the mask of prefix @p@ ('prefixMask') has bit @fromEnum e@ for every entry @(p, e, _)@ of 'cnHandlers'
  -- ('prefixBits'). It is stored flat, two words per prefix, so that a test reads two unboxed words: a boxed vector of 'EvMask' cost 3%
  -- of a replay's throughput. 'condSpec' and the collectors test it before scanning the list.
  -- slice 8f
  , cnCantSuppress :: !Bool
  -- ^ An ability's @flags.cantsuppress@ (Comatose, Disguise, Zen Mode, ...): @pokemon.ignoringAbility@ returns false for it, so Neutralizing
  -- Gas and Gastro Acid never suppress it (pokemon.ts 883).
  -- slice 9c
  , cnFailSkillSwap :: !Bool
  -- ^ An ability's @flags.failskillswap@ (Neutralizing Gas, Disguise, the Paradox abilities, ...): @battle.skillSwap@ fails when either Pokemon has one (battle.ts 1330).
  -- slice 9j
  , cnFling :: !(Maybe FlingData)
  -- ^ An item's @fling@ object (data/items.ts), as @tools/oracle/export-dex.js@ writes it; 'Nothing' for an item that cannot be flung (`if (!item.fling) return false`).
  , cnIsBerry :: !Bool
  -- ^ @item.isBerry@.
  -- slice 10 base
  , cnIgnoreKlutz :: !Bool
  -- ^ An item's @ignoreKlutz@ (Ability Shield, the Mega Stones' kin, the Power items, Iron Ball, Macho Brace, ...): Klutz does not suppress it (pokemon.ts 906).
  , cnSuppressWeather :: !Bool
  -- ^ An ability's @suppressWeather@ (Air Lock, Cloud Nine): its active, unfainted holder makes 'Engine.Dispatch.suppressingWeather' true (field.ts 106-115).
  , cnFlags :: ![T.Text]
  -- ^ The truthy keys of the effect's @flags@ (an ability's @notrace@, @failroleplay@, @noreceiver@, @noentrain@, @failskillswap@, @cantsuppress@, @breakable@, ...): the readers
  -- (Trace, Role Play, Receiver, Entrainment) test one by name ('cnHasFlag'). Not a hot path.
  -- slice 10z
  , cnNoCopy :: !Bool
  -- ^ A condition's @noCopy@ (sim/dex-conditions.ts 132): @copyVolatileFrom@ (pokemon.ts 1272) does not carry such a volatile to the replacement of a Baton Pass.
  }
  deriving (Show)

-- | An item's @fling@ data (sim/dex-items.ts 146-150): the base power, the status or volatile its secondary adds, and whether it has an @effect@ function (Mental Herb).
data FlingData = FlingData
  { flPower :: !Int
  , flStatus :: !(Maybe T.Text)
  , flVolatile :: !(Maybe T.Text)
  , flEffect :: !Bool
  }
  deriving (Eq, Show)

-- | A set of events, as two words: bit @i@ of the set is bit @i@ of the first word below 64, else bit @i - 64@ of the
-- second. It holds 'fromEnum' of an 'EventId' up to 127 (a property checks the bound).
data EvMask = EvMask !Word64 !Word64
  deriving (Eq, Show)

-- | The mask with only bit @i@ set: the query of 'evMaskHas'. A caller testing many masks for one event builds it once.
evBit :: Int -> EvMask
evBit i = EvMask (w .&. (s - 1)) (w .&. negate s)
  where
    w = 1 `unsafeShiftL` (i .&. 63) :: Word64
    s = fromIntegral (i `unsafeShiftR` 6) :: Word64 -- 0 for the first word, 1 for the second
{-# INLINE evBit #-}

-- | Whether the mask has the bit of the query ('evBit'). Both words are tested with no branch on the index: a branch here cost 5% of
-- a replay's throughput, because the dispatcher tests a mask for every effect in reach of every event.
evMaskHas :: EvMask -> EvMask -> Bool
evMaskHas (EvMask lo hi) (EvMask qlo qhi) = (lo .&. qlo) .|. (hi .&. qhi) /= 0
{-# INLINE evMaskHas #-}

evMaskSet :: EvMask -> Int -> EvMask
evMaskSet (EvMask lo hi) i
  | i < 64 = EvMask (setBit lo i) hi
  | otherwise = EvMask lo (setBit hi (i - 64))

-- | Showdown's display names (the @name@ of the export), for the protocol view ('Engine.View'): what a battle log line writes
-- for an entry. Vectors are indexed as the tables of 'Dex' are (species, moves, abilities, items, natures, field conditions) and by
-- 'fromEnum' of the 'CondId' (conditions); the maps go back from a display name to the index (an exact, case-sensitive match).
data DisplayNames = DisplayNames
  { dnSpecies :: !(V.Vector T.Text)
  , dnMoves :: !(V.Vector T.Text)
  , dnMoveTargets :: !(V.Vector T.Text)
  -- ^ The @target@ of each move (@normal@, @self@, @allAdjacentFoes@, ...), indexed like 'dnMoves': what the request's move entries write (@moveSlot.target@).
  , dnAbilities :: !(V.Vector T.Text)
  , dnItems :: !(V.Vector T.Text)
  , dnNatures :: !(V.Vector T.Text)
  , dnFields :: !(V.Vector T.Text)
  -- ^ The name of each 'dxFieldConds' entry: the @name@ of its @conditions.json@ entry (a weather), else of the move that defines it.
  , dnConds :: !(V.Vector T.Text)
  -- ^ The name of each 'CondId': the @name@ of the @conditions.json@ entry of 'condName', else of the move, ability or item of that id.
  , dnSpeciesBy :: !(M.Map T.Text Int)
  , dnMovesBy :: !(M.Map T.Text Int)
  , dnAbilitiesBy :: !(M.Map T.Text Int)
  , dnItemsBy :: !(M.Map T.Text Int)
  , dnFieldsBy :: !(M.Map T.Text Int)
  , dnCondsBy :: !(M.Map T.Text Int)
  , dnTypesBy :: !(M.Map T.Text Int)
  }

-- | The static tables.
data Dex = Dex
  { dxSpecies :: !(V.Vector SpeciesData)
  , dxMoves :: !(V.Vector MoveData)
  , dxStruggle :: !MoveData
  -- ^ Struggle: Showdown's @onModifyMove@ makes it typeless ('noType').
  , dxNatures :: !(V.Vector NatureData)
  , dxTypeNames :: !(V.Vector T.Text)
  , dxNames :: !DisplayNames
  -- ^ Showdown's display names (view slice): what a protocol line writes for a species, move, ability, item, condition or field condition.
  , dxTypeChart :: !(U.Vector Int)
  , dxTypeImmune :: !(V.Vector [T.Text])
  -- ^ By type id: the non-type keys of typechart @damageTaken@ that are 3 (immune): @brn@, @par@, @psn@, @tox@,
  -- @frz@, @powder@, @prankster@, @sandstorm@, @hail@. @runStatusImmunity@ reads them.
  , dxConditions :: !(V.Vector Condition)
  -- ^ Indexed by 'CondId'.
  , dxAbilities :: !(V.Vector Condition)
  , dxItems :: !(V.Vector Condition)
  , dxFieldConds :: !(V.Vector Condition)
  -- ^ Field conditions: the weathers of @conditions.json@, then the @condition@ blocks of the moves that carry
  -- @sideCondition@, @terrain@ or @pseudoWeather@. The state holds indices into this table (side conditions, weather,
  -- terrain and pseudo-weather share one id space; the 'EffectKind' says which holder an id is in).
  , dxFieldIx :: !(M.Map T.Text Int)
  , dxAbilityIx :: !(M.Map T.Text Int)
  , dxItemIx :: !(M.Map T.Text Int)
  -- ^ @defendingType * typeCount + attackingType@, Showdown codes: 0 neutral, 1 super effective, 2 resisted, 3 immune.
  , dxSpeciesIx :: !(M.Map T.Text Int)
  , dxMoveIx :: !(M.Map T.Text Int)
  , dxNatureIx :: !(M.Map T.Text Int)
  -- slice 10 base: the ids the helpers compare against, so that a test is an integer comparison (-1 when the entry does not exist)
  , dxKlutz :: !Int
  -- ^ The ability index of Klutz ('Engine.Damage.ignoringItem').
  , dxMagicRoom :: !Int
  -- ^ The field-condition id of the @magicroom@ pseudo-weather ('Engine.Damage.ignoringItem').
  , dxGravity :: !Int
  -- ^ The field-condition id of the @gravity@ pseudo-weather ('Engine.Damage.isGrounded').
  , dxUmbrella :: !Int
  -- ^ The item index of Utility Umbrella ('Engine.Dispatch.effectiveWeatherOf').
  , dxUmbrellaWeathers :: ![Int]
  -- ^ The field-condition ids of the weathers Utility Umbrella blocks: @sunnyday@, @raindance@, @desolateland@, @primordialsea@ (pokemon.ts 2221-2225).
  -- slice 10b
  , dxMultitype :: !Int
  -- ^ The ability index of Multitype ('Engine.Damage.monTypesPreTera', the @arceus@ species condition).
  , dxIronBall :: !Int
  -- ^ The item index of Iron Ball ('Engine.Damage.hitTypeMod').
  , dxPlateType :: !(V.Vector Int)
  -- ^ By item index: the type id of the item's @onPlate@ ('noType' for an item with none), which the @arceus@ condition reads.
  -- slice 10z
  , dxMetronome :: !(U.Vector Int)
  -- ^ The move indices Metronome can call, in the order it samples them (data/moves.ts 11804-11811): every move with the @metronome@ flag whose @isNonstandard@ is empty or
  -- @'Unobtainable'@, by number (`moves.sort((a, b) => a.num - b.num)`; no two share a number). Metronome is accepted only when every one of them is.
  -- speed pass 1c: well-known ids, resolved once here so that engine code compares integers, not names (each must be in the dex, or 'loadDex' fails; -1 stays the marker of no entry for 'knownId', 'isMove', 'typeIsId').
  -- Named @dx@ + kind (Ab ability, It item, Mv move, Fc field condition, Sp species, Ty type) + the id with its first letter capitalised.
  , dxAbAngershell :: !Int
  , dxAbComatose :: !Int
  , dxAbCorrosion :: !Int
  , dxAbCudchew :: !Int
  , dxAbDancer :: !Int
  , dxAbDisguise :: !Int
  , dxAbEarlybird :: !Int
  , dxAbEelevate :: !Int
  , dxAbFlashfire :: !Int
  , dxAbGalvanize :: !Int
  , dxAbGluttony :: !Int
  , dxAbGoodasgold :: !Int
  , dxAbGulpmissile :: !Int
  , dxAbGuts :: !Int
  , dxAbIceface :: !Int
  , dxAbIllusion :: !Int
  , dxAbInfiltrator :: !Int
  , dxAbInsomnia :: !Int
  , dxAbLevitate :: !Int
  , dxAbLingeringaroma :: !Int
  , dxAbMagicguard :: !Int
  , dxAbMegalauncher :: !Int
  , dxAbMinus :: !Int
  , dxAbMirrorarmor :: !Int
  , dxAbMyceliummight :: !Int
  , dxAbNeutralizinggas :: !Int
  , dxAbNoability :: !Int
  , dxAbNormalize :: !Int
  , dxAbPlus :: !Int
  , dxAbPrankster :: !Int
  , dxAbQuickfeet :: !Int
  , dxAbRipen :: !Int
  , dxAbShadowtag :: !Int
  , dxAbArenatrap :: !Int
  , dxAbMagnetpull :: !Int
  , dxAbSheerforce :: !Int
  , dxAbShielddust :: !Int
  , dxAbSimple :: !Int
  , dxAbSoundproof :: !Int
  , dxAbStickyhold :: !Int
  , dxAbTerashell :: !Int
  , dxAbHadronengine :: !Int
  , dxAbOrichalcumpulse :: !Int
  , dxAbVesselofruin :: !Int
  , dxAbVitalspirit :: !Int
  , dxItAbilityshield :: !Int
  , dxItAirballoon :: !Int
  , dxItBindingband :: !Int
  , dxItBlunderpolicy :: !Int
  , dxItBoosterenergy :: !Int
  , dxItCovertcloak :: !Int
  , dxItGripclaw :: !Int
  , dxItHeavydutyboots :: !Int
  , dxItIronball :: !Int
  , dxItLeppaberry :: !Int
  , dxItLifeorb :: !Int
  , dxItLightclay :: !Int
  , dxItLoadeddice :: !Int
  , dxItMetronome :: !Int
  , dxItMirrorherb :: !Int
  , dxItNormalgem :: !Int
  , dxItProtectivepads :: !Int
  , dxItRingtarget :: !Int
  , dxItStickybarb :: !Int
  , dxItLeftovers :: !Int
  , dxItBerryjuice :: !Int
  , dxItTerrainextender :: !Int
  , dxItUtilityumbrella :: !Int
  , dxMvAcupressure :: !Int
  , dxMvAccuracyOnUser :: ![Int]
  -- ^ The moves on the user whose Showdown @target@ is not the literal @self@ (Acupressure's @adjacentAllyOrSelf@; Howl, Jungle Healing, Life Dew and Lunar Blessing's @allies@): the
  -- @Accuracy@ event runs for them (battle-actions.ts 796-801 skips it only for a Status move on `self`). 'Engine.Turn.useMoveHit' runs it.
  , dxMvAxekick :: !Int
  , dxMvBurnup :: !Int
  , dxMvCharge :: !Int
  , dxMvDive :: !Int
  , dxMvDoomdesire :: !Int
  , dxMvFacade :: !Int
  , dxMvFling :: !Int
  , dxMvFusionbolt :: !Int
  , dxMvHydrosteam :: !Int
  , dxMvIronhead :: !Int
  , dxMvMefirst :: !Int
  , dxTypeUnknownMakers :: !(U.Vector Bool)
  -- ^ view slice (v-f). By move index: whether the move can end with the user's @knownType@ false, directly or by calling another move: Transform and Reflect Type, and Metronome, Copycat,
  -- Assist, Mimic, Sketch and Sleep Talk, which may call them. 'Engine.Turn.statusMoveHit' keeps the entry of a status hit only for a Pokemon whose type is unknown or that knows one of these.
  , dxMvMirrorcoat :: !Int
  , dxMvPresent :: !Int
  , dxMvRevivalblessing :: !Int
  , dxMvRound :: !Int
  , dxMvSilktrap :: !Int
  , dxMvStrengthsap :: !Int
  , dxMvIvycudgel :: !Int
  , dxMvShellsidearm :: !Int
  , dxMvStruggle :: !Int
  , dxMvSurf :: !Int
  , dxMvTerablast :: !Int
  , dxMvToxic :: !Int
  , dxFcDesolateland :: !Int
  , dxFcEchoedvoice :: !Int
  , dxFcElectricterrain :: !Int
  , dxFcFuturemove :: !Int
  , dxFcGrassyterrain :: !Int
  , dxFcGravity :: !Int
  , dxFcHail :: !Int
  , dxFcMistyterrain :: !Int
  , dxFcPrimordialsea :: !Int
  , dxFcPsychicterrain :: !Int
  , dxFcRaindance :: !Int
  , dxFcRevivalblessing :: !Int
  , dxFcSandstorm :: !Int
  , dxFcSnowscape :: !Int
  , dxFcSunnyday :: !Int
  , dxFcTailwind :: !Int
  , dxFcToxicspikes :: !Int
  , dxFcTrickroom :: !Int
  , dxFcWonderroom :: !Int
  , dxSpCramorant :: !Int
  , dxSpCramorantgorging :: !Int
  , dxSpCramorantgulping :: !Int
  , dxSpEiscue :: !Int
  , dxSpEiscuenoice :: !Int
  , dxSpGreninjabond :: !Int
  , dxSpHoopaunbound :: !Int
  , dxSpMeloettapirouette :: !Int
  , dxSpMimikyutotem :: !Int
  , dxSpMiniormeteor :: !Int
  , dxSpMorpeko :: !Int
  , dxSpMorpekohangry :: !Int
  , dxSpOgerpontealtera :: !Int
  , dxSpPalafinhero :: !Int
  , dxSpShayminsky :: !Int
  , dxSpTerapagosstellar :: !Int
  , dxSpTerapagosterastal :: !Int
  , dxTyBug :: !Int
  , dxTyDark :: !Int
  , dxTyFairy :: !Int
  , dxTyDragon :: !Int
  , dxTyElectric :: !Int
  , dxTyFire :: !Int
  , dxTyFlying :: !Int
  , dxTyGhost :: !Int
  , dxTyGrass :: !Int
  , dxTyGround :: !Int
  , dxTyIce :: !Int
  , dxTyNormal :: !Int
  , dxTyPoison :: !Int
  , dxTyPsychic :: !Int
  , dxTyRock :: !Int
  , dxTySteel :: !Int
  , dxTyStellar :: !Int
  , dxTyWater :: !Int
  , dxItHeatrock :: !Int
  , dxItDamprock :: !Int
  , dxItSmoothrock :: !Int
  , dxAbTabletsofruin :: !Int
  , dxAbSwordofruin :: !Int
  , dxAbBeadsofruin :: !Int
  , dxAbProtosynthesis :: !Int
  , dxAbQuarkdrive :: !Int
  , dxItIcyrock :: !Int
  , dxMvFusionflare :: !Int
  , dxMvFuturesight :: !Int
  , dxFcQuickguard :: !Int
  , dxFcWideguard :: !Int
  , dxMvDestinybond :: !Int
  , dxMvPsychicnoise :: !Int
  , dxAbAftermath :: !Int
  , dxAbIntimidate :: !Int
  , dxAbOpportunist :: !Int
  , dxItChoiceband :: !Int
  , dxItChoicescarf :: !Int
  , dxItChoicespecs :: !Int
  , dxMvAttract :: !Int
  , dxMvBugbite :: !Int
  , dxMvBulldoze :: !Int
  , dxMvCaptivate :: !Int
  , dxMvCounter :: !Int
  , dxMvEarthquake :: !Int
  , dxMvExplosion :: !Int
  , dxMvFlowershield :: !Int
  , dxMvJudgment :: !Int
  , dxMvKnockoff :: !Int
  , dxMvLastresort :: !Int
  , dxMvMagnitude :: !Int
  , dxMvMetalburst :: !Int
  , dxMvMindblown :: !Int
  , dxMvMistyexplosion :: !Int
  , dxMvMultiattack :: !Int
  , dxMvNaturalgift :: !Int
  , dxMvPartingshot :: !Int
  , dxMvPerishsong :: !Int
  , dxMvPluck :: !Int
  , dxMvRevelationdance :: !Int
  , dxMvRototiller :: !Int
  , dxMvSelfdestruct :: !Int
  , dxMvTaunt :: !Int
  , dxMvTechnoblast :: !Int
  , dxMvTerrainpulse :: !Int
  , dxMvWeatherball :: !Int
  }

-- | Marker for a missing second type.
noType :: Int
noType = -1

-- | 'mvAccuracy' value for moves that never miss (accuracy @true@).
neverMisses :: Int
neverMisses = -1

-- | An id resolved at load ('dxAbPrankster' and the like) as a 'Maybe': 'Nothing' for -1, the entry the dex lacks.
knownId :: Int -> Maybe Int
knownId i = if i >= 0 then Just i else Nothing
{-# INLINE knownId #-}

-- | The ids among the given ones that the dex has.
knownIds :: [Int] -> [Int]
knownIds = filter (>= 0)

-- | Whether the move in use is the dex move with this index ('dxMvStruggle' and the like). False for an id of -1, and for a copy that is no dex move ('mvIx' is -1).
isMove :: MoveData -> Int -> Bool
isMove mv i = i >= 0 && mvIx mv == i
{-# INLINE isMove #-}

-- | Whether a type id is this type ('dxTyFire' and the like; 'noType' and an id the dex lacks are none).
typeIsId :: Int -> Int -> Bool
typeIsId t ty = t >= 0 && t == ty
{-# INLINE typeIsId #-}

-- | Showdown's @toID@: lowercase alphanumerics only.
toId :: T.Text -> T.Text
toId = T.map toLower . T.filter isAlphaNum

-- | Number of types in the chart.
typeCount :: Dex -> Int
typeCount = V.length . dxTypeNames

-- | Species by id. Ids are valid by construction (see "Engine.Team").
speciesData :: Dex -> Int -> SpeciesData
speciesData dx i = dxSpecies dx V.! i
{-# INLINE speciesData #-}

-- | Move by id. Ids are valid by construction (see "Engine.Team").
moveData :: Dex -> Int -> MoveData
moveData dx i = dxMoves dx V.! i
{-# INLINE moveData #-}

-- | A supported condition by id.
conditionOf :: Dex -> CondId -> Condition
conditionOf dx c = dxConditions dx V.! fromEnum c
{-# INLINE conditionOf #-}

-- | Whether the effect's @flags@ has the key (slice 10 base): an ability's @notrace@ and the like.
cnHasFlag :: Condition -> T.Text -> Bool
cnHasFlag cn k = k `elem` cnFlags cn

-- | The static data of an effect (a status or volatile, an ability or an item), if its id is valid.
effectOf :: Dex -> EffectKey -> Maybe Condition
effectOf dx (EffectKey kind i) = case kind of
  EffStatus -> dxConditions dx V.!? i
  EffVolatile -> dxConditions dx V.!? i
  EffAbility -> dxAbilities dx V.!? i
  EffItem -> dxItems dx V.!? i
  EffSideCond -> dxFieldConds dx V.!? i
  EffWeather -> dxFieldConds dx V.!? i
  EffTerrain -> dxFieldConds dx V.!? i
  EffPseudoWeather -> dxFieldConds dx V.!? i
  EffMove -> Nothing -- a move's effect is 'mvEffect' of the move in use
  EffRecoil -> Nothing
  EffDrain -> Nothing -- slice 9 base
  EffSlotCond -> dxFieldConds dx V.!? i -- slice 9e: slot conditions share the field-condition table
  EffCrash -> Nothing -- slice 9g
{-# INLINE effectOf #-}

-- | A move's own handler for a prefix and event, if the engine has one (docs/handlers.md, "A move's own handlers").
moveSpec :: MoveData -> Prefix -> EventId -> Maybe HandlerSpec
moveSpec mv = condSpec (mvEffect mv)
{-# INLINE moveSpec #-}

-- | The id (@toID@ name) of an ability.
abilityId :: Dex -> Int -> T.Text
abilityId dx i = maybe "" cnId (dxAbilities dx V.!? i)

-- | The id of an item, @""@ for none.
itemId :: Dex -> Int -> T.Text
itemId dx i = maybe "" cnId (dxItems dx V.!? i)

-- | Ids of the abilities 'Engine.Team.parseTeam' accepts.
supportedAbilities :: Dex -> [T.Text]
supportedAbilities dx = [cnId a | a <- V.toList (dxAbilities dx), cnSupported a]

-- | Ids of the items 'Engine.Team.parseTeam' accepts, including @""@ (no item).
supportedItems :: Dex -> [T.Text]
supportedItems dx = "" : [cnId a | a <- V.toList (dxItems dx), cnSupported a]

-- | slice 9e: the effect with no handlers at all. Future Sight's delayed hit is a @new Move(data.moveData)@ built from a plain object (data/conditions.ts 408),
-- which has none of the move's callbacks (no @onTry@): the dex move with its effect stripped is that move.
bareEffect :: Condition -> Condition
bareEffect cn = cn {cnHandlers = [], cnEvents = eventBits [], cnEventsBy = prefixBits []}

-- | The handler of a condition for a prefix and event (@on<Prefix><Event>@), if the engine has one.
condSpec :: Condition -> Prefix -> EventId -> Maybe HandlerSpec
condSpec cn p e
  | not (evMaskHas (maskBy (cnEventsBy cn) (fromEnum p)) (evBit (fromEnum e))) = Nothing
  | otherwise = go (cnHandlers cn)
  where
    go [] = Nothing
    go ((p', e', h) : rest)
      | p' == p && e' == e = Just h
      | otherwise = go rest
{-# INLINE condSpec #-}

-- | The 'cnEvents' of a handler list: bit @fromEnum e@ for every event @e@ with an entry. 'EventId' has fewer than 128
-- constructors (a property checks it).
eventBits :: [(Prefix, EventId, HandlerSpec)] -> EvMask
eventBits = foldl' (\w (_, e, _) -> evMaskSet w (fromEnum e)) (EvMask 0 0)

-- | The 'cnEventsBy' of a handler list: one mask per 'Prefix', indexed by 'fromEnum'.
prefixBits :: [(Prefix, EventId, HandlerSpec)] -> U.Vector Word64
prefixBits hs = U.fromList (concat [let EvMask lo hi = foldl' (\w (p', e, _) -> if p' == p then evMaskSet w (fromEnum e) else w) (EvMask 0 0) hs in [lo, hi] | p <- [minBound .. maxBound]])

-- | The 'cnEventsBy' mask of a prefix.
prefixMask :: Condition -> Prefix -> EvMask
prefixMask cn p = maskBy (cnEventsBy cn) (fromEnum p)
{-# INLINE prefixMask #-}

maskBy :: U.Vector Word64 -> Int -> EvMask
maskBy v p = EvMask (U.unsafeIndex v (2 * p)) (U.unsafeIndex v (2 * p + 1))
{-# INLINE maskBy #-}

-- | Whether the condition has an entry for the prefix and event: 'condSpec' is 'Just' exactly then.
hasEntry :: Condition -> Prefix -> EventId -> Bool
hasEntry cn p e = evMaskHas (maskBy (cnEventsBy cn) (fromEnum p)) (evBit (fromEnum e))
{-# INLINE hasEntry #-}

-- | 'hasEntry' with the prefix as its 'fromEnum' and the event as its 'evBit': a caller testing many conditions for one prefix and event works those out once.
hasEntryIx :: Condition -> Int -> EvMask -> Bool
hasEntryIx cn pix q = evMaskHas (maskBy (cnEventsBy cn) pix) q
{-# INLINE hasEntryIx #-}

-- | Showdown's effectiveness code of an attacking type against a defending type.
typeEffect :: Dex -> Int -> Int -> Int
typeEffect dx def atk = dxTypeChart dx U.! (def * typeCount dx + atk)
{-# INLINE typeEffect #-}

-- | Load the dex from a directory holding @species.json@, @moves.json@, @types.json@, @natures.json@ and
-- @conditions.json@.
loadDex :: FilePath -> IO Dex
loadDex dir = do
  speciesV <- load "species.json"
  movesV <- load "moves.json"
  typesV <- load "types.json"
  naturesV <- load "natures.json"
  conditionsV <- load "conditions.json"
  abilitiesV <- load "abilities.json"
  itemsV <- load "items.json"
  either (ioError . userError) pure $ do
    tnames <- typeNamesOf typesV
    let tix = M.fromList (zip (V.toList tnames) [0 ..])
    chart <- chartOf tnames typesV
    immune <- immunityOf tnames typesV
    conds <- traverse (conditionFor conditionsV abilitiesV movesV itemsV) [minBound .. maxBound]
    let tyOf n = M.lookup n tix
    abilityEntries <- objectEntries abilitiesV
    -- the field-condition table first: its ids (the weathers, then the terrains and the rest in the order of moves.json)
    -- are named by the rules of abilities and items (swiftswim's weather, the seeds' terrain)
    moveEntries <- objectEntries movesV
    fieldL <- fieldConditions conditionsV moveEntries
    let fieldV = V.fromList (map snd fieldL)
        fieldIx = M.fromList (zip (map fst fieldL) [0 ..])
        condLookup = fieldLookup fieldIx fieldV
        fieldIdOf n = M.lookup n fieldIx
    abilityL <- traverse (\(k, v) -> effectFor k (abilitySubOrder k) POwn True v (abilityBodies tyOf fieldIdOf k)) abilityEntries
    itemEntries <- objectEntries itemsV
    itemL <- traverse (\(k, v) -> effectFor k 8 POwn True v (itemBodies tyOf fieldIdOf k)) itemEntries
    -- slice 9a: a forme's @requiredItem@ must be a supported item (the gate in 'speciesOf')
    let itemOk = \n -> any (\c -> cnId c == n && cnSupported c) itemL
    speciesL <- objectEntries speciesV >>= traverse (speciesOf itemOk tix (M.fromList (zip (map fst abilityEntries) [0 ..])) . snd)
    movesL <- traverse (moveOf tix condLookup (V.fromList conds) . snd) moveEntries
    struggleV <- maybe (Left "moves.json has no struggle") Right (lookup "struggle" moveEntries)
    -- Struggle's onModifyMove makes 'moveRule' reject it, so 'moveOf' gives it 'plainRule'. Its flags still apply:
    -- data/moves.ts struggle `flags: {contact: 1, ...}`, read by checkMoveMakesContact (Rocky Helmet). Its other
    -- flags are inert ('inertFlags').
    let struggleContact = case struggleV of
          Object o | Just (Object fl) <- KM.lookup "flags" o -> KM.member "contact" fl
          _ -> False
        -- slice 7a: and `protect: 1`, read by checkMoveBypassesProtect (Struggle is blocked by Protect)
        struggleProtect = case struggleV of
          Object o | Just (Object fl) <- KM.lookup "flags" o -> KM.member "protect" fl
          _ -> False
    struggle <- (\m -> m {mvType = noType, mvSupported = False, mvRule = (mvRule m) {mrContact = struggleContact, mrProtect = struggleProtect}})
      <$> moveOf tix condLookup (V.fromList conds) struggleV
    let struggleIx = M.findWithDefault (-1) "struggle" (M.fromList (zip (map mvId movesL) [0 ..]))
    natureEntries <- objectEntries naturesV
    natureL <- traverse (natureOf . snd) natureEntries
    -- slice 10z. Metronome's `moves.all().filter(move => (!move.isNonstandard || move.isNonstandard === 'Unobtainable') && move.flags['metronome'])`, sorted by number
    -- (data/moves.ts 11804-11811). It calls any of them, so it is accepted only when the engine accepts all of them.
    let metronomeOf v = case v of
          Object o -> (case KM.lookup "isNonstandard" o of Nothing -> True; Just Null -> True; Just (String "Unobtainable") -> True; _ -> False)
            && (case KM.lookup "flags" o of Just (Object fl) -> maybe False truthy (KM.lookup "metronome" fl); _ -> False)
          _ -> False
        numOf v = case v of
          Object o | Just (Number n) <- KM.lookup "num" o, Just k <- toBoundedInteger n -> k :: Int
          _ -> 0
        metronomeList = map snd (sortOn fst [(numOf v, ix) | (ix, (_, v)) <- zip [0 :: Int ..] moveEntries, metronomeOf v])
        movesAll = V.fromList movesL
        uncallable = [mvId (movesAll V.! ix) | ix <- metronomeList, not (mvSupported (movesAll V.! ix))]
        movesFinal = [ (if mvId m == "metronome" && not (null uncallable)
                          then m {mvSupported = False, mvReject = Just ("a move it can call is not accepted: " <> T.intercalate "," (take 3 uncallable))}
                          else m) {mvIx = ix}
                     | (ix, m) <- zip [0 ..] movesL ]
        moveIxMap = M.fromList (zip (map mvId movesL) [0 ..]) :: M.Map T.Text Int
        abilityIxM = M.fromList (zip (map fst abilityEntries) [0 ..]) :: M.Map T.Text Int
        itemIxM = M.fromList (zip (map fst itemEntries) [0 ..]) :: M.Map T.Text Int
        speciesIxM = M.fromList (zip (map spId speciesL) [0 ..]) :: M.Map T.Text Int
        -- every well-known id names an entry of the gen9 dex: a misspelt name stops the load here (the fields are strict) rather than
        -- reading as -1 and silently turning a mechanic off
        idIn m n = M.findWithDefault (error ("loadDex: a well-known id is not in the dex: " ++ T.unpack n)) n m
    -- view slice: the display names, by the same indices as the tables above
    speciesNameL <- traverse (nameOf "species" . snd) =<< objectEntries speciesV
    moveNameL <- traverse (nameOf "move" . snd) moveEntries
    moveTargetL <- traverse (\(_, mv) -> field "target" mv >>= asText) moveEntries
    abilityNameL <- traverse (nameOf "ability" . snd) abilityEntries
    itemNameL <- traverse (nameOf "item" . snd) itemEntries
    natureNameL <- traverse (nameOf "nature" . snd) natureEntries
    condEntriesV <- objectEntries conditionsV
    let nameIn k entries = case lookup k entries of
          Just v -> either (const Nothing) Just (nameOf "" v)
          Nothing -> Nothing
        firstName k = case [n | Just n <- [nameIn k condEntriesV, nameIn k moveEntries, nameIn k abilityEntries, nameIn k itemEntries]] of
          n : _ -> n
          [] -> k
        fieldNameL = map (firstName . fst) fieldL
        condNameL = [firstName (condName c) | c <- [minBound .. maxBound]]
        indexed xs = M.fromList (zip xs [0 ..])
        names = DisplayNames
          { dnSpecies = V.fromList speciesNameL
          , dnMoves = V.fromList moveNameL
          , dnMoveTargets = V.fromList moveTargetL
          , dnAbilities = V.fromList abilityNameL
          , dnItems = V.fromList itemNameL
          , dnNatures = V.fromList natureNameL
          , dnFields = V.fromList fieldNameL
          , dnConds = V.fromList condNameL
          , dnSpeciesBy = indexed speciesNameL
          , dnMovesBy = indexed moveNameL
          , dnAbilitiesBy = indexed abilityNameL
          , dnItemsBy = indexed itemNameL
          , dnFieldsBy = indexed fieldNameL
          , dnCondsBy = indexed condNameL
          , dnTypesBy = indexed (V.toList tnames)
          }
    pure Dex
      { dxSpecies = V.fromList speciesL
      , dxMoves = V.fromList movesFinal
      , dxStruggle = struggle {mvIx = struggleIx}
      , dxNatures = V.fromList natureL
      , dxTypeNames = tnames
      , dxNames = names
      , dxTypeChart = chart
      , dxTypeImmune = immune
      , dxConditions = V.fromList conds
      , dxAbilities = V.fromList abilityL
      , dxItems = V.fromList itemL
      , dxFieldConds = fieldV
      , dxFieldIx = fieldIx
      , dxAbilityIx = M.fromList (zip (map fst abilityEntries) [0 ..])
      , dxItemIx = M.fromList (zip (map fst itemEntries) [0 ..])
      , dxSpeciesIx = M.fromList (zip (map spId speciesL) [0 ..])
      , dxMoveIx = M.fromList (zip (map mvId movesL) [0 ..])
      , dxNatureIx = M.fromList (zip (map fst natureEntries) [0 ..])
      , dxKlutz = fromMaybe (-1) (lookup "klutz" (zip (map fst abilityEntries) [0 ..]))
      , dxMagicRoom = fromMaybe (-1) (M.lookup "magicroom" fieldIx)
      , dxGravity = fromMaybe (-1) (M.lookup "gravity" fieldIx)
      , dxUmbrella = fromMaybe (-1) (lookup "utilityumbrella" (zip (map fst itemEntries) [0 ..]))
      , dxUmbrellaWeathers = [i | n <- ["sunnyday", "raindance", "desolateland", "primordialsea"], Just i <- [M.lookup n fieldIx]]
      -- slice 10b
      , dxMultitype = fromMaybe (-1) (lookup "multitype" (zip (map fst abilityEntries) [0 ..]))
      , dxIronBall = fromMaybe (-1) (lookup "ironball" (zip (map fst itemEntries) [0 ..]))
      , dxPlateType = V.fromList [case v of
                                    Object o | Just (String t) <- KM.lookup "onPlate" o -> fromMaybe noType (tyOf t)
                                    _ -> noType
                                 | (_, v) <- itemEntries]
      -- slice 10z
      , dxMetronome = U.fromList metronomeList
      , dxMvWeatherball = idIn moveIxMap "weatherball"
      , dxMvTerrainpulse = idIn moveIxMap "terrainpulse"
      , dxMvTechnoblast = idIn moveIxMap "technoblast"
      , dxMvTaunt = idIn moveIxMap "taunt"
      , dxMvSelfdestruct = idIn moveIxMap "selfdestruct"
      , dxMvRototiller = idIn moveIxMap "rototiller"
      , dxMvRevelationdance = idIn moveIxMap "revelationdance"
      , dxMvPluck = idIn moveIxMap "pluck"
      , dxMvPerishsong = idIn moveIxMap "perishsong"
      , dxMvPartingshot = idIn moveIxMap "partingshot"
      , dxMvNaturalgift = idIn moveIxMap "naturalgift"
      , dxMvMultiattack = idIn moveIxMap "multiattack"
      , dxMvMistyexplosion = idIn moveIxMap "mistyexplosion"
      , dxMvMindblown = idIn moveIxMap "mindblown"
      , dxMvMetalburst = idIn moveIxMap "metalburst"
      , dxMvMagnitude = idIn moveIxMap "magnitude"
      , dxMvLastresort = idIn moveIxMap "lastresort"
      , dxMvKnockoff = idIn moveIxMap "knockoff"
      , dxMvJudgment = idIn moveIxMap "judgment"
      , dxMvFlowershield = idIn moveIxMap "flowershield"
      , dxMvExplosion = idIn moveIxMap "explosion"
      , dxMvEarthquake = idIn moveIxMap "earthquake"
      , dxMvCounter = idIn moveIxMap "counter"
      , dxMvCaptivate = idIn moveIxMap "captivate"
      , dxMvBulldoze = idIn moveIxMap "bulldoze"
      , dxMvBugbite = idIn moveIxMap "bugbite"
      , dxMvAttract = idIn moveIxMap "attract"
      , dxItChoicespecs = idIn itemIxM "choicespecs"
      , dxItChoicescarf = idIn itemIxM "choicescarf"
      , dxItChoiceband = idIn itemIxM "choiceband"
      , dxAbOpportunist = idIn abilityIxM "opportunist"
      , dxAbIntimidate = idIn abilityIxM "intimidate"
      , dxAbAftermath = idIn abilityIxM "aftermath"
      , dxMvPsychicnoise = idIn moveIxMap "psychicnoise"
      , dxMvDestinybond = idIn moveIxMap "destinybond"
      , dxFcWideguard = idIn fieldIx "wideguard"
      , dxFcQuickguard = idIn fieldIx "quickguard"
      , dxMvFuturesight = idIn moveIxMap "futuresight"
      , dxMvFusionflare = idIn moveIxMap "fusionflare"
      , dxItIcyrock = idIn itemIxM "icyrock"
      , dxAbQuarkdrive = idIn abilityIxM "quarkdrive"
      , dxAbProtosynthesis = idIn abilityIxM "protosynthesis"
      , dxAbBeadsofruin = idIn abilityIxM "beadsofruin"
      , dxAbSwordofruin = idIn abilityIxM "swordofruin"
      , dxAbTabletsofruin = idIn abilityIxM "tabletsofruin"
      , dxItSmoothrock = idIn itemIxM "smoothrock"
      , dxItDamprock = idIn itemIxM "damprock"
      , dxItHeatrock = idIn itemIxM "heatrock"
      -- speed pass 1c
      , dxAbAngershell = idIn (abilityIxM) "angershell"
      , dxAbComatose = idIn (abilityIxM) "comatose"
      , dxAbCorrosion = idIn (abilityIxM) "corrosion"
      , dxAbCudchew = idIn (abilityIxM) "cudchew"
      , dxAbDancer = idIn (abilityIxM) "dancer"
      , dxAbDisguise = idIn (abilityIxM) "disguise"
      , dxAbEarlybird = idIn (abilityIxM) "earlybird"
      , dxAbEelevate = idIn (abilityIxM) "eelevate"
      , dxAbFlashfire = idIn (abilityIxM) "flashfire"
      , dxAbGalvanize = idIn (abilityIxM) "galvanize"
      , dxAbGluttony = idIn (abilityIxM) "gluttony"
      , dxAbGoodasgold = idIn (abilityIxM) "goodasgold"
      , dxAbGulpmissile = idIn (abilityIxM) "gulpmissile"
      , dxAbGuts = idIn (abilityIxM) "guts"
      , dxAbIceface = idIn (abilityIxM) "iceface"
      , dxAbIllusion = idIn (abilityIxM) "illusion"
      , dxAbInfiltrator = idIn (abilityIxM) "infiltrator"
      , dxAbInsomnia = idIn (abilityIxM) "insomnia"
      , dxAbLevitate = idIn (abilityIxM) "levitate"
      , dxAbLingeringaroma = idIn (abilityIxM) "lingeringaroma"
      , dxAbMagicguard = idIn (abilityIxM) "magicguard"
      , dxAbMegalauncher = idIn (abilityIxM) "megalauncher"
      , dxAbMinus = idIn (abilityIxM) "minus"
      , dxAbMirrorarmor = idIn (abilityIxM) "mirrorarmor"
      , dxAbMyceliummight = idIn (abilityIxM) "myceliummight"
      , dxAbNeutralizinggas = idIn (abilityIxM) "neutralizinggas"
      , dxAbNoability = idIn (abilityIxM) "noability"
      , dxAbNormalize = idIn (abilityIxM) "normalize"
      , dxAbPlus = idIn (abilityIxM) "plus"
      , dxAbPrankster = idIn (abilityIxM) "prankster"
      , dxAbQuickfeet = idIn (abilityIxM) "quickfeet"
      , dxAbRipen = idIn (abilityIxM) "ripen"
      , dxAbShadowtag = idIn (abilityIxM) "shadowtag"
      , dxAbArenatrap = idIn (abilityIxM) "arenatrap"
      , dxAbMagnetpull = idIn (abilityIxM) "magnetpull"
      , dxAbSheerforce = idIn (abilityIxM) "sheerforce"
      , dxAbShielddust = idIn (abilityIxM) "shielddust"
      , dxAbSimple = idIn (abilityIxM) "simple"
      , dxAbSoundproof = idIn (abilityIxM) "soundproof"
      , dxAbStickyhold = idIn (abilityIxM) "stickyhold"
      , dxAbTerashell = idIn (abilityIxM) "terashell"
      , dxAbHadronengine = idIn (abilityIxM) "hadronengine"
      , dxAbOrichalcumpulse = idIn (abilityIxM) "orichalcumpulse"
      , dxAbVesselofruin = idIn (abilityIxM) "vesselofruin"
      , dxAbVitalspirit = idIn (abilityIxM) "vitalspirit"
      , dxItAbilityshield = idIn (itemIxM) "abilityshield"
      , dxItAirballoon = idIn (itemIxM) "airballoon"
      , dxItBindingband = idIn (itemIxM) "bindingband"
      , dxItBlunderpolicy = idIn (itemIxM) "blunderpolicy"
      , dxItBoosterenergy = idIn (itemIxM) "boosterenergy"
      , dxItCovertcloak = idIn (itemIxM) "covertcloak"
      , dxItGripclaw = idIn (itemIxM) "gripclaw"
      , dxItHeavydutyboots = idIn (itemIxM) "heavydutyboots"
      , dxItIronball = idIn (itemIxM) "ironball"
      , dxItLeppaberry = idIn (itemIxM) "leppaberry"
      , dxItLifeorb = idIn (itemIxM) "lifeorb"
      , dxItLightclay = idIn (itemIxM) "lightclay"
      , dxItLoadeddice = idIn (itemIxM) "loadeddice"
      , dxItMetronome = idIn (itemIxM) "metronome"
      , dxItMirrorherb = idIn (itemIxM) "mirrorherb"
      , dxItNormalgem = idIn (itemIxM) "normalgem"
      , dxItProtectivepads = idIn (itemIxM) "protectivepads"
      , dxItRingtarget = idIn (itemIxM) "ringtarget"
      , dxItStickybarb = idIn (itemIxM) "stickybarb"
      , dxItLeftovers = idIn (itemIxM) "leftovers"
      , dxItBerryjuice = idIn (itemIxM) "berryjuice"
      , dxItTerrainextender = idIn (itemIxM) "terrainextender"
      , dxItUtilityumbrella = idIn (itemIxM) "utilityumbrella"
      , dxMvAcupressure = idIn (moveIxMap) "acupressure"
      , dxMvAccuracyOnUser = map (idIn moveIxMap) ["acupressure", "howl", "junglehealing", "lifedew", "lunarblessing"]
      , dxMvAxekick = idIn (moveIxMap) "axekick"
      , dxMvBurnup = idIn (moveIxMap) "burnup"
      , dxMvCharge = idIn (moveIxMap) "charge"
      , dxMvDive = idIn (moveIxMap) "dive"
      , dxMvDoomdesire = idIn (moveIxMap) "doomdesire"
      , dxMvFacade = idIn (moveIxMap) "facade"
      , dxMvFling = idIn (moveIxMap) "fling"
      , dxMvFusionbolt = idIn (moveIxMap) "fusionbolt"
      , dxMvHydrosteam = idIn (moveIxMap) "hydrosteam"
      , dxMvIronhead = idIn (moveIxMap) "ironhead"
      , dxMvMefirst = idIn (moveIxMap) "mefirst"
      , dxTypeUnknownMakers = U.fromList [mvId m `elem` ["transform", "reflecttype", "metronome", "copycat", "assist", "mimic", "sketch", "sleeptalk"] | m <- movesFinal]
      , dxMvMirrorcoat = idIn (moveIxMap) "mirrorcoat"
      , dxMvPresent = idIn (moveIxMap) "present"
      , dxMvRevivalblessing = idIn (moveIxMap) "revivalblessing"
      , dxMvRound = idIn (moveIxMap) "round"
      , dxMvSilktrap = idIn (moveIxMap) "silktrap"
      , dxMvStrengthsap = idIn (moveIxMap) "strengthsap"
      , dxMvIvycudgel = idIn (moveIxMap) "ivycudgel"
      , dxMvShellsidearm = idIn (moveIxMap) "shellsidearm"
      , dxMvStruggle = idIn (moveIxMap) "struggle"
      , dxMvSurf = idIn (moveIxMap) "surf"
      , dxMvTerablast = idIn (moveIxMap) "terablast"
      , dxMvToxic = idIn (moveIxMap) "toxic"
      , dxFcDesolateland = idIn (fieldIx) "desolateland"
      , dxFcEchoedvoice = idIn (fieldIx) "echoedvoice"
      , dxFcElectricterrain = idIn (fieldIx) "electricterrain"
      , dxFcFuturemove = idIn (fieldIx) "futuremove"
      , dxFcGrassyterrain = idIn (fieldIx) "grassyterrain"
      , dxFcGravity = idIn (fieldIx) "gravity"
      , dxFcHail = idIn (fieldIx) "hail"
      , dxFcMistyterrain = idIn (fieldIx) "mistyterrain"
      , dxFcPrimordialsea = idIn (fieldIx) "primordialsea"
      , dxFcPsychicterrain = idIn (fieldIx) "psychicterrain"
      , dxFcRaindance = idIn (fieldIx) "raindance"
      , dxFcRevivalblessing = idIn (fieldIx) "revivalblessing"
      , dxFcSandstorm = idIn (fieldIx) "sandstorm"
      , dxFcSnowscape = idIn (fieldIx) "snowscape"
      , dxFcSunnyday = idIn (fieldIx) "sunnyday"
      , dxFcTailwind = idIn (fieldIx) "tailwind"
      , dxFcToxicspikes = idIn (fieldIx) "toxicspikes"
      , dxFcTrickroom = idIn (fieldIx) "trickroom"
      , dxFcWonderroom = idIn (fieldIx) "wonderroom"
      , dxSpCramorant = idIn (speciesIxM) "cramorant"
      , dxSpCramorantgorging = idIn (speciesIxM) "cramorantgorging"
      , dxSpCramorantgulping = idIn (speciesIxM) "cramorantgulping"
      , dxSpEiscue = idIn (speciesIxM) "eiscue"
      , dxSpEiscuenoice = idIn (speciesIxM) "eiscuenoice"
      , dxSpGreninjabond = idIn (speciesIxM) "greninjabond"
      , dxSpHoopaunbound = idIn (speciesIxM) "hoopaunbound"
      , dxSpMeloettapirouette = idIn (speciesIxM) "meloettapirouette"
      , dxSpMimikyutotem = idIn (speciesIxM) "mimikyutotem"
      , dxSpMiniormeteor = idIn (speciesIxM) "miniormeteor"
      , dxSpMorpeko = idIn (speciesIxM) "morpeko"
      , dxSpMorpekohangry = idIn (speciesIxM) "morpekohangry"
      , dxSpOgerpontealtera = idIn (speciesIxM) "ogerpontealtera"
      , dxSpPalafinhero = idIn (speciesIxM) "palafinhero"
      , dxSpShayminsky = idIn (speciesIxM) "shayminsky"
      , dxSpTerapagosstellar = idIn (speciesIxM) "terapagosstellar"
      , dxSpTerapagosterastal = idIn (speciesIxM) "terapagosterastal"
      , dxTyBug = idIn (tix) "Bug"
      , dxTyFairy = idIn (tix) "Fairy"
      , dxTyDark = idIn (tix) "Dark"
      , dxTyDragon = idIn (tix) "Dragon"
      , dxTyElectric = idIn (tix) "Electric"
      , dxTyFire = idIn (tix) "Fire"
      , dxTyFlying = idIn (tix) "Flying"
      , dxTyGhost = idIn (tix) "Ghost"
      , dxTyGrass = idIn (tix) "Grass"
      , dxTyGround = idIn (tix) "Ground"
      , dxTyIce = idIn (tix) "Ice"
      , dxTyNormal = idIn (tix) "Normal"
      , dxTyPoison = idIn (tix) "Poison"
      , dxTyPsychic = idIn (tix) "Psychic"
      , dxTyRock = idIn (tix) "Rock"
      , dxTySteel = idIn (tix) "Steel"
      , dxTyStellar = idIn (tix) "Stellar"
      , dxTyWater = idIn (tix) "Water"
      }
  where
    load f = do
      r <- eitherDecodeFileStrict (dir </> f)
      either (\e -> ioError (userError (dir </> f ++ ": " ++ e))) pure r

objectEntries :: Value -> Either String [(T.Text, Value)]
objectEntries (Object o) = Right [(K.toText k, v) | (k, v) <- KM.toList o]
objectEntries _ = Left "expected a JSON object"

field :: T.Text -> Value -> Either String Value
field k (Object o) = maybe (Left ("missing field " ++ T.unpack k)) Right (KM.lookup (K.fromText k) o)
field k _ = Left ("expected an object with field " ++ T.unpack k)

asInt :: Value -> Either String Int
asInt (Number n) = maybe (Left "expected an integer") Right (toBoundedInteger n)
asInt _ = Left "expected a number"

asArray :: Value -> Either String [Value]
asArray (Array xs) = Right (V.toList xs)
asArray _ = Left "expected an array"

-- | The @name@ of an exported entry.
nameOf :: String -> Value -> Either String T.Text
nameOf what v = either (\e -> Left (what ++ ": " ++ e)) (asText) (field "name" v)

asText :: Value -> Either String T.Text
asText (String t) = Right t
asText _ = Left "expected a string"

typeNamesOf :: Value -> Either String (V.Vector T.Text)
typeNamesOf v = do
  names <- field "names" v
  xs <- asArray names
  V.fromList <$> traverse asText xs

chartOf :: V.Vector T.Text -> Value -> Either String (U.Vector Int)
chartOf names v = do
  dt <- field "damageTaken" v
  rows <- traverse (\n -> field n dt >>= row) (V.toList names)
  pure (U.fromList (concat rows))
  where
    row r = asArray r >>= traverse asInt

-- | The immune (3) non-type keys of @otherDamageTaken@, by type id.
immunityOf :: V.Vector T.Text -> Value -> Either String (V.Vector [T.Text])
immunityOf names v = do
  other <- field "otherDamageTaken" v
  traverse (\n -> case other of
    Object o | Just (Object ks) <- KM.lookup (K.fromText n) o ->
      Right [K.toText k | (k, Number x) <- KM.toList ks, x == 3]
    _ -> Right []) names

-- | A condition with the bodies of 'nativeBody': from @conditions.json@, or for the volatiles of the abilities
-- protosynthesis, quarkdrive and unburden the @condition@ block of the ability, and for roost's volatile the @condition@
-- block of the move (@dex.conditions.get@ finds it there: dex-conditions.ts 692-699), whose handler names are the owner's
-- @condition.on...@ entries. See 'effectFor'.
conditionFor :: Value -> Value -> Value -> Value -> CondId -> Either String Condition
conditionFor conditionsV abilitiesV movesV itemsV c
  -- slice 9 base: the volatile a charge move adds under its own id (`attacker.addVolatile(effect.id)`, conditions.ts twoturnmove onStart) has no
  -- data: `dex.conditions.get` makes `{name: id, exists: false}` (dex-conditions.ts 706), a condition with no callbacks
  -- slice 9g: Sparkling Aria's volatile is no condition either (the move has no `condition` block)
  -- slice 10 base: the volatiles with no @condition@ block either: the two-turn moves' (`attacker.addVolatile(effect.id)`), Truant's and Leppa Berry's (`condition: {}`)
  | c `elem` [CMeteorBeam, CSolarBeam, CSolarBlade, CSparklingAria, CSkyAttack, CFreezeShock, CIceBurn, CElectroShot, CTruant, CLeppaBerry] = effectFor (condName c) 0 POwn False (Object KM.empty) (Just [])
  | otherwise = do
  (v, typeOrder) <- case (abilityOf c, moveOf' c) of
    (Just ab, _) -> owned abilitiesV ab
    (_, Just mv) -> owned movesV mv
    -- slice 9i: the Metronome item's @condition@ block (data/items.ts)
    _ | c == CMetronome -> owned itemsV "metronome"
    _ | c == CMicleBerry -> owned itemsV "micleberry" -- slice 10 base
    _ -> do
      v <- field (condName c) conditionsV
      effectType <- field "effectType" v >>= asText
      pure (v, case effectType of
        "Condition" -> 2
        "Weather" -> 5
        "Format" -> 5
        "Rule" -> 5
        "Ruleset" -> 5
        "Ability" -> 7
        "Item" -> 8
        _ -> 0 :: Int)
  let bodies = [(p, e, b) | p <- [minBound .. maxBound], e <- [minBound .. maxBound], Just b <- [nativeBody c p e]]
  effectFor (condName c) typeOrder POwn False v (Just bodies)
  where
    -- the @condition@ block of an ability or a move, with the owner's @condition.on...@ names as its handlers
    owned table key = do
      a <- field key table
      cond <- field "condition" a
      let hs = case a of
            Object o | Just (Array xs) <- KM.lookup "handlers" o -> [String (T.drop 10 h) | String h <- V.toList xs, "condition." `T.isPrefixOf` h]
            _ -> []
      pure (case cond of Object o -> Object (KM.insert "handlers" (Array (V.fromList hs)) o); _ -> cond, 2) -- effectType Condition
    abilityOf x = case x of
      CProtosynthesis -> Just "protosynthesis"
      CQuarkDrive -> Just "quarkdrive"
      CUnburden -> Just "unburden"
      CFlashFire -> Just "flashfire" -- slice 8b
      _ -> Nothing
    -- slice 10 base: a condition that is no entry of conditions.json and no ability's or item's is the @condition@ block of the move of its name (data/moves.ts):
    -- the volatiles of the protect family, Roost, Encore, Substitute, the slice 9 and 10 moves' (every one a key of 'Engine.Rule.volatileRows')
    moveOf' x = case x of
      _ | x `elem` [CMetronome, CMicleBerry] || condName x `elem` conditionKeys -> Nothing -- (the items' blocks are read below)
        | otherwise -> Just (condName x)
    conditionKeys = case conditionsV of
      Object o -> map K.toText (KM.keys o)
      _ -> []

-- | A move's field condition by key, if the engine runs it ('Engine.Rule.CondLookup').
fieldLookup :: M.Map T.Text Int -> V.Vector Condition -> CondLookup
fieldLookup ix table c = case M.lookup c ix of
  Nothing -> Left ("no condition " <> c)
  Just i -> let cn = table V.! i in
    if cnSupported cn then Right i else Left ("condition " <> c <> " is not supported: " <> fromMaybe "" (cnReject cn))

-- | The lookup 'loadDex' gives the move translation, for a loaded dex.
dexCondLookup :: Dex -> CondLookup
dexCondLookup dx = fieldLookup (dxFieldIx dx) (dxFieldConds dx)

-- | The field conditions, from two sources: the weathers of @conditions.json@ (@effectType: 'Weather'@), and the
-- @condition@ block of each move whose @sideCondition@, @terrain@ or @pseudoWeather@ is the move's own id (the way
-- @dex.conditions.get@ finds a condition that data/conditions.ts does not define). The handler names of the
-- block are the move's @condition.on...@ entries. The default subOrder is per holder kind (battle.ts
-- @resolvePriority@ 973-1011): a side condition 4 (@Condition@ with a side target), a weather 5, a terrain 0
-- (@Terrain@ is not in @effectTypeOrder@) and a pseudo-weather 2 (@Condition@ with no side or field target). A
-- field condition's own callbacks are @onSide<Event>@ ('PSide') or @onField<Event>@ ('PField').
fieldConditions :: Value -> [(T.Text, Value)] -> Either String [(T.Text, Condition)]
fieldConditions conditionsV moveEntries = do
  condEntries <- objectEntries conditionsV
  -- (pseudo-weather entries below): Showdown's runEvent sets `effectState.target = effectHolder` on each callback
  -- it runs (battle.ts 908-909), so after a pseudo-weather's first runEvent callback its subOrder fallback is 5, not 2
  -- (resolvePriority 995-998), and fieldEvent's in-place check (548-561) starts to apply to that field state.
  -- The in-place half is implemented ('Engine.State.esHasTarget') but no trace can observe it (see the note
  -- in 'Engine.Dispatch.fieldEvent'). The subOrder half is modelled since slice 10z ('Engine.Dispatch.fieldHandlersOnto': a handler with the fallback subOrder
  -- of a pseudo-weather that has run a callback sorts at 5): Gravity and Wonder Room both have an @onModifyMove@ with no subOrder of its own, and a trace of the
  -- 10z set has them tied (both run before) and not tied (Wonder Room new). A weather's subOrder is 5 and a terrain's 0 whatever their target.
  weathers <- traverse (\(k, v) -> (,) k <$> effectFor k 5 PField False v (fieldCondBodies k))
    [(k, v) | (k, v) <- condEntries, field "effectType" v == Right (String "Weather")]
  fromMoves <- traverse (\(k, order, own, v) -> (,) k <$> effectFor k order own False v (fieldCondBodies k))
    [ (k, order, own, Object (KM.insert "handlers" (Array (V.fromList [String (T.drop 10 h) | String h <- hs, "condition." `T.isPrefixOf` h])) c))
    | (k, Object m) <- moveEntries
    , Just key <- [conditionField k m] -- the move defines the condition (the same test as the translation's)
    , (key', order, own) <- [("sideCondition", 4 :: Int, PSide), ("terrain", 0, PField), ("pseudoWeather", 2, PField), ("slotCondition", 3, POwn) {- slice 9e -}]
    , key' == key
    , Just (Object c) <- [KM.lookup "condition" m]
    , let hs = case KM.lookup "handlers" m of Just (Array xs) -> V.toList xs; _ -> []
    ]
  -- slice 9e: Future Sight's slot condition is an entry of conditions.json (data/conditions.ts 379), not a move's block. A slot condition's default subOrder
  -- is 3 (battle.ts resolvePriority 984-988: `state.target instanceof Side && state.isSlotCondition`), and its callbacks are the plain @on<Event>@ ones.
  slotFromConds <- traverse (\(k, v) -> (,) k <$> effectFor k 3 POwn False v (fieldCondBodies k))
    [(k, v) | (k, v) <- condEntries, k == "futuremove"]
  pure (weathers ++ fromMoves ++ slotFromConds)

-- | slice 10 base. The default subOrder of an ability's handlers (battle.ts 993-997, @resolvePriority@): 7 (@effectTypeOrder@), except for the three abilities Showdown
-- names: Poison Touch and Perish Body 6, Stall 9. An @on<Event>SubOrder@ of the export still wins ('effectFor').
abilitySubOrder :: T.Text -> Int
abilitySubOrder k = fromMaybe 7 (lookup k [("poisontouch", 6), ("perishbody", 6), ("stall", 9)])

-- | An effect from its export entry and its hand-written bodies ('Nothing': the engine does not implement it).
-- Its handlers are the exported handler names that the engine knows ('parseHandlerName') and has a body for;
-- order, priority and subOrder come from the entry's @on<Prefix><Event>Order|Priority|SubOrder@ fields, and
-- subOrder otherwise from the effect type (battle.ts @resolvePriority@ 973-1011: @Condition@ 2, the statuses
-- (@effectType@ @Status@) 0, abilities 7, items 8; the exceptions Poison Touch, Perish Body and Stall are not
-- supported). An effect with a duration also gets a @Residual@ entry without a body when it has no
-- @onResidual@ (for a side or field condition, @onSideResidual@ / @onFieldResidual@, the prefix @ownPfx@): Showdown
-- collects it (@getKey = 'duration'@) to count the duration down.
-- With @startAsSwitchIn@ (abilities and items), an @onStart@ with no @onSwitchIn@ and no @onAnySwitchIn@ is also the
-- @(POwn, EvSwitchIn)@ handler, with its order, priority and subOrder read from the @onSwitchIn@ keys: Showdown runs
-- the Start of an ability or item as its SwitchIn (battle.ts @getCallback@ 1025-1036; the gen 3 clause and the
-- status-with-@ability:@-id case are not reachable here).
effectFor :: T.Text -> Int -> Prefix -> Bool -> Value -> Maybe [(Prefix, EventId, Body)] -> Either String Condition
effectFor ident typeOrder ownPfx startAsSwitchIn v mbodies = do
  names0 <- case v of
    Object o | Just hs <- KM.lookup "handlers" o -> asArray hs >>= traverse asText
    _ -> Right []
  -- the @condition.on...@ handlers of these abilities belong to their volatile ('conditionFor'), not to the ability
  let names1 = if ident `elem` ["protosynthesis", "quarkdrive", "unburden", "flashfire" {- slice 8b -}, "metronome" {- slice 9i: the item's condition block -}, "micleberry" {- slice 10c: the same -}] && startAsSwitchIn
        then filter (not . ("condition." `T.isPrefixOf`)) names0
        else names0
      -- naturalcure.onCheckShow (abilities.ts 2813, run only by a plain switch action, battle.ts 2818) returns at once in singles
      -- (`side.active.length === 1`) and its `showCure` is log-only: no event point, no body
      names2 = if ident == "naturalcure" && startAsSwitchIn then filter (/= "onCheckShow") names1 else names1
      -- ejectpack.onAnyAfterMega (items.ts 1739) runs `afterMega` events, which Gen 9 has none of (no Mega Evolution): no event point, no body
      -- slice 9i: mirrorherb.onAnyAfterMega (items.ts 4168) likewise
      names3 = if ident `elem` ["ejectpack", "mirrorherb", "whiteherb" {- slice 10e: items.ts 7682 -}] && startAsSwitchIn then filter (/= "onAnyAfterMega") names2 else names2
      -- slice 10d. opportunist.onAnyAfterMega (abilities.ts 3060) likewise; lightningrod.onAnyRedirectTarget (abilities.ts 2353) runs from
      -- `priorityEvent('RedirectTarget')` in @getMoveTargets@ (pokemon.ts 850-851), only when `activePerHalf > 1`: never in singles. No event point and no body.
      names3b = if ident == "opportunist" && startAsSwitchIn then filter (/= "onAnyAfterMega") names3 else names3
      names4 = if ident == "lightningrod" && startAsSwitchIn then filter (/= "onAnyRedirectTarget") names3b else names3b
      -- (slice 8d dropped berserk.onTryEatItem while no berry existed; slice 9h restored it: eatItem runs the event)
      names5 = names4
      names6 = names5
      -- slice 9b: the export lists a move's secondary @onHit@ twice, as @secondary.onHit@ and @secondaries.0.onHit@: one handler,
      -- 'EvSecondaryHit' ('parseHandlerName'). Another @secondaries.N.onHit@ stays a handler with no body, so such a move is rejected.
      -- slice 9f. counter and mirrorcoat @condition.onRedirectTarget@ (data/moves.ts 3000, 12004) runs from `priorityEvent('RedirectTarget')` in
      -- @getMoveTargets@ (pokemon.ts 850), only when `activePerHalf > 1`: never in singles. No event point and no body.
      names7a = if ident `elem` ["counter", "mirrorcoat"] then filter (/= "onRedirectTarget") names6 else names6
      -- slice 10f. followme @condition.onFoeRedirectTarget@ (data/moves.ts 6061) is run by the same `priorityEvent('RedirectTarget')` (pokemon.ts 850), only when
      -- `activePerHalf > 1`: never in singles. Its move's own @onTry@ (`this.activePerHalf > 1`) fails the move first, so the volatile is never even added.
      names7f = if ident == "followme" then filter (/= "onFoeRedirectTarget") names7a else names7a
      -- slice 10a. stormdrain.onAnyRedirectTarget (data/abilities.ts 4646) runs from `priorityEvent('RedirectTarget')` in @getMoveTargets@ (pokemon.ts 850), only when
      -- `activePerHalf > 1`: never in singles. No event point and no body.
      names7 = if ident == "stormdrain" && startAsSwitchIn then filter (/= "onAnyRedirectTarget") names7f else names7f
      -- slice 10h. powertrick.condition.onCopy (data/moves.ts 13826) and gastroacid.condition.onCopy (6449) are run only by `copyVolatileFrom` (pokemon.ts
      -- 1294-1318: `singleEvent('Copy', ...)`), which Baton Pass and Shed Tail call: slice 10z runs them in 'Engine.Turn.copyVolatileFrom' (the escape hatch of Baton Pass's copy). No event point and no body here. receiver.onAllyFaint (abilities.ts 3788)
      -- and powerofalchemy.onAllyFaint (3401) are collected for the fainted Pokemon's allies, `side.allies()` of the Faint event's target, which keeps only Pokemon with
      -- HP (side.ts 'allies'): the target has none, and in singles has no ally, so no handler is ever found.
      names7b = if ident `elem` ["powertrick", "gastroacid"] && not startAsSwitchIn then filter (/= "onCopy") names7
                else if ident `elem` ["receiver", "powerofalchemy"] && startAsSwitchIn then filter (/= "onAllyFaint") names7
                else names7
      -- slice 10j. comeuppance.onModifyTarget (data/moves.ts 2684) runs `runEvent('ModifyTarget', ...)` from `useMoveInner` (battle-actions.ts 480) and sets the target to
      -- `getAtSlot(lastDamagedBy.slot)`: the slot is the attacker's, whose Pokemon in singles is the foe, which is the target already (a foe that switched out or fainted is
      -- replaced in the same slot). helpinghand.onTryHit runs after `adjacentAlly` found a target, which singles never has (battle-actions.ts 529-532), and happyhour's is
      -- never run for a move on `allySide` (`TryHitSide`, battle-actions.ts 1102-1103). No event point and no body.
      names7j = if ident == "comeuppance" then filter (/= "onModifyTarget") names7b else names7b
      names7k = if ident `elem` ["helpinghand", "happyhour"] then filter (/= "onTryHit") names7j else names7j
      -- slice 10k. ragepowder.condition.onFoeRedirectTarget (data/moves.ts 14618) is run by `priorityEvent('RedirectTarget')` in @getMoveTargets@ (pokemon.ts 850), only when
      -- `activePerHalf > 1`: never in singles (and the volatile is never added: the move's onTry fails it). metalburst.onModifyTarget (11680) is `runEvent('ModifyTarget')`
      -- (battle-actions.ts 480) in @useMoveInner@, which sets the target to the slot of the last Pokemon that damaged the user: in singles the foe, the default target of a
      -- `scripted` move already. No event point and no body, as Counter's.
      names7m = if ident == "ragepowder" then filter (/= "onFoeRedirectTarget") names7k else if ident == "metalburst" then filter (/= "onModifyTarget") names7k else names7k
      -- slice 10x. illusion.onBeforeSwitchIn (data/abilities.ts 2057) is run by `runEvent('BeforeSwitchIn', pokemon)` (battle-actions.ts 187), whose only listener it is (the
      -- Chimera rule's is not in gen9ou): no event point, 'Engine.Turn.switchIn' runs the body (ESCAPE HATCH: illusion's mask)
      -- slice 10z. batonpass.self.onHit and shedtail.self.onHit (data/moves.ts 1108-1112, 16192-16196) only set `source.skipPursuit = true`, which `runPursuitActivation`
      -- reads (battle-actions.ts 63): the one reader is the switch request after the move, where 'Engine.Turn.switchRequests' skips that step for a flag of these two moves.
      -- No event point and no body.
      names8 = if ident == "illusion" && startAsSwitchIn then filter (/= "onBeforeSwitchIn") names7m
               else if ident `elem` ["batonpass", "shedtail"] && not startAsSwitchIn then filter (/= "self.onHit") names7m
               else names7m
  -- slice 10 base. A handler whose value is no function, but a constant (Shell Armor's @onCriticalHit: false@, Ring Target's @onNegateImmunity: false@, Lagging Tail's
  -- and Stall's @onFractionalPriority: -0.1@, the Eat-less berries' @onEat: false@, mustrecharge's @onLockMove: 'recharge'@, a charge move's @onInvulnerability: false@) is not
  -- listed under @handlers@ by the export, yet Showdown collects it with the constant as its callback (battle.ts 'findPokemonEventHandlers', 'runEvent' 903-905). It is a
  -- handler of the effect here too: named, and given the body 'BConst' of its value unless the effect's table has one. So an entry whose table says @Just []@ can never
  -- silently drop a constant: a property reads the export and the handlers. A key that is no handler (@onPlate@, @onMemory@, @onDrive@, and each key's @Priority@, @Order@
  -- and @SubOrder@) is not one.
  let constants = case v of
        Object o ->
          [ (n, constBody e val)
          | (k, val) <- KM.toList o
          , let n = K.toText k
          , isConstant val
          , Just (_, e) <- [parseHandlerName n]
          , n `notElem` names8
          ]
        _ -> []
      names = filter (/= "secondaries.0.onHit") (names8 ++ map fst constants)
  boosts <- case v of
    Object o | startAsSwitchIn, Just (Object bo) <- KM.lookup "boosts" o ->
      traverse (\(k, x) -> (,) <$> boostStatOf (K.toText k) <*> asInt x) (KM.toList bo)
    _ -> Right []
  duration <- case v of
    Object o | Just d <- KM.lookup "duration" o -> asInt d
    _ -> Right 0
  let parsed = [(n, parseHandlerName n) | n <- names]
      generated = [(p, e, b) | (n, b) <- constants, Just (p, e) <- [parseHandlerName n]]
      bodyOf p e = fmap (++ generated) mbodies >>= \bs -> case [b | (p', e', b) <- bs, p' == p, e' == e] of
        (b : _) -> Just b
        [] -> Nothing
      missing = [n | (n, mpe) <- parsed, maybe True (\(p, e) -> bodyOf p e == Nothing) mpe]
      reject = case (mbodies, missing) of
        (Nothing, _) -> Just "the engine does not implement it"
        (_, n : _) -> Just ("handler " <> n <> " has no body")
        _ -> Nothing
      spec (p, e) body = do
        let key suffix = "on" <> prefixName p <> eventName e <> suffix
            num suffix = case v of
              Object o | Just (Number x) <- KM.lookup (K.fromText (key suffix)) o -> Just x
              _ -> Nothing
        order <- maybe (Right 0) (maybe (Left (T.unpack (key "Order") ++ " is not an integer")) Right . toBoundedInteger) (num "Order")
        prio <- maybe (Right 0) (maybe (Left (T.unpack (key "Priority") ++ " times 10 is not an integer")) Right . toBoundedInteger . (* 10)) (num "Priority")
        sub <- maybe (Right 0) (maybe (Left (T.unpack (key "SubOrder") ++ " is not an integer")) Right . toBoundedInteger) (num "SubOrder")
        pure (p, e, HandlerSpec order prio (if sub /= 0 then sub else typeOrder) body (sub == 0))
  specs <- if reject == Nothing
    then traverse (\(pe, b) -> spec pe (Just b)) [((p, e), b) | (_, Just (p, e)) <- parsed, Just b <- [bodyOf p e]]
    else Right []
  startSwitchIn <- case bodyOf POwn EvStart of
    Just b | startAsSwitchIn, reject == Nothing, "onStart" `elem` names
           , "onSwitchIn" `notElem` names, "onAnySwitchIn" `notElem` names -> (: []) <$> spec (POwn, EvSwitchIn) (Just b)
    _ -> Right []
  residual <- if reject == Nothing && duration /= 0 && null [() | (p, EvResidual, _) <- specs, p == ownPfx]
    then (: []) <$> spec (ownPfx, EvResidual) Nothing
    else Right []
  let breakable = case v of
        Object o | Just (Object fl) <- KM.lookup "flags" o -> maybe False truthy (KM.lookup "breakable" fl)
        _ -> False
  let handlers = specs ++ startSwitchIn ++ residual
      cantSuppress = case v of
        Object o | Just (Object fl) <- KM.lookup "flags" o -> maybe False truthy (KM.lookup "cantsuppress" fl)
        _ -> False
      failSkillSwap = case v of
        Object o | Just (Object fl) <- KM.lookup "flags" o -> maybe False truthy (KM.lookup "failskillswap" fl)
        _ -> False
  fling <- case v of
    Object o | Just (Object fo) <- KM.lookup "fling" o -> do
      bp <- maybe (Left "fling has no basePower") asInt (KM.lookup "basePower" fo)
      let txt k = case KM.lookup k fo of
            Just (String t) -> Just t
            _ -> Nothing
      pure (Just (FlingData bp (txt "status") (txt "volatileStatus") (maybe False truthy (KM.lookup "effect" fo))))
    _ -> Right Nothing
  let isBerry = case v of
        Object o -> maybe False truthy (KM.lookup "isBerry" o)
        _ -> False
  let flagOf k = case v of
        Object o -> maybe False truthy (KM.lookup k o)
        _ -> False
  pure (Condition duration handlers (reject == Nothing) reject breakable ident boosts (eventBits handlers) (prefixBits handlers) cantSuppress failSkillSwap fling isBerry
    (flagOf "ignoreKlutz") (flagOf "suppressWeather")
    (case v of
       Object o | Just (Object fl) <- KM.lookup "flags" o -> [K.toText k | (k, x) <- KM.toList fl, truthy x]
       _ -> [])
    (flagOf "noCopy"))

-- | A constant handler value: not an object or an array (a nested block), and not null.
isConstant :: Value -> Bool
isConstant val = case val of
  Bool _ -> True
  Number _ -> True
  String _ -> True
  _ -> False

-- | The body of a constant handler value (slice 10 base): the relay value the handler returns. @FractionalPriority@ is in fractions of a priority bracket
-- ('priorityScale': -0.1 is -1).
constBody :: EventId -> Value -> Body
constBody e val = BConst $ case val of
  Bool b -> RBool b
  String t -> RText t
  Number n | e == EvFractionalPriority -> RInt (round (realToFrac n * fromIntegral priorityScale :: Double))
           | otherwise -> RInt (round n)
  _ -> RNone

speciesOf :: (T.Text -> Bool) -> M.Map T.Text Int -> M.Map T.Text Int -> Value -> Either String SpeciesData
speciesOf itemOk tix abIx v = do
  ident <- field "id" v >>= asText
  ts <- field "types" v >>= asArray
  -- placeholder types of fakemon (e.g. "Bird") are not in the chart and are dropped
  tys <- (\names -> [i | n <- names, Just i <- [M.lookup n tix]]) <$> traverse asText ts
  bs <- field "baseStats" v
  base <- traverse (\k -> field k bs >>= asInt) ["hp", "atk", "def", "spa", "spd", "spe"]
  g <- field "gender" v >>= asText
  let t1 = case tys of (a : _) -> a; [] -> noType
      t2 = case tys of (_ : b : _) -> b; _ -> noType
      gender = case g of
        "M" -> FixedMale
        "F" -> FixedFemale
        "N" -> FixedGenderless
        _ -> GenderFree
  maxHp <- case v of
    Object o | Just mh <- KM.lookup "maxHP" o, Number _ <- mh -> asInt mh
    _ -> Right 0
  num <- field "num" v >>= asInt
  weight <- field "weighthg" v >>= asInt
  paradox <- case v of
    Object o | Just (Array tagVals) <- KM.lookup "tags" o -> elem "Paradox" <$> traverse asText (V.toList tagVals)
    _ -> Right False
  -- slice 9a. gen-slice9a.js applies the same filter. num > 0, not nonstandard, not battle-only (a battle-only forme is not a team member: it
  -- is reached by a forme change), plus Shedinja for its fixed HP. The slice 0 gate also dropped every non-base forme; 9a drops that clause
  -- (docs/handlers.md, 9a findings). A forme with a @requiredItem@ is accepted only when the item is supported (Ogerpon's masks, Arceus's
  -- plates: Arceus lists @requiredItems@, any one of which will do). One forme stays rejected for a mechanic the engine lacks:
  let reqItems = [T.filter isAlphaNum (T.toLower n) | Object o <- [v], Just (String n) <- [KM.lookup "requiredItem" o]]
      reqItemsAny = [T.filter isAlphaNum (T.toLower n) | Object o <- [v], Just (Array ns) <- [KM.lookup "requiredItems" o], String n <- V.toList ns]
      itemsOk = all itemOk reqItems && (null reqItemsAny || any itemOk reqItemsAny)
      supported =
        ident == "shedinja"
          || (num > 0 && not (truthyField "isNonstandard" v) && not (truthyField "battleOnly" v) && itemsOk
               -- (slice 10i: Shaymin-Sky is accepted. Its freeze (conditions.ts 92-94, @frz@ @onStart@) is a permanent forme change to Shaymin that recomputes the stats from
               -- the set's spread: 'Engine.Dispatch.formeChange'. Its own ability, Serene Grace, is 10e's, accepted.)
               -- (slice 10b: the @arceus@ species condition's @onType@, conditions.ts 856-870, is 'Engine.Damage.monTypesPreTera'; Multitype is accepted.)
               )
  baseSp <- case v of
    Object o | Just (String b) <- KM.lookup "baseSpecies" o -> Right b
    _ -> Right ""
  let ability0 = case v of
        Object o | Just (Object ab) <- KM.lookup "abilities" o, Just (String a0) <- KM.lookup "0" ab -> T.filter isAlphaNum (T.toLower a0)
        _ -> ""
      battleOnly = case v of
        Object o | Just (String b) <- KM.lookup "battleOnly" o -> T.filter isAlphaNum (T.toLower b)
        _ -> ""
      abilitySlots = case v of
        Object o | Just (Object ab) <- KM.lookup "abilities" o -> [(K.toText k, T.filter isAlphaNum (T.toLower a)) | (k, String a) <- KM.toList ab]
        _ -> []
  pure (SpeciesData ident t1 t2 (U.fromList base) gender maxHp supported weight paradox baseSp ability0 battleOnly (truthyField "nfe" v) abilitySlots [i | (_, a) <- abilitySlots, a `elem` ["arenatrap", "magnetpull", "shadowtag"], Just i <- [M.lookup a abIx]])

typeIx :: M.Map T.Text Int -> T.Text -> Either String Int
typeIx tix t = maybe (Left ("unknown type " ++ T.unpack t)) Right (M.lookup t tix)

moveOf :: M.Map T.Text Int -> CondLookup -> V.Vector Condition -> Value -> Either String MoveData
moveOf tix condLookup conds v = do
  ident <- field "id" v >>= asText
  ty <- field "type" v >>= asText >>= typeIx tix
  cat <- field "category" v >>= asText
  bp <- field "basePower" v >>= asInt
  acc <- field "accuracy" v >>= \a -> case a of
    Bool _ -> Right neverMisses
    _ -> asInt a
  prio <- field "priority" v >>= asInt
  crit <- field "critRatio" v >>= asInt
  pp <- field "pp" v >>= asInt
  noBoost <- field "noPPBoosts" v >>= \b -> case b of
    Bool x -> Right x
    _ -> Left "noPPBoosts is not a boolean"
  -- the move's own handlers: the export's, except the @condition.*@ ones, which belong to the field condition the move
  -- defines ('fieldConditions'). A move with none needs no bodies.
  let ownNames = case v of
        Object o | Just (Array hs) <- KM.lookup "handlers" o -> [h | String h <- V.toList hs, not ("condition." `T.isPrefixOf` h)]
        _ -> []
      ownV = case v of
        Object o -> Object (KM.insert "handlers" (Array (V.fromList (map String ownNames))) o)
        _ -> v
  effect <- effectFor ident 0 POwn False ownV (if null ownNames then Just [] else moveBodies ident)
  let (rule, rejected0) = case moveRule condLookup (cnReject effect) v of
        Left why -> (plainRule, Just why)
        Right r -> (r, Nothing)
      -- slice 10 base. A move that adds a volatile through a key ('Engine.Rule.volatileRows': Roost's, Outrage's lock, Hyper Beam's recharge, a secondary's confusion,
      -- Salt Cure's, Psychic Noise's, the binding moves', the protect family's, ...) or whose own handler adds the volatile of its @condition@ block (Chilly Reception, the
      -- charge moves, Counter, Mirror Coat, Fling, ...) is supported when that condition is (every handler the export lists for it has a body). One check replaces the
      -- hand checks of slices 7a to 9h; the messages are the same.
      usedEffects = mrOnHit rule ++ mrSelf rule ++ concatMap secTarget (mrSecondaries rule)
      neededConds =
        [ vrCond r
        | r <- volatileRows
        , maybe True (== ident) (vrMove r)
        , case vrEffect r of
            Nothing -> vrMove r == Just ident
            Just e -> e `elem` usedEffects
        ]
      unsupportedNeeded = [(k, cn) | k <- neededConds, Just c <- [condByName k], let cn = conds V.! fromEnum c, not (cnSupported cn)]
      -- slice 9d: a move that locks its user (Outrage), makes it recharge (Hyper Beam) or charges (the two-turn moves) is supported when the
      -- conditions it adds are
      twoturn = conds V.! fromEnum CTwoTurnMove
      rejected = case rejected0 of
        Nothing | ((k, cn) : _) <- unsupportedNeeded -> Just ("condition " <> k <> " is not supported: " <> fromMaybe "" (cnReject cn))
        Nothing | ident `elem` ["meteorbeam", "solarbeam", "solarblade", "phantomforce", "shadowforce", "skyattack" {- slice 10k -}
                               -- slice 10f
                               , "bounce", "dig", "dive", "fly", "freezeshock", "iceburn", "electroshot"]
                , (cn : _) <- [cn | cn <- twoturn : [conds V.! fromEnum c | Just c <- [condByName ident]], not (cnSupported cn)] ->
                  Just ("condition twoturnmove or " <> ident <> " is not supported: " <> fromMaybe "" (cnReject cn))
        -- slice 9e: Future Sight's onTry adds the futuremove slot condition, so the move is supported when the condition is
        Nothing | ident `elem` ["futuresight", "doomdesire"], Left why <- condLookup "futuremove" -> Just why
        -- slice 7a: a move that adds its own volatile (the protect family) also adds stall, so both conditions must be supported
        Nothing | EOwnVolatile `elem` mrOnHit rule, any ((== ident) . condName) [minBound .. maxBound :: CondId]
                , cn <- conds V.! fromEnum CStall, not (cnSupported cn) ->
                  Just ("condition stall is not supported: " <> fromMaybe "" (cnReject cn))
        _ -> rejected0
      supported = isNothing rejected && executable rule
  pure (MoveData ident ty (cat == "Physical") (cat == "Status") bp acc prio crit pp noBoost (truthyField "struggleRecoil" v) rule rejected supported effect (mrSelfSwitch rule) False (mrIgnoreAbility rule) False False False False (-1)
    -- slice 9f
    1 []
    -- slice 9h
    (-1)
    -- slice 9j
    0
    -- slice 10 base
    [] (-1) (-1) (-1) (-1) False
    -- slice 10e
    0
    -- slice 10i
    False
    -- slice 10z
    (-1) False
    -- speed pass 1c (set by loadDex)
    (-1))

natureOf :: Value -> Either String NatureData
natureOf v = do
  p <- field "plus" v
  m <- field "minus" v
  pure (NatureData (statIx p) (statIx m))
  where
    statIx (String s) = fromMaybe (-1) (lookup s (zip ["atk", "def", "spa", "spd", "spe"] [0 ..]))
    statIx _ = -1

-- | Ids of the moves the slice supports.
supportedMoves :: Dex -> [T.Text]
supportedMoves dx = [mvId m | m <- V.toList (dxMoves dx), mvSupported m]

-- | Ids of the species 'Engine.Team.parseTeam' accepts.
supportedSpecies :: Dex -> [T.Text]
supportedSpecies dx = [spId s | s <- V.toList (dxSpecies dx), spSupported s]

-- | JavaScript truthiness of an exported value.
truthy :: Value -> Bool
truthy Null = False
truthy (Bool b) = b
truthy (Number n) = n /= 0
truthy (String t) = not (T.null t)
truthy _ = True

truthyField :: T.Text -> Value -> Bool
truthyField k (Object o) = maybe False truthy (KM.lookup (K.fromText k) o)
truthyField _ _ = False

-- | A stat key of @boosts@.
boostStatOf :: T.Text -> Either String BoostStat
boostStatOf k = case k of
  "atk" -> Right BAtk
  "def" -> Right BDef
  "spa" -> Right BSpa
  "spd" -> Right BSpd
  "spe" -> Right BSpe
  "accuracy" -> Right BAccuracy
  "evasion" -> Right BEvasion
  _ -> Left ("boost stat " ++ T.unpack k)
