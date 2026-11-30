-- | The typed battle protocol (view slice; design: local/briefs/view-slice.md, decisions 1 and 2).
--
-- One constructor per protocol line kind that a @gen9ou@ singles battle can produce (sim/battle.ts 'add', 'addMove',
-- 'addSplit', 'hint'; sim/battle-actions.ts; sim/pokemon.ts; data/*.ts), plus the server and room lines that live
-- play carries and the simulator never emits.
--
-- Contract (lead-owned):
--
-- * A message holds no names and no 'Data.Text.Text' that comes from battle state: Pokemon are 'Ident's (player, team
--   index), effects are dex indices or 'CondId's. Names, nicknames and player names come from a 'Roster' at render and
--   parse time. ('Text' appears only in server lines and free-text lines, whose content is not battle state.)
-- * The engine emits each message once, omniscient: exact HP ('HpExact'), true details. 'Engine.View.project' turns
--   that into a channel's view (sim/battle.ts extractChannelMessages 33-58, sim/pokemon.ts getHealth 2082-2110).
-- * @render roster dex@ gives Showdown's line byte for byte; @parse roster dex@ inverts it on every line of a
--   @gen9ou@ singles log. A line of another format or generation may parse to 'MUnknown'; the engine never emits it.
-- * Arguments follow Showdown's positional order; keyword tags ('Tag') follow it too, in a list.
--
-- This file is the skeleton the lead commits before wave 1. Lane A1 verifies every constructor against the Showdown
-- call sites, completes the closed enums ('Lit', 'Tag'), and may change an argument's shape where Showdown's lines
-- need it; each such change is listed in its report.
module Engine.View.Msg
  ( Msg (..)
  , Ident (..)
  , Details (..)
  , Health (..)
  , HpShown (..)
  , EffectName (..)
  , EffectRef (..)
  , Lit (..)
  , Tag (..)
  , Side' (..)
  ) where

import qualified Data.Text as T

import Engine.Event (CondId)
import Engine.Rule (BoostStat, StatusId)
import Engine.State (Gender, Player)

-- | A Pokemon as a line names it: @p1a: Name@ when active, @p1: Name@ when not (pokemon.ts toString 552). The team
-- index is that of the Pokemon shown, so under Illusion it is the disguise's.
data Ident = Ident
  { idPlayer :: !Player
  , idTeam :: !Int
  , idActive :: !Bool
  }
  deriving (Eq, Show)

-- | A details string, @Species[, L<n>][, F|M][, shiny][, tera:<Type>]@ (pokemon.ts getUpdatedDetails 557,
-- getFullDetails 565): species index, level, gender, shiny, Tera type index once terastallized.
data Details = Details
  { dSpecies :: !Int
  , dLevel :: !Int
  , dGender :: !Gender
  , dShiny :: !Bool
  , dTera :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | How HP is shown on a channel.
data HpShown
  = HpExact !Int !Int -- ^ @hp/maxhp@: the owner's channel, the omniscient one, and what the engine emits
  | HpPercent !Int -- ^ @N/100@: other channels in gen 7+ (ceiled, 99 below max HP)
  | HpFainted -- ^ @0 fnt@
  deriving (Eq, Show)

-- | A health string: HP and the major status, if any (@150/300 par@).
data Health = Health !HpShown !(Maybe StatusId)
  deriving (Eq, Show)

-- | What an effect argument refers to.
data EffectRef
  = EMove !Int
  | EAbility !Int
  | EItem !Int
  | ECond !CondId -- ^ a volatile, side or slot condition, or a status
  | EField !Int -- ^ a weather, terrain or pseudo-weather (the Dex's field conditions)
  | EType !Int
  | ESpecies !Int
  deriving (Eq, Show)

-- | An effect argument as written: with its kind prefix (@move: Protect@, Showdown's @Effect.fullname@), bare
-- (@Protect@, the display name), or a literal Showdown writes as a string (@recoil@, @confusion@, ...).
data EffectName
  = Full !EffectRef
  | Bare !EffectRef
  | Literal !Lit
  deriving (Eq, Show)

-- | The literal strings Showdown writes where an effect goes (closed; A1 completes it from the call sites).
data Lit
  = LRecoil
  | LConfusion
  | LDrain
  deriving (Eq, Show)

-- | Keyword tags, in Showdown's order on the line (A1 completes the set from the inventory).
data Tag
  = TFrom !EffectName -- ^ @[from] ...@
  | TOf !Ident -- ^ @[of] p2a: Name@
  | TSilent
  | TStill
  | TMiss
  | TNoTarget
  | TMsg
  | TAnim !EffectName
  | TUpkeep
  | TWeaken
  | TDamage
  | TConsumed
  | TEat
  | TMove !EffectName
  | TPersistent
  | THeavy
  | TSpread
  | TAbility
  | TPartiallyTrapped
  | TFromItem
  deriving (Eq, Show)

-- | A side as a line names it (@p1@ / @p1: Name@ in side conditions).
newtype Side' = Side' Player
  deriving (Eq, Show)

-- | One protocol line. Constructor names follow the line kind; arguments are positional as in Showdown.
data Msg
  = -- header, preview and frame (sim/battle.ts)
    MBlank -- ^ an empty line (@add('')@)
  | MTime !Int -- ^ @|t:|N@
  | MGameType -- ^ @|gametype|singles@
  | MPlayer !Player -- ^ @|player|p1|Name|avatar|rating@ (the strings are the roster's)
  | MTeamSize !Player !Int
  | MGen !Int
  | MTier -- ^ @|tier|[Gen 9] OU@ (the format's name)
  | MRated
  | MRule !Int -- ^ the format's n-th rule line (the rulesets' onBegin)
  | MClearPoke
  | MPoke !Player !Details
  | MTeamPreview !(Maybe Int)
  | MStart
  | MTurn !Int
  | MUpkeep
  | MWin !Player
  | MTie
  | -- switching and identity
    MSwitch !Ident !Details !Health ![Tag]
  | MDrag !Ident !Details !Health ![Tag]
  | MReplace !Ident !Details
  | MDetailsChange !Ident !Details ![Tag]
  | MFormeChange !Ident !Int ![Tag] -- ^ species index
  | MTransform !Ident !Ident ![Tag]
  | MTerastallize !Ident !Int -- ^ type index
  | -- moves
    MMove !Ident !EffectName !(Maybe Ident) ![Tag]
  | MAnim !Ident !EffectName !(Maybe Ident) ![Tag]
  | MCant !Ident !EffectName !(Maybe EffectName)
  | MPrepare !Ident !EffectName !(Maybe Ident)
  | MMustRecharge !Ident
  | MMiss !Ident !(Maybe Ident) ![Tag]
  | MFail !Ident !(Maybe EffectName) ![Tag]
  | MImmune !Ident ![Tag]
  | MBlock !Ident !EffectName ![Tag]
  | MCrit !Ident
  | MSuperEffective !Ident
  | MResisted !Ident
  | MHitCount !Ident !Int
  | MOhko
  | MNothing
  | -- HP
    MDamage !Ident !Health ![Tag]
  | MHeal !Ident !Health ![Tag]
  | MSetHp !Ident !Health ![Tag]
  | MFaint !Ident
  | -- stages
    MBoost !Ident !BoostStat !Int ![Tag]
  | MUnboost !Ident !BoostStat !Int ![Tag]
  | MSetBoost !Ident !BoostStat !Int ![Tag]
  | MSwapBoost !Ident !Ident ![BoostStat] ![Tag]
  | MCopyBoost !Ident !Ident ![Tag]
  | MClearBoost !Ident ![Tag]
  | MClearAllBoost ![Tag]
  | MClearPositiveBoost !Ident !Ident !EffectName
  | MClearNegativeBoost !Ident ![Tag]
  | MInvertBoost !Ident ![Tag]
  | -- statuses and conditions
    MStatus !Ident !StatusId ![Tag]
  | MCureStatus !Ident !StatusId ![Tag]
  | MStart' !Ident !EffectName ![EffectName] ![Tag] -- ^ @-start@ (extra positional arguments in the list)
  | MEnd !Ident !EffectName ![EffectName] ![Tag]
  | MActivate !(Maybe Ident) !EffectName ![EffectName] ![Tag]
  | MSingleTurn !Ident !EffectName ![Tag]
  | MSingleMove !Ident !EffectName ![Tag]
  | MSideStart !Side' !EffectName ![Tag]
  | MSideEnd !Side' !EffectName ![Tag]
  | MSwapSideConditions
  | MFieldStart !EffectName ![Tag]
  | MFieldEnd !EffectName ![Tag]
  | MFieldActivate !EffectName ![Tag]
  | MWeather !(Maybe EffectName) ![Tag] -- ^ @none@ when it ends
  | -- items and abilities
    MItem !Ident !EffectName ![Tag]
  | MEndItem !Ident !EffectName ![Tag]
  | MAbility !Ident !EffectName ![Tag]
  | MEndAbility !Ident ![Tag]
  | -- text
    MHint !T.Text
  | MMessage !T.Text
  | -- server and room lines: parsed and rendered, never emitted by the engine
    MInactive !T.Text
  | MInactiveOff !T.Text
  | MServer !T.Text ![T.Text] -- ^ another server or room line (@|c|@, @|j|@, @|l|@, @|raw|@, @|html|@, ...): kind and fields
  | MUnknown !T.Text -- ^ a line of another format or generation; never emitted
  deriving (Eq, Show)
