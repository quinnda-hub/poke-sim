{-# LANGUAGE DeriveGeneric #-}
-- | The typed battle protocol (view slice; design: local/briefs/view-slice.md, decisions 1 and 2).
--
-- One constructor per protocol line kind that a @gen9ou@ singles battle can produce (sim/battle.ts 'add', 'addMove',
-- 'addSplit', 'hint'; sim/battle-actions.ts; sim/pokemon.ts; data/*.ts), plus the server and room lines that live
-- play carries and the simulator never emits.
--
-- Contract (lead-owned):
--
-- * A message holds no names and no 'Data.Text.Text' that comes from battle state: Pokemon are 'Ident's (player, team
--   index), effects are dex indices or 'CondId's. Names, nicknames and player names come from a 'Engine.View.Roster.Roster'
--   at render and parse time. ('Text' appears only in server lines and free-text lines, whose content is not battle state.)
-- * The engine emits each message once, omniscient: exact HP ('HpExact'), true details. 'Engine.View.Project.project'
--   turns that into a channel's view (sim/battle.ts extractChannelMessages 33-58, sim/pokemon.ts getHealth 2082-2110).
-- * @render roster dex@ gives Showdown's line byte for byte; @parse dex state@ inverts it on every line of a
--   @gen9ou@ singles log. A line of another format or generation may parse to 'MUnknown'; the engine never emits it.
-- * Arguments follow Showdown's positional order; keyword tags ('Tag') follow it too, in a list.
--
-- Showdown writes some things two ways (a move as @Aqua Ring@ or @move: Aqua Ring@, a condition under the name of the move
-- that defines it). The text decides nothing a message needs, so 'Engine.View.Canon' picks one form for each; 'Bare' of
-- the same text is one 'EffectRef', and a 'Details' or preview line collapses the formes Showdown hides.
--
-- Changes from the lead's skeleton (lane A1, each against a Showdown call site):
--
-- * 'MRated' carries the string (@|rated|Tournament match@, battle.ts 1958); 'MPoke' carries the item flag (the third
--   field of @|poke|@, battle.ts 653) and the details are the preview's, which hide formes; 'MTeamPreview' is unchanged.
-- * 'MMove', 'MAnim', 'MMiss', 'MPrepare' use 'MoveTarget' / plain indices where the position is always a move or a Pokemon
--   (@|move|p1a: X|Tackle||[still]@ blanks the target and @|move|...|null|[notarget]@ writes @null@, battle.ts 3182-3198).
-- * @-start@, @-end@, @-activate@, @-fail@, @-block@, @-immune@, @-singleturn@, @-singlemove@, @-prepare@, @cant@ and @-ability@
--   take their arguments after the first as a list of 'EffectName' (they are moves, items, numbers, types or literals:
--   @-activate|X|Skill Swap|||[of] Y@, @-fail|X|unboost|atk|[from] ability: ...@), and all of them take tags.
-- * 'MItem', 'MEndItem' take the item index; 'MFormeChange' takes the @[msg]@ flag of its third field (pokemon.ts 1493-1499).
-- * 'Lit' is completed from the call sites and the fixtures, with the numbered families as constructors; 'Tag' gains the
--   tags with values ('TWisher', 'TAbility', 'TMove' as an index) and the flags the fixtures show.
module Engine.View.Msg
  ( Msg (..)
  , rechargeMoveIx
  , Channel (..)
  , Ident (..)
  , Details (..)
  , Health (..)
  , HpShown (..)
  , EffectName (..)
  , EffectRef (..)
  , Lit (..)
  , Anim (..)
  , Tag (..)
  , MoveTarget (..)
  , Side' (..)
  ) where

import qualified Data.Text as T
import GHC.Generics (Generic)

import Engine.Event (CondId)
import Engine.Rule (BoostStat, StatusId)
import Engine.State (Gender, Player)

-- | A channel of the battle log (sim/battle.ts extractChannelMessages): what the omniscient stream, a spectator and each
-- player are sent.
data Channel = Omniscient | Spectator | ForPlayer !Player
  deriving (Eq, Show, Generic)

-- | A Pokemon as a line names it: @p1a: Name@ when active, @p1: Name@ when not (pokemon.ts toString 552). The team
-- index (the order the team was given in, before team preview) is that of the Pokemon shown, so under Illusion it is the
-- disguise's.
data Ident = Ident
  { idPlayer :: !Player
  , idTeam :: !Int
  , idActive :: !Bool
  }
  deriving (Eq, Show, Generic)

-- | A details string, @Species[, L<n>][, F|M][, shiny][, tera:<Type>]@ (pokemon.ts getUpdatedDetails 557,
-- getFullDetails 565): species index, level, gender, shiny, Tera type index once terastallized.
data Details = Details
  { dSpecies :: !Int
  , dLevel :: !Int
  , dGender :: !Gender
  , dShiny :: !Bool
  , dTera :: !(Maybe Int)
  }
  deriving (Eq, Show, Generic)

-- | How HP is shown on a channel.
data HpShown
  = HpExact !Int !Int -- ^ @hp/maxhp@: the owner's channel, the omniscient one, and what the engine emits (hp above 0)
  | HpPercent !Int -- ^ @N/100@: other channels in gen 7+ (ceiled, 99 below max HP)
  | HpFainted -- ^ @0 fnt@
  deriving (Eq, Show, Generic)

-- | A health string: HP and the major status, if any (@150/300 par@). A fainted Pokemon has none (@0 fnt@).
data Health = Health !HpShown !(Maybe StatusId)
  deriving (Eq, Show, Generic)

-- | What an effect argument refers to.
data EffectRef
  = EMove !Int
  | EAbility !Int
  | EItem !Int
  | ECond !CondId -- ^ a volatile or a status
  | EField !Int -- ^ a weather, terrain, pseudo-weather or side condition (the Dex's field conditions)
  | EType !Int
  | ESpecies !Int
  deriving (Eq, Show, Generic)

-- | An effect argument as written: with its kind prefix (@move: Protect@, @ability: ...@, @item: ...@, @pokemon: ...@,
-- Showdown's @Effect.fullname@), bare (@Protect@, the display name), or a literal Showdown writes as a string
-- (@recoil@, @perish3@, ...).
data EffectName
  = Full !EffectRef
  | Bare !EffectRef
  | Literal !Lit
  | Poke !Ident -- ^ a Pokemon (@-activate|X|ability: Lingering Aroma|p1a: Y|[ability] Water Veil@)
  deriving (Eq, Show, Generic)

-- | The literal strings Showdown writes where an effect goes (closed; completed from the call sites in sim/ and data/ and
-- from the fixtures). The numbered families carry their number.
data Lit
  = LRecoil -- ^ @recoil@ (battle.ts 2265)
  | LRecoilCap -- ^ @Recoil@ (the effect Showdown passes for a move's recoil: @[from] Recoil@)
  | LDrain -- ^ @drain@
  | LStealEat -- ^ @stealeat@ (Bug Bite, Pluck: @[from] stealeat@)
  | LBoost -- ^ @boost@ (@-ability|X|Intimidate|boost@)
  | LUnboost -- ^ @unboost@
  | LHeal -- ^ @heal@ (@-fail|X|heal@)
  | LAsOne -- ^ @As One@ (@-ability|X|As One@)
  | LRecharge -- ^ @recharge@ (@cant|X|recharge@)
  | LNoPp -- ^ @nopp@
  | LTypeChange -- ^ @typechange@
  | LTypeAdd -- ^ @typeadd@
  | LTrapped -- ^ @trapped@
  | LTwoTurnMove -- ^ @twoturnmove@
  | LPartiallyTrapped -- ^ @partiallytrapped@
  | LHealReplacement -- ^ @healreplacement@
  | LStat !BoostStat -- ^ a stat name: @atk@, @def@, @spa@, @spd@, @spe@, @accuracy@, @evasion@
  | LFallen !Int -- ^ @fallen<n>@ (Supreme Overlord)
  | LPerish !Int -- ^ @perish<n>@
  | LStockpile !Int -- ^ @stockpile<n>@
  | LProtosynthesis !BoostStat -- ^ @protosynthesis<stat>@
  | LQuarkDrive !BoostStat -- ^ @quarkdrive<stat>@
  | LTypes ![Maybe Int] -- ^ types joined by @/@ (@Fire/Flying@; @???@ for the unknown type, 'Nothing')
  | LNum !Int -- ^ a number (a PP count, a hit count)
  | LEmpty -- ^ an empty field (@-activate|X|Skill Swap|||[of] Y@)
  | LMoveId !Int -- ^ a move written as its id (@[from] highjumpkick@: the effect id Showdown passes for a crash)
  deriving (Eq, Show, Generic)

-- | The value of an @[anim]@ tag: the move whose animation plays (data/moves.ts 5235, 9775, 16229, 19228).
data Anim
  = AnimFickleBeamAllOut
  | AnimIvyCudgel !Int -- ^ type index
  | AnimShellSideArm !Bool -- ^ physical
  | AnimTeraBlast !Int -- ^ type index
  deriving (Eq, Show, Generic)

-- | Keyword tags, in Showdown's order on the line.
data Tag
  = TFrom !EffectName -- ^ @[from] ...@
  | TOf !Ident -- ^ @[of] p2a: Name@
  | TWisher !Int -- ^ @[wisher] Name@ on a @-heal@ (Wish: the nickname of the Pokemon that used it, one of the healed Pokemon's own team; data/moves.ts 20955): its team index
  | TSilent
  | TStill
  | TMiss
  | TNoTarget
  | TMsg
  | TAnim !Anim
  | TUpkeep
  | TWeaken
  | TDamage
  | TConsumed
  | TEat
  | TMove !Int -- ^ @[move] Bug Bite@ (the move's index)
  | TAbility !Int -- ^ @[ability] Big Pecks@ (the ability's index)
  | TPersistent
  | THeavy
  | TPartiallyTrapped
  | TFromItem
  | TFatigue
  | TSource
  | TPremajor
  | TWeak
  | TOhko
  | TBroken
  | TForme
  | TFail
  | TInterrupt
  deriving (Eq, Show, Generic)

-- | A side as a line names it: @p1: Name@ with the player's name (side.ts toString).
newtype Side' = Side' Player
  deriving (Eq, Show, Generic)

-- | The target field of a @|move|@ or @|-anim|@ line.
data MoveTarget
  = TgtIdent !Ident
  | TgtNone -- ^ blank: a move with @[still]@ hides its target
  | TgtNull -- ^ the word @null@ (a move with no target)
  deriving (Eq, Show, Generic)

-- | The move index of the recharge placeholder (Showdown's @recharge@, which no dex entry holds): the engine runs it on a recharge turn, and a Dancer that ended the
-- recharge makes it a @|move|@ line. It renders as @recharge@ and parses back to this. It is the only negative move index of a message. (The engine's own pseudo-move
-- @confused@, the typeless hit of a confused Pokemon, has the same -1 as its index, but it is never the move of a message: the damage line says @[from] confusion@.)
rechargeMoveIx :: Int
rechargeMoveIx = -1

-- | One protocol line. Constructor names follow the line kind; arguments are positional as in Showdown.
data Msg
  = -- header, preview and frame (sim/battle.ts)
    MBlank -- ^ an empty line (@add('')@: @|@)
  | MTime !Int -- ^ @|t:|N@
  | MGameType -- ^ @|gametype|singles@
  | MPlayer !Player -- ^ @|player|p1|Name|avatar|rating@ (the strings are the roster's)
  | MTeamSize !Player !Int
  | MGen !Int
  | MTier -- ^ @|tier|[Gen 9] OU@ (the format's name)
  | MRated !T.Text -- ^ @|rated|@ and the rated string (empty, or e.g. @Tournament match@)
  | MRule !Int -- ^ the format's n-th rule line (the rulesets' onBegin)
  | MClearPoke
  | MPoke !Player !Details !Bool -- ^ @|poke|p1|Species, L50, M|@ (the trailing field is @item@ or empty); the details are the preview's
  | MTeamPreview !(Maybe Int)
  | MStart
  | MTurn !Int
  | MUpkeep
  | MWin !Player -- ^ @|win|Name@ (the player's name, the roster's)
  | MTie
  | -- switching and identity
    MSwitch !Ident !Details !Health ![Tag]
  | MDrag !Ident !Details !Health ![Tag]
  | MReplace !Ident !Details
  | MDetailsChange !Ident !Details ![Tag]
  | MFormeChange !Ident !Int !Bool ![Tag] -- ^ species index; whether the third field is @[msg]@
  | MTransform !Ident !Ident ![Tag]
  | MTerastallize !Ident !Int -- ^ type index
  | -- moves
    MMove !Ident !Int !MoveTarget ![Tag] -- ^ the move's index: a dex index, or 'rechargeMoveIx' (-1), the recharge placeholder of a recharge turn that a Dancer ended; a reader must not index a name table with it unchecked
  | MAnim !Ident !Int !MoveTarget ![Tag]
  | MCant !Ident ![EffectName] ![Tag] -- ^ the reason, then the move it stops, if any
  | MPrepare !Ident ![EffectName] ![Tag]
  | MMustRecharge !Ident
  | MMiss !Ident !(Maybe Ident)
  | MFail !Ident ![EffectName] ![Tag]
  | MImmune !Ident ![EffectName] ![Tag]
  | MBlock !Ident ![EffectName] ![Tag]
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
  | MStart' !Ident ![EffectName] ![Tag] -- ^ @-start@: the effect, then its extra arguments
  | MEnd !Ident ![EffectName] ![Tag]
  | MActivate !(Maybe Ident) ![EffectName] ![Tag]
  | MSingleTurn !Ident ![EffectName] ![Tag]
  | MSingleMove !Ident ![EffectName] ![Tag]
  | MSideStart !Side' !EffectName ![Tag]
  | MSideEnd !Side' !EffectName ![Tag]
  | MSwapSideConditions
  | MFieldStart !EffectName ![Tag]
  | MFieldEnd !EffectName ![Tag]
  | MFieldActivate !EffectName ![Tag]
  | MWeather !(Maybe EffectName) ![Tag] -- ^ @none@ when it ends
  | -- items and abilities
    MItem !Ident !Int ![Tag]
  | MEndItem !Ident !Int ![Tag]
  | MAbility !Ident ![EffectName] ![Tag]
  | MEndAbility !Ident ![Tag]
  | -- text
    MHint !T.Text
  | MHintTo !Player !T.Text -- ^ a hint for one side (@battle.hint(text, false, side)@, sim/battle.ts 3132-3134: @addSplit(side, ['-hint', hint])@ with no shared form): the side's channel and the omniscient one read it as @|-hint|@, the others no line. Never parsed: a channel's @|-hint|@ is an 'MHint' (so a parsed omniscient log has 'MHint' where the engine had 'MHintTo', and projecting that log to another channel keeps the line; project the engine's own messages)
  | MMessage !T.Text
  | MBerryCycling !(Maybe Player) -- ^ the Endless Battle Clause's berry-cycling @-message@ (sim/battle.ts 1912, 1916): the loser's team (named by the roster), or each side's
  | -- server and room lines: parsed and rendered; the engine emits only the turn limit's @|message|@ and @|bigerror|@ lines (as 'MServer', sim/battle.ts 1857, 1863-1870)
    MInactive !T.Text
  | MInactiveOff !T.Text
  | MServer !T.Text ![T.Text] -- ^ another server or room line (@|c|@, @|j|@, @|l|@, @|raw|@, @|html|@, ...): kind and fields
  | MUnknown !T.Text -- ^ a line of another format or generation; never emitted
  deriving (Eq, Show, Generic)
