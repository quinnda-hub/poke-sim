-- | Public API of the pure battle engine for Gen 9 OU singles, and the only module the package exposes.
-- Every other module (@Engine.*@) is in the private @internal@ library, which the package's own tests, benchmark
-- and tools use and nothing outside the package can import. 'Dex', 'Team', 'Format' and 'Battle' are abstract.
--
-- Typical use: 'loadDex', build two 'Team's ('parseTeam'), 'newBattle' (ends at team preview),
-- then repeatedly ask 'request' / 'legalChoices' and apply choices with 'step'. A player who sees only what Showdown sends
-- chooses from 'offeredChoices' ('requestView' dex battle player); 'step' answers an offered choice that Showdown does not accept
-- with 'ChoiceRejected'. 'damageQuery' answers what a move would deal at a decision point, for every damage roll, without a draw and without
-- changing the battle; 'damageBatch' answers many such questions at once, for Pokemon on the field or not and optionally with a side's sets replaced;
-- 'supposeTeam' and the functions beside it give a battle that can be played on as a player who does not know the other side's sets can suppose it: other sets, and what follows from the real ones
-- worked out again from them.
module Engine
  ( -- * Static data
    Dex
  , loadDex
    -- * Formats
  , Format
  , gen9ou
    -- * Teams
  , Team
  , Gender (..)
  , parseTeam
    -- * Battle
  , Battle
  , Player (..)
  , Choice (..)
  , renderChoice
  , Request (..)
  , RequestKind (..)
  , Winner (..)
  , StepError (..)
  , Rejection (..)
  , ChoiceError (..)
  , isLegal
  , newBattle
  , request
  , legalChoices
  , mustStruggle
  , step
    -- * The damage query
  , DamageResult (..)
  , damageQuery
  , DamageCell (..)
  , BatchStatus (..)
  , BatchResult (..)
  , damageBatch
  , damageBatchFits
    -- * A battle as one player can suppose it
  , supposeTeam
  , queuedMoves
  , queuedMove
  , queueMove
  , Lasting (..)
  , setTurnsLeft
    -- * A battle from a view
  , View
  , parseView
  , buildBattle
  , viewTeams
  , steppableRefusal
    -- * The request each player is sent
  , RequestView (..)
  , SideView (..)
  , MonView (..)
  , Stats (..)
  , ActiveView (..)
  , ReqMove (..)
  , ReqDisabled (..)
  , ReqTarget (..)
  , requestView
  , offeredChoices
  , renderRequest
  , renderChoiceError
    -- * Chance
  , MonadChance (..)
  , Sample
  , runSample
    -- * Log
  , MonadLog (..)
  , MonadEngine
  , Logged
  , Clock
  , runLogged
    -- * Protocol view (typed battle log lines)
  , Msg (..)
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
  , Roster (..)
  , SideRoster (..)
  , PlayerInfo (..)
  , MonInfo (..)
  , mkRoster
  , mkSideRoster
  , emptyRoster
  , renderMsg
  , ParseState
  , ParseError (..)
  , newParseState
  , parseMsg
  , projectChannel
  , canonicalMsg
  ) where

import Engine.Chance (MonadChance (..), Sample, runSample)
import Engine.Choice
import Engine.DamageQuery (BatchResult (..), BatchStatus (..), DamageCell (..), DamageResult (..), damageBatch, damageBatchFits, damageQuery)
import Engine.Dex (Dex, loadDex)
import Engine.Format (Format, gen9ou)
import Engine.Request (ActiveView (..), MonView (..), ReqDisabled (..), ReqMove (..), ReqTarget (..), RequestView (..), SideView (..), offeredChoices, renderChoiceError, renderRequest, requestView)
import Engine.Log (Clock, Logged, MonadEngine, MonadLog (..), runLogged)
import Engine.State (Battle, Gender (..), Player (..), Stats (..))
import Engine.Suppose (Lasting (..), queueMove, queuedMove, queuedMoves, setTurnsLeft, supposeTeam)
import Engine.Team (Team, parseTeam)
import Engine.Turn (newBattle, step)
import Engine.World (View, buildBattle, parseView, steppableRefusal, viewTeams)
import Engine.View (canonicalMsg, parseMsg, projectChannel, renderMsg)
import Engine.View.Msg
import Engine.View.Parse (ParseError (..), ParseState, newParseState)
import Engine.View.Roster (MonInfo (..), PlayerInfo (..), Roster (..), SideRoster (..), emptyRoster, mkRoster, mkSideRoster)
