-- | Public API of the pure battle engine for Gen 9 OU singles, and the only module the package exposes.
-- Every other module (@Engine.*@) is in the private @internal@ library, which the package's own tests, benchmark
-- and tools use and nothing outside the package can import. 'Dex', 'Team', 'Format' and 'Battle' are abstract.
--
-- Typical use: 'loadDex', build two 'Team's ('parseTeam'), 'newBattle' (ends at team preview),
-- then repeatedly ask 'request' / 'legalChoices' and apply choices with 'step'.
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
  , isLegal
  , newBattle
  , request
  , legalChoices
  , mustStruggle
  , step
    -- * Chance
  , MonadChance (..)
  , Sample
  , runSample
  ) where

import Engine.Chance (MonadChance (..), Sample, runSample)
import Engine.Choice
import Engine.Dex (Dex, loadDex)
import Engine.Format (Format, gen9ou)
import Engine.State (Battle, Gender (..), Player (..))
import Engine.Team (Team, parseTeam)
import Engine.Turn (newBattle, step)
