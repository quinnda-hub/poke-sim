{-# LANGUAGE OverloadedStrings #-}
-- | What a battle log writes that is not battle state (view slice): each player's name, avatar and rating, and each
-- Pokemon's nickname, indexed by the team order the team was given in. A message holds only team indices; the roster gives
-- the text, at render time and (the other way) at parse time.
--
-- A roster is complete for the engine's own output (built from the two teams and the players' info), and is learned from
-- the log for a player whose team is not known (the opponent in live play): 'Engine.View.Parse' fills it from the team
-- preview's @|poke|@ lines and the nicknames of the first switch-ins.
module Engine.View.Roster
  ( PlayerInfo (..)
  , MonInfo (..)
  , SideRoster (..)
  , Roster (..)
  , sideOf
  , modifySide
  , emptyRoster
  , mkRoster
  , mkSideRoster
  , monName
  ) where

import qualified Data.Text as T
import qualified Data.Vector as V

import Engine.Dex (Dex)
import Engine.Format (Format, gen9ou)
import Engine.State (Player (..))
import Engine.Team (SetSpec (ssName, ssSpecies), Team, teamSets)
import Engine.View.Names (previewSpecies)

-- | A player as the @|player|@ line gives it (the rating is the text of the line: empty or a number).
data PlayerInfo = PlayerInfo
  { piName :: !T.Text
  , piAvatar :: !T.Text
  , piRating :: !T.Text
  }
  deriving (Eq, Show)

-- | One Pokemon of a team: its nickname once known, and its species as the team preview shows it (the formes Showdown
-- hides collapsed: 'Engine.View.Names.previewSpecies'), used to bind a nickname to the entry at its first switch-in.
data MonInfo = MonInfo
  { miName :: !(Maybe T.Text)
  , miSpecies :: !Int
  }
  deriving (Eq, Show)

-- | One player's part of the roster. 'srKnown' is true when the team is given (its @|poke|@ lines add nothing).
data SideRoster = SideRoster
  { srInfo :: !PlayerInfo
  , srMons :: !(V.Vector MonInfo)
  , srKnown :: !Bool
  }
  deriving (Eq, Show)

data Roster = Roster
  { rFormat :: !Format
  , rP1 :: !SideRoster
  , rP2 :: !SideRoster
  }
  deriving (Eq, Show)

sideOf :: Player -> Roster -> SideRoster
sideOf P1 = rP1
sideOf P2 = rP2

modifySide :: Player -> (SideRoster -> SideRoster) -> Roster -> Roster
modifySide P1 f r = r {rP1 = f (rP1 r)}
modifySide P2 f r = r {rP2 = f (rP2 r)}

-- | Nothing known: what a live log starts from.
emptyRoster :: Roster
emptyRoster = Roster gen9ou side side
  where
    side = SideRoster (PlayerInfo "" "" "") V.empty False

-- | The nickname of a Pokemon, if known.
monName :: Roster -> Player -> Int -> Maybe T.Text
monName r p i = srMons (sideOf p r) V.!? i >>= miName

-- | The roster of two players whose teams are known.
mkRoster :: Dex -> Format -> (PlayerInfo, Team) -> (PlayerInfo, Team) -> Roster
mkRoster dx fmt (i1, t1) (i2, t2) = Roster fmt (mkSideRoster dx i1 t1) (mkSideRoster dx i2 t2)

-- | One player's part of the roster, for a team that is known.
mkSideRoster :: Dex -> PlayerInfo -> Team -> SideRoster
mkSideRoster dx info t = SideRoster info (V.fromList [MonInfo (Just (ssName s)) (previewSpecies dx (ssSpecies s)) | s <- teamSets t]) True
