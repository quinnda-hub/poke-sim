-- | The protocol view of a battle (view slice): typed battle log lines, rendered to Showdown's text and parsed back, and
-- each channel's view of an omniscient stream. The public 'Engine' module re-exports this under names that do not clash with
-- the engine's own (@render@, @parse@ and @project@ are the functions of "Engine.View.Render", "Engine.View.Parse" and
-- "Engine.View.Project").
module Engine.View
  ( renderMsg
  , parseMsg
  , projectChannel
  , canonicalMsg
  ) where

import qualified Data.Text as T

import Engine.Dex (Dex)
import Engine.View.Canon (canonMsg)
import Engine.View.Msg (Channel, Msg)
import Engine.View.Parse (ParseError, ParseState, parse)
import Engine.View.Project (project)
import Engine.View.Render (render)
import Engine.View.Roster (Roster)

-- | A message as Showdown's line, byte for byte.
renderMsg :: Roster -> Dex -> Msg -> T.Text
renderMsg = render

-- | A line as a typed message, with the parse state carried to the next line.
parseMsg :: Dex -> ParseState -> T.Text -> Either ParseError (Msg, ParseState)
parseMsg = parse

-- | A channel's view of omniscient messages (exact HP to the owner, a percentage to everyone else).
projectChannel :: Channel -> [Msg] -> [Msg]
projectChannel = project

-- | A message in the one form that its text parses back to.
canonicalMsg :: Dex -> Msg -> Msg
canonicalMsg = canonMsg
