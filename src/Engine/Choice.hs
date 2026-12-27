-- | Player choices, requests and legality (Showdown sim/side.ts and sim/pokemon.ts request data).
module Engine.Choice
  ( Choice (..)
  , renderChoice
  , Request (..)
  , RequestKind (..)
  , Winner (..)
  , StepError (..)
  , Rejection (..)
  , ChoiceError (..)
  , isLegal
  , request
  , legalChoices
  , mustStruggle
  , hardLocked
  ) where

import Data.Bits (testBit)
import Data.List (sort)
import qualified Data.Vector.Strict as SV
import qualified Data.Vector.Unboxed as U

import Engine.Event (lockVolatiles)
import Engine.State

-- | A choice for one side.
data Choice
  = -- | Team preview order, 1-based original positions (@team 526314@).
    Team [Int]
  | -- | @move N@, 1-based slot.
    Move !Int
  | -- | @move N terastallize@ (side.ts 1268-1287): the move, and Terastallization before it.
    MoveTera !Int
  | -- | @switch N@, 1-based slot.
    Switch !Int
  | -- | @testfight@ (side.ts 1224-1227: read as @move testfight@, 719-729): the client's probe of a Pokemon whose request says @maybeLocked@. It is no choice of the battle: it is
    -- offered by 'Engine.Request.offeredChoices' exactly when the request says @maybeLocked@, is never in 'legalChoices', and 'Engine.Turn.step' answers it with a 'Rejection'
    -- without an error line (and an updated request that no longer says @maybeLocked@).
    TestFight
  deriving (Eq, Show)

-- | Showdown's choice string.
renderChoice :: Choice -> String
renderChoice (Team xs) = "team " ++ concatMap show xs
renderChoice (Move n) = "move " ++ show n
renderChoice (MoveTera n) = "move " ++ show n ++ " terastallize"
renderChoice (Switch n) = "switch " ++ show n
renderChoice TestFight = "testfight"

-- | What a request asks for.
data RequestKind = TeamPreview | MoveRequest | SwitchRequest
  deriving (Eq, Show)

-- | The result of a finished battle.
data Winner = Winner !Player | Tie
  deriving (Eq, Show)

-- | Why 'Engine.step' rejected its input (nothing was drawn or changed).
data StepError
  = -- | The battle is already over.
    BattleFinished
  | -- | A side that must choose gave no choice; or its move of the turn is still to come and not known (a battle from 'Engine.Suppose.supposeTeam' before 'Engine.Suppose.queueMove', or one built from a
    -- description that says that a move is pending).
    MissingChoice !Player
  | -- | A side gave a choice that is not legal.
    IllegalChoice !Player Choice
  | -- | A side that is not being asked gave a choice.
    UnexpectedChoice !Player Choice
  | -- | A side gave a choice that its request offers but Showdown does not accept (a switch out of a trap the request hides, a move that Imprison disables
    -- behind a request that shows it enabled, @testfight@). Nothing was drawn or emitted; the battle in the 'Rejection' differs only in that side's request, as
    -- Showdown's @updateRequestForPokemon@ leaves it, and the side chooses again.
    ChoiceRejected Rejection
  deriving (Eq, Show)

-- | An offered choice that was not accepted (side.ts @emitChoiceError@ with an update, 529-539, and the @testfight@ path, 719-729).
data Rejection = Rejection
  { rejPlayer :: !Player
  , rejChoice :: !Choice
  , rejError :: !(Maybe ChoiceError)
  -- ^ The @|error|@ line, sent to that player only; 'Nothing' for @testfight@, which answers with the request alone.
  , rejBattle :: Battle
  -- ^ The battle after the rejection: the same but for the player's request ('Engine.State.reqUpdated').
  }
  deriving (Eq, Show)

-- | What an @|error|[Unavailable choice] ...@ line says (names are the roster's: 'Engine.Request.renderChoiceError').
data ChoiceError
  = -- | @Can't switch: The active Pokémon is trapped@ (side.ts 996-1004).
    TrappedSwitch
  | -- | @Can't move: <name>'s <move> is disabled@ (side.ts 740-770): the Pokemon (its team index) and the move (its dex index).
    DisabledMove !Int !Int
  deriving (Eq, Show)

-- | The current decision point.
data Request
  = -- | The kind, and whether player 1 / player 2 must choose.
    Awaiting RequestKind !Bool !Bool
  | Finished !Winner
  deriving (Eq, Show)

-- | The current request (Showdown @requestState@ plus which sides received a non-wait request).
request :: Battle -> Request
request b = case bResult b of
  Won p -> Finished (Winner p)
  Tied -> Finished Tie
  Ongoing -> case bRequest b of
    ReqTeamPreview -> Awaiting TeamPreview True True
    ReqMove -> Awaiting MoveRequest True True
    ReqSwitch -> Awaiting SwitchRequest (flagged P1) (flagged P2)
    -- not reachable while ongoing: every stopping point makes a request
    ReqNone -> Awaiting MoveRequest False False
  where
    flagged p = sLeft (sideOf p b) > 0 && switchPending (sideOf p b)
    switchPending s = case slotMon s 0 of
      Just m -> monSwitchFlag m /= NoSwitch
      Nothing -> False

-- | Whether the active Pokemon has no usable move and must use Struggle (@getMoves@ returns no move when every
-- slot is disabled, or out of PP, which counts as disabled).
mustStruggle :: Battle -> Player -> Bool
mustStruggle b p = not (any usable (monMoves (activeMon p b)))
  where usable ms = msPP ms > 0 && not (msDisabled ms)

-- | Whether the active Pokemon is hard-locked into its move (@getLockedMove()@ is not null, pokemon.ts 965-968), as @getMoveRequestData@ reads
-- it (1105-1109). @LockMove@'s listeners are the volatiles @lockedmove@ (Outrage), @twoturnmove@ (the charge moves) and @mustrecharge@ (Hyper
-- Beam), and nothing else on the whitelist locks, so this is whether the Pokemon holds one of them. 'legalChoices' is a pure function of the
-- battle and has no 'Engine.Dex.Dex' to run the event with; 'Engine.Turn.step' runs the event itself ('Engine.Dispatch.getLockedMove') when it
-- queues a choice and when the move runs, and that skips the event for a Pokemon that holds none ('Engine.Event.lockVolatiles'; a property checks
-- that nothing else listens).
hardLocked :: Mon -> Bool
hardLocked m = SV.any (\(Volatile i _) -> i `elem` locks) (monVolatiles m)
  where
    locks = map fromEnum lockVolatiles

-- | Whether a choice is legal for a side now: in 'legalChoices', or, at team preview, any permutation of
-- 1..n (Showdown accepts any order; 'legalChoices' lists only the n lead choices).
isLegal :: Battle -> Player -> Choice -> Bool
isLegal b p c = case (request b, c) of
  (Awaiting TeamPreview _ _, Team xs) -> sort xs == [1 .. SV.length (sMons (sideOf p b))]
  _ -> c `elem` legalChoices b p

-- | Legal choices in Showdown's order: moves with PP (or the single Struggle choice), each followed by its Tera variant while
-- the side can still Terastallize, then switches.
-- At team preview: the n lead choices, each listing the chosen lead first and the rest ascending.
legalChoices :: Battle -> Player -> [Choice]
legalChoices b p = case request b of
  Finished _ -> []
  Awaiting TeamPreview _ _ ->
    let n = SV.length (sMons s) in [Team (k : [i | i <- [1 .. n], i /= k]) | k <- [1 .. n]]
  Awaiting MoveRequest _ _ -> moves ++ [sw | not (trapped || monTrapped am), sw <- switches]
  Awaiting SwitchRequest a1 a2 -> if asked a1 a2 then (if reviving then revives else switches) else []
  where
    s = sideOf p b
    am = activeMon p b
    -- getMoveRequestData (pokemon.ts 1104-1170) with record.js's @legalChoices@: a hard-locked Pokemon (the lock sets @trapped@, 1107-1109) is
    -- offered its one move, @move 1@, with no Tera (1167: the request carries @canTerastallize@ only without a locked move); `if (!active.trapped)`
    -- gates the switches, which a forced-switch request does not ask (no @trapped@ there). Struggle is the same path's last case: `!moves.length` makes
    -- `lockedMove = 'struggle'` (1133-1139), so it has no Tera either, and no @trapped@.
    trapped = hardLocked am
    asked a1 a2 = if p == P1 then a1 else a2
    -- each move's Tera variant follows it while `canTerastallize` holds (pokemon.ts getMoveRequestData 1167-1168: the request
    -- carries it only without a locked move; battle-actions.ts 2004-2006: not once a member of the side has Terastallized).
    -- A Pokemon that must Struggle has no Tera choice: getMoveRequestData sets `lockedMove = 'struggle'` (pokemon.ts 1133-1139),
    -- which skips the `canTerastallize` line, so the recorded list is `move 1` alone.
    -- (slice 10x: a Pokemon that transformed into Ogerpon or Terapagos has `canTerastallize === false`, pokemon.ts 1397-1399)
    withTera i = if sTeraUsed s || monNoTera am then [Move i] else [Move i, MoveTera i]
    -- slice 10x. The request's move list (pokemon.ts 1034-1059, `getMoves(lockedMove, restrictData)` with the last active Pokemon, which a singles Pokemon always is): a slot with no PP
    -- or a visible disable is disabled; Imprison's hidden disable shows as enabled; no enabled slot makes the request Struggle's (`move 1`). The Pokemon's own `getMoves()` in
    -- `chooseMove` (side.ts 689) counts the hidden ones disabled: with no enabled slot there, every `move N` of the request is Struggle (side.ts 719-728), which record.js lists.
    requestShows i ms = msPP ms > 0 && (not (msDisabled ms) || testBit (monHiddenDisabled am) (i - 1))
    slots = monMoves am
    moves
      | trapped = [Move 1]
      | not (SV.ifoldl' (\r i ms -> r || requestShows (i + 1) ms) False slots) = [Move 1]
      | not (SV.any (\ms -> msPP ms > 0 && not (msDisabled ms)) slots) = concat [withTera i | i <- [1 .. SV.length slots]] -- 'mustStruggle'
      | otherwise = SV.ifoldr (\i ms rest -> if msPP ms > 0 && not (msDisabled ms) then withTera (i + 1) ++ rest else rest) [] slots
    -- slice 10x. side.ts 943-945, 976-987 (`chooseSwitch` while the slot holds the `revivalblessing` condition): the choice is a fainted member of the side, not a
    -- live one, in slot order; the condition is the flag 'SwitchRevive' (State.hs)
    reviving = monSwitchFlag am == SwitchRevive
    revives =
      [ Switch (i + 1)
      | i <- [0 .. U.length (sSlots s) - 1]
      , Just m <- [slotMon s i]
      , monFainted m
      ]
    switches =
      [ Switch (i + 1)
      | i <- [1 .. U.length (sSlots s) - 1]
      , Just m <- [slotMon s i]
      , monHp m > 0
      ]
