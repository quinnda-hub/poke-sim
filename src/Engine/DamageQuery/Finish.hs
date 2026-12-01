-- | The one place where "Engine.DamageQuery" runs the engine's turn loop (to finish the turn of a switch request, a slow pivot's residual phase included).
--
-- It is a module of its own, and the function is not inlined and has no unfolding that could be specialised, so that the whole turn loop is not compiled once more for the query's chance monad:
-- that would change how the functions the query's hit shares with it are compiled, and the damage query's allocation with it. The loop runs through the monad's dictionary here, which
-- only the rare state of a slow pivot's request pays for.
module Engine.DamageQuery.Finish (finishTurn) where

import Engine.Dex (Dex)
import Engine.Log (MonadEngine)
import Engine.Monad (Eng)
import Engine.State (Action)
import Engine.Turn (commitSwitches)

-- | The steps of @commitChoices@ for these actions: refresh the speeds, queue the resolved, sorted actions, run the turn loop (which ends with the end of turn when the queue empties).
{-# NOINLINE finishTurn #-}
finishTurn :: MonadEngine m => Dex -> [Action] -> Eng m ()
finishTurn = commitSwitches
