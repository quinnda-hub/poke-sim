{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE PatternSynonyms #-}
-- | The battle log as an effect class, free when unused (view slice, docs/architecture.md section 9).
--
-- 'MonadLog' is a class of its own beside 'MonadChance', which keeps its one method. Engine code takes both through
-- the synonym 'MonadEngine'. The plain interpreters ('Sample', 'Replay') drop every message: their methods are
-- @pure ()@ and @INLINE@, so a specialised playout contains no trace of the calls. 'Logged' wraps a chance monad and
-- keeps the messages, in emission order, for 'runLogged'.
--
-- Besides 'emit' the class has the two edits Showdown makes to the last @|move|@ line (@attrLastMove@, @retargetLastMove@,
-- sim/battle.ts 3182-3205): the line is already in the log when a later event decides to mark it @[still]@ or @[miss]@, so
-- the edit reaches back to it.
--
-- 'Logged' is built like 'Eng' and the chance interpreters: a newtype over a state function whose lambda is marked
-- 'oneShot' by the builder of a pattern synonym, instances written by hand and @INLINE@ throughout (see the comments
-- in "Engine.Monad" and "Engine.Chance").
module Engine.Log
  ( MonadLog (..)
  , MonadEngine
  , Logged
  , Clock
  , runLogged
  ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT)
import qualified Data.Text as T
import GHC.Exts (oneShot)

import Engine.Chance (MonadChance (..), Replay, Sample)
import Engine.View.Msg (Ident, Msg (..), MoveTarget (..), Tag (..))

-- | A monad the engine can write protocol messages to. The engine emits each message once, omniscient
-- ("Engine.View.Msg").
class Monad m => MonadLog m where
  emit :: Msg -> m ()
  -- | Several messages in order (the lines a condition's @onStart@ or @onEnd@ adds, computed from the state by a function that is not free): the plain interpreters drop the list
  -- unevaluated, where @mapM_ emit@ would build it to find that there is nothing to do with it.
  emitMsgs :: [Msg] -> m ()
  emitMsgs = mapM_ emit
  -- | @battle.attrLastMove(...tags)@ (sim/battle.ts 3182-3198): add tags to the last @|move|@ (or @|-anim|@) line emitted, wherever it
  -- is in the log. A @[still]@ blanks the target of a @|move|@ line and drops a @|-anim|@ line (after which the last move line is none:
  -- a later edit does nothing), as Showdown does.
  attrLastMove :: [Tag] -> m ()
  attrLastMove _ = pure ()
  -- | @battle.retargetLastMove(target)@ (sim/battle.ts 3200-3205): the last move line's target becomes this Pokemon.
  retargetLastMove :: Ident -> m ()
  retargetLastMove _ = pure ()
  -- | A decision point has been reached and the battle is about to go on: whatever has been emitted is what the players have been sent, and Showdown
  -- never resends a line (sim/battle.ts @sendUpdates@, 3326-3333), so an edit made later to a move line behind this point (Showdown's @lastMoveLine@ is never
  -- reset, 3176-3205) is not in the stream. 'Logged' stops its search for the last move line here, whatever the scope of the @runLogged@ that holds
  -- the messages. 'Engine.Turn.step' calls it where it commits the choices.
  decisionPoint :: m ()
  decisionPoint = pure ()

-- | What every engine function that draws or may log needs.
type MonadEngine m = (MonadChance m, MonadLog m)

instance MonadLog m => MonadLog (StateT s m) where
  emit msg = lift (emit msg)
  {-# INLINE emit #-}
  emitMsgs msgs = lift (emitMsgs msgs)
  {-# INLINE emitMsgs #-}
  attrLastMove ts = lift (attrLastMove ts)
  {-# INLINE attrLastMove #-}
  retargetLastMove i = lift (retargetLastMove i)
  {-# INLINE retargetLastMove #-}
  decisionPoint = lift decisionPoint
  {-# INLINE decisionPoint #-}

-- | The plain interpreters keep no log.
instance MonadLog Sample where
  emit _ = pure ()
  {-# INLINE emit #-}
  emitMsgs _ = pure ()
  {-# INLINE emitMsgs #-}
  attrLastMove _ = pure ()
  {-# INLINE attrLastMove #-}
  retargetLastMove _ = pure ()
  {-# INLINE retargetLastMove #-}
  decisionPoint = pure ()
  {-# INLINE decisionPoint #-}

instance MonadLog Replay where
  emit _ = pure ()
  {-# INLINE emit #-}
  emitMsgs _ = pure ()
  {-# INLINE emitMsgs #-}
  attrLastMove _ = pure ()
  {-# INLINE attrLastMove #-}
  retargetLastMove _ = pure ()
  {-# INLINE retargetLastMove #-}
  decisionPoint = pure ()
  {-# INLINE decisionPoint #-}

-- | The messages emitted so far, newest first.
type LogState = [Msg]

-- | Keeps the messages emitted by a computation over the chance monad @m@.
newtype Logged m a = Logged' (LogState -> m (a, LogState))

-- | The one-shot builder; see the module comment.
pattern Logged :: (LogState -> m (a, LogState)) -> Logged m a
pattern Logged f <- Logged' f
  where
    Logged f = Logged' (oneShot f)
{-# COMPLETE Logged #-}

instance Functor m => Functor (Logged m) where
  fmap f (Logged g) = Logged (\s -> fmap (\(a, s') -> (f a, s')) (g s))
  {-# INLINE fmap #-}

instance Monad m => Applicative (Logged m) where
  pure a = Logged (\s -> pure (a, s))
  {-# INLINE pure #-}
  Logged mf <*> Logged mx = Logged (\s -> do
    (f, s') <- mf s
    (x, s'') <- mx s'
    pure (f x, s''))
  {-# INLINE (<*>) #-}
  Logged m *> Logged k = Logged (\s -> do
    (_, s') <- m s
    k s')
  {-# INLINE (*>) #-}

instance Monad m => Monad (Logged m) where
  Logged m >>= k = Logged (\s -> do
    (a, s') <- m s
    let Logged h = k a
    h s')
  {-# INLINE (>>=) #-}

instance MonadChance m => MonadChance (Logged m) where
  roll lo hi = Logged (\s -> do
    r <- roll lo hi
    pure (r, s))
  {-# INLINE roll #-}

instance Monad m => MonadLog (Logged m) where
  -- The message is forced to weak head normal form first (its fields are strict): a lazy message would hold the battle state it was
  -- computed from alive until the log is read.
  emit msg = Logged (\s -> forceMsg msg `seq` pure ((), msg : s))
  {-# INLINE emit #-}
  attrLastMove ts = Logged (\s -> pure ((), editLastMove (attrMove ts) s))
  {-# INLINE attrLastMove #-}
  retargetLastMove i = Logged (\s -> pure ((), editLastMove (retarget i) s))
  {-# INLINE retargetLastMove #-}
  decisionPoint = Logged (\s -> pure ((), tombstone : s))
  {-# INLINE decisionPoint #-}

-- | Evaluate a message completely: the constructor and its strict fields, and the elements of its tag and effect lists (a list field is strict in its first cell
-- only, and an element built from the battle state would keep that state alive until the message is read).
forceMsg :: Msg -> ()
forceMsg m = case m of
  MSwitch _ _ _ ts -> forceTags ts
  MDrag _ _ _ ts -> forceTags ts
  MDetailsChange _ _ ts -> forceTags ts
  MFormeChange _ _ _ ts -> forceTags ts
  MTransform _ _ ts -> forceTags ts
  MMove _ _ _ ts -> forceTags ts
  MAnim _ _ _ ts -> forceTags ts
  MCant _ es ts -> forceEffs es `seq` forceTags ts
  MPrepare _ es ts -> forceEffs es `seq` forceTags ts
  MFail _ es ts -> forceEffs es `seq` forceTags ts
  MImmune _ es ts -> forceEffs es `seq` forceTags ts
  MBlock _ es ts -> forceEffs es `seq` forceTags ts
  MDamage _ _ ts -> forceTags ts
  MHeal _ _ ts -> forceTags ts
  MSetHp _ _ ts -> forceTags ts
  MBoost _ _ _ ts -> forceTags ts
  MUnboost _ _ _ ts -> forceTags ts
  MSetBoost _ _ _ ts -> forceTags ts
  MSwapBoost _ _ _ ts -> forceTags ts
  MCopyBoost _ _ ts -> forceTags ts
  MClearBoost _ ts -> forceTags ts
  MClearAllBoost ts -> forceTags ts
  MClearNegativeBoost _ ts -> forceTags ts
  MInvertBoost _ ts -> forceTags ts
  MStatus _ _ ts -> forceTags ts
  MCureStatus _ _ ts -> forceTags ts
  MStart' _ es ts -> forceEffs es `seq` forceTags ts
  MEnd _ es ts -> forceEffs es `seq` forceTags ts
  MActivate _ es ts -> forceEffs es `seq` forceTags ts
  MSingleTurn _ es ts -> forceEffs es `seq` forceTags ts
  MSingleMove _ es ts -> forceEffs es `seq` forceTags ts
  MSideStart _ _ ts -> forceTags ts
  MSideEnd _ _ ts -> forceTags ts
  MFieldStart _ ts -> forceTags ts
  MFieldEnd _ ts -> forceTags ts
  MFieldActivate _ ts -> forceTags ts
  MWeather _ ts -> forceTags ts
  MItem _ _ ts -> forceTags ts
  MEndItem _ _ ts -> forceTags ts
  MAbility _ es ts -> forceEffs es `seq` forceTags ts
  MEndAbility _ ts -> forceTags ts
  _ -> ()
  where
    forceTags = foldr seq ()
    forceEffs = foldr seq ()

-- | What stands in the log where Showdown dropped a @|-anim|@ line (sim/battle.ts 3185-3188) and at a decision point ('decisionPoint'): the last move line is then none,
-- so the search of 'editLastMove' stops there. 'runLogged' removes it. The engine never emits an unknown line, so no message is this one.
tombstone :: Msg
tombstone = MUnknown T.empty

-- | Apply an edit to the newest move line of the (reversed) log: 'Nothing' from the edit drops the line. A log with no move line, or one
-- whose newest is a tombstone, is left alone. The edited message is evaluated completely ('forceMsg'), like an emitted one.
editLastMove :: (Msg -> Maybe Msg) -> LogState -> LogState
editLastMove f = go []
  where
    go _ [] = []
    go acc l@(m : ms) = case m of
      MMove {} -> done acc m ms
      MAnim {} -> done acc m ms
      MUnknown t | T.null t -> foldl (flip (:)) l acc
      _ -> go (m : acc) ms
    done acc m ms = let m' = maybe tombstone id (f m) in forceMsg m' `seq` foldl (flip (:)) (m' : ms) acc

-- | @attrLastMove@ on a line: tags are appended; @[still]@ blanks a move's target and removes an animation.
attrMove :: [Tag] -> Msg -> Maybe Msg
attrMove ts m = case m of
  MMove i mv tg old
    | TStill `elem` ts -> Just (MMove i mv TgtNone (old ++ ts))
    | otherwise -> Just (MMove i mv tg (old ++ ts))
  MAnim i mv tg old
    | TStill `elem` ts -> Nothing
    | otherwise -> Just (MAnim i mv tg (old ++ ts))
  _ -> Just m

-- | @retargetLastMove@ on a line.
retarget :: Ident -> Msg -> Maybe Msg
retarget i m = case m of
  MMove a mv _ ts -> Just (MMove a mv (TgtIdent i) ts)
  MAnim a mv _ ts -> Just (MAnim a mv (TgtIdent i) ts)
  _ -> Just m

-- | The value of an @|t:|@ line, from the line's position in the log (0 for the first message). Pure: a constant for
-- parity (@const 0@), or a function of the position.
type Clock = Int -> Int

-- | Run a logged computation: the result and the messages in emission order. Each @MTime _@ takes the clock's value
-- at its position; the engine emits @MTime 0@.
runLogged :: Monad m => Clock -> Logged m a -> m (a, [Msg])
runLogged clock (Logged f) = do
  (a, rev) <- f []
  pure (a, stamp clock (reverse rev))

stamp :: Clock -> [Msg] -> [Msg]
stamp clock = go 0
  where
    go _ [] = []
    go !i (m : ms)
      | m == tombstone = go i ms
      | otherwise = (case m of MTime _ -> MTime (clock i); _ -> m) : go (i + 1) ms
