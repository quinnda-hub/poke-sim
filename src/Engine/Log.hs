{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE PatternSynonyms #-}
-- | The battle log as an effect class, free when unused (view slice, docs/architecture.md section 9).
--
-- 'MonadLog' is a class of its own beside 'MonadChance', which keeps its one method. Engine code takes both through
-- the synonym 'MonadEngine'. The plain interpreters ('Sample', 'Replay') drop every message: their 'emit' is
-- @pure ()@ and @INLINE@, so a specialised playout contains no trace of the call. 'Logged' wraps a chance monad and
-- keeps the messages, in emission order, for 'runLogged'.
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
import GHC.Exts (oneShot)

import Engine.Chance (MonadChance (..), Replay, Sample)
import Engine.View.Msg (Msg (..))

-- | A monad the engine can write protocol messages to. The engine emits each message once, omniscient
-- ("Engine.View.Msg").
class Monad m => MonadLog m where
  emit :: Msg -> m ()

-- | What every engine function that draws or may log needs.
type MonadEngine m = (MonadChance m, MonadLog m)

instance MonadLog m => MonadLog (StateT s m) where
  emit msg = lift (emit msg)
  {-# INLINE emit #-}

-- | The plain interpreters keep no log.
instance MonadLog Sample where
  emit _ = pure ()
  {-# INLINE emit #-}

instance MonadLog Replay where
  emit _ = pure ()
  {-# INLINE emit #-}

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
  emit msg = Logged (\s -> pure ((), msg : s))
  {-# INLINE emit #-}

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
    go !i (m : ms) = (case m of MTime _ -> MTime (clock i); _ -> m) : go (i + 1) ms
