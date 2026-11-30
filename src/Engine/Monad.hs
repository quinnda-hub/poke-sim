{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}
-- | The engine monad: the battle state over a chance monad (docs/architecture.md section 9).
--
-- A newtype over @Battle -> m (a, Battle)@, which is @StateT Battle m@ (transformers, strict) written by hand
-- so that its lambda carries 'oneShot': the builder of the pattern synonym 'Eng' applies it, as GHC does for its
-- own state monads (GHC.Utils.Monad.State.Strict, Note [The one-shot state monad trick]). The mark lets the
-- simplifier move work that sits between two binds inside the lambda instead of allocating a closure for the
-- rest of the computation. Its one hazard is lost sharing: work done before the first bind of an action that
-- needs only the action's own arguments is redone each time the same action value is run.
--
-- The raw constructor 'Eng'' is not exported and appears only in the pattern synonym. The instances are
-- written by hand, never derived (a derived instance would use the raw constructor and lose the mark), and
-- every method is @INLINE@ so that the default '>>' and the specialiser's copies carry the mark too.
module Engine.Monad
  ( Eng
  , runEng
  , execEng
  , evalEng
  , get
  , gets
  , put
  , modify'
  ) where

import GHC.Exts (oneShot)

import Engine.Chance (MonadChance (..))
import Engine.Log (MonadLog (..))
import Engine.State (Battle)

-- | The engine monad: battle state over the chance monad @m@.
newtype Eng m a = Eng' (Battle -> m (a, Battle))

-- | The one-shot builder; see the module comment.
pattern Eng :: (Battle -> m (a, Battle)) -> Eng m a
pattern Eng f <- Eng' f
  where
    Eng f = Eng' (oneShot f)
{-# COMPLETE Eng #-}

instance Functor m => Functor (Eng m) where
  fmap f (Eng g) = Eng (\s -> fmap (\(a, s') -> (f a, s')) (g s))
  {-# INLINE fmap #-}

instance Monad m => Applicative (Eng m) where
  pure a = Eng (\s -> pure (a, s))
  {-# INLINE pure #-}
  Eng mf <*> Eng mx = Eng (\s -> do
    (f, s') <- mf s
    (x, s'') <- mx s'
    pure (f x, s''))
  {-# INLINE (<*>) #-}
  Eng m *> Eng k = Eng (\s -> do
    (_, s') <- m s
    k s')
  {-# INLINE (*>) #-}

instance Monad m => Monad (Eng m) where
  Eng m >>= k = Eng (\s -> do
    (a, s') <- m s
    let Eng h = k a
    h s')
  {-# INLINE (>>=) #-}

instance MonadChance m => MonadChance (Eng m) where
  roll lo hi = Eng (\s -> do
    r <- roll lo hi
    pure (r, s))
  {-# INLINE roll #-}

instance MonadLog m => MonadLog (Eng m) where
  emit msg = Eng (\s -> do
    emit msg
    pure ((), s))
  {-# INLINE emit #-}
  emitMsgs msgs = Eng (\s -> do
    emitMsgs msgs
    pure ((), s))
  {-# INLINE emitMsgs #-}
  attrLastMove ts = Eng (\s -> do
    attrLastMove ts
    pure ((), s))
  {-# INLINE attrLastMove #-}
  retargetLastMove i = Eng (\s -> do
    retargetLastMove i
    pure ((), s))
  {-# INLINE retargetLastMove #-}
  decisionPoint = Eng (\s -> do
    decisionPoint
    pure ((), s))
  {-# INLINE decisionPoint #-}

-- | Run an engine computation from a state: the result and the final state.
runEng :: Eng m a -> Battle -> m (a, Battle)
runEng (Eng f) = f
{-# INLINE runEng #-}

-- | 'runEng', keeping the final state.
execEng :: Monad m => Eng m a -> Battle -> m Battle
execEng (Eng f) s = do
  (_, s') <- f s
  pure s'
{-# INLINE execEng #-}

-- | 'runEng', keeping the result.
evalEng :: Monad m => Eng m a -> Battle -> m a
evalEng (Eng f) s = do
  (a, _) <- f s
  pure a
{-# INLINE evalEng #-}

get :: Monad m => Eng m Battle
get = Eng (\s -> pure (s, s))
{-# INLINE get #-}

gets :: Monad m => (Battle -> a) -> Eng m a
gets f = Eng (\s -> pure (f s, s))
{-# INLINE gets #-}

put :: Monad m => Battle -> Eng m ()
put s = Eng (\_ -> pure ((), s))
{-# INLINE put #-}

-- | Modify the state, forcing the new one (as transformers' @modify'@).
modify' :: Monad m => (Battle -> Battle) -> Eng m ()
modify' f = Eng (\s -> let !s' = f s in pure ((), s'))
{-# INLINE modify' #-}
