{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedTuples #-}

-- | This module has code from "Prelude" and "Data.Traversable". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Traversable
  ( Traversable (..),
    forM,
    for,
    mapAccumL,
    mapAccumR,
    mapAccumM,
    forAccumM,
    fmapDefault,
    foldMapDefault,
  )
where

import Data.Proxy (Proxy (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), (.))
import GHC.Internal.Base (Monad, flip, Applicative (..), Functor (..), List (..), Maybe (..))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Functor.Const (Const (..))
import GHC.Internal.Data.Functor.Utils (StateL (..), StateR (..))
import GHC.Internal.Data.Semigroup.Internal (Dual (..), Product (..), Sum (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.ST (ST (..))
import GHC.Internal.Traversable (Traversable (..))
import GHC.Tuple (Solo (..))

instance Traversable Solo where
  traverse f (MkSolo value) = fmap MkSolo (f value)

instance Traversable Proxy where
  traverse _ _ = pure Proxy

instance Traversable ((,) a) where
  traverse f (first, second) = fmap (first,) (f second)

instance Traversable List where
  traverse = listTraverse

-- | The traversal of a list. The loop is local and the traversal is
-- INLINE, so a call with a known applicative functor gets its own copy of
-- the loop, and the methods of the functor are known in it.
listTraverse :: (Applicative f) => (a -> f b) -> [a] -> f [b]
listTraverse f values = loop values
  where
    loop [] = pure []
    loop (value : rest) = fmap (:) (f value) <*> loop rest
{-# INLINE [1] listTraverse #-}

-- The state traversal preserves all effects before it returns the lazy fold.
listTraverseST :: (a -> ST s b) -> [a] -> ST s [b]
listTraverseST = listFoldTraverseST (:) []
{-# INLINE [0] listTraverseST #-}

listFoldTraverseST :: (b -> c -> c) -> c -> (a -> ST s b) -> [a] -> ST s c
listFoldTraverseST combine initial action values = ST (loop values)
  where
    loop [] state = (# state, initial #)
    loop (value : rest) state =
      case action value of
        ST step -> case step state of
          (# next, item #) -> case loop rest next of
            (# final, items #) -> (# final, combine item items #)
{-# INLINE listFoldTraverseST #-}

{-# RULES
"listTraverse/ST" [~1] forall (action :: a -> ST s b) values.
  listTraverse action values =
    listTraverseST action values
"foldr/listTraverseST" forall combine initial (action :: a -> ST s b) values.
  fmap (foldr combine initial) (listTraverseST action values) =
    listFoldTraverseST combine initial action values
  #-}

instance Traversable Dual where
  traverse f (Dual value) = fmap Dual (f value)

instance Traversable Sum where
  traverse f (Sum value) = fmap Sum (f value)

instance Traversable Product where
  traverse f (Product value) = fmap Product (f value)

instance Traversable Maybe where
  traverse _ Nothing = pure Nothing
  traverse f (Just value) = fmap Just (f value)

instance Traversable (Either e) where
  traverse _ (Left value) = pure (Left value)
  traverse f (Right value) = fmap Right (f value)

-- | 'mapM' with the arguments in the other order.
forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM = flip mapM

-- | 'traverse' with the arguments in the other order.
for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for structure f = traverse f structure

-- | Map a function over a structure and pass a state from left to right.
-- Return the final state and the new structure.
mapAccumL :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumL f initial values = runStateL (traverse (\value -> StateL (`f` value)) values) initial

-- | Map a function over a structure and pass a state from right to left.
-- Return the final state and the new structure.
mapAccumR :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumR f initial values = runStateR (traverse (\value -> StateR (`f` value)) values) initial

newtype StateM s m a = StateM {runStateM :: s -> m (s, a)}

instance (Monad m) => Functor (StateM s m) where
  fmap f (StateM action) = StateM (fmap (fmap f) . action)

instance (Monad m) => Applicative (StateM s m) where
  pure value = StateM (\s -> pure (s, value))
  StateM function <*> StateM argument =
    StateM
      ( \s -> do
          (next, f) <- function s
          (final, value) <- argument next
          pure (final, f value)
      )

-- | A monadic 'mapAccumL'.
mapAccumM :: (Monad m, Traversable t) => (s -> a -> m (s, b)) -> s -> t a -> m (s, t b)
mapAccumM f initial values = runStateM (traverse (\value -> StateM (`f` value)) values) initial

-- | 'mapAccumM' with the arguments in a different order.
forAccumM :: (Monad m, Traversable t) => s -> t a -> (s -> a -> m (s, b)) -> m (s, t b)
forAccumM initial values f = mapAccumM f initial values

-- | Define 'foldMap' with 'traverse'.
-- Use it to write a 'Foldable' instance from a 'Traversable' instance.
foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f values = getConst (traverse (Const . f) values)

-- | Define 'fmap' with 'traverse'.
-- Use it to write a 'Functor' instance from a 'Traversable' instance.
fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault f values =
  let (_, result) = mapAccumL (\state value -> (state, f value)) () values
   in result
