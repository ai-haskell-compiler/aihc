{-# LANGUAGE TupleSections #-}

-- | Functions for structures that can be traversed.
module Data.Traversable
  ( Traversable (..),
    for,
    forM,
    mapAccumL,
    mapAccumR,
    mapAccumM,
    forAccumM,
    fmapDefault,
    foldMapDefault,
  )
where

import Control.Applicative (Const (..))
import Control.Monad (forM)
import Data.Monoid (Monoid)
import GHC.Internal.Traversable (Traversable (..))
import Prelude (Applicative (..), Functor (..), Monad (..), (.))

-- | 'traverse' with the arguments in the other order.
for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for structure f = traverse f structure

newtype StateL s a = StateL {runStateL :: s -> (s, a)}

instance Functor (StateL s) where
  fmap f (StateL action) = StateL (\s -> let ~(next, value) = action s in (next, f value))

instance Applicative (StateL s) where
  pure value = StateL (,value)
  StateL function <*> StateL argument =
    StateL
      ( \s ->
          let ~(next, f) = function s
              ~(final, value) = argument next
           in (final, f value)
      )

newtype StateR s a = StateR {runStateR :: s -> (s, a)}

instance Functor (StateR s) where
  fmap f (StateR action) = StateR (\s -> let ~(next, value) = action s in (next, f value))

instance Applicative (StateR s) where
  pure value = StateR (,value)
  StateR function <*> StateR argument =
    StateR
      ( \s ->
          let ~(next, value) = argument s
              ~(final, f) = function next
           in (final, f value)
      )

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
