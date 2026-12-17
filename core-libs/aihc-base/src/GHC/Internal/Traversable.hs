{-# LANGUAGE KindSignatures #-}

-- | The Traversable class. This module does not import Prelude, so Prelude
-- can export the class methods. The instances for the core types live in
-- Prelude next to their Functor instances.
module GHC.Internal.Traversable
  ( Traversable (..),
  )
where

import Data.Kind (Type)
import GHC.Internal.Base (Applicative, Functor (..), Monad, id, (.))
import GHC.Internal.Foldable (Foldable)

-- | Structures that a function can walk through from left to right, with effects.
-- An instance must define 'traverse' or 'sequenceA'.
-- The law is @traverse Identity == Identity@.
class (Functor t, Foldable t) => Traversable (t :: Type -> Type) where
  -- | Map each element to an action and run the actions from left to right.
  -- Collect the results in a structure of the same shape.
  traverse :: (Applicative f) => (a -> f b) -> t a -> f (t b)
  -- | Run the actions in the structure from left to right.
  -- Collect the results in a structure of the same shape.
  sequenceA :: (Applicative f) => t (f a) -> f (t a)
  -- | The same as 'traverse', but with a 'Monad' constraint.
  mapM :: (Monad m) => (a -> m b) -> t a -> m (t b)
  -- | The same as 'sequenceA', but with a 'Monad' constraint.
  sequence :: (Monad m) => t (m a) -> m (t a)

  traverse f = sequenceA . fmap f
  sequenceA = traverse id
  mapM = traverse
  sequence = sequenceA
