{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE QuantifiedConstraints #-}

-- | The 'Bifunctor' class for types with two type parameters.
module Data.Bifunctor
  ( Bifunctor (..),
  )
where

import Data.Kind (Type)
import GHC.Generics (K1 (..))
import GHC.Internal.Base (Functor (..), id, (.))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Functor.Const (Const (..))

-- | A class of types with two type parameters that can map over both.
-- Each type with this class is also a 'Functor' in its second parameter.
class (forall a. Functor (p a)) => Bifunctor (p :: Type -> Type -> Type) where
  -- | Map over both type parameters.
  -- The first function acts on the first parameter and the second function acts on the second parameter.
  bimap :: (a -> b) -> (c -> d) -> p a c -> p b d
  -- | Map over the first type parameter only.
  first :: (a -> b) -> p a c -> p b c
  -- | Map over the second type parameter only.
  second :: (b -> c) -> p a b -> p a c

  bimap onFirst onSecond = first onFirst . second onSecond
  first onFirst = bimap onFirst id
  second = bimap id

instance Bifunctor (,) where
  bimap onFirst onSecond ~(valueOne, valueTwo) = (onFirst valueOne, onSecond valueTwo)

instance Bifunctor Either where
  bimap onFirst _ (Left value) = Left (onFirst value)
  bimap _ onSecond (Right value) = Right (onSecond value)

instance Bifunctor ((,,) x) where
  bimap onFirst onSecond ~(x, valueOne, valueTwo) = (x, onFirst valueOne, onSecond valueTwo)

instance Bifunctor ((,,,) x y) where
  bimap onFirst onSecond ~(x, y, valueOne, valueTwo) = (x, y, onFirst valueOne, onSecond valueTwo)

instance Bifunctor ((,,,,) x y z) where
  bimap onFirst onSecond ~(x, y, z, valueOne, valueTwo) = (x, y, z, onFirst valueOne, onSecond valueTwo)

instance Bifunctor ((,,,,,) x y z w) where
  bimap onFirst onSecond ~(x, y, z, w, valueOne, valueTwo) = (x, y, z, w, onFirst valueOne, onSecond valueTwo)

instance Bifunctor ((,,,,,,) x y z w v) where
  bimap onFirst onSecond ~(x, y, z, w, v, valueOne, valueTwo) = (x, y, z, w, v, onFirst valueOne, onSecond valueTwo)

instance Bifunctor Const where
  bimap onFirst _ (Const value) = Const (onFirst value)

instance Bifunctor (K1 i) where
  bimap onFirst _ (K1 value) = K1 (onFirst value)
