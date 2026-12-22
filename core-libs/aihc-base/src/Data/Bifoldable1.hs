{-# LANGUAGE KindSignatures #-}

-- | Folds for non-empty structures with two type parameters.
module Data.Bifoldable1
  ( Bifoldable1 (..),
  )
where

import Data.Bifoldable (Bifoldable (..))
import Data.Kind (Type)
import Data.Semigroup (Arg (..), Semigroup (..))
import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Base (Maybe (..), id, (.))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Functor.Const (Const (..))
import GHC.Internal.Data.Semigroup.Internal (Semigroup (..))
import GHC.Internal.Err (errorWithoutStackTrace)

-- | A class of non-empty structures with two type parameters that can be folded with a 'Semigroup'.
class (Bifoldable t) => Bifoldable1 (t :: Type -> Type -> Type) where
  -- | Combine all elements of the structure with the '<>' operator of the 'Semigroup'.
  bifold1 :: (Semigroup m) => t m m -> m
  -- | Map each element to a 'Semigroup' with the function for its type parameter.
  -- Combine the results.
  -- The default definition raises an error if the structure has no element.
  bifoldMap1 :: (Semigroup m) => (a -> m) -> (b -> m) -> t a b -> m

  bifold1 = bifoldMap1 id id
  bifoldMap1 f g structure =
    case bifoldMap (Just . f) (Just . g) structure of
      Nothing -> errorWithoutStackTrace "bifoldMap1: empty structure"
      Just result -> result

instance Bifoldable1 (,) where
  bifoldMap1 f g (left, right) = f left <> g right

instance Bifoldable1 Const where
  bifoldMap1 f _ (Const value) = f value

instance Bifoldable1 Either where
  bifoldMap1 f _ (Left value) = f value
  bifoldMap1 _ g (Right value) = g value

instance Bifoldable1 ((,,) x) where
  bifoldMap1 f g (_, left, right) = f left <> g right

instance Bifoldable1 ((,,,) x y) where
  bifoldMap1 f g (_, _, left, right) = f left <> g right

instance Bifoldable1 ((,,,,) x y z) where
  bifoldMap1 f g (_, _, _, left, right) = f left <> g right

instance Bifoldable1 ((,,,,,) x y z w) where
  bifoldMap1 f g (_, _, _, _, left, right) = f left <> g right

instance Bifoldable1 ((,,,,,,) x y z w v) where
  bifoldMap1 f g (_, _, _, _, _, left, right) = f left <> g right

instance Bifoldable1 Arg where
  bifoldMap1 f g (Arg left right) = f left <> g right
