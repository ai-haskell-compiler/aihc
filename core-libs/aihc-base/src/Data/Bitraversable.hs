{-# LANGUAGE KindSignatures #-}

-- | Traversals of structures with two type parameters.
module Data.Bitraversable
  ( Bitraversable (..),
    bisequenceA,
    bisequence,
    bimapM,
    bifor,
    firstA,
    secondA,
    biforM,
    bimapAccumL,
    bimapAccumR,
    bimapDefault,
    bifoldMapDefault,
  )
where

import Data.Bifoldable (Bifoldable (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Functor.Identity (Identity (..))
import Data.Kind (Type)
import Data.Monoid (Monoid (..))
import Data.Semigroup (Arg (..))
import GHC.Generics (K1 (..))
import GHC.Internal.Base (Applicative (..), (<$>))
import GHC.Internal.Base (Applicative (..), id, (.), (<$>))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Functor.Const (Const (..))
import GHC.Internal.Data.Functor.Utils (StateL (..), StateR (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..))

-- | 'Bitraversable' identifies bifunctorial data structures whose elements
-- can be traversed in order, performing 'Applicative' or 'Monad' actions at
-- each element, and collecting a result structure with the same shape.
class (Bifunctor t, Bifoldable t) => Bitraversable (t :: Type -> Type -> Type) where
  -- | Evaluates the relevant functions at each element in the structure,
  -- running the action, and builds a new structure with the same shape,
  -- using the results produced from sequencing the actions.
  bitraverse :: (Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)
  bitraverse f g = bisequenceA . bimap f g

-- | Sequences all the actions in a structure, building a new structure with
-- the same shape using the results of the actions.
bisequenceA :: (Bitraversable t, Applicative f) => t (f a) (f b) -> f (t a b)
bisequenceA = bitraverse id id

-- | Alias for 'bisequenceA'.
bisequence :: (Bitraversable t, Applicative f) => t (f a) (f b) -> f (t a b)
bisequence = bisequenceA

-- | Alias for 'bitraverse'.
bimapM :: (Bitraversable t, Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)
bimapM = bitraverse

-- | 'bifor' is 'bitraverse' with the structure as the first argument.
bifor :: (Bitraversable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f (t c d)
bifor t f g = bitraverse f g t

-- | Alias for 'bifor'.
biforM :: (Bitraversable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f (t c d)
biforM = bifor

-- | Traverse only the first argument.
firstA :: (Bitraversable t, Applicative f) => (a -> f c) -> t a b -> f (t c b)
firstA f = bitraverse f pure

-- | Traverse only the second argument.
secondA :: (Bitraversable t, Applicative f) => (b -> f c) -> t a b -> f (t a c)
secondA f = bitraverse pure f

-- | Map two functions over a structure and pass a state from left to right.
-- Return the final state and the new structure.
bimapAccumL :: (Bitraversable t) => (a -> b -> (a, c)) -> (a -> d -> (a, e)) -> a -> t b d -> (a, t c e)
bimapAccumL f g initial structure =
  runStateL (bitraverse (\b -> StateL (`f` b)) (\d -> StateL (`g` d)) structure) initial

-- | Map two functions over a structure and pass a state from right to left.
-- Return the final state and the new structure.
bimapAccumR :: (Bitraversable t) => (a -> b -> (a, c)) -> (a -> d -> (a, e)) -> a -> t b d -> (a, t c e)
bimapAccumR f g initial structure =
  runStateR (bitraverse (\b -> StateR (`f` b)) (\d -> StateR (`g` d)) structure) initial

-- | A default definition of 'bimap' in terms of the 'Bitraversable' operations.
bimapDefault :: (Bitraversable t) => (a -> b) -> (c -> d) -> t a c -> t b d
bimapDefault f g = runIdentity . bitraverse (Identity . f) (Identity . g)

-- | A default definition of 'bifoldMap' in terms of the 'Bitraversable' operations.
bifoldMapDefault :: (Bitraversable t, Monoid m) => (a -> m) -> (b -> m) -> t a b -> m
bifoldMapDefault f g = getConst . bitraverse (Const . f) (Const . g)

instance Bitraversable (,) where
  bitraverse f g (a, b) = (\c d -> (c, d)) <$> f a <*> g b

instance Bitraversable ((,,) x) where
  bitraverse f g (x, a, b) = (\c d -> (x, c, d)) <$> f a <*> g b

instance Bitraversable ((,,,) x y) where
  bitraverse f g (x, y, a, b) = (\c d -> (x, y, c, d)) <$> f a <*> g b

instance Bitraversable ((,,,,) x y z) where
  bitraverse f g (x, y, z, a, b) = (\c d -> (x, y, z, c, d)) <$> f a <*> g b

instance Bitraversable ((,,,,,) x y z w) where
  bitraverse f g (x, y, z, w, a, b) = (\c d -> (x, y, z, w, c, d)) <$> f a <*> g b

instance Bitraversable ((,,,,,,) x y z w v) where
  bitraverse f g (x, y, z, w, v, a, b) = (\c d -> (x, y, z, w, v, c, d)) <$> f a <*> g b

instance Bitraversable Arg where
  bitraverse f g (Arg a b) = Arg <$> f a <*> g b

instance Bitraversable Either where
  bitraverse f _ (Left a) = Left <$> f a
  bitraverse _ g (Right b) = Right <$> g b

instance Bitraversable Const where
  bitraverse f _ (Const a) = Const <$> f a

instance Bitraversable (K1 i) where
  bitraverse f _ (K1 a) = K1 <$> f a
