{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Propositional equality of types.
module Data.Type.Equality
  ( (:~:) (..),
    type (~),
    type (~~),
    (:~~:) (..),
    type (==),
    TestEquality (..),
    sym,
    trans,
    castWith,
    gcastWith,
    apply,
    inner,
    outer,
  )
where

import Data.Type.Bool (type (&&))
import GHC.Classes (Eq (..), Ord (..))
import GHC.Prim.Base (Maybe (..))
import GHC.Prim.Show (Show (..))
import GHC.Types (Bool (..), Ordering (..), Type, type (~), type (~~))

infix 4 :~:, :~~:, ==

-- | Propositional equality. A value of type a :~: b proves that a and b are the same type.
data (a :: k) :~: (b :: k) where
  Refl :: a :~: a

-- | Kind-heterogeneous propositional equality.
data (a :: k1) :~~: (b :: k2) where
  HRefl :: a :~~: a

-- A type of propositional equality has at most one value. Thus all of
-- its values are equal.
instance Eq (a :~: b) where
  _ == _ = True

instance Ord (a :~: b) where
  compare _ _ = EQ

instance Show (a :~: b) where
  show Refl = "Refl"

instance Eq (a :~~: b) where
  _ == _ = True

instance Ord (a :~~: b) where
  compare _ _ = EQ

instance Show (a :~~: b) where
  show HRefl = "HRefl"

-- | Propositional equality is symmetric.
sym :: (a :~: b) -> (b :~: a)
sym Refl = Refl

-- | Propositional equality is transitive.
trans :: (a :~: b) -> (b :~: c) -> (a :~: c)
trans Refl Refl = Refl

-- | Type-safe cast, with propositional equality.
castWith :: (a :~: b) -> a -> b
castWith Refl x = x

-- | Generalized form of type-safe cast, with propositional equality.
gcastWith :: (a :~: b) -> ((a ~ b) => r) -> r
gcastWith Refl x = x

-- | Apply one equality to another equality.
apply :: (f :~: g) -> (a :~: b) -> (f a :~: g b)
apply Refl Refl = Refl

-- | Extract the equality of the arguments from an equality of applied types.
inner :: (f a :~: g b) -> (a :~: b)
inner Refl = Refl

-- | Extract the equality of the functions from an equality of applied types.
outer :: (f a :~: g b) -> (f :~: g)
outer Refl = Refl

-- | A type family to compute Boolean equality. As in @base@, an application
-- is equal to an other application when the functions and the arguments
-- are equal.
type family (a :: k) == (b :: k) :: Bool where
  f a == g b = f == g && a == b
  a == a = 'True
  _ == _ = 'False

-- | A type with a decision of equality for the indices of its values.
class TestEquality (f :: k -> Type) where
  -- | Give a proof that the indices are equal, or 'Nothing'.
  testEquality :: f a -> f b -> Maybe (a :~: b)

instance TestEquality ((:~:) a) where
  testEquality Refl Refl = Just Refl

instance TestEquality ((:~~:) a) where
  testEquality HRefl HRefl = Just Refl
