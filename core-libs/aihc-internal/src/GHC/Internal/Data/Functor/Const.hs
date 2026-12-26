{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PolyKinds #-}

-- | The 'Const' functor. The module has the module name of GHC's @ghc-internal@, so a
-- later change can move it to @aihc-internal@.
module GHC.Internal.Data.Functor.Const
  ( Const (..),
  )
where

import GHC.Internal.Base (Applicative (..), Functor (..), (.))
import GHC.Internal.Bits (Bits)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Float (Floating (..), RealFloat (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (castPtr)
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Real (..), RealFrac (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)

-- | A functor that holds a value of the first type and ignores the second type.
-- 'fmap' does not change the value.
-- Use 'getConst' to get the value.
newtype Const a b = Const {getConst :: a}
  deriving newtype (Bounded, Enum, Num, Real, Integral, Fractional, Floating, RealFrac, RealFloat, Bits, Semigroup, Monoid)

-- | The phantom second parameter plays no part: a 'Const' compares as the
-- value it wraps.
instance (Eq a) => Eq (Const a b) where
  Const left == Const right = left == right
  Const left /= Const right = left /= right

instance (Ord a) => Ord (Const a b) where
  compare (Const left) (Const right) = compare left right
  Const left < Const right = left < right
  Const left <= Const right = left <= right
  Const left > Const right = left > right
  Const left >= Const right = left >= right
  max (Const left) (Const right) = Const (max left right)
  min (Const left) (Const right) = Const (min left right)

instance (Read a) => Read (Const a b) where
  readsPrec precedence =
    readParen
      (precedence > 10)
      (\input -> [(Const value, rest) | (name, afterName) <- lex input, name == "Const", (value, rest) <- readsPrec 11 afterName])

instance (Show a) => Show (Const a b) where
  showsPrec precedence (Const value) =
    showParen (precedence > 10) (showString "Const " . showsPrec 11 value)

instance Functor (Const a) where
  fmap _ (Const value) = Const value

instance Foldable (Const a) where
  foldr _ initial _ = initial

instance Traversable (Const a) where
  traverse _ (Const value) = pure (Const value)

instance (Monoid a) => Applicative (Const a) where
  pure _ = Const mempty
  Const left <*> Const right = Const (left `mappend` right)

-- | A 'Const' is stored as the value it wraps.
instance (Storable a) => Storable (Const a b) where
  sizeOf value = sizeOf (getConst value)
  alignment value = alignment (getConst value)
  peek address = fmap Const (peek (castPtr address))
  poke address (Const value) = poke (castPtr address) value
