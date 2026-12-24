{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The 'Ord' class, 'Ordering', and helpers for comparison.
module GHC.Internal.Data.Ord
  ( Ord (..),
    Ordering (..),
    Down (..),
    comparing,
  )
where

import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Foreign.Storable (Storable)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Read (Read (..), readListDefault, readListPrecDefault)
import GHC.Internal.Read.Lex (Lexeme (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.ParserCombinators.ReadPrec (prec, step)
import GHC.Prim.Read (expectP, parens)

-- | A wrapper that reverses the order of the type it holds.
-- Use 'getDown' to get the value.
newtype Down a = Down {getDown :: a}
  deriving newtype (Eq, Bounded, Enum, Num, Storable)

instance (Ord a) => Ord (Down a) where
  compare (Down left) (Down right) = compare right left
  Down left < Down right = right < left
  Down left <= Down right = right <= left
  Down left > Down right = right > left
  Down left >= Down right = right >= left
  max (Down left) (Down right) = Down (min left right)
  min (Down left) (Down right) = Down (max left right)

instance (Read a) => Read (Down a) where
  readPrec =
    parens
      ( prec
          10
          ( do
              expectP (Ident "Down")
              value <- step readPrec
              return (Down value)
          )
      )
  readListPrec = readListPrecDefault
  readList = readListDefault

instance (Show a) => Show (Down a) where
  showsPrec precedence (Down value) =
    showParen (precedence > 10) (showString "Down " . showsPrec 11 value)

instance (Semigroup a) => Semigroup (Down a) where
  Down left <> Down right = Down (left <> right)

instance (Monoid a) => Monoid (Down a) where
  mempty = Down mempty

instance Functor Down where
  fmap f (Down value) = Down (f value)

instance Applicative Down where
  pure = Down
  Down f <*> Down value = Down (f value)

instance Monad Down where
  Down value >>= f = f value

instance Foldable Down where
  foldr f initial (Down value) = f value initial
  foldl f initial (Down value) = f initial value
  toList (Down value) = [value]
  null _ = False

instance Traversable Down where
  traverse f (Down value) = fmap Down (f value)

-- | Compare two values by the results of a projection.
comparing :: (Ord a) => (b -> a) -> b -> b -> Ordering
comparing projection x y = compare (projection x) (projection y)
