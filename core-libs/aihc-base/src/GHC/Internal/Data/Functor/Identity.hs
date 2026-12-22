{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}

-- | The identity functor.
module GHC.Internal.Data.Functor.Identity
  ( Identity (..),
  )
where

import Control.Monad.Fix (MonadFix (..))
import Control.Monad.Fix (MonadFix (..), fix)
import GHC.Internal.Data.Bits (Bits)
import GHC.Internal.Data.Foldable (Foldable (..))
import Data.Kind (Type)
import GHC.Internal.Data.Monoid (Monoid (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Foreign.Storable (Storable)
import GHC.Internal.Float (Floating (..), RealFloat (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), (.))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), String, (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Function (fix)
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Semigroup.Internal (Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Real (..), RealFrac (..))
import GHC.Internal.Real (Integral (..))
import GHC.Internal.Show (Show (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.Prim.Read (ReadS)

-- | A functor that only holds a value.
-- Use 'runIdentity' to get the value.
newtype Identity (a :: Type) = Identity {runIdentity :: a}
  deriving newtype (Eq, Ord, Bounded, Enum, Monoid, Storable, Num, Real, Integral, Fractional, Floating, RealFrac, RealFloat, Bits)

instance (Read a) => Read (Identity a) where
  readsPrec precedence = readParen (precedence > 10) readIdentity

instance (Show a) => Show (Identity a) where
  showsPrec precedence (Identity value) =
    showParen (precedence > 10) (showString "Identity " . showsPrec 11 value)

instance Functor Identity where
  fmap f (Identity value) = Identity (f value)

instance Foldable Identity where
  foldMap f (Identity value) = f value
  foldr f initial (Identity value) = f value initial
  foldl f initial (Identity value) = f initial value
  null _ = False
  length _ = 1

instance Traversable Identity where
  traverse f (Identity value) = fmap Identity (f value)

instance Applicative Identity where
  pure = Identity
  Identity f <*> Identity value = Identity (f value)

instance Monad Identity where
  Identity value >>= next = next value
  Identity _ >> next = next
  return = Identity

instance MonadFix Identity where
  mfix f = Identity (fix (runIdentity . f))

instance (Semigroup a) => Semigroup (Identity a) where
  Identity left <> Identity right = Identity (left <> right)

readIdentity :: (Read a) => ReadS (Identity a)
readIdentity input =
  case lex input of
    (constructor, afterConstructor) : _ ->
      case constructor == "Identity" of
        True -> wrapIdentityReads (readsPrec 11 afterConstructor)
        False -> []
    [] -> []

wrapIdentityReads :: [(a, String)] -> [(Identity a, String)]
wrapIdentityReads [] = []
wrapIdentityReads ((value, rest) : results) = (Identity value, rest) : wrapIdentityReads results
