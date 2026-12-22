{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PolyKinds #-}

-- | Applicative functors and the types that use them.
module Control.Applicative
  ( Applicative (..),
    Alternative (..),
    Const (..),
    WrappedMonad (WrapMonad, unwrapMonad),
    WrappedArrow (WrapArrow, unwrapArrow),
    ZipList (..),
    asum,
    liftA,
    liftA3,
    optional,
    (<$>),
    (<$),
    (<**>),
  )
where

import Control.Arrow (Arrow (..), ArrowPlus (..), ArrowZero (..), Kleisli (..), (>>>))
import Data.Bits (Bits)
import Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import Foreign.Storable (Storable (..))
import GHC.Float (Floating (..), RealFloat (..))
import GHC.Internal.Base (Alternative (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), const, (++), (.), (<$>))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (drop)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Real (..), RealFrac (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.List (drop)
import GHC.Ptr (castPtr)

-- | The first alternative that succeeds, from left to right.
asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = foldr (<|>) empty

-- | Lift a function to actions. Use only the 'Applicative' methods, as GHC
-- does. An instance can then define 'fmap' as 'liftA'.
liftA :: (Applicative f) => (a -> b) -> f a -> f b
liftA f a = pure f <*> a

-- | Lift a function of three arguments to actions.
-- Run the actions from left to right.
liftA3 :: (Applicative f) => (a -> b -> c -> d) -> f a -> f b -> f c -> f d
liftA3 f a b c = liftA2 f a b <*> c

-- | Apply the function in the second action to the value in the first action.
-- Run the effects of the first action first.
(<**>) :: (Applicative f) => f a -> f (a -> b) -> f b
(<**>) = liftA2 (\value function -> function value)

infixl 4 <**>

-- | One occurrence of the action, or none.
optional :: (Alternative f) => f a -> f (Maybe a)
optional action = fmap Just action <|> pure Nothing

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

-- | Any 'Monad' can be made an 'Applicative' by sequencing its actions.
newtype WrappedMonad m a = WrapMonad {unwrapMonad :: m a}

instance (Monad m) => Functor (WrappedMonad m) where
  fmap f (WrapMonad action) = WrapMonad (action >>= \value -> return (f value))

instance (Monad m) => Applicative (WrappedMonad m) where
  pure value = WrapMonad (return value)
  WrapMonad functions <*> WrapMonad values =
    WrapMonad (functions >>= \function -> values >>= \value -> return (function value))

instance (Monad m) => Monad (WrappedMonad m) where
  WrapMonad action >>= f = WrapMonad (action >>= \value -> unwrapMonad (f value))

-- | Any 'Arrow' gives rise to an 'Applicative' in its output.
newtype WrappedArrow a b c = WrapArrow {unwrapArrow :: a b c}

instance (Arrow a) => Functor (WrappedArrow a b) where
  fmap f (WrapArrow arrow) = WrapArrow (arrow >>> arr f)

instance (Arrow a) => Applicative (WrappedArrow a b) where
  pure value = WrapArrow (arr (const value))
  WrapArrow functions <*> WrapArrow values =
    WrapArrow ((functions &&& values) >>> arr (\(function, value) -> function value))

instance (ArrowZero a, ArrowPlus a) => Alternative (WrappedArrow a b) where
  empty = WrapArrow zeroArrow
  WrapArrow left <|> WrapArrow right = WrapArrow (left <+> right)

-- | A list with an 'Applicative' instance that combines the elements at the same position.
-- 'pure' gives an infinite list.
-- '<*>' stops at the end of the shorter list.
-- Use 'getZipList' to get the list.
newtype ZipList a = ZipList {getZipList :: [a]}
  deriving newtype (Eq, Ord, Functor)

-- | GHC derives this instance, so the text uses the record syntax.
instance (Show a) => Show (ZipList a) where
  showsPrec precedence (ZipList values) =
    showParen (precedence >= 11) (showString "ZipList {getZipList = " . showsPrec 0 values . showString "}")

-- | GHC derives this instance, so the text uses the record syntax.
instance (Read a) => Read (ZipList a) where
  readsPrec precedence =
    readParen
      (precedence > 11)
      ( \input ->
          [ (ZipList values, rest)
          | ("ZipList", afterName) <- lex input,
            ("{", afterOpen) <- lex afterName,
            ("getZipList", afterField) <- lex afterOpen,
            ("=", afterEquals) <- lex afterField,
            (values, afterValues) <- readsPrec 0 afterEquals,
            ("}", rest) <- lex afterValues
          ]
      )

instance Foldable ZipList where
  foldr step initial (ZipList values) = foldr step initial values
  length (ZipList values) = length values
  null (ZipList values) = null values

instance Traversable ZipList where
  traverse function (ZipList values) = ZipList <$> traverse function values

instance Applicative ZipList where
  pure value = ZipList (repeatZipList value)
  ZipList functions <*> ZipList values = ZipList (applyZipList functions values)

-- | The empty list is the identity. The alternative appends the part of
-- the second list that goes past the first one, so the length of the
-- result is the longer length.
instance Alternative ZipList where
  empty = ZipList []
  ZipList left <|> ZipList right = ZipList (left ++ drop (length left) right)

repeatZipList :: a -> [a]
repeatZipList value = value : repeatZipList value

applyZipList :: [a -> b] -> [a] -> [b]
applyZipList [] _ = []
applyZipList _ [] = []
applyZipList (f : functions) (value : values) = f value : applyZipList functions values

-- GHC declares this instance beside 'Kleisli'. 'Control.Arrow' cannot
-- import this module, so the instance lives beside the class.
instance (Alternative m) => Alternative (Kleisli m a) where
  empty = Kleisli (const empty)
  Kleisli f <|> Kleisli g = Kleisli (\x -> f x <|> g x)

-- | A 'Const' is stored as the value it wraps.
instance (Storable a) => Storable (Const a b) where
  sizeOf value = sizeOf (getConst value)
  alignment value = alignment (getConst value)
  peek address = fmap Const (peek (castPtr address))
  poke address (Const value) = poke (castPtr address) value
