-- | The 'Semigroup' and 'Monoid' classes and their wrapper types.
module GHC.Internal.Data.Semigroup.Internal
  ( Semigroup (..),
    Monoid (..),
    stimesDefault,
    stimesMonoid,
    stimesIdempotent,
    stimesIdempotentMonoid,
    Dual (..),
    Endo (..),
    All (..),
    Any (..),
    Sum (..),
    Product (..),
  )
where

import GHC.Internal.Data.Bool (Bool (..), (&&), (||))
import GHC.Internal.Data.Either (Either (..))
import Data.Proxy (Proxy (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Base (Applicative (..), Functor (..), List (..), Maybe (..), Monad (..), id, (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.NonEmpty (NonEmpty (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (Integral)
import GHC.Tuple (Solo (..))
import GHC.Types (IO)

-- | Types with an associative binary operation.
-- The law is @(x <> y) <> z == x <> (y <> z)@.
class Semigroup a where
  -- | Combine two values. The operation is associative.
  (<>) :: a -> a -> a
  -- | Combine a non-empty list of values with '<>'.
  sconcat :: NonEmpty a -> a
  -- | Combine a value with itself a given number of times.
  -- The number must be positive.
  stimes :: (Integral b) => b -> a -> a

  {-# MINIMAL (<>) | sconcat #-}
  left <> right = sconcat (left :| [right])
  sconcat (value :| values) = sconcatList value values
  stimes = stimesDefault

infixr 6 <>

-- | Semigroups with an identity element.
-- The laws are @mempty <> x == x@ and @x <> mempty == x@.
class (Semigroup a) => Monoid a where
  -- | The identity of '<>'.
  mempty :: a
  -- | Combine two values. The default is '<>'. Do not define it in a new instance.
  mappend :: a -> a -> a
  -- | Combine a list of values with '<>'. An empty list gives 'mempty'.
  mconcat :: [a] -> a

  {-# MINIMAL mempty | mconcat #-}
  mempty = mconcat []
  mappend = (<>)
  mconcat = foldMonoid

sconcatList :: (Semigroup a) => a -> [a] -> a
sconcatList value [] = value
sconcatList value (next : rest) = value <> sconcatList next rest

foldMonoid :: (Monoid a) => [a] -> a
foldMonoid [] = mempty
foldMonoid (value : values) = value <> foldMonoid values

-- | Repeat a semigroup value a positive number of times.
stimesDefault :: (Integral b, Semigroup a) => b -> a -> a
stimesDefault count value =
  if count <= 0
    then errorWithoutStackTrace "stimes: positive multiplier expected"
    else stimesPositive count value

stimesPositive :: (Integral b, Semigroup a) => b -> a -> a
stimesPositive count value =
  if count == 1
    then value
    else value <> stimesPositive (count - 1) value

-- | Repeat a monoid value a non-negative number of times.
stimesMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesMonoid count value =
  case compare count 0 of
    LT -> errorWithoutStackTrace "stimesMonoid: negative multiplier"
    EQ -> mempty
    GT -> stimesPositive count value

-- | Repeat an idempotent semigroup value.
-- For a positive count, return the value.
-- For a count of zero or less, raise an error.
stimesIdempotent :: (Integral b) => b -> a -> a
stimesIdempotent count value =
  if count <= 0
    then errorWithoutStackTrace "stimesIdempotent: positive multiplier expected"
    else value

-- | Repeat an idempotent monoid value.
-- For a positive count, return the value.
-- For a count of zero, return 'mempty'.
-- For a negative count, raise an error.
stimesIdempotentMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesIdempotentMonoid count value =
  case compare count 0 of
    LT -> errorWithoutStackTrace "stimesIdempotentMonoid: negative multiplier"
    EQ -> mempty
    GT -> value

instance Semigroup [a] where
  (<>) = appendList

appendList :: [a] -> [a] -> [a]
appendList [] right = right
appendList (value : values) right = value : appendList values right

instance Monoid [a] where
  mempty = []

instance (Semigroup a) => Semigroup (Maybe a) where
  Nothing <> value = value
  value <> Nothing = value
  Just left <> Just right = Just (left <> right)

instance (Semigroup a) => Monoid (Maybe a) where
  mempty = Nothing

instance Semigroup () where
  _ <> _ = ()

instance Monoid () where
  mempty = ()

instance (Semigroup a, Semigroup b) => Semigroup (a, b) where
  (leftA, leftB) <> (rightA, rightB) = (leftA <> rightA, leftB <> rightB)

instance (Monoid a, Monoid b) => Monoid (a, b) where
  mempty = (mempty, mempty)

instance (Semigroup a, Semigroup b, Semigroup c) => Semigroup (a, b, c) where
  (leftA, leftB, leftC) <> (rightA, rightB, rightC) = (leftA <> rightA, leftB <> rightB, leftC <> rightC)

instance (Monoid a, Monoid b, Monoid c) => Monoid (a, b, c) where
  mempty = (mempty, mempty, mempty)

instance (Semigroup a, Semigroup b, Semigroup c, Semigroup d) => Semigroup (a, b, c, d) where
  (leftA, leftB, leftC, leftD) <> (rightA, rightB, rightC, rightD) = (leftA <> rightA, leftB <> rightB, leftC <> rightC, leftD <> rightD)

instance (Monoid a, Monoid b, Monoid c, Monoid d) => Monoid (a, b, c, d) where
  mempty = (mempty, mempty, mempty, mempty)

instance (Semigroup a, Semigroup b, Semigroup c, Semigroup d, Semigroup e) => Semigroup (a, b, c, d, e) where
  (leftA, leftB, leftC, leftD, leftE) <> (rightA, rightB, rightC, rightD, rightE) = (leftA <> rightA, leftB <> rightB, leftC <> rightC, leftD <> rightD, leftE <> rightE)

instance (Monoid a, Monoid b, Monoid c, Monoid d, Monoid e) => Monoid (a, b, c, d, e) where
  mempty = (mempty, mempty, mempty, mempty, mempty)

instance Semigroup Ordering where
  LT <> _ = LT
  EQ <> right = right
  GT <> _ = GT

instance Monoid Ordering where
  mempty = EQ

instance Semigroup (Either a b) where
  Left _ <> right = right
  left <> _ = left
  stimes = stimesIdempotent

instance (Semigroup b) => Semigroup (a -> b) where
  (left <> right) value = left value <> right value

instance (Monoid b) => Monoid (a -> b) where
  mempty _ = mempty

instance Semigroup (Proxy s) where
  _ <> _ = Proxy

instance Monoid (Proxy s) where
  mempty = Proxy

instance (Semigroup a) => Semigroup (Solo a) where
  MkSolo left <> MkSolo right = MkSolo (left <> right)

instance (Monoid a) => Monoid (Solo a) where
  mempty = MkSolo mempty

-- | The wrappers that only change how values combine live here so that both
-- "Data.Monoid" and "Data.Semigroup" can re-export them.
newtype Dual a = Dual {getDual :: a}

-- | A function from a type to itself. The values combine by function
-- composition, and the identity function is the empty value.
newtype Endo a = Endo {appEndo :: a -> a}

-- | A monoid on 'Bool' under 'and'.
-- 'mempty' is @All True@.
newtype All = All {getAll :: Bool}

-- | A monoid on 'Bool' under 'or'.
-- 'mempty' is @Any False@.
newtype Any = Any {getAny :: Bool}

-- | A monoid on numbers under addition.
-- 'mempty' is @Sum 0@.
newtype Sum a = Sum {getSum :: a}

-- | A monoid on numbers under multiplication.
-- 'mempty' is @Product 1@.
newtype Product a = Product {getProduct :: a}

instance (Eq a) => Eq (Dual a) where
  Dual left == Dual right = left == right
  Dual left /= Dual right = left /= right

instance (Ord a) => Ord (Dual a) where
  compare (Dual left) (Dual right) = compare left right

instance Eq All where
  All left == All right = left == right
  All left /= All right = left /= right

instance Ord All where
  compare (All left) (All right) = compare left right

instance Eq Any where
  Any left == Any right = left == right
  Any left /= Any right = left /= right

instance Ord Any where
  compare (Any left) (Any right) = compare left right

instance (Eq a) => Eq (Sum a) where
  Sum left == Sum right = left == right
  Sum left /= Sum right = left /= right

instance (Ord a) => Ord (Sum a) where
  compare (Sum left) (Sum right) = compare left right

instance (Num a) => Num (Sum a) where
  Sum left + Sum right = Sum (left + right)
  Sum left - Sum right = Sum (left - right)
  Sum left * Sum right = Sum (left * right)
  negate (Sum value) = Sum (negate value)
  abs (Sum value) = Sum (abs value)
  signum (Sum value) = Sum (signum value)
  fromInteger value = Sum (fromInteger value)

instance (Eq a) => Eq (Product a) where
  Product left == Product right = left == right
  Product left /= Product right = left /= right

instance (Ord a) => Ord (Product a) where
  compare (Product left) (Product right) = compare left right

instance (Num a) => Num (Product a) where
  Product left + Product right = Product (left + right)
  Product left - Product right = Product (left - right)
  Product left * Product right = Product (left * right)
  negate (Product value) = Product (negate value)
  abs (Product value) = Product (abs value)
  signum (Product value) = Product (signum value)
  fromInteger value = Product (fromInteger value)

instance (Semigroup a) => Semigroup (Dual a) where
  Dual left <> Dual right = Dual (right <> left)

instance (Monoid a) => Monoid (Dual a) where
  mempty = Dual mempty

instance Semigroup (Endo a) where
  Endo outer <> Endo inner = Endo (outer . inner)

instance Monoid (Endo a) where
  mempty = Endo id

instance Semigroup All where
  All left <> All right = All (left && right)

instance Monoid All where
  mempty = All True

instance Semigroup Any where
  Any left <> Any right = Any (left || right)

instance Monoid Any where
  mempty = Any False

instance (Num a) => Semigroup (Sum a) where
  Sum left <> Sum right = Sum (left + right)

instance (Num a) => Monoid (Sum a) where
  mempty = Sum 0

instance (Num a) => Semigroup (Product a) where
  Product left <> Product right = Product (left * right)

instance (Num a) => Monoid (Product a) where
  mempty = Product 1

instance Functor Dual where
  fmap f (Dual value) = Dual (f value)

instance Functor Sum where
  fmap f (Sum value) = Sum (f value)

instance Functor Product where
  fmap f (Product value) = Product (f value)

instance Applicative Dual where
  pure = Dual
  Dual f <*> Dual value = Dual (f value)

instance Applicative Sum where
  pure = Sum
  Sum f <*> Sum value = Sum (f value)

instance Applicative Product where
  pure = Product
  Product f <*> Product value = Product (f value)

instance Monad Dual where
  Dual value >>= f = f value

instance Monad Sum where
  Sum value >>= f = f value

instance Monad Product where
  Product value >>= f = f value

instance (Semigroup a) => Semigroup (IO a) where
  left <> right = do
    first <- left
    second <- right
    pure (first <> second)

instance (Monoid a) => Monoid (IO a) where
  mempty = pure mempty

instance (Monoid a) => Applicative ((,) a) where
  pure value = (mempty, value)
  (leftLog, function) <*> (rightLog, value) = (leftLog <> rightLog, function value)

instance (Monoid a) => Monad ((,) a) where
  (leftLog, value) >>= next =
    case next value of
      (rightLog, result) -> (leftLog <> rightLog, result)

instance (Monoid a, Monoid b) => Applicative ((,,) a b) where
  pure value = (mempty, mempty, value)
  (leftA, leftB, function) <*> (rightA, rightB, value) = (leftA <> rightA, leftB <> rightB, function value)

instance (Monoid a, Monoid b) => Monad ((,,) a b) where
  (leftA, leftB, value) >>= next =
    case next value of
      (rightA, rightB, result) -> (leftA <> rightA, leftB <> rightB, result)

instance (Monoid a, Monoid b, Monoid c) => Applicative ((,,,) a b c) where
  pure value = (mempty, mempty, mempty, value)
  (leftA, leftB, leftC, function) <*> (rightA, rightB, rightC, value) =
    (leftA <> rightA, leftB <> rightB, leftC <> rightC, function value)

instance (Monoid a, Monoid b, Monoid c) => Monad ((,,,) a b c) where
  (leftA, leftB, leftC, value) >>= next =
    case next value of
      (rightA, rightB, rightC, result) -> (leftA <> rightA, leftB <> rightB, leftC <> rightC, result)
