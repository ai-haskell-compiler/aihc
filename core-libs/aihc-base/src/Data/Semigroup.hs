{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Semigroups and the newtype wrappers for them.
module Data.Semigroup
  ( Semigroup (..),
    stimesMonoid,
    stimesIdempotent,
    stimesIdempotentMonoid,
    mtimesDefault,
    cycle1,
    diff,
    Min (..),
    Max (..),
    First (..),
    Last (..),
    WrappedMonoid (..),
    Dual (..),
    Endo (..),
    All (..),
    Any (..),
    Sum (..),
    Product (..),
    Arg (..),
    ArgMin,
    ArgMax,
  )
where

import Control.Monad.Fix (MonadFix (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Data
import Data.Function (fix)
import GHC.Generics hiding (Prefix)
import GHC.Types (Symbol)
import Data.Semigroup.Internal
  ( All (..),
    Any (..),
    Dual (..),
    Endo (..),
    Product (..),
    Semigroup (..),
    Sum (..),
    stimesIdempotent,
    stimesIdempotentMonoid,
    stimesMonoid,
  )
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Integral (..))
import GHC.Internal.Show (Show (..))

-- | Repeat a value @n@ times. A count of zero gives 'mempty'.
mtimesDefault :: (Integral b, Monoid a) => b -> a -> a
mtimesDefault n x
  | n == 0 = mempty
  | otherwise = stimes n x

-- | Repeat a value without end.
cycle1 :: (Semigroup m) => m -> m
cycle1 xs = xs'
  where
    xs' = xs <> xs'

-- | Change a value into the 'Endo' that adds the value on the left.
diff :: (Semigroup m) => m -> Endo m
diff = Endo . (<>)

-- | A semigroup that keeps the least value.
-- '<>' is 'min'.
newtype Min a = Min {getMin :: a}
  deriving newtype (Num)

-- | A semigroup that keeps the greatest value.
-- '<>' is 'max'.
newtype Max a = Max {getMax :: a}
  deriving newtype (Num)

-- | A semigroup that keeps the first value.
-- '<>' returns its left argument.
newtype First a = First {getFirst :: a}

-- | A semigroup that keeps the last value.
-- '<>' returns its right argument.
newtype Last a = Last {getLast :: a}

-- | A wrapper that makes a 'Monoid' into a 'Semigroup'.
-- '<>' is 'mappend' of the wrapped type.
newtype WrappedMonoid m = WrapMonoid {unwrapMonoid :: m}

-- | A key and a value.
-- Comparison uses only the key.
-- For equal keys, 'min' and 'max' return the left argument.
data Arg a b = Arg a b

-- | A 'Min' of 'Arg' values.
-- Use it to find the least key together with its value.
type ArgMin a b = Min (Arg a b)

-- | A 'Max' of 'Arg' values.
-- Use it to find the greatest key together with its value.
type ArgMax a b = Max (Arg a b)

instance (Ord a) => Semigroup (Min a) where
  Min left <> Min right = Min (min left right)

instance (Ord a) => Semigroup (Max a) where
  Max left <> Max right = Max (max left right)

instance Semigroup (First a) where
  left <> _ = left

instance Semigroup (Last a) where
  _ <> right = right

instance (Monoid m) => Semigroup (WrappedMonoid m) where
  WrapMonoid left <> WrapMonoid right = WrapMonoid (mappend left right)

deriving stock instance (Bounded a) => Bounded (Min a)

deriving stock instance (Bounded a) => Bounded (Max a)

deriving stock instance (Bounded a) => Bounded (First a)

deriving stock instance (Bounded a) => Bounded (Last a)

deriving stock instance (Bounded m) => Bounded (WrappedMonoid m)

deriving stock instance (Show a) => Show (Min a)

deriving stock instance (Show a) => Show (Max a)

deriving stock instance (Show a) => Show (First a)

deriving stock instance (Show a) => Show (Last a)

deriving stock instance (Show m) => Show (WrappedMonoid m)

deriving stock instance (Show a, Show b) => Show (Arg a b)

deriving stock instance (Read a) => Read (Min a)

deriving stock instance (Read a) => Read (Max a)

deriving stock instance (Read a) => Read (First a)

deriving stock instance (Read a) => Read (Last a)

deriving stock instance (Read m) => Read (WrappedMonoid m)

deriving stock instance (Read a, Read b) => Read (Arg a b)

instance (Enum a) => Enum (Min a) where
  succ (Min a) = Min (succ a)
  pred (Min a) = Min (pred a)
  toEnum = Min . toEnum
  fromEnum = fromEnum . getMin
  enumFrom (Min a) = fmap Min (enumFrom a)
  enumFromThen (Min a) (Min b) = fmap Min (enumFromThen a b)
  enumFromTo (Min a) (Min b) = fmap Min (enumFromTo a b)
  enumFromThenTo (Min a) (Min b) (Min c) = fmap Min (enumFromThenTo a b c)

instance (Enum a) => Enum (Max a) where
  succ (Max a) = Max (succ a)
  pred (Max a) = Max (pred a)
  toEnum = Max . toEnum
  fromEnum = fromEnum . getMax
  enumFrom (Max a) = fmap Max (enumFrom a)
  enumFromThen (Max a) (Max b) = fmap Max (enumFromThen a b)
  enumFromTo (Max a) (Max b) = fmap Max (enumFromTo a b)
  enumFromThenTo (Max a) (Max b) (Max c) = fmap Max (enumFromThenTo a b c)

instance (Enum a) => Enum (First a) where
  succ (First a) = First (succ a)
  pred (First a) = First (pred a)
  toEnum = First . toEnum
  fromEnum = fromEnum . getFirst
  enumFrom (First a) = fmap First (enumFrom a)
  enumFromThen (First a) (First b) = fmap First (enumFromThen a b)
  enumFromTo (First a) (First b) = fmap First (enumFromTo a b)
  enumFromThenTo (First a) (First b) (First c) = fmap First (enumFromThenTo a b c)

instance (Enum a) => Enum (Last a) where
  succ (Last a) = Last (succ a)
  pred (Last a) = Last (pred a)
  toEnum = Last . toEnum
  fromEnum = fromEnum . getLast
  enumFrom (Last a) = fmap Last (enumFrom a)
  enumFromThen (Last a) (Last b) = fmap Last (enumFromThen a b)
  enumFromTo (Last a) (Last b) = fmap Last (enumFromTo a b)
  enumFromThenTo (Last a) (Last b) (Last c) = fmap Last (enumFromThenTo a b c)

instance (Enum a) => Enum (WrappedMonoid a) where
  succ (WrapMonoid a) = WrapMonoid (succ a)
  pred (WrapMonoid a) = WrapMonoid (pred a)
  toEnum = WrapMonoid . toEnum
  fromEnum = fromEnum . unwrapMonoid
  enumFrom (WrapMonoid a) = fmap WrapMonoid (enumFrom a)
  enumFromThen (WrapMonoid a) (WrapMonoid b) = fmap WrapMonoid (enumFromThen a b)
  enumFromTo (WrapMonoid a) (WrapMonoid b) = fmap WrapMonoid (enumFromTo a b)
  enumFromThenTo (WrapMonoid a) (WrapMonoid b) (WrapMonoid c) =
    fmap WrapMonoid (enumFromThenTo a b c)

instance MonadFix Min where
  mfix f = fix (f . getMin)

instance MonadFix Max where
  mfix f = fix (f . getMax)

instance MonadFix First where
  mfix f = fix (f . getFirst)

instance MonadFix Last where
  mfix f = fix (f . getLast)

-- | Each of these wrappers only changes how values combine, so its 'Eq' and
-- 'Ord' are those of the value it wraps.
instance (Eq a) => Eq (Min a) where
  Min left == Min right = left == right
  Min left /= Min right = left /= right

instance (Ord a) => Ord (Min a) where
  compare (Min left) (Min right) = compare left right
  Min left < Min right = left < right
  Min left <= Min right = left <= right
  Min left > Min right = left > right
  Min left >= Min right = left >= right
  max (Min left) (Min right) = Min (max left right)
  min (Min left) (Min right) = Min (min left right)

instance (Eq a) => Eq (Max a) where
  Max left == Max right = left == right
  Max left /= Max right = left /= right

instance (Ord a) => Ord (Max a) where
  compare (Max left) (Max right) = compare left right
  Max left < Max right = left < right
  Max left <= Max right = left <= right
  Max left > Max right = left > right
  Max left >= Max right = left >= right
  max (Max left) (Max right) = Max (max left right)
  min (Max left) (Max right) = Max (min left right)

instance (Eq a) => Eq (First a) where
  First left == First right = left == right
  First left /= First right = left /= right

instance (Ord a) => Ord (First a) where
  compare (First left) (First right) = compare left right
  First left < First right = left < right
  First left <= First right = left <= right
  First left > First right = left > right
  First left >= First right = left >= right
  max (First left) (First right) = First (max left right)
  min (First left) (First right) = First (min left right)

instance (Eq a) => Eq (Last a) where
  Last left == Last right = left == right
  Last left /= Last right = left /= right

instance (Ord a) => Ord (Last a) where
  compare (Last left) (Last right) = compare left right
  Last left < Last right = left < right
  Last left <= Last right = left <= right
  Last left > Last right = left > right
  Last left >= Last right = left >= right
  max (Last left) (Last right) = Last (max left right)
  min (Last left) (Last right) = Last (min left right)

instance (Eq m) => Eq (WrappedMonoid m) where
  WrapMonoid left == WrapMonoid right = left == right
  WrapMonoid left /= WrapMonoid right = left /= right

instance (Ord m) => Ord (WrappedMonoid m) where
  compare (WrapMonoid left) (WrapMonoid right) = compare left right
  WrapMonoid left < WrapMonoid right = left < right
  WrapMonoid left <= WrapMonoid right = left <= right
  WrapMonoid left > WrapMonoid right = left > right
  WrapMonoid left >= WrapMonoid right = left >= right
  max (WrapMonoid left) (WrapMonoid right) = WrapMonoid (max left right)
  min (WrapMonoid left) (WrapMonoid right) = WrapMonoid (min left right)

instance (Eq a) => Eq (Arg a b) where
  Arg left _ == Arg right _ = left == right
  Arg left _ /= Arg right _ = left /= right

instance (Ord a) => Ord (Arg a b) where
  compare (Arg left _) (Arg right _) = compare left right
  left < right = compare left right == LT
  left <= right = compare left right /= GT
  left > right = compare left right == GT
  left >= right = compare left right /= LT
  min left@(Arg leftKey _) right@(Arg rightKey _) =
    case leftKey <= rightKey of
      True -> left
      False -> right
  max left@(Arg leftKey _) right@(Arg rightKey _) =
    case leftKey >= rightKey of
      True -> left
      False -> right

instance Functor Min where
  fmap f (Min value) = Min (f value)

instance Functor Max where
  fmap f (Max value) = Max (f value)

instance Functor First where
  fmap f (First value) = First (f value)

instance Functor Last where
  fmap f (Last value) = Last (f value)

instance Functor (Arg a) where
  fmap f (Arg key value) = Arg key (f value)

instance Bifunctor Arg where
  bimap f g (Arg key value) = Arg (f key) (g value)

instance Applicative Min where
  pure = Min
  Min f <*> Min value = Min (f value)

instance Monad Min where
  Min value >>= f = f value

instance Foldable Min where
  foldr f initial (Min value) = f value initial
  foldl f initial (Min value) = f initial value
  toList (Min value) = [value]
  null _ = False

instance Traversable Min where
  traverse f (Min value) = fmap Min (f value)

instance Applicative Max where
  pure = Max
  Max f <*> Max value = Max (f value)

instance Monad Max where
  Max value >>= f = f value

instance Foldable Max where
  foldr f initial (Max value) = f value initial
  foldl f initial (Max value) = f initial value
  toList (Max value) = [value]
  null _ = False

instance Traversable Max where
  traverse f (Max value) = fmap Max (f value)

instance Applicative First where
  pure = First
  First f <*> First value = First (f value)

instance Monad First where
  First value >>= f = f value

instance Foldable First where
  foldr f initial (First value) = f value initial
  foldl f initial (First value) = f initial value
  toList (First value) = [value]
  null _ = False

instance Traversable First where
  traverse f (First value) = fmap First (f value)

instance Applicative Last where
  pure = Last
  Last f <*> Last value = Last (f value)

instance Monad Last where
  Last value >>= f = f value

instance Foldable Last where
  foldr f initial (Last value) = f value initial
  foldl f initial (Last value) = f initial value
  toList (Last value) = [value]
  null _ = False

instance Traversable Last where
  traverse f (Last value) = fmap Last (f value)

instance Foldable (Arg a) where
  foldr f initial (Arg _ value) = f value initial
  foldl f initial (Arg _ value) = f initial value
  toList (Arg _ value) = [value]
  null _ = False

instance Traversable (Arg a) where
  traverse f (Arg key value) = fmap (Arg key) (f value)

instance (Ord a, Bounded a) => Monoid (Min a) where
  mempty = Min maxBound

instance (Ord a, Bounded a) => Monoid (Max a) where
  mempty = Max minBound

deriving newtype instance (Monoid m) => Monoid (WrappedMonoid m)

-- The same type synonyms as in "GHC.Generics", for the instances below.
type MetaD (n :: Symbol) (m :: Symbol) (p :: Symbol) = ('MetaData n m p 'False :: Meta)

type MetaC (n :: Symbol) = ('MetaCons n 'PrefixI 'False :: Meta)

type MetaS = ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta)

type MetaField (n :: Symbol) = ('MetaSel ('Just n) 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta)

instance Generic (Arg a b) where
  type Rep (Arg a b) = D1 (MetaD "Arg" "Data.Semigroup" "base") (C1 (MetaC "Arg") (S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)))
  from (Arg a b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to r = case unM1 (unM1 r) of
    a :*: b -> Arg (unK1 (unM1 a)) (unK1 (unM1 b))

instance Generic (Min a) where
  type
    Rep (Min a) =
      D1
        ('MetaData "Min" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Min" 'PrefixI 'True :: Meta) (S1 (MetaField "getMin") (Rec0 a)))
  from (Min x) = M1 (M1 (M1 (K1 x)))
  to r = Min (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Max a) where
  type
    Rep (Max a) =
      D1
        ('MetaData "Max" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Max" 'PrefixI 'True :: Meta) (S1 (MetaField "getMax") (Rec0 a)))
  from (Max x) = M1 (M1 (M1 (K1 x)))
  to r = Max (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (First a) where
  type
    Rep (First a) =
      D1
        ('MetaData "First" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") (Rec0 a)))
  from (First x) = M1 (M1 (M1 (K1 x)))
  to r = First (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Last a) where
  type
    Rep (Last a) =
      D1
        ('MetaData "Last" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") (Rec0 a)))
  from (Last x) = M1 (M1 (M1 (K1 x)))
  to r = Last (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (WrappedMonoid m) where
  type
    Rep (WrappedMonoid m) =
      D1
        ('MetaData "WrappedMonoid" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonoid" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonoid") (Rec0 m)))
  from (WrapMonoid x) = M1 (M1 (M1 (K1 x)))
  to r = WrapMonoid (unK1 (unM1 (unM1 (unM1 r))))

instance (Data a) => Data (Min a) where
  gfoldl k z (Min x) = z Min `k` x
  gunfold k z _ = k (z Min)
  toConstr _ = minConstr
  dataTypeOf _ = minDataType
  dataCast1 f = gcast1 f

minConstr :: Constr
minConstr = mkConstr minDataType "Min" ["getMin"] Prefix

minDataType :: DataType
minDataType = mkDataType "Data.Semigroup.Min" [minConstr]

instance (Data a) => Data (Max a) where
  gfoldl k z (Max x) = z Max `k` x
  gunfold k z _ = k (z Max)
  toConstr _ = maxConstr
  dataTypeOf _ = maxDataType
  dataCast1 f = gcast1 f

maxConstr :: Constr
maxConstr = mkConstr maxDataType "Max" ["getMax"] Prefix

maxDataType :: DataType
maxDataType = mkDataType "Data.Semigroup.Max" [maxConstr]

instance (Data a) => Data (First a) where
  gfoldl k z (First x) = z First `k` x
  gunfold k z _ = k (z First)
  toConstr _ = firstConstr
  dataTypeOf _ = firstDataType
  dataCast1 f = gcast1 f

firstConstr :: Constr
firstConstr = mkConstr firstDataType "First" ["getFirst"] Prefix

firstDataType :: DataType
firstDataType = mkDataType "Data.Semigroup.First" [firstConstr]

instance (Data a) => Data (Last a) where
  gfoldl k z (Last x) = z Last `k` x
  gunfold k z _ = k (z Last)
  toConstr _ = lastConstr
  dataTypeOf _ = lastDataType
  dataCast1 f = gcast1 f

lastConstr :: Constr
lastConstr = mkConstr lastDataType "Last" ["getLast"] Prefix

lastDataType :: DataType
lastDataType = mkDataType "Data.Semigroup.Last" [lastConstr]

instance (Data m) => Data (WrappedMonoid m) where
  gfoldl k z (WrapMonoid x) = z WrapMonoid `k` x
  gunfold k z _ = k (z WrapMonoid)
  toConstr _ = wrapMonoidConstr
  dataTypeOf _ = wrappedMonoidDataType
  dataCast1 f = gcast1 f

wrapMonoidConstr :: Constr
wrapMonoidConstr = mkConstr wrappedMonoidDataType "WrapMonoid" ["unwrapMonoid"] Prefix

wrappedMonoidDataType :: DataType
wrappedMonoidDataType = mkDataType "Data.Semigroup.WrappedMonoid" [wrapMonoidConstr]

instance (Data a, Data b) => Data (Arg a b) where
  gfoldl k z (Arg a b) = z Arg `k` a `k` b
  gunfold k z _ = k (k (z Arg))
  toConstr _ = argConstr
  dataTypeOf _ = argDataType
  dataCast2 f = gcast2 f

argConstr :: Constr
argConstr = mkConstr argDataType "Arg" [] Prefix

argDataType :: DataType
argDataType = mkDataType "Data.Semigroup.Arg" [argConstr]

instance Generic1 Min where
  type
    Rep1 Min =
      D1
        ('MetaData "Min" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Min" 'PrefixI 'True :: Meta) (S1 (MetaField "getMin") Par1))
  from1 (Min x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Min (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Max where
  type
    Rep1 Max =
      D1
        ('MetaData "Max" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Max" 'PrefixI 'True :: Meta) (S1 (MetaField "getMax") Par1))
  from1 (Max x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Max (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 First where
  type
    Rep1 First =
      D1
        ('MetaData "First" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") Par1))
  from1 (First x) = M1 (M1 (M1 (Par1 x)))
  to1 r = First (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Last where
  type
    Rep1 Last =
      D1
        ('MetaData "Last" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") Par1))
  from1 (Last x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Last (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 WrappedMonoid where
  type
    Rep1 WrappedMonoid =
      D1
        ('MetaData "WrappedMonoid" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonoid" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonoid") Par1))
  from1 (WrapMonoid x) = M1 (M1 (M1 (Par1 x)))
  to1 r = WrapMonoid (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 (Arg a) where
  type Rep1 (Arg a) = D1 (MetaD "Arg" "Data.Semigroup" "base") (C1 (MetaC "Arg") (S1 MetaS (Rec0 a) :*: S1 MetaS Par1))
  from1 (Arg a b) = M1 (M1 (M1 (K1 a) :*: M1 (Par1 b)))
  to1 r = case unM1 (unM1 r) of
    a :*: b -> Arg (unK1 (unM1 a)) (unPar1 (unM1 b))
