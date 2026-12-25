{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The product of two functors.
module Data.Functor.Product
  ( Product (..),
  )
where

import Control.Monad.Zip (MonadZip (..))
import Data.Data
import Data.Foldable (Foldable (..))
import Data.Functor.Classes (Eq1 (..), Ord1 (..), Read1 (..), Show1 (..))
import Data.Monoid (Monoid (..))
import Data.Traversable (Traversable (..))
import GHC.Generics hiding (Prefix)
import GHC.Internal.Base (Alternative (..))
import GHC.Internal.Base (Alternative (..), MonadPlus (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), String, ($), (++), (.))
import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Semigroup.Internal (Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..), showChar, showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.Prim.MonadFix (MonadFix (..))
import GHC.Prim.Read (ReadS)
import GHC.Types (Type)

-- | The product of two functors.
-- A 'Pair' holds one value of each functor.
-- Functor operations act on both parts.
data Product (f :: k -> Type) (g :: k -> Type) (a :: k) = Pair (f a) (g a)

instance (Eq1 f, Eq1 g) => Eq1 (Product f g) where
  liftEq eq (Pair leftFirst leftSecond) (Pair rightFirst rightSecond) =
    liftEq eq leftFirst rightFirst && liftEq eq leftSecond rightSecond

instance (Ord1 f, Ord1 g) => Ord1 (Product f g) where
  liftCompare comp (Pair leftFirst leftSecond) (Pair rightFirst rightSecond) =
    case liftCompare comp leftFirst rightFirst of
      EQ -> liftCompare comp leftSecond rightSecond
      other -> other

instance (Eq (f a), Eq (g a)) => Eq (Product f g a) where
  Pair leftFirst leftSecond == Pair rightFirst rightSecond =
    leftFirst == rightFirst && leftSecond == rightSecond
  left /= right = not (left == right)

instance (Ord (f a), Ord (g a)) => Ord (Product f g a) where
  compare = compareProduct
  left < right = productComparisonLess (compareProduct left right)
  left <= right = productComparisonLessOrEqual (compareProduct left right)
  left > right = productComparisonGreater (compareProduct left right)
  left >= right = productComparisonGreaterOrEqual (compareProduct left right)
  max left right = productComparisonMax (compareProduct left right) left right
  min left right = productComparisonMin (compareProduct left right) left right

instance (Read (f a), Read (g a)) => Read (Product f g a) where
  readsPrec precedence = readParen (precedence > 10) readProduct

instance (Show (f a), Show (g a)) => Show (Product f g a) where
  showsPrec precedence (Pair first second) =
    showParen
      (precedence > 10)
      (showString "Pair " . showsPrec 11 first . showChar ' ' . showsPrec 11 second)

instance (Functor f, Functor g) => Functor (Product f g) where
  fmap f (Pair first second) = Pair (fmap f first) (fmap f second)

instance (Foldable f, Foldable g) => Foldable (Product f g) where
  foldMap f (Pair first second) = foldMap f first `mappend` foldMap f second
  foldr f initial (Pair first second) = foldr f (foldr f initial second) first
  foldl f initial (Pair first second) = foldl f (foldl f initial first) second

instance (Traversable f, Traversable g) => Traversable (Product f g) where
  traverse f (Pair first second) = fmap Pair (traverse f first) <*> traverse f second

instance (Applicative f, Applicative g) => Applicative (Product f g) where
  pure value = Pair (pure value) (pure value)
  Pair firstFunctions secondFunctions <*> Pair firstValues secondValues =
    Pair (firstFunctions <*> firstValues) (secondFunctions <*> secondValues)

instance (Alternative f, Alternative g) => Alternative (Product f g) where
  empty = Pair empty empty
  Pair leftFirst leftSecond <|> Pair rightFirst rightSecond =
    Pair (leftFirst <|> rightFirst) (leftSecond <|> rightSecond)

instance (Monad f, Monad g) => Monad (Product f g) where
  Pair first second >>= next = Pair (first >>= firstProduct . next) (second >>= secondProduct . next)

instance (Semigroup (f a), Semigroup (g a)) => Semigroup (Product f g a) where
  Pair leftFirst leftSecond <> Pair rightFirst rightSecond =
    Pair (leftFirst <> rightFirst) (leftSecond <> rightSecond)

instance (Monoid (f a), Monoid (g a)) => Monoid (Product f g a) where
  mempty = Pair mempty mempty

firstProduct :: Product f g a -> f a
firstProduct (Pair first _) = first

secondProduct :: Product f g a -> g a
secondProduct (Pair _ second) = second

compareProduct :: (Ord (f a), Ord (g a)) => Product f g a -> Product f g a -> Ordering
compareProduct (Pair leftFirst leftSecond) (Pair rightFirst rightSecond) =
  case compare leftFirst rightFirst of
    LT -> LT
    EQ -> compare leftSecond rightSecond
    GT -> GT

productComparisonLess :: Ordering -> Bool
productComparisonLess LT = True
productComparisonLess _ = False

productComparisonLessOrEqual :: Ordering -> Bool
productComparisonLessOrEqual GT = False
productComparisonLessOrEqual _ = True

productComparisonGreater :: Ordering -> Bool
productComparisonGreater GT = True
productComparisonGreater _ = False

productComparisonGreaterOrEqual :: Ordering -> Bool
productComparisonGreaterOrEqual LT = False
productComparisonGreaterOrEqual _ = True

productComparisonMax :: Ordering -> a -> a -> a
productComparisonMax GT left _ = left
productComparisonMax _ _ right = right

productComparisonMin :: Ordering -> a -> a -> a
productComparisonMin GT _ right = right
productComparisonMin _ left _ = left

readProduct :: (Read (f a), Read (g a)) => ReadS (Product f g a)
readProduct input =
  case lex input of
    (constructor, afterConstructor) : _ ->
      case constructor == "Pair" of
        True -> readProductFirst (readsPrec 11 afterConstructor)
        False -> []
    [] -> []

readProductFirst :: (Read (g a)) => [(f a, String)] -> [(Product f g a, String)]
readProductFirst [] = []
readProductFirst ((first, afterFirst) : firstResults) =
  readProductSecond first (readsPrec 11 afterFirst) ++ readProductFirst firstResults

readProductSecond :: f a -> [(g a, String)] -> [(Product f g a, String)]
readProductSecond _ [] = []
readProductSecond first ((second, rest) : secondResults) =
  (Pair first second, rest) : readProductSecond first secondResults

instance (MonadPlus f, MonadPlus g) => MonadPlus (Product f g) where
  mzero = Pair mzero mzero
  mplus (Pair a b) (Pair c d) = Pair (mplus a c) (mplus b d)

instance (MonadFix f, MonadFix g) => MonadFix (Product f g) where
  mfix f = Pair (mfix (firstProduct . f)) (mfix (secondProduct . f))

instance (Show1 f, Show1 g) => Show1 (Product f g) where
  liftShowsPrec sp sl precedence (Pair first second) =
    showParen
      (precedence > 10)
      (showString "Pair " . liftShowsPrec sp sl 11 first . showChar ' ' . liftShowsPrec sp sl 11 second)

instance (Read1 f, Read1 g) => Read1 (Product f g) where
  liftReadsPrec rp rl precedence = readParen (precedence > 10) $ \input ->
    [(Pair first second, rest) | (name, afterName) <- lex input, name == "Pair", (first, afterFirst) <- liftReadsPrec rp rl 11 afterName, (second, rest) <- liftReadsPrec rp rl 11 afterFirst]

instance (MonadZip f, MonadZip g) => MonadZip (Product f g) where
  mzipWith f (Pair leftFirst leftSecond) (Pair rightFirst rightSecond) =
    Pair (mzipWith f leftFirst rightFirst) (mzipWith f leftSecond rightSecond)

instance Generic (Product f g a) where
  type Rep (Product f g a) = D1 ('MetaData "Product" "Data.Functor.Product" "base" 'False :: Meta) (C1 ('MetaCons "Pair" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 (f a)) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 (g a))))
  from (Pair x y) = M1 (M1 (M1 (K1 x) :*: M1 (K1 y)))
  to r = case unM1 (unM1 r) of
    x :*: y -> Pair (unK1 (unM1 x)) (unK1 (unM1 y))

instance Generic1 (Product f g) where
  type Rep1 (Product f g) = D1 ('MetaData "Product" "Data.Functor.Product" "base" 'False :: Meta) (C1 ('MetaCons "Pair" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec1 f) :*: S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec1 g)))
  from1 (Pair x y) = M1 (M1 (M1 (Rec1 x) :*: M1 (Rec1 y)))
  to1 r = case unM1 (unM1 r) of
    x :*: y -> Pair (unRec1 (unM1 x)) (unRec1 (unM1 y))

instance forall k (f :: k -> Type) (g :: k -> Type) (a :: k). (Typeable k, Typeable f, Typeable g, Typeable a, Data (f a), Data (g a)) => Data (Product f g a) where
  gfoldl k z (Pair x y) = z Pair `k` x `k` y
  gunfold k z _ = k (k (z Pair))
  toConstr _ = productPairConstr
  dataTypeOf _ = productDataType

productPairConstr :: Constr
productPairConstr = mkConstr productDataType "Pair" [] Prefix

productDataType :: DataType
productDataType = mkDataType "Data.Functor.Product.Product" [productPairConstr]
