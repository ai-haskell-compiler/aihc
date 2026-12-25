{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The sum of two functors.
module Data.Functor.Sum
  ( Sum (..),
  )
where

import Data.Data
import Data.Foldable (Foldable (..))
import Data.Functor.Classes (Eq1 (..), Ord1 (..), Read1 (..), Show1 (..))
import Data.Traversable (Traversable (..))
import GHC.Generics hiding (Prefix)
import GHC.Internal.Base (Functor (..), String, ($), (++), (.))
import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..), not)
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.Types (Type)

-- | The sum of two functors.
-- A value is 'InL' with a value of the first functor or 'InR' with a value of the second functor.
data Sum (f :: k -> Type) (g :: k -> Type) (a :: k) = InL (f a) | InR (g a)

instance (Eq1 f, Eq1 g) => Eq1 (Sum f g) where
  liftEq eq (InL left) (InL right) = liftEq eq left right
  liftEq _ (InL _) (InR _) = False
  liftEq _ (InR _) (InL _) = False
  liftEq eq (InR left) (InR right) = liftEq eq left right

instance (Ord1 f, Ord1 g) => Ord1 (Sum f g) where
  liftCompare comp (InL left) (InL right) = liftCompare comp left right
  liftCompare _ (InL _) (InR _) = LT
  liftCompare _ (InR _) (InL _) = GT
  liftCompare comp (InR left) (InR right) = liftCompare comp left right

instance (Eq (f a), Eq (g a)) => Eq (Sum f g a) where
  InL left == InL right = left == right
  InL _ == InR _ = False
  InR _ == InL _ = False
  InR left == InR right = left == right
  left /= right = not (left == right)

instance (Ord (f a), Ord (g a)) => Ord (Sum f g a) where
  compare = compareSum
  left < right = sumComparisonLess (compareSum left right)
  left <= right = sumComparisonLessOrEqual (compareSum left right)
  left > right = sumComparisonGreater (compareSum left right)
  left >= right = sumComparisonGreaterOrEqual (compareSum left right)
  max left right = sumComparisonMax (compareSum left right) left right
  min left right = sumComparisonMin (compareSum left right) left right

instance (Read (f a), Read (g a)) => Read (Sum f g a) where
  readsPrec precedence input =
    readParen (precedence > 10) readLeft input ++ readParen (precedence > 10) readRight input
    where
      readLeft source =
        case lex source of
          (constructor, afterConstructor) : _ ->
            case constructor == "InL" of
              True -> wrapLeftReads (readsPrec 11 afterConstructor)
              False -> []
          [] -> []
      readRight source =
        case lex source of
          (constructor, afterConstructor) : _ ->
            case constructor == "InR" of
              True -> wrapRightReads (readsPrec 11 afterConstructor)
              False -> []
          [] -> []

instance (Show (f a), Show (g a)) => Show (Sum f g a) where
  showsPrec precedence (InL value) =
    showParen (precedence > 10) (showString "InL " . showsPrec 11 value)
  showsPrec precedence (InR value) =
    showParen (precedence > 10) (showString "InR " . showsPrec 11 value)

instance (Functor f, Functor g) => Functor (Sum f g) where
  fmap f (InL value) = InL (fmap f value)
  fmap f (InR value) = InR (fmap f value)

instance (Foldable f, Foldable g) => Foldable (Sum f g) where
  foldMap f (InL value) = foldMap f value
  foldMap f (InR value) = foldMap f value
  foldr f initial (InL value) = foldr f initial value
  foldr f initial (InR value) = foldr f initial value
  foldl f initial (InL value) = foldl f initial value
  foldl f initial (InR value) = foldl f initial value

instance (Traversable f, Traversable g) => Traversable (Sum f g) where
  traverse f (InL value) = fmap InL (traverse f value)
  traverse f (InR value) = fmap InR (traverse f value)

compareSum :: (Ord (f a), Ord (g a)) => Sum f g a -> Sum f g a -> Ordering
compareSum (InL left) (InL right) = compare left right
compareSum (InL _) (InR _) = LT
compareSum (InR _) (InL _) = GT
compareSum (InR left) (InR right) = compare left right

sumComparisonLess :: Ordering -> Bool
sumComparisonLess LT = True
sumComparisonLess _ = False

sumComparisonLessOrEqual :: Ordering -> Bool
sumComparisonLessOrEqual GT = False
sumComparisonLessOrEqual _ = True

sumComparisonGreater :: Ordering -> Bool
sumComparisonGreater GT = True
sumComparisonGreater _ = False

sumComparisonGreaterOrEqual :: Ordering -> Bool
sumComparisonGreaterOrEqual LT = False
sumComparisonGreaterOrEqual _ = True

sumComparisonMax :: Ordering -> a -> a -> a
sumComparisonMax GT left _ = left
sumComparisonMax _ _ right = right

sumComparisonMin :: Ordering -> a -> a -> a
sumComparisonMin GT _ right = right
sumComparisonMin _ left _ = left

wrapLeftReads :: [(f a, String)] -> [(Sum f g a, String)]
wrapLeftReads [] = []
wrapLeftReads ((value, rest) : results) = (InL value, rest) : wrapLeftReads results

wrapRightReads :: [(g a, String)] -> [(Sum f g a, String)]
wrapRightReads [] = []
wrapRightReads ((value, rest) : results) = (InR value, rest) : wrapRightReads results

instance (Show1 f, Show1 g) => Show1 (Sum f g) where
  liftShowsPrec sp sl precedence (InL value) =
    showParen (precedence > 10) (showString "InL " . liftShowsPrec sp sl 11 value)
  liftShowsPrec sp sl precedence (InR value) =
    showParen (precedence > 10) (showString "InR " . liftShowsPrec sp sl 11 value)

instance (Read1 f, Read1 g) => Read1 (Sum f g) where
  liftReadsPrec rp rl precedence = readParen (precedence > 10) $ \input ->
    [(InL value, rest) | (name, afterName) <- lex input, name == "InL", (value, rest) <- liftReadsPrec rp rl 11 afterName]
      ++ [(InR value, rest) | (name, afterName) <- lex input, name == "InR", (value, rest) <- liftReadsPrec rp rl 11 afterName]

instance Generic (Sum f g a) where
  type Rep (Sum f g a) = D1 ('MetaData "Sum" "Data.Functor.Sum" "base" 'False :: Meta) (C1 ('MetaCons "InL" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 (f a))) :+: C1 ('MetaCons "InR" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 (g a))))
  from (InL x) = M1 (L1 (M1 (M1 (K1 x))))
  from (InR x) = M1 (R1 (M1 (M1 (K1 x))))
  to r = case unM1 r of
    L1 left -> InL (unK1 (unM1 (unM1 left)))
    R1 right -> InR (unK1 (unM1 (unM1 right)))

instance Generic1 (Sum f g) where
  type Rep1 (Sum f g) = D1 ('MetaData "Sum" "Data.Functor.Sum" "base" 'False :: Meta) (C1 ('MetaCons "InL" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec1 f)) :+: C1 ('MetaCons "InR" 'PrefixI 'False :: Meta) (S1 ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec1 g)))
  from1 (InL x) = M1 (L1 (M1 (M1 (Rec1 x))))
  from1 (InR x) = M1 (R1 (M1 (M1 (Rec1 x))))
  to1 r = case unM1 r of
    L1 left -> InL (unRec1 (unM1 (unM1 left)))
    R1 right -> InR (unRec1 (unM1 (unM1 right)))

instance forall k (f :: k -> Type) (g :: k -> Type) (a :: k). (Typeable k, Typeable f, Typeable g, Typeable a, Data (f a), Data (g a)) => Data (Sum f g a) where
  gfoldl k z (InL x) = z InL `k` x
  gfoldl k z (InR y) = z InR `k` y
  toConstr (InL _) = inLConstr
  toConstr (InR _) = inRConstr
  gunfold k z c = case constrIndex c of
    1 -> k (z InL)
    _ -> k (z InR)
  dataTypeOf _ = sumDataType

inLConstr :: Constr
inLConstr = mkConstr sumDataType "InL" [] Prefix

inRConstr :: Constr
inRConstr = mkConstr sumDataType "InR" [] Prefix

sumDataType :: DataType
sumDataType = mkDataType "Data.Functor.Sum.Sum" [inLConstr, inRConstr]
