{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}

-- The list methods keep their arguments: the arity pass reads the arity
-- from the body, and an eta-reduced alias is not inlined. The bang
-- pattern of listFoldl' also makes its eta reduction incorrect.

-- | The Foldable class and its instances for the core types. This module
-- does not import Prelude, so Prelude can export the class methods.
module GHC.Internal.Foldable
  ( Foldable (..),
    listFoldl',
    listLength,
  )
where

import Data.Proxy (Proxy (..))
import GHC.Internal.Base (Maybe (..), String, id, seq, (++), (.))
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.NonEmpty (NonEmpty (..))
import GHC.Internal.Data.Semigroup.Internal (Any (..), Dual (..), Monoid (..), Product (..), Semigroup (..), Sum (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Num (Num (..))
import GHC.Prim (Int#, (+#))
import GHC.Tuple (Solo (..))
import GHC.Types (Type)

-- | Structures that hold elements and that a fold can reduce.
-- An instance must define 'foldMap' or 'foldr'.
-- The law is @foldMap f == foldr (mappend . f) mempty@.
class Foldable (t :: Type -> Type) where
  -- | Combine the elements of a structure with '<>'.
  fold :: (Monoid m) => t m -> m
  -- | Map each element to a monoid and combine the results.
  -- The combine order is from left to right.
  foldMap :: (Monoid m) => (a -> m) -> t a -> m
  -- | The strict left-associated version of 'foldMap'.
  foldMap' :: (Monoid m) => (a -> m) -> t a -> m
  -- | Fold the structure from the right.
  -- @foldr f z [a, b]@ is @f a (f b z)@.
  -- The fold is lazy, so it can stop early if @f@ ignores its second argument.
  foldr :: (a -> b -> b) -> b -> t a -> b
  -- | A version of 'foldr' for use with strict accumulators.
  -- The default definition does not evaluate each intermediate result.
  -- An instance can define a method that does.
  foldr' :: (a -> b -> b) -> b -> t a -> b
  -- | Fold the structure from the left.
  -- @foldl f z [a, b]@ is @f (f z a) b@.
  -- The accumulator is lazy and can build large thunks.
  foldl :: (b -> a -> b) -> b -> t a -> b
  -- | A strict version of 'foldl'. It evaluates each accumulator before it goes on.
  foldl' :: (b -> a -> b) -> b -> t a -> b
  -- | Fold a non-empty structure from the right, with no initial value.
  -- An empty structure raises an error.
  foldr1 :: (a -> a -> a) -> t a -> a
  -- | Fold a non-empty structure from the left, with no initial value.
  -- An empty structure raises an error.
  foldl1 :: (a -> a -> a) -> t a -> a
  -- | Give the elements of the structure as a list.
  toList :: t a -> [a]
  -- | Return 'True' if the structure has no elements.
  null :: t a -> Bool
  -- | Give the number of elements in the structure.
  length :: t a -> Int
  -- | Return 'True' if the value is an element of the structure.
  elem :: (Eq a) => a -> t a -> Bool
  -- | Give the largest element. An empty structure raises an error.
  maximum :: (Ord a) => t a -> a
  -- | Give the smallest element. An empty structure raises an error.
  minimum :: (Ord a) => t a -> a
  -- | Give the sum of the elements. The sum of an empty structure is 0.
  sum :: (Num a) => t a -> a
  -- | Give the product of the elements. The product of an empty structure is 1.
  product :: (Num a) => t a -> a

  fold = foldMap identityFoldable
  foldMap f = foldr (\value rest -> f value <> rest) mempty
  foldMap' f = foldl' (\rest value -> rest <> f value) mempty
  foldr f initial structure = applyEndo (foldMap (Endo . f) structure) initial
  foldr' f initial structure = foldl strictRightStep id structure initial
    where
      strictRightStep continuation value rest =
        case f value rest of
          result -> continuation result
  foldl f initial structure = foldr leftStep id structure initial
    where
      leftStep value continuation rest = continuation (f rest value)
  foldl' f initial structure = foldr strictLeftStep id structure initial
    where
      strictLeftStep value continuation rest =
        rest `seq` continuation (f rest value)
  foldr1 f structure = fromMaybeFoldable (emptyStructure "foldr1") (foldr rightStep Nothing structure)
    where
      rightStep value Nothing = Just value
      rightStep value (Just rest) = Just (f value rest)
  foldl1 f structure = fromMaybeFoldable (emptyStructure "foldl1") (foldl leftStep Nothing structure)
    where
      leftStep Nothing value = Just value
      leftStep (Just rest) value = Just (f rest value)
  toList structure = GHC.Base.build (\cons nil -> foldr cons nil structure)
  {-# INLINE toList #-}
  null = foldr (\_ _ -> False) True
  length = foldl' (\count _ -> count + 1) 0
  elem target structure = getAny (foldMap (\value -> Any (target == value)) structure)
  maximum structure = bestValue "maximum" maximumValue structure
  minimum structure = bestValue "minimum" minimumValue structure
  sum = foldl' (+) 0
  product = foldl' (*) 1

infix 4 `elem`

identityFoldable :: a -> a
identityFoldable value = value

fromMaybeFoldable :: a -> Maybe a -> a
fromMaybeFoldable fallback Nothing = fallback
fromMaybeFoldable _ (Just value) = value

-- | The larger one of two elements. If the two are equal, it is the first
-- one, as in GHC. 'max' gives the second one.
maximumValue :: (Ord a) => a -> a -> a
maximumValue left right = if left >= right then left else right

-- | The smaller one of two elements. If the two are equal, it is the first
-- one.
minimumValue :: (Ord a) => a -> a -> a
minimumValue left right = if left <= right then left else right

-- | Reduce a structure from the left with a function that selects one of
-- two elements. The fold is strict, as in GHC.
bestValue :: (Foldable t) => String -> (a -> a -> a) -> t a -> a
bestValue function choose structure =
  fromMaybeFoldable (emptyStructure function) (foldl' step Nothing structure)
  where
    step Nothing value = Just value
    step (Just best) value = case choose best value of !next -> Just next

newtype Endo a = Endo (a -> a)

applyEndo :: Endo a -> a -> a
applyEndo (Endo f) = f

instance Semigroup (Endo a) where
  Endo left <> Endo right = Endo (left . right)

instance Monoid (Endo a) where
  mempty = Endo id

-- | The error of a fold that needs an element, on an empty structure.
emptyStructure :: String -> a
emptyStructure function = errorWithoutStackTrace (function ++ ": empty structure")

-- | The lazy left fold of a list. The loop is local and the fold is
-- INLINE, so each call gets its own copy of the loop with the known step
-- function. A step that is a constructor then makes the constructor
-- directly, and not a thunk of an unknown call.
listFoldl :: (b -> a -> b) -> b -> [a] -> b
listFoldl f initial values = loop initial values
  where
    loop accumulator [] = accumulator
    loop accumulator (value : rest) = loop (f accumulator value) rest
{-# INLINE listFoldl #-}

-- | The strict left fold of a list. It evaluates the initial accumulator
-- once, and then each new accumulator before the next step. The step
-- result goes into a strict case, so no step allocates a thunk for the
-- accumulator.
listFoldl' :: (b -> a -> b) -> b -> [a] -> b
listFoldl' combine !initial values = listFoldlEvaluated combine initial values

-- | The loop of 'listFoldl''. The accumulator is always evaluated. The
-- loop is local and the function is INLINE, so each call gets a loop with
-- the known step function, as 'listFoldl' does.
listFoldlEvaluated :: (b -> a -> b) -> b -> [a] -> b
listFoldlEvaluated combine initial values = loop initial values
  where
    loop accumulator [] = accumulator
    loop accumulator (value : rest) =
      case combine accumulator value of
        !next -> loop next rest
{-# INLINE listFoldlEvaluated #-}

-- | The step of a strict left fold written as a 'GHC.Base.foldr'. The
-- fold gives a function of the accumulator. The step evaluates the new
-- accumulator and gives it to the function of the rest of the list.
foldlStrictFB :: (b -> a -> b) -> a -> (b -> c) -> b -> c
foldlStrictFB combine value rest accumulator =
  case combine accumulator value of
    !next -> rest next
{-# INLINE [1] foldlStrictFB #-}

-- | The end of a strict left fold written as a 'GHC.Base.foldr': the
-- accumulator is the result.
foldlStrictEnd :: b -> b
foldlStrictEnd accumulator = accumulator
{-# INLINE [1] foldlStrictEnd #-}

-- | A strict left fold of a list, and then a function of its result. This
-- is the 'GHC.Base.foldr' of 'foldlStrictFB' on a list that no producer
-- gave.
foldlStrictThen :: (b -> a -> b) -> (b -> c) -> [a] -> b -> c
foldlStrictThen combine continue values accumulator = continue (listFoldlEvaluated combine accumulator values)
{-# INLINE [1] foldlStrictThen #-}

-- A strict left fold consumes its list with 'GHC.Base.foldr', so that it
-- fuses with a producer of the list, as GHC's @foldl'@ does. The fold
-- that did not fuse turns back into the loop. The base of that fold is a
-- function of the last accumulator, and for the second list of an append
-- it is the fold of that list. Thus the rule keeps the base.
{-# RULES
"listFoldl'" [~1] forall k z xs. listFoldl' k z xs = z `seq` GHC.Base.foldr (foldlStrictFB k) foldlStrictEnd xs z
"listFoldl'/list" [1] forall k continue xs. GHC.Base.foldr (foldlStrictFB k) continue xs = foldlStrictThen k continue xs
  #-}

-- | The largest element of a list, as GHC's @foldl1' max@. The class
-- default is a lazy right fold, which builds a 'Just' and a thunk of 'max'
-- for each element before it compares any of them. The loop is local and
-- the function is INLINE, so each call gets a loop with the known 'max'
-- of its type, as 'listFoldl' does.
listMaximum :: (Ord a) => [a] -> a
listMaximum [] = errorWithoutStackTrace "Prelude.maximum: empty list"
listMaximum (first : rest) = loop first rest
  where
    loop !best [] = best
    loop !best (value : values) = loop (max best value) values
{-# INLINE listMaximum #-}

-- | The smallest element of a list, as GHC's @foldl1' min@. See
-- 'listMaximum'.
listMinimum :: (Ord a) => [a] -> a
listMinimum [] = errorWithoutStackTrace "Prelude.minimum: empty list"
listMinimum (first : rest) = loop first rest
  where
    loop !best [] = best
    loop !best (value : values) = loop (min best value) values
{-# INLINE listMinimum #-}

-- | The length of a list. The count is an unboxed accumulator, as in
-- GHC's @lenAcc@, so the loop allocates nothing.
listLength :: [a] -> Int
listLength values = I# (listLengthFrom values 0#)

listLengthFrom :: [a] -> Int# -> Int#
listLengthFrom [] count = count
listLengthFrom (_ : values) count = listLengthFrom values (count +# 1#)

-- The loop is recursive, so the inliner does not copy it. The rule gives
-- the length of an empty list, for example of the literal "", at compile
-- time.
{-# RULES
"listLengthFrom/[]" forall count. listLengthFrom [] count = count
  #-}

instance Foldable [] where
  -- The list fold is the one the fusion rules know, so that a consumer
  -- written with the class method fuses with a producer.
  foldr = GHC.Base.foldr

  foldl f initial values = listFoldl f initial values

  foldl' f initial values = listFoldl' f initial values

  length values = listLength values

  maximum values = listMaximum values

  minimum values = listMinimum values

  null [] = True
  null (_ : _) = False

instance Foldable Maybe where
  foldr _ initial Nothing = initial
  foldr f initial (Just value) = f value initial

  foldl _ initial Nothing = initial
  foldl f initial (Just value) = f initial value

  null Nothing = True
  null (Just _) = False

instance Foldable (Either e) where
  foldr _ initial (Left _) = initial
  foldr f initial (Right value) = f value initial

  foldl _ initial (Left _) = initial
  foldl f initial (Right value) = f initial value

  null (Left _) = True
  null (Right _) = False

instance Foldable ((,) e) where
  foldr f initial (_, value) = f value initial
  foldl f initial (_, value) = f initial value
  null _ = False

instance Foldable Solo where
  foldr f initial (MkSolo value) = f value initial
  foldl f initial (MkSolo value) = f initial value
  toList (MkSolo value) = [value]
  null _ = False

instance Foldable Proxy where
  foldMap _ _ = mempty
  foldr _ initial _ = initial
  foldl _ initial _ = initial
  toList _ = []
  null _ = True
  length _ = 0
  elem _ _ = False
  sum _ = 0
  product _ = 1

instance Foldable Dual where
  foldr f initial (Dual value) = f value initial
  foldl f initial (Dual value) = f initial value
  toList (Dual value) = [value]
  null _ = False

instance Foldable Sum where
  foldr f initial (Sum value) = f value initial
  foldl f initial (Sum value) = f initial value
  toList (Sum value) = [value]
  null _ = False

instance Foldable Product where
  foldr f initial (Product value) = f value initial
  foldl f initial (Product value) = f initial value
  toList (Product value) = [value]
  null _ = False

instance Foldable NonEmpty where
  foldr f initial (value :| values) = f value (foldr f initial values)
  foldl f initial (value :| values) = foldl f (f initial value) values
  toList (value :| values) = value : values
  null _ = False
