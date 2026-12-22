{-# LANGUAGE KindSignatures #-}

-- | Functions for structures that can be folded.
module Data.Foldable
  ( Foldable (..),
    foldrM,
    foldlM,
    traverse_,
    for_,
    sequenceA_,
    asum,
    mapM_,
    forM_,
    sequence_,
    msum,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    maximumBy,
    minimumBy,
    notElem,
    find,
  )
where

import Control.Applicative (asum)
import Control.Monad (forM_, msum)
import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..), (.))
import GHC.Internal.Classes (Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..), all, and, any, concat, concatMap, mapM_, notElem, or, sequence_)
import GHC.Internal.Foldable (Foldable (..))

-- | Fold a structure with a monadic function from right to left.
-- Run the actions from the last element to the first element.
foldrM :: (Foldable t, Monad m) => (a -> b -> m b) -> b -> t a -> m b
foldrM f initial structure = foldl step pure structure initial
  where
    step continuation value rest = f value rest >>= continuation

-- | Fold a structure with a monadic function from left to right.
-- Run the actions from the first element to the last element.
foldlM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldlM f initial structure = foldr step pure structure initial
  where
    step value continuation rest = f rest value >>= continuation

-- | Apply the function to each element from left to right.
-- Discard the results and return '()'.
traverse_ :: (Foldable t, Applicative f) => (a -> f b) -> t a -> f ()
traverse_ f = foldr (thenApplicative . f) (pure ())

-- | 'traverse_' with the arguments in the other order.
for_ :: (Foldable t, Applicative f) => t a -> (a -> f b) -> f ()
for_ structure f = traverse_ f structure

-- | Run the actions in a structure from left to right.
-- Discard the results and return '()'.
sequenceA_ :: (Foldable t, Applicative f) => t (f a) -> f ()
sequenceA_ = foldr thenApplicative (pure ())

-- | Find the greatest element with a comparison function.
-- If two elements are equal, return the last one.
-- For an empty structure, the result is the same as for 'foldr1'.
maximumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
maximumBy compareValues = foldr1 choose
  where
    choose left right =
      case compareValues left right of
        GT -> left
        _ -> right

-- | Find the least element with a comparison function.
-- If two elements are equal, return the first one.
-- For an empty structure, the result is the same as for 'foldr1'.
minimumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
minimumBy compareValues = foldr1 choose
  where
    choose left right =
      case compareValues left right of
        GT -> right
        _ -> left

-- | Find the first element that satisfies the predicate.
-- Return 'Nothing' if there is none.
-- This works on an infinite list if an element satisfies the predicate.
find :: (Foldable t) => (a -> Bool) -> t a -> Maybe a
find predicate = foldr choose Nothing
  where
    choose value rest =
      case predicate value of
        True -> Just value
        False -> rest

thenApplicative :: (Applicative f) => f a -> f b -> f b
thenApplicative = (*>)
