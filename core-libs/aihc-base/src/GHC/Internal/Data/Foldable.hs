{-# LANGUAGE KindSignatures #-}

-- | This module has code from "Prelude" and "Data.Foldable". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Foldable
  ( Foldable (..),
    forM_,
    msum,
    asum,
    concat,
    concatMap,
    and,
    all,
    any,
    notElem,
    or,
    mapM_,
    sequence_,
    foldrM,
    foldlM,
    traverse_,
    for_,
    sequenceA_,
    maximumBy,
    minimumBy,
    find,
  )
where

import GHC.Internal.Base (Alternative (..), MonadPlus (..), flip, Monad (..), id, (++))
import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..))
import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..), (.))
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Classes (Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&), (||))
import GHC.Internal.Foldable (Foldable (..))

-- | Join a structure of lists into one list.
-- It works on an infinite list of lists if no inner list is empty.
concat :: (Foldable t) => t [a] -> [a]
concat = foldr (++) []

-- | Apply a function to each element and join the resulting lists.
concatMap :: (Foldable t) => (a -> [b]) -> t a -> [b]
concatMap function = foldr (\value rest -> function value ++ rest) []

-- 'concat' and 'concatMap' consume their outer structure with 'foldr', and
-- produce their list through 'build', as in GHC: each inner list goes to
-- the consumer of the result through a 'GHC.Base.foldr'. The outer fold
-- is the method of the 'Foldable' instance, which is 'GHC.Base.foldr' for
-- a list. What did not fuse is the plain call again from phase 1.
{-# RULES
"concat" [~1] forall xs. concat xs = GHC.Base.build (\c n -> foldr (\x y -> GHC.Base.foldr c y x) n xs)
"concat/build" [1] forall xs. GHC.Base.build (\c n -> GHC.Base.foldr (\x y -> GHC.Base.foldr c y x) n xs) = concat xs
"concatMap" [~1] forall f xs. concatMap f xs = GHC.Base.build (\c n -> foldr (\x b -> GHC.Base.foldr c b (f x)) n xs)
"concatMap/build" [1] forall f xs. GHC.Base.build (\c n -> GHC.Base.foldr (\x b -> GHC.Base.foldr c b (f x)) n xs) = concatMap f xs
  #-}

-- | Return 'True' if all elements are 'True'.
-- Return 'True' for an empty structure.
-- It stops at the first 'False' element.
and :: (Foldable t) => t Bool -> Bool
and = foldr (&&) True

-- | Return 'True' if the predicate holds for all elements.
-- Return 'True' for an empty structure.
-- It stops at the first element that fails.
all :: (Foldable t) => (a -> Bool) -> t a -> Bool
all predicate = foldr (\value result -> predicate value && result) True

-- | Return 'True' if the predicate holds for at least one element.
-- Return 'False' for an empty structure.
-- It stops at the first element that passes.
any :: (Foldable t) => (a -> Bool) -> t a -> Bool
any predicate = foldr (\value result -> predicate value || result) False

-- | Run an action for each element, in order, and ignore the results.
mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ function = foldr (\value rest -> function value >> rest) (return ())

-- | Run the actions of a structure in order and ignore the results.
sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = foldr (>>) (return ())

-- | Return 'True' if the value is not an element of the structure.
-- This is the opposite of 'elem'.
notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem value values = not (value `elem` values)

infix 4 `notElem`

-- | Return 'True' if at least one element is 'True'.
-- Return 'False' for an empty structure.
-- It stops at the first 'True' element.
or :: (Foldable t) => t Bool -> Bool
or = any id

-- | The first alternative that succeeds, from left to right.
asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = foldr (<|>) empty

-- | 'mapM_' with the arguments in the other order.
forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ = flip mapM_

-- | Combine the actions in a structure with 'mplus'.
-- For an empty structure, give 'mzero'.
msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = foldr mplus mzero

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
