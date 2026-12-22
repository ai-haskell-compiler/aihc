-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Foldable
  ( Foldable (..),
    concat,
    concatMap,
    and,
    all,
    any,
    notElem,
    or,
    mapM_,
    sequence_,
  )
where

import GHC.Internal.Data.Bool (Bool (..), not, (&&), (||))
import GHC.Internal.Base (Monad (..), id, (++))
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Classes (Eq (..))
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
