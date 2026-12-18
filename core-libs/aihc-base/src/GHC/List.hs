-- foldl' and length keep their arguments: the arity pass reads the arity
-- from the body, and an eta-reduced alias is not inlined.
-- The fusion rules for concat keep the lambda of GHC, as in "Prelude".
-- | The list-only versions of the list functions, and the strict list folds.
module GHC.List
  ( List,
    build,
    map,
    (++),
    filter,
    concat,
    concatMap,
    head,
    last,
    tail,
    init,
    uncons,
    unsnoc,
    compareLength,
    null,
    length,
    (!!),
    (!?),
    foldl,
    foldl',
    foldl1,
    foldl1',
    foldr,
    foldr1,
    scanl,
    scanl1,
    scanl',
    scanr,
    scanr1,
    iterate,
    iterate',
    repeat,
    replicate,
    cycle,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    span,
    break,
    reverse,
    and,
    or,
    any,
    all,
    elem,
    notElem,
    lookup,
    sum,
    product,
    maximum,
    minimum,
    zip,
    zip3,
    zipWith,
    zipWith3,
    unzip,
    unzip3,
  )
where

import GHC.Internal.Base (build, foldr)
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Foldable (listFoldl', listLength)
import GHC.Types (List)
import Prelude hiding (all, and, any, concat, concatMap, elem, foldl', foldr, length, notElem, or)

-- The list-specialised versions GHC's "GHC.List" exports; "Prelude" and
-- "Data.List" export the 'Foldable' ones.
-- | Join a list of lists in one list.
-- The function is lazy, so it works on an infinite list of lists.
concat :: [[a]] -> [a]
concat = foldr (++) []

-- | Apply a function to each element and join the resulting lists.
-- The function is lazy, so it works on an infinite list.
concatMap :: (a -> [b]) -> [a] -> [b]
concatMap function = foldr (\value rest -> function value ++ rest) []

-- The same producers as the 'Foldable' ones of "Prelude". A form that did
-- not fuse turns back into the "Prelude" call, through the rules there.
{-# RULES
"GHC.List.concat" [~1] forall xs. concat xs = build (\c n -> GHC.Base.foldr (\x y -> GHC.Base.foldr c y x) n xs)
"GHC.List.concatMap" [~1] forall f xs. concatMap f xs = build (\c n -> GHC.Base.foldr (\x b -> GHC.Base.foldr c b (f x)) n xs)
  #-}

-- | Return 'True' if each element is 'True'.
-- The result for an empty list is 'True'.
-- The function stops at the first 'False'.
and :: [Bool] -> Bool
and = foldr (&&) True

-- | Return 'True' if one element is 'True'.
-- The result for an empty list is 'False'.
-- The function stops at the first 'True'.
or :: [Bool] -> Bool
or = foldr (||) False

-- | Return 'True' if one element satisfies the predicate.
-- The result for an empty list is 'False'.
-- The function stops at the first match.
any :: (a -> Bool) -> [a] -> Bool
any predicate = foldr (\value rest -> predicate value || rest) False

-- | Return 'True' if each element satisfies the predicate.
-- The result for an empty list is 'True'.
-- The function stops at the first element that does not match.
all :: (a -> Bool) -> [a] -> Bool
all predicate = foldr (\value rest -> predicate value && rest) True

-- | Return 'True' if the list has an element that is equal to the argument.
-- The function stops at the first match.
elem :: (Eq a) => a -> [a] -> Bool
elem target = foldr (\value rest -> value == target || rest) False

infix 4 `elem`

-- | Return 'True' if the list has no element that is equal to the argument.
-- This is the negation of 'elem'.
notElem :: (Eq a) => a -> [a] -> Bool
notElem target values = not (target `elem` values)

infix 4 `notElem`

-- | Split a list in its first element and the rest.
-- Return 'Nothing' for an empty list.
uncons :: [a] -> Maybe (a, [a])
uncons [] = Nothing
uncons (value : values) = Just (value, values)

-- | Return the element at an index, or 'Nothing'.
-- The result is 'Nothing' if the index is negative or not less than the length.
(!?) :: [a] -> Int -> Maybe a
values !? index
  | index < 0 = Nothing
  | otherwise = atIndex values index
  where
    atIndex [] _ = Nothing
    atIndex (value : _) 0 = Just value
    atIndex (_ : rest) offset = atIndex rest (offset - 1)

infixl 9 !?

-- | Split a list in all elements but the last, and the last element.
-- Return 'Nothing' for an empty list.
-- The list must be finite.
unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc values = Just (init values, last values)

-- | Compare the length of a list with a number.
-- It examines at most @n@ elements, thus it is safe on an infinite list.
compareLength :: [a] -> Int -> Ordering
compareLength values target
  | target < 0 = GT
  | otherwise =
      foldr
        (\_ rest remaining -> if remaining > 0 then rest (remaining - 1) else GT)
        (\remaining -> if remaining > 0 then LT else EQ)
        values
        target

-- | Fold a list from the left with a strict accumulator.
-- The function forces the accumulator at each step.
foldl' :: (b -> a -> b) -> b -> [a] -> b
foldl' combine initial values = listFoldl' combine initial values

-- | Return the number of elements in a list.
-- The list must be finite.
length :: [a] -> Int
length values = listLength values

-- | Fold a non-empty list from the left with a strict accumulator.
-- The first element is the first accumulator.
-- This function raises an error for an empty list.
foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' _ [] = errorWithoutStackTrace "Prelude.foldl1': empty list"
foldl1' combine (value : values) = foldl' combine value values

-- | Make the list of the partial results of a left fold.
-- The first element is the initial value.
-- The function forces each result before it puts the result in the list.
scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' combine initial values =
  initial
    `seq` ( initial
              : ( case values of
                    [] -> []
                    (value : rest) -> scanl' combine (combine initial value) rest
                )
          )

-- | Make an infinite list of the repeated applications of a function to a value.
-- The function forces each element when the program reads the tail after it.
iterate' :: (a -> a) -> a -> [a]
iterate' next value =
  let following = next value
   in value : (following `seq` iterate' next following)
