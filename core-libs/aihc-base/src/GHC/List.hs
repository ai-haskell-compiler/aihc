-- foldl' and length keep their arguments: the arity pass reads the arity
-- from the body, and an eta-reduced alias is not inlined.
-- The fusion rules for concat keep the lambda of GHC, as in "Prelude".
module GHC.List
  ( build,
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
import Prelude hiding (all, and, any, concat, concatMap, elem, foldl', foldr, length, notElem, or)

-- The list-specialised versions GHC's "GHC.List" exports; "Prelude" and
-- "Data.List" export the 'Foldable' ones.
concat :: [[a]] -> [a]
concat = foldr (++) []

concatMap :: (a -> [b]) -> [a] -> [b]
concatMap function = foldr (\value rest -> function value ++ rest) []

-- The same producers as the 'Foldable' ones of "Prelude". A form that did
-- not fuse turns back into the "Prelude" call, through the rules there.
{-# RULES
"GHC.List.concat" [~1] forall xs. concat xs = build (\c n -> GHC.Base.foldr (\x y -> GHC.Base.foldr c y x) n xs)
"GHC.List.concatMap" [~1] forall f xs. concatMap f xs = build (\c n -> GHC.Base.foldr (\x b -> GHC.Base.foldr c b (f x)) n xs)
  #-}

and :: [Bool] -> Bool
and = foldr (&&) True

or :: [Bool] -> Bool
or = foldr (||) False

any :: (a -> Bool) -> [a] -> Bool
any predicate = foldr (\value rest -> predicate value || rest) False

all :: (a -> Bool) -> [a] -> Bool
all predicate = foldr (\value rest -> predicate value && rest) True

elem :: (Eq a) => a -> [a] -> Bool
elem target = foldr (\value rest -> value == target || rest) False

infix 4 `elem`

notElem :: (Eq a) => a -> [a] -> Bool
notElem target values = not (target `elem` values)

infix 4 `notElem`

uncons :: [a] -> Maybe (a, [a])
uncons [] = Nothing
uncons (value : values) = Just (value, values)

(!?) :: [a] -> Int -> Maybe a
values !? index
  | index < 0 = Nothing
  | otherwise = atIndex values index
  where
    atIndex [] _ = Nothing
    atIndex (value : _) 0 = Just value
    atIndex (_ : rest) offset = atIndex rest (offset - 1)

infixl 9 !?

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

foldl' :: (b -> a -> b) -> b -> [a] -> b
foldl' combine initial values = listFoldl' combine initial values

length :: [a] -> Int
length values = listLength values

foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' _ [] = errorWithoutStackTrace "Prelude.foldl1': empty list"
foldl1' combine (value : values) = foldl' combine value values

scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' combine initial values =
  initial
    `seq` ( initial
              : ( case values of
                    [] -> []
                    (value : rest) -> scanl' combine (combine initial value) rest
                )
          )

iterate' :: (a -> a) -> a -> [a]
iterate' next value =
  let following = next value
   in value : (following `seq` iterate' next following)
