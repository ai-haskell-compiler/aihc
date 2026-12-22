-- foldl' and length keep their arguments: the arity pass reads the arity
-- from the body, and an eta-reduced alias is not inlined.
-- The fusion rules for concat keep the lambda of GHC.

-- | The list functions, the list-only versions of the 'Foldable'
-- functions, and the strict list folds. The code comes from "Prelude" and
-- "GHC.List". The module has the module name of GHC's @ghc-internal@, so a
-- later change can move it to @aihc-internal@.
module GHC.Internal.List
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

import GHC.Internal.Data.Bool (Bool (..), not, otherwise, (&&), (||))
import GHC.Internal.Base (List (..), Maybe (..), (++))
import GHC.Internal.Base (build, foldr, map)
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Foldable (Foldable (foldl, foldl1, foldr1, maximum, minimum, null, product, sum), listFoldl', listLength)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Err (error, errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Num (Num (..))
import GHC.Prim (seq)

-- | Keep the elements that satisfy the predicate, in the same order.
-- It works on an infinite list.
filter :: (a -> Bool) -> [a] -> [a]
filter _ [] = []
filter predicate (value : values) =
  if predicate value
    then value : filter predicate values
    else filter predicate values

-- | The step of a 'filter' written as a 'GHC.Base.foldr'.
filterFB :: (a -> b -> b) -> (a -> Bool) -> a -> b -> b
filterFB c p x r = if p x then c x r else r
{-# INLINE [1] filterFB #-}

-- The same scheme as the rules for 'map' in "GHC.Base".
{-# RULES
"filter" [~1] forall p xs. filter p xs = GHC.Base.build (\c n -> GHC.Base.foldr (filterFB c p) n xs)
"filterList" [1] forall p. GHC.Base.foldr (filterFB (:) p) [] = filter p
"filter/build" [1] forall p xs. GHC.Base.build (\c n -> GHC.Base.foldr (filterFB c p) n xs) = filter p xs
"filterFB" forall c p q. filterFB (filterFB c p) q = filterFB c (\x -> q x && p x)
  #-}

-- | Return the first element of a list.
-- It fails with an error if the list is empty.
head :: [a] -> a
head [] = error "Prelude.head: empty list"
head (value : _) = value

-- | Return a list without its first element.
-- It fails with an error if the list is empty.
tail :: [a] -> [a]
tail [] = error "Prelude.tail: empty list"
tail (_ : values) = values

-- | Return the last element of a list.
-- It fails with an error if the list is empty.
-- It does not end on an infinite list.
last :: [a] -> a
last [] = error "Prelude.last: empty list"
last (value : values) = lastWithDefault value values

lastWithDefault :: a -> [a] -> a
lastWithDefault value [] = value
lastWithDefault _ (value : values) = lastWithDefault value values

-- | Return a list without its last element.
-- It fails with an error if the list is empty.
init :: [a] -> [a]
init [] = error "Prelude.init: empty list"
init [_] = []
init (value : values) = value : init values

-- | Return the elements of a list in reverse order.
-- It does not end on an infinite list.
reverse :: [a] -> [a]
reverse = reverseOnto []

-- | Put the elements of the second list in reverse order in front of the
-- first. Each step makes one cons cell and no thunk.
reverseOnto :: [a] -> [a] -> [a]
reverseOnto result [] = result
reverseOnto result (value : values) = reverseOnto (value : result) values

-- | Find the first pair with the given key and return its value.
-- Return 'Nothing' if no pair has this key.
lookup :: (Eq a) => a -> [(a, b)] -> Maybe b
lookup _ [] = Nothing
lookup key ((candidate, value) : values) =
  if key == candidate
    then Just value
    else lookup key values

-- | Combine two lists element by element with a function.
-- The result has the length of the shorter list.
-- It works on infinite lists.
zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith _ [] _ = []
zipWith _ _ [] = []
zipWith function (left : lefts) (right : rights) = function left right : zipWith function lefts rights

-- | Split a list of pairs into a list of first elements and a list of second elements.
unzip :: [(a, b)] -> ([a], [b])
unzip [] = ([], [])
unzip ((left, right) : values) =
  case unzip values of
    (lefts, rights) -> (left : lefts, right : rights)

-- | Make a list of pairs from two lists.
-- The result has the length of the shorter list.
-- It works on infinite lists.
zip :: [a] -> [b] -> [(a, b)]
zip (left : lefts) (right : rights) = (left, right) : zip lefts rights
zip _ _ = []

-- | Split a list at the first element that satisfies the predicate.
-- The first part holds the elements before it.
-- The second part starts with this element.
break :: (a -> Bool) -> [a] -> ([a], [a])
break _ [] = ([], [])
break predicate values@(value : rest) =
  if predicate value
    then ([], values)
    else case break predicate rest of
      (prefix, suffix) -> (value : prefix, suffix)

-- | Remove elements from the start of a list while the predicate holds.
-- Return the rest of the list.
dropWhile :: (a -> Bool) -> [a] -> [a]
dropWhile _ [] = []
dropWhile predicate values@(value : rest) =
  if predicate value
    then dropWhile predicate rest
    else values

-- The recursion is in a local function, so that the rule for
-- 'replicate' does not rewrite the definition itself.
-- | Make a list that repeats one value a given number of times.
-- Return an empty list if the number is zero or negative.
-- >>> replicate 3 'a'
-- "aaa"
replicate :: Int -> a -> [a]
replicate count value = go count
  where
    go remaining =
      if remaining <= 0
        then []
        else value : go (remaining - 1)

-- A replicated value is a 'take' of a 'repeat', as in GHC, and the rules
-- for both make it a producer.
{-# RULES
"replicate" [~1] forall n x. replicate n x = take n (repeat x)
  #-}

-- | Split a list at the first element that does not satisfy the predicate.
-- The first part holds the elements before it.
-- The second part starts with this element.
span :: (a -> Bool) -> [a] -> ([a], [a])
span _ [] = ([], [])
span predicate values@(value : rest) =
  if predicate value
    then case span predicate rest of
      (prefix, suffix) -> (value : prefix, suffix)
    else ([], values)

-- | Return the first n elements of a list.
-- Return an empty list if n is zero or negative.
-- Return the whole list if n is more than the length.
-- It works on an infinite list.
-- >>> take 3 [1, 2, 3, 4, 5]
-- [1,2,3]
take :: Int -> [a] -> [a]
take count values =
  if count <= 0
    then []
    else unsafeTake count values

-- | 'take' for a count of at least one. The last element ends the list
-- without a look at the rest. No rule names this function, so the rules
-- for 'take' do not rewrite its recursion.
unsafeTake :: Int -> [a] -> [a]
unsafeTake count values =
  case values of
    [] -> []
    value : rest -> value : (if count == 1 then [] else unsafeTake (count - 1) rest)

-- | The step of a 'take' written as a 'GHC.Base.foldr'. The fold gives a
-- function of the count that remains, and the last element ends the
-- list without a look at the rest.
takeFB :: (a -> b -> b) -> b -> a -> (Int -> b) -> Int -> b
takeFB c n x rest count = if count == 1 then c x n else c x (rest (count - 1))
{-# INLINE [1] takeFB #-}

-- | The end of a 'take' that runs out of elements. The count is evaluated,
-- so that a long fold does not keep a chain of subtractions.
takeEnd :: b -> Int -> b
takeEnd n count = count `seq` n
{-# INLINE [1] takeEnd #-}

-- | The guard of a 'take': a count of zero or less looks at no element.
takeWith :: b -> Int -> (Int -> b) -> b
takeWith n count continue = if count <= 0 then n else continue count
{-# INLINE [1] takeWith #-}

-- A 'take' consumes its list with 'GHC.Base.foldr' and produces its result
-- through 'build'. The guard is a function, so the fold on the list stays
-- an argument where a producer of the list can meet it.
{-# RULES
"take" [~1] forall count xs. take count xs = GHC.Base.build (\c n -> takeWith n count (GHC.Base.foldr (takeFB c n) (takeEnd n) xs))
"takeList" [1] forall count xs. takeWith [] count (GHC.Base.foldr (takeFB (:) []) (takeEnd []) xs) = take count xs
"take/build" [1] forall count xs. GHC.Base.build (\c n -> takeWith n count (GHC.Base.foldr (takeFB c n) (takeEnd n) xs)) = take count xs
  #-}

-- | Remove the first n elements of a list.
-- Return the whole list if n is zero or negative.
-- Return an empty list if n is more than the length.
drop :: Int -> [a] -> [a]
drop count values =
  if count <= 0
    then values
    else case values of
      [] -> []
      _ : rest -> drop (count - 1) rest

-- | Return the elements from the start of a list while the predicate holds.
-- It works on an infinite list.
takeWhile :: (a -> Bool) -> [a] -> [a]
takeWhile _ [] = []
takeWhile predicate (value : values) =
  if predicate value
    then value : takeWhile predicate values
    else []

-- | Split a list at a given position.
-- The first part has the first n elements.
-- The second part has the rest.
splitAt :: Int -> [a] -> ([a], [a])
splitAt count values = (take count values, drop count values)

-- The recursion is in a local function, so that the rule for 'iterate'
-- does not rewrite the definition itself.
-- | Make an infinite list: the start value, then the function applied to it, and so on.
-- >>> take 3 (iterate (*2) 1)
-- [1,2,4]
iterate :: (a -> a) -> a -> [a]
iterate next = go
  where
    go value = value : go (next value)

-- | 'iterate' written as a producer for 'GHC.Base.build'.
iterateFB :: (a -> b -> b) -> (a -> a) -> a -> b
iterateFB c next = go
  where
    go value = value `c` go (next value)
{-# INLINE [1] iterateFB #-}

-- | Make an infinite list in which each element is the given value.
repeat :: a -> [a]
repeat value = values
  where
    values = value : values

-- | 'repeat' written as a producer for 'GHC.Base.build'.
repeatFB :: (a -> b -> b) -> a -> b
repeatFB c value = values
  where
    values = value `c` values
{-# INLINE [1] repeatFB #-}

{-# RULES
"iterate" [~1] forall f x. iterate f x = GHC.Base.build (\c _n -> iterateFB c f x)
"iterateFB" [1] iterateFB (:) = iterate
"iterate/build" [1] forall f x. GHC.Base.build (\c _n -> iterateFB c f x) = iterate f x
"repeat" [~1] forall x. repeat x = GHC.Base.build (\c _n -> repeatFB c x)
"repeatFB" [1] repeatFB (:) = repeat
"repeat/build" [1] forall x. GHC.Base.build (\c _n -> repeatFB c x) = repeat x
  #-}

-- | Make an infinite list that repeats a list again and again.
-- It fails with an error if the list is empty.
cycle :: [a] -> [a]
cycle [] = errorWithoutStackTrace "Prelude.cycle: empty list"
cycle values = values ++ cycle values

-- | Fold a list from the left and keep each partial result.
-- The first result is the start value.
-- It works on an infinite list.
-- >>> scanl (+) 0 [1,2,3]
-- [0,1,3,6]
scanl :: (b -> a -> b) -> b -> [a] -> [b]
scanl combine initial values =
  initial
    : ( case values of
          [] -> []
          (value : rest) -> scanl combine (combine initial value) rest
      )

-- | Fold a list from the left without a start value and keep each partial result.
-- Return an empty list for an empty list.
scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 _ [] = []
scanl1 combine (value : values) = scanl combine value values

-- | Fold a list from the right and keep each partial result.
-- The last result is the start value.
-- >>> scanr (+) 0 [1,2,3]
-- [6,5,3,0]
scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr _ initial [] = [initial]
scanr combine initial (value : values) =
  case scanr combine initial values of
    results@(result : _) -> combine value result : results
    [] -> [initial]

-- | Fold a list from the right without a start value and keep each partial result.
-- Return an empty list for an empty list.
scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ [] = []
scanr1 _ [value] = [value]
scanr1 combine (value : values) =
  case scanr1 combine values of
    results@(result : _) -> combine value result : results
    [] -> [value]

-- | Return the element at a given position in a list.
-- The first position is zero.
-- It fails with an error if the position is negative or too large.
(!!) :: [a] -> Int -> a
(!!) values index =
  if index < 0
    then errorWithoutStackTrace "Prelude.!!: negative index"
    else indexList values index

indexList :: [a] -> Int -> a
indexList [] _ = errorWithoutStackTrace "Prelude.!!: index too large"
indexList (value : values) index =
  if index == 0
    then value
    else indexList values (index - 1)

infixl 9 !!

-- | Make a list of triples from three lists.
-- The result has the length of the shortest list.
zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 = zipWith3 tripleOf

tripleOf :: a -> b -> c -> (a, b, c)
tripleOf valueOne valueTwo valueThree = (valueOne, valueTwo, valueThree)

-- | Combine three lists element by element with a function.
-- The result has the length of the shortest list.
zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 combine (valueOne : onesRest) (valueTwo : twosRest) (valueThree : threesRest) =
  combine valueOne valueTwo valueThree : zipWith3 combine onesRest twosRest threesRest
zipWith3 _ _ _ _ = []

-- | Split a list of triples into three lists.
unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 = GHC.Base.foldr unzip3Step ([], [], [])

unzip3Step :: (a, b, c) -> ([a], [b], [c]) -> ([a], [b], [c])
unzip3Step (valueOne, valueTwo, valueThree) (ones, twos, threes) =
  (valueOne : ones, valueTwo : twos, valueThree : threes)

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
