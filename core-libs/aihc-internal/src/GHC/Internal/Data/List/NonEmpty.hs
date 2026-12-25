-- | Non-empty lists and the functions that work on them.
module GHC.Internal.Data.List.NonEmpty
  ( NonEmpty (..),
    map,
    intersperse,
    scanl,
    scanr,
    scanl1,
    scanr1,
    transpose,
    sortBy,
    sortWith,
    length,
    compareLength,
    head,
    tail,
    last,
    init,
    singleton,
    (<|),
    cons,
    uncons,
    unfoldr,
    sort,
    sortOn,
    reverse,
    inits,
    inits1,
    tails,
    tails1,
    append,
    appendList,
    prependList,
    iterate,
    repeat,
    cycle,
    unfold,
    insert,
    some1,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    span,
    break,
    filter,
    partition,
    group,
    groupBy,
    groupWith,
    groupAllWith,
    group1,
    groupBy1,
    groupWith1,
    groupAllWith1,
    permutations,
    permutations1,
    isPrefixOf,
    nub,
    nubBy,
    (!!),
    zip,
    zipWith,
    unzip,
    fromList,
    toList,
    nonEmpty,
    xor,
  )
where

import GHC.Internal.Base (Alternative (many))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), (++), (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Control.Monad.Fix ()
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (foldMap, foldr, null))
import GHC.Internal.Data.Function (fix)
import GHC.Internal.Data.NonEmpty (NonEmpty (..))
import GHC.Internal.Data.Semigroup.Internal (Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Prim.MonadFix (MonadFix (..))

infixr 5 <|

instance (Eq a) => Eq (NonEmpty a) where
  left == right = toList left == toList right
  left /= right = toList left /= toList right

instance (Ord a) => Ord (NonEmpty a) where
  compare left right = compare (toList left) (toList right)
  left < right = toList left < toList right
  left <= right = toList left <= toList right
  left > right = toList left > toList right
  left >= right = toList left >= toList right
  min left right = fromList (min (toList left) (toList right))
  max left right = fromList (max (toList left) (toList right))

instance (Show a) => Show (NonEmpty a) where
  showsPrec precedence ((:|) value values) =
    showParen
      (precedence > 5)
      (showsPrec 6 value . showString " :| " . showsPrec 6 values)

instance Foldable NonEmpty where
  foldr f initial (value :| values) = f value (foldr f initial values)
  foldMap f (value :| values) = f value <> foldMap f values
  null _ = False

instance Functor NonEmpty where
  fmap f ((:|) value values) = f value :| mapList f values

instance Applicative NonEmpty where
  pure = singleton
  functions <*> values = bindNonEmpty functions (applyTo values)

instance Monad NonEmpty where
  values >>= next = bindNonEmpty values next
  values >> next = bindNonEmpty values (keepValue next)
  return = singleton

instance MonadFix NonEmpty where
  mfix f = case fix (f . neHead) of
    ~(x :| _) -> x :| mfix (neTail . f)
    where
      neHead ~(a :| _) = a
      neTail ~(_ :| as) = as

instance Traversable NonEmpty where
  traverse f (value :| values) = liftA2 (:|) (f value) (traverse f values)

instance Semigroup (NonEmpty a) where
  (<>) = append

applyTo :: NonEmpty a -> (a -> b) -> NonEmpty b
applyTo values f = fmap f values

keepValue :: a -> b -> a
keepValue value _ = value

bindNonEmpty :: NonEmpty a -> (a -> NonEmpty b) -> NonEmpty b
bindNonEmpty ((:|) value values) next =
  case next value of
    (:|) first rest -> first :| (rest ++ nonEmptyBindTail values next)

nonEmptyBindTail :: [a] -> (a -> NonEmpty b) -> [b]
nonEmptyBindTail [] _ = []
nonEmptyBindTail (value : values) next = toList (next value) ++ nonEmptyBindTail values next

-- | Return the number of elements. The result is at least 1.
-- The list must be finite.
length :: NonEmpty a -> Int
length ((:|) _ values) = 1 + lengthList values

-- | Compare the length of a list with a number.
-- The function reads at most as many elements as the number, so it works on an infinite list.
compareLength :: NonEmpty a -> Int -> Ordering
compareLength values target =
  case target < 1 of
    True -> GT
    False -> compareListLength (toList values) target

compareListLength :: [a] -> Int -> Ordering
compareListLength [] remaining =
  case remaining > 0 of
    True -> LT
    False -> EQ
compareListLength (_ : values) remaining =
  case remaining > 0 of
    True -> compareListLength values (remaining - 1)
    False -> GT

-- | Return 'True' if an odd number of elements are 'True'.
xor :: NonEmpty Bool -> Bool
xor ((:|) value values) = foldrList xorValue value values
  where
    xorValue True rest = notBool rest
    xorValue False rest = rest

-- | Make a non-empty list from a seed value.
-- This function is the same as 'unfoldr'.
unfold :: (a -> (b, Maybe a)) -> a -> NonEmpty b
unfold = unfoldr

-- | Make a non-empty list from a list.
-- Return 'Nothing' for an empty list.
nonEmpty :: [a] -> Maybe (NonEmpty a)
nonEmpty [] = Nothing
nonEmpty (value : values) = Just (value :| values)

-- | Split a non-empty list in its first element and the rest.
-- The rest is 'Nothing' if the list has one element.
uncons :: NonEmpty a -> (a, Maybe (NonEmpty a))
uncons ((:|) value values) = (value, nonEmpty values)

-- | Make a non-empty list from a seed value.
-- The step function gives an element and 'Just' a new seed, or 'Nothing' to end the list.
-- The first element always exists.
unfoldr :: (a -> (b, Maybe a)) -> a -> NonEmpty b
unfoldr step seed =
  case step seed of
    (value, next) -> value :| unfoldTail step next

unfoldTail :: (a -> (b, Maybe a)) -> Maybe a -> [b]
unfoldTail _ Nothing = []
unfoldTail step (Just seed) =
  case step seed of
    (value, next) -> value : unfoldTail step next

-- | Return the first element.
head :: NonEmpty a -> a
head ((:|) value _) = value

-- | Return all elements but the first.
tail :: NonEmpty a -> [a]
tail ((:|) _ values) = values

-- | Return the last element.
-- The list must be finite.
last :: NonEmpty a -> a
last ((:|) value values) = lastWithDefault value values

lastWithDefault :: a -> [a] -> a
lastWithDefault value [] = value
lastWithDefault _ (value : values) = lastWithDefault value values

-- | Return all elements but the last.
init :: NonEmpty a -> [a]
init ((:|) value values) = initWithHead value values

initWithHead :: a -> [a] -> [a]
initWithHead _ [] = []
initWithHead value (next : values) = value : initWithHead next values

-- | Make a non-empty list that has one element.
singleton :: a -> NonEmpty a
singleton value = value :| []

-- | Put an element before a non-empty list.
(<|) :: a -> NonEmpty a -> NonEmpty a
value <| values = value :| toList values

-- | Put an element before a non-empty list.
-- This is the same as '(<|)'.
cons :: a -> NonEmpty a -> NonEmpty a
cons = (<|)

-- | Sort a non-empty list in ascending order. The sort is stable.
-- The list must be finite.
sort :: (Ord a) => NonEmpty a -> NonEmpty a
sort values = sortByListToNonEmpty compareValues (toList values)

-- | Sort a non-empty list in ascending order of a key. The sort is stable.
-- The function finds the key again at each comparison.
sortOn :: (Ord b) => (a -> b) -> NonEmpty a -> NonEmpty a
sortOn projection = sortBy (compareOn projection)

-- | Sort a non-empty list in ascending order of a key. The sort is stable.
-- The function finds the key again at each comparison.
sortWith :: (Ord b) => (a -> b) -> NonEmpty a -> NonEmpty a
sortWith projection = sortBy (compareOn projection)

compareOn :: (Ord b) => (a -> b) -> a -> a -> Ordering
compareOn projection left right = compare (projection left) (projection right)

-- | Make a non-empty list from a list.
-- This function raises an error if the list is empty.
fromList :: [a] -> NonEmpty a
fromList [] = emptyNonEmpty
fromList (value : values) = value :| values

emptyNonEmpty :: NonEmpty a
emptyNonEmpty = errorWithoutStackTrace "NonEmpty.fromList: empty list"

-- | Make a list from a non-empty list.
toList :: NonEmpty a -> [a]
toList ((:|) value values) = value : values

-- | Apply a function to each element.
map :: (a -> b) -> NonEmpty a -> NonEmpty b
map f ((:|) value values) = f value :| mapList f values

-- | Return all prefixes of a structure, the shortest first.
-- The first prefix is the empty list.
inits :: (Foldable f) => f a -> NonEmpty [a]
inits values = [] :| nonEmptyInits (foldableToList values)

nonEmptyInits :: [a] -> [[a]]
nonEmptyInits [] = []
nonEmptyInits (value : values) = [value] : mapList (prependValue value) (nonEmptyInits values)

-- | Return all non-empty prefixes of a non-empty list, the shortest first.
inits1 :: NonEmpty a -> NonEmpty (NonEmpty a)
inits1 ((:|) value values) = singleton value :| mapList fromList (nonEmptyInitsFrom value values)

nonEmptyInitsFrom :: a -> [a] -> [[a]]
nonEmptyInitsFrom _ [] = []
nonEmptyInitsFrom value (next : values) =
  [value, next] : mapList (prependValue value) (nonEmptyInitsFrom next values)

-- | Return all suffixes of a structure, the longest first.
-- The last suffix is the empty list.
tails :: (Foldable f) => f a -> NonEmpty [a]
tails values =
  case tailsList (foldableToList values) of
    first : rest -> first :| rest
    [] -> [] :| []

-- | Return all non-empty suffixes of a non-empty list, the longest first.
tails1 :: NonEmpty a -> NonEmpty (NonEmpty a)
tails1 values = values :| mapList fromList (nonEmptyTails (tail values))

nonEmptyTails :: [a] -> [[a]]
nonEmptyTails [] = []
nonEmptyTails values@(_ : rest) = values : nonEmptyTails rest

-- | Put an element in a structure before the first element that is not less than it.
-- If the elements are sorted, the result is sorted.
insert :: (Foldable f, Ord a) => a -> f a -> NonEmpty a
insert value values = fromList (insertByList compareValues value (foldableToList values))

-- | Run an action one or more times.
-- Return the results in a non-empty list.
some1 :: (Alternative f) => f a -> f (NonEmpty a)
some1 values = fmap makeNonEmpty values <*> many values
  where
    makeNonEmpty value rest = value :| rest

-- | Make the list of the partial results of a left fold.
-- The first element is the initial value.
scanl :: (Foldable f) => (b -> a -> b) -> b -> f a -> NonEmpty b
scanl f initial values = initial :| scanlTail f initial (foldableToList values)

scanlTail :: (b -> a -> b) -> b -> [a] -> [b]
scanlTail _ _ [] = []
scanlTail f initial (value : values) =
  case f initial value of
    result -> result : scanlTail f result values

-- | Make the list of the partial results of a right fold.
-- The last element is the initial value.
-- The structure must be finite.
scanr :: (Foldable f) => (a -> b -> b) -> b -> f a -> NonEmpty b
scanr f initial values = fromList (scanrList f initial (foldableToList values))

scanrList :: (a -> b -> b) -> b -> [a] -> [b]
scanrList _ initial [] = [initial]
scanrList f initial (value : values) =
  case scanrList f initial values of
    result : results -> f value result : result : results
    [] -> [initial]

-- | Make the list of the partial results of a left fold that has no initial value.
-- The first element is the first element of the input.
scanl1 :: (a -> a -> a) -> NonEmpty a -> NonEmpty a
scanl1 f ((:|) value values) = value :| scanlTail f value values

-- | Make the list of the partial results of a right fold that has no initial value.
-- The last element is the last element of the input.
-- The list must be finite.
scanr1 :: (a -> a -> a) -> NonEmpty a -> NonEmpty a
scanr1 f values = fromList (scanr1List f (toList values))

scanr1List :: (a -> a -> a) -> [a] -> [a]
scanr1List _ [] = []
scanr1List _ [value] = [value]
scanr1List f (value : values) =
  case scanr1List f values of
    result : results -> f value result : result : results
    [] -> [value]

-- | Put the separator between each pair of neighbor elements.
intersperse :: a -> NonEmpty a -> NonEmpty a
intersperse separator ((:|) value values) = value :| intersperseTail separator values

intersperseTail :: a -> [a] -> [a]
intersperseTail _ [] = []
intersperseTail separator (value : values) = separator : value : intersperseTail separator values

-- | Make an infinite non-empty list of the repeated applications of a function to a value.
iterate :: (a -> a) -> a -> NonEmpty a
iterate f value = value :| iterateList f (f value)

iterateList :: (a -> a) -> a -> [a]
iterateList f value = value : iterateList f (f value)

-- | Repeat a non-empty list without end.
-- The result is infinite.
cycle :: NonEmpty a -> NonEmpty a
cycle ((:|) value values) = value :| repeatedTail
  where
    repeatedTail = values ++ (value : repeatedTail)

-- | Reverse the order of the elements.
-- The list must be finite.
reverse :: NonEmpty a -> NonEmpty a
reverse values = fromList (reverseList (toList values))

-- | Make an infinite non-empty list that repeats one element.
repeat :: a -> NonEmpty a
repeat value = value :| repeatList value

repeatList :: a -> [a]
repeatList value = value : repeatList value

-- | Take the first elements. The result is a list.
-- The result is empty if the count is zero or negative.
take :: Int -> NonEmpty a -> [a]
take count values = takeList count (toList values)

-- | Remove the first elements. The result is a list.
-- The result is the whole list if the count is zero or negative.
drop :: Int -> NonEmpty a -> [a]
drop count values = dropList count (toList values)

-- | Split at a position. The two parts are lists.
-- This is 'take' and 'drop' with the same count.
splitAt :: Int -> NonEmpty a -> ([a], [a])
splitAt count values = splitAtList count (toList values)

-- | Take the longest prefix of elements that satisfy the predicate.
-- The result is a list.
takeWhile :: (a -> Bool) -> NonEmpty a -> [a]
takeWhile predicate values = takeWhileList predicate (toList values)

-- | Remove the longest prefix of elements that satisfy the predicate.
-- The result is a list.
dropWhile :: (a -> Bool) -> NonEmpty a -> [a]
dropWhile predicate values = dropWhileList predicate (toList values)

-- | Split in the longest prefix of elements that satisfy the predicate, and the rest.
-- The two parts are lists.
span :: (a -> Bool) -> NonEmpty a -> ([a], [a])
span predicate values = spanList predicate (toList values)

-- | Split in the longest prefix of elements that do not satisfy the predicate, and the rest.
-- The two parts are lists.
break :: (a -> Bool) -> NonEmpty a -> ([a], [a])
break predicate = span (notBool . predicate)

-- | Keep the elements that satisfy the predicate.
-- The result is a list.
filter :: (a -> Bool) -> NonEmpty a -> [a]
filter predicate values = filterList predicate (toList values)

-- | Split in a list of the elements that satisfy the predicate, and a list of the others.
-- Both lists keep the order of the input.
-- The list must be finite.
partition :: (a -> Bool) -> NonEmpty a -> ([a], [a])
partition predicate values = partitionList predicate (toList values)

-- | Put each run of equal neighbor elements in one non-empty list.
group :: (Foldable f, Eq a) => f a -> [NonEmpty a]
group values = groupByList equalValues (foldableToList values)

-- | Put each run of neighbor elements in one non-empty list.
-- The function compares the first element of a run with each next element.
groupBy :: (Foldable f) => (a -> a -> Bool) -> f a -> [NonEmpty a]
groupBy predicate values = groupByList predicate (foldableToList values)

-- | Put each run of neighbor elements that have equal keys in one non-empty list.
groupWith :: (Foldable f, Eq b) => (a -> b) -> f a -> [NonEmpty a]
groupWith projection = groupBy (equalOn projection)

equalOn :: (Eq b) => (a -> b) -> a -> a -> Bool
equalOn projection left right = projection left == projection right

equalValues :: (Eq a) => a -> a -> Bool
equalValues left right = left == right

compareValues :: (Ord a) => a -> a -> Ordering
compareValues left right = compare left right

-- | Sort the elements by a key. Then put the elements that have equal keys in one non-empty list.
-- The groups are in ascending order of the key.
groupAllWith :: (Ord b) => (a -> b) -> [a] -> [NonEmpty a]
groupAllWith projection values = groupWith projection (sortByList (compareOn projection) values)

-- | Put each run of equal neighbor elements in one non-empty list.
-- The result is a non-empty list of these lists.
group1 :: (Eq a) => NonEmpty a -> NonEmpty (NonEmpty a)
group1 values = groupBy1 equalValues values

-- | Put each run of neighbor elements in one non-empty list.
-- The function compares the first element of a run with each next element.
-- The result is a non-empty list of these lists.
groupBy1 :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupBy1 predicate values = fromList (groupByList predicate (toList values))

-- | Put each run of neighbor elements that have equal keys in one non-empty list.
-- The result is a non-empty list of these lists.
groupWith1 :: (Eq b) => (a -> b) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupWith1 projection = groupBy1 (equalOn projection)

-- | Sort the elements by a key. Then put the elements that have equal keys in one non-empty list.
-- The result is a non-empty list of these lists.
groupAllWith1 :: (Ord b) => (a -> b) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupAllWith1 projection values = fromList (groupAllWith projection (toList values))

-- | Return all permutations of a list.
-- The order of the permutations is not the order of 'Data.List.permutations'.
-- The result always has at least one permutation.
permutations :: [a] -> NonEmpty [a]
permutations values = fromList (permutationsList values)

-- | Return all permutations of a non-empty list.
-- The order of the permutations is not the order of 'Data.List.permutations'.
permutations1 :: NonEmpty a -> NonEmpty (NonEmpty a)
permutations1 values = fromList (mapList fromList (permutationsList (toList values)))

-- | Return 'True' if the list is a prefix of the non-empty list.
isPrefixOf :: (Eq a) => [a] -> NonEmpty a -> Bool
isPrefixOf prefix values = isPrefixOfList prefix (toList values)

-- | Remove each element that is equal to an earlier element.
-- The first of the equal elements stays.
nub :: (Eq a) => NonEmpty a -> NonEmpty a
nub values = nubBy equalValues values

-- | Remove each element that the function relates to an earlier element that stays.
-- The first of the related elements stays.
nubBy :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty a
nubBy predicate values = fromList (nubByList predicate (toList values))

-- | Return the element at an index. The first index is 0.
-- This function raises an error if the index is negative or too large.
(!!) :: NonEmpty a -> Int -> a
values !! index = indexList (toList values) index

infixl 9 !!

-- | Make a non-empty list of pairs from two non-empty lists.
-- The result has the length of the shorter list.
zip :: NonEmpty a -> NonEmpty b -> NonEmpty (a, b)
zip = zipWith makePair

makePair :: a -> b -> (a, b)
makePair left right = (left, right)

-- | Combine two non-empty lists with a function.
-- The result has the length of the shorter list.
zipWith :: (a -> b -> c) -> NonEmpty a -> NonEmpty b -> NonEmpty c
zipWith f ((:|) left lefts) ((:|) right rights) = f left right :| zipWithList f lefts rights

-- | Split a structure of pairs in two structures.
unzip :: (Functor f) => f (a, b) -> (f a, f b)
unzip values = (fmap first values, fmap second values)
  where
    first (left, _) = left
    second (_, right) = right

-- | Swap the rows and the columns of a non-empty list of non-empty lists.
-- Rows can have different lengths. A short row gives no element to the columns after its end.
transpose :: NonEmpty (NonEmpty a) -> NonEmpty (NonEmpty a)
transpose rows = fromList (mapList fromList (transposeLists (mapList toList (toList rows))))

-- | Sort a non-empty list with a comparison function. The sort is stable.
-- The list must be finite.
sortBy :: (a -> a -> Ordering) -> NonEmpty a -> NonEmpty a
sortBy comparison values = fromList (sortByList comparison (toList values))

sortByListToNonEmpty :: (a -> a -> Ordering) -> [a] -> NonEmpty a
sortByListToNonEmpty compareItems values = fromList (sortByList compareItems values)

-- | Join two non-empty lists.
append :: NonEmpty a -> NonEmpty a -> NonEmpty a
append ((:|) value values) right = value :| (values ++ toList right)

-- | Put a list after a non-empty list.
appendList :: NonEmpty a -> [a] -> NonEmpty a
appendList ((:|) value values) suffix = value :| (values ++ suffix)

-- | Put a list before a non-empty list.
prependList :: [a] -> NonEmpty a -> NonEmpty a
prependList [] values = values
prependList (value : values) suffix = value :| (values ++ toList suffix)

mapList :: (a -> b) -> [a] -> [b]
mapList _ [] = []
mapList f (value : values) = f value : mapList f values

prependValue :: a -> [a] -> [a]
prependValue value values = value : values

foldableToList :: (Foldable f) => f a -> [a]
foldableToList values = foldr (:) [] values

foldrList :: (a -> b -> b) -> b -> [a] -> b
foldrList _ initial [] = initial
foldrList f initial (value : values) = f value (foldrList f initial values)

lengthList :: [a] -> Int
lengthList [] = 0
lengthList (_ : values) = 1 + lengthList values

reverseList :: [a] -> [a]
reverseList = reverseOnto []

reverseOnto :: [a] -> [a] -> [a]
reverseOnto result [] = result
reverseOnto result (value : values) = reverseOnto (value : result) values

takeList :: Int -> [a] -> [a]
takeList count values =
  case count <= 0 of
    True -> []
    False ->
      case values of
        [] -> []
        value : rest -> value : takeList (count - 1) rest

dropList :: Int -> [a] -> [a]
dropList count values =
  case count <= 0 of
    True -> values
    False ->
      case values of
        [] -> []
        _ : rest -> dropList (count - 1) rest

splitAtList :: Int -> [a] -> ([a], [a])
splitAtList count values = (takeList count values, dropList count values)

takeWhileList :: (a -> Bool) -> [a] -> [a]
takeWhileList _ [] = []
takeWhileList predicate (value : values) =
  case predicate value of
    True -> value : takeWhileList predicate values
    False -> []

dropWhileList :: (a -> Bool) -> [a] -> [a]
dropWhileList _ [] = []
dropWhileList predicate values@(value : rest) =
  case predicate value of
    True -> dropWhileList predicate rest
    False -> values

spanList :: (a -> Bool) -> [a] -> ([a], [a])
spanList _ [] = ([], [])
spanList predicate values@(value : rest) =
  case predicate value of
    False -> ([], values)
    True ->
      case spanList predicate rest of
        (prefix, suffix) -> (value : prefix, suffix)

filterList :: (a -> Bool) -> [a] -> [a]
filterList _ [] = []
filterList predicate (value : values) =
  case predicate value of
    True -> value : filterList predicate values
    False -> filterList predicate values

partitionList :: (a -> Bool) -> [a] -> ([a], [a])
partitionList _ [] = ([], [])
partitionList predicate (value : values) =
  case partitionList predicate values of
    (matches, misses) ->
      case predicate value of
        True -> (value : matches, misses)
        False -> (matches, value : misses)

groupByList :: (a -> a -> Bool) -> [a] -> [NonEmpty a]
groupByList _ [] = []
groupByList predicate (value : values) =
  case spanList (predicate value) values of
    (matches, rest) -> (value :| matches) : groupByList predicate rest

isPrefixOfList :: (Eq a) => [a] -> [a] -> Bool
isPrefixOfList [] _ = True
isPrefixOfList (_ : _) [] = False
isPrefixOfList (left : lefts) (right : rights) =
  andBool (left == right) (isPrefixOfList lefts rights)

nubByList :: (a -> a -> Bool) -> [a] -> [a]
nubByList _ [] = []
nubByList predicate (value : values) = value : nubByList predicate (filterList (notEqualTo predicate value) values)

notEqualTo :: (a -> a -> Bool) -> a -> a -> Bool
notEqualTo predicate left right = notBool (predicate left right)

indexList :: [a] -> Int -> a
indexList values index =
  case index < 0 of
    True -> indexError
    False ->
      case values of
        [] -> indexError
        value : rest ->
          case index == 0 of
            True -> value
            False -> indexList rest (index - 1)

indexError :: a
indexError = errorWithoutStackTrace "NonEmpty.!! index too large"

zipWithList :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWithList _ [] _ = []
zipWithList _ _ [] = []
zipWithList f (left : lefts) (right : rights) = f left right : zipWithList f lefts rights

transposeLists :: [[a]] -> [[a]]
transposeLists rows =
  case collectColumn rows of
    ([], []) -> []
    (column, rest) -> column : transposeLists rest

collectColumn :: [[a]] -> ([a], [[a]])
collectColumn [] = ([], [])
collectColumn ([] : rows) = collectColumn rows
collectColumn ((value : values) : rows) =
  case collectColumn rows of
    (column, rest) -> (value : column, values : rest)

sortByList :: (a -> a -> Ordering) -> [a] -> [a]
sortByList comparison values = mergeAll comparison (mapList singletonList values)

singletonList :: a -> [a]
singletonList value = [value]

mergeAll :: (a -> a -> Ordering) -> [[a]] -> [a]
mergeAll _ [] = []
mergeAll _ [values] = values
mergeAll comparison runs = mergeAll comparison (mergePairs comparison runs)

mergePairs :: (a -> a -> Ordering) -> [[a]] -> [[a]]
mergePairs _ [] = []
mergePairs _ [values] = [values]
mergePairs comparison (left : remaining) =
  case remaining of
    right : runs -> mergeLists comparison left right : mergePairs comparison runs
    [] -> [left]

mergeLists :: (a -> a -> Ordering) -> [a] -> [a] -> [a]
mergeLists _ [] right = right
mergeLists _ left [] = left
mergeLists comparison left@(x : xs) right@(y : ys) =
  case comparison x y of
    GT -> y : mergeLists comparison left ys
    _ -> x : mergeLists comparison xs right

insertByList :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertByList _ value [] = [value]
insertByList comparison value values@(next : rest) =
  case comparison value next of
    GT -> next : insertByList comparison value rest
    _ -> value : values

tailsList :: [a] -> [[a]]
tailsList values@(_ : rest) = values : tailsList rest
tailsList [] = [[]]

permutationsList :: [a] -> [[a]]
permutationsList [] = [[]]
permutationsList (value : values) = concatMapList (insertEverywhere value) (permutationsList values)

concatMapList :: (a -> [b]) -> [a] -> [b]
concatMapList _ [] = []
concatMapList f (value : values) = f value ++ concatMapList f values

insertEverywhere :: a -> [a] -> [[a]]
insertEverywhere value values = (value : values) : insertAfterPrefixes value values

insertAfterPrefixes :: a -> [a] -> [[a]]
insertAfterPrefixes _ [] = []
insertAfterPrefixes value (first : rest) =
  mapList (prependValue first) (insertEverywhere value rest)

notBool :: Bool -> Bool
notBool True = False
notBool False = True

andBool :: Bool -> Bool -> Bool
andBool True value = value
andBool False _ = False
