-- | The list functions of "Data.List" before they accepted each 'Foldable'
-- type. Each function here accepts only a list.
module GHC.OldList
  ( (++),
    head,
    last,
    tail,
    init,
    uncons,
    unsnoc,
    singleton,
    null,
    length,
    map,
    reverse,
    intersperse,
    intercalate,
    transpose,
    subsequences,
    permutations,
    foldl,
    foldl',
    foldl1,
    foldl1',
    foldr,
    foldr1,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    sum,
    product,
    maximum,
    minimum,
    scanl,
    scanl',
    scanl1,
    scanr,
    scanr1,
    mapAccumL,
    mapAccumR,
    iterate,
    iterate',
    repeat,
    replicate,
    cycle,
    unfoldr,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    dropWhileEnd,
    span,
    break,
    stripPrefix,
    group,
    inits,
    tails,
    isPrefixOf,
    isSuffixOf,
    isInfixOf,
    elem,
    notElem,
    lookup,
    find,
    filter,
    partition,
    (!?),
    (!!),
    elemIndex,
    elemIndices,
    findIndex,
    findIndices,
    zip,
    zip3,
    zip4,
    zip5,
    zip6,
    zip7,
    zipWith,
    zipWith3,
    zipWith4,
    zipWith5,
    zipWith6,
    zipWith7,
    unzip,
    unzip3,
    unzip4,
    unzip5,
    unzip6,
    unzip7,
    lines,
    words,
    unlines,
    unwords,
    nub,
    delete,
    (\\),
    union,
    intersect,
    sort,
    sortOn,
    insert,
    nubBy,
    deleteBy,
    deleteFirstsBy,
    unionBy,
    intersectBy,
    groupBy,
    sortBy,
    insertBy,
    maximumBy,
    minimumBy,
    genericLength,
    genericTake,
    genericDrop,
    genericSplitAt,
    genericIndex,
    genericReplicate,
  )
where

import Data.Foldable qualified as Foldable
import Data.List (delete, deleteBy, deleteFirstsBy, dropWhileEnd, elemIndex, elemIndices, findIndex, findIndices, genericDrop, genericIndex, genericLength, genericReplicate, genericSplitAt, genericTake, group, groupBy, inits, insert, insertBy, intercalate, intersect, intersectBy, intersperse, isInfixOf, isPrefixOf, isSuffixOf, lines, nub, nubBy, partition, permutations, singleton, sort, sortBy, sortOn, stripPrefix, subsequences, tails, transpose, unfoldr, union, unionBy, unlines, unwords, unzip4, unzip5, unzip6, unzip7, words, zip4, zip5, zip6, zip7, zipWith4, zipWith5, zipWith6, zipWith7, (\\))
import Data.Traversable qualified as Traversable
import GHC.Internal.Base (Maybe)
import GHC.Internal.Classes (Ordering)
import GHC.Internal.Data.Bool (Bool)
import GHC.List (all, and, any, break, concat, concatMap, cycle, drop, dropWhile, elem, filter, foldl, foldl', foldl1, foldl1', foldr, foldr1, head, init, iterate, iterate', last, length, lookup, map, maximum, minimum, notElem, null, or, product, repeat, replicate, reverse, scanl, scanl', scanl1, scanr, scanr1, span, splitAt, sum, tail, take, takeWhile, uncons, unsnoc, unzip, unzip3, zip, zip3, zipWith, zipWith3, (!!), (!?), (++))

-- | The first element that satisfies the predicate.
find :: (a -> Bool) -> [a] -> Maybe a
find = Foldable.find

-- | The largest element for the given comparison. The list must not be empty.
maximumBy :: (a -> a -> Ordering) -> [a] -> a
maximumBy = Foldable.maximumBy

-- | The smallest element for the given comparison. The list must not be empty.
minimumBy :: (a -> a -> Ordering) -> [a] -> a
minimumBy = Foldable.minimumBy

-- | Map the elements from left to right with an accumulator.
mapAccumL :: (acc -> x -> (acc, y)) -> acc -> [x] -> (acc, [y])
mapAccumL = Traversable.mapAccumL

-- | Map the elements from right to left with an accumulator.
mapAccumR :: (acc -> x -> (acc, y)) -> acc -> [x] -> (acc, [y])
mapAccumR = Traversable.mapAccumR
