{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Boxed arrays that use the 'Ix' class for indices, and their mutable
-- version in the 'ST' monad.
module GHC.Internal.Arr
  ( Ix (..),
    Array (..),
    STArray (..),
    arrEleBottom,
    array,
    listArray,
    (!),
    safeRangeSize,
    negRange,
    safeIndex,
    badSafeIndex,
    bounds,
    numElements,
    numElementsSTArray,
    indices,
    elems,
    assocs,
    accumArray,
    adjust,
    (//),
    accum,
    amap,
    ixmap,
    eqArray,
    cmpArray,
    cmpIntArray,
    newSTArray,
    boundsSTArray,
    readSTArray,
    writeSTArray,
    freezeSTArray,
    thawSTArray,
    foldlElems,
    foldlElems',
    foldl1Elems,
    foldrElems,
    foldrElems',
    foldr1Elems,
    fill,
    done,
    unsafeArray,
    unsafeArray',
    lessSafeIndex,
    unsafeAt,
    unsafeReplace,
    unsafeAccumArray,
    unsafeAccumArray',
    unsafeAccum,
    unsafeReadSTArray,
    unsafeWriteSTArray,
    unsafeFreezeSTArray,
    unsafeThawSTArray,
  )
where

import GHC.Internal.Int (Int (..))
import GHC.Internal.Base qualified as Base
import GHC.Internal.Ix (Ix (..))
import GHC.Prim
  ( Array#,
    (+#),
    (-#),
    (==#),
    MutableArray#,
    indexArray#,
    newArray#,
    readArray#,
    sameMutableArray#,
    unsafeFreezeArray#,
    unsafeThawArray#,
    writeArray#,
  )
import GHC.Internal.Base (Functor (..), Monad (..), ($), (++), (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Control.Monad.Fail (MonadFail (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..), showChar, showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.Internal.ST (ST (..), STRep, runST)
import GHC.Types (Type)

infixl 9 !, //

-- | An immutable, non-strict boxed array.
data Array i (e :: Type) = Array i i Int (Array# e)

-- | A mutable, non-strict boxed array in an 'ST' state thread.
data STArray s i (e :: Type) = STArray i i Int (MutableArray# s e)

instance Eq (STArray s i e) where
  STArray _ _ _ left == STArray _ _ _ right =
    case sameMutableArray# left right of
      0# -> False
      _ -> True

  left /= right = not (left == right)

-- | The value stored in an uninitialized immutable array slot.
arrEleBottom :: a
arrEleBottom = errorWithoutStackTrace "(Array.!): undefined array element"

-- The list functions of this module are good consumers and good
-- producers, as in GHC. A consumer is a 'Base.foldr' and a producer is a
-- 'Base.build'. They are INLINE, thus the fusion rules remove the list
-- between an array and the code that makes or reads its elements.

-- | Make an array from bounds and a list of index and element pairs.
-- If the range of the bounds is negative, this function raises an error.
-- An index that is not in the bounds raises an error.
-- A slot that no pair gives holds 'arrEleBottom'.
-- If two pairs have the same index, the later pair wins.
-- The elements are not evaluated.
array :: (Ix i) => (i, i) -> [(i, e)] -> Array i e
array bounds' associations =
  let size = safeRangeSize bounds'
   in unsafeArray' bounds' size (indexAssociations bounds' size associations)
{-# INLINE array #-}

-- | Like 'array', but each pair has an offset in place of an index.
-- The offsets are not checked and the range size is not checked.
unsafeArray :: (Ix i) => (i, i) -> [(Int, e)] -> Array i e
unsafeArray bounds' = unsafeArray' bounds' (rangeSize bounds')
{-# INLINE unsafeArray #-}

-- | Like 'unsafeArray', but the caller gives the number of elements.
-- The offsets are not checked.
unsafeArray' :: (i, i) -> Int -> [(Int, e)] -> Array i e
unsafeArray' (lower, upper) size@(I# size#) associations =
  runST
    ( ST
        ( \state ->
            case newArray# size# arrEleBottom state of
              (# nextState, mutable# #) ->
                Base.foldr (fill mutable#) (done lower upper size mutable#) associations nextState
        )
    )
{-# INLINE unsafeArray' #-}

-- | Write an element at an offset in a mutable array, then run the next step.
-- The offset is not checked.
fill :: MutableArray# s e -> (Int, e) -> STRep s a -> STRep s a
fill mutable# (I# index#, value) next state =
  case writeArray# mutable# index# value state of
    nextState -> next nextState
{-# INLINE fill #-}

-- | Freeze a mutable array with the given bounds and size, then return it.
-- This function does not copy the array.
done :: i -> i -> Int -> MutableArray# s e -> STRep s (Array i e)
done lower upper size mutable# state =
  case unsafeFreezeArray# mutable# state of
    (# nextState, immutable# #) -> (# nextState, Array lower upper size immutable# #)
{-# INLINE done #-}

-- | The elements go to the slots in order. The list can be longer than
-- the array. Then the elements after the last slot are not used.
listArray :: (Ix i) => (i, i) -> [e] -> Array i e
listArray (lower, upper) values =
  runST
    ( ST
        ( \state ->
            case safeRangeSize (lower, upper) of
              size@(I# size#) ->
                case newArray# size# arrEleBottom state of
                  (# nextState, mutable# #) ->
                    let step value next index# current =
                          case writeArray# mutable# index# value current of
                            written ->
                              case index# ==# (size# -# 1#) of
                                1# -> written
                                _ -> next (index# +# 1#) written
                        filled =
                          case size# of
                            0# -> nextState
                            _ -> Base.foldr step (\_ current -> current) values 0# nextState
                     in done lower upper size mutable# filled
        )
    )
{-# INLINE listArray #-}

-- | Get the element at an index.
-- The index goes through 'index' of the 'Ix' class.
-- An index that is not in the bounds raises an error.
(!) :: (Ix i) => Array i e -> i -> e
array'@(Array lower upper size _) ! index' =
  unsafeAt array' (safeIndex (lower, upper) size index')
{-# INLINE (!) #-}

-- | Get the number of elements in the range of the bounds.
-- If the number is negative, this function raises an error.
safeRangeSize :: (Ix i) => (i, i) -> Int
safeRangeSize bounds' =
  case rangeSize bounds' of
    size ->
      case size < 0 of
        True -> negRange
        False -> size

-- | The error value for a negative range size. It has the message
-- @Negative range size@.
negRange :: Int
negRange = errorWithoutStackTrace "Negative range size"

-- | Get the offset of an index, given the bounds and the number of elements.
-- If the offset is not in the range from zero to the size, this function
-- calls 'badSafeIndex'.
safeIndex :: (Ix i) => (i, i) -> Int -> i -> Int
safeIndex bounds' size index' =
  case index bounds' index' of
    offset ->
      case 0 <= offset && offset < size of
        True -> offset
        False -> badSafeIndex offset size

-- | Get the offset of an index with 'index' of the 'Ix' class.
-- This function does not compare the offset with the size.
lessSafeIndex :: (Ix i) => (i, i) -> Int -> i -> Int
lessSafeIndex bounds' _ = index bounds'

-- | Report an offset outside the array, with the message of GHC. Only an
-- 'Ix' instance whose 'index' gives such an offset gets here.
badSafeIndex :: Int -> Int -> Int
badSafeIndex offset size =
  errorWithoutStackTrace
    ("Error in array index; " ++ show offset ++ " not in range [0.." ++ show size ++ ")")

-- | Get the element at an offset. The offset is not checked.
unsafeAt :: Array i e -> Int -> e
unsafeAt (Array _ _ _ immutable#) (I# index#) = case indexArray# immutable# index# of (# element #) -> element
{-# INLINE unsafeAt #-}

-- | Get the lower bound and the upper bound of an array.
bounds :: Array i e -> (i, i)
bounds (Array lower upper _ _) = (lower, upper)

-- | Get the number of elements of an array.
numElements :: Array i e -> Int
numElements (Array _ _ size _) = size

-- | Get the list of the indices in the bounds of an array.
indices :: (Ix i) => Array i e -> [i]
indices (Array lower upper _ _) = range (lower, upper)
{-# INLINE indices #-}

-- | The read of a slot does not evaluate the element. Thus the list
-- holds the element itself and not a thunk of the read.
elems :: Array i e -> [e]
elems (Array _ _ (I# size#) immutable#) =
  Base.build
    ( \cons nil ->
        let go index# =
              case index# ==# size# of
                1# -> nil
                _ -> case indexArray# immutable# index# of
                  (# element #) -> cons element (go (index# +# 1#))
         in go 0#
    )
{-# INLINE elems #-}

-- | Get the list of index and element pairs of an array, in index order.
assocs :: (Ix i) => Array i e -> [(i, e)]
assocs array'@(Array lower upper _ _) =
  Base.build (\cons nil -> Base.foldr (\index' rest -> cons (index', array' ! index') rest) nil (range (lower, upper)))
{-# INLINE assocs #-}

-- | Make an array in which each slot starts with the initial element.
-- Each pair then combines its value with the element in its slot.
-- The pairs are used in list order.
-- If the range of the bounds is negative, this function raises an error.
-- An index that is not in the bounds raises an error.
accumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(i, a)] -> Array i e
accumArray combine initial bounds' associations =
  let size = safeRangeSize bounds'
   in unsafeAccumArray' combine initial bounds' size (indexAssociations bounds' size associations)
{-# INLINE accumArray #-}

-- | Like 'accumArray', but each pair has an offset in place of an index.
-- The offsets are not checked and the range size is not checked.
unsafeAccumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(Int, a)] -> Array i e
unsafeAccumArray combine initial bounds' =
  unsafeAccumArray' combine initial bounds' (rangeSize bounds')
{-# INLINE unsafeAccumArray #-}

-- | Like 'unsafeAccumArray', but the caller gives the number of elements.
unsafeAccumArray' :: (e -> a -> e) -> e -> (i, i) -> Int -> [(Int, a)] -> Array i e
unsafeAccumArray' combine initial (lower, upper) size@(I# size#) associations =
  runST
    ( ST
        ( \state ->
            case newArray# size# initial state of
              (# nextState, mutable# #) ->
                Base.foldr (adjust' combine mutable#) (done lower upper size mutable#) associations nextState
        )
    )
{-# INLINE unsafeAccumArray' #-}

-- | Read the element at an offset in a mutable array.
-- Then write the result of the combining function there, and run the next step.
-- The offset is not checked. The new element is not evaluated.
adjust :: (e -> a -> e) -> MutableArray# s e -> (Int, a) -> STRep s b -> STRep s b
adjust combine mutable# (I# index#, value) next state =
  case readArray# mutable# index# state of
    (# readState, old #) ->
      case writeArray# mutable# index# (combine old value) readState of
        writeState -> next writeState

adjust' :: (e -> a -> e) -> MutableArray# s e -> (Int, a) -> STRep s b -> STRep s b
adjust' combine mutable# (I# index#, value) next state =
  case readArray# mutable# index# state of
    (# readState, old #) ->
      case combine old value of
        combined ->
          case writeArray# mutable# index# combined readState of
            writeState -> next writeState
{-# INLINE adjust' #-}

-- | Make a copy of an array in which the given pairs replace elements.
-- An index that is not in the bounds raises an error.
-- If two pairs have the same index, the later pair wins.
(//) :: (Ix i) => Array i e -> [(i, e)] -> Array i e
array'@(Array lower upper size _) // associations =
  unsafeReplace array' (indexedAssociations (lower, upper) size associations)

-- | Like '(//)', but each pair has an offset in place of an index.
-- The offsets are not checked.
unsafeReplace :: Array i e -> [(Int, e)] -> Array i e
unsafeReplace array' associations =
  runST
    ( do
        mutable@(STArray lower upper size mutable#) <- thawSTArray array'
        writeAssociations mutable associations
        unsafeFreezeSTArray (STArray lower upper size mutable#)
    )

-- | Make a copy of an array in which each pair combines its value with
-- the element at its index. The pairs are used in list order.
-- An index that is not in the bounds raises an error.
accum :: (Ix i) => (e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
accum combine array'@(Array lower upper size _) associations =
  unsafeAccum combine array' (indexedAssociations (lower, upper) size associations)

-- | Like 'accum', but each pair has an offset in place of an index.
-- The offsets are not checked.
unsafeAccum :: (e -> a -> e) -> Array i e -> [(Int, a)] -> Array i e
unsafeAccum combine array' associations =
  runST
    ( do
        mutable <- thawSTArray array'
        accumulateAssociations combine mutable associations
        unsafeFreezeSTArray mutable
    )

-- | Apply a function to each element of an array. The bounds do not change.
-- The function applications are not evaluated.
amap :: (a -> b) -> Array i a -> Array i b
amap function array' =
  unsafeArray' (bounds array') (numElements array') (mapElements 0 function array')

-- | Make an array with new bounds.
-- The element at an index @i@ is the element of the old array at @function i@.
ixmap :: (Ix i, Ix j) => (i, i) -> (i -> j) -> Array j e -> Array i e
ixmap bounds' function array' =
  array bounds' (mapIndices function array' (range bounds'))

-- | Test if two arrays are equal.
-- Two empty arrays are equal. Other arrays are equal if they have the
-- same bounds and equal elements.
eqArray :: (Ix i, Eq e) => Array i e -> Array i e -> Bool
eqArray left@(Array lowerLeft upperLeft sizeLeft _) right@(Array lowerRight upperRight sizeRight _) =
  case sizeLeft == 0 of
    True -> sizeRight == 0
    False ->
      lowerLeft
        == lowerRight
        && upperLeft
        == upperRight
        && sizeLeft
        == sizeRight
        && equalElements 0 sizeLeft left right

-- | Compare two arrays.
-- An empty array is smaller than an array that is not empty.
-- Other arrays are compared by the lower bound, then the elements,
-- then the upper bound.
cmpArray :: (Ix i, Ord e) => Array i e -> Array i e -> Ordering
cmpArray left@(Array lowerLeft upperLeft sizeLeft _) right@(Array lowerRight upperRight sizeRight _) =
  case sizeLeft == 0 of
    True -> compare sizeLeft sizeRight
    False ->
      case sizeRight == 0 of
        True -> GT
        False ->
          case compare lowerLeft lowerRight of
            EQ ->
              case compareElements 0 (min sizeLeft sizeRight) left right of
                EQ -> compare upperLeft upperRight
                result -> result
            result -> result

-- | 'cmpArray' for arrays with an 'Int' index.
cmpIntArray :: (Ord e) => Array Int e -> Array Int e -> Ordering
cmpIntArray = cmpArray

instance Functor (Array i) where
  fmap = amap

instance Foldable (Array i) where
  foldr step initial array' = foldr step initial (elems array')
  length = numElements
  null array' = numElements array' == 0

instance (Ix i) => Traversable (Array i) where
  traverse function array' = fmap (listArray (bounds array')) (traverse function (elems array'))

instance (Ix i, Eq e) => Eq (Array i e) where
  (==) = eqArray

  left /= right = not (left == right)

instance (Ix i, Ord e) => Ord (Array i e) where
  compare = cmpArray
  left < right = arrayLess (cmpArray left right)
  left <= right = arrayLessOrEqual (cmpArray left right)
  left > right = arrayGreater (cmpArray left right)
  left >= right = arrayGreaterOrEqual (cmpArray left right)
  max left right =
    case cmpArray left right of
      LT -> right
      _ -> left
  min left right =
    case cmpArray left right of
      GT -> right
      _ -> left

instance (Ix i, Show i, Show e) => Show (Array i e) where
  showsPrec precedence array' =
    showParen (precedence > 10)
      $ showString "array "
      . showsPrec 11 (bounds array')
      . showChar ' '
      . showsPrec 11 (assocs array')

-- | The text is the output of 'show': @array@, the bounds, and the
-- associations, as in GHC.
instance (Ix i, Read i, Read e) => Read (Array i e) where
  readsPrec precedence =
    readParen
      (precedence > 10)
      ( \input ->
          [ (array bounds' associations, rest)
          | ("array", afterName) <- lex input,
            (bounds', afterBounds) <- readsPrec 11 afterName,
            (associations, rest) <- readsPrec 11 afterBounds
          ]
      )

-- | Make a mutable array in which each slot holds the given element.
-- If the range of the bounds is negative, this function raises an error.
newSTArray :: (Ix i) => (i, i) -> e -> ST s (STArray s i e)
newSTArray bounds' = newRawSTArray bounds' (safeRangeSize bounds')

newRawSTArray :: (i, i) -> Int -> e -> ST s (STArray s i e)
newRawSTArray (lower, upper) size@(I# size#) initial =
  ST
    ( \state ->
        case newArray# size# initial state of
          (# nextState, mutable# #) -> (# nextState, STArray lower upper size mutable# #)
    )

-- | Get the lower bound and the upper bound of a mutable array.
boundsSTArray :: STArray s i e -> (i, i)
boundsSTArray (STArray lower upper _ _) = (lower, upper)

-- | Get the number of elements of a mutable array.
numElementsSTArray :: STArray s i e -> Int
numElementsSTArray (STArray _ _ size _) = size

-- | Read the element at an index of a mutable array.
-- An index that is not in the bounds raises an error.
readSTArray :: (Ix i) => STArray s i e -> i -> ST s e
readSTArray array'@(STArray lower upper size _) index' =
  unsafeReadSTArray array' (safeIndex (lower, upper) size index')

-- | Read the element at an offset of a mutable array.
-- The offset is not checked.
unsafeReadSTArray :: STArray s i e -> Int -> ST s e
unsafeReadSTArray (STArray _ _ _ mutable#) (I# index#) = ST (readArray# mutable# index#)

-- | Write an element at an index of a mutable array.
-- An index that is not in the bounds raises an error.
writeSTArray :: (Ix i) => STArray s i e -> i -> e -> ST s ()
writeSTArray array'@(STArray lower upper size _) index' =
  unsafeWriteSTArray array' (safeIndex (lower, upper) size index')

-- | Write an element at an offset of a mutable array.
-- The offset is not checked.
unsafeWriteSTArray :: STArray s i e -> Int -> e -> ST s ()
unsafeWriteSTArray (STArray _ _ _ mutable#) (I# index#) value =
  ST
    ( \state ->
        case writeArray# mutable# index# value state of
          nextState -> (# nextState, () #)
    )

-- | Make an immutable copy of a mutable array.
freezeSTArray :: STArray s i e -> ST s (Array i e)
freezeSTArray source@(STArray lower upper size _) = do
  destination <- newRawSTArray (lower, upper) size arrEleBottom
  copyMutable 0 size source destination
  unsafeFreezeSTArray destination

-- | Make an immutable array from a mutable array without a copy.
-- Do not write to the mutable array after this call.
unsafeFreezeSTArray :: STArray s i e -> ST s (Array i e)
unsafeFreezeSTArray (STArray lower upper size mutable#) =
  ST
    ( \state ->
        case unsafeFreezeArray# mutable# state of
          (# nextState, immutable# #) -> (# nextState, Array lower upper size immutable# #)
    )

-- | Make a mutable copy of an immutable array.
thawSTArray :: Array i e -> ST s (STArray s i e)
thawSTArray source = do
  destination <- newRawSTArray (bounds source) (numElements source) arrEleBottom
  copyImmutable 0 (numElements source) source destination
  return destination

-- | Make a mutable array from an immutable array without a copy.
-- Do not use the immutable array after this call.
unsafeThawSTArray :: Array i e -> ST s (STArray s i e)
unsafeThawSTArray (Array lower upper size immutable#) =
  ST
    ( \state ->
        case unsafeThawArray# immutable# state of
          (# nextState, mutable# #) -> (# nextState, STArray lower upper size mutable# #)
    )

-- | Fold the elements from the first slot to the last slot, with a function
-- that takes the element and the result for the later elements.
foldrElems :: (a -> b -> b) -> b -> Array i a -> b
foldrElems combine initial array' = foldRightFrom 0 (numElements array') combine initial array'

-- | Fold the elements from the first slot to the last slot, with a function
-- that takes the result for the earlier elements and the element.
foldlElems :: (b -> a -> b) -> b -> Array i a -> b
foldlElems combine initial array' = foldLeftFrom 0 (numElements array') combine initial array'

-- | Fold the elements from the last slot to the first slot.
-- The loop starts at the last slot and keeps an accumulator.
foldrElems' :: (a -> b -> b) -> b -> Array i a -> b
foldrElems' combine initial array' =
  strictFoldRightFrom (numElements array' - 1) combine initial array'

-- | Fold the elements from the first slot to the last slot.
-- The loop keeps an accumulator.
foldlElems' :: (b -> a -> b) -> b -> Array i a -> b
foldlElems' combine initial array' =
  strictFoldLeftFrom 0 (numElements array') combine initial array'

-- | Fold the elements from the first slot to the last slot, with no initial
-- value. For an empty array, this function raises the error
-- @foldr1: empty Array@.
foldl1Elems :: (a -> a -> a) -> Array i a -> a
foldl1Elems combine array' =
  case numElements array' == 0 of
    True -> emptyFold
    False -> foldLeftFrom 1 (numElements array') combine (unsafeAt array' 0) array'

-- | Fold the elements from the first slot to the last slot, with no initial
-- value. For an empty array, this function raises the error
-- @foldr1: empty Array@.
foldr1Elems :: (a -> a -> a) -> Array i a -> a
foldr1Elems combine array' =
  case numElements array' == 0 of
    True -> emptyFold
    False -> foldRightFrom 0 (numElements array' - 1) combine (unsafeAt array' (numElements array' - 1)) array'

emptyFold :: a
emptyFold = errorWithoutStackTrace "foldr1: empty Array"

-- | The associations with the offset of each index, as a good producer
-- and a good consumer.
indexAssociations :: (Ix i) => (i, i) -> Int -> [(i, a)] -> [(Int, a)]
indexAssociations bounds' size associations =
  Base.build (\cons nil -> Base.foldr (\(index', value) rest -> cons (safeIndex bounds' size index', value) rest) nil associations)
{-# INLINE indexAssociations #-}

indexedAssociations :: (Ix i) => (i, i) -> Int -> [(i, a)] -> [(Int, a)]
indexedAssociations _ _ [] = []
indexedAssociations bounds' size ((index', value) : rest) =
  (safeIndex bounds' size index', value) : indexedAssociations bounds' size rest

mapElements :: Int -> (a -> b) -> Array i a -> [(Int, b)]
mapElements index' function array' =
  case index' == numElements array' of
    True -> []
    False ->
      (index', function (unsafeAt array' index')) : mapElements (index' + 1) function array'

mapIndices :: (Ix j) => (i -> j) -> Array j e -> [i] -> [(i, e)]
mapIndices _ _ [] = []
mapIndices function array' (index' : rest) =
  (index', array' ! function index') : mapIndices function array' rest

equalElements :: (Eq e) => Int -> Int -> Array i e -> Array i e -> Bool
equalElements index' size left right =
  case index' == size of
    True -> True
    False ->
      unsafeAt left index'
        == unsafeAt right index'
        && equalElements (index' + 1) size left right

compareElements :: (Ord e) => Int -> Int -> Array i e -> Array i e -> Ordering
compareElements index' size left right =
  case index' == size of
    True -> EQ
    False ->
      case compare (unsafeAt left index') (unsafeAt right index') of
        EQ -> compareElements (index' + 1) size left right
        result -> result

arrayLess :: Ordering -> Bool
arrayLess LT = True
arrayLess _ = False

arrayLessOrEqual :: Ordering -> Bool
arrayLessOrEqual GT = False
arrayLessOrEqual _ = True

arrayGreater :: Ordering -> Bool
arrayGreater GT = True
arrayGreater _ = False

arrayGreaterOrEqual :: Ordering -> Bool
arrayGreaterOrEqual LT = False
arrayGreaterOrEqual _ = True

writeAssociations :: STArray s i e -> [(Int, e)] -> ST s ()
writeAssociations _ [] = return ()
writeAssociations array' ((index', value) : rest) =
  unsafeWriteSTArray array' index' value >> writeAssociations array' rest

accumulateAssociations :: (e -> a -> e) -> STArray s i e -> [(Int, a)] -> ST s ()
accumulateAssociations _ _ [] = return ()
accumulateAssociations combine array' ((index', value) : rest) = do
  old <- unsafeReadSTArray array' index'
  case combine old value of
    combined -> unsafeWriteSTArray array' index' combined
  accumulateAssociations combine array' rest

copyMutable :: Int -> Int -> STArray s i e -> STArray s i e -> ST s ()
copyMutable index' size source destination = do
  case index' == size of
    True -> return ()
    False -> do
      value <- unsafeReadSTArray source index'
      unsafeWriteSTArray destination index' value
      copyMutable (index' + 1) size source destination

copyImmutable :: Int -> Int -> Array i e -> STArray s i e -> ST s ()
copyImmutable index' size source destination = do
  case index' == size of
    True -> return ()
    False -> do
      unsafeWriteSTArray destination index' (unsafeAt source index')
      copyImmutable (index' + 1) size source destination

foldRightFrom :: Int -> Int -> (a -> b -> b) -> b -> Array i a -> b
foldRightFrom index' size combine initial array' =
  case index' == size of
    True -> initial
    False -> combine (unsafeAt array' index') (foldRightFrom (index' + 1) size combine initial array')

foldLeftFrom :: Int -> Int -> (b -> a -> b) -> b -> Array i a -> b
foldLeftFrom index' size combine initial array' =
  case index' == size of
    True -> initial
    False -> foldLeftFrom (index' + 1) size combine (combine initial (unsafeAt array' index')) array'

strictFoldRightFrom :: Int -> (a -> b -> b) -> b -> Array i a -> b
strictFoldRightFrom index' combine initial array' =
  case index' < 0 of
    True -> initial
    False ->
      case combine (unsafeAt array' index') initial of
        result -> strictFoldRightFrom (index' - 1) combine result array'

strictFoldLeftFrom :: Int -> Int -> (b -> a -> b) -> b -> Array i a -> b
strictFoldLeftFrom index' size combine initial array' =
  case index' == size of
    True -> initial
    False ->
      case combine initial (unsafeAt array' index') of
        result -> strictFoldLeftFrom (index' + 1) size combine result array'
