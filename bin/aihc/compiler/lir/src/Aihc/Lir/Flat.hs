{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Flat containers on unboxed arrays.
--
-- A compiler pass that runs on every function of every module cannot afford
-- one small container for each instruction. These types give the passes of
-- "Aihc.Lir.RegAlloc" what they would otherwise take from @containers@, with
-- no allocation for each element:
--
-- * 'Rows' is a list of lists in two arrays, and 'buildRows' makes one from
--   a walk that reports its entries in any order.
-- * 'IntBuffer' is a growable array, and 'Table' builds 'Rows' with it, one
--   row after another.
-- * 'Bits' is a set of numbers, or one set for each row.
--
-- The loops are monomorphic in 'ST' on purpose: a loop that is polymorphic
-- in the monad allocates a closure for each step. The loops are also strict
-- in their counters and in the values they give to the action. An action
-- that the compiler does not inline otherwise receives a thunk for each
-- step.
--
-- The element operations are monomorphic too, and they use the primitive
-- operations of the arrays directly. The 'MArray' and 'IArray' classes of
-- @array@ give each access a dictionary, and a compiler that does not
-- specialise the access then allocates a thunk for the bounds, the size,
-- and the index of each read. Each operation still checks its index.
module Aihc.Lir.Flat
  ( -- * Arrays
    boxedArray,
    boxedAt,
    newInts,
    readInt,
    writeInt,
    freezeInts,
    (!),
    lengthOf,

    -- * Flags
    newFlags,
    readFlag,
    writeFlag,
    flagAt,

    -- * Loops
    forUpTo,
    forDownFrom,
    forEach,
    addTo,
    scanSums,

    -- * Rows
    Rows,
    rowFrom,
    rowTo,
    rowAt,
    rowsSize,
    forRow,
    buildRows,

    -- * Buffers
    IntBuffer,
    newIntBuffer,
    pushInt,
    bufferLength,
    freezeBuffer,
    freezeBufferRanked,
    Table,
    newTable,
    openRow,
    pushValue,
    freezeTable,
    freezeTableRanked,

    -- * Bits
    Bits,
    newBits,
    setBit,
    clearBit,
    clearRow,
    unionRow,
    flowRow,
    forBits,
  )
where

import Control.Exception (ErrorCall (..), SomeException, toException)
import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Array.Base (STUArray (..), UArray (..))
import Data.Array.Unboxed (Array, listArray)
import Data.Bits (complement, countTrailingZeros, shiftL, (.&.), (.|.))
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import GHC.Arr qualified as Arr
import GHC.Exts (Int (..), indexArray#, indexIntArray#, int2Word#, isTrue#, ltWord#, newByteArray#, raise#, readIntArray#, setByteArray#, unsafeFreezeByteArray#, writeIntArray#, (*#))
import GHC.ST (ST (..))

-- | These wrappers fix the array type, which the class of the operation
-- leaves open. Every array starts at index zero.
boxedArray :: Int -> [e] -> Array Int e
boxedArray size = listArray (0, size - 1)

-- | The element at an index of a boxed array.
{-# INLINE boxedAt #-}
boxedAt :: Array Int e -> Int -> e
boxedAt (Arr.Array _ _ size array) index@(I# index#)
  | inside index size = case indexArray# array index# of (# element #) -> element
  | otherwise = raise# (indexException index size)

-- | Whether an index is inside an array of the given size. A negative index
-- is a very large number without a sign, so one comparison is sufficient.
{-# INLINE inside #-}
inside :: Int -> Int -> Bool
inside (I# index) (I# size) = isTrue# (ltWord# (int2Word# index) (int2Word# size))

-- An access that fails raises the exception with the primitive operation, at
-- the end of the state function. The compiler knows that this operation does
-- not return, so the failure keeps no value of the caller live. A call to
-- 'error' can return as far as the compiler knows. Then each access has a
-- continuation, and the code after the access is a function of its own.

{-# NOINLINE indexException #-}
indexException :: Int -> Int -> SomeException
indexException index size = toException (ErrorCall ("Aihc.Lir.Flat: index " <> show index <> " is outside an array of " <> show size <> " elements"))

-- | A new array of integers, with each element set to a value.
--
-- Most arrays start at zero or at -1. Each byte of these values is the same,
-- so one primitive operation sets all of the array. Other values need a loop.
newInts :: Int -> Int -> ST s (STUArray s Int Int)
newInts size value = do
  let !count@(I# count#) = max 0 size
  array <- ST $ \state -> case newByteArray# (count# *# 8#) state of
    (# state', bytes #) -> (# state', STUArray 0 (count - 1) count bytes #)
  case value of
    0 -> fillBytes array 0
    -1 -> fillBytes array 255
    _ -> forUpTo count (\index -> writeInt array index value)
  pure array

-- | Set each byte of an array of integers to the same value.
fillBytes :: STUArray s Int Int -> Int -> ST s ()
fillBytes (STUArray _ _ (I# count#) bytes) (I# byte#) =
  ST $ \state -> case setByteArray# bytes 0# (count# *# 8#) byte# state of
    state' -> (# state', () #)

{-# INLINE readInt #-}
readInt :: STUArray s Int Int -> Int -> ST s Int
readInt (STUArray _ _ size bytes) index@(I# index#) = ST $ \state ->
  if inside index size
    then case readIntArray# bytes index# state of
      (# state', element #) -> (# state', I# element #)
    else raise# (indexException index size)

{-# INLINE writeInt #-}
writeInt :: STUArray s Int Int -> Int -> Int -> ST s ()
writeInt (STUArray _ _ size bytes) index@(I# index#) (I# element) = ST $ \state ->
  if inside index size
    then case writeIntArray# bytes index# element state of
      state' -> (# state', () #)
    else raise# (indexException index size)

-- | Freeze an array of integers. The array must not change after this.
{-# INLINE freezeInts #-}
freezeInts :: STUArray s Int Int -> ST s (UArray Int Int)
freezeInts (STUArray low high size bytes) = ST $ \state -> case unsafeFreezeByteArray# bytes state of
  (# state', frozen #) -> (# state', UArray low high size frozen #)

-- | The element at an index of a frozen array of integers.
{-# INLINE (!) #-}
(!) :: UArray Int Int -> Int -> Int
(!) (UArray _ _ size bytes) index@(I# index#)
  | inside index size = I# (indexIntArray# bytes index#)
  | otherwise = raise# (indexException index size)

infixl 9 !

-- | How many elements a mutable array of integers holds.
{-# INLINE intsSize #-}
intsSize :: STUArray s Int Int -> Int
intsSize (STUArray _ _ size _) = size

{-# INLINE lengthOf #-}
lengthOf :: UArray Int Int -> Int
lengthOf (UArray _ _ size _) = size

-- | An array of flags is an array of integers that holds zero or one.
{-# INLINE newFlags #-}
newFlags :: Int -> Bool -> ST s (STUArray s Int Int)
newFlags size flag = newInts size (fromEnum flag)

{-# INLINE readFlag #-}
readFlag :: STUArray s Int Int -> Int -> ST s Bool
readFlag array index = (/= 0) <$> readInt array index

{-# INLINE writeFlag #-}
writeFlag :: STUArray s Int Int -> Int -> Bool -> ST s ()
writeFlag array index flag = writeInt array index (fromEnum flag)

{-# INLINE flagAt #-}
flagAt :: UArray Int Int -> Int -> Bool
flagAt array index = array ! index /= 0

-- | Run an action on every number below a limit, lowest first.
{-# INLINE forUpTo #-}
forUpTo :: Int -> (Int -> ST s ()) -> ST s ()
forUpTo limit act = go 0
  where
    go !index = when (index < limit) (act index >> go (index + 1))

-- | Run an action on every number of a range, highest first.
{-# INLINE forDownFrom #-}
forDownFrom :: Int -> Int -> (Int -> ST s ()) -> ST s ()
forDownFrom highest lowest act = go highest
  where
    go !index = when (index >= lowest) (act index >> go (index - 1))

-- | Run an action on every element of a list, with its position.
{-# INLINE forEach #-}
forEach :: [a] -> (Int -> a -> ST s ()) -> ST s ()
forEach items act = go 0 items
  where
    go !_ [] = pure ()
    go !position (item : rest) = act position item >> go (position + 1) rest

{-# INLINE addTo #-}
addTo :: STUArray s Int Int -> Int -> Int -> ST s ()
addTo array index by = readInt array index >>= writeInt array index . (+ by)

-- | Turn counts into offsets, in place.
scanSums :: STUArray s Int Int -> Int -> ST s ()
scanSums array count = forUpTo count (\index -> readInt array index >>= addTo array (index + 1))

-- | Rows of values in one array: row @i@ holds the values from
-- @offsets ! i@ up to @offsets ! (i + 1)@.
data Rows = Rows {-# UNPACK #-} !(UArray Int Int) {-# UNPACK #-} !(UArray Int Int)

rowFrom, rowTo :: Rows -> Int -> Int
rowFrom (Rows offsets _) index = offsets ! index
rowTo (Rows offsets _) index = offsets ! (index + 1)

{-# INLINE rowAt #-}
rowAt :: Rows -> Int -> Int
rowAt (Rows _ values) at = values ! at

-- | How many values all the rows hold together.
{-# INLINE rowsSize #-}
rowsSize :: Rows -> Int
rowsSize (Rows _ values) = lengthOf values

{-# INLINE forRow #-}
forRow :: Rows -> Int -> (Int -> ST s ()) -> ST s ()
forRow rows index act = go (rowFrom rows index)
  where
    go !at
      | at < rowTo rows index = (act $! rowAt rows at) >> go (at + 1)
      | otherwise = pure ()

-- | Build rows from a walk that reports the row and the value of every
-- entry. Each row keeps the order the walk reports its entries in.
--
-- The walk runs one time and puts each entry in a buffer. Then the rows
-- come from the buffer. A walk that runs two times is not inlined, and its
-- action then receives a thunk for each entry.
{-# INLINE buildRows #-}
buildRows :: Int -> ((Int -> Int -> ST s ()) -> ST s ()) -> ST s Rows
buildRows rowCount walk = do
  !entries <- newIntBuffer 16
  walk (\ !row !value -> pushInt entries row >> pushInt entries value)
  !pairs <- freezeBuffer entries
  let entryCount = lengthOf pairs `div` 2
  -- The element after a row is the cursor of the row: it starts at the
  -- offset of the row, and it ends at the offset of the next row.
  !offsets <- newInts (rowCount + 2) 0
  forUpTo entryCount (\at -> addTo offsets (pairs ! (2 * at) + 2) 1)
  scanSums offsets (rowCount + 1)
  !values <- newInts entryCount 0
  forUpTo entryCount $ \at -> do
    let !cursor = pairs ! (2 * at) + 1
    !position <- readInt offsets cursor
    writeInt offsets cursor (position + 1)
    writeInt values position (pairs ! (2 * at + 1))
  Rows <$> freezeInts offsets <*> freezeInts values

-- | A growable array of integers. The count lives in the last element of
-- the array, so a push writes no boxed value, and the values start at the
-- first element. Thus a frozen buffer is the same array with a smaller size.
newtype IntBuffer s = IntBuffer (STRef s (STUArray s Int Int))

newIntBuffer :: Int -> ST s (IntBuffer s)
newIntBuffer capacity = IntBuffer <$> (newInts (max 4 capacity + 1) 0 >>= newSTRef)

{-# INLINE pushInt #-}
pushInt :: IntBuffer s -> Int -> ST s ()
pushInt (IntBuffer arrayRef) value = do
  !array <- readSTRef arrayRef
  let !capacity = intsSize array - 1
  !count <- readInt array capacity
  if count < capacity
    then writeInt array count value >> writeInt array capacity (count + 1)
    else growBuffer arrayRef array value

-- | Put a value into a full buffer, in an array of twice the size.
{-# NOINLINE growBuffer #-}
growBuffer :: STRef s (STUArray s Int Int) -> STUArray s Int Int -> Int -> ST s ()
growBuffer arrayRef array value = do
  let !count = intsSize array - 1
      !capacity = 2 * count + 1
  !bigger <- newInts (capacity + 1) 0
  forUpTo count (\index -> readInt array index >>= writeInt bigger index)
  writeInt bigger count value
  writeInt bigger capacity (count + 1)
  writeSTRef arrayRef bigger

{-# INLINE bufferLength #-}
bufferLength :: IntBuffer s -> ST s Int
bufferLength (IntBuffer arrayRef) = do
  !array <- readSTRef arrayRef
  readInt array (intsSize array - 1)

-- | The elements of a buffer. The buffer must not change after this.
freezeBuffer :: IntBuffer s -> ST s (UArray Int Int)
freezeBuffer (IntBuffer arrayRef) = do
  !array <- readSTRef arrayRef
  !count <- readInt array (intsSize array - 1)
  freezePrefix array count

-- | Freeze the first elements of an array, without a copy.
freezePrefix :: STUArray s Int Int -> Int -> ST s (UArray Int Int)
freezePrefix (STUArray _ _ _ bytes) !count = ST $ \state -> case unsafeFreezeByteArray# bytes state of
  (# state', frozen #) -> (# state', UArray 0 (count - 1) count frozen #)

-- | The elements of a buffer of tuples, with a new number for the first
-- element of each tuple. The size of a tuple is one or two. A negative
-- element stays as it is. The buffer must not change after this.
freezeBufferRanked :: Int -> UArray Int Int -> IntBuffer s -> ST s (UArray Int Int)
freezeBufferRanked !size !ranks (IntBuffer arrayRef) = do
  !array <- readSTRef arrayRef
  !count <- readInt array (intsSize array - 1)
  let go !index = when (index < count) $ do
        !value <- readInt array index
        when (value >= 0) (writeInt array index (ranks ! value))
        go (index + size)
  go 0
  freezePrefix array count

-- | Rows under construction. The encoder opens each row in turn and pushes
-- the values of the row into it.
data Table s = Table !(IntBuffer s) !(IntBuffer s)

newTable :: Int -> Int -> ST s (Table s)
newTable rowCount valueCount = Table <$> newIntBuffer rowCount <*> newIntBuffer valueCount

{-# INLINE openRow #-}
openRow :: Table s -> ST s ()
openRow (Table offsets values) = bufferLength values >>= pushInt offsets

{-# INLINE pushValue #-}
pushValue :: Table s -> Int -> ST s ()
pushValue (Table _ values) = pushInt values

-- | Close the last row and freeze the table.
freezeTable :: Table s -> ST s Rows
freezeTable table@(Table offsets values) = do
  openRow table
  Rows <$> freezeBuffer offsets <*> freezeBuffer values

-- | Freeze the table with a new number for each value.
freezeTableRanked :: UArray Int Int -> Table s -> ST s Rows
freezeTableRanked ranks table@(Table offsets values) = do
  openRow table
  Rows <$> freezeBuffer offsets <*> freezeBufferRanked 1 ranks values

-- | One set of values for each row: one bit for each value, in rows of
-- @stride@ words. A word is an 'Int' of 64 bits.
data Bits s = Bits {-# UNPACK #-} !(STUArray s Int Int) !Int

newBits :: Int -> Int -> ST s (Bits s)
newBits rowCount valueCount = Bits <$> newInts (rowCount * stride) 0 <*> pure stride
  where
    stride = max 1 ((valueCount + 63) `div` 64)

{-# INLINE changeBit #-}
changeBit :: (Int -> Int -> Int) -> Bits s -> Int -> Int -> ST s ()
changeBit change (Bits array stride) row value = do
  let index = row * stride + (value `div` 64)
  !word <- readInt array index
  writeInt array index (change word (1 `shiftL` (value `mod` 64)))

{-# INLINE setBit #-}
setBit :: Bits s -> Int -> Int -> ST s ()
setBit bits row value = changeBit (.|.) bits row value

{-# INLINE clearBit #-}
clearBit :: Bits s -> Int -> Int -> ST s ()
clearBit bits row value = changeBit (\word bit -> word .&. complement bit) bits row value

-- | Empty one row.
{-# INLINE clearRow #-}
clearRow :: Bits s -> Int -> ST s ()
clearRow (Bits array stride) row = forUpTo stride (\word -> writeInt array (row * stride + word) 0)

-- | Add every value of one row to another row.
{-# INLINE unionRow #-}
unionRow :: Bits s -> Int -> Bits s -> Int -> ST s ()
unionRow (Bits !into !stride) !row (Bits !from _) !fromRow =
  forUpTo stride $ \word -> do
    !there <- readInt from (fromRow * stride + word)
    !here <- readInt into (row * stride + word)
    writeInt into (row * stride + word) (here .|. there)

-- | Set a row to the values of a second row without the values of a third
-- row, and with the values of a fourth row. Say whether the row changed.
flowRow :: Bits s -> Bits s -> Bits s -> Bits s -> Int -> ST s Bool
flowRow (Bits !into !stride) (Bits !from _) (Bits !without _) (Bits !with _) !row = go (row * stride) False
  where
    end = (row + 1) * stride
    go !index !changed
      | index >= end = pure changed
      | otherwise = do
          !flowing <- readInt from index
          !stopped <- readInt without index
          !added <- readInt with index
          !here <- readInt into index
          let there = (flowing .&. complement stopped) .|. added
          if here == there
            then go (index + 1) changed
            else writeInt into index there >> go (index + 1) True

-- | Run an action on every value of one row, lowest first.
{-# INLINE forBits #-}
forBits :: Bits s -> Int -> (Int -> ST s ()) -> ST s ()
forBits (Bits array stride) row act =
  forUpTo stride $ \word -> do
    !bits <- readInt array (row * stride + word)
    values (word * 64) bits
  where
    values base bits
      | bits == 0 = pure ()
      | otherwise = (act $! base + countTrailingZeros bits) >> values base (bits .&. (bits - 1))
