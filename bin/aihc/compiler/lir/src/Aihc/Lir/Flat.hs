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
    freezeBufferWith,
    Table,
    newTable,
    openRow,
    pushValue,
    freezeTableWith,

    -- * Bits
    Bits,
    newBits,
    setBit,
    clearBit,
    clearRow,
    unionRow,
    replaceRow,
    forBits,
  )
where

import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Array.Base (STUArray (..), UArray (..))
import Data.Array.Unboxed (Array, listArray)
import Data.Bits (complement, countTrailingZeros, shiftL, (.&.), (.|.))
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import GHC.Arr qualified as Arr
import GHC.Exts (Int (..), indexArray#, indexIntArray#, newByteArray#, readIntArray#, setByteArray#, unsafeFreezeByteArray#, writeIntArray#, (*#))
import GHC.ST (ST (..))

-- | These wrappers fix the array type, which the class of the operation
-- leaves open. Every array starts at index zero.
boxedArray :: Int -> [e] -> Array Int e
boxedArray size = listArray (0, size - 1)

-- | The element at an index of a boxed array.
{-# INLINE boxedAt #-}
boxedAt :: Array Int e -> Int -> e
boxedAt (Arr.Array _ _ size array) index@(I# index#) =
  checkIndex index size (case indexArray# array index# of (# element #) -> element)

-- | Check that an index is inside an array of the given size, and give the
-- answer when it is.
{-# INLINE checkIndex #-}
checkIndex :: Int -> Int -> a -> a
checkIndex index size answer
  | index >= 0 && index < size = answer
  | otherwise = indexError index size

{-# NOINLINE indexError #-}
indexError :: Int -> Int -> a
indexError index size = error ("Aihc.Lir.Flat: index " <> show index <> " is outside an array of " <> show size <> " elements")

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
readInt (STUArray _ _ size bytes) index@(I# index#) =
  checkIndex index size $ ST $ \state -> case readIntArray# bytes index# state of
    (# state', element #) -> (# state', I# element #)

{-# INLINE writeInt #-}
writeInt :: STUArray s Int Int -> Int -> Int -> ST s ()
writeInt (STUArray _ _ size bytes) index@(I# index#) (I# element) =
  checkIndex index size $ ST $ \state -> case writeIntArray# bytes index# element state of
    state' -> (# state', () #)

-- | Freeze an array of integers. The array must not change after this.
{-# INLINE freezeInts #-}
freezeInts :: STUArray s Int Int -> ST s (UArray Int Int)
freezeInts (STUArray low high size bytes) = ST $ \state -> case unsafeFreezeByteArray# bytes state of
  (# state', frozen #) -> (# state', UArray low high size frozen #)

-- | The element at an index of a frozen array of integers.
{-# INLINE (!) #-}
(!) :: UArray Int Int -> Int -> Int
(!) (UArray _ _ size bytes) index@(I# index#) = checkIndex index size (I# (indexIntArray# bytes index#))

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
data Rows = Rows !(UArray Int Int) !(UArray Int Int)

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
  entries <- newIntBuffer 16
  walk (\ !row !value -> pushInt entries row >> pushInt entries value)
  pairs <- freezeBufferWith keep entries
  let entryCount = lengthOf pairs `div` 2
  offsets <- newInts (rowCount + 1) 0
  forUpTo entryCount (\at -> addTo offsets (pairs ! (2 * at) + 1) 1)
  scanSums offsets rowCount
  cursor <- newInts (rowCount + 1) 0
  forUpTo (rowCount + 1) (\index -> readInt offsets index >>= writeInt cursor index)
  values <- newInts entryCount 0
  forUpTo entryCount $ \at -> do
    let row = pairs ! (2 * at)
    position <- readInt cursor row
    writeInt cursor row (position + 1)
    writeInt values position (pairs ! (2 * at + 1))
  Rows <$> freezeInts offsets <*> freezeInts values

-- | A growable array of integers. The count lives in the first element, so
-- a push writes no boxed value.
newtype IntBuffer s = IntBuffer (STRef s (STUArray s Int Int))

newIntBuffer :: Int -> ST s (IntBuffer s)
newIntBuffer capacity = IntBuffer <$> (newInts (max 4 capacity + 1) 0 >>= newSTRef)

{-# INLINE pushInt #-}
pushInt :: IntBuffer s -> Int -> ST s ()
pushInt (IntBuffer arrayRef) value = do
  array <- readSTRef arrayRef
  count <- readInt array 0
  let capacity = intsSize array
  target <-
    if count + 1 < capacity
      then pure array
      else do
        bigger <- newInts (capacity * 2) 0
        forUpTo capacity (\index -> readInt array index >>= writeInt bigger index)
        writeSTRef arrayRef bigger
        pure bigger
  writeInt target (count + 1) value
  writeInt target 0 (count + 1)

{-# INLINE bufferLength #-}
bufferLength :: IntBuffer s -> ST s Int
bufferLength (IntBuffer arrayRef) = readSTRef arrayRef >>= (`readInt` 0)

-- | Freeze a buffer, and give the position and the value of each element to
-- a function on the way.
{-# INLINE freezeBufferWith #-}
freezeBufferWith :: (Int -> Int -> Int) -> IntBuffer s -> ST s (UArray Int Int)
freezeBufferWith rename buffer@(IntBuffer arrayRef) = do
  count <- bufferLength buffer
  array <- readSTRef arrayRef
  result <- newInts count 0
  forUpTo count (\index -> readInt array (index + 1) >>= writeInt result index . rename index)
  freezeInts result

-- | Leave a value as it is.
keep :: Int -> Int -> Int
keep _ value = value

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

-- | Close the last row and freeze the table, with the values renamed.
freezeTableWith :: (Int -> Int) -> Table s -> ST s Rows
freezeTableWith rename table@(Table offsets values) = do
  openRow table
  Rows <$> freezeBufferWith keep offsets <*> freezeBufferWith (const rename) values

-- | One set of values for each row: one bit for each value, in rows of
-- @stride@ words. A word is an 'Int' of 64 bits.
data Bits s = Bits !(STUArray s Int Int) !Int

newBits :: Int -> Int -> ST s (Bits s)
newBits rowCount valueCount = Bits <$> newInts (rowCount * stride) 0 <*> pure stride
  where
    stride = max 1 ((valueCount + 63) `div` 64)

{-# INLINE changeBit #-}
changeBit :: (Int -> Int -> Int) -> Bits s -> Int -> Int -> ST s ()
changeBit change (Bits array stride) row value = do
  let index = row * stride + (value `div` 64)
  word <- readInt array index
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
unionRow (Bits into stride) row (Bits from _) fromRow =
  forUpTo stride $ \word -> do
    there <- readInt from (fromRow * stride + word)
    here <- readInt into (row * stride + word)
    writeInt into (row * stride + word) (here .|. there)

-- | Copy one row over another, and say whether that row changed.
{-# INLINE replaceRow #-}
replaceRow :: Bits s -> Int -> Bits s -> Int -> ST s Bool
replaceRow (Bits into stride) row (Bits from _) fromRow = go 0 False
  where
    go word changed
      | word >= stride = pure changed
      | otherwise = do
          there <- readInt from (fromRow * stride + word)
          here <- readInt into (row * stride + word)
          when (here /= there) (writeInt into (row * stride + word) there)
          go (word + 1) (changed || here /= there)

-- | Run an action on every value of one row, lowest first.
{-# INLINE forBits #-}
forBits :: Bits s -> Int -> (Int -> ST s ()) -> ST s ()
forBits (Bits array stride) row act =
  forUpTo stride $ \word -> do
    bits <- readInt array (row * stride + word)
    values (word * 64) bits
  where
    values base bits
      | bits == 0 = pure ()
      | otherwise = (act $! base + countTrailingZeros bits) >> values base (bits .&. (bits - 1))
