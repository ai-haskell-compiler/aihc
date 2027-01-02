{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Arrays of numbers for the points-to analysis.
--
-- The analysis of a large program has millions of set nodes, edges, and
-- locations. The collector does not read an array of numbers, but it reads
-- and copies each object of a tree. More than one thread can also read and
-- write such an array, and the runtime copies no data for them.
--
-- The functions do not examine the positions. Set 'checksPositions' to find
-- a wrong position.
module Aihc.Grin.PointsTo.Arrays
  ( -- * Numbers
    Numbers,
    newNumbers,
    readWord,
    writeWord,
    readHalf,
    writeHalf,
    addAtomic,
    writeAtomic,

    -- * Arrays that grow
    Growing,
    newGrowing,
    contents,
    ensureBytes,

    -- * Lists that grow at the end
    Buffer,
    newBuffer,
    bufferLength,
    setBufferLength,
    bufferContents,
    bufferRoom,
    pushWord,
    pushWords,
    pushHalf,

    -- * Many lists in one array
    Pool,
    newPool,
    poolContents,
    newSlice,
    extendSlice,
    freeSlice,
    freeSliceLater,
    releaseSlices,

    -- * Hash tables
    Table,
    newTable,
    newKeySet,
    findKey,
    insertKey,
    keyCount,

    -- * Sets of bits
    insertMember,
    clearMember,
    testMember,
    memberWords,
    memberBytes,

    -- * Loops
    forBelow,
    forRange,
    sumBelow,
  )
where

import Control.Monad (unless, when)
import Data.Bits (countLeadingZeros, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.Primitive.ByteArray (MutableByteArray (..), copyMutableByteArray, getSizeofMutableByteArray, newByteArray, readByteArray, setByteArray, writeByteArray)
import GHC.Exts (Int (..), RealWorld, atomicWriteIntArray#, fetchAddIntArray#)
import GHC.IO (IO (..))

-- | An array of numbers. Each number is a word of eight bytes or a half of a
-- word. The reader and the writer of an array use the same size.
type Numbers = MutableByteArray RealWorld

-- | Examine each position. This is only for a search for a defect.
checksPositions :: Bool
checksPositions = False

checkPosition :: Int -> Numbers -> Int -> IO ()
checkPosition width numbers index =
  when checksPositions $ do
    size <- getSizeofMutableByteArray numbers
    when (index < 0 || (index + 1) * width > size) (error ("points-to: position " <> show index <> " of " <> show (size `div` width)))
{-# INLINE checkPosition #-}

-- | A new array with the given number of words. Each word has the value.
newNumbers :: Int -> Int -> IO Numbers
newNumbers count value = do
  numbers <- newByteArray (8 * count)
  setByteArray numbers 0 count value
  pure numbers

readWord :: Numbers -> Int -> IO Int
readWord numbers index = checkPosition 8 numbers index >> readByteArray numbers index
{-# INLINE readWord #-}

writeWord :: Numbers -> Int -> Int -> IO ()
writeWord numbers index value = checkPosition 8 numbers index >> writeByteArray numbers index value
{-# INLINE writeWord #-}

-- | Read a number of four bytes, with its sign.
readHalf :: Numbers -> Int -> IO Int
readHalf numbers index = do
  checkPosition 4 numbers index
  value <- readByteArray numbers index
  pure $! fromIntegral (value :: Int32)
{-# INLINE readHalf #-}

writeHalf :: Numbers -> Int -> Int -> IO ()
writeHalf numbers index value = checkPosition 4 numbers index >> writeByteArray numbers index (fromIntegral value :: Int32)
{-# INLINE writeHalf #-}

-- | Add to a word. The result is the value before. No other thread can write
-- the word between the read and the write.
addAtomic :: Numbers -> Int -> Int -> IO Int
addAtomic (MutableByteArray numbers) (I# index) (I# value) =
  IO (\state -> case fetchAddIntArray# numbers index value state of (# state', old #) -> (# state', I# old #))

-- | Write a word. A thread that reads the word with 'addAtomic' also sees the
-- data that this thread wrote before it.
writeAtomic :: Numbers -> Int -> Int -> IO ()
writeAtomic (MutableByteArray numbers) (I# index) (I# value) =
  IO (\state -> (# atomicWriteIntArray# numbers index value state, () #))

-- | An array that can grow. A thread that has the contents must read them
-- again after the array grows.
newtype Growing = Growing (IORef Numbers)

-- | A new array with the given number of words. Each word has the value.
newGrowing :: Int -> Int -> IO Growing
newGrowing count value = Growing <$> (newIORef =<< newNumbers count value)

contents :: Growing -> IO Numbers
contents (Growing ref) = readIORef ref
{-# INLINE contents #-}

-- | Make an array hold at least the given number of bytes. Each new word is
-- zero.
ensureBytes :: Growing -> Int -> IO ()
ensureBytes (Growing ref) bytes = do
  numbers <- readIORef ref
  size <- getSizeofMutableByteArray numbers
  when (bytes > size) $ do
    let !size' = max (2 * size) ((bytes + 7) .&. (-8))
    grown <- newByteArray size'
    copyMutableByteArray grown 0 numbers 0 size
    setByteArray grown (size `unsafeShiftR` 3) ((size' - size) `unsafeShiftR` 3) (0 :: Int)
    writeIORef ref grown

-- | A list that grows at its end. Its length has a cache line of its own,
-- because different threads can write the lengths of two lists.
data Buffer = Buffer !(IORef Numbers) !Numbers

-- | The position of a value with a cache line of its own.
ownLine :: Int
ownLine = 8

newBuffer :: Int -> IO Buffer
newBuffer count = Buffer <$> (newIORef =<< newByteArray (8 * count)) <*> newNumbers (2 * ownLine) 0

bufferLength :: Buffer -> IO Int
bufferLength (Buffer _ size) = readWord size ownLine
{-# INLINE bufferLength #-}

setBufferLength :: Buffer -> Int -> IO ()
setBufferLength (Buffer _ size) = writeWord size ownLine
{-# INLINE setBufferLength #-}

bufferContents :: Buffer -> IO Numbers
bufferContents (Buffer ref _) = readIORef ref
{-# INLINE bufferContents #-}

-- | The contents of a list with room for the given number of bytes.
bufferRoom :: Buffer -> Int -> IO Numbers
bufferRoom (Buffer ref _) bytes = do
  numbers <- readIORef ref
  size <- getSizeofMutableByteArray numbers
  if bytes <= size then pure numbers else growBuffer ref numbers size bytes
{-# INLINE bufferRoom #-}

growBuffer :: IORef Numbers -> Numbers -> Int -> Int -> IO Numbers
growBuffer ref numbers size bytes = do
  grown <- newByteArray (max bytes (2 * size))
  copyMutableByteArray grown 0 numbers 0 size
  writeIORef ref grown
  pure grown
{-# NOINLINE growBuffer #-}

pushWord :: Buffer -> Int -> IO ()
pushWord buffer value = do
  count <- bufferLength buffer
  numbers <- bufferRoom buffer (8 * (count + 1))
  writeWord numbers count value
  setBufferLength buffer (count + 1)
{-# INLINE pushWord #-}

-- | Add two words.
pushWords :: Buffer -> Int -> Int -> IO ()
pushWords buffer first second = do
  count <- bufferLength buffer
  numbers <- bufferRoom buffer (8 * (count + 2))
  writeWord numbers count first
  writeWord numbers (count + 1) second
  setBufferLength buffer (count + 2)
{-# INLINE pushWords #-}

-- | Add a number of four bytes. The length of such a list counts halves of
-- words.
pushHalf :: Buffer -> Int -> IO ()
pushHalf buffer value = do
  count <- bufferLength buffer
  numbers <- bufferRoom buffer (4 * (count + 1))
  writeHalf numbers count value
  setBufferLength buffer (count + 1)
{-# INLINE pushHalf #-}

-- | Lists of numbers of four bytes in one array. Each list has a slice of
-- the array. The size of a slice is a power of two.
--
-- Other threads can read a list while its owner makes it longer. Thus a
-- slice that is no longer in use stays as it is until 'releaseSlices'.
data Pool = Pool
  { poolNumbers :: !Growing,
    -- | The first element that no slice had, and then the first free slice
    -- of each size. The first word of a free slice is the next one.
    poolFree :: !Numbers,
    -- | The slices that become free at the next release.
    poolReleased :: !Buffer,
    -- | The slices that become free at the release after the next one.
    poolReleasedLater :: !Buffer
  }

noSlice :: Int
noSlice = -1

newPool :: IO Pool
newPool = do
  free <- newNumbers 48 noSlice
  writeWord free 0 0
  Pool <$> newGrowing 1024 0 <*> pure free <*> newBuffer 64 <*> newBuffer 64

poolContents :: Pool -> IO Numbers
poolContents = contents . poolNumbers
{-# INLINE poolContents #-}

-- | The size of the slice of a list, as the exponent of a power of two.
sizeClass :: Int -> Int
sizeClass count = if count <= 2 then 1 else 64 - countLeadingZeros (count - 1)
{-# INLINE sizeClass #-}

-- | The position of a new slice for a list of the given length.
newSlice :: Pool -> Int -> IO Int
newSlice pool count = do
  let !size = sizeClass count
  found <- readWord (poolFree pool) size
  if found /= noSlice
    then do
      numbers <- poolContents pool
      low <- readHalf numbers found
      high <- readHalf numbers (found + 1)
      writeWord (poolFree pool) size ((low .&. 0xFFFFFFFF) .|. (high `unsafeShiftL` 32))
      pure found
    else do
      end <- readWord (poolFree pool) 0
      let !end' = end + (1 `unsafeShiftL` size)
      ensureBytes (poolNumbers pool) (4 * end')
      writeWord (poolFree pool) 0 end'
      pure end

-- | The position of a list that gets a new length. The list can move. Its
-- old slice then becomes free at the next release.
extendSlice :: Pool -> Int -> Int -> Int -> IO Int
extendSlice pool at count count'
  | count > 0 && sizeClass count == sizeClass count' = pure at
  | otherwise = do
      at' <- newSlice pool count'
      when (count > 0) $ do
        numbers <- poolContents pool
        copyMutableByteArray numbers (4 * at') numbers (4 * at) (4 * count)
        freeSlice pool at count
      pure at'

-- | Make the slice of a list free at the next release.
freeSlice :: Pool -> Int -> Int -> IO ()
freeSlice pool = freeInto (poolReleased pool)

-- | Make the slice of a list free at the release after the next one.
freeSliceLater :: Pool -> Int -> Int -> IO ()
freeSliceLater pool = freeInto (poolReleasedLater pool)

freeInto :: Buffer -> Int -> Int -> IO ()
freeInto buffer at count = unless (count == 0) (pushWord buffer (at * 64 + sizeClass count))

releaseSlices :: Pool -> IO ()
releaseSlices pool = do
  count <- bufferLength (poolReleased pool)
  unless (count == 0) $ do
    released <- bufferContents (poolReleased pool)
    numbers <- poolContents pool
    forBelow count $ \index -> do
      slice <- readWord released index
      let !at = slice `unsafeShiftR` 6
          !size = slice .&. 63
      next <- readWord (poolFree pool) size
      writeHalf numbers at next
      writeHalf numbers (at + 1) (next `unsafeShiftR` 32)
      writeWord (poolFree pool) size at
    setBufferLength (poolReleased pool) 0
  later <- bufferLength (poolReleasedLater pool)
  unless (later == 0) $ do
    slices <- bufferContents (poolReleasedLater pool)
    forBelow later (\index -> readWord slices index >>= pushWord (poolReleased pool))
    setBufferLength (poolReleasedLater pool) 0

-- | A hash table from positive numbers to numbers, or a hash set of positive
-- numbers. At most half of the places are in use. A place has one word in a
-- set, and two words in a table. The last array has the number of the keys,
-- and the number of the places less one.
data Table = Table
  { -- | The size of a place, as the exponent of a power of two.
    tableShift :: !Int,
    tablePlaces :: !(IORef Numbers),
    tableCounts :: !Numbers
  }

noKey :: Int
noKey = -1

newTable, newKeySet :: IO Table
newTable = newHashTable 1
newKeySet = newHashTable 0

newHashTable :: Int -> IO Table
newHashTable shift = do
  places <- newIORef =<< newNumbers (64 `unsafeShiftL` shift) noKey
  counts <- newNumbers (3 * ownLine) 0
  writeWord counts (ownLine + 1) 63
  pure (Table shift places counts)

-- | The position of a key, or the free position for it.
positionOf :: Int -> Numbers -> Int -> Int -> IO Int
positionOf shift places mask key = go (((key * 0x9E3779B97F4A7C15) `unsafeShiftR` 32) .&. mask)
  where
    go !place = do
      let !position = place `unsafeShiftL` shift
      found <- readWord places position
      if found == key || found == noKey then pure position else go ((place + 1) .&. mask)
{-# INLINE positionOf #-}

-- | The number of a key, or -1 if the table does not have the key.
findKey :: Table -> Int -> IO Int
findKey table key = do
  places <- readIORef (tablePlaces table)
  mask <- readWord (tableCounts table) (ownLine + 1)
  position <- positionOf (tableShift table) places mask key
  found <- readWord places position
  if found == key then readWord places (position + 1) else pure (-1)

-- | The number of the keys.
keyCount :: Table -> IO Int
keyCount table = readWord (tableCounts table) ownLine

-- | Add a key. The result is false if the table or the set has the key. A
-- set does not keep the number.
insertKey :: Table -> Int -> Int -> IO Bool
insertKey (Table shift ref counts) key value = do
  places <- readIORef ref
  mask <- readWord counts (ownLine + 1)
  position <- positionOf shift places mask key
  found <- readWord places position
  if found == key
    then pure False
    else do
      writeWord places position key
      when (shift == 1) (writeWord places (position + 1) value)
      count <- readWord counts ownLine
      writeWord counts ownLine (count + 1)
      when (2 * (count + 1) > mask) (growTable places mask)
      pure True
  where
    growTable places mask = do
      let !mask' = 2 * mask + 1
      larger <- newNumbers ((mask' + 1) `unsafeShiftL` shift) noKey
      forBelow (mask + 1) $ \place -> do
        let !old = place `unsafeShiftL` shift
        known <- readWord places old
        unless (known == noKey) $ do
          position <- positionOf shift larger mask' known
          writeWord larger position known
          when (shift == 1) (readWord places (old + 1) >>= writeWord larger (position + 1))
      writeIORef ref larger
      writeWord counts (ownLine + 1) mask'

-- | Add a number to a set of bits. The result is false if the set has it.
insertMember :: Numbers -> Int -> IO Bool
insertMember bits member = do
  let !at = member `unsafeShiftR` 6
      !bit = 1 `unsafeShiftL` (member .&. 63)
  word <- readWord bits at
  if word .&. bit /= 0
    then pure False
    else True <$ writeWord bits at (word .|. bit)
{-# INLINE insertMember #-}

-- | Remove a number and its neighbors from a set of bits. A caller that
-- makes the full set empty does this for each number of the set.
clearMember :: Numbers -> Int -> IO ()
clearMember bits member = writeWord bits (member `unsafeShiftR` 6) 0
{-# INLINE clearMember #-}

-- | Whether a set of bits has a number.
testMember :: Numbers -> Int -> IO Bool
testMember bits member = do
  word <- readWord bits (member `unsafeShiftR` 6)
  pure $! word .&. (1 `unsafeShiftL` (member .&. 63)) /= 0
{-# INLINE testMember #-}

-- | The number of words of a set of bits for the numbers below the given one.
memberWords :: Int -> Int
memberWords count = count `unsafeShiftR` 6 + 1

memberBytes :: Int -> Int
memberBytes count = 8 * memberWords count

-- | Do an action for each number from zero that is less than the given one.
forBelow :: Int -> (Int -> IO ()) -> IO ()
forBelow = forRange 0
{-# INLINE forBelow #-}

-- | Do an action for each number from the first that is less than the second.
forRange :: Int -> Int -> (Int -> IO ()) -> IO ()
forRange start end action = go start
  where
    go !index = when (index < end) (action index >> go (index + 1))
{-# INLINE forRange #-}

-- | The sum of the results for each number from zero that is less than the
-- given one.
sumBelow :: Int -> (Int -> IO Int) -> IO Int
sumBelow end count = go 0 0
  where
    go !index !found
      | index == end = pure found
      | otherwise = count index >>= \more -> go (index + 1) (found + more)
{-# INLINE sumBelow #-}
