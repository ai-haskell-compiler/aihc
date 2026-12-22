-- | Marshalling of arrays.
module GHC.Internal.Foreign.Marshal.Array
  ( mallocArray,
    mallocArray0,
    allocaArray,
    allocaArray0,
    callocArray,
    callocArray0,
    reallocArray,
    reallocArray0,
    peekArray,
    peekArray0,
    pokeArray,
    pokeArray0,
    newArray,
    newArray0,
    withArray,
    withArray0,
    withArrayLen,
    withArrayLen0,
    copyArray,
    moveArray,
    lengthArray0,
    advancePtr,
  )
where

import GHC.Internal.Foreign.Marshal.Alloc (allocaBytes, callocBytes, mallocBytes, reallocBytes)
import GHC.Internal.Foreign.Marshal.Utils (copyBytes, moveBytes)
import GHC.Internal.Foreign.Ptr (Ptr, plusPtr)
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.Base (Monad (..), (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Foldable (Foldable (..), mapM_)
import GHC.Internal.Data.Tuple (uncurry)
import GHC.Internal.Err (undefined)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (zip)
import GHC.Internal.Num (Num (..))

-- | Allocate a block for the given number of elements with 'mallocBytes'.
-- The caller must free the block with 'free'.
mallocArray :: (Storable a) => Int -> IO (Ptr a)
mallocArray = mallocArrayOf undefined

-- | Allocate a block for the given number of elements of the type of the first argument.
-- The function does not read the first argument.
mallocArrayOf :: (Storable a) => a -> Int -> IO (Ptr a)
mallocArrayOf placeholder count = mallocBytes (count * sizeOf placeholder)

-- | Allocate a block for the given number of elements and one extra element.
-- The caller must free the block with 'free'.
mallocArray0 :: (Storable a) => Int -> IO (Ptr a)
mallocArray0 count = mallocArray (count + 1)

-- | Run an action with a pointer to a temporary block for the given number of elements.
allocaArray :: (Storable a) => Int -> (Ptr a -> IO b) -> IO b
allocaArray = allocaArrayOf undefined

-- | Run an action with a pointer to a temporary block for the given number of elements.
-- The function does not read the first argument.
allocaArrayOf :: (Storable a) => a -> Int -> (Ptr a -> IO b) -> IO b
allocaArrayOf placeholder count = allocaBytes (count * sizeOf placeholder)

-- | Run an action with a pointer to a temporary block for the given number of elements and one extra element.
allocaArray0 :: (Storable a) => Int -> (Ptr a -> IO b) -> IO b
allocaArray0 count = allocaArray (count + 1)

-- | Allocate a zeroed block for the given number of elements with 'callocBytes'.
-- The caller must free the block with 'free'.
callocArray :: (Storable a) => Int -> IO (Ptr a)
callocArray = callocArrayOf undefined

-- | Allocate a zeroed block for the given number of elements of the type of the first argument.
-- The function does not read the first argument.
callocArrayOf :: (Storable a) => a -> Int -> IO (Ptr a)
callocArrayOf placeholder count = callocBytes (count * sizeOf placeholder)

-- | Allocate a zeroed block for the given number of elements and one extra element.
-- The caller must free the block with 'free'.
callocArray0 :: (Storable a) => Int -> IO (Ptr a)
callocArray0 count = callocArray (count + 1)

-- | Change the size of a block to hold the given number of elements.
reallocArray :: (Storable a) => Ptr a -> Int -> IO (Ptr a)
reallocArray = reallocArrayOf undefined

-- | Change the size of a block to hold the given number of elements of the type of the first argument.
-- The function does not read the first argument.
reallocArrayOf :: (Storable a) => a -> Ptr a -> Int -> IO (Ptr a)
reallocArrayOf placeholder pointer count = reallocBytes pointer (count * sizeOf placeholder)

-- | Change the size of a block to hold the given number of elements and one extra element.
reallocArray0 :: (Storable a) => Ptr a -> Int -> IO (Ptr a)
reallocArray0 pointer count = reallocArray pointer (count + 1)

-- | Read the given number of elements from a pointer into a list.
-- The result is an empty list if the number is zero or less.
peekArray :: (Storable a) => Int -> Ptr a -> IO [a]
peekArray count pointer =
  if count <= 0
    then return []
    else peekArrayFrom pointer 0 count

-- | Read the elements from the given index up to, but not including, the given count.
-- Give them as a list.
peekArrayFrom :: (Storable a) => Ptr a -> Int -> Int -> IO [a]
peekArrayFrom pointer index count =
  if index >= count
    then return []
    else do
      value <- peekElemOff pointer index
      rest <- peekArrayFrom pointer (index + 1) count
      return (value : rest)

-- | Read elements into a list until an element equals the marker.
-- The list does not hold the marker.
peekArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO [a]
peekArray0 marker pointer = do
  count <- lengthArray0 marker pointer
  peekArray count pointer

-- | Write the elements of a list to consecutive places from a pointer.
pokeArray :: (Storable a) => Ptr a -> [a] -> IO ()
pokeArray pointer values =
  mapM_ (uncurry (pokeElemOff pointer)) (zip (countFrom 0) values)

countFrom :: Int -> [Int]
countFrom start = start : countFrom (start + 1)

-- | Write the elements of a list to consecutive places from a pointer.
-- Write the marker after the last element.
pokeArray0 :: (Storable a) => a -> Ptr a -> [a] -> IO ()
pokeArray0 marker pointer values = pokeArray pointer values >> pokeElemOff pointer (length values) marker

-- | Allocate a block with 'mallocArray' and write the elements of a list to it.
-- The caller must free the block with 'free'.
newArray :: (Storable a) => [a] -> IO (Ptr a)
newArray values = do
  pointer <- mallocArray (length values)
  pokeArray pointer values
  return pointer

-- | Allocate a block with 'mallocArray0' and write the elements of a list and the marker to it.
-- The caller must free the block with 'free'.
newArray0 :: (Storable a) => a -> [a] -> IO (Ptr a)
newArray0 marker values = do
  pointer <- mallocArray0 (length values)
  pokeArray0 marker pointer values
  return pointer

-- | Run an action with a pointer to a temporary block that holds the elements of a list.
withArray :: (Storable a) => [a] -> (Ptr a -> IO b) -> IO b
withArray values = withArrayLen values . withoutLength

-- | Run an action with a pointer to a temporary block that holds the elements of a list and the marker.
withArray0 :: (Storable a) => a -> [a] -> (Ptr a -> IO b) -> IO b
withArray0 marker values = withArrayLen0 marker values . withoutLength

withoutLength :: (Ptr a -> IO b) -> Int -> Ptr a -> IO b
withoutLength action _ = action

-- | Run an action with the length of a list and a pointer to a temporary block that holds its elements.
withArrayLen :: (Storable a) => [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen values action =
  allocaArray count (\pointer -> pokeArray pointer values >> action count pointer)
  where
    count = length values

-- | Run an action with the length of a list and a pointer to a temporary block that holds its elements and the marker.
-- The length does not include the marker.
withArrayLen0 :: (Storable a) => a -> [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen0 marker values action =
  allocaArray0 count (\pointer -> pokeArray0 marker pointer values >> action count pointer)
  where
    count = length values

-- | Copy the given number of elements between two blocks that do not overlap.
-- The first pointer is the destination.
copyArray :: (Storable a) => Ptr a -> Ptr a -> Int -> IO ()
copyArray destination source count = copyBytes destination source (count * sizeOf (pointerElementOf destination))

-- | Copy the given number of elements between two blocks that can overlap.
-- The first pointer is the destination.
moveArray :: (Storable a) => Ptr a -> Ptr a -> Int -> IO ()
moveArray destination source count = moveBytes destination source (count * sizeOf (pointerElementOf destination))

pointerElementOf :: Ptr a -> a
pointerElementOf _ = undefined

-- | Count the elements before the first element that equals the marker.
-- The function reads elements until it finds the marker.
lengthArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO Int
lengthArray0 marker pointer = lengthArrayFrom marker pointer 0

-- | Find the index of the first element that equals the marker.
-- Start at the given index.
lengthArrayFrom :: (Storable a, Eq a) => a -> Ptr a -> Int -> IO Int
lengthArrayFrom marker pointer index = do
  value <- peekElemOff pointer index
  if value == marker
    then return index
    else lengthArrayFrom marker pointer (index + 1)

-- | Move a pointer forward by the given number of elements.
advancePtr :: (Storable a) => Ptr a -> Int -> Ptr a
advancePtr pointer count = pointer `plusPtr` (count * sizeOf (pointerElementOf pointer))
