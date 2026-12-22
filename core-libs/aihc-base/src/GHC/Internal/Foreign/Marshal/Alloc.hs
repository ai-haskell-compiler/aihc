{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Allocation of memory for marshalling.
module GHC.Internal.Foreign.Marshal.Alloc
  ( alloca,
    allocaBytes,
    allocaBytesAligned,
    malloc,
    mallocBytes,
    calloc,
    callocBytes,
    realloc,
    reallocBytes,
    free,
    finalizerFree,
  )
where

import GHC.Internal.Foreign.C.Types (CSize (..))
import GHC.Internal.Foreign.Ptr (nullPtr)
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.ForeignPtr (FinalizerPtr)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Base (Monad (..))
import GHC.Internal.Base (Monad (..), String, (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (otherwise, (&&))
import GHC.Internal.Err (error, undefined)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Prim (MutableByteArray#, RealWorld, mutableByteArrayContents#, newAlignedPinnedByteArray#, newPinnedByteArray#, touch#)
import GHC.Internal.Ptr (Ptr (..))

-- | A pinned scratch buffer. Boxing the raw array lets the scope of the
-- allocation be extended past the action with 'touch#'.
data AllocaBuffer = AllocaBuffer (MutableByteArray# RealWorld)

-- | Run an action with a pointer to a temporary block for one value.
-- The block has the size and alignment of the type.
-- The block lives only for the duration of the action.
alloca :: (Storable a) => (Ptr a -> IO b) -> IO b
alloca = allocaOf undefined

-- | Run an action with a pointer to a temporary block for one value of the type of the first argument.
-- The function does not read the first argument.
allocaOf :: (Storable a) => a -> (Ptr a -> IO b) -> IO b
allocaOf placeholder = allocaBytesAligned (sizeOf placeholder) (alignment placeholder)

-- | Run the action with a pointer to a freshly allocated, uninitialised
-- block of the given size. The block is only guaranteed to live for the
-- duration of the action.
allocaBytes :: Int -> (Ptr a -> IO b) -> IO b
allocaBytes size action = do
  buffer <- newAllocaBuffer size
  withAllocaBuffer buffer action

-- | Run an action with a pointer to a temporary block.
-- The first argument is the size in bytes and the second argument is the alignment.
-- The block lives only for the duration of the action.
allocaBytesAligned :: Int -> Int -> (Ptr a -> IO b) -> IO b
allocaBytesAligned size align action = do
  buffer <- newAlignedAllocaBuffer size align
  withAllocaBuffer buffer action

newAllocaBuffer :: Int -> IO AllocaBuffer
newAllocaBuffer (I# size) =
  IO
    ( \state ->
        case newPinnedByteArray# size state of
          (# allocatedState, buffer #) ->
            (# allocatedState, AllocaBuffer buffer #)
    )

newAlignedAllocaBuffer :: Int -> Int -> IO AllocaBuffer
newAlignedAllocaBuffer (I# size) (I# align) =
  IO
    ( \state ->
        case newAlignedPinnedByteArray# size align state of
          (# allocatedState, buffer #) ->
            (# allocatedState, AllocaBuffer buffer #)
    )

withAllocaBuffer :: AllocaBuffer -> (Ptr a -> IO b) -> IO b
withAllocaBuffer buffer action =
  case buffer of
    AllocaBuffer raw -> do
      result <- action (Ptr (mutableByteArrayContents# raw))
      touchAllocaBuffer buffer
      return result

-- | Keep the backing allocation alive until this point.
touchAllocaBuffer :: AllocaBuffer -> IO ()
touchAllocaBuffer buffer =
  IO
    ( \state ->
        case touch# buffer state of
          nextState -> (# nextState, () #)
    )

-- | Allocate a block for one value with the C function malloc.
-- The caller must free the block with 'free'.
malloc :: (Storable a) => IO (Ptr a)
malloc = mallocOf undefined

-- | Allocate a block for one value of the type of the argument.
-- The function does not read the argument.
mallocOf :: (Storable a) => a -> IO (Ptr a)
mallocOf placeholder = mallocBytes (sizeOf placeholder)

-- | Allocate the given number of bytes with the C function malloc.
-- The caller must free the block with 'free'.
-- The function reports an error if the allocation fails for a size above zero.
mallocBytes :: Int -> IO (Ptr a)
mallocBytes size = c_malloc (fromIntegral size) >>= checkAllocation "mallocBytes" size

-- | Allocate a block for one value with the C function calloc.
-- The block is set to zero.
-- The caller must free the block with 'free'.
calloc :: (Storable a) => IO (Ptr a)
calloc = callocOf undefined

-- | Allocate a zeroed block for one value of the type of the argument.
-- The function does not read the argument.
callocOf :: (Storable a) => a -> IO (Ptr a)
callocOf placeholder = callocBytes (sizeOf placeholder)

-- | Allocate the given number of bytes with the C function calloc.
-- The bytes are set to zero.
-- The caller must free the block with 'free'.
-- The function reports an error if the allocation fails for a size above zero.
callocBytes :: Int -> IO (Ptr a)
callocBytes size = c_calloc 1 (fromIntegral size) >>= checkAllocation "callocBytes" size

-- | Change the size of a block with the C function realloc.
-- The new size is the size of one value of the result type.
realloc :: (Storable b) => Ptr a -> IO (Ptr b)
realloc = reallocOf undefined

-- | Change the size of a block to the size of one value of the type of the first argument.
-- The function does not read the first argument.
reallocOf :: (Storable b) => b -> Ptr a -> IO (Ptr b)
reallocOf placeholder pointer = reallocBytes pointer (sizeOf placeholder)

-- | Change the size of a block to the given number of bytes with the C function realloc.
-- The function reports an error if the allocation fails for a size above zero.
reallocBytes :: Ptr a -> Int -> IO (Ptr b)
reallocBytes pointer size = c_realloc pointer (fromIntegral size) >>= checkAllocation "reallocBytes" size

-- | Free a block with the C function free.
free :: Ptr a -> IO ()
free = c_free

-- | Stop with an error when the C allocator returns a null pointer.
-- A request for zero bytes can return a null pointer, which is not a failure.
checkAllocation :: String -> Int -> Ptr a -> IO (Ptr a)
checkAllocation name size pointer
  | pointer == nullPtr && size > 0 = error ("Foreign.Marshal.Alloc." ++ name ++ ": out of memory")
  | otherwise = return pointer

foreign import ccall unsafe "stdlib.h malloc" c_malloc :: CSize -> IO (Ptr a)

foreign import ccall unsafe "stdlib.h calloc" c_calloc :: CSize -> CSize -> IO (Ptr a)

foreign import ccall unsafe "stdlib.h realloc" c_realloc :: Ptr a -> CSize -> IO (Ptr b)

foreign import ccall unsafe "stdlib.h free" c_free :: Ptr a -> IO ()

-- | A pointer to the C function free.
-- Use it as a finalizer for a foreign pointer.
foreign import ccall unsafe "stdlib.h &free" finalizerFree :: FinalizerPtr a
