-- | Foreign pointers and the functions that make them.
module GHC.Internal.Foreign.ForeignPtr
  ( ForeignPtr,
    FinalizerPtr,
    FinalizerEnvPtr,
    newForeignPtr,
    newForeignPtr_,
    newForeignPtrEnv,
    addForeignPtrFinalizer,
    addForeignPtrFinalizerEnv,
    withForeignPtr,
    finalizeForeignPtr,
    touchForeignPtr,
    castForeignPtr,
    plusForeignPtr,
    mallocForeignPtr,
    mallocForeignPtrBytes,
    mallocForeignPtrArray,
    mallocForeignPtrArray0,
  )
where

import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.ForeignPtr
  ( FinalizerEnvPtr,
    FinalizerPtr,
    ForeignPtr,
    addForeignPtrFinalizer,
    addForeignPtrFinalizerEnv,
    castForeignPtr,
    finalizeForeignPtr,
    mallocForeignPtr,
    mallocForeignPtrBytes,
    newForeignPtr_,
    plusForeignPtr,
    touchForeignPtr,
    withForeignPtr,
  )
import GHC.Internal.Base (Monad (..))
import GHC.Internal.Err (undefined)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (Ptr)

-- | Make a foreign pointer from a pointer.
-- Add the finalizer to the foreign pointer.
newForeignPtr :: FinalizerPtr a -> Ptr a -> IO (ForeignPtr a)
newForeignPtr finalizer pointer = do
  foreignPointer <- newForeignPtr_ pointer
  addForeignPtrFinalizer finalizer foreignPointer
  return foreignPointer

-- | Make a foreign pointer with a finalizer that also gets the environment
-- pointer.
newForeignPtrEnv :: FinalizerEnvPtr env a -> Ptr env -> Ptr a -> IO (ForeignPtr a)
newForeignPtrEnv finalizer environment pointer = do
  foreignPointer <- newForeignPtr_ pointer
  addForeignPtrFinalizerEnv finalizer environment foreignPointer
  return foreignPointer

-- | Allocate a foreign pointer for an array of the given number of elements.
mallocForeignPtrArray :: (Storable a) => Int -> IO (ForeignPtr a)
mallocForeignPtrArray = mallocForeignPtrArrayOf undefined

-- | Allocate a foreign pointer for the given number of elements.
-- The first argument only gives the element type.
mallocForeignPtrArrayOf :: (Storable a) => a -> Int -> IO (ForeignPtr a)
mallocForeignPtrArrayOf placeholder count = mallocForeignPtrBytes (count * sizeOf placeholder)

-- | Allocate a foreign pointer for the given number of elements plus one extra element.
mallocForeignPtrArray0 :: (Storable a) => Int -> IO (ForeignPtr a)
mallocForeignPtrArray0 count = mallocForeignPtrArray (count + 1)
