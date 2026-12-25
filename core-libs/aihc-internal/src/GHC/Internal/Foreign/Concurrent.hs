-- | Foreign pointers with finalizers that are Haskell actions.
module GHC.Internal.Foreign.Concurrent
  ( newForeignPtr,
    addForeignPtrFinalizer,
  )
where

import GHC.Internal.ForeignPtr (ForeignPtr, addForeignPtrConcFinalizer, newConcForeignPtr)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Ptr (Ptr)

-- | Make a foreign pointer from a pointer.
-- The finalizer is a Haskell action.
newForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newForeignPtr = newConcForeignPtr

-- | Add a Haskell action as a finalizer to a foreign pointer.
addForeignPtrFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrFinalizer = addForeignPtrConcFinalizer
