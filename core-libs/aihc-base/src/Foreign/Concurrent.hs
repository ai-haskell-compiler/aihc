-- | Foreign pointers with finalizers that are Haskell actions.
module Foreign.Concurrent
  ( newForeignPtr,
    addForeignPtrFinalizer,
  )
where

import GHC.ForeignPtr (ForeignPtr, addForeignPtrConcFinalizer, newConcForeignPtr)
import GHC.Ptr (Ptr)
import Prelude (IO)

-- | Make a foreign pointer from a pointer.
-- The finalizer is a Haskell action.
newForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newForeignPtr = newConcForeignPtr

-- | Add a Haskell action as a finalizer to a foreign pointer.
addForeignPtrFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrFinalizer = addForeignPtrConcFinalizer
