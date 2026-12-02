-- | Memory-related system operations.
--
-- The aihc runtime does not let a program start a garbage collection yet.
-- Thus, the GC operations do nothing.
-- The allocation counter and the allocation limit are also not available.
module System.Mem
  ( performGC,
    performMajorGC,
    performBlockingMajorGC,
    performMinorGC,
    setAllocationCounter,
    getAllocationCounter,
    enableAllocationLimit,
    disableAllocationLimit,
  )
where

import GHC.Conc.Sync (getAllocationCounter, setAllocationCounter)
import Prelude

-- | Request a major garbage collection.
-- On aihc, this operation does nothing.
performGC :: IO ()
performGC = return ()

-- | Request a major garbage collection.
-- On aihc, this operation does nothing.
performMajorGC :: IO ()
performMajorGC = return ()

-- | Request a major garbage collection and wait for it to complete.
-- On aihc, this operation does nothing.
performBlockingMajorGC :: IO ()
performBlockingMajorGC = return ()

-- | Request a minor garbage collection.
-- On aihc, this operation does nothing.
performMinorGC :: IO ()
performMinorGC = return ()

-- | Enable the allocation limit of the current thread.
-- On aihc, this operation does nothing.
enableAllocationLimit :: IO ()
enableAllocationLimit = return ()

-- | Disable the allocation limit of the current thread.
-- On aihc, this operation does nothing.
disableAllocationLimit :: IO ()
disableAllocationLimit = return ()
