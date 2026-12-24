{-# LANGUAGE ForeignFunctionInterface #-}

-- | Memory-related system operations.
--
-- A GC operation asks the runtime for a collection. The schedule of the
-- runtime does the collection, so the operation yields to it.
-- The operation returns after the collection.
-- The allocation counter and the allocation limit are not available.
module GHC.Internal.System.Mem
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

import GHC.Internal.Base (Monad (..))
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Conc.Sync (disableAllocationLimit, enableAllocationLimit, getAllocationCounter, setAllocationCounter, yield)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Word (Word64)

-- | Do a major garbage collection.
performGC :: IO ()
performGC = performMajorGC

-- | Do a major garbage collection.
-- After it, the heap holds only live values.
performMajorGC :: IO ()
performMajorGC = collect 2

-- | Do a major garbage collection.
-- The operation returns after the collection.
performBlockingMajorGC :: IO ()
performBlockingMajorGC = performMajorGC

-- | Do a minor garbage collection.
performMinorGC :: IO ()
performMinorGC = collect 0

-- Ask for a collection, and yield until a collection serves the request.
-- A schedule on another capability can take the request without a
-- collection that serves it. Thus each round asks again.
collect :: Int -> IO ()
collect generation = loop
  where
    loop = do
      ticket <- requestCollection generation
      yield
      served <- collectionServed
      if served >= ticket then return () else loop

foreign import ccall unsafe "aihc_rts_request_collection"
  requestCollection :: Int -> IO Word64

foreign import ccall unsafe "aihc_rts_collection_served"
  collectionServed :: IO Word64
