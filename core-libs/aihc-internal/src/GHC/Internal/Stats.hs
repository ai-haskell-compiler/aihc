{-# LANGUAGE ForeignFunctionInterface #-}

-- | Runtime statistics.
--
-- As in GHC, the RTS option @-T@ enables the statistics.
-- The aihc runtime gives the collection counts, the allocated bytes, the
-- live bytes, the peak heap size, and the collection time.
-- Each other field is zero.
module GHC.Internal.Stats
  ( RTSStats (..),
    GCDetails (..),
    RtsTime,
    getRTSStats,
    getRTSStatsEnabled,
  )
where

import GHC.Internal.IO.Exception (IOErrorType (UnsupportedOperation), IOException (IOError), ioError)
import GHC.Internal.Base (Maybe (..), Monad (..))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Int (Int64)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Internal.Word (Word32, Word64)

-- | Time values from the RTS, in nanoseconds.
type RtsTime = Int64

-- | Statistics about the runtime system.
data RTSStats = RTSStats
  { gcs :: Word32,
    major_gcs :: Word32,
    allocated_bytes :: Word64,
    max_live_bytes :: Word64,
    max_large_objects_bytes :: Word64,
    max_compact_bytes :: Word64,
    max_slop_bytes :: Word64,
    max_mem_in_use_bytes :: Word64,
    cumulative_live_bytes :: Word64,
    copied_bytes :: Word64,
    par_copied_bytes :: Word64,
    cumulative_par_max_copied_bytes :: Word64,
    cumulative_par_balanced_copied_bytes :: Word64,
    init_cpu_ns :: RtsTime,
    init_elapsed_ns :: RtsTime,
    mutator_cpu_ns :: RtsTime,
    mutator_elapsed_ns :: RtsTime,
    gc_cpu_ns :: RtsTime,
    gc_elapsed_ns :: RtsTime,
    cpu_ns :: RtsTime,
    elapsed_ns :: RtsTime,
    nonmoving_gc_sync_cpu_ns :: RtsTime,
    nonmoving_gc_sync_elapsed_ns :: RtsTime,
    nonmoving_gc_sync_max_elapsed_ns :: RtsTime,
    nonmoving_gc_cpu_ns :: RtsTime,
    nonmoving_gc_elapsed_ns :: RtsTime,
    nonmoving_gc_max_elapsed_ns :: RtsTime,
    gc :: GCDetails
  }
  deriving (Read, Show)

-- | Statistics about one garbage collection.
data GCDetails = GCDetails
  { gcdetails_gen :: Word32,
    gcdetails_threads :: Word32,
    gcdetails_allocated_bytes :: Word64,
    gcdetails_live_bytes :: Word64,
    gcdetails_large_objects_bytes :: Word64,
    gcdetails_compact_bytes :: Word64,
    gcdetails_slop_bytes :: Word64,
    gcdetails_mem_in_use_bytes :: Word64,
    gcdetails_copied_bytes :: Word64,
    gcdetails_par_max_copied_bytes :: Word64,
    gcdetails_par_balanced_copied_bytes :: Word64,
    gcdetails_block_fragmentation_bytes :: Word64,
    gcdetails_sync_elapsed_ns :: RtsTime,
    gcdetails_cpu_ns :: RtsTime,
    gcdetails_elapsed_ns :: RtsTime,
    gcdetails_nonmoving_gc_sync_cpu_ns :: RtsTime,
    gcdetails_nonmoving_gc_sync_elapsed_ns :: RtsTime
  }
  deriving (Read, Show)

-- | Return 'True' if the RTS option @-T@ enables the statistics.
getRTSStatsEnabled :: IO Bool
getRTSStatsEnabled = do
  enabled <- statisticsEnabled
  return (enabled /= 0)

-- | Return the current runtime statistics.
-- If the RTS option @-T@ is not given, this throws an 'IOError', as in GHC.
-- The allocated bytes are the bytes that the capabilities counted at their
-- last collections.
-- The times are wall-clock times, thus each CPU time is zero.
getRTSStats :: IO RTSStats
getRTSStats = do
  enabled <- getRTSStatsEnabled
  if enabled then return () else ioError statisticsDisabled
  gcCount <- statistic 0
  majorCount <- statistic 1
  allocated <- statistic 2
  maxLive <- statistic 3
  peak <- statistic 4
  gcTime <- statistic 5
  live <- statistic 6
  generation <- statistic 7
  return
    emptyRTSStats
      { gcs = fromIntegral gcCount,
        major_gcs = fromIntegral majorCount,
        allocated_bytes = allocated,
        max_live_bytes = maxLive,
        max_mem_in_use_bytes = peak,
        gc_elapsed_ns = fromIntegral gcTime,
        gc =
          emptyGCDetails
            { gcdetails_gen = fromIntegral generation,
              gcdetails_live_bytes = live,
              gcdetails_mem_in_use_bytes = live
            }
      }

statisticsDisabled :: IOException
statisticsDisabled =
  IOError
    Nothing
    UnsupportedOperation
    ""
    "GHC.Stats.getRTSStats: GC stats not enabled. Use `+RTS -T -RTS' to enable them."
    Nothing
    Nothing

foreign import ccall unsafe "aihc_rts_statistics_enabled"
  statisticsEnabled :: IO Word64

-- The index is one of the AihcStatistic numbers in aihc_runtime.h.
foreign import ccall unsafe "aihc_rts_statistic"
  statistic :: Int -> IO Word64

emptyRTSStats :: RTSStats
emptyRTSStats =
  RTSStats
    { gcs = 0,
      major_gcs = 0,
      allocated_bytes = 0,
      max_live_bytes = 0,
      max_large_objects_bytes = 0,
      max_compact_bytes = 0,
      max_slop_bytes = 0,
      max_mem_in_use_bytes = 0,
      cumulative_live_bytes = 0,
      copied_bytes = 0,
      par_copied_bytes = 0,
      cumulative_par_max_copied_bytes = 0,
      cumulative_par_balanced_copied_bytes = 0,
      init_cpu_ns = 0,
      init_elapsed_ns = 0,
      mutator_cpu_ns = 0,
      mutator_elapsed_ns = 0,
      gc_cpu_ns = 0,
      gc_elapsed_ns = 0,
      cpu_ns = 0,
      elapsed_ns = 0,
      nonmoving_gc_sync_cpu_ns = 0,
      nonmoving_gc_sync_elapsed_ns = 0,
      nonmoving_gc_sync_max_elapsed_ns = 0,
      nonmoving_gc_cpu_ns = 0,
      nonmoving_gc_elapsed_ns = 0,
      nonmoving_gc_max_elapsed_ns = 0,
      gc = emptyGCDetails
    }

emptyGCDetails :: GCDetails
emptyGCDetails =
  GCDetails
    { gcdetails_gen = 0,
      gcdetails_threads = 0,
      gcdetails_allocated_bytes = 0,
      gcdetails_live_bytes = 0,
      gcdetails_large_objects_bytes = 0,
      gcdetails_compact_bytes = 0,
      gcdetails_slop_bytes = 0,
      gcdetails_mem_in_use_bytes = 0,
      gcdetails_copied_bytes = 0,
      gcdetails_par_max_copied_bytes = 0,
      gcdetails_par_balanced_copied_bytes = 0,
      gcdetails_block_fragmentation_bytes = 0,
      gcdetails_sync_elapsed_ns = 0,
      gcdetails_cpu_ns = 0,
      gcdetails_elapsed_ns = 0,
      gcdetails_nonmoving_gc_sync_cpu_ns = 0,
      gcdetails_nonmoving_gc_sync_elapsed_ns = 0
    }
