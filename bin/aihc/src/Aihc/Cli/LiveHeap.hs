-- | The live heap of the compiler, for @--print-timings@.
--
-- A figure is the bytes that a full collection keeps. A phase that keeps
-- data that it does not need shows a large figure at its end. Thus a leak
-- shows on the first timed build.
--
-- The figures come from "GHC.Stats". GHC and the aihc core libraries both
-- have this module, thus the compiler gives the figures with each of them.
-- "GHC.Stats" needs the RTS option @-T@. The executable @aihc@ sets it in
-- its @-with-rtsopts@.
module Aihc.Cli.LiveHeap
  ( measureLiveHeap,
    renderLiveHeap,
  )
where

import Control.Monad (unless)
import Data.Word (Word64)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Numeric (showFFloat)
import System.Mem (performMajorGC)

-- | Do a full collection, and return the bytes that it kept.
--
-- The collection changes no value. It takes time, so call it only
-- outside the time of a phase.
--
-- The function fails when the runtime gives no statistics, or when no full
-- collection occurred. The runtime gives no statistics without the RTS
-- option @-T@. Without a full collection, the figure of the last collection
-- is not the live heap.
measureLiveHeap :: IO Word64
measureLiveHeap = do
  enabled <- getRTSStatsEnabled
  unless enabled $
    fail "measureLiveHeap: the runtime gives no statistics. Give the RTS option -T."
  before <- major_gcs <$> getRTSStats
  performMajorGC
  after <- getRTSStats
  unless (major_gcs after > before) $
    fail "measureLiveHeap: performMajorGC did not do a full collection."
  pure (gcdetails_live_bytes (gc after))

-- | A figure in MiB with one decimal, so that a script can read it.
renderLiveHeap :: Word64 -> String
renderLiveHeap bytes = showFFloat (Just 1) (fromIntegral bytes / (1024 * 1024) :: Double) " MiB"
