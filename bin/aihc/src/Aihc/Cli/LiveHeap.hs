{-# LANGUAGE ForeignFunctionInterface #-}

-- | The live heap of the compiler, for @--print-timings@.
--
-- A figure is the bytes that a full collection keeps. A phase that keeps
-- data that it does not need shows a large figure at its end. Thus a leak
-- shows on the first timed build.
module Aihc.Cli.LiveHeap
  ( measureLiveHeap,
    renderLiveHeap,
  )
where

import Data.Word (Word64)
import Numeric (showFFloat)
import System.Mem (performMajorGC)

-- | Do a full collection, and return the bytes that it kept.
--
-- The collection changes no value. It takes time, so call it only
-- outside the time of a phase.
measureLiveHeap :: IO Word64
measureLiveHeap = do
  performMajorGC
  statistic liveBytesStatistic

-- | A figure in MiB with one decimal, so that a script can read it.
renderLiveHeap :: Word64 -> String
renderLiveHeap bytes = showFFloat (Just 1) (fromIntegral bytes / (1024 * 1024) :: Double) " MiB"

-- | AIHC_STATISTIC_LIVE_BYTES of aihc_runtime.h: the bytes that the last
-- collection kept. GHC.Stats reads the same number, but only with the
-- RTS option -T.
liveBytesStatistic :: Int
liveBytesStatistic = 6

foreign import ccall unsafe "aihc_rts_statistic"
  statistic :: Int -> IO Word64
