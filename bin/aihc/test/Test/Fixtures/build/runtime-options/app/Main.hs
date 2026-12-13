module Main (main) where

import Control.Concurrent (getNumCapabilities)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.Mem (performMajorGC)

main :: IO ()
main = do
  getNumCapabilities >>= print
  getRTSStatsEnabled >>= print
  before <- getRTSStats
  performMajorGC
  after <- getRTSStats
  print (major_gcs after > major_gcs before)
  print (gcdetails_gen (gc after))
