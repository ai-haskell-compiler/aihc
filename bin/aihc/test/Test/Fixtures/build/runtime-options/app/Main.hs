module Main (main) where

import Control.Concurrent (getNumCapabilities)
import GHC.Stats (getRTSStatsEnabled)

main :: IO ()
main = do
  getNumCapabilities >>= print
  getRTSStatsEnabled >>= print
