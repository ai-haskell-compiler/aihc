module Main (main) where

import Callback (callExports, callSumTo)
import Data.Int (Int64)

main :: IO ()
main = do
  callExports 21 >>= print
  -- The frame of main keeps this young list during the foreign call.
  let values = [1 .. 100] :: [Int64]
  total <- callSumTo 1000000
  print (total, sum values)
