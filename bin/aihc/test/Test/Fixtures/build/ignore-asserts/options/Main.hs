module Main (main) where

import Control.Exception (AssertionFailed, assert, evaluate, try)
import Level (levelValue)
import Pragma (pragmaValue)

-- The component gives -fno-ignore-asserts. Thus, this module keeps its
-- assertion. The pragma of the module Pragma replaces the option.
main :: IO ()
main = do
  report (assert False "ignored")
  report pragmaValue
  report levelValue

report :: String -> IO ()
report value = do
  result <- try (evaluate value)
  putStrLn (either (\failure -> const "kept" (failure :: AssertionFailed)) id result)
