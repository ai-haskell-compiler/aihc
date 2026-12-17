module Main (main) where

import Control.Exception (AssertionFailed, assert, evaluate, try)

-- The component gives no option about assertions. Thus, the level decides.
main :: IO ()
main = do
  result <- try (evaluate (assert False "ignored"))
  putStrLn (either (\failure -> const "kept" (failure :: AssertionFailed)) id result)
