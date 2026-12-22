module Main (main) where

import GHC.InfoProv (InfoProv (..), whereFrom)
import Scale (scale)

data Pair = Pair Int Int

step :: Int -> Int
step 0 = 1
step x = x * 2 + 1

pieces :: Int -> (Int, Int -> Int)
pieces n =
  let total = sum [1 .. n]
   in (total, \y -> y + total)

-- The pragma keeps the local bindings in this function. Without it, the
-- inliner copies the function into main, and the names change.
{-# NOINLINE pieces #-}

describe :: Maybe InfoProv -> String
describe Nothing = "none"
describe (Just info) = unwords [ipName info, ipMod info, ipSrcFile info, ipSrcSpan info]

main :: IO ()
main = do
  stepSource <- whereFrom step
  putStrLn (describe stepSource)
  pairSource <- whereFrom (Pair 1 2)
  putStrLn (describe pairSource)
  -- A thunk of a local binding and a closure of a lambda have their own
  -- spans.
  case pieces 3 of
    (total, add) -> do
      totalSource <- whereFrom total
      putStrLn (describe totalSource)
      addSource <- whereFrom add
      putStrLn (describe addSource)
  -- The library of the package also has a table.
  case scale 3 of
    (_, multiply) -> do
      scaleSource <- whereFrom multiply
      putStrLn (describe scaleSource)
