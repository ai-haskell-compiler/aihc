module Main (main) where

import GHC.InfoProv (InfoProv (..), whereFrom)

data Pair = Pair Int Int

step :: Int -> Int
step 0 = 1
step x = x * 2 + 1

adder :: Int -> Int -> Int
adder n =
  let add y = y + n
   in add

scaler :: Int -> Int -> Int
scaler n = \y -> y * n

describe :: Maybe InfoProv -> String
describe Nothing = "none"
describe (Just info) = unwords [ipName info, ipMod info, ipSrcFile info, ipSrcSpan info]

main :: IO ()
main = do
  stepSource <- whereFrom step
  putStrLn (describe stepSource)
  pairSource <- whereFrom (Pair 1 2)
  putStrLn (describe pairSource)
  -- A closure of a local binding and a closure of a lambda have their own
  -- spans.
  addSource <- whereFrom $! adder 3
  putStrLn (describe addSource)
  scaleSource <- whereFrom $! scaler 3
  putStrLn (describe scaleSource)
