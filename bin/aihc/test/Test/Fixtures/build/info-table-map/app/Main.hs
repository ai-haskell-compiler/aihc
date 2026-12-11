module Main (main) where

import GHC.InfoProv (InfoProv (..), whereFrom)

data Pair = Pair Int Int

step :: Int -> Int
step 0 = 1
step x = x * 2 + 1

describe :: Maybe InfoProv -> String
describe Nothing = "none"
describe (Just info) = unwords [ipName info, ipMod info, ipSrcFile info, ipSrcSpan info]

main :: IO ()
main = do
  stepSource <- whereFrom step
  putStrLn (describe stepSource)
  pairSource <- whereFrom (Pair 1 2)
  putStrLn (describe pairSource)
