module Main (main) where

import Size (size)

classify :: Int -> String
classify n
  | n < 0 = "negative"
  | n == 0 = "zero"
  | otherwise = "positive"

unused :: Int -> Int
unused n = n + 1

main :: IO ()
main = do
  putStrLn (classify 5)
  putStrLn (size (classify 0))
