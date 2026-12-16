module Main (main) where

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
  putStrLn (if length (classify 0) > 3 then "long" else "short")
