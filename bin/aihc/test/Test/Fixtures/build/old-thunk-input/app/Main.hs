module Main (main) where

-- The evaluation of the first component makes the thunk of the second one
-- old. The evaluation of the second component then consumes a long list.
main :: IO ()
main = do
  let text = show [1 .. 1000000 :: Int]
  print (length [1 .. 6000000 :: Int], length text)
