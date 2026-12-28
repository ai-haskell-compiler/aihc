module Main (main) where

import Control.Concurrent
import Control.Monad

-- Each cell of the list is a thunk that allocates at its start.
produce :: Int -> Int -> [Int]
produce step value = value : produce step (value * 5 + step)
{-# NOINLINE produce #-}

consume :: Int -> Int -> [Int] -> Int
consume count total values
  | count == 0 = total
  | otherwise = case values of
      [] -> total
      value : rest -> consume (count - 1) (total + value) rest
{-# NOINLINE consume #-}

main :: IO ()
main = do
  results <- forM [1 .. 20] $ \step -> do
    let shared = produce step step
    done <- newEmptyMVar
    replicateM_ 4 $ forkIO $ do
      let value = consume 400000 0 shared
      value `seq` putMVar done value
    replicateM 4 (takeMVar done)
  print (length results, all (\values -> all (== head values) values) results, sum (map head results))
