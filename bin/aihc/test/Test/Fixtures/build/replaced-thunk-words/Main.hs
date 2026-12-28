-- | One thread makes thunks whose values replace them in its nursery. At the
-- same time, the main thread keeps more and more data, so its collections
-- also read the nursery of the first thread.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)

-- | A value has fewer words than its thunk, which holds four numbers.
data Box = Box !Int | Pair !Int !Int

boxes :: Int -> Int -> Int -> Int -> [Box]
boxes a b c n = go 0
  where
    go i
      | i >= n = []
      | otherwise = box a b c i : go (i + 1)

box :: Int -> Int -> Int -> Int -> Box
box a b c i
  | (a * i + b) `mod` 5 == 0 = Pair i c
  | otherwise = Box (a * i + b * c)
{-# NOINLINE box #-}

total :: Int -> [Box] -> Int
total acc [] = acc
total acc (Box x : rest) = total (acc + x) rest
total acc (Pair x y : rest) = total (acc + x - y) rest

main :: IO ()
main = do
  result <- newEmptyMVar
  _ <- forkIO (putMVar result $! sum [total 0 (boxes 41 k 43 2000) | k <- [1 .. 1500]])
  let kept = [1 .. 1500000] :: [Int]
  print (length kept)
  print (sum kept)
  takeMVar result >>= print
