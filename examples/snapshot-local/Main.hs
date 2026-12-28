{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)

-- The arguments give the machine four capabilities. The workers put
-- numbers in one tree that all of them share, so the lists of the tree are
-- in gen2. A worker also takes the list of a key out of the tree, and then
-- only a young list of that worker names the list in gen2. The snapshot of
-- a gen2 cycle must find such a list through the local heap of its worker.
-- If a cycle frees a list that a worker keeps, the total is different or
-- the program stops with a failure. See "The snapshot of the local heaps"
-- in the collector.

data Tree = Leaf | Node !Tree !Int [Int] !Tree

-- Put four numbers on the list of a key. The numbers start at the given
-- number.
put :: Int -> Int -> Tree -> Tree
put !key !number Leaf = Node Leaf key (four number []) Leaf
put !key !number (Node left k numbers right)
  | key < k = Node (put key number left) k numbers right
  | key > k = Node left k numbers (put key number right)
  | otherwise = Node left k (four number numbers) right

four :: Int -> [Int] -> [Int]
four !number rest =
  let !b = number + 1
      !c = number + 2
      !d = number + 3
   in number : b : c : d : rest

-- Take the list of a key out of the tree. The key keeps an empty list.
takeKey :: Int -> Tree -> (Tree, [Int])
takeKey !_ Leaf = (Leaf, [])
takeKey !key (Node left k numbers right)
  | key < k = case takeKey key left of
      (left', taken) -> (Node left' k numbers right, taken)
  | key > k = case takeKey key right of
      (right', taken) -> (Node left k numbers right', taken)
  | otherwise = (Node left k [] right, numbers)

total :: Tree -> Int
total Leaf = 0
total (Node left _ numbers right) = total left + sum numbers + total right

keys :: Int
keys = 20000

rounds :: Int
rounds = 40000

-- The number of lists that a worker keeps before it adds them up. The
-- worker keeps a list through some gen2 cycles, so a list that a cycle
-- freed gets new contents before the worker reads it.
window :: Int
window = 10000

-- A sequence of keys that visits each key and is not in order, so the tree
-- stays shallow.
keyAt :: Int -> Int
keyAt step = (step * 7919) `mod` keys

worker :: IORef Tree -> Int -> IO Int
worker shared index = go 0 0 [] 0
  where
    go :: Int -> Int -> [[Int]] -> Int -> IO Int
    go !step !count kept !acc
      | step == rounds = return (acc + sumAll kept)
      | count == window = go step 0 [] (acc + sumAll kept)
      | otherwise = do
          atomicModifyIORef'
            shared
            (\tree -> (put (keyAt (step * 4 + index)) ((step * 4 + index) * 4) tree, ()))
          -- A different worker put the numbers of this key, so its list is
          -- in gen2.
          !taken <-
            atomicModifyIORef' shared (takeKey (keyAt (step * 4 + index + 1)))
          go (step + 1) (count + 1) (taken : kept) acc
    sumAll = foldr (\numbers rest -> sum numbers + rest) 0

main :: IO ()
main = do
  shared <- newIORef Leaf
  dones <- forM [0 .. 3] $ \index -> do
    done <- newEmptyMVar
    _ <- forkIO (worker shared index >>= putMVar done)
    return done
  sums <- mapM takeMVar dones
  tree <- readIORef shared
  -- Each number is in the tree or in the sum of one worker.
  print (sum sums + total tree)
