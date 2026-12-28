{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (foldl')

-- The arguments give the machine four capabilities. The workers change one
-- tree that all of them share, so the tree is in gen2. The old versions of
-- its nodes become garbage there, and gen2 cycles free them. A capability
-- marks gen2 while the other capabilities change the tree, force its
-- thunks, and take values from an MVar. If a cycle frees a live object,
-- the totals are different or the program stops with a failure. See "The
-- mark without a stop" in the collector.

data Tree = Leaf | Node Tree !Int Int Tree

-- The value of an entry stays a thunk until a reader forces it.
insert :: Int -> Int -> Tree -> Tree
insert !key value Leaf = Node Leaf key value Leaf
insert !key value (Node left k v right)
  | key < k = Node (insert key value left) k v right
  | key > k = Node left k v (insert key value right)
  | otherwise = Node left k (v + value) right

find :: Int -> Tree -> Int
find !_ Leaf = 0
find !key (Node left k v right)
  | key < k = find key left
  | key > k = find key right
  | otherwise = v

total :: Tree -> Int
total Leaf = 0
total (Node left _ v right) = total left + v + total right

size :: Tree -> Int
size Leaf = 0
size (Node left _ _ right) = size left + 1 + size right

keys :: Int
keys = 40000

rounds :: Int
rounds = 100000

-- A sequence of keys that visits each key and is not in order, so the tree
-- stays shallow.
keyAt :: Int -> Int
keyAt step = (step * 7919) `mod` keys

worker :: IORef Tree -> Int -> IO Int
worker shared index = go 0 0
  where
    go !step !seen
      | step == rounds = return seen
      | otherwise = do
          let key = keyAt (step * 4 + index)
              -- A young thunk that names a young list goes into the tree.
              value = foldl' (+) 0 [step `mod` 5 .. step `mod` 5 + 3]
          atomicModifyIORef' shared (\tree -> (insert key value tree, ()))
          tree <- readIORef shared
          -- The read forces a thunk that a different worker stored.
          let !found = find (keyAt (step * 4 + index + 1)) tree
          go (step + 1) (seen + found `mod` 2)

main :: IO ()
main = do
  shared <- newIORef Leaf
  dones <- forM [0 .. 3] $ \index -> do
    done <- newEmptyMVar
    _ <- forkIO (worker shared index >>= putMVar done)
    return done
  forM_ dones $ \done -> do
    seen <- takeMVar done
    -- The number of odd values that a worker read depends on the schedule.
    putStrLn (if seen >= 0 then "worker done" else "worker failed")
  tree <- readIORef shared
  print (size tree)
  print (total tree)
