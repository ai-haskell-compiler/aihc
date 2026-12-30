-- | A cycle of the old generation keeps a top-level value that only the code
-- of a young closure names. Before, the cycle freed the table while the other
-- thread slept, and the sums were incorrect or the program crashed.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad
import Data.IORef

table :: [Int]
table = [1 .. 1000]
{-# NOINLINE table #-}

-- A step gives a product sum of the table, and the next step.
newtype Step = Step (Int -> IO (Int, Step))

-- Only the code of the steps names the table. Each step is a new closure.
makeStep :: Int -> IO Step
makeStep n = pure $ Step $ \x -> do
  total <- evaluate (foldl (\total y -> total + x * y) n table)
  next <- makeStep (n + 1)
  pure (total, next)
{-# NOINLINE makeStep #-}

-- Put the table in the old generation, and give the only reference to its
-- code to the other thread.
start :: MVar (Int -> IO Step) -> IO ()
start box = do
  _ <- evaluate (length table)
  putMVar box makeStep
{-# NOINLINE start #-}

worker :: IORef [Int] -> MVar (Int -> IO Step) -> MVar Bool -> IO ()
worker shared box result = do
  make <- takeMVar box
  step <- make 0
  check shared step 0 >>= putMVar result
{-# NOINLINE worker #-}

-- Use a new step in each round, until the list is empty.
check :: IORef [Int] -> Step -> Int -> IO Bool
check shared (Step step) n = do
  -- The thread sleeps, so the other thread starts the cycles.
  threadDelay 1000
  list <- readIORef shared
  (total, next) <- step 1
  if total /= 500500 + n
    then pure False
    else if null list then pure True else check shared next (n + 1)
{-# NOINLINE check #-}

build :: Int -> Int -> [Int] -> [Int]
build n count list
  | count == 0 = list
  | otherwise = build n (count - 1) (n + count : list)
{-# NOINLINE build #-}

-- The other thread reads the lists, so the lists go into the old generation.
run :: IORef [Int] -> IO ()
run shared = do
  forM_ [1 .. 30 :: Int] $ \n -> writeIORef shared $! build n 100000 []
  writeIORef shared []
{-# NOINLINE run #-}

main :: IO ()
main = do
  shared <- newIORef [0]
  box <- newEmptyMVar
  result <- newEmptyMVar
  start box
  _ <- forkOn 1 (worker shared box result)
  _ <- forkOn 0 (run shared)
  takeMVar result >>= print
