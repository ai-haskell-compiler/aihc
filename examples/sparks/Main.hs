{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Control.Concurrent.MVar (MVar, isEmptyMVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), evaluate, try)
import Data.IORef (IORef, newIORef, writeIORef)
import GHC.Conc (par, pseq)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

-- The arguments give the machine four capabilities. A capability without a
-- thread evaluates sparks. See "Sparks" in docs/multi-threaded-rts-design.md.

-- A value that fills a variable during its evaluation.
signalValue :: MVar () -> Int -> Int
signalValue signal value = unsafePerformIO (putMVar signal () >> return value)
{-# NOINLINE signalValue #-}

-- Allocate until the variable is full. Each round keeps a new list, so the
-- loop fails its heap check from time to time. The loop never waits.
spin :: MVar () -> IORef [Int] -> IO ()
spin signal sink = go 0
  where
    go !count = do
      empty <- isEmptyMVar signal
      if empty
        then do
          writeIORef sink (replicate 64 count)
          go (count + 1)
        else return ()

-- The main thread computes and does not evaluate the spark. Thus another
-- capability must evaluate it.
busy :: IO ()
busy = do
  signal <- newEmptyMVar
  sink <- newIORef []
  let value = signalValue signal 1
  ran <- timeout 20000000 (value `par` spin signal sink)
  putStrLn (maybe "no spark ran" (const "a spark ran during a computation") ran)
  print value

-- The main thread waits, so a capability is free for the spark.
blocked :: IO ()
blocked = do
  signal <- newEmptyMVar
  let value = signalValue signal 2
  value `par` takeMVar signal
  print value

-- A spark that raises an exception stops only its own evaluation. The thread
-- that needs the value gets the exception.
failing :: IO ()
failing = do
  signal <- newEmptyMVar
  let value = signalValue signal 3 `pseq` error "the value of the spark" :: Int
  value `par` takeMVar signal
  result <- try (evaluate value)
  case result of
    Left (ErrorCall message) -> putStrLn ("raised: " ++ message)
    Right _ -> putStrLn "no exception"

-- Many sparks, and each spark makes more sparks. The sparks and their values
-- move between the capabilities during collections.
tree :: Int -> [Int]
tree 0 = [1]
tree depth = left `par` (right `pseq` zipWith (+) (left ++ [0]) (0 : right))
  where
    left = tree (depth - 1)
    right = tree (depth - 1)

main :: IO ()
main = do
  busy
  blocked
  failing
  print (tree 14)
