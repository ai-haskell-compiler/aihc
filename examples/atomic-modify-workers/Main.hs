module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, replicateM_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)

-- The arguments give the machine four capabilities. Four threads add one
-- to a shared IORef with atomicModifyIORef' at the same time. Each change
-- is atomic, so the final value is the number of changes. The changes
-- allocate, so gen2 cycles start while the threads run. During a cycle, the
-- write barrier of each change shades the old contents of the IORef. See
-- "Concurrent marking of gen2" in docs/multi-threaded-rts-design.md.

workers :: Int
workers = 4

changes :: Int
changes = 25000

rounds :: Int
rounds = 10

-- Each round starts with a new IORef.
count :: IO Int
count = do
  ref <- newIORef (0 :: Int)
  finished <- forM [1 .. workers] $ \_ -> do
    done <- newEmptyMVar
    _ <- forkIO $ do
      replicateM_ changes (atomicModifyIORef' ref (\value -> (value + 1, ())))
      putMVar done ()
    return done
  forM_ finished takeMVar
  readIORef ref

main :: IO ()
main = do
  totals <- forM [1 .. rounds] (const count)
  print (length (filter (== workers * changes) totals))
