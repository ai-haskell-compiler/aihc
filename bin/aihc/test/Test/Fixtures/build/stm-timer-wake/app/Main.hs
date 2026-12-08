module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Monad (replicateM_)

-- threadDelay waits in a transaction that retries until the STM timer of
-- the delay fires. Two threads sleep many short times on two capabilities.
-- The timer of a thread can fire after the transaction reads the variable
-- and before the wait starts. The expiry must end that wait, as a commit
-- does. Otherwise the thread waits for all time.

sleeper :: IO () -> IO ()
sleeper finish = do
  replicateM_ 200 (threadDelay 1)
  finish

main :: IO ()
main = do
  done <- newEmptyMVar
  replicateM_ 2 (forkIO (sleeper (putMVar done ())))
  replicateM_ 2 (takeMVar done)
  putStrLn "done"
