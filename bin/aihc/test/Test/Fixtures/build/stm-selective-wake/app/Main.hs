module Main (main) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (AsyncException, try)
import Control.Monad (forM_, replicateM, unless)
import GHC.Conc (STM, TVar, atomically, newTVarIO, orElse, readTVar, retry, unsafeIOToSTM, writeTVar)

-- A commit ends only the waits of the transactions that read a variable
-- that it wrote. Each part makes commits that must not end a wait, and then
-- one commit that must end it. A lost wake stops the program.

waitFor :: TVar Bool -> STM ()
waitFor variable = readTVar variable >>= \ready -> unless ready retry

increment :: TVar Int -> IO ()
increment variable = atomically (readTVar variable >>= writeTVar variable . (+ 1))

main :: IO ()
main = do
  noise <- newTVarIO (0 :: Int)
  -- The left branch of orElse reads one variable and retries. The right
  -- branch reads another variable and retries. A write of the variable of
  -- the left branch must end the wait.
  left <- newTVarIO False
  right <- newTVarIO False
  branch <- newEmptyMVar
  _ <- forkIO $ do
    taken <- atomically ((waitFor left >> pure "left") `orElse` (waitFor right >> pure "right"))
    putMVar branch taken
  threadDelay 10000
  forM_ [1 :: Int .. 100] $ \_ -> increment noise
  atomically (writeTVar left True)
  takeMVar branch >>= putStrLn
  -- Many threads wait, each for its own variable. The commits of the other
  -- variables and of the noise variable do not end a wait.
  variables <- replicateM 32 (newTVarIO False)
  done <- newEmptyMVar
  forM_ variables $ \variable -> forkIO $ do
    atomically (waitFor variable)
    putMVar done ()
  threadDelay 10000
  forM_ variables $ \variable -> do
    increment noise
    atomically (writeTVar variable True)
    takeMVar done
  -- A transaction that reads two variables waits for a write of either.
  first <- newTVarIO False
  second <- newTVarIO False
  both <- newEmptyMVar
  _ <- forkIO $ do
    atomically $ do
      a <- readTVar first
      b <- readTVar second
      unless (a || b) retry
    putMVar both ()
  threadDelay 10000
  increment noise
  atomically (writeTVar second True)
  takeMVar both
  -- Another thread writes the variable of the left branch while the right
  -- branch runs. The transaction must run again when the right branch
  -- retries, and also when it succeeds.
  raced (\_ -> retry) >>= putStrLn
  raced pure >>= putStrLn
  interrupted >>= print
  putStrLn "done"

-- An asynchronous exception comes after a commit that the reads of the left
-- branch do not see. The exception must leave the transaction.
interrupted :: IO (Either AsyncException String)
interrupted = do
  variable <- newTVarIO False
  start <- newEmptyMVar
  never <- newEmptyMVar
  result <- newEmptyMVar
  thread <-
    forkIO $
      try
        ( atomically $
            (waitFor variable >> pure "left after a commit")
              `orElse` unsafeIOToSTM (putMVar start () >> takeMVar never)
        )
        >>= putMVar result
  takeMVar start
  atomically (writeTVar variable True)
  killThread thread
  takeMVar result

-- The MVars put the commit between the two branches in each run.
raced :: (String -> STM String) -> IO String
raced finish = do
  variable <- newTVarIO False
  start <- newEmptyMVar
  committed <- newEmptyMVar
  _ <- forkIO $ do
    takeMVar start
    atomically (writeTVar variable True)
    putMVar committed ()
  atomically $
    (waitFor variable >> pure "left after a commit")
      `orElse` (unsafeIOToSTM (putMVar start () >> takeMVar committed) >> finish "right")
