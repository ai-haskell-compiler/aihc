module Main (main) where

import Control.Concurrent (forkIO, myThreadId, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (BlockedIndefinitelyOnMVar, BlockedIndefinitelyOnSTM (..), catch, try)
import Control.Monad (forM_, replicateM, unless)
import Foreign.StablePtr (newStablePtr)
import GHC.Conc (atomically, newTVarIO, readTVar, retry, writeTVar)

-- Each part has a deadlock. As in GHC, a stable pointer keeps the main
-- thread, so the main thread does not get an exception.

main :: IO ()
main = do
  _ <- myThreadId >>= newStablePtr
  -- A thread waits in a transaction for the result of a newer thread. The
  -- newer thread waits for an MVar that no thread fills. Its exception is
  -- the result. The wait runs again after BlockedIndefinitelyOnSTM, as the
  -- wait of the async package does.
  result <- newEmptyMVar
  _ <- forkIO $ do
    variable <- newTVarIO Nothing
    _ <- forkIO $ do
      outcome <- try (newEmptyMVar >>= takeMVar)
      atomically (writeTVar variable (Just outcome))
    let wait = atomically (readTVar variable >>= maybe retry return)
    outcome <- wait `catch` \BlockedIndefinitelyOnSTM -> wait
    putMVar result (outcome :: Either BlockedIndefinitelyOnMVar ())
  takeMVar result >>= print
  -- Two transactions retry, and no thread can commit.
  never <- newTVarIO False
  done <- newEmptyMVar
  forM_ [1 :: Int, 2] $ \_ -> forkIO $ do
    outcome <- try (atomically (readTVar never >>= \ready -> unless ready retry))
    putMVar done (either (\BlockedIndefinitelyOnSTM -> "blocked") (const "changed") outcome)
  replicateM 2 (takeMVar done) >>= print
