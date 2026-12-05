module Main where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (BlockedIndefinitelyOnMVar, try)

-- No thread can fill the MVars below. As in GHC, the runtime raises
-- BlockedIndefinitelyOnMVar in each thread that waits for one of them.
main :: IO ()
main = do
  -- The main thread can catch the exception.
  caught <- try (newEmptyMVar >>= takeMVar) :: IO (Either BlockedIndefinitelyOnMVar ())
  print caught
  -- The forked thread and the main thread both get the exception. The
  -- handler of the forked thread writes nothing. The main thread does not
  -- catch it, thus the top handler writes it and the exit status is 1.
  done <- newEmptyMVar
  _ <- forkIO (newEmptyMVar >>= takeMVar >>= putMVar done)
  takeMVar done
