{-# LANGUAGE ForeignFunctionInterface #-}

-- | hReady and hWaitForInput on a pipe that is open and empty. They must
-- not wait for input. vty calls hReady on stdin before it starts. Thus a
-- wait for input stops brick in a terminal.
module ReadyChecks (readyChecks) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, threadDelay, tryTakeMVar)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import GHC.IO.Handle.FD (fdToHandle)
import System.IO (hFlush, hPutStr, hReady, hWaitForInput)

foreign import ccall unsafe "unistd.h pipe"
  c_pipe :: Ptr CInt -> IO CInt

readyChecks :: IO Bool
readyChecks = do
  descriptors <- allocaArray 2 $ \pointer -> c_pipe pointer >> peekArray 2 pointer
  case descriptors of
    [readEnd, writeEnd] -> do
      input <- fdToHandle readEnd
      output <- fdToHandle writeEnd
      empty <- bounded (hReady input)
      timed <- bounded (hWaitForInput input 10)
      hPutStr output "x"
      hFlush output
      filled <- bounded (hReady input)
      pure (empty == Just False && timed == Just False && filled == Just True)
    _ -> pure False

-- | Run the action in a new thread and wait at most two seconds for it. An
-- action that waits for input gives 'Nothing', so the check fails and does
-- not stop the program.
bounded :: IO a -> IO (Maybe a)
bounded action = do
  box <- newEmptyMVar
  _ <- forkIO (action >>= putMVar box)
  let wait remaining = do
        result <- tryTakeMVar box
        case result of
          Just value -> pure (Just value)
          Nothing
            | remaining <= 0 -> pure Nothing
            | otherwise -> threadDelay 1000 >> wait (remaining - 1)
  wait 2000
