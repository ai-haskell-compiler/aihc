module Main (main) where

import Control.Concurrent (forkIO, threadDelay, threadWaitReadSTM)
import Control.Monad (void)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import GHC.Conc (atomically)
import System.Posix.Types (Fd (..))

-- The transaction of threadWaitReadSTM retries while the read end of a pipe
-- has no data. Another thread writes one byte after 10 milliseconds. The
-- retry must end when the pipe becomes readable.

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall unsafe "write" c_write :: CInt -> Ptr () -> CSize -> IO CInt

main :: IO ()
main = do
  (readEnd, writeEnd) <- allocaBytes 8 $ \ends -> do
    _ <- c_pipe ends
    readEnd <- peekElemOff ends 0
    writeEnd <- peekElemOff ends 1
    return (readEnd, writeEnd)
  _ <- forkIO $ do
    threadDelay 10000
    void (allocaBytes 1 (\byte -> c_write writeEnd byte 1))
  (waitReadable, stopWait) <- threadWaitReadSTM (Fd readEnd)
  atomically waitReadable
  stopWait
  putStrLn "readable"
