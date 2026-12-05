{-# LANGUAGE CApiFFI #-}

-- | The runtime must not set O_NONBLOCK on a descriptor that it did not
-- open. The flag belongs to the open file description. Thus other
-- processes that share the description also see it. A pager that shares
-- the terminal with stdin then gets EAGAIN and stops.
module BlockingChecks (blockingChecks, isBlocking) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.Bits ((.&.))
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import GHC.IO.Handle.FD (fdToHandle)
import System.IO (hFlush, hGetBuf, hPutStr)

foreign import ccall unsafe "unistd.h pipe"
  c_pipe :: Ptr CInt -> IO CInt

foreign import capi unsafe "fcntl.h fcntl"
  c_fcntl :: CInt -> CInt -> IO CInt

foreign import capi unsafe "fcntl.h value F_GETFL" f_GETFL :: CInt

foreign import capi unsafe "fcntl.h value O_NONBLOCK" o_NONBLOCK :: CInt

-- | True when the descriptor is open and in blocking mode.
isBlocking :: CInt -> IO Bool
isBlocking descriptor = do
  flags <- c_fcntl descriptor f_GETFL
  pure (flags /= -1 && flags .&. o_NONBLOCK == 0)

-- | Send more bytes than a pipe holds through a pipe that the program did
-- not open with the runtime. A thread writes and the main thread reads.
-- With one capability, the write must not block the reader. Then both
-- descriptors must still be in blocking mode.
blockingChecks :: IO Bool
blockingChecks = do
  descriptors <- allocaArray 2 $ \pointer -> c_pipe pointer >> peekArray 2 pointer
  case descriptors of
    [readEnd, writeEnd] -> do
      input <- fdToHandle readEnd
      output <- fdToHandle writeEnd
      let count = 200000
      written <- newEmptyMVar
      _ <- forkIO (hPutStr output (replicate count 'x') >> hFlush output >> putMVar written ())
      received <- allocaBytes count $ \buffer -> hGetBuf input buffer count
      takeMVar written
      readBlocking <- isBlocking readEnd
      writeBlocking <- isBlocking writeEnd
      pure (received == count && readBlocking && writeBlocking)
    _ -> pure False
