module Main (main) where

import Control.Concurrent (forkIO)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.Conc (atomically, newTVarIO, readTVar, retry, writeTVar)

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt

main :: IO ()
main = do
  pipeRead
  transactionWait

-- The main thread reads a pipe in a safe call. Only the forked thread
-- writes to the pipe, so the read returns only when that thread runs
-- during the call.
pipeRead :: IO ()
pipeRead = allocaArray 2 $ \descriptors -> do
  _ <- c_pipe descriptors
  ends <- peekArray 2 descriptors
  case ends of
    [readEnd, writeEnd] -> do
      _ <- forkIO (with 42 (\byte -> () <$ c_write writeEnd byte 1))
      alloca $ \buffer -> do
        count <- c_read readEnd buffer 1
        value <- peek buffer
        print (count, value)
    _ -> fail "pipe gave no two descriptors"

-- The main thread waits in a transaction that retries. The forked thread
-- is in a safe call, and it commits after the call. Thus the wait must
-- not raise BlockedIndefinitelyOnSTM.
transactionWait :: IO ()
transactionWait = do
  done <- newTVarIO False
  _ <- forkIO (c_usleep 200000 >> atomically (writeTVar done True))
  atomically (readTVar done >>= \ready -> if ready then pure () else retry)
  putStrLn "transaction done"
