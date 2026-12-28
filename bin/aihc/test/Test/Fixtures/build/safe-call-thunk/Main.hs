{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, yield)
import Control.Monad (replicateM_)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (malloc)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr Word8 -> CSize -> CSize

foreign import ccall unsafe "read" c_readNow :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CSize

-- Two threads evaluate one thunk, and the thunk reads one byte in a safe
-- call. The two threads start the evaluation before the pipe has a byte. The
-- last read thus gives the second byte, or the third byte after two calls.
main :: IO ()
main = do
  ends <- allocaArray 2 (\descriptors -> c_pipe descriptors >> peekArray 2 descriptors)
  !buffer <- malloc
  case ends of
    [!readEnd, writeEnd] -> do
      let shared = c_read readEnd buffer 1
      done <- newEmptyMVar
      replicateM_ 2 (forkIO (shared `seq` putMVar done ()))
      replicateM_ 10 yield
      mapM_ (\byte -> with byte (\source -> c_write writeEnd source 1)) [1, 2]
      replicateM_ 2 (takeMVar done)
      _ <- with 3 (\source -> c_write writeEnd source 1)
      _ <- c_readNow readEnd buffer 1
      peek buffer >>= print
    _ -> fail "pipe gave no two descriptors"
