module Main (main) where

import Control.Concurrent (forkIO)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CSize

-- The main thread reads a pipe in a safe call. Only the forked thread
-- writes to the pipe, so the read returns only when that thread runs
-- during the call.
main :: IO ()
main = allocaArray 2 $ \descriptors -> do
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
