{-# LANGUAGE ForeignFunctionInterface #-}

-- | Another thread runs while a thread is in a safe foreign call. The
-- program has one capability, as GHC with -threaded and -N1. Hakyll
-- writes its log from a forked thread, and its clean command makes safe
-- calls and then exits. Without a run of the logger during the calls, the
-- log was lost.
module SafeCallChecks (safeCallChecks) where

import Data.Int (Int16)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CLong (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (poke, pokeByteOff)
import Control.Concurrent (forkIO)

foreign import ccall unsafe "unistd.h pipe"
  c_pipe :: Ptr CInt -> IO CInt

foreign import ccall unsafe "unistd.h write"
  c_write :: CInt -> Ptr Word8 -> CSize -> IO CLong

foreign import ccall safe "poll.h poll"
  c_poll :: Ptr CInt -> CUInt -> CInt -> IO CInt

-- | The forked thread writes one byte to a pipe. The main thread waits for
-- the byte in a safe call to poll, at most two seconds. The byte can come
-- only from a run of the forked thread during the call.
safeCallChecks :: IO Bool
safeCallChecks = do
  descriptors <- allocaArray 2 $ \pointer -> c_pipe pointer >> peekArray 2 pointer
  case descriptors of
    [readEnd, writeEnd] -> do
      _ <- forkIO (with 0 (\byte -> c_write writeEnd byte 1 >> pure ()))
      ready <- allocaBytes 8 $ \request -> do
        poke (castPtr request) readEnd
        pokeByteOff request 4 pollIn
        pokeByteOff request 6 (0 :: Int16)
        c_poll (castPtr request) 1 2000
      pure (ready == 1)
    _ -> pure False

-- | POLLIN has the value one on Linux and on macOS.
pollIn :: Int16
pollIn = 1
