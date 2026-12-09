{-# LANGUAGE CApiFFI #-}

-- | A read-write socket handle is a duplex handle, as in GHC. Thus
-- 'hGetContents' semi-closes only the read side, and the program can write
-- to the socket after it. An HTTP server does this: it reads the request
-- body lazily and then writes the response. Before, the handle had one
-- side, and the write failed because the handle was semi-closed.
module SocketChecks (socketChecks) where

import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import GHC.IO.Device (IODeviceType (Stream))
import GHC.IO.Handle.FD (fdToHandle')
import System.IO (Handle, IOMode (ReadWriteMode), hClose, hFlush, hGetChar, hGetContents, hPutStr)

foreign import ccall unsafe "sys/socket.h socketpair"
  c_socketpair :: CInt -> CInt -> CInt -> Ptr CInt -> IO CInt

foreign import capi unsafe "sys/socket.h value AF_UNIX" af_UNIX :: CInt

foreign import capi unsafe "sys/socket.h value SOCK_STREAM" sock_STREAM :: CInt

socketHandle :: CInt -> IO Handle
socketHandle descriptor = fdToHandle' descriptor (Just Stream) True "<socket>" ReadWriteMode True

socketChecks :: IO Bool
socketChecks = do
  descriptors <- allocaArray 2 $ \pointer -> c_socketpair af_UNIX sock_STREAM 0 pointer >> peekArray 2 pointer
  case descriptors of
    [serverEnd, clientEnd] -> do
      server <- socketHandle serverEnd
      client <- socketHandle clientEnd
      hPutStr client "ping"
      hFlush client
      request <- hGetContents server
      received <- pure $! take 4 request
      hPutStr server "pong"
      hFlush server
      reply <- mapM (const (hGetChar client)) "pong"
      hClose server
      hClose client
      pure (received == "ping" && reply == "pong")
    _ -> pure False
