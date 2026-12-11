-- The program puts one pipe without a reader on the standard output and
-- on the standard error. Then it writes to the standard error. The write
-- fails with EPIPE. The top handler cannot write its report to the
-- standard error, because the pipe has no reader. As in GHC, the top
-- handler then ends the program with the exit status 1. It must not try
-- the report again, because each new try fails in the same way.
module Main (main) where

import Control.Monad (when)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import System.IO (hFlush, hPutStrLn, stderr, stdout)

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

foreign import ccall unsafe "dup2" c_dup2 :: CInt -> CInt -> IO CInt

main :: IO ()
main = do
  putStrLn "start"
  hFlush stdout
  descriptors <- allocaArray 2 $ \array -> do
    result <- c_pipe array
    when (result /= 0) (fail "pipe failed")
    peekArray 2 array
  case descriptors of
    [readEnd, writeEnd] -> do
      _ <- c_close readEnd
      _ <- c_dup2 writeEnd 1
      _ <- c_dup2 writeEnd 2
      _ <- c_close writeEnd
      return ()
    _ -> fail "pipe gave no descriptors"
  hPutStrLn stderr "message"
