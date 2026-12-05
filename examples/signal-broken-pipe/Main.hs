-- The program puts a pipe without a reader on the standard output and
-- writes to it. As in GHC, the runtime ignores SIGPIPE, thus the write
-- fails with EPIPE, and the top handler ends the program quietly with the
-- exit status 0.
module Main (main) where

import Control.Monad (when)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import System.IO (hFlush, stdout)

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
      _ <- c_close writeEnd
      return ()
    _ -> fail "pipe gave no descriptors"
  mapM_ print [1 :: Int ..]
