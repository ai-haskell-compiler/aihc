-- The main thread sends SIGINT to the process while it waits inside
-- 'finally'. As in GHC, the runtime gives UserInterrupt to the main thread,
-- the cleanup runs, and the process ends with the default action of SIGINT.
-- A shell then sees the exit status 130.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Foreign.C.Types (CInt (..))
import System.IO (hFlush, stdout)

foreign import ccall unsafe "raise" c_raise :: CInt -> IO CInt

-- | SIGINT. Linux and macOS give it the same number.
sigINT :: CInt
sigINT = 2

main :: IO ()
main = do
  putStrLn "start"
  hFlush stdout
  ( do
      _ <- c_raise sigINT
      -- The handler thread gives UserInterrupt to this wait.
      threadDelay 5000000
      putStrLn "the wait ended without an interrupt"
    )
    `finally` putStrLn "cleanup"
