-- The only thread sends SIGINT to the process and then computes. The
-- computation never blocks, and no other thread waits to run. As in GHC,
-- the runtime interrupts the computation: the cleanup runs, and the process
-- ends with the default action of SIGINT.
module Main (main) where

import Control.Exception (evaluate, finally)
import Foreign.C.Types (CInt (..))
import System.IO (hFlush, stdout)

foreign import ccall unsafe "raise" c_raise :: CInt -> IO CInt

-- | SIGINT. Linux and macOS give it the same number.
sigINT :: CInt
sigINT = 2

-- | A computation that allocates and that is much longer than the interval
-- of the ticker.
compute :: Integer -> Integer -> Integer
compute total count
  | total `seq` count == 0 = total
  | otherwise = compute ((total * 31 + count) `mod` 1000003) (count - 1)

main :: IO ()
main = do
  putStrLn "start"
  hFlush stdout
  ( do
      _ <- c_raise sigINT
      _ <- evaluate (compute 7 100000000)
      putStrLn "the computation ended without an interrupt"
    )
    `finally` putStrLn "cleanup"
