module Main (main) where

import Control.Exception (evaluate)
import Data.IORef (IORef, atomicModifyIORef, atomicModifyIORef', newIORef)

-- A function takes a large list out of a reference and gives it as the
-- result. The caller keeps the reference and drops the list. The
-- reference must not keep the list. If it does, the lists of all the
-- references together are larger than the heap limit of the test.
step :: Bool -> Int -> IO (IORef [Int], Int)
step strict seed = do
  let list = [seed .. seed + 100000]
  _ <- evaluate (length list)
  reference <- newIORef list
  taken <-
    if strict
      then atomicModifyIORef' reference (\old -> ([], old))
      else atomicModifyIORef reference (\old -> ([], old))
  total <- evaluate (sum taken)
  pure (reference, total)

main :: IO ()
main = do
  strict <- mapM (step True) [1 .. 60]
  print (sum (map snd strict), length strict)
  lazy <- mapM (step False) [1 .. 60]
  print (sum (map snd lazy), length lazy)
