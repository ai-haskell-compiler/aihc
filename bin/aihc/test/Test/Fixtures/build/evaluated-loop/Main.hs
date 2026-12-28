module Main (main) where

import Control.Concurrent (forkIO)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.Environment (getArgs)

-- The reference holds a thunk. After the first evaluation, the loop only
-- reads the value of that thunk, and it allocates nothing.
wait :: IORef Bool -> IO ()
wait ref = do
  done <- readIORef ref
  if done then pure () else wait ref

main :: IO ()
main = do
  arguments <- getArgs
  ref <- newIORef (length arguments > 100)
  _ <- forkIO (writeIORef ref True)
  wait ref
  putStrLn "done"
