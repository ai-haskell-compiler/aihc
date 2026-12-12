-- | A thread throws an asynchronous exception to itself while it evaluates
-- a thunk. A yield before the throw claims the thunk, so the runtime
-- freezes the frames above the update frame into an AP_STACK thunk. The
-- frames are deep, so the copy often needs a collection. That collection
-- must scan the stack below the copy, or the update frame keeps a pointer
-- to the old place of the thunk.
module Main (main) where

import Control.Concurrent (myThreadId, throwTo, yield)
import Control.Exception (Exception, evaluate, try)
import Control.Monad (foldM)
import System.IO.Unsafe (unsafePerformIO)

data Stop = Stop
  deriving (Show)

instance Exception Stop

-- | Recurse below @depth@ frames, then throw to the current thread. When
-- the frozen work continues, the throw returns and the frames sum.
{-# NOINLINE deep #-}
deep :: Int -> Int -> IO Int
deep seed 0 = do
  self <- myThreadId
  throwTo self Stop
  return seed
deep seed depth = do
  result <- deep seed (depth - 1)
  return $! result + 1

-- | A thunk that yields, then recurses and throws.
{-# NOINLINE work #-}
work :: Int -> Int -> Int
work seed depth = unsafePerformIO (yield >> deep seed depth)

-- | One round: the first evaluation gets the exception, and the second
-- continues the frozen work.
{-# NOINLINE attempt #-}
attempt :: Int -> Int -> IO Int
attempt total seed = do
  let value = work seed (1000 + seed `mod` 997)
  first <- try (evaluate value)
  case first of
    Left Stop -> do
      second <- evaluate value
      return $! total + second
    Right _ -> return (-1)

main :: IO ()
main = do
  total <- foldM attempt 0 [1 .. 1000]
  print total
