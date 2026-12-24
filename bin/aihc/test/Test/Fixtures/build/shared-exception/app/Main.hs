module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad

-- | Work that is long enough for a pause of its thread.
work :: Int -> Int -> Int
work steps total
  | steps == 0 = total
  | otherwise = work (steps - 1) (total * 3 + steps)

main :: IO ()
main = do
  messages <- forM [1 .. 1500] $ \start -> do
    let shared = if work 2000 start == 0 then 0 else error "shared" :: Int
    results <- replicateM 8 $ do
      result <- newEmptyMVar
      _ <- forkIO $ do
        outcome <- try (evaluate shared)
        putMVar result $ case outcome of
          Left (ErrorCall message) -> message
          Right value -> show value
      pure result
    mapM takeMVar results
  print (length (filter (== "shared") (concat messages)))
