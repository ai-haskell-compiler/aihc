-- | Put numbers through a queue that always has 1,000 elements.
module Main (main) where

import Data.List (foldl')
import Data.Queue qualified as Agda
import PlainQueue qualified as Plain
import System.Environment (getArgs)

work :: q -> (Int -> q -> q) -> (q -> Maybe (Int, q)) -> Int
work new insert remove = go 0 (0 :: Int) (foldl' (flip insert) new [1 .. 1000])
  where
    go total n q
      | n == 20000000 = total
      | otherwise = case remove q of
          Nothing -> total
          Just (x, q') -> go (total + x) (n + 1) (insert n q')
{-# INLINE work #-}

main :: IO ()
main = do
  arguments <- getArgs
  print $ case arguments of
    ["agda"] -> work Agda.empty Agda.enqueue Agda.dequeue
    _ -> work Plain.empty Plain.enqueue Plain.dequeue
