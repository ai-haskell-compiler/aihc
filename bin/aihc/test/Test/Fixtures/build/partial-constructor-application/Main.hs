module Main (main) where

import Data.IORef

data Triple = Triple Int Int Int

makers :: [Int -> Int -> Int -> Triple]
makers = [Triple, \a b c -> Triple c a b]
{-# NOINLINE makers #-}

main :: IO ()
main = do
  arguments <- fmap lines getContents
  cell <- newIORef makers
  functions <- readIORef cell
  let count = length arguments
      partials = [function count (count + 1) | function <- functions]
  writeIORef cell []
  print [(a, b, c) | partial <- partials, let Triple a b c = partial (count + 2)]
