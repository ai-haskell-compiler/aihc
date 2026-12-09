module Main (main) where

import Counter (count)
import Letters (letters)
import Paths_checks (getDataFileName)
import System.Environment (getArgs)

-- The Paths_ module finds the data file in the data directory of the
-- package, as cabal test gives it.
main :: IO ()
main = do
  arguments <- getArgs
  expected <- readFile =<< getDataFileName "expected.txt"
  putStrLn ("count " ++ show (count (take letters "abcdef")) ++ " expected " ++ takeWhile (/= '\n') expected)
  mapM_ putStrLn arguments
