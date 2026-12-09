module Main (main) where

import Counter (count)
import Letters (letters)
import Paths_checks (getDataFileName)
import Plain (plainNote)
import System.Environment (getArgs)

-- The Paths_ module of each package finds the data files of the package:
-- of the package of the test suite and of the package plain below it.
main :: IO ()
main = do
  arguments <- getArgs
  expected <- readFile =<< getDataFileName "expected.txt"
  putStrLn ("count " ++ show (count (take letters "abcdef")) ++ " expected " ++ takeWhile (/= '\n') expected)
  putStrLn =<< plainNote
  mapM_ putStrLn arguments
