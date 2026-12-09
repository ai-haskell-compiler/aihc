module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [source, input, output, extra] -> do
      contents <- readFile input
      writeFile
        output
        ( unlines
            [ "module Main (main) where",
              "main :: IO ()",
              "main = putStrLn " ++ show (unwords [source, extra, show (length (lines contents))])
            ]
        )
    _ -> die ("unexpected arguments: " ++ unwords arguments)
