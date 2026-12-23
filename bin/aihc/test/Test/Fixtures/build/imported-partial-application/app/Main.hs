module Main (main) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Work (work)

-- | The application of @work@ to one argument does the work, so its
-- evaluation throws the error of the argument.
main :: IO ()
main = do
  result <- try (evaluate (work (error "argument") `seq` ()))
  putStrLn (either (\(ErrorCall message) -> "error: " ++ message) (const "value") result)
