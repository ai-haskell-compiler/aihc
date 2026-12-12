module Main (main) where

import Control.Exception (IOException, try)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), withFile)

-- The test suite passes when a directory of the search path has the
-- executable own-tool-hello.
main :: IO ()
main = do
  path <- maybe "" id <$> lookupEnv "PATH"
  found <- mapM hasTool (directories path)
  if or found then putStrLn "the tool is on the search path" else exitFailure

hasTool :: FilePath -> IO Bool
hasTool directory = do
  opened <- try (withFile (directory ++ "/own-tool-hello") ReadMode (\_ -> pure ())) :: IO (Either IOException ())
  pure (either (const False) (const True) opened)

directories :: String -> [FilePath]
directories path =
  case break (== ':') path of
    (first, []) -> [first]
    (first, _ : rest) -> first : directories rest
