-- | Check the files of a program in the given order. The files share one scope.
-- The program prints an error for each declaration that is not correct, and
-- then it ends with exit code 1.
module Main (main) where

import Control.Monad (foldM, unless)
import Cubical.Elaborate
import Cubical.Parser
import Cubical.Signature
import Cubical.Surface
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStr, hPutStrLn, stderr)

main :: IO ()
main = do
  files <- getArgs
  case files of
    [] -> hPutStrLn stderr "Usage: aihc-cubical FILE..." >> exitFailure
    _ -> do
      (_, correct) <- foldM checkFile (emptySignature, True) files
      unless correct exitFailure

-- | The definitions that are correct, and the result for all of them.
type State = (Signature, Bool)

checkFile :: State -> FilePath -> IO State
checkFile (signature, correct) file = do
  text <- readFile file
  case parseProgram text of
    Left (position, message) -> (signature, False) <$ report position (message <> "\n")
    Right declarations -> foldM checkDeclaration (signature, correct) declarations
  where
    checkDeclaration (known, before) declaration =
      case elaborateDeclaration known declaration of
        Left (Failure position message) -> (known, False) <$ report position message
        Right (known', output) -> (known', before) <$ mapM_ putStrLn output
    report (Position line column) message =
      hPutStr stderr (file <> ":" <> show line <> ":" <> show column <> ": " <> message)
