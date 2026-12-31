-- | Check the files of a program in the given order. The files share one scope.
-- The program prints an error for each declaration that is not correct, and
-- then it ends with exit code 1.
--
-- With @--run@, the program prints only the results of the @run@ commands. With
-- @--grin@, it prints a GRIN program that prints the same results.
module Main (main) where

import Aihc.Grin.Pretty (prettyProgram)
import Control.Monad (foldM, unless, when)
import Cubical.Code (Code, runCode)
import Cubical.Elaborate
import Cubical.Grin
import Cubical.Parser
import Cubical.Signature
import Cubical.Surface
import Cubical.Univalent
import Data.Text.IO qualified as T
import Prettyprinter (LayoutOptions (..), PageWidth (..), layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStr, hPutStrLn, stderr)

main :: IO ()
main = do
  arguments <- getArgs
  let (mode, files) =
        case arguments of
          "--run" : rest -> (OnlyRun, rest)
          "--grin" : rest -> (MakeGrin, rest)
          _ -> (AllResults, arguments)
  when (null files) $ hPutStrLn stderr "Usage: aihc-cubical [--run | --grin] FILE..." >> exitFailure
  state <- foldM (checkFile mode) (State emptySignature [] True) files
  unless (correct state) exitFailure
  when (mode == MakeGrin) $
    T.putStrLn (renderStrict (layoutPretty (LayoutOptions Unbounded) (prettyProgram (grinProgram (runTimeProgram (known state)) (reverse (programs state))))))

-- | What the program prints.
data Mode = AllResults | OnlyRun | MakeGrin
  deriving (Eq)

data State = State
  { -- | The definitions that are correct.
    known :: Signature,
    -- | The programs that must run. The last one is first.
    programs :: [Code],
    correct :: Bool
  }

checkFile :: Mode -> State -> FilePath -> IO State
checkFile mode state file = do
  text <- readFile file
  case parseProgram text of
    Left (position, message) -> state {correct = False} <$ report position (message <> "\n")
    Right declarations -> foldM checkDeclaration state declarations
  where
    checkDeclaration before declaration =
      case elaborateDeclaration (known before) declaration of
        Left (Failure position message) -> before {correct = False} <$ report position message
        Right (known', output) -> do
          let after = before {known = known'}
          case output of
            Just (Shown text) -> after <$ when (mode == AllResults) (putStrLn text)
            Just (ToRun code) -> after {programs = code : programs after} <$ when (mode /= MakeGrin) (putStrLn (runCode (runTimeProgram known') code))
            Nothing -> pure after
    report (Position line column) message =
      hPutStr stderr (file <> ":" <> show line <> ":" <> show column <> ": " <> message)
