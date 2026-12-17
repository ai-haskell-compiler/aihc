-- | Exit the program with an exit code.
module System.Exit
  ( ExitCode (..),
    exitWith,
    exitFailure,
    exitSuccess,
    die,
  )
where

import Control.Exception (throwIO)
import GHC.IO.Exception (ExitCode (..), ioError, userError)
import System.IO (hPutStr, stderr)
import Prelude

-- | Stop the program with the given exit code.
-- It throws the code as an exception.
-- @ExitFailure 0@ is not valid and raises an 'IOError'.
exitWith :: ExitCode -> IO a
exitWith ExitSuccess = throwIO ExitSuccess
exitWith code@(ExitFailure status) =
  case status == 0 of
    True -> ioError (userError "exitWith: invalid argument (ExitFailure 0)")
    False -> throwIO code

-- | Stop the program with @ExitFailure 1@.
exitFailure :: IO a
exitFailure = exitWith (ExitFailure 1)

-- | Stop the program with 'ExitSuccess'.
exitSuccess :: IO a
exitSuccess = exitWith ExitSuccess

-- | Write the message and a newline to 'stderr'.
-- Then stop the program with @ExitFailure 1@.
die :: String -> IO a
die message = do
  hPutStr stderr (message ++ "\n")
  exitFailure
