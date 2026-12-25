-- | Exit the program with an exit code.
module GHC.Internal.System.Exit
  ( ExitCode (..),
    exitWith,
    exitFailure,
    exitSuccess,
    die,
  )
where

import GHC.Internal.Control.Exception (throwIO)
import GHC.Internal.IO.Exception (ExitCode (..), ioError, userError)
import GHC.Internal.IO.Handle.Text (hPutStr)
import GHC.Internal.Base (Monad (..), String, (++))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError, userError)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.System.IO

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
