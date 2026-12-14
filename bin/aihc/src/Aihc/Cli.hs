module Aihc.Cli
  ( main,
    runCommand,
  )
where

import Aihc.Cli.ArtifactCache (compilerBuildIdentity)
import Aihc.Cli.Build (runBuildWith)
import Aihc.Cli.BuildTool (withBuildTools)
import Aihc.Cli.Cache (runCache)
import Aihc.Cli.Coverage (runCoverage)
import Aihc.Cli.Install (ModuleCompileConfig (..), runInstallWith)
import Aihc.Cli.Link (runLinkExe)
import Aihc.Cli.Options (Command (..), NativeSplicePackage, SpliceOptions (..), parseCommandIO)
import Aihc.Cli.Plan (runPlan)
import Aihc.Cli.Repl (runReplWith)
import Aihc.Cli.Run (runRun)
import Aihc.Cli.Splice (withSandboxedSplices, withSpliceOptions)
import Aihc.Cli.Test (runTest)
import Aihc.Cli.Warning (WarningOptions)
import Aihc.Hackage.Package (showVersion, unPackageName)
import Aihc.Version (aihcVersion)
import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (Exception (..), IOException, asyncExceptionFromException, asyncExceptionToException, displayException, handle, try)
import Control.Monad (forM_, void)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (Handler (..), installHandler, sigTERM)

main :: IO ()
main = handle (\Terminated -> exitWith (ExitFailure 143)) $ do
  stopOnTerminate
  result <- try (parseCommandIO >>= runCommand) :: IO (Either IOException ())
  case result of
    Right () -> pure ()
    Left err -> do
      hPutStrLn stderr ("aihc: " <> displayException err)
      exitFailure

-- | Make SIGTERM stop aihc as SIGINT does: the signal becomes an exception
-- in the main thread. Thus, an install that stops publishes the packages
-- that it finished, and the next install does not compile them again. A
-- command such as @timeout@ sends SIGTERM. The exit status is the status
-- of a process that SIGTERM stops.
stopOnTerminate :: IO ()
stopOnTerminate = do
  mainThread <- myThreadId
  void (installHandler sigTERM (Catch (throwTo mainThread Terminated)) Nothing)

-- | The exception that SIGTERM gives to the main thread. It is an
-- asynchronous exception, as the exception of SIGINT is. Thus, code that
-- catches only synchronous errors, such as a request to a build cache,
-- does not catch it, and the program stops.
data Terminated = Terminated
  deriving (Show)

instance Exception Terminated where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

runCommand :: Command -> IO ()
runCommand (CmdBuild splices warnings opts) = warnNativeSplices (spliceNativePackages splices) >> runBuildWith (withBuildTools (withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand (CmdCache opts) = runCache opts
runCommand (CmdCoverage opts) = runCoverage opts
runCommand (CmdInstall splices warnings opts) = warnNativeSplices (spliceNativePackages splices) >> runInstallWith (withBuildTools (withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand (CmdLinkExe opts) = runLinkExe opts
runCommand (CmdPlan opts) = runPlan opts
runCommand (CmdRepl opts) = runReplWith (withBuildTools withSandboxedSplices) opts
runCommand (CmdRun splices warnings opts) = warnNativeSplices (spliceNativePackages splices) >> runRun (show splices <> show warnings) (withBuildTools (withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand CmdVersion = do
  identity <- compilerBuildIdentity
  putStrLn ("aihc " <> aihcVersion)
  putStrLn ("compiler identity: " <> identity)
runCommand (CmdTest splices warnings opts) = warnNativeSplices (spliceNativePackages splices) >> runTest (withBuildTools (withWarningOptions warnings . withSpliceOptions splices)) opts

-- | Give the warning flags of the command line to the build.
withWarningOptions :: WarningOptions -> ModuleCompileConfig -> ModuleCompileConfig
withWarningOptions warnings config = config {compileWarningOptions = warnings}

-- | Tell the user that the splices of the packages have no sandbox.
warnNativeSplices :: [NativeSplicePackage] -> IO ()
warnNativeSplices packages =
  forM_ packages $ \(name, version) ->
    hPutStrLn stderr ("warning: --unsafe-disable-th-sandbox runs the Template Haskell splices of " <> unPackageName name <> maybe "" (("-" <>) . showVersion) version <> " as native code with all the access of the user. Use it only for packages that you trust.")
