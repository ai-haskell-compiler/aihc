module Aihc.Cli
  ( main,
    runCommand,
  )
where

import Aihc.Cli.ArtifactCache (compilerBuildIdentity)
import Aihc.Cli.Build (runBuildWith)
import Aihc.Cli.BuildTool (withBuildTools)
import Aihc.Cli.BuiltinTool (Hsc2hsSource)
import Aihc.Cli.Cache (runCache)
import Aihc.Cli.Coverage (runCoverage)
import Aihc.Cli.Install (ModuleCompileConfig (..), runInstallWith)
import Aihc.Cli.Link (runLinkExe)
import Aihc.Cli.Options (BuildOptions (..), Command (..), InstallOptions (..), NativeSplicePackage, PlanOptions (..), RunOptions (..), SpliceOptions (..), TestOptions (..), parseCommandIO)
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
runCommand (CmdBuild splices warnings hsc2hs opts) = warnNativeSplices (spliceNativePackages splices) >> runBuildWith (withBuildTools (withHsc2hs hsc2hs (planOffline (buildPlanOptions opts)) . withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand (CmdCache opts) = runCache opts
runCommand (CmdCoverage opts) = runCoverage opts
runCommand (CmdInstall splices warnings hsc2hs opts) = warnNativeSplices (spliceNativePackages splices) >> runInstallWith (withBuildTools (withHsc2hs hsc2hs (planOffline (installPlanOptions opts)) . withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand (CmdLinkExe opts) = runLinkExe opts
runCommand (CmdPlan opts) = runPlan opts
runCommand (CmdRepl opts) = runReplWith (withBuildTools withSandboxedSplices) opts
runCommand (CmdRun splices warnings hsc2hs opts) = warnNativeSplices (spliceNativePackages splices) >> runRun (show splices <> show warnings <> show hsc2hs) (withBuildTools (withHsc2hs hsc2hs (planOffline (buildPlanOptions (runBuildOptions opts))) . withWarningOptions warnings . withSpliceOptions splices)) opts
runCommand CmdVersion = do
  identity <- compilerBuildIdentity
  putStrLn ("aihc " <> aihcVersion)
  putStrLn ("compiler identity: " <> identity)
runCommand (CmdTest splices warnings hsc2hs opts) = warnNativeSplices (spliceNativePackages splices) >> runTest (withBuildTools (withHsc2hs hsc2hs (planOffline (testPlanOptions opts)) . withWarningOptions warnings . withSpliceOptions splices)) opts

-- | Give the warning flags of the command line to the build.
withWarningOptions :: WarningOptions -> ModuleCompileConfig -> ModuleCompileConfig
withWarningOptions warnings config = config {compileWarningOptions = warnings}

-- | Give the choice of the hsc2hs to the build, and tell it whether it can
-- use the network to download its own hsc2hs.
withHsc2hs :: Hsc2hsSource -> Bool -> ModuleCompileConfig -> ModuleCompileConfig
withHsc2hs source offline config = config {compileHsc2hs = source, compileOffline = offline}

-- | Tell the user that the splices of the packages have no sandbox.
warnNativeSplices :: [NativeSplicePackage] -> IO ()
warnNativeSplices packages =
  forM_ packages $ \(name, version) ->
    hPutStrLn stderr ("warning: --unsafe-disable-th-sandbox runs the Template Haskell splices of " <> unPackageName name <> maybe "" (("-" <>) . showVersion) version <> " as native code with all the access of the user. Use it only for packages that you trust.")
