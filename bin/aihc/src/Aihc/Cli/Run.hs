-- | The @run@ command: a build of one executable, as "Aihc.Cli.Build"
-- builds it, and then a run of the executable.
--
-- The executable runs in the working directory of the command, with the
-- arguments after @--@ and the standard streams of the command. The
-- progress of the build goes to stderr. The command exits with the exit
-- code of the executable.
module Aihc.Cli.Run
  ( runRun,
    runExecutable,
  )
where

import Aihc.Cli.Build (BuiltProgram (..), buildExecutableToRun)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install (ModuleCompileConfig)
import Aihc.Cli.Options (BuildOptions (..), RunOptions (..))
import Aihc.Cli.Progress (withProgress)
import Aihc.Cli.RunStamp (checkRunStamp, prepareRunStamp, recordRunStamp)
import Aihc.Native (NativeTarget (..), hostNativeTarget, renderNativeTarget)
import Control.Monad (unless, when)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, waitForProcess, withCreateProcess)

-- | Build the executable with the progress on stderr, run it, and exit
-- with its exit code. The text is a key of the options that the build
-- options do not hold.
--
-- When a run stamp of the request shows that no input of the build
-- changed, the command starts the executable of the earlier build. It then
-- makes no plan, compiles nothing, and links nothing. See "Aihc.Cli.RunStamp".
runRun :: String -> (ModuleCompileConfig -> ModuleCompileConfig) -> RunOptions -> IO ()
runRun stampKey adjust options = do
  let buildOptions = runBuildOptions options
      target = buildTarget buildOptions
  when (buildNoLink buildOptions) $
    ioError (userError "run must link the executable. Do not use --no-link")
  when (buildOnlyDependencies buildOptions) $
    ioError (userError "run must build the executable. Do not use --only-dependencies")
  -- The llvm target makes an executable for the host.
  unless (target == Llvm || Just target == hostNativeTarget) $
    ioError (userError ("run cannot start an executable for the target " <> renderNativeTarget target <> " on this host. Use build"))
  caches <- newCommandCaches
  stamp <- prepareRunStamp caches stampKey buildOptions
  checked <- traverse checkRunStamp stamp
  executable <- case checked of
    Just (Right path) -> do
      when (buildVerbose buildOptions) $
        hPutStrLn stderr ("Reuse run stamp: no input of " <> path <> " changed")
      pure path
    _ -> do
      -- The digests from before the build.
      let before = either Just (const Nothing) =<< checked
      program <- withProgress stderr (\reporter -> buildExecutableToRun caches reporter buildOptions adjust)
      -- The output of a main module can be a relative path such as Main, and
      -- a name without a directory is looked up in PATH.
      path <- makeAbsolute (builtOutput program)
      sequence_ (recordRunStamp <$> stamp <*> before <*> pure (builtLocalRoots program) <*> pure path)
      pure path
  code <- runExecutable executable (runArguments options)
  case code of
    ExitSuccess -> pure ()
    _ -> exitWith code

-- | Run the executable with the arguments and the standard streams of the
-- command. A signal that stops the executable gives the exit code
-- 128 + the signal number, as a shell gives it. While the executable runs,
-- SIGINT goes to the executable, and not to the command.
runExecutable :: FilePath -> [String] -> IO ExitCode
runExecutable executable arguments = do
  code <- withCreateProcess (proc executable arguments) {delegate_ctlc = True} (\_ _ _ process -> waitForProcess process)
  pure $ case code of
    ExitFailure number | number < 0 -> ExitFailure (128 - number)
    _ -> code
