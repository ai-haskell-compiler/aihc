-- | The @test@ command: a build of the test suites of a package, as
-- "Aihc.Cli.Build" builds executables, and then a run of each of them.
--
-- A test suite runs in the directory of its package, as @cabal test@ runs
-- it, with the arguments of @--test-option@. Its output goes to the
-- streams of the command. The command fails when a test suite fails.
module Aihc.Cli.Test
  ( TestSuiteResult (..),
    buildTests,
    buildTestsWith,
    runTestSuites,
    renderTestSummary,
    runTest,
    testBuildOptions,
  )
where

import Aihc.Cli.Build (BuiltProgram (..), buildTestSuites)
import Aihc.Cli.CommandCaches (CommandCaches (..), newCommandCaches)
import Aihc.Cli.Coverage (findMixDirectories, loadCoverage, readTixFile, renderSummary, summarize)
import Aihc.Cli.Install (ModuleCompileConfig, defaultBuildRoot, withSearchPath)
import Aihc.Cli.Options (BuildOptions (..), PlanOptions (..), TestOptions (..))
import Aihc.Cli.Progress (ProgressReporter, withProgress)
import Aihc.Cli.Splice (withSplices)
import Aihc.PackagePlan.Project (Project (..), ProjectPackage (..), selectProject)
import Control.Monad (forM, unless, when)
import Data.Map.Strict qualified as Map
import GHC.IO.Handle (hDuplicate)
import Data.Maybe (fromMaybe)
import System.Directory (doesFileExist, makeAbsolute, removeFile)
import System.FilePath ((<.>))
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (Handle, hFlush, hPutStrLn, stderr, stdout)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)

-- | The exit code of one test suite.
data TestSuiteResult = TestSuiteResult
  { resultName :: !String,
    resultExitCode :: !ExitCode
  }
  deriving (Eq, Show)

-- | Build with the progress on stderr, then run each test suite with its
-- output on stdout. The command fails when a test suite fails.
--
-- With @--coverage@, each test suite writes its counters to a @.tix@ file
-- beside its executable. The command removes an old file first, so the
-- counts are the counts of this run only. After the runs, the command
-- prints the coverage of each test suite.
runTest :: (ModuleCompileConfig -> ModuleCompileConfig) -> TestOptions -> IO ()
runTest adjust options = do
  built <- withProgress stderr (\reporter -> buildTestsWith reporter adjust options)
  programs <-
    if testCoverage options
      then forM built $ \program -> do
        tix <- makeAbsolute (builtOutput program <.> "tix")
        exists <- doesFileExist tix
        when exists (removeFile tix)
        pure program {builtEnvironment = ("HPCTIXFILE", tix) : builtEnvironment program}
      else pure built
  results <- runTestSuites stdout (testArguments options) programs
  when (testCoverage options) (mapM_ (reportTestCoverage options) programs)
  putStrLn (renderTestSummary results)
  unless (all ((== ExitSuccess) . resultExitCode) results) exitFailure

-- | Print the coverage of the run of a test suite. The @.mix@ files are in
-- the directories @hpc@ below the build root of its package.
reportTestCoverage :: TestOptions -> BuiltProgram -> IO ()
reportTestCoverage options program = do
  let tix = fromMaybe (builtOutput program <.> "tix") (lookup "HPCTIXFILE" (builtEnvironment program))
  exists <- doesFileExist tix
  if not exists
    then putStrLn ("Test suite " <> builtName program <> " wrote no coverage file: no covered module ran.")
    else do
      root <- makeAbsolute (fromMaybe (defaultBuildRoot (builtPackageRoot program)) (testBuildRoot options))
      directories <- findMixDirectories root
      modules <- loadCoverage directories =<< readTixFile tix
      putStrLn ("Coverage of test suite " <> builtName program <> ":")
      putStr (renderSummary (foldMap summarize modules))
      putStrLn ("For each module: aihc coverage report --per-module " <> unwords ["--hpcdir " <> directory | directory <- directories] <> " " <> tix)

-- | Build the test suites that the input names. @all@ builds the test
-- suites of every package of the project, one package after another, and
-- passes over a package without a test suite. Another input builds the
-- test suites of its package, and a package without a buildable test
-- suite is an error. The splices of the packages run as the command line
-- runs them by default: a test suite can depend on a package with splices,
-- as aihc depends on vty-unix.
buildTests :: ProgressReporter -> TestOptions -> IO [BuiltProgram]
buildTests reporter = buildTestsWith reporter withSplices

-- | 'buildTests' with the change to the compile config, as 'runBuildWith'
-- takes it. The change tells where the splices run.
buildTestsWith :: ProgressReporter -> (ModuleCompileConfig -> ModuleCompileConfig) -> TestOptions -> IO [BuiltProgram]
buildTestsWith reporter adjust options
  | testInput options == "all" = do
      caches <- newCommandCaches
      project <- selectProject (cachedDescriptions caches) (planProject (testPlanOptions options))
      found <- maybe (ioError (userError "all names every package of a cabal.project, and there is no project")) pure project
      let withTests = [info | info <- Map.elems (projectPackages found), not (null (projectPackageTestSuites info))]
      concat <$> forM withTests (\info -> buildTestSuites caches reporter (testBuildOptions options) {buildInput = projectPackageDirectory info} adjust)
  | otherwise = do
      caches <- newCommandCaches
      programs <- buildTestSuites caches reporter (testBuildOptions options) adjust
      when (null programs) $
        ioError (userError (testInput options <> " has no buildable test suite"))
      pure programs

-- | Run each test suite in the directory of its package, with its output
-- on the handle, and give its exit code. The test suite also gets the
-- environment variables of 'builtEnvironment', and the directories of its
-- build tools first on the search path. The handle is flushed before each
-- run, so that the lines of the command and of the test suite keep their
-- order.
runTestSuites :: Handle -> [String] -> [BuiltProgram] -> IO [TestSuiteResult]
runTestSuites handle arguments programs =
  forM programs $ \program -> do
    let name = builtName program
    hPutStrLn handle ("Test suite " <> name <> ": RUNNING...")
    hFlush handle
    -- The process closes a handle it receives, so it receives a copy. The
    -- standard streams of the command are inherited instead.
    out <- stream
    err <- stream
    inherited <- getEnvironment
    let added = builtEnvironment program
        environment = withSearchPath (builtToolDirectories program) (added <> [entry | entry@(key, _) <- inherited, key `notElem` map fst added])
    -- The test suite runs in another directory, so a relative path of the
    -- program must not reach the process.
    executable <- makeAbsolute (builtOutput program)
    (_, _, _, process) <-
      createProcess
        (proc executable arguments)
          { cwd = Just (builtPackageRoot program),
            env = Just environment,
            std_out = out,
            std_err = err
          }
    code <- waitForProcess process
    hPutStrLn handle ("Test suite " <> name <> ": " <> renderExitCode code)
    hFlush handle
    pure (TestSuiteResult name code)
  where
    stream
      | handle == stdout = pure Inherit
      | otherwise = UseHandle <$> hDuplicate handle

renderExitCode :: ExitCode -> String
renderExitCode code =
  case code of
    ExitSuccess -> "PASS"
    ExitFailure number -> "FAIL (exit code " <> show number <> ")"

-- | The count of the test suites that passed.
renderTestSummary :: [TestSuiteResult] -> String
renderTestSummary results =
  show passed <> " of " <> show (length results) <> " test suite" <> (if length results == 1 then "" else "s") <> " passed."
  where
    passed = length [() | TestSuiteResult _ ExitSuccess <- results]

-- | The build of the test suites that the options describe. The selected
-- test suites take the place of the executables.
testBuildOptions :: TestOptions -> BuildOptions
testBuildOptions options =
  BuildOptions
    { buildInput = testInput options,
      buildSourceDirectories = [],
      buildPackageConstraints = [],
      buildTarget = testTarget options,
      buildStoreRoot = testStoreRoot options,
      buildBuildRoot = testBuildRoot options,
      buildWorkspace = testWorkspace options,
      buildKeepCore = testKeepCore options,
      buildRemarks = testRemarks options,
      buildKeepGrin = testKeepGrin options,
      buildKeepLir = testKeepLir options,
      buildKeepNative = testKeepNative options,
      buildLint = testLint options,
      buildCheckPrimBounds = testCheckPrimBounds options,
      buildProfileAllocations = False,
      buildTicky = False,
      buildCoverage = testCoverage options,
      buildProfile = False,
      buildDebugSymbols = False,
      buildInfoTableMap = False,
      buildLto = testLto options,
      buildOptimization = testOptimization options,
      buildObjectModel = testObjectModel options,
      buildNoLink = False,
      buildOnlyDependencies = False,
      buildNoPie = False,
      buildEngineImage = False,
      buildVerbose = testVerbose options,
      buildPrintTimings = False,
      buildTimingReport = Nothing,
      buildOutput = Nothing,
      buildExecutables = testSuites options,
      buildPlanOptions = testPlanOptions options
    }
