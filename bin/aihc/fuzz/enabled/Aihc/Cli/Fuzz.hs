-- |
-- Module      : Aihc.Cli.Fuzz
-- Description : The fuzz command of a build with the Cabal flag +fuzz
--
-- The Cabal flag @fuzz@ selects this module or the one under
-- @fuzz/disabled@. Both have the same interface.
--
-- The command builds one executable with edge counters, and then does a
-- coverage-guided fuzz run of the executable.
--
-- The executable reads its input from the standard input. A run with an exit
-- code that is not 0, a signal, or a timeout is a failure. Thus, an
-- exception that the program does not catch is a failure.
module Aihc.Cli.Fuzz
  ( runFuzz,
  )
where

import Aihc.Cli.Build (BuiltProgram (..), buildExecutableToRun)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install (ModuleCompileConfig (..))
import Aihc.Cli.Options (BuildOptions (..), FuzzOptions (..))
import Aihc.Cli.Progress (withProgress)
import Aihc.Fuzz.Coverage (mapBytes)
import Aihc.Fuzz.Dictionary (parseDictionary)
import Aihc.Fuzz.Engine
import Aihc.Fuzz.Mutate (MutateSettings (..))
import Aihc.Fuzz.Target (Failure (..), TargetSpec (..), renderFailureKind)
import Aihc.Native (OptimizationLevel (O1), hostNativeTarget)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (AsyncException (UserInterrupt), handleJust)
import Control.Monad (forever, join, unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import GHC.Conc (getNumCapabilities)
import System.Directory (makeAbsolute)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr, stdout)

-- | Build the executable and fuzz it. The command fails when it found a
-- failure.
runFuzz :: (ModuleCompileConfig -> ModuleCompileConfig) -> FuzzOptions -> IO ()
runFuzz change options = do
  let build = fuzzBuildOptions options
      count (config :: ModuleCompileConfig) = (change config) {compileFuzz = True}
  unless (Just (buildTarget build) == hostNativeTarget) $
    ioError (userError "fuzz needs the native target of this host")
  when (buildNoLink build || buildOnlyDependencies build) $
    ioError (userError "fuzz must link the executable. Do not use --no-link or --only-dependencies")
  -- The profiler uses the timer and the signal of the time limit.
  when (buildProfile build) $
    ioError (userError "fuzz cannot use --profile")
  -- A whole-program build has one unit for all packages.
  when (buildLto build || buildOptimization build `notElem` [minBound .. O1]) $
    ioError (userError "fuzz needs a build of each module: use -O0 or -O1 without --lto")
  tokens <- concat <$> mapM readDictionary (fuzzDictionaries options)
  caches <- newCommandCaches
  program <- withProgress stderr (\reporter -> buildExecutableToRun caches reporter build count)
  executable <- makeAbsolute (builtOutput program)
  jobs <- maybe getNumCapabilities pure (fuzzJobs options)
  seed <- maybe (fromIntegral . (fromIntegral :: Integer -> Word32) . floor . (* 1000) <$> getPOSIXTime) pure (fuzzRandomSeed options)
  let directory = fromMaybe (".aihc-fuzz" </> builtName program) (fuzzDirectory options)
  latest <- newIORef (pure Nothing)
  culled <- newIORef (pure Nothing)
  let settings =
        Settings
          { settingsTarget =
              TargetSpec
                { targetProgram = executable,
                  targetEnvironment = builtEnvironment program,
                  targetTimeout = fuzzTimeout options,
                  targetMemory = fuzzMemory options
                },
            settingsSeed = seed,
            settingsJobs = jobs,
            settingsMutate = MutateSettings {mutateDictionary = tokens, mutateMaxLength = fuzzMaxLength options},
            settingsCorpus = directory </> "corpus",
            settingsFailures = directory </> "failures",
            settingsSeedInputs = fuzzSeedInputs options,
            settingsRuns = fuzzRuns options,
            settingsMaxTime = fromIntegral <$> fuzzMaxTime options,
            settingsCutInputs = \cut ->
              hPutStrLn stderr ("Warning: the fuzzer uses only the first " <> show (fuzzMaxLength options) <> " bytes of each input. Input files that are longer: " <> show cut <> ". Use --max-length to change the limit"),
            settingsStarted = writeIORef latest . fmap Just,
            settingsCullStarted = writeIORef culled . fmap Just,
            settingsFound = showFailure executable,
            settingsSilentLimit =
              hPutStrLn stderr ("Warning: the fuzzer saves no more timeouts and other failures without a message. It has " <> show silentLimit <> " of them. Correct them, and remove their files")
          }
  if fuzzCull options
    then do
      (before, after) <- withProgressLines culled renderCull (cullCorpus settings)
      putStrLn ("corpus: " <> show before <> " inputs before, " <> show after <> " inputs after")
    else do
      hPutStrLn stderr ("Fuzz " <> executable <> " with --random-seed " <> show seed <> " and " <> show jobs <> " jobs")
      -- The interrupt key is the usual end of a run without a limit.
      final <-
        handleJust
          (\exception -> if exception == UserInterrupt then Just () else Nothing)
          (\() -> join (readIORef latest))
          (Just <$> withProgressLines latest renderProgress (fuzz settings))
      mapM_ (putStrLn . renderProgress) final
      when (maybe False ((> 0) . progressFailures) final) $ do
        hPutStrLn stderr ("The inputs that fail are in " <> settingsFailures settings)
        exitFailure

readDictionary :: FilePath -> IO [BS.ByteString]
readDictionary path = do
  contents <- BS.readFile path
  case parseDictionary contents of
    Right tokens -> pure tokens
    Left (line, reason) -> ioError (userError (path <> ":" <> show line <> ": " <> reason))

-- | Show the progress each five seconds while the action runs. A timer
-- shows the lines, because one round of a slow program can take minutes.
withProgressLines :: IORef (IO (Maybe a)) -> (a -> String) -> IO b -> IO b
withProgressLines current render action =
  withAsync showLines (const action)
  where
    showLines = forever $ do
      threadDelay 5000000
      join (readIORef current) >>= mapM_ (hPutStrLn stderr . render)

renderCull :: (Int, Int) -> String
renderCull (done, total) = "cull: " <> show done <> " of " <> show total <> " files"

renderProgress :: Progress -> String
renderProgress progress =
  unwords
    [ "inputs:",
      show (progressInputs progress),
      "runs:",
      show (progressRuns progress),
      "(" <> show (round (fromIntegral (progressRuns progress) / max 0.001 (realToFrac (progressElapsed progress) :: Double)) :: Int) <> "/s)",
      "corpus:",
      show (progressCorpus progress),
      "(" <> show (progressFavored progress) <> " favored)",
      "edges:",
      show (progressEdges progress),
      "(" <> show ((100 * progressEdges progress) `div` mapBytes) <> "% of the map)",
      "failures:",
      show (progressFailures progress),
      "(" <> show (progressFailedRuns progress) <> " runs)"
    ]

showFailure :: FilePath -> FoundFailure -> IO ()
showFailure executable found = do
  let failure = foundFailure found
      errors = BS8.lines (failureErrors failure)
  BS8.hPutStr stdout . BS8.unlines $
    BS8.pack ("failure: " <> renderFailureKind (failureKind failure) <> ": " <> foundPath found)
      : map (BS8.pack "  " <>) (take 5 errors)
        <> [BS8.pack ("  Run it again: " <> executable <> " < " <> foundPath found)]
