-- | The @fuzz@ command: a build of one executable with edge counters, and
-- then a coverage-guided fuzz run of the executable.
--
-- The executable reads its input from the standard input. A run with an exit
-- code that is not 0, a signal, or a timeout is a failure. Thus, an
-- exception that the program does not catch is a failure.
--
-- The command is in its own library. Only an executable with the Cabal flag
-- @fuzz@ has the command. See @exe-fuzz/Main.hs@.
module Aihc.Cli.Fuzz
  ( FuzzOptions (..),
    fuzzCommand,
    fuzzOptionsParser,
    runFuzz,
  )
where

import Aihc.Cli (buildConfigChange)
import Aihc.Cli.Build (BuiltProgram (..), buildExecutableToRun)
import Aihc.Cli.Install (ModuleCompileConfig (..))
import Aihc.Cli.Options (BuildOptions (..), buildOptionsParser, hsc2hsOption, spliceOptionsParser, warningOptionsParser)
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
import Data.Word (Word32, Word64)
import GHC.Conc (getNumCapabilities)
import Options.Applicative qualified as OA
import System.Directory (makeAbsolute)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr, stdout)

data FuzzOptions = FuzzOptions
  { fuzzBuildOptions :: !BuildOptions,
    -- | The directory of the corpus and of the failures. The default is
    -- @.aihc-fuzz/NAME@ in the working directory.
    fuzzDirectory :: !(Maybe FilePath),
    fuzzSeedInputs :: ![FilePath],
    fuzzDictionaries :: ![FilePath],
    fuzzRandomSeed :: !(Maybe Word64),
    fuzzJobs :: !(Maybe Int),
    fuzzRuns :: !(Maybe Int),
    fuzzMaxTime :: !(Maybe Int),
    fuzzTimeout :: !Int,
    fuzzMemory :: !Int,
    fuzzMaxLength :: !Int,
    fuzzCull :: !Bool
  }

-- | The @fuzz@ command of the command line.
fuzzCommand :: OA.Parser (IO ())
fuzzCommand =
  OA.hsubparser
    ( OA.commandGroup "Fuzz commands:"
        <> OA.command
          "fuzz"
          ( OA.info
              (run <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> fuzzOptionsParser)
              (OA.progDesc "Build one Haskell executable that reads its standard input, and find inputs that make it fail. The coverage of each input guides the search")
          )
    )
  where
    run splices warnings hsc2hs options = do
      change <- buildConfigChange splices warnings hsc2hs (fuzzBuildOptions options)
      runFuzz change options

fuzzOptionsParser :: OA.Parser FuzzOptions
fuzzOptionsParser =
  FuzzOptions
    <$> buildOptionsParser O1
    <*> OA.optional (OA.strOption (OA.long "directory" <> OA.metavar "DIR" <> OA.help "Keep the corpus in DIR/corpus and the failures in DIR/failures. The default is .aihc-fuzz/NAME"))
    <*> OA.many (OA.strOption (OA.long "seeds" <> OA.metavar "PATH" <> OA.help "Use the file PATH, or each file below the directory PATH, as a first input. Give the option again to add a path"))
    <*> OA.many (OA.strOption (OA.long "dictionary" <> OA.metavar "FILE" <> OA.help "Put the tokens of FILE into the inputs. The file has the format of an AFL dictionary. Give the option again to add a file"))
    <*> OA.optional (OA.option OA.auto (OA.long "random-seed" <> OA.metavar "N" <> OA.help "Start the random numbers with N. The same number, first inputs, and executable give the same run. The default is a new number for each run"))
    <*> OA.optional (positive "jobs" "N" "Run N programs at the same time. The number does not change the result. The default is the number of capabilities of aihc")
    <*> OA.optional (positive "runs" "N" "Stop after N mutated inputs")
    <*> OA.optional (positive "max-time" "SECONDS" "Stop after SECONDS")
    <*> (positive "timeout" "MS" "The limit of the CPU time of one run. A run that uses more is a failure. The default is 2000" OA.<|> pure 2000)
    <*> (positive "memory" "MIB" "The limit of the heap of one run. The default is 1024" OA.<|> pure 1024)
    <*> (positive "max-length" "BYTES" "The largest length of an input. The default is 4096" OA.<|> pure 4096)
    <*> OA.switch (OA.long "cull" <> OA.help "Do not fuzz. Remove each file of the corpus that the coverage of the corpus does not need")
  where
    positive name metavar help = OA.option (OA.eitherReader (parsePositive name)) (OA.long name <> OA.metavar metavar <> OA.help help)
    parsePositive name text =
      case reads text of
        [(number, "")] | number > (0 :: Int) -> Right number
        _ -> Left ("--" <> name <> " needs a positive number")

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
  program <- withProgress stderr (\reporter -> buildExecutableToRun reporter build count)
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
