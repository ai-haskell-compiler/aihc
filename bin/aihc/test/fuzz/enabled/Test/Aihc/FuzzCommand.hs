-- | The tests of @aihc fuzz@. The Cabal flag @fuzz@ selects this module.
module Test.Aihc.FuzzCommand (fuzzCommandTests) where

import Aihc.Cli.Fuzz (FuzzOptions (..), fuzzOptionsParser, runFuzz)
import Aihc.Cli.Options (BuildOptions (..), defaultPlanOptions, planUseLock)
import Control.Exception (try)
import Data.ByteString.Char8 qualified as BS8
import Data.List (sort)
import Options.Applicative qualified as OA
import System.Directory (listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import Test.Aihc.SeedStore (Sandbox (..), SeedStore, withSandbox)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertEqual, testCase)

fuzzCommandTests :: IO SeedStore -> [TestTree]
fuzzCommandTests coreStore =
  [ testCase "finds a defect with the coverage, and gives the same result for each number of jobs" (test_fuzzPlantedDefect coreStore)
  ]

-- | The defect needs the four tokens of the dictionary in the correct
-- order. The mutations of an empty input add at most two tokens. Thus only
-- a fuzzer that keeps the inputs with new coverage finds the defect.
plantedDefect :: [String]
plantedDefect =
  [ "module Main (main) where",
    "check :: String -> Int",
    "check input = case input of",
    "  'b' : rest -> case rest of",
    "    'u' : more -> case more of",
    "      'g' : end -> case end of",
    "        '!' : _ -> error (\"the defect in \" ++ show (length input) ++ \" bytes\")",
    "        _ -> 4",
    "      _ -> 3",
    "    _ -> 2",
    "  _ -> length input",
    "main :: IO ()",
    "main = getContents >>= print . check"
  ]

-- | The fuzzer finds the input of the defect, and removes the bytes that the
-- failure does not need. The description has the length of the input, so it
-- must come from a run of the shorter input. The corpus and the failures
-- depend on the random seed, and not on the number of jobs.
--
-- A change of the code generation can change the corpus, but not the
-- result of the test: each of 12 seeds found the defect in less than 4096
-- inputs.
test_fuzzPlantedDefect :: IO SeedStore -> IO ()
test_fuzzPlantedDefect getStore =
  withSandbox getStore "aihc-fuzz" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        source = root </> "Main.hs"
        dictionary = root </> "tokens.dict"
        run jobs = do
          let directory = root </> ("jobs-" <> show jobs)
              arguments =
                [source, "--source-dir", root, "-O0"]
                  <> ["--store", store, "--build-root", root </> "build", "--output", root </> "program"]
                  <> ["--directory", directory, "--random-seed", "1", "--jobs", show jobs]
                  <> ["--dictionary", dictionary, "--runs", "10000", "--timeout", "10000"]
          options <- OA.handleParseResult (OA.execParserPure OA.defaultPrefs (OA.info fuzzOptionsParser mempty) arguments)
          -- The working directory of the tests has the lock of aihc.
          let build = (fuzzBuildOptions options) {buildPlanOptions = defaultPlanOptions {planUseLock = False}}
          result <- try (runFuzz id options {fuzzBuildOptions = build})
          assertEqual "status of a run with a failure" (Left (ExitFailure 1)) result
          corpus <- sort <$> listDirectory (directory </> "corpus")
          failures <- filter ((/= ".txt") . takeExtension) <$> listDirectory (directory </> "failures")
          inputs <- mapM (BS8.readFile . ((directory </> "failures") </>)) failures
          descriptions <- mapM (BS8.readFile . (<> ".txt") . ((directory </> "failures") </>)) failures
          assertEqual "descriptions that agree with the shorter input" [True] (map (BS8.isInfixOf (BS8.pack "the defect in 4 bytes")) descriptions)
          pure (corpus, sort inputs)
    writeFile source (unlines plantedDefect)
    writeFile dictionary (unlines (map show ["b", "u", "g", "!"]))
    first <- run (1 :: Int)
    assertEqual "failures" [BS8.pack "bug!"] (snd first)
    second <- run 3
    assertEqual "corpus and failures with three jobs" first second
