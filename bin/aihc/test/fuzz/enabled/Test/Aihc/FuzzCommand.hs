-- | The tests of @aihc fuzz@. The Cabal flag @fuzz@ selects this module.
module Test.Aihc.FuzzCommand (fuzzCommandTests) where

import Aihc.Cli.Fuzz (runFuzz)
import Aihc.Cli.Options (BuildOptions (..), FuzzOptions (..), defaultPlanOptions, fuzzOptionsParser, planUseLock)
import Control.Exception (try)
import Data.ByteString.Char8 qualified as BS8
import Data.List (sort)
import Options.Applicative qualified as OA
import System.Directory (createDirectory, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import Test.Aihc.SeedStore (Sandbox (..), SeedStore, withSandbox)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertEqual, testCase)

fuzzCommandTests :: IO SeedStore -> [TestTree]
fuzzCommandTests coreStore =
  [ testCase "finds a defect with the coverage, and gives the same result for each number of jobs" (test_fuzzPlantedDefect coreStore),
    testCase "finds two different endless loops" (test_fuzzTwoLoops coreStore)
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
-- failure does not need. The corpus and the failures depend on the random
-- seed, and not on the number of jobs.
--
-- The message of the defect has the length of the input. Thus, for a first
-- input that is too long, the description must come from the shorter input.
--
-- A change of the code generation can change the corpus, but not the
-- result of the test: each of 12 seeds found the defect in less than 4096
-- inputs.
test_fuzzPlantedDefect :: IO SeedStore -> IO ()
test_fuzzPlantedDefect getStore =
  withSandbox getStore "aihc-fuzz" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        dictionary = root </> "tokens.dict"
        run name jobs extra = runFuzzer sandbox store name (["--jobs", show (jobs :: Int), "--dictionary", dictionary, "--timeout", "10000"] <> extra)
    writeFile (root </> "Main.hs") (unlines plantedDefect)
    writeFile dictionary (unlines (map show ["b", "u", "g", "!"]))
    seeds <- writeSeeds sandbox ["b", "bug! and more"]
    (_, shorter, descriptions) <- run "seeds" 1 ["--runs", "1", "--seeds", seeds]
    assertEqual "failure of the long input" [BS8.pack "bug!"] shorter
    assertEqual "description of the shorter input" [True] (map (BS8.isInfixOf (BS8.pack "the defect in 4 bytes")) descriptions)
    first@(_, inputs, _) <- run "jobs-1" 1 ["--runs", "10000"]
    assertEqual "failures" [BS8.pack "bug!"] inputs
    second <- run "jobs-3" 3 ["--runs", "10000"]
    assertEqual "corpus and failures with three jobs" first second

-- | Two endless loops have the same message: none.
twoLoops :: [String]
twoLoops =
  [ "module Main (main) where",
    "loopA, loopB :: Int -> Int",
    "loopA n = if n < 0 then n else loopA (if n > 1000 then 1 else n + 1)",
    "loopB n = if n < 0 then 0 else loopB (if n > 2000 then 3 else n + 2)",
    "{-# NOINLINE loopA #-}",
    "{-# NOINLINE loopB #-}",
    "check :: String -> Int",
    "check input = case input of",
    "  'a' : rest -> loopA (length rest)",
    "  'b' : rest -> loopB (length rest)",
    "  _ -> length input",
    "main :: IO ()",
    "main = getContents >>= print . check"
  ]

-- | The fuzzer saves one input for each loop. The input @a2@ uses the loop
-- and the path of @a1@, so it is not a different failure. A second run in
-- the same directory knows the two loops.
test_fuzzTwoLoops :: IO SeedStore -> IO ()
test_fuzzTwoLoops getStore =
  withSandbox getStore "aihc-fuzz" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    writeFile (sandboxRoot sandbox </> "Main.hs") (unlines twoLoops)
    seeds <- writeSeeds sandbox ["ok", "a1", "a2", "b22"]
    let run = runFuzzer sandbox store "loops" ["--jobs", "1", "--timeout", "500", "--runs", "1", "--seeds", seeds]
    (_, first, _) <- run
    assertEqual "one timeout for each loop" (map BS8.pack ["a1", "b22"]) first
    (_, second, _) <- run
    assertEqual "timeouts after a second run" first second

-- | Write each input to a file, and give their directory.
writeSeeds :: Sandbox -> [String] -> IO FilePath
writeSeeds sandbox inputs = do
  let seeds = sandboxRoot sandbox </> "seeds"
  createDirectory seeds
  mapM_ (\(number, input) -> writeFile (seeds </> show number) input) (zip [1 :: Int ..] inputs)
  pure seeds

-- | Fuzz @Main.hs@ of the sandbox with the given store, the given name of
-- the directory for the results, and the random seed 1. The program must
-- fail. Give the files of the corpus, the inputs that fail, and their
-- descriptions.
runFuzzer :: Sandbox -> FilePath -> FilePath -> [String] -> IO ([FilePath], [BS8.ByteString], [BS8.ByteString])
runFuzzer sandbox store name extra = do
  let root = sandboxRoot sandbox
      directory = root </> name
      arguments =
        [root </> "Main.hs", "--source-dir", root, "-O0"]
          <> ["--store", store, "--build-root", root </> "build", "--output", root </> "program"]
          <> ["--directory", directory, "--random-seed", "1"]
          <> extra
  options <- OA.handleParseResult (OA.execParserPure OA.defaultPrefs (OA.info fuzzOptionsParser mempty) arguments)
  -- The working directory of the tests has the lock of aihc.
  let build = (fuzzBuildOptions options) {buildPlanOptions = defaultPlanOptions {planUseLock = False}}
  result <- try (runFuzz id options {fuzzBuildOptions = build})
  assertEqual "status of a run with a failure" (Left (ExitFailure 1)) result
  corpus <- sort <$> listDirectory (directory </> "corpus")
  failures <- filter ((/= ".txt") . takeExtension) <$> listDirectory (directory </> "failures")
  inputs <- mapM (BS8.readFile . ((directory </> "failures") </>)) failures
  descriptions <- mapM (BS8.readFile . (<> ".txt") . ((directory </> "failures") </>)) failures
  pure (corpus, sort inputs, descriptions)
