-- | Run the Haskell simplifier, and write its inputs and results as Lean
-- terms.
--
-- Usage: @aihc-lean-compare OUTPUT FIXTURES...@
--
-- The first part of the cases has the function bodies of the programs in the
-- fixture directories. The second part has random expressions. The third part
-- has programs, and what the Haskell interpreter gives for them.
module Main (main) where

import Aihc.Grin.Analysis (programVarUniqueRange)
import Aihc.Grin.Interpret (ProgramStreams (..), interpretProgramBinding)
import Aihc.Grin.Parser (parseProgram, renderParseError)
import Aihc.Grin.Syntax
import Data.List (isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Lean (Lean (..), plainList)
import Programs (explicitRuns, fixtureRuns, randomRuns)
import Random (randomExpressions)
import SimplifyUnderTest
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeBaseName, takeExtension, (<.>), (</>))
import System.IO (stderr, stdin, stdout)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    output : directories@(_ : _) -> do
      programs <- concat <$> mapM readFixtures directories
      mapM_ (createDirectoryIfMissing True . (output </>)) ["Compare", "Whole"]
      writeCases output "Fixtures" True (zip [0 ..] programs) $ \(_, program) ->
        map grinFunctionBody (grinFunctions program)
      writeCases output "Random" False (zip [0 ..] [(name, program) | (name, program) <- programs, name `elem` randomPrograms]) $ \(_, program) ->
        randomExpressions
          40
          (map grinFunctionName (grinFunctions program))
          [(grinConstructorName constructor, length (grinConstructorLayouts constructor)) | constructor <- grinConstructors program]
          (map grinGlobalName (grinGlobals program) <> ["unknown"])
      writeRuns (output </> "Compare" </> "Runs.lean") (explicitRuns <> [(name, run) | (name, program) <- programs, run <- fixtureRuns program] <> [("random", run) | run <- randomRuns 100])
    _ -> die "Usage: aihc-lean-compare OUTPUT FIXTURES..."
  where
    randomPrograms = ["box-worker-direct-call", "case-known-constructor", "eval-known-value", "inline-single-operation"]

readFixtures :: FilePath -> IO [(String, GrinProgram)]
readFixtures directory = do
  paths <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory directory
  mapM (\path -> (,) (takeBaseName path) <$> readFixture (directory </> path)) paths

-- | The program of a fixture. Its lines have an indentation of two spaces.
readFixture :: FilePath -> IO GrinProgram
readFixture path = do
  text <- readFile path
  let source = unlines (map (drop 2) (takeWhile (not . isPrefixOf "expected:") (drop 1 (dropWhile (not . isPrefixOf "program:") (lines text)))))
  case parseProgram (T.pack source) of
    Left problem -> die (path <> ": " <> renderParseError problem)
    Right program -> pure program

-- | One file of cases for each translation. When @withFunctions@ is true, the file also has the
-- functions of each program, with their unfoldings.
writeCases :: FilePath -> String -> Bool -> [(Int, (String, GrinProgram))] -> ((String, GrinProgram) -> [GrinExpr]) -> IO ()
writeCases output name withFunctions programs expressions = do
  let write directory = writeFile (output </> directory </> name <.> "lean") (unlines (header directory <> concatMap section programs <> summary <> ["", "end " <> directory <> "." <> name]))
  write "Compare"
  write "Whole"
  where
    header directory =
      [ "import " <> directory <> ".Check",
        "",
        "/-! `aihc-lean-compare` wrote this file. Do not edit it. -/",
        "",
        "namespace " <> directory <> "." <> name,
        "",
        if directory == "Whole" then "open Fc.Aihc.Grin.Syntax Fc.Aihc.Grin.Simplify" else "open Aihc.Grin.Syntax Aihc.Grin.Simplify"
      ]
    section (index, program) =
      let env = programEnv (snd program)
          envName = "env" <> show index
       in ["", "/-! ## `" <> fst program <> "` -/", "", "def " <> envName <> " : Env := " <> lean env]
            <> concat
              [ [ "",
                  "#guard sameResult " <> envName,
                  "  " <> lean expression,
                  "  (" <> lean result <> ", " <> lean (Set.toList free) <> ")"
                ]
              | expression <- expressions program,
                let (result, free) = simplifyExpr env expression
              ]
            <> concat
              [ [ "",
                  "def functions" <> show index <> " : List GrinFunction :=",
                  "  " <> plainList (map lean (grinFunctions (snd program))),
                  "",
                  "#guard sameUnfoldings functions" <> show index,
                  "  " <> plainList (map (lean . functionUnfolding) (grinFunctions (snd program)))
                ]
              | withFunctions
              ]
    summary =
      concat
        [ [ "",
            "/-- All programs, with their environments. -/",
            "def all : List (Env × List GrinFunction) :=",
            "  " <> plainList ["(env" <> show index <> ", functions" <> show index <> ")" | (index, _) <- programs]
          ]
        | withFunctions
        ]

-- | Interpret each program, and write it with its result.
writeRuns :: FilePath -> [(String, GrinProgram)] -> IO ()
writeRuns path runs = do
  cases <- mapM runCase runs
  writeFile path (unlines (header <> concat cases <> ["", "end Compare.Runs"]))
  where
    header =
      [ "import Compare.Run",
        "",
        "/-! `aihc-lean-compare` wrote this file. Do not edit it. -/",
        "",
        "namespace Compare.Runs",
        "",
        "open Aihc.Grin.Syntax"
      ]
    streams = ProgramStreams {programStdin = stdin, programStdout = stdout, programStderr = stderr}
    runCase (name, program) = do
      result <- interpretProgramBinding streams "$result" program
      pure
        [ "",
          "-- " <> name <> either ((": " <>) . concat . take 1 . words . show) (const "") result,
          "#guard sameRun",
          "  " <> plainList (map lean (grinFunctions program)),
          "  " <> lean [(grinGlobalName global, grinGlobalNode global) | global <- globals program],
          "  " <> lean (either (const Nothing) Just result)
        ]
    globals program =
      grinGlobals program
        <> [pubGlobal (grinConstructorName c) (GrinNode (GrinConstructor (grinConstructorName c) 0) []) | c <- grinConstructors program, null (grinConstructorLayouts c)]

-- | The environment that 'simplifyGrinProgram' starts with. The function
-- does not export it. The passes before it do not run here.
programEnv :: GrinProgram -> Env
programEnv program =
  Env
    { envFunctions = Map.fromList [(grinFunctionName function, (length (grinFunctionParameters function), grinFunctionResultRep function)) | function <- grinFunctions program],
      envUnfoldings = Map.fromList [(grinFunctionName function, unfolding) | function <- grinFunctions program, Just unfolding <- [functionUnfolding function]],
      envConstructors = Map.fromList [(grinConstructorName c, grinConstructorLayouts c) | c <- grinConstructors program],
      envStatics =
        Map.fromList
          ( [(grinConstructorName c, GrinNode (GrinConstructor (grinConstructorName c) 0) []) | c <- grinConstructors program, null (grinConstructorLayouts c)]
              <> [(grinGlobalName global, grinGlobalNode global) | global <- grinGlobals program]
          ),
      envKnown = Map.empty,
      envEvaluated = Set.empty,
      envPointers = Map.empty,
      envPointerVars = Set.empty,
      envBoxWorkers = boxWorkers program,
      envDiverging = divergingFunctions program,
      envUniqueOffset = 1 + largest - smallest
    }
  where
    (smallest, largest) = programVarUniqueRange program
