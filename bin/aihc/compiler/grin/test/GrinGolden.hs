{-# LANGUAGE OverloadedStrings #-}

-- | Source-to-GRIN fixture support.
module GrinGolden
  ( GrinCase (..),
    Outcome (..),
    evaluateGrinCase,
    buildFcPrograms,
    loadGrinCases,
  )
where

import Aihc.Cli.OptimizationPlan (OptimizationPlan (..), optimizationPlan)
import Aihc.Fc qualified as Fc
import Aihc.Grin (lintProgram, lowerCompactProgram, lowerProgram, prettyProgram)
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Native (OptimizationLevel (..), parseOptimizationLevel)
import Aihc.Parser.Syntax (Extension)
import Aihc.Resolve (PackageId (..))
import Aihc.Testing.Desugar (desugarFixtureModules)
import Aihc.Testing.Fixture (ExpectedStatus (..), Outcome (..), listFixtureFiles, parseStatus, trim, validateExtensions)
import Aihc.Yaml (readYamlFile)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import System.Directory (doesDirectoryExist, getCurrentDirectory)
import System.FilePath (makeRelative, takeDirectory, (</>))

data GrinCase = GrinCase
  { caseId :: !String,
    caseExtensions :: ![Extension],
    caseModules :: ![Text],
    -- | The optimization level whose System FC passes run before the
    -- lowering. Without a level, no pass runs, and the lowering gets the
    -- program of the desugarer. At @-O0@, the fixture has the compact
    -- lowering, as a build at that level.
    caseLevel :: !(Maybe OptimizationLevel),
    caseExpected :: !String,
    caseStatus :: !ExpectedStatus
  }
  deriving (Eq, Show)

loadGrinCases :: IO [GrinCase]
loadGrinCases = do
  root <- fixtureRoot
  paths <- listFixtureFiles root
  mapM (loadCase root) paths

evaluateGrinCase :: GrinCase -> (Outcome, String)
evaluateGrinCase fixture =
  case renderCase fixture of
    Left problem -> classifyFailure fixture problem
    Right actual -> classifySuccess fixture actual

renderCase :: GrinCase -> Either String String
renderCase fixture = do
  programs <- maybe id optimizeFcPrograms (caseLevel fixture) <$> buildFcPrograms (caseExtensions fixture) (caseModules fixture)
  lowered <- traverse (lower (PackageId "aihc-prim")) programs
  case concatMap lintProgram lowered of
    [] -> pure (trim (unlines (map (renderString . layoutPretty defaultLayoutOptions . prettyProgram) lowered)))
    errors -> Left ("GRIN lint error: " <> show errors)
  where
    lower
      | caseLevel fixture == Just O0 = lowerCompactProgram
      | otherwise = lowerProgram

-- | Run the System FC passes of an optimization level on the desugared
-- programs, as a build at that level runs them. A whole-program level
-- merges the modules into one program first. At a level that optimizes
-- each module on its own, a module does not get the optimizer interfaces
-- of the modules that it imports.
optimizeFcPrograms :: OptimizationLevel -> [Fc.Program] -> [Fc.Program]
optimizeFcPrograms level programs
  | null passes = programs
  | planWholeProgram plan = [fst (Fc.runPasses (Fc.PassEnv primPackage Nothing Nothing mempty False) passes (Fc.mergePrograms programs))]
  | otherwise = [fst (Fc.runPasses (Fc.PassEnv primPackage (Fc.declaredHome program) Nothing mempty False) passes program) | program <- programs]
  where
    plan = optimizationPlan False level
    passes = planPasses plan
    primPackage = PackageId "aihc-prim"

buildFcPrograms :: [Extension] -> [Text] -> Either String [Fc.Program]
buildFcPrograms extensions sources = do
  results <- desugarFixtureModules extensions sources
  if all Fc.dsSuccess results
    then case concatMap (Fc.lintProgram (PackageId "aihc-prim")) (map Fc.dsProgram results) of
      [] -> Right (map Fc.dsProgram results)
      errors -> Left (unlines ["System FC lint error: " <> show errorValue | errorValue <- errors])
    else Left (unlines (concatMap Fc.dsErrors results))

loadCase :: FilePath -> FilePath -> IO GrinCase
loadCase root path = do
  decoded <- readYamlFile path
  case decoded of
    Left problem -> fail ("Invalid GRIN fixture " <> T.unpack problem)
    Right value -> either fail pure (parseFixture root path value)

parseFixture :: FilePath -> FilePath -> J.Value -> Either String GrinCase
parseFixture root path value = do
  (extensionNames, source, modules, levelText, expected, statusText) <-
    first (T.unpack . D.renderDecodeError) $
      D.decodeValue
        ( D.objectWithExtraKeys $
            (,,,,,)
              <$> D.fieldOr "extensions" [] (D.list D.text)
              <*> D.optionalField "source" D.text
              <*> D.optionalField "modules" (D.list D.text)
              <*> D.optionalField "level" D.text
              <*> D.fieldOr "expected" "" D.text
              <*> D.field "status" D.text
        )
        value
  extensions <- validateExtensions path extensionNames
  status <- parseStatus path statusText
  level <- traverse (\text -> either (\problem -> Left ("Invalid GRIN fixture level in " <> path <> ": " <> problem)) Right (parseOptimizationLevel (T.unpack text))) levelText
  moduleTexts <-
    case (source, modules) of
      (Just one, Nothing) -> Right [one]
      (Nothing, Just many) -> Right many
      _ -> Left ("GRIN fixture must contain source or modules: " <> path)
  pure
    GrinCase
      { caseId = makeRelative root path,
        caseExtensions = extensions,
        caseModules = moduleTexts,
        caseLevel = level,
        caseExpected = trim (T.unpack expected),
        caseStatus = status
      }

classifySuccess :: GrinCase -> String -> (Outcome, String)
classifySuccess fixture actual =
  case caseStatus fixture of
    StatusPass
      | actual == caseExpected fixture -> (OutcomePass, "")
      | otherwise -> (OutcomeFail, "output mismatch\nexpected:\n" <> caseExpected fixture <> "\nactual:\n" <> actual)
    StatusFail -> (OutcomeFail, "expected failure")
    StatusXFail
      | actual == caseExpected fixture -> (OutcomeXPass, "")
      | otherwise -> (OutcomeXFail, "")
    StatusXPass
      | actual == caseExpected fixture -> (OutcomeXPass, "")
      | otherwise -> (OutcomeFail, "expected xpass output")

classifyFailure :: GrinCase -> String -> (Outcome, String)
classifyFailure fixture problem =
  case caseStatus fixture of
    StatusPass -> (OutcomeFail, problem)
    StatusFail -> (OutcomePass, "")
    StatusXFail -> (OutcomeXFail, "")
    StatusXPass -> (OutcomeFail, problem)

fixtureRoot :: IO FilePath
fixtureRoot = getCurrentDirectory >>= findUp
  where
    findUp directory = do
      let candidate = directory </> "compiler" </> "grin" </> "test" </> "Test" </> "Fixtures" </> "grin"
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else
          let parent = takeDirectory directory
           in if parent == directory then fail "GRIN fixture root does not exist" else findUp parent
