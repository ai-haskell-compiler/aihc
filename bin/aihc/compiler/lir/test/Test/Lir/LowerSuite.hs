{-# LANGUAGE OverloadedStrings #-}

-- | GRIN-to-Lir golden fixtures.
--
-- The GRIN goldens stop at GRIN and the assembly goldens start at
-- hand-written Lir, which left the lowering itself with no textual
-- assertion: a change to the Lir a construct produces was visible only
-- through the lint, a pretty-printer round-trip, and the behaviour of the
-- compiled program. These fixtures show the Lir.
--
-- A fixture names the GRIN program and the Lir the lowering must produce.
-- The neighbouring @lower@ directory is the wasm data-layout suite, which
-- takes the same GRIN through to wasm and asserts the shape of a global
-- rather than the Lir text.
-- A fixture selects the word size, host, and C argument layout through 'LowerTarget'.
module Test.Lir.LowerSuite (tests) where

import Aihc.Grin (ThunkUpdate (..), analyzePointsTo, enumerateEvalApply, lowerGc, parseProgram, renderParseError, restrictDispatch, separateThunkEntries, toCpsGrin, toCpsGrinWith)
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value (Value)
import Aihc.Lir.Lint (itemDataReferences, renderLintError, unreferencedDataErrors)
import Aihc.Lir.Lower (LowerTarget, ModuleSettings (..), amd64Target, appleArm64Target, lowerModule, posixTarget64, wasip3Target)
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Syntax (Function (..), Item (..), Module (..), Symbol (..))
import Aihc.Yaml (decodeYamlFile)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)

data LowerFixture = LowerFixture
  { fixtureProgram :: !Text,
    fixtureTarget :: !LowerTarget,
    -- | Whether the lowering emits the primitive bounds checks and the
    -- allocation counters.
    fixtureSettings :: !ModuleSettings,
    fixtureExpected :: !Text,
    fixtureCheckDataReferences :: !Bool,
    -- | Whether the program uses the enumerated object model.
    fixtureEnumerated :: !Bool,
    -- | The only function that the expectation shows. Without it, the
    -- expectation shows the full module.
    fixtureFunction :: !(Maybe Text)
  }

tests :: FilePath -> IO TestTree
tests directory = do
  names <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory directory
  pure (testGroup "GRIN lowering fixtures" (map (fixtureTest directory) names))

fixtureTest :: FilePath -> FilePath -> TestTree
fixtureTest directory name = testCase name $ do
  fixture <- either (assertFailure . T.unpack) pure =<< decodeYamlFile parseFixture (directory </> name)
  actual <- either assertFailure pure (lowerFixture fixture)
  -- The whole rendered module is the expectation, so a mismatch prints
  -- something that can be pasted straight back into the fixture.
  if actual == T.stripEnd (fixtureExpected fixture)
    then pure ()
    else
      assertFailure
        ( "lowered Lir mismatch\nexpected:\n"
            <> T.unpack (T.stripEnd (fixtureExpected fixture))
            <> "\nactual:\n"
            <> T.unpack actual
        )

parseFixture :: Value -> D.Decoder LowerFixture
parseFixture =
  D.objectWithExtraKeys $ do
    status <- D.field "status" D.text
    if status == "pass"
      then pure ()
      else fail ("Lir lowering fixtures must have status pass: " <> T.unpack status)
    targetName <- D.fieldOr "target" "posix64" D.text
    target <-
      case targetName :: Text of
        "posix64" -> pure posixTarget64
        "apple-arm64" -> pure appleArm64Target
        "linux-amd64" -> pure amd64Target
        "wasip3" -> pure wasip3Target
        _ -> fail ("Unknown Lir lowering target: " <> T.unpack targetName)
    LowerFixture
      <$> D.field "program" D.text
      <*> pure target
      <*> (ModuleSettings <$> D.fieldOr "check-prim-bounds" False D.bool <*> D.fieldOr "profile-allocations" False D.bool <*> D.fieldOr "ticky" False D.bool <*> D.fieldOr "profile-cost-centres" False D.bool <*> D.fieldOr "info-table-map" False D.bool <*> D.fieldOr "copy-continuations" True D.bool <*> D.fieldOr "inline-force" True D.bool <*> pure False <*> D.fieldOr "heap-eras" False D.bool <*> D.fieldOr "simplify" True D.bool <*> D.fieldOr "fuzz" False D.bool)
      <*> D.field "expected" D.text
      <*> D.fieldOr "check-data-references" False D.bool
      <*> D.fieldOr "enumerated" False D.bool
      <*> D.optionalField "function" D.text

-- | The GRIN pipeline a native target takes, stopping at the Lir text.
lowerFixture :: LowerFixture -> Either String Text
lowerFixture fixture = do
  program <- either (Left . renderParseError) Right (parseProgram (fixtureProgram fixture))
  cps <- either (Left . show) Right ((if fixtureEnumerated fixture then toEnumeratedCpsGrin else toCpsGrin) program)
  lir <- either (Left . show) Right (lowerModule (fixtureTarget fixture) (fixtureSettings fixture) (lowerGc cps))
  case [err | fixtureCheckDataReferences fixture, err <- unreferencedDataErrors (moduleItems lir) (foldMap itemDataReferences (moduleItems lir))] of
    [] -> pure (T.stripEnd (renderModule (maybe lir (onlyFunction lir) (fixtureFunction fixture))))
    errors -> Left ("LIR data validation failed: " <> T.unpack (T.intercalate "\n" (map renderLintError errors)))
  where
    onlyFunction lir name = lir {moduleItems = [item | item@(ItemFunction function) <- moduleItems lir, unSymbol (functionName function) == name]}
    toEnumeratedCpsGrin program =
      let (separate, entries) = separateThunkEntries program
          (enumerated, dispatch) = enumerateEvalApply (analyzePointsTo separate) entries separate
       in toCpsGrinWith (ThunkUpdates (restrictDispatch enumerated dispatch)) enumerated
