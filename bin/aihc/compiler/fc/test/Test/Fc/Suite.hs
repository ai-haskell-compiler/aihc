{-# LANGUAGE OverloadedStrings #-}

-- | Fixture tests for System FC text.
module Test.Fc.Suite
  ( fcFixtureTests,
    fcGoldenTests,
    fcInterfaceTests,
    fcLintTests,
    fcPruneTests,
  )
where

import Aihc.Fc (Decl (..), LintError (..), Name (..), Program (..), ValDecl (..), Vis (..), decodeProgram, defaultInterfacePolicy, encodeProgram, lintProgram, loadScopeClosure, moduleInterface, parseProgram, pruneProgram, renderParseError, renderProgram, storeModuleLoader, writeProgramFile)
import Aihc.Resolve (PackageId (..))
import Control.Exception (IOException, try)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isSpace)
import Data.List (dropWhileEnd, isInfixOf, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FcGolden (FcCase (..), Outcome (..), evaluateFcCase, loadFcCases)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, listDirectory, makeAbsolute, removeDirectoryRecursive)
import System.FilePath (takeExtension, takeFileName, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | The identity of the primitive package that the lint fixtures use.
primPackage :: PackageId
primPackage = PackageId "aihc-prim"

fixtureRoot :: FilePath
fixtureRoot = "compiler/fc/test/Test/Fixtures/fc"

fcFixtureTests :: IO TestTree
fcFixtureTests = do
  files <- listFcFiles fixtureRoot
  failures <- listFcFiles "compiler/fc/test/Test/Fixtures/fc-parse-fail"
  pure (testGroup "SystemFC fixtures" (map fixtureTest files <> map parseFailureFixtureTest failures))

parseFailureFixtureTest :: FilePath -> TestTree
parseFailureFixtureTest path = testCase path $ do
  source <- TIO.readFile path
  case parseProgram source of
    Left _ -> pure ()
    Right _ -> assertFailure (path <> ": parser accepted an invalid expression")

fixtureTest :: FilePath -> TestTree
fixtureTest path = testCase path $ do
  source <- TIO.readFile path
  case parseProgram source of
    Left parseError -> assertFailure (renderParseError parseError)
    Right program ->
      let printed = renderProgram program
       in case parseProgram printed of
            Left reprintError -> assertFailure ("reprint parse failed: " <> renderParseError reprintError)
            Right reprinted -> do
              assertEqual "parse then pretty then parse" program reprinted
              assertEqual "binary round trip" (Right program) (decodeProgram (BL.toStrict (encodeProgram program)))
              assertEqual "pretty matches fixture" (normalize source) (normalize printed)

-- | What the optimizer interface of a module offers.
--
-- A module defines the info table of a constructor it keeps private for
-- itself alone, so a body that names such a constructor must stay in the
-- module: a copy of it in a consumer would name a symbol that no object
-- has. Nothing in the goldens can show this, because a fixture module
-- there keeps no constructor private.
fcInterfaceTests :: TestTree
fcInterfaceTests =
  testGroup
    "SystemFC interface"
    [ testCase "a body that names a private constructor is not offered" $
        assertOffers ["public"] privateConstructorProgram
    ]
  where
    assertOffers expected source =
      case parseProgram source of
        Left parseError -> assertFailure (renderParseError parseError)
        Right program ->
          assertEqual
            "offered values"
            expected
            (sort [nameText (valName declaration) | DeclVal declaration <- programDecls (moduleInterface primPackage defaultInterfacePolicy program)])

-- | A module with one public constructor and one private constructor,
-- and one public function that names each of them.
privateConstructorProgram :: Text
privateConstructorProgram =
  T.unlines
    [ "scope 1 = \"\" Test",
      "scope 2 = \"aihc-prim\" GHC.Types",
      "",
      "pub type 1.tBox :: 2.tType {",
      "  pub 1.cShown :: tBox;",
      "  1.cHidden :: tBox",
      "}",
      "",
      "pub val 1.vpublic :: ∀(a : 2.tType). a 2.→ tBox",
      "  = Λ(a : 2.tType). λ(x : a).",
      "    cShown",
      "",
      "pub val 1.vprivate :: ∀(a : 2.tType). a 2.→ tBox",
      "  = Λ(a : 2.tType). λ(x : a).",
      "    cHidden"
    ]

-- | What a prune keeps of a type.
--
-- The position of a constructor in its type is its index for
-- @dataToTag#@, and a pass can fold that index to a literal before the
-- prune. Thus the prune must not change the position of a kept
-- constructor.
fcPruneTests :: TestTree
fcPruneTests =
  testGroup
    "SystemFC prune"
    [ testCase "a kept constructor keeps its position in the type" $
        case parseProgram pruneSource of
          Left parseError -> assertFailure (renderParseError parseError)
          Right program ->
            let roots = [valName declaration | DeclVal declaration <- programDecls program, valVis declaration == Pub]
             in assertEqual "pruned program" (normalize prunedSource) (normalize (renderProgram (pruneProgram roots program)))
    ]
  where
    pruneSource = T.unlines (header <> ["  1.cFirst :: tMode;", "  1.cSecond :: tMode;", "  1.cThird :: tMode;", "  1.cFourth :: tMode", "}"] <> body)
    prunedSource = T.unlines (header <> ["  1.cFirst :: tMode;", "  1.cSecond :: tMode;", "  1.cThird :: tMode", "}"] <> body)
    header =
      [ "scope 1 = \"\" Test",
        "scope 2 = \"aihc-prim\" GHC.Types",
        "",
        "type 1.tMode :: 2.tType {"
      ]
    body =
      [ "",
        "pub val 1.vthird :: tMode",
        "  = cThird"
      ]

normalize :: Text -> Text
normalize = T.pack . trim . T.unpack
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

lintRoot :: FilePath
lintRoot = "compiler/fc/test/Test/Fixtures/fc-lint"

fcLintTests :: IO TestTree
fcLintTests = do
  root <- makeAbsolute lintRoot
  pass <- lintFileTests "pass" True (root </> "pass")
  failCases <- lintFileTests "fail" False (root </> "fail")
  mutual <- mutualLintTests (root </> "mutual")
  pruned <- prunedLintTests (root </> "prune")
  pure (testGroup "SystemFC lint" [pass, failCases, mutual, pruned])

-- | Each program must pass the lint after a prune to its public values.
prunedLintTests :: FilePath -> IO TestTree
prunedLintTests dir = do
  files <- listFcFiles dir
  pure (testGroup "prune" (map prunedLintTest files))

prunedLintTest :: FilePath -> TestTree
prunedLintTest path = testCase path $ do
  program <- loadFcProgram path
  let roots = [valName declaration | DeclVal declaration <- programDecls program, valVis declaration == Pub]
  assertEqual (path <> " lint errors after the prune") [] (lintProgram primPackage (pruneProgram roots program))

lintFileTests :: String -> Bool -> FilePath -> IO TestTree
lintFileTests label expectPass dir = do
  files <- listFcFiles dir
  pure (testGroup label (map (lintFileTest expectPass) files))

lintFileTest :: Bool -> FilePath -> TestTree
lintFileTest expectPass path = testCase path $ do
  program <- loadFcProgram path
  let errors = lintProgram primPackage program
  if expectPass
    then assertEqual (path <> " lint errors") [] errors
    else assertBool (path <> " expected lint errors") (matchesFail path errors)

mutualLintTests :: FilePath -> IO TestTree
mutualLintTests dir = do
  files <- listFcFiles dir
  pure
    ( testGroup
        "mutual"
        [ testCase "each file passes lint" $ do
            programs <- mapM loadFcProgram files
            mapM_
              (assertEqual "single-file lint errors" [] . lintProgram primPackage)
              programs,
          scopeLoaderTest dir
        ]
    )

scopeLoaderTest :: FilePath -> TestTree
scopeLoaderTest fixtureDirectory = testCase "loadScopeClosure loads a scoped module from the store" $ do
  tmp <- getTemporaryDirectory
  let store = tmp </> "aihc-fc-lint-scope"
      typesDir = store </> "aihc-prim" </> "GHC" </> "Types"
      primDir = store </> "aihc-prim" </> "GHC" </> "Prim"
  ignoreMissing (removeDirectoryRecursive store)
  createDirectoryIfMissing True typesDir
  createDirectoryIfMissing True primDir
  seed <- loadFcProgram (fixtureDirectory </> "GHC.Types.fc")
  writeProgramFile (typesDir </> "core.fc") seed
  writeProgramFile (primDir </> "core.fc") =<< loadFcProgram (fixtureDirectory </> "GHC.Prim.fc")
  loaded <- loadScopeClosure (storeModuleLoader store) [seed]
  ignoreMissing (removeDirectoryRecursive store)
  assertEqual "loaded module count" 2 (length loaded)
  assertEqual "seed lint errors" [] (lintProgram primPackage seed)

ignoreMissing :: IO () -> IO ()
ignoreMissing action = do
  result <- try action :: IO (Either IOException ())
  case result of
    Left _ -> pure ()
    Right () -> pure ()

matchesFail :: FilePath -> [LintError] -> Bool
matchesFail path errors =
  case failClass (takeFileName path) of
    Just check -> any check errors
    Nothing -> not (null errors)

failClass :: FilePath -> Maybe (LintError -> Bool)
failClass name
  | "unbound" `isInfixOf` name = Just isUnboundName
  | "app-mismatch" `isInfixOf` name = Just isTypeMismatch
  | "case-result" `isInfixOf` name = Just isTypeMismatch
  | "tyapp-kind" `isInfixOf` name = Just isKindMismatch
  | "cast-source" `isInfixOf` name = Just isTypeMismatch
  | "shadowed" `isInfixOf` name = Just isShadowedBinder
  | "unused-import" `isInfixOf` name = Just isUnusedImport
  | "lit-alt-lifted" `isInfixOf` name = Just isLintFailure
  | "lit-alt" `isInfixOf` name = Just isTypeMismatch
  | "tycon-co-arity" `isInfixOf` name = Just isLintFailure
  | "representation-polymorphic-binder" `isInfixOf` name = Just isRepresentationPolymorphicBinder
  | "unevaluated-strict-field" `isInfixOf` name = Just isUnevaluatedStrictField
  | "exists-pack-payload" `isInfixOf` name = Just isTypeMismatch
  | "exists-unpack-escape" `isInfixOf` name = Just isLintFailure
  | "exists-unpack-unlifted" `isInfixOf` name = Just isLintFailure
  | otherwise = Nothing

isUnevaluatedStrictField :: LintError -> Bool
isUnevaluatedStrictField UnevaluatedStrictField {} = True
isUnevaluatedStrictField _ = False

isRepresentationPolymorphicBinder :: LintError -> Bool
isRepresentationPolymorphicBinder RepresentationPolymorphicBinder {} = True
isRepresentationPolymorphicBinder _ = False

isUnboundName :: LintError -> Bool
isUnboundName UnboundName {} = True
isUnboundName _ = False

isTypeMismatch :: LintError -> Bool
isTypeMismatch TypeMismatch {} = True
isTypeMismatch _ = False

isKindMismatch :: LintError -> Bool
isKindMismatch KindMismatch {} = True
isKindMismatch _ = False

isShadowedBinder :: LintError -> Bool
isShadowedBinder ShadowedBinder {} = True
isShadowedBinder _ = False

isUnusedImport :: LintError -> Bool
isUnusedImport UnusedImport {} = True
isUnusedImport _ = False

isLintFailure :: LintError -> Bool
isLintFailure LintFailure {} = True
isLintFailure _ = False

listFcFiles :: FilePath -> IO [FilePath]
listFcFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory dir
      pure [dir </> name | name <- names, takeExtension name == ".fc"]

loadFcProgram :: FilePath -> IO Program
loadFcProgram path = do
  source <- TIO.readFile path
  case parseProgram source of
    Left parseError -> assertFailure (path <> ": " <> renderParseError parseError)
    Right program -> pure program

fcGoldenTests :: IO TestTree
fcGoldenTests = testGroup "SystemFC goldens" . map mkGolden <$> loadFcCases

mkGolden :: FcCase -> TestTree
mkGolden tc = testCase (caseId tc) $ do
  let (outcome, details) = evaluateFcCase tc
  case outcome of
    OutcomePass -> pure ()
    OutcomeXFail -> pure ()
    OutcomeXPass -> assertFailure ("unexpected pass (xpass): " <> details)
    OutcomeFail -> assertFailure details
