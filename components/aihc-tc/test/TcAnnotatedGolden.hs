{-# LANGUAGE OverloadedStrings #-}

-- | Inline annotated golden test infrastructure for the type checker.
--
-- This is intentionally separate from the existing TC golden fixtures. The
-- existing fixtures assert the compact top-level signature summary; these
-- fixtures assert a human-readable source overlay for type-checker output.
module TcAnnotatedGolden
  ( ExpectedStatus (..),
    Outcome (..),
    TcAnnotatedCase (..),
    fixtureRoot,
    loadTcAnnotatedCases,
    checkTcAnnotatedCase,
    evaluateTcAnnotatedCase,
    renderAnnotatedTcResults,
  )
where

import Aihc.Parser
  ( ParserConfig (..),
    defaultConfig,
  )
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Syntax
  ( Extension (ImplicitPrelude),
    LanguageEdition (Haskell2010Edition, Haskell98Edition),
    Module (moduleLanguagePragmas),
    effectiveExtensions,
    headerExtensionSettings,
    headerLanguageEdition,
    importDeclModule,
    moduleImports,
    moduleName,
    parseExtensionName,
    parseLanguageEdition,
  )
import Aihc.Parser.Token (readModuleHeaderPragmas)
import Aihc.Resolve (Builtins, ModuleExports, ModuleSource, ModuleUnit (..), Package (..), PackageId (..), PreparedUnit, ResolveFailure (..), ResolvedModule (..), ResolvedUnit, mkModuleSource, modulesInPackage, resolvedBoots, prepareUnit, prepareUnitWithBoots, preparedBuiltins, preparedOwnExports, resolvePreparedUnit, resolvedModuleKey, resolvedModules, selectResolvedModules)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc
  ( MergeCheck (..),
    TcConfig,
    TcInterface,
    TcWiring (..),
    emptyTcInterface,
    factEnvFromModules,
    factEnvWithBoots,
    mergeTcInterfaces,
    tcModuleDiagnostics,
    tcModuleSuccess,
    typecheckImportedBoots,
    typecheckModuleSccWithFacts,
    typecheckModuleSccWithInterface,
  )
import Aihc.Tc.Error (TcDiagnostic (..), TcSeverity (..))
import Aihc.Tc.Generate.Bind (freeVarsDecl)
import Aihc.Tc.Generate.Pattern (patternBinderNames)
import Aihc.Tc.Monad (TcConfig (tcConfigCoverage, tcConfigWiring), emptyTcEnv, initTcState, runTcM, tcAbortMessage)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Tc.Syntax.FromResolved (fromResolved)
import Aihc.Tc.Types (Entity (..))
import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (when)
import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson.Types (parseEither, withArray, withObject)
import Data.Char (isSpace, toLower)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (dropWhileEnd, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Yaml qualified as Y
import System.Directory (doesDirectoryExist, getCurrentDirectory, listDirectory)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO.Unsafe (unsafePerformIO)
import TcAnnotatedRender (renderAnnotatedTcResults)
import Test.Tc.Wiring (primTcConfig)

data ExpectedStatus
  = StatusPass
  | StatusXPass
  | StatusXFail
  deriving (Eq, Show)

data Outcome
  = OutcomePass
  | OutcomeXFail
  | OutcomeXPass
  | OutcomeFail
  deriving (Eq, Show)

data TcAnnotatedCase = TcAnnotatedCase
  { caseId :: !String,
    caseCategory :: !String,
    casePath :: !FilePath,
    caseExtensions :: ![Extension],
    caseModules :: ![Text],
    -- | The @.hs-boot@ files of the modules. A SOURCE import sees them.
    caseBoots :: ![Text],
    caseTypechecks :: !(Maybe [Bool]),
    caseAnnotated :: !(Maybe [String]),
    casePrimitiveTerms :: !(Map Text (Text, Text, Text)),
    caseRestrictedPrimitiveTerms :: !(Maybe [(Text, Text, Text)]),
    caseDependencies :: !(Maybe (Map Text [Text])),
    -- | The flags of the opt-in warnings that the annotated output shows.
    caseWarnings :: ![Text],
    caseStatus :: !ExpectedStatus,
    caseReason :: !String
  }
  deriving (Eq, Show)

data PrimitiveSupport = PrimitiveSupport
  { supportScopes :: !ModuleExports,
    supportTcInterface :: !TcInterface
  }

fixtureRoot :: FilePath
fixtureRoot = "test/Test/Fixtures/annotated"

testTcConfig :: TcConfig
testTcConfig = (primTcConfig (PackageId "aihc-prim")) {tcConfigCoverage = True}

-- | Load every annotated fixture. The fixture root is resolved relative to the
-- working directory, so running the suite from the wrong directory would
-- otherwise silently produce an empty, always-green test tree. Fail loudly
-- instead.
loadTcAnnotatedCases :: IO [TcAnnotatedCase]
loadTcAnnotatedCases = do
  exists <- doesDirectoryExist fixtureRoot
  if not exists
    then do
      cwd <- getCurrentDirectory
      fail
        ( "TC annotated fixture directory not found: "
            <> fixtureRoot
            <> " (working directory: "
            <> cwd
            <> "). Run the suite from the aihc-tc package root."
        )
    else do
      primitiveSupport `seq` pure ()
      paths <- listFixtureFiles fixtureRoot
      when (null paths) $
        fail ("TC annotated fixture directory is empty: " <> fixtureRoot)
      mapM loadTcAnnotatedCase paths

primitiveSupport :: PrimitiveSupport
primitiveSupport = unsafePerformIO $ do
  primitiveModules <- loadPrimitiveModules
  case preparePrimitiveSupport primitiveModules of
    Left errMsg -> fail errMsg
    Right support -> pure support
{-# NOINLINE primitiveSupport #-}

-- | Load the core Show class only when a fixture imports it. Other fixtures
-- keep their primitive scope and evidence identifiers.
primitiveShowSupport :: PrimitiveSupport
primitiveShowSupport = unsafePerformIO $ do
  modules <- loadPrimitiveModules
  sourceRoot <- findPrimitiveSourceRoot
  let path = sourceRoot </> "GHC/Prim/Show.hs"
  source <- TIO.readFile path
  either fail pure (preparePrimitiveSupport (modules <> [(path, source)]))
{-# NOINLINE primitiveShowSupport #-}

loadPrimitiveModules :: IO [(FilePath, Text)]
loadPrimitiveModules = do
  sourceRoot <- findPrimitiveSourceRoot
  mapM (loadOne sourceRoot) ["GHC/Classes.hs", "GHC/Types.hs", "GHC/Prim.hs", "GHC/Prim/Base.hs", "GHC/Prim/Natural.hs", "GHC/Tuple.hs"]
  where
    loadOne sourceRoot relativePath = do
      let path = sourceRoot </> relativePath
      source <- TIO.readFile path
      pure (path, source)

-- | The primitive modules that the fixtures import. They are test data of
-- this package. The type checker gets the wiring of these modules from
-- "Test.Tc.Wiring". The path is relative to the package root, the same as
-- 'fixtureRoot'.
--
-- The modules hold only the declarations that the tests and the wiring
-- need. If a new fixture needs a primitive that is not there, add it.
findPrimitiveSourceRoot :: IO FilePath
findPrimitiveSourceRoot = do
  exists <- doesDirectoryExist primitiveSourceRoot
  if exists
    then pure primitiveSourceRoot
    else do
      cwd <- getCurrentDirectory
      fail
        ( "TC primitive module directory not found: "
            <> primitiveSourceRoot
            <> " (working directory: "
            <> cwd
            <> "). Run the suite from the aihc-tc package root."
        )

primitiveSourceRoot :: FilePath
primitiveSourceRoot = "test/Test/Fixtures/prim"

loadTcAnnotatedCase :: FilePath -> IO TcAnnotatedCase
loadTcAnnotatedCase path = do
  raw <- Y.decodeFileEither path
  case raw of
    Left err -> fail ("Invalid YAML fixture " <> path <> ": " <> Y.prettyPrintParseException err)
    Right value -> case parseTcAnnotatedFixture path value of
      Left e -> fail e
      Right c -> pure c

parseTcAnnotatedFixture :: FilePath -> Y.Value -> Either String TcAnnotatedCase
parseTcAnnotatedFixture path value = do
  (extNames, modules, boots, annotatedTexts, typechecks, dependencies, primitiveTerms, restrictedPrimitiveTerms, warnings, statusText, reasonText) <-
    parseEither
      ( withObject "tc annotated fixture" $ \obj -> do
          exts <- obj .: "extensions"
          mods <- obj .: "modules" >>= parseModules
          boots <- obj .:? "boots" .!= []
          annotated <- obj .:? "annotated" >>= traverse parseAnnotatedList
          typechecks <- obj .:? "typechecks"
          case typechecks of
            Just results -> do
              when (length results /= length mods) (fail "Supply one type check result for each module.")
              when (annotated /= Nothing) (fail "Use only one of typechecks and annotated.")
            Nothing -> pure ()
          dependencies <- obj .:? "dependencies"
          primitiveTerms <- obj .:? "primitive-terms" .!= Map.empty
          restrictedPrimitiveTerms <- obj .:? "restricted-primitive-terms"
          warnings <- obj .:? "warnings" .!= []
          status <- obj .: "status"
          reason <- obj .:? "reason" .!= ""
          pure (exts, mods, boots, annotated, typechecks, dependencies, primitiveTerms, restrictedPrimitiveTerms, warnings, status, reason)
      )
      value
  exts <- validateExtensions path extNames
  status <- parseStatus path statusText
  let relPath = dropRootPrefix path
      category = categoryFromPath relPath
      reason = trim (T.unpack reasonText)
      annotated = map (trim . T.unpack) <$> annotatedTexts
  pure
    TcAnnotatedCase
      { caseId = relPath,
        caseCategory = category,
        casePath = relPath,
        caseExtensions = exts,
        caseModules = modules,
        caseBoots = boots,
        caseAnnotated = annotated,
        caseTypechecks = typechecks,
        caseDependencies = dependencies,
        casePrimitiveTerms = primitiveTerms,
        caseRestrictedPrimitiveTerms = restrictedPrimitiveTerms,
        caseWarnings = warnings,
        caseStatus = status,
        caseReason = reason
      }

parseModules :: Y.Value -> Y.Parser [Text]
parseModules = withArray "modules" $ \arr ->
  mapM parseModuleEntry (foldr (:) [] arr)
  where
    parseModuleEntry (Y.String t) = pure t
    parseModuleEntry _ = fail "each module must be a string"

parseAnnotatedList :: Y.Value -> Y.Parser [Text]
parseAnnotatedList = withArray "annotated" $ \arr ->
  mapM parseAnnotatedEntry (foldr (:) [] arr)
  where
    parseAnnotatedEntry (Y.String t) = pure t
    parseAnnotatedEntry _ = fail "each annotated entry must be a string"

evaluateTcAnnotatedCase :: TcAnnotatedCase -> IO (Outcome, String)
evaluateTcAnnotatedCase tc = do
  result <- try (evaluate (forceEvaluation (evaluateTcAnnotatedCasePure tc))) :: IO (Either ErrorCall (Outcome, String))
  pure $
    case result of
      Left exception -> classifyPipelineFailure tc ("exception: " <> displayException exception)
      Right outcome -> outcome

forceEvaluation :: (Outcome, String) -> (Outcome, String)
forceEvaluation result@(outcome, details) = outcome `seq` length details `seq` result

evaluateTcAnnotatedCasePure :: TcAnnotatedCase -> (Outcome, String)
evaluateTcAnnotatedCasePure tc =
  case resolveAndCheckTcAnnotatedCase tc of
    Left err -> classifyPipelineFailure tc err
    Right (resolved, checked) ->
      case mapM_ (checkDependencies (map resolvedModuleSyntax resolved)) (caseDependencies tc) of
        Left err -> classifyPipelineFailure tc err
        Right () -> checkResults checked
  where
    checkResults checked
      | Just expected <- caseTypechecks tc =
          let actual = map tcModuleSuccess checked
           in if actual == expected
                then classifySuccess tc []
                else classifyFailure tc ("Expected type check results " <> show expected <> ", got " <> show actual <> ".\n" <> diagnostics checked)
      | Just _ <- caseAnnotated tc = classifySuccess tc (renderAnnotatedTcResults (caseModules tc) (map (hideOptInWarnings (caseWarnings tc)) checked))
      | all tcModuleSuccess checked = classifySuccess tc []
      | otherwise = classifyFailure tc ("Expected successful type checks.\n" <> diagnostics checked)
    diagnostics checked = unlines [show diagnostic | modu <- checked, diagnostic <- tcModuleDiagnostics modu]

-- | The warnings of the @-Wall@ group that most fixtures give, such as a
-- top-level binding with no signature. A fixture shows them only when its
-- @warnings@ field names their flag.
optInWarningFlags :: [Text]
optInWarningFlags = ["incomplete-patterns", "missing-signatures"]

-- | Remove the opt-in warnings that a fixture does not name.
hideOptInWarnings :: [Text] -> TcSyntax.Module -> TcSyntax.Module
hideOptInWarnings shown modu =
  modu {TcSyntax.moduleTcDiagnostics = map (filter keep) (TcSyntax.moduleTcDiagnostics modu)}
  where
    keep diagnostic =
      case diagSeverity diagnostic of
        TcWarning (Just flag) -> flag `notElem` optInWarningFlags || flag `elem` shown
        _ -> True

classifyPipelineFailure :: TcAnnotatedCase -> String -> (Outcome, String)
classifyPipelineFailure tc err
  | Just _ <- caseTypechecks tc = (OutcomeFail, err)
  | otherwise = classifyFailure tc err

-- | Check declaration dependencies from source fixtures.
-- | Check the dependencies that the type checker finds in the resolved
-- modules.
checkDependencies :: [R.Module] -> Map Text [Text] -> Either String ()
checkDependencies modules expected = do
  entries <- case runTcM (emptyTcEnv testTcConfig) initTcState (concat <$> mapM moduleDependencies modules) of
    Left abort -> Left (tcAbortMessage abort)
    Right (result, _) -> Right result
  let actual = Map.restrictKeys (Map.fromListWith (<>) entries) (Map.keysSet expected)
      normalize = fmap Set.fromList
  if normalize actual == normalize expected
    then Right ()
    else Left ("dependency mismatch: expected " <> show expected <> ", got " <> show actual)
  where
    moduleDependencies modu = concat <$> mapM (declarationDependencies (fromMaybe "" (R.moduleName modu))) (TcSyntax.moduleDecls (fromResolved modu))
    declarationDependencies owner decl = do
      references <- freeVarsDecl decl
      let binders = case TcSyntax.peelDeclSourceSpan decl of
            TcSyntax.DeclValue (TcSyntax.FunctionBind name _) -> [name]
            TcSyntax.DeclValue (TcSyntax.PatternBind _ pat _) -> patternBinderNames pat
            _ -> []
      pure [(owner <> "." <> TcSyntax.unqualifiedNameText name, map renderKey (Set.toList references)) | name <- binders]
    renderKey key = case key of
      GlobalTerm _ owner name -> owner <> "." <> name
      _ -> T.pack (show key)

-- | Parse, resolve, and type-check the modules of one case.
checkTcAnnotatedCase :: TcAnnotatedCase -> Either String [TcSyntax.Module]
checkTcAnnotatedCase tc = snd <$> resolveAndCheckTcAnnotatedCase tc

-- | The resolved modules of a case, and the modules that the type checker
-- gives for them.
resolveAndCheckTcAnnotatedCase :: TcAnnotatedCase -> Either String ([ResolvedModule], [TcSyntax.Module])
resolveAndCheckTcAnnotatedCase tc =
  let parsedModules = map parseOne (caseModules tc)
      parsedBoots = map parseOne (caseBoots tc)
   in case (,) <$> sequence parsedModules <*> sequence parsedBoots of
        Left errMsg -> Left ("parse error: " <> errMsg)
        Right (modules, boots) ->
          let support
                | Just "GHC.Prim.Show" `notElem` map (moduleName . fst) modules,
                  any (any ((== "GHC.Prim.Show") . importDeclModule) . moduleImports . fst) modules =
                    primitiveShowSupport
                | otherwise = primitiveSupport
              prepared = prepareUnitWithBoots (supportScopes support) (fixtureUnits boots) (fixtureUnits modules)
           in case resolvePreparedUnit (fixtureBuiltinScope prepared) prepared of
                Right resolvedUnit ->
                  (,) (resolvedModules resolvedUnit) <$> typecheckModuleGraph (fixtureTcConfig tc) (supportTcInterface support) resolvedUnit
                Left failure ->
                  Left ("resolve error: " <> show (failureErrors failure))
  where
    parseOne input =
      parseModuleText (T.unpack (T.takeWhile (/= '\n') input)) (caseExtensions tc) input

-- | Override primitive identities for source fixtures.
fixtureTcConfig :: TcAnnotatedCase -> TcConfig
fixtureTcConfig tc = testTcConfig {tcConfigWiring = wiring}
  where
    defaults = tcConfigWiring testTcConfig
    identity (package, modu, name) = (PackageId package, modu, name)
    wiring =
      defaults
        { tcWiringPrimitiveTerm = \name -> maybe (tcWiringPrimitiveTerm defaults name) identity (Map.lookup name (casePrimitiveTerms tc)),
          tcWiringRestrictedPrimitiveTerms = maybe (tcWiringRestrictedPrimitiveTerms defaults) (Set.fromList . map identity) (caseRestrictedPrimitiveTerms tc)
        }

data ModuleNode = ModuleNode
  { nodeIndex :: !Int,
    nodeModule :: !ResolvedModule,
    nodeDependencies :: ![Int]
  }

-- | Check the modules of a case as the compiler checks a package: each
-- strongly connected component of the import graph is one unit. A SOURCE
-- import is not an edge of the graph, as in GHC. The importer sees the
-- facts of the boot file, and the imports of the boot file are edges.
typecheckModuleGraph :: TcConfig -> TcInterface -> ResolvedUnit -> Either String [TcSyntax.Module]
typecheckModuleGraph config baseInterface resolvedUnit = do
  (checkedModules, _) <- foldl' checkComponent (Right (Map.empty, Map.empty)) components
  traverse (lookupCheckedModule checkedModules) [0 .. length units - 1]
  where
    units = resolvedModules resolvedUnit
    modules = map resolvedModuleSyntax units
    moduleIndices =
      Map.fromList
        [ (name, index)
        | (index, modu) <- zip [0 ..] modules,
          Just name <- [R.moduleName modu]
        ]
    boots =
      Map.fromList
        [ (name, resolvedModuleSyntax boot)
        | boot <- resolvedBoots resolvedUnit,
          Just name <- [R.moduleName (resolvedModuleSyntax boot)]
        ]
    -- The modules that a module or a boot file needs before it: its
    -- normal imports, and the needs of the boot files of its SOURCE
    -- imports.
    importNeeds seen modu =
      concat
        [ case (R.importDeclSourcePragma importDecl, Map.lookup name boots) of
            (Just _, Just boot)
              | name `notElem` seen -> importNeeds (name : seen) boot
              | otherwise -> []
            _ -> maybe [] pure (Map.lookup name moduleIndices)
        | importDecl <- R.moduleImports modu,
          let name = R.importDeclModule importDecl
        ]
    nodes =
      [ let dependencies = importNeeds [] modu
         in (ModuleNode index unit dependencies, index, dependencies)
      | (index, unit, modu) <- zip3 [0 ..] units modules
      ]
    components = stronglyConnComp nodes
    origin index = (fromMaybe "Main" (R.moduleName (modules !! index)), fixturePackageId)
    checkComponent stateResult component = do
      (checkedByIndex, interfacesByIndex) <- stateResult
      let componentNodes = flattenComponent component
          -- Each module checked before this component. Its facts are the
          -- facts of its component. The extra facts also have all facts,
          -- as in a check with one interface: a fixture can declare a
          -- module that the wiring names, for example GHC.Num.
          facts =
            factEnvFromModules
              (Map.fromList [(origin index, interface) | (index, interface) <- Map.toList interfacesByIndex])
              (mergeTcInterfaces CheckMergedFacts (baseInterface : Map.elems (Map.fromList [(origin index, interface) | (index, interface) <- Map.toList interfacesByIndex])))
          selected = selectResolvedModules (map (resolvedModuleKey . nodeModule) componentNodes) resolvedUnit
          withBoots = factEnvWithBoots (snd (typecheckImportedBoots config facts selected)) facts
          (checked, checkedInterface) = typecheckModuleSccWithFacts config withBoots selected
          checkedByIndex' = foldl' (\acc (node, modu) -> Map.insert (nodeIndex node) modu acc) checkedByIndex (zip componentNodes checked)
          interfacesByIndex' = foldl' (\acc node -> Map.insert (nodeIndex node) checkedInterface acc) interfacesByIndex componentNodes
      pure (checkedByIndex', interfacesByIndex')
    fixturePackageId = packageId fixturePackage

flattenComponent :: SCC ModuleNode -> [ModuleNode]
flattenComponent component =
  case component of
    AcyclicSCC node -> [node]
    CyclicSCC nodes -> nodes

lookupCheckedModule :: Map Int TcSyntax.Module -> Int -> Either String TcSyntax.Module
lookupCheckedModule checked index =
  maybe (Left ("module graph result is missing: " <> show index)) Right (Map.lookup index checked)

preparePrimitiveSupport :: [(FilePath, Text)] -> Either String PrimitiveSupport
preparePrimitiveSupport primitiveModules =
  case mapM (uncurry parsePrimitiveModule) primitiveModules of
    Left errMsg -> Left ("parse error: " <> errMsg)
    Right modules ->
      let packageModules = modulesInPackage primitivePackage (map withPragmaExtensions modules)
          prepared = prepareUnit mempty packageModules
          exports = preparedOwnExports prepared
          builtinScope = preparedBuiltins primitivePackage ["GHC.Prim", "GHC.Types"] prepared
       in case resolvePreparedUnit builtinScope prepared of
            Right resolvedUnit ->
              let (primitiveTcResults, tcInterface) = typecheckModuleSccWithInterface testTcConfig emptyTcInterface resolvedUnit
               in if all tcModuleSuccess primitiveTcResults
                    then
                      Right
                        PrimitiveSupport
                          { supportScopes = exports,
                            supportTcInterface = tcInterface
                          }
                    else Left ("typecheck error: " <> unlines [show d | r <- primitiveTcResults, d <- tcModuleDiagnostics r])
            Left failure -> Left ("resolve error: " <> show (failureErrors failure))

-- | The fixture modules as the pipeline takes them: each with the extension
-- set its own pragmas ask for, since a fixture has no cabal file to fold in.
fixtureUnits :: [(Module, ModuleSource)] -> [ModuleUnit]
fixtureUnits = modulesInPackage fixturePackage . map withPragmaExtensions

withPragmaExtensions :: (Module, ModuleSource) -> (Module, ModuleSource, [Extension])
withPragmaExtensions (modu, source) =
  (modu, source, effectiveExtensions fixtureLanguageEdition (moduleLanguagePragmas modu))

-- | Fixtures have no cabal file. They compile under one language edition,
-- with whatever their own pragmas add to it.
fixtureLanguageEdition :: LanguageEdition
fixtureLanguageEdition = Haskell2010Edition

primitivePackage :: Package
primitivePackage = Package "aihc-prim" (PackageId "aihc-prim")

fixturePackage :: Package
fixturePackage = Package "" (PackageId "")

fixtureBuiltinScope :: PreparedUnit -> Builtins
fixtureBuiltinScope =
  preparedBuiltins fixturePackage builtinFunctionModules
  where
    builtinFunctionModules = ["Control.Arrow", "Data.Either", "GHC.IsList", "GHC.Base", "GHC.Classes", "GHC.Num", "GHC.Prim", "GHC.Prim.String", "GHC.Real", "GHC.OverloadedLabels", "GHC.Records", "GHC.Types"]

parsePrimitiveModule :: FilePath -> Text -> Either String (Module, ModuleSource)
parsePrimitiveModule sourceName input =
  parseModuleText sourceName (primitiveExtensions input) input

parseModuleText :: FilePath -> [Extension] -> Text -> Either String (Module, ModuleSource)
parseModuleText sourceName extensions input =
  let config =
        defaultConfig
          { parserSourceName = sourceName,
            parserExtensions = extensions
          }
      (errs, ast) = parseModule config input
   in if null errs
        then Right (ast, mkModuleSource config input)
        else Left (show errs)

primitiveExtensions :: Text -> [Extension]
primitiveExtensions source =
  filter (/= ImplicitPrelude) (effectiveExtensions language (headerExtensionSettings header))
  where
    header = readModuleHeaderPragmas source
    defaultLanguage = fromMaybe Haskell98Edition (parseLanguageEdition "GHC2021")
    language = fromMaybe defaultLanguage (headerLanguageEdition header)

classifySuccess :: TcAnnotatedCase -> [String] -> (Outcome, String)
classifySuccess tc actual =
  let expected = caseAnnotated tc
      outputMatches = maybe True ((== map trim actual) . map trim) expected
   in case caseStatus tc of
        StatusPass
          | outputMatches -> (OutcomePass, "")
          | otherwise ->
              ( OutcomeFail,
                "annotated output mismatch\nexpected:\n"
                  <> unlines (fromMaybe [] expected)
                  <> "\nactual:\n"
                  <> unlines actual
              )
        StatusXFail
          | outputMatches -> (OutcomeXPass, "known bug still passes unexpectedly")
          | otherwise -> (OutcomeXFail, "")
        StatusXPass
          | outputMatches -> (OutcomeXPass, "known bug still passes unexpectedly")
          | otherwise -> (OutcomeFail, "expected xpass output match")

classifyFailure :: TcAnnotatedCase -> String -> (Outcome, String)
classifyFailure tc errDetails =
  case caseStatus tc of
    StatusPass -> (OutcomeFail, "expected success, got error: " <> errDetails)
    StatusXFail -> (OutcomeXFail, "")
    StatusXPass -> (OutcomeFail, "expected xpass, got error: " <> errDetails)

listFixtureFiles :: FilePath -> IO [FilePath]
listFixtureFiles dir = do
  entries <- sort <$> listDirectory dir
  concat
    <$> mapM
      ( \entry -> do
          let path = dir </> entry
          isDir <- doesDirectoryExist path
          if isDir
            then listFixtureFiles path
            else
              if takeExtension path `elem` [".yaml", ".yml"]
                then pure [path]
                else pure []
      )
      entries

validateExtensions :: FilePath -> [Text] -> Either String [Extension]
validateExtensions path = traverse parseOne
  where
    parseOne raw =
      case parseExtensionName raw of
        Just ext -> Right ext
        Nothing -> Left ("Unknown extension " <> show raw <> " in " <> path)

parseStatus :: FilePath -> Text -> Either String ExpectedStatus
parseStatus path raw =
  case map toLower (trim (T.unpack raw)) of
    "pass" -> Right StatusPass
    "xpass" -> Right StatusXPass
    "xfail" -> Right StatusXFail
    _ -> Left ("Invalid status in " <> path <> ": " <> T.unpack raw)

dropRootPrefix :: FilePath -> FilePath
dropRootPrefix path =
  maybe path T.unpack (T.stripPrefix (T.pack (fixtureRoot <> "/")) (T.pack path))

categoryFromPath :: FilePath -> String
categoryFromPath path =
  case takeDirectory path of
    "." -> "annotated"
    dir -> dir

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace
