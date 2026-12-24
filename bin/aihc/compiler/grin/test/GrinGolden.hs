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
import Aihc.Fc (DesugarConfig, FcDesugarResult (..), desugarModuleFc, moduleDesugarConfig)
import Aihc.Fc qualified as Fc
import Aihc.Grin (lintProgram, lowerProgram, prettyProgram)
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Native (OptimizationLevel, parseOptimizationLevel)
import Aihc.Parser (ParserConfig (..), defaultConfig)
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Syntax
  ( Extension (ImplicitPrelude),
    LanguageEdition (Haskell2010Edition, Haskell98Edition),
    Module,
    effectiveExtensions,
    headerExtensionSettings,
    headerLanguageEdition,
    parseExtensionName,
    parseLanguageEdition,
  )
import Aihc.Parser.Token (readModuleHeaderPragmas)
import Aihc.Prim.Wiring (primTcConfig, primTcWiring)
import Aihc.Resolve (Builtins, ModuleExports, ModuleSource, Package (..), PackageId (..), PreparedUnit, ResolveFailure (..), ResolvedModule (..), mkModuleSource, modulesInPackage, prepareUnit, preparedBuiltins, preparedOwnExports, resolvePreparedUnit, resolvedModules)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc
  ( MergeCheck (..),
    TcInterface,
    TcKinds,
    TcWiring,
    emptyTcInterface,
    mergeTcInterfaces,
    mkTcKinds,
    tcModuleBindings,
    tcModuleDiagnostics,
    tcModuleSuccess,
    typecheckModuleSccWithInterface,
    typecheckModulesWithInterface,
  )
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Testing.Extensions (fixtureExtensions)
import Aihc.Yaml (readYamlFile)
import Data.Bifunctor (first)
import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import System.Directory (doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (makeRelative, takeDirectory, takeExtension, (</>))
import System.IO.Unsafe (unsafePerformIO)

data ExpectedStatus = StatusPass | StatusFail | StatusXPass | StatusXFail
  deriving (Eq, Show)

data Outcome = OutcomePass | OutcomeXFail | OutcomeXPass | OutcomeFail
  deriving (Eq, Show)

data GrinCase = GrinCase
  { caseId :: !String,
    caseExtensions :: ![Extension],
    caseModules :: ![Text],
    -- | The optimization level whose System FC passes run before the
    -- lowering. Without a level, no pass runs, and the lowering gets the
    -- program of the desugarer.
    caseLevel :: !(Maybe OptimizationLevel),
    caseExpected :: !String,
    caseStatus :: !ExpectedStatus
  }
  deriving (Eq, Show)

data PrimitiveSupport = PrimitiveSupport
  { supportScopes :: !ModuleExports,
    supportTcInterface :: !TcInterface
  }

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
  lowered <- traverse (lowerProgram (PackageId "aihc-prim")) programs
  case concatMap lintProgram lowered of
    [] -> pure (trim (unlines (map (renderString . layoutPretty defaultLayoutOptions . prettyProgram) lowered)))
    errors -> Left ("GRIN lint error: " <> show errors)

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
  modules <- traverse (parseFixtureModule extensions) sources
  let fixtureModules = modulesInPackage fixturePackage (map withPragmaExtensions modules)
      prepared = prepareUnit (supportScopes primitiveSupport) fixtureModules
      fixtureExports = preparedOwnExports prepared
  resolved <-
    case resolvePreparedUnit (fixtureBuiltinScope prepared) prepared of
      Right result -> Right result
      Left failure -> Left ("resolve error: " <> show (failureErrors failure))
  let (fixtureTcResults, tcInterface) =
        typecheckModulesWithInterface
          (primTcConfig (PackageId "aihc-prim"))
          (supportTcInterface primitiveSupport)
          resolved
  if not (all tcModuleSuccess fixtureTcResults)
    then Left ("typecheck error: " <> unlines [show diagnostic | result <- fixtureTcResults, diagnostic <- tcModuleDiagnostics result])
    else do
      let availableInterface = mergeTcInterfaces CheckMergedFacts [supportTcInterface primitiveSupport, tcInterface]
          fixtureBindings = concatMap (tcModuleBindings fixtureWiring) fixtureTcResults
          fixtureResults =
            map
              (\checked -> desugarModuleFc (desugarConfig fixturePackage fixtureExports checked) fixtureBindings availableInterface checked)
              fixtureTcResults
      if not (all dsSuccess fixtureResults)
        then Left (unlines (concatMap dsErrors fixtureResults))
        else do
          let fixturePrograms = map dsProgram fixtureResults
          case concatMap (Fc.lintProgram (PackageId "aihc-prim")) fixturePrograms of
            [] -> Right fixturePrograms
            errors -> Left (unlines ["System FC lint error: " <> show errorValue | errorValue <- errors])

parseFixtureModule :: [Extension] -> Text -> Either String (Module, ModuleSource)
parseFixtureModule extensions input =
  parseModuleText (T.unpack (T.takeWhile (/= '\n') input)) extensions input

primitiveSupport :: PrimitiveSupport
primitiveSupport = unsafePerformIO $ do
  modules <- loadPrimitiveModules
  case preparePrimitiveSupport modules of
    Left problem -> fail problem
    Right support -> pure support
{-# NOINLINE primitiveSupport #-}

loadPrimitiveModules :: IO [(FilePath, Text)]
loadPrimitiveModules = do
  sourceRoot <- findPrimitiveSourceRoot
  traverse (loadOne sourceRoot) primitiveModulePaths
  where
    loadOne sourceRoot relativePath = do
      let path = sourceRoot </> relativePath
      source <- TIO.readFile path
      pure (path, source)

-- | Prefer the configured source root over walking up from the working
-- directory, the way FcGolden does: tests that compile a program change the
-- process working directory while other tests are running, so the walk finds
-- nothing if it happens to run then.
findPrimitiveSourceRoot :: IO FilePath
findPrimitiveSourceRoot = do
  configuredRoot <- lookupEnv "AIHC_PRIM_SRC"
  case configuredRoot of
    Just root -> requireModules (root </> "src")
    Nothing -> getCurrentDirectory >>= findUp
  where
    requireModules candidate = do
      exists <- and <$> traverse (doesFileExist . (candidate </>)) primitiveModulePaths
      if exists
        then pure candidate
        else fail "Cannot find the aihc-prim source modules."
    findUp directory = do
      let candidate = directory </> "core-libs" </> "aihc-prim" </> "src"
      exists <- and <$> traverse (doesFileExist . (candidate </>)) primitiveModulePaths
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          if parent == directory
            then fail "Cannot find the aihc-prim source modules."
            else findUp parent

-- | "GHC.Prim" and the modules that it imports, directly or through other
-- modules. "GHC.Prim" imports "GHC.Prim.Exception" for 'compactAdd#'.
primitiveModulePaths :: [FilePath]
primitiveModulePaths =
  [ "GHC/Types.hs",
    "GHC/Prim.hs",
    "Aihc/Prim/IO.hs",
    "GHC/Tuple.hs",
    "GHC/CString.hs",
    "GHC/Classes.hs",
    "GHC/Prim/Base.hs",
    "GHC/Prim/IO.hs",
    "GHC/Prim/Integer.hs",
    "GHC/Prim/Natural.hs",
    "GHC/Prim/Panic.hs",
    "GHC/Prim/Show.hs",
    "GHC/Prim/String.hs",
    "Data/Proxy.hs",
    "Data/Type/Bool.hs",
    "Data/Type/Equality.hs",
    "Data/Typeable/Internal.hs",
    "GHC/Internal/Exception/Context.hs",
    "GHC/Internal/Exception/Type.hs",
    "GHC/Magic/Dict.hs",
    "GHC/Prim/Exception.hs",
    "Type/Reflection/Internal.hs"
  ]

preparePrimitiveSupport :: [(FilePath, Text)] -> Either String PrimitiveSupport
preparePrimitiveSupport sources = do
  modules <- traverse (uncurry parsePrimitiveModule) sources
  let packageModules = modulesInPackage primitivePackage (map withPragmaExtensions modules)
      prepared = prepareUnit mempty packageModules
      exports = preparedOwnExports prepared
      builtinScope = preparedBuiltins primitivePackage ["GHC.Prim", "GHC.Types"] prepared
  resolved <-
    case resolvePreparedUnit builtinScope prepared of
      Right result -> Right result
      Left failure -> Left ("resolve error: " <> show (failureErrors failure))
  let primitiveAsts = resolvedModules resolved
      (primitiveTcResults, tcInterface) =
        typecheckModuleSccWithInterface
          (primTcConfig (PackageId "aihc-prim"))
          emptyTcInterface
          resolved
  if not (all tcModuleSuccess primitiveTcResults)
    then
      Left
        ( "typecheck error: "
            <> unlines
              [ show (R.moduleName ast) <> ": " <> show diagnostic
              | (ast, result) <- zip (map resolvedModuleSyntax primitiveAsts) primitiveTcResults,
                diagnostic <- tcModuleDiagnostics result
              ]
        )
    else do
      let primitiveBindings = concatMap (tcModuleBindings fixtureWiring) primitiveTcResults
          primitiveResults =
            map
              (\checked -> desugarModuleFc (desugarConfig primitivePackage exports checked) primitiveBindings tcInterface checked)
              primitiveTcResults
      if all dsSuccess primitiveResults
        then
          Right
            PrimitiveSupport
              { supportScopes = exports,
                supportTcInterface = tcInterface
              }
        else Left (unlines (concatMap dsErrors primitiveResults))

-- | A fixture module as the pipeline takes it: a fixture has no cabal file,
-- so its own pragmas decide its extensions.
withPragmaExtensions :: (Module, ModuleSource) -> (Module, ModuleSource, [Extension])
withPragmaExtensions (modu, source) = (modu, source, fixtureExtensions fixtureLanguageEdition modu)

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
    builtinFunctionModules = ["GHC.IsList", "GHC.Base", "GHC.Classes", "GHC.Num", "GHC.Prim", "GHC.Prim.Enum", "GHC.Prim.MonadFail", "GHC.Prim.MonadFix", "GHC.Types"]

-- | The kind vocabulary of the fixture compiler.
fixtureWiring :: TcWiring
fixtureWiring = primTcWiring (PackageId "aihc-prim")

fixtureKinds :: TcKinds
fixtureKinds = mkTcKinds fixtureWiring

desugarConfig :: Package -> ModuleExports -> TcSyntax.Module -> DesugarConfig
desugarConfig package exports modu =
  moduleDesugarConfig fixtureKinds (PackageId "aihc-prim") package (fromMaybe "Main" (TcSyntax.moduleName modu)) exports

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
      (errors, ast) = parseModule config input
   in if null errors then Right (ast, mkModuleSource config input) else Left (show errors)

primitiveExtensions :: Text -> [Extension]
primitiveExtensions source =
  filter (/= ImplicitPrelude) (effectiveExtensions language (headerExtensionSettings header))
  where
    header = readModuleHeaderPragmas source
    defaultLanguage = fromMaybe Haskell98Edition (parseLanguageEdition "GHC2021")
    language = fromMaybe defaultLanguage (headerLanguageEdition header)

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
  extensions <- traverse parseExtension extensionNames
  status <- parseStatus statusText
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
  where
    parseExtension name = maybe (Left ("Unknown extension in " <> path <> ": " <> T.unpack name)) Right (parseExtensionName name)

parseStatus :: Text -> Either String ExpectedStatus
parseStatus value =
  case T.toLower value of
    "pass" -> Right StatusPass
    "fail" -> Right StatusFail
    "xpass" -> Right StatusXPass
    "xfail" -> Right StatusXFail
    _ -> Left ("Invalid GRIN fixture status: " <> T.unpack value)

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

listFixtureFiles :: FilePath -> IO [FilePath]
listFixtureFiles directory = do
  entries <- sort <$> listDirectory directory
  concat <$> traverse select entries
  where
    select entry = do
      let path = directory </> entry
      isDirectory <- doesDirectoryExist path
      if isDirectory
        then listFixtureFiles path
        else pure [path | map toLower (takeExtension path) `elem` [".yaml", ".yml"]]

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace
