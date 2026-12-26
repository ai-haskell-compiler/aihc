{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Shared source-to-runtime evaluation fixtures.
module Aihc.Testing.EvalFixture
  ( Outcome (..),
    EvalCase (..),
    EvalEnvironment,
    EvaluationFailure (..),
    ProgramEvaluator,
    evalFixtureRoot,
    evalBindingName,
    loadEvalCases,
    loadEvalEnvironment,
    evalEnvironmentProgram,
    evaluateEvalCase,
    packageSourceRoot,
    posixWidthModuleDirectory,
  )
where

import Aihc.Capi (CapiWrapper, interfaceCapiWrappers, renderCapiStub)
import Aihc.Cli.CapiStub (CapiStubOptions (..), capiStubArguments, noCapiStubOptions)
import Aihc.Cli.CompilerHeaders (ensureCompilerHeaders)
import Aihc.Fc qualified as Fc
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Native (NativeTarget (AppleArm64), OptimizationLevel (O2), backendCompiler, hostNativeTarget)
import Aihc.Parser
  ( ParseResult (..),
    ParserConfig (..),
    defaultConfig,
  )
import Aihc.Parser.Flat (parseExpr, parseModule)
import Aihc.Parser.Syntax
  ( noSourceSpan, Decl (..),
    Expr,
    Extension (ImplicitPrelude, MagicHash),
    ImportDecl (..),
    LanguageEdition (Haskell2010Edition),
    Match (..),
    MatchHeadForm (..),
    Module (..),
    ModuleHead (..),
    NameType (..),
    Rhs (..),
    ValueDecl (..),
    mkUnqualifiedName,
    parseExtensionName,
  )
import Aihc.Parser.Syntax qualified as Surface
import Aihc.Prim.Wiring (primTcConfig, primTcWiring)
import Aihc.Resolve
  ( Builtins,
    Located (..),
    ModuleExports,
    ModuleSource,
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    PreparedUnit,
    ResolveError (..),
    ResolveFailure (..),
    ResolvedModule (..),
    ResolvedUnit,
    SourceLocation (..),
    collectModuleExports,
    exportedLocalNames,
    mkModuleSource,
    noModuleSource,
    prepareUnit,
    preparedBuiltins,
    preparedOwnExports,
    resolvePreparedUnit,
    resolvedModuleKey,
    resolvedModules,
    selectResolvedModules,
    unnamedPackage,
  )
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc (MergeCheck (..), TcBindingResult, TcConfig, TcDiagnostic (..), TcErrorKind (..), TcSeverity (..), TcInterface (..), TcKinds, TcWiring, emptyTcInterface, mergeTcInterfaces, mkTcKinds, renderFunDepNames, renderPred, renderTcType, tcInterfaceTerms, tcModuleBindings, tcModuleDiagnostics, tcModuleSuccess, typecheckModuleSccWithInterface, typecheckModulesWithInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Testing.Extensions (fixtureExtensions)
import Aihc.Yaml (readYamlFile)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (filterM, forM, unless, void, when)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isSpace, toLower)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (dropWhileEnd, intercalate, nub, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Directory (doesDirectoryExist, getCurrentDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (makeRelative, takeDirectory, takeExtension, (</>))
import System.IO (Handle, hClose, stdout)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory, withSystemTempFile)
import System.Info qualified as Info
import System.Posix.DynamicLinker (RTLDFlags (RTLD_GLOBAL, RTLD_NOW), dlopen)
import System.Process (readProcessWithExitCode)

data ExpectedStatus
  = StatusPass
  | StatusFail
  | StatusXPass
  | StatusXFail
  deriving (Eq, Show)

data Outcome
  = OutcomePass
  | OutcomeXFail
  | OutcomeXPass
  | OutcomeFail
  deriving (Eq, Show)

data EvalCase = EvalCase
  { evalCaseId :: !String,
    evalCaseCategory :: !String,
    evalCasePath :: !FilePath,
    evalCaseExtensions :: ![Extension],
    evalCaseModules :: ![Text],
    evalCaseExpression :: !Text,
    evalCaseOutput :: !String,
    evalCaseError :: !(Maybe String),
    evalCaseException :: !(Maybe String),
    evalCaseStdout :: !(Maybe String),
    evalCaseEvaluators :: ![Text],
    evalCaseStatus :: !ExpectedStatus,
    evalCaseReason :: !String
  }
  deriving (Eq, Show)

data EvaluationFailure
  = EvaluationError !String
  | EvaluationRaised !Text
  deriving (Eq, Show)

-- | A phase evaluator receives the handle for the standard output of the
-- program, the synthetic binding name and the fully desugared FC program, then
-- renders the resulting value.
type ProgramEvaluator = Handle -> Text -> Fc.Program -> IO (Either EvaluationFailure Text)

evalFixtureRoot :: IO FilePath
evalFixtureRoot = do
  configured <- lookupEnv "AIHC_EVAL_FIXTURES"
  maybe defaultEvalFixtureRoot pure configured

defaultEvalFixtureRoot :: IO FilePath
defaultEvalFixtureRoot = do
  cwd <- getCurrentDirectory
  findUp cwd
  where
    findUp dir = do
      let candidate = dir </> "test" </> "Test" </> "Fixtures" </> "eval"
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else do
          let parent = takeDirectory dir
          if parent == dir
            then pure candidate
            else findUp parent

evalBindingName :: Text
evalBindingName = "__aihc_eval__"

loadEvalCases :: IO [EvalCase]
loadEvalCases = do
  root <- evalFixtureRoot
  exists <- doesDirectoryExist root
  if not exists
    then fail ("Shared eval fixture root does not exist: " <> root)
    else do
      paths <- listFixtureFiles root
      mapM (loadEvalCase root) paths

loadEvalCase :: FilePath -> FilePath -> IO EvalCase
loadEvalCase root path = do
  raw <- readYamlFile path
  case raw of
    Left err -> fail ("Invalid YAML eval fixture " <> T.unpack err)
    Right value -> case parseEvalFixture root path value of
      Left e -> fail e
      Right c -> pure c

parseEvalFixture :: FilePath -> FilePath -> J.Value -> Either String EvalCase
parseEvalFixture root path value = do
  (extNames, modules, expression, output, expectedError, expectedException, expectedStdout, evaluators, statusText, reasonText) <-
    first (T.unpack . D.renderDecodeError) $
      D.decodeValue
        ( D.objectWithExtraKeys $ do
            exts <- D.fieldOr "extensions" [] (D.list D.text)
            mods <- D.field "modules" parseModules
            expr <- D.field "expression" D.text
            expected <- D.field "output" D.text
            failureError <- D.optionalField "error" D.text
            exception <- D.optionalField "exception" D.text
            stdoutOutput <- D.optionalField "stdout" D.text
            fixtureEvaluators <- D.fieldOr "evaluators" ["fc", "grin"] (D.list D.text)
            status <- D.field "status" D.text
            reason <- D.fieldOr "reason" "" D.text
            pure (exts, mods, expr, expected, failureError, exception, stdoutOutput, fixtureEvaluators, status, reason)
        )
        value
  if null modules
    then Left ("Eval fixture must define at least one module in " <> path)
    else do
      exts <- validateExtensions path extNames
      status <- parseStatus path statusText
      validateEvaluators path evaluators
      let relPath = makeRelative root path
          category = categoryFromPath relPath
          failureError = trim . T.unpack <$> expectedError
          exception = trim . T.unpack <$> expectedException
      case (status, failureError) of
        (StatusFail, Nothing) -> Left ("Fail eval fixture must define error in " <> path)
        (StatusFail, Just "") -> Left ("Fail eval fixture error must not be empty in " <> path)
        _ -> pure ()
      case exception of
        Just "" -> Left ("Eval fixture exception must not be empty in " <> path)
        Just _
          | status == StatusFail ->
              Left ("Eval fixture exception assertions must use status pass, xfail, or xpass in " <> path)
        _ -> pure ()
      pure
        EvalCase
          { evalCaseId = relPath,
            evalCaseCategory = category,
            evalCasePath = relPath,
            evalCaseExtensions = exts,
            evalCaseModules = modules,
            evalCaseExpression = expression,
            evalCaseOutput = trim (T.unpack output),
            evalCaseError = failureError,
            evalCaseException = exception,
            evalCaseStdout = T.unpack <$> expectedStdout,
            evalCaseEvaluators = evaluators,
            evalCaseStatus = status,
            evalCaseReason = trim (T.unpack reasonText)
          }

-- | The evaluators a fixture can name. The GRIN whole-program mode with the
-- points-to rewrites costs as much as the separate-core mode, so only the
-- fixtures that exercise sharing and evaluation order opt into it with
-- @grin-points-to@. That name requires @grin@ as well.
validateEvaluators :: FilePath -> [Text] -> Either String ()
validateEvaluators path evaluators
  | null evaluators = Left ("Eval fixture evaluators must not be empty in " <> path)
  | "grin-points-to" `elem` evaluators && "grin" `notElem` evaluators =
      Left ("Eval fixture evaluator grin-points-to requires grin in " <> path)
  | otherwise =
      case filter (`notElem` ["fc", "grin", "grin-points-to"]) evaluators of
        [] -> Right ()
        invalid -> Left ("Unknown eval fixture evaluators " <> show invalid <> " in " <> path)

parseModules :: J.Value -> D.Decoder [Text]
parseModules = D.list parseModuleEntry
  where
    parseModuleEntry (J.String t) = pure t
    parseModuleEntry _ = D.failDecode "each module must be a string"

-- | The shared compilation environment: every module of aihc-prim and
-- aihc-base, resolved, typechecked and desugared once per test run.
-- Fixtures compile only their own modules against it.
-- Evaluators lower that core program one time.
data EvalEnvironment = EvalEnvironment
  { envExports :: !ModuleExports,
    envBuiltinScope :: !Builtins,
    envInterface :: !TcInterface,
    envBindings :: ![TcBindingResult],
    envProgram :: !Fc.Program
  }

-- | The desugared System FC program of aihc-prim and aihc-base.
evalEnvironmentProgram :: EvalEnvironment -> Fc.Program
evalEnvironmentProgram = envProgram

evaluateEvalCase :: EvalEnvironment -> ProgramEvaluator -> EvalCase -> IO (Outcome, String)
evaluateEvalCase env evaluator tc =
  case compileEvalCaseWithWrappers env tc of
    Left errMsg -> pure (classifyCompileFailure tc errMsg)
    Right (program, wrappers) -> do
      loaded <- loadCapiWrappers noCapiStubOptions wrappers
      case loaded of
        Left errMsg -> pure (classifyCompileFailure tc errMsg)
        Right () -> do
          (actualStdout, renderResult) <-
            evaluateWithExpectedStdout tc (\output -> evaluator output evalBindingName program)
          pure $
            case renderResult of
              Right actual -> classifySuccess tc (T.unpack actual) actualStdout
              Left failure -> classifyEvaluationFailure tc failure actualStdout

-- | Where a wrapper of a core-library capi import looks for its headers.
--
-- A capi import may name a header of the package it is declared in, and
-- @Foreign.C.Error@ does, so the wrappers are compiled with the include
-- directory an install would give them.
coreLibraryCapiStubOptions :: FilePath -> CapiStubOptions
coreLibraryCapiStubOptions internalRoot =
  noCapiStubOptions {capiStubIncludeDirs = [internalRoot </> "include"]}

-- | Build the C wrappers of the capi imports of a fixture and load them into
-- this process.
--
-- An evaluator calls a foreign symbol by name, so a capi import only works
-- once the wrapper the compiler generated for it exists as a symbol.  The
-- wrappers go into a shared library that is opened globally, which is where
-- the evaluators look.
--
-- The wrapper names carry the module and the Haskell name of the import, so
-- two fixtures collide only if both declare a capi import of the same name in
-- a module of the same name.
loadCapiWrappers :: CapiStubOptions -> [CapiWrapper] -> IO (Either String ())
loadCapiWrappers options wrappers =
  case (renderCapiStub "the fixture" wrappers, hostNativeTarget) of
    (Nothing, _) -> pure (Right ())
    (Just _, Nothing) -> pure (Left "capi wrappers need a native target for this host")
    (Just source, Just target) -> do
      temporaryRoot <- getCanonicalTemporaryDirectory
      directory <- createTempDirectory temporaryRoot "aihc-capi"
      let stubSource = directory </> "stub.c"
          library = directory </> "libstub.so"
      TIO.writeFile stubSource source
      (compiler, _) <- backendCompiler target
      headerDirectory <- ensureCompilerHeaders target directory
      arguments <- capiStubArguments target O2 False options headerDirectory
      (code, _, errors) <-
        readProcessWithExitCode compiler (arguments <> ["-fPIC", "-shared", stubSource, "-o", library]) ""
      if code /= ExitSuccess
        then pure (Left ("capi wrapper compile failed: " <> errors))
        else do
          _ <- dlopen library [RTLD_NOW, RTLD_GLOBAL]
          pure (Right ())

-- | The desugared fixture program and the capi wrappers its modules declare.
compileEvalCaseWithWrappers :: EvalEnvironment -> EvalCase -> Either String (Fc.Program, [CapiWrapper])
compileEvalCaseWithWrappers env tc = do
  modules <- parseInputs tc
  let packageModules = [ModuleUnit unnamedPackage (fixtureExtensions fixtureLanguageEdition modu) modu mempty [] source | (modu, source) <- modules]
  let prepared = prepareUnit (envExports env) packageModules
      fixtureExports = preparedOwnExports prepared
  -- The fixture modules read the builtins of the core libraries, which the
  -- environment selected one time.
  case resolvePreparedUnit (envBuiltinScope env) prepared of
    Right resolvedUnit -> do
      let (tcResults, localInterface) = typecheckModulesWithInterface evalTcConfig (envInterface env) resolvedUnit
      unless (all tcModuleSuccess tcResults) $
        Left ("typecheck error: " <> renderTcErrors tcResults)
      let interface = mergeTcInterfaces CheckMergedFacts [envInterface env, localInterface]
          bindings = envBindings env <> moduleGroupBindings tcResults
          -- A failed match of a fixture calls patError of the core
          -- libraries. The core libraries themselves keep the trap.
          configs = Map.map (Fc.withBuiltinRuntimeErrors (envBuiltinScope env)) (desugarConfigsByModule fixtureExports packageModules)
          results = map (\checked -> Fc.desugarModuleFc (evalDesugarConfig configs checked) bindings interface checked) tcResults
      unless (all Fc.dsSuccess results) $
        Left ("desugar error: " <> unlines (concatMap Fc.dsErrors results))
      -- This program contains only the fixture modules. The shared
      -- environment already holds aihc-prim and aihc-base.
      pure (Fc.mergePrograms (map Fc.dsProgram results), interfaceCapiWrappers localInterface)
    Left failure ->
      Left ("resolve error: [" <> intercalate "," (map renderResolveError (failureErrors failure)) <> "]")

-- | A resolve error with the lines and columns of its span.
renderResolveError :: Located ResolveError -> String
renderResolveError (Located location failure) =
  "ResolveError {resolveErrorSpan = "
    <> maybe "Nothing" place location
    <> ", resolveErrorName = "
    <> show (resolveErrorName failure)
    <> ", resolveErrorNamespace = "
    <> show (resolveErrorNamespace failure)
    <> ", resolveErrorMessage = "
    <> show (resolveErrorMessage failure)
    <> "}"
  where
    place (SourceLocation _ startLine startCol endLine endCol) =
      "Just SourceSpan " <> unwords (map show [startLine, startCol, endLine, endCol])

evalTcConfig :: TcConfig
evalTcConfig = primTcConfig primPackageId

-- | The kind vocabulary of the fixture compiler.
evalWiring :: TcWiring
evalWiring = primTcWiring primPackageId

evalKinds :: TcKinds
evalKinds = mkTcKinds evalWiring

-- | How to desugar each module, by module name.
--
-- Two packages could in principle bring the same module name; the desugared
-- module carries no package, so such a pair falls back to keeping every name
-- public rather than picking one package's export list for the other.
desugarConfigsByModule :: ModuleExports -> [ModuleUnit] -> Map.Map Text Fc.DesugarConfig
desugarConfigsByModule exports packageModules =
  Map.fromListWith
    (\_ _ -> Fc.allPublicDesugarConfig evalKinds primPackageId)
    [ (moduleKeyOf modu, Fc.moduleDesugarConfig evalKinds primPackageId package (moduleKeyOf modu) exports)
    | ModuleUnit {moduleUnitPackage = package, moduleUnitAst = modu} <- packageModules
    ]

moduleKeyOf :: Surface.Module -> Text
moduleKeyOf = fromMaybe "Main" . Surface.moduleName

checkedModuleKey :: TcSyntax.Module -> Text
checkedModuleKey = fromMaybe "Main" . TcSyntax.moduleName

evalDesugarConfig :: Map.Map Text Fc.DesugarConfig -> TcSyntax.Module -> Fc.DesugarConfig
evalDesugarConfig configs modu =
  Map.findWithDefault (Fc.allPublicDesugarConfig evalKinds primPackageId) (checkedModuleKey modu) configs

-- | Fixtures have no cabal file. They compile under one language edition,
-- with whatever their own pragmas add to it.
fixtureLanguageEdition :: LanguageEdition
fixtureLanguageEdition = Haskell2010Edition

primPackageId :: PackageId
primPackageId = PackageId "aihc-prim"

primPackage :: Package
primPackage = Package "aihc-prim" primPackageId

evalBuiltinScope :: PreparedUnit -> Builtins
evalBuiltinScope =
  preparedBuiltins unnamedPackage ["Control.Arrow", "Control.Monad", "Data.Either", "GHC.IsList", "GHC.Base", "GHC.Classes", "GHC.Num", "GHC.Prim", "GHC.Prim.Enum", "GHC.Prim.MonadFail", "GHC.Prim.MonadFix", "GHC.Prim.String", "GHC.Real", "GHC.OverloadedLabels", "GHC.Records", "GHC.StaticPtr.Internal", "GHC.Types", "Control.Exception.Base"]

-- | The modules of a fixture. The last module also has the expression. The
-- source of that module is its text with the text of the expression after
-- it, thus each span has a location.
parseInputs :: EvalCase -> Either String [(Module, ModuleSource)]
parseInputs tc = do
  modules <- mapM (parseOneModuleWithExtensions (evalCaseExtensions tc)) (evalCaseModules tc)
  _ <- parseOneExpr (evalCaseExpression tc)
  -- The empty lines give each token of the expression its offset in the
  -- text of the module. They do not change a column.
  expr <- parseOneExpr (T.replicate (BS.length (TE.encodeUtf8 textBefore)) "\n" <> evalCaseExpression tc)
  pure (combineModules modules (expr, mkModuleSource (config moduleName) (textBefore <> evalCaseExpression tc)))
  where
    expressionName = evalCasePath tc <> ":expression"
    (moduleName, textBefore) =
      case reverse (evalCaseModules tc) of
        [] -> (expressionName, "")
        input : _ -> (T.unpack (T.takeWhile (/= '\n') input), input <> "\n{-# LINE 1 " <> T.pack (show expressionName) <> " #-}\n")
    parseOneExpr input =
      case parseExpr (config expressionName) input of
        ParseOk expr -> Right expr
        ParseErr err -> Left ("parse expression error: " <> show err)
    config source =
      defaultConfig
        { parserSourceName = source,
          parserExtensions = evalCaseExtensions tc
        }

parseOneModuleWithExtensions :: [Extension] -> Text -> Either String (Module, ModuleSource)
parseOneModuleWithExtensions extensions input =
  parseOneModule (T.unpack (T.takeWhile (/= '\n') input)) extensions input

parseOneModule :: FilePath -> [Extension] -> Text -> Either String (Module, ModuleSource)
parseOneModule sourceName extensions input =
  let cfg =
        defaultConfig
          { parserSourceName = sourceName,
            parserExtensions = extensions
          }
      (errs, ast) = parseModule cfg input
   in if null errs
        then Right (ast, mkModuleSource cfg input)
        else Left ("parse module error: " <> show errs)

combineModules :: [(Module, ModuleSource)] -> (Expr, ModuleSource) -> [(Module, ModuleSource)]
combineModules modules (expr, source) =
  case modules of
    [] -> [(emptyEvalModule expr, source)]
    _ ->
      let depModules = init modules
          (evalModule, _) = last modules
       in depModules
            <> [ ( evalModule
                     { moduleImports = primitiveImports evalModule <> moduleImports evalModule,
                       moduleDecls = moduleDecls evalModule <> [evalDecl expr]
                     },
                   source
                 )
               ]
  where
    -- The harness, not the fixture, adds this import, so that the
    -- expression can use the primitives. It hides the top-level names of
    -- the module: an unqualified use of such a name names the declaration
    -- of the module, and is not ambiguous.
    primitiveImports evalModule =
      case parseOneModule "eval-primitive-import" [MagicHash] ("module AihcEvalImports where\nimport GHC.Prim hiding (" <> T.intercalate ", " (mapMaybe hiddenItem (ownTopLevelNames evalModule)) <> ")\n") of
        Right (modu, _) -> moduleImports modu
        Left problem -> error problem
    -- The resolver also gives internal names to some record fields. They
    -- are not source names, and no import can bring them into scope.
    hiddenItem name
      | Just (initial, _) <- T.uncons name,
        isAlpha initial || initial == '_',
        T.all isIdentifierChar name =
          Just name
      | not (T.null name), T.all isOperatorChar name = Just ("(" <> name <> ")")
      | otherwise = Nothing
    isIdentifierChar c = isAlphaNum c || c `elem` ("_'#" :: String)
    isOperatorChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

-- | The top-level names that a module declares, also the names that its
-- export list does not export.
ownTopLevelNames :: Module -> [Text]
ownTopLevelNames modu =
  maybe [] (nub . map snd . Set.toList) (exportedLocalNames unnamedPackage name exports)
  where
    name = moduleKeyOf modu
    withoutExportList = modu {moduleHead = fmap (\header -> header {moduleHeadExports = Nothing}) (moduleHead modu)}
    exports = collectModuleExports [ModuleUnit unnamedPackage [] withoutExportList mempty [] noModuleSource]

emptyEvalModule :: Expr -> Module
emptyEvalModule expr =
  Module
    { moduleSourceSpan = noSourceSpan,
      moduleHead = Nothing,
      moduleLanguagePragmas = [],
      moduleImports = [],
      moduleDecls = [evalDecl expr]
    }

evalDecl :: Expr -> Decl
evalDecl expr =
  DeclValue $
    FunctionBind
      (mkUnqualifiedName NameVarId evalBindingName)
      [ Match
          { matchSourceSpan = noSourceSpan,
            matchHeadForm = MatchHeadPrefix,
            matchPats = [],
            matchRhs = UnguardedRhs noSourceSpan expr Nothing
          }
      ]

renderTcErrors :: [TcSyntax.Module] -> String
renderTcErrors results =
  let rendered =
        unlines
          [ T.unpack (fromMaybe "<unknown>" (TcSyntax.moduleName result))
              <> ": "
              <> renderTcErrorKind (diagKind diagnostic)
          | result <- results,
            diagnostic <- tcModuleDiagnostics result,
            -- A warning does not stop the type check.
            diagSeverity diagnostic == TcError
          ]
   in if null (trim rendered)
        then "type checker failed without diagnostics"
        else rendered

renderTcErrorKind :: TcErrorKind -> String
renderTcErrorKind errorKind =
  case errorKind of
    UnificationError left right _ _ ->
      "could not match " <> renderTcType left <> " with " <> renderTcType right
    OccursCheckError variable ty ->
      "occurs check failed: " <> renderTcType variable <> " occurs in " <> renderTcType ty
    UnboundVariable name ->
      "unbound variable " <> name
    KindMismatch expected actual ->
      "kind mismatch: expected " <> renderTcType expected <> ", got " <> renderTcType actual
    UnsolvedWanted predicate _ ->
      "unsolved constraint " <> renderPred predicate
    InjectivityLimit limit predicate ->
      "unsolved constraint "
        <> renderPred predicate
        <> ". The injectivity of a type family gave no solution after "
        <> show limit
        <> " steps, which is the limit. If the constraint has a solution, add a type annotation that gives it."
    TopLevelUnliftedBinding name ty ->
      "top-level binding " <> T.unpack name <> " has unlifted type " <> renderTcType ty
    MissingTopLevelSignature name ty ->
      "top-level binding with no type signature: " <> T.unpack name <> " :: " <> renderTcType ty
    RepresentationPolymorphicFunctionArgument name ty ->
      "function argument " <> T.unpack name <> " has type " <> renderTcType ty <> " without a fixed runtime representation"
    FunDepUnknownTyVar className name ->
      "the functional dependency of class " <> T.unpack className <> " names " <> T.unpack name <> ", which is not a parameter of the class"
    InstanceFunDepCoverage predicate determiners determined ->
      "instance " <> renderPred predicate <> " does not determine " <> unwords (map T.unpack determined) <> " from " <> unwords (map T.unpack determiners)
    InstanceFunDepConflict predicate other determiners determined ->
      "instance " <> renderPred predicate <> " conflicts with instance " <> renderPred other <> " under the functional dependency " <> renderFunDepNames determiners determined
    OtherError message -> message

moduleGroupBindings :: [TcSyntax.Module] -> [TcBindingResult]
moduleGroupBindings =
  concatMap (tcModuleBindings evalWiring)

-- | Typecheck the core library modules. Each import cycle is checked as one
-- group, in dependency order. As in the install driver, each module also
-- depends on the wired-in modules. Thus the group of the wired-in modules
-- also has each module that they import, such as "GHC.Prim.Exception".
typecheckCoreModules :: ResolvedUnit -> ([TcSyntax.Module], TcInterface)
typecheckCoreModules resolvedUnit =
  foldl checkComponent ([], emptyTcInterface) components
  where
    units = resolvedModules resolvedUnit
    select = (`selectResolvedModules` resolvedUnit) . map resolvedModuleKey
    components =
      [ modules
      | component <- stronglyConnComp [(unit, moduleKey (resolvedAst unit), dependencies unit) | unit <- units],
        let modules = case component of
              AcyclicSCC unit -> [unit]
              CyclicSCC cycleUnits -> sortOn moduleOrder cycleUnits
      ]
    dependencies unit =
      filter (/= moduleKey (resolvedAst unit)) wiredTypeModules <> map R.importDeclModule (R.moduleImports (resolvedAst unit))
    checkComponent (checked, interface) component
      | [unit] <- component =
          let (checkedUnit, unitInterface) = typecheckModulesWithInterface evalTcConfig interface (select [unit])
           in (checked <> checkedUnit, mergeTcInterfaces CheckMergedFacts [interface, unitInterface])
      | otherwise =
          let (checkedUnits, unitInterface) = typecheckModuleSccWithInterface evalTcConfig interface (select component)
           in (checked <> checkedUnits, mergeTcInterfaces CheckMergedFacts [interface, unitInterface])
    resolvedAst = resolvedModuleSyntax
    moduleOrder unit =
      case moduleKey (resolvedAst unit) of
        "GHC.Types" -> (0 :: Int, "GHC.Types")
        "GHC.Prim" -> (1, "GHC.Prim")
        "GHC.Tuple" -> (2, "GHC.Tuple")
        key -> (3, key)

moduleKey :: R.Module -> Text
moduleKey = fromMaybe "Main" . R.moduleName

wiredTypeModules :: [Text]
wiredTypeModules = ["GHC.Prim", "GHC.Tuple", "GHC.Types"]

-- | Compile the complete aihc-prim and aihc-base packages, and the modules
-- of aihc-internal that aihc-base needs. Any failure is fatal: every fixture
-- depends on this environment.
loadEvalEnvironment :: IO EvalEnvironment
loadEvalEnvironment = do
  primRoot <- packageSourceRoot "AIHC_PRIM_SRC" "aihc-prim"
  internalRoot <- packageSourceRoot "AIHC_INTERNAL_SRC" "aihc-internal"
  baseRoot <- packageSourceRoot "AIHC_BASE_SRC" "aihc-base"
  primModules <- loadPackageModules primPackage primRoot
  internalModules <- loadPackageModules unnamedPackage internalRoot
  baseModules <- loadPackageModules unnamedPackage baseRoot
  let packageModules = orderPackageModules (primModules <> importedModules baseModules internalModules <> baseModules)
  let prepared = prepareUnit mempty packageModules
      exports = preparedOwnExports prepared
      builtinScope = evalBuiltinScope prepared
  case resolvePreparedUnit builtinScope prepared of
    Right resolvedUnit -> do
      let (tcResults, interface) = typecheckCoreModules resolvedUnit
      unless (all tcModuleSuccess tcResults) $
        fail ("core library typecheck error: " <> renderTcErrors tcResults)
      let bindings = moduleGroupBindings tcResults
          configs = desugarConfigsByModule exports packageModules
      -- Evaluate the program of each module fully before the next module. A
      -- program that is not evaluated keeps the typed modules alive, and the
      -- environment then needs seven times the memory.
      results <- forM tcResults $ \checked -> do
        let result = Fc.desugarModuleFc (evalDesugarConfig configs checked) bindings interface checked
        when (Fc.dsSuccess result) $ void (evaluate (force (Fc.dsProgram result)))
        pure result
      unless (all Fc.dsSuccess results) $
        fail ("core library desugar error: " <> unlines (concatMap Fc.dsErrors results))
      let program = Fc.mergePrograms (map Fc.dsProgram results)
      -- The core libraries declare capi imports of their own, and every
      -- fixture reaches them, so their wrappers are compiled and opened once
      -- here rather than per fixture.
      loadedCore <- loadCapiWrappers (coreLibraryCapiStubOptions internalRoot) (interfaceCapiWrappers interface)
      case loadedCore of
        Left errMsg -> fail ("core library capi wrappers: " <> errMsg)
        Right () -> pure ()
      -- Force the shared structures once so no fixture pays for them again.
      _ <- evaluate (length (Fc.programDecls program))
      _ <- evaluate (length (tcInterfaceTerms interface))
      _ <- evaluate (length bindings)
      pure
        EvalEnvironment
          { envExports = exports,
            envBuiltinScope = builtinScope,
            envInterface = interface,
            envBindings = bindings,
            envProgram = program
          }
    Left failure ->
      fail ("core library resolve error: " <> show (failureErrors failure))

packageSourceRoot :: String -> FilePath -> IO FilePath
packageSourceRoot variable packageName = do
  configured <- lookupEnv variable
  maybe (findUp =<< getCurrentDirectory) pure configured
  where
    findUp dir = do
      let candidate = dir </> "core-libs" </> packageName
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else do
          let parent = takeDirectory dir
          if parent == dir
            then fail ("Cannot find the " <> packageName <> " sources; set " <> variable)
            else findUp parent

-- | Parse every Haskell source file of a core library, taking the shared
-- @src@ directory and the one that belongs to the platform the fixture runs
-- on.
loadPackageModules :: Package -> FilePath -> IO [ModuleUnit]
loadPackageModules package root = do
  directories <- packageSourceDirectories root
  paths <- concat <$> mapM listSourceFiles directories
  forM (sort paths) $ \path -> do
    source <- TIO.readFile path
    case parseOneModule path [] source of
      Left errMsg -> fail ("core library module " <> path <> ": " <> errMsg)
      -- The cabal files of the core libraries give NoImplicitPrelude as a
      -- default extension. A module of them does not import Prelude unless
      -- it says so.
      Right (modu, moduleSource) -> pure (ModuleUnit package (filter (/= ImplicitPrelude) (fixtureExtensions fixtureLanguageEdition modu)) modu mempty [] moduleSource)

-- | The source directories of a core library: the ones that belong to this
-- platform, where the library has them, and the shared @src@.
packageSourceDirectories :: FilePath -> IO [FilePath]
packageSourceDirectories root = do
  present <- filterM (doesDirectoryExist . (root </>)) platformModuleDirectories
  pure (map (root </>) present <> [root </> "src"])

-- | The directories of a core library that hold the modules only some
-- platforms get, most specific first.
--
-- @aihc-internal.cabal@ and @aihc-base.cabal@ say the same thing as a condition on @hs-source-dirs@,
-- and nothing here can read it, so a new platform directory has to be added
-- in both places. Every host aihc runs on is a POSIX one, so @src-posix@ is
-- always among them; wasm32 is a target, never a host. The architecture
-- directory has the name that GHC gives the host architecture, such as
-- @src-aarch64@.
platformModuleDirectories :: [FilePath]
platformModuleDirectories = [posixWidthModuleDirectory, "src-posix", "src-" <> Info.arch]

-- | The directory of @aihc-internal@ that holds the modules stating something
-- only this platform's headers know, such as the width of @mode_t@.
posixWidthModuleDirectory :: FilePath
posixWidthModuleDirectory =
  case hostNativeTarget of
    Just AppleArm64 -> "src-darwin"
    _ -> "src-linux"

listSourceFiles :: FilePath -> IO [FilePath]
listSourceFiles dir = do
  entries <- listDirectory dir
  concat
    <$> forM
      entries
      ( \entry -> do
          let path = dir </> entry
          isDir <- doesDirectoryExist path
          if isDir
            then listSourceFiles path
            else pure [path | takeExtension path == ".hs"]
      )

-- | The modules of a library that the given modules import, directly or
-- through other modules of the library. The eval environment does not need
-- the other modules of aihc-internal, such as the quote library and the
-- empty placeholders.
importedModules :: [ModuleUnit] -> [ModuleUnit] -> [ModuleUnit]
importedModules importers library =
  filter ((`Set.member` reached) . unitName) library
  where
    byName = Map.fromList [(name, entry) | entry <- library, Just name <- [Surface.moduleName (moduleUnitAst entry)]]
    unitName = fromMaybe "" . Surface.moduleName . moduleUnitAst
    importsOf = map importDeclModule . moduleImports . moduleUnitAst
    reached = visit Set.empty (concatMap importsOf importers)
    visit seen names = case names of
      [] -> seen
      name : rest
        | name `Set.member` seen -> visit seen rest
        | Just entry <- Map.lookup name byName -> visit (Set.insert name seen) (importsOf entry <> rest)
        | otherwise -> visit seen rest

-- | Order the modules depth first along their imports, so that a module
-- follows everything it imports unless the import is part of a cycle. The
-- core libraries contain import cycles through Prelude, and the sequential
-- typechecker accepts this order for them.
orderPackageModules :: [ModuleUnit] -> [ModuleUnit]
orderPackageModules packageModules =
  reverse (snd (foldl visit (Set.empty, []) ("Prelude" : Map.keys byName)))
  where
    byName = Map.fromList [(name, entry) | entry <- packageModules, Just name <- [Surface.moduleName (moduleUnitAst entry)]]
    visit (seen, ordered) name
      | name `Set.member` seen = (seen, ordered)
      | Just entry <- Map.lookup name byName =
          let modu = moduleUnitAst entry
              imports = sort (nub (map importDeclModule (moduleImports modu)))
              (seen', ordered') = foldl visit (Set.insert name seen, ordered) imports
           in (seen', entry : ordered')
      | otherwise = (seen, ordered)

classifySuccess :: EvalCase -> String -> Maybe String -> (Outcome, String)
classifySuccess tc actual actualStdout =
  case evalCaseStatus tc of
    StatusPass
      | Just details <- mismatchDetails -> (OutcomeFail, details)
      | otherwise -> (OutcomePass, "")
    StatusFail ->
      (OutcomeFail, "expected failure but evaluation succeeded")
    StatusXFail
      | isNothing mismatchDetails -> (OutcomeXPass, "")
      | otherwise -> (OutcomeXFail, "")
    StatusXPass
      | isNothing mismatchDetails -> (OutcomeXPass, "known bug still passes")
      | otherwise ->
          (OutcomeFail, "expected xpass output match but got: " <> trim actual)
  where
    mismatchDetails
      | Just expectedException <- evalCaseException tc =
          Just
            ( "expected raised exception "
                <> show expectedException
                <> " but evaluation succeeded with output:\n"
                <> trim actual
            )
      | trim actual /= trim (evalCaseOutput tc) =
          Just ("output mismatch\nexpected:\n" <> evalCaseOutput tc <> "\nactual:\n" <> trim actual)
      | otherwise = stdoutMismatch tc actualStdout

stdoutMismatch :: EvalCase -> Maybe String -> Maybe String
stdoutMismatch tc actual =
  case (evalCaseStdout tc, actual) of
    (Nothing, _) -> Nothing
    (Just expected, Just captured)
      | expected == captured -> Nothing
      | otherwise ->
          Just
            ( "stdout mismatch\nexpected: "
                <> show expected
                <> "\nactual: "
                <> show captured
            )
    (Just expected, Nothing) ->
      Just ("stdout was not captured\nexpected: " <> show expected)

-- | Run the program with the handle it must use as its standard output.
--
-- A fixture with an expected @stdout@ gets a handle on a temporary file, and
-- the file content is the captured output. Every other fixture gets the
-- 'stdout' of the host. The capture never redirects file descriptor 1: the
-- test runner writes its progress to 'stdout' from other threads, and a
-- redirect would capture that progress.
evaluateWithExpectedStdout :: EvalCase -> (Handle -> IO a) -> IO (Maybe String, a)
evaluateWithExpectedStdout tc action =
  case evalCaseStdout tc of
    Nothing -> do
      result <- action stdout
      pure (Nothing, result)
    Just _ ->
      withSystemTempFile "aihc-eval-stdout" $ \path output -> do
        result <- action output
        hClose output
        captured <- TIO.readFile path
        pure (Just (T.unpack captured), result)

classifyCompileFailure :: EvalCase -> String -> (Outcome, String)
classifyCompileFailure tc errDetails =
  case evalCaseStatus tc of
    StatusPass ->
      case evalCaseException tc of
        Just expected ->
          ( OutcomeFail,
            "expected raised exception " <> show expected <> ", but compilation failed: " <> errDetails
          )
        Nothing -> (OutcomeFail, "expected success, got error: " <> errDetails)
    StatusFail -> classifyExpectedFailure tc errDetails
    StatusXFail -> (OutcomeXFail, "")
    StatusXPass -> (OutcomeFail, "expected xpass, got error: " <> errDetails)

classifyEvaluationFailure :: EvalCase -> EvaluationFailure -> Maybe String -> (Outcome, String)
classifyEvaluationFailure tc failure actualStdout =
  case evalCaseStatus tc of
    StatusPass ->
      case evaluationFailureMismatch tc failure actualStdout of
        Nothing -> (OutcomePass, "")
        Just details -> (OutcomeFail, details)
    StatusFail -> classifyExpectedFailure tc (evaluationFailureDetails failure)
    StatusXFail
      | isNothing (evaluationFailureMismatch tc failure actualStdout) -> (OutcomeXPass, "")
      | otherwise -> (OutcomeXFail, "")
    StatusXPass
      | isNothing (evaluationFailureMismatch tc failure actualStdout) -> (OutcomeXPass, "known bug still passes")
      | otherwise -> (OutcomeFail, evaluationFailureDetails failure)

evaluationFailureMismatch :: EvalCase -> EvaluationFailure -> Maybe String -> Maybe String
evaluationFailureMismatch tc failure actualStdout =
  case (evalCaseException tc, failure) of
    (Just expected, EvaluationRaised actual)
      | trim expected /= trim (T.unpack actual) ->
          Just
            ( "raised exception mismatch\nexpected:\n"
                <> trim expected
                <> "\nactual:\n"
                <> trim (T.unpack actual)
            )
      | otherwise -> stdoutMismatch tc actualStdout
    (Just expected, EvaluationError details) ->
      Just ("expected raised exception " <> show expected <> ", got evaluation error: " <> details)
    (Nothing, _) -> Just ("expected successful evaluation, got error: " <> evaluationFailureDetails failure)

evaluationFailureDetails :: EvaluationFailure -> String
evaluationFailureDetails failure =
  case failure of
    EvaluationError details -> details
    EvaluationRaised exception -> "uncaught exception: " <> T.unpack exception

classifyExpectedFailure :: EvalCase -> String -> (Outcome, String)
classifyExpectedFailure tc actual =
  case evalCaseError tc of
    Just expected
      | trim expected == trim actual -> (OutcomePass, "")
      | otherwise ->
          ( OutcomeFail,
            "failure error mismatch\nexpected:\n"
              <> trim expected
              <> "\nactual:\n"
              <> trim actual
          )
    Nothing -> (OutcomeFail, "fail fixture does not define an error")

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
    "fail" -> Right StatusFail
    "xpass" -> Right StatusXPass
    "xfail" -> Right StatusXFail
    _ -> Left ("Invalid status in " <> path <> ": " <> T.unpack raw)

categoryFromPath :: FilePath -> String
categoryFromPath path =
  case takeDirectory path of
    "." -> "eval"
    dir -> dir

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace
