{-# LANGUAGE OverloadedStrings #-}

-- | Golden tests for System FC desugaring.
module FcGolden
  ( ExpectedStatus (..),
    LintExpectation (..),
    Outcome (..),
    FcCase (..),
    fixtureRoot,
    loadFcCases,
    evaluateFcCase,
  )
where

import Aihc.Fc (DemandRewrites (..), DesugarConfig, FcDesugarResult (..), InlinePolicy (..), Pass (..), PassEnv (..), PassReport (..), Program, SplitScope (..), declaredHome, decodeProgram, desugarModuleFc, encodeProgram, growPolicy, lintProgram, mergePrograms, moduleDesugarConfig, parseProgram, remarkRecord, renderParseError, renderProgram, renderRecord, runPasses, shrinkPolicy)
import Aihc.Fc.Interface (Grafted (..), defaultInterfacePolicy, exposeInterfaceHelpers, graftInterfaces, moduleInterface, stripInterfaces)
import Aihc.Parser (ParserConfig (..), defaultConfig, parseModule)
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
import Aihc.Resolve (Builtins, ModuleExports, Package (..), PackageId (..), PreparedUnit, ResolveFailure (..), ResolvedModule (..), modulesInPackage, prepareUnit, preparedBuiltins, preparedOwnExports, resolvePreparedUnit, resolvedModules)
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
import Control.Monad (when)
import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither, withArray, withObject)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Yaml qualified as Y
import System.Directory (doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO.Unsafe (unsafePerformIO)

-- | Whether a fixture's Core is expected to pass the System FC lint.
--
-- 'LintXFail' is for a program the lint rejects for a reason the compiler
-- cannot fix yet, where the desugared Core is still worth pinning: the
-- fixture asserts its rendered output and the named lint failure is
-- tolerated. It is a tripwire, not a mute button -- once the lint accepts
-- the program the fixture fails and asks for the key to be dropped -- and
-- it needs a @reason@ saying which defect it stands for.
data LintExpectation
  = LintPass
  | LintXFail
  deriving (Eq, Show)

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

-- | Where the passes of a fixture run: on the merged program of the
-- modules, as a whole-program plan runs them, or on each module on its
-- own with the interfaces of the modules before it, as a per-module plan
-- runs them.
data FixtureScope
  = ProgramScope
  | ModuleScope
  deriving (Eq, Show)

data FcCase = FcCase
  { caseId :: !String,
    casePath :: !FilePath,
    caseExtensions :: ![Extension],
    caseModules :: ![Text],
    caseExpected :: !(Maybe String),
    caseStatus :: !ExpectedStatus,
    caseLint :: !LintExpectation,
    caseReason :: !String,
    -- | The System FC passes to run, in order. With any, the fixture pins
    -- the optimized program instead of the desugared modules.
    casePasses :: ![Pass],
    caseScope :: !FixtureScope,
    -- | Whether the fixture pins the optimization remarks of its passes,
    -- one line for each remark, instead of the optimized program.
    caseRemarks :: !Bool
  }
  deriving (Eq, Show)

data PrimitiveSupport = PrimitiveSupport
  { supportScopes :: !ModuleExports,
    supportTcInterface :: !TcInterface
  }

fixtureRoot :: FilePath
fixtureRoot = "compiler/fc/test/Test/Fixtures/golden"

loadFcCases :: IO [FcCase]
loadFcCases = do
  exists <- doesDirectoryExist fixtureRoot
  if not exists
    then pure []
    else do
      paths <- listFixtureFiles fixtureRoot
      mapM loadFcCase paths

primitiveSupport :: PrimitiveSupport
primitiveSupport = unsafePerformIO $ do
  primitiveModules <- loadPrimitiveModules
  case preparePrimitiveSupport primitiveModules of
    Left errMsg -> fail errMsg
    Right support -> pure support
{-# NOINLINE primitiveSupport #-}

loadPrimitiveModules :: IO [(FilePath, Text)]
loadPrimitiveModules = do
  sourceRoot <- findPrimitiveSourceRoot
  mapM (loadOne sourceRoot) primitiveModulePaths
  where
    loadOne sourceRoot relativePath = do
      let path = sourceRoot </> relativePath
      source <- TIO.readFile path
      pure (path, source)

findPrimitiveSourceRoot :: IO FilePath
findPrimitiveSourceRoot = do
  configuredRoot <- lookupEnv "AIHC_PRIM_SRC"
  case configuredRoot of
    Just root -> requireModules (root </> "src")
    Nothing -> getCurrentDirectory >>= findUp
  where
    requireModules candidate = do
      exists <- and <$> mapM (doesFileExist . (candidate </>)) primitiveModulePaths
      if exists
        then pure candidate
        else fail "Cannot find the aihc-prim source modules."
    findUp directory = do
      let candidate = directory </> "core-libs/aihc-prim/src"
      exists <- and <$> mapM (doesFileExist . (candidate </>)) primitiveModulePaths
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          if parent == directory
            then fail "Cannot find the aihc-prim source modules."
            else findUp parent

loadFcCase :: FilePath -> IO FcCase
loadFcCase path = do
  raw <- Y.decodeFileEither path
  case raw of
    Left err -> fail ("Invalid YAML fixture " <> path <> ": " <> Y.prettyPrintParseException err)
    Right value -> case parseFcFixture path value of
      Left e -> fail e
      Right c -> pure c

parseFcFixture :: FilePath -> Y.Value -> Either String FcCase
parseFcFixture path value = do
  (extNames, modules, expectedText, statusText, lintText, reasonText, passes, scopeText, remarks) <-
    parseEither
      ( withObject "fc fixture" $ \obj -> do
          exts <- obj .: "extensions"
          mods <- obj .: "modules" >>= parseModules
          expected <- obj .:? "expected" >>= traverse parseExpectedValue
          status <- obj .: "status"
          lint <- obj .:? "lint" .!= "pass"
          reason <- obj .:? "reason" .!= ""
          passes <- obj .:? "passes" .!= [] >>= mapM parsePass
          scope <- obj .:? "scope" .!= "program"
          remarks <- obj .:? "remarks" .!= False
          pure (exts, mods, expected, status, lint, reason, passes, scope, remarks)
      )
      value
  exts <- validateExtensions path extNames
  status <- parseStatus path statusText
  lint <- parseLintExpectation path lintText
  scope <- parseScope path scopeText
  let relPath = dropRootPrefix path
      expected = trim . T.unpack <$> expectedText
      reason = trim (T.unpack reasonText)
  -- A tolerated lint failure has to name the defect it stands for.
  when (lint == LintXFail && null reason) (Left ("lint: xfail needs a reason in " <> path))
  -- The remarks come from the passes of a whole program.
  when (remarks && (null passes || scope /= ProgramScope)) (Left ("remarks: true needs passes and the program scope in " <> path))
  pure
    FcCase
      { caseId = relPath,
        casePath = relPath,
        caseExtensions = exts,
        caseModules = modules,
        caseExpected = expected,
        caseStatus = status,
        caseLint = lint,
        caseReason = reason,
        casePasses = passes,
        caseScope = scope,
        caseRemarks = remarks
      }

-- | The scope of a fixture: @program@, the default, or @module@.
parseScope :: FilePath -> Text -> Either String FixtureScope
parseScope path text =
  case T.toLower text of
    "program" -> Right ProgramScope
    "module" -> Right ModuleScope
    other -> Left ("scope must be program or module, not " <> T.unpack other <> ", in " <> path)

-- | Select a System FC pass with its name.
-- An @inline@ entry also selects a policy and its limits.
-- The @demand@, @worker-wrapper@, and @simplify@ entries can select their mode or phase.
parsePass :: Y.Value -> Y.Parser Pass
parsePass value =
  case value of
    Y.String "full-laziness" -> pure PassFullLaziness
    Y.String "float-root-lets" -> pure PassFloatRootLets
    Y.String "lift-constants" -> pure PassLiftConstants
    Y.String "unroll" -> pure PassUnroll
    Y.String "state-tokens" -> pure PassStateTokens
    Y.String "cse" -> pure PassCse
    Y.String "eta" -> pure PassEtaExpand
    Y.String "worker-wrapper" -> pure (PassWorkerWrapper SplitAllFunctions)
    Y.Object obj | Just (Y.String "late") <- KeyMap.lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLateFunctions)
    Y.Object obj | Just (Y.String "local") <- KeyMap.lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLocalFunctions)
    Y.String "super-specialise" -> pure PassSuperSpecialise
    Y.String "specialise" -> pure PassSpecialise
    Y.String "list-producers" -> pure PassListFusion
    Y.String "specialise-top" -> pure PassTopSpecialise
    Y.String "call-patterns" -> pure (PassCallPatterns 0 (policySiteLimit growPolicy))
    Y.String "demand" -> pure (PassDemand StrictLetsAndArguments)
    Y.Object obj | Just (Y.String "lets") <- KeyMap.lookup "demand" obj -> pure (PassDemand StrictLetsOnly)
    Y.Object obj | Just (Y.String "loop-arguments") <- KeyMap.lookup "demand" obj -> pure (PassDemand StrictLetsAndLoopArguments)
    Y.String "simplify" -> pure (PassSimplify 0)
    Y.Object obj | Just simplify <- KeyMap.lookup "simplify" obj -> do
      phase <- Y.parseJSON simplify
      pure (PassSimplify phase)
    Y.Object obj -> do
      inline <- obj .: "inline"
      case inline of
        Y.String name -> (\policy -> PassInline policy defaultRounds (defaultPhase policy)) <$> namedPolicy name
        Y.Object knobs -> do
          base <- knobs .: "policy" >>= namedPolicy
          phase <- knobs .:? "phase" .!= defaultPhase base
          calleeLimit <- knobs .:? "callee-limit" .!= policyCalleeLimit base
          siteLimit <- knobs .:? "site-limit" .!= policySiteLimit base
          discount <- knobs .:? "discount" .!= policyFunctionArgumentDiscount base
          valueGrowth <- knobs .:? "value-growth" .!= policyValueGrowth base
          valueSlack <- knobs .:? "value-slack" .!= policyValueSlack base
          requestedSiteLimit <- knobs .:? "requested-site-limit" .!= policyRequestedSiteLimit base
          reducingSiteLimit <- knobs .:? "reducing-site-limit" .!= policyReducingSiteLimit base
          rounds <- knobs .:? "rounds" .!= defaultRounds
          pure
            ( PassInline
                base
                  { policyCalleeLimit = calleeLimit,
                    policySiteLimit = siteLimit,
                    policyFunctionArgumentDiscount = discount,
                    policyValueGrowth = valueGrowth,
                    policyValueSlack = valueSlack,
                    policyRequestedSiteLimit = requestedSiteLimit,
                    policyReducingSiteLimit = reducingSiteLimit
                  }
                rounds
                phase
            )
        _ -> fail "inline must be shrink, grow, or an object with a policy"
    _ -> fail "a pass must be eta, demand, worker-wrapper, specialise, simplify, full-laziness, lift-constants, or an object with inline"
  where
    defaultRounds = 4
    -- The phases of the optimization plans: the shrinking inliner is
    -- phase 2 and the growing one phase 1.
    defaultPhase policy = if policyName policy == policyName shrinkPolicy then 2 else 1
    namedPolicy :: Text -> Y.Parser InlinePolicy
    namedPolicy name =
      case name of
        "shrink" -> pure shrinkPolicy
        "grow" -> pure growPolicy
        _ -> fail "an inline policy must be shrink or grow"

parseModules :: Y.Value -> Y.Parser [Text]
parseModules = withArray "modules" $ \arr ->
  mapM parseModuleEntry (foldr (:) [] arr)
  where
    parseModuleEntry (Y.String t) = pure t
    parseModuleEntry _ = fail "each module must be a string"

parseExpectedValue :: Y.Value -> Y.Parser Text
parseExpectedValue (Y.String txt) = pure txt
parseExpectedValue (Y.Array arr) = T.intercalate "\n" <$> mapM parseLine (foldr (:) [] arr)
  where
    parseLine (Y.String t) = pure t
    parseLine _ = fail "each expected line must be a string"
parseExpectedValue _ = fail "expected must be a string or list"

evaluateFcCase :: FcCase -> (Outcome, String)
evaluateFcCase tc =
  case renderFcCase tc of
    Left details -> classifyFailure tc details
    Right actual -> classifySuccess tc actual

renderFcCase :: FcCase -> Either String String
renderFcCase tc =
  let parsedModules = map parseFixtureModule (caseModules tc)
   in case sequence parsedModules of
        Left errMsg -> Left ("parse error: " <> errMsg)
        Right modules ->
          let prepared = prepareUnit (supportScopes primitiveSupport) (fixtureModules modules)
              fixtureExports = preparedOwnExports prepared
           in case resolvePreparedUnit (fixtureBuiltinScope prepared) prepared of
                Right fixtureAsts ->
                  let primitiveInterface = supportTcInterface primitiveSupport
                      (fixtureTcResults, tcInterface) = typecheckModulesWithInterface (primTcConfig (PackageId "aihc-prim")) primitiveInterface fixtureAsts
                   in if all tcModuleSuccess fixtureTcResults
                        then do
                          let availableInterface = mergeTcInterfaces CheckMergedFacts [primitiveInterface, tcInterface]
                              fixtureResults =
                                map
                                  (\checked -> desugarModuleFc (desugarConfig fixturePackage fixtureExports checked) (tcModuleBindings fixtureWiring checked) availableInterface checked)
                                  fixtureTcResults
                          if all dsSuccess fixtureResults
                            then case (null (casePasses tc), caseScope tc) of
                              (True, _) -> lintAndRenderResults fixtureResults
                              (False, ProgramScope) -> lintAndRenderOptimized (map dsProgram fixtureResults)
                              (False, ModuleScope) -> lintAndRenderModules (map dsProgram fixtureResults)
                            else Left (unlines (concatMap dsErrors fixtureResults))
                        else Left ("typecheck error: " <> unlines [show d | r <- fixtureTcResults, d <- tcModuleDiagnostics r])
                Left failure ->
                  Left ("resolve error: " <> show (failureErrors failure))
  where
    fixtureModules = modulesInPackage fixturePackage . map withPragmaExtensions
    parseFixtureModule input =
      parseModuleText (T.unpack (T.takeWhile (/= '\n') input)) (caseExtensions tc) input
    -- The modules merge into one program, as a whole-program build merges
    -- them, and the passes of the fixture run on it in order with every
    -- public value as a root.
    lintAndRenderOptimized programs =
      let (inlined, reports) = runPasses (PassEnv (packageId primitivePackage) Nothing Nothing mempty (caseRemarks tc)) (casePasses tc) (mergePrograms programs)
          remarkLines =
            unlines
              [ T.unpack (renderRecord (remarkRecord "program" (reportPass report) (reportPhase report) step remark))
              | (step, report) <- zip [0 ..] reports,
                remark <- reportRemarks report
              ]
       in case renderResult inlined of
            Left renderError -> Left renderError
            Right program ->
              let rendered = if caseRemarks tc then remarkLines else program
               in case (caseLint tc, lintProgram (packageId primitivePackage) inlined) of
                    (LintPass, []) -> Right rendered
                    (LintPass, lintErrors) -> Left (lintReport lintErrors rendered)
                    (LintXFail, []) -> Left ("System FC lint now accepts this program; drop the lint: xfail key.\nreason was: " <> caseReason tc <> "\nSystem FC output:\n" <> rendered)
                    (LintXFail, _) -> Right rendered
    -- Each module is optimized on its own, in the order the fixture gives
    -- its modules, with the interface of each module before it. The
    -- interface of a module comes from its desugared program, as it does
    -- in a build.
    lintAndRenderModules desugared =
      let primPackage = packageId primitivePackage
          programs = map (exposeInterfaceHelpers primPackage defaultInterfacePolicy) desugared
          interfaces = map (moduleInterface primPackage defaultInterfacePolicy) programs
          optimize index program =
            let grafted = graftInterfaces primPackage (take index interfaces) program
                env = PassEnv primPackage (declaredHome program) Nothing (graftedExported grafted) False
                optimized = fst (runPasses env (casePasses tc) (graftedProgram grafted))
             in stripInterfaces primPackage grafted optimized
          results = zipWith optimize [0 ..] programs
       in case traverse renderResult results of
            Left renderError -> Left renderError
            Right rendered ->
              case (caseLint tc, concatMap (lintProgram primPackage) results) of
                (LintPass, []) -> Right (unlines rendered)
                (LintPass, lintErrors) -> Left (lintReport lintErrors (unlines rendered))
                (LintXFail, []) -> Left ("System FC lint now accepts this program; drop the lint: xfail key.\nreason was: " <> caseReason tc <> "\nSystem FC output:\n" <> unlines rendered)
                (LintXFail, _) -> Right (unlines rendered)
    lintAndRenderResults fixtureResults =
      case renderResults fixtureResults of
        Left renderError -> Left renderError
        Right rendered ->
          case (caseLint tc, concatMap (lintProgram (packageId primitivePackage) . dsProgram) fixtureResults) of
            (LintPass, []) -> Right rendered
            (LintPass, lintErrors) -> Left (lintReport lintErrors rendered)
            -- The Core is pinned even though the lint rejects it. When the
            -- lint stops rejecting it the fixture has to say so, so this
            -- reports rather than quietly passing.
            (LintXFail, []) ->
              Left
                ( "System FC lint now accepts this program; drop the lint: xfail key.\nreason was: "
                    <> caseReason tc
                    <> "\nSystem FC output:\n"
                    <> rendered
                )
            (LintXFail, _) -> Right rendered
    lintReport lintErrors rendered =
      unlines ["System FC lint error: " <> show lintError | lintError <- lintErrors]
        <> "\nSystem FC output:\n"
        <> rendered
    renderResults results =
      unlines <$> traverse (renderResult . dsProgram) results
    renderResult :: Program -> Either String String
    renderResult program =
      let rendered = renderProgram program
       in case parseProgram rendered of
            Left parseError -> Left ("System FC round-trip parse error:\n" <> renderParseError parseError <> "\n" <> T.unpack rendered)
            Right parsed
              | canonical /= rendered -> Left ("System FC round trip changed canonical syntax:\n" <> T.unpack canonical <> "\noriginal:\n" <> T.unpack rendered)
              -- The text keeps each part of the program, so the parser
              -- gives back the same program, not only the same text.
              | parsed /= program -> Left ("System FC round trip changed the program:\n" <> T.unpack rendered)
              | decodeProgram (BL.toStrict (encodeProgram program)) /= Right program -> Left ("System FC binary round trip changed the program:\n" <> T.unpack rendered)
              | otherwise -> Right (T.unpack rendered)
              where
                canonical = renderProgram parsed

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
            Right primitiveAsts ->
              let (primitiveTcResults, tcInterface) = typecheckModuleSccWithInterface (primTcConfig (PackageId "aihc-prim")) emptyTcInterface primitiveAsts
               in if all tcModuleSuccess primitiveTcResults
                    then
                      let primitiveBindings = concatMap (tcModuleBindings fixtureWiring) primitiveTcResults
                          primitiveResults =
                            map
                              (\checked -> desugarModuleFc (desugarConfig primitivePackage exports checked) primitiveBindings tcInterface checked)
                              primitiveTcResults
                       in if all dsSuccess primitiveResults
                            then
                              Right
                                PrimitiveSupport
                                  { supportScopes = exports,
                                    supportTcInterface = tcInterface
                                  }
                            else Left (unlines (concatMap dsErrors primitiveResults))
                    else Left ("typecheck error: " <> unlines [show (R.moduleName ast) <> ": " <> show diagnostic | (ast, result) <- zip (map resolvedModuleSyntax (resolvedModules primitiveAsts)) primitiveTcResults, diagnostic <- tcModuleDiagnostics result])
            Left failure -> Left ("resolve error: " <> show (failureErrors failure))

-- | A fixture module as the pipeline takes it: a fixture has no cabal file,
-- so its own pragmas decide its extensions.
withPragmaExtensions :: Module -> (Module, [Extension])
withPragmaExtensions modu = (modu, fixtureExtensions fixtureLanguageEdition modu)

-- | Fixtures have no cabal file. They compile under one language edition,
-- with whatever their own pragmas add to it.
fixtureLanguageEdition :: LanguageEdition
fixtureLanguageEdition = Haskell2010Edition

primitivePackage :: Package
primitivePackage = Package "aihc-prim" (PackageId "aihc-prim")

fixturePackage :: Package
fixturePackage = Package "" (PackageId "")

primitiveModulePaths :: [FilePath]
primitiveModulePaths =
  [ "GHC/CString.hs",
    "GHC/Classes.hs",
    "GHC/Prim.hs",
    "Aihc/Prim/IO.hs",
    "GHC/Prim/Base.hs",
    "GHC/Prim/Enum.hs",
    "GHC/Prim/IO.hs",
    "GHC/Prim/Integer.hs",
    "GHC/Prim/MonadFail.hs",
    "GHC/Prim/MonadFix.hs",
    "GHC/Prim/Num.hs",
    "GHC/Prim/Real.hs",
    "GHC/Prim/Show.hs",
    "GHC/Prim/String.hs",
    "GHC/Tuple.hs",
    "GHC/Types.hs"
  ]

fixtureBuiltinScope :: PreparedUnit -> Builtins
fixtureBuiltinScope =
  preparedBuiltins fixturePackage builtinFunctionModules
  where
    builtinFunctionModules = ["GHC.IsList", "GHC.Prim", "GHC.Prim.Base", "GHC.Classes", "GHC.Prim.Enum", "GHC.Prim.MonadFail", "GHC.Prim.MonadFix", "GHC.Prim.Num", "GHC.Prim.Real", "GHC.Prim.String", "GHC.Types"]

-- | The kind vocabulary of the fixture compiler.
fixtureWiring :: TcWiring
fixtureWiring = primTcWiring (PackageId "aihc-prim")

fixtureKinds :: TcKinds
fixtureKinds = mkTcKinds fixtureWiring

desugarConfig :: Package -> ModuleExports -> TcSyntax.Module -> DesugarConfig
desugarConfig package exports modu =
  moduleDesugarConfig fixtureKinds (PackageId "aihc-prim") package (fromMaybe "Main" (TcSyntax.moduleName modu)) exports

parsePrimitiveModule :: FilePath -> Text -> Either String Module
parsePrimitiveModule sourceName input =
  parseModuleText sourceName (primitiveExtensions input) input

parseModuleText :: FilePath -> [Extension] -> Text -> Either String Module
parseModuleText sourceName extensions input =
  let config =
        defaultConfig
          { parserSourceName = sourceName,
            parserExtensions = extensions
          }
      (errs, ast) = parseModule config input
   in if null errs
        then Right ast
        else Left (show errs)

primitiveExtensions :: Text -> [Extension]
primitiveExtensions source =
  filter (/= ImplicitPrelude) (effectiveExtensions language (headerExtensionSettings header))
  where
    header = readModuleHeaderPragmas source
    defaultLanguage = fromMaybe Haskell98Edition (parseLanguageEdition "GHC2021")
    language = fromMaybe defaultLanguage (headerLanguageEdition header)

classifySuccess :: FcCase -> String -> (Outcome, String)
classifySuccess tc actual =
  case caseStatus tc of
    StatusPass
      | outputMatches -> (OutcomePass, "")
      | otherwise ->
          ( OutcomeFail,
            "output mismatch\nexpected:\n" <> fromMaybe "" (caseExpected tc) <> "\nactual:\n" <> trim actual
          )
    StatusFail -> (OutcomeFail, "expected failure but desugaring succeeded")
    StatusXFail
      | outputMatches -> (OutcomeXPass, "")
      | otherwise -> (OutcomeXFail, "")
    StatusXPass
      | outputMatches -> (OutcomeXPass, "known bug still passes")
      | otherwise -> (OutcomeFail, "expected xpass output match but got: " <> trim actual)
  where
    outputMatches = maybe True (== trim actual) (caseExpected tc)

classifyFailure :: FcCase -> String -> (Outcome, String)
classifyFailure tc errDetails =
  case caseStatus tc of
    StatusPass -> (OutcomeFail, "expected success, got error: " <> errDetails)
    StatusFail -> (OutcomePass, "")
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

parseLintExpectation :: FilePath -> Text -> Either String LintExpectation
parseLintExpectation path raw =
  case map toLower (trim (T.unpack raw)) of
    "pass" -> Right LintPass
    "xfail" -> Right LintXFail
    _ -> Left ("Invalid lint expectation in " <> path <> ": " <> T.unpack raw)

parseStatus :: FilePath -> Text -> Either String ExpectedStatus
parseStatus path raw =
  case map toLower (trim (T.unpack raw)) of
    "pass" -> Right StatusPass
    "fail" -> Right StatusFail
    "xpass" -> Right StatusXPass
    "xfail" -> Right StatusXFail
    _ -> Left ("Invalid status in " <> path <> ": " <> T.unpack raw)

dropRootPrefix :: FilePath -> FilePath
dropRootPrefix path =
  maybe path T.unpack (T.stripPrefix (T.pack (fixtureRoot <> "/")) (T.pack path))

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
