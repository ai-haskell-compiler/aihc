{-# LANGUAGE OverloadedStrings #-}

-- | The front end of the source fixtures of the compiler suites. It desugars
-- the modules of a fixture over the modules of @aihc-prim@.
module Aihc.Testing.Desugar
  ( desugarFixtureModules,
    primitivePackage,
  )
where

import Aihc.Fc (DesugarConfig, FcDesugarResult (..), desugarModuleFc, moduleDesugarConfig)
import Aihc.Hackage.Preprocessor (moduleUnboxStrictFields)
import Aihc.Parser (ParserConfig (..), defaultConfig)
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Syntax
  ( Extension (ImplicitPrelude),
    LanguageEdition (Haskell2010Edition, Haskell98Edition),
    Module,
    effectiveExtensions,
    headerExtensionSettings,
    headerLanguageEdition,
    moduleName,
    parseLanguageEdition,
  )
import Aihc.Parser.Token (readModuleHeaderPragmas)
import Aihc.Prim.Wiring (primTcConfig, primTcWiring)
import Aihc.Resolve (Builtins, ModuleExports, ModuleSource, Package (..), PackageId (..), PreparedUnit, ResolveFailure (..), ResolvedModule (..), mkModuleSource, modulesInPackage, prepareUnit, preparedBuiltins, preparedOwnExports, resolvePreparedUnit, resolvedModules)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc
  ( MergeCheck (..),
    TcConfig (tcConfigUnboxStrictFields),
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
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafePerformIO)

-- | Parse, resolve, type check, and desugar the modules of a fixture, in
-- order, over the primitive modules. The first line of each module text
-- names it in a parse error.
desugarFixtureModules :: [Extension] -> [Text] -> Either String [FcDesugarResult]
desugarFixtureModules extensions sources = do
  modules <- first ("parse error: " <>) (traverse parseFixtureModule sources)
  let prepared = prepareUnit (supportScopes primitiveSupport) (modulesInPackage fixturePackage (map withPragmaExtensions modules))
      fixtureExports = preparedOwnExports prepared
  fixtureAsts <- first (\failure -> "resolve error: " <> show (failureErrors failure)) (resolvePreparedUnit (fixtureBuiltinScope prepared) prepared)
  let primitiveInterface = supportTcInterface primitiveSupport
      -- As in the pipeline, the pragmas of a module decide its layouts.
      unboxStrictFields = Set.fromList [fromMaybe "Main" (moduleName modu) | (source, (modu, _)) <- zip sources modules, moduleUnboxStrictFields Nothing source]
      fixtureTcConfig = (primTcConfig (PackageId "aihc-prim")) {tcConfigUnboxStrictFields = unboxStrictFields}
      (fixtureTcResults, tcInterface) = typecheckModulesWithInterface fixtureTcConfig primitiveInterface fixtureAsts
  if all tcModuleSuccess fixtureTcResults
    then do
      let availableInterface = mergeTcInterfaces CheckMergedFacts [primitiveInterface, tcInterface]
      pure
        [ desugarModuleFc (desugarConfig fixturePackage fixtureExports checked) (tcModuleBindings fixtureWiring checked) availableInterface checked
        | checked <- fixtureTcResults
        ]
    else Left ("typecheck error: " <> unlines [show d | r <- fixtureTcResults, d <- tcModuleDiagnostics r])
  where
    parseFixtureModule input =
      parseModuleText (T.unpack (T.takeWhile (/= '\n') input)) extensions input

data PrimitiveSupport = PrimitiveSupport
  { supportScopes :: !ModuleExports,
    supportTcInterface :: !TcInterface
  }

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

-- | Prefer the configured source root over walking up from the working
-- directory: tests that compile a program change the process working
-- directory while other tests are running, so the walk finds nothing if it
-- happens to run then.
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
    "GHC/Prim/Natural.hs",
    "GHC/Prim/Num.hs",
    "GHC/Prim/Panic.hs",
    "GHC/Prim/Real.hs",
    "GHC/Prim/Show.hs",
    "GHC/Prim/String.hs",
    "GHC/Tuple.hs",
    "GHC/Types.hs",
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
