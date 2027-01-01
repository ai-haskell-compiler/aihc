{-# LANGUAGE GADTs #-}

-- | The names that a unit refers to with an exact identity, and their
-- facts.
module Aihc.Cli.Install.Units.Exact
  ( writeFlatModule,
    writeFlatText,
    exactModuleKeys,
    recordedExactKeys,
    unitExactTypedFacts,
    exactPrivateValues,
    typeInputExactNames,
    parsedExactNames,
  )
where

import Aihc.Cli.Install.Source (byModuleLookupName, moduleUsesImplicitPrelude)
import Aihc.Cli.Install.Types
  ( ModuleCompileConfig (..),
    PackageTaskContext (..),
    SourceModule (..),
    SourceUnit (..),
    TypeInput (..),
    TypeUnitResult (..),
    UnitFacts (..),
    UnitId (..),
    UnitRuntime (..),
    sourceName,
  )
import Aihc.Cli.ModuleProvider
  ( ModuleProvider,
    ModuleReach (..),
    ResolvedModuleFacts (..),
    TypedModuleFacts (..),
    providerModuleNames,
    providerPackageRoot,
    providerPackagesOf,
    providerResolved,
    providerTyped,
    readPrivateTypeArtifactFile,
  )
import Aihc.Cli.TypeArtifact (TypeArtifact (..))
import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Syntax (ImportDecl (..))
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Resolve
  ( GlobalName (..),
    ModuleExports,
    ModuleKey (..),
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    ResolveFailure (..),
    ResolvedModule (..),
    moduleExportsFromList,
    modulesExporting,
    resolvedModules,
  )
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Resolve.Types (exactTerm, exactType)
import Aihc.Tc (ModuleOrigin, TcInterface (..))
import Aihc.Th.Flatten (FlatScope (..), flattenModule, renderFlatModule)
import Aihc.Th.Flatten qualified as Flatten
import Aihc.Th.Quote (quoteImports)
import Aihc.Th.Walk (gmapQ)
import Control.Concurrent.STM (atomically, tryReadTMVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, tryJust)
import Control.Monad (forM)
import Data.Char (isDigit)
import Data.Data (Data)
import Data.List (nub, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Typeable (eqT, (:~:) (Refl))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (replaceExtension, takeDirectory, (</>))

-- | Write the flat source text of a module after its splices. See
-- "Aihc.Th.Flatten".
--
-- A name from a splice can name a module that the module does not import,
-- as a quote in a different module does. For such a name, the function
-- reads the exports of the module that defines the name. If that module
-- does not export the name, it reads the exports of each module that the
-- package can import. For a name of the package itself, it reads the
-- exports of the modules below, which the module can import with no import
-- cycle.
--
-- The last argument gives the types of the results of the typed splices.
-- A result gets a signature with its type only when a module exports each
-- name of the type.
writeFlatModule :: FilePath -> ModuleCompileConfig -> ModuleProvider -> PackageId -> ModuleExports -> IO ModuleExports -> SourceModule -> Syntax.Module -> Map.Map Syntax.SourceSpan Syntax.Type -> IO ()
writeFlatModule root config provider ownPackage importedExports belowExports source expanded spliceTypes = do
  let signed = Flatten.signSpliceResults spliceTypes expanded
      missing exports =
        [ global
        | global <- nub (Flatten.exactNames signed),
          not (Flatten.isBuiltinSyntax (globalNameText global)),
          null (modulesExporting exports global)
        ]
      unknown = filter ((/= ownPackage) . globalNamePackage) . missing
      ownUnknown = [global | global <- missing importedExports, globalNamePackage global == ownPackage, globalNameModule global /= sourceModuleName source]
      exportsOf keys = moduleExportsFromList <$> forM keys (\key -> (,) key . resolvedModuleScope <$> providerResolved provider key)
      providerKeys names = nub [ModuleKey package name | name <- names, package <- providerPackagesOf provider name]
  availableExports <- if null ownUnknown then pure importedExports else (importedExports <>) <$> belowExports
  homeExports <- exportsOf (providerKeys (map globalNameModule (unknown availableExports)))
  let known = availableExports <> homeExports
  allExports <-
    if null (unknown known)
      then pure known
      else (known <>) <$> exportsOf (providerKeys (providerModuleNames provider))
  let scope =
        FlatScope
          { flatPackage = ownPackage,
            flatModule = sourceModuleName source,
            flatExporters = preferred,
            flatImplicitPrelude = moduleUsesImplicitPrelude source,
            flatAllowHidden = compileFlatHidden config
          }
      -- A module of the import list of the source comes first, in the
      -- order of the list. The Prelude is the last of these modules. Then
      -- comes the module that defines the name, then the other modules.
      -- The imports of the quote library are not in the source.
      quoteModules = map Syntax.importDeclModule quoteImports
      sourceImports = nub ([Syntax.importDeclModule importDecl | importDecl <- Syntax.moduleImports expanded, Syntax.importDeclModule importDecl `notElem` quoteModules] <> ["Prelude"])
      preferred global =
        let names = nub (map moduleKeyName (modulesExporting allExports global))
            imported = filter (`elem` names) sourceImports
            home = filter (== globalNameModule global) names
         in nub (imported <> home <> names)
      nameable ty = null (Flatten.hiddenNames scope ty)
      modu = Flatten.signSpliceResults (Map.filter nameable spliceTypes) expanded
  case flattenModule scope modu of
    Left problems ->
      ioError (userError ("Cannot write the flat text of " <> T.unpack (sourceModuleName source) <> ":\n" <> unlines (map (("  " <>) . T.unpack) problems)))
    Right flat -> do
      -- The module of a hidden name can export the name, when only its
      -- package is not a dependency.
      let hidden = Flatten.hiddenNames scope modu
      ownExports <- exportsOf (nub [ModuleKey (packageOfId (globalNamePackage global)) (globalNameModule global) | global <- hidden, globalNamePackage global /= ownPackage])
      let line global
            | null (modulesExporting ownExports global) = Flatten.HiddenByModule global
            | otherwise = Flatten.HiddenByPackage global
      writeFlatText root (sourceModuleFileName source) (renderFlatModule (header <> map (Flatten.hiddenNameLine . line) hidden) flat)
  where
    header =
      [ "aihc flatten wrote this module from " <> T.pack (sourceModuleFileName source) <> ".",
        "The preprocessors and the splices ran for the target " <> T.pack (show (compileTarget config)) <> "."
      ]

-- | Write the flat text of a source file. The path is the path of the file
-- relative to the package root, with the suffix @.hs@, because the text is
-- plain Haskell after the preprocessors.
writeFlatText :: FilePath -> FilePath -> Text -> IO ()
writeFlatText root name text = do
  let path = root </> replaceExtension name "hs"
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path text

-- | The modules that the names of a syntax tree name with an exact mark, as
-- the result of a splice names them. The result does not have the modules
-- of the own package that are in the list: the unit checks these modules
-- itself. A different module of the own package is in the result, because
-- a splice can name a module of its package that the unit does not import.
exactModuleKeys :: Package -> [Text] -> [GlobalName] -> [ModuleKey]
exactModuleKeys own checked globals =
  nub
    [ ModuleKey (packageOfId (globalNamePackage global)) (globalNameModule global)
    | global <- globals,
      globalNamePackage global /= packageId own || globalNameModule global `notElem` checked
    ]

-- | The package of a package id. A package id is the name and the version
-- of the package.
packageOfId :: PackageId -> Package
packageOfId identity =
  case T.breakOnEnd "-" (packageIdText identity) of
    (prefix, version)
      | not (T.null prefix),
        not (T.null version),
        T.all (\char -> isDigit char || char == '.') version ->
          Package (T.dropEnd 1 prefix) identity
    _ -> Package (packageIdText identity) identity

-- | The modules that the @exact:@ inputs of a recorded unit stamp name.
-- An input key is @exact:@, the package id, a colon, and the module name.
recordedExactKeys :: [(Text, Text)] -> [ModuleKey]
recordedExactKeys inputs =
  [ ModuleKey (packageOfId (PackageId identity)) (T.drop 1 name)
  | (key, _) <- inputs,
    Just rest <- [T.stripPrefix "exact:" key],
    let (identity, name) = T.breakOn ":" rest,
    not (T.null name)
  ]

-- | The type facts of the modules of the keys. A module of the own package
-- comes from the result of its unit. A module of a different package comes
-- from the provider. A module of a unit that has no result yet is not in
-- the result.
unitExactTypedFacts :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> [ModuleKey] -> IO [(ModuleKey, TypedModuleFacts)]
unitExactTypedFacts context runtimes keys = do
  let own = taskResolvePackage context
      (ownKeys, otherKeys) = partition ((== packageId own) . packageId . moduleKeyPackage) keys
  other <- exactTypedFacts (taskModuleProvider context) otherKeys
  ownFacts <- fmap catMaybes . forM ownKeys $ \key ->
    case [runtime | runtime <- Map.elems runtimes, moduleKeyName key `elem` map sourceName (sourceUnitSources (runtimeUnit runtime))] of
      runtime : _ -> do
        finished <- atomically (tryReadTMVar (runtimeTypeResult runtime))
        facts <- traverse typeUnitFacts finished
        pure $ do
          result <- finished
          unitFacts <- facts
          interface <- lookup own (byModuleLookupName (moduleKeyName key) (unitFactsTypes unitFacts))
          reach <- lookup own (byModuleLookupName (moduleKeyName key) (unitFactsReach unitFacts))
          Just
            ( key,
              TypedModuleFacts
                { typedModuleInterface = interface,
                  typedModuleReach = reach,
                  typedModuleBootFacts = unitFactsBootFacts unitFacts,
                  typedModuleTypeDigests = typeUnitDigests result,
                  typedModuleInstances = Nothing,
                  typedModuleSuccess = typeUnitSuccess result
                }
            )
      [] -> pure Nothing
  pure (other <> ownFacts)

-- | The private values of the modules that the result of a splice names. The
-- facts of a module do not have them, because no other use can name them.
-- A module that did not check has no private artifact, and its errors stop
-- the build.
exactPrivateValues :: PackageTaskContext -> [(ModuleKey, TypedModuleFacts)] -> IO [(ModuleOrigin, TcInterface)]
exactPrivateValues context typed =
  forM [reachOrigin (typedModuleReach facts) | (_, facts) <- typed, typedModuleSuccess facts] $ \origin@(name, package) -> do
    let root
          | package == packageId (taskResolvePackage context) = Just (taskStorePath context)
          | otherwise = providerPackageRoot (taskModuleProvider context) package
    directory <- maybe (ioError (userError ("The package of a module that a splice names is not available: " <> T.unpack (packageIdText package)))) pure root
    artifact <- readPrivateTypeArtifactFile directory name
    pure (origin, typeArtifactInterface artifact)

-- | The type facts of modules that the provider has. A module that the
-- provider does not have is not in the result.
exactTypedFacts :: ModuleProvider -> [ModuleKey] -> IO [(ModuleKey, TypedModuleFacts)]
exactTypedFacts provider keys =
  fmap catMaybes . forM keys $ \key -> do
    result <- tryJust synchronous (providerTyped provider key)
    pure $ case result of
      Right facts -> Just (key, facts)
      Left _ -> Nothing
  where
    -- The provider can wait for a unit of the graph. If the graph stops
    -- this thread, the asynchronous exception must stop it. A thread that
    -- caught it continued its task, then waited for a task that never came,
    -- and its graph waited for the thread forever.
    synchronous failure =
      case fromException failure of
        Just (_ :: SomeAsyncException) -> Nothing
        Nothing -> Just (failure :: SomeException)

-- | The names that the exact marks of a type input give, in source order.
typeInputExactNames :: TypeInput -> [GlobalName]
typeInputExactNames typeInput =
  case typeInput of
    TypeInputResolved _ resolved -> concatMap (resolvedExactNames . resolvedModuleSyntax) (resolvedModules resolved)
    TypeInputUnresolved _ failure -> concatMap (resolvedExactNames . resolvedModuleSyntax) (failureModules failure)
    TypeInputParsed _ _ modules -> concatMap (parsedExactNames . moduleUnitAst) modules
    TypeInputDeferred _ _ -> []

-- | The names that the exact marks of a parsed syntax tree give, in
-- source order.
parsedExactNames :: (Data syntax) => syntax -> [GlobalName]
parsedExactNames syntax =
  [global | name <- names syntax, Just global <- [exactTerm name, exactType name]]
  where
    names :: forall value. (Data value) => value -> [Syntax.Name]
    names value =
      case eqT @value @Syntax.Name of
        Just Refl -> [value]
        Nothing -> concat (gmapQ names value)

-- | The names that the exact marks of a resolved module give, in source
-- order.
resolvedExactNames :: R.Module -> [GlobalName]
resolvedExactNames =
  RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkName = exactNames})
  where
    exactNames children name =
      RWalk.collected (catMaybes [R.resolvedExactTerm name, R.resolvedExactType name]) *> children name
