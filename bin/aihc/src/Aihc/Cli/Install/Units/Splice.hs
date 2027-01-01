
-- | The splices of the modules of a unit.
module Aihc.Cli.Install.Units.Splice
  ( prepareInstallUnit,
    preparePackageUnit,
    installBuiltins,
    taskModuleDocs,
    expandUnitSplices,
    unitTcConfig,
  )
where

import Aihc.Cli.DocArtifact (docArtifactName, readModuleDocs)
import Aihc.Cli.Install.Source
  ( builtinFunctionScope,
    importCanBeLocal,
    moduleUsesImplicitPrelude,
    renderResolveErrors,
    renderTypeErrors,
    sourceDependencies,
    unitUnboxStrictFields,
  )
import Aihc.Cli.Install.Tools (spliceForeignFileName)
import Aihc.Cli.Install.Types
  ( ModuleCompileConfig (..),
    PackageTaskContext (..),
    ResolveUnitResult (..),
    SourceModule (..),
    SourceUnit (..),
    UnitId (..),
    UnitRuntime (..),
    quotePackageRename,
    sourceName,
  )
import Aihc.Cli.Install.Units.Dependencies (aliasedExports, lookupRuntime, unitImportedTypes)
import Aihc.Cli.Install.Units.Exact (exactModuleKeys, exactPrivateValues, parsedExactNames, unitExactTypedFacts, writeFlatModule)
import Aihc.Cli.ModuleProvider
  ( TypedModuleFacts (..),
    moduleNameDirectory,
    providerModuleOrigin,
    providerPackageRoot,
    providerPackagesOf,
  )
import Aihc.Doc.Table (ModuleDocs)
import Aihc.PackagePlan (lookupCoreProvider)
import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Syntax (ImportDecl (..))
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Prim.Wiring (builtinFunctionModules, primTcConfig)
import Aihc.Resolve
  ( Builtins,
    GlobalName (..),
    Located (..),
    ModuleExports,
    ModuleKey (..),
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    PreparedUnit,
    ResolveFailure (..),
    ResolvedModule (..),
    lookupModuleExport,
    moduleExportKeys,
    moduleTopLevelName,
    prepareUnitWithAliases,
    prepareUnitWithBoots,
    preparedBuiltins,
    preparedOwnExports,
    resolvePreparedUnit,
    resolvedModules,
    withResolveWarnings,
  )
import Aihc.Tc
  ( MergeCheck (..),
    TcConfig (tcConfigCoverage, tcConfigDerivingTables, tcConfigUnboxStrictFields),
    TcDiagnostic (..),
    TcInterface (..),
    TcSeverity (..),
    mergeTcInterfaces,
    tcModuleLocatedDiagnostics,
    typecheckModuleSccWithInterface,
  )
import Aihc.Th.Flatten qualified as Flatten
import Aihc.Th.Prepare (PreparedSplices (..), prepareSplices, resolveUnitQuotes)
import Aihc.Th.Quote (quoteImports)
import Aihc.Th.Reify (exportedFixity)
import Aihc.Th.Run (foreignFilesTree)
import Aihc.Th.Splices (PackageFile (..), SpliceRequest (..), expandSplices, spliceForeignPath, spliceNameLookup, spliceResultsPath)
import Aihc.Th.Walk (gmapQ)
import Aihc.Th.Wire (encodeTree)
import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (atomically, tryReadTMVar)
import Control.Exception (evaluate)
import Control.Monad (forM_, zipWithM)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Data (Data)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))

-- | Prepare a unit of the package against the exports that it can see. The
-- local module aliases of the package refer to its modules.
prepareInstallUnit :: PackageTaskContext -> ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> PreparedUnit
prepareInstallUnit context available boots modules =
  -- Only a unit that keeps its warnings finds the resolver warnings.
  (if taskWarnings context then withResolveWarnings else id) $
    preparePackageUnit (taskResolvePackage context) (taskLocalReexports context) available boots modules

-- | Prepare a unit of a package that has the given module aliases. See
-- 'aliasedExports'.
preparePackageUnit :: Package -> Map.Map Text Text -> ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> PreparedUnit
preparePackageUnit package aliases available boots modules
  | Map.null aliases = prepareUnitWithBoots available boots modules
  | otherwise = prepareUnitWithAliases (aliasedExports package aliases) available boots modules

-- | The builtins of a prepared unit of the package.
installBuiltins :: PackageTaskContext -> PreparedUnit -> Builtins
installBuiltins context = preparedBuiltins (taskResolvePackage context) builtinFunctionModules

-- | The path of the documentation artifact of a module of the package of
-- the task, or of a package below it. The result is 'Nothing' for a
-- package that the task does not know.
moduleDocsPath :: PackageTaskContext -> PackageId -> Text -> Maybe FilePath
moduleDocsPath context package name
  | package == packageId (taskResolvePackage context) = Just (taskStorePath context </> relative)
  | otherwise = (</> relative) <$> providerPackageRoot (taskModuleProvider context) package
  where
    relative = moduleNameDirectory name </> docArtifactName

-- | The documentation table of a module of the package of the task, or of
-- a package below it, from the documentation artifact of the module.
taskModuleDocs :: PackageTaskContext -> PackageId -> Text -> IO (Maybe ModuleDocs)
taskModuleDocs context package name =
  maybe (pure Nothing) readModuleDocs (moduleDocsPath context package name)

-- | Run the splices of the modules of a unit and put their results into
-- the modules.
--
-- The splices of a module run one at a time, in source order. A top-level
-- declaration splice ends a declaration group. For @reify@, a splice gets
-- the facts of the declarations above it: of the groups above it, and,
-- for a top-level declaration splice, of all the declarations above it.
-- The compiler resolves and checks these declarations as a module of
-- their own, only when a splice asks for the facts of a name of the
-- module. The facts of the other modules come from the type facts of the
-- units below.
--
-- The result also has the files that the splices gave to @addDependentFile@.
expandUnitSplices :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> SourceUnit -> ModuleExports -> [ModuleUnit] -> [SourceModule] -> [ModuleUnit] -> IO ([ModuleUnit], [FilePath])
expandUnitSplices context runtimes unit availableExports bootUnits sources modules =
  case compileSplices config of
    Just run | any (isJust . sourceModuleSpliceRequest) sources -> do
      importedTypes <- unitImportedTypes context runtimes unit
      dependentFiles <- newIORef Set.empty
      let addFile path = modifyIORef' dependentFiles (Set.insert path)
      expanded <- zipWithM (expand run addFile importedTypes) sources modules
      (,) expanded . Set.toAscList <$> readIORef dependentFiles
    _ -> pure (modules, [])
  where
    config = taskModuleCompileConfig context
    resolvePackage = taskResolvePackage context
    ownPackage = packageId resolvePackage
    -- The modules of the units below the unit. The splice package compiles
    -- them again, so a splice can use them. A different module of the
    -- package, such as a module of the same unit, is not available.
    belowRuntimes = unitsBelow Set.empty (sourceUnitDependencies unit)
    belowSources = concatMap (sourceUnitSources . runtimeUnit) belowRuntimes
    -- The exports of all modules of the units below.
    belowExports = mconcat . map resolveUnitExports . catMaybes <$> mapM (atomically . tryReadTMVar . runtimeResolveResult) belowRuntimes
    unitsBelow _ [] = []
    unitsBelow seen (identity : rest)
      | identity `Set.member` seen = unitsBelow seen rest
      | otherwise =
          case Map.lookup identity runtimes of
            Just runtime -> runtime : unitsBelow (Set.insert identity seen) (sourceUnitDependencies (runtimeUnit runtime) <> rest)
            Nothing -> unitsBelow (Set.insert identity seen) rest
    unavailableModules =
      Set.fromList [sourceModuleName other | runtime <- Map.elems runtimes, other <- sourceUnitSources (runtimeUnit runtime)]
        `Set.difference` Set.fromList (map sourceModuleName belowSources)
    belowByName = Map.fromList [(sourceModuleName below, below) | below <- belowSources]
    -- The modules of the units below that the imports of the list name,
    -- with the modules of the units below that those modules import. The
    -- splice package compiles only these modules again.
    ownModulesOf ownName references = go Set.empty (localNames references)
      where
        localNames refs = [name | (qualifier, name) <- refs, importCanBeLocal ownName qualifier, name `Map.member` belowByName]
        go _ [] = []
        go seen (name : rest)
          | name `Set.member` seen = go seen rest
          | otherwise =
              case Map.lookup name belowByName of
                Just below -> below : go (Set.insert name seen) (localNames (sourceDependencies below) <> rest)
                Nothing -> go (Set.insert name seen) rest
    -- The packages that have the modules of the list of imports. A splice
    -- can only use these packages and the packages below them, so the
    -- splice package does not depend on the other packages of the
    -- component. The builds for the engine then do not compile those other
    -- packages, and their C code, for WebAssembly. A core library stays,
    -- because its name in the dependencies and its name in the exports can
    -- be different.
    importedDependencies references dependencies =
      let imported = Set.fromList [packageName package | (_, name) <- references, package <- providerPackagesOf (taskModuleProvider context) name]
       in [dependency | dependency@(name, _) <- dependencies, name `Set.member` imported || isJust (lookupCoreProvider (T.unpack name))]
    -- The packages that have the modules of the list of imports, for the
    -- imports that are reexports of a library of the package itself. A
    -- library can give a module of a dependency again with the field
    -- @reexported-modules@. A different component of the package can
    -- import the module and not depend on that dependency. The splice
    -- package is not the package itself, thus it must depend on the
    -- package that has the original module.
    reexportDependencies references =
      nub
        [ (packageName package, version)
        | (qualifier, name) <- references,
          importCanBeLocal (packageName resolvePackage) qualifier,
          let (origin, original) = providerModuleOrigin (taskModuleProvider context) (ModuleKey resolvePackage name),
          origin /= ownPackage,
          package <- providerPackagesOf (taskModuleProvider context) original,
          packageId package == origin,
          Just version <- [Map.lookup (packageName package) (taskDependencyVersions context)]
        ]
    -- The name and the package id of each module that the source of a
    -- module imports, with the implicit import of the Prelude. The imports
    -- that the compiler adds for the quotes are not in the source. A
    -- module with no package is not in the list.
    sourceImportModules template implicitPrelude =
      let added = [(importDeclModule quoteImport, importDeclAs quoteImport) | quoteImport <- quoteImports]
          explicit =
            [ (importDeclPackage importDecl, importDeclModule importDecl)
            | importDecl <- spliceRequestImports template,
              (importDeclModule importDecl, importDeclAs importDecl) `notElem` added
            ]
          implicit = [(Nothing, "Prelude") | implicitPrelude, "Prelude" `notElem` map snd explicit]
          importPackage (qualifier, name)
            | importCanBeLocal (spliceRequestPackage template) qualifier,
              name `Map.member` belowByName || name `Set.member` unavailableModules =
                Just (spliceRequestPackageId template)
            | otherwise =
                case [package | package <- providerPackagesOf (taskModuleProvider context) name, maybe True (== packageName package) qualifier] of
                  package : _ -> Just (packageIdText (packageId package))
                  [] -> Nothing
          unique = foldr (\item rest -> item : filter (/= item) rest) []
       in unique [(name, package) | reference@(_, name) <- explicit <> implicit, Just package <- [importPackage reference]]
    expand run addFile importedTypes source moduleUnit =
      case sourceModuleSpliceRequest source of
        Nothing -> pure moduleUnit
        Just template -> do
          let prepared =
                prepareSplices
                  (builtinFunctionScope resolvePackage availableExports)
                  availableExports
                  moduleUnit
                  (spliceRequestImports template)
              bound = preparedModule prepared
              splices = preparedSplices prepared
              usedImports = filter (\importDecl -> importDeclModule importDecl `Set.notMember` unavailableModules) (preparedImports prepared)
              usedReferences =
                [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- usedImports]
                  <> [(Nothing, "Prelude") | moduleUsesImplicitPrelude source]
              usedOwnModules = ownModulesOf (spliceRequestPackage template) usedReferences
              allReferences = usedReferences <> concatMap sourceDependencies usedOwnModules
              request =
                template
                  { spliceRequestSplices = splices,
                    spliceRequestSpans = preparedSpans prepared,
                    spliceRequestSource = moduleUnitSource moduleUnit,
                    spliceRequestImports = usedImports,
                    spliceRequestModuleImports = sourceImportModules template (moduleUsesImplicitPrelude source),
                    spliceRequestUnavailableImports = [importDeclModule importDecl | importDecl <- spliceRequestImports template, importDeclModule importDecl `Set.member` unavailableModules],
                    spliceRequestOwnModules = [(sourceModuleName below, sourceModulePath below) | below <- usedOwnModules],
                    spliceRequestOwnResults = [(sourceModuleName below, spliceResultsPath belowRequest) | below <- usedOwnModules, Just belowRequest <- [sourceModuleSpliceRequest below]],
                    -- The documentation artifact of the module of the
                    -- splice is not complete at this time. Thus the table
                    -- of that module comes from its tree before the
                    -- splices.
                    spliceRequestDocs = \package name ->
                      if package == ownPackage && name == sourceModuleName source
                        then pure (Just (sourceModuleDocs source (moduleUnitSource moduleUnit) (moduleUnitAst moduleUnit)))
                        else taskModuleDocs context package name,
                    spliceRequestAddDependentFile = addFile,
                    spliceRequestDependencies =
                      nub
                        ( importedDependencies
                            allReferences
                            (nub (spliceRequestDependencies template <> concat [packageFileDependencies file | below <- usedOwnModules, Just file <- [Map.lookup (sourceModulePath below) (spliceRequestPackageFiles template)]]))
                            <> reexportDependencies allReferences
                        )
                  }
          prefixFacts <- newIORef Map.empty
          let prefixInterface (prefix, starts) = do
                known <- Map.lookup (length prefix) <$> readIORef prefixFacts
                case known of
                  Just result -> pure result
                  Nothing -> do
                    exactTyped <- unitExactTypedFacts context runtimes (exactModuleKeys resolvePackage [sourceModuleName source] (parsedExactNames prefix))
                    exactPrivate <- exactPrivateValues context exactTyped
                    let types = mergeTcInterfaces TrustMergedFacts (importedTypes : map (typedModuleInterface . snd) exactTyped <> map snd exactPrivate)
                    result <- evaluate (checkPrefix types source moduleUnit bound prefix starts)
                    modifyIORef' prefixFacts (Map.insert (length prefix) result)
                    pure result
              facts (prefix, starts) answer global
                | globalNamePackage global == ownPackage && globalNameModule global == sourceModuleName source = do
                    checked <- prefixInterface (prefix, starts)
                    pure (Just (checked >>= \interface -> answer interface global))
                -- As in GHC, the instances of a class include the instances
                -- that the declarations above the splice declare.
                | Map.member global (tcInterfaceClassMap importedTypes),
                  declaresInstances prefix = do
                    checked <- prefixInterface (prefix, starts)
                    pure (Just (checked >>= \interface -> answer (mergeTcInterfaces TrustMergedFacts [importedTypes, interface]) global))
                | otherwise =
                    case answer importedTypes global of
                      Right info -> pure (Just (Right info))
                      -- The imported facts do not have the private values of
                      -- the modules below. The reifier of the splice also
                      -- reads the private values of a different package.
                      Left _
                        | globalNamePackage global == ownPackage -> do
                            below <- unitExactTypedFacts context runtimes [ModuleKey resolvePackage name | let name = globalNameModule global, name `Map.member` belowByName]
                            private <- exactPrivateValues context below
                            pure (Just (answer (mergeTcInterfaces TrustMergedFacts (importedTypes : map snd private)) global))
                        | otherwise -> pure Nothing
              -- The fixity of a name of this module comes from the
              -- declarations above the splice. The fixity of a name of a
              -- different module comes from the exports of that module.
              fixities (prefix, starts) global
                | globalNamePackage global == ownPackage && globalNameModule global == sourceModuleName source =
                    let prefixExports = preparedOwnExports (prepareInstallUnit context availableExports bootUnits [prefixModuleUnit moduleUnit bound prefix starts])
                     in Just (lookupModuleExport (ModuleKey resolvePackage (sourceModuleName source)) prefixExports >>= (`exportedFixity` global))
                | otherwise =
                    case [ key
                         | key@(ModuleKey package name) <- moduleExportKeys availableExports,
                           packageId package == globalNamePackage global,
                           name == globalNameModule global
                         ] of
                      key : _ -> Just (lookupModuleExport key availableExports >>= (`exportedFixity` global))
                      [] -> Nothing
              -- A name from @mkName@ is in the scope of the module as it is
              -- at the splice, with the results of the splices above it. A
              -- local variable around the splice hides a top-level name.
              expandWith runSplice =
                expandSplices
                  (length splices)
                  ( \index prefix starts modu ->
                      let topLevel = moduleTopLevelName (builtinFunctionScope resolvePackage availableExports) availableExports moduleUnit {moduleUnitAst = modu}
                       in runSplice index (spliceNameLookup topLevel modu) (facts (prefix, starts)) (pure . fixities (prefix, starts))
                  )
                  bound
          -- The request gets the store packages that are complete when the
          -- splices start. The packages below the module are among them.
          expanded <- withMVar (taskSpliceLock context) $ \() -> do
            staged <- readIORef (taskFinishedStaged context)
            run config request {spliceRequestStagedPackages = staged, spliceRequestOnce = taskSpliceOnce context} expandWith
          -- The foreign source files that the splices added go to the
          -- directory of the module, where the stamp of the unit names
          -- them.
          let foreignTarget = taskStorePath context </> sourceModuleDirectory source </> spliceForeignFileName
          hasForeign <- doesFileExist (spliceForeignPath request)
          foreignBytes <- if hasForeign then BS.readFile (spliceForeignPath request) else pure (encodeTree (foreignFilesTree []))
          createDirectoryIfMissing True (takeDirectory foreignTarget)
          BS.writeFile foreignTarget foreignBytes
          forM_ (compileFlatRoot config) $ \root -> do
            let resolveGroups starts modu =
                  let preparedGroups = prepareInstallUnit context availableExports bootUnits [moduleUnit {moduleUnitAst = modu, moduleUnitGroupStarts = starts}]
                   in map resolvedModuleSyntax (either failureModules resolvedModules (resolvePreparedUnit (installBuiltins context preparedGroups) preparedGroups))
                flat = Flatten.plainStars (taskPrimIdentity context) (Flatten.bindGroupNames resolveGroups (snd expanded) (fst expanded))
                write = writeFlatModule root config (taskModuleProvider context) ownPackage availableExports belowExports source flat
            -- The type check gives the types of the typed splices.
            if Flatten.hasTypedSpliceResult flat
              then modifyIORef' (runtimeFlatModules (lookupRuntime runtimes (sourceUnitId unit))) (Map.insert (sourceName source) write)
              else write Map.empty
          pure moduleUnit {moduleUnitAst = fst expanded, moduleUnitSpliceUses = preparedUses prepared, moduleUnitGroupStarts = snd expanded}
    -- True when the declarations can declare an instance: with an
    -- instance declaration, a standalone deriving declaration, or a
    -- deriving clause.
    -- The search does not go into expressions, because they cannot
    -- declare an instance.
    declaresInstances :: [Syntax.Decl] -> Bool
    declaresInstances = any instanceSyntax
    instanceSyntax :: forall value. (Data value) => value -> Bool
    instanceSyntax value
      | isJust (eqT @value @Syntax.InstanceDecl) = True
      | isJust (eqT @value @Syntax.StandaloneDerivingDecl) = True
      | isJust (eqT @value @Syntax.DerivingClause) = True
      | isJust (eqT @value @Syntax.Expr) = False
      | otherwise = or (gmapQ instanceSyntax value)
    -- The declarations above a splice as a module of their own, with no
    -- export list: the export list can name a declaration below. The
    -- module keeps the declaration groups of these declarations.
    prefixModuleUnit moduleUnit modu prefix starts =
      moduleUnit {moduleUnitAst = modu {Syntax.moduleHead = fmap (\header -> header {Syntax.moduleHeadExports = Nothing}) (Syntax.moduleHead modu), Syntax.moduleDecls = prefix}, moduleUnitGroupStarts = starts}
    checkPrefix importedTypes source moduleUnit modu prefix starts =
      let prefixUnit = prefixModuleUnit moduleUnit modu prefix starts
          prepared = prepareInstallUnit context availableExports bootUnits [prefixUnit]
       in case resolveUnitQuotes (quotePackageRename config resolvePackage) (installBuiltins context prepared) prepared of
            Left failure -> Left (T.pack ("The compiler cannot resolve the declarations above the splice. " <> renderResolveErrors mempty (failureErrors failure)))
            Right resolved ->
              let (checked, interface) = typecheckModuleSccWithInterface (unitTcConfig (taskPrimIdentity context) [source]) importedTypes resolved
                  errors = [("", diagnostic) | modu' <- checked, diagnostic <- tcModuleLocatedDiagnostics modu', diagSeverity (located diagnostic) == TcError]
               in if null errors
                    then Right interface
                    else Left (T.pack ("The compiler cannot check the declarations above the splice. " <> renderTypeErrors mempty errors))

-- | The configuration of the type checker for the modules of a unit and for
-- the boot files that they import.
unitTcConfig :: PackageId -> [SourceModule] -> TcConfig
unitTcConfig primIdentity sources = (primTcConfig primIdentity) {tcConfigUnboxStrictFields = unitUnboxStrictFields sources}
