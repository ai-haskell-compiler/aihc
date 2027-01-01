{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiWayIf #-}

-- | The tasks of a unit: resolve, splices, type check, and backend, with the
-- reuse of the artifacts of an earlier build.
module Aihc.Cli.Install.Units
  ( lookupRuntime,
    readDependencyResults,
    localReexportExports,
    aliasedExports,
    preparePackageUnit,
    runResolveUnit,
    taskModuleDocs,
    writeFlatText,
    completeInstanceFacts,
    importedModuleReaches,
    runTypeUnit,
    stampedTypeResult,
    runDesugarUnit,
    runBackendUnit,
    unitDesugarConfigs,
    unitDesugarFacts,
    InterfaceReader (..),
    readUnitInterfaces,
    unitFactsPath,
    unitsExternalDigests,
    unitResolveStampPath,
    unitStampPath,
    localReexportInputs,
    readResolveExports,
  )
where

import Aihc.Parser (ParserWarning (..))
import Aihc.Parser.Instances.Data ()
import Aihc.Cbor (decodeCbor)
import Aihc.Capi (moduleCapiWrappers, renderCapiStub)
import Aihc.Cli.DocArtifact (docArtifactName, encodeModuleDocs, readModuleDocs)
import Aihc.Doc.Table (ModuleDocs)
import Aihc.Cli.BuildCache (CacheFile (..), cacheKey, lookupEntries, publishEntry, recordHit, recordMiss, restoreEntry)
import Aihc.Cli.BuildStamp
  ( VisibleFacts, BackendStamp (..),
    FileStamp (..),
    TypeDigests (..),
    visibleDigests,
    visibleFact,
    ResolveStamp (..),
    StampBase (..),
    StampRoots,
    UnitStamp (..),
    bytesDigest,
    fileOfUsedPackage,
    filesMatchStamps,
    readStamp,
    stampExternalFiles,
    stampFiles,
    writeRecord,
    writeStamp,
  )
import Aihc.Cli.InterfaceSlice (UnitRoots (..), sliceDigest)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    ModuleFacts (..),
    importedFactEnv,
    makeModuleFacts,
    ModuleProvider,
    ModuleReach (..),
    ResolvedModuleFacts (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    interfaceInstanceProviders,
    moduleNameDirectory,
    groupReaches,
    providerInstanceFacts,
    providerInterfacePaths,
    providerModuleOrigin,
    providerOriginInterfacePath,
    providerPackageRoots,
    providerPackageRoot,
    providerPackagesOf,
    providerModuleNames,
    providerReadInterface,
    providerResolved,
    providerTyped,
    instanceReach,
    otherInstanceProviders,
    reachesInstanceProviders,
    reachModules,
    privateTypeArtifactName,
    readPrivateTypeArtifactFile,
    readTypeArtifactFile,
  )
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.StageReport
  ( Stage (..),
    addNativeStepTimes,
    addPassTimes,
    addStageTime,
    markStageReused,
    stageClockNSec,
    timeStage,
  )
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningFile (..))
import Aihc.Cli.TypeArtifact (TypeArtifact (..), encodeTypeArtifactParts)
import Aihc.Fc (DesugarConfig (..))
import Aihc.Fc qualified as Fc
import Aihc.Native (OptimizationLevel (O0))
import Aihc.Native.Emit (nativeStepName)
import Aihc.PackagePlan (lookupCoreProvider)
import Aihc.Parser.Syntax (ImportDecl (..), moduleName)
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
    ResolutionNamespace (..),
    ResolveWarning (..),
    ResolveFailure (..),
    ResolvedModule (..),
    SourceImport (..),
    SourceImportUse (..),
    lookupModuleExport,
    moduleExportKeys,
    moduleExportsFromList,
    modulesExporting,
    moduleExportsWithOrigins,
    moduleTopLevelName,
    prepareUnitWithAliases,
    prepareUnitWithBoots,
    preparedBuiltins,
    preparedOwnExports,
    resolvedBoots,
    resolvedModules,
    spanLocation,
    withResolveWarnings,
  )
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Resolve.Types (exactTerm, exactType)
import Aihc.Tc
  ( DataConInfo (..),
    DataTypeInfo (..),
    MergeCheck (..),
    ModuleOrigin,
    TcDiagnostic (..),
    TcConfig (tcConfigCoverage, tcConfigDerivingTables, tcConfigUnboxStrictFields),
    TcInterface (..),
    TcModuleIdentity (..),
    TcSeverity (..),
    InstanceFacts,
    addInstanceFacts,
    comparedInstanceFacts,
    emptyTcInterface,
    factEnvInterface,
    factEnvWithBoots,
    instanceFactsFromInterface,
    instanceFactsInterface,
    mergeTcInterfaces,
    partitionTcInterfaceByModule,
    renderTcErrorKind,
    tcInterfaceInstanceFacts,
    tcInterfaceWithoutInstanceFacts,
    tcModuleLocatedDiagnostics,
    typecheckImportedBoots,
    typecheckModuleSccWithFacts,
    typecheckModuleSccWithInterface,
  )
import Aihc.Tc.Share (PublishedInterface (..), publishTcInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Th.Flatten (FlatScope (..), flattenModule, renderFlatModule)
import Aihc.Th.Flatten qualified as Flatten
import Aihc.Th.Prepare (PreparedSplices (..), prepareSplices, resolveUnitQuotes)
import Aihc.Th.Quote (quoteImports, quotedModuleNames)
import Aihc.Th.Reify (exportedFixity)
import Aihc.Th.Run (foreignFilesTree)
import Aihc.Th.Splices (PackageFile (..), SpliceRequest (..), expandSplices, spliceForeignPath, spliceNameLookup, spliceResultsPath)
import Aihc.Th.Wire (encodeTree)
import Aihc.Th.Walk (gmapQ)
import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (newEmptyTMVarIO, TMVar, atomically, putTMVar, readTMVar, takeTMVar, tryReadTMVar)
import Control.DeepSeq (NFData (..), force)
import Control.Exception (SomeAsyncException, SomeException, evaluate, fromException, try, tryJust)
import Control.Monad (forM, forM_, join, unless, void, when, zipWithM)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit)
import Data.Data (Data)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.Either (fromRight)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (find, foldl', nub, partition, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.MonoidMap qualified as MonoidMap
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Typeable (eqT, (:~:) (Refl))
import GHC.IO.Exception (IOException (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (replaceExtension, takeDirectory, takeFileName, (<.>), (</>))
import System.IO.Unsafe (unsafeInterleaveIO)
import Aihc.Cli.Install.Types
  ( RecordedUnit (..), SameFacts (..), sameFacts, BackendPhaseTimings (..),
    ByModule,
    CompileObservation (..),
    FcModule (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageTaskContext (..),
    PendingBackend (..),
    PendingStamp (..),
    PhaseOutput (..),
    ResolveUnitResult (..),
    SourceModule (..),
    SourceUnit (..),
    TypeInput (..),
    LoadedModule (..),
    ParserWarnings,
    TypeUnitResult (..),
    UnitCheck (..),
    UnitFacts (..),
    UnitId (..),
    UnitRuntime (..),
    backendOptionsKey,
    coversModule,
    entryModuleName,
    frontendOptionsKey,
    ignoresAsserts,
    keepNativeIsKeepLir,
    keepsLirText,
    quotePackageRename,
    sourceName,
    stableHash,
    unitLabel,
  )
import Aihc.Cli.Install.Tools
  ( capiStubPaths,
    moduleOutputPaths,
    spliceForeignFileName,
  )
import Aihc.Cli.Install.Source
  ( builtinFunctionScope,
    byModuleFromList,
    byModuleLookupName,
    byModuleUnions,
    dependencyInputs,
    importedModuleExports,
    unitBuiltins,
    importedModuleFacts,
    findImportedModules,
    withWiredModules,
    externalTypedDigests,
    externalTypedFacts,
    importCanBeLocal,
    importSelects,
    isPrivateValue,
    moduleUsesImplicitPrelude,
    noTypeDigests,
    ownModules,
    primKinds,
    renderResolveErrors,
    renderTypeErrors,
    sourceDependencies,
    takePackageModuleUnits,
    takeUnitBootUnits,
    unitSourceHashes,
    unitUnboxStrictFields,
    unitUniqueBase,
    writeArtifact,
    writeTypeArtifact,
  )
import Aihc.Cli.Install.Backend
  ( ModuleFcTimes (..),
    compileUnitFcModules,
    desugarCheckedModules,
    measureTime,
    renderModuleFcTimes,
    withOtherTime,
  )

lookupRuntime :: Map.Map UnitId UnitRuntime -> UnitId -> UnitRuntime
lookupRuntime runtimes identifier =
  fromMaybe (error "missing unit runtime") (Map.lookup identifier runtimes)

readDependencyResults :: (UnitRuntime -> TMVar value) -> Map.Map UnitId UnitRuntime -> [UnitId] -> IO [value]
readDependencyResults select runtimes =
  -- One transaction reads all the results. A unit can have thousands of
  -- units below it, and a transaction costs more than a read.
  atomically . mapM (readTMVar . select . lookupRuntime runtimes)

-- | Add the local module aliases of the package to the exports. The
-- identities of the entities do not change. See 'packageLocalReexports'.
localReexportExports :: PackageTaskContext -> ModuleExports -> ModuleExports
localReexportExports context = aliasedExports (taskResolvePackage context) (taskLocalReexports context)

-- | Add the module aliases of a package to the exports. The map goes from
-- the alias to its original module of the package.
aliasedExports :: Package -> Map.Map Text Text -> ModuleExports -> ModuleExports
aliasedExports package aliases exports
  | Map.null aliases = exports
  | otherwise =
      moduleExportsWithOrigins [(ModuleKey package name, (packageId package, original)) | (name, original) <- Map.toList aliases] $
        moduleExportsFromList
          [ (ModuleKey package name, scope)
          | (name, original) <- Map.toList aliases,
            Just scope <- [lookupModuleExport (ModuleKey package original) exports]
          ]
          <> exports

-- | Add the local module aliases of the package to the facts of each
-- module. See 'packageLocalReexports'.
localReexportFacts :: PackageTaskContext -> ByModule value -> ByModule value
localReexportFacts context = aliasedFacts (taskResolvePackage context) (taskLocalReexports context)

-- | Add the module aliases of a package to the facts of each module, as
-- 'aliasedExports' does for the exports.
aliasedFacts :: Package -> Map.Map Text Text -> ByModule value -> ByModule value
aliasedFacts package aliases facts
  | Map.null aliases = facts
  | otherwise =
      byModuleUnions
        [ byModuleFromList
            [ (ModuleKey package name, value)
            | (name, original) <- Map.toList aliases,
              Just value <- [lookup package (byModuleLookupName original facts)]
            ],
          facts
        ]

-- | The stamp input of the local module aliases of the package. A package
-- with no aliases has no input, thus its stamps do not change.
localReexportInputs :: PackageTaskContext -> [(Text, Text)]
localReexportInputs context =
  [("options:reexports", T.pack (show (taskLocalReexports context))) | not (Map.null (taskLocalReexports context))]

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

runResolveUnit :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> UnitRuntime -> IO ()
runResolveUnit context runtimes runtime = do
  dependencyResults <- readDependencyResults runtimeResolveResult runtimes (sourceUnitDependencies unit)
  let storePath = taskStorePath context
      resolvePackage = taskResolvePackage context
      verbose = compileVerbose config
      sources = sourceUnitSources unit
      unitNames = map sourceName sources
      imports = concatMap sourceDependencies sources
      dependencies = withWiredModules imports
      -- The scopes that the unit sees are those of its earlier resolve. The key
      -- of the stamp of the package has the state of the other packages.
      unchanged = [recorded | recorded <- maybe [] pure (runtimeRecorded runtime), recordedOwnSame recorded, all resolveUnitSame dependencyResults]
  visibleModules <- (if null unchanged then id else unsafeInterleaveIO) (findImportedModules (taskModuleProvider context) resolvePackage unitNames imports)
  -- The recorded stamp names the files that the splices read. If the splices
  -- now read different files, a different input of the stamp also changed.
  recordedFiles <-
    if unitHasSplices
      then maybe [] (recordedDependentFiles . resolveStampInputs) <$> readStamp (storePath </> unitResolveStampPath unit)
      else pure []
  recordedFileInputs <- dependentFileInputs context recordedFiles
  let dependencyExports = importedModuleExports visibleModules
      externalResolved = importedModuleFacts visibleModules
      dependencyScopeHashes = byModuleFromList [(key, resolvedModuleScopeDigest facts) | (key, facts) <- externalResolved]
      availableExports = localReexportExports context (mconcat (map resolveUnitExports dependencyResults) <> dependencyExports)
      availableScopeHashes = localReexportFacts context (byModuleUnions (map resolveUnitScopeHashes dependencyResults ++ [dependencyScopeHashes]))
      scopeInputs = dependencyInputs "scope:" resolvePackage unitNames dependencies availableScopeHashes
      sourceHashes = unitSourceHashes sources
      codeBelow =
        T.pack . stableHash . map TE.encodeUtf8 . Set.toAscList . Set.fromList $
          map resolveUnitCodeDigest dependencyResults <> map (resolvedModuleCodeDigest . snd) externalResolved
      spliceInputsWith fileInputs = if unitHasSplices then ("code:below", codeBelow) : fileInputs else []
      codeDigestWith fileInputs = T.pack (stableHash (map TE.encodeUtf8 (packageIdText (packageId resolvePackage) : codeBelow : concat [[name, value] | (name, value) <- sourceHashes <> fileInputs])))
      inputsWith fileInputs =
        sortOn fst $
          sourceHashes
            <> scopeInputs
            <> [docsFormatInput]
            <> spliceInputsWith fileInputs
            <> localReexportInputs context
            <> [("options:frontend", taskFrontendOptionsKey context)]
      resolvePath source = sourceModuleDirectory source </> "resolve.cbor"
      docsPath source = sourceModuleDirectory source </> docArtifactName
      stampPath = storePath </> unitResolveStampPath unit
      dependenciesSucceeded = all resolveUnitSuccess dependencyResults && all (resolvedModuleSuccess . snd) externalResolved
      sameScopes scopes = maybe False ((== scopes) . recordedScopes) (runtimeRecorded runtime)
  -- This task owns the parse trees from here: they leave with the type
  -- input, and nothing else holds them.
  bootUnits <- takeUnitBootUnits resolvePackage sources
  let expand = do
        (loaded, parsedModules) <- parseModules
        (,) loaded
          <$> (if unitHasSplices then timeStage (runtimeClock runtime) StageSplice else id)
            (expandUnitSplices context runtimes unit availableExports bootUnits sources parsedModules)
      parseModules = timeStage (runtimeClock runtime) StageParse (takePackageModuleUnits resolvePackage sources)
  let inputs = inputsWith recordedFileInputs
      reuseResolve = reuseResolveUnit (taskStampRoots context) storePath stampPath inputs resolvePackage (map resolvePath sources)
  -- The stamp check comes before the parse of the declarations. A stamp
  -- is written only after a resolve without parse errors, and its inputs
  -- include the digest of each source. Thus a stamp that agrees shows
  -- that the parse has no errors, and a no-change build parses no
  -- declarations.
  reused <- case unchanged of
    recorded : _ -> do
      exports <- unsafeInterleaveIO (readResolveExports storePath resolvePackage (map resolvePath sources))
      pure (Just (exports, recordedScopes recorded))
    []
      | dependenciesSucceeded -> reuseResolve `orFromCache` reuseFromCache context (resolveCacheKey context unit inputs) stampPath reuseResolve
      | otherwise -> pure Nothing
  (result, typeInput) <- case reused of
    Just (unitExports, scopeHashes) -> do
      verbose ("Reuse resolve context: " <> T.unpack (unitLabel unit))
      markStageReused (runtimeClock runtime) StageResolve
      -- The parse and the splices of a unit with reused resolve artifacts
      -- run only when the type-check task cannot reuse the type
      -- artifacts. Each splice can start a build of a splice package and
      -- an engine, and a reused unit does not use their results. The
      -- trees of a large package also do not fit in a small heap.
      when (null unchanged) $
        void (evaluate (codeDigestWith recordedFileInputs))
      pure
        ( ResolveUnitResult
            { resolveUnitExports = unitExports,
              resolveUnitScopeHashes = ownModules resolvePackage scopeHashes,
              resolveUnitCodeDigest = codeDigestWith recordedFileInputs,
              resolveUnitSame = not (null unchanged) || sameScopes scopeHashes,
              resolveUnitSpliceInputs = spliceInputsWith recordedFileInputs,
              resolveUnitParseDiagnostics = [],
              resolveUnitErrors = [],
              resolveUnitSuccess = True,
              resolveUnitSplicesMissing = False
            },
          TypeInputDeferred bootUnits (bimap (map loadedModuleWarnings) fst <$> expand)
        )
    Nothing -> do
      -- A splice above a module with an error does not get the facts of that
      -- module. Its failure would hide the error. Thus, the splices of the
      -- unit do not run, and the unit gives no errors of its own. The units
      -- above it also give no errors, because they do not see the names from
      -- these splices.
      let missingBelow = any resolveUnitSplicesMissing dependencyResults
      splicesMissing <-
        if unitHasSplices && not missingBelow
          then (\types -> not dependenciesSucceeded || not (all typeUnitSuccess types)) <$> readDependencyResults runtimeTypeResult runtimes (sourceUnitDependencies unit)
          else pure missingBelow
      (loaded, (packageModules, dependentFiles)) <- if splicesMissing then fmap (,[]) <$> parseModules else expand
      fileInputs <- dependentFileInputs context dependentFiles
      let parseDiagnostics = concatMap loadedModuleDiagnostics loaded
          parserWarnings = map loadedModuleWarnings loaded
          parseSuccess = null parseDiagnostics
          prepared = prepareInstallUnit context availableExports bootUnits packageModules
          unitExports = preparedOwnExports prepared
          modulesBelow = concat [map sourceName (sourceUnitSources (runtimeUnit (lookupRuntime runtimes dependency))) | dependency <- sourceUnitDependencies unit]
          wired = unitBuiltins resolvePackage (modulesBelow <> Map.keys (taskLocalReexports context)) visibleModules prepared
          outcome = resolveUnitQuotes (quotePackageRename config resolvePackage) wired prepared
          errors = if splicesMissing then [] else either failureErrors (const []) outcome
          success = not splicesMissing && parseSuccess && dependenciesSucceeded && null errors
      scopeHashes <-
        if success
          then do
            digests <- forM sources $ \source -> writeArtifact verbose unitExports resolvePackage (taskStoreKey context) source
            forM_ (zip sources packageModules) $ \(source, moduleUnit) ->
              BL.writeFile (storePath </> docsPath source) (encodeModuleDocs (sourceModuleDocs source (moduleUnitSource moduleUnit) (moduleUnitAst moduleUnit)))
            files <- stampFiles (taskStampRoots context) (map resolvePath sources <> map docsPath sources)
            let newInputs = inputsWith fileInputs
            writeStamp stampPath ResolveStamp {resolveStampInputs = newInputs, resolveStampScopes = Map.fromList digests, resolveStampFiles = files}
            publishToCache context (resolveCacheKey context unit newInputs) stampPath files
            pure (Map.fromList digests)
          else pure Map.empty
      -- The type-check task of the unit can start much later than this
      -- task, because the resolves run ahead of the type checks. Each
      -- unresolved part of the trees keeps the resolve environment, the
      -- scopes, and the parse trees of the unit until then. Thus, make the
      -- trees complete before the type input goes to the type-check task.
      forM_ (either (const []) (\resolved -> resolvedModules resolved <> resolvedBoots resolved) outcome) $ \resolved ->
        evaluate (rnf (resolvedModuleSyntax resolved))
      codeDigest <- evaluate (codeDigestWith fileInputs)
      pure
        ( ResolveUnitResult
            { resolveUnitExports = unitExports,
              resolveUnitScopeHashes = ownModules resolvePackage scopeHashes,
              resolveUnitCodeDigest = codeDigest,
              resolveUnitSame = success && sameScopes scopeHashes,
              resolveUnitSpliceInputs = spliceInputsWith fileInputs,
              resolveUnitParseDiagnostics = parseDiagnostics,
              resolveUnitErrors = errors,
              resolveUnitSuccess = success,
              resolveUnitSplicesMissing = splicesMissing
            },
          either (TypeInputUnresolved parserWarnings) (TypeInputResolved parserWarnings) outcome
        )
  atomically $ do
    putTMVar (runtimeResolveResult runtime) result
    putTMVar (runtimeTypeInput runtime) typeInput
  where
    config = taskModuleCompileConfig context
    unit = runtimeUnit runtime
    unitHasSplices = isJust (compileSplices config) && any (isJust . sourceModuleSpliceRequest) (sourceUnitSources unit)

-- | The stamp inputs of a unit that every unit has for the format of the
-- documentation artifact. A change of only a comment does not compile a
-- unit without a splice again.
docsFormatInput :: (Text, Text)
docsFormatInput = ("docs:format", "1")

-- | The stamp inputs for the files that the splices of a unit gave to
-- @addDependentFile@. An input key is @file:@ and the path of the file. The
-- input of a file that the build cannot read has no digest.
dependentFileInputs :: PackageTaskContext -> [FilePath] -> IO [(Text, Text)]
dependentFileInputs context paths =
  forM paths $ \path -> do
    stamped <- try (stampExternalFiles (taskStampRoots context) [path])
    let digest = either (\failure -> const "" (failure :: IOException)) (T.concat . map fileStampDigest) stamped
    pure ("file:" <> T.pack path, digest)

-- | The files that the @file:@ inputs of a recorded stamp name.
recordedDependentFiles :: [(Text, Text)] -> [FilePath]
recordedDependentFiles inputs = [T.unpack path | (key, _) <- inputs, Just path <- [T.stripPrefix "file:" key]]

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
            let flat = Flatten.plainStars (taskPrimIdentity context) (fst expanded)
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

-- | The warnings of the parser for each module of the unit, in the order of
-- its sources.
typeInputParserWarnings :: TypeInput -> [ParserWarnings]
typeInputParserWarnings typeInput =
  case typeInput of
    TypeInputResolved warnings _ -> warnings
    TypeInputUnresolved warnings _ -> warnings
    TypeInputParsed _ warnings _ -> warnings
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

-- | The type facts that the modules of a unit import: the facts of the
-- units below it and of the dependency packages.
unitImportedTypes :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> SourceUnit -> IO TcInterface
unitImportedTypes context runtimes unit = do
  dependencyResults <- readDependencyResults runtimeTypeResult runtimes (sourceUnitDependencies unit)
  let provider = taskModuleProvider context
      resolvePackage = taskResolvePackage context
      sources = sourceUnitSources unit
      unitNames = map sourceName sources
      dependencies = withWiredModules (concatMap sourceDependencies sources)
  externalTyped <- externalTypedFacts provider resolvePackage unitNames dependencies
  dependencyFacts <- mapM typeUnitFacts dependencyResults
  (importedInstances, _) <- importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped
  let reaches = importedModuleReaches (taskLocalReexports context) resolvePackage unitNames dependencies dependencyFacts externalTyped
  -- A splice needs one interface, so this merges the facts of each module
  -- that the unit can refer to.
  pure $
    factEnvInterface
      (importedFactEnv (reachModules reaches) importedInstances)

-- | The instance facts that a unit sees from the units below it and from
-- the dependency packages, and the modules that declare these instances.
-- The facts of the units are in the order of 'sourceUnitDependencies'.
--
-- A unit that is checked in this build has all the instance facts that it
-- sees. The function starts with the largest of these facts. Then it adds the
-- own facts of the units that this unit does not have below it. Thus the
-- cost does not depend on the number of all units below. If each dependency
-- reused its artifacts, the function takes the own facts of each unit below.
--
-- The facts of the dependency packages come from the providers of the
-- modules that the unit imports, which can be in packages below the
-- dependencies. A provider gives all the facts of its unit. Thus, when the
-- largest facts have each of these providers, they have all of these facts.
importedInstanceFacts :: ModuleProvider -> Map.Map UnitId UnitRuntime -> Package -> SourceUnit -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> IO (InstanceFacts, Set.Set InstanceProvider)
importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped =
  completeInstanceFacts provider resolvePackage unitBelow ownFacts unit (zip (sourceUnitDependencies unit) dependencyFacts) externalTyped
  where
    unitBelow = sourceUnitBelow . runtimeUnit . lookupRuntime runtimes
    ownFacts missing = do
      results <- readDependencyResults runtimeTypeResult runtimes missing
      mapM (fmap unitFactsOwnInstanceInterface . typeUnitFacts) results

-- | 'importedInstanceFacts' for a caller that keeps its units in a different
-- form. The arguments give the units below a unit, and the own instance
-- facts of units.
completeInstanceFacts :: ModuleProvider -> Package -> (UnitId -> IntSet.IntSet) -> ([UnitId] -> IO [TcInterface]) -> SourceUnit -> [(UnitId, UnitFacts)] -> [(ModuleKey, TypedModuleFacts)] -> IO (InstanceFacts, Set.Set InstanceProvider)
completeInstanceFacts provider resolvePackage unitBelow ownFacts unit dependencyFacts externalTyped = do
  own <- ownFacts (map UnitId (IntSet.toAscList missing))
  let baseProviders = maybe Set.empty (\(_, _, facts) -> unitFactsInstanceProviders facts) base
      baseFacts = fmap (\(_, facts, _) -> facts) base
      visibleProviders = addExternalProviders (maybe Map.empty (\(_, _, facts) -> modulesBelow facts) base) baseProviders
  start <-
    if Set.size visibleProviders == Set.size baseProviders
      then pure (fromMaybe (instanceFactsFromInterface emptyTcInterface) baseFacts)
      else do
        external <- providerInstanceFacts provider (addExternalProviders Map.empty Set.empty)
        pure (maybe external (`addInstanceFacts` instanceFactsInterface external) baseFacts)
  pure
    ( foldl' addInstanceFacts start own,
      foldl' addProviders visibleProviders (map interfaceInstanceProviders own)
    )
  where
    -- A dependency that is below a different dependency adds no facts.
    belowDependencies = IntSet.unions [unitBelow dependency | (dependency, _) <- dependencyFacts]
    topDependencies = [dependency | dependency@(UnitId identifier, _) <- dependencyFacts, not (identifier `IntSet.member` belowDependencies)]
    -- The units that a dependency with complete facts covers, these facts,
    -- and all facts of the dependency.
    base =
      listToMaybe . sortOn (\(covered, _, _) -> Down (IntSet.size covered)) $
        [ (IntSet.insert identifier (unitBelow dependency), complete, facts)
        | (dependency@(UnitId identifier), facts) <- topDependencies,
          Just complete <- [unitFactsInstances facts]
        ]
    missing = maybe id (\(covered, _, _) -> (`IntSet.difference` covered)) base (sourceUnitBelow unit)
    -- The providers that the modules of the dependency packages add to the
    -- given providers.
    --
    -- A unit sees the providers of each module below it. Thus a module that
    -- is below the unit of the given providers adds nothing, and nor does a
    -- module that is one of these providers.
    addExternalProviders below start =
      foldl' addDependency (addProviders start external) [unitFactsInstanceProviders facts | (_, facts) <- topDependencies]
      where
        external
          | Map.null below = reachesInstanceProviders newModules
          | otherwise = Set.fromList (otherInstanceProviders below newModules)
        newModules =
          [ reach
          | (_, facts) <- externalTyped,
            let reach = typedModuleReach facts
                (name, package) = reachOrigin reach,
            not (Set.member (TcModuleIdentity package name) start)
          ]
        addDependency known providers
          | providers `Set.isSubsetOf` known = known
          | otherwise = addProviders known (otherProviders providers)
    -- Almost always the set has the new providers already. Then the result
    -- is the same object.
    addProviders known providers
      | providers `Set.isSubsetOf` known = known
      | Set.null known = providers
      | otherwise = Set.union known providers
    -- The modules of a unit and each module below them. See 'instanceReach'.
    modulesBelow facts =
      case concatMap (Map.elems . snd) (MonoidMap.toList (unitFactsReach facts)) of
        reach : _ -> instanceReach reach
        [] -> Map.empty
    -- The providers of the other packages. The package is the first part of
    -- a provider, so the providers of one package are next to each other.
    otherProviders providers =
      let (before, rest) = Set.spanAntitone ((< packageId resolvePackage) . moduleIdentityPackage) providers
       in Set.union before (Set.dropWhileAntitone ((== packageId resolvePackage) . moduleIdentityPackage) rest)

-- | The reach of each module that the modules of a unit import. Every
-- package that holds an imported module contributes its module: the keys
-- of the facts carry the package, so the modules of two packages with one
-- name do not collide.
importedModuleReaches :: Map.Map Text Text -> Package -> [Text] -> [(Maybe Text, Text)] -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> [ModuleReach]
importedModuleReaches aliases resolvePackage unitNames dependencies dependencyFacts externalTyped =
  Map.elems
    ( Map.fromList
        [ ((package, name), reach)
        | dependency@(_, name) <- dependencies,
          (package, reach) <- byModuleLookupName name availableReach,
          importSelects resolvePackage unitNames dependency package
        ]
    )
  where
    dependencyReach = byModuleFromList [(key, typedModuleReach facts) | (key, facts) <- externalTyped]
    availableReach = aliasedFacts resolvePackage aliases (byModuleUnions (map unitFactsReach dependencyFacts ++ [dependencyReach]))

-- | The exports and scope digests of a unit whose resolve artifacts were
-- built from the same inputs, if the artifacts are the ones the stamp
-- recorded.
reuseResolveUnit :: StampRoots -> FilePath -> FilePath -> [(Text, Text)] -> Package -> [FilePath] -> IO (Maybe (ModuleExports, Map.Map Text Text))
reuseResolveUnit roots storePath stampPath inputs resolvePackage artifactPaths = do
  stamp <- readStamp stampPath
  case stamp of
    Just recorded | resolveStampInputs recorded == inputs -> do
      current <- filesMatchStamps roots (resolveStampFiles recorded)
      if not current
        then pure Nothing
        else do
          -- The digests of the files agree with the stamp, and the
          -- inputs of the stamp name the compiler. Thus the files are
          -- artifacts of this compiler, and the decode does not fail. It is
          -- lazy, because only a unit that compiles uses the exports.
          exports <- readResolveExports storePath resolvePackage artifactPaths
          pure (Just (exports, resolveStampScopes recorded))
    _ -> pure Nothing

-- | The exports in the resolve artifacts at the paths. The decode is lazy.
readResolveExports :: FilePath -> Package -> [FilePath] -> IO ModuleExports
readResolveExports storePath package artifactPaths = do
  contents <- forM artifactPaths $ \path -> (,) path <$> BS.readFile (storePath </> path)
  let artifacts =
        [ either (\problem -> error ("Invalid resolve artifact " <> path <> ": " <> problem)) id (decodeResolveArtifact bytes)
        | (path, bytes) <- contents
        ]
  pure (moduleExportsFromList [(ModuleKey package (resolveArtifactModuleName artifact), resolveArtifactExports artifact) | artifact <- artifacts])

-- | The type input of a unit without splices whose resolve artifacts are
-- reused.
unitTypeInput :: PackageTaskContext -> SourceUnit -> IO TypeInput
unitTypeInput context unit = do
  bootUnits <- takeUnitBootUnits package sources
  pure (TypeInputDeferred bootUnits (bimap (map loadedModuleWarnings) id <$> takePackageModuleUnits package sources))
  where
    package = taskResolvePackage context
    sources = sourceUnitSources unit

-- | The digests of the modules that a unit imports from other packages.
unitExternalDigests :: PackageTaskContext -> SourceUnit -> IO [(ModuleKey, TypedModuleDigests)]
unitExternalDigests context unit = unitsExternalDigests context [unit]

-- | The digests of the modules that some units import from other packages,
-- each module one time.
unitsExternalDigests :: PackageTaskContext -> [SourceUnit] -> IO [(ModuleKey, TypedModuleDigests)]
unitsExternalDigests context units =
  externalTypedDigests (taskModuleProvider context) (taskResolvePackage context) (map sourceName sources) (withWiredModules imports)
  where
    sources = concatMap sourceUnitSources units
    imports = case units of
      [_] -> concatMap sourceDependencies sources
      _ -> Set.toAscList (Set.fromList (concatMap sourceDependencies sources))

-- | The warnings and the SOURCE imports in the warning file of a unit.
storedUnitWarnings :: PackageTaskContext -> SourceUnit -> IO ([Warning], [StoredSourceImport])
storedUnitWarnings context unit = do
  WarningFile warnings sourceImports <- readWarningFile (taskStorePath context </> unitWarningsPath unit)
  pure (warnings, sourceImports)

-- | The type-check task of a unit. The result is its desugar step. See
-- 'runtimeDesugarInput'.
runTypeUnit :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> UnitRuntime -> IO (IO (IO (Maybe PendingBackend)))
runTypeUnit context runtimes runtime = do
  resolvedOutput <- atomically (readTMVar (runtimeResolveResult runtime))
  -- The modules of the unit are this task's to check and then drop.
  typeInput <- atomically (takeTMVar (runtimeTypeInput runtime))
  step <- newIORef (pure (pure Nothing))
  dependencyResults <- readDependencyResults runtimeTypeResult runtimes (sourceUnitDependencies unit)
  dependencyResolveResults <- readDependencyResults runtimeResolveResult runtimes (sourceUnitDependencies unit)
  let below = minimum (SameFacts : map typeUnitSame dependencyResults)
      settled = all typeUnitSettled dependencyResults
      -- The unit has no splice, thus it cannot name a private value. The
      -- facts do not show a change of an optimizer interface. Such a change
      -- can also come from an earlier build that failed. Thus a unit whose
      -- objects used an interface compares its own stamps.
      unchanged =
        [ recorded
        | recorded <- maybe [] pure (runtimeRecorded runtime),
          recordedOwnSame recorded,
          resolveUnitSame resolvedOutput,
          all resolveUnitSame dependencyResolveResults,
          below /= FactsDiffer,
          not (recordedInterfaces recorded)
        ]
  case unchanged of
    recorded : _ -> do
      external <- unsafeInterleaveIO (unitExternalDigests context unit)
      let visible =
            visibleFact (packageIdText (packageId (taskResolvePackage context))) (unitLabel unit) (recordedOwnTypes recorded)
              <> mconcat (map typeUnitVisible (topDependencyResults runtimes unit dependencyResults) <> map (typedDigestVisible . snd) external)
      stamped <- stampedTypeResult context runtimes runtime resolvedOutput visible (if below == SameFacts then recordedTypes recorded else visibleDigests visible) (recordedWarnings recorded)
      atomically (putTMVar (runtimeTypeResult runtime) stamped {typeUnitSame = below, typeUnitSettled = settled})
    [] -> checkTypeUnit context runtimes runtime resolvedOutput (UnitCheckFirst step) typeInput
  -- A unit that reused its type artifacts did no type check.
  result <- atomically (tryReadTMVar (runtimeTypeResult runtime))
  when (maybe False (not . Set.null . typeUnitReused) result) $
    markStageReused (runtimeClock runtime) StageTypeCheck
  readIORef step
  where
    unit = runtimeUnit runtime

-- | The results of the dependencies of a unit that are not below a different
-- dependency. The second list has the results of all dependencies.
topDependencyResults :: Map.Map UnitId UnitRuntime -> SourceUnit -> [TypeUnitResult] -> [TypeUnitResult]
topDependencyResults runtimes unit results =
  [result | (UnitId dependency, result) <- zip (sourceUnitDependencies unit) results, not (dependency `IntSet.member` belowDependencies)]
  where
    belowDependencies = IntSet.unions [sourceUnitBelow (runtimeUnit (lookupRuntime runtimes dependency)) | dependency <- sourceUnitDependencies unit]

-- | The type result of a unit that the stamp of the package shows to be
-- unchanged. The arguments after the result of the resolver are the table of
-- the visible facts, the digests of that table, and whether the warning file
-- of the unit has an entry.
--
-- The unit reads its artifacts only when a unit above needs its facts.
stampedTypeResult :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> UnitRuntime -> ResolveUnitResult -> VisibleFacts -> TypeDigests -> Bool -> IO TypeUnitResult
stampedTypeResult context runtimes runtime resolved visible digests hasWarnings = do
  once <- newMemo
  let unit = runtimeUnit runtime
      -- The type-check task of the unit, with its own variable for the
      -- result.
      facts = do
        output <- newEmptyTMVarIO
        typeInput <- unitTypeInput context unit
        checkTypeUnit context runtimes runtime {runtimeTypeResult = output} resolved UnitCheckUnchanged typeInput
        atomically (readTMVar output) >>= typeUnitFacts
  (warnings, sourceImports) <- if hasWarnings then storedUnitWarnings context unit else pure ([], [])
  pure
    TypeUnitResult
      { typeUnitVisible = visible,
        typeUnitDigests = digests,
        typeUnitFacts = once () facts,
        typeUnitDiagnostics = [],
        typeUnitWarnings = warnings,
        typeUnitSourceImports = sourceImports,
        typeUnitWritten = Set.empty,
        typeUnitReused = Set.fromList (map sourceName (sourceUnitSources unit)),
        typeUnitSuccess = True,
        typeUnitSettled = True,
        typeUnitSame = SameFacts,
        typeUnitFromStamp = True
      }

-- | The type-check task of a unit with its type input. A deferred input
-- first tries to reuse the type artifacts. If it cannot, the task runs the
-- splices and starts again with the modules that they give.
checkTypeUnit :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> UnitRuntime -> ResolveUnitResult -> UnitCheck -> TypeInput -> IO ()
checkTypeUnit context runtimes runtime resolvedOutput check typeInput = do
  dependencyResults <- readDependencyResults runtimeTypeResult runtimes (sourceUnitDependencies unit)
  dependencyResolveResults <- readDependencyResults runtimeResolveResult runtimes (sourceUnitDependencies unit)
  let storePath = taskStorePath context
      resolvePackage = taskResolvePackage context
      primIdentity = taskPrimIdentity context
      provider = taskModuleProvider context
      verbose = compileVerbose config
      sources = sourceUnitSources unit
      unitNames = map sourceName sources
      hasSplice = any (isJust . sourceModuleSpliceRequest) sources
      imports = concatMap sourceDependencies sources
      dependencies = withWiredModules imports
  -- An unchanged unit needs the modules only to check a boot file.
  visibleModules <- unlessUnchanged (findImportedModules provider resolvePackage unitNames imports)
  -- The stamp check needs only the digests of the imported modules. The
  -- task reads their facts only when it checks the unit, and the facts of
  -- a reused unit are read only when a unit above needs them. Thus a
  -- build with no change reads no facts.
  externalDigests <- unlessUnchanged (unitExternalDigests context unit)
  -- The result of a splice can name a module that the unit does not
  -- import, with its package. The check needs the facts of that module.
  --
  -- The splices of a deferred input did not run. The task uses the
  -- modules that the recorded stamp names. If the splices give different
  -- modules, other inputs of the stamp also changed.
  exactTyped <-
    if hasSplice
      then do
        exactKeys <- case typeInput of
          TypeInputDeferred _ _ -> do
            recorded <- readStamp (storePath </> unitStampPath unit)
            pure (maybe [] (recordedExactKeys . unitStampInputs) recorded)
          _ -> pure (exactModuleKeys resolvePackage unitNames (typeInputExactNames typeInput))
        unitExactTypedFacts context runtimes exactKeys
      else pure []
  let dependencyExports = importedModuleExports visibleModules
      externalResolved = importedModuleFacts visibleModules
      dependencyScopeHashes = byModuleFromList [(key, resolvedModuleScopeDigest facts) | (key, facts) <- externalResolved]
      exactInputs = [("exact:" <> packageIdText (packageId package) <> ":" <> name, typeDigestFull (typedModuleTypeDigests facts)) | (ModuleKey package name, facts) <- exactTyped]
      availableExports = localReexportExports context (mconcat (map resolveUnitExports dependencyResolveResults) <> dependencyExports)
      availableScopeHashes = localReexportFacts context (byModuleUnions (map resolveUnitScopeHashes dependencyResolveResults ++ [dependencyScopeHashes]))
      sourceHashes = unitSourceHashes sources
      scopeInputs = dependencyInputs "scope:" resolvePackage unitNames dependencies availableScopeHashes
      -- The facts that the unit can read: those of each unit below it, and
      -- those of each module that it imports from a store package. The table
      -- does not have the import structure, see 'VisibleFacts'. The digests
      -- of the scopes cover the names that each import gives.
      -- A dependency that is below a different dependency adds no entries.
      visibleBelow = mconcat (map typeUnitVisible topResults <> map (typedDigestVisible . snd) externalDigests)
      topResults = topDependencyResults runtimes unit dependencyResults
      visibleTypes = visibleDigests visibleBelow
      -- The result of a splice can name a private value of a module below, so
      -- a unit with a splice needs all facts.
      factInputs = [("facts", (if hasSplice then typeDigestFull else typeDigestPublic) visibleTypes)]
      -- The comparison is for the table and not only for the facts of the
      -- unit: a new import of the unit adds entries for the units above.
      sameWith own = case runtimeRecorded runtime of
        Just recorded -> sameFacts (visibleDigests (visibleWith own)) (recordedTypes recorded)
        Nothing -> FactsDiffer
      visibleWith own = visibleFact (packageIdText (packageId resolvePackage)) (unitLabel unit) own <> visibleBelow
      inputs =
        sortOn fst $
          sourceHashes
            <> scopeInputs
            <> factInputs
            <> exactInputs
            <> [docsFormatInput]
            <> resolveUnitSpliceInputs resolvedOutput
            <> localReexportInputs context
            <> [ ("options:frontend", taskFrontendOptionsKey context),
                 ("options:extensions", T.pack (show (map sourceModuleExtensions sources)))
               ]
      typePath source = sourceModuleDirectory source </> "type.cbor"
      privatePath source = sourceModuleDirectory source </> privateTypeArtifactName
      factsPath = unitFactsPath unit
      stampPath = storePath </> unitStampPath unit
      -- The desugar step of this task writes the optimizer interface of
      -- each module, so a unit that is reused must still have it: the
      -- modules below it read it.
      interfacePaths =
        [ path
        | compileModuleInterfaces config,
          not (compileNoCode config),
          source <- sources,
          let path = outputInterfacePath (moduleOutputPaths "" (compileTarget config) (sourceName source))
        ]
      warningsPath = unitWarningsPath unit
      -- The splices of a module write its foreign source files. A unit
      -- that is reused does not run its splices, so it must still have
      -- these files: the end of the build compiles them.
      foreignPaths = [sourceModuleDirectory source </> spliceForeignFileName | source <- sources, isJust (sourceModuleSpliceRequest source)]
      frontendFiles = factsPath : map typePath sources <> map privatePath sources <> interfacePaths <> foreignPaths <> [warningsPath | taskWarnings context]
      dependencySuccess = all typeUnitSuccess dependencyResults && all (typedDigestSuccess . snd) externalDigests
      resolveSuccess = resolveUnitSuccess resolvedOutput
      -- Whether the optimizer interfaces of the units below do not change
      -- any more in this build.
      settledBelow = all typeUnitSettled dependencyResults && all (typedDigestSettled . snd) externalDigests
      externalFiles stamp = maybe [] backendStampExternalFiles (if compileNoCode config then Nothing else unitStampBackend stamp)
      -- A desugar task below this unit can still write a new optimizer
      -- interface, and the objects of this unit can hold a body from the
      -- old one. Then the desugar task of this unit checks the interfaces.
      checksLater stamp = not settledBelow && not (null (externalFiles stamp))
      withExternalFiles stamp = withCurrentInterfaces context unit stamp (externalFiles stamp)
  let reuseType = do
        recorded <- reuseTypeUnit config (taskBackendOptionsKey context) (taskStampRoots context) stampPath inputs
        case recorded of
          Just stamp | not (checksLater stamp) -> withExternalFiles stamp
          _ -> pure recorded
      -- A unit from the build cache replaces the objects of the unit in
      -- the package directory. The archive of the package must then
      -- follow them, so the unit counts as written. A unit with the
      -- artifacts that are already in the directory is reused.
      reuseInPlace = fmap (,False) <$> reuseType
      restoreFromCache = fmap (,True) <$> reuseFromCache context (unitCacheKey context unit inputs) stampPath reuseType
      isFirst = case check of
        UnitCheckFirst _ -> True
        UnitCheckAgain _ _ -> False
        UnitCheckUnchanged -> False
      -- Write the flat text of the modules that wait for this check.
      writeFlatModules types = do
        waiting <- atomicModifyIORef' (runtimeFlatModules runtime) (Map.empty,)
        forM_ (Map.toList waiting) $ \(name, write) -> write (Map.findWithDefault Map.empty name types)
  -- A reused unit has no checked tree, and the tree gives the types for the
  -- flat text. An unchanged unit has no splice, thus no text waits for it.
  flatWaits <- not . Map.null <$> readIORef (runtimeFlatModules runtime)
  reused <-
    if
      | UnitCheckUnchanged <- check -> fmap (,False) <$> readStamp stampPath
      | isFirst && resolveSuccess && dependencySuccess && not flatWaits -> reuseInPlace `orFromCache` restoreFromCache
      | otherwise -> pure Nothing
  let -- The facts of what the unit imports, read now. With the stamp of a
      -- reused unit, the result is the facts of the unit, for a unit
      -- above that checks its modules. Without a stamp, the task checks
      -- the unit and gives its results.
      factsTask reusedStamp = do
        externalTyped <- externalTypedFacts provider resolvePackage unitNames dependencies
        dependencyFacts <- mapM typeUnitFacts dependencyResults
        -- A reused unit has its instances in its artifact. It needs the
        -- instances from below only when it checks a boot file.
        instanceFacts <-
          (if isJust reusedStamp then unsafeInterleaveIO else id) $
            importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped
        -- Only the result of a splice can name a private value of a module
        -- below. A unit that did not check has no private artifact.
        exactPrivate <-
          if isJust reusedStamp
            then pure []
            else exactPrivateValues context exactTyped
        let
            (importedInstances, importedInstanceProviders) = instanceFacts
            -- The modules that the unit imports, and the modules that the result
            -- of a splice names. The facts of the unit can refer to the facts of
            -- these modules and of the modules below them.
            importedReaches =
              importedModuleReaches (taskLocalReexports context) resolvePackage unitNames dependencies dependencyFacts externalTyped
            namedReaches = map (typedModuleReach . snd) exactTyped
            importedModules = foldl' (\modules (origin, private) -> Map.adjust (withPrivateValues private) origin modules) (reachModules (importedReaches <> namedReaches)) exactPrivate
            withPrivateValues private facts =
              let interface = mergeTcInterfaces TrustMergedFacts [moduleFactsInterface facts, private]
               in makeModuleFacts indexOf interface
            originsOf reaches = Set.fromList [TcModuleIdentity package' name' | (name', package') <- map reachOrigin reaches]
            importedOrigins = originsOf importedReaches
            namedOrigins = Set.difference (originsOf namedReaches) importedOrigins
            -- No merge of the imported facts: a lookup finds a fact in the
            -- interface of the module that declares it. The instances are the
            -- extra facts, because an instance search reads all of them.
            importedFacts = importedFactEnv importedModules importedInstances
            indexOf = Fc.factIndex (primKinds primIdentity) primIdentity
            ownOrigin name = (name, packageId resolvePackage) :: ModuleOrigin
            tcConfig = unitTcConfig primIdentity sources
            unitReach providers interfaces =
              ownModules
                resolvePackage
                ( let own = [(ownOrigin name, makeModuleFacts indexOf interface) | (name, interface) <- zip unitNames interfaces]
                   in Map.fromList (zip unitNames (groupReaches (map ownOrigin unitNames) own (Set.toAscList providers) importedReaches namedReaches))
                )
            checkUnit = do
              let resolved =
                    case typeInput of
                      TypeInputResolved _ result -> Right result
                      TypeInputUnresolved _ failure -> Left failure
                      -- The task runs the splices of a deferred input before
                      -- it checks the unit.
                      TypeInputDeferred _ _ -> error "checkTypeUnit: a deferred type input reached the type check"
                      TypeInputParsed bootUnits _ packageModules ->
                        let prepared = prepareInstallUnit context availableExports bootUnits packageModules
                         in -- The unit resolved when its artifacts were written, and the
                            -- same inputs resolve the same way.
                            resolveUnitQuotes (quotePackageRename config resolvePackage) (installBuiltins context prepared) prepared
                  -- The facts of the boot files that the unit imports with a
                  -- SOURCE pragma.
                  (bootDiagnostics, bootFacts) = either (const ([], Map.empty)) (typecheckImportedBoots tcConfig factsBelow) resolved
                  -- A unit whose resolution failed does not get here: the task
                  -- skips the check when resolve success is false. Thus, the
                  -- failure case checks no module.
                  checked =
                    either
                      (const ([], emptyTcInterface))
                      (typecheckModuleSccWithFacts tcConfig {tcConfigCoverage = taskWarnings context, tcConfigDerivingTables = compileOptimization config == O0} (factEnvWithBoots bootFacts factsBelow))
                      resolved
                  -- An error in an imported boot file stops the unit. The unit of
                  -- the real module is above this unit, thus no other unit
                  -- reports the error first.
                  checkedDiagnostics = bootDiagnostics <> concatMap tcModuleLocatedDiagnostics (fst checked)
                  -- The two lists of modules have the same order.
                  names = either (const []) (map moduleNameOf . resolvedModules) resolved
                  moduleNameOf = fromMaybe "Main" . R.moduleName . resolvedModuleSyntax
                  sourceImports =
                    [ StoredSourceImport (unitLabel unit) (warningOptionsOf (moduleNameOf modu)) sourceImport {sourceImportUses = [use {sourceImportUseAt = sourceImportUseAt use >>= spanLocation (resolvedModuleSource modu)} | use <- sourceImportUses sourceImport]}
                    | modu <- either (const []) resolvedModules resolved,
                      sourceImport <- resolvedModuleSourceImports modu
                    ]
                  warnings =
                    [ Warning (Just (resolveWarningFlag warning)) (resolveWarningSpan warning >>= spanLocation (resolvedModuleSource modu)) (unitLabel unit) (resolveWarningMessage warning) (warningOptionsOf (moduleNameOf modu))
                    | modu <- either (const []) (\result -> resolvedModules result <> resolvedBoots result) resolved,
                      warning <- resolvedModuleWarnings modu
                    ]
                      <> [ Warning flag at (unitLabel unit) (T.pack (renderTcErrorKind (diagKind diagnostic))) (warningOptionsOf name)
                         | (name, modu) <- zip names (fst checked),
                           Located at diagnostic@TcDiagnostic {diagSeverity = TcWarning flag} <- tcModuleLocatedDiagnostics modu
                         ]
              -- A diagnostic that is not evaluated keeps the tree of its module.
              _ <- evaluate (foldr seq () checkedDiagnostics)
              pure (checked, checkedDiagnostics, (warnings, sourceImports), bootFacts)
            warningOptionsOf name = concat [sourceModuleWarningOptions source | source <- sources, sourceModuleName source == name]
            -- The facts of the boot files of the units below. They give the
            -- modules that the imported facts can name and that no unit below
            -- checked yet.
            -- The modules of this unit are not in them: the unit checks their
            -- real facts.
            inheritedBoots = Map.withoutKeys (Map.unions (map unitFactsBootFacts dependencyFacts <> map (typedModuleBootFacts . snd) (externalTyped <> exactTyped))) (Set.fromList (map ownOrigin unitNames))
            factsBelow = factEnvWithBoots inheritedBoots importedFacts
            -- The boot facts that the units above see. The modules of this unit
            -- have their real facts from here.
            passedBoots unitBootFacts = Map.union (Map.withoutKeys unitBootFacts (Set.fromList (map ownOrigin unitNames))) inheritedBoots
            -- A unit that reuses its artifacts checks its boot files only when a
            -- unit above reads the facts.
            reusedBootFacts =
              case typeInput of
                TypeInputResolved _ result -> checkReusedBoots (Right result)
                TypeInputParsed bootUnits _ _ -> checkReusedBoots (resolveBoots bootUnits)
                TypeInputDeferred bootUnits _ -> checkReusedBoots (resolveBoots bootUnits)
                TypeInputUnresolved _ _ -> Map.empty
            resolveBoots bootUnits =
              let imported = [boot | boot <- bootUnits, maybe True (`notElem` unitNames) (moduleName (moduleUnitAst boot))]
                  prepared = prepareInstallUnit context availableExports imported []
               in resolveUnitQuotes Nothing (installBuiltins context prepared) prepared
            checkReusedBoots = either (const Map.empty) (snd . typecheckImportedBoots tcConfig factsBelow)
        case reusedStamp of
          Just _ -> do
            artifacts <- mapM (readTypeArtifactFile . (storePath </>) . typePath) sources
            factsArtifact <- readTypeArtifactFile (storePath </> factsPath)
            let ownFacts = typeArtifactInterface factsArtifact
                interfaces = map typeArtifactInterface artifacts
                reach = unitReach (Set.fromList (typeArtifactProviders factsArtifact)) interfaces
            Just
              <$> evaluate
                UnitFacts
                  { unitFactsTypes = ownModules resolvePackage (Map.fromList (zip unitNames interfaces)),
                    unitFactsReach = reach,
                    unitFactsOwnInstanceInterface = ownFacts,
                    unitFactsInstances = Nothing,
                    unitFactsInstanceProviders = reachesInstanceProviders (concatMap (Map.elems . snd) (MonoidMap.toList reach)),
                    unitFactsBootFacts = passedBoots reusedBootFacts
                  }
          Nothing
            | not resolveSuccess -> do
            writeFlatModules Map.empty
            verbose ("Skip type check after failed name resolution: " <> T.unpack (unitLabel unit))
            atomically $
              putTMVar
                (runtimeTypeResult runtime)
                TypeUnitResult
                  { typeUnitVisible = mempty,
                    typeUnitDigests = noTypeDigests,
                    typeUnitFacts =
                      pure
                        UnitFacts
                          { unitFactsTypes = MonoidMap.empty,
                            unitFactsReach = MonoidMap.empty,
                            unitFactsOwnInstanceInterface = emptyTcInterface,
                            unitFactsInstances = Just importedInstances,
                            unitFactsInstanceProviders = importedInstanceProviders,
                            unitFactsBootFacts = Map.empty
                          },
                    typeUnitDiagnostics = [],
                    typeUnitWarnings = [],
                    typeUnitSourceImports = [],
                    typeUnitWritten = Set.empty,
                    typeUnitReused = Set.empty,
                    typeUnitSuccess = False,
                    typeUnitSettled = False,
                    typeUnitSame = FactsDiffer,
                    typeUnitFromStamp = False
                  }
            pure Nothing
            | otherwise -> do
            ((checkedModules, checkedInterface), diagnostics, (checkWarnings, checkSourceImports), unitBootFacts) <- checkUnit
            writeFlatModules (Map.fromList (zip unitNames (map Flatten.spliceResultTypes checkedModules)))
            let desugarFacts = unitDesugarFacts primIdentity checkedInterface importedModules (Map.union unitBootFacts inheritedBoots) importedInstances
                -- The modules above get facts with their own numbers of the
                -- uniques. The desugarer of this unit reads the facts of the
                -- check, because the checked tree has the uniques of the check.
                uniqueBase = unitUniqueBase resolvePackage unitNames
                PublishedInterface publicInterface privateInterface =
                  publishTcInterface uniqueBase (isPrivateValue resolvePackage unitNames (resolveUnitExports resolvedOutput) checkedInterface) checkedInterface
                (ownInterfaces, foreignFacts) = partitionTcInterfaceByModule (packageId resolvePackage) unitNames publicInterface
                (privateInterfaces, _) = partitionTcInterfaceByModule (packageId resolvePackage) unitNames privateInterface
                -- The instances go to each unit above this one, and so do the
                -- facts that have no module of the unit as their origin.
                ownInstanceInterface = mergeTcInterfaces TrustMergedFacts [tcInterfaceInstanceFacts publicInterface, foreignFacts]
                unitTypes = [Map.findWithDefault emptyTcInterface name ownInterfaces | name <- unitNames]
                completeInstances = comparedInstanceFacts (addInstanceFacts importedInstances ownInstanceInterface)
                ownProviders = interfaceInstanceProviders ownInstanceInterface
                !instanceProviders = Set.union ownProviders importedInstanceProviders
                typeSuccess = not (any ((== TcError) . diagSeverity . located) diagnostics)
                -- The user cannot change the generated entry module. Thus the
                -- warnings of that module, such as the missing signature of
                -- @entry@, do not help.
                unitWarnings = taskWarnings context && not (any ((== entryModuleName) . sourceModuleName) sources)
                warnings =
                  [ Warning (Just (parserWarningFlag warning)) at (unitLabel unit) (parserWarningMessage warning) (sourceModuleWarningOptions source)
                  | unitWarnings,
                    (source, moduleWarnings) <- zip sources (typeInputParserWarnings typeInput),
                    (at, warning) <- moduleWarnings
                  ]
                    <> (if unitWarnings then checkWarnings else [])
                unitSourceImports = if unitWarnings then checkSourceImports else []
                success = resolveSuccess && dependencySuccess && typeSuccess
            ownDigests <-
              if
                | UnitCheckAgain recorded _ <- check -> do
                  -- The same inputs passed this check before.
                  unless success $
                    ioError (userError ("The second check of the unit failed: " <> T.unpack (unitLabel unit) <> "\n" <> unlines [renderTcErrorKind (diagKind diagnostic) | Located _ diagnostic <- diagnostics, diagSeverity diagnostic == TcError]))
                  pure (unitStampTypes recorded)
                | success -> do
                  let bootNames = [name | (name, _) <- Map.keys unitBootFacts, name `notElem` unitNames]
                      facts =
                        TypeArtifact
                          { typeArtifactModuleName = "$unit",
                            typeArtifactImports = [],
                            typeArtifactNamed = [],
                            typeArtifactBoots = [],
                            typeArtifactSiblings = [],
                            typeArtifactProviders = Set.toAscList ownProviders,
                            typeArtifactUniqueBase = uniqueBase,
                            typeArtifactInterface = ownInstanceInterface
                          }
                      group =
                        facts
                          { typeArtifactImports = Set.toAscList importedOrigins,
                            typeArtifactNamed = Set.toAscList namedOrigins,
                            typeArtifactBoots = bootNames,
                            typeArtifactSiblings = unitNames
                          }
                      writeArtifacts pathOf = zipWithM (writeTypeArtifact group ((storePath </>) . pathOf)) sources
                  publicHashes <- writeArtifacts typePath unitTypes
                  privateHashes <- writeArtifacts privatePath [Map.findWithDefault emptyTcInterface name privateInterfaces | name <- unitNames]
                  forM_ unitNames $ \name -> verbose ("Write type interface: " <> T.unpack name)
                  -- The digests cover only the facts of the unit. The table of a
                  -- unit above also has the digests of each unit below this
                  -- one. The public digest does not change with a private value.
                  let digestOf hashes = T.pack (stableHash (map TE.encodeUtf8 hashes))
                  let (factsBytes, _) = encodeTypeArtifactParts facts
                  createDirectoryIfMissing True (takeDirectory (storePath </> factsPath))
                  BL.writeFile (storePath </> factsPath) factsBytes
                  -- The file holds each warning, and it does not depend on the
                  -- warning flags. The report applies the flags.
                  when (taskWarnings context) $
                    writeRecord (storePath </> warningsPath) (WarningFile warnings unitSourceImports)
                  -- The facts artifact needs no digest. The type artifacts have
                  -- the same instances, and the table of visible facts has the
                  -- units that supply the other instances.
                  pure (TypeDigests (digestOf publicHashes) (digestOf (publicHashes <> privateHashes)))
                | otherwise -> pure noTypeDigests
            let unitSet = Set.fromList unitNames
                -- A unit with warnings also gets a stamp. The install reports
                -- only errors, so a unit without a stamp only compiles again
                -- in each build. The splice package of a package compiles its
                -- copies in each splice run, so this cost is large there.
                unitStamp
                  | success =
                      Just
                        PendingStamp
                          { pendingStampPath = stampPath,
                            pendingStampInputs = inputs,
                            pendingStampTypes = ownDigests,
                            pendingStampFrontendFiles = frontendFiles
                          }
                  | otherwise = Nothing
            -- The desugar task takes the checked AST, and the AST ends there:
            -- the backend takes the FC and nothing else.
            --
            -- The bang selects the action now. A build without code has no
            -- desugar task, so nothing takes the action. A lazy selection would
            -- then keep the checked AST of each unit until the install ends.
            let !desugarUnit =
                  if compileNoCode config || not success
                    then pure Nothing
                    else do
                      (fcModules, desugarNs) <-
                        measureTime
                          ( desugarCheckedModules
                              config
                              verbose
                              primIdentity
                              desugarFacts
                              (moduleOutputPaths storePath (compileTarget config))
                              (\name -> maybe (T.unpack name) sourceModuleFileName (find ((== name) . sourceName) sources))
                              (unitDesugarConfigs config primIdentity resolvePackage availableExports (resolveUnitExports resolvedOutput) sources checkedInterface checkedModules)
                              checkedModules
                          )
                      atomicModifyIORef' (taskBackendPhaseTimings context) (\total -> (total <> mempty {backendDesugarNs = desugarNs}, ()))
                      capiStubs <- evaluate (force [(name, renderCapiStub name (moduleCapiWrappers name checkedInterface)) | name <- unitNames])
                      pure (Just (PendingBackend unitStamp fcModules capiStubs))
            -- Force the type result before this type-check task ends.
            facts <-
              evaluate
                UnitFacts
                  { unitFactsTypes = ownModules resolvePackage (Map.fromList (zip unitNames unitTypes)),
                    unitFactsReach = unitReach ownProviders unitTypes,
                    unitFactsOwnInstanceInterface = ownInstanceInterface,
                    unitFactsInstances = Just completeInstances,
                    unitFactsInstanceProviders = instanceProviders,
                    unitFactsBootFacts = passedBoots unitBootFacts
                  }
            typeResult <-
              evaluate
                TypeUnitResult
                  { typeUnitVisible = visibleWith ownDigests,
                    typeUnitDigests = visibleDigests (visibleWith ownDigests),
                    typeUnitFacts = pure facts,
                    typeUnitDiagnostics = diagnostics,
                    typeUnitWarnings = warnings,
                    typeUnitSourceImports = unitSourceImports,
                    typeUnitWritten = unitSet,
                    typeUnitReused = Set.empty,
                    typeUnitSuccess = success,
                    typeUnitSettled = False,
                    typeUnitSame = if success then sameWith ownDigests else FactsDiffer,
                    typeUnitFromStamp = False
                  }
            when (compileNoCode config) $
              forM_ unitStamp $
                \pending -> do
                  files <- writeUnitStamp (taskStampRoots context) pending Nothing
                  publishToCache context (unitCacheKey context unit (pendingStampInputs pending)) (pendingStampPath pending) files
            case check of
              UnitCheckFirst step -> do
                atomically (putTMVar (runtimeTypeResult runtime) typeResult)
                writeIORef step (pure desugarUnit)
              UnitCheckAgain _ step -> writeIORef step desugarUnit
              -- The unit has its objects.
              UnitCheckUnchanged -> pure ()
            pure Nothing
  case reused of
    -- A unit only reaches the checker with a resolved tree and with the
    -- checked types of everything it imports. Resolve success already
    -- covers both: it is false for a unit whose own names did not resolve
    -- and for one that imports such a unit. Checking anyway would report
    -- knock-ons of errors the resolver already located, and would trip
    -- internal invariants ("resolver error reached type checker",
    -- "missing checked type constructor") that stay assertions for real
    -- compiler bugs. A unit whose dependency merely failed to type check
    -- is still checked: its types are published either way, and the unit
    -- has its own errors to report in this same run.
    Nothing
      | TypeInputDeferred bootUnits expand <- typeInput -> do
          (parserWarnings, packageModules) <- expand
          checkTypeUnit context runtimes runtime resolvedOutput check (TypeInputParsed bootUnits parserWarnings packageModules)
      | otherwise -> void (factsTask Nothing)
    Just (recorded, restored) -> do
      WarningFile storedWarnings storedSourceImports <- if taskWarnings context then readWarningFile (storePath </> warningsPath) else pure (WarningFile [] [])
      -- A unit above reads the facts of this unit only when it checks its
      -- own modules. The first one to ask reads them, and the others share
      -- them.
      once <- newMemo
      let facts = once () (factsTask (Just recorded) >>= maybe (ioError (userError ("No facts for the reused unit " <> T.unpack (unitLabel unit)))) pure)
          reuseBackend = verbose ("Reuse type and backend artifacts: " <> T.unpack (unitLabel unit))
          compileAgain = do
            verbose ("Compile again, because an optimizer interface changed: " <> T.unpack (unitLabel unit))
            writeIORef (runtimeCompiledAgain runtime) True
            step <- newIORef (pure Nothing)
            timeStage (runtimeClock runtime) StageTypeCheck $
              checkTypeUnit context runtimes runtime resolvedOutput (UnitCheckAgain recorded step) typeInput
            readIORef step
          laterStep = do
            current <- withExternalFiles recorded
            if isJust current then pure Nothing <$ reuseBackend else compileAgain
      unless (checksLater recorded) reuseBackend
      atomically $
        putTMVar
          (runtimeTypeResult runtime)
          TypeUnitResult
            { typeUnitVisible = visibleWith (unitStampTypes recorded),
              typeUnitDigests = visibleDigests (visibleWith (unitStampTypes recorded)),
              typeUnitFacts = facts,
              typeUnitDiagnostics = [],
              typeUnitWarnings = storedWarnings,
              typeUnitSourceImports = storedSourceImports,
              typeUnitWritten = if restored then Set.fromList unitNames else Set.empty,
              typeUnitReused = if restored then Set.empty else Set.fromList unitNames,
              typeUnitSuccess = True,
              typeUnitSettled = settledBelow,
              typeUnitSame = sameWith (unitStampTypes recorded),
              typeUnitFromStamp = False
            }
      case check of
        UnitCheckFirst step -> writeIORef step (if checksLater recorded then laterStep else pure (pure Nothing))
        UnitCheckAgain _ _ -> pure ()
        UnitCheckUnchanged -> pure ()
  where
    unlessUnchanged :: IO value -> IO value
    unlessUnchanged = case check of
      UnitCheckUnchanged -> unsafeInterleaveIO
      _ -> id
    config = taskModuleCompileConfig context
    unit = runtimeUnit runtime

-- | How to desugar each module of a checked unit. The first exports are the
-- exports that the unit can see, and the second exports are its own.
unitDesugarConfigs :: ModuleCompileConfig -> PackageId -> Package -> ModuleExports -> ModuleExports -> [SourceModule] -> TcInterface -> [TcSyntax.Module] -> Map.Map Text DesugarConfig
unitDesugarConfigs config primIdentity resolvePackage availableExports ownExports sources checkedInterface checkedModules =
  Map.fromList
    [ (name, withAsserts name (withCoverage name (runtimeErrors (withSpliceNames name (Fc.moduleDesugarConfig (primKinds primIdentity) primIdentity resolvePackage name ownExports)))))
    | name <- map sourceName sources
    ]
  where
    -- A failed match calls patError of the builtins, when the unit can see
    -- it.
    builtinScope = builtinFunctionScope resolvePackage availableExports
    runtimeErrors = Fc.withBuiltinRuntimeErrors builtinScope
    -- A module that ignores assertions removes each use of assert of the
    -- builtins.
    assertChoices = Map.fromList [(sourceName source, sourceModuleIgnoreAsserts source) | source <- sources]
    withAsserts name desugarConfig
      | ignoresAsserts config (join (Map.lookup name assertChoices)) = Fc.withIgnoredAsserts builtinScope desugarConfig
      | otherwise = desugarConfig
    withCoverage name desugarConfig
      | coversModule config name = desugarConfig {desugarCoverage = Just name}
      | otherwise = desugarConfig
    -- A quote can name a top-level name that the module does not export. The
    -- code that a splice makes from the quote refers to that name from a
    -- different module. Thus, the name must be public.
    quotedNames =
      MonoidMap.fromList
        [ (home, quotedModuleNames (fromMaybe (packageIdText (packageId resolvePackage)) (compileQuotePackageId config)) home checked)
        | checked <- checkedModules,
          let home = fromMaybe "Main" (TcSyntax.moduleName checked)
        ]
    -- A splice of a different module can get a constructor from reify, also
    -- when the module does not export the constructor. An example is Size of
    -- the package text. Thus, each constructor must be public.
    constructorNames =
      MonoidMap.fromList
        [ (home, Set.singleton (ResolutionNamespaceTerm, dciName constructor))
        | dataType <- Map.elems (tcInterfaceDataTypeMap checkedInterface),
          constructor <- dtiConstructors dataType,
          let TcModuleIdentity package home = dciOrigin constructor,
          package == packageId resolvePackage
        ]
    withSpliceNames name desugarConfig =
      desugarConfig {exportedNames = Set.union names <$> exportedNames desugarConfig}
      where
        names = MonoidMap.get name (quotedNames <> constructorNames)

-- | The facts that the desugarer of a unit reads: the facts of the check of
-- the unit, the facts of the modules that it imports, the facts of the boot
-- files, and the imported instances.
--
-- The desugarer finds an imported fact in the tables of the module that
-- declares it. The extra tables hold the facts that a unit below registered
-- for a type constructor of a different module. The tables are lazy, thus a
-- build without code does not make them.
unitDesugarFacts :: PackageId -> TcInterface -> LazyMap.Map ModuleOrigin ModuleFacts -> Map.Map ModuleOrigin TcInterface -> InstanceFacts -> Fc.DesugarFacts
unitDesugarFacts primIdentity checkedInterface importedModules bootFacts importedInstances =
  Fc.DesugarFacts
    { Fc.desugarFactsLocal = indexOf checkedInterface,
      Fc.desugarFactsModules =
        LazyMap.union
          (LazyMap.map moduleFactsIndex importedModules)
          (LazyMap.map indexOf bootFacts),
      Fc.desugarFactsExtra = indexOf (tcInterfaceWithoutInstanceFacts (instanceFactsInterface importedInstances))
    }
  where
    indexOf = Fc.factIndex (primKinds primIdentity) primIdentity

-- | Desugar a checked unit to System FC. The result is the input of its
-- backend task.
runDesugarUnit :: UnitRuntime -> IO (IO (Maybe PendingBackend)) -> IO (Maybe PendingBackend)
runDesugarUnit runtime step = do
  desugarUnit <- step
  (pending, desugarNs) <- measureTime desugarUnit
  -- A unit that reused its artifacts has no desugar step.
  when (isJust pending) (addStageTime (runtimeClock runtime) StageDesugar desugarNs)
  pure pending

-- | The stamp of a unit whose type artifacts, and objects when code is
-- wanted, were built from the same inputs and are still the recorded files.
-- The caller must also check the files outside the unit that its backend
-- read, see 'backendStampExternalFiles'.
reuseTypeUnit :: ModuleCompileConfig -> Text -> StampRoots -> FilePath -> [(Text, Text)] -> IO (Maybe UnitStamp)
reuseTypeUnit config backendOptions roots stampPath inputs = do
  stamp <- readStamp stampPath
  case stamp of
    Just recorded | unitStampInputs recorded == inputs -> do
      frontendCurrent <- filesMatchStamps roots (unitStampFiles recorded)
      backendCurrent <-
        if compileNoCode config
          then pure True
          else case unitStampBackend recorded of
            Just backend
              | backendStampOptions backend == backendOptions ->
                  filesMatchStamps roots (backendStampFiles backend)
            _ -> pure False
      pure (if frontendCurrent && backendCurrent then Just recorded else Nothing)
    _ -> pure Nothing

-- | Write the stamp of a unit. The result is the files of the unit that the
-- stamp names. It does not have the interfaces of the units below: an entry
-- of the build cache must not replace the interface that a unit below wrote.
writeUnitStamp :: StampRoots -> PendingStamp -> Maybe BackendStamp -> IO [FileStamp]
writeUnitStamp roots pending backendStamp = do
  files <- stampFiles roots (pendingStampFrontendFiles pending)
  writeStamp
    (pendingStampPath pending)
    UnitStamp
      { unitStampInputs = pendingStampInputs pending,
        unitStampTypes = pendingStampTypes pending,
        unitStampFiles = files,
        unitStampBackend = backendStamp
      }
  pure (files <> foldMap backendStampFiles backendStamp)

-- | Use the first action. When it gives nothing, use the second.
orFromCache :: IO (Maybe a) -> IO (Maybe a) -> IO (Maybe a)
orFromCache first second = first >>= maybe second (pure . Just)

-- | The action key of the resolve stamp of a unit. The inputs of the stamp
-- name the compiler.
resolveCacheKey :: PackageTaskContext -> SourceUnit -> [(Text, Text)] -> Text
resolveCacheKey context unit inputs =
  cacheKey
    ( [ "aihc-resolve-1",
        packageIdText (packageId (taskResolvePackage context)),
        T.pack (unitResolveStampPath unit)
      ]
        <> concat [[name, value] | (name, value) <- inputs]
    )

-- | The action key of the unit stamp of a unit. The stamp holds the backend
-- options, and its artifacts depend on the outputs that the build keeps,
-- so the key has both.
unitCacheKey :: PackageTaskContext -> SourceUnit -> [(Text, Text)] -> Text
unitCacheKey context unit inputs =
  cacheKey
    ( [ "aihc-unit-1",
        T.pack (frontendOptionsKey config),
        T.pack (backendOptionsKey config),
        T.pack (show (compileNoCode config, compileModuleInterfaces config, taskWarnings context)),
        packageIdText (packageId (taskResolvePackage context)),
        T.pack (unitStampPath unit)
      ]
        <> concat [[name, value] | (name, value) <- inputs]
    )
  where
    config = taskModuleCompileConfig context

-- | Put the stamp of a unit and its artifacts in the build cache.
publishToCache :: PackageTaskContext -> Text -> FilePath -> [FileStamp] -> IO ()
publishToCache context key stampPath files =
  forM_ (taskBuildCache context) $ \cache ->
    publishEntry
      cache
      key
      (T.pack (compileBuildIdentity (taskModuleCompileConfig context)))
      (taskStorePath context)
      stampPath
      [CacheFile (T.unpack (fileStampPath file)) (fileStampDigest file) (fileStampSize file) | file <- files, fileStampBase file == BasePackage]

-- | Put the entries of a key from the build cache in place, one at a time,
-- until the reuse check accepts one.
reuseFromCache :: PackageTaskContext -> Text -> FilePath -> IO (Maybe a) -> IO (Maybe a)
reuseFromCache context key stampPath reuse =
  case taskBuildCache context of
    Nothing -> pure Nothing
    Just cache -> do
      entries <- lookupEntries cache key
      result <- tryEntries cache entries
      maybe (recordMiss cache) (const (recordHit cache)) result
      pure result
  where
    tryEntries _ [] = pure Nothing
    tryEntries cache (entry : rest) = do
      restored <- restoreEntry cache (taskStampRoots context) (taskStorePath context) stampPath entry
      if restored
        then do
          compileVerbose (taskModuleCompileConfig context) ("Restore from the build cache: " <> stampPath)
          reuse `orFromCache` tryEntries cache rest
        else tryEntries cache rest

runBackendUnit :: PackageTaskContext -> UnitRuntime -> Maybe PendingBackend -> IO ()
runBackendUnit context runtime pending = do
  started <- stageClockNSec
  result <- atomically (readTMVar (runtimeTypeResult runtime))
  case pending of
    Just backend | typeUnitSuccess result -> do
      let unitConfig = taskModuleCompileConfig context
          storePath = taskStorePath context
          package = taskResolvePackage context
          -- The backend knows the module name only, so the package of the
          -- module is added here.
          observeUnit observe observation =
            observe $ case observation of
              ObservedPhases output -> ObservedPhases output {phasePackage = Just package}
              _ -> observation
          config = unitConfig {compileObserver = observeUnit <$> compileObserver unitConfig}
      forM_ (compileObserver unitConfig) $ \observe ->
        forM_ (sourceUnitSources (runtimeUnit runtime)) $ \source ->
          observe (ObservedSource package (sourceName source) (sourceModulePath source))
      let unitCode = backendUnitDigest context backend
          startDigest = backendStartDigest context runtime unitCode
          reportReuse = do
            compileVerbose config ("Reuse backend artifacts, because the System FC did not change: " <> T.unpack (unitLabel (runtimeUnit runtime)))
            mapM_ (markStageReused (runtimeClock runtime)) [StageOptimize, StageGrin, StageNative]
      recorded <- recordedBackendStamp context backend unitCode
      -- This comparison reads no interface. The read of the interfaces takes
      -- much longer than the comparison.
      unchanged <- maybe (pure Nothing) (sameBackendStart context runtime backend startDigest) recorded
      (backendStamp, phaseTimings, moduleTimes) <- case unchanged of
        Just stamp -> (stamp, mempty, []) <$ reportReuse
        Nothing -> do
          let unit = runtimeUnit runtime
              roots = Fc.interfaceRoots (Fc.mergePrograms (map fcProgram (pendingFcModules backend)))
          selection <- selectInterfaces context unit roots
          let code = backendCodeDigest unitCode (selectionDigest selection)
          case recorded of
            Just stamp | backendStampCode stamp == code -> do
              reportReuse
              -- The recorded stamp can name old interface files that gave the
              -- same slice.
              pure (withSelection selection stamp {backendStampStart = startDigest}, mempty, [])
            _ -> do
              (phaseTimings, capiOutputs, moduleTimes) <-
                compileUnitFcModules
                  (taskPrimIdentity context)
                  config
                  (taskCapiStubOptions context)
                  (compileVerbose config)
                  (moduleOutputPaths storePath (compileTarget config))
                  (selectionPrograms selection)
                  (taskModuleParts context)
                  backend
              when (compilesFromSlice context) $
                writeRecord (storePath </> unitRootsPath unit) (UnitRoots roots)
              files <-
                stampFiles
                  (taskStampRoots context)
                  (unitBackendPaths config unit <> [unitRootsPath unit | compilesFromSlice context] <> capiStubPaths (compileTarget config) capiOutputs)
              pure
                ( BackendStamp
                    { backendStampOptions = taskBackendOptionsKey context,
                      backendStampStart = startDigest,
                      backendStampCode = code,
                      backendStampSlice = selectionDigest selection,
                      backendStampFiles = files,
                      backendStampExternalFiles = selectionFiles selection,
                      backendStampMissing = selectionMissing selection
                    },
                  phaseTimings,
                  moduleTimes
                )
      forM_ (pendingStamp backend) $ \stamp -> do
        files <- writeUnitStamp (taskStampRoots context) stamp (Just backendStamp)
        publishToCache context (unitCacheKey context (runtimeUnit runtime) (pendingStampInputs stamp)) (pendingStampPath stamp) files
      ended <- stageClockNSec
      let unitPhases = withOtherTime started ended phaseTimings
          clock = runtimeClock runtime
      atomicModifyIORef' (taskBackendPhaseTimings context) (\total -> (total <> unitPhases, ()))
      addStageTime clock StageOptimize (backendOptimizeNs unitPhases)
      addStageTime clock StageGrin (backendGrinNs unitPhases)
      addStageTime clock StageNative (backendNativeNs unitPhases)
      addStageTime clock StageBackendOther (backendOtherNs unitPhases)
      addNativeStepTimes clock [(nativeStepName step, ns) | (step, ns) <- Map.toList (backendNativeSteps unitPhases)]
      forM_ (compilePrintTimings config) $ \printTimings ->
        forM_ moduleTimes (printTimings . renderModuleFcTimes (packageIdText (packageId package)))
      when (isJust (compileTimingReport config)) $
        addPassTimes clock [(name, ns) | times <- moduleTimes, (name, ns, _) <- moduleFcPasses times]
    _ -> do
      ended <- stageClockNSec
      atomicModifyIORef' (taskBackendPhaseTimings context) (\total -> (total <> withOtherTime started ended mempty, ()))

-- | The digest of all that 'compileUnitFcModules' makes the outputs of a
-- unit from, apart from the options: the System FC of the unit, the text of
-- the capi wrappers, the identity of @aihc-prim@, and the slice of the
-- interfaces. The options, the target, and the identity of the compiler are
-- in 'backendOptionsKey'.
--
-- The first argument is the digest of the unit from 'backendUnitDigest', and
-- the second one is the digest of the slice.
-- The source locations are in the digests only when an output can have them.
-- Thus a change to a comment gives the same digest. The names of the local
-- variables and their numbers are in the digest. Thus the digest can change
-- when the object does not.
--
-- A store package gets an empty digest, because no build makes its outputs
-- again in place. The outputs of a build with @--lto@ are not the outputs of
-- the backend, so it gets no digest also.
backendCodeDigest :: Text -> Text -> Text
backendCodeDigest unitCode slice
  | T.null unitCode = ""
  | otherwise = T.pack (stableHash [TE.encodeUtf8 unitCode, TE.encodeUtf8 slice])

-- | Whether the source locations of the System FC can change an output.
backendSeesLocations :: PackageTaskContext -> Bool
backendSeesLocations context = compileOutputsHaveLocations config || compileDebugSymbols config
  where
    config = taskModuleCompileConfig context

-- | The part of 'backendCodeDigest' that comes from the unit and not from
-- the interfaces.
backendUnitDigest :: PackageTaskContext -> PendingBackend -> Text
backendUnitDigest context backend
  | not (taskWarnings context) || compileLto (taskModuleCompileConfig context) = ""
  | otherwise =
      T.pack . stableHash $
        concatMap moduleParts (pendingFcModules backend)
          <> [BS8.pack (show (pendingCapiStubs backend)), TE.encodeUtf8 (packageIdText (taskPrimIdentity context))]
  where
    moduleParts fcModule =
      [ TE.encodeUtf8 (fcModuleName fcModule),
        BS8.pack (show (fcModuleHome fcModule)),
        TE.encodeUtf8 (bytesDigest ((if backendSeesLocations context then Fc.encodeProgram else Fc.encodeProgramWithoutLocations) (fcProgram fcModule)))
      ]

-- | The digest of all that the search for the interfaces of a unit starts
-- from: the unit itself, the modules that it imports, the modules of the
-- package that it can read, and the packages that it can read. See
-- 'readUnitInterfaces'. When the digest of the unit is empty, this digest is
-- empty also.
--
-- A build that reads no interfaces has no search. Then the digest is only
-- the digest of the unit.
--
-- The identity of a package is only its name and its version. The name of
-- its directory also has the fingerprint of a store entry. The full path is
-- not in the digest, because the stamps of a store package must be the same
-- in each store.
backendStartDigest :: PackageTaskContext -> UnitRuntime -> Text -> Text
backendStartDigest context runtime unitCode
  | T.null unitCode = ""
  | not (compileModuleInterfaces (taskModuleCompileConfig context)) = unitCode
  | otherwise =
      T.pack . stableHash $
        TE.encodeUtf8 unitCode
          : [ BS8.pack (show [(packageIdText package, name) | ((package, name), _) <- unitInterfaceStart (taskInterfaceReader context) (runtimeUnit runtime)]),
              BS8.pack (show [name | (name, UnitId identifier) <- Map.toAscList (taskModuleUnits context), identifier `IntSet.member` sourceUnitBelow (runtimeUnit runtime)]),
              BS8.pack (show [(packageIdText package, takeFileName root) | (package, root) <- providerPackageRoots (taskModuleProvider context)])
            ]

-- | The backend stamp of an earlier build with the same options, when each
-- output is still the recorded file. A build that stopped can leave a new
-- object below an old stamp. Then the file does not agree with the stamp,
-- and the unit compiles. An observer needs the result of each phase, so its
-- build compiles each unit.
recordedBackendStamp :: PackageTaskContext -> PendingBackend -> Text -> IO (Maybe BackendStamp)
recordedBackendStamp context backend unitCode
  | T.null unitCode || isJust (compileObserver (taskModuleCompileConfig context)) = pure Nothing
  | otherwise = do
      recorded <- maybe (pure Nothing) (readStamp . pendingStampPath) (pendingStamp backend)
      case unitStampBackend =<< recorded of
        Just stamp
          | backendStampOptions stamp == taskBackendOptionsKey context -> do
              current <- filesMatchStamps (taskStampRoots context) (backendStampFiles stamp)
              pure (if current then Just stamp else Nothing)
        _ -> pure Nothing

-- | The recorded stamp, when the backend would make the same outputs again
-- and the records show this.
--
-- The search for the interfaces starts from the unit and its imports. Then
-- it follows only the interfaces. Thus the search gives the same result when
-- its start is the same, when each interface that it read is the same, and
-- when each interface that it did not find is still not there. When only an
-- interface is different, 'withCurrentInterfaces' does the search again. When
-- this function gives nothing, 'backendCodeDigest' decides.
sameBackendStart :: PackageTaskContext -> UnitRuntime -> PendingBackend -> Text -> BackendStamp -> IO (Maybe BackendStamp)
sameBackendStart context runtime backend startDigest stamp
  | backendStampStart stamp /= startDigest = pure Nothing
  | otherwise = do
      found <- or <$> mapM doesFileExist (mapMaybe interfaceOf (backendStampMissing stamp))
      recorded <- if found then pure Nothing else maybe (pure Nothing) (readStamp . pendingStampPath) (pendingStamp backend)
      current <- maybe (pure Nothing) (\unitStamp -> withCurrentInterfaces context (runtimeUnit runtime) unitStamp (backendStampExternalFiles stamp)) recorded
      pure (unitStampBackend =<< current)
  where
    interfaceOf (package, name) = moduleInterfacePath (taskInterfaceReader context) (PackageId package) name

-- | The package whose units read optimizer interfaces.
data InterfaceReader = InterfaceReader
  { readerConfig :: !ModuleCompileConfig,
    readerPackage :: !Package,
    -- | The directory of the artifacts of the package.
    readerStorePath :: !FilePath,
    readerProvider :: !ModuleProvider,
    -- | The unit of each module of the package.
    readerModuleUnits :: !(Map.Map Text UnitId)
  }

taskInterfaceReader :: PackageTaskContext -> InterfaceReader
taskInterfaceReader context =
  InterfaceReader
    { readerConfig = taskModuleCompileConfig context,
      readerPackage = taskResolvePackage context,
      readerStorePath = taskStorePath context,
      readerProvider = taskModuleProvider context,
      readerModuleUnits = taskModuleUnits context
    }

-- | The path of the interface of a module of the package of the reader, or
-- of a package that it can read.
moduleInterfacePath :: InterfaceReader -> PackageId -> Text -> Maybe FilePath
moduleInterfacePath reader package name
  | package == packageId (readerPackage reader) =
      Just (outputInterfacePath (moduleOutputPaths (readerStorePath reader) (compileTarget (readerConfig reader)) name))
  | otherwise = providerOriginInterfacePath (readerProvider reader) package name

-- | Whether a unit can read the interface of a module of its package.
--
-- A module of the package is read only when its unit is below this
-- one: its desugar task wrote the interface before this task started.
-- A module that the unit sees through a boot file can be in a unit
-- above. Its interface is not ready, or it is from an earlier build.
-- A value of such a module stays an external call, as in GHC.
interfaceIsBelow :: InterfaceReader -> SourceUnit -> Text -> Bool
interfaceIsBelow reader unit name =
  case Map.lookup name (readerModuleUnits reader) of
    Just (UnitId identifier) -> identifier `IntSet.member` sourceUnitBelow unit
    Nothing -> True

-- | The interfaces of the modules that a unit imports, by package unit and
-- module.
unitInterfaceStart :: InterfaceReader -> SourceUnit -> [((PackageId, Text), FilePath)]
unitInterfaceStart reader unit
  | compileModuleInterfaces config = concatMap candidatePaths (nub (concatMap sourceDependencies (sourceUnitSources unit)))
  | otherwise = []
  where
    config = readerConfig reader
    own = map sourceName (sourceUnitSources unit)
    resolvePackage = readerPackage reader
    candidatePaths dependency@(qualifier, name) =
      [ ((packageId resolvePackage, name), outputInterfacePath (moduleOutputPaths (readerStorePath reader) (compileTarget config) name))
      | importCanBeLocal (packageName resolvePackage) qualifier,
        name `notElem` own,
        interfaceIsBelow reader unit name
      ]
        <> providerInterfacePaths (readerProvider reader) (importSelects resolvePackage own dependency) name

-- | What a unit gets from the optimizer interfaces.
data InterfaceSelection = InterfaceSelection
  { -- | All that the passes of the unit get of the interfaces. A unit that
    -- compiles from its slice has only the slice here.
    selectionPrograms :: [Fc.Program],
    -- | The digest of the slice, or an empty text without a slice.
    selectionDigest :: !Text,
    -- | The files of the interfaces that the selection read.
    selectionFiles :: ![FileStamp],
    -- | The modules whose interface is not there.
    selectionMissing :: ![(Text, Text)]
  }

-- | Name the interfaces of a selection in a stamp with an equal slice.
withSelection :: InterfaceSelection -> BackendStamp -> BackendStamp
withSelection selection stamp =
  stamp {backendStampExternalFiles = selectionFiles selection, backendStampMissing = selectionMissing selection}

-- | Read the interfaces that a unit can use, and make its slice. The result
-- depends only on the roots of the unit, on its imports, and on the
-- interfaces.
selectInterfaces :: PackageTaskContext -> SourceUnit -> Fc.InterfaceRoots -> IO InterfaceSelection
selectInterfaces context unit roots = do
  (offered, missing, search) <- readUnitInterfaces (taskInterfaceReader context) unit roots
  files <- stampExternalFiles (taskStampRoots context) (map fst offered)
  let programs = map snd offered
      complete = Fc.interfaceSlice (taskPrimIdentity context) programs search
      -- The passes do not get the locations when no output can show them,
      -- because the digest of the slice must cover all that they get.
      slice
        | backendSeesLocations context = complete
        | otherwise = complete {Fc.programLocations = Map.empty}
  pure $
    if compilesFromSlice context
      then InterfaceSelection [slice] (sliceDigest slice) files missing
      else InterfaceSelection programs "" files missing

-- | Load interfaces for source imports and resolved FC value references.
-- Follow only referenced bodies and rules, including hidden modules of transitive dependencies.
-- A missing interface leaves the value as an external call.
-- Each path is read at most once per unit and enters the backend stamp.
-- The result also has the package unit and the name of each module whose
-- interface is not there, and the search, for 'Fc.interfaceSlice'.
readUnitInterfaces :: InterfaceReader -> SourceUnit -> Fc.InterfaceRoots -> IO ([(FilePath, Fc.Program)], [(Text, Text)], Fc.InterfaceSearch)
readUnitInterfaces reader unit roots
  | not (compileModuleInterfaces config) = pure ([], [], fst start)
  | otherwise = uncurry (load Set.empty Map.empty [] (unitInterfaceStart reader unit)) start
  where
    start = Fc.startInterfaceSearch roots
    config = readerConfig reader
    own = map sourceName (sourceUnitSources unit)
    ownPackage = packageId (readerPackage reader)
    -- Many values come from one module, so the modules come first, and
    -- each module gives its path one time.
    referencedPaths references =
      [ ((identity, name), path)
      | (identity, name) <-
          Set.toList
            ( Set.fromList
                [ (identity, name)
                | value <- Set.toList references,
                  Fc.nameSort value == Fc.SortValue,
                  Fc.OriginTop identity name <- [Fc.nameOrigin value]
                ]
            ),
        identity /= ownPackage || (name `notElem` own && interfaceIsBelow reader unit name),
        path <- maybeToList (moduleInterfacePath reader identity name)
      ]
    -- Follow only bodies and rules that the unit can use. Each round reads
    -- the interfaces that the new references name. The search keeps its
    -- state, so a round does work only for the new declarations.
    --
    -- The order of the interfaces gives the order of the functions in the
    -- object. Thus the interfaces have the order of their package units and
    -- modules, and not the order of their paths. A path changes with the
    -- build root, and with a package that is not in the store yet. The order
    -- also does not depend on the round that read an interface.
    load seen loaded missing requested search references = do
      let paths = Map.fromList (requested <> referencedPaths references) `Map.withoutKeys` seen
      if Map.null paths
        then pure (nubOrdOn fst (Map.elems loaded), missing, search)
        else do
          found <- mapM (readInterface reader) paths
          let more = Map.mapMaybe id found
              absent = [(packageIdText package, name) | ((package, name), Nothing) <- Map.toAscList found]
              (search', references') = Fc.extendInterfaceSearch (map snd (Map.elems more)) search
          load (seen <> Map.keysSet paths) (Map.union loaded more) (missing <> absent) [] search' references'

-- | Read an optimizer interface, if the file exists.
readInterface :: InterfaceReader -> FilePath -> IO (Maybe (FilePath, Fc.Program))
readInterface reader path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      program <- providerReadInterface (readerProvider reader) path $ do
        loaded <- Fc.readProgramFile path
        case loaded of
          Left message -> ioError (userError ("Invalid System FC interface " <> T.unpack message))
          Right program -> do
            compileVerbose (readerConfig reader) ("Read FC interface: " <> path)
            pure program
      pure (Just (path, program))

unitStampDirectory :: FilePath
unitStampDirectory = ".units"

unitStampBase :: SourceUnit -> FilePath
unitStampBase unit = unitStampDirectory </> stableHash [TE.encodeUtf8 (unitLabel unit)]

-- | The digests of a package have this path for each module, thus the
-- function does not search the hash for an extension.
unitFactsPath :: SourceUnit -> FilePath
unitFactsPath unit = unitStampBase unit <> ".cbor"

-- | The warnings of a unit of a local package.
unitWarningsPath :: SourceUnit -> FilePath
unitWarningsPath unit = unitStampBase unit <.> "warnings.cbor"

-- | The roots of a unit of a local package, see "Aihc.Cli.InterfaceSlice".
unitRootsPath :: SourceUnit -> FilePath
unitRootsPath unit = unitStampBase unit <.> "roots.cbor"

-- | Whether the units of a package compile from their slices of the
-- optimizer interfaces, see "Aihc.Cli.InterfaceSlice". Only the units of a
-- local package do: a store package does not compile again in place.
compilesFromSlice :: PackageTaskContext -> Bool
compilesFromSlice context = taskWarnings context && compileModuleInterfaces (taskModuleCompileConfig context)

-- | The stamp of a unit, when the interfaces give its backend the same input
-- as before. This is so when each interface that the stamp names is the same
-- file, or when the selection of the unit gives the same slice again. In the
-- second case, the result names the new interfaces, and it replaces the stamp
-- file.
--
-- An interface that the stamp names must also belong to a package that this
-- build uses. The inputs of a unit name a package only by its name and its
-- version. Thus they do not change when the build uses another store entry of
-- that version, and the interfaces of the old entry stay in the store. When
-- the interface in the new entry has the same bytes, the unit stays, and its
-- stamp names the new entry.
withCurrentInterfaces :: PackageTaskContext -> SourceUnit -> UnitStamp -> [FileStamp] -> IO (Maybe UnitStamp)
withCurrentInterfaces context unit stamp recordedFiles =
  case mapM (fileOfUsedPackage roots (taskUsedPackages context)) recordedFiles of
    Just files -> do
      same <- filesMatchStamps roots files
      if same
        then if files == recordedFiles then pure (Just stamp) else Just <$> renewStamp (\backend -> backend {backendStampExternalFiles = files})
        else selectAgain
    Nothing -> selectAgain
  where
    config = taskModuleCompileConfig context
    roots = taskStampRoots context
    selectAgain
      | compilesFromSlice context =
          readStamp (taskStorePath context </> unitRootsPath unit) >>= maybe (pure Nothing) compareSlice
      | otherwise = pure Nothing
    compareSlice (UnitRoots unitRoots) = do
      selection <- selectInterfaces context unit unitRoots
      if Just (selectionDigest selection) == (backendStampSlice <$> unitStampBackend stamp)
        then do
          compileVerbose config ("Reuse, because the changed optimizer interfaces give the same slice: " <> T.unpack (unitLabel unit))
          Just <$> renewStamp (withSelection selection)
        else pure Nothing
    renewStamp change = do
      let result = stamp {unitStampBackend = change <$> unitStampBackend stamp}
      writeStamp (taskStorePath context </> unitStampPath unit) result
      pure result

-- | Whether an output of the backend has locations of the source.
--
-- No other option puts a location in an output. The GRIN carries the
-- locations, but only the info table map reads them, and the text of
-- @--keep-grin@ does not show them.
compileOutputsHaveLocations :: ModuleCompileConfig -> Bool
compileOutputsHaveLocations config =
  compileInfoTableMap config || compileLto config || compileKeepCore config || compileRemarks config

-- | Read the warnings of a unit. A file that is not there or that this
-- compiler cannot read gives no warnings.
readWarningFile :: FilePath -> IO WarningFile
readWarningFile path = do
  bytes <- try (BS.readFile path)
  pure $
    case bytes of
      Left (_ :: IOException) -> WarningFile [] []
      Right contents -> fromRight (WarningFile [] []) (decodeCbor (BL.fromStrict contents))

unitResolveStampPath :: SourceUnit -> FilePath
unitResolveStampPath unit = unitStampBase unit <.> "resolve.cbor"

unitStampPath :: SourceUnit -> FilePath
unitStampPath unit = unitStampBase unit <.> "unit.cbor"

-- | The backend outputs of a unit, relative to the package. A @--lto@ unit
-- writes the System FC of each module and nothing below it.
unitBackendPaths :: ModuleCompileConfig -> SourceUnit -> [FilePath]
unitBackendPaths config unit = concatMap paths (sourceUnitSources unit)
  where
    paths source
      | compileLto config = [outputFcPath (output source)]
      | otherwise =
          [outputObjectPath (output source)]
            <> [outputFcPath (output source) | compileKeepCore config]
            <> [outputRemarksPath (output source) | compileRemarks config]
            <> [outputMixPath (output source) | coversModule config (sourceName source)]
            <> concat [[outputGrinPath (output source), outputCpsGrinPath (output source), outputGcGrinPath (output source)] | compileKeepGrin config]
            <> [outputLirPath (output source) | keepsLirText config]
            <> [outputNativePath (output source) | compileKeepNative config, not (keepNativeIsKeepLir config)]
    output source = moduleOutputPaths "" (compileTarget config) (sourceName source)
