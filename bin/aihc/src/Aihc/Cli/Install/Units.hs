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

import Aihc.Capi (moduleCapiWrappers, renderCapiStub)
import Aihc.Cbor (decodeCbor)
import Aihc.Cli.BuildStamp
  ( VisibleFacts,
    BackendStamp (..),
    FileStamp (..),
    TypeDigests (..),
    visibleDigests,
    visibleFact,
    ResolveStamp (..),
    StampRoots,
    UnitStamp (..),
    filesMatchStamps,
    readStamp,
    stampExternalFiles,
    stampFiles,
    writeRecord,
    writeStamp,
  )
import Aihc.Cli.DocArtifact (docArtifactName, encodeModuleDocs)
import Aihc.Cli.Install.Backend
  ( desugarCheckedModules,
    measureTime,
  )
import Aihc.Cli.Install.Source
  ( builtinFunctionScope,
    byModuleFromList,
    byModuleUnions,
    dependencyInputs,
    importedModuleExports,
    unitBuiltins,
    importedModuleFacts,
    findImportedModules,
    withWiredModules,
    externalTypedFacts,
    isPrivateValue,
    noTypeDigests,
    ownModules,
    primKinds,
    sourceDependencies,
    takePackageModuleUnits,
    takeUnitBootUnits,
    unitSourceHashes,
    unitUniqueBase,
    writeArtifact,
    writeTypeArtifact,
  )
import Aihc.Cli.Install.Tools
  ( moduleOutputPaths,
    spliceForeignFileName,
  )
import Aihc.Cli.Install.Types
  ( RecordedUnit (..),
    SameFacts (..),
    sameFacts,
    BackendPhaseTimings (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageTaskContext (..),
    PendingBackend (..),
    PendingStamp (..),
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
    coversModule,
    entryModuleName,
    ignoresAsserts,
    quotePackageRename,
    sourceName,
    stableHash,
    unitLabel,
  )
import Aihc.Cli.Install.Units.Backend (InterfaceReader (..), readUnitInterfaces, runBackendUnit, withCurrentInterfaces)
import Aihc.Cli.Install.Units.Dependencies
  ( aliasedExports,
    completeInstanceFacts,
    importedInstanceFacts,
    importedModuleReaches,
    localReexportExports,
    localReexportFacts,
    localReexportInputs,
    lookupRuntime,
    readDependencyResults,
    topDependencyResults,
    unitExternalDigests,
    unitsExternalDigests,
  )
import Aihc.Cli.Install.Units.Exact (exactModuleKeys, exactPrivateValues, recordedExactKeys, typeInputExactNames, unitExactTypedFacts, writeFlatText)
import Aihc.Cli.Install.Units.Splice (expandUnitSplices, installBuiltins, prepareInstallUnit, preparePackageUnit, taskModuleDocs, unitTcConfig)
import Aihc.Cli.Install.Units.Stamp
  ( orFromCache,
    publishToCache,
    resolveCacheKey,
    reuseFromCache,
    unitCacheKey,
    unitFactsPath,
    unitResolveStampPath,
    unitStampPath,
    unitWarningsPath,
    writeUnitStamp,
  )
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ModuleProvider
  ( ModuleFacts (..),
    importedFactEnv,
    makeModuleFacts,
    ModuleReach (..),
    ResolvedModuleFacts (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    interfaceInstanceProviders,
    groupReaches,
    reachesInstanceProviders,
    reachModules,
    privateTypeArtifactName,
    readTypeArtifactFile,
  )
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.StageReport
  ( Stage (..),
    addStageTime,
    markStageReused,
    timeStage,
  )
import Aihc.Cli.TypeArtifact (TypeArtifact (..), encodeTypeArtifactParts)
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningFile (..))
import Aihc.Fc (DesugarConfig (..))
import Aihc.Fc qualified as Fc
import Aihc.Parser (ParserWarning (..))
import Aihc.Parser.Syntax (moduleName)
import Aihc.Resolve
  ( Located (..),
    ModuleExports,
    ModuleKey (..),
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    ResolutionNamespace (..),
    ResolveWarning (..),
    ResolveFailure (..),
    ResolvedModule (..),
    SourceImport (..),
    SourceImportUse (..),
    moduleExportsFromList,
    preparedOwnExports,
    resolvedBoots,
    resolvedModules,
    spanLocation,
  )
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc
  ( DataConInfo (..),
    DataTypeInfo (..),
    InstanceFacts,
    MergeCheck (..),
    ModuleOrigin,
    TcDiagnostic (..),
    TcConfig (tcConfigCoverage, tcConfigDerivingTables, tcConfigUnboxStrictFields),
    TcInterface (..),
    TcModuleIdentity (..),
    TcSeverity (..),
    addInstanceFacts,
    comparedInstanceFacts,
    emptyTcInterface,
    factEnvWithBoots,
    instanceFactsInterface,
    mergeTcInterfaces,
    partitionTcInterfaceByModule,
    renderTcErrorKind,
    tcInterfaceInstanceFacts,
    tcInterfaceWithoutInstanceFacts,
    tcModuleLocatedDiagnostics,
    typecheckImportedBoots,
    typecheckModuleSccWithFacts,
  )
import Aihc.Tc.Share (PublishedInterface (..), publishTcInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Th.Flatten qualified as Flatten
import Aihc.Th.Prepare (resolveUnitQuotes)
import Aihc.Th.Quote (quotedModuleNames)
import Control.Concurrent.STM (newEmptyTMVarIO, atomically, putTMVar, readTMVar, takeTMVar, tryReadTMVar)
import Control.DeepSeq (NFData (..), force)
import Control.Exception (evaluate, try)
import Control.Monad (forM, forM_, join, unless, void, when, zipWithM)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Either (fromRight)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, foldl', sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.IO.Exception (IOException (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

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

-- | The warnings of the parser for each module of the unit, in the order of
-- its sources.
typeInputParserWarnings :: TypeInput -> [ParserWarnings]
typeInputParserWarnings typeInput =
  case typeInput of
    TypeInputResolved warnings _ -> warnings
    TypeInputUnresolved warnings _ -> warnings
    TypeInputParsed _ warnings _ -> warnings
    TypeInputDeferred _ _ -> []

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
                      (typecheckModuleSccWithFacts tcConfig {tcConfigCoverage = taskWarnings context, tcConfigDerivingTables = compileDerivingTables config} (factEnvWithBoots bootFacts factsBelow))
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
                              (\name -> any (\source -> sourceName source == name && sourceModuleUnoptimized source) sources)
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

-- | Read the warnings of a unit. A file that is not there or that this
-- compiler cannot read gives no warnings.
readWarningFile :: FilePath -> IO WarningFile
readWarningFile path = do
  bytes <- try (BS.readFile path)
  pure $
    case bytes of
      Left (_ :: IOException) -> WarningFile [] []
      Right contents -> fromRight (WarningFile [] []) (decodeCbor (BL.fromStrict contents))
