{-# LANGUAGE MultiWayIf #-}

module Aihc.Cli.Install
  ( InstallResult (..),
    InstallLocations (..),
    InstalledPackage (..),
    archiveIdentityPath,
    archiveHasMembers,
    CompiledExecutable (..),
    ExecutableComponent (..),
    entryModuleName,
    entryTopHandlerModule,
    FcModule (..),
    CompileObservation (..),
    PhaseOutput (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    backendOptionsKey,
    cabalPlatformForTarget,
    compileFcModules,
    LowerTimings (..),
    LiveProbe,
    noLiveProbe,
    enumeratesObjects,
    liveHeapProbe,
    optimizeFcProgram,
    moduleObjectPaths,
    moduleOutputPaths,
    packageLinkArguments,
    buildEnvironmentIdentity,
    defaultBuildRoot,
    install,
    installExecutables,
    dependencyPlans,
    installPlans,
    installWith,
    installWithConfig,
    installWithCaches,
    planInstall,
    installPlanned,
    SessionCompiler,
    newSessionCompiler,
    compileSessionModule,
    sessionScope,
    sessionModuleDocs,
    capiWrapperObjects,
    spliceForeignObjects,
    installTargetRoot,
    TargetRoot (..),
    newModuleCompileConfig,
    coverageCompileConfig,
    coverageDirectory,
    parsePackageTarget,
    planProgressItem,
    inProgressItem,
    planProgressItems,
    planRequestFor,
    planPackagesChecked,
    solvePackagesChecked,
    runInstall,
    runInstallWith,
    sourceFileModuleName,
    withSearchPath,

    -- * The front end, one phase at a time

    -- The pieces of the pipeline that @aihc-dev frontend@ drives one phase
    -- at a time, over every unit of a package, to time each phase on its
    -- own. An install interleaves them per unit in one task graph.
    -- 'Aihc.Dev.Stackage' also uses them. It writes the interfaces of each
    -- package to disk, as an install does.
    ByModule,
    InstanceProvider,
    PackageInputs (..),
    SourceBoot (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    UnitFacts (..),
    UnitId (..),
    addReferencedFacts,
    aliasedExports,
    appendIncludeDirs,
    builtinFunctionModules,
    builtinFunctionScope,
    completeInstanceFacts,
    configMergeCheck,
    configurePackage,
    countSourceTokens,
    excerptSourceLoader,
    externalIncludeDirs,
    ImportedModules (..),
    importedModuleExports,
    unitBuiltins,
    findImportedModules,
    withWiredModules,
    externalTypedFacts,
    importedModuleReaches,
    installPackageHeaders,
    interfaceInstanceProviders,
    isPrivateValue,
    moduleTypeInterface,
    ownModules,
    packageHeaderDirectory,
    packageLocalReexports,
    packagePrimIdentity,
    packageReexports,
    parseSource,
    preparePackageUnit,
    renderTypeErrorKind,
    preprocessPackage,
    primKinds,
    readPackageInputs,
    renderFrontendFailure,
    runConfigureScript,
    selectInstanceProviders,
    sourceDependencies,
    sourceDependencyNames,
    importCanBeLocal,
    sourceModuleUnits,
    sourceModuleUnitsWithReexports,
    takePackageModuleUnits,
    takeUnitBootUnits,
    typeLiteralKindTyCons,
    typeLiteralSupportTerms,
    unitFactsPath,
    unitLabel,
    unitUniqueBase,
    wiredInterfaceModules,
    writeArtifact,
    writeTypeArtifact,
  )
where

import Aihc.Parser.Token qualified as Token
import Aihc.Cabal qualified as Cabal
import Aihc.Doc.Table (ModuleDocs)
import Aihc.Cli.ArtifactCache (sourceFilesHash)
import Aihc.Cli.BuildCache (BuildCache, cacheKey, fetchStorePackage, finishBuild, hasRemoteStore, openBuildCache, remoteStorePackages, uploadStorePackage)
import Aihc.Cli.BuildStamp
  ( FileDigests,
    ModuleDigests (..),
    visibleFact,
    PackageDigests (..),
    knownFileDigest,
    newFileDigests,
    newStampRoots,
    packageDigestsPath,
    saveFileDigests,
    storeEntryName,
    usedPackages,
    writeRecord,
  )
import Aihc.Cli.BuiltinTool (defaultHsc2hsLocator)
import Aihc.Cli.CapiStub (noCapiStubOptions)
import Aihc.Cli.CommandCaches (CommandCaches (..), newCommandCaches)
import Aihc.Cli.CompilerHeaders (cabalPlatformForTarget, ensureCompilerHeaders)
import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    PackageSource (..),
    ResolvedModuleFacts (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    interfaceInstanceProviders,
    moduleReach,
    newModuleProvider,
    newProviderCache,
    writeTypeImports,
    providerCacheForGraph,
    providerModuleOrigin,
    providerPackageRoots,
    storePackage,
  )
import Aihc.Cli.OptimizationPlan (ObjectModel (..), OptimizationPlan (..), optimizationPlan)
import Aihc.Cli.Options (InstallOptions (..), PlanOptions (..))
import Aihc.Cli.PackageManifest (PackageManifest (..), packageArtifactFormatVersion, packageManifestPath, readPackageManifest, writePackageManifest)
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..), progressTaskObserver, quietProgress, renderProgressItem, withProgress)
import Aihc.Cli.StageReport
  ( Stage (..),
    addStageTime,
    newUnitClock,
    readUnitTimes,
    renderStageReport,
    timeStage,
  )
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Cli.TaskGraph
  ( NextTask (..),
    Task (..),
    TaskGraph,
    TaskId (..),
    TaskKind (..),
    addTasks,
    allocateTaskIds,
    endTask,
    renderTaskTimeline,
    runTaskGraphWithSlots,
  )
import Aihc.Cli.WorkerSlots (newWorkerSlots, withWorkerSlot, workerSlotCount)
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningAction (..), defaultWarningOptions, reportAction, sourceImportWarnings)
import Aihc.Fc qualified as Fc
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (Arch, OS, PackageName, Version, buildArch, buildOS, mkPackageName, packageNameOf, parsePackageIdentifier, parseVersionString, showVersion, unFlagAssignment, unFlagName, unPackageName, versionToList)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Hackage.Source (HackageSource)
import Aihc.Hackage.Unlit (LayoutChecks (..))
import Aihc.Lir.Resolve qualified as Lir
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), defaultOptimizationLevel, nativeTargetHasFrameworks, nativeTargetStoreDirectory, targetRunsOnHost)
import Aihc.Native.Emit (largeModuleParts)
import Aihc.Native.Template (newTemplateCache)
import Aihc.PackagePlan
  ( DependencyVersions,
    LockMode (..),
    PackagePlan (..),
    PlanOrigin (..),
    PlanRequest (..),
    PlanRoot (..),
    PlannedPackages (..),
    canonicalPackageName,
    dependencyVersionsFromManifests,
    lookupCoreProvider,
    parseConstraint,
    cachedSourcePackageDescriptionAt,
    planBuildContext,
    packagePatchesPath,
    planPackagesWith,
    solvePackages,
    sourceTreeDigest,
  )
import Aihc.PackagePlan.Incompatibility
  ( FoundIncompatibility (..),
    Incompatibility (..),
    findIncompatibilities,
    incompatibilityConstraint,
    knownIncompatibilities,
    renderIncompatibilityConstraint,
  )
import Aihc.PackagePlan.Lock (lockFileName)
import Aihc.PackagePlan.Project
  ( Project (..),
    ProjectComponent (..),
    ProjectPackage (..),
    ProjectSelection (..),
    loadProject,
    parseProjectTarget,
    projectFileName,
    projectPackageAt,
    resolveProjectTarget,
    selectProject,
    withProject,
  )
import Aihc.PackagePlan.Solver (Solution)
import Aihc.Parser.Syntax (Extension, ImportDecl (..), Module)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Prim.Wiring (builtinFunctionModules)
import Aihc.Resolve
  ( GlobalName (..),
    Located (..),
    ModuleKey (..),
    Package (..),
    PackageId (..),
    ResolutionNamespace (..),
    SourceImport (..),
    lookupModuleExport,
    moduleTopLevelName,
    noModuleSource,
  )
import Aihc.Tc (TcDiagnostic (..), TcSeverity (..), emptyTcInterface)
import Aihc.Th.Quote (moduleHasQuote, quoteImports, quoteLibraryModules)
import Aihc.Th.Splices (PackageFile (..), SpliceRequest (..), moduleHasTypedSplice, moduleSplices)
import Aihc.Util.Parallel (parallelMapIO)
import Aihc.Wasm.Lir qualified as Wasm
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (modifyMVar, newMVar, readMVar)
import Control.Concurrent.STM (TMVar, atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTMVar, readTVar, takeTMVar, tryReadTMVar, tryTakeTMVar, writeTVar)
import Control.DeepSeq (force)
import Control.Exception (ErrorCall (..), Handler (..), SomeAsyncException, SomeException, catches, evaluate, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when, zipWithM)
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.List (dropWhileEnd, foldl', intercalate, isPrefixOf, isSuffixOf, nub, partition, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, normalise, takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile, stderr, stdout)
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Process (proc, readCreateProcessWithExitCode)
import Aihc.Cli.Install.Types
  ( ByModule,
    CompileObservation (..),
    CompiledExecutable (..),
    CompiledPackageModules (..),
    ExecutableComponent (..),
    FcModule (..),
    InstallLocations (..),
    InstallResult (..),
    InstallShared (..),
    InstalledPackage (..),
    LiveProbe,
    LowerTimings (..),
    ModuleBuild (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageBuild (..),
    PackageInputs (..),
    PackageSlot (..),
    PackageTaskContext (..),
    PhaseOutput (..),
    Prefetched (..),
    PreparedDependency (..),
    PreparedPackage (..),
    QuoteLibrary (..),
    ResolveUnitResult (..),
    SourceBoot (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    TypeUnitResult (..),
    UnitFacts (..),
    UnitId (..),
    UnitRuntime (..),
    backendOptionsKey,
    buildEnvironmentIdentity,
    checkPrimBoundsKeyParts,
    codeModelKeyParts,
    compilerKeyParts,
    entryModuleName,
    entryTopHandlerModule,
    flatKeyParts,
    frontendOptionsKey,
    implicitModules,
    enumeratesObjects,
    ltoKeyParts,
    nativeSplicesKeyParts,
    optimizationFlagName,
    optimizationKeyParts,
    profileKeyParts,
    quotePackageKeyParts,
    readStampText,
    reportLog,
    sourceName,
    stableHash,
    unitLabel,
    wiredInterfaceModules,
  )
import Aihc.Cli.Install.PackageStamp (packageStampKey, reuseUnchangedUnits, writePackageStamp)
import Aihc.Cli.Install.Tools
  ( appendIncludeDirs,
    archiveHasMembers,
    buildLibraryArchive,
    buildToolDirectories,
    capiStubOptions,
    capiWrapperObjects,
    compileCapiWrappers,
    compilePackageCFiles,
    compileSpliceForeignFiles,
    configureInputsHash,
    configurePackage,
    coverageDirectory,
    dependencyExternalIncludeDirs,
    dependencyIncludeDirs,
    externalIncludeDirs,
    foreignHeadersHash,
    includeDirectoriesHash,
    installPackageHeaders,
    moduleOutputPaths,
    packageHeaderDirectory,
    packageUnitIdentity,
    preprocessPackage,
    runConfigureScript,
    spliceForeignObjects,
    toolPlanDirectories,
    wasmSysrootIncludeArguments,
    withSearchPath,
  )
import Aihc.Cli.Install.Source
  ( addReferencedFacts,
    builtinFunctionScope,
    byModuleLookupName,
    byModuleUnions,
    dependencyPrimIdentity,
    excerptSourceLoader,
    externalModuleKeys,
    ImportedModules (..),
    importedModuleExports,
    unitBuiltins,
    findImportedModules,
    withWiredModules,
    externalTypedFacts,
    isPrivateValue,
    loadExcerptSources,
    moduleTypeInterface,
    ownModules,
    packagePrimIdentity,
    parseSource,
    primKinds,
    renderFrontendFailure,
    renderTypeErrorKind,
    renderWarnings,
    selectInstanceProviders,
    sourceDependencies,
    sourceDependencyNames,
    importCanBeLocal,
    sourceLocalDependencyNames,
    sourceModuleUnits,
    sourceModuleUnitsWithReexports,
    takePackageModuleUnits,
    takeUnitBootUnits,
    typeLiteralKindTyCons,
    typeLiteralSupportTerms,
    unitUniqueBase,
    writeArtifact,
    writeTypeArtifact,
  )
import Aihc.Cli.Install.Backend
  ( compileFcModules,
    configMergeCheck,
    liveHeapProbe,
    measureTime,
    noLiveProbe,
    optimizeFcProgram,
    renderBackendPhaseTotals,
  )
import Aihc.Cli.Install.Units
  ( aliasedExports,
    completeInstanceFacts,
    importedModuleReaches,
    localReexportExports,
    lookupRuntime,
    preparePackageUnit,
    readDependencyResults,
    runBackendUnit,
    runDesugarUnit,
    runResolveUnit,
    runTypeUnit,
    taskModuleDocs,
    unitFactsPath,
    writeFlatText,
  )
import Aihc.Hackage.Util (removeFileIfExists)

-- | Install a package with the progress on stderr, and name the store
-- entry on stdout.
runInstall :: InstallOptions -> IO ()
runInstall = runInstallWith id

-- | 'runInstall' with a change to the compile config that the options give.
runInstallWith :: (ModuleCompileConfig -> ModuleCompileConfig) -> InstallOptions -> IO ()
runInstallWith adjust options = do
  result <- withProgress stderr (\reporter -> installWithConfig reporter options adjust)
  putStrLn ("store: " <> installStorePath result)

-- | Install a package without progress. The verbose and timing messages go
-- to stdout. A library caller, such as a test, uses this entry point.
install :: InstallOptions -> IO InstallResult
install = installWith (quietProgress stdout)

-- | Install a package and report the progress, the verbose messages, and
-- the timing messages to the reporter. A test gives a reporter that writes
-- to a file and reads the file. The test must not redirect the process
-- stdout instead: the test runner writes its progress to stdout from other
-- threads, and a redirect would capture that progress.
installWith :: ProgressReporter -> InstallOptions -> IO InstallResult
installWith reporter options = installWithConfig reporter options id

-- | 'installWith' with a change to the compile config that the options
-- give.
installWithConfig :: ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO InstallResult
installWithConfig reporter options adjust = do
  caches <- newCommandCaches
  installWithCaches caches reporter options adjust

-- | 'installWithConfig' that is a part of a command.
installWithCaches :: CommandCaches -> ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO InstallResult
installWithCaches caches reporter options adjust = do
  plan <- planInstall caches reporter options
  installPlanned caches reporter options adjust plan

-- | Solve the plan of an install. 'installPlanned' then installs the root
-- of the plan. A caller that installs the same package many times with the
-- same dependencies, such as the repl, can solve the plan one time.
planInstall :: CommandCaches -> ProgressReporter -> InstallOptions -> IO PackagePlan
planInstall caches reporter options = do
  when (installPositionIndependent options && installTarget options /= Wasm32Wasip3) $
    ioError (userError "--position-independent requires the wasm32-wasip3 target")
  let report = progressReport reporter
      verbose message = when (installVerbose options) (report (ProgressLog message))
  -- The Hackage messages go through the reporter. A direct write to the
  -- handle moves the cursor under the live frame, and the next frame then
  -- erases the wrong lines.
  hackageSource <- defaultHackageSource (planOffline (installPlanOptions options)) (report . ProgressLog)
  TargetRoot root origin lockDirectory components project <- installTargetRoot caches (planProject (installPlanOptions options)) (installPackageTarget options)
  unless (null components) $
    ioError (userError (installPackageTarget options <> " names an executable or a test suite, and install builds the library of a package. Use build for an executable and test for a test suite"))
  request <- planRequestFor hackageSource (installPlanOptions options) (cabalPlatformForTarget (installTarget options)) project (maybe [] pure (installWorkspace options)) lockDirectory verbose
  planned <- planPackagesChecked caches (planKeepIncompatible (installPlanOptions options)) reporter request {requestRoots = [root]}
  plan <- case plannedRoots planned of
    [rootPlan] -> pure rootPlan
    _ -> ioError (userError "The plan has no root")
  -- The plan finds the package being installed by its name, which marks
  -- it local. What the user asked for decides instead: a directory is local,
  -- a Hackage release is not.
  pure plan {planOrigin = origin}

-- | Install the root of a plan from 'planInstall'.
installPlanned :: CommandCaches -> ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> IO InstallResult
installPlanned caches reporter options adjust plan = do
  (config, locations) <- plannedConfig caches reporter options adjust plan
  installedResult <$> installPackagePlan config locations plan

-- | The compile config and the locations of an install of a plan.
plannedConfig :: CommandCaches -> ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> IO (ModuleCompileConfig, InstallLocations)
plannedConfig caches reporter options adjust plan = do
  storeRoot <- maybe defaultStoreRoot makeAbsolute (installStoreRoot options)
  let target = installTarget options
      targetDirectory = nativeTargetStoreDirectory target
      useColor = progressColor reporter
      report = progressReport reporter
  let verbose message = when (installVerbose options) (report (ProgressLog message))
      printTimings = if installPrintTimings options then Just (report . ProgressLog) else Nothing
  report (ProgressPlan (planProgressItems [plan]))
  -- The build tools run in the package root, so the paths of their outputs
  -- are absolute. See also 'planSourcePath'.
  buildRoot <- maybe (pure (defaultBuildRoot (planSourcePath plan))) makeAbsolute (installBuildRoot options)
  levelConfig <- newModuleCompileConfig caches target (storeRoot </> targetDirectory) (installLto options) (installOptimization options)
  let config =
        adjust
          levelConfig
            { compileKeepCore = installKeepCore options,
              compileRemarks = installRemarks options,
              compileKeepGrin = installKeepGrin options,
              compileKeepNative = installKeepNative options,
              compilePackagePatches = planPackagePatches (installPlanOptions options),
              compileLint = installLint options,
              compileCheckPrimBounds = installCheckPrimBounds options,
              compileNoCode = installNoCode options,
              compileCodeModel = if installPositionIndependent options then Wasm.PositionIndependent else Wasm.Static,
              compileVerbose = verbose,
              compilePrintTimings = printTimings,
              compileTimingReport = installTimingReport options,
              compileCacheSettings = Nothing,
              compileUseColor = useColor,
              compileProgress = reporter
            }
      locations =
        InstallLocations
          { locationStoreRoot = storeRoot </> targetDirectory,
            locationBuildRoot = buildRoot </> targetDirectory,
            locationImmutable = installImmutable options,
            locationReinstall = installReinstall options
          }
  pure (config, locations)

-- | The compile config of a command at the given level, with no output
-- kept, no lint, and no messages. Each command then sets what its own
-- options ask for. The headers of the target go under the store and not
-- under a build directory, because an immutable install writes no build
-- directory at all.
newModuleCompileConfig :: CommandCaches -> NativeTarget -> FilePath -> Bool -> OptimizationLevel -> IO ModuleCompileConfig
newModuleCompileConfig caches target storeTargetRoot lto level = do
  -- The identity runs the C compiler, and the plan of the build does not
  -- need it. Thus it is computed while the build plans. 'installGraph' waits
  -- for it before the first task.
  identity <- async (buildEnvironmentIdentity caches target)
  buildIdentity <- unsafeInterleaveIO (wait identity)
  headerDirectory <- ensureCompilerHeaders target storeTargetRoot
  hsc2hs <- defaultHsc2hsLocator
  let plan = optimizationPlan lto level
  pure
    ModuleCompileConfig
      { compileBuildIdentity = buildIdentity,
        compileCaches = caches,
        compileKeepCore = False,
        compileKeepGrin = False,
        compileKeepLir = False,
        compileKeepNative = False,
        compileLint = False,
        compileCheckPrimBounds = False,
        compileLto = planWholeProgram plan,
        compilePasses = planPasses plan,
        compileGrinPointsTo = planGrinPointsTo plan,
        compileObjectModel = EnumeratedObjects,
        compileGrinNodeResults = planGrinNodeResults plan,
        compileModuleInterfaces = planModuleInterfaces plan,
        compileProfileAllocations = False,
        compileProfile = False,
        compileTicky = False,
        compileCoverage = False,
        compileFuzz = False,
        compileDebugSymbols = False,
        compileInfoTableMap = False,
        compileNoCode = False,
        compileFlatRoot = Nothing,
        compileFlatHidden = False,
        compileOptimization = level,
        compileTarget = target,
        compileCodeModel = Wasm.Static,
        compileHeaderDirectory = headerDirectory,
        compileHsc2hs = hsc2hs,
        compilePackagePatches = True,
        compileVerbose = const (pure ()),
        compilePrintTimings = Nothing,
        compileTimingReport = Nothing,
        compileCacheSettings = Nothing,
        compileUseColor = False,
        compileWarningOptions = defaultWarningOptions,
        compileProgress = quietProgress stdout,
        compileObserver = Nothing,
        compileRemarks = False,
        compileSplices = Nothing,
        compileNativeSplicePackages = [],
        compileNativeSplicesByDefault = False,
        compileHostRunsTarget = False,
        compileNativeSplices = False,
        compileCanRunSplices = True,
        compileStagedPackages = Map.empty,
        compileSpliceOrigin = Nothing,
        compileQuotePackageId = Nothing,
        compileProviderCache = Nothing,
        compileBuildTool = Nothing
      }

-- | The config of a package the user did not name. The flags that keep the
-- output of a phase, and the flag for the optimization remarks, name the
-- packages the user named alone, so a dependency in the store is never
-- rejected for lacking those outputs.
--
-- This config also has no info table map and no tick boxes, and it has the
-- passes of the level again. 'slotConfig' adds the map and the tick boxes of
-- a local package. Thus a dependency in the store keeps its store entry.
--
-- The package that @aihc flatten@ writes has no code. Its dependencies have
-- code, because its splices run that code.
dependencyCompileConfig :: ModuleCompileConfig -> ModuleCompileConfig
dependencyCompileConfig config =
  levelPasses
    { compileKeepCore = False,
      compileNoCode = compileNoCode config && isNothing (compileFlatRoot config),
      compileFlatRoot = Nothing,
      compileFlatHidden = False,
      compileCoverage = False,
      compileInfoTableMap = False,
      compileRemarks = False,
      compileKeepGrin = False,
      compileKeepLir = False,
      compileKeepNative = False,
      compileCodeModel = Wasm.Static
    }
  where
    plan = optimizationPlan (compileLto config) (compileOptimization config)
    levelPasses
      | compileCoverage config = config {compilePasses = planPasses plan, compileModuleInterfaces = planModuleInterfaces plan}
      | otherwise = config

-- | The config of the programs and of the local packages, with @--coverage@:
-- tick boxes and no System FC passes. See 'compileCoverage'.
coverageCompileConfig :: ModuleCompileConfig -> ModuleCompileConfig
coverageCompileConfig config = config {compileCoverage = True, compilePasses = [], compileModuleInterfaces = False}

-- | Where a local package builds unless @--build-root@ says otherwise.
defaultBuildRoot :: FilePath -> FilePath
defaultBuildRoot root = root </> ".aihc-target"

-- | What the progress names a planned package: its name and version.
planProgressItem :: PackagePlan -> ProgressItem
planProgressItem plan =
  ItemPackage (T.pack (unPackageName (planName plan) <> "-" <> showVersion (Cabal.packageVersion (planDescription plan))))

-- | The packages of the plans in the order they build: the dependencies
-- of a package before it, and each package once.
planProgressItems :: [PackagePlan] -> [ProgressItem]
planProgressItems = reverse . snd . foldl' visit (Set.empty, [])
  where
    -- The plans share their dependencies. When a package is in the list,
    -- its dependencies are also in the list, so the walk stops there.
    visit reached@(seen, _) plan
      | Set.member item seen = reached
      | otherwise =
          let (below, items) = foldl' visit reached (planDependencyPlans plan)
           in (Set.insert item below, item : items)
      where
        item = planProgressItem plan

-- | What the input of a command names: the root of its plan, where the
-- root comes from, and where its lock file lives.
data TargetRoot = TargetRoot
  { targetPlanRoot :: !PlanRoot,
    targetOrigin :: !PlanOrigin,
    targetLockDirectory :: !(Maybe FilePath),
    -- | The components that the input selects, such as @exe:NAME@ or
    -- @test:NAME@. An empty list selects none in particular.
    targetComponents :: ![ProjectComponent],
    -- | The project of the root, when the root is one of its packages.
    targetProject :: !(Maybe Project)
  }

-- | Turn the input of a command into a plan root.
--
-- An existing directory is used as-is, and its lock lives beside its cabal
-- file. A target of the project, such as @exe:NAME@, @PKG:test:NAME@ or
-- the name of a project package, is the directory of that package. Anything else
-- is parsed as a Hackage package name with an optional version (@NAME@ or
-- @NAME-VERSION@). Hackage targets do not use a lock file. Without a
-- version, the solver selects one.
--
-- The project applies only to a root that is one of its packages, as
-- @cabal@ builds only the packages of a project in that project. The root
-- directory of a project that is not also a package is an error.
installTargetRoot :: CommandCaches -> ProjectSelection -> String -> IO TargetRoot
installTargetRoot caches selection given = do
  project <- selectProject (cachedDescriptions caches) selection
  -- The paths of the source files are normal paths. The root must also be
  -- a normal path, or @makeRelative@ does not remove the root from a source
  -- path. For example, the root @./P@ is not a prefix of the file @P/A.hs@.
  let target = normalise given
  isDirectory <- doesDirectoryExist target
  if isDirectory
    then do
      refuseProjectRoot caches selection project target
      (cabalFile, _) <- cachedSourcePackageDescriptionAt (cachedDescriptions caches) target
      member <- maybe (pure Nothing) (`projectPackageAt` target) project
      pure (TargetRoot (RootLocal target) PlanLocal (Just (takeDirectory cabalFile)) [] (project <* member))
    else do
      inProject <-
        case (project, parseProjectTarget target) of
          (Just found, Just projectTarget) ->
            either (ioError . userError) (pure . fmap (found,)) (resolveProjectTarget found projectTarget)
          _ -> pure Nothing
      case inProject of
        Just (found, (name, components)) -> do
          let directory = projectPackageDirectory (projectPackages found Map.! name)
          (cabalFile, _) <- cachedSourcePackageDescriptionAt (cachedDescriptions caches) directory
          pure (TargetRoot (RootLocal directory) PlanLocal (Just (takeDirectory cabalFile)) components (Just found))
        Nothing -> case parsePackageTarget target of
          Nothing ->
            ioError
              ( userError
                  (target <> " is not an existing directory, a target of a cabal.project, nor a Hackage package name (NAME[-VERSION])")
              )
          Just (name, requestedVersion) -> do
            version <- forM requestedVersion $ \text ->
              maybe (ioError (userError ("Invalid version " <> text))) pure (parseVersionString text)
            pure (TargetRoot (RootHackage name version) PlanHackage Nothing [] Nothing)

-- | Refuse a directory that is the root of a project and that has no Cabal
-- file of its own. The search for a Cabal file continues in the
-- subdirectories, so it takes one of the project packages. The user did not
-- select that package, and the plan does not apply the project to it.
refuseProjectRoot :: CommandCaches -> ProjectSelection -> Maybe Project -> FilePath -> IO ()
refuseProjectRoot _ ProjectIgnored _ _ = pure ()
refuseProjectRoot caches _ selected directory = do
  isPackage <- any (".cabal" `isSuffixOf`) <$> listDirectory directory
  unless isPackage $ do
    root <- canonicalizePath directory
    let file = root </> projectFileName
    hasProject <- doesFileExist file
    rooted <-
      case selected of
        Just project | projectRoot project == root -> pure (Just project)
        _ | hasProject -> Just <$> loadProject (cachedDescriptions caches) file
        _ -> pure Nothing
    forM_ rooted $ \project -> do
      let packages = projectPackages project
          executables = ["exe:" <> name | package <- Map.elems packages, name <- projectPackageExecutables package]
          targets = executables <> map unPackageName (Map.keys packages)
      ioError
        ( userError
            ( directory
                <> " is the root of the project "
                <> projectFile project
                <> " and not a package. In that directory, use one of these targets: "
                <> intercalate ", " targets
            )
        )

-- | Split a Hackage target into its package name and optional version.
parsePackageTarget :: String -> Maybe (String, Maybe String)
parsePackageTarget target = do
  (name, version) <- parsePackageIdentifier target
  pure (unPackageName name, showVersion <$> version)

-- | The plan request the command-line plan options describe, without its
-- roots and goals. The packages and the constraints of a project come
-- before the workspaces and the command-line constraints. A local target
-- uses @aihc.lock@ in the given directory, unless the options do not use a
-- lock.
planRequestFor :: Maybe HackageSource -> PlanOptions -> (OS, Arch) -> Maybe Project -> [FilePath] -> Maybe FilePath -> (String -> IO ()) -> IO PlanRequest
planRequestFor hackage options platform project workspaces lockDirectory verbose = do
  constraints <- forM (planConstraints options) $ \text ->
    either (ioError . userError) pure (parseConstraint text)
  lockMode <-
    case (planLocked options, planUpdate options, planUpdatePackages options) of
      (True, False, []) -> pure LockLocked
      (False, True, []) -> pure LockUpdateAll
      (False, False, []) -> pure LockNormal
      (False, False, names) -> pure (LockUpdate (map mkPackageName names))
      _ -> ioError (userError "--locked, --update, and --update-package exclude one another")
  -- pkg-config describes the host, so only a plan for the host reads it.
  pkgConfigModules <-
    if platform == (buildOS, buildArch)
      then hostPkgConfigModules
      else pure Nothing
  patches <- if planPackagePatches options then Just <$> packagePatchesPath else pure Nothing
  pure . maybe id withProject project $
    PlanRequest
      { requestRoots = [],
        requestGoals = [],
        requestExecutables = Nothing,
        requestTestSuites = False,
        requestCheckBuildTools = True,
        requestProjectPackages = planLocalPackages options,
        requestWholePackages = Set.empty,
        requestWorkspaces = workspaces,
        requestHackage = hackage,
        requestPatches = patches,
        requestPlatform = platform,
        requestConstraints = concat constraints,
        requestCoreLibs = planCoreLibs options,
        requestPins = planPins options,
        requestLockFile = if planUseLock options then (</> lockFileName) <$> lockDirectory else Nothing,
        requestLockMode = lockMode,
        requestAllowKnownBad = planAllowKnownBad options,
        requestPkgConfigModules = pkgConfigModules,
        requestVerbose = verbose
      }

-- | 'planPackages', and then a check of the plan for each known
-- incompatibility. The plan gets the constraints that correct the
-- incompatibilities, and the plan is solved again. A message gives the
-- added constraints. When the first argument is 'True', or when the plan
-- comes locked, the plan does not change. Then a message gives the
-- constraints.
planPackagesChecked :: CommandCaches -> Bool -> ProgressReporter -> PlanRequest -> IO PlannedPackages
planPackagesChecked caches = checkedWith (planPackagesWith (cachedDescriptions caches)) plannedSolution

-- | 'solvePackages' with the check of 'planPackagesChecked'. It gives only
-- the solution, and it does not download the Hackage releases.
solvePackagesChecked :: CommandCaches -> Bool -> ProgressReporter -> PlanRequest -> IO Solution
solvePackagesChecked caches = checkedWith (solvePackages (cachedDescriptions caches)) id

-- | Plan with the function, and check the solution that the second
-- function gets from the result. A new plan can have a different
-- incompatibility. Thus the check continues until the plan has no
-- incompatibility, or until the plan already has each constraint.
checkedWith :: (PlanRequest -> IO a) -> (a -> Solution) -> Bool -> ProgressReporter -> PlanRequest -> IO a
checkedWith plan solutionOf keep reporter = go
  where
    go request = do
      planned <- plan request
      case findIncompatibilities knownIncompatibilities (solutionOf planned) of
        [] -> pure planned
        found
          | keep || requestLockMode request == LockLocked || null added -> do
              progressReport reporter (ProgressLog (incompatibilityWarning found))
              pure planned
          | otherwise -> do
              progressReport reporter (ProgressLog (incompatibilityFix found))
              go request {requestConstraints = requestConstraints request <> added}
          where
            added = filter (`notElem` requestConstraints request) (nub (map (incompatibilityConstraint . foundIncompatibility) found))

incompatibilityWarning :: [FoundIncompatibility] -> String
incompatibilityWarning found =
  intercalate
    "\n"
    ( map (("Warning: known incompatibility: " <>) . describeIncompatibility) found
        <> [ "The build will likely fail.",
             "To fix this, pass " <> unwords ["--constraint \"" <> renderIncompatibilityConstraint (foundIncompatibility entry) <> "\"" | entry <- found] <> "."
           ]
    )

incompatibilityFix :: [FoundIncompatibility] -> String
incompatibilityFix found =
  intercalate
    "\n"
    ( map (("Known incompatibility: " <>) . describeIncompatibility) found
        <> [ "Added " <> renderFixes found <> " to the plan.",
             "To keep the plan, pass --keep-incompatible-constraints."
           ]
    )

describeIncompatibility :: FoundIncompatibility -> String
describeIncompatibility entry =
  unPackageName (incompatibilityPackage incompatibility)
    <> "-"
    <> showVersion (foundPackageVersion entry)
    <> " does not work with "
    <> unPackageName (incompatibilityDependency incompatibility)
    <> "-"
    <> showVersion (foundDependencyVersion entry)
    <> "."
  where
    incompatibility = foundIncompatibility entry

renderFixes :: [FoundIncompatibility] -> String
renderFixes found =
  (if length found == 1 then "the constraint " else "the constraints ")
    <> intercalate ", " ["\"" <> renderIncompatibilityConstraint (foundIncompatibility entry) <> "\"" | entry <- found]

-- | The modules that @pkg-config --list-all@ names. When the program is
-- not available, no module is, as for cabal-install. When the program
-- fails, the plan does not examine the modules.
hostPkgConfigModules :: IO (Maybe (Set.Set String))
hostPkgConfigModules = do
  result <- try (readCreateProcessWithExitCode (proc "pkg-config" ["--list-all"]) "")
  pure $ case result of
    Left (_ :: IOException) -> Just Set.empty
    Right (ExitSuccess, output, _) -> Just (Set.fromList [name | name : _ <- map words (lines output)])
    Right (ExitFailure _, _, _) -> Nothing

installPackagePlan :: ModuleCompileConfig -> InstallLocations -> PackagePlan -> IO InstalledPackage
installPackagePlan config locations plan = do
  (roots, _) <- installGraph config locations [plan] []
  case roots of
    [slot] -> atomically (readTMVar (slotInstalled slot))
    _ -> ioError (userError "The plan has no root")

-- | A compiler for the modules that a session adds to a package one at a
-- time, as @aihc repl@ does. The compiler installs the package and its
-- dependencies one time. Then it compiles each new module in this process,
-- as a unit of its own. It does not install the package again, and it does
-- not read the modules that it compiled before again. Thus the time of a
-- module does not increase with the number of modules before it.
data SessionCompiler = SessionCompiler
  { sessionCompilerContext :: !PackageTaskContext,
    -- | The language of the modules, as the @default-language@ field of a
    -- Cabal file gives it.
    sessionCompilerLanguage :: !(Maybe String),
    sessionCompilerVersions :: !DependencyVersions,
    -- | The unit of each module that compiled.
    sessionCompilerUnits :: !(IORef (Map.Map UnitId UnitRuntime)),
    -- | The identity of the next unit.
    sessionCompilerNext :: !(IORef Int)
  }

-- | Install the package of the plan and its dependencies, and make a
-- compiler for the modules that a session adds to the package. Usually
-- the package has no modules at this time.
newSessionCompiler :: CommandCaches -> ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> Maybe String -> IO SessionCompiler
newSessionCompiler caches reporter options adjust plan language = do
  (planned, locations) <- plannedConfig caches reporter options adjust plan
  -- A splice compiles the modules below it again in a package of its own.
  -- The session has no such package, so its modules do not run splices.
  let config = (selectQuotePackageId (planName plan) planned) {compileSplices = Nothing}
  (roots, _) <- installGraph config locations [plan] []
  slot <- case roots of
    [slot] -> pure slot
    _ -> ioError (userError "The plan has no root")
  let installedOf below =
        atomically (tryReadTMVar (slotInstalled below))
          >>= maybe (ioError (userError ("The package is not installed: " <> unPackageName (planName (slotPlan below))))) pure
  package <- installedOf slot
  direct <- mapM installedOf (slotDependencies slot)
  closure <- mapM installedOf (slotClosure slot)
  let identityOf installed = PackageId (packageManifestUnitId (installedManifest installed))
      storePathOf = installStorePath . installedResult
      resolvePackage = Package (installedName package) (identityOf package)
      primIdentity = dependencyPrimIdentity resolvePackage closure
      outputRoot = storePathOf package
  cache <- maybe newProviderCache providerCacheForGraph (compileProviderCache config)
  provider <-
    newModuleProvider
      (Fc.factIndex (primKinds primIdentity) primIdentity)
      cache
      (Map.fromList [(identityOf installed, storePackage (storePathOf installed)) | installed <- closure])
      [ (Package (installedName installed) (identityOf installed), packageManifestModules manifest, packageManifestReexports manifest, storePackage (storePathOf installed))
      | installed <- direct,
        let manifest = installedManifest installed
      ]
  digests <- newFileDigests Nothing
  stampRoots <- newStampRoots outputRoot (takeDirectory outputRoot) [] (locationStoreRoot locations) (pure Nothing) (planSourcePath plan) digests
  used <- usedPackages stampRoots (map snd (providerPackageRoots provider))
  phaseTimings <- newIORef mempty
  spliceLock <- newMVar ()
  finishedStaged <- newIORef Map.empty
  spliceOnce <- newMemo
  units <- newIORef Map.empty
  next <- newIORef 0
  pure
    SessionCompiler
      { sessionCompilerContext =
          PackageTaskContext
            { taskModuleCompileConfig = config,
              taskFrontendOptionsKey = T.pack (frontendOptionsKey config),
              taskBackendOptionsKey = T.pack (backendOptionsKey config),
              taskStorePath = outputRoot,
              taskResolvePackage = resolvePackage,
              taskPrimIdentity = primIdentity,
              taskLocalReexports = Map.empty,
              taskDependencyVersions = dependencyVersionsFromManifests [(installedName installed, installedVersion installed) | installed <- direct],
              taskWarnings = False,
              taskPackageRoot = planSourcePath plan,
              taskModuleProvider = provider,
              taskCapiStubOptions = noCapiStubOptions,
              taskStampRoots = stampRoots,
              taskUsedPackages = used,
              taskBuildCache = Nothing,
              taskModuleParts = largeModuleParts 1 id Nothing,
              taskBackendPhaseTimings = phaseTimings,
              taskSpliceLock = spliceLock,
              taskFinishedStaged = finishedStaged,
              taskSpliceOnce = spliceOnce,
              taskModuleUnits = Map.empty
            },
        sessionCompilerLanguage = language,
        sessionCompilerVersions = dependencyVersionsFromManifests [(installedName installed, installedVersion installed) | installed <- direct],
        sessionCompilerUnits = units,
        sessionCompilerNext = next
      }

-- | Compile the module in the file, which is in the directory of the
-- package of the session, and give the path of its object. The module can
-- import the modules that compiled before it. If the module does not
-- compile, the error has its diagnostics, and the session does not keep
-- the module.
compileSessionModule :: SessionCompiler -> FilePath -> IO FilePath
compileSessionModule compiler path = do
  let base = sessionCompilerContext compiler
      config = taskModuleCompileConfig base
      root = taskPackageRoot base
      headerDirectory = compileHeaderDirectory config
      versions = sessionCompilerVersions compiler
      resolvePackage = taskResolvePackage base
      fileInfo = sessionFileInfo compiler path
  (source, _, _) <- parseSource (reportLog config) headerDirectory root versions fileInfo
  known <- readIORef (sessionCompilerUnits compiler)
  identifier <- atomicModifyIORef' (sessionCompilerNext compiler) (\current -> (current + 1, current))
  let unitOfModule = Map.fromList [(sourceName other, sourceUnitId (runtimeUnit runtime)) | runtime <- Map.elems known, other <- sourceUnitSources (runtimeUnit runtime)]
      dependencies = nub [unitId | name <- sourceLocalDependencyNames (packageName resolvePackage) source, Just unitId <- [Map.lookup name unitOfModule]]
      unit =
        SourceUnit
          { sourceUnitId = UnitId identifier,
            sourceUnitOrder = identifier,
            sourceUnitSources = [source],
            sourceUnitDependencies = sortOn id dependencies,
            sourceUnitBelow =
              IntSet.unions
                [ IntSet.insert below (sourceUnitBelow (runtimeUnit (lookupRuntime known dependency)))
                | dependency@(UnitId below) <- dependencies
                ]
          }
      context = base {taskModuleUnits = Map.insert (sourceName source) (UnitId identifier) unitOfModule}
  -- The tasks of the unit run here one after the other, not in a graph.
  -- Thus the identities of the tasks are not used.
  runtime <-
    UnitRuntime unit False Nothing (TaskId 0) (TaskId 0) (TaskId 0) (TaskId 0)
      <$> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newIORef False
      <*> newUnitClock
  let runtimes = Map.insert (UnitId identifier) runtime known
  runResolveUnit context runtimes runtime
  step <- runTypeUnit context runtimes runtime
  resolved <- atomically (readTMVar (runtimeResolveResult runtime))
  typed <- atomically (readTMVar (runtimeTypeResult runtime))
  failure <-
    renderFrontendFailure
      (excerptSourceLoader headerDirectory root versions [fileInfo])
      (resolveUnitParseDiagnostics resolved)
      (resolveUnitErrors resolved)
      [(unitLabel unit, diagnostic) | diagnostic <- typeUnitDiagnostics typed, diagSeverity (located diagnostic) == TcError]
  let message = dropWhileEnd (== '\n') failure
  unless (null message) (ioError (userError (message <> "\n")))
  unless (typeUnitSuccess typed) (ioError (userError ("The module " <> T.unpack (sourceName source) <> " does not compile.")))
  runDesugarUnit runtime step >>= runBackendUnit context runtime
  modifyIORef' (sessionCompilerUnits compiler) (Map.insert (UnitId identifier) runtime)
  pure (outputObjectPath (moduleOutputPaths (taskStorePath context) (compileTarget config) (sourceName source)))

-- | The settings of the file of a module of the session.
sessionFileInfo :: SessionCompiler -> FilePath -> HackageCabal.FileInfo
sessionFileInfo compiler path =
  HackageCabal.FileInfo
    { HackageCabal.fileInfoPath = path,
      HackageCabal.fileInfoName = makeRelative (taskPackageRoot (sessionCompilerContext compiler)) path,
      HackageCabal.fileInfoExtensions = [],
      HackageCabal.fileInfoCppOptions = [],
      HackageCabal.fileInfoIncludeDirs = [],
      HackageCabal.fileInfoLanguage = sessionCompilerLanguage compiler,
      HackageCabal.fileInfoDependencies = [],
      HackageCabal.fileInfoBuildTools = [],
      HackageCabal.fileInfoPreprocessor = Nothing,
      HackageCabal.fileInfoC2hsHeader = Nothing,
      HackageCabal.fileInfoLiterateFilter = Nothing,
      HackageCabal.fileInfoLayoutChecks = CheckLayout,
      HackageCabal.fileInfoIgnoreAsserts = Nothing,
      HackageCabal.fileInfoUnboxStrictFields = Nothing
    }

-- | The scope of the module in the file, which is in the directory of the
-- package of the session: the top-level entity of a name in a namespace.
-- The module can import the modules that compiled before it. The session
-- does not compile the module and does not keep it.
sessionScope :: SessionCompiler -> FilePath -> IO (ResolutionNamespace -> Syntax.Name -> Maybe GlobalName)
sessionScope compiler path = do
  let base = sessionCompilerContext compiler
      config = taskModuleCompileConfig base
      resolvePackage = taskResolvePackage base
      provider = taskModuleProvider base
  (source, _, _) <- parseSource (reportLog config) (compileHeaderDirectory config) (taskPackageRoot base) (sessionCompilerVersions compiler) (sessionFileInfo compiler path)
  known <- readIORef (sessionCompilerUnits compiler)
  let unitOfModule = Map.fromList [(sourceName other, sourceUnitId (runtimeUnit runtime)) | runtime <- Map.elems known, other <- sourceUnitSources (runtimeUnit runtime)]
      below = nub [unitId | name <- sourceLocalDependencyNames (packageName resolvePackage) source, Just unitId <- [Map.lookup name unitOfModule]]
  dependencyResults <- readDependencyResults runtimeResolveResult known below
  visibleModules <- findImportedModules provider resolvePackage [sourceName source] (sourceDependencies source)
  let availableExports = localReexportExports base (mconcat (map resolveUnitExports dependencyResults) <> importedModuleExports visibleModules)
  (_, moduleUnits) <- takePackageModuleUnits resolvePackage [source]
  case moduleUnits of
    [moduleUnit] -> pure (moduleTopLevelName (builtinFunctionScope resolvePackage availableExports) availableExports moduleUnit)
    _ -> ioError (userError "The session has no tree for the module.")

-- | The documentation table of a module of the package of the session, or
-- of a package below it.
sessionModuleDocs :: SessionCompiler -> PackageId -> Text -> IO (Maybe ModuleDocs)
sessionModuleDocs compiler = taskModuleDocs (sessionCompilerContext compiler)

-- | Install the packages below the executables and compile the modules and
-- C sources of each executable, all in one task graph. The user named the
-- executables, so they keep the outputs the config asks for; the packages
-- below are dependencies.
installExecutables :: ModuleCompileConfig -> InstallLocations -> [ExecutableComponent] -> IO [CompiledExecutable]
installExecutables config locations components = do
  (_, executables) <- installGraph config locations [] components
  forM executables $ \slot -> do
    compiled <- atomically (readTMVar (executableSlotCompiled slot))
    packages <- mapM (atomically . readTMVar . slotInstalled) (executableSlotClosure slot)
    pure compiled {compiledPackages = packages}

-- | The store packages below the executables whose own closures hold no
-- local package, each once, in the order the plan walks them. A local
-- package and each package above it are not in the list.
dependencyPlans :: InstallLocations -> [ExecutableComponent] -> [PackagePlan]
dependencyPlans locations components = reverse (filter ((storeOnly LazyMap.!) . planSourcePath) everyPlan)
  where
    roots = concatMap componentDependencies components
    everyPlan = snd (foldl' visit (Set.empty, []) roots)
    visit (seen, found) plan
      | planSourcePath plan `Set.member` seen = (seen, found)
      | otherwise = foldl' visit (Set.insert (planSourcePath plan) seen, plan : found) (planDependencyPlans plan)
    -- The map is lazy, so each value can read the values of the
    -- dependencies of its package.
    storeOnly =
      LazyMap.fromList
        [ (planSourcePath plan, storeBound locations plan && all ((storeOnly LazyMap.!) . planSourcePath) (planDependencyPlans plan))
        | plan <- everyPlan
        ]

-- | Install the plans as dependencies in one task graph, so the outputs
-- that the config keeps are not written for them.
installPlans :: ModuleCompileConfig -> InstallLocations -> [PackagePlan] -> IO ()
installPlans config locations plans = void (installGraph (dependencyCompileConfig config) locations plans [])

-- | The threads of the install graph more than its worker slots. A task
-- that waits for the remote build cache gives back its slot, and one of
-- these threads can then start a different task. Thus this number of tasks
-- can wait for the remote build cache at one time with no loss of slots.
--
-- Without a remote build cache, no task gives back its slot. These threads
-- then only change the order of the tasks from one run to the next.
cacheWaitingThreads :: Maybe BuildCache -> Int
cacheWaitingThreads buildCache = if maybe False hasRemoteStore buildCache then 16 else 0

-- | Install the closure of the plans and of the executables in one task
-- graph. A unit waits on the units it imports and on nothing else of the
-- packages below. The result is the slots of the roots and of the
-- executables.
--
-- A store package is published when the graph ends, not when its own
-- tasks end: a dependent reads its headers from the directory it builds in
-- while the graph runs. When a package fails, the packages that finished
-- are published all the same.
installGraph :: ModuleCompileConfig -> InstallLocations -> [PackagePlan] -> [ExecutableComponent] -> IO ([PackageSlot], [ExecutableSlot])
installGraph config locations plans components = do
  _ <- evaluate (length (compileBuildIdentity config))
  capabilities <- getNumCapabilities
  slotsRef <- newIORef Map.empty
  rootsRef <- newIORef []
  executablesRef <- newIORef []
  temporaryRoots <- newIORef Set.empty
  phaseTimings <- newIORef mempty
  unitTimesRef <- newIORef []
  providerCache <- maybe newProviderCache providerCacheForGraph (compileProviderCache config)
  spliceLock <- newMVar ()
  finishedStaged <- newIORef Map.empty
  fileDigests <- newFileDigests (Just (locationBuildRoot locations </> "file-digests.cbor"))
  stagedDigests <- newFileDigests Nothing
  stagingRoot <- newMVar Nothing
  buildTools <- newMemo
  spliceOnce <- newMemo
  workerSlots <- newWorkerSlots capabilities
  templates <- newTemplateCache
  buildCache <- openBuildCache (progressReport (compileProgress config) . ProgressLogOnce) (compileCacheSettings config) (Just workerSlots) (takeDirectory (locationStoreRoot locations)) (locationBuildRoot locations)
  let shared =
        InstallShared
          { sharedConfig = config,
            sharedLocations = locations,
            sharedTemporaryRoots = temporaryRoots,
            sharedStagingRoot = stagingRoot,
            sharedBackendPhaseTimings = phaseTimings,
            sharedUnitTimes = unitTimesRef,
            sharedProviderCache = providerCache,
            sharedFileDigests = fileDigests,
            sharedStagedDigests = stagedDigests,
            sharedBuildCache = buildCache,
            sharedWorkerSlots = workerSlots,
            sharedTemplates = templates,
            sharedSpliceLock = spliceLock,
            sharedFinishedStaged = finishedStaged,
            sharedSpliceOnce = spliceOnce,
            sharedBuildTools = buildTools
          }
      removeTemporaryRoots = do
        readIORef temporaryRoots >>= mapM_ removeTemporaryStoreRoot . Set.toList
        readMVar stagingRoot >>= mapM_ removeTemporaryStoreRoot
      publishFinished = readIORef slotsRef >>= mapM_ (publishSlot shared) . sortOn slotOrder . Map.elems
      seed graph = do
        mapM (planSlot shared graph slotsRef True) plans >>= writeIORef rootsRef
        -- The executables come after every package, so each executable
        -- has an order of its own.
        dependencies <- mapM (mapM (planSlot shared graph slotsRef False) . componentDependencies) components
        packageCount <- Map.size <$> readIORef slotsRef
        zipWithM (executableSlot shared graph) [packageCount ..] (zip components dependencies) >>= writeIORef executablesRef
  -- The report is also written when the graph fails or the user stops
  -- it: then it has the stages that ended.
  let writeTimingReport =
        forM_ (compileTimingReport config) $ \path -> do
          units <- sequence . reverse =<< readIORef unitTimesRef
          writeFile path (renderStageReport capabilities units)
  let finishCache =
        forM_ buildCache $ \cache -> do
          (hits, misses, secondTries) <- finishBuild cache
          when (hits + misses > 0) $
            compileVerbose config ("Build cache: " <> show hits <> " hits, " <> show misses <> " misses")
          when (secondTries > 0) $
            compileVerbose config ("Build cache: second tries with an answer: " <> show secondTries)
  outcome <- try (runTaskGraphWithSlots (progressTaskObserver (compileProgress config)) workerSlots (cacheWaitingThreads buildCache) seed `finally` writeTimingReport)
  -- The publish of a store package starts its upload to the remote build
  -- cache. Thus the cache finishes after the publish, and it waits for the
  -- uploads.
  let publishLocal = publishFinished `finally` removeTemporaryRoots `finally` saveFileDigests fileDigests
      publish = publishLocal `finally` finishCache
  timings <- case outcome of
    Right timings -> do
      publish
      pure timings
    Left failure -> do
      -- The failure is the one to report, whatever the publish does. A
      -- stop, such as SIGINT or SIGTERM, is an asynchronous exception.
      -- Then the build does not wait for the uploads to the remote build
      -- cache, because each one can take minutes. The uploads stop when
      -- the program stops, and the packages stay in the local store.
      let stopped = isJust (fromException failure :: Maybe SomeAsyncException)
      _ <- try (if stopped then publishLocal else publish) :: IO (Either SomeException ())
      throwIO (failure :: SomeException)
  totals <- readIORef phaseTimings
  forM_ (compilePrintTimings config) $ \printTimings -> printTimings (renderTaskTimeline (compileUseColor config) [] timings <> renderBackendPhaseTotals totals)
  roots <- readIORef rootsRef
  executables <- readIORef executablesRef
  pure (roots, executables)

-- | The config a package of the graph compiles with.
--
-- With @--info-table-map@, each local package gets a map, also when only a
-- program of the user needs it. Each unit has its own table, so the other
-- packages need no change.
--
-- With @--coverage@, each local package gets tick boxes, also when only a
-- program of the user needs it. A Hackage release or a core library can be
-- above a local package. It gets no tick boxes, but it also must not read
-- the optimizer interfaces of the local package: these files are from an
-- earlier build without @--coverage@, and their code can be old.
slotConfig :: InstallShared -> PackageSlot -> ModuleCompileConfig
slotConfig shared slot =
  selectCanRunSplices slot . selectQuotePackageId (planName plan) . selectNativeSplices (planName plan) (Just (Cabal.packageVersion (planDescription plan))) $
    localFuzz . localInfoTableMap $
      if
        | slotRoot slot -> config
        | compileCoverage config && isLocal slot -> coverageCompileConfig dependencyConfig
        | compileCoverage config && any isLocal (slotClosure slot) -> dependencyConfig {compileModuleInterfaces = False}
        | otherwise -> dependencyConfig
  where
    plan = slotPlan slot
    config = sharedConfig shared
    dependencyConfig = dependencyCompileConfig config
    isLocal package = planOrigin (slotPlan package) == PlanLocal
    localInfoTableMap selected = selected {compileInfoTableMap = compileInfoTableMap selected || (compileInfoTableMap config && isLocal slot)}
    localFuzz selected = selected {compileFuzz = compileFuzz selected && isLocal slot}

-- | Set 'compileCanRunSplices' for a package of the graph: the package or
-- a package below it depends directly on @aihc-internal@, which has the
-- Template Haskell library. @aihc-base@ also depends on @aihc-internal@,
-- but it does not count: each package has @aihc-base@ below it. Also
-- @aihc-internal@ itself does not count, because it runs no splices.
selectCanRunSplices :: PackageSlot -> ModuleCompileConfig -> ModuleCompileConfig
selectCanRunSplices slot config =
  config {compileCanRunSplices = any usesSpliceLibrary (slot : slotClosure slot)}
  where
    usesSpliceLibrary package =
      packageName package /= "aihc-base" && any ((== "aihc-internal") . packageName) (slotDependencies package)
    packageName = unPackageName . planName . slotPlan

-- | Set 'compileNativeSplices' for the package with the name and the
-- version. 'compileNativeSplicesByDefault' selects each package. An
-- executable has no version, so only a name without a version selects it.
selectNativeSplices :: PackageName -> Maybe Version -> ModuleCompileConfig -> ModuleCompileConfig
selectNativeSplices name version config =
  config {compileNativeSplices = compileNativeSplicesByDefault config || any selects (compileNativeSplicePackages config)}
  where
    selects (selected, selectedVersion) = selected == name && maybe True ((== version) . Just) selectedVersion

-- | Set 'compileQuotePackageId' for the package with the name. Only a
-- splice package has an id that is different from its own id.
selectQuotePackageId :: PackageName -> ModuleCompileConfig -> ModuleCompileConfig
selectQuotePackageId name config =
  config
    { compileQuotePackageId =
        case compileSpliceOrigin config of
          Just (splicePackage, original) | splicePackage == T.pack (unPackageName name) -> Just original
          _ -> Nothing
    }

-- | The slot of a package, made after the slots of its dependencies, with
-- its prepare task in the graph.
planSlot :: InstallShared -> TaskGraph -> IORef (Map.Map FilePath PackageSlot) -> Bool -> PackagePlan -> IO PackageSlot
planSlot shared graph slotsRef root plan = do
  key <- canonicalizePath (planSourcePath plan)
  known <- Map.lookup key <$> readIORef slotsRef
  case known of
    Just slot -> pure slot
    Nothing -> do
      dependencies <- mapM (planSlot shared graph slotsRef False) (planDependencyPlans plan)
      order <- Map.size <$> readIORef slotsRef
      base <- allocateTaskIds graph 7
      let closure = slotsClosure dependencies
      slot <-
        PackageSlot plan root dependencies closure order (TaskId base) (TaskId (base + 1)) (TaskId (base + 2)) (TaskId (base + 3)) (TaskId (base + 4)) (TaskId (base + 5)) (TaskId (base + 6))
          <$> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newEmptyTMVarIO
          <*> newTVarIO 1
      forM_ closure $ \below -> atomically (modifyTVar' (slotReaders below) (+ 1))
      modifyIORef' slotsRef (Map.insert key slot)
      addTasks
        graph
        [ Task
            { taskId = slotConfigureTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.empty,
              taskCost = 0,
              taskAction = endTask (inProgressItem (planProgressItem (slotPlan slot)) (readSlotInputs shared slot))
            },
          -- The name of a store entry needs only the names of the entries
          -- of the dependencies, not the entries. Thus each prefetch waits
          -- only for its own name, and all entries of the remote build
          -- cache download at the same time.
          Task
            { taskId = slotIdentityTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.fromList (slotConfigureTask slot : map slotIdentityTask dependencies),
              taskCost = 0,
              taskAction = endTask (identifySlot shared slot)
            },
          Task
            { taskId = slotPrefetchTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.singleton (slotIdentityTask slot),
              taskCost = 0,
              taskAction = endTask (inProgressItem (planProgressItem (slotPlan slot)) (prefetchSlot shared slot))
            },
          Task
            { taskId = slotScriptTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.singleton (slotPrefetchTask slot),
              taskCost = 0,
              taskAction = endTask (inProgressItem (planProgressItem (slotPlan slot)) (configureSlot shared slot))
            },
          Task
            { taskId = slotPrepareTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.fromList (slotScriptTask slot : map slotPrepareTask dependencies),
              taskCost = 0,
              taskAction = endTask (inProgressItem (planProgressItem (slotPlan slot)) (preparePackage shared graph slot))
            }
        ]
      pure slot

-- | Read a package and run its configure script.
--
-- The answers of the script are kept in a directory of their own, named
-- after what they depend on, and not in the directory of the package. The
-- directory of a store package has a name that depends on the
-- dependencies, and the script does not need them. Thus every script of
-- the plan can start at the start of the install, in parallel with the
-- other scripts and with the compilation of the dependencies. A package
-- that the store holds finds the answers of its earlier install there.
configureSlot :: InstallShared -> PackageSlot -> IO ()
configureSlot shared slot = do
  let config = slotConfig shared slot
      locations = sharedLocations shared
      root
        | slotStoreBound locations slot = locationStoreRoot locations
        | otherwise = locationBuildRoot locations
  inputs <- atomically (readTMVar (slotInputs slot))
  prefetched <- atomically (readTMVar (slotPrefetched slot))
  -- A store package that the store has does not build, so it does not
  -- need the answers of its script.
  configured <-
    if prefetchedInStore prefetched
      then pure Nothing
      else runConfigureScript config (root </> ".configure") inputs
  atomically (putTMVar (slotConfigured slot) (inputs, configured))

-- | Read the inputs of a package.
readSlotInputs :: InstallShared -> PackageSlot -> IO ()
readSlotInputs shared slot = do
  inputs <- readPackageInputs (slotConfig shared slot) (slotPlan slot)
  atomically (putTMVar (slotInputs slot) inputs)

-- | Compute the name of the store entry of a store package and its key in
-- the remote build cache. The name needs the names of the entries of the
-- dependencies, and not the entries.
identifySlot :: InstallShared -> PackageSlot -> IO ()
identifySlot shared slot = do
  below <- mapM (atomically . readTMVar . slotIdentity) (slotDependencies slot)
  inputs <- atomically (readTMVar (slotInputs slot))
  identity <- case mapM (fmap (T.pack . fst)) below of
    Just names | slotStoreBound (sharedLocations shared) slot -> do
      (packageDirectory, _, storeKey) <- storePackageIdentityFrom (slotConfig shared slot) names inputs
      pure (Just (packageDirectory, storeKey))
    _ -> pure Nothing
  atomically (putTMVar (slotIdentity slot) identity)

-- | Find the store entry of a store package. When the store does not have
-- it, get it from the remote build cache. The prepare task then finds the
-- entry in the store.
prefetchSlot :: InstallShared -> PackageSlot -> IO ()
prefetchSlot shared slot = do
  identity <- atomically (readTMVar (slotIdentity slot))
  let config = slotConfig shared slot
      locations = sharedLocations shared
      reinstall = slotRoot slot && locationReinstall locations
  result <- case identity of
    Just (packageDirectory, storeKey) -> do
      let storeRoot = locationStoreRoot locations
          storePath = storeRoot </> packageDirectory
          name = Just (T.pack packageDirectory)
          staged = Map.member packageDirectory (compileStagedPackages config)
      exists <- doesDirectoryExist storePath
      if reinstall || staged
        then pure (Prefetched name False False)
        else
          if exists
            then pure (Prefetched name True False)
            else do
              placed <- fetchStoreEntry shared config (slotRoot slot) storeKey storeRoot storePath packageDirectory
              pure (Prefetched name placed True)
    Nothing -> pure (Prefetched Nothing False False)
  atomically (putTMVar (slotPrefetched slot) result)

-- | Whether the origin of a package of the plan lets it go into the store.
-- Its dependencies can still keep it out. See 'slotStoreBound'.
storeBound :: InstallLocations -> PackagePlan -> Bool
storeBound locations plan = locationImmutable locations || planOrigin plan /= PlanLocal

-- | Whether a package of the graph goes into the store, or builds in place
-- under the build root.
--
-- A store entry must not depend on a local package, because a local
-- package changes. Thus a Hackage release or a core library above a local
-- package builds in place under the build root, as Cabal builds it. An
-- example is the test suite of bytestring: it needs binary, and binary
-- depends on the local bytestring.
slotStoreBound :: InstallLocations -> PackageSlot -> Bool
slotStoreBound locations slot = all (storeBound locations . slotPlan) (slot : slotClosure slot)

-- | The packages below the slots and the slots themselves, each once, in
-- the order of the plan.
slotsClosure :: [PackageSlot] -> [PackageSlot]
slotsClosure slots = Map.elems (Map.fromList [(slotOrder below, below) | slot <- slots, below <- slot : slotClosure slot])

-- | An executable of the graph. Like a package it has a prepare task, a
-- partition task, and a finish task, but nothing depends on it.
data ExecutableSlot = ExecutableSlot
  { executableSlotComponent :: !ExecutableComponent,
    -- | The packages that the executable names as its dependencies. Its
    -- modules can import only the modules of these packages.
    executableSlotDependencies :: ![PackageSlot],
    -- | Every package below the executable, each once.
    executableSlotClosure :: ![PackageSlot],
    executableSlotOrder :: !Int,
    executableSlotPrepareTask :: !TaskId,
    executableSlotPartitionTask :: !TaskId,
    executableSlotFinishTask :: !TaskId,
    -- | The executable once its finish task ran. The packages are added
    -- after the graph, when they are published.
    executableSlotCompiled :: !(TMVar CompiledExecutable)
  }

-- | The slot of an executable, made after the slots of its dependencies,
-- with its prepare task in the graph. The executable reads the unit results
-- of every package below it until it finishes.
executableSlot :: InstallShared -> TaskGraph -> Int -> (ExecutableComponent, [PackageSlot]) -> IO ExecutableSlot
executableSlot shared graph order (component, dependencies) = do
  base <- allocateTaskIds graph 3
  compiled <- newEmptyTMVarIO
  let closure = slotsClosure dependencies
      slot = ExecutableSlot component dependencies closure order (TaskId base) (TaskId (base + 1)) (TaskId (base + 2)) compiled
  forM_ closure $ \below -> atomically (modifyTVar' (slotReaders below) (+ 1))
  addTasks
    graph
    [ Task
        { taskId = executableSlotPrepareTask slot,
          taskKind = TaskPackage,
          taskOrder = order,
          taskDependencies = Set.fromList (map slotPrepareTask closure),
          taskCost = 0,
          taskAction = endTask (inProgressItem (componentItem component) (prepareExecutable shared graph slot))
        }
    ]
  pure slot

-- | Find the sources of an executable and add its parse tasks and its
-- partition task. The modules of the executable see only the packages that
-- it names as its dependencies, as the packages of an install see their
-- dependencies. The executable links every package below it.
prepareExecutable :: InstallShared -> TaskGraph -> ExecutableSlot -> IO ()
prepareExecutable shared graph slot = do
  let component = executableSlotComponent slot
      -- The user names an executable as the progress names it. Each
      -- main module has the package name @exe@, so that name is not useful.
      executableName = case componentItem component of
        ItemExecutable name -> name
        ItemTestSuite name -> name
        ItemPackage name -> name
      config = selectQuotePackageId (mkPackageName (T.unpack executableName)) (selectNativeSplices (mkPackageName (T.unpack executableName)) Nothing (sharedConfig shared))
      closure = executableSlotClosure slot
      package = componentPackage component
      outputRoot = componentOutputRoot component
      hidden = componentHiddenDependencies component
      hiddenNames = Set.fromList [T.pack (unPackageName name) | name <- Set.toList hidden]
      isHidden dependency = packageName (dependencyPackage dependency) `Set.member` hiddenNames
      -- A hidden package gives only the modules that the entry module and
      -- the desugared syntax need. A dependency that the stanza names
      -- can have a module of the same name, as @rerebase@ has
      -- @Control.Monad@. Then only the module of that dependency is visible.
      hideDependencies dependencies =
        let named = Set.unions [dependencyExposed dependency | dependency <- dependencies, not (isHidden dependency)]
            hide dependency
              | isHidden dependency =
                  dependency {dependencyExposed = (dependencyExposed dependency `Set.intersection` implicitModules) `Set.difference` named}
              | otherwise = dependency
         in map hide dependencies
  dependencies <- mapM (fmap preparedPackage . atomically . readTMVar . slotPrepared) closure
  (ownFiles, ownCInfo) <- componentInputs component dependencies
  storeHeaderDirs <- dependencyIncludeDirs dependencies
  headerHash <- includeDirectoriesHash storeHeaderDirs
  headerDirs <- (storeHeaderDirs <>) <$> dependencyExternalIncludeDirs dependencies
  let versions = dependencyVersionsFromManifests [(installedName dependency, installedVersion dependency) | dependency <- dependencies]
      cCompileInfo = ownCInfo {HackageCabal.cCompileIncludeDirs = nub (HackageCabal.cCompileIncludeDirs ownCInfo <> headerDirs)}
  -- The modules of an executable or a test suite can be @.hsc@ or other
  -- preprocessor inputs, as the modules of a library can.
  toolDirectories <- toolPlanDirectories shared config ("component " <> T.unpack executableName) (componentBuildTools component)
  files <- preprocessPackage config versions (componentSourceRoot component) outputRoot [] Nothing toolDirectories headerHash cCompileInfo (map (appendIncludeDirs headerDirs) ownFiles)
  let finished compiledModules = do
        let names = map sourceName (compiledSources compiledModules)
        _ <- compileCapiWrappers config (capiStubOptions files cCompileInfo) True outputRoot names
        _ <- compileSpliceForeignFiles config files cCompileInfo True outputRoot (compiledSources compiledModules)
        moduleObjects <- moduleObjectPaths (not (compileLto config)) outputRoot (compileTarget config) names
        cObjects <- compilePackageCFiles (compileTarget config) (compileOptimization config) (compileProfile config) (compileHeaderDirectory config) (compileVerbose config) (componentSourceRoot component) outputRoot cCompileInfo
        atomically $
          putTMVar
            (executableSlotCompiled slot)
            CompiledExecutable
              { compiledModuleNames = names,
                compiledModuleObjects = moduleObjects,
                compiledCObjects = cObjects,
                compiledCCompileInfo = cCompileInfo,
                compiledPackages = [],
                compiledPrimPackage = dependencyPrimIdentity package dependencies,
                compiledRuntimeOptions = componentRuntimeOptions component,
                compiledToolDirectories = toolDirectories
              }
        releaseReaders closure
  addModuleBuild
    graph
    shared
    ModuleBuild
      { moduleBuildConfig = config,
        moduleBuildOutputRoot = outputRoot,
        moduleBuildPackageRoot = componentSourceRoot component,
        moduleBuildPackage = package,
        moduleBuildReexports = Map.empty,
        moduleBuildLocalReexports = Map.empty,
        moduleBuildItem = componentItem component,
        moduleBuildFiles = files,
        moduleBuildFindModule = fmap (fmap (appendIncludeDirs headerDirs)) . componentFindModule component,
        moduleBuildVersions = versions,
        moduleBuildCapiOptions = capiStubOptions files cCompileInfo,
        moduleBuildPrimIdentity = dependencyPrimIdentity package dependencies,
        moduleBuildWarnings = componentWarnings component,
        moduleBuildOrder = executableSlotOrder slot,
        moduleBuildPartitionTask = executableSlotPartitionTask slot,
        moduleBuildFinishTask = executableSlotFinishTask slot,
        moduleBuildPartitionAfter = map slotPartitionTask closure,
        moduleBuildFinishAfter = map slotFinishTask closure,
        moduleBuildDependencies = hideDependencies <$> mapM slotDependency (executableSlotDependencies slot),
        moduleBuildQuoteLibrary = quoteLibraryOf (executableSlotDependencies slot) closure,
        moduleBuildPlanConstraints = planConstraintsOf closure,
        moduleBuildPlanPins = planPinsOf closure,
        moduleBuildPlanLocals = planLocalsOf closure,
        moduleBuildPartitioned = const (pure ()),
        moduleBuildFinished = finished
      }

-- | Read, configure, and preprocess a package, or take it from the store.
-- A package that builds gets its parse tasks and its partition task here;
-- one the store holds gets a partition task and a finish task that do
-- nothing, so that its dependents wait on the same tasks either way.
preparePackage :: InstallShared -> TaskGraph -> PackageSlot -> IO ()
preparePackage shared graph slot = do
  prepared <- mapM (atomically . readTMVar . slotPrepared) (slotDependencies slot)
  below <- mapM (atomically . readTMVar . slotPrepared) (slotClosure slot)
  let config = slotConfig shared slot
      locations = sharedLocations shared
      plan = slotPlan slot
      dependencies = map preparedPackage prepared
      -- The C code of the package sees the headers of every package below
      -- it, as GHC gives the include directories of the whole dependency
      -- closure. The direct dependencies come first.
      headerPackages = dependencies <> map preparedPackage below
      -- Only the package the user named is reinstalled.
      reinstall = slotRoot slot && locationReinstall locations
      order = slotOrder slot
      item = planProgressItem plan
      report = progressReport (compileProgress config)
  report (ProgressPrepare item)
  (inputs, configured) <- atomically (readTMVar (slotConfigured slot))
  prefetched <- atomically (readTMVar (slotPrefetched slot))
  let tools = buildToolDirectories shared config plan
  (installed, build) <-
    if slotStoreBound locations slot
      then prepareStorePackage shared config prefetched (slotRoot slot) reinstall dependencies headerPackages plan inputs configured tools
      else prepareLocalPackage config reinstall (locationBuildRoot locations) dependencies headerPackages plan inputs configured tools
  let identity = PackageId (packageManifestUnitId (installedManifest installed))
      package = Package (installedName installed) identity
  source <- case build of
    Nothing -> pure (storePackage (installStorePath (installedResult installed)))
    Just graphBuild -> do
      code <- packageCodeKey config graphBuild
      pure (graphPackageSource package code (buildPath graphBuild) (slotUnits slot))
  atomically $
    putTMVar
      (slotPrepared slot)
      PreparedPackage
        { preparedPackage = installed,
          preparedExposedModules = packageManifestModules (installedManifest installed),
          preparedLocator = Map.insert identity source (Map.unions (map preparedLocator prepared)),
          preparedBuild = build
        }
  case build of
    Nothing -> do
      report (ProgressStore item)
      atomically $ do
        putTMVar (slotUnits slot) Map.empty
        putTMVar (slotBuilt slot) installed
      addTasks
        graph
        [ Task
            { taskId = slotPartitionTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.fromList (map slotPartitionTask (slotDependencies slot)),
              taskCost = 0,
              taskAction = pure Nothing
            },
          Task
            { taskId = slotFinishTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              -- A package the store holds can have a dependency that
              -- builds, whose finish task is not in the graph yet.
              taskDependencies = Set.singleton (slotPartitionTask slot),
              taskCost = 0,
              taskAction = endTask (releaseReaders (slot : slotClosure slot))
            }
        ]
    Just packageBuild -> addModuleBuild graph shared (packageModuleBuild shared slot installed packageBuild)

-- | The modules of a package of the plan, as the graph compiles them.
packageModuleBuild :: InstallShared -> PackageSlot -> InstalledPackage -> PackageBuild -> ModuleBuild
packageModuleBuild shared slot installed build =
  ModuleBuild
    { moduleBuildConfig = config,
      moduleBuildOutputRoot = buildPath build,
      moduleBuildPackageRoot = buildSourceRoot build,
      moduleBuildPackage = package,
      moduleBuildReexports = buildReexports build,
      moduleBuildLocalReexports = buildLocalReexports build,
      moduleBuildItem = item,
      moduleBuildFiles = buildFiles build,
      -- Cabal does not put a module that a library does not list into the
      -- library. Thus a library build finds no other module.
      moduleBuildFindModule = const (pure Nothing),
      moduleBuildVersions = dependencyVersionsFromManifests [(installedName dependency, installedVersion dependency) | dependency <- dependencies],
      moduleBuildCapiOptions = capiStubOptions (buildFiles build) (buildCCompileInfo build),
      moduleBuildPrimIdentity = dependencyPrimIdentity package dependencies,
      moduleBuildWarnings = planOrigin (slotPlan slot) == PlanLocal,
      moduleBuildOrder = slotOrder slot,
      moduleBuildPartitionTask = slotPartitionTask slot,
      moduleBuildFinishTask = slotFinishTask slot,
      moduleBuildPartitionAfter = map slotPartitionTask (slotDependencies slot),
      moduleBuildFinishAfter = map slotFinishTask (slotDependencies slot),
      moduleBuildDependencies = mapM slotDependency (slotDependencies slot),
      moduleBuildQuoteLibrary = quoteLibraryOf (slotDependencies slot) (slotClosure slot),
      moduleBuildPlanConstraints = planConstraintsOf (slotClosure slot),
      moduleBuildPlanPins = planPinsOf (slotClosure slot),
      moduleBuildPlanLocals = planLocalsOf (slotClosure slot),
      moduleBuildPartitioned = atomically . putTMVar (slotUnits slot),
      moduleBuildFinished = \compiled -> do
        built <- finishPackageBuild (sharedFileDigests shared) config build compiled
        progressReport (compileProgress config) (ProgressDone item)
        when (buildImmutable build) $
          atomicModifyIORef' (sharedFinishedStaged shared) (\finished -> (Map.insert (takeFileName (buildPublishPath build)) (buildPath build) finished, ()))
        atomically (putTMVar (slotBuilt slot) built)
        releaseReaders (slot : slotClosure slot)
    }
  where
    config = slotConfig shared slot
    item = planProgressItem (slotPlan slot)
    package = Package (installedName installed) (PackageId (buildUnitIdentity build))
    dependencies = buildDependencies build

-- | The version and the flags of each Hackage release and each local
-- package of a closure, as plan constraints. A splice of a module builds
-- packages in a nested build. With these constraints, the nested build
-- uses the same releases and flags as the build of the module, and does
-- not solve the plan again with newer releases. A core library has one
-- version for each compiler. The nested build gets the directories of the
-- local packages from 'planLocalsOf'.
planConstraintsOf :: [PackageSlot] -> [String]
planConstraintsOf slots =
  concat
    [ (name <> " ==" <> showVersion (Cabal.packageVersion (planDescription plan)))
        : [name <> (if value then " +" else " -") <> unFlagName flag | (flag, value) <- unFlagAssignment (planFlags plan)]
    | plan <- map slotPlan slots,
      planOrigin plan `elem` [PlanHackage, PlanLocal],
      let name = unPackageName (planName plan)
    ]

-- | The Hackage releases of the slots at their cabal file revisions.
planPinsOf :: [PackageSlot] -> [(Text, [Int], Int)]
planPinsOf slots =
  [ (T.pack (unPackageName (planName plan)), versionToList (Cabal.packageVersion (planDescription plan)), revision)
  | plan <- map slotPlan slots,
    planOrigin plan == PlanHackage,
    Just revision <- [planRevision plan]
  ]

-- | The local packages of the slots, with their directories. A splice
-- package can depend on a local package, and Hackage does not have it.
planLocalsOf :: [PackageSlot] -> [(Text, FilePath)]
planLocalsOf slots =
  [ (T.pack (unPackageName (planName plan)), planSourcePath plan)
  | plan <- map slotPlan slots,
    planOrigin plan == PlanLocal
  ]

-- | A package of the graph as the partition task of a module build above
-- it sees it, once the package is partitioned.
slotDependency :: PackageSlot -> IO PreparedDependency
slotDependency slot = do
  prepared <- atomically (readTMVar (slotPrepared slot))
  unitMaps <- forM (slot : slotClosure slot) $ \dependency -> do
    preparedDependency <- atomically (readTMVar (slotPrepared dependency))
    units <- atomically (readTMVar (slotUnits dependency))
    let identity = PackageId (packageManifestUnitId (installedManifest (preparedPackage preparedDependency)))
    pure (Map.fromList [((identity, name), runtime) | (name, runtime) <- Map.toList units])
  let installed = preparedPackage prepared
      identity = PackageId (packageManifestUnitId (installedManifest installed))
  pure
    PreparedDependency
      { dependencyPackage = Package (installedName installed) identity,
        dependencyExposed = Set.fromList (preparedExposedModules prepared),
        dependencySource = fromMaybe (storePackage (installStorePath (installedResult installed))) (Map.lookup identity (preparedLocator prepared)),
        dependencyReexports = packageManifestReexports (installedManifest installed),
        dependencyUnits = Map.unions unitMaps,
        dependencyLocator = preparedLocator prepared
      }

-- | Release the unit results that a package or an executable read, when
-- it finished: a package no reader waits on drops them, so that the
-- interfaces of a package die once the last reader above it is done. A
-- package reads its own results and those of every package below it.
releaseReaders :: [PackageSlot] -> IO ()
releaseReaders = mapM_ releaseReader
  where
    releaseReader reader = do
      remaining <- atomically $ do
        count <- readTVar (slotReaders reader)
        writeTVar (slotReaders reader) (count - 1)
        pure (count - 1)
      when (remaining == 0) $ do
        units <- atomically (readTMVar (slotUnits reader))
        forM_ (Map.elems units) $ \runtime ->
          atomically $ do
            void (tryTakeTMVar (runtimeResolveResult runtime))
            void (tryTakeTMVar (runtimeTypeResult runtime))

-- | Publish a package that finished: a store package moves from its
-- temporary root to its store entry. A package that did not finish is
-- left as it is, and its temporary root goes with the others.
publishSlot :: InstallShared -> PackageSlot -> IO ()
publishSlot shared slot = do
  prepared <- atomically (tryReadTMVar (slotPrepared slot))
  built <- atomically (tryReadTMVar (slotBuilt slot))
  case (prepared >>= preparedBuild, built) of
    (Just build, Just package)
      | buildImmutable build -> publishStorePackage shared build package >>= atomically . putTMVar (slotInstalled slot)
    (_, Just package) -> atomically (putTMVar (slotInstalled slot) package)
    _ -> pure ()

-- | The facts of the modules of a package that compiles in the graph,
-- from the results of its units.
--
-- The code argument is the code of the package that its modules do not
-- have, see 'packageCodeKey'.
graphPackageSource :: Package -> PackageCode -> FilePath -> TMVar (Map.Map Text UnitRuntime) -> PackageSource
graphPackageSource package code outputRoot unitsVar =
  GraphPackage
    { graphOutputRoot = outputRoot,
      graphForeignCode = case code of
        StoreCode _ -> ""
        LocalCode foreignCode -> foreignCode,
      graphResolved = \name -> do
        runtime <- unitOf name
        result <- unitResult name (runtimeResolveResult runtime)
        let scope =
              fromMaybe
                (error ("The unit of the module has no exports for it: " <> T.unpack name))
                (lookupModuleExport (ModuleKey package name) (resolveUnitExports result))
        pure
          ResolvedModuleFacts
            { resolvedModuleScope = scope,
              resolvedModuleScopeDigest = fromMaybe "" (lookup package (byModuleLookupName name (resolveUnitScopeHashes result))),
              resolvedModuleCodeDigest = case code of
                StoreCode entry -> entry
                LocalCode foreignCode -> T.pack (stableHash [TE.encodeUtf8 foreignCode, TE.encodeUtf8 (resolveUnitCodeDigest result)]),
              resolvedModuleSuccess = resolveUnitSuccess result
            },
      graphTyped = \name -> do
        runtime <- unitOf name
        result <- unitResult name (runtimeTypeResult runtime)
        facts <- typeUnitFacts result
        pure
          TypedModuleFacts
            { typedModuleInterface = fromMaybe emptyTcInterface (lookup package (byModuleLookupName name (unitFactsTypes facts))),
              typedModuleReach = fromMaybe (moduleReach (name, packageId package) [] []) (lookup package (byModuleLookupName name (unitFactsReach facts))),
              typedModuleBootFacts = unitFactsBootFacts facts,
              typedModuleTypeDigests = typeUnitDigests result,
              typedModuleInstanceProviders = unitFactsInstanceProviders facts,
              typedModuleSuccess = typeUnitSuccess result
            },
      graphTypedDigests = \name -> do
        runtime <- unitOf name
        result <- unitResult name (runtimeTypeResult runtime)
        pure
          TypedModuleDigests
            { -- The next build finds a store package in the store. Its
              -- modules must have the same entries in the two builds.
              typedDigestVisible = case code of
                StoreCode _ -> visibleFact (packageIdText (packageId package)) name (typeUnitDigests result)
                LocalCode _ -> typeUnitVisible result,
              typedDigestSuccess = typeUnitSuccess result,
              typedDigestSettled = typeUnitSettled result
            },
      graphOwnFacts = \names -> do
        named <- forM names $ \name -> do
          runtime <- unitOf name
          pure (sourceUnitId (runtimeUnit runtime), (name, runtime))
        forM (Map.elems (Map.fromList named)) $ \(name, runtime) -> do
          result <- unitResult name (runtimeTypeResult runtime)
          unitFactsOwnInstanceInterface <$> typeUnitFacts result
    }
  where
    -- A result the unit has: a task waits on the task that writes it, so
    -- an absent result is one that was released, which is a defect.
    unitResult name var =
      atomically (tryReadTMVar var)
        >>= maybe (ioError (userError ("The results of the unit of the module were released: " <> T.unpack name))) pure
    unitOf name = do
      units <- atomically (readTMVar unitsVar)
      maybe
        (ioError (userError ("The package " <> T.unpack (packageName package) <> " has no compiled module " <> T.unpack name)))
        pure
        (Map.lookup name units)

-- | The code of a package of the graph, for 'resolvedModuleCodeDigest'.
data PackageCode
  = -- | The name of the store entry, which identifies all the code. A build
    -- that finds the package in the store gets the same name.
    StoreCode !Text
  | -- | The digest of the foreign code of a local package. It is empty when
    -- the package has no such code.
    LocalCode !Text

-- | The code of a package that builds. A splice can call the C code of a
-- local package through its modules.
packageCodeKey :: ModuleCompileConfig -> PackageBuild -> IO PackageCode
packageCodeKey config build
  | buildImmutable build = pure (StoreCode (T.pack (takeFileName (buildPublishPath build))))
  | null (HackageCabal.cCompileSources info <> HackageCabal.cCompileCxxSources info <> HackageCabal.cCompileAsmSources info <> HackageCabal.cCompileLirSources info) = pure (LocalCode "")
  | otherwise = LocalCode . T.pack <$> archiveInputsHash config (buildSourceRoot build) (buildDependencies build) (buildInputs build) (buildHeaderHash build)
  where
    info = inputCCompileInfo (buildInputs build)

-- | Read what the installer needs from a planned package. The @.cabal@ file
-- is the one the plan already parsed, so it is not read again here.
readPackageInputs :: ModuleCompileConfig -> PackagePlan -> IO PackageInputs
readPackageInputs config plan = do
  let root = planSourcePath plan
      cabalFile = planCabalFile plan
      gpd = planDescription plan
  let context = planBuildContext (cabalPlatformForTarget (compileTarget config)) plan
  configureScript <- case HackageCabal.packageBuildType gpd of
    HackageCabal.Configure -> do
      let script = root </> "configure"
      exists <- doesFileExist script
      unless exists $
        ioError (userError ("The package has build-type Configure but no configure script: " <> script))
      pure (Just script)
    _ -> pure Nothing
  cCompileInfo0 <- either (ioError . userError . ((cabalFile <> ": ") <>)) pure (HackageCabal.collectLibraryCCompileInfoIn context gpd root)
  (applyToFiles, cCompileInfo, pkgConfigKey) <- applyPkgConfigDepends (reportLog config) (compileTarget config) cabalFile cCompileInfo0
  -- A core library counts as one also when the plan installs it from its
  -- directory, as @aihc install core-libs/aihc-prim@ does.
  sourceDigest <-
    if isJust (lookupCoreProvider (unPackageName (planName plan)))
      then Just <$> sourceTreeDigest root
      else pure Nothing
  pure
    PackageInputs
      { inputCabalFile = cabalFile,
        inputDescription = gpd,
        inputContext = context,
        inputRevision = planRevision plan,
        inputPatchDigest = planPatchDigest plan,
        inputSources = applyToFiles <$> HackageCabal.collectLibraryFilesIn (reportLog config) context gpd root,
        inputCCompileInfo = cCompileInfo,
        inputConfigureScript = configureScript,
        inputAutogenIncludes = HackageCabal.collectLibraryAutogenIncludesIn context gpd,
        inputSourceDigest = sourceDigest,
        inputPkgConfigKey = pkgConfigKey
      }

-- | Add the flags of the @pkgconfig-depends@ packages to the C inputs and
-- to the include directories of the sources, as Cabal does.
--
-- pkg-config describes the libraries of the host. Thus only a target whose
-- code runs on the host gets the flags. If pkg-config is not available, or
-- it does not know a package, the build continues without the flags and a
-- warning tells why. The headers can then come from @CPATH@, and a missing
-- header stops the build with its own error. Cabal also continues when a
-- flag of the package can turn off the dependency.
--
-- The first result adds the include directories to the sources. The third
-- result is for the store key. The flags change what the package
-- compiles and links, so a store entry built without them must not serve a
-- build that has them. The key is empty when pkg-config does not run, thus
-- the other packages keep their store keys.
applyPkgConfigDepends :: (String -> IO ()) -> NativeTarget -> FilePath -> HackageCabal.CCompileInfo -> IO ([HackageCabal.FileInfo] -> [HackageCabal.FileInfo], HackageCabal.CCompileInfo, [Text])
applyPkgConfigDepends report target cabalFile cInfo
  | null packages || not (targetRunsOnHost target) = pure (id, cInfo, [])
  | otherwise = do
      cflags <- query "--cflags"
      libs <- query "--libs"
      case (cflags, libs) of
        (Right compileFlags, Right linkFlags) -> do
          let apply files = HackageCabal.applyPkgConfigFlags compileFlags linkFlags files cInfo
          pure (fst . apply, snd (apply []), [pkgConfigKey (Just (compileFlags, linkFlags))])
        (Left problem, _) -> warn problem
        (_, Left problem) -> warn problem
  where
    packages = HackageCabal.cCompilePkgconfigDepends cInfo
    query option = do
      result <- try (readCreateProcessWithExitCode (proc "pkg-config" (option : packages)) "")
      pure $ case result of
        Left err -> Left (show (err :: IOException))
        Right (ExitSuccess, output, _) -> Right (words output)
        Right (ExitFailure _, _, errors) -> Left (unwords (lines errors))
    warn problem = do
      report (cabalFile <> ": warning: pkg-config gave no flags for " <> unwords packages <> ": " <> problem)
      pure (id, cInfo, [pkgConfigKey Nothing])
    pkgConfigKey result = T.pack (show (packages, result :: Maybe ([String], [String])))

-- | Prepare an immutable package for the store, unless the store has it.
prepareStorePackage :: InstallShared -> ModuleCompileConfig -> Prefetched -> Bool -> Bool -> [InstalledPackage] -> [InstalledPackage] -> PackagePlan -> PackageInputs -> Maybe FilePath -> IO [FilePath] -> IO (InstalledPackage, Maybe PackageBuild)
prepareStorePackage shared config prefetched named reinstall dependencies headerPackages plan inputs configured tools = do
  let storeRoot = locationStoreRoot (sharedLocations shared)
  (packageDirectory, unitIdentity, storeKey) <- storePackageIdentity config dependencies inputs
  forM_ dependencies $ \dependency ->
    unless (installedImmutable dependency) $
      ioError
        ( userError
            ( "The package "
                <> T.unpack unitIdentity
                <> " is installed into the store but depends on the local package "
                <> T.unpack (installedIdentity dependency)
                <> ". Pass --immutable to install both into the store."
            )
        )
  let storePath = storeRoot </> packageDirectory
  exists <- doesDirectoryExist storePath
  staged <- case Map.lookup packageDirectory (compileStagedPackages config) of
    Just path | not exists -> do
      complete <- doesDirectoryExist path
      pure (if complete then Just path else Nothing)
    _ -> pure Nothing
  case staged of
    _
      | exists && not reinstall -> reuse storePath
    Just path
      | not reinstall -> reuse path
    _ -> do
      createDirectoryIfMissing True storeRoot
      -- The prefetch task asked the remote build cache for this entry
      -- already, unless it computed a different entry.
      let asked = prefetchedAsked prefetched && prefetchedIdentity prefetched == Just (T.pack packageDirectory)
      fetched <-
        if reinstall || asked
          then pure False
          else fetchStoreEntry shared config named storeKey storeRoot storePath packageDirectory
      if fetched
        then reuse storePath
        else do
          -- The script task does not run the configure script of a package
          -- that the prefetch found. Such a package builds only when the
          -- prefetch computed a different entry.
          configuredNow <- case (configured, inputConfigureScript inputs) of
            (Nothing, Just _) -> runConfigureScript config (storeRoot </> ".configure") inputs
            _ -> pure configured
          temporaryRoot <- createTemporaryStoreRoot shared storeRoot packageDirectory
          atomicModifyIORef' (sharedTemporaryRoots shared) (\roots -> (Set.insert temporaryRoot roots, ()))
          (installed, build) <- preparePackageBuild config packageDirectory unitIdentity True temporaryRoot storePath exists dependencies headerPackages plan inputs configuredNow tools
          pure (installed, fmap (\packageBuild -> packageBuild {buildStoreKey = Just storeKey}) build)
  where
    -- A package of the store, or a package that an install around this
    -- one finished and did not publish yet. See 'compileStagedPackages'.
    reuse path = do
      package <- loadInstalledPackage True path
      requireInstalledFlags config named package
      pure (package, Nothing)

-- | Get a store package from the remote build cache into a temporary root,
-- and then rename the root to the store entry. The result is true when the
-- store entry is there. A store package of the remote store that this
-- build cannot use is a miss, and the package builds.
fetchStoreEntry :: InstallShared -> ModuleCompileConfig -> Bool -> Text -> FilePath -> FilePath -> FilePath -> IO Bool
fetchStoreEntry shared config named storeKey storeRoot storePath packageDirectory =
  case sharedBuildCache shared of
    Just cache | remoteStorePackages cache -> do
      createDirectoryIfMissing True storeRoot
      temporaryRoot <- createTemporaryStoreRoot shared storeRoot packageDirectory
      fetched <- fetchStorePackage cache storeKey temporaryRoot
      usable <- if fetched then usableStorePackage temporaryRoot else pure False
      placed <-
        if not usable
          then pure False
          else do
            renamed <- try (renameDirectory temporaryRoot storePath)
            case renamed of
              Right () -> pure True
              -- A different process put the same entry in the store.
              Left (_ :: IOException) -> doesDirectoryExist storePath
      removeTemporaryStoreRoot temporaryRoot
      when placed $
        compileVerbose config ("Store package from the build cache: " <> packageDirectory)
      pure placed
    _ -> pure False
  where
    -- The manifest must name the store entry, and the entry must have the
    -- outputs that this build needs.
    usableStorePackage directory = do
      loaded <- try (loadInstalledPackage True directory >>= \package -> requireInstalledFlags config named package >> pure package)
      pure $ case loaded of
        Right package -> installedIdentity package == T.pack packageDirectory
        Left (_ :: IOException) -> False

-- | Move a built package from its temporary root to its store entry.
publishStorePackage :: InstallShared -> PackageBuild -> InstalledPackage -> IO InstalledPackage
publishStorePackage shared build built = do
  let storePath = buildPublishPath build
      temporaryRoot = buildPath build
  when (buildReplaces build) (removeDirectoryRecursive storePath)
  publishResult <- try (renameDirectory temporaryRoot storePath)
  package <- case publishResult of
    Right () -> do
      let published = setInstalledStorePath storePath built
      when (plainStorePackage published) $
        forM_ ((,) <$> sharedBuildCache shared <*> buildStoreKey build) $ \(cache, key) ->
          uploadStorePackage cache key storePath
      pure published
    Left err -> do
      published <- doesDirectoryExist storePath
      if published
        then loadInstalledPackage True storePath
        else throwIO (err :: IOException)
  removeTemporaryStoreRoot temporaryRoot
  atomicModifyIORef' (sharedTemporaryRoots shared) (\roots -> (Set.delete temporaryRoot roots, ()))
  pure package

-- | Whether a store package has code and no kept outputs. The key of a
-- store package does not have these flags, and the remote store keeps one
-- entry for each key. Thus only this form goes into the remote store, and
-- each build that needs code can use it.
plainStorePackage :: InstalledPackage -> Bool
plainStorePackage package =
  not (any (`elem` packageManifestFlags (installedManifest package)) ["no-code", "keep-core", "remarks", "keep-grin", "keep-lir", "keep-native"])

-- | Prepare a local package to build in place under the build root.
prepareLocalPackage :: ModuleCompileConfig -> Bool -> FilePath -> [InstalledPackage] -> [InstalledPackage] -> PackagePlan -> PackageInputs -> Maybe FilePath -> IO [FilePath] -> IO (InstalledPackage, Maybe PackageBuild)
prepareLocalPackage config reinstall buildRoot dependencies headerPackages plan inputs configured tools = do
  let (packageDirectory, unitIdentity) = localPackageIdentity inputs
      buildPath = buildRoot </> packageDirectory
  exists <- doesDirectoryExist buildPath
  when (exists && reinstall) (removeDirectoryRecursive buildPath)
  createDirectoryIfMissing True buildPath
  preparePackageBuild config packageDirectory unitIdentity False buildPath buildPath False dependencies headerPackages plan inputs configured tools

-- | The flags the store entry was built with must cover the flags of this
-- install: the entry is never changed, so a missing output stays missing.
-- The extra outputs matter for the package the user named; a dependency
-- only has to have code when code is wanted.
requireInstalledFlags :: ModuleCompileConfig -> Bool -> InstalledPackage -> IO ()
requireInstalledFlags config named package = do
  let built = packageManifestFlags (installedManifest package)
      missing =
        [ flag
        | named,
          (wanted, flag) <-
            [ (compileKeepCore config, "keep-core"),
              (compileRemarks config, "remarks"),
              (compileKeepGrin config, "keep-grin"),
              (compileKeepLir config, "keep-lir"),
              (compileKeepNative config, "keep-native")
            ],
          wanted,
          flag `notElem` built
        ]
          <> ["code" | not (compileNoCode config), "no-code" `elem` built]
  unless (null missing) $
    ioError
      ( userError
          ( "The store holds "
              <> T.unpack (installedIdentity package)
              <> " built without "
              <> intercalate ", " (map (("--" <>) . T.unpack) missing)
              <> ". Pass --reinstall to build it again."
          )
      )

-- | Apply the answers of the configure script, preprocess a package, and
-- record what its finish needs. The package is returned as its dependents
-- see it while it builds.
preparePackageBuild :: ModuleCompileConfig -> FilePath -> Text -> Bool -> FilePath -> FilePath -> Bool -> [InstalledPackage] -> [InstalledPackage] -> PackagePlan -> PackageInputs -> Maybe FilePath -> IO [FilePath] -> IO (InstalledPackage, Maybe PackageBuild)
preparePackageBuild config packageDirectory unitIdentity immutable buildPath publishPath replaces dependencies headerPackages plan inputs configured tools = do
  let root = planSourcePath plan
      verbose = compileVerbose config
  verbose ("Read Cabal package: " <> root)
  let gpd = inputDescription inputs
      packageNameText = HackagePackage.packageNameText (packageNameOf gpd)
  (configuredFiles, configuredCInfo) <- configurePackage root packageNameText inputs configured
  storeHeaderDirs <- dependencyIncludeDirs headerPackages
  headerHash <- includeDirectoriesHash storeHeaderDirs
  externalHeaderDirs <- dependencyExternalIncludeDirs headerPackages
  let dependencyVersions =
        dependencyVersionsFromManifests
          [(installedName dependency, installedVersion dependency) | dependency <- dependencies]
      headerDirs = nub (storeHeaderDirs <> externalHeaderDirs)
      cCompileInfo = configuredCInfo {HackageCabal.cCompileIncludeDirs = nub (HackageCabal.cCompileIncludeDirs configuredCInfo <> headerDirs)}
      sourceFiles = map (appendIncludeDirs headerDirs) configuredFiles
  installPackageHeaders root buildPath configuredCInfo
  toolDirectories <- tools
  files <- preprocessPackage config dependencyVersions root buildPath (nub [takeDirectory buildPath, takeDirectory publishPath]) (inputConfigureScript inputs) toolDirectories headerHash cCompileInfo sourceFiles
  reexports <- either (ioError . userError) pure (packageReexports unitIdentity inputs dependencies)
  localReexports <- either (ioError . userError) pure (packageLocalReexports unitIdentity inputs reexports)
  -- The name of a store entry already identifies the headers of the package.
  localHeaderHash <- if immutable then pure "" else foreignHeadersHash config root buildPath cCompileInfo
  let build =
        PackageBuild
          { buildSourceRoot = root,
            buildPath = buildPath,
            buildPublishPath = publishPath,
            buildReplaces = replaces,
            buildPackageDirectory = packageDirectory,
            buildUnitIdentity = unitIdentity,
            buildImmutable = immutable,
            buildInputs = inputs,
            buildFiles = files,
            buildCCompileInfo = cCompileInfo,
            buildExternalIncludeDirs = externalIncludeDirs root configured configuredCInfo,
            buildHeaderHash = headerHash <> localHeaderHash,
            buildReexports = reexports,
            buildLocalReexports = localReexports,
            buildDependencies = dependencies,
            buildCObjects = Nothing,
            buildStoreKey = Nothing
          }
      -- The compiled modules are known once the modules are parsed; the
      -- manifest written at the finish names them.
      manifest = packageBuildManifest config build []
  cObjects <- startPackageCFiles config build
  pure (installedPackageOf build (InstallResult buildPath [] []) manifest, Just build {buildCObjects = cObjects})

-- | Start the compile of the C sources of a package when the archive of the
-- package must be made again whatever its modules do: when there is no
-- archive, or when the inputs of the archive changed. The C sources do not
-- depend on the modules of the package, so the compile runs while the
-- modules compile, and not after them. The result is the action that waits
-- for the objects. Otherwise, 'finishPackageBuild' decides at the finish.
startPackageCFiles :: ModuleCompileConfig -> PackageBuild -> IO (Maybe (IO [FilePath]))
startPackageCFiles config build
  | compileNoCode config = pure Nothing
  | otherwise = do
      let storePath = buildPath build
          archive = storePath </> "lib" </> "lib" <> T.unpack (HackagePackage.packageNameText (packageNameOf (inputDescription (buildInputs build)))) <> ".a"
      archiveInputs <- archiveInputsHash config (buildSourceRoot build) (buildDependencies build) (buildInputs build) (buildHeaderHash build)
      previous <- readStampText (storePath </> "lib" </> "archive.hash")
      archiveExists <- doesFileExist archive
      if archiveExists && previous == Just archiveInputs
        then pure Nothing
        else do
          compiling <- async (compilePackageCFiles (compileTarget config) (compileOptimization config) (compileProfile config) (compileHeaderDirectory config) (compileVerbose config) (buildSourceRoot build) storePath (buildCCompileInfo build))
          pure (Just (wait compiling))

installedPackageOf :: PackageBuild -> InstallResult -> PackageManifest -> InstalledPackage
installedPackageOf build result manifest =
  InstalledPackage
    { installedResult = result,
      installedName = packageManifestName manifest,
      installedVersion = packageManifestVersion manifest,
      installedIdentity = T.pack (buildPackageDirectory build),
      installedImmutable = buildImmutable build,
      installedManifest = manifest
    }

-- | Resolve Cabal module reexports to their original package units.
packageReexports :: Text -> PackageInputs -> [InstalledPackage] -> Either String (Map.Map Text (Text, Text))
packageReexports identity inputs dependencies = do
  declarations <- HackageCabal.collectLibraryReexportsIn context description
  let localModules = HackageCabal.collectLibraryExposedModulesIn context description
      self = HackagePackage.packageNameText (packageNameOf description)
      originals =
        [(self, name, (identity, name)) | name <- localModules]
          <> [ (installedName dependency, name, Map.findWithDefault (packageManifestUnitId manifest, name) name (packageManifestReexports manifest))
             | dependency <- dependencies,
               let manifest = installedManifest dependency,
               name <- packageManifestModules manifest
             ]
      resolve seen declaration
        | HackageCabal.reexportName declaration `elem` seen = Left ("Cyclic Cabal module reexport: " <> T.unpack (HackageCabal.reexportName declaration))
        | otherwise = do
            let name = HackageCabal.reexportOriginal declaration
                qualifier = HackageCabal.reexportPackage declaration
                canonical = canonicalPackageName . mkPackageName . T.unpack
                matches package = maybe True ((== canonical package) . canonical) qualifier
                direct = [origin | (package, original, origin) <- originals, original == name, matches package]
                aliases =
                  [ alias
                  | alias <- declarations,
                    HackageCabal.reexportName alias == name,
                    HackageCabal.reexportName alias /= HackageCabal.reexportName declaration,
                    matches self
                  ]
            indirect <- if null direct then traverse (resolve (HackageCabal.reexportName declaration : seen)) aliases else pure []
            case nub (direct <> indirect) of
              [origin] -> Right origin
              [] -> Left ("Cabal module reexport not found: " <> T.unpack name)
              _ -> Left ("Ambiguous Cabal module reexport: " <> T.unpack name)
  entries <- traverse (\declaration -> (HackageCabal.reexportName declaration,) <$> resolve [] declaration) declarations
  let grouped = Map.fromListWith (<>) [(name, [origin]) | (name, origin) <- entries]
  forM_ (Map.toList grouped) $ \(name, origins) ->
    when (length (nub origins) /= 1) (Left ("Conflicting Cabal module reexports: " <> T.unpack name))
  pure (Map.fromList entries)
  where
    context = inputContext inputs
    description = inputDescription inputs

-- | The reexports that the modules of the package see, from the alias to
-- its original module. The modules of the package do not see a reexport
-- of the main library, as in GHC. A reexport that a sub-library declares
-- is different: the other components that depend on the sub-library see
-- it. For example, the sub-library @tabular@ of @happy-lib@ reexports
-- @Paths_happy_lib@ as @Happy.Paths@, and the sub-library @backend-lalr@
-- imports @Happy.Paths@. The package builds all its libraries as one
-- unit, thus all its modules see these aliases.
packageLocalReexports :: Text -> PackageInputs -> Map.Map Text (Text, Text) -> Either String (Map.Map Text Text)
packageLocalReexports identity inputs reexports = do
  declarations <- HackageCabal.collectLibraryReexportsIn (inputContext inputs) (inputDescription inputs)
  pure $
    Map.fromList
      [ (name, original)
      | declaration <- declarations,
        HackageCabal.reexportSubLibrary declaration,
        let name = HackageCabal.reexportName declaration,
        Just (origin, original) <- [Map.lookup name reexports],
        origin == identity,
        name /= original
      ]

packageBuildManifest :: ModuleCompileConfig -> PackageBuild -> [Text] -> PackageManifest
packageBuildManifest config build compiledModules =
  PackageManifest
    { packageManifestName = HackagePackage.packageNameText (packageNameOf gpd),
      packageManifestVersion = T.pack (showVersion (Cabal.packageVersion gpd)),
      packageManifestIdentity = T.pack (buildPackageDirectory build),
      packageManifestUnitId = buildUnitIdentity build,
      packageManifestDependencies = sortOn id (map installedIdentity (buildDependencies build)),
      packageManifestModules = Set.toAscList (Set.fromList (HackageCabal.collectLibraryExposedModulesIn (inputContext inputs) gpd <> Map.keys (buildReexports build))),
      packageManifestReexports = buildReexports build,
      packageManifestCompiledModules = sortOn id compiledModules,
      packageManifestFlags = compileFlagNames config,
      packageManifestCabalFlags = Map.fromList [(T.pack (unFlagName flag), value) | (flag, value) <- unFlagAssignment (HackageCabal.contextFlags (inputContext inputs))],
      packageManifestCxxStdLib = not (null (HackageCabal.cCompileCxxSources (buildCCompileInfo build))),
      packageManifestLinkArguments = map T.pack (packageLinkArguments (compileTarget config) (buildCCompileInfo build)),
      packageManifestIncludeDirs = map T.pack (buildExternalIncludeDirs build)
    }
  where
    inputs = buildInputs build
    gpd = inputDescription inputs

-- | The arguments that link the system libraries a package names in its
-- Cabal file, for the linker of the target.
packageLinkArguments :: NativeTarget -> HackageCabal.CCompileInfo -> [String]
packageLinkArguments target = HackageCabal.cCompileLinkArguments (nativeTargetHasFrameworks target)

-- | Archive the compiled modules of a package and write its manifest.
finishPackageBuild :: FileDigests -> ModuleCompileConfig -> PackageBuild -> CompiledPackageModules -> IO InstalledPackage
finishPackageBuild digests config build compiled = do
  let target = compileTarget config
      verbose = compileVerbose config
      inputs = buildInputs build
      root = buildSourceRoot build
      storePath = buildPath build
      dependencies = buildDependencies build
      cCompileInfo = buildCCompileInfo build
      packageNameText = HackagePackage.packageNameText (packageNameOf (inputDescription inputs))
      parsed = compiledSources compiled
      written = compiledWritten compiled
      reused = compiledReused compiled
  unless (compileNoCode config) $ do
    let archive = storePath </> "lib" </> "lib" <> T.unpack packageNameText <> ".a"
    -- A @--lto@ archive holds the wrapper and C objects only: the Haskell
    -- code of the package reaches the executable as System FC.
    capiWrappersChanged <- compileCapiWrappers config (capiStubOptions (buildFiles build) cCompileInfo) (not (buildImmutable build)) storePath (map sourceName parsed)
    foreignFilesChanged <- compileSpliceForeignFiles config (buildFiles build) cCompileInfo (not (buildImmutable build)) storePath parsed
    let wrappersChanged = capiWrappersChanged || foreignFilesChanged
    moduleObjects <- moduleObjectPaths (not (compileLto config)) storePath target (map sourceName parsed)
    -- The archive follows its objects and the C sources. The stamp of the C
    -- sources is its own file, because 'startPackageCFiles' reads it before
    -- the modules compile.
    archiveInputs <- archiveInputsHash config root dependencies inputs (buildHeaderHash build)
    let stampPath = storePath </> "lib" </> "archive.hash"
        identityPath = archiveIdentityPath storePath
    -- A local package records the identity of its archive: the C sources and
    -- the digest of each object. The digests are in the table of the install,
    -- because the stamps of the units name the objects. Thus no step reads
    -- the archive. A unit that compiled to the same object keeps the archive.
    -- An archive that an interrupted build did not write again is found also.
    -- A store package does not need the identity: the name of its directory
    -- identifies its content.
    identity <-
      if buildImmutable build
        then pure Nothing
        else do
          canonicalRoot <- canonicalizePath storePath
          members <- flip parallelMapIO moduleObjects $ \object -> do
            let member = makeRelative storePath object
            digest <- knownFileDigest digests (canonicalRoot </> member)
            pure (T.pack member, digest)
          pure (Just (stableHash (BS8.pack archiveInputs : concat [[TE.encodeUtf8 member, TE.encodeUtf8 digest] | (member, digest) <- members])))
    archiveExists <- doesFileExist archive
    current <- case identity of
      Nothing -> do
        previous <- readStampText stampPath
        pure (archiveExists && Set.null written && not wrappersChanged && previous == Just archiveInputs)
      Just _ -> do
        previous <- readStampText identityPath
        pure (archiveExists && previous == identity)
    if current
      then verbose ("Reuse archive: " <> archive)
      else do
        -- Remove the old identity first. Thus, a failed archive step never
        -- leaves an identity that does not agree with the archive.
        removeFileIfExists identityPath
        cObjects <- fromMaybe (compilePackageCFiles target (compileOptimization config) (compileProfile config) (compileHeaderDirectory config) verbose root storePath cCompileInfo) (buildCObjects build)
        buildLibraryArchive target verbose archive (moduleObjects <> cObjects)
        BS8.writeFile stampPath (BS8.pack archiveInputs)
        forM_ identity (BS8.writeFile identityPath . BS8.pack)
  let manifest = packageBuildManifest config build (map sourceName parsed)
  writePackageManifest (packageManifestPath storePath) manifest
  pure (installedPackageOf build (InstallResult storePath (Set.toAscList written) (Set.toAscList reused)) manifest)

-- | The file that holds the identity of the archive of a local package. It
-- changes with each member of the archive. The argument is the directory of
-- the package.
archiveIdentityPath :: FilePath -> FilePath
archiveIdentityPath packageDirectory = packageDirectory </> "lib" </> "archive.identity"

-- | The names of the flags an installed package records in its manifest.
compileFlagNames :: ModuleCompileConfig -> [Text]
compileFlagNames config =
  [ flag
  | (set, flag) <-
      [ (compileKeepCore config, "keep-core"),
        (compileRemarks config, "remarks"),
        (compileKeepGrin config, "keep-grin"),
        (compileKeepLir config, "keep-lir"),
        (compileKeepNative config, "keep-native"),
        (compileLint config, "lint"),
        (compileCheckPrimBounds config, "check-prim-bounds"),
        (compileLto config, "lto"),
        (compileNoCode config, "no-code"),
        (compileOptimization config /= defaultOptimizationLevel, optimizationFlagName (compileOptimization config))
      ],
    set
  ]

-- | The module name that a source file declares. The file goes through the
-- same preprocessing and parse as the modules of a package.
sourceFileModuleName :: ModuleCompileConfig -> FilePath -> [InstalledPackage] -> HackageCabal.FileInfo -> IO Text
sourceFileModuleName config packageRoot dependencies file = do
  headerDirs <- (<>) <$> dependencyIncludeDirs dependencies <*> dependencyExternalIncludeDirs dependencies
  let versions =
        dependencyVersionsFromManifests
          [(installedName dependency, installedVersion dependency) | dependency <- dependencies]
  sourceName . (\(source, _, _) -> source) <$> parseSource (reportLog config) (compileHeaderDirectory config) packageRoot versions (appendIncludeDirs headerDirs file)

-- | The objects of a set of modules: one for each module when the modules
-- have objects, the objects of the capi wrappers of the package, and the
-- objects of the foreign source files that the splices of the package
-- added.
--
-- The wrapper objects are found on disk rather than reported by the backend,
-- because 'compileCapiWrappers' writes them for all the modules together, and
-- a build that changed no wrapper keeps the objects it built before.
--
-- A module with no declarations has an empty object file. The linker
-- refuses an empty file, so these objects are not in the list.
moduleObjectPaths :: Bool -> FilePath -> NativeTarget -> [Text] -> IO [FilePath]
moduleObjectPaths withModuleObjects root target names = do
  capiObjects <- capiWrapperObjects root
  foreignObjects <- spliceForeignObjects root
  moduleObjects <- catMaybes <$> parallelMapIO existing [outputObjectPath (paths name) | withModuleObjects, name <- names]
  pure (sortOn id (moduleObjects <> capiObjects <> foreignObjects))
  where
    paths = moduleOutputPaths root target
    existing object = do
      size <- getFileSize object
      pure (if size > 0 then Just object else Nothing)

-- | Add the parse tasks and the partition task of a module build.
addModuleBuild :: TaskGraph -> InstallShared -> ModuleBuild -> IO ()
addModuleBuild graph shared build = do
  let config = moduleBuildConfig build
      files = moduleBuildFiles build
      order = moduleBuildOrder build
  compileVerbose config ("Parse " <> show (length files) <> " modules")
  progressReport (compileProgress config) (ProgressBuild (moduleBuildItem build) (length files))
  sourceSlots <- mapM (const newEmptyTMVarIO) files
  let inItem = inProgressItem (moduleBuildItem build)
  parseBase <- allocateTaskIds graph (length files)
  let parseTasks =
        [ Task
            { taskId = TaskId (parseBase + index),
              taskKind = TaskParse,
              taskOrder = order,
              taskDependencies = Set.empty,
              taskCost = 0,
              taskAction = endTask (inItem (parseBuildFile shared build file >>= atomically . putTMVar slot))
            }
        | (index, file, slot) <- zip3 [0 ..] files sourceSlots
        ]
      partitionTask =
        Task
          { taskId = moduleBuildPartitionTask build,
            taskKind = TaskPackage,
            taskOrder = order,
            taskDependencies = Set.fromList (map taskId parseTasks <> moduleBuildPartitionAfter build),
            taskCost = 0,
            taskAction = endTask (inItem (partitionModules graph shared build sourceSlots))
          }
  addTasks graph (parseTasks <> [partitionTask])

-- | Parse one source file of a module build.
parseBuildFile :: InstallShared -> ModuleBuild -> HackageCabal.FileInfo -> IO SourceModule
parseBuildFile shared build file = do
  ((parsedSource, parsedModule, sourceText), parseNs) <- measureTime (parseSource (reportLog (moduleBuildConfig build)) (compileHeaderDirectory (moduleBuildConfig build)) (moduleBuildPackageRoot build) (moduleBuildVersions build) file)
  -- The count is not part of the parse time.
  tokens <-
    if isJust (compileTimingReport (moduleBuildConfig build))
      then evaluate (countSourceTokens (sourceModuleExtensions parsedSource) sourceText)
      else pure 0
  -- The text after the preprocessors is the flat text of a module with no
  -- splices. The splices of a module replace it later.
  forM_ (compileFlatRoot (moduleBuildConfig build)) $ \root ->
    writeFlatText root (HackageCabal.fileInfoName file) sourceText
  let (quoted, quotedModule) = addQuoteImports (moduleBuildQuoteLibrary build) parsedSource parsedModule
  spliceRequest <- moduleSpliceRequest shared build file quoted quotedModule
  -- The header fields of the module are strict, so the import list is
  -- known once the source exists. The declarations stay suspended: see
  -- 'sourceModuleLoad'.
  evaluate quoted {sourceModuleSpliceRequest = spliceRequest, sourceModuleParseNs = parseNs, sourceModuleTokens = tokens}

-- | The number of tokens that the lexer finds in the text, without the
-- tokens that the layout rule inserts and without the end of the input.
countSourceTokens :: [Extension] -> Text -> Int
countSourceTokens extensions text =
  length [() | token <- Token.lexTokensWithExtensions extensions text, Token.lexTokenOrigin token == Token.FromSource, Token.lexTokenKind token /= Token.TkEOF]

-- | Add the modules that the parsed modules import but that the build
-- does not list, and give the files of these modules. GHC finds such a
-- module on its search path. Thus a test suite can import a module of its
-- @hs-source-dirs@ that its @other-modules@ does not list. A module that
-- a dependency has is not searched for, so the listed modules keep the
-- modules of their dependencies.
addUnlistedModules :: InstallShared -> ModuleBuild -> [PreparedDependency] -> [SourceModule] -> IO ([SourceModule], [HackageCabal.FileInfo])
addUnlistedModules shared build dependencies listed =
  go (Set.fromList (map sourceModuleName listed)) listed
  where
    provided = Set.unions [dependencyExposed dependency <> Map.keysSet (dependencyReexports dependency) | dependency <- dependencies]
    go _ [] = pure ([], [])
    go known (source : pending) = do
      let wanted = nub [name | (Nothing, name) <- sourceModuleImports source, name `Set.notMember` known, name `Set.notMember` provided]
      files <- catMaybes <$> mapM (moduleBuildFindModule build) wanted
      added <- mapM (parseBuildFile shared build) files
      let known' = known <> Set.fromList wanted <> Set.fromList (map sourceModuleName added)
          -- Most modules add nothing. An append for each module would make
          -- the walk quadratic.
          pending' = if null added then pending else pending <> added
      (moreSources, moreFiles) <- go known' pending'
      pure (added <> moreSources, files <> moreFiles)

-- | The request that runs the splices of a module, when the build runs
-- splices and the module has a splice. The resolve task of the unit adds
-- the splices and runs them, after the units below it have their type
-- facts: a splice can ask for the facts of a name with @reify@.
moduleSpliceRequest :: InstallShared -> ModuleBuild -> HackageCabal.FileInfo -> SourceModule -> Module -> IO (Maybe SpliceRequest)
moduleSpliceRequest shared build file source modu =
  case compileSplices (moduleBuildConfig build) of
    Just _
      | any (`elem` sourceModuleExtensions source) [Syntax.TemplateHaskell, Syntax.QuasiQuotes] -> do
          -- The splice builds can run in a different directory.
          locals <- mapM (traverse makeAbsolute) (moduleBuildPlanLocals build)
          pure $
            if null (moduleSplices modu)
              then Nothing
              else
                Just
                  SpliceRequest
                    { spliceRequestPackage = ownName,
                      spliceRequestPackageId = packageIdText (packageId (moduleBuildPackage build)),
                      spliceRequestModule = sourceModuleName source,
                      spliceRequestStoreRoot = takeDirectory (locationStoreRoot locations),
                      spliceRequestBuildRoot = spliceRoot </> T.unpack (sourceModuleName source),
                      spliceRequestPackageBuildRoot = spliceRoot </> "aihc-package",
                      spliceRequestPackageRoot = moduleBuildPackageRoot build,
                      spliceRequestDependencies = packageFileDependencies (packageFile file),
                      spliceRequestPlanConstraints = moduleBuildPlanConstraints build,
                      spliceRequestPlanPins = moduleBuildPlanPins build,
                      spliceRequestPlanLocals = locals,
                      spliceRequestExtensions = HackageCabal.fileInfoExtensions file,
                      spliceRequestLanguage = HackageCabal.fileInfoLanguage file,
                      spliceRequestPragmas = Syntax.moduleLanguagePragmas modu,
                      spliceRequestEnabledExtensions = sourceModuleExtensions source,
                      spliceRequestImports = Syntax.moduleImports modu,
                      spliceRequestModuleImports = [],
                      spliceRequestPackageFiles = Map.fromList [(HackageCabal.fileInfoPath other, packageFile other) | other <- moduleBuildFiles build],
                      spliceRequestOwnModules = [],
                      spliceRequestOwnResults = [],
                      spliceRequestUnavailableImports = [],
                      spliceRequestSplices = [],
                      spliceRequestSourceFile = makeRelative (moduleBuildPackageRoot build) (HackageCabal.fileInfoPath file),
                      spliceRequestSpans = [],
                      spliceRequestSource = noModuleSource,
                      spliceRequestNative = compileNativeSplices (moduleBuildConfig build),
                      spliceRequestStagedPackages = Map.empty,
                      spliceRequestOnce = \_ action -> action,
                      spliceRequestDocs = \_ _ -> pure Nothing,
                      spliceRequestAddDependentFile = \_ -> pure ()
                    }
    _ -> pure Nothing
  where
    locations = sharedLocations shared
    ownName = packageName (moduleBuildPackage build)
    -- A module name has no hyphen, so the directory of the splice package
    -- is not the directory of a module, also on a file system that ignores
    -- the case of letters.
    spliceRoot = locationBuildRoot locations </> "splices" </> T.unpack ownName
    packageFile other =
      PackageFile
        { packageFileName = HackageCabal.fileInfoName other,
          packageFileExtensions = HackageCabal.fileInfoExtensions other,
          packageFileCppOptions = HackageCabal.fileInfoCppOptions other,
          packageFileIncludeDirs = HackageCabal.fileInfoIncludeDirs other,
          packageFileIgnoreAsserts = HackageCabal.fileInfoIgnoreAsserts other,
          packageFileUnboxStrictFields = HackageCabal.fileInfoUnboxStrictFields other,
          -- An executable or a test suite can have the name of its
          -- package, as the executable @ychr@ of the package @ychr@. Its
          -- dependency on the library of the package is then a real
          -- dependency. A library is never below itself, thus the
          -- versions never give its own name.
          packageFileDependencies =
            [ (name, version)
            | name <- nub (HackageCabal.fileInfoDependencies other),
              Just version <- [Map.lookup name (moduleBuildVersions build)]
            ]
        }

-- | Give a module with an expression quote or a typed splice the imports
-- of "Aihc.Th.Quote".
-- Name resolution changes the quote into an expression that uses them. The
-- module only gets the imports when @aihc-internal@, which has the quote
-- library, is below its component: without that package, the quote stays
-- as it is.
addQuoteImports :: QuoteLibrary -> SourceModule -> Module -> (SourceModule, Module)
addQuoteImports library source modu
  | any (`elem` sourceModuleExtensions source) [Syntax.TemplateHaskell, Syntax.TemplateHaskellQuotes] && quoteLibraryAvailable library,
    -- The result of a typed splice also uses the quote library:
    -- 'Aihc.Th.Splices.typedSpliceResult'.
    moduleHasQuote modu || moduleHasTypedSplice modu =
      ( source
          { sourceModuleImports = nub (sourceModuleImports source <> [(Nothing, importDeclModule importDecl) | importDecl <- quoteImports]),
            sourceModuleLoad = (\loaded -> loaded {loadedModuleTree = addImports (loadedModuleTree loaded)}) <$> sourceModuleLoad source
          },
        addImports modu
      )
  | otherwise = (source, modu)
  where
    addImports parsed = parsed {Syntax.moduleImports = Syntax.moduleImports parsed <> quoteImports}

quoteLibraryAvailable :: QuoteLibrary -> Bool
quoteLibraryAvailable library =
  case library of
    QuoteLibraryAbsent -> False
    _ -> True

-- | The place of the quote library for a component with these direct
-- dependencies and this closure.
quoteLibraryOf :: [PackageSlot] -> [PackageSlot] -> QuoteLibrary
quoteLibraryOf direct closure
  | any isQuoteLibrary direct = QuoteLibraryVisible
  | below : _ <- filter isQuoteLibrary closure = QuoteLibraryBelow below
  | otherwise = QuoteLibraryAbsent
  where
    isQuoteLibrary below = unPackageName (planName (slotPlan below)) == "aihc-internal"

-- | The dependencies of a module build. A build with the quote library
-- below its dependencies also sees that library when a module imports it.
-- It sees no other module of @aihc-internal@, as the component does not
-- depend on that package.
moduleBuildDependenciesFor :: ModuleBuild -> [SourceModule] -> IO [PreparedDependency]
moduleBuildDependenciesFor build sources = do
  dependencies <- moduleBuildDependencies build
  case moduleBuildQuoteLibrary build of
    QuoteLibraryBelow below
      | any importsQuoteLibrary sources -> do
          library <- slotDependency below
          pure (dependencies <> [library {dependencyExposed = Set.fromList quoteLibraryModules}])
    _ -> pure dependencies
  where
    importsQuoteLibrary source = any ((`elem` quoteLibraryModules) . snd) (sourceModuleImports source)

-- | Cut the parsed modules into units and add the tasks of each unit and
-- the finish task. A unit waits on the units of its own package it
-- imports, and on the units of the dependencies that hold the modules it
-- imports.
partitionModules :: TaskGraph -> InstallShared -> ModuleBuild -> [TMVar SourceModule] -> IO ()
partitionModules graph shared listedBuild sourceSlots = do
  listed <- mapM (atomically . readTMVar) sourceSlots
  listedDependencies <- moduleBuildDependenciesFor listedBuild listed
  (unlisted, unlistedFiles) <- addUnlistedModules shared listedBuild listedDependencies listed
  if null unlisted
    then partitionParsedModules graph shared listedBuild listedDependencies listed
    else do
      let build = listedBuild {moduleBuildFiles = moduleBuildFiles listedBuild <> unlistedFiles}
          parsed = listed <> unlisted
      dependencies <- moduleBuildDependenciesFor build parsed
      partitionParsedModules graph shared build dependencies parsed

-- | The part of 'partitionModules' after all the modules are parsed.
partitionParsedModules :: TaskGraph -> InstallShared -> ModuleBuild -> [PreparedDependency] -> [SourceModule] -> IO ()
partitionParsedModules graph shared build dependencies parsed = do
  let config = moduleBuildConfig build
      resolvePackage = moduleBuildPackage build
      order = moduleBuildOrder build
      noCode = compileNoCode config
      reexports = moduleBuildReexports build
      -- A reexport of a module of the package itself is only for the
      -- dependents of the package. As in GHC, the modules of the package do
      -- not see it.
      externalReexports = Map.filter ((/= packageIdText (packageId resolvePackage)) . fst) reexports
      localReexports = moduleBuildLocalReexports build
  units <- evaluate (sourceModuleUnitsWithReexports (packageName resolvePackage) localReexports parsed)
  -- The graph this task builds is which units there are and which units
  -- each waits on. The modules in them are its input, forced when they
  -- were parsed; forcing them here would only move that work out of the
  -- parse tasks that run in parallel.
  _ <- evaluate (force [(sourceUnitId unit, sourceUnitDependencies unit) | unit <- units])
  compileVerbose config ("Compute " <> show (length units) <> " SCC units")
  provider <-
    newModuleProvider
      (Fc.factIndex (primKinds (moduleBuildPrimIdentity build)) (moduleBuildPrimIdentity build))
      (sharedProviderCache shared)
      (Map.unions (map dependencyLocator dependencies))
      ( [ (dependencyPackage dependency, Set.toAscList (dependencyExposed dependency), dependencyReexports dependency, dependencySource dependency)
        | dependency <- dependencies
        ]
          <> [(resolvePackage, Map.keys externalReexports, externalReexports, storePackage (moduleBuildOutputRoot build)) | not (Map.null externalReexports)]
      )
  unitBase <- allocateTaskIds graph (4 * length units)
  startedRuntimes <-
    forM (zip [0 ..] units) $ \(index, unit) ->
      UnitRuntime unit False Nothing (TaskId (unitBase + 4 * index)) (TaskId (unitBase + 4 * index + 1)) (TaskId (unitBase + 4 * index + 2)) (TaskId (unitBase + 4 * index + 3))
        <$> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newIORef False
        <*> newUnitClock
  -- The parse tasks of the modules ran before the units existed.
  forM_ startedRuntimes $ \runtime ->
    addStageTime (runtimeClock runtime) StageParse (sum (map sourceModuleParseNs (sourceUnitSources (runtimeUnit runtime))))
  -- The report reads only the clock and these numbers, so it does not
  -- keep the sources of the unit.
  unitTimes <-
    forM startedRuntimes $ \runtime -> do
      let sources = sourceUnitSources (runtimeUnit runtime)
      label <- evaluate (force (unitLabel (runtimeUnit runtime)))
      modules <- evaluate (length sources)
      -- The larger size counts the source files that a module includes.
      bytes <- evaluate (sum [max (sourceModuleSize source) (sourceModuleTextSize source) | source <- sources])
      tokens <- evaluate (sum (map sourceModuleTokens sources))
      pure (readUnitTimes (packageIdText (packageId resolvePackage)) label modules bytes tokens (runtimeClock runtime))
  atomicModifyIORef' (sharedUnitTimes shared) (\known -> (unitTimes <> known, ()))
  -- A store package builds in a temporary root.
  temporaryRoots <- readIORef (sharedTemporaryRoots shared)
  let outputRoot = moduleBuildOutputRoot build
      storeRoot = locationStoreRoot (sharedLocations shared)
      temporary = outputRoot `Set.member` temporaryRoots
  stampRoots <-
    newStampRoots
      outputRoot
      -- The other packages of a store package are in the store, or in the
      -- staging directory until the install publishes them.
      (if temporary then storeRoot else takeDirectory outputRoot)
      [takeDirectory outputRoot | temporary]
      storeRoot
      (readMVar (sharedStagingRoot shared))
      (moduleBuildPackageRoot build)
      (if temporary then sharedStagedDigests shared else sharedFileDigests shared)
  used <- usedPackages stampRoots (map snd (providerPackageRoots provider))
  let context =
        PackageTaskContext
          { taskModuleCompileConfig = config,
            taskUsedPackages = used,
            taskFrontendOptionsKey = T.pack (frontendOptionsKey config),
            taskBackendOptionsKey = T.pack (backendOptionsKey config),
            taskStorePath = moduleBuildOutputRoot build,
            taskResolvePackage = resolvePackage,
            taskPrimIdentity = moduleBuildPrimIdentity build,
            taskLocalReexports = localReexports,
            taskDependencyVersions = moduleBuildVersions build,
            -- A splice package holds copies of the modules of its original
            -- package. The original package gives their warnings.
            taskWarnings = moduleBuildWarnings build && isNothing (compileSpliceOrigin config),
            taskPackageRoot = moduleBuildPackageRoot build,
            taskModuleProvider = provider,
            taskCapiStubOptions = moduleBuildCapiOptions build,
            taskStampRoots = stampRoots,
            taskBuildCache = if temporary then Nothing else sharedBuildCache shared,
            taskModuleParts = largeModuleParts (workerSlotCount (sharedWorkerSlots shared)) (withWorkerSlot (sharedWorkerSlots shared)) (Just (sharedTemplates shared)),
            taskBackendPhaseTimings = sharedBackendPhaseTimings shared,
            taskSpliceLock = sharedSpliceLock shared,
            taskFinishedStaged = sharedFinishedStaged shared,
            taskSpliceOnce = sharedSpliceOnce shared,
            taskModuleUnits = Map.fromList [(sourceName source, sourceUnitId unit) | unit <- units, source <- sourceUnitSources unit]
          }
      moduleNames = T.pack (show [(packageIdText (packageId (dependencyPackage dependency)), Set.toAscList (dependencyExposed dependency), Map.toAscList (dependencyReexports dependency)) | dependency <- dependencies] <> show (Map.toAscList reexports))
      stampKeyNow = packageStampKey context moduleNames startedRuntimes
      -- A package below that compiles now can change what the units see. The
      -- key names its state only after it ended.
      dependenciesUnchanged = all (all runtimeUnchanged . Map.elems . dependencyUnits) dependencies
  -- A store package has no earlier build in its directory.
  runtimes <-
    if temporary || not dependenciesUnchanged
      then pure startedRuntimes
      else stampKeyNow >>= \key -> reuseUnchangedUnits context key startedRuntimes
  let runtimeMap = Map.fromList [(sourceUnitId (runtimeUnit runtime), runtime) | runtime <- runtimes]
      (unchangedRuntimes, taskRuntimes) = partition runtimeUnchanged runtimes
      recordPackage = unless temporary (stampKeyNow >>= \key -> writePackageStamp context key runtimes)
      localRuntimes unit = map (lookupRuntime runtimeMap) (sourceUnitDependencies unit)
      -- The units of all the dependencies. The map is shared: a union for
      -- each imported module of each unit was 5% of a --no-code install.
      dependencyUnitMap = Map.unions (map dependencyUnits dependencies)
      -- The units of each dependency and of the packages below it, each
      -- once. The list is empty when the store has all these packages.
      closureRuntimes =
        Map.fromList
          [ (packageId (dependencyPackage dependency), Map.elems (Map.fromList [(runtimeTypeTask runtime, runtime) | runtime <- Map.elems (dependencyUnits dependency)]))
          | dependency <- dependencies
          ]
      -- The units of the dependencies that hold the modules the unit
      -- imports, as the provider finds them.
      --
      -- A module of a store package has no unit, but its facts can refer to
      -- the facts of a package below it that compiles in this graph. The
      -- store does not tell which modules these are. Thus the unit waits
      -- for each unit below the store package.
      importedRuntimes unit =
        let keys = externalModuleKeys provider resolvePackage (map sourceName (sourceUnitSources unit)) (unitDependencies unit)
            found = [(key, Map.lookup (providerModuleOrigin provider key) dependencyUnitMap) | key <- keys]
            storePackages = Set.fromList [packageId (moduleKeyPackage key) | (key, Nothing) <- found]
         in [runtime | (_, Just runtime) <- found]
              <> concat [Map.findWithDefault [] package closureRuntimes | package <- Set.toList storePackages]
      unitDependencies unit = withWiredModules (concatMap sourceDependencies (sourceUnitSources unit))
      -- The type-check task of a unit says that the package compiles, and
      -- the last task of a unit reports its modules as compiled.
      reportCompiling = progressReport (compileProgress config) (ProgressCompile (moduleBuildItem build))
      reportCompiled unit = progressReport (compileProgress config) (ProgressModules (moduleBuildItem build) (length (sourceUnitSources unit)))
      -- A failure of a unit names the package or component of the unit:
      -- an install compiles many packages, and the message of a lint
      -- failure names only the module.
      inItem = inProgressItem (moduleBuildItem build)
      unitHasSplices unit = isJust (compileSplices config) && any (isJust . sourceModuleSpliceRequest) (sourceUnitSources unit)
      unitTasks runtime =
        let unit = runtimeUnit runtime
            unitOrder = order * 1000000 + sourceUnitOrder unit
            size = sum (map sourceModuleSize (sourceUnitSources unit))
            -- The mean time of each stage for one byte of source in a build
            -- of aihc. The backend needs 85 ms for one kilobyte.
            resolveCost = 16 * size
            typeCost = 50 * size
            desugarCost = 30 * size
            backendCost = 850 * size
            below = filter (not . runtimeUnchanged) (localRuntimes unit <> importedRuntimes unit)
            desugarUnit step = do
              pending <- inItem (runDesugarUnit runtime step)
              pure (Just (NextTask (runtimeBackendTask runtime) (compileUnit pending) (atomically (putTMVar (runtimeBackendInput runtime) pending))))
            compileUnit pending = endTask (inItem (runBackendUnit context runtime pending) >> reportCompiled unit)
         in [ Task
                { taskId = runtimeResolveTask runtime,
                  taskKind = TaskResolve,
                  taskOrder = unitOrder,
                  -- A unit with a splice waits for the types of the units
                  -- below, because a splice can ask for those type facts.
                  -- A unit without a splice reads only the exports of the
                  -- units below, so it waits only for their resolve. Then
                  -- its resolve can run while the units below it type
                  -- check, and its type check can start as soon as the
                  -- last type check below it ends. A resolve task goes
                  -- after the ready type checks and backends, so the
                  -- resolved trees do not run far ahead of the type checks.
                  -- A unit with a splice also waits for the packages that
                  -- the package depends on. The install of the splice
                  -- package then takes them from the staging directory
                  -- and does not compile them again. See
                  -- 'compileStagedPackages'.
                  taskDependencies =
                    Set.fromList
                      ( if unitHasSplices unit
                          then map runtimeTypeTask below <> moduleBuildFinishAfter build
                          else map runtimeResolveTask below
                      ),
                  taskCost = resolveCost,
                  taskAction = endTask (inItem (timeStage (runtimeClock runtime) StageResolve (runResolveUnit context runtimeMap runtime)))
                },
              Task
                { taskId = runtimeTypeTask runtime,
                  taskKind = TaskTypeCheck,
                  taskOrder = unitOrder,
                  taskDependencies = Set.fromList (runtimeResolveTask runtime : map runtimeTypeTask below),
                  taskCost = typeCost,
                  taskAction = do
                    reportCompiling
                    step <- inItem (timeStage (runtimeClock runtime) StageTypeCheck (runTypeUnit context runtimeMap runtime))
                    if noCode
                      then Nothing <$ reportCompiled unit
                      else pure (Just (NextTask (runtimeDesugarTask runtime) (desugarUnit step) (atomically (putTMVar (runtimeDesugarInput runtime) step))))
                }
            ]
              <> concat
                [ [ Task
                      { taskId = runtimeDesugarTask runtime,
                        taskKind = TaskBackend,
                        -- A desugar task is short, and the backend tasks
                        -- above it wait for it. Thus, it goes before the
                        -- other backend tasks.
                        taskOrder = minBound,
                        -- The backend of a unit reads the optimizer
                        -- interfaces of the modules below it, also of the
                        -- modules below its imports. Thus, the desugar task
                        -- of a unit ends after those of the units below it.
                        taskDependencies = Set.fromList (runtimeTypeTask runtime : map runtimeDesugarTask below),
                        taskCost = desugarCost,
                        taskAction = atomically (takeTMVar (runtimeDesugarInput runtime)) >>= desugarUnit
                      },
                    Task
                      { taskId = runtimeBackendTask runtime,
                        taskKind = TaskBackend,
                        taskOrder = negate size,
                        taskDependencies = Set.singleton (runtimeDesugarTask runtime),
                        taskCost = backendCost,
                        taskAction = atomically (takeTMVar (runtimeBackendInput runtime)) >>= compileUnit
                      }
                  ]
                | not noCode
                ]
      finishTask =
        Task
          { taskId = moduleBuildFinishTask build,
            taskKind = TaskPackage,
            taskOrder = order,
            taskDependencies =
              Set.fromList
                ( concat [runtimeTypeTask runtime : concat [[runtimeDesugarTask runtime, runtimeBackendTask runtime] | not noCode] | runtime <- taskRuntimes]
                    <> moduleBuildFinishAfter build
                ),
            taskCost = 0,
            taskAction = endTask (inItem (finishModules build recordPackage runtimes parsed >>= moduleBuildFinished build))
          }
  -- To find the units that a unit imports is most of the work, and it does
  -- not depend on the other units.
  tasks <- parallelMapIO (\runtime -> let own = unitTasks runtime in own <$ mapM_ evaluate own) taskRuntimes
  unless (null unchangedRuntimes) $ do
    compileVerbose config ("Reuse " <> show (length unchangedRuntimes) <> " units, because the package stamp shows no change")
    reportCompiling
    progressReport (compileProgress config) (ProgressModules (moduleBuildItem build) (sum (map (length . sourceUnitSources . runtimeUnit) unchangedRuntimes)))
  addTasks graph (concat tasks <> [finishTask])
  moduleBuildPartitioned build (Map.fromList [(sourceName source, runtime) | runtime <- runtimes, source <- sourceUnitSources (runtimeUnit runtime)])

-- | Put the name of a package or component in front of the message of an
-- error of the action. An install compiles many packages, and the message
-- of a failure often names only a module or a file. A call to 'error'
-- becomes an IO error, so that the CLI shows it with the name. An
-- asynchronous exception stays as it is.
inProgressItem :: ProgressItem -> IO a -> IO a
inProgressItem item action =
  action
    `catches` [ Handler (\failure -> throwIO (prefixIOError name failure)),
                Handler (\(ErrorCall message) -> throwIO (prefixIOError name (userError message)))
              ]
  where
    name = renderProgressItem item

-- | Put the name in front of the message of an error, if the message does
-- not start with it already.
prefixIOError :: String -> IOException -> IOException
prefixIOError item failure
  | prefix `isPrefixOf` ioe_description failure = failure
  | otherwise = failure {ioe_description = prefix <> ioe_description failure}
  where
    prefix = "In " <> item <> ": "

-- | Collect the results of the units of a module build: report the
-- diagnostics, and write the digests a consumer reads.
finishModules :: ModuleBuild -> IO () -> [UnitRuntime] -> [SourceModule] -> IO CompiledPackageModules
finishModules build recordPackage runtimes parsed = do
  let config = moduleBuildConfig build
      outputRoot = moduleBuildOutputRoot build
      packageRoot = moduleBuildPackageRoot build
      resolvePackage = moduleBuildPackage build
  resolveResults <- mapM (atomically . readTMVar . runtimeResolveResult) runtimes
  typeResults <- mapM (atomically . readTMVar . runtimeTypeResult) runtimes
  compiledAgain <- mapM (readIORef . runtimeCompiledAgain) runtimes
  let parseDiagnostics = concatMap resolveUnitParseDiagnostics resolveResults
      resolveDiagnostics = concatMap resolveUnitErrors resolveResults
      -- An unlocated diagnostic names the modules of its unit.
      typeDiagnostics =
        concat
          [ [(unitLabel (runtimeUnit runtime), diagnostic) | diagnostic <- typeUnitDiagnostics result, diagSeverity (located diagnostic) == TcError]
          | (runtime, result) <- zip runtimes typeResults
          ]
  let loadSource = excerptSourceLoader (compileHeaderDirectory config) packageRoot (moduleBuildVersions build) (moduleBuildFiles build)
      -- The flags select the warnings here, after each unit has its
      -- artifacts and its stamp. Thus a change of the flags, also
      -- @-Werror@, compiles no unit again.
      selected =
        [ (action, warning)
        | result <- typeResults,
          warning <- typeUnitWarnings result <> concatMap bootWarnings (typeUnitSourceImports result),
          let action = reportAction (compileWarningOptions config) warning,
          action /= WarningHidden
        ]
      -- The unit of an importer can end before the unit of the real module.
      -- Here, each module of the package has its exports.
      packageExports = mconcat (map resolveUnitExports resolveResults)
      bootWarnings stored =
        maybe
          []
          (`sourceImportWarnings` stored)
          (lookupModuleExport (ModuleKey resolvePackage (sourceImportModule (storedSourceImport stored))) packageExports)
  frontendFailure <- renderFrontendFailure loadSource parseDiagnostics resolveDiagnostics typeDiagnostics
  warningLines <- loadExcerptSources loadSource [location | (_, Warning {warningLocation = Just location}) <- selected]
  let shownWarnings = renderWarnings warningLines [selection | selection@(WarningShown, _) <- selected]
      fatalWarnings = renderWarnings warningLines [selection | selection@(WarningFatal, _) <- selected]
      failure = intercalate "\n\n" (filter (not . null) [dropWhileEnd (== '\n') frontendFailure, fatalWarnings])
  unless (null shownWarnings) (progressReport (compileProgress config) (ProgressLog shownWarnings))
  unless (null failure) (ioError (userError (failure <> "\n")))
  -- The digests of a package with no task are in the file already, and so
  -- are the imports.
  unless (all runtimeUnchanged runtimes) $ do
    let localScopeHashes = byModuleUnions (map resolveUnitScopeHashes resolveResults)
        localTypeDigests =
          byModuleUnions
            [ ownModules resolvePackage (Map.fromList [(sourceName source, typeUnitDigests result) | source <- sourceUnitSources (runtimeUnit runtime)])
            | (runtime, result) <- zip runtimes typeResults
            ]
        factsArtifacts =
          Map.fromList
            [ (sourceName source, T.pack (unitFactsPath (runtimeUnit runtime)))
            | runtime <- runtimes,
              source <- sourceUnitSources (runtimeUnit runtime)
            ]
    writeTypeImports outputRoot (Set.unions [typeUnitReused result | result <- typeResults, typeUnitFromStamp result]) (map sourceName parsed)
    -- A consumer takes the digests from here rather than encoding the
    -- interfaces again, and finds the facts artifact of each module here.
    writeRecord
      (packageDigestsPath outputRoot)
      PackageDigests
        { packageDigestsModules =
            Map.fromList
              [ (sourceName source, ModuleDigests scopeDigest typeDigests factsArtifact)
              | source <- parsed,
                Just scopeDigest <- [lookup resolvePackage (byModuleLookupName (sourceName source) localScopeHashes)],
                Just typeDigests <- [lookup resolvePackage (byModuleLookupName (sourceName source) localTypeDigests)],
                Just factsArtifact <- [Map.lookup (sourceName source) factsArtifacts]
              ]
        }
    recordPackage
  pure
    CompiledPackageModules
      { compiledSources = parsed,
        compiledWritten = Set.unions [typeUnitWritten result <> (if again then typeUnitReused result else Set.empty) | (again, result) <- zip compiledAgain typeResults],
        compiledReused = Set.unions [typeUnitReused result | (False, result) <- zip compiledAgain typeResults]
      }

-- | The directory name and unit identity of a package in the store.
--
-- The fingerprint is a function of the plan: the package name and version,
-- the cabal flags and revision the plan decided, the compiler, the target,
-- and the identities of the dependencies. It does not read the sources of
-- a Hackage release, because a release never changes. When aihc patches the
-- release, the digest of the patches is a part of it. It reads the sources
-- of a core library, because @AIHC_CORE_LIBS_ROOT@ can give one compiler
-- different core-libs sources. It reads the flags that pkg-config gave for
-- the @pkgconfig-depends@ of the package, because they come from the host,
-- not from the plan.
storePackageIdentity :: ModuleCompileConfig -> [InstalledPackage] -> PackageInputs -> IO (FilePath, Text, Text)
storePackageIdentity config dependencies = storePackageIdentityFrom config (map installedIdentity dependencies)

-- | 'storePackageIdentity' from the identities of the dependencies.
storePackageIdentityFrom :: ModuleCompileConfig -> [Text] -> PackageInputs -> IO (FilePath, Text, Text)
storePackageIdentityFrom config dependencyIdentities inputs = do
  let (unitIdentity, packageNameText, packageVersionText) = packageUnitIdentity inputs
      cInputs = inputCCompileInfo inputs
      -- A configure script answers for the sysroot it saw, and its answers
      -- reach the Haskell sources through the CPP pass, so they count even
      -- without code.
      -- So does hsc2hs, which computes its constants with the C compiler of
      -- the target.
      usesPreprocessor = any (isJust . HackageCabal.fileInfoPreprocessor) <$> inputSources inputs
      usesSysroot = isJust (inputConfigureScript inputs) || not (compileNoCode config || (null (HackageCabal.cCompileSources cInputs) && null (HackageCabal.cCompileCxxSources cInputs) && null (HackageCabal.cCompileAsmSources cInputs)))
  cSysrootArguments <-
    case compileTarget config of
      Wasm32Wasip3 -> do
        needed <- if usesSysroot then pure True else usesPreprocessor
        if needed then wasmSysrootIncludeArguments Wasm32Wasip3 else pure []
      -- The other targets have no sysroot. Thus the search for the sources
      -- is not necessary.
      _ -> pure []
  let fingerprint =
        stableHash
          ( map
              TE.encodeUtf8
              ( packageArtifactFormatVersion
                  : T.pack (packageOptionsKey config)
                  : T.pack (show cSysrootArguments)
                  : packageNameText
                  : packageVersionText
                  : packageFlagsKey inputs
                  : packageSubLibrariesKey inputs
                    <> inputPkgConfigKey inputs
                    <> maybe [] (pure . T.pack) (inputSourceDigest inputs)
                    <> maybe [] (pure . T.pack . ("patches " <>)) (inputPatchDigest inputs)
                    <> sortOn id dependencyIdentities
              )
          )
  let packageDirectory = T.unpack (storeEntryName unitIdentity (T.pack fingerprint))
  -- The name of the store entry has 16 digits of the fingerprint. The key
  -- of the remote build cache has all of them, because many machines can
  -- write to one remote store.
  pure (packageDirectory, unitIdentity, cacheKey ["aihc-store-2", T.pack packageDirectory, T.pack fingerprint])

-- | The cabal flags the plan decided and the revision it read, so that a
-- package built with a flag on and with it off are two store entries.
packageFlagsKey :: PackageInputs -> Text
packageFlagsKey inputs =
  T.pack
    ( show
        ( sortOn fst [(unFlagName flag, value) | (flag, value) <- unFlagAssignment (HackageCabal.contextFlags (inputContext inputs))],
          inputRevision inputs
        )
    )

-- | The sub-libraries that other packages of the plan or the selected test
-- suites of the package depend on, so that a package built with one of them
-- and without it are two store entries. A
-- package without such a sub-library adds nothing to its key.
packageSubLibrariesKey :: PackageInputs -> [Text]
packageSubLibrariesKey inputs =
  [ T.pack (show ("sub-libraries" :: String, Set.toAscList libraries))
  | let libraries = HackageCabal.contextSubLibraries (inputContext inputs),
    not (Set.null libraries)
  ]

-- | The directory name and unit identity of a package in a build directory.
localPackageIdentity :: PackageInputs -> (FilePath, Text)
localPackageIdentity inputs =
  let (unitIdentity, _, _) = packageUnitIdentity inputs
   in (T.unpack unitIdentity, unitIdentity)

-- | What the package archive depends on besides the module objects.
archiveInputsHash :: ModuleCompileConfig -> FilePath -> [InstalledPackage] -> PackageInputs -> String -> IO String
archiveInputsHash config root dependencies inputs headerHash = do
  let cInputs = inputCCompileInfo inputs
  lirSources <- lirSourceFiles (HackageCabal.cCompileLirSources cInputs)
  sourceHash <- sourceFilesHash root (inputCabalFile inputs : HackageCabal.cCompileSources cInputs <> HackageCabal.cCompileCxxSources cInputs <> HackageCabal.cCompileAsmSources cInputs <> lirSources)
  -- A build without code compiles no C source. It must also work without a
  -- sysroot.
  cSysrootArguments <-
    if compileNoCode config || (null (HackageCabal.cCompileSources cInputs) && null (HackageCabal.cCompileCxxSources cInputs) && null (HackageCabal.cCompileAsmSources cInputs))
      then pure []
      else wasmSysrootIncludeArguments (compileTarget config)
  -- The C sources include the headers configure wrote.
  configureHash <- maybe (pure "") (configureInputsHash config) (inputConfigureScript inputs)
  pure
    ( stableHash
        ( map
            TE.encodeUtf8
            ( T.pack (backendOptionsKey config)
                : T.pack sourceHash
                : T.pack (show cSysrootArguments)
                : T.pack configureHash
                : T.pack headerHash
                : sortOn id (map installedIdentity dependencies)
            )
        )
    )

-- | Every file the Lir sources of a package depend on: the sources the
-- Cabal file names and the files their includes reach. A unit that is only
-- included is named by no field, so nothing else would fingerprint it, and
-- an edit to it would leave a stale store entry behind.
--
-- A source that does not parse is left to the compile step, which reports
-- it properly. Hashing the file itself is right in the meantime: it is what
-- the expansion would have read first.
lirSourceFiles :: [FilePath] -> IO [FilePath]
lirSourceFiles sources = concat <$> mapM expand sources
  where
    expand source = do
      exists <- doesFileExist source
      if not exists
        then pure [source]
        else do
          result <- Lir.loadModuleWithIncludes source
          pure (source : either (const []) snd result)

-- | The part of the configuration that changes what a package is: the
-- compiler, the target, the optimization level, whether the package stops
-- at System FC, whether its array primitives check their bounds, and
-- whether its heap objects have era words. Flags that add or drop outputs,
-- such as @--keep-core@, or that only check, such as @--lint@, are
-- recorded in the manifest instead.
packageOptionsKey :: ModuleCompileConfig -> String
packageOptionsKey config = stableHash (compilerKeyParts config <> optimizationKeyParts config <> ltoKeyParts config <> checkPrimBoundsKeyParts config <> codeModelKeyParts config <> nativeSplicesKeyParts config <> quotePackageKeyParts config <> flatKeyParts config <> profileKeyParts config)

-- | The temporary root of a store package: a directory with the name of
-- the store entry, in the staging directory of the install. See
-- 'sharedStagingRoot'.
createTemporaryStoreRoot :: InstallShared -> FilePath -> FilePath -> IO FilePath
createTemporaryStoreRoot shared storeRoot packageDirectory = do
  staging <- modifyMVar (sharedStagingRoot shared) $ \current ->
    case current of
      Just path -> pure (current, path)
      Nothing -> do
        (path, handle) <- openBinaryTempFile storeRoot ".tmp-install-.d"
        hClose handle
        removeFile path
        createDirectory path
        pure (Just path, path)
  let path = staging </> packageDirectory
  removeTemporaryStoreRoot path
  createDirectory path
  pure path

removeTemporaryStoreRoot :: FilePath -> IO ()
removeTemporaryStoreRoot path = do
  exists <- doesDirectoryExist path
  when exists (removeDirectoryRecursive path)

setInstalledStorePath :: FilePath -> InstalledPackage -> InstalledPackage
setInstalledStorePath storePath installed =
  installed
    { installedResult =
        (installedResult installed)
          { installStorePath = storePath
          }
    }

-- | An installed package, from its manifest. The modules it holds are
-- read on request through a 'ModuleProvider'.
loadInstalledPackage :: Bool -> FilePath -> IO InstalledPackage
loadInstalledPackage immutable storePath = do
  manifestResult <- readPackageManifest (packageManifestPath storePath)
  manifest <- either (ioError . userError . ("Invalid installed package manifest: " <>)) pure manifestResult
  pure
    InstalledPackage
      { installedResult = InstallResult storePath [] (packageManifestModules manifest),
        installedName = packageManifestName manifest,
        installedVersion = packageManifestVersion manifest,
        installedIdentity = packageManifestIdentity manifest,
        installedImmutable = immutable,
        installedManifest = manifest
      }
