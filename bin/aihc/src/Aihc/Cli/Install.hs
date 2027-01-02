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
    withDependencyLevel,
    coverageCompileConfig,
    parsePackageTarget,
    inProgressItem,
    planProgressItems,
    planRequestFor,
    planPackagesChecked,
    solvePackagesChecked,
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
    canonicalPackageText,
    findImportedModules,
    implicitModules,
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

    -- * The steps of a checked unit to its objects

    -- 'Aihc.Dev.Stackage' runs these steps of an install one at a time.
    unitDesugarFacts,
    unitDesugarConfigs,
    desugarCheckedModules,
    InterfaceReader (..),
    readUnitInterfaces,
    optimizeUnitFcModules,
  )
where

import Aihc.Cabal qualified as Cabal
import Aihc.Doc.Table (ModuleDocs)
import Aihc.Cli.BuildCache (BuildCache, finishBuild, hasRemoteStore, openBuildCache)
import Aihc.Cli.BuildStamp
  ( visibleFact,
    newFileDigests,
    newStampRoots,
    saveFileDigests,
    usedPackages,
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
    ModuleReach (reachInstanceProviders),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    interfaceInstanceProviders,
    moduleReach,
    newModuleProvider,
    newProviderCache,
    providerCacheForGraph,
    providerPackageRoots,
    storePackage,
  )
import Aihc.Cli.OptimizationPlan (ObjectModel (..), OptimizationPlan (..), optimizationPlan)
import Aihc.Cli.Options (InstallOptions (..), PlanOptions (..))
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..), progressTaskObserver, quietProgress, withProgress)
import Aihc.Cli.StageReport
  ( newUnitClock,
    renderStageReport,
  )
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Cli.TaskGraph
  ( TaskGraph,
    TaskId (..),
    addTasks,
    allocateTaskIds,
    packageTask,
    renderTaskTimeline,
    runTaskGraphWithSlots,
  )
import Aihc.Cli.WorkerSlots (newWorkerSlots)
import Aihc.Cli.Warning (defaultWarningOptions)
import Aihc.Fc qualified as Fc
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (Arch, OS, PackageName, Version, buildArch, buildOS, mkPackageName, parsePackageIdentifier, parseVersionString, showVersion, unFlagAssignment, unFlagName, unPackageName, versionToList)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Hackage.Source (HackageSource)
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), nativeTargetStoreDirectory)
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
    dependencyVersionsFromManifests,
    parseConstraint,
    cachedSourcePackageDescriptionAt,
    packagePatchesPath,
    planPackagesWith,
    solvePackages,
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
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Resolve
  ( GlobalName (..),
    Located (..),
    ModuleKey (..),
    Package (..),
    PackageId (..),
    ResolutionNamespace (..),
    lookupModuleExport,
    moduleTopLevelName,
  )
import Aihc.Tc (TcDiagnostic (..), TcSeverity (..), emptyTcInterface)
import Aihc.Wasm.Lir qualified as Wasm
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (newMVar, readMVar)
import Control.Concurrent.STM (TMVar, atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTMVar, readTVar, tryReadTMVar, tryTakeTMVar, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, evaluate, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when, zipWithM)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.List (dropWhileEnd, foldl', intercalate, isSuffixOf, nub, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, normalise, takeDirectory, (</>))
import System.IO (stderr, stdout)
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
    PrepareInputs (..),
    buildImmutable,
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
    entryModuleName,
    entryTopHandlerModule,
    frontendOptionsKey,
    implicitModules,
    enumeratesObjects,
    reportLog,
    sourceName,
    stableHash,
    unitLabel,
    wiredInterfaceModules,
  )
import Aihc.Cli.Install.Tools
  ( appendIncludeDirs,
    archiveHasMembers,
    buildToolDirectories,
    capiStubOptions,
    capiWrapperObjects,
    compileCapiWrappers,
    compilePackageCFiles,
    compileSpliceForeignFiles,
    configurePackage,
    dependencyExternalIncludeDirs,
    dependencyIncludeDirs,
    externalIncludeDirs,
    includeDirectoriesHash,
    installPackageHeaders,
    moduleOutputPaths,
    packageHeaderDirectory,
    preprocessPackage,
    runConfigureScript,
    spliceForeignObjects,
    toolPlanDirectories,
    withSearchPath,
  )
import Aihc.Cli.Install.ModuleTasks (addModuleBuild, canonicalPackageText, countSourceTokens, inProgressItem, slotDependency)
import Aihc.Cli.Install.Package (PackageCode (..), archiveIdentityPath, fetchStoreEntry, finishPackageBuild, moduleObjectPaths, packageCodeKey, packageLinkArguments, packageLocalReexports, packageReexports, prepareLocalPackage, prepareStorePackage, publishStorePackage, readPackageInputs, removeTemporaryStoreRoot, storePackageIdentityFrom)
import Aihc.Cli.Install.Source
  ( addReferencedFacts,
    builtinFunctionScope,
    byModuleLookupName,
    dependencyPrimIdentity,
    excerptSourceLoader,
    ImportedModules (..),
    importedModuleExports,
    unitBuiltins,
    findImportedModules,
    withWiredModules,
    externalTypedFacts,
    isPrivateValue,
    moduleTypeInterface,
    ownModules,
    packagePrimIdentity,
    parseSource,
    primKinds,
    renderFrontendFailure,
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
    desugarCheckedModules,
    liveHeapProbe,
    noLiveProbe,
    optimizeFcProgram,
    optimizeUnitFcModules,
    renderBackendPhaseTotals,
  )
import Aihc.Cli.Install.Units
  ( InterfaceReader (..),
    aliasedExports,
    completeInstanceFacts,
    importedModuleReaches,
    localReexportExports,
    lookupRuntime,
    preparePackageUnit,
    readDependencyResults,
    readUnitInterfaces,
    runBackendUnit,
    runDesugarUnit,
    runResolveUnit,
    runTypeUnit,
    taskModuleDocs,
    unitDesugarConfigs,
    unitDesugarFacts,
    unitFactsPath,
  )

-- | Install a package with the progress on stderr, and name the store
-- entry on stdout. The function changes the compile config that the options
-- give.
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
  levelConfig <- withDependencyLevel (installDependencyOptimization options) =<< newModuleCompileConfig caches target (storeRoot </> targetDirectory) (installLto options) (installOptimization options)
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
        compileDerivingTables = planDerivingTables plan,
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
        compileDependencyOptimization = level,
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

-- | Give the dependencies the level of @--dependency-optimization@. Without
-- the option, they have the level of 'defaultDependencyLevel'.
--
-- A whole-program build merges the System FC of all packages, and it
-- optimizes the result at one level. Thus two different levels need a build
-- that compiles each module alone.
withDependencyLevel :: Maybe OptimizationLevel -> ModuleCompileConfig -> IO ModuleCompileConfig
withDependencyLevel selected config
  | level /= compileOptimization config,
    compileLto config || planWholeProgram (optimizationPlan False level) =
      ioError (userError "--dependency-optimization needs a build of each module: use the levels 0 and 1 without --lto, or the level of -O")
  | otherwise = pure config {compileDependencyOptimization = level}
  where
    level = fromMaybe (defaultDependencyLevel (compileLto config) (compileOptimization config)) selected

-- | The level of the dependencies for a level of the local packages.
--
-- At @-O0@, the dependencies have the level 1. A program spends most of its
-- time in library code, and a store package compiles only one time. Thus the
-- program is much faster, and the next builds have the same cost. With
-- @--lto@, a build has one level.
defaultDependencyLevel :: Bool -> OptimizationLevel -> OptimizationLevel
defaultDependencyLevel lto level
  | level == O0, not lto = O1
  | otherwise = level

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

-- | The config of a package at the level of the dependencies. See
-- 'withDependencyLevel'.
dependencyLevelConfig :: ModuleCompileConfig -> ModuleCompileConfig
dependencyLevelConfig config =
  config
    { compileOptimization = level,
      compilePasses = planPasses plan,
      compileModuleInterfaces = planModuleInterfaces plan
    }
  where
    level = compileDependencyOptimization config
    plan = optimizationPlan (compileLto config) level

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
              taskStoreKey = T.pack outputRoot,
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
      <*> newIORef Map.empty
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
  (HackageCabal.plainFileInfo path (makeRelative (taskPackageRoot (sessionCompilerContext compiler)) path))
    { HackageCabal.fileInfoLanguage = sessionCompilerLanguage compiler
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
-- that the config keeps are not written for them. The plans are the roots of
-- the graph, and they have the level of the dependencies. Thus a later build
-- uses their store entries.
installPlans :: ModuleCompileConfig -> InstallLocations -> [PackagePlan] -> IO ()
installPlans config locations plans = void (installGraph (dependencyLevelConfig (dependencyCompileConfig config)) locations plans [])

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
-- program of the user needs it. A Hackage release or a core library gets no
-- tick boxes, and it has the level of the dependencies.
slotConfig :: InstallShared -> PackageSlot -> ModuleCompileConfig
slotConfig shared slot =
  selectCanRunSplices slot . selectQuotePackageId (planName plan) . selectNativeSplices (planName plan) (Just (Cabal.packageVersion (planDescription plan))) $
    localFuzz . localInfoTableMap $
      if
        | slotRoot slot -> config
        | not (isLocal slot) -> dependencyLevelConfig localConfig
        | compileCoverage config -> coverageCompileConfig localConfig
        | otherwise -> localConfig
  where
    plan = slotPlan slot
    config = sharedConfig shared
    localConfig = dependencyCompileConfig config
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
        [ packageTask
            order
            (slotConfigureTask slot)
            Set.empty
            (inProgressItem (planProgressItem (slotPlan slot)) (readSlotInputs shared slot)),
          -- The name of a store entry needs only the names of the entries
          -- of the dependencies, not the entries. Thus each prefetch waits
          -- only for its own name, and all entries of the remote build
          -- cache download at the same time.
          packageTask
            order
            (slotIdentityTask slot)
            (Set.fromList (slotConfigureTask slot : map slotIdentityTask dependencies))
            (identifySlot shared slot),
          packageTask
            order
            (slotPrefetchTask slot)
            (Set.singleton (slotIdentityTask slot))
            (inProgressItem (planProgressItem (slotPlan slot)) (prefetchSlot shared slot)),
          packageTask
            order
            (slotScriptTask slot)
            (Set.singleton (slotPrefetchTask slot))
            (inProgressItem (planProgressItem (slotPlan slot)) (configureSlot shared slot)),
          packageTask
            order
            (slotPrepareTask slot)
            (Set.fromList (slotScriptTask slot : map slotPrepareTask dependencies))
            (inProgressItem (planProgressItem (slotPlan slot)) (preparePackage shared graph slot))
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
    [ packageTask
        order
        (executableSlotPrepareTask slot)
        (Set.fromList (map slotPrepareTask closure))
        (inProgressItem (componentItem component) (prepareExecutable shared graph slot))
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
  let sources =
        PrepareInputs
          { prepareSourceRoot = planSourcePath plan,
            prepareDependencies = dependencies,
            prepareHeaderPackages = headerPackages,
            preparePackageInputs = inputs,
            prepareConfigured = configured,
            prepareTools = buildToolDirectories shared config plan
          }
  (installed, build) <-
    if slotStoreBound locations slot
      then prepareStorePackage shared config prefetched (slotRoot slot) reinstall sources
      else prepareLocalPackage config reinstall (locationBuildRoot locations) sources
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
        [ packageTask
            order
            (slotPartitionTask slot)
            (Set.fromList (map slotPartitionTask (slotDependencies slot)))
            (pure ()),
          packageTask
            order
            (slotFinishTask slot)
            -- A package the store holds can have a dependency that
            -- builds, whose finish task is not in the graph yet.
            (Set.singleton (slotPartitionTask slot))
            (releaseReaders (slot : slotClosure slot))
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
          atomicModifyIORef' (sharedFinishedStaged shared) (\finished -> (Map.insert (buildPackageDirectory build) (buildPath build) finished, ()))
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
      | Just target <- buildPublishTarget build -> publishStorePackage shared build target package >>= atomically . putTMVar (slotInstalled slot)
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
        let reach = fromMaybe (moduleReach (name, packageId package) [] []) (lookup package (byModuleLookupName name (unitFactsReach facts)))
        pure
          TypedModuleFacts
            { typedModuleInterface = fromMaybe emptyTcInterface (lookup package (byModuleLookupName name (unitFactsTypes facts))),
              typedModuleReach = reach,
              typedModuleBootFacts = unitFactsBootFacts facts,
              typedModuleTypeDigests = typeUnitDigests result,
              typedModuleInstances = if typeUnitSuccess result && reachInstanceProviders reach == unitFactsInstanceProviders facts then unitFactsInstances facts else Nothing,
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

-- | The module name that a source file declares. The file goes through the
-- same preprocessing and parse as the modules of a package.
sourceFileModuleName :: ModuleCompileConfig -> FilePath -> [InstalledPackage] -> HackageCabal.FileInfo -> IO Text
sourceFileModuleName config packageRoot dependencies file = do
  headerDirs <- (<>) <$> dependencyIncludeDirs dependencies <*> dependencyExternalIncludeDirs dependencies
  let versions =
        dependencyVersionsFromManifests
          [(installedName dependency, installedVersion dependency) | dependency <- dependencies]
  sourceName . (\(source, _, _) -> source) <$> parseSource (reportLog config) (compileHeaderDirectory config) packageRoot versions (appendIncludeDirs headerDirs file)

-- | The place of the quote library for a component with these direct
-- dependencies and this closure.
quoteLibraryOf :: [PackageSlot] -> [PackageSlot] -> QuoteLibrary
quoteLibraryOf direct closure
  | any isQuoteLibrary direct = QuoteLibraryVisible
  | below : _ <- filter isQuoteLibrary closure = QuoteLibraryBelow below
  | otherwise = QuoteLibraryAbsent
  where
    isQuoteLibrary below = unPackageName (planName (slotPlan below)) == "aihc-internal"
