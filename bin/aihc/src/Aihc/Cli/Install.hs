{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE PatternSynonyms #-}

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
    externalResolvedFacts,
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
    sourceLocalDependencyNames,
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

import Aihc.Parser (ParserWarning (..))
import Aihc.Parser.Token qualified as Token
import Aihc.Parser.Instances.Data ()
import Aihc.Cabal (HookedBuildInfo (..), parseHookedBuildInfo, parseValue)
import Aihc.Cabal qualified as Cabal
import Aihc.Cbor (decodeCbor)
import Aihc.Capi (moduleCapiWrappers, parseDependencyFile, renderCapiStub)
import Aihc.Cli.DocArtifact (docArtifactName, encodeModuleDocs, readModuleDocs)
import Aihc.Doc.Table (ModuleDocs, moduleDocs)
import Aihc.Cli.ArtifactCache (compilerBuildIdentity, hashChunks, locateTool, sourceFilesHash, toolchainIdentity)
import Aihc.Cli.Backend (compileGrinToFor, compileLirObject, lirModuleDefinesCode, lowerTargetFor, nativeSourceExtension, nativeSourceIsLir)
import Aihc.Cli.BuildCache (BuildCache, CacheFile (..), CacheSettings, cacheKey, fetchStorePackage, finishBuild, lookupEntries, openBuildCache, publishEntry, recordHit, recordMiss, remoteStorePackages, restoreEntry, uploadStorePackage)
import Aihc.Cli.BuildStamp
  ( BackendStamp (..),
    FileDigests,
    FileStamp (..),
    ModuleDigests (..),
    TypeDigests (..),
    VisibleFacts,
    visibleDigests,
    visibleFact,
    PackageDigests (..),
    ResolveStamp (..),
    StampBase (..),
    StampRoots,
    UnitStamp (..),
    UsedPackages,
    bytesDigest,
    fileOfUsedPackage,
    filesMatchStamps,
    knownFileDigest,
    newFileDigests,
    newStampRoots,
    packageDigestsPath,
    readStamp,
    saveFileDigests,
    stampExternalFiles,
    stampFiles,
    stampedPath,
    storeEntryName,
    usedPackages,
    writeRecord,
    writeStamp,
  )
import Aihc.Cli.BuiltinTool (Hsc2hsLocator, defaultHsc2hsLocator)
import Aihc.Cli.CapiStub (CapiStubOptions (..), capiStubArguments, noCapiStubOptions)
import Aihc.Cli.CompilerHeaders (cabalPlatformForTarget, compilerHeaderIdentity, ensureCompilerHeaders, hostPlatformMacros)
import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.InterfaceReach (InterfacePartIndex, UnitReach (..), indexFileDigest, interfaceDigests, interfacePartIndex, reachDigest, reachedFactsDigest, recordReach)
import Aihc.Cli.InterfaceTyCons (classInfoTyCons, dataTypeInfoTyCons, interfaceNonTermRootTyCons, interfaceTermTyCons, tyConInfoTyCons, typeSchemeTyCons, typeTyCons)
import Aihc.Cli.LiveHeap (measureLiveHeap, renderLiveHeap)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    ModuleFacts (..),
    ModuleProvider,
    ModuleReach (..),
    PackageLocator,
    PackageSource (..),
    ProviderCache,
    ResolvedModuleFacts (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    interfaceInstanceProviders,
    moduleNameDirectory,
    moduleReach,
    newModuleProvider,
    newProviderCache,
    providerCacheForGraph,
    providerInstanceFacts,
    providerInterfacePaths,
    providerModuleOrigin,
    providerOriginInterfacePath,
    providerPackageRoots,
    providerPackageRoot,
    providerPackagesOf,
    providerModuleNames,
    providerInterfaceParts,
    providerReadInterface,
    providerResolved,
    providerTyped,
    providerTypedDigests,
    reachModules,
    privateTypeArtifactName,
    readPrivateTypeArtifactFile,
  )
import Aihc.Cli.OptimizationPlan (OptimizationPlan (..), optimizationPlan)
import Aihc.Cli.Options (InstallOptions (..), PlanOptions (..))
import Aihc.Cli.PackageManifest (PackageManifest (..), packageArtifactFormatVersion, packageManifestPath, readPackageManifest, writePackageManifest)
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..), progressTaskObserver, quietProgress, renderProgressItem, withProgress)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact, encodeResolveArtifactParts)
import Aihc.Cli.StageReport
  ( Stage (..),
    UnitClock,
    UnitTimes,
    addNativeStepTimes,
    addPassTimes,
    addStageTime,
    markStageReused,
    newUnitClock,
    readUnitTimes,
    renderStageReport,
    stageClockNSec,
    timeStage,
  )
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Cli.TaskGraph
  ( Task (..),
    TaskGraph,
    TaskId (..),
    TaskKind (..),
    addTasks,
    allocateTaskIds,
    renderDuration,
    renderTaskTimeline,
    runTaskGraphWithSlots,
  )
import Aihc.Cli.WorkerSlots (WorkerSlots, newWorkerSlots, withWorkerSlot, workerSlotCount)
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningAction (..), WarningFile (..), WarningOptions, defaultWarningOptions, reportAction, sourceImportWarnings)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact, encodeTypeArtifactParts)
import Aihc.Fc (DesugarConfig (..), FcDesugarResult (..))
import Aihc.Fc qualified as Fc
import Aihc.Fc.Coverage qualified as Coverage
import Aihc.Grin qualified as Grin
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Cpp (cabalMacrosHeader)
import Aihc.Hackage.FileLock (withFileLock)
import Aihc.Hackage.Package (Arch, OS, PackageName, Version, buildArch, buildOS, mkPackageName, packageNameOf, parsePackageIdentifier, parseVersionString, showVersion, unFlagAssignment, unFlagName, unPackageName, versionToList)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Hackage.Preprocessor (Preprocessor (..), SourceFilter (..), c2hsImports, moduleIgnoreAsserts, moduleWarningOptions, preprocessorEnvironmentVariable, preprocessorToolName, sourceFilter)
import Aihc.Hackage.Source (HackageSource)
import Aihc.Hackage.Unlit (LayoutChecks (..))
import Aihc.Lir.Lower qualified as Lower
import Aihc.Lir.Resolve qualified as Lir
import Aihc.Llvm.Lir qualified as Llvm
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), WasmSysroot (..), backendArchiver, backendCompiler, cxxStandardLibraryArguments, defaultOptimizationLevel, filePrefixMapArguments, handwrittenCArguments, handwrittenCOverrideArguments, hostNativeTarget, llvmLto, llvmLtoArguments, nativeTargetHasFrameworks, nativeTargetStoreDirectory, optimizationArgument, renderOptimizationLevel, wasmSysroot, wasmSysrootArchives)
import Aihc.Native.Emit (ModuleParts, NativeStep, largeModuleParts, nativeStepName, newNativeSteps, readNativeSteps)
import Aihc.PackagePlan
  ( BuildTool (..),
    DependencyVersions,
    LockMode (..),
    PackagePlan (..),
    PlanOrigin (..),
    PlanRequest (..),
    PlanRoot (..),
    PlannedPackages (..),
    ToolPlan (..),
    aihcRtsProvider,
    canonicalPackageName,
    coreProviderSourcePath,
    dependencyVersionsFromManifests,
    lookupCoreProvider,
    parseConstraint,
    parseSourcePackageDescriptionAt,
    planBuildContext,
    packagePatchesPath,
    planPackages,
    solvePackages,
    sourceTreeDigest,
  )
import Aihc.PackagePlan.Diagnostic (Diagnostic, DiagnosticSourceMap, isCppWarning, renderHumanDiagnostic)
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
    ProjectSelection,
    parseProjectTarget,
    projectPackageAt,
    resolveProjectTarget,
    selectProject,
    withProject,
  )
import Aihc.PackagePlan.Solver (Solution)
import Aihc.PackagePlan.Source (ParsedInterfaceFile (..), bootFileInfo, moduleDepsDigest, interfaceParserConfig, parseInterfaceBytes, parseInterfaceSource)
import Aihc.Parser.Syntax
  ( Extension (ImplicitPrelude),
    ImportDecl (..),
    Module,
    moduleName,
  )
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Prim.Wiring (builtinFunctionModules, primDerivingReferences, primTcConfig, primTcWiring)
import Aihc.Resolve
  ( Builtins,
    Entity (..),
    GlobalName (..),
    Located (..),
    ModuleExports,
    ModuleKey (..),
    ModuleSource,
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    PreparedUnit,
    ResolutionNamespace (..),
    ResolveError (..),
    ResolveWarning (..),
    ResolveFailure (..),
    ResolvedModule (..),
    ResolvedUnit,
    SourceImport (..),
    SourceImportUse (..),
    SourceLocation (..),
    builtins,
    exportedTerms,
    exportedTypes,
    lookupModuleExport,
    moduleExportKeys,
    moduleExportsFromList,
    modulesExporting,
    moduleExportsWithOrigins,
    moduleTopLevelName,
    mkModuleSource,
    modulesInPackage,
    noModuleSource,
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
  ( CompleteSet (..),
    ClassInfo (..),
    termKeysNamed,
    DataConFieldInfo (..),
    DataConInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    DerivingReference (..),
    InstanceInfo (..),
    MergeCheck (..),
    ModuleOrigin,
    TcDiagnostic (..),
    TcErrorKind (..),
    TcConfig (tcConfigCoverage),
    TcInterface (..),
    TcKinds,
    TcSeverity (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    derivingReferenceList,
    emptyTcInterface,
    factEnvFromModules,
    factEnvInterface,
    factEnvWithBoots,
    mergeTcInterfaces,
    mkTcKinds,
    partitionTcInterfaceByModule,
    renderFunDepNames,
    renderPred,
    renderTcType,
    tcInterfaceInstanceFacts,
    tcInterfaceWithoutInstanceFacts,
    tcModuleBindings,
    tcModuleLocatedDiagnostics,
    tyConKey,
    typecheckImportedBoots,
    typecheckModuleSccWithFacts,
    typecheckModuleSccWithInterface,
  )
import Aihc.Tc.Share (PublishedInterface (..), publishTcInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Tc.Types (TyCon, kindsCharTyCon, kindsNaturalTyCon, kindsSymbolTyCon, tyConModuleName, tyConName, tyConNamespace, tyConPackageId)
import Aihc.Th.Flatten (FlatScope (..), flattenModule, renderFlatModule)
import Aihc.Th.Flatten qualified as Flatten
import Aihc.Th.Prepare (PreparedSplices (..), prepareSplices, resolveUnitQuotes)
import Aihc.Th.Quote (moduleHasQuote, quoteImports, quoteLibraryModules, quotedModuleNames)
import Aihc.Th.Reify (exportedFixity)
import Aihc.Th.Request (ForeignSourceLanguage (..))
import Aihc.Th.Run (foreignFilesFromTree, foreignFilesTree)
import Aihc.Th.Splices (PackageFile (..), RunSplice, SpliceRequest (..), expandSplices, moduleHasTypedSplice, moduleSplices, spliceForeignPath, spliceNameLookup, spliceResultsPath)
import Aihc.Th.Wire (decodeTree, encodeTree)
import Aihc.Th.Walk (gmapQ)
import Aihc.Util.Occurrences qualified as Occurrences
import Aihc.Wasm.Lir qualified as Wasm
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (async, mapConcurrently, wait)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, tryTakeMVar, withMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TMVar, TVar, atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTMVar, readTVar, takeTMVar, tryReadTMVar, tryTakeTMVar, writeTVar)
import Control.DeepSeq (NFData (..), force)
import Control.Exception (ErrorCall (..), Handler (..), SomeAsyncException, SomeException, bracket_, catches, evaluate, finally, fromException, throwIO, try, tryJust)
import Control.Monad (filterM, foldM, forM, forM_, join, unless, void, when, zipWithM)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Char (digitToInt, isAlpha, isDigit, isUpper)
import Data.Data (Data)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Either (fromRight)
import Data.List (dropWhileEnd, find, foldl', intercalate, isPrefixOf, isSuffixOf, nub, nubBy, partition, sortOn, stripPrefix)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Foreign qualified as Text.Foreign
import Data.Text.IO qualified as TIO
import Data.Typeable (eqT, (:~:) (Refl))
import Data.Word (Word64)
import GHC.Generics (Generic)
import GHC.IO.Exception (IOException (..))
import GHC.Profiling.Eras (getUserEra, incrementUserEra)
import Numeric.Natural (Natural)
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import System.Directory (XdgDirectory (XdgCache), canonicalizePath, copyFile, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, findExecutablesInDirectories, getFileSize, getXdgDirectory, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, replaceExtension, dropTrailingPathSeparator, isAbsolute, isPathSeparator, isRelative, makeRelative, normalise, pathSeparator, searchPathSeparator, splitDirectories, takeDirectory, takeExtension, takeFileName, (<.>), (</>))
import System.IO (hClose, openBinaryTempFile, stderr, stdout)
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Process (CreateProcess (cwd, env), proc, readCreateProcess, readCreateProcessWithExitCode)

data InstallResult = InstallResult
  { -- | The package directory: in the store for an immutable package, in
    -- the build directory for a local one.
    installStorePath :: !FilePath,
    installWrittenModules :: ![Text],
    installReusedModules :: ![Text]
  }
  deriving (Eq, Show, Generic)

instance NFData InstallResult

data SourceModule = SourceModule
  { sourceModulePath :: !FilePath,
    -- | The name of the module's file in spans, relative to the package
    -- root. It does not depend on the directory of the package.
    sourceModuleFileName :: !FilePath,
    sourceModuleSize :: !Int,
    -- | The time of the parse task of the module, for the stage report.
    -- The parse of the declarations is later, in the resolve task.
    sourceModuleParseNs :: !Word64,
    -- | The size of the text after CPP, in bytes. A module that includes
    -- other source files with CPP has more text than its file.
    sourceModuleTextSize :: !Int,
    -- | The number of lexer tokens of the text after CPP, for the stage
    -- report. The layout tokens are not in the count. The parse task
    -- counts the tokens only for @--timing-report@. Otherwise, the count
    -- is 0.
    sourceModuleTokens :: !Int,
    -- | A digest of everything the parse of this module depended on: its
    -- bytes, the cabal settings that shaped it, and, for a module that runs
    -- CPP, the headers it included and the dependency versions its
    -- @MIN_VERSION_*@ macros reported.
    sourceModuleHash :: !Text,
    -- | Take the tree of the module. The parser suspends the declarations
    -- of a module, and the parse task reads only the header fields below.
    -- Thus, the first call of this action does the parse of the
    -- declarations. A graph parses all of its modules long before it
    -- resolves most of them, and the trees of all the modules of a large
    -- graph do not fit in a small heap. The resolve task of the unit calls
    -- this once, so the tree lives only from the resolve of the unit to
    -- its type check. A second call parses the source again. The second
    -- value finds the locations of the spans of the tree.
    sourceModuleLoad :: !(IO (Module, ModuleSource)),
    sourceModuleName :: !Text,
    -- | The directory of the module's artifacts, relative to the package.
    sourceModuleDirectory :: !FilePath,
    -- | The package qualifier and name of each import.
    sourceModuleImports :: ![(Maybe Text, Text)],
    -- | The names of the modules that the module imports with a SOURCE
    -- pragma.
    sourceModuleSourceImports :: ![Text],
    -- | The @.hs-boot@ file of the module, if it has one.
    sourceModuleBoot :: !(Maybe SourceBoot),
    -- | The boot files of the modules of the package that the module
    -- imports with a SOURCE pragma, also through the SOURCE imports of
    -- these boot files. 'attachImportedBoots' sets them when it sees all
    -- the modules of the package.
    sourceModuleImportedBoots :: ![SourceBoot],
    sourceModuleExtensions :: ![Extension],
    -- | The choice of the module about assertions, from the @ghc-options@
    -- of its component and from its own @OPTIONS_GHC@ pragmas. With
    -- 'Nothing', the optimization level decides. See 'ignoresAsserts'.
    sourceModuleIgnoreAsserts :: !(Maybe Bool),
    -- | The options for warnings from the @OPTIONS_GHC@ pragmas of the
    -- module.
    sourceModuleWarningOptions :: ![Text],
    -- | The parse diagnostics of the module and of its boot file.
    sourceModuleParseDiagnostics :: [Diagnostic],
    -- | The warnings of the parser for the module with their locations, in
    -- source order.
    sourceModuleParserWarnings :: [(Maybe SourceLocation, ParserWarning)],
    -- | The documentation table of the module from its tree. The
    -- function reads the documentation comments from the text of the
    -- module. That text and the tree of 'sourceModuleLoad' are from the
    -- same parse.
    sourceModuleDocs :: !(ModuleSource -> Module -> ModuleDocs),
    -- | The request that runs the splices of the module, with no imports,
    -- pragmas, or splices yet. The resolve task of the unit adds them and
    -- runs the splices. A module with no splice to run has 'Nothing'.
    sourceModuleSpliceRequest :: !(Maybe SpliceRequest)
  }

-- | The @.hs-boot@ file of a module. A module that imports the module with
-- a SOURCE pragma sees only the names, the fixities, and the facts of the
-- boot file. As in GHC, the SOURCE import is not an edge of the module
-- graph, thus the unit of the importer can come before the unit of the
-- real module. The unit of the importer calculates the scope and the facts
-- of the boot file, thus the unit depends on the imports and on the bytes
-- of the boot file.
data SourceBoot = SourceBoot
  { -- | The name of the real module of the boot file.
    sourceBootModuleName :: !Text,
    -- | The name of the boot file in spans, relative to the package root.
    sourceBootFileName :: !FilePath,
    -- | A digest of everything the parse of the boot file depended on.
    sourceBootHash :: !Text,
    -- | The package qualifier and name of each import of the boot file,
    -- and the implicit Prelude import.
    sourceBootImports :: ![(Maybe Text, Text)],
    -- | The names of the modules that the boot file imports with a SOURCE
    -- pragma.
    sourceBootSourceImports :: ![Text],
    sourceBootExtensions :: ![Extension],
    -- | Parse the boot file again.
    sourceBootLoad :: !(IO (Module, ModuleSource))
  }

data InstalledPackage = InstalledPackage
  { installedResult :: !InstallResult,
    installedName :: !Text,
    installedVersion :: !Text,
    -- | The name of the package directory: @NAME-VERSION-FINGERPRINT@ in the
    -- store and @NAME-VERSION@ in a build directory.
    installedIdentity :: !Text,
    -- | Whether the package lives in the store. A store package depends on
    -- store packages only.
    installedImmutable :: !Bool,
    installedManifest :: !PackageManifest
  }
  deriving (Generic)

instance NFData InstalledPackage

-- | A fact of each module of several packages, by module name and then by
-- package. Two packages can each hold a module of one name, as @filepath@
-- and @os-string@ both hold @System.OsString.Internal.Types@, so a map by
-- module name alone would keep the fact of one package only.
type ByModule value = MonoidMap Text (Map.Map Package value)

byModuleFromList :: [(ModuleKey, value)] -> ByModule value
byModuleFromList entries =
  MonoidMap.fromList
    [(name, Map.singleton package value) | (ModuleKey package name, value) <- entries]

-- | The facts of the modules of one package.
ownModules :: Package -> Map.Map Text value -> ByModule value
ownModules package = MonoidMap.fromMapWith (Map.singleton package)

-- | Left-biased, as 'Map.union' is: where two maps hold a fact for the same
-- module of the same package, the left one wins.
byModuleUnions :: [ByModule value] -> ByModule value
byModuleUnions = mconcat

-- | The fact of the module of that name in each package that holds one.
byModuleLookupName :: Text -> ByModule value -> [(Package, value)]
byModuleLookupName name = Map.toList . MonoidMap.get name

-- | The stamp inputs of a unit for the digests of the modules it imports
-- from outside itself, one for each package that holds such a module.
dependencyInputs :: Text -> Package -> [Text] -> [(Maybe Text, Text)] -> ByModule Text -> [(Text, Text)]
dependencyInputs label own unitNames dependencies digests =
  nub
    [ (label <> packageIdText (packageId package) <> ":" <> name, digest)
    | dependency@(_, name) <- dependencies,
      (package, digest) <- byModuleLookupName name digests,
      importSelects own unitNames dependency package
    ]

data ModuleOutputPaths = ModuleOutputPaths
  { outputFcPath :: !FilePath,
    -- | The optimization remarks of the passes of the module, with
    -- @--remarks@.
    outputRemarksPath :: !FilePath,
    -- | The optimizer interface of the module: what the modules below it
    -- read when each module is optimized on its own.
    outputInterfacePath :: !FilePath,
    -- | The digests of the parts of the interface, see
    -- "Aihc.Cli.InterfaceReach". Only a local package has this file.
    outputInterfaceDigestsPath :: !FilePath,
    outputGrinPath :: !FilePath,
    outputCpsGrinPath :: !FilePath,
    outputGcGrinPath :: !FilePath,
    -- | The Lir text of the module. On a target whose object the backend
    -- writes itself this is also the native source of the module.
    outputLirPath :: !FilePath,
    outputNativePath :: !FilePath,
    outputObjectPath :: !FilePath,
    -- | The C wrappers of the module's @capi@ imports, the object they
    -- compile to, and the headers that compile read.
    outputCapiSourcePath :: !FilePath,
    outputCapiObjectPath :: !FilePath,
    outputCapiDependencyPath :: !FilePath,
    -- | The @.mix@ file of the module, with @--coverage@. All modules of a
    -- component share one directory, so the @hpc@ tool finds them with
    -- one @--hpcdir@.
    outputMixPath :: !FilePath
  }

data FcModule = FcModule
  { fcModuleName :: !Text,
    -- | The module that the passes of a per-module plan make new
    -- top-level values in. The merged program of a whole-program plan has
    -- no home module.
    fcModuleHome :: !Fc.Home,
    fcProgram :: !Fc.Program
  }

instance NFData FcModule where
  rnf (FcModule name home program) = rnf name `seq` rnf home `seq` rnf program

-- | What the type-check task of a unit checks: the modules as the resolve
-- task resolved them, or the parsed modules when the resolve artifacts were
-- reused and the unit has to be resolved again before it can be checked. A
-- unit whose resolution failed is not checked.
data TypeInput
  = TypeInputResolved ResolvedUnit
  | TypeInputUnresolved ResolveFailure
  | -- | The boot files that the unit imports, and the modules of the unit.
    TypeInputParsed [ModuleUnit] [ModuleUnit]
  | -- | The boot files that the unit imports, and an action that parses
    -- the modules of the unit, runs their splices, and gives the modules.
    -- The resolve artifacts of the unit were reused. The type-check task
    -- runs the action only when it cannot reuse the type artifacts of the
    -- unit.
    TypeInputDeferred [ModuleUnit] (IO [ModuleUnit])

-- | The System FC of a unit, as the backend task takes it from the
-- type-check task. The Haskell AST is gone by the time this exists.
data PendingBackend = PendingBackend
  { -- | The stamp the backend writes once the objects of the unit exist.
    pendingStamp :: !(Maybe PendingStamp),
    pendingFcModules :: ![FcModule],
    -- | The rendered C wrappers of each module's @capi@ imports, by module
    -- name; 'Nothing' for a module without any.
    pendingCapiStubs :: ![(Text, Maybe Text)]
  }

newtype UnitId = UnitId Int
  deriving (Eq, Ord, Show, Generic)

instance NFData UnitId

data SourceUnit = SourceUnit
  { sourceUnitId :: !UnitId,
    sourceUnitOrder :: !Int,
    sourceUnitSources :: ![SourceModule],
    sourceUnitDependencies :: ![UnitId],
    -- | The identities of all the units below the unit, also through other
    -- units. A unit reads the artifacts of a module of its package only
    -- when the unit of the module is below it. A module that the unit
    -- imports with a SOURCE pragma can be in a unit above it.
    sourceUnitBelow :: !IntSet.IntSet
  }

data ResolveUnitResult = ResolveUnitResult
  { -- | The exports of the modules of the unit. The field is lazy: a
    -- unit that reused its resolve artifacts decodes them only when a
    -- unit above it compiles.
    resolveUnitExports :: ModuleExports,
    resolveUnitScopeHashes :: !(ByModule Text),
    -- | The digest of the code of the unit and of each module below it, for
    -- 'resolvedModuleCodeDigest'.
    resolveUnitCodeDigest :: !Text,
    -- | The stamp inputs of a unit with a splice for what its splices run
    -- and read: the digest of the code of the modules below the unit, and
    -- the files that the splices gave to @addDependentFile@. The type of a
    -- function does not show a change of its body. The list is empty for a
    -- unit without a splice.
    resolveUnitSpliceInputs :: ![(Text, Text)],
    -- | The parse diagnostics of the modules of the unit. A unit that
    -- reused its resolve artifacts did not parse its declarations, and
    -- its stamp shows that the parse has no diagnostics.
    resolveUnitParseDiagnostics :: ![Diagnostic],
    resolveUnitErrors :: ![Located ResolveError],
    resolveUnitSuccess :: !Bool,
    -- | A module of this unit or below it has splices that did not run,
    -- because a module below them has an error.
    resolveUnitSplicesMissing :: !Bool
  }

data TypeUnitResult = TypeUnitResult
  { -- | The digests of the facts of the unit and of each unit below it. A
    -- unit that imports this unit adds them to its own table.
    typeUnitVisible :: !VisibleFacts,
    -- | The digests of that table, as a consumer of a module of the unit
    -- records them. The field is lazy, because not each build needs it.
    typeUnitDigests :: TypeDigests,
    -- | The facts of the unit. A unit that reused its artifacts reads them
    -- only when a unit above checks its modules, one time. The digests
    -- above are sufficient for the stamp check of a unit above.
    typeUnitFacts :: IO UnitFacts,
    typeUnitDiagnostics :: ![Located TcDiagnostic],
    -- | The warnings of the unit, for a unit of a local package. A unit
    -- that is reused gives the warnings of its warning file.
    typeUnitWarnings :: ![Warning],
    -- | The SOURCE imports of the unit. The report of the package compares
    -- them with the exports of their real modules.
    typeUnitSourceImports :: ![StoredSourceImport],
    typeUnitWritten :: !(Set.Set Text),
    typeUnitReused :: !(Set.Set Text),
    typeUnitSuccess :: !Bool,
    -- | Whether the unit and each unit below it keep the artifacts of an
    -- earlier build. Then their optimizer interfaces do not change in
    -- this build. Otherwise, a desugar task can still write a new
    -- interface after the type check of the unit ended.
    typeUnitSettled :: !Bool
  }

-- | How the type check of a unit starts, and where its result goes.
data UnitCheck
  = -- | Reuse the artifacts of the unit, or check it. The units above get
    -- the result.
    UnitCheckFirst
  | -- | Check a unit whose type artifacts agree with the stamp, but whose
    -- objects hold a part of an optimizer interface that changed. The
    -- units above already have its type result from the stamp. They can
    -- read its type artifacts now, so the check does not write them. The
    -- variable gets the desugar step.
    UnitCheckAgain !UnitStamp !(IORef (IO (Maybe PendingBackend)))

-- | The type facts of a unit, as the units above it take them.
data UnitFacts = UnitFacts
  { -- | The facts that each module of the unit declares.
    unitFactsTypes :: !(ByModule TcInterface),
    -- | Each module of the unit with the facts that it can refer to.
    unitFactsReach :: !(ByModule ModuleReach),
    unitFactsOwnInstanceInterface :: !TcInterface,
    -- | The instance facts of the unit and of the units below it. A unit
    -- that reused its artifacts does not have them: a merge for each such
    -- unit is quadratic in the number of units. See
    -- 'importedInstanceFacts'.
    unitFactsInstanceInterface :: !(Maybe TcInterface),
    -- | The modules whose instances the unit sees, as a consumer in the
    -- same graph takes them.
    unitFactsInstanceProviders :: !(Set.Set InstanceProvider),
    -- | The facts of the boot files that the unit and the units below it
    -- saw, by the module of their origin, without the modules of the unit.
    -- A unit above sees them: the facts that it imports can refer to a
    -- module that it sees only through a boot file. The field is lazy,
    -- because a unit that reused its artifacts checks its boot files only
    -- when a unit above needs the facts.
    unitFactsBootFacts :: Map.Map ModuleOrigin TcInterface
  }

-- | A unit stamp whose artifact files are not all written yet.
data PendingStamp = PendingStamp
  { pendingStampPath :: !FilePath,
    pendingStampInputs :: ![(Text, Text)],
    pendingStampTypes :: !TypeDigests,
    -- | The type artifacts and the facts artifact, relative to the package.
    pendingStampFrontendFiles :: ![FilePath]
  }

-- | The channels between the tasks of one unit. The results are read by
-- every dependent; the inputs are taken by the single task that consumes
-- them, so the parse tree, the resolved modules, and the System FC each die
-- as soon as the next phase has them.
data UnitRuntime = UnitRuntime
  { runtimeUnit :: !SourceUnit,
    runtimeResolveTask :: !TaskId,
    runtimeTypeTask :: !TaskId,
    runtimeBackendTask :: !TaskId,
    -- | The task that desugars the checked unit to System FC and writes
    -- its optimizer interface. It is not part of the type-check task, so
    -- the type checks of the units above can start before it ends.
    runtimeDesugarTask :: !TaskId,
    runtimeResolveResult :: !(TMVar ResolveUnitResult),
    runtimeTypeInput :: !(TMVar TypeInput),
    runtimeTypeResult :: !(TMVar TypeUnitResult),
    -- | The desugar step of the unit, which the desugar task takes. The
    -- outer action gives the step. The desugar tasks of the units below
    -- ended when it runs, so it can check their optimizer interfaces.
    runtimeDesugarInput :: !(TMVar (IO (IO (Maybe PendingBackend)))),
    runtimeBackendInput :: !(TMVar (Maybe PendingBackend)),
    -- | Whether the desugar task compiled a unit whose type artifacts are
    -- reused. The archive of the package must then follow its objects.
    runtimeCompiledAgain :: !(IORef Bool),
    -- | The time of each stage of the unit, for the stage report.
    runtimeClock :: !UnitClock
  }

data ModuleCompileConfig = ModuleCompileConfig
  { -- | See 'buildEnvironmentIdentity'. The field is lazy, because the
    -- identity is computed while the build plans.
    compileBuildIdentity :: String,
    compileKeepCore :: !Bool,
    compileKeepGrin :: !Bool,
    compileKeepLir :: !Bool,
    compileKeepNative :: !Bool,
    compileLint :: !Bool,
    -- | Check the index of every array primitive, as @--check-prim-bounds@
    -- asks. The checks are part of the generated code of a package.
    compileCheckPrimBounds :: !Bool,
    -- | Stop each module at System FC. @build@ merges the System FC of
    -- the whole program and compiles it once. @--lto@ sets this, and so
    -- does a level that optimizes.
    compileLto :: !Bool,
    -- | The System FC passes of the plan, in order. They run on each
    -- module, or on the merged program of a whole-program build.
    compilePasses :: ![Fc.Pass],
    -- | Run the heap points-to analysis of GRIN and its rewrites on each
    -- program that the backend lowers. Only a whole-program plan sets it.
    compileGrinPointsTo :: !Bool,
    -- | Write the optimizer interface of each module, and read the
    -- interfaces of the modules it imports. Only a plan that optimizes
    -- each module on its own sets it. See "Aihc.Fc.Interface".
    compileModuleInterfaces :: !Bool,
    -- | Count the heap objects that each unit allocates, as
    -- @--profile-allocations@ asks. Each unit has its own counters and
    -- registers them with the runtime itself.
    compileProfileAllocations :: !Bool,
    -- | Give each unit late cost centres, as @--profile@ asks. Each unit
    -- holds its own descriptors, and the entry starts the profiler.
    compileProfile :: !Bool,
    -- | Count the entries of each function of each unit, as @--ticky@ asks.
    -- Each unit has its own counter table and registers it with the
    -- runtime itself.
    compileTicky :: !Bool,
    -- | Put tick boxes in each module, and write the @.mix@ file of each
    -- module, as @--coverage@ asks. Only the programs and the local packages
    -- get the boxes. Their modules get no System FC passes, so no pass
    -- copies a box into a different module. See "Aihc.Fc.Coverage".
    compileCoverage :: !Bool,
    -- | Count the control-flow edges of each local package, as @aihc fuzz@
    -- asks. The Hackage packages and the core libraries get no counters.
    -- 'slotConfig' selects the packages. See 'Lower.lowerFuzz'.
    compileFuzz :: !Bool,
    -- | Give each private function a named symbol in the objects, as
    -- @--debug-symbols@ asks.
    compileDebugSymbols :: !Bool,
    -- | Give each unit a table of the source of each of its info tables,
    -- as @--info-table-map@ asks. Only the programs and the local packages
    -- get the tables. See 'slotConfig'.
    compileInfoTableMap :: !Bool,
    compileNoCode :: !Bool,
    -- | Write the source text of each module of the package after its
    -- preprocessors and its splices to this directory, as @aihc flatten@
    -- asks. Only the package that the user named writes it.
    compileFlatRoot :: !(Maybe FilePath),
    -- | Write a flat module also when no module exports a name of a splice.
    -- See 'Flatten.flatAllowHidden'.
    compileFlatHidden :: !Bool,
    -- | The level Clang receives for C sources and LLVM output.
    compileOptimization :: !OptimizationLevel,
    compileTarget :: !NativeTarget,
    -- | The code model of the WebAssembly modules of a package the user
    -- named. A dependency always has the static model. The other targets
    -- do not read it.
    compileCodeModel :: !Wasm.CodeModel,
    -- | Where the headers of the target are, for the C compiles of a
    -- package: its @c-sources@, the wrappers of its @capi@ imports and
    -- @hsc2hs@.
    compileHeaderDirectory :: !FilePath,
    -- | Finds hsc2hs when a package needs it, as @--hsc2hs@ asks. The
    -- builds of one command share one locator, so that hsc2hs is found
    -- and downloaded one time. See "Aihc.Cli.BuiltinTool".
    compileHsc2hs :: Hsc2hsLocator,
    -- | Whether the plan of the build patches Hackage releases. The builds
    -- of the splices do the same, so that they use the same packages.
    compilePackagePatches :: !Bool,
    compileVerbose :: String -> IO (),
    -- | Where the timing lines of @--print-timings@ go. Nothing when the
    -- build prints no timings: then no step is forced only to time it.
    compilePrintTimings :: !(Maybe (String -> IO ())),
    -- | Write the stage report of the graph to this file when the graph
    -- ends. See "Aihc.Cli.StageReport".
    compileTimingReport :: !(Maybe FilePath),
    -- | The settings of the shared build cache. Nothing reads them from the
    -- configuration file and the environment.
    compileCacheSettings :: !(Maybe CacheSettings),
    compileUseColor :: !Bool,
    -- | The warning flags of the command line. The report of a package
    -- applies them to the stored warnings. They are not a part of a key
    -- or of a stamp, so a change of the flags compiles no module again.
    compileWarningOptions :: !WarningOptions,
    -- | Where the progress of the build goes.
    compileProgress :: !ProgressReporter,
    -- | Receives the source file of each module that the build compiles,
    -- and the output of each phase of the backend. A tool that shows the
    -- output of each phase, such as @aihc-dev explore@, sets it. The build
    -- gives the values only and does no other work for it.
    compileObserver :: !(Maybe (CompileObservation -> IO ())),
    -- | Whether the System FC passes make optimization remarks, and the
    -- build writes them beside the artifacts of each unit. The remarks do
    -- not change the program. See "Aihc.Fc.Remark".
    compileRemarks :: !Bool,
    -- | Prepares the splices of a module, and gives a function that runs
    -- one splice, to the action. The action runs the splices in source
    -- order and gives the module with their results. It gets the
    -- configuration of the build that runs the splices. "Aihc.Cli.Splice"
    -- supplies it. Without it, the build does not run splices.
    compileSplices :: !(Maybe (ModuleCompileConfig -> SpliceRequest -> (RunSplice -> IO (Module, [Int])) -> IO (Module, [Int]))),
    -- | The packages whose splices run in a native program with no
    -- sandbox (@--unsafe-disable-th-sandbox@). A package without a version
    -- names each version.
    compileNativeSplicePackages :: ![(PackageName, Maybe Version)],
    -- | The splices of each package run in a native program with no
    -- sandbox (@--th-sandboxing=off-by-default@). "Aihc.Cli.Splice" sets
    -- it only if the host can run the code of the target.
    compileNativeSplicesByDefault :: !Bool,
    -- | The host can run the code of the target, so the default splices of
    -- the target run as native code. "Aihc.Cli.Splice" sets it. The store
    -- key marks only the splices that do not run in this default way.
    compileHostRunsTarget :: !Bool,
    -- | The splices of this package run with no sandbox. Such a splice can
    -- give a result that the sandbox does not allow, so the package gets a
    -- store key of its own. 'slotConfig' sets it from
    -- 'compileNativeSplicesByDefault' and 'compileNativeSplicePackages'.
    compileNativeSplices :: !Bool,
    -- | A module of this package can run a splice. A splice has the type
    -- @Q@ of @aihc-internal@, so the package must be @aihc-internal@ or
    -- have a package below it that uses @aihc-internal@. Only then the
    -- splice mode is a part of the keys of the package. 'slotConfig' sets
    -- it. Thus, @aihc-base@ gets the same store entry in each splice mode.
    compileCanRunSplices :: !Bool,
    -- | Store packages that an install around this one has finished but
    -- not published yet, by the name of their store entry. The install of
    -- a splice package runs inside the install of the module that has the
    -- splice, and that install publishes its store packages only at its
    -- end. With these packages, the inner install does not compile them
    -- again. "Aihc.Cli.Splice" sets it from 'spliceRequestStagedPackages'.
    compileStagedPackages :: !(Map.Map FilePath FilePath),
    -- | The name of a splice package and the package id of its original
    -- package. "Aihc.Cli.Splice" sets it for the build of a splice package.
    compileSpliceOrigin :: !(Maybe (Text, Text)),
    -- | The package id that the quotes of this package give to the names of
    -- the package. A splice package gives the id of its original package,
    -- because its modules are copies of the modules of that package.
    -- 'slotConfig' sets it from 'compileSpliceOrigin'.
    compileQuotePackageId :: !(Maybe Text),
    -- | The cache of the store facts for each install of this config. A
    -- long session, such as @aihc repl@, gives one cache to all of its
    -- installs, so each install does not decode the same facts again.
    -- Give a cache only when no store package changes between the
    -- installs. Without a cache, each install makes a new cache.
    compileProviderCache :: !(Maybe ProviderCache),
    -- | Builds the executable of a build tool for the build host, and gives
    -- its path. A package that has build tools runs its preprocessors with
    -- the directories of the tools first on the search path.
    -- "Aihc.Cli.BuildTool" supplies it. Without it, a package with a build
    -- tool does not build.
    compileBuildTool :: !(Maybe (InstallLocations -> ToolPlan -> IO FilePath))
  }

-- | What 'compileObserver' receives.
data CompileObservation
  = -- | A module of a package, and its source file.
    ObservedSource !Package !Text !FilePath
  | -- | The output of each phase for one module, or for the merged program
    -- of a whole-program build.
    ObservedPhases !PhaseOutput

-- | The output of each phase for one module, or for the merged program of a
-- whole-program build. The System FC is the optimized program that the
-- backend lowers. The GC-GRIN and the module settings are what the backend
-- lowers to Lir.
data PhaseOutput = PhaseOutput
  { -- | The package of the module. The merged program has no package.
    phasePackage :: !(Maybe Package),
    -- | The module name, or @program@ for the merged program.
    phaseModule :: !Text,
    phaseFc :: Fc.Program,
    phaseGrin :: Grin.GrinProgram,
    phaseCpsGrin :: Grin.GrinProgram,
    phaseGcGrin :: Grin.GcGrinProgram,
    phaseLirSettings :: !Lower.ModuleSettings
  }

-- | The module of @aihc-base@ that the generated entry module imports.
entryTopHandlerModule :: Text
entryTopHandlerModule = "GHC.TopHandler"

-- | The name of the module that the driver generates for the entry of an
-- executable.
entryModuleName :: Text
entryModuleName = "Aihc.Entry"

-- | The module gets tick boxes. The user did not write the generated
-- entry module, so it gets none.
coversModule :: ModuleCompileConfig -> Text -> Bool
coversModule config name = compileCoverage config && name /= entryModuleName

-- | The modules of a package of 'componentHiddenDependencies' that the
-- modules of a component see: the module that the generated entry module
-- imports, and the modules that the desugared syntax uses without an
-- import.
implicitModules :: Set.Set Text
implicitModules = Set.fromList (entryTopHandlerModule : builtinFunctionModules <> wiredInterfaceModules)

-- | An executable that the install graph compiles beside the packages of
-- the plan. Its modules are a package of their own, and its units start
-- when the units they import are ready.
data ExecutableComponent = ExecutableComponent
  { -- | The package of the modules. The entry archive of the target refers
    -- to the entry of the package whose identity is @exe@.
    componentPackage :: !Package,
    componentSourceRoot :: !FilePath,
    -- | Where the artifacts of the modules and the C objects are written.
    componentOutputRoot :: !FilePath,
    componentDependencies :: ![PackagePlan],
    -- | The packages of 'componentDependencies' that the stanza of the
    -- component does not name. The driver adds them for the entry
    -- module. The modules of the component see only the implicit modules
    -- of these packages. Thus a test suite that names @rerebase@ and not
    -- @base@ sees only the @Prelude@ of @rerebase@, as with Cabal.
    componentHiddenDependencies :: !(Set.Set PackageName),
    -- | What the progress names the executable.
    componentItem :: !ProgressItem,
    -- | Keep and report the warnings of the modules. This is set for an
    -- executable of a local package.
    componentWarnings :: !Bool,
    -- | The default RTS options of the executable, one option in each
    -- element. The runtime applies them before the options of the command line.
    componentRuntimeOptions :: ![Text],
    -- | The executables that the modules of the component run while they
    -- build. The source filter of a test suite, for example
    -- hspec-discover, is such a tool.
    componentBuildTools :: ![ToolPlan],
    -- | The source files and the C inputs of the executable, given every
    -- package below it as it builds.
    componentInputs :: [InstalledPackage] -> IO ([HackageCabal.FileInfo], HackageCabal.CCompileInfo),
    -- | The source file of a module that the component imports but does
    -- not list. See 'moduleBuildFindModule'.
    componentFindModule :: Text -> IO (Maybe HackageCabal.FileInfo)
  }

-- | An executable after the install graph: its objects, and the packages
-- it links, as they are published.
data CompiledExecutable = CompiledExecutable
  { compiledModuleNames :: ![Text],
    -- | The objects of the modules, and of their capi wrappers. A @--lto@
    -- build has wrapper objects only.
    compiledModuleObjects :: ![FilePath],
    -- | The objects of the C sources of the executable itself.
    compiledCObjects :: ![FilePath],
    compiledCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | Every package below the executable, each once.
    compiledPackages :: ![InstalledPackage],
    -- | The identity of the @aihc-prim@ package that the executable builds against.
    compiledPrimPackage :: !PackageId,
    -- | See 'componentRuntimeOptions'.
    compiledRuntimeOptions :: ![Text],
    -- | The directory of each build tool of the executable, after the
    -- tool is built. See 'componentBuildTools'.
    compiledToolDirectories :: ![FilePath]
  }

data CompiledPackageModules = CompiledPackageModules
  { compiledSources :: ![SourceModule],
    compiledWritten :: !(Set.Set Text),
    compiledReused :: !(Set.Set Text)
  }

data BackendPhaseTimings = BackendPhaseTimings
  { backendDesugarNs :: !Word64,
    -- | The time of the System FC optimizer. The optimized program is
    -- forced inside this timer, so that its work is not in the GRIN time
    -- or in the native time.
    backendOptimizeNs :: !Word64,
    backendGrinNs :: !Word64,
    backendNativeNs :: !Word64,
    backendOtherNs :: !Word64,
    -- | The time of each step of the native stage, a part of
    -- 'backendNativeNs'. It is empty when the build reports no timings.
    backendNativeSteps :: !(Map.Map NativeStep Word64)
  }

instance Semigroup BackendPhaseTimings where
  left <> right =
    BackendPhaseTimings
      { backendDesugarNs = backendDesugarNs left + backendDesugarNs right,
        backendOptimizeNs = backendOptimizeNs left + backendOptimizeNs right,
        backendGrinNs = backendGrinNs left + backendGrinNs right,
        backendNativeNs = backendNativeNs left + backendNativeNs right,
        backendOtherNs = backendOtherNs left + backendOtherNs right,
        backendNativeSteps = Map.unionWith (+) (backendNativeSteps left) (backendNativeSteps right)
      }

instance Monoid BackendPhaseTimings where
  mempty = BackendPhaseTimings 0 0 0 0 0 Map.empty

data PackageTaskContext = PackageTaskContext
  { taskModuleCompileConfig :: !ModuleCompileConfig,
    -- | 'frontendOptionsKey' and 'backendOptionsKey' of the config. They
    -- are lazy, and all units of the package share them.
    taskFrontendOptionsKey :: Text,
    taskBackendOptionsKey :: Text,
    taskStorePath :: !FilePath,
    taskResolvePackage :: !Package,
    taskPrimIdentity :: !PackageId,
    -- | The aliases of local modules that the modules of the package see.
    -- See 'packageLocalReexports'.
    taskLocalReexports :: !(Map.Map Text Text),
    -- | The version of each dependency package of the package.
    taskDependencyVersions :: !DependencyVersions,
    -- | Keep the warnings of each unit. This is set for a local package.
    taskWarnings :: !Bool,
    taskPackageRoot :: !FilePath,
    -- | The modules of the dependency packages. A unit reads the ones it
    -- imports from here.
    taskModuleProvider :: !ModuleProvider,
    taskCapiStubOptions :: !CapiStubOptions,
    -- | The roots of the paths in the stamps of the package.
    taskStampRoots :: !StampRoots,
    -- | The packages below the package, for the check of the optimizer
    -- interfaces that a stamp names.
    taskUsedPackages :: !UsedPackages,
    -- | The shared build cache of a local package. A store package has
    -- none: the store already shares it.
    taskBuildCache :: !(Maybe BuildCache),
    -- | How to write a large module in parts.
    taskModuleParts :: !ModuleParts,
    taskBackendPhaseTimings :: !(IORef BackendPhaseTimings),
    -- | The splices of one module of the graph run while the task holds
    -- this lock. See 'sharedSpliceLock'.
    taskSpliceLock :: !(MVar ()),
    -- | See 'sharedFinishedStaged'.
    taskFinishedStaged :: !(IORef (Map.Map FilePath FilePath)),
    -- | See 'sharedSpliceOnce'.
    taskSpliceOnce :: !(FilePath -> IO FilePath -> IO FilePath),
    -- | The unit of each module of the package.
    taskModuleUnits :: !(Map.Map Text UnitId)
  }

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
  plan <- planInstall reporter options
  installPlanned reporter options adjust plan

-- | Solve the plan of an install. 'installPlanned' then installs the root
-- of the plan. A caller that installs the same package many times with the
-- same dependencies, such as the repl, can solve the plan one time.
planInstall :: ProgressReporter -> InstallOptions -> IO PackagePlan
planInstall reporter options = do
  when (installPositionIndependent options && installTarget options /= Wasm32Wasip3) $
    ioError (userError "--position-independent requires the wasm32-wasip3 target")
  let report = progressReport reporter
      verbose message = when (installVerbose options) (report (ProgressLog message))
  -- The Hackage messages go through the reporter. A direct write to the
  -- handle moves the cursor under the live frame, and the next frame then
  -- erases the wrong lines.
  hackageSource <- defaultHackageSource (planOffline (installPlanOptions options)) (report . ProgressLog)
  TargetRoot root origin lockDirectory components project <- installTargetRoot (planProject (installPlanOptions options)) (installPackageTarget options)
  unless (null components) $
    ioError (userError (installPackageTarget options <> " names an executable or a test suite, and install builds the library of a package. Use build for an executable and test for a test suite"))
  request <- planRequestFor hackageSource (installPlanOptions options) (cabalPlatformForTarget (installTarget options)) project (maybe [] pure (installWorkspace options)) lockDirectory verbose
  planned <- planPackagesChecked (planKeepIncompatible (installPlanOptions options)) reporter request {requestRoots = [root]}
  plan <- case plannedRoots planned of
    [rootPlan] -> pure rootPlan
    _ -> ioError (userError "The plan has no root")
  -- The plan finds the package being installed by its name, which marks
  -- it local. What the user asked for decides instead: a directory is local,
  -- a Hackage release is not.
  pure plan {planOrigin = origin}

-- | Install the root of a plan from 'planInstall'.
installPlanned :: ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> IO InstallResult
installPlanned reporter options adjust plan = do
  (config, locations) <- plannedConfig reporter options adjust plan
  installedResult <$> installPackagePlan config locations plan

-- | The compile config and the locations of an install of a plan.
plannedConfig :: ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> IO (ModuleCompileConfig, InstallLocations)
plannedConfig reporter options adjust plan = do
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
  levelConfig <- newModuleCompileConfig target (storeRoot </> targetDirectory) (installLto options) (installOptimization options)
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
newModuleCompileConfig :: NativeTarget -> FilePath -> Bool -> OptimizationLevel -> IO ModuleCompileConfig
newModuleCompileConfig target storeTargetRoot lto level = do
  -- The identity runs the C compiler, and the plan of the build does not
  -- need it. Thus it is computed while the build plans. 'installGraph' waits
  -- for it before the first task.
  identity <- async (buildEnvironmentIdentity target)
  buildIdentity <- unsafeInterleaveIO (wait identity)
  headerDirectory <- ensureCompilerHeaders target storeTargetRoot
  hsc2hs <- defaultHsc2hsLocator
  let plan = optimizationPlan lto level
  pure
    ModuleCompileConfig
      { compileBuildIdentity = buildIdentity,
        compileKeepCore = False,
        compileKeepGrin = False,
        compileKeepLir = False,
        compileKeepNative = False,
        compileLint = False,
        compileCheckPrimBounds = False,
        compileLto = planWholeProgram plan,
        compilePasses = planPasses plan,
        compileGrinPointsTo = planGrinPointsTo plan,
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
dependencyCompileConfig :: ModuleCompileConfig -> ModuleCompileConfig
dependencyCompileConfig config =
  levelPasses
    { compileKeepCore = False,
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

-- | The directory of the @.mix@ files of a component, below its build
-- directory.
coverageDirectory :: FilePath
coverageDirectory = "hpc"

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
-- @cabal@ builds only the packages of a project in that project.
installTargetRoot :: ProjectSelection -> String -> IO TargetRoot
installTargetRoot selection given = do
  project <- selectProject selection
  -- The paths of the source files are normal paths. The root must also be
  -- a normal path, or @makeRelative@ does not remove the root from a source
  -- path. For example, the root @./P@ is not a prefix of the file @P/A.hs@.
  let target = normalise given
  isDirectory <- doesDirectoryExist target
  if isDirectory
    then do
      (cabalFile, _) <- parseSourcePackageDescriptionAt target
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
          (cabalFile, _) <- parseSourcePackageDescriptionAt directory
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
planPackagesChecked :: Bool -> ProgressReporter -> PlanRequest -> IO PlannedPackages
planPackagesChecked = checkedWith planPackages plannedSolution

-- | 'solvePackages' with the check of 'planPackagesChecked'. It gives only
-- the solution, and it does not download the Hackage releases.
solvePackagesChecked :: Bool -> ProgressReporter -> PlanRequest -> IO Solution
solvePackagesChecked = checkedWith solvePackages id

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

-- | Where the packages of a plan go.
--
-- A package that is immutable for this compiler, which is a Hackage release
-- or a core library, is installed into the store under a directory named by
-- its fingerprint and never changed afterwards. A local package builds in
-- place under the build root, where each unit keeps the artifacts of the
-- previous build and replaces only the ones whose inputs changed.
data InstallLocations = InstallLocations
  { locationStoreRoot :: !FilePath,
    locationBuildRoot :: !FilePath,
    -- | Treat local packages as immutable and install them into the store.
    locationImmutable :: !Bool,
    -- | Build the packages the user named again, even where they exist.
    locationReinstall :: !Bool
  }

-- | What every package of one install shares.
data InstallShared = InstallShared
  { sharedConfig :: !ModuleCompileConfig,
    sharedLocations :: !InstallLocations,
    -- | The temporary store roots of the packages that build. A package is
    -- published from its root when the graph ends, and what is left after
    -- that is removed.
    sharedTemporaryRoots :: !(IORef (Set.Set FilePath)),
    -- | The directory that holds the temporary roots, made when the first
    -- store package builds. A temporary root has the name of the store
    -- entry of its package. Thus a path into a package that builds in the
    -- same install is a path in the store with a different directory for
    -- the store, and a hash that names the store root and this directory
    -- the same gives the same result as a hash of the store entry.
    sharedStagingRoot :: !(MVar (Maybe FilePath)),
    sharedBackendPhaseTimings :: !(IORef BackendPhaseTimings),
    -- | The stage times of each unit of the graph, for the stage report.
    sharedUnitTimes :: !(IORef [IO UnitTimes]),
    -- | The facts of the store modules that the packages read. Each
    -- package reads them through its own provider, and this cache lets
    -- the providers decode each artifact only once.
    sharedProviderCache :: !ProviderCache,
    -- | The digests of the files that the stamps of the local packages
    -- name. The build root keeps them for the next build.
    sharedFileDigests :: !FileDigests,
    -- | The digests of the files that the stamps of the store packages
    -- that build name. The next build does not check those stamps, so
    -- nothing keeps these digests.
    sharedStagedDigests :: !FileDigests,
    -- | The shared build cache, if it is on. See "Aihc.Cli.BuildCache".
    sharedBuildCache :: !(Maybe BuildCache),
    -- | The slots of the tasks of the graph. The additional threads of a
    -- large module also use them. See 'compileFcModules'.
    sharedWorkerSlots :: !WorkerSlots,
    -- | Held while the splices of one module run. Each run builds packages
    -- and starts an engine, so the modules take turns. The first run builds
    -- the packages of the engine image for @wasm32-wasip3@ and the next
    -- runs find them in the store. Without the lock, the modules with
    -- splices of one package compile the same packages at the same time:
    -- the modules of @morpheus-graphql-server@ did not finish in 900
    -- seconds. A nested build of a splice has a lock of its own, so it does
    -- not wait for the run that started it.
    sharedSpliceLock :: !(MVar ()),
    -- | The store packages of this install that are complete in the
    -- staging directory, by the name of their store entry. A splice of a
    -- module gives them to the install of its splice package. See
    -- 'compileStagedPackages'.
    sharedFinishedStaged :: !(IORef (Map.Map FilePath FilePath)),
    -- | Runs an action of the splices of the graph one time for each key.
    -- The splices of the modules of a package build their native image
    -- with it. See 'spliceRequestOnce'.
    sharedSpliceOnce :: !(FilePath -> IO FilePath -> IO FilePath),
    -- | Builds each build tool of the graph one time, however many
    -- packages need it.
    sharedBuildTools :: !((PackageName, Text, FilePath) -> IO FilePath -> IO FilePath)
  }

-- | One package of a plan, as the graph installs it. The package has four
-- tasks of its own. Configure reads the package and runs its configure
-- script. It waits for no other task, because the script sees only the C
-- compiler. Prepare preprocesses the package, or takes it from the store.
-- Partition cuts its modules into units and adds their tasks. Finish
-- collects the results and archives it. A dependent waits on prepare,
-- partition, and finish, and its units wait on the units they import.
data PackageSlot = PackageSlot
  { slotPlan :: !PackagePlan,
    slotRoot :: !Bool,
    slotDependencies :: ![PackageSlot],
    -- | The dependencies and every package below them, each once. A unit
    -- reads the instance facts of any of them, through the locator.
    slotClosure :: ![PackageSlot],
    -- | The place of the package in the plan, after its dependencies.
    slotOrder :: !Int,
    slotConfigureTask :: !TaskId,
    slotPrepareTask :: !TaskId,
    slotPartitionTask :: !TaskId,
    slotFinishTask :: !TaskId,
    -- | The task that computes the name of the store entry of a store
    -- package. See 'identifySlot'.
    slotIdentityTask :: !TaskId,
    -- | The task that gets the store entry of a store package from the
    -- remote build cache. See 'prefetchSlot'.
    slotPrefetchTask :: !TaskId,
    -- | The task that runs the configure script. See 'configureSlot'.
    slotScriptTask :: !TaskId,
    -- | The inputs of the package, once its configure task read them.
    slotInputs :: !(TMVar PackageInputs),
    -- | The name of the store entry, once the identity task computed it.
    -- Nothing for a package that builds in place, and for a package with
    -- a dependency that has no name.
    slotIdentity :: !(TMVar (Maybe (FilePath, Text))),
    -- | What the prefetch task found.
    slotPrefetched :: !(TMVar Prefetched),
    -- | The inputs of the package and the directory its configure script
    -- wrote, once its script task ran.
    slotConfigured :: !(TMVar (PackageInputs, Maybe FilePath)),
    slotPrepared :: !(TMVar PreparedPackage),
    -- | The unit of each compiled module, once the package is partitioned.
    -- Empty for a package the store already holds.
    slotUnits :: !(TMVar (Map.Map Text UnitRuntime)),
    -- | The package once its finish task ran, in the directory it built in.
    slotBuilt :: !(TMVar InstalledPackage),
    -- | The package once it is published.
    slotInstalled :: !(TMVar InstalledPackage),
    -- | The packages that still read the unit results: the package itself
    -- until it finishes, and each package above it until that finishes.
    slotReaders :: !(TVar Int)
  }

-- | What the prefetch task of a slot found.
data Prefetched = Prefetched
  { -- | The name of the store entry that the prefetch looked for.
    prefetchedIdentity :: !(Maybe Text),
    -- | The store has the entry: it had it, or the prefetch put it there.
    prefetchedInStore :: !Bool,
    -- | The prefetch asked the remote build cache for the entry.
    prefetchedAsked :: !Bool
  }

-- | A package after its prepare task.
data PreparedPackage = PreparedPackage
  { -- | The package as its dependents see it while it builds, in the
    -- directory it builds in. A store package moves when it is published.
    preparedPackage :: !InstalledPackage,
    preparedExposedModules :: ![Text],
    -- | Where the facts of the modules of this package and of every
    -- package below it come from.
    preparedLocator :: !PackageLocator,
    -- | What the package builds from, or nothing when the store holds it.
    preparedBuild :: !(Maybe PackageBuild)
  }

data PackageBuild = PackageBuild
  { buildSourceRoot :: !FilePath,
    -- | Where the artifacts are written: the build directory of a local
    -- package, or a temporary root beside the store entry.
    buildPath :: !FilePath,
    -- | The store entry the package is published to.
    buildPublishPath :: !FilePath,
    -- | Whether the store entry exists and is replaced on publish.
    buildReplaces :: !Bool,
    buildPackageDirectory :: !FilePath,
    buildUnitIdentity :: !Text,
    buildImmutable :: !Bool,
    buildInputs :: !PackageInputs,
    buildFiles :: ![HackageCabal.FileInfo],
    buildCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | The include directories outside the package that its library
    -- names. See 'externalIncludeDirs'.
    buildExternalIncludeDirs :: ![FilePath],
    -- | The digest of the headers that the foreign sources can include: the
    -- headers of the dependencies, and for a local package also its own
    -- headers. See 'foreignHeadersHash'.
    buildHeaderHash :: !String,
    buildReexports :: !(Map.Map Text (Text, Text)),
    -- | The aliases of local modules that the modules of the package see.
    -- See 'packageLocalReexports'.
    buildLocalReexports :: !(Map.Map Text Text),
    -- | The dependencies as they are while they build.
    buildDependencies :: ![InstalledPackage],
    -- | The objects of the C sources, from a compile that started with the
    -- package. See 'startPackageCFiles'.
    buildCObjects :: !(Maybe (IO [FilePath])),
    -- | The key of a store package in the remote build cache. A local
    -- package has none.
    buildStoreKey :: !(Maybe Text)
  }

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
newSessionCompiler :: ProgressReporter -> InstallOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> PackagePlan -> Maybe String -> IO SessionCompiler
newSessionCompiler reporter options adjust plan language = do
  (planned, locations) <- plannedConfig reporter options adjust plan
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
      (Map.fromList [(identityOf installed, StorePackage (storePathOf installed)) | installed <- closure])
      [ (Package (installedName installed) (identityOf installed), packageManifestModules manifest, packageManifestReexports manifest, StorePackage (storePathOf installed))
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
              taskModuleParts = largeModuleParts 1 id,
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
  (source, _, _, _) <- parseSource (reportLog config) headerDirectory root versions fileInfo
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
    UnitRuntime unit (TaskId 0) (TaskId 0) (TaskId 0) (TaskId 0)
      <$> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newEmptyTMVarIO
      <*> newIORef False
      <*> newUnitClock
  let runtimes = Map.insert (UnitId identifier) runtime known
  runResolveUnit context runtimes runtime
  runTypeUnit context runtimes runtime
  resolved <- atomically (readTMVar (runtimeResolveResult runtime))
  typed <- atomically (readTMVar (runtimeTypeResult runtime))
  failure <-
    renderFrontendFailure
      (excerptSourceLoader headerDirectory root versions [fileInfo])
      (sourceModuleParseDiagnostics source)
      (resolveUnitErrors resolved)
      [(unitLabel unit, diagnostic) | diagnostic <- typeUnitDiagnostics typed, diagSeverity (located diagnostic) == TcError]
  let message = dropWhileEnd (== '\n') failure
  unless (null message) (ioError (userError (message <> "\n")))
  unless (typeUnitSuccess typed) (ioError (userError ("The module " <> T.unpack (sourceName source) <> " does not compile.")))
  runDesugarUnit runtime
  runBackendUnit context runtime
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
      HackageCabal.fileInfoIgnoreAsserts = Nothing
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
  (source, _, _, _) <- parseSource (reportLog config) (compileHeaderDirectory config) (taskPackageRoot base) (sessionCompilerVersions compiler) (sessionFileInfo compiler path)
  known <- readIORef (sessionCompilerUnits compiler)
  let unitOfModule = Map.fromList [(sourceName other, sourceUnitId (runtimeUnit runtime)) | runtime <- Map.elems known, other <- sourceUnitSources (runtimeUnit runtime)]
      below = nub [unitId | name <- sourceLocalDependencyNames (packageName resolvePackage) source, Just unitId <- [Map.lookup name unitOfModule]]
      dependencies = nub (sourceDependencies source <> map (Nothing,) wiredInterfaceModules)
  dependencyResults <- readDependencyResults runtimeResolveResult known below
  externalResolved <- externalResolvedFacts provider resolvePackage [sourceName source] dependencies
  let dependencyExports = moduleExportsWithOrigins [(key, providerModuleOrigin provider key) | (key, _) <- externalResolved] $ moduleExportsFromList [(key, resolvedModuleScope facts) | (key, facts) <- externalResolved]
      availableExports = localReexportExports base (mconcat (map resolveUnitExports dependencyResults) <> dependencyExports)
  moduleUnits <- takePackageModuleUnits resolvePackage [source]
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
cacheWaitingThreads :: Int
cacheWaitingThreads = 16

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
  outcome <- try (runTaskGraphWithSlots (progressTaskObserver (compileProgress config)) workerSlots cacheWaitingThreads seed `finally` writeTimingReport)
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
-- a package below it is @aihc-internal@ or depends on it directly.
-- @aihc-base@ also depends on @aihc-internal@, but it does not count. Each
-- package has @aihc-base@ below it, and a package can only run a splice
-- with the Template Haskell library.
selectCanRunSplices :: PackageSlot -> ModuleCompileConfig -> ModuleCompileConfig
selectCanRunSplices slot config =
  config {compileCanRunSplices = any usesSpliceLibrary (slot : slotClosure slot)}
  where
    usesSpliceLibrary package =
      isSpliceLibrary package
        || (packageName package /= "aihc-base" && any isSpliceLibrary (slotDependencies package))
    isSpliceLibrary package = packageName package == "aihc-internal"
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
              taskAction = inProgressItem (planProgressItem (slotPlan slot)) (readSlotInputs shared slot)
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
              taskAction = identifySlot shared slot
            },
          Task
            { taskId = slotPrefetchTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.singleton (slotIdentityTask slot),
              taskCost = 0,
              taskAction = inProgressItem (planProgressItem (slotPlan slot)) (prefetchSlot shared slot)
            },
          Task
            { taskId = slotScriptTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.singleton (slotPrefetchTask slot),
              taskCost = 0,
              taskAction = inProgressItem (planProgressItem (slotPlan slot)) (configureSlot shared slot)
            },
          Task
            { taskId = slotPrepareTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              taskDependencies = Set.fromList (slotScriptTask slot : map slotPrepareTask dependencies),
              taskCost = 0,
              taskAction = inProgressItem (planProgressItem (slotPlan slot)) (preparePackage shared graph slot)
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
          taskAction = inProgressItem (componentItem component) (prepareExecutable shared graph slot)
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
        cObjects <- compilePackageCFiles (compileTarget config) (compileOptimization config) (compileLto config) (compileProfile config) (compileHeaderDirectory config) (compileVerbose config) (componentSourceRoot component) outputRoot cCompileInfo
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
    Nothing -> pure (StorePackage (installStorePath (installedResult installed)))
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
              taskAction = pure ()
            },
          Task
            { taskId = slotFinishTask slot,
              taskKind = TaskPackage,
              taskOrder = order,
              -- A package the store holds can have a dependency that
              -- builds, whose finish task is not in the graph yet.
              taskDependencies = Set.singleton (slotPartitionTask slot),
              taskCost = 0,
              taskAction = releaseReaders (slot : slotClosure slot)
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
        dependencySource = fromMaybe (StorePackage (installStorePath (installedResult installed))) (Map.lookup identity (preparedLocator prepared)),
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

data PackageInputs = PackageInputs
  { inputCabalFile :: !FilePath,
    inputDescription :: !Cabal.Package,
    -- | The platform and the cabal flags the plan decided, which close
    -- the conditions of the cabal file.
    inputContext :: !HackageCabal.BuildContext,
    -- | The cabal file revision of a Hackage release.
    inputRevision :: !(Maybe Int),
    -- | The digest of the patches of a Hackage release, see
    -- 'planPatchDigest'.
    inputPatchDigest :: !(Maybe String),
    -- | Find the source files of the package. The search reads the
    -- directories of the package, and a package that the store has does
    -- not need its sources.
    inputSources :: !(IO [HackageCabal.FileInfo]),
    inputCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | The configure script of a @build-type: Configure@ package.
    inputConfigureScript :: !(Maybe FilePath),
    -- | The headers the package expects its configure script to write.
    inputAutogenIncludes :: ![FilePath],
    -- | The digest of every file of a core library. A Hackage release
    -- never changes, but the sources of a core library can change while
    -- the compiler stays the same.
    inputSourceDigest :: !(Maybe String),
    -- | What pkg-config gave for the @pkgconfig-depends@ of the package,
    -- for the store key. It is empty when pkg-config did not run.
    inputPkgConfigKey :: ![Text]
  }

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
          compiling <- async (compilePackageCFiles (compileTarget config) (compileOptimization config) (compileLto config) (compileProfile config) (compileHeaderDirectory config) (compileVerbose config) (buildSourceRoot build) storePath (buildCCompileInfo build))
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
      packageManifestModules = sortOn id (nub (HackageCabal.collectLibraryExposedModulesIn (inputContext inputs) gpd <> Map.keys (buildReexports build))),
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
          members <- forM moduleObjects $ \object -> do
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
        cObjects <- fromMaybe (compilePackageCFiles target (compileOptimization config) (compileLto config) (compileProfile config) (compileHeaderDirectory config) verbose root storePath cCompileInfo) (buildCObjects build)
        buildLibraryArchive target (compileLto config) verbose archive (moduleObjects <> cObjects)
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

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  when exists (removeFile path)

readStampText :: FilePath -> IO (Maybe String)
readStampText path = do
  exists <- doesFileExist path
  if exists then Just . BS8.unpack <$> BS.readFile path else pure Nothing

-- | Whether @--keep-native@ and @--keep-lir@ name the same file for the
-- target of the build. An object backend writes its object itself, so the
-- Lir text is the only source there is to keep beside it.
keepNativeIsKeepLir :: ModuleCompileConfig -> Bool
keepNativeIsKeepLir config = nativeSourceIsLir (compileTarget config)

-- | Whether the build keeps the Lir text of each module.
keepsLirText :: ModuleCompileConfig -> Bool
keepsLirText config = compileKeepLir config || (compileKeepNative config && keepNativeIsKeepLir config)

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
  sourceName . (\(source, _, _, _) -> source) <$> parseSource (reportLog config) (compileHeaderDirectory config) packageRoot versions (appendIncludeDirs headerDirs file)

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
  moduleObjects <- filterM (fmap (> 0) . getFileSize) [outputObjectPath (paths name) | withModuleObjects, name <- names]
  pure (sortOn id (moduleObjects <> capiObjects <> foreignObjects))
  where
    paths = moduleOutputPaths root target

-- | The directory of the capi wrapper objects of a package or an
-- executable. A module name cannot have a hyphen, so no module directory
-- has this name.
capiWrapperDirectory :: FilePath -> FilePath
capiWrapperDirectory root = root </> "capi-wrappers"

-- | The capi wrapper objects that 'compileCapiWrappers' wrote below a root.
capiWrapperObjects :: FilePath -> IO [FilePath]
capiWrapperObjects root = do
  let directory = capiWrapperDirectory root
  exists <- doesDirectoryExist directory
  if exists
    then sortOn id . map (directory </>) . filter (".capi.o" `isSuffixOf`) <$> listDirectory directory
    else pure []

-- | Compile the capi wrappers of the modules of a package or an executable,
-- and give 'True' when the wrapper objects changed.
--
-- Each unit writes the C source of the wrappers of its modules. This step
-- compiles all the sources as one translation unit, because the start of
-- the C compiler and the parse of the headers cost more than the
-- wrappers. For @unix@, one compile takes 80 ms, and one compile for each
-- of its 30 modules takes 1.3 s. A wrapper has a name that is unique in
-- the program, so two wrappers cannot have the same name.
--
-- The headers of two modules can disagree, for example when one header
-- defines a feature macro after an other module included a system header.
-- If the compile of the translation unit fails, each module source is
-- compiled to its own object, as GHC does.
--
-- With 'True' for the stamp, a stamp records the sources, the arguments,
-- and the headers that the compile read. Thus a changed header compiles the
-- wrappers again, and a build with no change does not start the C compiler.
-- The stamp names absolute paths, so an immutable store package does not
-- keep one: its directory must be the same in each place.
compileCapiWrappers :: ModuleCompileConfig -> CapiStubOptions -> Bool -> FilePath -> [Text] -> IO Bool
compileCapiWrappers config options keepStamp root names = do
  sources <- fmap catMaybes . forM (sortOn id names) $ \name -> do
    let path = outputCapiSourcePath (moduleOutputPaths root target name)
    exists <- doesFileExist path
    if exists then Just . (,) name <$> BS.readFile path else pure Nothing
  exists <- doesDirectoryExist directory
  if null sources
    then do
      when exists (removeDirectoryRecursive directory)
      pure exists
    else do
      arguments <- capiStubArguments target (compileOptimization config) (compileLto config) options (compileHeaderDirectory config)
      let inputsHash = stableHash (BS8.pack (show arguments) : concat [[TE.encodeUtf8 name, source] | (name, source) <- sources])
      current <- capiWrapperStampCurrent (capiWrapperObjects root) stampPath inputsHash
      if current
        then do
          verbose ("Reuse capi wrappers: " <> directory)
          pure False
        else do
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          (compiler, _) <- backendCompiler target
          let compile source object dependency =
                runTool
                  compiler
                  ( arguments
                      <> filePrefixMapArguments [takeDirectory source]
                      <> ["-MD", "-MF", dependency, "-c", source, "-o", object]
                  )
              unitSource = directory </> "wrappers.c"
          BS.writeFile unitSource (BS.intercalate (BS8.pack "\n") (map snd sources))
          verbose ("Compile capi wrappers: " <> directory)
          together <- try (compile unitSource (directory </> "wrappers.capi.o") (directory </> "wrappers.d"))
          dependencies <- case together of
            Right () -> pure [directory </> "wrappers.d"]
            Left (failure :: IOException) -> do
              verbose ("Compile capi wrappers of each module, because the compile of all failed: " <> show failure)
              mapM_ removeFileIfPresent [unitSource, directory </> "wrappers.capi.o", directory </> "wrappers.d"]
              forM sources $ \(name, _) -> do
                let dependency = directory </> T.unpack name <> ".d"
                compile (outputCapiSourcePath (moduleOutputPaths root target name)) (directory </> T.unpack name <> ".capi.o") dependency
                pure dependency
          ownSources <- mapM canonicalizePath (unitSource : [outputCapiSourcePath (moduleOutputPaths root target name) | (name, _) <- sources])
          recorded <- forM dependencies $ \dependency -> do
            text <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            mapM canonicalizePath (parseDependencyFile text)
          let headers = sortOn id (nub (filter (`notElem` ownSources) (concat recorded)))
          when keepStamp $ do
            headerHashes <- mapM (\header -> (,) header . stableHash . pure <$> BS.readFile header) headers
            writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- headerHashes]))
          pure True
  where
    target = compileTarget config
    verbose = compileVerbose config
    directory = capiWrapperDirectory root
    stampPath = directory </> "inputs.hash"

-- | Whether the wrapper objects below a stamp are current: the stamp names
-- the same inputs, each header that it records has the same content, and
-- the objects are there.
capiWrapperStampCurrent :: IO [FilePath] -> FilePath -> String -> IO Bool
capiWrapperStampCurrent listObjects stampPath inputsHash = do
  exists <- doesFileExist stampPath
  if not exists
    then pure False
    else do
      recorded <- lines . BS8.unpack <$> BS.readFile stampPath
      objects <- listObjects
      case recorded of
        first : headers | first == inputsHash, not (null objects) -> allM headerCurrent headers
        _ -> pure False
  where
    headerCurrent line = do
      let (hash, header) = fmap (drop 1) (break (== ' ') line)
      exists <- doesFileExist header
      if exists then (== hash) . stableHash . pure <$> BS.readFile header else pure False
    allM check = foldM (\ok item -> if ok then check item else pure False) True

-- | The name of the file with the foreign source files of a module, in the
-- directory of the module. The splices of the module added these files,
-- for example with @addForeignSource@. The format is the format of
-- 'foreignFilesTree'. Each module with splices has the file, also when it
-- has no foreign source file. Thus, the stamp of its unit can name the
-- file.
spliceForeignFileName :: FilePath
spliceForeignFileName = "th-foreign.tree"

-- | The directory of the objects of the foreign source files of a package
-- or an executable. A module name cannot have a hyphen, so no module
-- directory has this name.
spliceForeignDirectory :: FilePath -> FilePath
spliceForeignDirectory root = root </> "th-foreign"

-- | The objects that 'compileSpliceForeignFiles' wrote below a root.
spliceForeignObjects :: FilePath -> IO [FilePath]
spliceForeignObjects root = do
  let directory = spliceForeignDirectory root
  exists <- doesDirectoryExist directory
  if exists
    then sortOn id . map (directory </>) . filter (".th.o" `isSuffixOf`) <$> listDirectory directory
    else pure []

-- | Compile the foreign source files that the splices of the modules of a
-- package or an executable added, and give 'True' when the objects
-- changed.
--
-- Each file is a translation unit of its own, as with GHC: two files can
-- have static definitions with the same name. A C file gets the
-- @cc-options@ of the package, and a C++ file gets its @cxx-options@. All
-- the files get the include directories of the package. These are the
-- options of the @c-sources@ and of the capi wrappers of the package.
--
-- The stamp is the stamp of 'compileCapiWrappers'. It records the
-- sources, the arguments, and the headers that the compiles read.
compileSpliceForeignFiles :: ModuleCompileConfig -> [HackageCabal.FileInfo] -> HackageCabal.CCompileInfo -> Bool -> FilePath -> [SourceModule] -> IO Bool
compileSpliceForeignFiles config files info keepStamp root modules = do
  -- A module with no splice request has no splices in this build. An old
  -- file of such a module is not current.
  sources <- fmap concat . forM (sortOn id [sourceName source | source <- modules, isJust (sourceModuleSpliceRequest source)]) $ \name -> do
    let path = root </> moduleNameDirectory name </> spliceForeignFileName
    exists <- doesFileExist path
    if not exists
      then pure []
      else do
        bytes <- BS.readFile path
        entries <- either (\message -> ioError (userError (path <> ": " <> T.unpack message))) pure (decodeTree bytes >>= foreignFilesFromTree)
        pure [(T.unpack name <> "." <> show index, language, TE.encodeUtf8 text) | (index, (language, text)) <- zip [0 :: Int ..] entries]
  exists <- doesDirectoryExist directory
  if null sources
    then do
      when exists (removeDirectoryRecursive directory)
      pure exists
    else do
      (compiler, _) <- backendCompiler target
      let options = capiStubOptions files info
          cxxOptions = options {capiStubCcOptions = HackageCabal.cCompileCxxOptions info}
          -- The assembler has no optimization level and no LLVM bitcode.
          assemblyOptions = options {capiStubCcOptions = HackageCabal.cCompileCcOptions info}
      cArguments <- capiStubArguments target (compileOptimization config) (compileLto config) options (compileHeaderDirectory config)
      cxxArguments <- capiStubArguments target (compileOptimization config) (compileLto config) cxxOptions (compileHeaderDirectory config)
      assemblyArguments <- capiStubArguments target (compileOptimization config) False assemblyOptions (compileHeaderDirectory config)
      let -- GHC gives @ghcversion.h@ to each compile of a C or C++ source.
          versionArguments = ["-include", compileHeaderDirectory config </> "ghcversion.h"]
          arguments language =
            case language of
              ForeignC -> cArguments <> versionArguments <> ["-x", "c"]
              ForeignObjectiveC -> cArguments <> versionArguments <> ["-x", "objective-c"]
              ForeignCxx -> cxxArguments <> versionArguments <> ["-x", "c++"]
              ForeignObjectiveCxx -> cxxArguments <> versionArguments <> ["-x", "objective-c++"]
              ForeignAssembly -> assemblyArguments <> ["-x", "assembler"]
          suffix language =
            case language of
              ForeignC -> "c"
              ForeignObjectiveC -> "m"
              ForeignCxx -> "cpp"
              ForeignObjectiveCxx -> "mm"
              ForeignAssembly -> "s"
          inputsHash = stableHash (concat [[BS8.pack stem, BS8.pack (show (arguments language)), text] | (stem, language, text) <- sources])
      when (any (\(_, language, _) -> language `elem` [ForeignCxx, ForeignObjectiveCxx]) sources) $
        either (ioError . userError) (const (pure ())) (cxxStandardLibraryArguments target)
      current <- capiWrapperStampCurrent (spliceForeignObjects root) stampPath inputsHash
      if current
        then do
          verbose ("Reuse foreign files of splices: " <> directory)
          pure False
        else do
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          recorded <- forM sources $ \(stem, language, text) -> do
            let source = directory </> stem <.> suffix language
                dependency = directory </> stem <.> "d"
            BS.writeFile source text
            verbose ("Compile foreign file of a splice: " <> source)
            runTool
              compiler
              ( arguments language
                  <> filePrefixMapArguments [directory]
                  <> ["-MD", "-MF", dependency, "-c", source, "-o", directory </> stem <.> "th.o"]
              )
            dependencyText <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            own <- canonicalizePath source
            filter (/= own) <$> mapM canonicalizePath (parseDependencyFile dependencyText)
          let headers = sortOn id (nub (concat recorded))
          when keepStamp $ do
            headerHashes <- mapM (\header -> (,) header . stableHash . pure <$> BS.readFile header) headers
            writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- headerHashes]))
          pure True
  where
    target = compileTarget config
    verbose = compileVerbose config
    directory = spliceForeignDirectory root
    stampPath = directory </> "inputs.hash"

-- | The modules of one package, compiled in a graph: parse tasks at once,
-- the unit tasks once the partition task has cut the modules into units,
-- and a finish task that collects the results.
data ModuleBuild = ModuleBuild
  { moduleBuildConfig :: !ModuleCompileConfig,
    moduleBuildOutputRoot :: !FilePath,
    moduleBuildPackageRoot :: !FilePath,
    moduleBuildPackage :: !Package,
    moduleBuildReexports :: !(Map.Map Text (Text, Text)),
    -- | See 'buildLocalReexports'.
    moduleBuildLocalReexports :: !(Map.Map Text Text),
    -- | What the progress names the package.
    moduleBuildItem :: !ProgressItem,
    moduleBuildFiles :: ![HackageCabal.FileInfo],
    -- | The source file of a module that the modules import but that
    -- 'moduleBuildFiles' does not have. The partition task parses this
    -- file when no dependency has the module.
    moduleBuildFindModule :: !(Text -> IO (Maybe HackageCabal.FileInfo)),
    moduleBuildVersions :: !DependencyVersions,
    moduleBuildCapiOptions :: !CapiStubOptions,
    moduleBuildPrimIdentity :: !PackageId,
    -- | Keep and report the warnings of the modules. This is set for a
    -- local package. A Hackage release and a core library give no warnings.
    moduleBuildWarnings :: !Bool,
    -- | The place of the package among the packages of the graph, which
    -- orders its tasks against theirs.
    moduleBuildOrder :: !Int,
    moduleBuildPartitionTask :: !TaskId,
    moduleBuildFinishTask :: !TaskId,
    -- | The tasks the partition waits on besides the parse tasks: the
    -- partitions of the dependencies, whose units it links to.
    moduleBuildPartitionAfter :: ![TaskId],
    moduleBuildFinishAfter :: ![TaskId],
    -- | The dependencies, read by the partition task.
    moduleBuildDependencies :: !(IO [PreparedDependency]),
    moduleBuildQuoteLibrary :: !QuoteLibrary,
    -- | The version and the flags of each package below the package in the
    -- plan, as plan constraints. See 'planConstraintsOf'.
    moduleBuildPlanConstraints :: ![String],
    -- | The Hackage releases below the package in the plan at their cabal
    -- file revisions. See 'planPinsOf'.
    moduleBuildPlanPins :: ![(Text, [Int], Int)],
    -- | The local packages below the package in the plan, with their
    -- directories. See 'planLocalsOf'.
    moduleBuildPlanLocals :: ![(Text, FilePath)],
    -- | Takes the unit of each compiled module, before the partition task ends.
    moduleBuildPartitioned :: !(Map.Map Text UnitRuntime -> IO ()),
    moduleBuildFinished :: !(CompiledPackageModules -> IO ())
  }

-- | A dependency of a module build, as its partition task sees it.
data PreparedDependency = PreparedDependency
  { dependencyPackage :: !Package,
    dependencyExposed :: !(Set.Set Text),
    dependencySource :: !PackageSource,
    dependencyReexports :: !(Map.Map Text (Text, Text)),
    -- | The unit of each module, for a dependency that compiles in the
    -- same graph; empty for one the store holds.
    dependencyUnits :: !(Map.Map (PackageId, Text) UnitRuntime),
    dependencyLocator :: !PackageLocator
  }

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
              taskAction = inItem (parseBuildFile shared build file >>= atomically . putTMVar slot)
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
            taskAction = inItem (partitionModules graph shared build sourceSlots)
          }
  addTasks graph (parseTasks <> [partitionTask])

-- | Parse one source file of a module build.
parseBuildFile :: InstallShared -> ModuleBuild -> HackageCabal.FileInfo -> IO SourceModule
parseBuildFile shared build file = do
  ((parsedSource, parsedModule, _, sourceText), parseNs) <- measureTime (parseSource (reportLog (moduleBuildConfig build)) (compileHeaderDirectory (moduleBuildConfig build)) (moduleBuildPackageRoot build) (moduleBuildVersions build) file)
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
      (moreSources, moreFiles) <- go known' (pending <> added)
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
            sourceModuleLoad = (\(parsed, moduleSource) -> (addImports parsed, moduleSource)) <$> sourceModuleLoad source
          },
        addImports modu
      )
  | otherwise = (source, modu)
  where
    addImports parsed = parsed {Syntax.moduleImports = Syntax.moduleImports parsed <> quoteImports}

-- | Where a module build finds the quote library, the modules
-- 'quoteLibraryModules' of @aihc-internal@. GHC gives a quote names of
-- @ghc-internal@, which is below each package. Thus, a package can use a
-- quote without a dependency on @template-haskell@.
data QuoteLibrary
  = -- | No package below the component is @aihc-internal@.
    QuoteLibraryAbsent
  | -- | The component sees @aihc-internal@ as a dependency.
    QuoteLibraryVisible
  | -- | @aihc-internal@ is below a dependency. The component sees only the
    -- quote library of it, and only when one of its modules imports that
    -- library.
    QuoteLibraryBelow PackageSlot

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
          <> [(resolvePackage, Map.keys externalReexports, externalReexports, StorePackage (moduleBuildOutputRoot build)) | not (Map.null externalReexports)]
      )
  unitBase <- allocateTaskIds graph (4 * length units)
  runtimes <-
    forM (zip [0 ..] units) $ \(index, unit) ->
      UnitRuntime unit (TaskId (unitBase + 4 * index)) (TaskId (unitBase + 4 * index + 1)) (TaskId (unitBase + 4 * index + 2)) (TaskId (unitBase + 4 * index + 3))
        <$> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newEmptyTMVarIO
        <*> newIORef False
        <*> newUnitClock
  -- The parse tasks of the modules ran before the units existed.
  forM_ runtimes $ \runtime ->
    addStageTime (runtimeClock runtime) StageParse (sum (map sourceModuleParseNs (sourceUnitSources (runtimeUnit runtime))))
  -- The report reads only the clock and these numbers, so it does not
  -- keep the sources of the unit.
  unitTimes <-
    forM runtimes $ \runtime -> do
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
  let runtimeMap = Map.fromList [(sourceUnitId (runtimeUnit runtime), runtime) | runtime <- runtimes]
      context =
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
            taskModuleParts = largeModuleParts (workerSlotCount (sharedWorkerSlots shared)) (withWorkerSlot (sharedWorkerSlots shared)),
            taskBackendPhaseTimings = sharedBackendPhaseTimings shared,
            taskSpliceLock = sharedSpliceLock shared,
            taskFinishedStaged = sharedFinishedStaged shared,
            taskSpliceOnce = sharedSpliceOnce shared,
            taskModuleUnits = Map.fromList [(sourceName source, sourceUnitId unit) | unit <- units, source <- sourceUnitSources unit]
          }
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
      unitDependencies unit = nub (concatMap sourceDependencies (sourceUnitSources unit) <> map (Nothing,) wiredInterfaceModules)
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
            below = localRuntimes unit <> importedRuntimes unit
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
                  taskAction = inItem (timeStage (runtimeClock runtime) StageResolve (runResolveUnit context runtimeMap runtime))
                },
              Task
                { taskId = runtimeTypeTask runtime,
                  taskKind = TaskTypeCheck,
                  taskOrder = unitOrder,
                  taskDependencies = Set.fromList (runtimeResolveTask runtime : map runtimeTypeTask below),
                  taskCost = typeCost,
                  taskAction = reportCompiling >> inItem (timeStage (runtimeClock runtime) StageTypeCheck (runTypeUnit context runtimeMap runtime)) >> when noCode (reportCompiled unit)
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
                        taskAction = inItem (runDesugarUnit runtime)
                      },
                    Task
                      { taskId = runtimeBackendTask runtime,
                        taskKind = TaskBackend,
                        taskOrder = negate size,
                        taskDependencies = Set.singleton (runtimeDesugarTask runtime),
                        taskCost = backendCost,
                        taskAction = inItem (runBackendUnit context runtime) >> reportCompiled unit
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
                ( concat [runtimeTypeTask runtime : concat [[runtimeDesugarTask runtime, runtimeBackendTask runtime] | not noCode] | runtime <- runtimes]
                    <> moduleBuildFinishAfter build
                ),
            taskCost = 0,
            taskAction = inItem (finishModules build runtimes parsed >>= moduleBuildFinished build)
          }
  addTasks graph (concatMap unitTasks runtimes <> [finishTask])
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
finishModules :: ModuleBuild -> [UnitRuntime] -> [SourceModule] -> IO CompiledPackageModules
finishModules build runtimes parsed = do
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
  let localScopeHashes = byModuleUnions (map resolveUnitScopeHashes resolveResults)
      localTypeDigests =
        byModuleUnions
          [ ownModules resolvePackage (Map.fromList [(sourceName source, typeUnitDigests result) | source <- sourceUnitSources (runtimeUnit runtime)])
          | (runtime, result) <- zip runtimes typeResults
          ]
      factsArtifacts =
        Map.fromList
          [ (sourceName source, unitFactsPath (runtimeUnit runtime))
          | runtime <- runtimes,
            source <- sourceUnitSources (runtimeUnit runtime)
          ]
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
  pure
    CompiledPackageModules
      { compiledSources = parsed,
        compiledWritten = Set.unions [typeUnitWritten result <> (if again then typeUnitReused result else Set.empty) | (again, result) <- zip compiledAgain typeResults],
        compiledReused = Set.unions [typeUnitReused result | (False, result) <- zip compiledAgain typeResults]
      }

-- | The kind vocabulary of the aihc core libraries, given the identity of
-- the primitive package.
primKinds :: PackageId -> TcKinds
primKinds = mkTcKinds . primTcWiring

packagePrimIdentity :: Package -> ModuleExports -> PackageId
packagePrimIdentity resolvePackage dependencyExports =
  fromMaybe (PackageId "aihc-prim") $
    if packageName resolvePackage == "aihc-prim"
      then Just (packageId resolvePackage)
      else
        listToMaybe
          [ dependencyIdentity
          | ModuleKey (Package dependencyName dependencyIdentity) _ <- moduleExportKeys dependencyExports,
            dependencyName == "aihc-prim"
          ]

-- | The identity of the primitive package among the dependencies of a
-- package, as 'packagePrimIdentity' finds it among the exports.
dependencyPrimIdentity :: Package -> [InstalledPackage] -> PackageId
dependencyPrimIdentity resolvePackage dependencies =
  fromMaybe (PackageId "aihc-prim") $
    if packageName resolvePackage == "aihc-prim"
      then Just (packageId resolvePackage)
      else
        listToMaybe
          [ PackageId (packageManifestUnitId (installedManifest dependency))
          | dependency <- dependencies,
            installedName dependency == "aihc-prim"
          ]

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

packageUnitIdentity :: PackageInputs -> (Text, Text, Text)
packageUnitIdentity inputs =
  let packageNameText = HackagePackage.packageNameText (packageNameOf (inputDescription inputs))
      packageVersionText = T.pack (showVersion (Cabal.packageVersion (inputDescription inputs)))
   in (packageNameText <> "-" <> packageVersionText, packageNameText, packageVersionText)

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

-- | The identity of the compiler and of the C toolchain of a target. Each
-- store key and each build cache key has it. The C toolchain part comes
-- from what the tools do, not from their paths. See 'toolchainIdentity'.
buildEnvironmentIdentity :: NativeTarget -> IO String
buildEnvironmentIdentity target = do
  (compiler, arguments) <- backendCompiler target
  compilerPath <- locateTool compiler
  archiverPath <- locateTool =<< backendArchiver target
  toolchain <- toolchainIdentity compilerPath arguments archiverPath
  compilerIdentity <- compilerBuildIdentity
  sdkSettings <- sdkEnvironment
  let headerHash = compilerHeaderIdentity target
  pure (stableHash (map BS8.pack ([compilerIdentity, toolchain, headerHash, show arguments] <> sdkSettings)))

-- | The environment variables that select the SDK of the C compiler and
-- the linker, with their values, when they are set.
--
-- On macOS, Clang and the linker take the SDK from @SDKROOT@, or from the
-- developer directory in @DEVELOPER_DIR@. The compiler path and the
-- arguments stay the same. But the headers and the libraries change, and
-- thus the results of a configure script change. For example, the SDK of
-- macOS 27 has @pipe2@, and the SDK 14.4 of the Nix development shell does
-- not. Without these values in the identity, a store package that was
-- configured outside the shell was used inside the shell, and its link
-- failed.
--
-- A variable that is not set adds nothing. Thus the keys of a build without
-- these variables, such as a Linux build, do not change.
sdkEnvironment :: IO [String]
sdkEnvironment = do
  values <- mapM (\name -> fmap (name,) <$> lookupEnv name) ["SDKROOT", "DEVELOPER_DIR"]
  pure [name <> "=" <> value | Just (name, value) <- values, not (null value)]

-- | The part of the configuration that changes what a package is: the
-- compiler, the target, the optimization level, whether the package stops
-- at System FC, whether its array primitives check their bounds, and
-- whether its heap objects have era words. Flags that add or drop outputs,
-- such as @--keep-core@, or that only check, such as @--lint@, are
-- recorded in the manifest instead.
packageOptionsKey :: ModuleCompileConfig -> String
packageOptionsKey config = stableHash (compilerKeyParts config <> optimizationKeyParts config <> ltoKeyParts config <> checkPrimBoundsKeyParts config <> codeModelKeyParts config <> nativeSplicesKeyParts config <> quotePackageKeyParts config <> flatKeyParts config <> profileKeyParts config)

-- | The key part of a @--profile@ build. Each heap object of such a build
-- has one more word, its era word, and the runtime reserves the space for
-- it. Thus a package of a profile build and a package of a different build
-- cannot be in one program, and they need two store entries. A build
-- without the flag adds nothing, so its keys stay the same.
profileKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
profileKeyParts config = ["profile" | compileProfile config]

-- | The key part of a build that writes the flat source text. The build
-- must parse and expand each module, so a store entry or a cached unit of
-- a different build cannot be its result.
flatKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
flatKeyParts config = ["flatten" | isJust (compileFlatRoot config)] <> ["flatten-hidden" | compileFlatHidden config]

-- | The compiler and the target.
compilerKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
compilerKeyParts config =
  [ BS8.pack (compileBuildIdentity config),
    TE.encodeUtf8 packageArtifactFormatVersion,
    BS8.pack (show (compileTarget config))
  ]

-- | The key part of a level that is not the default. The default level
-- adds nothing, so the keys of a default build are the keys of a build
-- before the level existed, and the store entries of such a build stay
-- valid.
optimizationKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
optimizationKeyParts config
  | level == defaultOptimizationLevel = []
  | otherwise = [TE.encodeUtf8 (optimizationFlagName level)]
  where
    level = compileOptimization config

-- | Whether a module ignores assertions, as GHC does with
-- @-fignore-asserts@. The choice of the module decides. Without a choice,
-- each level that optimizes ignores assertions, as GHC does with @-O@.
-- The level is a part of the key of the backend outputs, and the choice is
-- a part of the digest of the module. Thus, a change of either compiles the
-- module again.
ignoresAsserts :: ModuleCompileConfig -> Maybe Bool -> Bool
ignoresAsserts config choice = fromMaybe (compileOptimization config /= O0) choice

-- | The name of a level in a manifest flag and a store key.
optimizationFlagName :: OptimizationLevel -> Text
optimizationFlagName level = "O" <> T.pack (renderOptimizationLevel level)

-- | The key part of a build that reads no optimizer interfaces although its
-- level reads them. A @--coverage@ build makes such a config. See
-- 'slotConfig'. The objects of the two builds are different, so neither
-- build can use the objects of the other.
interfaceKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
interfaceKeyParts config =
  ["no-interfaces" | planModuleInterfaces (optimizationPlan (compileLto config) (compileOptimization config)), not (compileModuleInterfaces config), not (compileCoverage config)]

-- | The key part of a @--lto@ build. A build without the flag adds nothing,
-- so its keys stay the keys of a build before the flag existed.
ltoKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
ltoKeyParts config = ["lto" | compileLto config]

-- | The key part of a @--check-prim-bounds@ build. A build without the
-- flag adds nothing, so its keys stay the keys of a build before the flag
-- existed.
checkPrimBoundsKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
checkPrimBoundsKeyParts config = ["check-prim-bounds" | compileCheckPrimBounds config]

-- | The key part of a position-independent package. The static model adds
-- nothing, as the default level adds nothing.
codeModelKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
codeModelKeyParts config = ["position-independent" | compileCodeModel config == Wasm.PositionIndependent]

-- | The key part of a build whose splices do not run in the default way
-- of its target. For a target that the host can run, the default is a
-- native program with no sandbox. For a different target, the default is
-- the WebAssembly sandbox. A default build and a build with no splices add
-- nothing, so they share their store entries. A package that cannot run a
-- splice also adds nothing.
nativeSplicesKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
nativeSplicesKeyParts config
  | not (compileCanRunSplices config) = []
  | compileNativeSplices config && not (compileHostRunsTarget config) = ["native-splices"]
  | isJust (compileSplices config) && not (compileNativeSplices config) && compileHostRunsTarget config = ["sandboxed-splices"]
  | otherwise = []

-- | The package ids that 'resolveUnitQuotes' changes in the quotes of a
-- package: the id of the package, then the id that its quotes give.
quotePackageRename :: ModuleCompileConfig -> Package -> Maybe (Text, Text)
quotePackageRename config package = (packageIdText (packageId package),) <$> compileQuotePackageId config

-- | The key part of a package whose quotes give its names a different
-- package id. The quotes of the package then make different code.
quotePackageKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
quotePackageKeyParts config = ["quote-package " <> TE.encodeUtf8 identity | Just identity <- [compileQuotePackageId config]]

-- | The part of the configuration the type interfaces depend on. The level
-- changes only C and LLVM objects, so a local package that changes its
-- level keeps its interfaces. The results of splices change the modules,
-- so the splice mode is a part.
frontendOptionsKey :: ModuleCompileConfig -> String
frontendOptionsKey config = stableHash (compilerKeyParts config <> nativeSplicesKeyParts config <> quotePackageKeyParts config <> flatKeyParts config)

-- | The part of the configuration the backend outputs depend on.
backendOptionsKey :: ModuleCompileConfig -> String
backendOptionsKey config =
  stableHash
    ( [ BS8.pack (compileBuildIdentity config),
        TE.encodeUtf8 packageArtifactFormatVersion,
        BS8.pack (show (compileTarget config, compileKeepCore config, compileKeepGrin config, compileKeepNative config, compileLint config))
      ]
        <> optimizationKeyParts config
        <> ltoKeyParts config
        <> checkPrimBoundsKeyParts config
        <> codeModelKeyParts config
        <> nativeSplicesKeyParts config
        <> quotePackageKeyParts config
        <> ["profile-allocations" | compileProfileAllocations config]
        <> ["ticky" | compileTicky config]
        <> ["coverage" | compileCoverage config]
        <> interfaceKeyParts config
        <> ["fuzz" | compileFuzz config]
        <> ["profile" | compileProfile config]
        <> ["remarks" | compileRemarks config]
        <> ["debug-symbols" | compileDebugSymbols config]
        <> ["info-table-map" | compileInfoTableMap config]
    )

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

-- | The keys of the modules a unit imports from the dependency packages:
-- every package that exposes a module of an imported name, since the
-- resolver sees them all and decides between them. An import with a
-- package qualifier takes only the module of that package.
externalModuleKeys :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> [ModuleKey]
externalModuleKeys provider own unitNames dependencies =
  nub
    [ ModuleKey package name
    | dependency@(_, name) <- dependencies,
      package <- providerPackagesOf provider name,
      importSelects own unitNames dependency package
    ]

-- | Whether an import of a unit can take its module from a package
-- outside the unit. An import without a package qualifier takes a module
-- of the unit when the unit has one of that name. An import with the
-- qualifier of a different package takes only the module of that
-- package, also when the unit has a module of the same name.
importSelects :: Package -> [Text] -> (Maybe Text, Text) -> Package -> Bool
importSelects own unitNames (qualifier, name) package =
  case qualifier of
    Just requested
      | not (importCanBeLocal (packageName own) qualifier) -> packageName package == requested
    _ -> name `notElem` unitNames

-- | Whether an import can name a module of the package itself: it has no
-- package qualifier, the qualifier @this@, or the name of the package.
importCanBeLocal :: Text -> Maybe Text -> Bool
importCanBeLocal ownName qualifier =
  case qualifier of
    Nothing -> True
    Just "this" -> True
    Just requested -> requested == ownName

-- | The resolve facts of the modules a unit imports from the dependency
-- packages, read now if no unit read them before.
externalResolvedFacts :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, ResolvedModuleFacts)]
externalResolvedFacts provider own unitNames dependencies =
  forM (externalModuleKeys provider own unitNames dependencies) $ \key ->
    (,) key <$> providerResolved provider key

-- | The type facts of the modules a unit imports from the dependency
-- packages.
externalTypedFacts :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, TypedModuleFacts)]
externalTypedFacts provider own unitNames dependencies =
  forM (externalModuleKeys provider own unitNames dependencies) $ \key ->
    (,) key <$> providerTyped provider key

-- | The digests of the type facts of the modules a unit imports from the
-- dependency packages. The query reads no facts.
externalTypedDigests :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, TypedModuleDigests)]
externalTypedDigests provider own unitNames dependencies =
  forM (externalModuleKeys provider own unitNames dependencies) $ \key ->
    (,) key <$> providerTypedDigests provider key

-- | Show a line that stays, such as a warning, through the progress
-- reporter of the build. A direct write to the terminal goes below the
-- live frame, and the next redraw then does not erase all of the frame.
reportLog :: ModuleCompileConfig -> String -> IO ()
reportLog config = progressReport (compileProgress config) . ProgressLog

-- | Parse a module: its header fields, the tree of this parse, and the
-- text after CPP. The declarations of the tree and their diagnostics are
-- suspended until a caller demands them, see 'sourceModuleLoad'. The
-- first argument shows the CPP warnings.
parseSource :: (String -> IO ()) -> FilePath -> FilePath -> DependencyVersions -> HackageCabal.FileInfo -> IO (SourceModule, Module, ModuleSource, Text)
parseSource warn headerDir root versions fileInfo = do
  bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
  ParsedInterfaceFile
    { parsedFilePath = path,
      parsedFileModuleName = headerName,
      parsedFileImports = importDecls,
      parsedFileModule = modu,
      parsedFileParseDiagnostics = parseDiagnostics,
      parsedFileParserWarnings = parserWarnings,
      parsedFileCppDiagnostics = cppDiagnostics,
      parsedFileExtensions = extensions,
      parsedFileSource = sourceText,
      parsedFileDeps = deps
    } <-
    parseInterfaceBytes headerDir root versions fileInfo bytes
  let (cppWarnings, cppErrors) = partition isCppWarning cppDiagnostics
  mapM_ (warn . renderHumanDiagnostic) cppWarnings
  unless (null cppErrors) $
    ioError (userError ("Preprocess failed:\n" <> concatMap renderHumanDiagnostic cppErrors))
  -- The effective extensions of the module: the cabal default extensions,
  -- the language edition and the module's own pragmas folded into one set.
  -- Name resolution and the type checker take that set as data, so neither
  -- reads the pragmas again.
  let name = fromMaybe "Main" headerName
      -- The second parse starts from the text that the first parse read.
      -- The suspended parse keeps that text, so the source does not also
      -- keep the bytes of the file.
      parseAgain = withSource <$> evaluate (parseInterfaceSource (HackageCabal.fileInfoName fileInfo) extensions sourceText)
      -- Each load gives a new source. Thus, the module does not keep the
      -- source map after the last use of the tree.
      withSource tree = (tree, mkModuleSource (interfaceParserConfig (HackageCabal.fileInfoName fileInfo) extensions) sourceText)
      -- The parse task of a module with one of these extensions examines
      -- the declarations for quotes and splices. That forces the tree long
      -- before the resolve of the unit, so the source does not keep it.
      examinedEarly = any (`elem` extensions) [Syntax.TemplateHaskell, Syntax.TemplateHaskellQuotes, Syntax.QuasiQuotes]
      -- The warnings share the suspended parse with the tree, as the
      -- diagnostics do. The fields of a warning and of a location are
      -- strict, so the evaluation of each pair is sufficient.
      forceParserWarnings = evaluate (foldr (\(at, warning) rest -> foldr seq () at `seq` warning `seq` rest) () parserWarnings)
  -- The header fields are forced in full. A lazy tail would keep the tree
  -- after the resolve task took it.
  imports <- evaluate (force [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- importDecls])
  sourceImports <- evaluate (force [importDeclModule importDecl | importDecl <- importDecls, isJust (importDeclSourcePragma importDecl)])
  boot <- bootFileInfo root fileInfo >>= traverse (parseBoot warn headerDir root versions name)
  bootDiagnostics <- evaluate (force (foldMap snd boot))
  -- GHC reads the OPTIONS_GHC pragmas before CPP, because CPP can put
  -- line markers before them. A literate file has its pragmas in code
  -- lines, thus the text after the unlit pass is the source of its
  -- pragmas. The choice is forced now, so the module does not keep the
  -- bytes of the file.
  let pragmaText
        | takeExtension (HackageCabal.fileInfoPath fileInfo) == ".lhs" = sourceText
        | otherwise = TE.decodeUtf8With lenientDecode bytes
  ignoreAsserts <- evaluate (force (moduleIgnoreAsserts (HackageCabal.fileInfoIgnoreAsserts fileInfo) pragmaText))
  warningOptions <- evaluate (force (moduleWarningOptions pragmaText))
  load <-
    if examinedEarly
      then do
        -- The diagnostics share the suspended parse with the tree. Forced
        -- now, they do not keep the tree.
        _ <- evaluate (force parseDiagnostics)
        forceParserWarnings
        pure parseAgain
      else do
        kept <- newMVar modu
        pure $ do
          taken <- tryTakeMVar kept
          case taken of
            Just tree -> do
              -- The diagnostics share the suspended parse with the tree.
              -- Forced now, they do not keep the tree after its last use.
              _ <- evaluate (force parseDiagnostics)
              forceParserWarnings
              pure (withSource tree)
            Nothing -> parseAgain
  -- Built here rather than returned as a thunk: the strict fields below
  -- are what the phases after this one read instead of the parse tree,
  -- and they only run when the record is built. Left to 'pure', the
  -- first read of any of them built every module's -- the digest, the
  -- name, the imports -- on the serial stretch before the task graph.
  source <-
    evaluate
      SourceModule
        { sourceModulePath = path,
          sourceModuleFileName = HackageCabal.fileInfoName fileInfo,
          sourceModuleSize = BS.length bytes,
          sourceModuleParseNs = 0,
          sourceModuleTextSize = Text.Foreign.lengthWord8 sourceText,
          sourceModuleTokens = 0,
          sourceModuleHash = moduleDepsDigest deps,
          sourceModuleLoad = load,
          sourceModuleName = name,
          sourceModuleDirectory = moduleNameDirectory name,
          sourceModuleImports = imports,
          sourceModuleSourceImports = sourceImports,
          sourceModuleBoot = fst <$> boot,
          sourceModuleImportedBoots = [],
          sourceModuleExtensions = extensions,
          sourceModuleIgnoreAsserts = ignoreAsserts,
          sourceModuleWarningOptions = warningOptions,
          sourceModuleParseDiagnostics = parseDiagnostics <> bootDiagnostics,
          sourceModuleParserWarnings = parserWarnings,
          sourceModuleDocs = moduleDocs (HackageCabal.fileInfoName fileInfo) extensions sourceText . spanLocation,
          sourceModuleSpliceRequest = Nothing
        }
  pure (source, modu, snd (withSource modu), sourceText)

-- | Parse the boot file of a module: the boot file record and the parse
-- diagnostics of the boot file. The last argument is the name of the
-- module. The first argument shows the CPP warnings.
parseBoot :: (String -> IO ()) -> FilePath -> FilePath -> DependencyVersions -> Text -> HackageCabal.FileInfo -> IO (SourceBoot, [Diagnostic])
parseBoot warn headerDir root versions name fileInfo = do
  bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
  ParsedInterfaceFile
    { parsedFileImports = importDecls,
      parsedFileParseDiagnostics = parseDiagnostics,
      parsedFileCppDiagnostics = cppDiagnostics,
      parsedFileExtensions = extensions,
      parsedFileDeps = deps
    } <-
    parseInterfaceBytes headerDir root versions fileInfo bytes
  let (cppWarnings, cppErrors) = partition isCppWarning cppDiagnostics
  mapM_ (warn . renderHumanDiagnostic) cppWarnings
  unless (null cppErrors) $
    ioError (userError ("Preprocess failed:\n" <> concatMap renderHumanDiagnostic cppErrors))
  let imports = [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- importDecls]
      sourceImports = [importDeclModule importDecl | importDecl <- importDecls, isJust (importDeclSourcePragma importDecl)]
      implicitPrelude = [(Nothing, "Prelude") | ImplicitPrelude `elem` extensions]
  boot <-
    evaluate
      SourceBoot
        { sourceBootModuleName = name,
          sourceBootFileName = HackageCabal.fileInfoName fileInfo,
          sourceBootHash = moduleDepsDigest deps,
          sourceBootImports = imports <> implicitPrelude,
          sourceBootSourceImports = sourceImports,
          sourceBootExtensions = extensions,
          sourceBootLoad = do
            parsed <- parseInterfaceBytes headerDir root versions fileInfo bytes
            pure (parsedFileModule parsed, mkModuleSource (interfaceParserConfig (HackageCabal.fileInfoName fileInfo) extensions) (parsedFileSource parsed))
        }
  pure (boot, parseDiagnostics)

-- | Give each module the boot files of the modules of the package that it
-- imports with a SOURCE pragma, and the boot files that these boot files
-- import with a SOURCE pragma. A SOURCE import of a module without a boot
-- file gets no boot file here, and the resolver reports it.
attachImportedBoots :: [SourceModule] -> [SourceModule]
attachImportedBoots sources = map attach sources
  where
    boots = Map.fromList [(sourceModuleName source, boot) | source <- sources, Just boot <- [sourceModuleBoot source]]
    -- The own boot file of the module is checked in its unit, thus the
    -- boot files that it imports are also necessary.
    attach source =
      source
        { sourceModuleImportedBoots =
            closure
              (Set.singleton (sourceModuleName source))
              []
              (sourceModuleSourceImports source <> foldMap sourceBootSourceImports (sourceModuleBoot source))
        }
    closure _ found [] = reverse found
    closure seen found (name : rest)
      | name `Set.member` seen = closure seen found rest
      | Just boot <- Map.lookup name boots = closure (Set.insert name seen) (boot : found) (rest <> sourceBootSourceImports boot)
      | otherwise = closure (Set.insert name seen) found rest

-- | The boot files that the modules of a unit import with a SOURCE pragma,
-- as module units for the resolver.
takeUnitBootUnits :: Package -> [SourceModule] -> IO [ModuleUnit]
takeUnitBootUnits package sources =
  forM (unitBoots sources) $ \boot ->
    (\(modu, source) -> ModuleUnit package (sourceBootExtensions boot) modu mempty [] source) <$> sourceBootLoad boot

-- | The boot files that the modules of a unit import with a SOURCE pragma,
-- and the boot files of the modules of the unit, each one time. The unit
-- checks each module against its own boot file.
unitBoots :: [SourceModule] -> [SourceBoot]
unitBoots sources =
  nubBy
    (\left right -> sourceBootModuleName left == sourceBootModuleName right)
    (concatMap sourceModuleImportedBoots sources <> mapMaybe sourceModuleBoot sources)

-- | The stamp inputs of the source files of a unit: the modules, and the
-- boot files that the modules import.
unitSourceHashes :: [SourceModule] -> [(Text, Text)]
unitSourceHashes sources =
  [("source:" <> T.pack (sourceModuleFileName source), sourceModuleHash source) | source <- sources]
    <> [("boot:" <> T.pack (sourceBootFileName boot), sourceBootHash boot) | boot <- unitBoots sources]

-- | The units of the modules of a package. The argument is the name of
-- the package.
sourceModuleUnits :: Text -> [SourceModule] -> [SourceUnit]
sourceModuleUnits ownName = sourceModuleUnitsWithReexports ownName Map.empty

-- | The units of the modules of a package whose modules see the local
-- aliases in the map. An import of an alias depends on the original
-- module. See 'packageLocalReexports'.
sourceModuleUnitsWithReexports :: Text -> Map.Map Text Text -> [SourceModule] -> [SourceUnit]
sourceModuleUnitsWithReexports ownName reexports parsedSources = withBelow (zipWith makeUnit [0 ..] orderedComponents)
  where
    -- The units come in topological order, thus the units below a unit
    -- have their sets already.
    withBelow = reverse . snd . foldl' addBelow (IntMap.empty, [])
    addBelow (known, done) unit =
      let below =
            IntSet.unions
              [ IntSet.insert dependency (IntMap.findWithDefault IntSet.empty dependency known)
              | UnitId dependency <- sourceUnitDependencies unit
              ]
          UnitId identifier = sourceUnitId unit
       in (IntMap.insert identifier below known, unit {sourceUnitBelow = below} : done)
    sources = attachImportedBoots parsedSources
    node source = (source, sourceName source, moduleDependencies source)
    moduleDependencies source =
      nub (filter (/= sourceName source) wiredTypeModules <> map (\name -> Map.findWithDefault name name reexports) (sourceLocalDependencyNames ownName source))
    flatten (AcyclicSCC value) = [value]
    flatten (CyclicSCC values) = values
    components = map (sortOn sourceName . flatten) (stronglyConnComp (map node sources))
    componentNames = Map.fromList [(sourceName source, index) | (index, component) <- zip [0 ..] components, source <- component]
    dependenciesFor component =
      Set.toAscList $
        Set.fromList
          [ dependencyIndex
          | source <- component,
            dependency <- moduleDependencies source,
            Just dependencyIndex <- [Map.lookup dependency componentNames],
            dependencyIndex /= fromMaybe (-1) (Map.lookup (sourceName source) componentNames)
          ]
    componentDependencies = Map.fromList [(index, dependenciesFor component) | (index, component) <- zip [0 ..] components]
    componentLabel component = minimum (map sourceName component)
    orderedIndices = canonicalTopologicalOrder components componentDependencies componentLabel
    componentTable = IntMap.fromDistinctAscList (zip [0 ..] components)
    orderedComponents = [componentTable IntMap.! index | index <- orderedIndices]
    orderedIdByOldIndex = Map.fromList [(oldIndex, UnitId order) | (order, oldIndex) <- zip [0 ..] orderedIndices]
    makeUnit order component =
      let oldIndex =
            fromMaybe (error "missing source component") $
              listToMaybe component >>= (\source -> Map.lookup (sourceName source) componentNames)
       in SourceUnit
            { sourceUnitId = UnitId order,
              sourceUnitOrder = order,
              sourceUnitSources = component,
              sourceUnitBelow = IntSet.empty,
              sourceUnitDependencies =
                sortOn
                  id
                  [ dependencyId
                  | dependencyIndex <- Map.findWithDefault [] oldIndex componentDependencies,
                    Just dependencyId <- [Map.lookup dependencyIndex orderedIdByOldIndex]
                  ]
            }

-- | The components in dependency order. Of the components that are ready,
-- the one with the smallest label comes first. Each component waits for a
-- number of components, and it is ready when that number is zero.
canonicalTopologicalOrder :: [[SourceModule]] -> Map.Map Int [Int] -> ([SourceModule] -> Text) -> [Int]
canonicalTopologicalOrder components dependencies label = go initialWaits initialReady 0 []
  where
    componentCount = length components
    labels = IntMap.fromDistinctAscList (zip [0 ..] (map label components))
    entry index = (labels IntMap.! index, index)
    edges = [(index, nub (Map.findWithDefault [] index dependencies)) | index <- [0 .. componentCount - 1]]
    initialWaits = IntMap.fromDistinctAscList [(index, length below) | (index, below) <- edges]
    dependents = IntMap.fromListWith (<>) [(below, [index]) | (index, belows) <- edges, below <- belows]
    initialReady = Set.fromList [entry index | (index, []) <- edges]
    go waits ready done ordered =
      case Set.minView ready of
        Nothing
          | done == componentCount -> reverse ordered
          | otherwise -> error "source component graph is cyclic"
        Just ((_, index), rest) ->
          let (waits', ready') = foldl' release (waits, rest) (IntMap.findWithDefault [] index dependents)
           in go waits' ready' (done + 1 :: Int) (index : ordered)
    release (waits, ready) index =
      let count = waits IntMap.! index - 1
       in (IntMap.insert index count waits, if count == 0 then Set.insert (entry index) ready else ready)

renderResolveErrors :: DiagnosticSourceMap -> [Located ResolveError] -> String
renderResolveErrors sourceLines errors =
  "Name resolution failed:\n"
    <> intercalate "\n\n" (map (renderResolveError sourceLines) errors)
    <> "\n"

renderResolveError :: DiagnosticSourceMap -> Located ResolveError -> String
renderResolveError sourceLines (Located at (ResolveError _ name namespace message)) =
  case at of
    Nothing ->
      "error: " <> renderResolveMessage message name namespace
    Just location ->
      renderResolveLocation location
        <> ": error: "
        <> renderResolveMessage message name namespace
        <> renderResolveExcerpt sourceLines location

renderResolveLocation :: SourceLocation -> String
renderResolveLocation (SourceLocation sourcePath startLine startColumn _ _) =
  T.unpack sourcePath <> ":" <> show startLine <> ":" <> show startColumn

renderResolveMessage :: String -> Text -> ResolutionNamespace -> String
renderResolveMessage message name namespace
  | message == "unbound" = "unbound " <> renderedNamespace <> " name ‘" <> T.unpack name <> "’"
  | message == "not found" = renderedNamespace <> " ‘" <> T.unpack name <> "’ not found"
  | otherwise = message <> ": " <> renderedNamespace <> " name ‘" <> T.unpack name <> "’"
  where
    renderedNamespace =
      case namespace of
        ResolutionNamespaceTerm -> "term"
        ResolutionNamespaceType -> "type"
        ResolutionNamespaceModule -> "module"

renderResolveExcerpt :: DiagnosticSourceMap -> SourceLocation -> String
renderResolveExcerpt sourceLines location =
  case location of
    SourceLocation sourcePath startLine startColumn endLine endColumn ->
      case Map.lookup startLine (MonoidMap.get (T.unpack sourcePath) sourceLines) of
        Nothing -> ""
        Just sourceLine ->
          let lineNumber = show startLine
              gutterWidth = length lineNumber
              caretStart = max 0 (startColumn - 1)
              caretWidth
                | startLine == endLine = max 1 (endColumn - startColumn)
                | otherwise = max 1 (T.length sourceLine - caretStart)
           in "\n  "
                <> lineNumber
                <> " | "
                <> T.unpack sourceLine
                <> "\n  "
                <> replicate gutterWidth ' '
                <> " | "
                <> replicate caretStart ' '
                <> replicate caretWidth '^'

-- | The report of a failed frontend. The excerpts load the source files
-- again here: nothing keeps the lines of every module in memory for the
-- rare build that needs a few of them.
renderFrontendFailure :: (FilePath -> IO DiagnosticSourceMap) -> [Diagnostic] -> [Located ResolveError] -> [(Text, Located TcDiagnostic)] -> IO String
renderFrontendFailure loadSource parseDiagnostics resolveDiagnostics typeDiagnostics = do
  sourceLines <-
    loadExcerptSources
      loadSource
      (mapMaybe locatedAt resolveDiagnostics <> mapMaybe (locatedAt . snd) typeDiagnostics)
  let sections =
        [renderParseDiagnostics parseDiagnostics | not (null parseDiagnostics)]
          <> [renderResolveErrors sourceLines resolveDiagnostics | not (null resolveDiagnostics)]
          <> [renderTypeErrors sourceLines typeDiagnostics | not (null typeDiagnostics)]
  pure $
    case sections of
      [] -> ""
      _ -> intercalate "\n\n" (map dropFinalNewlines sections) <> "\n"
  where
    dropFinalNewlines = reverse . dropWhile (== '\n') . reverse

-- | The lines of the files of some locations, by file and line.
loadExcerptSources :: (FilePath -> IO DiagnosticSourceMap) -> [SourceLocation] -> IO DiagnosticSourceMap
loadExcerptSources loadSource locations =
  mconcat
    <$> mapM loadSource (nub (map (T.unpack . locationSourceName) locations))

-- | How the excerpts of a package's diagnostics find their lines. A module
-- of the package is read through the preprocessor again, so an excerpt
-- shows the line as the compiler saw it and maps included files back to
-- their own paths, exactly as the parse did. Any other file (a header a
-- span points into) is read as it is. A file that cannot be read gets no
-- excerpt.
--
-- A span names its file relative to the package root, so the loader finds
-- a module by its name and reads any other file under the package root. A
-- preprocessed module keeps the name of its source file, for example a
-- @.hsc@ file, and the spans of the module point into that file. Thus the
-- loader reads that source file and not the generated module.
excerptSourceLoader :: FilePath -> FilePath -> DependencyVersions -> [HackageCabal.FileInfo] -> FilePath -> IO DiagnosticSourceMap
excerptSourceLoader headerDir root versions files name =
  case Map.lookup name fileInfos of
    Just fileInfo -> do
      bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
      parsedFileSourceLines <$> parseInterfaceBytes headerDir root versions fileInfo bytes
    Nothing -> do
      result <- try (BS.readFile (root </> name))
      pure $
        case result of
          Left (_ :: IOException) -> MonoidMap.empty
          Right bytes -> MonoidMap.singleton name (Map.fromList (zip [1 ..] (T.lines (TE.decodeUtf8With lenientDecode bytes))))
  where
    fileInfos =
      Map.fromList
        [ (HackageCabal.fileInfoName fileInfo, fileInfo)
        | fileInfo <- files,
          takeExtension (HackageCabal.fileInfoName fileInfo) == takeExtension (HackageCabal.fileInfoPath fileInfo)
        ]

renderParseDiagnostics :: [Diagnostic] -> String
renderParseDiagnostics diagnostics =
  "Parse failed:\n" <> intercalate "\n" (map renderHumanDiagnostic diagnostics)

renderTypeErrors :: DiagnosticSourceMap -> [(Text, Located TcDiagnostic)] -> String
renderTypeErrors sourceLines diagnostics =
  "Type check failed:\n"
    <> intercalate "\n\n" (map renderTypeError diagnostics)
    <> "\n"
  where
    renderTypeError (label, Located at diagnostic) =
      case at of
        Nothing -> "<unknown location in " <> T.unpack label <> ">: error: " <> renderTypeErrorKind (diagKind diagnostic)
        Just location ->
          renderResolveLocation location
            <> ": error: "
            <> renderTypeErrorKind (diagKind diagnostic)
            <> renderResolveExcerpt sourceLines location

-- | The warnings of a package, one after the other. A warning that the
-- flags make an error names the flag that does so.
renderWarnings :: DiagnosticSourceMap -> [(WarningAction, Warning)] -> String
renderWarnings sourceLines = intercalate "\n\n" . map render
  where
    render (action, warning) =
      location warning
        <> severity action (warningFlag warning)
        <> T.unpack (warningMessage warning)
        <> maybe "" (renderResolveExcerpt sourceLines) (warningLocation warning)
    location warning =
      case warningLocation warning of
        Nothing -> "<unknown location in " <> T.unpack (warningUnit warning) <> ">"
        Just at -> renderResolveLocation at
    severity action flag =
      case (action, flag) of
        (WarningFatal, Just name) -> ": error: [-W" <> T.unpack name <> ", -Werror=" <> T.unpack name <> "] "
        (WarningFatal, Nothing) -> ": error: [-Werror] "
        (_, Just name) -> ": warning: [-W" <> T.unpack name <> "] "
        (_, Nothing) -> ": warning: "

renderTypeErrorKind :: TcErrorKind -> String
renderTypeErrorKind kind =
  case kind of
    UnificationError left right _ _ ->
      "could not match " <> renderTcType left <> " with " <> renderTcType right
    OccursCheckError variable ty ->
      "occurs check failed: " <> renderTcType variable <> " occurs in " <> renderTcType ty
    UnboundVariable name ->
      "unbound variable " <> name
    KindMismatch expected actual ->
      "kind mismatch: expected " <> renderTcType expected <> ", got " <> renderTcType actual
    UnsolvedWanted pred' _ ->
      "unsolved constraint " <> renderPred pred'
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
    OtherError message ->
      message

unitLabel :: SourceUnit -> Text
unitLabel = T.intercalate "+" . map sourceName . sourceUnitSources

sourceName :: SourceModule -> Text
sourceName = sourceModuleName

-- | Take the parse trees of the modules of a unit, as the later phases take
-- them: each with the extension set that reading its source decided. The
-- resolve task of the unit calls this once.
takePackageModuleUnits :: Package -> [SourceModule] -> IO [ModuleUnit]
takePackageModuleUnits package sources = do
  parsed <- mapM sourceModuleLoad sources
  pure (modulesInPackage package [(modu, moduleSource, sourceModuleExtensions source) | (source, (modu, moduleSource)) <- zip sources parsed])

sourceDependencyNames :: SourceModule -> [Text]
sourceDependencyNames = map snd . sourceDependencies

-- | The imports of a module with their package qualifiers, the imports of
-- the boot files that it imports with a SOURCE pragma, the imports of its
-- own boot file, and the implicit Prelude import. The unit of the module
-- calculates the scopes and the facts of these boot files, thus it needs
-- the modules that they import.
--
-- A SOURCE import of a module with a boot file is not a dependency, as in
-- GHC. The importer sees the boot file and not the module. Thus the module
-- graph has no edge for it, and a cycle of modules through a boot file is
-- not one unit.
sourceDependencies :: SourceModule -> [(Maybe Text, Text)]
sourceDependencies source =
  withoutBootImports (sourceModuleSourceImports source) (sourceModuleImports source)
    <> concat [withoutBootImports (sourceBootSourceImports boot) (sourceBootImports boot) | boot <- sourceModuleImportedBoots source <> maybeToList (sourceModuleBoot source)]
    <> [(Nothing, "Prelude") | moduleUsesImplicitPrelude source]
  where
    booted = Set.fromList (map sourceBootModuleName (sourceModuleImportedBoots source))
    -- A SOURCE import of a module without a boot file stays a dependency.
    -- The resolver reports the missing boot file. A module can import the
    -- same module with and without a SOURCE pragma. Then the import without
    -- the pragma stays a dependency, as in GHC.
    withoutBootImports sourceImports imports =
      [ dependency
      | dependency@(qualifier, name) <- imports,
        not (isNothing qualifier && name `Set.member` booted && MonoidMap.nullKey name (nonSourceImportCounts sourceImports imports))
      ]
    -- The number of times that the module imports each name without a SOURCE
    -- pragma. The list of all imports also has each SOURCE import.
    nonSourceImportCounts ::
      [Text] -> [(Maybe Text, Text)] -> MonoidMap Text (Sum Natural)
    nonSourceImportCounts sourceImports imports =
      allCounts `MonoidMap.monus` sourceCounts
      where
        allCounts = Occurrences.count (map snd imports)
        sourceCounts = Occurrences.count sourceImports

-- | The names of the imports of a module that can name a module of the
-- package itself. The argument is the name of the package.
sourceLocalDependencyNames :: Text -> SourceModule -> [Text]
sourceLocalDependencyNames ownName source =
  [name | (qualifier, name) <- sourceDependencies source, importCanBeLocal ownName qualifier]

moduleUsesImplicitPrelude :: SourceModule -> Bool
moduleUsesImplicitPrelude = elem ImplicitPrelude . sourceModuleExtensions

lookupRuntime :: Map.Map UnitId UnitRuntime -> UnitId -> UnitRuntime
lookupRuntime runtimes identifier =
  fromMaybe (error "missing unit runtime") (Map.lookup identifier runtimes)

readDependencyResults :: (UnitRuntime -> TMVar value) -> Map.Map UnitId UnitRuntime -> [UnitId] -> IO [value]
readDependencyResults select runtimes =
  mapM (atomically . readTMVar . select . lookupRuntime runtimes)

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
      dependencies = nub (concatMap sourceDependencies sources <> map (Nothing,) wiredInterfaceModules)
  externalResolved <- externalResolvedFacts (taskModuleProvider context) resolvePackage unitNames dependencies
  -- The recorded stamp names the files that the splices read. If the splices
  -- now read different files, a different input of the stamp also changed.
  recordedFiles <-
    if unitHasSplices
      then maybe [] (recordedDependentFiles . resolveStampInputs) <$> readStamp (storePath </> unitResolveStampPath unit)
      else pure []
  recordedFileInputs <- dependentFileInputs context recordedFiles
  let dependencyExports = moduleExportsWithOrigins [(key, providerModuleOrigin (taskModuleProvider context) key) | (key, _) <- externalResolved] $ moduleExportsFromList [(key, resolvedModuleScope facts) | (key, facts) <- externalResolved]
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
      -- The parse diagnostics share the suspended parse with the tree.
      -- Thus this value parses the declarations of each module.
      parseDiagnostics = concatMap sourceModuleParseDiagnostics sources
      dependenciesSucceeded = all resolveUnitSuccess dependencyResults && all (resolvedModuleSuccess . snd) externalResolved
  -- This task owns the parse trees from here: they leave with the type
  -- input, and nothing else holds them.
  bootUnits <- takeUnitBootUnits resolvePackage sources
  -- The first load of a tree parses the declarations of the module.
  let expand = do
        parsedModules <- timeStage (runtimeClock runtime) StageParse (takePackageModuleUnits resolvePackage sources)
        (if unitHasSplices then timeStage (runtimeClock runtime) StageSplice else id)
          (expandUnitSplices context runtimes unit availableExports bootUnits sources parsedModules)
  let inputs = inputsWith recordedFileInputs
      reuseResolve = reuseResolveUnit (taskStampRoots context) storePath stampPath inputs resolvePackage (map resolvePath sources)
  -- The stamp check comes before the parse of the declarations. A stamp
  -- is written only after a resolve without parse errors, and its inputs
  -- include the digest of each source. Thus a stamp that agrees shows
  -- that the parse has no errors, and a no-change build parses no
  -- declarations.
  reused <-
    if dependenciesSucceeded
      then reuseResolve `orFromCache` reuseFromCache context (resolveCacheKey context unit inputs) stampPath reuseResolve
      else pure Nothing
  (result, typeInput) <- case reused of
    Just (unitExports, scopeHashes) -> do
      verbose ("Reuse resolve context: " <> T.unpack (unitLabel unit))
      markStageReused (runtimeClock runtime) StageResolve
      -- The parse and the splices of a unit with reused resolve artifacts
      -- run only when the type-check task cannot reuse the type
      -- artifacts. Each splice can start a build of a splice package and
      -- an engine, and a reused unit does not use their results. The
      -- trees of a large package also do not fit in a small heap.
      pure
        ( ResolveUnitResult
            { resolveUnitExports = unitExports,
              resolveUnitScopeHashes = ownModules resolvePackage scopeHashes,
              resolveUnitCodeDigest = codeDigestWith recordedFileInputs,
              resolveUnitSpliceInputs = spliceInputsWith recordedFileInputs,
              resolveUnitParseDiagnostics = [],
              resolveUnitErrors = [],
              resolveUnitSuccess = True,
              resolveUnitSplicesMissing = False
            },
          TypeInputDeferred bootUnits (fst <$> expand)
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
      (packageModules, dependentFiles) <- if splicesMissing then (,[]) <$> takePackageModuleUnits resolvePackage sources else expand
      fileInputs <- dependentFileInputs context dependentFiles
      let parseSuccess = null parseDiagnostics
          prepared = prepareInstallUnit context availableExports bootUnits packageModules
          unitExports = preparedOwnExports prepared
          outcome = resolveUnitQuotes (quotePackageRename config resolvePackage) (installBuiltins context prepared) prepared
          errors = if splicesMissing then [] else either failureErrors (const []) outcome
          success = not splicesMissing && parseSuccess && dependenciesSucceeded && null errors
      scopeHashes <-
        if success
          then do
            digests <- forM sources $ \source -> writeArtifact verbose unitExports resolvePackage (storePath </> resolvePath source) source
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
      pure
        ( ResolveUnitResult
            { resolveUnitExports = unitExports,
              resolveUnitScopeHashes = ownModules resolvePackage scopeHashes,
              resolveUnitCodeDigest = codeDigestWith fileInputs,
              resolveUnitSpliceInputs = spliceInputsWith fileInputs,
              resolveUnitParseDiagnostics = parseDiagnostics,
              resolveUnitErrors = errors,
              resolveUnitSuccess = success,
              resolveUnitSplicesMissing = splicesMissing
            },
          either TypeInputUnresolved TypeInputResolved outcome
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
                    result <- evaluate (checkPrefix types moduleUnit bound prefix starts)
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
          forM_ (compileFlatRoot config) $ \root ->
            writeFlatModule root config (taskModuleProvider context) ownPackage availableExports belowExports source (fst expanded)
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
    checkPrefix importedTypes moduleUnit modu prefix starts =
      let prefixUnit = prefixModuleUnit moduleUnit modu prefix starts
          prepared = prepareInstallUnit context availableExports bootUnits [prefixUnit]
       in case resolveUnitQuotes (quotePackageRename config resolvePackage) (installBuiltins context prepared) prepared of
            Left failure -> Left (T.pack ("The compiler cannot resolve the declarations above the splice. " <> renderResolveErrors mempty (failureErrors failure)))
            Right resolved ->
              let (checked, interface) = typecheckModuleSccWithInterface (primTcConfig (taskPrimIdentity context)) importedTypes resolved
                  errors = [("", diagnostic) | modu' <- checked, diagnostic <- tcModuleLocatedDiagnostics modu', diagSeverity (located diagnostic) == TcError]
               in if null errors
                    then Right interface
                    else Left (T.pack ("The compiler cannot check the declarations above the splice. " <> renderTypeErrors mempty errors))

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
writeFlatModule :: FilePath -> ModuleCompileConfig -> ModuleProvider -> PackageId -> ModuleExports -> IO ModuleExports -> SourceModule -> Syntax.Module -> IO ()
writeFlatModule root config provider ownPackage importedExports belowExports source modu = do
  let missing exports =
        [ global
        | global <- nub (Flatten.exactNames modu),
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
      sourceImports = nub ([Syntax.importDeclModule importDecl | importDecl <- Syntax.moduleImports modu, Syntax.importDeclModule importDecl `notElem` quoteModules] <> ["Prelude"])
      preferred global =
        let names = nub (map moduleKeyName (modulesExporting allExports global))
            imported = filter (`elem` names) sourceImports
            home = filter (== globalNameModule global) names
         in nub (imported <> home <> names)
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
                  typedModuleInstanceProviders = unitFactsInstanceProviders unitFacts,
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
    TypeInputResolved resolved -> concatMap (resolvedExactNames . resolvedModuleSyntax) (resolvedModules resolved)
    TypeInputUnresolved failure -> concatMap (resolvedExactNames . resolvedModuleSyntax) (failureModules failure)
    TypeInputParsed _ modules -> concatMap (parsedExactNames . moduleUnitAst) modules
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
      dependencies = nub (concatMap sourceDependencies sources <> map (Nothing,) wiredInterfaceModules)
  externalTyped <- externalTypedFacts provider resolvePackage unitNames dependencies
  dependencyFacts <- mapM typeUnitFacts dependencyResults
  (importedInstanceInterface, _) <- importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped
  let reaches = importedModuleReaches (taskLocalReexports context) resolvePackage unitNames dependencies dependencyFacts externalTyped
  -- A splice needs one interface, so this merges the facts of each module
  -- that the unit can refer to.
  pure $
    factEnvInterface
      ( factEnvFromModules
          (Map.map moduleFactsInterface (reachModules reaches))
          importedInstanceInterface
      )

-- | The instance facts that a unit sees from the units below it and from
-- the dependency packages, and the modules that declare these instances.
-- The facts of the units are in the order of 'sourceUnitDependencies'.
--
-- The facts of a unit contain the facts of each unit below it. Thus the
-- merge leaves out a dependency that is below a different dependency.
--
-- The facts of the dependency packages come from the providers of the
-- modules that the unit imports, which can be in packages below the
-- dependencies. A provider gives all the facts of its unit. Thus, when a
-- dependency sees each of these providers, it has all of these facts.
--
-- A dependency that is checked in this build has all the instance facts
-- that it sees. If each such dependency has them, a merge of a few
-- interfaces is sufficient. If one of them reused its artifacts, the merge
-- takes the own facts of each unit below.
importedInstanceFacts :: ModuleProvider -> Map.Map UnitId UnitRuntime -> Package -> SourceUnit -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> IO (TcInterface, Set.Set InstanceProvider)
importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped = do
  found <- completeInstanceFacts provider topFacts externalTyped
  case found of
    Just complete -> pure (complete, providers)
    Nothing -> do
      external <- providerInstanceFacts provider (Set.difference providers belowModules)
      below <- readDependencyResults runtimeTypeResult runtimes unitsBelow
      own <- mapM (fmap unitFactsOwnInstanceInterface . typeUnitFacts) below
      pure (mergeTcInterfaces TrustMergedFacts (external : own), providers)
  where
    providers = Set.unions (externalProviders : map unitFactsInstanceProviders topFacts)
    unitsBelow = map UnitId (IntSet.toAscList (sourceUnitBelow unit))
    belowModules =
      Set.fromList
        [ (packageId resolvePackage, sourceName source)
        | identifier <- unitsBelow,
          source <- sourceUnitSources (runtimeUnit (lookupRuntime runtimes identifier))
        ]
    externalProviders = Set.unions [typedModuleInstanceProviders facts | (_, facts) <- externalTyped]
    belowDependencies = IntSet.unions [sourceUnitBelow (runtimeUnit (lookupRuntime runtimes dependency)) | dependency <- sourceUnitDependencies unit]
    topFacts = [facts | (UnitId dependency, facts) <- zip (sourceUnitDependencies unit) dependencyFacts, not (dependency `IntSet.member` belowDependencies)]

-- | The instance facts that a unit sees, when each unit that it imports has
-- its complete instance facts. The units are the highest units below the
-- unit: a unit that is also below a different unit of the list adds no facts.
completeInstanceFacts :: ModuleProvider -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> IO (Maybe TcInterface)
completeInstanceFacts provider topFacts externalTyped =
  forM (mapM unitFactsInstanceInterface topFacts) $ \complete -> do
    external <-
      if any (Set.isSubsetOf externalProviders . unitFactsInstanceProviders) topFacts
        then pure []
        else pure <$> providerInstanceFacts provider externalProviders
    pure (mergeTcInterfaces TrustMergedFacts (external <> complete))
  where
    externalProviders = Set.unions [typedModuleInstanceProviders facts | (_, facts) <- externalTyped]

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
          contents <- forM artifactPaths $ \path -> (,) path <$> BS.readFile (storePath </> path)
          let artifacts =
                [ either (\problem -> error ("Invalid resolve artifact " <> path <> ": " <> problem)) id (decodeResolveArtifact bytes)
                | (path, bytes) <- contents
                ]
          pure
            ( Just
                ( moduleExportsFromList [(ModuleKey resolvePackage (resolveArtifactModuleName artifact), resolveArtifactExports artifact) | artifact <- artifacts],
                  resolveStampScopes recorded
                )
            )
    _ -> pure Nothing

runTypeUnit :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> UnitRuntime -> IO ()
runTypeUnit context runtimes runtime = do
  resolvedOutput <- atomically (readTMVar (runtimeResolveResult runtime))
  -- The modules of the unit are this task's to check and then drop.
  typeInput <- atomically (takeTMVar (runtimeTypeInput runtime))
  checkTypeUnit context runtimes runtime resolvedOutput UnitCheckFirst typeInput
  -- A unit that reused its type artifacts did no type check.
  result <- atomically (tryReadTMVar (runtimeTypeResult runtime))
  when (maybe False (not . Set.null . typeUnitReused) result) $
    markStageReused (runtimeClock runtime) StageTypeCheck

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
      dependencies = nub (concatMap sourceDependencies sources <> map (Nothing,) wiredInterfaceModules)
  externalResolved <- externalResolvedFacts provider resolvePackage unitNames dependencies
  -- The stamp check needs only the digests of the imported modules. The
  -- task reads their facts only when it checks the unit, and the facts of
  -- a reused unit are read only when a unit above needs them. Thus a
  -- build with no change reads no facts.
  externalDigests <- externalTypedDigests provider resolvePackage unitNames dependencies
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
  let dependencyExports = moduleExportsWithOrigins [(key, providerModuleOrigin (taskModuleProvider context) key) | (key, _) <- externalResolved] $ moduleExportsFromList [(key, resolvedModuleScope facts) | (key, facts) <- externalResolved]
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
      visibleBelow = Map.unions (map typeUnitVisible dependencyResults <> map (typedDigestVisible . snd) externalDigests)
      visibleTypes = visibleDigests visibleBelow
      -- The result of a splice can name a private value of a module below, so
      -- a unit with a splice needs all facts.
      factInputs = [("facts", (if hasSplice then typeDigestFull else typeDigestPublic) visibleTypes)]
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
          let paths = moduleOutputPaths "" (compileTarget config) (sourceName source),
          path <- outputInterfacePath paths : [outputInterfaceDigestsPath paths | recordsReach context]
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
        UnitCheckFirst -> True
        UnitCheckAgain _ _ -> False
  reused <-
    if isFirst && resolveSuccess && dependencySuccess
      then reuseInPlace `orFromCache` restoreFromCache
      else pure Nothing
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
            (importedInstanceInterface, importedInstanceProviders) = instanceFacts
            -- The modules that the unit imports, and the modules that the result
            -- of a splice names. The facts of the unit can refer to the facts of
            -- these modules and of the modules below them.
            importedReaches =
              importedModuleReaches (taskLocalReexports context) resolvePackage unitNames dependencies dependencyFacts externalTyped
                <> map (typedModuleReach . snd) exactTyped
            importedModules = foldl' (\modules (origin, private) -> Map.adjust (withPrivateValues private) origin modules) (reachModules importedReaches) exactPrivate
            withPrivateValues private facts =
              let interface = mergeTcInterfaces TrustMergedFacts [moduleFactsInterface facts, private]
               in ModuleFacts interface (indexOf interface)
            importedOrigins = Set.toAscList (Set.fromList [(package', name') | (name', package') <- map reachOrigin importedReaches])
            -- No merge of the imported facts: a lookup finds a fact in the
            -- interface of the module that declares it. The instances are the
            -- extra facts, because an instance search reads all of them.
            importedFacts = factEnvFromModules (Map.map moduleFactsInterface importedModules) importedInstanceInterface
            indexOf = Fc.factIndex (primKinds primIdentity) primIdentity
            ownOrigin name = (name, packageId resolvePackage) :: ModuleOrigin
            unitReach interfaces =
              ownModules
                resolvePackage
                ( let own = [(ownOrigin name, ModuleFacts interface (indexOf interface)) | (name, interface) <- zip unitNames interfaces]
                   in Map.fromList [(name, moduleReach (ownOrigin name) own importedReaches) | name <- unitNames]
                )
            checkUnit = do
              let resolved =
                    case typeInput of
                      TypeInputResolved result -> Right result
                      TypeInputUnresolved failure -> Left failure
                      -- The task runs the splices of a deferred input before
                      -- it checks the unit.
                      TypeInputDeferred _ _ -> error "checkTypeUnit: a deferred type input reached the type check"
                      TypeInputParsed bootUnits packageModules ->
                        let prepared = prepareInstallUnit context availableExports bootUnits packageModules
                         in -- The unit resolved when its artifacts were written, and the
                            -- same inputs resolve the same way.
                            resolveUnitQuotes (quotePackageRename config resolvePackage) (installBuiltins context prepared) prepared
                  -- The facts of the boot files that the unit imports with a
                  -- SOURCE pragma.
                  (bootDiagnostics, bootFacts) = either (const ([], Map.empty)) (typecheckImportedBoots (primTcConfig primIdentity) factsBelow) resolved
                  -- A unit whose resolution failed does not get here: the task
                  -- skips the check when resolve success is false. Thus, the
                  -- failure case checks no module.
                  checked =
                    either
                      (const ([], emptyTcInterface))
                      (typecheckModuleSccWithFacts (primTcConfig primIdentity) {tcConfigCoverage = taskWarnings context} (factEnvWithBoots bootFacts factsBelow))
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
                      <> [ Warning flag at (unitLabel unit) (T.pack (renderTypeErrorKind (diagKind diagnostic))) (warningOptionsOf name)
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
                TypeInputResolved result -> checkReusedBoots (Right result)
                TypeInputParsed bootUnits _ -> checkReusedBoots (resolveBoots bootUnits)
                TypeInputDeferred bootUnits _ -> checkReusedBoots (resolveBoots bootUnits)
                TypeInputUnresolved _ -> Map.empty
            resolveBoots bootUnits =
              let imported = [boot | boot <- bootUnits, maybe True (`notElem` unitNames) (moduleName (moduleUnitAst boot))]
                  prepared = prepareInstallUnit context availableExports imported []
               in resolveUnitQuotes Nothing (installBuiltins context prepared) prepared
            checkReusedBoots = either (const Map.empty) (snd . typecheckImportedBoots (primTcConfig primIdentity) factsBelow)
        case reusedStamp of
          Just _ -> do
            artifacts <- mapM (readTypeArtifactFile . (storePath </>) . typePath) sources
            factsArtifact <- readTypeArtifactFile (storePath </> factsPath)
            let ownFacts = typeArtifactInterface factsArtifact
                interfaces = map typeArtifactInterface artifacts
            Just
              <$> evaluate
                UnitFacts
                  { unitFactsTypes = ownModules resolvePackage (Map.fromList (zip unitNames interfaces)),
                    unitFactsReach = unitReach interfaces,
                    unitFactsOwnInstanceInterface = ownFacts,
                    unitFactsInstanceInterface = Nothing,
                    unitFactsInstanceProviders = Set.fromList (concat (Map.elems (typeArtifactInstanceProviders factsArtifact))),
                    unitFactsBootFacts = passedBoots reusedBootFacts
                  }
          Nothing
            | not resolveSuccess -> do
            verbose ("Skip type check after failed name resolution: " <> T.unpack (unitLabel unit))
            atomically $ do
              putTMVar
                (runtimeTypeResult runtime)
                TypeUnitResult
                  { typeUnitVisible = Map.empty,
                    typeUnitDigests = noTypeDigests,
                    typeUnitFacts =
                      pure
                        UnitFacts
                          { unitFactsTypes = MonoidMap.empty,
                            unitFactsReach = MonoidMap.empty,
                            unitFactsOwnInstanceInterface = emptyTcInterface,
                            unitFactsInstanceInterface = Just importedInstanceInterface,
                            unitFactsInstanceProviders = importedInstanceProviders,
                            unitFactsBootFacts = Map.empty
                          },
                    typeUnitDiagnostics = [],
                    typeUnitWarnings = [],
                    typeUnitSourceImports = [],
                    typeUnitWritten = Set.empty,
                    typeUnitReused = Set.empty,
                    typeUnitSuccess = False,
                    typeUnitSettled = False
                  }
              putTMVar (runtimeDesugarInput runtime) (pure (pure Nothing))
            pure Nothing
            | otherwise -> do
            ((checkedModules, checkedInterface), diagnostics, (checkWarnings, checkSourceImports), unitBootFacts) <- checkUnit
            let -- The desugarer finds an imported fact in the tables of the
                -- module that declares it. The extra tables hold the facts that
                -- a unit below registered for a type constructor of a different
                -- module. A build without code does not evaluate these.
                desugarFacts =
                  Fc.DesugarFacts
                    { Fc.desugarFactsLocal = indexOf checkedInterface,
                      Fc.desugarFactsModules =
                        LazyMap.union
                          (LazyMap.map moduleFactsIndex importedModules)
                          (LazyMap.map indexOf (Map.union unitBootFacts inheritedBoots)),
                      Fc.desugarFactsExtra = indexOf (tcInterfaceWithoutInstanceFacts importedInstanceInterface)
                    }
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
                completeInstanceInterface = mergeTcInterfaces TrustMergedFacts [importedInstanceInterface, ownInstanceInterface]
                instanceProviders = Set.union (interfaceInstanceProviders ownInstanceInterface) importedInstanceProviders
                typeSuccess = not (any ((== TcError) . diagSeverity . located) diagnostics)
                -- The user cannot change the generated entry module. Thus the
                -- warnings of that module, such as the missing signature of
                -- @entry@, do not help.
                unitWarnings = taskWarnings context && not (any ((== entryModuleName) . sourceModuleName) sources)
                warnings =
                  [ Warning (Just (parserWarningFlag warning)) at (unitLabel unit) (parserWarningMessage warning) (sourceModuleWarningOptions source)
                  | unitWarnings,
                    source <- sources,
                    (at, warning) <- sourceModuleParserWarnings source
                  ]
                    <> (if unitWarnings then checkWarnings else [])
                unitSourceImports = if unitWarnings then checkSourceImports else []
                success = resolveSuccess && dependencySuccess && typeSuccess
            ownDigests <-
              if
                | UnitCheckAgain recorded _ <- check -> do
                  -- The same inputs passed this check before.
                  unless success $
                    ioError (userError ("The second check of the unit failed: " <> T.unpack (unitLabel unit) <> "\n" <> unlines [renderTypeErrorKind (diagKind diagnostic) | Located _ diagnostic <- diagnostics, diagSeverity diagnostic == TcError]))
                  pure (unitStampTypes recorded)
                | success -> do
                  let bootNames = [name | (name, _) <- Map.keys unitBootFacts, name `notElem` unitNames]
                      writeArtifacts pathOf = zipWithM (writeTypeArtifact uniqueBase ((storePath </>) . pathOf) importedOrigins bootNames unitNames) sources
                  publicHashes <- writeArtifacts typePath unitTypes
                  privateHashes <- writeArtifacts privatePath [Map.findWithDefault emptyTcInterface name privateInterfaces | name <- unitNames]
                  forM_ unitNames $ \name -> verbose ("Write type interface: " <> T.unpack name)
                  -- The digests cover only the facts of the unit. The table of a
                  -- unit above also has the digests of each unit below this
                  -- one. The public digest does not change with a private value.
                  let digestOf hashes = T.pack (stableHash (map TE.encodeUtf8 hashes))
                  -- The artifact names the providers of each module of the unit,
                  -- so a consumer finds the facts the module sees without the
                  -- closure in memory.
                  let (factsBytes, _) = encodeTypeArtifactParts (TypeArtifact "$unit" (Map.fromList [(name, Set.toAscList instanceProviders) | name <- unitNames]) [] [] [] uniqueBase ownInstanceInterface)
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
                      let -- A failed match calls patError of the builtins, when
                          -- the unit can see it.
                          builtinScope = builtinFunctionScope resolvePackage availableExports
                          runtimeErrors = Fc.withBuiltinRuntimeErrors builtinScope
                          desugarConfigs =
                            Map.fromList
                              [ (name, withAsserts name (withCoverage name (runtimeErrors (withSpliceNames name (Fc.moduleDesugarConfig (primKinds primIdentity) primIdentity resolvePackage name (resolveUnitExports resolvedOutput))))))
                              | name <- unitNames
                              ]
                          -- A module that ignores assertions removes each
                          -- use of assert of the builtins.
                          assertChoices = Map.fromList [(sourceName source, sourceModuleIgnoreAsserts source) | source <- sources]
                          withAsserts name desugarConfig
                            | ignoresAsserts config (join (Map.lookup name assertChoices)) = Fc.withIgnoredAsserts builtinScope desugarConfig
                            | otherwise = desugarConfig
                          withCoverage name desugarConfig
                            | coversModule config name = desugarConfig {desugarCoverage = Just name}
                            | otherwise = desugarConfig
                          -- A quote can name a top-level name that the module does
                          -- not export. The code that a splice makes from the quote
                          -- refers to that name from a different module. Thus, the
                          -- name must be public.
                          quotedNames =
                            MonoidMap.fromList
                              [ (home, quotedModuleNames (fromMaybe (packageIdText (packageId resolvePackage)) (compileQuotePackageId config)) home checked)
                              | checked <- checkedModules,
                                let home = fromMaybe "Main" (TcSyntax.moduleName checked)
                              ]
                          -- A splice of a different module can get a constructor
                          -- from reify, also when the module does not export the
                          -- constructor. An example is Size of the package text.
                          -- Thus, each constructor must be public.
                          constructorNames =
                            MonoidMap.fromList
                              [ (home, Set.singleton (ResolutionNamespaceTerm, dciName constructor))
                              | dataType <- Map.elems (tcInterfaceDataTypeMap checkedInterface),
                                constructor <- dtiConstructors dataType,
                                let (package, home) = dciOrigin constructor,
                                package == packageId resolvePackage
                              ]
                          withSpliceNames name desugarConfig =
                            desugarConfig {exportedNames = Set.union names <$> exportedNames desugarConfig}
                            where
                              names = MonoidMap.get name (quotedNames <> constructorNames)
                      (fcModules, desugarNs) <-
                        measureTime
                          ( desugarCheckedModules
                              config
                              (recordsReach context)
                              verbose
                              primIdentity
                              desugarFacts
                              (moduleOutputPaths storePath (compileTarget config))
                              (\name -> maybe (T.unpack name) sourceModuleFileName (find ((== name) . sourceName) sources))
                              desugarConfigs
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
                    unitFactsReach = unitReach unitTypes,
                    unitFactsOwnInstanceInterface = ownInstanceInterface,
                    unitFactsInstanceInterface = Just completeInstanceInterface,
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
                    typeUnitSettled = False
                  }
            when (compileNoCode config) $
              forM_ unitStamp $
                \pending -> do
                  files <- writeUnitStamp (taskStampRoots context) pending Nothing
                  publishToCache context (unitCacheKey context unit (pendingStampInputs pending)) (pendingStampPath pending) files
            case check of
              UnitCheckFirst -> atomically $ do
                putTMVar (runtimeTypeResult runtime) typeResult
                putTMVar (runtimeDesugarInput runtime) (pure desugarUnit)
              UnitCheckAgain _ step -> writeIORef step desugarUnit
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
          packageModules <- expand
          checkTypeUnit context runtimes runtime resolvedOutput check (TypeInputParsed bootUnits packageModules)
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
      atomically $ do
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
              typeUnitSettled = settledBelow
            }
        putTMVar (runtimeDesugarInput runtime) (if checksLater recorded then laterStep else pure (pure Nothing))
  where
    config = taskModuleCompileConfig context
    unit = runtimeUnit runtime

-- | Desugar a checked unit to System FC, and give the result to its
-- backend task.
runDesugarUnit :: UnitRuntime -> IO ()
runDesugarUnit runtime = do
  desugarUnit <- join (atomically (takeTMVar (runtimeDesugarInput runtime)))
  (pending, desugarNs) <- measureTime desugarUnit
  -- A unit that reused its artifacts has no desugar step.
  when (isJust pending) (addStageTime (runtimeClock runtime) StageDesugar desugarNs)
  atomically (putTMVar (runtimeBackendInput runtime) pending)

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

runBackendUnit :: PackageTaskContext -> UnitRuntime -> IO ()
runBackendUnit context runtime = do
  started <- stageClockNSec
  result <- atomically (readTMVar (runtimeTypeResult runtime))
  -- The FC of the unit is this task's: once it is compiled it is gone.
  pending <- atomically (takeTMVar (runtimeBackendInput runtime))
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
          (offered, missing, search) <- readUnitInterfaces context runtime (map fcProgram (pendingFcModules backend))
          -- The record of the reach is correct only when the unit sees nothing
          -- else of the interfaces, so the unit drops the other parts now.
          let reach = Fc.interfaceReach (taskPrimIdentity context) (map snd offered) search
              interfaces
                | recordsReach context = [(path, Fc.restrictInterface reach interface) | (path, interface) <- offered]
                | otherwise = offered
          -- The interfaces the passes read: a change in one rebuilds the
          -- objects of the unit. A header of a capi wrapper does not change
          -- the objects of the unit, so 'compileCapiWrappers' records it.
          let externalPaths = map fst interfaces
          externalFiles <- stampExternalFiles (taskStampRoots context) externalPaths
          reachIndexes <-
            if recordsReach context
              then forM (zip interfaces externalFiles) $ \((path, interface), file) ->
                (fileStampKey file,) . maybe (Left (Fc.interfaceFactNames interface)) Right <$> readInterfaceParts context path file
              else pure []
          let unitReach = recordReach (Fc.reachNames reach) reachIndexes
              code = backendCodeDigest context externalFiles unitReach unitCode
          case recorded of
            Just stamp | backendStampCode stamp == code -> do
              reportReuse
              -- The recorded stamp can name old interface files that gave the
              -- unit the same parts.
              pure (stamp {backendStampStart = startDigest, backendStampExternalFiles = externalFiles, backendStampMissing = missing}, mempty, [])
            _ -> do
              (phaseTimings, capiOutputs, moduleTimes) <-
                compileUnitFcModules
                  (taskPrimIdentity context)
                  config
                  (taskCapiStubOptions context)
                  (compileVerbose config)
                  (moduleOutputPaths storePath (compileTarget config))
                  (map snd interfaces)
                  (taskModuleParts context)
                  backend
              when (recordsReach context) $
                writeRecord (storePath </> unitReachPath (runtimeUnit runtime)) unitReach
              files <-
                stampFiles
                  (taskStampRoots context)
                  (unitBackendPaths config (runtimeUnit runtime) <> [unitReachPath (runtimeUnit runtime) | recordsReach context] <> capiStubPaths (compileTarget config) capiOutputs)
              pure (BackendStamp (taskBackendOptionsKey context) startDigest code files externalFiles missing, phaseTimings, moduleTimes)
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
-- unit from, apart from the options: the System FC of the unit, the parts
-- of the interfaces that the unit can use, in their order, the text of the
-- capi wrappers, and the identity of @aihc-prim@. The options, the target,
-- and the identity of the compiler are in 'backendOptionsKey'.
--
-- The last argument is the digest of the unit from 'backendUnitDigest'.
-- The facts of the names that the unit uses have one digest for all the
-- interfaces, see 'reachedFactsDigest'.
-- An interface without a digest of its parts gives the digest of its file.
-- The source locations are in the digest only when an output can have them.
-- Thus a change to a comment gives the same digest. The names of the local
-- variables and their numbers are in the digest. Thus the digest can change
-- when the object does not.
--
-- A store package gets an empty digest, because no build makes its outputs
-- again in place. The outputs of a build with @--lto@ are not the outputs of
-- the backend, so it gets no digest also.
backendCodeDigest :: PackageTaskContext -> [FileStamp] -> UnitReach -> Text -> Text
backendCodeDigest context interfaces reach unitCode
  | T.null unitCode = ""
  | otherwise = T.pack (stableHash (TE.encodeUtf8 unitCode : unitReachFacts reach : concatMap interfaceParts interfaces))
  where
    interfaceParts file =
      [ BS8.pack (show (fileStampKey file)),
        case Map.lookup (fileStampKey file) (unitReachDigests reach) of
          Just digest | not (backendSeesLocations context) -> "parts:" <> digest
          _ -> "file:" <> TE.encodeUtf8 (fileStampDigest file)
      ]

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
-- The identity of a package is only its name and its version. The name of
-- its directory also has the fingerprint of a store entry. The full path is
-- not in the digest, because the stamps of a store package must be the same
-- in each store.
backendStartDigest :: PackageTaskContext -> UnitRuntime -> Text -> Text
backendStartDigest context runtime unitCode
  | T.null unitCode = ""
  | otherwise =
      T.pack . stableHash $
        TE.encodeUtf8 unitCode
          : [ BS8.pack (show [(packageIdText package, name) | ((package, name), _) <- unitInterfaceStart context runtime]),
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
-- and the records show this without a read of the interfaces.
--
-- The search for the interfaces starts from the unit and its imports. Then
-- it follows only the parts of the interfaces that the unit uses. Thus the
-- search gives the same result when its start is the same, when each
-- interface that it read gives the same parts, and when each interface that
-- it did not find is still not there. When this function gives nothing,
-- 'backendCodeDigest' decides.
sameBackendStart :: PackageTaskContext -> UnitRuntime -> PendingBackend -> Text -> BackendStamp -> IO (Maybe BackendStamp)
sameBackendStart context runtime backend startDigest stamp
  -- 'withCurrentInterfaces' does not compare the locations in the
  -- interfaces for a build with debug symbols.
  | backendStampStart stamp /= startDigest || compileDebugSymbols (taskModuleCompileConfig context) = pure Nothing
  | otherwise = do
      found <- or <$> mapM doesFileExist (mapMaybe interfaceOf (backendStampMissing stamp))
      recorded <- if found then pure Nothing else maybe (pure Nothing) (readStamp . pendingStampPath) (pendingStamp backend)
      current <- maybe (pure Nothing) (\unitStamp -> withCurrentInterfaces context (runtimeUnit runtime) unitStamp (backendStampExternalFiles stamp)) recorded
      pure (unitStampBackend =<< current)
  where
    interfaceOf (package, name) = moduleInterfacePath context (PackageId package) name

-- | The path of the interface of a module of the package of the task, or of
-- a package that it can read.
moduleInterfacePath :: PackageTaskContext -> PackageId -> Text -> Maybe FilePath
moduleInterfacePath context package name
  | package == packageId (taskResolvePackage context) =
      Just (outputInterfacePath (moduleOutputPaths (taskStorePath context) (compileTarget (taskModuleCompileConfig context)) name))
  | otherwise = providerOriginInterfacePath (taskModuleProvider context) package name

-- | Whether a unit can read the interface of a module of its package.
--
-- A module of the package is read only when its unit is below this
-- one: its desugar task wrote the interface before this task started.
-- A module that the unit sees through a boot file can be in a unit
-- above. Its interface is not ready, or it is from an earlier build.
-- A value of such a module stays an external call, as in GHC.
interfaceIsBelow :: PackageTaskContext -> SourceUnit -> Text -> Bool
interfaceIsBelow context unit name =
  case Map.lookup name (taskModuleUnits context) of
    Just (UnitId identifier) -> identifier `IntSet.member` sourceUnitBelow unit
    Nothing -> True

-- | The interfaces of the modules that a unit imports, by package unit and
-- module.
unitInterfaceStart :: PackageTaskContext -> UnitRuntime -> [((PackageId, Text), FilePath)]
unitInterfaceStart context runtime
  | compileModuleInterfaces config = concatMap candidatePaths (nub (concatMap sourceDependencies (sourceUnitSources unit)))
  | otherwise = []
  where
    config = taskModuleCompileConfig context
    unit = runtimeUnit runtime
    own = map sourceName (sourceUnitSources unit)
    resolvePackage = taskResolvePackage context
    candidatePaths dependency@(qualifier, name) =
      [ ((packageId resolvePackage, name), outputInterfacePath (moduleOutputPaths (taskStorePath context) (compileTarget config) name))
      | importCanBeLocal (packageName resolvePackage) qualifier,
        name `notElem` own,
        interfaceIsBelow context unit name
      ]
        <> providerInterfacePaths (taskModuleProvider context) (importSelects resolvePackage own dependency) name

-- | Load interfaces for source imports and resolved FC value references.
-- Follow only referenced bodies and rules, including hidden modules of transitive dependencies.
-- A missing interface leaves the value as an external call.
-- Each path is read at most once per unit and enters the backend stamp.
-- The result also has the package unit and the name of each module whose
-- interface is not there, and the search, for 'Fc.interfaceReach'.
readUnitInterfaces :: PackageTaskContext -> UnitRuntime -> [Fc.Program] -> IO ([(FilePath, Fc.Program)], [(Text, Text)], Fc.InterfaceSearch)
readUnitInterfaces context runtime programs
  | not (compileModuleInterfaces config) = pure ([], [], fst start)
  | otherwise = uncurry (load Set.empty [] [] (unitInterfaceStart context runtime)) start
  where
    start = Fc.startInterfaceSearch (Fc.mergePrograms programs)
    config = taskModuleCompileConfig context
    unit = runtimeUnit runtime
    own = map sourceName (sourceUnitSources unit)
    provider = taskModuleProvider context
    ownPackage = packageId (taskResolvePackage context)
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
        identity /= ownPackage || (name `notElem` own && interfaceIsBelow context unit name),
        path <- maybeToList (moduleInterfacePath context identity name)
      ]
    -- Follow only bodies and rules that the unit can use. Each round reads
    -- the interfaces that the new references name. The search keeps its
    -- state, so a round does work only for the new declarations.
    --
    -- The order of the interfaces gives the order of the functions in the
    -- object. Thus the interfaces have the order of their package units and
    -- modules, and not the order of their paths. A path changes with the
    -- build root, and with a package that is not in the store yet.
    load seen loaded missing requested search references = do
      let paths = Map.fromList (requested <> referencedPaths references) `Map.withoutKeys` seen
      if Map.null paths
        then pure (loaded, missing, search)
        else do
          found <- mapM readInterface paths
          let more = catMaybes (Map.elems found)
              absent = [(packageIdText package, name) | ((package, name), Nothing) <- Map.toAscList found]
              (search', references') = Fc.extendInterfaceSearch (map snd more) search
          load (seen <> Map.keysSet paths) (loaded <> more) (missing <> absent) [] search' references'
    readInterface path = do
      exists <- doesFileExist path
      if not exists
        then pure Nothing
        else do
          program <- providerReadInterface provider path $ do
            loaded <- Fc.readProgramFile path
            case loaded of
              Left message -> ioError (userError ("Invalid System FC interface " <> T.unpack message))
              Right program -> do
                compileVerbose config ("Read FC interface: " <> path)
                pure program
          pure (Just (path, program))

unitStampDirectory :: FilePath
unitStampDirectory = ".units"

unitStampBase :: SourceUnit -> FilePath
unitStampBase unit = unitStampDirectory </> stableHash [TE.encodeUtf8 (unitLabel unit)]

unitFactsPath :: SourceUnit -> FilePath
unitFactsPath unit = unitStampBase unit <.> "cbor"

-- | The warnings of a unit of a local package.
unitWarningsPath :: SourceUnit -> FilePath
unitWarningsPath unit = unitStampBase unit <.> "warnings.cbor"

-- | What a unit of a local package used of the optimizer interfaces.
unitReachPath :: SourceUnit -> FilePath
unitReachPath unit = unitStampBase unit <.> "reach.cbor"

-- | Whether the units of a package record what they use of the optimizer
-- interfaces, see "Aihc.Cli.InterfaceReach". Only the units of a local
-- package do: a store package does not compile again in place.
recordsReach :: PackageTaskContext -> Bool
recordsReach context = taskWarnings context && compileModuleInterfaces (taskModuleCompileConfig context)

-- | The stamp of a unit, when the interfaces that its backend read are
-- still the ones that the stamp names, or when each changed interface
-- gives the unit the same parts as before. In the second case, the result
-- names the new interfaces, and it replaces the stamp file.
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
    Nothing -> pure Nothing
    Just files -> do
      matches <- forM files $ \file -> (file,) <$> filesMatchStamps roots [file]
      compareInterfaces files matches [file | (file, False) <- matches]
  where
    compareInterfaces files matches changed
      | null changed = if files == recordedFiles then pure (Just stamp) else Just <$> renewStamp files
      | recordsReach context && not (compileOutputsHaveLocations config) =
          readStamp (taskStorePath context </> unitReachPath unit) >>= maybe (pure Nothing) (renew matches changed)
      | otherwise = pure Nothing
    config = taskModuleCompileConfig context
    roots = taskStampRoots context
    renew matches changed reach = do
      present <- mapM (samePart reach) changed
      case sequence present of
        Nothing -> pure Nothing
        Just files' -> do
          let now = Map.fromList [(fileStampKey file, file) | file <- files']
              renewed = [Map.findWithDefault file (fileStampKey file) now | (file, _) <- matches]
          facts <- presentFacts reach renewed
          if facts == Just (unitReachFacts reach) then Just <$> renewStamp renewed else pure Nothing
    renewStamp renewed = do
      let result = stamp {unitStampBackend = (\backend -> backend {backendStampExternalFiles = renewed}) <$> unitStampBackend stamp}
      writeStamp (taskStorePath context </> unitStampPath unit) result
      compileVerbose config ("Reuse, because each changed optimizer interface gives the same parts: " <> T.unpack (unitLabel unit))
      pure result
    -- The facts of the names of the unit, in all the interfaces that it
    -- read. The provider reads the digests of an interface one time for
    -- all the units.
    presentFacts reach files' = do
      indexes <- forM [file | file <- files', Map.member (fileStampKey file) (unitReachDigests reach)] $ \file ->
        fmap (snd (fileStampKey file),) <$> readInterfaceParts context (stampedPath roots file) file
      pure (reachedFactsDigest reach <$> sequence indexes)
    -- The stamp of the interface file as it is now, when the file gives
    -- the unit the same parts as before.
    samePart reach file =
      case Map.lookup (fileStampKey file) (unitReachDigests reach) of
        Nothing -> pure Nothing
        Just digest -> do
          stamped <- try (stampExternalFiles roots [path])
          case stamped of
            Right [present] -> do
              parts <- readInterfaceParts context path present
              pure (if fmap (reachDigest reach) parts == Just digest then Just present else Nothing)
            Right _ -> pure Nothing
            Left (_ :: IOException) -> pure Nothing
      where
        path = stampedPath roots file

-- | Whether an output of the backend has locations of the source. The
-- digests of "Aihc.Cli.InterfaceReach" do not cover the locations, so the
-- units of such a build compile again after each change to an interface.
--
-- No other option puts a location in an output. The GRIN carries the
-- locations, but only the info table map reads them, and the text of
-- @--keep-grin@ does not show them.
compileOutputsHaveLocations :: ModuleCompileConfig -> Bool
compileOutputsHaveLocations config =
  compileInfoTableMap config || compileLto config || compileKeepCore config || compileRemarks config

-- | The base and the path of a stamped file.
fileStampKey :: FileStamp -> (Text, Text)
fileStampKey file = (T.pack (show (fileStampBase file)), fileStampPath file)

-- | The digests of the parts of the interface at a path, with the stamp
-- of the interface as it is now. An interface of a store package has none.
-- Digests that describe a different interface file count as none.
readInterfaceParts :: PackageTaskContext -> FilePath -> FileStamp -> IO (Maybe InterfacePartIndex)
readInterfaceParts context interface file = do
  parts <- providerInterfaceParts (taskModuleProvider context) path (fmap interfacePartIndex <$> readStamp path)
  pure (parts >>= \index -> if indexFileDigest index == fileStampDigest file then Just index else Nothing)
  where
    path = interfaceDigestsPath interface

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

-- | The instance facts of a dependency, which already carries everything
-- its own modules refer to, so it needs no extra roots.
selectInstanceProviders :: TcInterface -> Set.Set InstanceProvider -> TcInterface
selectInstanceProviders complete providers
  | Set.null providers = emptyTcInterface
  | otherwise =
      addReferencedFacts
        []
        []
        complete
        emptyTcInterface
          { tcInterfaceInstanceMap = Map.filter ((`Set.member` providers) . first PackageId . iiDictOrigin) (tcInterfaceInstanceMap complete),
            tcInterfaceDataFamilyInstanceMap = Map.filter ((`Set.member` providers) . tyConOrigin . dfiiRepresentationTyCon) (tcInterfaceDataFamilyInstanceMap complete),
            tcInterfaceTypeFamilyInstanceMap = Map.filter ((`Set.member` providers) . tfiiOrigin) (tcInterfaceTypeFamilyInstanceMap complete),
            tcInterfaceCompleteSets = Set.filter ((`Set.member` providers) . completeSetOrigin) (tcInterfaceCompleteSets complete),
            tcInterfaceUniqueBound = tcInterfaceUniqueBound complete
          }
  where
    first transform (left, right) = (transform left, right)
    tyConOrigin tyCon = (tyConPackageId tyCon, tyConModuleName tyCon)

wiredTypeModules :: [Text]
wiredTypeModules = ["GHC.CString", "GHC.Classes", "GHC.Prim", "GHC.Prim.Base", "GHC.Prim.Enum", "GHC.Prim.MonadFail", "GHC.Prim.MonadFix", "GHC.Prim.Num", "GHC.Prim.Real", "GHC.Prim.String", "GHC.Tuple", "GHC.Types"]

-- | Modules whose names generated code refers to, but whose order the
-- dependency graph must not fix: a derived @Read@ instance calls the reader
-- of the primitive package and a derived @Lift@ the Template Haskell
-- builders, and a module that derives either does not import them. A
-- package that compiles one of these modules itself does so in its own
-- import order.
--
-- The deriving reference table is the list: a reference added there becomes
-- visible without an import, so the two cannot disagree. The identity of
-- the package does not matter here, because only the module names are
-- taken.
wiredDerivingModules :: [Text]
wiredDerivingModules =
  nub (map referenceModule (derivingReferenceList (primDerivingReferences (PackageId "aihc-prim"))))

-- | Every module whose type interface a compilation needs without an
-- import.
wiredInterfaceModules :: [Text]
wiredInterfaceModules = wiredTypeModules <> ["Control.Arrow", "Control.Exception.Base", "Control.Monad", "Data.Either", "GHC.IsList", "GHC.OverloadedLabels", "GHC.Records", "GHC.StaticPtr.Internal", "Type.Reflection.Literal"] <> wiredDerivingModules

-- | The scope of the functions that desugaring reaches without an import.
-- The argument is everything the unit can see, as 'preparedVisibleExports'
-- gives it.
builtinFunctionScope :: Package -> ModuleExports -> Builtins
builtinFunctionScope currentPackage visibleExports =
  builtins currentPackage visibleExports builtinFunctionModules

measureTime :: IO a -> IO (a, Word64)
measureTime action = do
  start <- stageClockNSec
  value <- action
  end <- stageClockNSec
  pure (value, end - start)

withOtherTime :: Word64 -> Word64 -> BackendPhaseTimings -> BackendPhaseTimings
withOtherTime started ended timings =
  timings
    { backendOtherNs = extra
    }
  where
    accounted = backendDesugarNs timings + backendOptimizeNs timings + backendGrinNs timings + backendNativeNs timings
    elapsed = ended - started
    extra
      | elapsed > accounted = elapsed - accounted
      | otherwise = 0

renderBackendPhaseTotals :: BackendPhaseTimings -> String
renderBackendPhaseTotals timings =
  unlines
    [ "desugar total: " <> renderDuration (backendDesugarNs timings),
      "optimize total: " <> renderDuration (backendOptimizeNs timings),
      "grin total: " <> renderDuration (backendGrinNs timings),
      "native total: " <> renderDuration (backendNativeNs timings),
      "other total: " <> renderDuration (backendOtherNs timings)
    ]

-- | Whether the interface merges of a compile verify the sides against
-- each other. The check costs a comparison of every fact two merged
-- interfaces share, so it runs under @--lint@ and nowhere else.
configMergeCheck :: ModuleCompileConfig -> MergeCheck
configMergeCheck config
  | compileLint config = CheckMergedFacts
  | otherwise = TrustMergedFacts

-- | Desugar the checked modules of a unit to System FC, lint it when asked,
-- and write it when a later build or a @--lto@ link reads it. This is the
-- last phase that sees the Haskell AST.
--
-- With @--coverage@, it also writes the @.mix@ file of each module. The
-- file names the source of the module, relative to the root of its
-- package.
--
-- The flag gives each interface the file with the digests of its parts,
-- see "Aihc.Cli.InterfaceReach".
desugarCheckedModules :: ModuleCompileConfig -> Bool -> (String -> IO ()) -> PackageId -> Fc.DesugarFacts -> (Text -> ModuleOutputPaths) -> (Text -> FilePath) -> Map.Map Text DesugarConfig -> [TcSyntax.Module] -> IO [FcModule]
desugarCheckedModules config withDigests verbose primIdentity interface outputPaths sourceFile desugarConfigs checkedModules = do
  let moduleNames = map (fromMaybe "Main" . TcSyntax.moduleName) checkedModules
  do
    let kinds = primKinds primIdentity
        -- A module the resolver did not report on keeps every name public.
        desugarConfig name =
          Map.findWithDefault (Fc.allPublicDesugarConfig kinds primIdentity) name desugarConfigs
        -- Each module is desugared against its own bindings; the rest of
        -- the unit reaches it through the interface.
        desugarResults =
          [ Fc.desugarModuleFcWith (desugarConfig name) (tcModuleBindings (primTcWiring primIdentity) checked) interface checked
          | (name, checked) <- zip moduleNames checkedModules
          ]
        desugarErrors =
          [ T.unpack name <> ": " <> err
          | (name, result) <- zip moduleNames desugarResults,
            err <- dsErrors result
          ]
    unless (all dsSuccess desugarResults) (ioError (userError ("FC generation failed: " <> unlines desugarErrors)))
    forM_ (zip moduleNames desugarResults) $ \(name, result) ->
      forM_ (dsCoverage result) $ \coverage -> do
        let path = outputMixPath (outputPaths name)
        createDirectoryIfMissing True (takeDirectory path)
        TIO.writeFile path (Coverage.renderMix (sourceFile name) coverage)
        verbose ("Write coverage boxes: " <> T.unpack name <> ", " <> show (length (Coverage.coverageBoxes coverage)) <> " boxes")
    -- The FC waits in memory for the backend, so equal names and types
    -- are made one object each before it is kept.
    let homes = [Just (Fc.OriginTop package name) | checked <- checkedModules, let (package, name) = Fc.resolvedModuleOrigin checked]
        -- A module that publishes an interface makes public the private
        -- values that the interface names and cannot copy.
        expose = if interfaces then Fc.exposeInterfaceHelpers primIdentity Fc.defaultInterfacePolicy else id
        fcModules = zipWith3 FcModule moduleNames homes (map (expose . Fc.shareProgram . dsProgram) desugarResults)
    fcErrors <-
      fmap concat $
        forM fcModules $ \fcModule -> do
          when lint (verbose ("Lint FC: " <> T.unpack (fcModuleName fcModule)))
          let errors = [(fcModuleName fcModule, err) | err <- Fc.lintProgram primIdentity (fcProgram fcModule)]
          when lint (void (evaluate (length errors)))
          pure errors
    let fcReport = ["    " <> T.unpack name <> ": " <> show err | (name, err) <- fcErrors]
    when lint $
      unless (null fcErrors) $
        ioError
          ( userError
              ( unlines
                  ( ["FC lint failed:"]
                      <> fcReport
                  )
              )
          )
    -- A @--lto@ build keeps the System FC of every module: it is what the
    -- executable compiles.
    when (keepCore || lto) (mapM_ writeFcModule fcModules)
    -- The interface of a module comes from the program of the desugarer,
    -- and not from the optimized program: the body that an INLINE pragma
    -- offers is the body of the source, as it is in GHC. The modules
    -- below this one read these files.
    when interfaces (mapM_ writeInterface fcModules)
    -- The FC is forced here so that no thunk into the checked AST leaves
    -- with it.
    evaluate (force fcModules)
  where
    keepCore = compileKeepCore config
    lint = compileLint config
    lto = compileLto config
    interfaces = compileModuleInterfaces config

    writeInterface fcModule = do
      let name = fcModuleName fcModule
          path = outputInterfacePath (outputPaths name)
          offered = Fc.moduleInterface primIdentity Fc.defaultInterfacePolicy (fcProgram fcModule)
          bytes = Fc.encodeProgram offered
      createDirectoryIfMissing True (takeDirectory path)
      BL.writeFile path bytes
      when withDigests $
        writeRecord (outputInterfaceDigestsPath (outputPaths name)) (interfaceDigests (bytesDigest bytes) offered)
      verbose ("Write FC interface: " <> T.unpack name <> ", " <> show (length (Fc.programDecls offered)) <> " declarations")

    writeFcModule fcModule = do
      let name = fcModuleName fcModule
          path = outputFcPath (outputPaths name)
      Fc.writeProgramFile path (fcProgram fcModule)
      verbose ("Write FC: " <> T.unpack name)

-- | Compile the System FC of a unit to objects, and its capi wrappers
-- beside them. Only the FC and the rendered wrappers come in: the frontend
-- state of the unit is gone.
--
-- The result also has the time of each FC step of each module, in the
-- order of the unit. The times are zero when the build prints no timings
-- and writes no timing report. See 'ModuleFcTimes'.
compileUnitFcModules :: PackageId -> ModuleCompileConfig -> CapiStubOptions -> (String -> IO ()) -> (Text -> ModuleOutputPaths) -> [Fc.Program] -> ModuleParts -> PendingBackend -> IO (BackendPhaseTimings, [CapiStubOutput], [ModuleFcTimes])
compileUnitFcModules primPackage config capiOptions verbose outputPaths interfaces moduleParts pending = do
  (optimizeNs, grinNs, nativeNs, nativeSteps, moduleTimes) <-
    if lto
      then pure (0, 0, 0, Map.empty, [])
      else do
        -- With @--print-timings@ and one capability, a full collection
        -- after each step gives the live heap. The time of these
        -- collections is not a part of the optimize stage.
        --
        -- With more capabilities, the build does no such collection. A
        -- full collection stops all the capabilities, thus each step of
        -- each other module waits for it, and its time includes the wait.
        -- With a collection after each step of each module, the reinstall
        -- of text took three times longer, and its native stage time
        -- became four times larger. Also, the live heap of a parallel
        -- build is the heap of all the units that compile at that time.
        probeNs <- newIORef 0
        capabilities <- getNumCapabilities
        let probe
              | printing && capabilities == 1 = do
                  (live, elapsed) <- measureTime liveHeapProbe
                  modifyIORef' probeNs (+ elapsed)
                  pure live
              | otherwise = noLiveProbe
        -- Each module is inlined on its own: the program is not known here.
        -- The modules of a unit are optimized in the order the unit holds
        -- them, and each one reads the interfaces of the modules it
        -- imports. A module of the same unit is in a cycle with this one,
        -- so it offers nothing: its own passes have not run.
        ((optimized, times), optimizeElapsed) <- measureTime . fmap unzip . forM (pendingFcModules pending) $ \fcModule -> do
          let name = fcModuleName fcModule
              grafted = Fc.graftIndexed index (fcProgram fcModule)
              env = Fc.PassEnv {Fc.envPrimPackage = primPackage, Fc.envHome = fcModuleHome fcModule, Fc.envRoots = Nothing, Fc.envImported = Fc.graftedExported grafted, Fc.envRemarks = compileRemarks config}
          unless (null interfaces) $
            verbose ("Graft FC interfaces: " <> T.unpack name <> ", " <> show (Set.size (Fc.graftedExported grafted) + Set.size (Fc.graftedPrivate grafted)) <> " values")
          -- The graft is lazy. With @--print-timings@, it is forced here,
          -- so that its time is not counted in the first pass.
          graft <-
            if printing
              then do
                (_, elapsed) <- measureTime (evaluate (force (Fc.graftedProgram grafted)))
                live <- probe
                pure (Just (elapsed, live))
              else pure Nothing
          -- The passes keep the names of the graft, and not its program,
          -- so that no pass keeps the first program in the heap.
          let graftedNames = grafted {Fc.graftedProgram = (Fc.graftedProgram grafted) {Fc.programDecls = []}}
          (program, finalGraft, passes) <- optimizeFcProgram env config probe verbose name (outputRemarksPath (outputPaths name)) (Just (index, graftedNames)) (Fc.graftedProgram grafted)
          let allGrafted = fromMaybe graftedNames finalGraft
          unless (null interfaces) $
            verbose ("Graft FC interfaces in all passes: " <> T.unpack name <> ", " <> show (Set.size (Fc.graftedExported allGrafted) + Set.size (Fc.graftedPrivate allGrafted)) <> " values")
          (stripped, stripElapsed) <- measureTimeWhen timed $ do
            let stripped = Fc.stripInterfaces primPackage allGrafted program
            lintOptimized primPackage config "strip interfaces" name stripped
            evaluate (force stripped)
          stripLive <- probe
          pure (fcModule {fcProgram = stripped}, ModuleFcTimes name graft passes (stripElapsed, stripLive))
        probed <- readIORef probeNs
        lowered <- compileFcModules primPackage config noLiveProbe verbose outputPaths moduleParts optimized
        pure (optimizeElapsed - min optimizeElapsed probed, lowerGrinNs lowered, lowerNativeNs lowered, lowerNativeSteps lowered, times)
  -- The wrappers are part of the native phase: they are the last sources the
  -- backend writes for a unit. The finish of the package compiles the
  -- wrappers of all its modules together; see 'compileCapiWrappers'.
  (capiOutputs, capiNs) <- measureTime (concat <$> mapM (uncurry buildCapiStub) (pendingCapiStubs pending))
  pure
    ( BackendPhaseTimings
        { backendDesugarNs = 0,
          backendOptimizeNs = optimizeNs,
          backendGrinNs = grinNs,
          backendNativeNs = nativeNs + capiNs,
          backendOtherNs = 0,
          backendNativeSteps = nativeSteps
        },
      capiOutputs,
      moduleTimes
    )
  where
    lto = compileLto config
    printing = isJust (compilePrintTimings config)
    timed = configTimesPasses config
    -- The modules of the unit read the same interfaces, so the unit
    -- indexes them one time.
    index = Fc.interfaceIndex primPackage interfaces

    -- The C wrappers of a module's capi imports are compiled beside its
    -- object and archived with it, so a module that declares none must leave
    -- no wrapper object behind for the archive to pick up.
    buildCapiStub name stub = do
      let paths = outputPaths name
      -- An earlier aihc compiled the wrappers of each module to their own
      -- object. Those objects are not part of a link now.
      mapM_ removeFileIfPresent [outputCapiObjectPath paths, outputCapiDependencyPath paths]
      case stub of
        Nothing -> do
          removeFileIfPresent (outputCapiSourcePath paths)
          pure []
        Just source -> do
          createDirectoryIfMissing True (takeDirectory (outputCapiSourcePath paths))
          TIO.writeFile (outputCapiSourcePath paths) source
          verbose ("Write capi wrappers: " <> T.unpack name)
          pure [CapiStubOutput name]

-- | Run the System FC passes of the plan on a program, in order. The
-- environment names the scope: the module of a per-module plan, or the
-- roots of a whole program. Each pass is logged under @--verbose@ and the
-- program is linted after each under @--lint@.
--
-- The passes come from the plan of the level; nothing here reads the
-- level. See @docs/optimization.md@.
--
-- The passes copy foreign calls, so the result gets the canonical foreign
-- call types: equal calls are equal values.
--
-- The result also has the time of each pass, in the order of the plan,
-- and the live heap that the probe gives after the pass.
-- The times are zero when the build prints no timings and writes no
-- timing report. The program is forced after each pass, so the work of a
-- pass is not counted in the pass that comes after it.
optimizeFcProgram :: Fc.PassEnv -> ModuleCompileConfig -> LiveProbe -> (String -> IO ()) -> Text -> FilePath -> Maybe (Fc.InterfaceIndex, Fc.Grafted) -> Fc.Program -> IO (Fc.Program, Maybe Fc.Grafted, [(Text, Word64, Maybe Word64)])
optimizeFcProgram env0 config probe verbose name remarksPath graft0 input = do
  (output, finalGraft, _, reports, times) <- foldM step (Fc.startPasses input, fmap snd graft0, env0, [], []) (compilePasses config)
  writeRemarks (reverse reports)
  pure (Fc.canonicalForeignCalls (finish (Fc.passProgram output)), finalGraft, reverse times)
  where
    -- The caller strips a program with a graft, and the strip prunes the
    -- imports. See 'Fc.stripInterfaces'.
    finish
      | isJust graft0 = id
      | otherwise = Fc.finishPasses (compilePasses config)
    primPackage = Fc.envPrimPackage env0
    timed = configTimesPasses config
    -- Before a pass that can copy an imported body, the offered bodies
    -- that the program reaches now come in. See 'Fc.graftMore'. The
    -- graft is part of the time of the pass.
    graftFor pass current@(state, grafted, env) =
      case (graft0, grafted) of
        (Just (index, _), Just earlier) ->
          let (env', grafted', state') = Fc.graftBeforePass index pass (env, earlier, state)
           in (state', Just grafted', env')
        _ -> current
    step (state0, grafted0, env1, reports, times) pass = do
      let (state, grafted, env) = graftFor pass (state0, grafted0, env1)
      -- Each state is evaluated completely before the next pass runs. A
      -- part that is not evaluated keeps the input and the state of its
      -- pass. See 'Fc.forcePassState'.
      -- Each pass starts an era of the heap census by era.
      nextHeapEra
      -- With the interfaces of the modules below, an inliner pass can
      -- also copy an offered body that the graft did not give.
      let runPass = maybe Fc.runPass (Fc.runGraftedPass . fst) graft0
          run = evaluate (runPass env {Fc.envRemarks = compileRemarks config} pass state) >>= \result@(next, _) -> result <$ evaluate (Fc.forcePassState next)
      ((state', report), elapsed) <- if timed then measureTime run else (,0) <$> run
      verbose (renderPassReport name report)
      -- The passes keep the imports that the program no longer reaches,
      -- and the lint rejects such an import, so the lint sees the program
      -- that the plan would give after this pass.
      lintOptimized primPackage config (T.unpack (Fc.reportPass report)) name (Fc.finishPasses [pass] (Fc.passProgram state'))
      -- The records are evaluated here, so that the list does not keep
      -- the state of each pass.
      let records = [Fc.remarkRecord name (Fc.reportPass report) (Fc.reportPhase report) (length reports) remark | compileRemarks config, remark <- Fc.reportRemarks report]
      -- A report of the inliner keeps the last state of the inliner
      -- until its remarks are read.
      () <$ evaluate (length records)
      -- The name comes from the pass and not from the report. Without
      -- --verbose, nothing evaluates the report, and the report keeps the
      -- programs before and after the pass until something reads it. A
      -- name from the report would keep the program of each pass for the
      -- rest of the build.
      let !label = Fc.passName pass
      -- The probe comes after the lint and the remarks, so it sees only
      -- what the next pass gets.
      live <- probe
      pure (state', grafted, env, records : reports, (label, elapsed, live) : times)
    -- With @--remarks@, the remarks of the passes go beside the artifacts
    -- of the unit. Without it, a file of an earlier build goes away: its
    -- remarks are not the decisions of this build.
    writeRemarks reports
      | compileRemarks config = do
          createDirectoryIfMissing True (takeDirectory remarksPath)
          TIO.writeFile remarksPath (Fc.renderRemarkFile (T.pack (renderOptimizationLevel (compileOptimization config))) name (concat reports))
          verbose ("Write remarks: " <> T.unpack name)
      | otherwise = do
          stale <- doesFileExist remarksPath
          when stale (removeFile remarksPath)

-- | Start the next era of the heap census by era. The compiler starts one
-- for each FC pass and for each backend phase: GRIN, the points-to
-- analysis, and the native object. The call adds one to a variable of the
-- runtime. It does not allocate and does not evaluate data, so it has no
-- cost when the census is off. See
-- docs/aihc-manual/src/developers/heap-eras.md.
--
-- Era zero means that the eras are off. The GHC runtime of a build without
-- profiling keeps the era at zero. Do not increment the era there: code
-- that GHC generates then writes the era into a header word that is not
-- there, and the program crashes. The aihc runtime starts the era at one.
nextHeapEra :: IO ()
nextHeapEra = do
  era <- getUserEra
  when (era > 0) (void (incrementUserEra 1))

-- | Whether a build measures the time of each FC pass: it prints timings,
-- or it writes a timing report. The measure reads the clock before and
-- after each pass. It forces nothing that the pass does not force.
configTimesPasses :: ModuleCompileConfig -> Bool
configTimesPasses config = isJust (compilePrintTimings config) || isJust (compileTimingReport config)

-- | Run the action. Measure its time only when the flag is set: else the
-- time is zero.
measureTimeWhen :: Bool -> IO a -> IO (a, Word64)
measureTimeWhen timed action
  | timed = measureTime action
  | otherwise = (,0) <$> action

-- | The time of each FC step of one module of a per-module build, and the
-- live heap after the step. A live heap is there only when the probe
-- measures it.
data ModuleFcTimes = ModuleFcTimes
  { moduleFcName :: !Text,
    -- | The graft of the interfaces. Only a build that prints timings
    -- forces the graft on its own. In other builds, the first pass does
    -- the work of the graft.
    moduleFcGraft :: !(Maybe (Word64, Maybe Word64)),
    -- | Each pass, in the order of the plan.
    moduleFcPasses :: ![(Text, Word64, Maybe Word64)],
    -- | The end of the passes and the strip of the interfaces.
    moduleFcStrip :: !(Word64, Maybe Word64)
  }

-- | The timing lines of the FC steps of one module of a per-module build.
-- Each line starts with the package and the module, because the units of a
-- parallel build print their lines in any order. A line has the live heap
-- after the step, in the form @(live heap 123.4 MiB)@. The total of the
-- passes has no live heap. In a parallel build, the live heap is the heap
-- of all the units that compile at that time.
renderModuleFcTimes :: Text -> ModuleFcTimes -> String
renderModuleFcTimes package times =
  unlines
    ( [line "graft FC interfaces" ns live | Just (ns, live) <- [moduleFcGraft times]]
        <> [line ("FC pass " <> T.unpack name) ns live | (name, ns, live) <- moduleFcPasses times]
        <> [ line "FC passes total" (sum [ns | (_, ns, _) <- moduleFcPasses times]) Nothing,
             uncurry (line "strip FC interfaces") (moduleFcStrip times)
           ]
    )
  where
    prefix = T.unpack package <> " " <> T.unpack (moduleFcName times) <> ": "
    line label ns live = prefix <> label <> ": " <> renderDuration ns <> maybe "" (\bytes -> " (live heap " <> renderLiveHeap bytes <> ")") live

-- | One log line for a pass: its name, the program, the sizes before and
-- after, and what else it counted.
renderPassReport :: Text -> Fc.PassReport -> String
renderPassReport name report =
  T.unpack (Fc.reportPass report)
    <> " FC: "
    <> T.unpack name
    <> ", size "
    <> show (Fc.reportBefore report)
    <> " -> "
    <> show (Fc.reportAfter report)
    <> (if T.null (Fc.reportDetail report) then "" else ", " <> T.unpack (Fc.reportDetail report))

lintOptimized :: PackageId -> ModuleCompileConfig -> String -> Text -> Fc.Program -> IO ()
lintOptimized primPackage config phase name program =
  when (compileLint config) $ do
    let errors = Fc.lintProgram primPackage program
    unless (null errors) (ioError (userError ("FC lint failed after " <> phase <> " " <> T.unpack name <> ":\n" <> unlines (map (("    " <>) . show) errors))))

-- | Run the heap points-to analysis on a GRIN program, apply the rewrites
-- that its result permits, and simplify the program again. The analysis
-- and its rewrites are logged under @--verbose@.
-- The probe gives the live heap after the analysis and after the
-- rewrites.
optimizeGrinPointsTo :: LiveProbe -> (String -> IO ()) -> Text -> Grin.GrinProgram -> IO (Grin.GrinProgram, PointsToFigures)
optimizeGrinPointsTo probe verbose name program = do
  (analysis, analysisNs) <- measureTime (evaluate (Grin.analyzePointsTo program) >>= traverse evaluate)
  (analysisLive, analysisProbeNs) <- measureTime probe
  case analysis of
    Nothing -> do
      verbose ("points-to GRIN: " <> T.unpack name <> ", skipped: the program holds a form that the analysis does not model")
      pure (program, PointsToFigures analysisNs analysisLive 0 Nothing analysisProbeNs)
    Just result -> do
      ((optimized, rewrites), rewriteNs) <- measureTime $ do
        let (rewritten, counts) = Grin.rewriteWithPointsTo result program
        finished <- either (ioError . userError . ("GRIN points-to rewrite failed: " <>)) pure (Grin.finishGrinProgram rewritten)
        arrays <- either (ioError . userError . ("GRIN array loop rewrite failed: " <>)) pure (Grin.finishGrinProgram (Grin.optimizeArrayLoops finished))
        bundled <- either (ioError . userError . ("GRIN argument bundle rewrite failed: " <>)) pure (Grin.finishGrinProgram (Grin.bundleFetchedArguments arrays))
        (,) bundled <$> evaluate counts
      verbose (renderPointsToReport name (Grin.pointsToStats result) rewrites analysisNs rewriteNs)
      (rewriteLive, rewriteProbeNs) <- measureTime probe
      pure (optimized, PointsToFigures analysisNs analysisLive rewriteNs rewriteLive (analysisProbeNs + rewriteProbeNs))

-- | The time and the live heap of the points-to analysis and of its
-- rewrites, and the time of the probes.
data PointsToFigures = PointsToFigures !Word64 !(Maybe Word64) !Word64 !(Maybe Word64) !Word64

-- | One log line for the points-to analysis: how long the analysis and the
-- rewrites took, how much work the solver did, and the number of rewrites
-- of each kind.
renderPointsToReport :: Text -> Grin.PointsToStats -> Grin.PointsToRewrites -> Word64 -> Word64 -> String
renderPointsToReport name stats rewrites analysisNs rewriteNs =
  "points-to GRIN: "
    <> T.unpack name
    <> ", analysis "
    <> renderDuration analysisNs
    <> " ("
    <> show (Grin.statsIterations stats)
    <> " iterations, "
    <> show (Grin.statsVariables stats)
    <> " variables, "
    <> show (Grin.statsSetNodes stats)
    <> " set nodes, "
    <> show (Grin.statsLocations stats)
    <> " locations, "
    <> show (Grin.statsSharedLocations stats)
    <> " shared, "
    <> show (Grin.statsSingleEntryThunks stats)
    <> " single-entry thunks, "
    <> show (Grin.statsWidenedNodes stats)
    <> " widened, "
    <> show (Grin.statsMergedNodes stats)
    <> " merged), rewrites "
    <> renderDuration rewriteNs
    <> " ("
    <> show (Grin.rewritesDeadAlternatives rewrites)
    <> " dead alternatives, "
    <> show (Grin.rewritesEvaluatedEvals rewrites)
    <> " evals of values, "
    <> show (Grin.rewritesDirectCalls rewrites)
    <> " direct calls, "
    <> show (Grin.rewritesSingleEntryEvals rewrites)
    <> " single-entry evals, "
    <> show (Grin.rewritesFetchedCases rewrites)
    <> " fetched cases)"

-- | Give the live heap at the end of a phase, or nothing.
type LiveProbe = IO (Maybe Word64)

-- | The probe of a build that does not measure the live heap. It does
-- nothing.
noLiveProbe :: LiveProbe
noLiveProbe = pure Nothing

-- | The probe of a build that measures the live heap: a full collection.
-- See 'measureLiveHeap'.
liveHeapProbe :: LiveProbe
liveHeapProbe = Just <$> measureLiveHeap

-- | The time of each phase of 'compileFcModules', in nanoseconds, and the
-- live heap in bytes at the end of each phase. A live heap is there only
-- when the probe measures it.
data LowerTimings = LowerTimings
  { -- | The GRIN phase. It includes the points-to analysis and its rewrites.
    lowerGrinNs :: !Word64,
    lowerPointsToAnalysisNs :: !Word64,
    lowerPointsToRewriteNs :: !Word64,
    -- | Lir, the native source, and the object of the target.
    lowerNativeNs :: !Word64,
    -- | The live heap after the whole GRIN phase, thus after the
    -- points-to rewrites too.
    lowerGrinLive :: !(Maybe Word64),
    lowerPointsToAnalysisLive :: !(Maybe Word64),
    lowerPointsToRewriteLive :: !(Maybe Word64),
    lowerNativeLive :: !(Maybe Word64),
    -- | The time of each step of the native phase, a part of
    -- 'lowerNativeNs'. It is empty when the build reports no timings.
    lowerNativeSteps :: !(Map.Map NativeStep Word64)
  }

-- | The times of two sets of modules add. The live heap of the sum is the
-- larger one.
instance Semigroup LowerTimings where
  LowerTimings a b c d e f g h i <> LowerTimings a' b' c' d' e' f' g' h' i' =
    LowerTimings (a + a') (b + b') (c + c') (d + d') (max e e') (max f f') (max g g') (max h h') (Map.unionWith (+) i i')

instance Monoid LowerTimings where
  mempty = LowerTimings 0 0 0 0 Nothing Nothing Nothing Nothing Map.empty

-- | Lower System FC modules to objects: GRIN, then Lir, then the object of
-- the target. A module with no declarations gets an empty object. Returns
-- the time of each phase. The object backends write a large module in
-- parts. The additional threads of the parts of a build use only the slots
-- that no task of the graph uses. Thus the parts do not delay other
-- modules, and the last large modules of a build use all the slots. The
-- object does not depend on the threads. See 'compileGrinToFor'.
compileFcModules :: PackageId -> ModuleCompileConfig -> LiveProbe -> (String -> IO ()) -> (Text -> ModuleOutputPaths) -> ModuleParts -> [FcModule] -> IO LowerTimings
compileFcModules primPackage config probe verbose outputPaths moduleParts = foldM compileOne mempty
  where
    keepGrin = compileKeepGrin config
    keepNative = compileKeepNative config
    -- The Lir text is written for @--keep-lir@, and on a target whose
    -- native source is that same text for @--keep-native@ as well.
    keepLir = keepsLirText config
    target = compileTarget config
    -- An @-Os@ build asks LLVM for small code; see 'Llvm.CodeGoal'.
    codeGoal = if compileOptimization config == Os then Llvm.SmallCode else Llvm.FastCode
    -- Only an @-O2@ build copies small continuations into their callers.
    -- The other levels do not, because the copies make the code larger. An
    -- @-O0@ or @-O1@ build also does not copy the fast paths of evaluation
    -- into each force site. At @-O1@, the two copies took more time to
    -- compile than they saved in the compiler. See
    -- 'Lower.lowerInlineForce'.
    lirSettings = Lower.ModuleSettings (compileCheckPrimBounds config) (compileProfileAllocations config) (compileTicky config) (compileProfile config) (compileInfoTableMap config) (compileOptimization config == O2) (compileOptimization config `elem` [O2, Os]) (compileDebugSymbols config) (compileProfile config) (compileOptimization config /= O0) (compileFuzz config)
    -- Only the name and the program of the module go to the lowering.
    -- After the lowering, nothing refers to the module, so the collector
    -- can free its System FC while GRIN, Lir, and the object are made. An
    -- observer keeps the System FC, because it receives it.
    compileOne total fcModule = do
      let !name = fcModuleName fcModule
          program = fcProgram fcModule
      timings <-
        if null (Fc.programDecls program)
          then do
            (_, elapsed) <- measureTime (writeEmptyModule name)
            pure mempty {lowerNativeNs = elapsed}
          else do
            let !observeFc = (\observe plain cps gc -> observe (phaseOutput name program plain cps gc)) <$> compileObserver config
            ((plainProgram, cpsProgram, gcProgram, PointsToFigures analysisNs analysisLive rewriteNs rewriteLive probeNs), grinElapsed) <- measureTime (lowerGrinModule name program)
            -- The probes of the points-to phases ran in the GRIN time, so
            -- their time is removed from it.
            grinLive <- probe
            forM_ observeFc $ \observe -> observe plainProgram cpsProgram gcProgram
            nextHeapEra
            steps <- if configTimesPasses config then Just <$> newNativeSteps stageClockNSec else pure Nothing
            (_, nativeElapsed) <- measureTime (writeModule steps name gcProgram)
            nativeLive <- probe
            stepTimes <- maybe (pure []) readNativeSteps steps
            pure (LowerTimings (grinElapsed - min grinElapsed probeNs) analysisNs rewriteNs nativeElapsed grinLive analysisLive rewriteLive nativeLive (Map.fromList stepTimes))
      pure $! total <> timings

    phaseOutput name program plainProgram cpsProgram gcProgram =
      ObservedPhases
        PhaseOutput
          { phasePackage = Nothing,
            phaseModule = name,
            phaseFc = program,
            phaseGrin = plainProgram,
            phaseCpsGrin = Grin.cpsGrinProgram cpsProgram,
            phaseGcGrin = gcProgram,
            phaseLirSettings = lirSettings
          }

    writeModule steps name gcProgram = do
      let paths = outputPaths name
      createDirectoryIfMissing True (takeDirectory (outputObjectPath paths))
      wroteSource <- compileGrinToFor (compileCodeModel config) (Just moduleParts) steps (compileLint config) lirSettings codeGoal target (if keepLir then Just (outputLirPath paths) else Nothing) gcProgram (outputNativePath paths) (outputObjectPath paths)
      when keepLir (verbose ("Write Lir: " <> T.unpack name))
      when wroteSource (verbose ("Write native source: " <> T.unpack name))
      when wroteSource $ do
        (compiler, arguments) <- backendCompiler target
        -- A @--lto@ build of the LLVM target compiles the program to
        -- bitcode, and the link optimizes it with the runtime; see
        -- 'llvmLtoArguments'.
        let levelArguments = [optimizationArgument (compileOptimization config) | target == Llvm] <> llvmLtoArguments target (compileLto config)
        runTool compiler (arguments <> levelArguments <> ["-c", outputNativePath paths, "-o", outputObjectPath paths])
        unless keepNative (removeFile (outputNativePath paths))
      verbose ("Write object: " <> T.unpack name)

    writeEmptyModule name = do
      let paths = outputPaths name
      createDirectoryIfMissing True (takeDirectory (outputObjectPath paths))
      BS.writeFile (outputObjectPath paths) ""
      when (compileKeepGrin config) $ do
        writeFile (outputGrinPath paths) ""
        writeFile (outputCpsGrinPath paths) ""
        writeFile (outputGcGrinPath paths) ""
      when keepLir (writeFile (outputLirPath paths) "")
      when keepNative (writeFile (outputNativePath paths) "")
      verbose ("Write empty object: " <> T.unpack name)

    lowerGrinModule name program = do
      let paths = outputPaths name
      verbose ("Lower GRIN: " <> T.unpack name)
      nextHeapEra
      loweredProgram <- either (ioError . userError . ("GRIN generation failed: " <>)) pure (Grin.lowerProgram primPackage program)
      (plainProgram, pointsTo) <-
        if compileGrinPointsTo config
          then nextHeapEra >> optimizeGrinPointsTo probe verbose name loweredProgram
          else pure (loweredProgram, PointsToFigures 0 Nothing 0 Nothing 0)
      when (compileLint config) $ do
        let plainErrors = Grin.lintProgram plainProgram
        unless (null plainErrors) (ioError (userError ("GRIN lint failed in " <> T.unpack name <> ": " <> show plainErrors)))
      when keepGrin $ do
        writeGrinFile (outputGrinPath paths) plainProgram
        verbose ("Write GRIN: " <> T.unpack name)
      cpsProgram <- either (ioError . userError . ("CPS-GRIN generation failed: " <>) . show) pure (Grin.toCpsGrin plainProgram)
      when keepGrin $ do
        writeGrinFile (outputCpsGrinPath paths) (Grin.cpsGrinProgram cpsProgram)
        verbose ("Write CPS-GRIN: " <> T.unpack name)
      -- The program is evaluated here, so that its time is GRIN time and not
      -- native time.
      gcProgram <- evaluate (Grin.mergeIdenticalFunctions (Grin.lowerGc cpsProgram))
      when (compileLint config) $ do
        let gcErrors = Grin.lintGcProgram gcProgram
        unless (null gcErrors) (ioError (userError ("GC-GRIN lint failed in " <> T.unpack name <> ": " <> show gcErrors)))
      when keepGrin $ do
        writeGrinFile (outputGcGrinPath paths) (Grin.gcGrinProgram gcProgram)
        verbose ("Write GC-GRIN: " <> T.unpack name)
      pure (plainProgram, cpsProgram, gcProgram, pointsTo)

    writeGrinFile path program = do
      createDirectoryIfMissing True (takeDirectory path)
      writeFile path (withFinalNewline (renderString (layoutPretty defaultLayoutOptions (Grin.prettyProgram program))))

moduleOutputPaths :: FilePath -> NativeTarget -> Text -> ModuleOutputPaths
moduleOutputPaths storePath target name =
  ModuleOutputPaths
    { outputFcPath = directory </> Fc.programFileName,
      outputRemarksPath = directory </> Fc.remarkFileName,
      outputInterfacePath = directory </> Fc.interfaceFileName,
      outputInterfaceDigestsPath = interfaceDigestsPath (directory </> Fc.interfaceFileName),
      outputGrinPath = directory </> "plain.grin",
      outputCpsGrinPath = directory </> "cps.grin",
      outputGcGrinPath = directory </> "gc.grin",
      outputLirPath = objectPath <> ".lir",
      outputNativePath = objectPath <> nativeSourceExtension target,
      outputObjectPath = objectPath,
      outputCapiSourcePath = capiPath <> ".c",
      outputCapiObjectPath = capiPath <> ".o",
      outputCapiDependencyPath = capiPath <> ".d",
      outputMixPath = storePath </> coverageDirectory </> Coverage.mixFileName name
    }
  where
    directory = storePath </> moduleNameDirectory name
    objectPath = directory </> T.unpack name <> ".o"
    capiPath = directory </> T.unpack name <> ".capi"

-- | The file with the digests of the parts of an interface, next to the
-- interface.
interfaceDigestsPath :: FilePath -> FilePath
interfaceDigestsPath interface = takeDirectory interface </> "interface.digests.cbor"

withFinalNewline :: String -> String
withFinalNewline rendered
  | "\n" `isSuffixOf` rendered = rendered
  | otherwise = rendered <> "\n"

-- | A module that has capi wrappers. The unit writes the C source of the
-- wrappers, and 'compileCapiWrappers' compiles it.
newtype CapiStubOutput = CapiStubOutput
  { capiStubModule :: Text
  }
  deriving (Eq, Show)

-- | The include directories and options of a package, which its capi wrappers
-- are compiled with just as its own C sources are.
capiStubOptions :: [HackageCabal.FileInfo] -> HackageCabal.CCompileInfo -> CapiStubOptions
capiStubOptions files info =
  CapiStubOptions
    { capiStubIncludeDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files <> HackageCabal.cCompileIncludeDirs info),
      capiStubCcOptions = HackageCabal.cCompileCcOptions info <> HackageCabal.cCompileGhcCcOptions info
    }

-- | Public headers stay inside the package when its temporary directory moves.
packageHeaderDirectory :: FilePath -> FilePath
packageHeaderDirectory root = root </> "include"

-- | Search package headers before dependency headers.
appendIncludeDirs :: [FilePath] -> HackageCabal.FileInfo -> HackageCabal.FileInfo
appendIncludeDirs directories file =
  file {HackageCabal.fileInfoIncludeDirs = nub (HackageCabal.fileInfoIncludeDirs file <> directories)}

-- | Use only headers that each dependency installed for this target.
dependencyIncludeDirs :: [InstalledPackage] -> IO [FilePath]
dependencyIncludeDirs dependencies =
  filterM doesDirectoryExist (map (packageHeaderDirectory . installStorePath . installedResult) dependencies)

-- | The include directories outside the store that the dependencies name,
-- such as the directory of @libpq-fe.h@ that the configure script of
-- @postgresql-libpq-configure@ finds. Cabal gives these directories to the
-- C compiles and to hsc2hs of each dependent package. A directory that does
-- not exist is left out.
dependencyExternalIncludeDirs :: [InstalledPackage] -> IO [FilePath]
dependencyExternalIncludeDirs dependencies =
  filterM doesDirectoryExist (nub [T.unpack directory | dependency <- dependencies, directory <- packageManifestIncludeDirs (installedManifest dependency)])

-- | The include directories of a package that are outside its source
-- directory and outside the output of its configure script. These are the
-- absolute include directories of its Cabal file, of the buildinfo of its
-- configure script, and of pkg-config. A directory inside the package is
-- private: a dependent package sees only the headers the package installs.
externalIncludeDirs :: FilePath -> Maybe FilePath -> HackageCabal.CCompileInfo -> [FilePath]
externalIncludeDirs root configured info =
  [ directory
  | directory <- HackageCabal.cCompileIncludeDirs info,
    isAbsolute directory,
    not (any (`containsPath` directory) (root : maybe [] pure configured))
  ]
  where
    containsPath parent child =
      let parentParts = splitDirectories (normalise parent)
       in parentParts == take (length parentParts) (splitDirectories (normalise child))

-- | Header changes in local dependencies invalidate C and hsc2hs outputs.
includeDirectoriesHash :: [FilePath] -> IO String
includeDirectoriesHash directories = do
  -- Each file is named by its path in its include directory, which is the
  -- name an @#include@ line gives, and by the place of that directory in
  -- the search order. The place of the store is not a part.
  hashes <- forM (zip [0 :: Int ..] directories) $ \(index, directory) -> do
    files <- directoryFiles directory
    hash <- sourceFilesHash directory files
    pure (BS8.pack (show index <> ":" <> hash))
  pure (stableHash hashes)
  where
    directoryFiles directory = do
      names <- listDirectory directory
      concat
        <$> forM
          names
          ( \name -> do
              let path = directory </> name
              isDirectory <- doesDirectoryExist path
              if isDirectory then directoryFiles path else pure [path]
          )

-- | Copy declared public headers. Generated include directories take precedence.
installPackageHeaders :: FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO ()
installPackageHeaders root storePath info = do
  headers <- forM (HackageCabal.cCompileInstallIncludes info) $ \header -> do
    unless (isRelative header && ".." `notElem` splitDirectories header) $
      ioError (userError ("Install header path is invalid: " <> header))
    candidates <- filterM doesFileExist [directory </> header | directory <- HackageCabal.cCompileIncludeDirs info <> [root]]
    case candidates of
      [] -> ioError (userError ("Install header is absent: " <> header))
      source : _ -> (header,) <$> BS.readFile source
  let output = packageHeaderDirectory storePath
  exists <- doesDirectoryExist output
  when exists (removeDirectoryRecursive output)
  forM_ headers $ \(header, bytes) -> do
    let path = output </> header
    createDirectoryIfMissing True (takeDirectory path)
    BS.writeFile path bytes

-- | What the capi wrappers of a unit add to its recorded backend outputs.
capiStubPaths :: NativeTarget -> [CapiStubOutput] -> [FilePath]
capiStubPaths target outputs =
  [ path
  | output <- outputs,
    let paths = moduleOutputPaths "" target (capiStubModule output),
    path <- [outputCapiSourcePath paths]
  ]

removeFileIfPresent :: FilePath -> IO ()
removeFileIfPresent path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | Compile the @c-sources@, the @cxx-sources@, and the Lir units of a
-- package into its @cbits@ directory. A link takes every object of the
-- runtime there as it is, so the units of the runtime reach a program
-- whether or not a symbol of theirs is referenced before them. The archive
-- of the package also holds the objects.
--
-- A C++ source goes through the same driver as C++, with the @cxx-options@
-- of the package in place of its @cc-options@. As in GHC, the suffix of a
-- file in @cxx-sources@ selects its language: see 'cxxSourceLanguage'. The objects need the C++
-- standard library, which the link adds for a package whose manifest says
-- it has C++ sources; a target without that library refuses the package
-- here rather than at the link of every program that depends on it.
--
-- A @--lto@ build of the LLVM target compiles every object here to bitcode,
-- so that the link optimizes the runtime and the C of the packages with the
-- program; see 'llvmLtoArguments'.
--
-- A @--profile@ build gives each heap object an era word. The C sources
-- then get the define of 'Lower.heapErasCArguments', and the Lir sources
-- get the constant of 'Lower.runtimeLirUnit'. Only the runtime reads
-- them. The store keeps the packages of such a build apart, because the
-- name of the store entry has the profile: see 'profileKeyParts'.
compilePackageCFiles :: NativeTarget -> OptimizationLevel -> Bool -> Bool -> FilePath -> (String -> IO ()) -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO [FilePath]
compilePackageCFiles target level lto heapEras headerDirectory verbose packageRoot storePath info
  | not (hasForeignCompiles info) && null (HackageCabal.cCompileLirSources info) = pure []
  | otherwise = do
      (compiler, compiles) <- foreignCompiles target level lto heapEras headerDirectory packageRoot storePath info
      unless (null (HackageCabal.cCompileCxxSources info)) $
        either (ioError . userError) (const (pure ())) (cxxStandardLibraryArguments target)
      let objectRoot = storePath </> "cbits"
      createDirectoryIfMissing True objectRoot
      objects <- forEachForeignCompile compiles $ \compile -> do
        let source = foreignCompileSource compile
            object = objectRoot </> cObjectFileName (makeRelative packageRoot source)
        exists <- doesFileExist source
        unless exists (ioError (userError (foreignCompileKind compile <> " source is absent: " <> source)))
        verbose ("Compile " <> foreignCompileKind compile <> " source: " <> source)
        runTool compiler (foreignCompileArguments compile <> ["-c", source, "-o", object])
        pure object
      lirObjects <- forM (HackageCabal.cCompileLirSources info) $ \source -> do
        exists <- doesFileExist source
        unless exists (ioError (userError ("Lir source is absent: " <> source)))
        loaded <- either (ioError . userError . Lir.renderLoadError) pure =<< Lir.loadModule source
        lirModule <- either (ioError . userError . show) pure (Lower.runtimeLirUnit (lowerTargetFor target) heapEras loaded)
        -- A unit of constants alone is there to be included by the others
        -- and has no object.
        if lirModuleDefinesCode lirModule
          then do
            let object = objectRoot </> cObjectFileName (makeRelative packageRoot source)
            verbose ("Compile Lir source: " <> source)
            compileLirObject lto target (dropExtension (takeFileName object)) lirModule objectRoot object
            pure (Just object)
          else pure Nothing
      pure (objects <> catMaybes lirObjects)

-- | One run of the C compiler driver for a foreign source of a package.
data ForeignCompile = ForeignCompile
  { foreignCompileKind :: !String,
    foreignCompileSource :: !FilePath,
    -- | The arguments without the source and the output.
    foreignCompileArguments :: ![String]
  }

-- | Whether the package has sources for the C compiler driver.
hasForeignCompiles :: HackageCabal.CCompileInfo -> Bool
hasForeignCompiles info = not (null (HackageCabal.cCompileSources info) && null (HackageCabal.cCompileCxxSources info) && null (HackageCabal.cCompileAsmSources info))

-- | The C compiler driver, and its runs for the C, C++, and assembly
-- sources of a package.
foreignCompiles :: NativeTarget -> OptimizationLevel -> Bool -> Bool -> FilePath -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO (FilePath, [ForeignCompile])
foreignCompiles target level lto heapEras headerDirectory packageRoot storePath info = do
  (compiler, targetArguments) <- backendCompiler target
  sysrootIncludes <- wasmSysrootIncludeArguments target
  let includeArguments =
        sysrootIncludes
          <> ["-I" <> directory | directory <- HackageCabal.cCompileIncludeDirs info]
          <> ["-I" <> headerDirectory]
          -- A source is named relative to the package root, and a
          -- header relative to its directory, so that the objects do
          -- not depend on where the package and the store are.
          <> filePrefixMapArguments [packageRoot, storePath, headerDirectory]
      -- GHC gives @ghcversion.h@ to each compile of a C or C++ source.
      -- Thus a source such as @cbits/timeUtils.c@ of @old-time@ sees
      -- @__GLASGOW_HASKELL__@.
      versionArguments = ["-include", headerDirectory </> "ghcversion.h"]
      ltoArguments = llvmLtoArguments target lto
      cOptions = HackageCabal.cCompileCcOptions info <> HackageCabal.cCompileGhcCcOptions info
      cArguments =
        targetArguments
          <> handwrittenCArguments level
          <> ltoArguments
          <> cOptions
          <> handwrittenCOverrideArguments level
          <> [argument | heapEras, argument <- Lower.heapErasCArguments]
          <> Lower.pointerTagCArguments (lowerTargetFor target)
          <> includeArguments
          <> versionArguments
      cxxArguments source =
        let language = cxxSourceLanguage source
            options
              | foreignLanguageIsCxx language = HackageCabal.cCompileCxxOptions info <> HackageCabal.cCompileGhcCxxOptions info
              | otherwise = cOptions
         in targetArguments
              <> handwrittenCArguments level
              <> ltoArguments
              <> options
              <> handwrittenCOverrideArguments level
              <> includeArguments
              <> versionArguments
              <> ["-x", foreignLanguageName language]
      -- The assembly has no LLVM bitcode form, so it gets no LTO arguments.
      asmArguments = targetArguments <> HackageCabal.cCompileCcOptions info <> includeArguments
  pure
    ( compiler,
      [ForeignCompile "C" source cArguments | source <- HackageCabal.cCompileSources info]
        <> [ForeignCompile "C++" source (cxxArguments source) | source <- HackageCabal.cCompileCxxSources info]
        <> [ForeignCompile "assembly" source asmArguments | source <- HackageCabal.cCompileAsmSources info]
    )

-- | Do an action for each compile. The sources are independent, and a
-- package such as @crypton@ has many. Thus the actions run in parallel,
-- with a maximum of one tool for each capability, as 'preprocessPackage'
-- does.
forEachForeignCompile :: [ForeignCompile] -> (ForeignCompile -> IO a) -> IO [a]
forEachForeignCompile compiles action = do
  capabilities <- getNumCapabilities
  limit <- newQSem (max 1 capabilities)
  mapConcurrently (bracket_ (waitQSem limit) (signalQSem limit) . action) compiles

-- | The digest of the files that the foreign sources of a local package
-- include, without the headers of the system. It is empty when there are
-- no such files.
--
-- The C compiler gives the list of the files, so the list has the files
-- that a macro names and the headers that the configure script wrote. A
-- file in the package directory keeps the list with the digest of each
-- file. Thus, a build with no change does not start the C compiler. The
-- digest must be known before the C sources compile, because it is a part
-- of the key of the splices that can call them.
--
-- If the C compiler gives no list, the digest is empty. The compile of the
-- source then reports the error. A build without code can continue.
foreignHeadersHash :: ModuleCompileConfig -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO String
foreignHeadersHash config root storePath info
  | not (hasForeignCompiles info) = pure ""
  | otherwise = do
      listed <- try list
      case listed of
        Right headers -> digestOf headers
        Left (failure :: IOException) -> do
          compileVerbose config ("No list of the included files: " <> show failure)
          removeFileIfExists stampPath
          pure ""
  where
    stampPath = storePath </> "foreign-headers.hash"
    list = do
      (compiler, compiles) <- foreignCompiles (compileTarget config) (compileOptimization config) (compileLto config) (compileProfile config) (compileHeaderDirectory config) root storePath info
      sources <- mapM (BS.readFile . foreignCompileSource) compiles
      let inputsHash = stableHash (BS8.pack (backendOptionsKey config) : BS8.pack (show [(foreignCompileSource compile, foreignCompileArguments compile) | compile <- compiles]) : sources)
      recorded <- fmap lines <$> readStampText stampPath
      current <- case recorded of
        Just (first : headers) | first == inputsHash -> do
          let entries = [(drop 1 header, hash) | line <- headers, let (hash, header) = break (== ' ') line]
          digests <- mapM (fileHash . fst) entries
          pure (if digests == map (Just . snd) entries then Just entries else Nothing)
        _ -> pure Nothing
      case current of
        Just entries -> pure entries
        Nothing -> do
          createDirectoryIfMissing True storePath
          -- Assembly in a @.s@ file has no preprocessor step.
          included <- forEachForeignCompile (filter ((/= ".s") . takeExtension . foreignCompileSource) compiles) $ \compile -> do
            let source = foreignCompileSource compile
                dependency = storePath </> "foreign-headers-" <> map (\c -> if c == '/' then '-' else c) (cObjectFileName (makeRelative root source)) <.> "d"
            runTool compiler (foreignCompileArguments compile <> ["-MM", "-MF", dependency, source])
            text <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            own <- canonicalizePath source
            filter (/= own) <$> mapM canonicalizePath (parseDependencyFile text)
          entries <- forM (sortOn id (nub (concat included))) $ \header -> (,) header . stableHash . pure <$> BS.readFile header
          writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- entries]))
          pure entries
    fileHash path = do
      exists <- doesFileExist path
      if exists then Just . stableHash . pure <$> BS.readFile path else pure Nothing
    -- The digest has no absolute path, because it goes into stamps that
    -- other build roots use.
    digestOf [] = pure ""
    digestOf entries = do
      roots <- mapM canonicalizePath [storePath, root]
      let name path = case [relative | directory <- roots, let relative = makeRelative directory path, isRelative relative] of
            relative : _ -> relative
            [] -> takeFileName path
      pure (stableHash (concat [[TE.encodeUtf8 (T.pack (name path)), BS8.pack hash] | (path, hash) <- entries]))

-- | A language that the C compiler driver compiles.
data ForeignLanguage = LanguageC | LanguageCxx | LanguageObjectiveC | LanguageObjectiveCxx

-- | The name of the language for the @-x@ argument of the driver.
foreignLanguageName :: ForeignLanguage -> String
foreignLanguageName language =
  case language of
    LanguageC -> "c"
    LanguageCxx -> "c++"
    LanguageObjectiveC -> "objective-c"
    LanguageObjectiveCxx -> "objective-c++"

-- | Whether the language is a C++ language. GHC gives the @cxx-options@ to
-- a C++ language and the @cc-options@ to the other languages.
foreignLanguageIsCxx :: ForeignLanguage -> Bool
foreignLanguageIsCxx language =
  case language of
    LanguageCxx -> True
    LanguageObjectiveCxx -> True
    LanguageC -> False
    LanguageObjectiveC -> False

-- | The language of a file in @cxx-sources@. GHC selects the language of
-- a file from its suffix, not from the field. Thus, a @.m@ file is
-- Objective-C, as in @hfsevents@. A file with a different suffix is C++.
cxxSourceLanguage :: FilePath -> ForeignLanguage
cxxSourceLanguage source =
  case takeExtension source of
    ".c" -> LanguageC
    ".m" -> LanguageObjectiveC
    ".mm" -> LanguageObjectiveCxx
    _ -> LanguageCxx

-- | Run the configure script of a @build-type: Configure@ package, and
-- return the directory that holds its outputs. A package without a script
-- has no such directory.
--
-- Cabal runs the script in the package directory, so the generated headers
-- land beside their templates. Here the source tree is shared by every
-- target -- a Hackage release is unpacked once into the cache -- while the
-- answers configure finds are per target, so the script runs out of tree.
-- Autoconf supports this: the outputs of @AC_CONFIG_HEADERS@ and
-- @AC_CONFIG_FILES@ are written relative to the working directory and
-- @srcdir@ is derived from the script path.
--
-- The directory is under the cache root, and its name is the package and
-- the hash of what the outputs depend on. An earlier run with the same
-- hash wrote a stamp, and then the script does not run again. A lock file
-- beside the directory stops two installs that share the cache root from
-- running the same script in the same directory.
--
-- The script sees the C compiler of the target, so its feature tests answer
-- for the target rather than the host.
runConfigureScript :: ModuleCompileConfig -> FilePath -> PackageInputs -> IO (Maybe FilePath)
runConfigureScript config cacheRoot inputs =
  forM (inputConfigureScript inputs) $ \script -> do
    inputsHash <- configureInputsHash config script
    let (package, _, _) = packageUnitIdentity inputs
        directory = cacheRoot </> (T.unpack package <> "-" <> take 16 inputsHash)
        stampPath = directory </> "configure.hash"
    createDirectoryIfMissing True cacheRoot
    withFileLock (directory <.> "lock") $ do
      previous <- readStampText stampPath
      if previous == Just inputsHash
        then verbose ("Reuse configure: " <> directory)
        else do
          (executable, arguments, environment) <- configureCommand (compileTarget config) (compileOptimization config) script
          exists <- doesDirectoryExist directory
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          verbose ("Configure: " <> unwords (executable : arguments))
          runToolIn directory environment executable arguments
            `finally` moveConfigureLogs verbose directory (takeFileName directory)
          BS8.writeFile stampPath (BS8.pack inputsHash)
    pure directory
  where
    verbose = compileVerbose config

-- | Move the logs of a configure run out of its directory, to the cache
-- directory of aihc. Autoconf writes the load average, the host name, the
-- date and absolute paths into @config.log@ and @config.status@. The
-- configure directory of a store package is a part of the store, and two
-- builds of one plan must give the same store. Nothing reads the logs
-- again, so they go where a user can read them after a failure.
--
-- The cache directory can be absent or read-only, for example in a build
-- sandbox. Then the logs are deleted: a log is not a reason for an install
-- to fail.
moveConfigureLogs :: (String -> IO ()) -> FilePath -> FilePath -> IO ()
moveConfigureLogs verbose directory name =
  forM_ ["config.log", "config.status"] $ \logName -> do
    let source = directory </> logName
    exists <- doesFileExist source
    when exists $ do
      copied <- try $ do
        logRoot <- getXdgDirectory XdgCache ("aihc" </> "logs" </> "configure" </> name)
        createDirectoryIfMissing True logRoot
        copyFile source (logRoot </> logName)
        pure (logRoot </> logName)
      removeFile source
      case copied of
        Right destination -> verbose ("Configure log: " <> destination)
        Left (failure :: IOException) -> verbose ("Configure log not kept: " <> source <> ": " <> show failure)

-- | Return the sources and C inputs of a package with the outputs of its
-- configure script in their include paths.
--
-- Every include directory of the package gets a counterpart under the
-- configure directory that is searched first, which is how the generated
-- headers reach both the CPP pass over the Haskell sources and the C
-- compiles. A @<package>.buildinfo@ the script writes is merged the way
-- Cabal merges it.
configurePackage :: FilePath -> Text -> PackageInputs -> Maybe FilePath -> IO ([HackageCabal.FileInfo], HackageCabal.CCompileInfo)
configurePackage root packageName inputs configured = do
  files <- inputSources inputs
  case configured of
    Nothing -> pure (files, cInfo)
    Just buildDirectory -> do
      let packageIncludeDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files <> HackageCabal.cCompileIncludeDirs cInfo)
          -- An include directory outside the package has no generated
          -- counterpart.
          counterparts =
            [ buildDirectory </> relative
            | directory <- packageIncludeDirs,
              let relative = makeRelative root directory,
              isRelative relative
            ]
      generatedDirs <- filterM doesDirectoryExist counterparts
      hooked <- readHookedBuildInfo buildDirectory packageName
      (files', cInfo') <-
        either (ioError . userError) pure $
          HackageCabal.applyHookedBuildInfo
            (Cabal.cabalVersion (inputDescription inputs))
            buildDirectory
            hooked
            (map (HackageCabal.prependIncludeDirs generatedDirs) files)
            cInfo {HackageCabal.cCompileIncludeDirs = nub (generatedDirs <> HackageCabal.cCompileIncludeDirs cInfo)}
      let searchDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files' <> HackageCabal.cCompileIncludeDirs cInfo')
      forM_ (inputAutogenIncludes inputs) $ \header -> do
        found <- filterM (\directory -> doesFileExist (directory </> header)) searchDirs
        when (null found) $
          ioError
            ( userError
                ( "The configure script of "
                    <> T.unpack packageName
                    <> " did not write the autogen-includes header "
                    <> header
                    <> " under "
                    <> buildDirectory
                )
            )
      pure (files', cInfo')
  where
    cInfo = inputCCompileInfo inputs

-- | The command that runs a configure script for a target: the shell, since
-- an unpacked release does not keep the executable bit; the script and its
-- arguments; and an environment naming the C compiler of the target.
--
-- @CC@ and @CFLAGS@ are what the C sources of the package are later compiled
-- with, so a feature test and the code that acts on its answer see the same
-- compiler, target and sysroot.
--
-- Autoconf and aihc use the word host for opposite machines. Autoconf's
-- build machine is where the compiler runs, which aihc calls the host; its
-- host machine is where the compiled code runs, which aihc calls the target.
-- So the aihc target is passed as @--host@, and only when it is not the aihc
-- host: that tells the script it cannot run the programs it compiles. When
-- the two coincide nothing is passed, as Cabal passes nothing: the build
-- machine is guessed by the script, and a named host that differs from that
-- guess, even only by a version suffix, counts as cross-compiling too.
configureCommand :: NativeTarget -> OptimizationLevel -> FilePath -> IO (FilePath, [String], [(String, String)])
configureCommand target level script = do
  (compiler, cflagList) <- targetCCompiler target level
  inherited <- getEnvironment
  linkOverrides <- configureLinkOverrides target
  let cflags = unwords cflagList
      crossArguments = ["--host=" <> name | Just target /= hostNativeTarget, Just name <- [autoconfHostName target]]
      -- Autoconf runs the preprocessor as @$CC -E $CPPFLAGS@ and never
      -- gives it @CFLAGS@. A check that preprocesses a header, such as one
      -- for a macro that fcntl.h defines, would then read the headers of
      -- the host and not those of the target.
      preprocessorOverrides = [("CPPFLAGS", cflags) | not (null crossArguments)]
      overrides = [("CC", compiler), ("CFLAGS", cflags)] <> preprocessorOverrides <> linkOverrides
      environment = overrides <> [entry | entry@(name, _) <- inherited, name `notElem` map fst overrides]
  pure ("sh", script : crossArguments, environment)

-- | What a configure script needs to link its test programs. The wasm
-- linker finds no startup files or runtime library on its own, and aihc
-- links its own entry, so a test program links against the libc archive of
-- the sysroot alone and without an entry point.
--
-- With no entry point the linker has no root to keep, so it discards
-- @main@ before it looks for undefined symbols, and a test for a function
-- that the libc lacks would pass. Exporting @main@ keeps it, so the test
-- fails as it should.
configureLinkOverrides :: NativeTarget -> IO [(String, String)]
configureLinkOverrides target =
  case target of
    Wasm32Wasip3 -> do
      sysroot <- wasmSysroot
      runtime <- coreProviderSourcePath aihcRtsProvider
      -- The libc finds its stack pointer and its thread-local storage through
      -- functions that a link of the runtime gets from the runtime. A test
      -- program gets them from the same source, which the compiler builds as
      -- one more input. The libc keeps thread-local storage in a segment, and
      -- the linker wants the atomics feature for that.
      pure
        [ ("LDFLAGS", "-nostartfiles -nodefaultlibs -Wl,--no-entry -Wl,--export=main -Wl,--extra-features=atomics"),
          ("LIBS", unwords ((runtime </> "wasm" </> "aihc_wasip3_libc.c") : wasmSysrootArchives sysroot))
        ]
    _ -> pure []

-- | The C compiler of a target and the flags handwritten C is compiled
-- with: the target arguments, the level, and the sysroot includes. A tool
-- that compiles C on the package's behalf, such as a configure script or
-- hsc2hs, gets these so that what it learns about the target holds for the
-- code that is later compiled for it.
targetCCompiler :: NativeTarget -> OptimizationLevel -> IO (FilePath, [String])
targetCCompiler target level = do
  (compiler, targetArguments) <- backendCompiler target
  sysrootIncludes <- wasmSysrootIncludeArguments target
  pure (compiler, targetArguments <> handwrittenCArguments level <> sysrootIncludes)

-- | Turn the sources a preprocessor owns into Haskell modules, and return
-- the source list with those files pointing at the generated modules.
--
-- The generated files live under @<storePath>/preprocess@, mirroring the
-- package layout. That directory is per target, as it must be: hsc2hs
-- answers with the sizes and constants of the target, so the same @.hsc@
-- file yields a different module per target. The package's own tree is
-- shared across targets and stays untouched.
--
-- Each output carries a stamp of everything it was made from, and an
-- unchanged stamp skips the tool. The configure hash is part of it because
-- a @.hsc@ file includes the headers configure wrote, and the macro header
-- is part of it because a @.hsc@ file branches on the versions it reports.
--
-- Beside each output goes that file's @cabal_macros.h@: the preprocessor
-- resolves the file's @#if@ lines with a C compiler, which knows nothing of
-- the macros aihc's own CPP pass prepends to a Haskell source. The header is
-- per file because @cpp-options@ and @build-depends@ are per component.
--
-- Most files are independent. Thus this function preprocesses them in
-- parallel, with a maximum of one tool for each capability. Each tool runs
-- the C compiler, and a package such as @unix@ has dozens of @.hsc@ files.
--
-- A @.chs@ file can import a different @.chs@ file of the package with an
-- @{\# import \#}@ hook. c2hs then reads the @.chi@ file that it wrote for
-- the imported module. Thus an import waits until c2hs has processed the
-- imported module, as in Cabal. The @.chi@ files are part of the stamp.
preprocessPackage :: ModuleCompileConfig -> DependencyVersions -> FilePath -> FilePath -> [FilePath] -> Maybe FilePath -> [FilePath] -> String -> HackageCabal.CCompileInfo -> [HackageCabal.FileInfo] -> IO [HackageCabal.FileInfo]
preprocessPackage config versions root storePath siblings configureScript toolDirectories headerHash cInfo files = do
  capabilities <- getNumCapabilities
  limit <- newQSem (max 1 capabilities)
  imports <- forM files $ \file ->
    case HackageCabal.fileInfoPreprocessor file of
      Just C2hs -> mapMaybe c2hsImportTarget . c2hsImports . TE.decodeUtf8With lenientDecode <$> BS.readFile (HackageCabal.fileInfoPath file)
      _ -> pure []
  case [members | CyclicSCC members <- stronglyConnComp [(index, index, map fst targets) | (index, targets) <- zip [0 :: Int ..] imports]] of
    members : _ -> ioError (userError ("The .chs files import each other in a cycle: " <> intercalate ", " [HackageCabal.fileInfoPath (files !! index) | index <- members]))
    [] -> pure ()
  finished <- Map.fromList <$> forM (zip [0 :: Int ..] files) (\(index, _) -> (,) index <$> newEmptyMVar)
  let finish index = putMVar (finished Map.! index) ()
  results <-
    mapConcurrently
      ( \(index, file, targets) -> do
          -- The wait is before the semaphore, so that a file that waits does
          -- not keep a tool slot from the files it waits for.
          forM_ targets $ \(target, _) -> readMVar (finished Map.! target)
          result <- bracket_ (waitQSem limit) (signalQSem limit) (preprocessFile index file (map snd targets) [stemAt target <.> "chi" | (target, _) <- targets])
          finish index
          pure result
      )
      (zip3 [0 :: Int ..] files imports)
  runHscBatch config limit (storePath </> "preprocess") (mapMaybe snd results)
  pure (map fst results)
  where
    verbose = compileVerbose config
    placeholders = buildPlaceholders config root storePath siblings

    stemFor file = storePath </> "preprocess" </> dropExtension (makeRelative root (HackageCabal.fileInfoPath file))
    stemAt index = stemFor (files !! index)

    -- The @.chs@ file of the package that is the module, and the root of
    -- the generated tree that the @.chi@ file of the module is in. c2hs
    -- finds the file at the path of the module under that root.
    c2hsImportTarget importedModule =
      listToMaybe
        [ (index, take (length stem - length modulePath - 1) stem)
        | (index, file) <- zip [0 :: Int ..] files,
          HackageCabal.fileInfoPreprocessor file == Just C2hs,
          let stem = stemFor file,
          (pathSeparator : modulePath) `isSuffixOf` stem
        ]
      where
        modulePath = map (\c -> if c == '.' then pathSeparator else c) importedModule

    preprocessFile index file importRoots chiPaths =
      case HackageCabal.fileInfoPreprocessor file of
        Nothing -> filterFile file
        Just preprocessor -> do
          let input = HackageCabal.fileInfoPath file
              stem = stemFor file
              output = stem <.> "hs"
              macrosPath = stem <.> "macros.h"
              stampPath = output <.> "hash"
              macros = cabalMacrosHeader (HackageCabal.fileInfoCppOptions file) versions (HackageCabal.fileInfoDependencies file) (HackageCabal.fileInfoBuildTools file)
          -- The tool runs in the package root and reads the input by its
          -- relative path, so the LINE pragmas of the module name the
          -- input relative to the root, as the spans of the package do.
          let relativeInput = makeRelative root input
              toolFile
                | isRelative relativeInput = file {HackageCabal.fileInfoPath = relativeInput}
                | otherwise = file
          (executable, arguments) <- preprocessorCommand config preprocessor cInfo toolFile output macrosPath importRoots
          toolIdentity <- preprocessorIdentity executable
          inputBytes <- BS.readFile input
          chiBytes <- mapM BS.readFile chiPaths
          configureHash <- maybe (pure "") (configureInputsHash config) configureScript
          environmentIdentity <- buildEnvironmentIdentity (compileTarget config)
          let inputsHash =
                stableHash $
                  [ TE.encodeUtf8 packageArtifactFormatVersion,
                    inputBytes,
                    TE.encodeUtf8 macros,
                    BS8.pack toolIdentity,
                    BS8.pack (show (map (placeholderPaths placeholders) arguments)),
                    BS8.pack configureHash,
                    BS8.pack headerHash,
                    BS8.pack environmentIdentity
                  ]
                    <> chiBytes
          previous <- readStampText stampPath
          exists <- doesFileExist output
          job <-
            if exists && previous == Just inputsHash
              then Nothing <$ verbose ("Reuse preprocessed: " <> output)
              else do
                createDirectoryIfMissing True (takeDirectory output)
                TIO.writeFile macrosPath macros
                -- The tool keeps its scratch files next to the output, and
                -- an @#include "..."@ in the source resolves against the
                -- source's own directory through the -I passed above.
                environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
                let job =
                      HscJob
                        { hscJobIndex = index,
                          hscJobDirectory = if isRelative relativeInput then root else takeDirectory output,
                          hscJobEnvironment = environment,
                          hscJobExecutable = executable,
                          hscJobArguments = arguments,
                          hscJobOutput = output,
                          hscJobStamp = (stampPath, inputsHash)
                        }
                if preprocessor == Hsc2hs && targetRunsOnHost (compileTarget config) && not (hscDefinesC inputBytes)
                  then do
                    prepared <- prepareHscJob verbose job
                    pure (if prepared then Just job else Nothing)
                  else Nothing <$ runPreprocessJob verbose job
          pure (file {HackageCabal.fileInfoPath = output, HackageCabal.fileInfoPreprocessor = Nothing}, job)

    -- A Haskell module can name a source filter in its options. The
    -- filter runs each time: its output can depend on more than the
    -- module. For example, hspec-discover reads the directory of the
    -- module. GHC gives the filter the output of CPP. Here the filter gets
    -- the module as it is, which is the same for a module without CPP.
    filterFile file
      | takeExtension input == ".lhs",
        Just requested <- HackageCabal.fileInfoLiterateFilter file =
          unlitFile file requested
      | takeExtension input /= ".hs" = pure (file, Nothing)
      | otherwise = do
          bytes <- BS.readFile input
          -- Most modules do not have the option, and the test is fast.
          if not (BS8.pack "-pgmF" `BS.isInfixOf` bytes)
            then pure (file, Nothing)
            else case sourceFilter (TE.decodeUtf8With lenientDecode bytes) of
              Nothing -> pure (file, Nothing)
              Just requested -> do
                let output = stemFor file <.> "hs"
                    relativeInput = makeRelative root input
                    directory = if isRelative relativeInput then root else takeDirectory input
                executable <- sourceFilterExecutable toolDirectories (sourceFilterProgram requested)
                environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
                createDirectoryIfMissing True (takeDirectory output)
                let arguments = [relativeInput, relativeInput, output] <> sourceFilterOptions requested
                verbose ("Filter: " <> unwords (executable : arguments))
                runToolIn directory environment executable arguments
                pure (file {HackageCabal.fileInfoPath = output}, Nothing)
      where
        input = HackageCabal.fileInfoPath file

    -- A component can name its own unlit program with @-pgmL@. GHC gives
    -- the program the values of @-optL@, then @-h@, the name of the file
    -- for its line directives, the input, and the output. The output is a
    -- plain Haskell source. As with a source filter, the program runs each
    -- time.
    unlitFile file requested = do
      let input = HackageCabal.fileInfoPath file
          output = stemFor file <.> "hs"
          relativeInput = makeRelative root input
          directory = if isRelative relativeInput then root else takeDirectory input
      executable <- sourceFilterExecutable toolDirectories (sourceFilterProgram requested)
      environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
      createDirectoryIfMissing True (takeDirectory output)
      let arguments = sourceFilterOptions requested <> ["-h", HackageCabal.fileInfoName file, relativeInput, output]
      verbose ("Unlit: " <> unwords (executable : arguments))
      runToolIn directory environment executable arguments
      pure (file {HackageCabal.fileInfoPath = output}, Nothing)

-- | The path of the program of a source filter. A name without a directory
-- is first looked for in the directories of the build tools, then on the
-- search path. Cabal puts the build tools on the search path of GHC in the
-- same manner.
sourceFilterExecutable :: [FilePath] -> String -> IO FilePath
sourceFilterExecutable toolDirectories program
  | hasDirectory program = pure program
  | otherwise = do
      inTools <- findExecutablesInDirectories toolDirectories program
      found <- maybe (findExecutable program) (pure . Just) (listToMaybe inTools)
      maybe
        (ioError (userError ("A module needs the source filter " <> program <> ", which is not a build tool of the package and is not on the PATH.")))
        pure
        found
  where
    hasDirectory = any isPathSeparator

-- | One run of a preprocessor over one file: where it runs, the command,
-- the output, and the stamp that a finished run writes.
data HscJob = HscJob
  { hscJobIndex :: !Int,
    hscJobDirectory :: !FilePath,
    hscJobEnvironment :: ![(String, String)],
    hscJobExecutable :: !FilePath,
    hscJobArguments :: ![String],
    hscJobOutput :: !FilePath,
    hscJobStamp :: !(FilePath, String)
  }

-- | Run the preprocessor of a job as Cabal runs it, and write the stamp.
runPreprocessJob :: (String -> IO ()) -> HscJob -> IO ()
runPreprocessJob verbose job = do
  verbose ("Preprocess: " <> unwords (hscJobExecutable job : hscJobArguments job))
  runToolIn (hscJobDirectory job) (hscJobEnvironment job) (hscJobExecutable job) (hscJobArguments job)
  uncurry BS8.writeFile (fmap BS8.pack (hscJobStamp job))

-- | Whether a @.hsc@ file can define C code with the @#def@ directive.
-- Then hsc2hs writes a C header and a C source beside the module, and only
-- a normal run of hsc2hs writes them. The C directive @#define@ is not a
-- @#def@ directive.
hscDefinesC :: BS.ByteString -> Bool
hscDefinesC = go
  where
    go bytes =
      case BS8.elemIndex '#' bytes of
        Nothing -> False
        Just at ->
          let rest = BS8.drop (at + 1) bytes
              body = BS8.dropWhile (`elem` [' ', '\t']) (BS8.dropWhile (== '{') rest)
           in isDef body || go rest
    isDef body = BS8.pack "def" `BS8.isPrefixOf` body && BS8.indexMaybe body 3 `elem` map Just [' ', '\t']

-- | The C compiler and its arguments that hsc2hs gives to the compile of
-- the program of a file: the @--cc@ value, the @--cflag@ values, and the
-- include directories.
hscCompileCommand :: HscJob -> Maybe (FilePath, [String])
hscCompileCommand job = do
  compiler <- listToMaybe (mapMaybe (stripPrefix "--cc=") arguments)
  pure (compiler, mapMaybe (stripPrefix "--cflag=") arguments <> filter ("-I" `isPrefixOf`) arguments)
  where
    arguments = hscJobArguments job

-- | The C program that hsc2hs writes for a file, and its object.
hscMakeSource, hscMakeObject :: HscJob -> FilePath
hscMakeSource job = dropExtension (hscJobOutput job) <> "_hsc_make.c"
hscMakeObject job = dropExtension (hscJobOutput job) <> "_hsc_make.o"

-- | Make the program of a @.hsc@ file ready for 'runHscBatch', and give
-- 'True'. hsc2hs writes the C program of the file and stops, and the C
-- compiler compiles it with its own name for @main@. If a step fails,
-- hsc2hs runs as usual and this gives 'False'.
--
-- hsc2hs compiles a helper source, links one program, and runs it for
-- each file. For @unix@, these steps take more than half of the 0.2 s of
-- each of its 48 files. The batch does them one time for all the files.
prepareHscJob :: (String -> IO ()) -> HscJob -> IO Bool
prepareHscJob verbose job =
  case hscCompileCommand job of
    Nothing -> False <$ runPreprocessJob verbose job
    Just (compiler, flags) -> do
      verbose ("Preprocess: " <> unwords (hscJobExecutable job : "--no-compile" : hscJobArguments job))
      prepared <-
        try $ do
          runToolIn (hscJobDirectory job) (hscJobEnvironment job) (hscJobExecutable job) ("--no-compile" : hscJobArguments job)
          runToolIn (hscJobDirectory job) (hscJobEnvironment job) compiler (["-c", hscMakeSource job, "-o", hscMakeObject job, "-Dmain=" <> hscMainName job] <> flags)
      case prepared of
        Right () -> pure True
        Left (failure :: IOException) -> do
          verbose ("Preprocess without a batch, because the program did not compile: " <> show failure)
          removeHscJobFiles job
          False <$ runPreprocessJob verbose job

hscMainName :: HscJob -> String
hscMainName job = "aihc_hsc_main_" <> show (hscJobIndex job)

removeHscJobFiles :: HscJob -> IO ()
removeHscJobFiles job = mapM_ removeFileIfPresent [hscMakeSource job, hscMakeObject job]

-- | Link the programs that 'prepareHscJob' compiled into one program, and
-- run it one time. The program calls the @main@ of each file with the
-- standard output in the output of that file. Then the stamps are written.
-- If a step fails, hsc2hs runs as usual for each file, so that its errors
-- are the errors of hsc2hs.
--
-- The helper source is the one that hsc2hs writes for each file. Its first
-- line includes the template header of hsc2hs, and the program of each
-- file starts with the same line.
runHscBatch :: ModuleCompileConfig -> QSem -> FilePath -> [HscJob] -> IO ()
runHscBatch _ _ _ [] = pure ()
runHscBatch config limit directory jobs@(first : _) = do
  let batch = directory </> ".hsc2hs-batch"
      utilsSource = batch </> "hsc_utils.c"
      driverSource = batch </> "hsc_driver.c"
      program = batch </> "hsc_driver"
  linked <-
    try $ do
      (compiler, flags) <- maybe (ioError (userError "hsc2hs has no C compiler")) pure (hscCompileCommand first)
      template <- takeWhile (/= '\n') . T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile (hscMakeSource first)
      unless ("#include " `isPrefixOf` template) (ioError (userError "the hsc2hs program does not include its template"))
      createDirectoryIfMissing True batch
      writeFile utilsSource (unlines (template : hscUtilsBody))
      writeFile driverSource (hscDriverSource (map hscMainName jobs))
      let run = runToolIn (hscJobDirectory first) (hscJobEnvironment first)
      verbose ("Preprocess " <> show (length jobs) <> " hsc2hs programs in one program")
      run compiler (["-c", utilsSource, "-o", batch </> "hsc_utils.o"] <> flags)
      run compiler (["-c", driverSource, "-o", batch </> "hsc_driver.o"] <> flags)
      run compiler (["-o", program, batch </> "hsc_driver.o", batch </> "hsc_utils.o"] <> map hscMakeObject jobs)
      run program (map hscJobOutput jobs)
  mapM_ removeHscJobFiles jobs
  exists <- doesDirectoryExist batch
  when exists (removeDirectoryRecursive batch)
  case linked of
    Right () -> forM_ jobs $ \job -> uncurry BS8.writeFile (fmap BS8.pack (hscJobStamp job))
    Left (failure :: IOException) -> do
      verbose ("Preprocess each file, because the program of all files failed: " <> show failure)
      void (mapConcurrently (bracket_ (waitQSem limit) (signalQSem limit) . runPreprocessJob verbose) jobs)
  where
    verbose = compileVerbose config

-- | The definitions of the helper source that hsc2hs 0.68 writes for its
-- program. The template header declares them.
hscUtilsBody :: [String]
hscUtilsBody =
  [ "#include <stddef.h>",
    "#include <string.h>",
    "#include <stdio.h>",
    "#include <stdarg.h>",
    "#include <ctype.h>",
    "int hsc_printf(const char *format, ...) {",
    "    int r;",
    "    va_list argp;",
    "    va_start(argp, format);",
    "    r = vprintf(format, argp);",
    "    va_end(argp);",
    "    return r;",
    "}",
    "int hsc_toupper(int c) { return toupper(c); }",
    "int hsc_tolower(int c) { return tolower(c); }",
    "int hsc_putchar(int c) { return putchar(c); }",
    "int hsc_fputs(const char *s, void *stream) { return fputs(s, (FILE *)stream); }",
    "void *hsc_stdout(void) { return (void *)stdout; }"
  ]

-- | The @main@ of the program of all files. Argument @i@ is the output of
-- the program of file @i@.
hscDriverSource :: [String] -> String
hscDriverSource mains =
  unlines $
    ["#include <stdio.h>"]
      <> ["int " <> name <> "(void);" | name <- mains]
      <> ["int main(int argc, char **argv) {", "  if (argc != " <> show (length mains + 1) <> ") return 2;"]
      <> [ "  if (!freopen(argv[" <> show index <> "], \"w\", stdout) || " <> name <> "() != 0 || fflush(stdout) != 0) return 1;"
         | (index, name) <- zip [1 :: Int ..] mains
         ]
      <> ["  return 0;", "}"]

-- | The executable and arguments that run a preprocessor over one file,
-- given the path of that file's @cabal_macros.h@ and, for c2hs, the roots
-- of the generated trees that hold the @.chi@ files of its imports.
preprocessorCommand :: ModuleCompileConfig -> Preprocessor -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> [FilePath] -> IO (FilePath, [String])
preprocessorCommand config preprocessor cInfo file output macrosPath importRoots = do
  executable <- preprocessorExecutable config preprocessor
  arguments <-
    case preprocessor of
      C2hs -> c2hsArguments config cInfo file output macrosPath importRoots
      Hsc2hs -> hsc2hsArguments config cInfo file output macrosPath
      Alex -> pure (alexArguments file output)
      Happy -> pure (happyArguments file output)
  pure (executable, arguments)

-- | The arguments Cabal gives alex for GHC: @-g@ selects GHC extensions
-- and unboxed tables. aihc claims to be GHC, so a package gets the same
-- lexer that it gets under GHC.
alexArguments :: HackageCabal.FileInfo -> FilePath -> [String]
alexArguments file output = ["-g", "-o", output, HackageCabal.fileInfoPath file]

-- | The arguments Cabal gives happy for GHC: @-agc@ selects array tables,
-- GHC extensions, and coercions. aihc claims to be GHC, so a package gets
-- the same parser that it gets under GHC.
happyArguments :: HackageCabal.FileInfo -> FilePath -> [String]
happyArguments file output = ["-agc", "-o", output, HackageCabal.fileInfoPath file]

-- | The arguments Cabal would give hsc2hs.
--
-- When the code of the target runs on the host, hsc2hs runs in its native
-- mode, as Cabal runs it: it compiles one program for the file, runs that
-- program, and the program writes the module. This is fast, and the
-- program sees every @#include@ of the file before any condition, as GHC
-- sees them. For example, the export list of a @unix@ module tests
-- @B7200@ before the module includes @termios.h@.
--
-- For any other target, hsc2hs runs in cross-compilation mode. In that
-- mode hsc2hs finds every constant by compiling test programs with the C
-- compiler of the target and never runs one. It compiles one test program
-- for each condition and for each constant, and it tests a condition with
-- only the text above it. Thus a file the size of
-- @System.Posix.Terminal.Common@ costs about 275 compiler runs.
--
-- Cross-compilation mode is paired with @--via-asm@, which reads the
-- constants back out of the assembly of a single compilation per file.
-- Without it hsc2hs binary-searches for each constant separately, which
-- costs dozens of C compiler runs per constant: a package the size of
-- @unix@ spends minutes there instead of seconds.
--
-- The C compiler is the target's, with the flags handwritten C is compiled
-- with, plus the package's @cc-options@ and @cpp-options@ and its include
-- directories, which by now include the ones configure wrote. The template
-- hsc2hs wraps the file in includes @HsFFI.h@, so the runtime's include
-- directory is searched too. The @*_HOST_OS@ and @*_HOST_ARCH@ macros are
-- defined the way Cabal defines them, and the @cabal_macros.h@ of the file
-- is force-included the way Cabal includes it, since a @.hsc@ file resolves
-- its own @#if@ lines through the C compiler rather than through aihc's CPP
-- pass: without the header a @MIN_VERSION_*@ guard is not merely wrong but
-- a C error, an undefined function-like macro.
hsc2hsArguments :: ModuleCompileConfig -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> IO [String]
hsc2hsArguments config cInfo file output macrosPath = do
  let target = compileTarget config
      input = HackageCabal.fileInfoPath file
  (compiler, cflags) <- targetCCompiler target (compileOptimization config)
  let includeDirs = nub (takeDirectory input : HackageCabal.fileInfoIncludeDirs file <> HackageCabal.cCompileIncludeDirs cInfo <> [compileHeaderDirectory config])
      options = HackageCabal.cCompileCcOptions cInfo <> HackageCabal.fileInfoCppOptions file
  pure
    ( [flag | not (targetRunsOnHost target), flag <- "--cross-compile" : ["--via-asm" | targetHasAsmConstants target]]
        <> ["--cc=" <> compiler, "--ld=" <> compiler]
        <> map ("--cflag=" <>) (cflags <> options <> hostPlatformMacros target <> ["-include", macrosPath])
        <> map ("-I" <>) includeDirs
        <> ["-o", output, input]
    )

-- | The arguments Cabal would give c2hs.
--
-- c2hs reads the C headers of the file through the C preprocessor. The
-- preprocessor is the C compiler of the target with @-E@, and it gets the
-- same flags, include directories, platform macros and @cabal_macros.h@
-- that hsc2hs gets. c2hs writes the module, its @.chi@ file and its
-- @.chs.h@ header beside the output. It finds the @.chi@ file of an
-- imported module under one of the import roots. The header of the
-- @x-c2hs-header@ field comes before the file, as Gtk2Hs gives it.
--
-- c2hs computes the sizes and the alignments of C types for the machine
-- that it runs on. Cabal has the same limit.
c2hsArguments :: ModuleCompileConfig -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> [FilePath] -> IO [String]
c2hsArguments config cInfo file output macrosPath importRoots = do
  let target = compileTarget config
      input = HackageCabal.fileInfoPath file
  (compiler, cflags) <- targetCCompiler target (compileOptimization config)
  let includeDirs = nub (takeDirectory input : HackageCabal.fileInfoIncludeDirs file <> HackageCabal.cCompileIncludeDirs cInfo <> [compileHeaderDirectory config])
      options = HackageCabal.cCompileCcOptions cInfo <> HackageCabal.fileInfoCppOptions file
  pure
    ( ["--cpp=" <> compiler, "--cppopts=-E"]
        <> map ("--cppopts=" <>) (cflags <> c2hsDialectArguments target <> options <> hostPlatformMacros target <> ["-include", macrosPath] <> map ("-I" <>) includeDirs)
        <> map ("--include=" <>) (nub importRoots)
        <> ["--output-dir=" <> takeDirectory output, "--output=" <> takeFileName output]
        <> maybeToList (HackageCabal.fileInfoC2hsHeader file)
        <> [input]
    )

-- | The C preprocessor arguments that make the glibc headers give the GNU C
-- dialect that c2hs parses. c2hs parses C as a GCC newer than version 7,
-- where @_Float32@ and @_Float128@ are keywords. Clang tells the headers that
-- it is GCC 4.2, and glibc also examines the Clang version. Thus glibc
-- declares @typedef float _Float32;@ and @typedef __float128 _Float128;@,
-- and c2hs stops with a syntax error. These arguments remove the Clang
-- version and give a GCC version, as a GCC preprocessor does. @__clang__@
-- stays: with it, glibc only selects declarations that c2hs can parse.
c2hsDialectArguments :: NativeTarget -> [String]
c2hsDialectArguments target
  | fst (cabalPlatformForTarget target) == HackagePackage.Linux = ["-U__clang_major__", "-U__clang_minor__", "-fgnuc-version=13"]
  | otherwise = []

-- | Whether hsc2hs can read the constants of a target out of its assembly.
-- Its parser reads the assembly of a native target. The assembly of
-- WebAssembly has custom sections that are strings in directives the parser
-- cannot combine, so hsc2hs finds each constant by compiling test programs.
targetHasAsmConstants :: NativeTarget -> Bool
targetHasAsmConstants target = target /= Wasm32Wasip3

-- | Whether the code of a target runs on the machine that aihc runs on. The
-- LLVM target is always that machine.
targetRunsOnHost :: NativeTarget -> Bool
targetRunsOnHost target = target == Llvm || Just target == hostNativeTarget

-- | Where a preprocessor's executable is: the environment variable named
-- for it, or else the search path. hsc2hs comes from the locator of the
-- build. See "Aihc.Cli.BuiltinTool".
preprocessorExecutable :: ModuleCompileConfig -> Preprocessor -> IO FilePath
preprocessorExecutable config Hsc2hs = compileHsc2hs config (progressReport (compileProgress config) . ProgressLog)
preprocessorExecutable _ preprocessor = do
  let name = preprocessorToolName preprocessor
      variable = preprocessorEnvironmentVariable preprocessor
  override <- lookupEnv variable
  case override of
    Just path | not (null path) -> pure path
    _ -> do
      found <- findExecutable name
      case found of
        Just path -> pure path
        Nothing ->
          ioError
            ( userError
                ( "The package has a source that needs "
                    <> name
                    <> ", which is not on the PATH. Install it, or name it with "
                    <> variable
                    <> "."
                )
            )

-- | What identifies a preprocessor for the stamps of its outputs: what it
-- says its version is. The place of the tool is not a part: the same tool
-- in a different directory gives the same outputs, and the store must not
-- depend on where the toolchain is.
preprocessorIdentity :: FilePath -> IO String
preprocessorIdentity executable = do
  environment <- preprocessorEnvironment
  version <- readCreateProcess (proc executable ["--version"]) {env = Just environment} ""
  pure (stableHash [BS8.pack version])

-- | The directories of a package build that the arguments of a tool can
-- name, each with the name a hash uses for it. A hash of the arguments
-- then does not depend on where the source, the build directory, or the
-- store is.
--
-- The siblings are the directories that hold the other packages of the
-- build. For a store package, they are the store root and the staging
-- directory of the install, so that a dependency gets the same name in the
-- store and in the staging directory.
buildPlaceholders :: ModuleCompileConfig -> FilePath -> FilePath -> [FilePath] -> [(FilePath, String)]
buildPlaceholders config root storePath siblings =
  sortOn
    (Down . length . fst)
    ( [(storePath, "$build")]
        <> [(directory, "$siblings") | directory <- siblings]
        <> [ (root, "$source"),
             (compileHeaderDirectory config, "$headers"),
             (takeDirectory (compileHeaderDirectory config), "$store")
           ]
    )

-- | An argument with each directory of the placeholders replaced by its
-- name. The longest directory is replaced first, so that a directory inside
-- a different one gets its own name.
placeholderPaths :: [(FilePath, String)] -> String -> String
placeholderPaths placeholders argument = T.unpack (foldl replace (T.pack argument) placeholders)
  where
    replace text (directory, name)
      | null directory = text
      | otherwise =
          let directory' = T.pack (dropTrailingPathSeparator directory)
              replaced = T.replace (directory' <> "/") (T.pack name <> "/") text
           in if directory' `T.isSuffixOf` replaced
                then T.dropEnd (T.length directory') replaced <> T.pack name
                else replaced

-- | The environment a preprocessor runs in: that of aihc, without the RTS
-- options meant for aihc itself. hsc2hs is a GHC program too, and one that
-- is not built with @-threaded@, so a @GHCRTS=-N@ that aihc is given would
-- stop it at start-up before it reads its arguments.
preprocessorEnvironment :: IO [(String, String)]
preprocessorEnvironment = filter ((/= "GHCRTS") . fst) <$> getEnvironment

-- | An environment with the directories first on the search path.
withSearchPath :: [FilePath] -> [(String, String)] -> [(String, String)]
withSearchPath [] environment = environment
withSearchPath directories environment =
  ("PATH", intercalate [searchPathSeparator] (directories <> maybe [] pure (lookup "PATH" environment)))
    : filter ((/= "PATH") . fst) environment

-- | The directories of the build tools of a package, after each tool is
-- built. A package calls it only when it builds, so a package that the
-- store has does not build its tools.
buildToolDirectories :: InstallShared -> ModuleCompileConfig -> PackagePlan -> IO [FilePath]
buildToolDirectories shared config plan =
  toolPlanDirectories shared config ("package " <> unPackageName (planName plan)) (planBuildTools plan)

-- | The directories of the build tools in the list, after each tool is
-- built. The text names the component that needs the tools.
toolPlanDirectories :: InstallShared -> ModuleCompileConfig -> String -> [ToolPlan] -> IO [FilePath]
toolPlanDirectories shared config user toolPlans =
  forM toolPlans $ \toolPlan -> do
    let tool = toolPlanTool toolPlan
        name = unPackageName (buildToolPackage tool) <> ":" <> T.unpack (buildToolExecutable tool)
    builder <-
      maybe
        (ioError (userError ("The " <> user <> " needs the build tool " <> name <> ", and this command does not build tools")))
        pure
        (compileBuildTool config)
    executable <-
      sharedBuildTools
        shared
        (buildToolPackage tool, buildToolExecutable tool, planSourcePath (toolPlanRoot toolPlan))
        (builder (sharedLocations shared) toolPlan)
    pure (takeDirectory executable)

-- | The name autoconf gives the machine an aihc target's code runs on, in
-- autoconf's vocabulary the host, for the @--host@ argument of a configure
-- script. The names are the canonical ones config.sub produces, which is not
-- always the Clang triple: Clang says @arm64@ where autoconf says @aarch64@.
autoconfHostName :: NativeTarget -> Maybe String
autoconfHostName target =
  case target of
    AppleArm64 -> Just "aarch64-apple-darwin"
    LinuxAmd64 -> Just "x86_64-unknown-linux-gnu"
    Wasm32Wasip3 -> Just "wasm32-unknown-wasi"
    -- The LLVM target is whatever machine aihc runs on, so it has no name
    -- of its own and is never a cross target.
    Llvm -> Nothing

-- | What the outputs of a configure run depend on: the script, the compiler
-- and arguments it sees, and the target.
configureInputsHash :: ModuleCompileConfig -> FilePath -> IO String
configureInputsHash config script = do
  let target = compileTarget config
  scriptBytes <- BS.readFile script
  environmentIdentity <- buildEnvironmentIdentity target
  (executable, arguments, environment) <- configureCommand target (compileOptimization config) script
  pure
    ( stableHash
        [ TE.encodeUtf8 packageArtifactFormatVersion,
          scriptBytes,
          BS8.pack environmentIdentity,
          -- The script is named by its file name: its directory is where the
          -- package source is, which does not change the outputs.
          BS8.pack (show (executable, map (\argument -> if argument == script then takeFileName script else argument) arguments, map (`lookup` environment) ["CC", "CFLAGS", "CPPFLAGS", "LDFLAGS", "LIBS"]))
        ]
    )

-- | The @<package>.buildinfo@ a configure script wrote, if it wrote one.
readHookedBuildInfo :: FilePath -> Text -> IO HookedBuildInfo
readHookedBuildInfo buildDirectory packageName = do
  let path = buildDirectory </> T.unpack packageName <.> "buildinfo"
  exists <- doesFileExist path
  if not exists
    then pure (HookedBuildInfo Nothing Map.empty)
    else do
      bytes <- BS.readFile path
      case parseValue (parseHookedBuildInfo bytes) of
        Right value -> pure value
        Left errors -> ioError (userError ("Failed to parse " <> path <> ": " <> show errors))

-- | What the C compiler is given for the headers of the wasm sysroot.
--
-- The sysroot has @dlfcn.h@, with @RTLD_NEXT@ and @RTLD_DEFAULT@ in it, so
-- @HAVE_DLFCN_H@ is true here. A package that includes the header only when
-- that macro is set cannot rely on its own configure script to set it:
-- @unix@ never checks for the header, and on other platforms another header
-- includes @dlfcn.h@ for it.
--
-- WASI has no true @mmap@, and the @sys/mman.h@ of the sysroot stops with an
-- error unless @_WASI_EMULATED_MMAN@ is defined. Some packages include it
-- only for its constants, such as @memory@. When the sysroot has the archive
-- of the emulation, the C compiler gets the macro and a link gets the
-- archive. The code of a splice has no files to map, so the emulation is
-- sufficient.
--
-- The compiler of the WASI target defines no operating system macro other
-- than @__wasi__@. It does not define @__unix__@. Some packages identify a
-- POSIX system before they include a libc header, and stop with an error
-- for an unknown system. An example is @foundation_system.h@ of
-- @basement@, which tests @_POSIX_VERSION@ last. The libc is POSIX, and its
-- @unistd.h@ defines @_POSIX_VERSION@ as @200809L@. Thus the C compiler gets
-- the same definition before any header. The definition in @unistd.h@ is
-- identical, so it is not a redefinition error.
wasmSysrootIncludeArguments :: NativeTarget -> IO [String]
wasmSysrootIncludeArguments target =
  case target of
    Wasm32Wasip3 -> do
      sysroot <- wasmSysroot
      pure (["-isystem" <> wasmSysrootInclude sysroot, "-DHAVE_DLFCN_H=1", "-D_POSIX_VERSION=200809L"] <> ["-D_WASI_EMULATED_MMAN" | isJust (wasmSysrootEmulatedMman sysroot)])
    _ -> pure []

cObjectFileName :: FilePath -> FilePath
cObjectFileName source =
  map replaceSeparator (dropExtension source) <.> "o"
  where
    replaceSeparator character =
      if character == '/' || character == '\\'
        then '_'
        else character

-- | Archive the objects of a package. A link-time optimized build of the
-- LLVM target writes the archive without a symbol table: its members are
-- bitcode, which an archive tool of another LLVM cannot read, and the link
-- takes the members as objects rather than through the archive; see
-- 'llvmLto'.
buildLibraryArchive :: NativeTarget -> Bool -> (String -> IO ()) -> FilePath -> [FilePath] -> IO ()
buildLibraryArchive target lto verbose archive objects = do
  createDirectoryIfMissing True (takeDirectory archive)
  archiveExists <- doesFileExist archive
  when archiveExists (removeFile archive)
  archiver <- backendArchiver target
  -- BSD ar refuses to create an archive with no members, and a package whose
  -- modules are all empty standins has none: 'moduleObjectPaths' leaves out
  -- their empty objects. Every archive format begins with the
  -- same global header, and an archive that stops there is a valid empty
  -- archive for GNU ld, lld and wasm-ld. 'archiveHasMembers' keeps it away
  -- from ld64.
  if null objects
    then BS.writeFile archive emptyArchive
    else do
      environment <- getEnvironment
      -- Set archive timestamps only in the child process environment.
      let archiveEnvironment = ("ZERO_AR_DATE", "1") : filter ((/= "ZERO_AR_DATE") . fst) environment
      let modifiers = if llvmLto target lto then "rcS" else "rcs"
      runToolWithEnvironment (Just archiveEnvironment) archiver ([modifiers, archive] <> objects)
  verbose ("Write archive: " <> archive)

-- | The global header every archive format begins with. An archive that
-- stops here holds no member.
emptyArchive :: BS.ByteString
emptyArchive = BS8.pack "!<arch>\n"

-- | Whether the archive holds a member. An archive of the header alone is a
-- valid empty archive for GNU ld, lld and wasm-ld, but the ld64 of the
-- cctools binutils rejects it as a file too small to read, so the link
-- leaves such an archive out rather than passing it to the linker.
archiveHasMembers :: FilePath -> IO Bool
archiveHasMembers archive = do
  size <- getFileSize archive
  pure (size > fromIntegral (BS.length emptyArchive))

runTool :: FilePath -> [String] -> IO ()
runTool = runToolWithEnvironment Nothing

runToolWithEnvironment :: Maybe [(String, String)] -> FilePath -> [String] -> IO ()
runToolWithEnvironment environment = runToolWith (\process -> process {env = environment})

-- | Run a tool from a directory with the given environment.
runToolIn :: FilePath -> [(String, String)] -> FilePath -> [String] -> IO ()
runToolIn directory environment = runToolWith (\process -> process {cwd = Just directory, env = Just environment})

runToolWith :: (CreateProcess -> CreateProcess) -> FilePath -> [String] -> IO ()
runToolWith adjust executable arguments = do
  (status, output, errors) <- readCreateProcessWithExitCode (adjust (proc executable arguments)) ""
  case status of
    ExitSuccess -> pure ()
    ExitFailure code ->
      ioError
        ( userError
            ( executable
                <> " failed with exit code "
                <> show code
                <> ":\n"
                <> if null errors then output else errors
            )
        )

-- Applied to the unit's interface and no more, this gives a function the
-- unit's modules share, so 'addReferencedFacts' prepares its tables once.
moduleTypeInterface :: TcKinds -> [Entity] -> ModuleExports -> Package -> TcInterface -> SourceModule -> TcInterface
moduleTypeInterface kinds supportTerms exports package interface = go
  where
    addReference = addReferencedFacts (typeLiteralKindTyCons kinds) supportTerms interface
    go source =
      addReference
        interface
          { tcInterfaceTermMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfaceTermMap interface),
            tcInterfaceTyConMap = Map.filter visibleTyCon (tcInterfaceTyConMap interface),
            tcInterfaceDataTypeMap = visibleDataTypes,
            tcInterfaceClassMap = Map.filter visibleClass (tcInterfaceClassMap interface),
            tcInterfaceInstanceMap = Map.filter visibleInstance (tcInterfaceInstanceMap interface),
            tcInterfaceDataFamilyInstanceMap = Map.filter visibleDataFamilyInstance (tcInterfaceDataFamilyInstanceMap interface),
            tcInterfaceTypeFamilyInstanceMap = Map.filter visibleTypeFamilyInstance (tcInterfaceTypeFamilyInstanceMap interface),
            tcInterfacePatSynMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfacePatSynMap interface),
            tcInterfaceForeignImportMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfaceForeignImportMap interface),
            tcInterfaceRequiredArgumentMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfaceRequiredArgumentMap interface),
            tcInterfaceCompleteSets = Set.filter ((== (packageId package, name)) . completeSetOrigin) (tcInterfaceCompleteSets interface)
          }
      where
        name = sourceModuleName source
        scope = fromMaybe (error "missing resolve scope") (lookupModuleExport (ModuleKey package name) exports)
        scopeTerms = exportedTerms scope
        scopeTypes = exportedTypes scope
        termIdentities = Set.fromList (mapMaybe resolvedIdentity (Map.elems scopeTerms))
        typeIdentities = Set.fromList (mapMaybe resolvedIdentity (Map.elems scopeTypes))
        localIdentity identifier = (packageId package, name, identifier)
        localTyCon tyCon = tyConPackageId tyCon == packageId package && tyConModuleName tyCon == name
        visibleDataTypes = Map.filterWithKey (\key _ -> visibleTypeIdentity key) (tcInterfaceDataTypeMap interface)
        -- The constructors of a visible data type are visible to the
        -- compiler, whether or not the scope names them. A record update
        -- names its fields and not its constructor, and it rebuilds the
        -- constructor that a hidden module defines, as @aeson@ does for
        -- @Options@.
        constructorIdentities =
          Set.fromList
            [ (constructorPackage, constructorModule, dciName constructor)
            | dataType <- Map.elems visibleDataTypes,
              constructor <- dtiConstructors dataType,
              let (constructorPackage, constructorModule) = dciOrigin constructor
            ]
        visibleTerm key = case key of
          EntityGlobal (GlobalName identifier packageId' moduleName' _) ->
            visibleTermIdentity (packageId', moduleName', identifier)
              || (packageId', moduleName', identifier) `Set.member` constructorIdentities
              || any (visibleTermIdentity . (packageId',moduleName',)) (patSynHelperBase identifier)
          EntityLocal {} -> False
          EntitySyntax -> False
        visibleTermIdentity identity@(_, _, identifier) =
          Map.member identifier scopeTerms
            || identity `Set.member` termIdentities
            || identity `Set.member` methodIdentities
            || identity == localIdentity identifier
        -- The methods of a visible class are visible. An instance defines
        -- them, and a derived instance does so when the scope has the class
        -- but not its methods, as after an export of @Show@ without @(..)@.
        methodIdentities =
          Set.fromList
            [ (PackageId packageIdText', moduleName', method)
            | info <- Map.elems (tcInterfaceClassMap interface),
              visibleClass info,
              Just (packageIdText', moduleName') <- [ciOrigin info],
              (method, _) <- ciMethods info
            ]
        -- The matcher and the builder of a visible pattern synonym are visible.
        patSynHelperBase identifier = mapMaybe (`T.stripPrefix` identifier) ["$m", "$b"]
        visibleTyCon info =
          let tyCon = tciTyCon info
              identity = (tyConPackageId tyCon, tyConModuleName tyCon, tciName info)
              (namespaceScope, namespaceIdentities) =
                case tyConNamespace tyCon of
                  ResolutionNamespaceTerm -> (scopeTerms, termIdentities)
                  ResolutionNamespaceType -> (scopeTypes, typeIdentities)
                  ResolutionNamespaceModule -> (Map.empty, Set.empty)
           in Map.member (tciName info) namespaceScope || identity `Set.member` namespaceIdentities || identity == localIdentity (tciName info)
        visibleTypeIdentity (GlobalName identifier packageId' moduleName' namespace) =
          let identity = (packageId', moduleName', identifier)
           in namespace == ResolutionNamespaceType
                && (Map.member identifier scopeTypes || identity `Set.member` typeIdentities || identity == localIdentity identifier)
        visibleClass info =
          case ciOrigin info of
            Just (packageIdText, moduleName') ->
              let identity = (PackageId packageIdText, moduleName', ciName info)
               in Map.member (ciName info) scopeTypes || identity `Set.member` typeIdentities || identity == localIdentity (ciName info)
            Nothing -> False
        visibleInstance info = iiDictOrigin info == (packageIdText (packageId package), name)
        visibleDataFamilyInstance = localTyCon . dfiiRepresentationTyCon
        visibleTypeFamilyInstance info = any localTyCon (typeTyCons (tfiiLeft info) <> typeTyCons (tfiiRight info))
        resolvedIdentity resolved = case resolved of
          EntityGlobal global -> Just (globalNamePackage global, globalNameModule global, globalNameText global)
          _ -> Nothing

-- | The kinds of the type-level literals. A literal names no type
-- constructor of its own, but its kind is one and the desugarer needs that
-- kind's declaration, so every module carries the three.
typeLiteralKindTyCons :: TcKinds -> [TyCon]
typeLiteralKindTyCons kinds =
  [kindsNaturalTyCon kinds, kindsSymbolTyCon kinds, kindsCharTyCon kinds]

-- | The terms and type constructors that the evidence of a defaulted
-- implicit parameter refers to, for each type of such a parameter. They
-- are in the module of that type.
implicitParamHelpers :: [(Text, ([Text], [Text]))]
implicitParamHelpers =
  [ ("CallStack", (["pushCallStack", "emptyCallStack"], ["SrcLoc"])),
    ("ExceptionContext", (["emptyExceptionContext"], []))
  ]

-- | The terms that the evidence of a known type-level literal and a large
-- 'Integer' literal are built from. The desugarer writes a call of these
-- whether or not the module names the module they come from.
typeLiteralSupportTerms :: PackageId -> [Entity]
typeLiteralSupportTerms prim =
  [ GlobalTerm prim "GHC.Prim.Natural" "naturalFromInteger#",
    GlobalTerm prim "GHC.Prim.Integer" "integerFromLimbs#"
  ]

-- | Carry into an interface the facts it refers to but does not hold.
-- The selected interface must contain only facts from the complete interface.
--
-- The extra roots are type constructors the module needs that nothing in
-- its own facts names: the kinds of the type-level literals, which a
-- literal refers to without naming.
-- Applying this to the complete interface and no more gives a function the
-- modules of a unit share: they all close over the same facts, and the
-- dependencies of each fact are then found once rather than once per module.
addReferencedFacts :: [TyCon] -> [Entity] -> TcInterface -> TcInterface -> TcInterface
addReferencedFacts extraRoots extraTerms complete = go
  where
    availableTyCons = tcInterfaceTyConMap complete
    availableDataTypes = tcInterfaceDataTypeMap complete
    availableClasses = tcInterfaceClassMap complete
    -- The type constructors that each fact of the complete interface refers
    -- to. The values are thunks, so a fact no module reaches costs its key
    -- alone, and one that many modules reach is walked once for all of them.
    tyConDependencies :: LazyMap.Map GlobalName [TyCon]
    tyConDependencies =
      LazyMap.fromSet
        ( \key ->
            Set.toList
              ( maybe mempty tyConInfoTyCons (Map.lookup key availableTyCons)
                  <> maybe mempty dataTypeInfoTyCons (Map.lookup key availableDataTypes)
                  <> maybe mempty classInfoTyCons (Map.lookup key availableClasses)
              )
        )
        (Map.keysSet availableTyCons <> Map.keysSet availableDataTypes <> Map.keysSet availableClasses)
    closeTyCons found [] = found
    closeTyCons found (tyCon : pending)
      | tyCon `Set.member` found = closeTyCons found pending
      | otherwise =
          let dependencies = LazyMap.findWithDefault [] (tyConKey tyCon) tyConDependencies
           in closeTyCons (Set.insert tyCon found) (dependencies <> pending)
    go interface =
      interface
        { tcInterfaceTermMap = tcInterfaceTermMap interface <> Map.fromList (implicitParamSupportTerms <> typeableSupportTerms),
          tcInterfaceTyConMap = Map.restrictKeys availableTyCons reachableKeys,
          tcInterfaceDataTypeMap = Map.restrictKeys availableDataTypes reachableKeys,
          tcInterfaceClassMap = Map.restrictKeys availableClasses reachableKeys,
          tcInterfaceUniqueBound = max (tcInterfaceUniqueBound interface) (tcInterfaceUniqueBound complete)
        }
      where
        termTyCons = interfaceTermTyCons interface
        -- The evidence for an implicit parameter of type CallStack or
        -- ExceptionContext desugars to calls of helpers in the module of
        -- that type, even when the module does not import them.
        implicitParamModules =
          [ (tyConPackageId tyCon, tyConModuleName tyCon, helpers)
          | tyCon <- Set.toList termTyCons,
            Just helpers <- [lookup (tyConName tyCon) implicitParamHelpers]
          ]
        implicitParamSupportTerms =
          [ (key, scheme)
          | (package', moduleName', (terms, _)) <- implicitParamModules,
            identifier <- terms,
            let key = GlobalTerm package' moduleName' identifier,
            key `Map.notMember` tcInterfaceTermMap interface,
            Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
          ]
            <> [ (key, scheme)
               | key <- extraTerms,
                 key `Map.notMember` tcInterfaceTermMap interface,
                 Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
               ]
        implicitParamSupportTyCons =
          [ tyCon
          | (package', moduleName', (_, tyConNames)) <- implicitParamModules,
            tyConName' <- tyConNames,
            Just info <- [Map.lookup (GlobalName tyConName' package' moduleName' ResolutionNamespaceType) availableTyCons],
            let tyCon = tciTyCon info
          ]
        referenced =
          termTyCons
            <> interfaceNonTermRootTyCons interface
            <> Set.unions (map (typeSchemeTyCons . snd) implicitParamSupportTerms)
            <> Set.fromList implicitParamSupportTyCons
            <> Set.fromList extraRoots
        ordinaryReachable = closeTyCons Set.empty (Set.toList referenced)
        reachable = closeTyCons ordinaryReachable (Set.toList (Set.unions (map (typeSchemeTyCons . snd) typeableSupportTerms)))
        -- Typeable evidence for an applied type desugars to a call of the
        -- class's @typeRep#@ selector on the evidence of each argument, and
        -- an application with a variable head to a call of @mkTrApp@. The
        -- class reaches a module as the superclass of one it names, so the
        -- module may hold the class without ever importing the selector.
        -- The literal helpers are in "Type.Reflection.Literal". That module
        -- can be in a package other than the class, thus the keys come from
        -- the complete interface by module and name.
        typeableSupportTerms =
          [ (key, scheme)
          | tyCon <- Set.toList ordinaryReachable,
            tyConName tyCon == "Typeable",
            tyConModuleName tyCon `elem` ["Type.Reflection", "Type.Reflection.Internal"],
            key <-
              [GlobalTerm (tyConPackageId tyCon) (tyConModuleName tyCon) name | name <- ["typeRep#", "mkTrApp"]]
                <> [ key
                   | name <- ["typeRepNat", "typeRepSymbol", "typeRepChar"],
                     key@(GlobalTerm _ "Type.Reflection.Literal" _) <- termKeysNamed name (tcInterfaceTermMap complete)
                   ],
            key `Map.notMember` tcInterfaceTermMap interface,
            Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
          ]
        reachableKeys = Set.map tyConKey reachable

-- | Write the type artifact of a module and return the digest of the
-- facts inside it.
writeTypeArtifact :: Int -> (SourceModule -> FilePath) -> [(PackageId, Text)] -> [Text] -> [Text] -> SourceModule -> TcInterface -> IO Text
writeTypeArtifact uniqueBase artifactPath imports boots unitNames source interface = do
  let path = artifactPath source
      name = sourceModuleName source
      (artifactBytes, digestBytes) = encodeTypeArtifactParts (TypeArtifact name Map.empty imports boots (filter (/= name) unitNames) uniqueBase interface)
  createDirectoryIfMissing True (takeDirectory path)
  BL.writeFile path artifactBytes
  pure (T.pack (stableHash [BL.toStrict digestBytes]))

-- | The first unique of the facts of a unit. Each unit has its own range of
-- uniques, because a substitution into a type does not rename the bound
-- variables of the type. The range comes from the names of the modules, and
-- not from the modules below. Thus a change below does not change it.
--
-- There are 2^40 ranges with 2^20 numbers each. A check starts its uniques
-- above each range that it imports, and the numbers of a machine word go up
-- to 2^63. The largest unit of the core libraries, lens, aeson and servant
-- uses 15,265 numbers. If a unit uses more than 2^20 numbers, the rest are in
-- the next range. This is only a problem if a unit in the same program has
-- that range.
unitUniqueBase :: Package -> [Text] -> Int
unitUniqueBase package unitNames =
  foldl' (\number digit -> number * 16 + digitToInt digit) 0 (take 10 identity) * 2 ^ (20 :: Int)
  where
    identity = stableHash (map TE.encodeUtf8 (packageIdText (packageId package) : unitNames))

-- | Whether a term is a private value of the unit: a function or a constant
-- that no module of the unit exports. Without a splice, a module above
-- cannot name it. The optimizer interface has the private values that an
-- unfolding names.
--
-- All other facts are public, also when no module exports them. A type, a
-- class, a constructor, or a field can come to a module above through the
-- type of an exported value or through an instance. The compiler itself can
-- name a generated name, for example a default method.
isPrivateValue :: Package -> [Text] -> ModuleExports -> TcInterface -> Entity -> Bool
isPrivateValue package unitNames exports interface = \entity ->
  case entity of
    EntityGlobal global ->
      globalNamePackage global == packageId package
        && Set.member (globalNameModule global) modules
        && Set.notMember entity exported
        && valueName (globalNameText global)
        && Set.notMember (globalNameText global) memberNames
    _ -> False
  where
    modules = Set.fromList unitNames
    exported = Set.fromList (concat [Map.elems (exportedTerms scope) | name <- unitNames, Just scope <- [lookupModuleExport (ModuleKey package name) exports]])
    valueName name =
      case T.unpack (T.take 2 name) of
        ['$', next] | isAlpha next -> False
        first : _ -> not (isUpper first) && first /= ':'
        [] -> False
    constructors =
      concatMap dtiConstructors (Map.elems (tcInterfaceDataTypeMap interface))
        <> concatMap dfiiConstructors (Map.elems (tcInterfaceDataFamilyInstanceMap interface))
    memberNames =
      Set.fromList $
        map dciName constructors
          <> mapMaybe dcfiLabel (concatMap dciFields constructors)
          <> concatMap (map fst . ciMethods) (Map.elems (tcInterfaceClassMap interface))
          <> [globalNameText global | EntityGlobal global <- Map.keys (tcInterfacePatSynMap interface)]

-- | The digests of the facts of a unit that did not check.
noTypeDigests :: TypeDigests
noTypeDigests = TypeDigests "" ""

-- | Write the resolve artifact of a module and return the digest of the
-- scope inside it, taken from the bytes as written.
writeArtifact :: (String -> IO ()) -> ModuleExports -> Package -> FilePath -> SourceModule -> IO (Text, Text)
writeArtifact verbose exports package path source = do
  createDirectoryIfMissing True (takeDirectory path)
  let name = sourceModuleName source
      scope = fromMaybe (error "missing resolve scope") (lookupModuleExport (ModuleKey package name) exports)
      (artifactBytes, scopeBytes) = encodeResolveArtifactParts (ResolveArtifact name scope)
  BL.writeFile path artifactBytes
  verbose ("Write resolve context: " <> T.unpack name)
  pure (name, T.pack (stableHash [BL.toStrict scopeBytes]))

-- | Read a type artifact and report its path if the bytes are not valid.
readTypeArtifactFile :: FilePath -> IO TypeArtifact
readTypeArtifactFile path = BL.readFile path >>= readTypeArtifact path

readTypeArtifact :: FilePath -> BL.ByteString -> IO TypeArtifact
readTypeArtifact path bytes =
  either (ioError . userError . (("Invalid type artifact " <> path <> ": ") <>)) pure (decodeTypeArtifact bytes)

stableHash :: [BS.ByteString] -> String
stableHash = hashChunks
