{-# LANGUAGE OverloadedStrings #-}

module Test.Aihc.Spec (tests) where

import Aihc.Capi (parseDependencyFile)
import Aihc.Cli.ArtifactCache (locateTool, toolchainIdentity)
import Aihc.Cli.Build (BuiltProgram (..), build, buildExecutableToRun, buildPlannedExecutable, buildWith, buildWithConfig)
import Aihc.Cli.BuildStamp (fileOfUsedPackage, filesMatchStamps, newFileDigests, newStampRoots, stampExternalFiles, storeEntryName, usedPackages)
import Aihc.Cli.BuildTool (withBuildTools)
import Aihc.Cli.BuiltinTool (Hsc2hsSource (..))
import Aihc.Cli.BuildCache (CacheEntry (..), CacheFile (..), CacheSettings (..), CacheStatistics (..), CollectOptions (..), CollectReport (..), cacheStatistics, collectGarbage, defaultCacheRoot, packEntry, unpackEntry)
import Aihc.Cli.CacheRemote (Remote (..), StoreOperations (..), directoryOperations, openRemote, serveStream, signV4, streamRemote)
import Aihc.Cli.Coverage (ModuleCoverage (coverageName), findMixDirectories, loadCoverage, readTixFile, renderSummary, summarize)
import Aihc.Cli.Flatten (flattenWith)
import Aihc.Cli.Install (InstallLocations (..), InstallResult (..), ModuleCompileConfig (..), install, installPlanned, installWith, installTargetRoot, installWithConfig, newModuleCompileConfig, parsePackageTarget, planInstall)
import Aihc.Cli.Link (LinkBundle (..), linkBundleManifestPath, readLinkBundle, runLinkExe)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.TaskGraph (Task (..), TaskGraph, TaskId (..), TaskKind (..), addTasks, noTaskObserver, renderTaskTimeline, runTaskGraphWithSlots)
import Aihc.Cli.WorkerSlots (newWorkerSlots)
import Aihc.Cli.OptimizationPlan (ObjectModel (..))
import Aihc.Cli.Options (BuildOptions (..), Command (..), FlattenOptions (..), InstallOptions (..), LinkExeOptions (..), PlanOptions (..), ReplEngine (..), ReplOptions (..), RunOptions (..), TestOptions (..), defaultPlanOptions, parseCommandPure)
import Aihc.Cli.PackageManifest (PackageManifest (..), packageManifestPath, readPackageManifest, writePackageManifest)
import Aihc.Cli.PlayBundleStore (StoreBundleInfo, storeBundle)
import Aihc.Cli.Progress (quietProgress, withProgress)
import Aihc.Cli.Warning (WarningOptions (..), WarningSetting (..))
import Aihc.Cli.Repl (ReplStreams (..), replSession)
import Aihc.Cli.Run (runExecutable)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact, encodeResolveArtifact)
import Aihc.Cli.SecondTry (RequestFailure (..), SecondTries (..), newSecondTries, requestOutcome, secondTryLimit, withSecondTry)
import Aihc.Cli.Sha256 qualified as SHA256
import Aihc.Cli.Splice (withNativeSplices, withSandboxedSplices, withSplices)
import Aihc.Cli.Test (TestSuiteResult (..), buildTests, buildTestsWith, renderTestSummary, runTestSuites)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact)
import Aihc.Cli.Upgrade (addVersion, packageManagerAdvice, releaseInSums, selectVersion)
import Aihc.Fc qualified as Fc
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Hackage.Package (mkPackageName, showVersion)
import Aihc.Hackage.Release (BootLibrary (..), emulatedGhc, lookupBootLibrary)
import Aihc.Hackage.Unlit (LayoutChecks (..))
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), PositionIndependence (..), backendArchiver, backendCompiler, executableLinkArguments, hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.PackagePlan (CoreProvider (..), PackagePlan (..), PlanOrigin (..), canonicalPackageName, coreProviderSourcePath, coreProviders)
import Aihc.PackagePlan.Project (ProjectSelection (..))
import Aihc.PackagePlan.Source (moduleDepsDigest, parseInterfaceFile, parsedFileDeps)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Resolve (Entity (..), ExportEntry (..), GlobalName (..), LocalId (..), OperatorFixity (..), PackageId (..), ResolutionNamespace (..), exportsEntries, exportsFromEntries)
import Aihc.Tc (TyConInfo (..), tcInterfaceTyCons, tyConName)
import Aihc.Testing.EvalFixture (packageSourceRoot, posixWidthModuleDirectory)
import Aihc.Th.Convert (expressionFromTree)
import Aihc.Th.Request (Request (..), requestFromTree)
import Aihc.Th.Wire (Tree (..), decodeTree, encodeTree)
import Aihc.Yaml (decodeYamlFile)
import Aihc.Wasm.Engine (Engine, engineGuestPath, linkSharedModule, loadSharedModule, runClosure, startGuest, withEngine)
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, cancel, waitCatch)
import Control.Exception (IOException, SomeException, bracket, displayException, try)
import Control.Monad (foldM, forM, forM_, void, when, (>=>))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit, isSpace)
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (find, isInfixOf, isPrefixOf, isSuffixOf, sort, stripPrefix, tails)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), fromGregorian)
import Numeric (showHex)
import System.Directory
  ( canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    emptyPermissions,
    findExecutable,
    getCurrentDirectory,
    getModificationTime,
    getTemporaryDirectory,
    listDirectory,
    removeDirectoryRecursive,
    removeFile,
    setModificationTime,
    setOwnerExecutable,
    setOwnerReadable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isRelative, joinPath, splitDirectories, takeDirectory, takeExtension, (</>))
import System.IO (hClose, openTempFile)
import System.IO qualified as SystemIO
import System.IO.Error (ioeGetErrorString)
import System.IO.Temp (withSystemTempDirectory)
import System.Info qualified
import System.Process (CreateProcess (..), createPipe, proc, readCreateProcessWithExitCode, readProcess, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Aihc.FuzzCommand (fuzzCommandTests)
import Test.Aihc.SeedStore
  ( Sandbox (..),
    SeedStore,
    acquireCoreStore,
    acquireEngineStore,
    acquireHostPrimStore,
    acquireOptimizedPrimStore,
    acquireOptimizedStore,
    acquireTemplateHaskellStore,
    acquireLlvmLtoStore,
    acquireLtoStore,
    acquirePrimStore,
    buildHostTarget,
    copyWritable,
    findCoreLibraryRoot,
    forceSeedStore,
    installTestTargets,
    lazySeedStore,
    releaseLazySeedStore,
    releaseLazySeedStoreWith,
    releaseSeedStore,
    seedStoreRoot,
    seededPackagePath,
    withSandbox,
  )
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

-- | The core libraries are seeded once for the whole group rather than by each
-- test; see "Test.Aihc.SeedStore". aihc-base is a separate, nested resource so
-- that a test that does not need it never installs it.
tests :: IO TestTree
tests =
  installFixtureTests <&> \fixtureTests ->
    withResource acquireHostPrimStore releaseSeedStore $ \hostPrimStore ->
      -- The prim store has aihc-prim for each target. It is around all
      -- tests, so it is populated only when a test asks for it.
      withResource (lazySeedStore (acquirePrimStore hostPrimStore)) releaseLazySeedStore $ \lazyPrimStore ->
        withResource (acquireCoreStore hostPrimStore) releaseSeedStore $ \coreStore ->
          -- The stores at -O1 serve only a few tests, so they are populated
          -- only when a test asks for them.
          withResource (lazySeedStore acquireOptimizedPrimStore) releaseLazySeedStore $ \lazyOptimizedPrimStore ->
          withResource (lazySeedStore (acquireOptimizedStore (forceSeedStore lazyOptimizedPrimStore))) releaseLazySeedStore $ \lazyOptimizedStore ->
            -- The tests that use template-haskell share one store that holds
            -- it, so that each test does not compile aihc-internal and
            -- aihc-template-haskell again. The build tests and the engine
            -- tests use this store, so it is around all tests.
            withResource (lazySeedStore (acquireTemplateHaskellStore coreStore)) releaseLazySeedStore $ \lazyTemplateHaskellStore ->
              -- The engine store serves the engine tests and a build test
              -- whose splices run in the engine.
              withResource (lazySeedStore (acquireEngineStore (forceSeedStore lazyPrimStore))) (releaseLazySeedStoreWith (mapM_ releaseSeedStore)) $ \lazyEngineStore ->
                let primStore = forceSeedStore lazyPrimStore
                    optimizedPrimStore = forceSeedStore lazyOptimizedPrimStore
                    optimizedStore = forceSeedStore lazyOptimizedStore
                    templateHaskellStore = forceSeedStore lazyTemplateHaskellStore
                    engineStore = forceSeedStore lazyEngineStore
                 in testGroup
                 "aihc"
                 [ -- Every build names its build root and output, so these run
                   -- alongside each other. A build that left either to the working
                   -- directory would need the process's one directory to itself.
                   testGroup
                     "build"
                     [ testCase "builds imported source modules and runs the executable" (test_buildModuleSourceDirectories coreStore),
                       testCase "reports the ambiguous installed module" (test_buildModuleAmbiguousModule coreStore),
                       testCase "reports the generated entry collision" (test_buildModuleEntryCollision coreStore),
                       testCase "writes a link bundle that link-exe turns into the executable" (test_buildModuleLinkBundle coreStore),
                       testCase "parses the optimization level" test_buildModuleOptimizationOption,
                       testCase "parses --check-prim-bounds" test_checkPrimBoundsOption,
                       testCase "parses --hsc2hs" test_hsc2hsOption,
                       testCase "--version prints the name and a version number" test_versionOption,
                       testCase "builds every executable of a Cabal package" (test_buildExecutables coreStore),
                       testCase "evaluates the inputs of a session in one native engine" (test_replNativeSession coreStore),
                       testCase "shares the units of two build roots through the build cache" (test_buildCacheSharesUnits coreStore),
                       testCase "shares the units of two stores through a remote build cache" (test_buildCacheRemote coreStore),
                       testCase "takes the units and then the store packages from a remote build cache" (test_buildCacheStagedDependency optimizedStore),
                       testCase "makes the archive again after a unit comes from the build cache" (test_buildCacheRestoredArchive coreStore),
                       testCase "makes the archive again after a build that failed" (test_buildArchiveAfterFailure coreStore),
                       testCase "gives the same object in each build root" (test_buildRootObjects optimizedStore),
                       testCase "serves a build cache on two streams" test_buildCacheStreams,
                       testCase "names the format of a store that a different aihc wrote" test_foreignStoreFormat,
                       testCase "keeps a build cache entry and its blobs in one object" test_buildCachePackedEntry,
                       testCase "signs an S3 request as the AWS example does" test_buildCacheSignature,
                       testCase "hides the credentials of a remote store URL" test_buildCacheUrlCredentials,
                       testCase "makes a request to a remote store again after a short fault" test_buildCacheSecondTry,
                       testCase "gives one toolchain identity to the same C compiler at two paths" test_toolchainIdentityPaths,
                       testCase "gives a new toolchain identity when a C compiler at the same path adds a macro" test_toolchainIdentityMacro,
                       testCase "builds and runs the test suites of a Cabal package" (test_testSuites coreStore),
                       testCase "runs a test suite with the executable of its own package on the search path" (test_testSuiteOwnTool coreStore),
                       testCase "refuses the root directory of a project and names the targets" test_projectRootTarget,
                       testCase "parses the test command" test_testCommandOptions,
                       testCase "parses the run command at level 1" test_runCommandOptions,
                       testCase "refuses to run a package with two executables" (test_runSelectsOneExecutable coreStore),
                       testCase "gives the exit code of the executable to run" test_runExitCode,
                       testCase "builds against two packages that hold a module of one name" (test_buildSharedModuleName coreStore),
                       testCase "keeps the kinds of a cast right when it inlines a method" (test_buildKindChangeCast coreStore),
                       testCase "builds a module that imports a dependency module of its own name" (test_buildPackageImportSameName coreStore),
                       testCase "hides the modules of a package below a dependency" (test_buildTransitiveModuleName coreStore),
                       testCase "builds the modules that an executable imports but does not list" (test_buildUnlistedModules coreStore),
                       testCase "hides the base of an executable that does not name base" (test_buildHiddenBase coreStore),
                       testCase "hides the own reexports of a package from its modules" (test_buildOwnReexport coreStore),
                       testCase "keeps the dependency of a module that it imports with and without a SOURCE pragma" (test_buildBootAndNormalImport coreStore),
                       testCase "uses one constructor layout for a boot file and its module" (test_buildBootConstructorLayout coreStore),
                       testCase "does the work of an imported function when a partial application is evaluated" (test_buildImportedPartialApplication coreStore),
                       testCase "gives the reexports of a sub-library to the other components of its package" (test_buildSubLibraryReexport coreStore),
                       testCase "starts each executable with the main module that its main-is file declares" (test_buildMainModule coreStore),
                       testCase "removes the literate markup with the unlit program of the component" (test_buildLiterateFilter coreStore),
                       testCase "gives no warning for the generated entry module" (test_buildEntryWarnings coreStore),
                       testCase "gives the same objects and executable in each build directory" (test_buildReproducible coreStore),
                       testCase "compiles cxx-sources and links the C++ standard library" (test_buildCxxSources coreStore),
                       testCase "assembles asm-sources and links their objects" (test_buildAsmSources coreStore),
                       testCase "links C code that calls foreign exports" (test_buildForeignExport coreStore),
                       testCase "links the HsBase.h open flag functions that packages import" (test_buildHsBaseOpenFlags coreStore),
                       testCase "copies a stable pointer and frees function pointers from C code" (test_buildStablePtrCopy coreStore),
                       testCase "gives the -with-rtsopts options of a Cabal executable to the runtime" (test_buildRuntimeOptions coreStore),
                       testCase "gives the source of a value to whereFrom with --info-table-map" (test_buildInfoTableMap coreStore),
                       testCase "counts the tick boxes of a program with --coverage" (test_buildCoverage optimizedStore),
                       testCase "runs other threads during a safe foreign call" (test_buildSafeCallHandover coreStore),
                       testCase "ends an STM wait when a timer fires before the wait starts" (test_buildStmTimerWake coreStore),
                       testCase "derives Eq, Ord, and Show from tables" (test_buildDerivedTables coreStore),
                       testCase "frees the input that an old thunk consumes" (test_buildOldThunkInput coreStore),
                       testCase "ends an STM descriptor wait when the descriptor becomes ready" (test_buildStmDescriptorWake coreStore),
                       testCase "raises a deadlock exception only in the newest blocked thread" (test_buildStmDeadlock coreStore),
                       testCase "waits for the action of runInBoundThread after an exception" (test_buildBoundWait coreStore),
                       testCase "runs the finalizer of a weak pointer after its key dies" (test_buildWeakPointers coreStore),
                       testCase "ends an STM wait at a commit of a variable that the transaction read" (test_buildStmSelectiveWake coreStore),
                       testCase "gives an exception to each thread that evaluates its thunk" (test_buildSharedException coreStore),
                       testCase "links the extra-libraries of a package" (test_buildExtraLibraries coreStore),
                       testCase "uses LLD unless a package selects a linker" (test_buildLinker coreStore),
                       testCase "links each framework of a package" (test_buildFrameworks coreStore),
                       testCase "keeps the intermediate output of the executable modules" (test_buildModuleKeepIntermediates coreStore),
                       testCase "reuses the store packages that cannot run splices in each splice mode" (test_buildSpliceModeReusesStore coreStore),
                       testCase "reuses the modules that import a store package of the same build" (test_buildReusesAfterStorePackage optimizedStore),
                       testCase "compiles again when the package stamp does not agree with the library or the artifacts" (test_buildPackageStamp coreStore),
                       testCase "compiles a module again when an earlier build with an error changed the interface below" (test_buildAfterError optimizedStore),
                       testCase "checks a module again when the set of visible instances changes, but not for a new import below" (test_buildVisibleFacts coreStore),
                       testCase "checks the interfaces of the store entry that the build uses" (test_buildOtherStoreEntry optimizedStore),
                       testCase "finds the store entries when the store is also the build root" test_stampStoreIsBuildRoot,
                       testGroup "fuzz" (fuzzCommandTests coreStore),
                       testGroup
                         "splices"
                         [ testCase "runs the splices of a program as native code without the sandbox" (test_buildNativeSplices templateHaskellStore),
                           testCase "gives the messages of a splice to the progress reporter" (test_buildSpliceMessages templateHaskellStore),
                           testCase "flattens a splice that names a module that its module does not import" (test_flattenOwnModule templateHaskellStore),
                           testCase "compiles and links the foreign source files that a splice adds" (test_buildSpliceForeignSource templateHaskellStore),
                           testCase "builds against two packages that define one C symbol" (test_buildSharedCSymbol templateHaskellStore),
                           testCase "adds the declarations of addTopDecls to the top level of a module" (test_buildTopLevelDeclarations templateHaskellStore),
                           testCase "gives a splice its file from the package directory of a path that is not normal" (test_buildSpliceSourceFile templateHaskellStore),
                           testCase "runs a splice that calls a function of a different local package" (test_buildSpliceLocalPackage templateHaskellStore engineStore),
                           testCase "runs a splice of an executable that has the name of its package and calls its library" (test_buildSpliceOwnLibrary templateHaskellStore),
                           testCase "runs a splice that calls a function of a module that a library of its package gives again" (test_buildSpliceReexportedModule templateHaskellStore),
                           testCase "does not run the splices of a module that did not change" (test_buildReusesSpliceModule templateHaskellStore),
                           testCase "runs the splices of a module again when the code that they run changes" (test_buildSpliceRunsAgain templateHaskellStore engineStore),
                           testCase "checks a module again for a private value of an import only when a splice can name it" (test_buildPrivateValue templateHaskellStore),
                           testCase "runs the splices of a module again when a file of addDependentFile changes" (test_buildDependentFile templateHaskellStore),
                           testCase "runs the actions of addModFinalizer after the last splice of a module" (test_buildModuleFinalizers templateHaskellStore),
                           testCase "counts the names that only a splice uses as used" (test_buildSpliceUsesNames templateHaskellStore),
                           testCase "gives a new name to a variable that a pattern of a quote binds" (test_buildQuoteNewNames templateHaskellStore),
                           testCase "gives a nested quote the value of a variable that the splice around it binds" (test_buildSpliceBoundVariables templateHaskellStore),
                           testCase "runs the quotes of a package that does not depend on template-haskell" (test_buildQuoteBelow templateHaskellStore)
                         ],
                       -- The --lto builds need core libraries built with the flag,
                       -- which the other stores do not hold.
                       withResource acquireLtoStore releaseSeedStore $ \ltoStore ->
                         testGroup
                           "lto"
                           [ testCase "compiles the merged program of each executable once" (test_lto ltoStore),
                             testCase "reads an Integer from memory after the writes before it" (test_ltoIntegerFromAddress ltoStore),
                             testCase "clears the words behind a value that replaces a larger thunk" (test_ltoReplacedThunkWords ltoStore),
                             testCase "applies an unknown partial constructor to more than one argument" (test_ltoPartialConstructorApplication ltoStore),
                             testCase "builds a program with the object model of the command line" (test_ltoObjectModel ltoStore),
                             testCase "starts a thunk again after a collection or a switch of the thread" (test_ltoReplayedThunk ltoStore),
                             testCase "makes a partial application for an abstract result" (test_ltoAbstractResultApply ltoStore),
                             testCase "switches the thread in a loop that reads an evaluated thunk" (test_ltoEvaluatedLoop ltoStore),
                             testCase "runs a safe foreign call of a shared thunk one time" (test_ltoSafeCallThunk ltoStore),
                             testCase "removes the assertions that the level and the options ignore" (test_ltoIgnoreAsserts ltoStore)
                           ],
                       -- The llvm target links a --lto build through LLVM's own
                       -- link-time optimization, so its store is separate as well.
                       withResource acquireLlvmLtoStore releaseSeedStore $ \llvmLtoStore ->
                         testCase "optimizes the whole program of the llvm target at link time" (test_ltoLlvm llvmLtoStore)
                     ],
                   testGroup
                     "install"
                     -- A test whose package depends on base gets the store that holds
                     -- aihc-base. With aihc-prim alone, each such test would compile
                     -- aihc-base again. The code-quality fixtures choose per fixture.
                     [ testGroup "code-quality" (fixtureTests primStore coreStore optimizedPrimStore),
                       testGroup
                         "engine"
                         [ testCase "runs closures of a position-independent package in an engine image" (test_engineClosures engineStore),
                           testCase "converts the result of a Template Haskell computation in an engine image" (test_engineSplice engineStore),
                           testCase "runs the splices and quotes of a program" (test_buildSplices templateHaskellStore engineStore),
                           testCase "runs the splices of a test suite" (test_testSuiteSplices templateHaskellStore engineStore),
                           testCase "reports the error of a module below a splice" (test_buildSpliceAboveError templateHaskellStore engineStore),
                           testCase "evaluates the inputs of a session in one instance" (test_replWasmSession engineStore)
                         ],
                       testCase "gives the same store in each place" (test_installReproducibleStore coreStore),
                       testCase "compiles and archives capi wrappers" (test_installCapi primStore),
                       testCase "spells capi pointer arguments from CTYPE pragmas" (test_installCapiCType primStore),
                       testCase "installs the runtime as the aihc-rts package" (test_installRuntimePackage primStore),
                       testCase "gives the runtime of a profile build its own store entry" (test_installProfileRuntimeEntry primStore),
                       testCase "resolves an include of an RTS header" (test_installRtsHeaderInclude coreStore),
                       testCase "compiles a C source again when a header of the package changes" (test_installCSourceHeader coreStore),
                       testCase "defines the GHC version macros for a C source" (test_installCSourceGhcVersion coreStore),
                       testCase "reuses a module with a type warning" (test_installReusesWarningModule primStore),
                       testCase "reuses the importers of a module whose body changed" (test_installReusesImportersOfBodyChange primStore),
                       testCase "compiles the importers after a change of a COMPLETE pragma" (test_installCompletePragma primStore),
                       testCase "compiles the importers of a module whose inlined body changed" (test_installCompilesImportersOfInlinedBody optimizedPrimStore),
                       testCase "compiles an importer only for a change to the part of an interface that it uses" (test_installInterfaceParts optimizedPrimStore),
                       testCase "keeps an importer when a different interface still has the same facts of a name" (test_installInterfaceFacts optimizedPrimStore),
                       testCase "keeps an importer when an interface gets the facts of a name of a store package" (test_installStoreInterfaceFacts optimizedPrimStore),
                       testCase "keeps the object of a module after a new comment" (test_installKeepsObject optimizedPrimStore),
                       testCase "wraps a capi import of an RTS entry point" (test_installRtsCapi coreStore),
                       testCase "defines MIN_VERSION macros from the installed dependency versions" (test_installMinVersionMacros coreStore),
                       testCase "installs a package again when pkg-config gives new flags" (test_installPkgConfigFlags coreStore),
                       testCase "core-libs versions match the emulated GHC release" test_coreLibsMatchRelease,
                       testCase "selects Cabal source dirs by target architecture" (test_installArchSourceDirs primStore),
                       testCase "builds a Hackage release above a local package in place" (test_installHackageAboveLocal primStore),
                       testCase "waits for a package that compiles below a store package" (test_installBelowStorePackage coreStore),
                       testCase "applies the warning flags to stored warnings and compiles no module again" (test_installStoredWarnings coreStore),
                       testCase "gives the warnings for a necessary boot file" (test_installRequiredBootFile primStore),
                       -- This one installs aihc-prim into an empty store on purpose: it is
                       -- the test that covers the install the seed store performs.
                       testCase "parses Hackage package targets" test_parsePackageTarget
                     ],
                   testGroup
                     "tasks"
                     [ testCase "a cancelled memo owner gives no result to the tasks that wait" test_memoCancelledOwner,
                       testCase "the timeline has no more rows than slots" test_timelineSlotRows,
                       testCase "a task with a critical chain goes first" test_criticalChainFirst,
                       testCase "gives the SHA-256 digest of a string in chunks" test_sha256Chunks,
                       testCase "a task with a short chain keeps its place" test_shortChainKeepsPlace
                     ],
                   testGroup
                     "upgrade"
                     [ testCase "reads the version and the digest of a target from SHA256SUMS" test_upgradeReleaseInSums,
                       testCase "finds the executables of a package manager" test_upgradePackageManagers,
                       testCase "keeps each version and selects one with a link" test_upgradeVersions
                     ],
                   testGroup
                     "artifacts"
                     [ testCase "resolve artifacts keep each kind of export entry" test_resolveArtifactRoundTrip
                     ],
                   testGroup
                     "sources"
                     [ testCase "the POSIX type widths match the platform headers" test_posixTypeWidths,
                       testCase "the sigset_t size matches the platform headers" test_sigsetSize,
                       testCase "the errno numbers match the platform headers" test_errnoNumbers,
                       testCase "an included header is part of the module digest" test_moduleDepsIncludedHeader,
                       testCase "reads the headers out of a compiler dependency file" test_parseDependencyFile
                     ]
                 ]

-- | A release has each executable also with a name that has no version, and
-- it has packages. Neither gives the version of the release.
test_upgradeReleaseInSums :: Assertion
test_upgradeReleaseInSums = do
  assertEqual "linux-amd64" (Just ("1.10.0", "d2")) (release "linux-amd64")
  assertEqual "apple-arm64" (Just ("1.10.0", "d1")) (release "apple-arm64")
  assertEqual "a host without a release" Nothing (release "wasm32-wasip3")
  where
    release target = (\(version, digest) -> (showVersion version, digest)) <$> releaseInSums target sums
    sums =
      unlines
        [ "d3  aihc-apple-arm64.gz",
          "d4  aihc-linux-amd64.gz",
          "d1  aihc-1.10.0-apple-arm64.gz",
          "d2  aihc-1.10.0-linux-amd64.gz",
          "d5  aihc-1.10.0-web.tar.gz",
          "d6  aihc_1.10.0-1_amd64.deb"
        ]

test_upgradePackageManagers :: Assertion
test_upgradePackageManagers = do
  forM_ ["/nix/store/abc-aihc-1.3.0/bin/aihc", "/opt/homebrew/Cellar/aihc/1.3.0/bin/aihc", "/usr/bin/aihc"] $ \path ->
    assertBool path (isJust (packageManagerAdvice path))
  forM_ ["/usr/local/bin/aihc", "/home/user/.local/bin/aihc"] $ \path ->
    assertEqual path Nothing (packageManagerAdvice path)

-- | The scripts stand for executables of aihc. The test starts with the
-- plain file of the install instructions.
test_upgradeVersions :: Assertion
test_upgradeVersions =
  withSystemTempDirectory "aihc-upgrade" $ \directory -> do
    let path = directory </> "aihc"
        script version = "#!/bin/sh\necho 'aihc " <> version <> "'\n"
        add = addVersion directory 0o755 "2.0.0"
        assertFiles files = assertEqual "the files of the directory" files . sort =<< listDirectory directory
        assertRuns version = assertEqual "the selected version" ("aihc " <> version <> "\n") =<< readProcess path ["--version"] ""
        assertFails action = try action >>= either (\err -> const (pure ()) (err :: IOException)) (const (assertFailure "the step did not fail"))
    BL.writeFile path (script "1.0.0")
    setPermissions path (setOwnerReadable True (setOwnerWritable True (setOwnerExecutable True emptyPermissions)))
    forM_ [script "1.1.0", "not an executable"] $ \bytes -> do
      assertFails (add bytes)
      assertFiles ["aihc"]
    add (script "2.0.0")
    assertRuns "1.0.0"
    selectVersion directory "2.0.0"
    assertFiles ["aihc", "aihc-1.0.0", "aihc-2.0.0"]
    assertRuns "2.0.0"
    selectVersion directory "1.0.0"
    assertFiles ["aihc", "aihc-1.0.0", "aihc-2.0.0"]
    assertRuns "1.0.0"
    -- A file that is not aihc stays.
    removeFile path
    BL.writeFile path "notes"
    assertFails (selectVersion directory "2.0.0")
    assertEqual "the other file" "notes" =<< BL.readFile path

-- | The suffix the backend adds beside the object file it emits.
nativeArtifactExtension :: NativeTarget -> FilePath
nativeArtifactExtension target =
  case target of
    AppleArm64 -> ".lir"
    LinuxAmd64 -> ".lir"
    Llvm -> ".ll"
    Wasm32Wasip3 -> ".s"

-- | The target an install test names.
--
-- The backend of the host, always. An install test used to be free to name a
-- foreign target, because compiling Haskell for one needs nothing of it, and
-- the seed store carried aihc-prim for every target they named. They no
-- longer do: an install that reaches @aihc-base@ can need a C toolchain for
-- its target, and the host has one only for itself.
hostBackendTarget :: IO NativeTarget
hostBackendTarget = maybe (assertFailure "the host has a native aihc backend") pure hostNativeTarget

-- | The POSIX widths @aihc-internal@ assumes are the widths the platform's own
-- headers give.
--
-- @GHC.Internal.System.Posix.Types.Repr@ states, per platform, how wide each POSIX type is
-- and whether it is signed. A Haskell module cannot ask the C headers, so
-- those numbers are written by hand, and a wrong one is silent: the FFI
-- passes the wrong number of bytes and a program misreads a @stat@ buffer
-- rather than failing to build.
--
-- This test turns the module into C and lets the C compiler settle it. Each
-- alias becomes a pair of static assertions about the type it stands for, and
-- the file is compiled against the real headers of the platform the test runs
-- on. Nothing here states a width of its own; the only numbers are the ones
-- read out of the module, so the test cannot agree with a mistake.
--
-- It checks the platform it runs on, which is the one whose headers are at
-- hand: @src-darwin@ on a Mac, @src-linux@ on Linux. The wasm32 widths go
-- unchecked, and four of them are a choice rather than a fact, as that
-- module's own comment says.
test_posixTypeWidths :: Assertion
test_posixTypeWidths = do
  target <- case hostNativeTarget of
    Just hostTarget -> pure hostTarget
    Nothing -> assertFailure "the POSIX widths are stated for a host aihc has a target for"
  -- The sources of aihc-internal, not of the compiler: the width modules belong
  -- to the library, and a nix build hands each its own store path.
  internalRoot <- packageSourceRoot "AIHC_INTERNAL_SRC" "aihc-internal"
  let platformDirectory = posixWidthModuleDirectory
  widths <- readPosixTypeWidths (internalRoot </> platformDirectory </> "GHC" </> "Internal" </> "System" </> "Posix" </> "Types" </> "Repr.hs")
  assertEqual "every POSIX alias has a width" (sort (map fst posixTypeCNames)) (sort (map fst widths))
  (compiler, targetArguments) <- backendCompiler target
  withTempDir "aihc-posix-type-widths" $ \directory -> do
    let source = directory </> "widths.c"
    writeFile source (renderPosixWidthAssertions widths)
    (status, out, err) <-
      readProcessWithExitCode compiler (targetArguments <> ["-std=c11", "-fsyntax-only", source]) ""
    assertEqual ("the platform headers agree with " <> platformDirectory <> "\n" <> out <> err) ExitSuccess status

-- | The @errno@ numbers @aihc-internal@ states for this platform are the numbers
-- the platform's own @errno.h@ gives.
--
-- @GHC.Internal.Foreign.C.Error.Repr@ states them per platform for the same reason the
-- widths above are stated per platform, and a wrong number is silent in the
-- worst way: an operation that failed with one error is reported as another.
--
-- The check is the same one: each number becomes a static assertion,
-- compiled against the headers of the platform the test runs on. A number of
-- @-1@ is the claim that the platform does not have the error at all, so it
-- asserts the name is undefined rather than comparing against it.
test_errnoNumbers :: Assertion
test_errnoNumbers = do
  target <- case hostNativeTarget of
    Just hostTarget -> pure hostTarget
    Nothing -> assertFailure "the errno numbers are stated for a host aihc has a target for"
  internalRoot <- packageSourceRoot "AIHC_INTERNAL_SRC" "aihc-internal"
  let platformDirectory = posixWidthModuleDirectory
  numbers <- readErrnoNumbers (internalRoot </> platformDirectory </> "GHC" </> "Internal" </> "Foreign" </> "C" </> "Error" </> "Repr.hs")
  assertBool "the platform module states errno numbers" (not (null numbers))
  (compiler, targetArguments) <- backendCompiler target
  withTempDir "aihc-errno-numbers" $ \directory -> do
    let source = directory </> "errno.c"
    writeFile source (renderErrnoAssertions numbers)
    (status, out, err) <-
      readProcessWithExitCode compiler (targetArguments <> ["-std=c11", "-fsyntax-only", source]) ""
    assertEqual ("the platform headers agree with " <> platformDirectory <> "\n" <> out <> err) ExitSuccess status

-- | Read the @cErrnoPERM = 1@ lines of a platform's errno module, each as the
-- name the C headers spell and the number stated for it.
readErrnoNumbers :: FilePath -> IO [(String, Int)]
readErrnoNumbers path = do
  contents <- readFile path
  pure
    [ ('E' : rest, read number)
    | [name, "=", number] <- map words (lines contents),
      Just rest <- [stripPrefix "cErrno" name]
    ]

-- | A static assertion per errno number.
renderErrnoAssertions :: [(String, Int)] -> String
renderErrnoAssertions numbers =
  unlines (["#include <errno.h>"] <> concatMap assertion numbers)
  where
    assertion (name, number)
      | number == negate 1 =
          [ "#ifdef " <> name,
            "_Static_assert(0, \"" <> name <> " is defined here, but aihc-internal gives it -1\");",
            "#endif"
          ]
      | otherwise =
          [ "#ifndef " <> name,
            "_Static_assert(0, \"" <> name <> " is not defined here, but aihc-internal gives it " <> show number <> "\");",
            "#else",
            "_Static_assert(" <> name <> " == " <> show number <> ", \"" <> name <> "\");",
            "#endif"
          ]

-- | The @sigset_t@ size @aihc-internal@ assumes is the size the platform's own
-- headers give.
--
-- @GHC.Internal.System.Posix.Internals.Repr@ states it per platform for the same reason
-- the widths above are stated per platform, and a wrong number is just as
-- silent: a caller allocates a buffer of it and hands the buffer to
-- @sigprocmask@, which writes the size the platform really uses.
--
-- The check is the same one: the number becomes a static assertion, compiled
-- against the headers of the platform the test runs on. WASI has no
-- @sigset_t@ at all, so nothing there is checked and nothing there is used.
test_sigsetSize :: Assertion
test_sigsetSize = do
  target <- case hostNativeTarget of
    Just hostTarget -> pure hostTarget
    Nothing -> assertFailure "the sigset_t size is stated for a host aihc has a target for"
  internalRoot <- packageSourceRoot "AIHC_INTERNAL_SRC" "aihc-internal"
  let platformDirectory = posixWidthModuleDirectory
  size <- readSigsetSize (internalRoot </> platformDirectory </> "GHC" </> "Internal" </> "System" </> "Posix" </> "Internals" </> "Repr.hs")
  (compiler, targetArguments) <- backendCompiler target
  withTempDir "aihc-sigset-size" $ \directory -> do
    let source = directory </> "sigset.c"
    writeFile
      source
      ( unlines
          [ -- sigset_t is POSIX rather than ISO C, and -std=c11 defines
            -- __STRICT_ANSI__, which turns glibc's default feature-test
            -- macros off and hides it. _GNU_SOURCE turns them back on, and
            -- has to come before any header. Darwin declares it either way.
            "#define _GNU_SOURCE 1",
            "#include <signal.h>",
            "_Static_assert(sizeof(sigset_t) == " <> show size <> ", \"sigset_t size\");"
          ]
      )
    (status, out, err) <-
      readProcessWithExitCode compiler (targetArguments <> ["-std=c11", "-fsyntax-only", source]) ""
    assertEqual ("the platform headers agree with " <> platformDirectory <> "\n" <> out <> err) ExitSuccess status

-- | Read the @sizeofSigsetT = 4@ line of a platform's size module.
readSigsetSize :: FilePath -> IO Int
readSigsetSize path = do
  contents <- readFile path
  case [size | ["sizeofSigsetT", "=", size] <- map words (lines contents)] of
    [size] -> pure (read size)
    _ -> assertFailure ("cannot read the sigset_t size out of " <> path)

-- | The C type each alias of @GHC.Internal.System.Posix.Types.Repr@ stands for.
posixTypeCNames :: [(String, String)]
posixTypeCNames =
  [ ("CBlkCntRep", "blkcnt_t"),
    ("CBlkSizeRep", "blksize_t"),
    ("CCcRep", "cc_t"),
    ("CClockIdRep", "clockid_t"),
    ("CDevRep", "dev_t"),
    ("CFsBlkCntRep", "fsblkcnt_t"),
    ("CFsFilCntRep", "fsfilcnt_t"),
    ("CGidRep", "gid_t"),
    ("CIdRep", "id_t"),
    ("CInoRep", "ino_t"),
    ("CKeyRep", "key_t"),
    ("CModeRep", "mode_t"),
    ("CNfdsRep", "nfds_t"),
    ("CNlinkRep", "nlink_t"),
    ("COffRep", "off_t"),
    ("CPidRep", "pid_t"),
    ("CRLimRep", "rlim_t"),
    ("CSocklenRep", "socklen_t"),
    ("CSpeedRep", "speed_t"),
    ("CTcflagRep", "tcflag_t"),
    ("CUidRep", "uid_t")
  ]

-- | Read the @type CFooRep = Int32@ lines of a platform's width module as the
-- number of bytes and whether the type is signed.
readPosixTypeWidths :: FilePath -> IO [(String, (Int, Bool))]
readPosixTypeWidths path = do
  contents <- readFile path
  mapM parseLine [line | line <- lines contents, "type " `isPrefixOf` line]
  where
    parseLine line =
      case words line of
        ["type", name, "=", haskellType] -> (,) name <$> widthOf haskellType
        _ -> assertFailure ("cannot read a width out of " <> path <> ": " <> line)
    widthOf haskellType =
      case haskellType of
        'I' : 'n' : 't' : bits -> pure (read bits `div` 8, True)
        'W' : 'o' : 'r' : 'd' : bits -> pure (read bits `div` 8, False)
        _ -> assertFailure ("not a sized integer type in " <> path <> ": " <> haskellType)

-- | A C file that holds the widths against the platform's own headers.
renderPosixWidthAssertions :: [(String, (Int, Bool))] -> String
renderPosixWidthAssertions widths =
  unlines
    ( [ -- glibc hides blksize_t and key_t behind its feature-test macros, and
        -- -std=c11 defines __STRICT_ANSI__, which turns the default set off.
        -- _GNU_SOURCE turns all of them back on. It has to come before any
        -- header, and it changes what the headers declare, never how wide a
        -- type is. Darwin declares these types either way.
        "#define _GNU_SOURCE 1",
        "",
        "#include <poll.h>",
        "#include <sys/resource.h>",
        "#include <sys/socket.h>",
        "#include <sys/types.h>",
        "#include <termios.h>",
        "#include <time.h>",
        ""
      ]
        <> concatMap assertions posixTypeCNames
    )
  where
    assertions (name, cName) =
      case lookup name widths of
        Nothing -> []
        Just (bytes, signed) ->
          [ "_Static_assert(sizeof(" <> cName <> ") == " <> show bytes <> ", \"" <> cName <> " width\");",
            "_Static_assert(((" <> cName <> ")-1 < (" <> cName <> ")0) == " <> (if signed then "1" else "0") <> ", \"" <> cName <> " signedness\");"
          ]

-- | The digest of a preprocessed module covers the headers it includes:
-- editing one changes the digest even though the module itself is untouched.
test_moduleDepsIncludedHeader :: Assertion
test_moduleDepsIncludedHeader =
  withTempDir "aihc-module-deps-header" $ \root -> do
    let sourceDir = root </> "src"
        includeDir = root </> "include"
        fileInfo =
          HackageCabal.FileInfo
            { HackageCabal.fileInfoPath = sourceDir </> "Demo.hs",
              HackageCabal.fileInfoName = "src" </> "Demo.hs",
              HackageCabal.fileInfoExtensions = ["CPP"],
              HackageCabal.fileInfoCppOptions = [],
              HackageCabal.fileInfoIncludeDirs = [includeDir],
              HackageCabal.fileInfoLanguage = Just "Haskell2010",
              HackageCabal.fileInfoDependencies = [],
              HackageCabal.fileInfoBuildTools = [],
              HackageCabal.fileInfoPreprocessor = Nothing,
              HackageCabal.fileInfoC2hsHeader = Nothing,
              HackageCabal.fileInfoLiterateFilter = Nothing,
              HackageCabal.fileInfoLayoutChecks = CheckLayout,
              HackageCabal.fileInfoIgnoreAsserts = Nothing,
              HackageCabal.fileInfoUnboxStrictFields = Nothing
            }
        -- The module includes a header of its own, so the compiler headers
        -- are not needed and their directory stays empty.
        digest = moduleDepsDigest . parsedFileDeps <$> parseInterfaceFile (root </> "headers") root mempty fileInfo
    createDirectoryIfMissing True sourceDir
    createDirectoryIfMissing True includeDir
    writeFile (sourceDir </> "Demo.hs") (unlines ["module Demo (demo) where", "#include \"demo.h\"", "demo = VALUE"])
    writeFile (includeDir </> "demo.h") (unlines ["#define VALUE ()"])
    original <- digest
    unchanged <- digest
    assertEqual "an unchanged module keeps its digest" original unchanged
    writeFile (includeDir </> "demo.h") (unlines ["/* the value the module reads */", "#define VALUE ()"])
    changed <- digest
    assertBool "an edited header changes the digest" (original /= changed)

-- | The scope encoder must keep each constructor of a resolved name.
--
-- The essential property is that the encoder and the decoder agree on
-- every kind of export entry and on all three constructors of an entity.
-- No fixture can test this property. Exports hold only top-level names,
-- thus source text cannot put a local entity or built-in syntax in the
-- exports that the compiler writes to the store. This test is a
-- hand-written exception to the fixture rule.
test_resolveArtifactRoundTrip :: Assertion
test_resolveArtifactRoundTrip = do
  let entries =
        [ ExportTerm "here" (EntityLocal (LocalId 7)),
          ExportTerm "syntax" EntitySyntax,
          ExportTerm "value" (EntityGlobal (GlobalName "value" (PackageId "demo") "Demo" ResolutionNamespaceTerm)),
          -- A name that is not ASCII, and an entity with a different name.
          ExportTerm "größe" (EntityGlobal (GlobalName "size" (PackageId "other") "Other" ResolutionNamespaceTerm)),
          ExportType "Box" (EntityGlobal (GlobalName "Box" (PackageId "demo") "Demo" ResolutionNamespaceType)),
          ExportConstructors "Box" ["MkBox"],
          ExportRecordFields "MkBox" ["unBox"],
          ExportMethods "Shown" ["shown"],
          ExportAssociatedTypes "Shown" ["Elem"],
          ExportFixity "<+>" (OperatorFixity Syntax.InfixL 6),
          ExportMethodClass
            (EntityGlobal (GlobalName "shown" (PackageId "demo") "Demo" ResolutionNamespaceTerm))
            (EntityGlobal (GlobalName "Shown" (PackageId "demo") "Demo" ResolutionNamespaceType))
        ]
      exports = exportsFromEntries entries
      artifact = ResolveArtifact "Demo" exports
      bytes = encodeResolveArtifact artifact
  decoded <- either (assertFailure . ("invalid resolve artifact: " <>)) pure (decodeResolveArtifact bytes)
  assertEqual "export entries" (exportsEntries exports) (exportsEntries (resolveArtifactExports decoded))
  assertBool "resolve artifact round trip" (artifact == decoded)

-- | Replace the duration of a progress line with @<time>@, so that a
-- fixture can state the line.
normalizeProgressLine :: String -> String
normalizeProgressLine line =
  case breakOnLast " in " line of
    Just (prefix, _) | "built " `isPrefixOf` line -> prefix <> " in <time>"
    _ -> line
  where
    breakOnLast needle text =
      case [index | index <- [0 .. length text - length needle], needle `isPrefixOf` drop index text] of
        [] -> Nothing
        indexes -> Just (splitAt (last indexes) text)

-- | Each package fixture specifies its expected error or stored constructors.
data InstallFixture = InstallFixture
  { installFixtureError :: Maybe String,
    installFixtureTyCons :: [(String, [String])],
    installFixtureGrin :: [(String, String)],
    installFixtureOptimization :: OptimizationLevel,
    installFixtureInput :: FilePath,
    -- | Give the input as a relative path from the working directory, as a
    -- user does with @aihc install .@.
    installFixtureRelativeInput :: Bool,
    installFixtureImmutable :: Bool,
    installFixtureNoCode :: Bool,
    installFixtureReinstall :: Bool,
    -- | A directory of local packages the installed package can depend on,
    -- relative to the fixture.
    installFixtureWorkspace :: Maybe FilePath,
    -- | Variables set in the environment of the test process while the
    -- package installs, for a fixture about what the tools aihc runs
    -- inherit.
    installFixtureEnvironment :: [(String, String)],
    -- | The package depends on base, so it gets the seeded store that holds
    -- aihc-base. The other fixtures get the smaller store, which is faster
    -- to copy.
    installFixtureNeedsBase :: Bool,
    -- | The progress lines the install writes when its output is not a
    -- terminal. A duration in a line is compared as @<time>@.
    installFixtureProgress :: Maybe [String]
  }

installFixture :: J.Value -> D.Decoder InstallFixture
installFixture = D.objectWithExtraKeys $ do
  status <- D.field "status" D.text
  if status == "pass"
    then
      InstallFixture
        <$> D.optionalField "expect-error" string
        <*> D.fieldOr "expect-type-constructors" [] (D.list (pair string (D.list string)))
        <*> D.fieldOr "expect-grin" [] (D.list (pair string string))
        <*> D.fieldOr "optimization" O0 (D.int >=> parseOptimization)
        <*> D.fieldOr "input" "." string
        <*> D.fieldOr "relative-input" False D.bool
        <*> D.fieldOr "immutable" False D.bool
        <*> D.fieldOr "no-code" True D.bool
        <*> D.fieldOr "check-reinstall" False D.bool
        <*> D.optionalField "workspace" string
        <*> (Map.toList . Map.fromList . map (\(key, item) -> (T.unpack key, item)) <$> D.fieldOr "environment" [] (D.members string))
        <*> D.fieldOr "needs-base" False D.bool
        <*> D.optionalField "expect-progress" (D.list string)
    else D.fieldsFail "install fixtures require pass status"
  where
    string = fmap T.unpack . D.text
    pair left right input = case input of
      J.Array [a, b] -> (,) <$> left a <*> right b
      _ -> D.failDecode "expected an array of two elements"
    parseOptimization :: Int -> D.Decoder OptimizationLevel
    parseOptimization level = case level of
      0 -> pure O0
      1 -> pure O1
      2 -> pure O2
      _ -> D.failDecode "optimization must be 0, 1, or 2"

-- | One test for each code-quality fixture, so that the fixtures run in
-- parallel. A fixture directory that cannot be read becomes one test that
-- fails, because the test tree must not fail before the tests start.
installFixtureTests :: IO (IO SeedStore -> IO SeedStore -> IO SeedStore -> [TestTree])
installFixtureTests = do
  listing <- try $ do
    root <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/code-quality"
    names <- sort <$> listDirectory root
    pure (root, names)
  pure $ \getPrimStore getCoreStore getOptimizedPrimStore ->
    case listing :: Either SomeException (FilePath, [FilePath]) of
      Left err -> [testCase "code-quality install fixtures" (assertFailure (displayException err))]
      Right (root, names) ->
        [testCase name (testInstallFixture getPrimStore getCoreStore getOptimizedPrimStore root name) | name <- names]

testInstallFixture :: IO SeedStore -> IO SeedStore -> IO SeedStore -> FilePath -> FilePath -> Assertion
testInstallFixture getPrimStore getCoreStore getOptimizedPrimStore root name = do
  let directory = root </> name
  fixture <- decodeYamlFile installFixture (directory </> "fixture.yaml") >>= either (assertFailure . T.unpack) pure
  assertBool (name <> ": empty expected diagnostic") (maybe True (not . null) (installFixtureError fixture))
  -- A fixture at -O1 that needs only aihc-prim gets aihc-prim at -O1.
  -- The level is a part of the key of a store package, so aihc-prim at
  -- the default level does not serve it.
  let getStore
        | installFixtureNeedsBase fixture = getCoreStore
        | installFixtureOptimization fixture == O1 = getOptimizedPrimStore
        | otherwise = getPrimStore
  withSandbox getStore ("aihc-" <> name) $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let absoluteInput = if installFixtureInput fixture == "." then directory else directory </> installFixtureInput fixture
    input <- if installFixtureRelativeInput fixture then relativeToCurrentDirectory absoluteInput else pure absoluteInput
    let options =
          (InstallOptions input (Just store) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False True False False False Nothing buildHostTarget Nothing defaultPlanOptions)
            { installImmutable = installFixtureImmutable fixture,
              installOptimization = installFixtureOptimization fixture,
              installKeepGrin = not (null (installFixtureGrin fixture)),
              installNoCode = installFixtureNoCode fixture,
              installWorkspace = (directory </>) <$> installFixtureWorkspace fixture
            }
    -- A fixture with expected progress installs through a reporter that
    -- writes to a file, as a redirected command does.
    (progressPath, progressHandle) <- openTempFile (sandboxRoot sandbox) "progress.txt"
    let run installOptions =
          case installFixtureProgress fixture of
            Nothing -> install installOptions
            Just _ -> withProgress progressHandle (`installWith` installOptions)
    outcome <- try $ withEnvironment (installFixtureEnvironment fixture) $ do
      first <- run options
      if installFixtureReinstall fixture
        then run options {installReinstall = True}
        else pure first
    hClose progressHandle
    forM_ (installFixtureProgress fixture) $ \expected -> do
      actual <- lines <$> readFile progressPath
      assertEqual (name <> ": progress output") expected (map normalizeProgressLine actual)
    case outcome :: Either IOException InstallResult of
      Left err -> do
        assertBool (name <> ": unexpected error: " <> show err) (maybe False (`isInfixOf` show err) (installFixtureError fixture))
      Right result ->
        case installFixtureError fixture of
          Just _ -> assertFailure (name <> ": install accepted a package that requires an error")
          Nothing -> do
            forM_ (installFixtureTyCons fixture) $ \(moduleName, expected) -> do
              -- The artifact of a module holds the facts that the module
              -- declares. A consumer also gets the facts of each module
              -- below it, so the test reads those artifacts too.
              let reachableTyCons seen artifactDirectory
                    | artifactDirectory `elem` seen = pure (seen, [])
                    | otherwise = do
                        let path = installStorePath result </> artifactDirectory </> "type.cbor"
                        present <- doesFileExist path
                        if not present
                          then pure (artifactDirectory : seen, [])
                          else do
                            bytes <- BS.readFile path
                            artifact <- either (assertFailure . ((name <> ": invalid type artifact: ") <>)) pure (decodeTypeArtifact bytes)
                            let own = map (T.unpack . tyConName . tciTyCon) (tcInterfaceTyCons (typeArtifactInterface artifact))
                                below = map (T.unpack . T.replace "." "/") (map snd (typeArtifactImports artifact) <> typeArtifactSiblings artifact)
                            foldM (\(seen', found) next -> fmap (found <>) <$> reachableTyCons seen' next) (artifactDirectory : seen, own) below
              (_, actual) <- reachableTyCons [] moduleName
              forM_ expected $ \constructor ->
                assertBool (name <> ": missing type constructor " <> constructor <> " in " <> moduleName) (constructor `elem` actual)
            forM_ (installFixtureGrin fixture) $ \(moduleName, expected) -> do
              actual <- readFile (installStorePath result </> moduleName </> "plain.grin")
              assertBool (name <> ": missing GRIN output " <> expected) (expected `isInfixOf` actual)

-- | Run an action with the variables set in the process environment, and
-- put back what each held before.
withEnvironment :: [(String, String)] -> IO a -> IO a
withEnvironment variables action =
  bracket
    (mapM (\(name, value) -> (,) name <$> lookupEnv name <* setEnv name value) variables)
    (mapM_ (\(name, previous) -> maybe (unsetEnv name) (setEnv name) previous))
    (const action)

test_parsePackageTarget :: Assertion
test_parsePackageTarget = do
  assertEqual "bare name" (Just ("nats", Nothing)) (parsePackageTarget "nats")
  assertEqual "hyphenated name" (Just ("aihc-base", Nothing)) (parsePackageTarget "aihc-base")
  assertEqual "name and version" (Just ("nats", Just "1.1.2")) (parsePackageTarget "nats-1.1.2")
  assertEqual "hyphenated name and version" (Just ("aihc-base", Just "4.21.2.0")) (parsePackageTarget "aihc-base-4.21.2.0")
  assertEqual "path" Nothing (parsePackageTarget "core-libs/aihc-base")
  assertEqual "spaces" Nothing (parsePackageTarget "not a package")

-- | Give a @build@ test a sandbox holding a seeded store, the fixture that
-- the default options compile, and those options. The options build at the
-- default level, which compiles each module to its own object; the seeded
-- core libraries are built at that level. @-O2@ compiles the whole program
-- at once and needs the @lto@ seed store.
withBuildModuleSandbox ::
  IO SeedStore ->
  String ->
  (Sandbox -> FilePath -> FilePath -> BuildOptions -> Assertion) ->
  Assertion
withBuildModuleSandbox getStore prefix action = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/source-directories"
  withSandbox getStore prefix $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let options =
          BuildOptions
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildPackageConstraints = ["aihc-base == 4.21.2.0"],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just (sandboxRoot sandbox </> ".aihc-target"),
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Just (sandboxRoot sandbox </> "program"),
              buildExecutables = [],
              -- A main module reads its lock from the working directory.
              -- The tests run in the package directory, and its lock is
              -- the lock of aihc. That lock names packages that these
              -- plans do not have, so the solver would ask Hackage.
              buildPlanOptions = defaultPlanOptions {planUseLock = False}
            }
    action sandbox fixtureRoot storeRoot options

-- | The guest of an engine image runs closures of a shared module. The
-- closures keep state in the instance, and an exception in a closure does
-- not stop the guest. A static thunk that a closure evaluated keeps its
-- value after collections between the closures. A module of the package
-- includes @sys/mman.h@ for its constants, and a module reads declarations
-- that the WASI libc leaves out. The C types with the width of a pointer have
-- the 32-bit size of the target.
test_engineClosures :: IO (Maybe SeedStore) -> Assertion
test_engineClosures getStore =
  withEngineFixture getStore [] "closures" $ \engine -> do
    let run = runClosure engine noRequest "engine-closures-0.1.0.0" "Closures"
    first <- run "greet"
    second <- run "greet"
    failure <- try (run "failing") :: IO (Either IOException [BS.ByteString])
    third <- run "greet"
    -- The count of the runs is in the instance, so it stays between the
    -- closures and after the exception.
    assertEqual "first run" ["run 1", "5000050000"] first
    assertEqual "second run" ["run 2", "5000050000"] second
    case failure of
      Left err -> assertBool ("the exception text: " <> ioeGetErrorString err) ("the closure failed" `isInfixOf` ioeGetErrorString err)
      Right messages -> assertFailure ("expected an exception, got " <> show messages)
    assertEqual "run after the exception" ["run 3", "5000050000"] third
    -- A static thunk keeps its value between closures. Other closures
    -- cause full collections while no live code refers to the thunk.
    tableFirst <- run "tableSum"
    _ <- run "churn"
    tableSecond <- run "tableSum"
    assertEqual "the first sum of the static list" ["200010000"] tableFirst
    assertEqual "the sum of the static list after the collections" ["200010000"] tableSecond
    memoryMap <- run "memoryMap"
    assertEqual "PROT_READ | PROT_WRITE" ["3"] memoryMap
    wasiHeaders <- run "wasiHeaders"
    assertEqual "sun_path, struct winsize, SCM_RIGHTS, and &pthread_exit" ["[108,8,1,4]"] wasiHeaders
    cTypeSizes <- run "cTypeSizes"
    assertEqual "the sizes of CLong, CIntPtr, and CSize" ["[4,4,4]"] cTypeSizes

-- | A closure runs a Template Haskell computation in the guest and sends
-- its result. The compiler decodes the message and converts it to the
-- surface syntax.
test_engineSplice :: IO (Maybe SeedStore) -> Assertion
test_engineSplice getStore =
  withEngineFixture getStore ["aihc-template-haskell"] "splices" $ \engine -> do
    let spliceWithRequests name = do
          requests <- newIORef []
          let position = TreeNode "(,)" [TreeInteger 1, TreeInteger 1]
              location = TreeNode "Loc" [TreeString "Splices.hs", TreeString "engine-splices", TreeString "Splices", position, position]
              answer bytes = do
                let request = decodeTree bytes >>= requestFromTree
                modifyIORef' requests (request :)
                pure (if request == Right RequestLocation then encodeTree location else BS.empty)
          messages <- runClosure engine answer "engine-splices-0.1.0.0" "Splices" name
          made <- reverse <$> readIORef requests
          case messages of
            [message] -> pure (made, decodeTree message >>= expressionFromTree)
            _ -> assertFailure ("expected one message, got " <> show messages)
        splice name = snd <$> spliceWithRequests name
    application <- splice "application"
    assertEqual
      "an application"
      (Right (Syntax.EApp (Syntax.EVar "negate") (Syntax.EParen (Syntax.ENegate (Syntax.EInt 7 Syntax.TInteger "7")))))
      application
    text <- splice "text"
    assertEqual
      "a tuple with text that is not ASCII"
      (Right (Syntax.ETuple Syntax.Boxed [Just (Syntax.EString "h\233llo" "\"h\\233llo\""), Just (Syntax.EChar 'x' "'x'"), Just (Syntax.EVar (Syntax.mkName (Just "Data.Maybe") Syntax.NameConId "Nothing"))]))
      text
    -- The splice reports a warning, and the compiler gets the report as a
    -- request. The binder and the use of the new name are the same name,
    -- and the text of the name has the mark of a unique name. The first new
    -- name of a module needs the location of the splice.
    (uniqueRequests, unique) <- spliceWithRequests "unique"
    assertEqual "the requests of a report and a new name" [Right (RequestReport False "a warning"), Right RequestLocation] uniqueRequests
    case unique of
      Right (Syntax.ELambdaPats [Syntax.PVar binder] (Syntax.EVar use)) -> do
        assertEqual "the binder and the use" (Syntax.unqualifiedNameText binder) (Syntax.nameText use)
        assertBool ("a unique name: " <> show (Syntax.nameText use)) ("x#u" `T.isPrefixOf` Syntax.nameText use)
      other -> assertFailure ("expected a lambda with one variable, got " <> show other)
    -- The reports of the code in a recover do not go to the compiler when
    -- that code fails.
    (recoveredRequests, recovered) <- spliceWithRequests "recovered"
    assertEqual "no request of the code that failed" [] recoveredRequests
    assertEqual "the result of the handler" (Right (Syntax.EInt 1 Syntax.TInteger "1")) recovered
    -- A splice can name a file that the module depends on.
    dependentFile <- splice "dependentFile"
    assertEqual "the result after addDependentFile" (Right (Syntax.EInt 2 Syntax.TInteger "2")) dependentFile
    -- A bytes literal gives a primitive string literal with one character
    -- for each byte, also for a byte above 127.
    bytesLiteral <- splice "bytes"
    assertEqual "a bytes literal" (Right (Syntax.EStringHash "ab\233" "\"ab\\233\"#")) bytesLiteral
    -- A splice reads a file of its package with a relative path. A read
    -- outside the package directory and a write fail.
    packageFile <- splice "packageFile"
    assertEqual
      "the file, a read outside the package, and a write"
      (Right (Syntax.ETuple Syntax.Boxed [Just (Syntax.EString "one\ntwo\n" "\"one\\ntwo\\n\""), Just (Syntax.EString "denied" "\"denied\""), Just (Syntax.EString "denied" "\"denied\"")]))
      packageFile
    -- A splice reads a file below the root directory of its package.
    packageRoot <- splice "packageRoot"
    assertEqual
      "the root directory of the package, and a file below it"
      (Right (Syntax.ETuple Syntax.Boxed [Just (Syntax.EString "." "\".\""), Just (Syntax.EString "one\ntwo\n" "\"one\\ntwo\\n\"")]))
      packageRoot

-- | The answer to a closure that must not send a request.
noRequest :: BS.ByteString -> IO BS.ByteString
noRequest _ = assertFailure "the closure sent a request"

-- | A build runs the splices of a program in an engine, and the program
-- has their results. The program has splices in expressions, some with
-- expression quotes, splices in the position of a declaration, name
-- quotes, declaration quotes, and pattern quotes. The program is for the
-- host target, and the splices run for @wasm32-wasip3@, so the store has
-- the core libraries of the two targets. The program also depends on a package that its C code
-- makes only for native targets. The splices do not import that package,
-- so the builds for the engine must not compile it.
test_buildSplices :: IO SeedStore -> IO (Maybe SeedStore) -> Assertion
test_buildSplices getStore getEngineStore = do
  available <- getEngineStore
  forM_ available $ \engineStore ->
    withBuildModuleSandbox getStore "aihc-splices" $ \sandbox _fixtureRoot storeRoot options -> do
      copyWritable (seedStoreRoot engineStore) storeRoot
      fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/template-haskell"
      workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
      let output = sandboxRoot sandbox </> "program"
      void $
        buildWithConfig
          (quietProgress SystemIO.stdout)
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildPackageConstraints = buildPackageConstraints options <> ["template-haskell", "native-only == 1.0.0", "macro-gate == 1.0.0"],
              buildWorkspace = Just workspace,
              buildOutput = Just output
            }
          withSandboxedSplices
      (status, out, err) <- readProcessWithExitCode output [] ""
      assertEqual "exit status" ExitSuccess status
      assertEqual "stdout" "42\n-6\nababab\n4\n10\n42\n0\n('a',[1,2])\n42\n-5\nnegate Maybe\n7\n1\n2 Left/1 Right/1 True Maybe Char\n[\"Circle\",\"Square\"]\nCircle 3\n2\n(True,False,False)\nLamE [VarP x] (TupE [Just (VarE x),Just (LitE (CharL 'c')),Just (LitE (StringL \"s\"))])\nLamE [VarP y] (VarE y)\nCaseE (UnboundVarE _) [Match (LitP (StringL \"a\")) (NormalB (UnboundVarE missing)) [],Match WildP (NormalB (LitE (CharL 'c'))) []]\nUnboundVarE Missing\n7\nCircle Square\nFast Slow\nTrue\nTrue\n([PhantomR,RepresentationalR],[RepresentationalR])\n([DecidedStrict,DecidedLazy,DecidedUnpack],[DecidedLazy])\n(Just (Fixity 6 InfixR),Just (Fixity 5 InfixR),Nothing)\n(0,2,2,True)\n(-5,\"GHC.Types.->\")\n(4,\"4\")\nTrue\nTrue\nTrue\nTrue\n-9223372036854775808\nProxy\nProxy\nShape\n42\nCircle 7\n9\n1\n5\n1\n2\nLamE [VarP z] (TupE [Just (AppE (VarE f) (LitE (StringL \"s\"))),Nothing])\n(True,True)\nMain.hs Main (414,12) (414,177)\nMain (417,28) (417,134)\nJust \"Documentation from Lower.\"\n(True,1,[(\"FamInt\",2)])\nkinded\n42\n(1,5)\nTrue\n(2,True)\n[1,2,255]\n(True,True,True,Nothing)\n(Nothing,Just 'j',Left 3)\n0.5\n0.25\n(True,False)\nTrue\n(-37,42,4)\n0\nColour!\n42\n8\n5\np\n\"\"\n42\n11\n7\n255\n-4\n(True,False,True)\nnone\n(5,Tally 4,'a')\n(True,0)\n7\n5\nTrue\n(0,True)\nName\n'w'\nMkSolo 5\n(5,True)\n[Just \"exe\",Just \"exe\",Just \"exe\"]\n66\n9\n[\"Hidden\"]\n[(\"5\",[1,7,1,2,1,1,0]),(\"11\",[3,7,3,3,2,1,0]),(\"large\",[]),(\"big\",[])]\noverlappable\n(True,True,1,False)\n([],(),('a',True))\n([],('x',(),\"y\"))\n43\nIndexInt Int forall IndexAny variable\n5\nplain GadtPlain 2 forall GadtShown record GadtRecord gadtFlag\nTrue\nfamily QuotedFam data Fam FamBool newtype Fam FamChar gadt Fam FamDouble instance Held HeldInt\ninstance Stack stacked stacked family Loose signature value pragma quotedInline fixity quotedInline class QuotedClass\nsignature fixity signature right signature kept\ngo 2 quotedEmpty 2 quotedSize 2 stacked 2\nmethods quotedJoin quotedJoin\nplain (1,1)\n(\"a\",False)\n[(\"Kept\",[True,False])]\n[[True,True,True],[True,True,True]]\nresult invisible visible application\narrow list Calm Mood (#,#)\nTrue\n[Just \"The comment of the function.\",Just \"The comment of the first argument.\",Just \"The comment of the class.\",Just \"The comment of the instance.\",Just \"The comment of a declaration of this module.\"]\nFalse\n(Groups.Made,Groups.Made)\n1\n6\nTrue\n7\n8\nTrue\n[\"Bool\"]\n[\"Bool\"]\n(True,True,True,True)\nkind QuotedKinded data\nrecord Just\nProxy\nkind signature Box data unpack Box role Box family Pick synonym Pair pattern signature Boxed pattern Boxed negated negate halves 1 % 2 view rec\n([\"Data.Kind\",\"Helper\",\"Language.Haskell.TH\",\"Language.Haskell.TH.Syntax\",\"Prelude\"],True)\n42\n4\nf x = case x of\n      {1 -> 2; 2 -> 3}\n" out
      assertEqual "stderr" "" err

-- | A splice above a module with an error does not run. Before, the splice
-- did not get the facts of that module, and the build reported only the
-- failure of the splice. The package singletons-base showed this.
test_buildSpliceAboveError :: IO SeedStore -> IO (Maybe SeedStore) -> Assertion
test_buildSpliceAboveError getStore getEngineStore = do
  available <- getEngineStore
  forM_ available $ \engineStore ->
    withBuildModuleSandbox getStore "aihc-splice-above-error" $ \sandbox _fixtureRoot storeRoot options -> do
      copyWritable (seedStoreRoot engineStore) storeRoot
      fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-above-error"
      result <-
        try . void $
          buildWithConfig
            (quietProgress SystemIO.stdout)
            options
              { buildInput = fixtureRoot </> "Main.hs",
                buildSourceDirectories = [fixtureRoot],
                buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"],
                buildOutput = Just (sandboxRoot sandbox </> "program")
              }
            withSandboxedSplices
      case result of
        Right () -> assertFailure "the build must fail"
        Left failure -> do
          let message = ioeGetErrorString failure
          assertBool ("names the unbound type: " <> message) ("unbound type name ‘Missing’" `isInfixOf` message)
          assertBool ("reports no name from the splice: " <> message) (not ("middle" `isInfixOf` message))
          assertBool ("does not run the splice: " <> message) (not ("Template Haskell failed" `isInfixOf` message))

-- | The test command runs the splices of the packages of a test suite, as
-- build does. Before, it compiled them with no splice runner, and a test
-- suite with a splice, or with a dependency that has one, did not build.
test_testSuiteSplices :: IO SeedStore -> IO (Maybe SeedStore) -> Assertion
test_testSuiteSplices getStore getEngineStore = do
  available <- getEngineStore
  forM_ available $ \engineStore ->
    withBuildModuleSandbox getStore "aihc-test-splices" $ \sandbox _fixtureRoot storeRoot options -> do
      copyWritable (seedStoreRoot engineStore) storeRoot
      fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/test-suite-splices"
      let testOptions =
            TestOptions
              { testInput = fixtureRoot,
                testTarget = buildTarget options,
                testStoreRoot = buildStoreRoot options,
                testBuildRoot = buildBuildRoot options,
                testWorkspace = Nothing,
                testKeepCore = False,
                testRemarks = False,
                testKeepGrin = False,
                testKeepLir = False,
                testKeepNative = False,
                testLint = False,
                testCheckPrimBounds = False,
                testCoverage = False,
                testLto = False,
                testOptimization = O0,
                testObjectModel = EnumeratedObjects,
                testVerbose = False,
                testSuites = [],
                testArguments = [],
                testPlanOptions = defaultPlanOptions
              }
      programs <- buildTests (quietProgress SystemIO.stdout) testOptions
      (outputPath, outputHandle) <- openTempFile (sandboxRoot sandbox) "output.txt"
      results <- runTestSuites outputHandle [] programs
      hClose outputHandle
      output <- lines <$> readFile outputPath
      assertEqual "results" [TestSuiteResult "check" ExitSuccess] results
      assertBool ("the result of the splice: " <> unlines output) ("42" `elem` output)

-- | The result of a splice can name a module of the package that the
-- module of the splice does not import. Then the flat module imports that
-- module. Before, the flatten command failed for such a name. The package
-- generics-sop showed this. The splices run as native code, so the test
-- needs no WebAssembly tools.
test_flattenOwnModule :: IO SeedStore -> Assertion
test_flattenOwnModule getStore =
  withSandbox getStore "aihc-flatten-own-module" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/flatten-own-module"
    let options = InstallOptions fixtureRoot (Just store) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing buildHostTarget Nothing defaultPlanOptions
    output <- flattenWith (quietProgress SystemIO.stdout) (withNativeSplices [(mkPackageName "flatten-own-module", Nothing)]) (FlattenOptions (sandboxRoot sandbox </> "flat") False options)
    flat <- TIO.readFile (output </> "User.hs")
    assertBool ("the flat module imports Hidden:\n" <> T.unpack flat) ("import qualified Hidden as Flat.Hidden" `T.isInfixOf` flat)

-- | With @--unsafe-disable-th-sandbox=program@, a build runs the splices
-- of the executable @program@ in a native program for the host, not in the
-- WebAssembly engine. The splices thus have the word size of the host. The output of
-- a splice does not go into the protocol of the engine. The test needs no
-- WebAssembly tools. The lift of a String in a splice is a string literal.
-- A derived @Lift@ of a type with strict fields names the constructors
-- that its module does not export. The code of the splice calls their
-- wrappers. Before, the wrappers were private and the link failed.
-- A splice can also get such constructors from @reify@, as @text-show@ does
-- for the type @Size@ of @text@. Before, the info tables of the constructors
-- were not global symbols and the link failed.
-- A splice can name an entity of GHC's package @ghc-internal@ with
-- @mkNameG@, as @text-show@ does. Before, the splice failed because no
-- package had the id @ghc-internal@.
test_buildNativeSplices :: IO SeedStore -> Assertion
test_buildNativeSplices getStore =
  withBuildModuleSandbox getStore "aihc-native-splices" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/native-splices"
    let output = sandboxRoot sandbox </> "program"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot </> "Main.hs",
            buildSourceDirectories = [fixtureRoot],
            buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"],
            buildOutput = Just output
          }
        (withNativeSplices [(mkPackageName "program", Nothing)])
    (status, out, err) <- readProcessWithExitCode output [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "64\n3\nLabel \"text\"\n5\nFirst 4\n[7,1,1]\n2\n(True,False)\n\"String\"\n3\n" out
    assertEqual "stderr" "" err

-- | The warnings and the output of a splice, and the CPP warnings of the
-- build of its splice package, go to the progress reporter. Before, they
-- went directly to the terminal, below the live frame. Then the next frame
-- did not replace the first line of the old frame.
--
-- The output of the splice has a CRLF line end. The reporter removes the
-- carriage return, because the live frame erases a line that ends with it.
test_buildSpliceMessages :: IO SeedStore -> Assertion
test_buildSpliceMessages getStore =
  withBuildModuleSandbox getStore "aihc-splice-messages" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-messages"
    (progressPath, progressHandle) <- openTempFile (sandboxRoot sandbox) "progress.txt"
    _ <- withProgress progressHandle $ \progress ->
      buildWithConfig
        progress
        options
          { buildInput = fixtureRoot </> "Main.hs",
            buildSourceDirectories = [fixtureRoot],
            buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"]
          }
        (withNativeSplices [(mkPackageName "program", Nothing)])
    hClose progressHandle
    output <- lines <$> readFile progressPath
    let expect message = assertBool (message <> " is in:\n" <> unlines output) (message `elem` output)
    expect "src/Helper.hs:7: Warning: the helper has a warning"
    expect "warning: Template Haskell in module Main: the splice reports a warning"
    expect "the splice writes to its output"

-- | A splice adds a foreign source file to its module, as @inline-c@ does.
-- The library of the fixture adds a C file with @addForeignSource@. The
-- file uses the include directory and the @cc-options@ of the library. The
-- executable writes a C++ file at a path from @addTempFile@ and adds it
-- with @addForeignFilePath@. The file uses the @cxx-options@ of the
-- executable. Before, the splice runner did not support @addTempFile@ and
-- @addForeignFilePath@.
test_buildSpliceForeignSource :: IO SeedStore -> Assertion
test_buildSpliceForeignSource getStore =
  withBuildModuleSandbox getStore "aihc-splice-foreign-source" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-foreign-source"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "splice-foreign-source", Nothing), (mkPackageName "scaled", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "scaled") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "41\n15\n" out
    assertEqual "stderr" "" err

-- | The file of a splice location starts at the package directory, also
-- when the input path of the package is not normal. Before, the root
-- @./P@ was not a prefix of the source file @P/app/Main.hs@. Thus, the
-- splice got the file relative to the current directory, but it ran in the
-- package directory, and quickCheckAll could not read the file. The test
-- uses a dot at the end of the path, because the test cannot change the
-- current directory.
--
-- A splice also gets the root directory of its package from
-- @getPackageRoot@, and reads the Cabal file there. Before, the splice
-- runner did not support @getPackageRoot@. The directory is relative to
-- the directory of the splices, thus the result does not depend on the
-- place of the package.
test_buildSpliceSourceFile :: IO SeedStore -> Assertion
test_buildSpliceSourceFile getStore =
  withBuildModuleSandbox getStore "aihc-splice-source-file" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-source-file"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot </> ".",
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "located", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "located") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "app/Main.hs\n{-# LANGUAGE TemplateHaskell #-}\n.\ncabal-version: 3.0\n" out
    assertEqual "stderr" "" err

-- | An executable can have the name of its package, as the executable
-- @ychr@ of the package @ychr@. A splice of the executable can call a
-- function of the library of the package. Before, the splice package did
-- not depend on the library, because the library has the name of the
-- executable. The splice did not find the module of the library.
test_buildSpliceOwnLibrary :: IO SeedStore -> Assertion
test_buildSpliceOwnLibrary getStore =
  withBuildModuleSandbox getStore "aihc-splice-own-library" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-own-library"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "splice-own-library", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "splice-own-library") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "42\n" out
    assertEqual "stderr" "" err

-- | A library can give a module of a dependency again with the field
-- @reexported-modules@, as the library of @shroom@ gives
-- @Data.Shroom.Class.TH@ of @shroom-class@. A splice of a different
-- component of the package can call a function of that module. The
-- component depends on the library and not on the dependency. Before, the
-- splice package did not depend on the package of the module, and the
-- splice did not find the module.
test_buildSpliceReexportedModule :: IO SeedStore -> Assertion
test_buildSpliceReexportedModule getStore =
  withBuildModuleSandbox getStore "aihc-splice-reexported-module" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-reexported-module"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot </> "user",
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "user", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "answer") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "42\n" out
    assertEqual "stderr" "" err

-- | A splice can call a function of a different local package. The
-- package user is beside the package quoter, so the plan takes quoter
-- from its directory. Before, the build of the splice package looked for
-- quoter only on Hackage, and the build failed.
--
-- The splice body also has a quasi-quote. Only that quasi-quote uses the
-- import of its quasi-quoter. Before, the splice module did not get that
-- import, and its name resolution failed.
--
-- The splices of quoter run in the engine. The engine store holds the core
-- libraries of the engine. Without them, the test compiles these libraries
-- for @wasm32-wasip3@.
test_buildSpliceLocalPackage :: IO SeedStore -> IO (Maybe SeedStore) -> Assertion
test_buildSpliceLocalPackage getStore getEngineStore =
  withBuildModuleSandbox getStore "aihc-splice-local-package" $ \sandbox _fixtureRoot storeRoot options -> do
    engineStore <- getEngineStore
    forM_ engineStore $ \store -> copyWritable (seedStoreRoot store) storeRoot
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-local-package"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot </> "user",
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "user", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "answer") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "42\n" out
    assertEqual "stderr" "" err

-- | An action of @addModFinalizer@ runs one time, after the last splice of
-- its module, as in GHC. The first splice of the fixture adds an action
-- that reads the state of @getQ@. The second splice writes that state.
-- Before, the action ran when the first splice completed. Thus, it did not
-- get the state of the second splice, and the build failed. @inline-c@
-- adds its C file in such an action.
test_buildModuleFinalizers :: IO SeedStore -> Assertion
test_buildModuleFinalizers getStore =
  withBuildModuleSandbox getStore "aihc-module-finalizers" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/module-finalizers"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "finalized", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "finalized") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "1\n2\n" out
    assertEqual "stderr" "" err

-- | A second build with no change reuses the artifacts of a module with
-- a splice and does not run the splice again. Before, the build ran the
-- splices of each module before it examined the stamps. Thus, each build
-- started the splice program again for each module with splices. The
-- splice of the program writes a line to a file each time that it runs.
test_buildReusesSpliceModule :: IO SeedStore -> Assertion
test_buildReusesSpliceModule getStore =
  withBuildModuleSandbox getStore "aihc-splice-reuse" $ \sandbox _fixtureRoot _storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        runs = sourceRoot </> "runs.txt"
        output = sandboxRoot sandbox </> "program"
    createDirectoryIfMissing True sourceRoot
    writeFile
      (sourceRoot </> "Main.hs")
      ( unlines
          [ "{-# LANGUAGE TemplateHaskell #-}",
            "module Main (main) where",
            "import Language.Haskell.TH.Syntax (lift, runIO)",
            "main :: IO ()",
            "main = print $(runIO (appendFile " <> show runs <> " \"run\\n\") >> lift (7 :: Int))"
          ]
      )
    let buildProgram =
          void $
            buildWithConfig
              (quietProgress SystemIO.stdout)
              options
                { buildInput = sourceRoot </> "Main.hs",
                  buildSourceDirectories = [sourceRoot],
                  buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"],
                  buildOutput = Just output
                }
              (withNativeSplices [(mkPackageName "program", Nothing)])
    buildProgram
    buildProgram
    (status, out, _) <- readProcessWithExitCode output [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "7\n" out
    count <- length . lines <$> readFile runs
    assertEqual "the number of splice runs" 1 count

-- | A build runs the splices of a module again after a change of the code
-- that they run. Each change is in the body of a function and keeps its
-- type. Before, the stamps of the module had only the types and the
-- documentation of its imports, so the program kept the old results.
--
-- The first number of the output shows the change of the imported module.
-- The second number shows the change of a module of a local package, which
-- the module with the splices does not import. The splices run in the
-- engine, and its image must have the new code of that package. The engine
-- store holds the core libraries of the engine, as in
-- 'test_buildSpliceLocalPackage'.
test_buildSpliceRunsAgain :: IO SeedStore -> IO (Maybe SeedStore) -> Assertion
test_buildSpliceRunsAgain getStore getEngineStore =
  withBuildModuleSandbox getStore "aihc-splice-again" $ \sandbox _fixtureRoot storeRoot options -> do
    engineStore <- getEngineStore
    forM_ engineStore $ \store -> copyWritable (seedStoreRoot store) storeRoot
    let root = sandboxRoot sandbox </> "source"
        outputDirectory = sandboxRoot sandbox </> "bin"
        user = root </> "user"
        helperSource = root </> "helper" </> "src" </> "Helper.hs"
        package name = ["cabal-version: 3.0", "name: " <> name, "version: 0.1.0.0", "build-type: Simple"]
        writeGen one =
          writeFile (user </> "app" </> "Gen.hs") . unlines $
            [ "{-# LANGUAGE TemplateHaskell #-}",
              "module Gen (power, helped) where",
              "import Helper (helper)",
              "import Language.Haskell.TH",
              "power :: Int -> Q Exp",
              "power 0 = [| const " <> one <> " |]",
              "power n = [| \\x -> x * $(power (n - 1)) x |]",
              "helped :: Q Exp",
              "helped = litE (integerL (helper 5))"
            ]
        writeHelper added =
          writeFile helperSource (unlines ["module Helper (helper) where", "import Native (native)", "helper :: Integer -> Integer", "helper n = n + toInteger native + " <> added])
        -- The package of the C source is two packages below the splice.
        writeNative value =
          writeFile (root </> "native" </> "native.c") ("int native_value(void) { return " <> value <> "; }\n")
        expectOutput change expected = do
          void $
            buildWithConfig
              (quietProgress SystemIO.stdout)
              options
                { buildInput = user,
                  buildSourceDirectories = [],
                  buildPackageConstraints = [],
                  buildOutput = Just outputDirectory
                }
              (withNativeSplices [(mkPackageName "user", Nothing)])
          (status, out, _) <- readProcessWithExitCode (outputDirectory </> "answer") [] ""
          assertEqual ("exit status " <> change) ExitSuccess status
          assertEqual ("stdout " <> change) expected out
    createDirectoryIfMissing True (user </> "app")
    createDirectoryIfMissing True (takeDirectory helperSource)
    writeFile (user </> "user.cabal") . unlines $
      package "user"
        <> [ "executable answer",
             "  main-is: Main.hs",
             "  other-modules: Gen",
             "  hs-source-dirs: app",
             "  build-depends: base, helper, template-haskell",
             "  default-language: Haskell2010"
           ]
    writeFile (root </> "helper" </> "helper.cabal") . unlines $
      package "helper"
        <> [ "library",
             "  exposed-modules: Helper",
             "  hs-source-dirs: src",
             "  build-depends: base, native",
             "  default-language: Haskell2010"
           ]
    createDirectoryIfMissing True (root </> "native")
    writeFile (root </> "native" </> "native.cabal") . unlines $
      package "native"
        <> [ "library",
             "  exposed-modules: Native",
             "  c-sources: native.c",
             "  build-depends: base",
             "  default-language: Haskell2010"
           ]
    writeFile (root </> "native" </> "Native.hs") . unlines $
      [ "module Native (native) where",
        "import Foreign.C.Types (CInt (..))",
        "foreign import ccall \"native_value\" native :: CInt"
      ]
    writeFile (user </> "app" </> "Main.hs") . unlines $
      [ "{-# LANGUAGE TemplateHaskell #-}",
        "module Main (main) where",
        "import Gen",
        "main :: IO ()",
        "main = print ($(power 3) (3 :: Int), $(helped) :: Int)"
      ]
    writeGen "1"
    writeHelper "0"
    writeNative "0"
    expectOutput "of the first build" "(27,5)\n"
    writeGen "2"
    writeHelper "1"
    expectOutput "after a change of the imported module and of the local package" "(54,6)\n"
    writeNative "10"
    expectOutput "after a change of only the C source" "(54,16)\n"

-- | The type of a private value is an input of a module above only when that
-- module has a splice. Before, each new private value in @Low@ made the
-- build check @Main@ again. The splice in @Gen@ names the private value
-- @hidden@, so a change of its type must give a new check of @Gen@. With
-- the old type, the program shows a @Double@ as an @Integer@.
test_buildPrivateValue :: IO SeedStore -> Assertion
test_buildPrivateValue getStore =
  withBuildModuleSandbox getStore "aihc-private-value" $ \sandbox _fixtureRoot _storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        buildRoot = sandboxRoot sandbox </> "build"
        output = sandboxRoot sandbox </> "program"
        mainTypes = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "Main" </> "type.cbor"
        writeModule name = writeFile (sourceRoot </> name <> ".hs") . unlines
        writeLow hidden =
          writeModule
            "Low"
            ( [ "{-# LANGUAGE TemplateHaskell #-}",
                "module Low (shown, twice) where",
                "import Language.Haskell.TH (Exp, Q)",
                "shown :: Q Exp",
                "shown = [| show hidden |]",
                "twice :: Int -> Int",
                "twice n = n * 2"
              ]
                <> hidden
            )
        expectOutput change expected = do
          void $
            buildWithConfig
              (quietProgress SystemIO.stdout)
              options
                { buildInput = sourceRoot </> "Main.hs",
                  buildSourceDirectories = [sourceRoot],
                  buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"],
                  buildBuildRoot = Just buildRoot,
                  buildOutput = Just output
                }
              (withNativeSplices [(mkPackageName "program", Nothing)])
          (status, out, _) <- readProcessWithExitCode output [] ""
          assertEqual ("exit status " <> change) ExitSuccess status
          assertEqual ("stdout " <> change) expected out
          getModificationTime mainTypes
    createDirectoryIfMissing True sourceRoot
    writeModule "Gen" ["{-# LANGUAGE TemplateHaskell #-}", "module Gen (text) where", "import Low (shown)", "text :: String", "text = $shown"]
    writeModule "Main" ["module Main (main) where", "import Gen (text)", "import Low (twice)", "main :: IO ()", "main = putStrLn (text <> show (twice 3))"]
    writeLow ["hidden :: Integer", "hidden = 4"]
    first <- expectOutput "of the first build" "46\n"
    -- One edit adds a private value and changes the type of @hidden@.
    writeLow ["hidden :: Double", "hidden = extra", "extra :: Double", "extra = 5"]
    second <- expectOutput "after the edit" "5.06\n"
    assertEqual "the build does not check Main again" first second

-- | The inputs of a unit name the facts that it can read, and not the import
-- structure below it. Before, a new import in @Right@ made the build check
-- @Main@ again, although @Main@ saw the imported module already.
--
-- The instance is in an orphan module. When it moves to a different module,
-- the build must check @Main@ again: its objects name the old module. When the last import of the instance goes away, the build must
-- stop.
test_buildVisibleFacts :: IO SeedStore -> Assertion
test_buildVisibleFacts getStore =
  withBuildModuleSandbox getStore "aihc-visible-facts" $ \sandbox _fixtureRoot _storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        buildRoot = sandboxRoot sandbox </> "build"
        output = sandboxRoot sandbox </> "program"
        mainTypes = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "Main" </> "type.cbor"
        writeModule name = writeFile (sourceRoot </> name <> ".hs") . unlines
        writeSide name imports value orphan =
          writeModule name (["module " <> name <> " where", "import Key"] <> imports <> [value] <> ["instance Show Key where show _ = " <> show name | orphan])
        runBuild =
          build
            options
              { buildInput = sourceRoot </> "Main.hs",
                buildSourceDirectories = [sourceRoot],
                buildPackageConstraints = [],
                buildBuildRoot = Just buildRoot,
                buildOutput = Just output
              }
        expectOutput change expected = do
          void runBuild
          (status, out, _) <- readProcessWithExitCode output [] ""
          assertEqual ("exit status " <> change) ExitSuccess status
          assertEqual ("stdout " <> change) expected out
          getModificationTime mainTypes
    createDirectoryIfMissing True sourceRoot
    writeModule "Key" ["module Key where", "data Key = Key"]
    writeModule "Extra" ["module Extra where", "extra :: Int", "extra = 1"]
    writeSide "Left" [] "left = 1 :: Int" True
    writeSide "Right" [] "right = 2 :: Int" False
    writeModule "Main" ["module Main (main) where", "import Extra", "import Key", "import Left", "import Right", "main :: IO ()", "main = putStrLn (show Key <> show (left + right + extra))"]
    first <- expectOutput "of the first build" "Left4\n"
    writeSide "Right" ["import Extra"] "right = 1 + extra :: Int" False
    second <- expectOutput "after a new import below" "Left4\n"
    assertEqual "the build does not check Main again" first second
    writeSide "Left" [] "left = 1 :: Int" False
    writeSide "Right" ["import Extra"] "right = 1 + extra :: Int" True
    _ <- expectOutput "after the instance moved" "Right4\n"
    writeSide "Right" ["import Extra"] "right = 1 + extra :: Int" False
    withoutInstance <- try (void runBuild) :: IO (Either IOException ())
    assertBool "the build stops without the instance" (either (const True) (const False) withoutInstance)

-- | A build runs the splices of a module again after a change of a file
-- that a splice gave to @addDependentFile@. The change is in no Haskell
-- source. Before, the build ignored @addDependentFile@, so the program kept
-- the old results.
--
-- The first number of the output is the result of the splice that reads the
-- file. The second number is the result of a splice that runs the code of
-- the module with the first splice. The path of the file is relative to the
-- directory of the package.
test_buildDependentFile :: IO SeedStore -> Assertion
test_buildDependentFile getStore =
  withBuildModuleSandbox getStore "aihc-dependent-file" $ \sandbox _fixtureRoot _storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        outputDirectory = sandboxRoot sandbox </> "bin"
        writeNumber = writeFile (sourceRoot </> "number.txt")
        expectOutput change expected = do
          void $
            buildWithConfig
              (quietProgress SystemIO.stdout)
              options
                { buildInput = sourceRoot,
                  buildSourceDirectories = [],
                  buildPackageConstraints = [],
                  buildOutput = Just outputDirectory
                }
              (withNativeSplices [(mkPackageName "program", Nothing)])
          (status, out, _) <- readProcessWithExitCode (outputDirectory </> "program") [] ""
          assertEqual ("exit status " <> change) ExitSuccess status
          assertEqual ("stdout " <> change) expected out
    createDirectoryIfMissing True sourceRoot
    writeFile (sourceRoot </> "program.cabal") . unlines $
      [ "cabal-version: 3.0",
        "name: program",
        "version: 0.1.0.0",
        "build-type: Simple",
        "executable program",
        "  main-is: Main.hs",
        "  other-modules: Number",
        "  build-depends: base, template-haskell",
        "  default-language: Haskell2010"
      ]
    writeFile (sourceRoot </> "Number.hs") . unlines $
      [ "{-# LANGUAGE TemplateHaskell #-}",
        "module Number (number) where",
        "import Language.Haskell.TH (integerL, litE, runIO)",
        "import Language.Haskell.TH.Syntax (addDependentFile)",
        "number :: Integer",
        "number = $(addDependentFile \"number.txt\" >> runIO (readFile \"number.txt\") >>= litE . integerL . read)"
      ]
    writeFile (sourceRoot </> "Main.hs") . unlines $
      [ "{-# LANGUAGE TemplateHaskell #-}",
        "module Main (main) where",
        "import Language.Haskell.TH.Syntax (lift)",
        "import Number (number)",
        "main :: IO ()",
        "main = print (number, $(lift number) :: Integer)"
      ]
    writeNumber "1"
    expectOutput "of the first build" "(1,1)\n"
    writeNumber "2"
    expectOutput "after a change of the file" "(2,2)\n"

-- | A splice adds declarations to the top level of its module with
-- @addTopDecls@, as @inline-c@ does for its foreign imports. The result of
-- an expression splice refers to its added declaration, and a declaration
-- below a declaration splice refers to the added declaration of that
-- splice. A splice in the second equation of a function does not divide
-- the equations. Before, the splice runner did not support @addTopDecls@.
test_buildTopLevelDeclarations :: IO SeedStore -> Assertion
test_buildTopLevelDeclarations getStore =
  withBuildModuleSandbox getStore "aihc-top-level-declarations" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/top-level-declarations"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "declared", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "declared") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "42\n8\n5\n" out
    assertEqual "stderr" "" err

-- | A name that only a splice body uses is a use, as in GHC. The import
-- of @lift@ and @varE@ is used only in splices, and the binding @helper@
-- is used only in a name quote of a splice. Before, the compiler resolved
-- the module after it expanded the splices. Thus, the warnings did not see
-- the splice bodies, and @-Werror@ stopped the build.
test_buildSpliceUsesNames :: IO SeedStore -> Assertion
test_buildSpliceUsesNames getStore =
  withBuildModuleSandbox getStore "aihc-splice-uses" $ \sandbox _fixtureRoot _storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        output = sandboxRoot sandbox </> "program"
    createDirectoryIfMissing True sourceRoot
    writeFile
      (sourceRoot </> "Main.hs")
      ( unlines
          [ "{-# LANGUAGE TemplateHaskell #-}",
            "module Main (main) where",
            "import Language.Haskell.TH (varE)",
            "import Language.Haskell.TH.Syntax (lift)",
            "helper :: Int",
            "helper = 35",
            "main :: IO ()",
            "main = print ($(lift (7 :: Int)) + $(varE 'helper))"
          ]
      )
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = sourceRoot </> "Main.hs",
            buildSourceDirectories = [sourceRoot],
            buildPackageConstraints = buildPackageConstraints options <> ["template-haskell"],
            buildOutput = Just output
          }
        ( (\config -> config {compileWarningOptions = WarningOptions [WarningError "unused-imports", WarningError "unused-top-binds"]})
            . withNativeSplices [(mkPackageName "program", Nothing)]
        )
    (status, out, _) <- readProcessWithExitCode output [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "42\n" out

-- | A build that runs splices in the WebAssembly sandbox by default
-- reuses the core libraries of a store that a build with no splices
-- filled. These packages do not have @aihc-internal@ below them, so they
-- cannot run a splice, and the splice mode does not change them. Before,
-- the build compiled @aihc-rts@, @aihc-prim@, and @aihc-base@ again under
-- a new store key.
test_buildSpliceModeReusesStore :: IO SeedStore -> Assertion
test_buildSpliceModeReusesStore getStore =
  withBuildModuleSandbox getStore "aihc-splice-mode-store" $ \sandbox _fixtureRoot storeRoot options -> do
    let sourceRoot = sandboxRoot sandbox </> "source"
        output = sandboxRoot sandbox </> "program"
        targetStore = storeRoot </> nativeTargetStoreDirectory buildHostTarget
    createDirectoryIfMissing True sourceRoot
    writeFile (sourceRoot </> "Main.hs") "module Main (main) where\nmain :: IO ()\nmain = putStrLn \"plain\"\n"
    before <- sort <$> listDirectory targetStore
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = sourceRoot </> "Main.hs",
            buildSourceDirectories = [sourceRoot],
            buildOutput = Just output
          }
        withSandboxedSplices
    after <- sort <$> listDirectory targetStore
    assertEqual "the store entries" before after
    (status, out, _) <- readProcessWithExitCode output [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "plain\n" out

-- | As in GHC, a variable that a pattern of an expression quote binds gets
-- a new name each time the quote runs. The function of the fixture calls
-- itself in a splice of its quote. Thus, the result has one lambda
-- expression for each run, and each lambda expression binds a different
-- variable. Before, each run gave the same name with no module. Then, the
-- inner variable hid the outer variables, and the program printed @-1@.
-- @inline-c@ makes the call of its foreign function in this way.
--
-- The fixture also has a quote with a type variable, and a quote with a
-- variable of a type splice. Before, the compiler gave such a variable the
-- number of a parameter of the function. Then the quote did not get the
-- value of the parameter, and it used a variable of the module that has the
-- splice.
--
-- A field of a declaration quote also gets a new name, but the text of the
-- name stays usable in the program. Before, the field had a name from
-- @mkName@. Then, a parameter from @newName@ with the same text captured the
-- use of the field, and the program printed @('x','x')@. The package
-- @structs@ showed this.
test_buildQuoteNewNames :: IO SeedStore -> Assertion
test_buildQuoteNewNames getStore =
  withBuildModuleSandbox getStore "aihc-quote-new-names" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/quote-new-names"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "renamed", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "renamed") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "7\nthe value of the parameter\n((\"field\",'x'),\"field\")\n" out
    assertEqual "stderr" "" err

-- | A splice in a quote binds a variable, and a nested quote in the splice
-- uses it. The nested quote gets the value with @lift@. Before, the compiler
-- took the variable as a variable of the outer quote: the name of a
-- let-bound variable could then find a variable of the module that has the
-- splice, with no error.
test_buildSpliceBoundVariables :: IO SeedStore -> Assertion
test_buildSpliceBoundVariables getStore =
  withBuildModuleSandbox getStore "aihc-splice-bound-variables" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/splice-bound-variables"
    let outputDirectory = sandboxRoot sandbox </> "bin"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot,
            buildSourceDirectories = [],
            buildPackageConstraints = [],
            buildOutput = Just outputDirectory
          }
        (withNativeSplices [(mkPackageName "splice-bound-variables", Nothing)])
    (status, out, err) <- readProcessWithExitCode (outputDirectory </> "splice-bound-variables") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "let!\npattern!\nouter!\ntyped!\ndeclaration!\ntwo levels!\nview!\nthe variable of Main\n" out
    assertEqual "stderr" "" err

-- | A package can use a quote when @aihc-internal@, which has the quote
-- library, is below one of its dependencies. The package @quote-below@
-- depends only on @base@ and on a package that depends on @ghc-internal@.
-- @quote-quot@ has this form. Without the quote library, the quotes stay
-- as they are and fail when the program runs.
test_buildQuoteBelow :: IO SeedStore -> Assertion
test_buildQuoteBelow getStore =
  withBuildModuleSandbox getStore "aihc-quote-below" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/quote-below"
    let output = sandboxRoot sandbox </> "program"
    void $
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options
          { buildInput = fixtureRoot </> "Main.hs",
            buildSourceDirectories = [fixtureRoot],
            buildPackageConstraints = buildPackageConstraints options <> ["template-haskell", "quote-below == 1.0.0"],
            buildWorkspace = Just (fixtureRoot </> "workspace"),
            buildOutput = Just output
          }
        withSplices
    (status, out, err) <- readProcessWithExitCode output [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "TupE [Just (AppE (VarE GHC.Classes.not) (ConE GHC.Types.True)),Just (LitE (StringL \"q\"))]\nAppE (VarE GHC.Classes.not) (ConE GHC.Types.False)\n" out
    assertEqual "stderr" "" err

-- | A session evaluates each input in one WebAssembly instance. See
-- 'replSessionWith'.
test_replWasmSession :: IO (Maybe SeedStore) -> Assertion
test_replWasmSession getStore = do
  available <- getStore
  forM_ available (replSessionWith ReplEngineWasm . pure)

-- | A session evaluates each input in one native program. The compiler
-- loads the code of each input into the memory of the program. See
-- 'replSessionWith'. A host without a native backend has no native engine.
test_replNativeSession :: IO SeedStore -> Assertion
test_replNativeSession getStore =
  when (isJust hostNativeTarget) (replSessionWith ReplEngineNative getStore)

-- | A session evaluates each input in one engine. A later input uses the
-- names of the earlier inputs, a new definition hides the earlier
-- definition, and the action of a bind statement runs one time. An
-- exception in an input is a message, and the session continues.
-- The command @:doc@ shows the documentation comment of a name of an
-- input and of a name of a store package.
replSessionWith :: ReplEngine -> IO SeedStore -> Assertion
replSessionWith engine getStore =
    withBuildModuleSandbox getStore "aihc-repl" $ \sandbox _fixtureRoot storeRoot _options -> do
      inputs <-
        newIORef
          [ "x = 2",
            "x + 1",
            "y <- putStrLn \"run\" >> pure (x * 10)",
            "y + y",
            "x = \"new\"",
            "x",
            "head ([] :: [Int])",
            "length x",
            ":{",
            "-- | The comment of the input.",
            "commented :: Int",
            "commented = 5",
            ":}",
            ":doc commented",
            ":doc otherwise",
            ":doc missing"
          ]
      out <- newIORef BS.empty
      err <- newIORef BS.empty
      let streams =
            ReplStreams
              { replReadLine = \_ -> atomicModifyIORef' inputs (\remaining -> (drop 1 remaining, listToMaybe remaining)),
                replWriteOutput = \bytes -> modifyIORef' out (<> bytes),
                replWriteError = \bytes -> modifyIORef' err (<> bytes)
              }
      replSession (\buildImage -> buildImage (quietProgress SystemIO.stdout)) id (ReplOptions engine [] (Just storeRoot) (Just (sandboxRoot sandbox </> "session"))) streams
      readIORef out >>= assertEqual "stdout" "3\nrun\n40\n\"new\"\n3\nThe comment of the input.\nThe always-true guard.\n"
      readIORef err >>= assertEqual "stderr" "*** Exception: Prelude.head: empty list\nThe name missing is not in scope.\n"

-- | Build an engine image and a shared module, and run an action with an
-- engine that has the two. The image is the guest program with the image
-- link and the packages of the constraints. The shared module has the
-- modules of the fixture package @engine-NAME@, with the
-- position-independent code model. The engine can read the files of the
-- fixture package. The action does not run when the
-- WebAssembly toolchain or Node.js is not installed.
withEngineFixture :: IO (Maybe SeedStore) -> [String] -> String -> (Engine -> Assertion) -> Assertion
withEngineFixture getStore constraints name action = do
  available <- getStore
  forM_ available $ \store ->
    withBuildModuleSandbox (pure store) "aihc-engine" $ \sandbox _fixtureRoot storeRoot options -> do
      let root = sandboxRoot sandbox
          shared = root </> name <> ".wasm"
      guest <- engineGuestPath
      images <-
        build
          options
            { buildInput = guest,
              buildSourceDirectories = [takeDirectory guest],
              buildPackageConstraints = buildPackageConstraints options <> constraints,
              buildTarget = Wasm32Wasip3,
              buildEngineImage = True,
              buildOutput = Just (root </> "guest.wasm")
            }
      image <- case images of
        [path] -> pure path
        _ -> assertFailure ("expected one image, got " <> show images)
      fixtureRoot <- findFixtureRoot ("bin/aihc/test/Test/Fixtures/engine" </> name)
      result <-
        install
          (InstallOptions fixtureRoot (Just storeRoot) (Just (root </> "fixture-build")) False False False False False False False False O0 False False False False False Nothing Wasm32Wasip3 Nothing defaultPlanOptions)
            { installPositionIndependent = True
            }
      linkSharedModule shared [] [installStorePath result </> "lib" </> "libengine-" <> name <> ".a"]
      withEngine (SystemIO.hPutStrLn SystemIO.stderr) (Just fixtureRoot) image $ \engine -> do
        startGuest engine
        loadSharedModule engine shared
        action engine

-- | Run @build@ and return the error it reports, failing the test when it
-- succeeds instead.
buildModuleError :: BuildOptions -> String -> IO String
buildModuleError options expectation = do
  result <-
    try (build options) ::
      IO (Either IOException [FilePath])
  case result of
    Left err -> pure (ioeGetErrorString err)
    Right _ -> assertFailure expectation

test_buildModuleSourceDirectories :: IO SeedStore -> Assertion
test_buildModuleSourceDirectories getStore =
  withBuildModuleSandbox getStore "aihc-build" $ \sandbox _fixtureRoot storeRoot options -> do
    let root = sandboxRoot sandbox
        output = sandboxRoot sandbox </> "program"
        target = buildTarget options
    basePackage <- seededPackagePath storeRoot target "aihc-base"
    manifestResult <- readPackageManifest (packageManifestPath basePackage)
    manifest <- either assertFailure pure manifestResult
    assertBool "package manifest contains Prelude" ("Prelude" `elem` packageManifestModules manifest)
    let unusedResolve = basePackage </> "Data" </> "Bool" </> "resolve.cbor"
        -- A build reads the type facts of each module below its imports,
        -- and Data.Bool is below Prelude. No import reaches Text.Printf.
        unusedType = basePackage </> "Text" </> "Printf" </> "type.cbor"
    resolveBytes <- BS.readFile unusedResolve
    BS.writeFile unusedResolve "invalid unused resolve interface"
    -- The store is never listed, so a stray package directory beside the
    -- real ones cannot take part in the build.
    let strayPackage = storeRoot </> nativeTargetStoreDirectory target </> "aihc-base-9999-0123456789abcdef"
    createDirectoryIfMissing True strayPackage
    writePackageManifest (packageManifestPath strayPackage) manifest {packageManifestVersion = "9999"}
    void (build options)
    let mainObject = root </> ".aihc-target" </> nativeTargetStoreDirectory target </> "Main" </> "Main.o"
    assertFileExists mainObject
    assertFileDoesNotExist (root </> ".aihc-target" </> nativeTargetStoreDirectory target </> "GHC" </> "Base" </> "GHC.Base.o")
    -- The second build finds every module of the executable unchanged.
    mainTime <- getModificationTime mainObject
    void (build options)
    rebuiltTime <- getModificationTime mainObject
    assertEqual "unchanged executable modules are reused" mainTime rebuiltTime
    let customBuildRoot = root </> "custom-build-root"
    void (build options {buildBuildRoot = Just customBuildRoot})
    assertFileExists (customBuildRoot </> nativeTargetStoreDirectory target </> "Main" </> "Main.o")
    BS.writeFile unusedResolve resolveBytes
    typeBytes <- BS.readFile unusedType
    BS.writeFile unusedType "invalid unused type interface"
    void (build options)
    BS.writeFile unusedType typeBytes
    void (build options {buildLint = True})
    -- The entry unit is generated beside the module objects of the
    -- executable, and the runtime is an installed package like any other.
    assertFileExists (root </> ".aihc-target" </> nativeTargetStoreDirectory target </> "entry.o")
    rtsPackage <- seededPackagePath storeRoot target "aihc-rts"
    assertFileExists (rtsPackage </> "cbits" </> "native_aihc_runtime.o")
    -- What the program prints and how the runtime treats its arguments is
    -- the business of the examples (rts-options, heap-limit); this checks
    -- the one diagnostic no example can, a runtime option that does not
    -- parse.
    (invalidStatus, invalidStdout, invalidStderr) <-
      readProcessWithExitCode output ["+RTS", "-M1X", "-RTS"] ""
    assertBool "invalid heap size terminates the executable" (invalidStatus /= ExitSuccess)
    assertEqual "invalid heap size stdout" "" invalidStdout
    assertEqual "invalid heap size diagnostic" "aihc runtime: invalid size for RTS option -M\n" invalidStderr

-- | The @-O@ option of @build@ and @install@ takes level 0, 1, 2 or s,
-- and the default is 0. The help text names the option as @-O LEVEL@, which is the
-- form the benchmark runner detects.
--
-- The essential property is the command line, which no Haskell source text
-- can trigger. This test is a hand-written exception to the fixture rule.
test_buildModuleOptimizationOption :: Assertion
test_buildModuleOptimizationOption = do
  let arguments extra = ["build", "Main.hs", "--target", "apple-arm64"] <> extra
      levelOf parsed =
        case parsed of
          Right (CmdBuild _ _ _ options) -> pure (buildOptimization options)
          Right other -> assertFailure ("unexpected command: " <> show other)
          Left err -> assertFailure ("parse error: " <> err)
  assertEqual "default level" O0 =<< levelOf (parseCommandPure (arguments []))
  assertEqual "-O0" O0 =<< levelOf (parseCommandPure (arguments ["-O0"]))
  assertEqual "-O2" O2 =<< levelOf (parseCommandPure (arguments ["-O2"]))
  assertEqual "-O 0" O0 =<< levelOf (parseCommandPure (arguments ["-O", "0"]))
  assertEqual "-O1" O1 =<< levelOf (parseCommandPure (arguments ["-O1"]))
  assertEqual "-Os" Os =<< levelOf (parseCommandPure (arguments ["-Os"]))
  case parseCommandPure (arguments ["-O3"]) of
    Left err -> assertBool ("rejects -O3: " <> err) ("expected 0, 1, 2 or s" `isInfixOf` err)
    Right command -> assertFailure ("accepted -O3: " <> show command)
  installLevel <-
    case parseCommandPure ["install", "demo", "--target", "apple-arm64", "-O0"] of
      Right (CmdInstall _ _ _ options) -> pure (installOptimization options)
      other -> assertFailure ("install parse: " <> show other)
  assertEqual "install -O0" O0 installLevel
  help <- either pure (assertFailure . ("help is not a failure: " <>) . show) (parseCommandPure ["build", "--help"])
  assertBool ("help names -O LEVEL:\n" <> help) ("[-O LEVEL]" `isInfixOf` help)

-- | @--version@ parses to the version command, which prints the version
-- and the compiler identity.
test_versionOption :: Assertion
test_versionOption =
  case parseCommandPure ["--version"] of
    Right CmdVersion -> pure ()
    other -> assertFailure ("--version parse: " <> show other)

-- | @--hsc2hs@ selects the hsc2hs of aihc with @builtin@, the hsc2hs of
-- the search path with @system@, and the hsc2hs at a path with any other
-- value. Each command that builds has the option. Without the option, the
-- command gives 'Nothing', so that @AIHC_HSC2HS@ can apply. An empty value
-- is an error.
test_hsc2hsOption :: Assertion
test_hsc2hsOption = do
  let sourceOf arguments =
        case parseCommandPure arguments of
          Right (CmdBuild _ _ source _) -> pure source
          Right (CmdInstall _ _ source _) -> pure source
          Right (CmdRun _ _ source _) -> pure source
          Right (CmdTest _ _ source _) -> pure source
          other -> assertFailure ("parse: " <> show other)
  assertEqual "build default" Nothing =<< sourceOf ["build", "Main.hs"]
  assertEqual "build system" (Just Hsc2hsSystem) =<< sourceOf ["build", "Main.hs", "--hsc2hs=system"]
  assertEqual "install builtin" (Just Hsc2hsBuiltin) =<< sourceOf ["install", "demo", "--hsc2hs", "builtin"]
  assertEqual "run path" (Just (Hsc2hsPath "/opt/hsc2hs/bin/hsc2hs")) =<< sourceOf ["run", "Main.hs", "--hsc2hs=/opt/hsc2hs/bin/hsc2hs"]
  assertEqual "test system" (Just Hsc2hsSystem) =<< sourceOf ["test", "demo", "--hsc2hs=system"]
  case parseCommandPure ["build", "Main.hs", "--hsc2hs="] of
    Left err -> assertBool ("rejects an empty value: " <> err) ("expected builtin, system, or the path of an hsc2hs" `isInfixOf` err)
    Right command -> assertFailure ("accepted --hsc2hs=: " <> show command)

-- | @--check-prim-bounds@ is off by default on @build@ and @install@, as
-- GHC leaves the array primitives unchecked, and the flag turns it on.
test_checkPrimBoundsOption :: Assertion
test_checkPrimBoundsOption = do
  let buildFlag extra =
        case parseCommandPure (["build", "Main.hs", "--target", "apple-arm64"] <> extra) of
          Right (CmdBuild _ _ _ options) -> pure (buildCheckPrimBounds options)
          other -> assertFailure ("build parse: " <> show other)
      installFlag extra =
        case parseCommandPure (["install", "demo", "--target", "apple-arm64"] <> extra) of
          Right (CmdInstall _ _ _ options) -> pure (installCheckPrimBounds options)
          other -> assertFailure ("install parse: " <> show other)
  assertEqual "build default" False =<< buildFlag []
  assertEqual "build flag" True =<< buildFlag ["--check-prim-bounds"]
  assertEqual "install default" False =<< installFlag []
  assertEqual "install flag" True =<< installFlag ["--check-prim-bounds"]

-- | @--no-link@ leaves no executable behind. The bundle it writes instead is
-- self-contained: linking it from another directory, with the store gone,
-- still produces the program.
test_buildModuleLinkBundle :: IO SeedStore -> Assertion
test_buildModuleLinkBundle getStore =
  withBuildModuleSandbox getStore "aihc-link-bundle" $ \sandbox _fixtureRoot storeRoot options -> do
    let root = sandboxRoot sandbox
        bundle = root </> "bundle"
        output = root </> "linked" </> "program"
    void (build options {buildNoLink = True, buildOutput = Just bundle})
    assertFileDoesNotExist (root </> "program")
    assertFileExists (linkBundleManifestPath bundle)
    decoded <- readLinkBundle (linkBundleManifestPath bundle)
    manifest <- either assertFailure pure decoded
    assertEqual "bundle target" (buildTarget options) (linkBundleTarget manifest)
    assertBool "a program without C++ sources links no C++ standard library" (not (any (`elem` ["-lc++", "-lstdc++"]) (linkBundleArguments manifest)))
    assertBool "bundle lists the main object" (any ("Main.o" `isSuffixOf`) (linkBundleArguments manifest))
    assertBool "bundle lists the base archive" (any ("libaihc-base.a" `isSuffixOf`) (linkBundleArguments manifest))
    assertBool "bundle lists the entry object" (any ("entry.o" `isSuffixOf`) (linkBundleArguments manifest))
    assertBool "bundle lists the runtime objects" (any ("native_aihc_runtime.o" `isSuffixOf`) (linkBundleArguments manifest))
    forM_ (filter (\argument -> ".o" `isSuffixOf` argument || ".a" `isSuffixOf` argument) (linkBundleArguments manifest)) $ \input -> do
      assertBool ("bundle input is relative: " <> input) ("inputs/" `isPrefixOf` input)
      assertFileExists (bundle </> input)
    removeDirectoryRecursive storeRoot
    runLinkExe LinkExeOptions {linkExeBundle = bundle, linkExeOutputFile = output}
    (status, stdout, stderr) <- readProcessWithExitCode output [] ""
    assertEqual "linked executable exit status" ExitSuccess status
    assertEqual "linked executable stdout" "build works\n" stdout
    assertEqual "linked executable stderr" "" stderr

-- | @-O2@ implies @--lto@: every module of a package build stops at System
-- FC, the merged program of each executable is compiled once under the
-- executable's own build directory, without the values its entry does not
-- reach, the package archives hold no Haskell object, the executable links
-- the one program object, and an unchanged program keeps that object. An
-- @install --lto@ likewise writes the System FC of each module and nothing
-- below it, and an archive without Haskell code; the next install reuses
-- the unit. The seeded core libraries of this store are built at @-O2@,
-- which is the same build as @-O2 --lto@.
test_lto :: IO SeedStore -> Assertion
test_lto getStore =
  withBuildPackageSandbox getStore "aihc-lto" $ \sandbox buildRoot options -> do
    ltoFlag <-
      case parseCommandPure ["build", "Main.hs", "--target", "apple-arm64", "--lto"] of
        Right (CmdBuild _ _ _ parsed) -> pure (buildLto parsed)
        other -> assertFailure ("build parse: " <> show other)
    assertBool "build parses --lto" ltoFlag
    installFlag <-
      case parseCommandPure ["install", "demo", "--target", "apple-arm64", "--lto"] of
        Right (CmdInstall _ _ _ parsed) -> pure (installLto parsed)
        other -> assertFailure ("install parse: " <> show other)
    assertBool "install parses --lto" installFlag
    let root = sandboxRoot sandbox
        storeRoot = root </> "store"
        target = buildTarget options
        targetRoot = buildRoot </> nativeTargetStoreDirectory target
        greetRoot = targetRoot </> "exe" </> "greet"
        programObject = greetRoot </> "lto" </> "program" </> "program.o"
        programCore = greetRoot </> "lto" </> "program" </> "core.fc"
        programRemarks = greetRoot </> "lto" </> "program" </> "remarks.jsonl"
        ltoOptions = options {buildOptimization = O2, buildKeepCore = True, buildRemarks = True}
    outputs <- build ltoOptions
    assertEqual "built executables" [targetRoot </> "bin" </> "greet", targetRoot </> "bin" </> "shout"] outputs
    forM_ [("greet", "hello, build\n"), ("shout", "build!\n")] $ \(name, expected) -> do
      -- The modules of the executable stop at System FC.
      assertFileExists (targetRoot </> "exe" </> name </> "lto" </> "program" </> "program.o")
      assertCoreFile (targetRoot </> "exe" </> name </> "Main" </> "core.fc")
      assertFileDoesNotExist (targetRoot </> "exe" </> name </> "Main" </> "Main.o")
      (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> name) [] ""
      assertEqual (name <> " exit status") ExitSuccess status
      assertEqual (name <> " stdout") expected stdout
      assertEqual (name <> " stderr") "" stderr
    -- The library of the package stops at System FC as well.
    assertCoreFile (targetRoot </> "executables-0.1.0.0" </> "Words" </> "core.fc")
    assertFileDoesNotExist (targetRoot </> "executables-0.1.0.0" </> "Words" </> "Words.o")
    -- @--keep-core@ keeps the merged program as well as the modules it was
    -- merged from, so the kept program holds more than the executable's own
    -- module does.
    mainCore <- readCoreFile (greetRoot </> "Main" </> "core.fc")
    programCoreProgram <- readCoreFile programCore
    assertBool
      "the kept program holds the merged declarations"
      (length (Fc.programDecls programCoreProgram) > length (Fc.programDecls mainCore))
    -- @--remarks@ writes the remarks of the passes of the merged program
    -- beside it: a header, and then the decisions of the passes.
    remarkLines <- T.lines <$> TIO.readFile programRemarks
    assertEqual "the header of the remark file" ["{\"record\":\"header\",\"schema\":1,\"unit\":\"program\",\"level\":\"2\"}"] (take 1 remarkLines)
    assertBool "the remark file has a remark of the executable" (any ("\"subject\":\"exe:Main:main\"" `T.isInfixOf`) remarkLines)
    -- The program object holds the entry and no value the entry does not
    -- reach: the fixture never uses the Data.Complex instances. Nor does it
    -- hold a constructor that no value it keeps names, so the info tables of
    -- @:+@ go the same way as the instances.
    symbols <- readProcess "nm" [programObject] ""
    assertBool "program object defines the entry" ("Aihc__dEntry_entry" `isInfixOf` symbols)
    assertBool "program object drops unreached values" (not ("Data__dComplex___sfEqComplex" `isInfixOf` symbols))
    assertBool "program object drops unreached constructors" (not ("Data__dComplex___o__t" `isInfixOf` symbols))
    -- So do the modules of aihc-base, whose archive holds no module object.
    basePackage <- seededPackagePath storeRoot target "aihc-base"
    manifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath basePackage)
    assertBool "manifest records the lto flag" ("lto" `elem` packageManifestFlags manifest)
    assertBool "manifest lists the compiled modules" ("GHC.Base" `elem` packageManifestCompiledModules manifest)
    assertCoreFile (basePackage </> "GHC" </> "Base" </> "core.fc")
    assertFileDoesNotExist (basePackage </> "GHC" </> "Base" </> "GHC.Base.o")
    members <- filter (not . ("__.SYMDEF" `isPrefixOf`)) . lines <$> readProcess "ar" ["-t", basePackage </> "lib" </> "libaihc-base.a"] ""
    let moduleObjects = [T.unpack name <> ".o" | name <- packageManifestCompiledModules manifest]
    assertBool ("base archive holds no module object: " <> show members) (all (`notElem` moduleObjects) members)
    -- The second build finds the program object current.
    objectTime <- getModificationTime programObject
    _ <- build ltoOptions
    rebuiltTime <- getModificationTime programObject
    assertEqual "an unchanged program keeps its object" objectTime rebuiltTime
    -- The bundle of an executable carries its program object in place of
    -- the module objects.
    let bundles = root </> "bundles"
    _ <- build ltoOptions {buildNoLink = True, buildOutput = Just bundles}
    bundleManifest <- either assertFailure pure =<< readLinkBundle (linkBundleManifestPath (bundles </> "greet"))
    assertBool "bundle lists the program object" (any ("program.o" `isSuffixOf`) (linkBundleArguments bundleManifest))
    assertBool "bundle lists no module object" (not (any ("Main.o" `isSuffixOf`) (linkBundleArguments bundleManifest)))
    -- An install at the same level stops at System FC in the same way.
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/keep-grin"
    let installOptions = InstallOptions fixtureRoot (Just storeRoot) (Just (root </> "install-build")) False False False False False False False True O2 False False False False False Nothing target Nothing defaultPlanOptions
    result <- install installOptions
    let packageRoot = installStorePath result
    assertEqual "lto install writes the module" ["Demo"] (installWrittenModules result)
    assertCoreFile (packageRoot </> "Demo" </> "core.fc")
    assertFileDoesNotExist (packageRoot </> "Demo" </> "plain.grin")
    assertFileDoesNotExist (packageRoot </> "Demo" </> "Demo.o")
    demoManifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath packageRoot)
    assertEqual "manifest flags" ["lto", "O2"] (packageManifestFlags demoManifest)
    assertEqual "manifest compiled modules" ["Demo"] (packageManifestCompiledModules demoManifest)
    let archivePath = packageRoot </> "lib" </> "libdemo.a"
    assertFileExists archivePath
    demoMembers <- filter (not . ("__.SYMDEF" `isPrefixOf`)) . lines <$> readProcess "ar" ["-t", archivePath] ""
    assertEqual "archive members" [] demoMembers
    reused <- install installOptions
    assertEqual "lto install reuses the module" ["Demo"] (installReusedModules reused)

-- | A @--lto@ build of the @llvm@ target compiles every object to LLVM
-- bitcode: the program, the entry, the runtime units and the C sources of
-- the packages. The link then optimizes them as one module. The
-- executables run, and a link bundle records the arguments of that link,
-- so that @link-exe@ optimizes the same way.
-- | At @-O2@, @integerFromAddr@ reads the memory at the time of the call.
-- Before, the read did not use the state token, so the optimizer moved the
-- first read after the second write. Then the program wrote @(2,2)@.
-- crypton reads both coordinates of a P-256 point through one buffer, so
-- each ECDSA signature check failed.
--
-- This test also lints the whole program. Only at @-O2@ is each constructor
-- private, so only here can the lint find an info table that nothing names.
test_ltoIntegerFromAddress :: IO SeedStore -> Assertion
test_ltoIntegerFromAddress getStore =
  withBuildModuleSandbox getStore "aihc-lto-integer-from-address" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/integer-from-address"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildLint = True,
              buildOutput = Just program
            }
    void (build ltoOptions)
    (status, stdout, stderr) <- readProcessWithExitCode program [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "(1,2)\n" stdout
    assertEqual "stderr" "" stderr

-- | At @-O2@, the value of a thunk can replace the thunk in the nursery.
-- Before, the words behind a smaller value kept the captures of the thunk.
-- A collection on another capability walks the nursery, and it read a
-- capture as the header of an object. Then the program crashed.
test_ltoReplacedThunkWords :: IO SeedStore -> Assertion
test_ltoReplacedThunkWords getStore =
  withBuildModuleSandbox getStore "aihc-lto-replaced-thunk-words" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/replaced-thunk-words"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    (status, stdout, stderr) <- readProcessWithExitCode program ["+RTS", "-N2", "-RTS"] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "1500000\n1125000750000\n176376300000\n" stdout
    assertEqual "stderr" "" stderr

-- | At @-O2@, the program has its own copy of the helper that applies a
-- partial constructor to two arguments. The copy of the runtime unit does
-- not know the tag words of the program, and the program crashed with it.
test_ltoPartialConstructorApplication :: IO SeedStore -> Assertion
test_ltoPartialConstructorApplication getStore =
  withBuildModuleSandbox getStore "aihc-lto-partial-constructor" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/partial-constructor-application"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    (status, stdout, stderr) <- readProcessWithExitCode program [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "[(0,1,2),(2,0,1)]\n" stdout
    assertEqual "stderr" "" stderr

-- | The option selects the object model, and a build after a change of the
-- option does not use the program object of the other model again. The two
-- programs give the same result.
test_ltoObjectModel :: IO SeedStore -> Assertion
test_ltoObjectModel getStore =
  withBuildModuleSandbox getStore "aihc-lto-object-model" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/partial-constructor-application"
    let program = sandboxRoot sandbox </> "program"
        buildModel arguments = do
          model <-
            case parseCommandPure (["build", "Main.hs", "--target", "apple-arm64"] <> arguments) of
              Right (CmdBuild _ _ _ parsed) -> pure (buildObjectModel parsed)
              other -> assertFailure ("build parse: " <> show other)
          void . build $
            options
              { buildInput = fixtureRoot </> "Main.hs",
                buildSourceDirectories = [fixtureRoot],
                buildOptimization = O2,
                buildObjectModel = model,
                buildOutput = Just program
              }
          result <- readProcessWithExitCode program [] ""
          assertEqual ("result " <> show arguments) (ExitSuccess, "[(0,1,2),(2,0,1)]\n", "") result
          BS.readFile program
    standard <- buildModel []
    indirect <- buildModel ["--object-model=indirect"]
    enumerated <- buildModel ["--object-model=enumerated"]
    assertBool "the indirect model gives a different program" (standard /= indirect)
    assertBool "the enumerated model is the default" (standard == enumerated)

-- | At @-O2@, a thunk body loads its own fields. A reservation at its start
-- can switch to a thread that evaluates the same thunk. Thus the body must
-- start again through the evaluation of the thunk, which can have a value
-- then. The collector can also replace the thunk with that value.
test_ltoReplayedThunk :: IO SeedStore -> Assertion
test_ltoReplayedThunk getStore =
  withBuildModuleSandbox getStore "aihc-lto-replayed-thunk" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/replayed-thunk"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    (status, stdout, stderr) <- readProcessWithExitCode program [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "(20,True,-8630422051038917504)\n" stdout
    assertEqual "stderr" "" stderr

-- | An evaluation is a safepoint, also when the thunk has a value. A loop that
-- waits for a different thread can have no other safepoint. Without it, the
-- program did not stop.
test_ltoEvaluatedLoop :: IO SeedStore -> Assertion
test_ltoEvaluatedLoop getStore =
  withBuildModuleSandbox getStore "aihc-lto-evaluated-loop" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/evaluated-loop"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    result <- timeout (30 * 1000000) (readProcessWithExitCode program [] "")
    assertEqual "result" (Just (ExitSuccess, "done\n", "")) result

-- | Two threads evaluate one thunk whose first work is a safe foreign call.
-- The second thread must wait for the first thread. Without an update frame
-- before the call, the second thread also did the call.
test_ltoSafeCallThunk :: IO SeedStore -> Assertion
test_ltoSafeCallThunk getStore =
  withBuildModuleSandbox getStore "aihc-lto-safe-call-thunk" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/safe-call-thunk"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    result <- timeout (30 * 1000000) (readProcessWithExitCode program [] "")
    assertEqual "result" (Just (ExitSuccess, "2\n", "")) result

-- | An application function has one alternative for each closure that can get
-- there. A partial application with an abstract result has no alternative, so
-- it needs the default alternative. Without it, the function of a different
-- closure started.
test_ltoAbstractResultApply :: IO SeedStore -> Assertion
test_ltoAbstractResultApply getStore =
  withBuildModuleSandbox getStore "aihc-lto-abstract-result-apply" $ \sandbox _fixtureRoot _storeRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/abstract-result-apply"
    let program = sandboxRoot sandbox </> "program"
        ltoOptions =
          options
            { buildInput = fixtureRoot </> "Main.hs",
              buildSourceDirectories = [fixtureRoot],
              buildOptimization = O2,
              buildOutput = Just program
            }
    void (build ltoOptions)
    (status, stdout, stderr) <- readProcessWithExitCode program [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "([13,3],[22,2])\n" stdout
    assertEqual "stderr" "" stderr

-- | At @-O2@, a module ignores its assertions, as GHC does with
-- @-fignore-asserts@. The @ghc-options@ of a component replace the choice
-- of the level, and the @OPTIONS_GHC@ pragma of a module replaces the
-- choice of its component. Before, each assertion stayed at each level.
-- Then a library such as bytestring kept the bounds checks of its unsafe
-- functions, and the inliner did not copy the functions that used them.
test_ltoIgnoreAsserts :: IO SeedStore -> Assertion
test_ltoIgnoreAsserts getStore =
  withBuildPackageSandbox getStore "aihc-lto-ignore-asserts" $ \_sandbox buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/ignore-asserts"
    let targetRoot = buildRoot </> nativeTargetStoreDirectory (buildTarget options)
    outputs <- build options {buildInput = fixtureRoot, buildOptimization = O2}
    assertEqual "built executables" [targetRoot </> "bin" </> "level", targetRoot </> "bin" </> "options"] outputs
    forM_ [("level", "ignored\n"), ("options", "kept\nignored\nkept\n")] $ \(name, expected) -> do
      (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> name) [] ""
      assertEqual (name <> " exit status") ExitSuccess status
      assertEqual (name <> " stdout") expected stdout
      assertEqual (name <> " stderr") "" stderr

test_ltoLlvm :: IO SeedStore -> Assertion
test_ltoLlvm getStore =
  withBuildPackageSandbox getStore "aihc-lto-llvm" $ \sandbox buildRoot options -> do
    let root = sandboxRoot sandbox
        storeRoot = root </> "store"
        target = Llvm
        targetRoot = buildRoot </> nativeTargetStoreDirectory target
        ltoOptions = options {buildTarget = target, buildOptimization = O2}
    outputs <- build ltoOptions
    assertEqual "built executables" [targetRoot </> "bin" </> "greet", targetRoot </> "bin" </> "shout"] outputs
    forM_ [("greet", "hello, build\n"), ("shout", "build!\n")] $ \(name, expected) -> do
      let executableRoot = targetRoot </> "exe" </> name
      assertBitcode (executableRoot </> "lto" </> "program" </> "program.o")
      assertBitcode (executableRoot </> "entry.o")
      (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> name) [] ""
      assertEqual (name <> " exit status") ExitSuccess status
      assertEqual (name <> " stdout") expected stdout
      assertEqual (name <> " stderr") "" stderr
    -- The runtime units and the C sources of aihc-rts are bitcode as well.
    rtsPackage <- seededPackagePath storeRoot target "aihc-rts"
    runtimeObjects <- filter ((== ".o") . takeExtension) <$> listDirectory (rtsPackage </> "cbits")
    assertBool "the runtime has objects" (not (null runtimeObjects))
    forM_ runtimeObjects $ \object -> assertBitcode (rtsPackage </> "cbits" </> object)
    -- A bundle records the arguments of the link, and link-exe optimizes
    -- the program the same way.
    let bundles = root </> "bundles"
        linked = root </> "linked" </> "greet"
    _ <- build ltoOptions {buildNoLink = True, buildOutput = Just bundles}
    bundleManifest <- either assertFailure pure =<< readLinkBundle (linkBundleManifestPath (bundles </> "greet"))
    -- On x86-64, the link also disables LLVM shrink-wrapping (#2566).
    let shrinkWrapArguments
          | System.Info.arch /= "x86_64" = []
          | System.Info.os == "darwin" = ["-Wl,-mllvm,-enable-shrink-wrap=false"]
          | otherwise = ["-Wl,-plugin-opt=-enable-shrink-wrap=false"]
    assertEqual "bundle records the LLVM link arguments" (executableLinkArguments PositionIndependent Llvm <> ["-flto", "-O2"] <> shrinkWrapArguments <> ["-lm", "-lpthread"]) (filter (not . ("inputs/" `isPrefixOf`)) (linkBundleArguments bundleManifest))
    -- The link reads no archive: the wrapper objects of the packages are
    -- among the objects, and the C objects were already.
    assertEqual "bundle lists no archive" [] (filter (".a" `isSuffixOf`) (linkBundleArguments bundleManifest))
    assertBool "bundle lists the program object" (any ("program.o" `isSuffixOf`) (linkBundleArguments bundleManifest))
    assertBool "bundle lists a capi wrapper of aihc-base" (any (".capi.o" `isSuffixOf`) (linkBundleArguments bundleManifest))
    removeDirectoryRecursive storeRoot
    runLinkExe LinkExeOptions {linkExeBundle = bundles </> "greet", linkExeOutputFile = linked}
    (status, stdout, stderr) <- readProcessWithExitCode linked [] ""
    assertEqual "linked executable exit status" ExitSuccess status
    assertEqual "linked executable stdout" "hello, build\n" stdout
    assertEqual "linked executable stderr" "" stderr

-- | The file is LLVM bitcode: the raw stream, or the wrapper Darwin puts
-- around it.
assertBitcode :: FilePath -> Assertion
assertBitcode path = do
  magic <- BS.take 4 <$> BS.readFile path
  assertBool ("LLVM bitcode: " <> path) (magic `elem` [BS.pack [0x42, 0x43, 0xC0, 0xDE], BS.pack [0xDE, 0xC0, 0x17, 0x0B]])

-- | A workspace package that exposes a module of aihc-base makes an import
-- of that module ambiguous.
test_buildModuleAmbiguousModule :: IO SeedStore -> Assertion
test_buildModuleAmbiguousModule getStore =
  withBuildModuleSandbox getStore "aihc-build-ambiguous-module" $ \_ _ _ options -> do
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    err <-
      buildModuleError
        options
          { buildPackageConstraints = buildPackageConstraints options <> ["duplicate == 1.0.0"],
            buildWorkspace = Just workspace
          }
        "expected the installed module import to be ambiguous"
    assertBool "reports the ambiguous installed module" ("Ambiguous installed module: System.IO" `isInfixOf` err)

test_buildModuleEntryCollision :: IO SeedStore -> Assertion
test_buildModuleEntryCollision getStore =
  withBuildModuleSandbox getStore "aihc-build-entry-collision" $ \_ _ _ options -> do
    entryCollisionRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/generated-entry-collision"
    err <-
      buildModuleError
        options
          { buildInput = entryCollisionRoot </> "Main.hs",
            buildSourceDirectories = [entryCollisionRoot]
          }
        "expected the generated entry module to conflict"
    assertBool
      "reports the generated entry collision"
      ("Source module conflicts with generated module Aihc.Entry" `isInfixOf` err)

-- | @build@ takes a Cabal package and builds each of its buildable
-- executables from the sources and dependencies of its own stanza. The
-- library of the package is a dependency like any other, built in place
-- under the build root.
-- | Give a package @build@ test a sandbox holding a seeded store, a build
-- root, and the options that build the executables fixture there.
withBuildPackageSandbox ::
  IO SeedStore ->
  String ->
  (Sandbox -> FilePath -> BuildOptions -> Assertion) ->
  Assertion
withBuildPackageSandbox getStore prefix action = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/executables"
  withSandbox getStore prefix $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let buildRoot = sandboxRoot sandbox </> "build"
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    action sandbox buildRoot options

test_buildExecutables :: IO SeedStore -> Assertion
test_buildExecutables getStore =
  withBuildPackageSandbox getStore "aihc-build" $ \sandbox buildRoot options -> do
    let root = sandboxRoot sandbox
        targetDirectory = nativeTargetStoreDirectory (buildTarget options)
    let binDirectory = buildRoot </> targetDirectory </> "bin"
    -- The first build reports its progress as a redirected command does:
    -- the plan names both executables, and each one builds, links, and
    -- completes in turn.
    (progressPath, progressHandle) <- openTempFile root "progress.txt"
    outputs <- withProgress progressHandle (`buildWith` options)
    hClose progressHandle
    progress <- map normalizeProgressLine . lines <$> readFile progressPath
    let planned = filter ("  " `isPrefixOf`) progress
        plannedPackages = length (filter (not . ("(executable)" `isInfixOf`)) planned)
    assertEqual "plan heading" ["Plan: " <> show plannedPackages <> " packages, 2 executables"] (filter ("Plan: " `isPrefixOf`) progress)
    -- The library and the executables compile in one graph, so their
    -- build lines come in any order. The links come after the graph, one
    -- executable at a time.
    let executableLines = filter (\line -> "(executable)" `isInfixOf` line || "executables-0.1.0.0" `isInfixOf` line) (filter (not . ("  " `isPrefixOf`)) progress)
        linkLines =
          [ "link   greet (executable)",
            "built  greet (executable) in <time>",
            "link   shout (executable)",
            "built  shout (executable) in <time>"
          ]
    assertEqual
      "executable progress"
      ( sort
          ( [ "build  executables-0.1.0.0 (1 module)",
              "built  executables-0.1.0.0 in <time>",
              "build  greet (executable) (2 modules)",
              "build  shout (executable) (3 modules)"
            ]
              <> linkLines
          )
      )
      (sort executableLines)
    assertEqual "link order" linkLines (filter (`elem` linkLines) executableLines)
    assertEqual "built executables" [binDirectory </> "greet", binDirectory </> "shout"] outputs
    forM_ [("greet", "hello, build\n"), ("shout", "build!\n")] $ \(name, expected) -> do
      (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> name) [] ""
      assertEqual (name <> " exit status") ExitSuccess status
      assertEqual (name <> " stdout") expected stdout
      assertEqual (name <> " stderr") "" stderr
    assertFileDoesNotExist (binDirectory </> "skipped")
    assertFileExists (buildRoot </> targetDirectory </> "executables-0.1.0.0" </> "Words" </> "Words.o")
    let greetObject = buildRoot </> targetDirectory </> "exe" </> "greet" </> "Main" </> "Main.o"
    assertFileExists greetObject
    -- The second build finds every module of the executables unchanged.
    builtTime <- getModificationTime greetObject
    _ <- build options
    rebuiltTime <- getModificationTime greetObject
    assertEqual "unchanged executable modules are reused" builtTime rebuiltTime
    -- Without the link, each executable becomes a bundle in the chosen directory.
    let bundles = root </> "bundles"
    bundleOutputs <- build options {buildNoLink = True, buildOutput = Just bundles}
    assertEqual "written bundles" [bundles </> "greet", bundles </> "shout"] bundleOutputs
    forM_ ["greet", "shout"] $ \name -> do
      assertFileExists (linkBundleManifestPath (bundles </> name))
      decoded <- readLinkBundle (linkBundleManifestPath (bundles </> name))
      manifest <- either assertFailure pure decoded
      assertBool (name <> " bundle lists the main object") (any ("Main.o" `isSuffixOf`) (linkBundleArguments manifest))
    bundle <- either assertFailure pure =<< readLinkBundle (linkBundleManifestPath (bundles </> "greet"))
    assertBool "greet links the package library" (any ("libexecutables.a" `isSuffixOf`) (linkBundleArguments bundle))

-- | Two build roots share one store, as two Git worktrees do. The second
-- build takes each unit from the build cache of the store and has no
-- misses. Its objects are the objects of the first build. Then the
-- collector keeps the entries that a build root uses, and it removes the
-- entries of a build root that is gone.
test_buildCacheSharesUnits :: IO SeedStore -> Assertion
test_buildCacheSharesUnits getStore =
  withBuildPackageSandbox getStore "aihc-build-cache" $ \sandbox firstRoot options -> do
    storeRoot <- maybe (assertFailure "the sandbox has no store") pure (buildStoreRoot options)
    let secondRoot = sandboxRoot sandbox </> "second-build"
        cacheRoot = defaultCacheRoot storeRoot
        collectNow = collectGarbage cacheRoot CollectOptions {collectMaxSize = 0, collectGracePeriod = 0, collectKeepCompilers = Nothing, collectDryRun = False}
    _ <- build options
    first <- cacheStatistics cacheRoot
    assertBool "the first build puts units in the cache" (statisticsEntries first > 0)
    _ <- build options {buildBuildRoot = Just secondRoot}
    second <- cacheStatistics cacheRoot
    assertEqual "misses of the second build" (statisticsMisses first) (statisticsMisses second)
    assertBool "the second build has hits" (statisticsHits second > statisticsHits first)
    firstObjects <- objectFiles firstRoot
    secondObjects <- objectFiles secondRoot
    assertBool "the build has object files" (not (null firstObjects))
    assertEqual "object files" firstObjects secondObjects
    -- The second build root uses every entry, so a collection with a
    -- size limit of zero keeps them.
    removeDirectoryRecursive firstRoot
    kept <- collectNow
    assertEqual "removed build roots" 1 (reportRemovedRoots kept)
    assertEqual "kept entries" (statisticsEntries second) (reportKeptEntries kept)
    assertEqual "removed entries" 0 (reportRemovedEntries kept)
    removeDirectoryRecursive secondRoot
    removed <- collectNow
    assertEqual "kept entries without build roots" 0 (reportKeptEntries removed)
    final <- cacheStatistics cacheRoot
    assertEqual "blobs without build roots" 0 (statisticsBlobs final)
  where
    objectFiles root = do
      paths <- filesUnder root
      sequence [(,) path <$> BS.readFile (root </> path) | path <- sort paths, takeExtension path == ".o"]
    filesUnder root = do
      entries <- listDirectory root
      concat
        <$> mapM
          ( \entry -> do
              isDirectory <- doesDirectoryExist (root </> entry)
              if isDirectory then map (entry </>) <$> filesUnder (root </> entry) else pure [entry]
          )
          entries

-- | Two stores share a remote build cache in a directory, as two machines
-- do. The build with the first store puts its units in the remote cache.
-- The build with the second store has an empty local cache. It gets each
-- unit from the remote cache and has no misses. Its objects are the
-- objects of the first build. The remote directory keeps each blob as a
-- zstd frame below @zstd/@, and it has no blob in the layout of aihc
-- 0.3.6.
test_buildCacheRemote :: IO SeedStore -> Assertion
test_buildCacheRemote getStore =
  withBuildPackageSandbox getStore "aihc-build-cache-remote" $ \sandbox firstRoot options -> do
    let root = sandboxRoot sandbox
        remote = root </> "remote"
        secondRoot = root </> "second-build"
        settings cacheRoot write =
          CacheSettings
            { settingsRoot = Just cacheRoot,
              settingsMaxSize = 1024 * 1024 * 1024,
              settingsGracePeriod = 3600,
              settingsRemote = Just ("file://" <> remote),
              settingsRemotePublicUrl = Nothing,
              settingsRemoteWrite = write,
              settingsRemoteStorePackages = True
            }
        firstCache = root </> "first-cache"
        secondCache = root </> "second-cache"
    _ <- buildWithConfig (quietProgress SystemIO.stderr) options (\config -> config {compileCacheSettings = Just (settings firstCache True)})
    secondStore <- sandboxStore sandbox "second-store"
    _ <-
      buildWithConfig
        (quietProgress SystemIO.stderr)
        options {buildBuildRoot = Just secondRoot, buildStoreRoot = Just secondStore}
        (\config -> config {compileCacheSettings = Just (settings secondCache False)})
    second <- cacheStatistics secondCache
    assertBool "the second build has hits" (statisticsHits second > 0)
    assertEqual "misses of the second build" 0 (statisticsMisses second)
    firstObjects <- objectFiles firstRoot
    secondObjects <- objectFiles secondRoot
    assertBool "the build has object files" (not (null firstObjects))
    assertEqual "object files" firstObjects secondObjects
    oldLayout <- doesDirectoryExist (remote </> "blobs")
    assertBool "no blobs in the layout of aihc 0.3.6" (not oldLayout)
    remoteBlobs <- filesUnder (remote </> "zstd" </> "blobs")
    assertBool "the remote store has blobs" (not (null remoteBlobs))
    forM_ remoteBlobs $ \path -> do
      bytes <- BS.readFile (remote </> "zstd" </> "blobs" </> path)
      assertEqual ("the zstd magic number of " <> path) (BS.pack [0x28, 0xB5, 0x2F, 0xFD]) (BS.take 4 bytes)
  where
    objectFiles buildRoot = do
      paths <- filesUnder buildRoot
      sequence [(,) path <$> BS.readFile (buildRoot </> path) | path <- sort paths, takeExtension path == ".o"]
    filesUnder directory = do
      entries <- listDirectory directory
      concat
        <$> mapM
          ( \entry -> do
              isDirectory <- doesDirectoryExist (directory </> entry)
              if isDirectory then map (entry </>) <$> filesUnder (directory </> entry) else pure [entry]
          )
          entries

-- | Two stores share a remote build cache at @-O1@. The fixture imports a
-- module of aihc-heap. The seeded store has no aihc-heap, so the first
-- build also installs aihc-heap, and it puts aihc-heap in the remote store.
--
-- The second build does not take store packages from the remote store, so
-- it also installs aihc-heap. The install keeps aihc-heap in its staging
-- directory until the build ends. The stamp of a unit names the interfaces
-- of aihc-heap at their place in the store. The second build has no
-- misses. Before, the stamp check looked for the interfaces only in the
-- store, and it rejected each unit from the cache.
--
-- The third build takes the store packages from the remote store. It
-- compiles no module of aihc-heap. Before, the remote store kept only the
-- units of the local packages, and each new store compiled aihc-heap.
test_buildCacheStagedDependency :: IO SeedStore -> Assertion
test_buildCacheStagedDependency getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/store-dependency-reuse"
  withBuildPackageSandbox getStore "aihc-build-cache-staged" $ \sandbox _ packageOptions -> do
    let options = packageOptions {buildInput = fixtureRoot}
        root = sandboxRoot sandbox
        settings cacheRoot write storePackages =
          CacheSettings
            { settingsRoot = Just cacheRoot,
              settingsMaxSize = 1024 * 1024 * 1024,
              settingsGracePeriod = 3600,
              settingsRemote = Just ("file://" <> (root </> "remote")),
              settingsRemotePublicUrl = Nothing,
              settingsRemoteWrite = write,
              settingsRemoteStorePackages = storePackages
            }
        buildWithCache progress buildOptions cacheRoot write storePackages =
          buildWithConfig
            progress
            buildOptions {buildOptimization = O1}
            (\config -> config {compileCacheSettings = Just (settings cacheRoot write storePackages)})
        buildInNewStore name storePackages = do
          store <- sandboxStore sandbox (name <> "-store")
          (progressPath, progressHandle) <- openTempFile root (name <> "-progress.txt")
          _ <- withProgress progressHandle $ \progress ->
            buildWithCache progress options {buildBuildRoot = Just (root </> (name <> "-build")), buildStoreRoot = Just store} (root </> (name <> "-cache")) False storePackages
          hClose progressHandle
          lines <$> readFile progressPath
    _ <- buildWithCache (quietProgress SystemIO.stderr) options (root </> "first-cache") True True
    secondProgress <- buildInNewStore "second" False
    second <- cacheStatistics (root </> "second-cache")
    assertBool "the second build has hits" (statisticsHits second > 0)
    assertEqual "misses of the second build" 0 (statisticsMisses second)
    assertBool "the second build compiles aihc-heap" (any ("build  aihc-heap-" `isPrefixOf`) secondProgress)
    thirdProgress <- buildInNewStore "third" True
    assertEqual "aihc-heap builds of the third build" [] (filter ("build  aihc-heap-" `isPrefixOf`) thirdProgress)
    assertBool "the third build takes aihc-heap from the store" (any ("store  aihc-heap-" `isPrefixOf`) thirdProgress)

-- | A unit that comes from the build cache replaces the object of the unit.
-- The archive of the package must then contain the new object. The library
-- module changes from the first text to the second text, and then back to
-- the first text. The third build takes the library unit from the cache.
-- The executable links the archive, so its output shows the archive.
test_buildCacheRestoredArchive :: IO SeedStore -> Assertion
test_buildCacheRestoredArchive getStore =
  withBuildPackageSandbox getStore "aihc-build-cache-archive" $ \sandbox buildRoot options -> do
    let source = sandboxRoot sandbox </> "package"
        binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
        writeGreeting text =
          writeFile
            (source </> "src" </> "Words.hs")
            ("module Words (greeting) where\n\ngreeting :: String\ngreeting = " <> show text <> "\n")
        buildAndRun label = do
          _ <- build options {buildInput = source}
          (status, stdout, _) <- readProcessWithExitCode (binDirectory </> "greet") [] ""
          assertEqual (label <> ": exit status") ExitSuccess status
          pure stdout
    createDirectoryIfMissing True (source </> "src")
    createDirectoryIfMissing True (source </> "app")
    writeFile
      (source </> "greet.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: greet",
            "version: 0.1.0.0",
            "build-type: Simple",
            "library",
            "  exposed-modules: Words",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "executable greet",
            "  main-is: Greet.hs",
            "  hs-source-dirs: app",
            "  build-depends: base, greet",
            "  default-language: Haskell2010"
          ]
      )
    writeFile (source </> "app" </> "Greet.hs") "module Main (main) where\n\nimport Words (greeting)\n\nmain :: IO ()\nmain = putStrLn greeting\n"
    writeGreeting "first"
    first <- buildAndRun "first build"
    assertEqual "first build: output" "first\n" first
    writeGreeting "second"
    second <- buildAndRun "second build"
    assertEqual "second build: output" "second\n" second
    writeGreeting "first"
    restored <- buildAndRun "third build"
    assertEqual "third build: output" "first\n" restored

-- | A build can compile one module and then fail in a different module of
-- the same package. The object of the first module is then new, and the
-- archive is old. The next build corrects the second module to its first
-- text, so it compiles no module of the library. Before, that build kept the
-- old archive, and the executable gave the old output.
test_buildArchiveAfterFailure :: IO SeedStore -> Assertion
test_buildArchiveAfterFailure getStore =
  withBuildPackageSandbox getStore "aihc-build-archive-failure" $ \sandbox buildRoot options -> do
    let source = sandboxRoot sandbox </> "package"
        greet = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin" </> "greet"
        writeGreeting text =
          writeFile
            (source </> "src" </> "Words.hs")
            ("module Words (greeting) where\n\ngreeting :: String\ngreeting = " <> show text <> "\n")
        -- The module does not import Words, so a change to Words does not
        -- compile it again.
        writeEnding value =
          writeFile
            (source </> "src" </> "Ending.hs")
            ("module Ending (ending) where\n\nending :: String\nending = " <> value <> "\n")
        run = buildVoid *> readProcess greet [] ""
        buildVoid = void (build options {buildInput = source})
    createDirectoryIfMissing True (source </> "src")
    createDirectoryIfMissing True (source </> "app")
    writeFile
      (source </> "greet.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: greet",
            "version: 0.1.0.0",
            "build-type: Simple",
            "library",
            "  exposed-modules: Words Ending",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "executable greet",
            "  main-is: Greet.hs",
            "  hs-source-dirs: app",
            "  build-depends: base, greet",
            "  default-language: Haskell2010"
          ]
      )
    writeFile (source </> "app" </> "Greet.hs") "module Main (main) where\n\nimport Ending (ending)\nimport Words (greeting)\n\nmain :: IO ()\nmain = putStrLn (greeting ++ ending)\n"
    writeGreeting "first"
    writeEnding "\"!\""
    first <- run
    assertEqual "the output of the first build" "first!\n" first
    writeGreeting "second"
    writeEnding "()"
    failed <- try buildVoid :: IO (Either SomeException ())
    assertBool "the build with the type error fails" (either (const True) (const False) failed)
    writeEnding "\"!\""
    second <- run
    assertEqual "the output after the correction" "second!\n" second

-- | The object of a module does not depend on the path of the build root.
-- The executable gets a private function from its library and a private
-- function from @aihc-base@. One build root comes before the store in the
-- order of the paths, and the other build root comes after it. Before, the
-- two functions had the order of the paths of their interfaces.
--
-- The test removes the build cache of its sandbox after the first build.
-- If the cache stays, the second build takes the object from the cache.
test_buildRootObjects :: IO SeedStore -> Assertion
test_buildRootObjects getStore =
  withBuildPackageSandbox getStore "aihc-build-root-objects" $ \sandbox _ options -> do
    storeRoot <- maybe (assertFailure "the sandbox has no store") pure (buildStoreRoot options)
    let source = sandboxRoot sandbox </> "package"
        mainObject name = do
          let buildRoot = sandboxRoot sandbox </> name
          _ <- build options {buildInput = source, buildBuildRoot = Just buildRoot, buildOptimization = O1}
          BS.readFile (buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "exe" </> "count" </> "Main" </> "Main.o")
    createDirectoryIfMissing True (source </> "src")
    createDirectoryIfMissing True (source </> "app")
    writeFile
      (source </> "count.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: count",
            "version: 0.1.0.0",
            "build-type: Simple",
            "library",
            "  exposed-modules: Steps",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "executable count",
            "  main-is: Main.hs",
            "  hs-source-dirs: app",
            "  build-depends: base, count",
            "  default-language: Haskell2010"
          ]
      )
    writeFile
      (source </> "src" </> "Steps.hs")
      ( unlines
          [ "module Steps (steps) where",
            "",
            "steps :: Int -> [Int]",
            "steps count = count : go (count - 1)",
            "{-# INLINE steps #-}",
            "",
            "go :: Int -> [Int]",
            "go count",
            "  | count <= 0 = []",
            "  | otherwise = count : go (count - 2)"
          ]
      )
    writeFile
      (source </> "app" </> "Main.hs")
      ( unlines
          [ "module Main (main) where",
            "",
            "import Steps (steps)",
            "",
            "main :: IO ()",
            "main = do",
            "  line <- getLine",
            "  mapM_ print (steps (length line))",
            "  putStrLn (show (length line) ++ line)"
          ]
      )
    before <- mainObject "a-build"
    removeDirectoryRecursive (defaultCacheRoot storeRoot)
    after <- mainObject "z-build"
    assertBool "the objects of the two build roots are the same" (before == after)

-- | A bundle takes the entries of a store by their names, so it can find an
-- entry of a different aihc. Defect: the bundle can report only that the
-- store has no entry, or a decoder error of a file in the entry.
test_foreignStoreFormat :: Assertion
test_foreignStoreFormat =
  withSystemTempDirectory "aihc-foreign-store" $ \store -> do
    let entry = store </> "aihc-base-1-0123456789abcdef"
    createDirectoryIfMissing True entry
    -- An array of two elements that starts with a text of 16 bytes.
    BS.writeFile (packageManifestPath entry) (BS.pack [0x82, 0x70] <> "aihc-artifacts-0" <> BS.pack [0])
    result <- try (storeBundle store) :: IO (Either IOException (StoreBundleInfo, BL.ByteString))
    case result of
      Right _ -> assertFailure "the bundle took an entry of a different aihc"
      Left err -> assertBool (ioeGetErrorString err) ("a different aihc wrote this entry, with the format aihc-artifacts-0" `isInfixOf` ioeGetErrorString err)

-- | A client and a server of the stream protocol of @ssh://@ caches. The
-- server keeps what the client puts, gives it back, and answers with no
-- value for a key or a digest that it does not have.
test_buildCacheStreams :: Assertion
test_buildCacheStreams =
  withSystemTempDirectory "aihc-cache-streams" $ \directory -> do
    (requestRead, requestWrite) <- createPipe
    (answerRead, answerWrite) <- createPipe
    server <- async (serveStream (directoryOperations directory) requestRead answerWrite >> SystemIO.hClose answerWrite)
    remote <- streamRemote "test" answerRead requestWrite
    let store = remoteOperations remote
        digest = T.pack (replicate 64 'a')
    assertEqual "an absent entry" Nothing =<< storeGetEntry store "key"
    assertEqual "an absent blob" False =<< storeHasBlob store digest
    storePutBlob store digest "blob bytes"
    storePutEntry store "key" "entry bytes"
    assertEqual "a present blob" True =<< storeHasBlob store digest
    assertEqual "the blob" (Just "blob bytes") =<< storeGetBlob store digest
    assertEqual "the entry" (Just "entry bytes") =<< storeGetEntry store "key"
    SystemIO.hClose requestWrite
    result <- waitCatch server
    assertBool "the server stops at the end of the requests" (either (const False) (const True) result)

-- | Two machines can have the same C compiler at different paths. The
-- toolchain identity is a part of each store key and each build cache key.
-- Thus the two machines must get the same identity. Two wrappers in two
-- directories run the C compiler of the host.
test_toolchainIdentityPaths :: Assertion
test_toolchainIdentityPaths =
  withSystemTempDirectory "aihc-toolchain-paths" $ \root -> do
    (compiler, arguments, archiver) <- hostToolchain
    first <- writeCompilerWrapper (root </> "first") compiler []
    second <- writeCompilerWrapper (root </> "second") compiler []
    firstIdentity <- toolchainIdentity first arguments archiver
    secondIdentity <- toolchainIdentity second arguments archiver
    assertEqual "the toolchain identities" firstIdentity secondIdentity

-- | A C compiler wrapper can add a macro, as the wrapper of Nix adds
-- -D_FORTIFY_SOURCE. The macro changes the compiled C code. Thus the
-- toolchain identity must change, also when the path of the wrapper does
-- not change.
test_toolchainIdentityMacro :: Assertion
test_toolchainIdentityMacro =
  withSystemTempDirectory "aihc-toolchain-macro" $ \root -> do
    (compiler, arguments, archiver) <- hostToolchain
    wrapper <- writeCompilerWrapper root compiler []
    before <- toolchainIdentity wrapper arguments archiver
    _ <- writeCompilerWrapper root compiler ["-DAIHC_TOOLCHAIN_TEST_MACRO=1"]
    after <- toolchainIdentity wrapper arguments archiver
    assertBool "the toolchain identity changes" (before /= after)

-- | The C compiler, its target arguments, and the archiver of the host
-- target. A host without a native target uses the LLVM target.
hostToolchain :: IO (FilePath, [String], FilePath)
hostToolchain = do
  let target = fromMaybe Llvm hostNativeTarget
  (compiler, arguments) <- backendCompiler target
  compilerPath <- locateTool compiler
  archiverPath <- locateTool =<< backendArchiver target
  pure (compilerPath, arguments, archiverPath)

-- | Write a shell script @clang@ in a directory. The script runs the C
-- compiler with the extra arguments first.
--
-- A @cp@ process makes the script. If this process wrote the script, a child
-- process of a concurrent test could inherit the open file. The start of the
-- script then fails with "Text file busy".
writeCompilerWrapper :: FilePath -> FilePath -> [String] -> IO FilePath
writeCompilerWrapper directory compiler extraArguments = do
  createDirectoryIfMissing True directory
  let wrapper = directory </> "clang"
      source = directory </> "clang.sh"
  writeFile source (unlines ["#!/bin/sh", unwords (["exec", "'" <> compiler <> "'"] <> extraArguments <> ["\"$@\""])])
  setPermissions source (setOwnerWritable True (setOwnerExecutable True (setOwnerReadable True emptyPermissions)))
  _ <- readProcess "cp" [source, wrapper] ""
  pure wrapper

-- | An S3 store keeps an entry and its blobs in one object. Each file gets
-- its own bytes back, also when two files have the same blob. An object
-- with incorrect bytes for a digest gives nothing.
test_buildCachePackedEntry :: Assertion
test_buildCachePackedEntry = do
  -- The SHA-256 digests of "abc" and of no bytes.
  let abc = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
      empty = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      entry = CacheEntry "compiler" [CacheFile "A.o" abc 3, CacheFile "B.o" empty 0, CacheFile "C.o" abc 3] "stamp" ""
      blobs = Map.fromList [(abc, "abc"), (empty, "")]
      unpacked bytes = (\(found, values) -> (entryFiles found, entryStamp found, values)) <$> unpackEntry bytes
  assertEqual "the entry and its blobs" (Just (entryFiles entry, "stamp", blobs)) (unpacked (packEntry entry blobs))
  assertEqual "incorrect bytes" Nothing (unpacked (packEntry entry (Map.insert abc "abd" blobs)))

-- | The signature of the GET example of the AWS Signature Version 4
-- documentation for S3: a request with a Range header.
test_buildCacheSignature :: Assertion
test_buildCacheSignature = do
  let time = UTCTime (fromGregorian 2013 5 24) 0
      headers =
        signV4
          "AKIAIOSFODNN7EXAMPLE"
          "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"
          Nothing
          "us-east-1"
          time
          "GET"
          "examplebucket.s3.amazonaws.com"
          "/test.txt"
          [("Range", "bytes=0-9")]
          ""
  assertEqual
    "authorization"
    (Just "AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20130524/us-east-1/s3/aws4_request, SignedHeaders=host;range;x-amz-content-sha256;x-amz-date, Signature=f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41")
    (lookup "Authorization" headers)

-- | One short fault of a server must not stop the use of the remote store.
-- The tries give the results of a list in sequence, and they do not wait.
test_buildCacheSecondTry :: Assertion
test_buildCacheSecondTry = do
  let status code = Right (code, ()) :: Either RequestFailure (Int, ())
      failure canPass = Left (RequestFailure "fault" canPass)
      -- The status that the caller gets, and the tries that are not used.
      run tries results = do
        rest <- newIORef results
        result <- withSecondTry tries (pure ()) requestOutcome (atomicModifyIORef' rest (\left -> (drop 1 left, head left)))
        unused <- length <$> readIORef rest
        pure (either (const 0) fst result, unused)
      check label expected limit results = do
        tries <- newSecondTries limit
        run tries results >>= assertEqual label expected
  check "503 and then an answer" (200, 0) 1 [status 503, status 200]
  check "a closed connection and then an answer" (200, 0) 1 [failure True, status 200]
  check "no third try" (503, 1) 5 [status 503, status 503, status 200]
  check "no second try for 403" (403, 1) 1 [status 403, status 200]
  check "no second try after a timeout" (0, 1) 1 [failure False, status 200]
  tries <- newSecondTries 2
  results <- forM [1 .. 3 :: Int] (const (run tries [status 503, status 200]))
  assertEqual "the limit is for all requests together" [(200, 0), (200, 0), (503, 1)] results
  answered <- readIORef (secondTriesAnswered tries)
  assertEqual "second tries with an answer" 2 answered

-- | The warnings of the build cache show the description of the remote
-- store. A log keeps them, so the description must not have a password or
-- a token of the URL. No request is made, and @ssh@ does not start.
test_buildCacheUrlCredentials :: Assertion
test_buildCacheUrlCredentials = do
  forM_
    [ ("https://user:secret@cache.example.com:8080/team", "https://***@cache.example.com:8080/team"),
      ("https://user:se/cr@et@cache.example.com/team", "https://***@cache.example.com/team"),
      ("https://user:se?cret@cache.example.com/team", "https://***"),
      ("https://user:se#cret@cache.example.com/team", "https://***"),
      ("https://cache.example.com/team?mail=a@secret", "https://***"),
      ("http://cache.example.com/team?token=secret", "http://cache.example.com/team"),
      ("http://cache.example.com/team", "http://cache.example.com/team")
    ]
    $ \(url, expected) -> do
      tries <- newSecondTries secondTryLimit
      remote <- openRemote (const (pure ())) tries Nothing url
      assertEqual url expected (remoteDescription remote)
  sshTries <- newSecondTries secondTryLimit
  opened <- try (void (openRemote (const (pure ())) sshTries Nothing "ssh://user:secret@cache.example.com/team")) :: IO (Either IOException ())
  assertEqual
    "a password in an ssh URL"
    (Left "user error (the port is not a number in ssh://***@cache.example.com/team. An ssh:// URL cannot have a password)")
    (either (Left . show) Right opened)

-- | The root directory of a project can have no Cabal file of its own.
-- Before, the command took a package below the directory, and it did not
-- apply the project to that package. The error is the same when the
-- working directory is not in the project.
test_projectRootTarget :: Assertion
test_projectRootTarget = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/test-suites"
  projectFile <- canonicalizePath (fixtureRoot </> "cabal.project")
  forM_ [ProjectFileAt projectFile, ProjectSearch] $ \selection -> do
    result <- try (void (installTargetRoot selection fixtureRoot)) :: IO (Either IOException ())
    assertEqual
      (show selection)
      (Left (fixtureRoot <> " is the root of the project " <> projectFile <> " and not a package. In that directory, use one of these targets: checks, plain, twin"))
      (either (Left . ioeGetErrorString) Right result)

-- | A test suite can name an executable of its own package in
-- @build-tool-depends@. The build makes the executable first, and the test
-- suite runs with its directory on the search path, as Cabal runs it.
test_testSuiteOwnTool :: IO SeedStore -> Assertion
test_testSuiteOwnTool getStore =
  withBuildPackageSandbox getStore "aihc-test-own-tool" $ \sandbox _ buildOptions -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/own-tool"
    let options =
          TestOptions
            { testInput = fixtureRoot,
              testTarget = buildTarget buildOptions,
              testStoreRoot = buildStoreRoot buildOptions,
              testBuildRoot = buildBuildRoot buildOptions,
              testWorkspace = Nothing,
              testKeepCore = False,
              testRemarks = False,
              testKeepGrin = False,
              testKeepLir = False,
              testKeepNative = False,
              testLint = False,
              testCheckPrimBounds = False,
              testCoverage = False,
              testLto = False,
              testOptimization = O0,
              testObjectModel = EnumeratedObjects,
              testVerbose = False,
              testSuites = [],
              testArguments = [],
              testPlanOptions = defaultPlanOptions {planProject = ProjectIgnored}
            }
    (outputPath, outputHandle) <- openTempFile (sandboxRoot sandbox) "output.txt"
    programs <- buildTestsWith (quietProgress outputHandle) (withBuildTools withSplices) options
    results <- runTestSuites outputHandle [] programs
    hClose outputHandle
    output <- readFile outputPath
    assertEqual ("results:\n" <> output) [TestSuiteResult "finds-tool" ExitSuccess] results

-- | The test suites of a package build as its executables do, and each one
-- runs in the directory of its package with the given arguments. A test
-- suite that fails gives its exit code. The test suite @pass@ has a @.hsc@
-- module, and hsc2hs preprocesses it. A project target names one test
-- suite, @all@ tests each project package that has one, and @build@ refuses
-- a test suite.
test_testSuites :: IO SeedStore -> Assertion
test_testSuites getStore =
  withBuildPackageSandbox getStore "aihc-test" $ \sandbox buildRoot buildOptions -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/test-suites"
    let root = sandboxRoot sandbox
        project = ProjectFileAt (fixtureRoot </> "cabal.project")
        binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget buildOptions) </> "test-bin"
        checksBin = binDirectory </> "checks"
        options =
          TestOptions
            { testInput = fixtureRoot </> "checks",
              testTarget = buildTarget buildOptions,
              testStoreRoot = buildStoreRoot buildOptions,
              testBuildRoot = buildBuildRoot buildOptions,
              testWorkspace = Nothing,
              testKeepCore = False,
              testRemarks = False,
              testKeepGrin = False,
              testKeepLir = False,
              testKeepNative = False,
              testLint = False,
              testCheckPrimBounds = False,
              testCoverage = False,
              testLto = False,
              testOptimization = O0,
              testObjectModel = EnumeratedObjects,
              testVerbose = False,
              testSuites = [],
              testArguments = ["--flag", "two"],
              testPlanOptions = defaultPlanOptions {planProject = project}
            }
    -- The plan names the test suites, and the build links each one.
    (progressPath, progressHandle) <- openTempFile root "progress.txt"
    programs <- withProgress progressHandle (`buildTests` options)
    hClose progressHandle
    progress <- map normalizeProgressLine . lines <$> readFile progressPath
    assertBool ("plan heading: " <> unlines progress) (any (" 2 test suites" `isSuffixOf`) (filter ("Plan: " `isPrefixOf`) progress))
    assertEqual "built test suites" [("pass", checksBin </> "pass"), ("fail", checksBin </> "fail")] [(builtName program, builtOutput program) | program <- programs]
    packageRoots <- mapM (canonicalizePath . builtPackageRoot) programs
    checksRoot <- canonicalizePath (fixtureRoot </> "checks")
    assertEqual "package roots" [checksRoot, checksRoot] packageRoots
    -- Each test suite runs in its package directory, and its output comes
    -- between the lines that name it.
    (outputPath, outputHandle) <- openTempFile root "output.txt"
    results <- runTestSuites outputHandle (testArguments options) programs
    hClose outputHandle
    output <- lines <$> readFile outputPath
    assertEqual "results" [TestSuiteResult "pass" ExitSuccess, TestSuiteResult "fail" (ExitFailure 3)] results
    assertEqual
      "output"
      [ "Test suite pass: RUNNING...",
        "count 3 expected ok",
        "plain data",
        "--flag",
        "two",
        "Test suite pass: PASS",
        "Test suite fail: RUNNING...",
        "fail runs",
        "Test suite fail: FAIL (exit code 3)"
      ]
      output
    assertEqual "summary" "1 of 2 test suites passed." (renderTestSummary results)
    -- A relative path of a program is relative to the working directory of
    -- the command, and not to the package directory where the test suite
    -- runs.
    relativePrograms <- forM (filter ((== "fail") . builtName) programs) $ \program -> do
      relative <- relativeToCurrentDirectory (builtOutput program)
      assertBool ("a relative path: " <> relative) (isRelative relative)
      pure program {builtOutput = relative}
    (relativePath, relativeHandle) <- openTempFile root "relative.txt"
    relativeResults <- runTestSuites relativeHandle [] relativePrograms
    hClose relativeHandle
    assertEqual "results of a relative path" [TestSuiteResult "fail" (ExitFailure 3)] relativeResults
    removeFile relativePath
    (quietPath, quietHandle) <- openTempFile root "quiet.txt"
    let quiet = quietProgress quietHandle
    -- A selected test suite builds alone, and so does a project target.
    selected <- buildTests quiet options {testSuites = ["pass"]}
    assertEqual "selected test suite" ["pass"] (map builtName selected)
    byTarget <- buildTests quiet options {testInput = "checks:test:fail"}
    assertEqual "project target" ["fail"] (map builtName byTarget)
    -- all passes over the project package without a test suite. The twin
    -- package also has a test suite named pass, and each pass runs its own
    -- program.
    everything <- buildTests quiet options {testInput = "all"}
    assertEqual "all" [("pass", checksBin </> "pass"), ("fail", checksBin </> "fail"), ("pass", binDirectory </> "twin" </> "pass")] [(builtName program, builtOutput program) | program <- everything]
    (allPath, allHandle) <- openTempFile root "all.txt"
    allResults <- runTestSuites allHandle [] everything
    hClose allHandle
    allOutput <- lines <$> readFile allPath
    assertEqual "all results" [TestSuiteResult "pass" ExitSuccess, TestSuiteResult "fail" (ExitFailure 3), TestSuiteResult "pass" ExitSuccess] allResults
    assertEqual "the output of the two pass test suites" ["count 3 expected ok", "twin runs"] (filter (`elem` ["count 3 expected ok", "twin runs"]) allOutput)
    -- A package without a test suite is an error when it is named.
    missing <- try (buildTests quiet options {testInput = fixtureRoot </> "plain"}) :: IO (Either IOException [BuiltProgram])
    case missing of
      Left err -> assertBool ("no test suite: " <> ioeGetErrorString err) ("has no buildable test suite" `isInfixOf` ioeGetErrorString err)
      Right built -> assertFailure ("a package without a test suite built " <> show built)
    -- build makes executables, and names the command for a test suite.
    refused <- try (build buildOptions {buildInput = "checks:test:pass", buildPlanOptions = defaultPlanOptions {planProject = project}}) :: IO (Either IOException [FilePath])
    case refused of
      Left err -> assertBool ("build refuses a test suite: " <> ioeGetErrorString err) ("Use test for pass" `isInfixOf` ioeGetErrorString err)
      Right outputs -> assertFailure ("build made the test suite " <> show outputs)
    hClose quietHandle
    removeFile quietPath

-- | The path from the working directory to the file, with @..@ for each
-- directory to go up.
relativeToCurrentDirectory :: FilePath -> IO FilePath
relativeToCurrentDirectory path = do
  from <- splitDirectories <$> (canonicalizePath =<< getCurrentDirectory)
  to <- splitDirectories <$> canonicalizePath path
  let common = length (takeWhile id (zipWith (==) from to))
  pure (joinPath (replicate (length from - common) ".." <> drop common to))

-- | The @test@ command takes its target, its test suites, and the
-- arguments of each test suite. It builds at level 1 when no -O option is
-- given, as @run@ does.
test_testCommandOptions :: Assertion
test_testCommandOptions =
  case parseCommandPure ["test", "all", "--target", "apple-arm64", "--test-suite", "spec", "--test-option", "--hide-successes", "--test-option=-j4"] of
    Right (CmdTest _ _ _ options) -> do
      assertEqual "input" "all" (testInput options)
      assertEqual "test suites" ["spec"] (testSuites options)
      assertEqual "arguments" ["--hide-successes", "-j4"] (testArguments options)
      assertEqual "default level" O1 (testOptimization options)
    other -> assertFailure ("the test command parses: " <> show other)

-- | The @run@ command builds at level 1 when no -O option is given. The
-- arguments after -- go to the executable, also when they look like
-- options of aihc.
test_runCommandOptions :: Assertion
test_runCommandOptions = do
  case parseCommandPure ["run", "Main.hs", "--target", "apple-arm64", "--", "first", "--verbose", "-O2"] of
    Right (CmdRun _ _ _ options) -> do
      assertEqual "default level" O1 (buildOptimization (runBuildOptions options))
      assertEqual "verbose" False (buildVerbose (runBuildOptions options))
      assertEqual "arguments" ["first", "--verbose", "-O2"] (runArguments options)
    other -> assertFailure ("the run command parses: " <> show other)
  case parseCommandPure ["run", "Main.hs", "--target", "apple-arm64", "-O0"] of
    Right (CmdRun _ _ _ options) -> do
      assertEqual "-O0" O0 (buildOptimization (runBuildOptions options))
      assertEqual "no arguments" [] (runArguments options)
    other -> assertFailure ("the run command parses -O0: " <> show other)

-- | A package with two executables does not tell which one to run. The
-- command names the executables and stops before it compiles them.
test_runSelectsOneExecutable :: IO SeedStore -> Assertion
test_runSelectsOneExecutable getStore =
  withBuildPackageSandbox getStore "aihc-run-select" $ \sandbox _ options -> do
    (quietPath, quietHandle) <- openTempFile (sandboxRoot sandbox) "quiet.txt"
    refused <- try (buildExecutableToRun (quietProgress quietHandle) options withSplices) :: IO (Either IOException BuiltProgram)
    hClose quietHandle
    removeFile quietPath
    case refused of
      Left err -> do
        let message = ioeGetErrorString err
        assertBool ("names the executables: " <> message) ("2 executables: greet shout" `isInfixOf` message)
        assertBool ("names --executable: " <> message) ("--executable NAME" `isInfixOf` message)
      Right program -> assertFailure ("run built " <> show program)

-- | The exit code of the executable is the exit code of @run@. A signal
-- that stops the executable gives 128 + the signal number, as a shell
-- gives it, and not a negative number.
test_runExitCode :: Assertion
test_runExitCode = do
  assertEqual "exit 3" (ExitFailure 3) =<< runExecutable "/bin/sh" ["-c", "exit 3"]
  assertEqual "SIGTERM" (ExitFailure 143) =<< runExecutable "/bin/sh" ["-c", "kill -TERM $$"]
  assertEqual "exit 0" ExitSuccess =<< runExecutable "/bin/sh" ["-c", "exit 0"]

-- | Two dependencies can each hold a module of one name, as @filepath@ and
-- @os-string@ both hold @System.OsString.Internal.Types@. The facts of both
-- modules reach the type checker, so the executable derives one instance
-- for each of the two types and the lint finds one definition of each.
test_buildSharedModuleName :: IO SeedStore -> Assertion
test_buildSharedModuleName getStore =
  withBuildPackageSandbox getStore "aihc-build-shared-module-name" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/shared-module-name"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildWorkspace = Just workspace, buildLint = True}
    assertEqual "built executables" [binDirectory </> "shared"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "shared") [] ""
    assertEqual "shared exit status" ExitSuccess status
    assertEqual "shared stdout" "2\n21\n" stdout
    assertEqual "shared stderr" "" stderr

-- | A given can change the kind argument of a class together with its type
-- argument. The simplifier lifts the field type of the dictionary over the
-- cast when it inlines the method, and the lint checks the result.
test_buildKindChangeCast :: IO SeedStore -> Assertion
test_buildKindChangeCast getStore =
  withBuildPackageSandbox getStore "aihc-build-kind-change-cast" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/kind-change-cast"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildLint = True}
    assertEqual "built executables" [binDirectory </> "kind-cast"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "kind-cast") [] ""
    assertEqual "kind-cast exit status" ExitSuccess status
    assertEqual "kind-cast stdout" "maybe\nint\n" stdout
    assertEqual "kind-cast stderr" "" stderr

-- | A module can import a module of its own name from a dependency with a
-- package qualifier, as @base-compat-batteries@ imports @base-compat@.
-- The local module does not hide the module of the dependency.
test_buildPackageImportSameName :: IO SeedStore -> Assertion
test_buildPackageImportSameName getStore =
  withBuildPackageSandbox getStore "aihc-build-package-import-same-name" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/package-import-same-name"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildWorkspace = Just workspace, buildLint = True}
    assertEqual "built executables" [binDirectory </> "same-name"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "same-name") [] ""
    assertEqual "same-name exit status" ExitSuccess status
    assertEqual "same-name stdout" "41\n" stdout
    assertEqual "same-name stderr" "" stderr

-- | The modules of an executable see only the packages that it names as
-- dependencies. Thus a module of a package below a dependency does not
-- make an import ambiguous, as @base-compat@ below @base-compat-batteries@
-- does not make @Prelude.Compat@ ambiguous.
test_buildTransitiveModuleName :: IO SeedStore -> Assertion
test_buildTransitiveModuleName getStore =
  withBuildPackageSandbox getStore "aihc-build-transitive-module-name" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/transitive-module-name"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildWorkspace = Just workspace}
    assertEqual "built executables" [binDirectory </> "transitive"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "transitive") [] ""
    assertEqual "transitive exit status" ExitSuccess status
    assertEqual "transitive stdout" "7\n" stdout
    assertEqual "transitive stderr" "" stderr

-- | An executable finds an imported module in its @hs-source-dirs@ when
-- its @other-modules@ does not list the module, as GHC does. The module
-- gets the @cpp-options@ of the executable, and it can import a module
-- that is also not listed.
test_buildUnlistedModules :: IO SeedStore -> Assertion
test_buildUnlistedModules getStore =
  withBuildPackageSandbox getStore "aihc-build-unlisted-modules" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/unlisted-modules"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "unlisted"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "unlisted") [] ""
    assertEqual "unlisted exit status" ExitSuccess status
    assertEqual "unlisted stdout" "42\n" stdout
    assertEqual "unlisted stderr" "" stderr

-- | An executable that does not name @base@ does not see the modules of
-- @aihc-base@, as with Cabal. The entry module imports a module of
-- @aihc-base@, but a dependency that reexports a module as @Prelude@ gives
-- the only @Prelude@ of the executable.
test_buildHiddenBase :: IO SeedStore -> Assertion
test_buildHiddenBase getStore =
  withBuildPackageSandbox getStore "aihc-build-hidden-base" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/hidden-base"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildWorkspace = Just workspace}
    assertEqual "built executables" [binDirectory </> "hidden-base"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "hidden-base") [] ""
    assertEqual "hidden-base exit status" ExitSuccess status
    assertEqual "hidden-base stdout" "7\n" stdout
    assertEqual "hidden-base stderr" "" stderr

-- | A package that reexports one of its own modules gives the new name
-- only to its dependents, as with Cabal. The package @own-prelude@
-- reexports @OwnPrelude@ as @Prelude@. Its module @Eight@ uses the
-- implicit Prelude import, which names the Prelude of @base@. Thus its own
-- @seven@ is not ambiguous with the @seven@ of @OwnPrelude@.
test_buildOwnReexport :: IO SeedStore -> Assertion
test_buildOwnReexport getStore =
  withBuildPackageSandbox getStore "aihc-build-own-reexport" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/own-reexport"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot, buildWorkspace = Just workspace}
    assertEqual "built executables" [binDirectory </> "own-reexport"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "own-reexport") [] ""
    assertEqual "own-reexport exit status" ExitSuccess status
    assertEqual "own-reexport stdout" "(7,8)\n" stdout
    assertEqual "own-reexport stderr" "" stderr

-- | A module can import one module with a SOURCE pragma and also without
-- the pragma, as the hazy compiler does. The import without the pragma
-- makes the module a dependency, as in GHC.
test_buildBootAndNormalImport :: IO SeedStore -> Assertion
test_buildBootAndNormalImport getStore =
  withBuildPackageSandbox getStore "aihc-build-boot-and-normal-import" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/boot-and-normal-import"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "boot-and-normal-import"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "boot-and-normal-import") [] ""
    assertEqual "boot-and-normal-import exit status" ExitSuccess status
    assertEqual "boot-and-normal-import stdout" "42\n" stdout
    assertEqual "boot-and-normal-import stderr" "" stderr

-- | The boot file does not show the constructor of a field type, thus only
-- the real module can unpack the field. An importer of the boot file must
-- read the constructor with the layout of the real module.
test_buildBootConstructorLayout :: IO SeedStore -> Assertion
test_buildBootConstructorLayout getStore =
  withBuildPackageSandbox getStore "aihc-build-boot-constructor-layout" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/boot-constructor-layout"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "boot-constructor-layout"] outputs
    (status, stdout, _) <- readProcessWithExitCode (binDirectory </> "boot-constructor-layout") [] ""
    assertEqual "boot-constructor-layout exit status" ExitSuccess status
    assertEqual "boot-constructor-layout stdout" "7\n" stdout

-- | The code of an imported function can do work between its arguments. A
-- partial application of the function does this work when it is evaluated.
-- It is not a closure that does the work in each call.
test_buildImportedPartialApplication :: IO SeedStore -> Assertion
test_buildImportedPartialApplication getStore =
  withBuildPackageSandbox getStore "aihc-build-imported-partial-application" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/imported-partial-application"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "imported-partial-application"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "imported-partial-application") [] ""
    assertEqual "imported-partial-application exit status" ExitSuccess status
    assertEqual "imported-partial-application stdout" "error: argument\n" stdout
    assertEqual "imported-partial-application stderr" "" stderr

-- | A reexport that a sub-library declares is visible to the components
-- that depend on the sub-library. The package builds its libraries as one
-- unit, but the main library must still find the alias. @happy-lib@ needs
-- this: its sub-library @backend-lalr@ imports @Happy.Paths@, which the
-- sub-library @tabular@ reexports.
test_buildSubLibraryReexport :: IO SeedStore -> Assertion
test_buildSubLibraryReexport getStore =
  withBuildPackageSandbox getStore "aihc-build-sub-library-reexport" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/sub-library-reexport"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "sub-library-reexport"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "sub-library-reexport") [] ""
    assertEqual "sub-library-reexport exit status" ExitSuccess status
    assertEqual "sub-library-reexport stdout" "8\n" stdout
    assertEqual "sub-library-reexport stderr" "" stderr

-- | Two dependencies can define one C symbol in their @c-sources@, as
-- @hourglass@ and @time-hourglass@ both define @hourglass_clock_calendar@.
-- The link takes the C objects of a package from its archive, so the
-- linker takes only one of the two definitions.
--
-- The image for a splice has each C object of the packages, but only the
-- first of the two definitions.
test_buildSharedCSymbol :: IO SeedStore -> Assertion
test_buildSharedCSymbol getStore =
  withBuildPackageSandbox getStore "aihc-build-shared-c-symbol" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/shared-c-symbol"
    workspace <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/workspace"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <-
      buildWithConfig
        (quietProgress SystemIO.stdout)
        options {buildInput = fixtureRoot, buildWorkspace = Just workspace}
        (withNativeSplices [(mkPackageName "shared-c-symbol", Nothing)])
    assertEqual "built executables" [binDirectory </> "shared-c-symbol"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "shared-c-symbol") [] ""
    assertEqual "shared-c-symbol exit status" ExitSuccess status
    assertEqual "shared-c-symbol stdout" "14\n14\n" stdout
    assertEqual "shared-c-symbol stderr" "" stderr

-- | A component can name its own unlit program with @-pgmL@. GHC gives
-- each literate source to that program, and does not use its own unlit
-- program. The README test suite of @servant-client@ uses
-- @markdown-unlit@ in this manner.
test_buildLiterateFilter :: IO SeedStore -> Assertion
test_buildLiterateFilter getStore =
  withBuildPackageSandbox getStore "aihc-build-literate-filter" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/literate-filter"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> "literate-filter"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "literate-filter") [] ""
    assertEqual "literate-filter exit status" ExitSuccess status
    assertEqual "literate-filter stdout" "literate-filter\n" stdout
    assertEqual "literate-filter stderr" "" stderr

-- | The main module of an executable is the module that its @main-is@
-- file declares, and the entry calls its function @main@. One main module
-- has a module header that CPP selects.
test_buildMainModule :: IO SeedStore -> Assertion
test_buildMainModule getStore =
  withBuildPackageSandbox getStore "aihc-build-main-module" $ \_ buildRoot options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/main-module"
    let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
        expected =
          [ ("named-main", "App.Run.main\n"),
            ("cpp-main", "App.Cpp.main\n")
          ]
    outputs <- build options {buildInput = fixtureRoot}
    assertEqual "built executables" [binDirectory </> name | (name, _) <- expected] outputs
    forM_ expected $ \(name, output) -> do
      (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> name) [] ""
      assertEqual (name <> " exit status") ExitSuccess status
      assertEqual (name <> " stdout") output stdout
      assertEqual (name <> " stderr") "" stderr

-- | The driver generates the entry module of each executable. Its binding
-- @entry@ has no type signature, but the user cannot change the module.
-- Thus the build with @-Werror=missing-signatures@ must succeed.
test_buildEntryWarnings :: IO SeedStore -> Assertion
test_buildEntryWarnings getStore =
  withBuildPackageSandbox getStore "aihc-build-entry-warnings" $ \_ _ options -> do
    fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/main-module"
    outputs <- buildWithConfig (quietProgress SystemIO.stdout) options {buildInput = fixtureRoot} (\config -> config {compileWarningOptions = WarningOptions [WarningError "missing-signatures"]})
    assertEqual "built executables" 2 (length outputs)

-- | The output of a build does not depend on the directory of the
-- checkout, of the store, of the build root, or of a dependency in the
-- Hackage cache. The test builds the same package in two directories and
-- requires the same objects and the same executable. The program shows the
-- source locations that get into it: a @HasCallStack@ location, the
-- message of a failed pattern bind, and @__FILE__@ in a module and in an
-- included header. Each one names its file relative to its package root.
test_buildReproducible :: IO SeedStore -> Assertion
test_buildReproducible getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/reproducible"
  dependencyRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/reproducible-dependency"
  withBuildPackageSandbox getStore "aihc-build-reproducible" $ \sandbox _ options -> do
    let buildIn name = do
          let root = sandboxRoot sandbox </> name
              checkout = root </> "checkout" </> "reproducible"
              hackageCache = root </> "home" </> ".cache" </> "aihc" </> "hackage"
              buildRoot = root </> "work" </> "build"
          copyWritable fixtureRoot checkout
          copyWritable dependencyRoot (hackageCache </> "reproducible-dependency")
          storeRoot <- sandboxStore sandbox (name </> "store")
          outputs <-
            build
              options
                { buildInput = checkout,
                  buildStoreRoot = Just storeRoot,
                  buildBuildRoot = Just buildRoot,
                  buildWorkspace = Just hackageCache
                }
          executable <- case outputs of
            [path] -> pure path
            _ -> assertFailure ("expected one executable, got " <> show outputs)
          objects <- objectFiles buildRoot
          pure (executable, objects)
    (firstExecutable, firstObjects) <- buildIn "first"
    (secondExecutable, secondObjects) <- buildIn "second-build-directory"
    (status, stdout, stderr) <- readProcessWithExitCode firstExecutable [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stderr" "" stderr
    assertEqual
      "source locations"
      [ "CallStack (from HasCallStack):",
        "  location, called at app/Main.hs:34:12 in exe:Main",
        "CallStack (from HasCallStack):",
        "  locate, called at include/dependency.h:5:22 in reproducible-dependency-1.0:Dependency",
        "include/dependency.h",
        "app/Cpp.hs",
        "app/cpp.h",
        "CallStack (from HasCallStack):",
        "  location, called at app/cpp.h:5:18 in exe:Cpp",
        "Pattern match failure in 'do' block at app/Main.hs:29:3-12"
      ]
      (lines stdout)
    assertEqual "object files" (map fst firstObjects) (map fst secondObjects)
    assertBool "the build has object files" (not (null firstObjects))
    forM_ (zip firstObjects secondObjects) $ \((path, first), (_, second)) ->
      assertBool ("the object files are the same: " <> path) (first == second)
    firstBytes <- BS.readFile firstExecutable
    secondBytes <- BS.readFile secondExecutable
    assertBool "the executables are the same" (firstBytes == secondBytes)
  where
    -- The bytes of each object file and archive under a directory, by the
    -- path relative to that directory.
    objectFiles root = do
      paths <- filesUnder root
      sequence [(,) path <$> BS.readFile (root </> path) | path <- sort paths, takeExtension path `elem` [".o", ".a"]]
    filesUnder root = do
      entries <- listDirectory root
      concat
        <$> mapM
          ( \entry -> do
              isDirectory <- doesDirectoryExist (root </> entry)
              if isDirectory then map (entry </>) <$> filesUnder (root </> entry) else pure [entry]
          )
          entries

-- A package with @asm-sources@ assembles them with the C compiler and
-- links their objects. The fixture's Haskell calls a function that only
-- the assembly defines, so the link fails without the object.
test_buildAsmSources :: IO SeedStore -> Assertion
test_buildAsmSources getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/asm-sources"
  withSandbox getStore "aihc-build-asm-sources" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "answer"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "answer") [] ""
    assertEqual "answer exit status" ExitSuccess status
    assertEqual "answer stdout" "42\n" stdout
    assertEqual "answer stderr" "" stderr

-- A @foreign export@ defines a C function that runs Haskell code. The
-- fixture's C code calls two exports from inside a safe foreign call, so
-- the link fails if an export defines no symbol. A third export allocates
-- more than one nursery while the frame of main keeps a young list. A
-- collection in the callback must scan the frames of the caller.
test_buildForeignExport :: IO SeedStore -> Assertion
test_buildForeignExport getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/foreign-export"
  withSandbox getStore "aihc-build-foreign-export" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "callback"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "callback") [] ""
    assertEqual "callback exit status" ExitSuccess status
    assertEqual "callback stdout" "142\n(500000500000,5050)\n" stdout
    assertEqual "callback stderr" "" stderr

-- Hackage packages import the open flags of GHC with ccall imports of
-- @HsBase.h@ functions, as unliftio does. GHC compiles these functions out
-- of line in base, so the link fails if base does not define them. Each
-- value must be the same as the flag of "System.Posix.Internals".
test_buildHsBaseOpenFlags :: IO SeedStore -> Assertion
test_buildHsBaseOpenFlags getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/hsbase-open-flags"
  withSandbox getStore "aihc-build-hsbase-open-flags" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "flags"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "flags") [] ""
    assertEqual "flags exit status" ExitSuccess status
    assertEqual "flags stdout" "[True,True,True,True,True,True,True,True,True]\n" stdout
    assertEqual "flags stderr" "" stderr

-- The C code of a package copies a stable pointer with @getStablePtr
-- (deRefStablePtr p)@ and frees wrapper function pointers with
-- @hs_free_fun_ptr@ and @freeHaskellFunctionPtr@, as the csrc of
-- haskell-gi-base does. The copy keeps the value after a free of the
-- original, and the free of the copy then frees the entry.
test_buildStablePtrCopy :: IO SeedStore -> Assertion
test_buildStablePtrCopy getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/rts-stable-ptr-copy"
  withSandbox getStore "aihc-build-rts-stable-ptr-copy" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "copy"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "copy") [] ""
    assertEqual "copy exit status" ExitSuccess status
    assertEqual "copy stdout" "kept\nTrue\n" stdout
    assertEqual "copy stderr" "" stderr

-- The table of info table sources gives whereFrom the binding, the module,
-- the file, and the span of a top-level function and of a constructor. The
-- file is the path below the source directory. The library of the package has
-- a table too. Before, its closure had no source. The base package was built
-- without the option, and the build does not build it again.
test_buildInfoTableMap :: IO SeedStore -> Assertion
test_buildInfoTableMap getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/info-table-map"
  withSandbox getStore "aihc-build-info-table-map" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = True,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "provenance"
    assertEqual "built executables" [executable] outputs
    (status, stdout, stderr) <- readProcessWithExitCode executable [] ""
    assertEqual "provenance exit status" ExitSuccess status
    assertEqual "provenance stdout" "step Main Main.hs 9:1-10:19\nPair Main Main.hs 6:13-25\npieces_total_thunk Main Main.hs 14:7-27\npieces_closure Main Main.hs 15:15-30\nscale_closure Scale Scale.hs 4:15-26\n" stdout
    assertEqual "provenance stderr" "" stderr

-- A program that @--coverage@ built writes the counts of its tick boxes to
-- the HPCTIXFILE file. The report of that file and of the @.mix@ files
-- gives the guard @n < 0@ as always False, the guard @n == 0@ with the two
-- results, the @if@ condition as always True, and the function @unused@ as
-- not used. The guard @otherwise@ is not a test. Thus the boxes are on the
-- correct expressions, and each box counts its own evaluations.
--
-- The @if@ condition is in the library of the package. Before, the library
-- got no tick boxes, and the @.tix@ file had only @Main@.
test_buildCoverage :: IO SeedStore -> Assertion
test_buildCoverage getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/coverage"
  withSandbox getStore "aihc-build-coverage" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        tixFile = root </> "classify.tix"
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = True,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O1,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "classify"
    assertEqual "built executables" [executable] outputs
    (status, stdout, stderr) <- readCreateProcessWithExitCode ((proc executable []) {env = Just [("HPCTIXFILE", tixFile)]}) ""
    assertEqual "classify exit status" ExitSuccess status
    assertEqual "classify stdout" "positive\nlong\n" stdout
    assertEqual "classify stderr" "" stderr
    directories <- findMixDirectories buildRoot
    modules <- loadCoverage directories =<< readTixFile tixFile
    assertEqual "covered modules" ["Main", "Size"] (sort (map coverageName modules))
    assertEqual
      "coverage report"
      ( unlines
          [ " 83% expressions used (26/31)",
            " 33% boolean coverage (1/3)",
            "      50% guards (1/2), 1 always False",
            "       0% 'if' conditions (0/1), 1 always True",
            "     100% qualifiers (0/0)",
            "100% alternatives used (0/0)",
            "100% local declarations used (0/0)",
            " 60% top-level declarations used (3/5)"
          ]
      )
      (renderSummary (foldMap summarize modules))

-- The @ghc-options@ of a Cabal executable can give default RTS options
-- with @-with-rtsopts@. The runtime applies them before the options of the
-- command line, and it ignores a default option that it does not know. The
-- fixture asks for three capabilities and the statistics of GHC.Stats, and
-- it gives one GHC option that the runtime does not have. With these
-- options, performMajorGC must do a full collection on a machine of several
-- capabilities: the count of major collections goes up, and the last
-- collection is of generation 2.
test_buildRuntimeOptions :: IO SeedStore -> Assertion
test_buildRuntimeOptions getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/runtime-options"
  withSandbox getStore "aihc-build-runtime-options" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "capabilities"
    assertEqual "built executables" [executable] outputs
    forM_ [([], "3\nTrue\nTrue\n2\n"), (["+RTS", "-N2", "-RTS"], "2\nTrue\nTrue\n2\n")] $ \(arguments, expected) -> do
      (status, stdout, stderr) <- readProcessWithExitCode executable arguments ""
      assertEqual "capabilities exit status" ExitSuccess status
      assertEqual "capabilities stdout" expected stdout
      assertEqual "capabilities stderr" "" stderr

-- A safe foreign call releases the capability, so the other threads run
-- during the call, as in GHC. The main thread of the fixture reads a pipe in
-- a safe call, and only a forked thread writes to the pipe. With one
-- capability, the program hangs when the call keeps the capability, so a
-- time limit stops it. A thread that waits for a file lock must also release
-- the capability. Before, two aihc processes that each held a configure lock
-- hung for all time. Then the main thread waits in a transaction that
-- retries, while a forked thread is in a safe call. That thread commits
-- after the call, so the wait must not raise BlockedIndefinitelyOnSTM.
-- A transaction that retries must run again only after a commit, also with
-- one capability. Before, such a wait ran its transaction again at each
-- schedule and took time from the other threads. Two transactions that
-- retry with no other work must raise BlockedIndefinitelyOnSTM. Before,
-- they ran again for all time with one capability. The program must also
-- complete with two capabilities.
test_buildSafeCallHandover :: IO SeedStore -> Assertion
test_buildSafeCallHandover getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/safe-call-handover"
  withSandbox getStore "aihc-build-safe-call-handover" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "safe-call-handover"
    assertEqual "built executables" [executable] outputs
    forM_ [[], ["+RTS", "-N2", "-RTS"]] $ \arguments -> do
      result <- timeout (30 * 1000000) (readProcessWithExitCode executable arguments "")
      case result of
        Nothing -> assertFailure ("the program did not complete with the arguments " <> show arguments)
        Just (status, stdout, stderr) -> do
          assertEqual "safe-call-handover exit status" ExitSuccess status
          assertEqual "safe-call-handover stdout" "(1,42)\nlock taken\ntransaction done\ntransaction runs at most two: True\ntransactions blocked: (True,True)\n" stdout
          assertEqual "safe-call-handover stderr" "" stderr

-- An STM timer that fires writes its variable, as a commit does. The
-- fixture sleeps many short times in two threads on two capabilities. The
-- timer of a delay can fire after its transaction reads the variable and
-- before the retry wait starts. Before, the expiry did not change the
-- commit count, so the thread waited for all time. Then the runtime found
-- the main thread blocked in takeMVar and raised BlockedIndefinitelyOnMVar.
test_buildStmTimerWake :: IO SeedStore -> Assertion
test_buildStmTimerWake getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/stm-timer-wake"
  withSandbox getStore "aihc-build-stm-timer-wake" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "stm-timer-wake"
    assertEqual "built executables" [executable] outputs
    result <- timeout (30 * 1000000) (readProcessWithExitCode executable ["+RTS", "-N2", "-RTS"] "")
    case result of
      Nothing -> assertFailure "the program did not complete"
      Just (status, stdout, stderr) -> do
        assertEqual "stm-timer-wake stderr" "" stderr
        assertEqual "stm-timer-wake exit status" ExitSuccess status
        assertEqual "stm-timer-wake stdout" "done\n" stdout

-- At -O0, the derived instances are tables that shared functions interpret.
-- The fixtures of the other test suites use the form with one function for
-- each instance.
test_buildDerivedTables :: IO SeedStore -> Assertion
test_buildDerivedTables getStore =
  buildAndRunFixture getStore "derived-tables" (const (pure ())) $
    unlines
      [ "Leaf",
        "One (-1) Red",
        "One 2 Blue",
        "Rec (Record {count = -3, (+++) = True, color = Just Green})",
        "-4 :*: (5 :*: Leaf)",
        "Leaf `Foo` 'c'",
        "Pair (Pair Leaf Leaf) (One 6 Red)",
        "[EQ,LT,LT,LT,LT,LT,LT]",
        "[GT,EQ,LT,LT,LT,LT,LT]",
        "[GT,GT,EQ,LT,LT,LT,LT]",
        "[GT,GT,GT,EQ,LT,LT,LT]",
        "[GT,GT,GT,GT,EQ,LT,LT]",
        "[GT,GT,GT,GT,GT,EQ,LT]",
        "[GT,GT,GT,GT,GT,GT,EQ]",
        "[0,1,2,3,4,5,6]",
        "Chain (Just 1) (Chain (Just (-2)) End)",
        "(LT,True)",
        "(False,LT)",
        "Chain 'x' (Chain 'x' (Ch",
        "Local 1 :+ Local 2",
        "(Local 1 :+ Local 2)",
        "Kinds Bool Type"
      ]

-- A thunk under evaluation does not need its free variables. When the thunk
-- was old, a collection kept them until the evaluation ended. The program
-- then held a list of 320 MB. The live data is now less than 10 MB.
test_buildOldThunkInput :: IO SeedStore -> Assertion
test_buildOldThunkInput getStore =
  buildAndRunFixture getStore "old-thunk-input" checkLiveBytes "(6000000,6888897)\n"
  where
    checkLiveBytes statistics =
      case stripPrefix "\"max_live_bytes\":" =<< find ("\"max_live_bytes\":" `isPrefixOf`) (tails statistics) of
        Just value -> do
          let bytes = read (takeWhile isDigit (dropWhile (== ' ') value)) :: Integer
          assertBool ("live bytes: " <> show bytes) (bytes < 64 * 1000 * 1000)
        Nothing -> assertFailure ("no live bytes in the statistics: " <> statistics)

-- | Build a fixture with one program at -O0, run the program, and compare
-- its output. Then check the statistics that the runtime writes.
buildAndRunFixture :: IO SeedStore -> String -> (String -> Assertion) -> String -> Assertion
buildAndRunFixture getStore name checkStatistics expected = do
  fixtureRoot <- findFixtureRoot ("bin/aihc/test/Test/Fixtures/build" </> name)
  withSandbox getStore ("aihc-build-" <> name) $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let buildRoot = sandboxRoot sandbox </> "build"
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    case outputs of
      [executable] -> do
        let statisticsFile = sandboxRoot sandbox </> "statistics.json"
        result <- timeout (30 * 1000000) (readCreateProcessWithExitCode ((proc executable []) {env = Just [("AIHC_RTS_STATS", statisticsFile)]}) "")
        assertEqual (name <> " result") (Just (ExitSuccess, expected, "")) result
        readFile statisticsFile >>= checkStatistics
      _ -> assertFailure ("built executables: " <> show outputs)

-- The transaction of threadWaitReadSTM retries while the descriptor is not
-- ready. The runtime runs a transaction in retry again only when a variable
-- that it read changes. Before, the transaction started a timer but did not
-- read its variable. Thus the wait did not end when the pipe became
-- readable, and the runtime raised BlockedIndefinitelyOnSTM.
test_buildStmDescriptorWake :: IO SeedStore -> Assertion
test_buildStmDescriptorWake getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/stm-descriptor-wake"
  withSandbox getStore "aihc-build-stm-descriptor-wake" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "stm-descriptor-wake"
    assertEqual "built executables" [executable] outputs
    result <- timeout (30 * 1000000) (readProcessWithExitCode executable [] "")
    case result of
      Nothing -> assertFailure "the program did not complete"
      Just (status, stdout, stderr) -> do
        assertEqual "stm-descriptor-wake stderr" "" stderr
        assertEqual "stm-descriptor-wake exit status" ExitSuccess status
        assertEqual "stm-descriptor-wake stdout" "readable\n" stdout

-- A commit ends only the waits of the transactions in retry that read a
-- variable that it wrote. Before, each commit ended every wait, and each
-- waiting transaction ran again. The fixture makes commits that must not
-- end a wait, and then a commit that must end it. A lost wake stops the
-- program. The reads of an aborted orElse branch count too, also when the
-- commit comes while the other branch runs. An asynchronous exception after
-- that commit must leave the transaction.
test_buildStmSelectiveWake :: IO SeedStore -> Assertion
test_buildStmSelectiveWake getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/stm-selective-wake"
  withSandbox getStore "aihc-build-stm-selective-wake" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "stm-selective-wake"
    assertEqual "built executables" [executable] outputs
    forM_ [[], ["+RTS", "-N4", "-RTS"]] $ \arguments -> do
      result <- timeout (30 * 1000000) (readProcessWithExitCode executable arguments "")
      case result of
        Nothing -> assertFailure ("the program did not complete with the arguments " <> show arguments)
        Just (status, stdout, stderr) -> do
          assertEqual "stm-selective-wake stderr" "" stderr
          assertEqual "stm-selective-wake exit status" ExitSuccess status
          assertEqual "stm-selective-wake stdout" "left\nleft after a commit\nleft after a commit\nLeft thread killed\ndone\n" stdout

-- Many threads evaluate one thunk, and its evaluation throws. The runtime
-- updates the thunk with a thunk that raises the exception again. Before,
-- the thread that made the update read the exception back from that thunk,
-- when another capability could already enter it and clear its fields. The
-- handler then got a null exception, and the program stopped with a
-- segmentation fault.
test_buildSharedException :: IO SeedStore -> Assertion
test_buildSharedException getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/shared-exception"
  withSandbox getStore "aihc-build-shared-exception" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "shared-exception"
    assertEqual "built executables" [executable] outputs
    result <- timeout (30 * 1000000) (readProcessWithExitCode executable ["+RTS", "-N4", "-RTS"] "")
    case result of
      Nothing -> assertFailure "shared-exception did not complete"
      Just (status, stdout, stderr) -> do
        assertEqual "shared-exception stderr" "" stderr
        assertEqual "shared-exception exit status" ExitSuccess status
        assertEqual "shared-exception stdout" "12000\n" stdout

-- At a deadlock, the runtime raises an exception in the newest blocked
-- thread. The fixture keeps its main thread with a stable pointer, as the
-- thread pool of test-framework does. Before, each thread that waited for
-- an MVar got BlockedIndefinitelyOnMVar, the main thread too. On one
-- capability, a transaction that retried raised BlockedIndefinitelyOnSTM
-- at once, before the thread that it waited for got its exception. Two
-- transactions that retried let each other run for all time.
test_buildStmDeadlock :: IO SeedStore -> Assertion
test_buildStmDeadlock getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/stm-deadlock"
  withSandbox getStore "aihc-build-stm-deadlock" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "stm-deadlock"
    assertEqual "built executables" [executable] outputs
    forM_ [[], ["+RTS", "-N2", "-RTS"]] $ \arguments -> do
      result <- timeout (30 * 1000000) (readProcessWithExitCode executable arguments "")
      case result of
        Nothing -> assertFailure ("the program did not complete with the arguments " <> show arguments)
        Just (status, stdout, stderr) -> do
          assertEqual "stm-deadlock stderr" "" stderr
          assertEqual "stm-deadlock exit status" ExitSuccess status
          assertEqual
            "stm-deadlock stdout"
            "Left thread blocked indefinitely in an MVar operation\n[\"blocked\",\"blocked\"]\n"
            stdout

-- An asynchronous exception does not end the wait for the action of
-- runInBoundThread or runInUnboundThread. Before, the call ended while the
-- action still ran, and the caller could then free the data of the action.
-- When a second exception comes before the action took the first one, the
-- action gets both exceptions in the sequence of their arrival.
test_buildBoundWait :: IO SeedStore -> Assertion
test_buildBoundWait getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/bound-wait"
  withSandbox getStore "aihc-build-bound-wait" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "bound-wait"
    assertEqual "built executables" [executable] outputs
    forM_ [[], ["+RTS", "-N2", "-RTS"]] $ \arguments -> do
      result <- timeout (30 * 1000000) (readProcessWithExitCode executable arguments "")
      case result of
        Nothing -> assertFailure ("the program did not complete with the arguments " <> show arguments)
        Just (status, stdout, stderr) -> do
          assertEqual
            "bound-wait stdout"
            "bound: the exception waits: True\nbound: the call gave Left stop, after the action: True\nunbound: the action got stop\nunbound: the call gave Left stop, after the action: True\ntwo exceptions: Right (), the action got [\"first\",\"second\"]\n"
            stdout
          assertEqual "bound-wait stderr" "" stderr
          assertEqual "bound-wait exit status" ExitSuccess status

-- A collection finds the weak pointers whose keys died, and a finalizer
-- thread runs their finalizers. The fixture makes keys in the nursery and
-- in gen2, a value that refers to its key, a finalizer that refers to its
-- key, and a key that only the value of a live weak pointer reaches.
-- Before, no weak pointer died, and no finalizer ran.
test_buildWeakPointers :: IO SeedStore -> Assertion
test_buildWeakPointers getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/weak-pointers"
  withSandbox getStore "aihc-build-weak-pointers" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    let executable = targetRoot </> "bin" </> "weak-pointers"
    assertEqual "built executables" [executable] outputs
    forM_ [[], ["+RTS", "-N2", "-RTS"]] $ \arguments -> do
      result <- timeout (30 * 1000000) (readProcessWithExitCode executable arguments "")
      case result of
        Nothing -> assertFailure ("the program did not complete with the arguments " <> show arguments)
        Just (status, stdout, stderr) -> do
          assertEqual "weak-pointers stderr" "" stderr
          assertEqual "weak-pointers exit status" ExitSuccess status
          assertEqual
            "weak-pointers stdout"
            "young\ndead\nfinalizer key 2\ninner dead\nalive\n5\n4\nalive\nold\ndead\n8\ndead\nforeign second\nforeign first\n9\nmalloc 9\nforeign second\nforeign first\nmalloc 9\nkilled\nafter the kill\nthreads\n"
            stdout

-- | The package stamp lets a build skip the units with no change. Its key
-- has the state of each local package below. Without that state, a build of
-- one executable hides the change of the library from the other executable,
-- whose object then reads the new value with the old type. The stamp also has
-- the state of each artifact and of the stamp of each unit. Without it, a
-- lost object is not made again, and a unit above a lost stamp fails.
-- A module that loses an import keeps its own facts. The modules above must
-- still see that an instance is gone.
test_buildPackageStamp :: IO SeedStore -> Assertion
test_buildPackageStamp getStore =
  withBuildPackageSandbox getStore "aihc-build-package-stamp" $ \sandbox buildRoot options -> do
    let root = sandboxRoot sandbox </> "source"
        executables names = void (build options {buildInput = root, buildExecutables = names})
        targetRoot = buildRoot </> nativeTargetStoreDirectory (buildTarget options)
        valueObject = targetRoot </> "stamped-0.1.0.0" </> "Value" </> "Value.o"
        writeMiddle imports = writeFile (root </> "library" </> "Middle.hs") ("module Middle (middle) where\n" <> imports <> "middle :: Int\nmiddle = 1\n")
        assertOutput name expected = do
          (status, stdout, _) <- readProcessWithExitCode (targetRoot </> "bin" </> name) [] ""
          assertEqual (name <> " exit status") ExitSuccess status
          assertEqual (name <> " stdout") expected stdout
    createDirectoryIfMissing True root
    writeFile (root </> "stamped.cabal") . unlines $
      ["cabal-version: 3.0", "name: stamped", "version: 0.1.0.0", "build-type: Simple", "library", "  exposed-modules: Value, Shown, Orphan, Middle, Top", "  hs-source-dirs: library", "  build-depends: base", "  default-language: Haskell2010"]
        <> concat [["executable " <> name, "  main-is: " <> name <> ".hs", "  hs-source-dirs: programs", "  build-depends: base, stamped", "  default-language: Haskell2010"] | name <- ["one", "two"]]
    createDirectoryIfMissing True (root </> "library")
    createDirectoryIfMissing True (root </> "programs")
    writeFile (root </> "library" </> "Value.hs") "module Value (value) where\nvalue :: Int\nvalue = 7\n"
    forM_ ["one", "two"] $ \name -> writeFile (root </> "programs" </> (name <> ".hs")) "module Main (main) where\nimport Value (value)\nmain :: IO ()\nmain = print value\n"
    writeFile (root </> "library" </> "Shown.hs") "module Shown (Shown (..), Named (..)) where\ndata Shown = Shown\nclass Named a where\n  name :: a -> Bool\n"
    writeFile (root </> "library" </> "Orphan.hs") "module Orphan () where\nimport Shown (Shown (..), Named (..))\ninstance Named Shown where\n  name Shown = True\n"
    writeFile (root </> "library" </> "Top.hs") "module Top (top) where\nimport Middle ()\nimport Shown (Shown (..), Named (..))\ntop :: Bool\ntop = name Shown\n"
    writeMiddle "import Orphan ()\n"
    executables ["one", "two"]
    assertOutput "two" "7\n"
    writeFile (root </> "library" </> "Value.hs") "module Value (value) where\nvalue :: [Bool]\nvalue = [True]\n"
    executables ["one"]
    assertOutput "one" "[True]\n"
    executables ["two"]
    assertOutput "two" "[True]\n"
    removeFile valueObject
    executables ["two"]
    assertFileExists valueObject
    -- A module that compiles again reads the facts of the units below, and
    -- those come only with the stamps of the units.
    filesBelow targetRoot >>= mapM_ removeFile . filter (".unit.cbor" `isSuffixOf`)
    writeMiddle "import Orphan ()\n\n"
    executables ["two"]
    writeMiddle ""
    rebuilt <- try (executables ["two"]) :: IO (Either SomeException ())
    assertBool "the module above does not see the instance" (either (const True) (const False) rebuilt)

-- | A build with an error writes the artifacts of the modules that have no
-- error, but not the package stamp. The next build must not take a module from
-- that stamp when an optimizer interface below changed. Without the check, the
-- object keeps the inlined code of the first build.
test_buildAfterError :: IO SeedStore -> Assertion
test_buildAfterError getStore =
  withBuildPackageSandbox getStore "aihc-build-after-error" $ \sandbox buildRoot options -> do
    let root = sandboxRoot sandbox </> "source"
        run = build options {buildInput = root, buildOptimization = O1}
        writeValue value = writeFile (root </> "Value.hs") ("module Value (value) where\n{-# INLINE value #-}\nvalue :: Int\nvalue = " <> value <> "\n")
        writeUser body = writeFile (root </> "User.hs") ("module User (user) where\nimport Value (value)\nuser :: Int\nuser = " <> body <> "\n")
    createDirectoryIfMissing True root
    writeFile (root </> "after.cabal") . unlines $
      ["cabal-version: 3.0", "name: after", "version: 0.1.0.0", "build-type: Simple", "executable after", "  main-is: Main.hs", "  other-modules: User, Value", "  build-depends: base", "  default-language: Haskell2010"]
    writeFile (root </> "Main.hs") "module Main (main) where\nimport User (user)\nmain :: IO ()\nmain = print user\n"
    writeValue "7"
    writeUser "value + 1"
    void run
    writeValue "8"
    writeUser "value + missing"
    failed <- try run :: IO (Either SomeException [FilePath])
    assertBool "the build with an error fails" (either (const True) (const False) failed)
    writeUser "value + 1"
    void run
    (status, stdout, _) <- readProcessWithExitCode (buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin" </> "after") [] ""
    assertEqual "exit status" ExitSuccess status
    assertEqual "stdout" "9\n" stdout

-- | A build compiles a store package in a staging directory, and the
-- modules of a local package that import it read its optimizer interfaces
-- there. The stamps of those modules must name the interfaces at their
-- place in the store, where the install moves them at the end. Before, a
-- stamp kept the path in the staging directory, and the next build
-- compiled the modules again. The fixture imports a module of aihc-heap,
-- and the seeded store has no aihc-heap. Thus the first build compiles
-- aihc-heap into the store. Only @-O1@ reads optimizer interfaces.
test_buildReusesAfterStorePackage :: IO SeedStore -> Assertion
test_buildReusesAfterStorePackage getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/store-dependency-reuse"
  withBuildPackageSandbox getStore "aihc-build-store-dependency-reuse" $ \_sandbox buildRoot options -> do
    let reuseOptions = options {buildInput = fixtureRoot, buildOptimization = O1}
    outputs <- build reuseOptions
    stamps <- unitStampTimes buildRoot
    assertBool "the build writes unit stamps" (not (null stamps))
    void (build reuseOptions)
    rebuilt <- unitStampTimes buildRoot
    assertEqual "the second build reuses each unit" stamps rebuilt
    forM_ outputs $ \executable -> do
      (status, stdout, _) <- readProcessWithExitCode executable [] ""
      assertEqual "exit status" ExitSuccess status
      assertEqual "stdout" "42\n" stdout
  where
    unitStampTimes root = do
      paths <- filter (".unit.cbor" `isSuffixOf`) <$> filesBelow root
      forM (sort paths) $ \path -> (,) path <$> getModificationTime path

-- | The store keeps the entry of a package when a build uses another entry
-- of the same version, for example with another cabal flag. Before, the build
-- used the objects of the first build with the second entry. An object can
-- hold inlined code of the first entry, so the program printed @-7@.
--
-- The package @answer@ takes the part of a Hackage release, so it goes into
-- the store. Its function @difference@ calls a private function, and the flag
-- @swapped@ changes the order of the arguments of the private function. Thus
-- the program prints @7@ with each value of the flag. The flag @unused@
-- changes no code. Then the interfaces are equal, and the build keeps the
-- object.
test_buildOtherStoreEntry :: IO SeedStore -> Assertion
test_buildOtherStoreEntry getStore =
  withSandbox getStore "aihc-build-other-store-entry" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let directoryOf name = sandboxRoot sandbox </> "workspace" </> name
        targetDirectory = nativeTargetStoreDirectory buildHostTarget
        buildRoot = sandboxRoot sandbox </> "build"
        reporter = quietProgress SystemIO.stdout
        answer = mkPackageName "answer"
        write path contents = do
          createDirectoryIfMissing True (takeDirectory path)
          writeFile path (unlines contents)
        header name = ["cabal-version: 3.0", "name: " <> name, "version: 1.0.0", "build-type: Simple"]
        flag name = ["flag " <> name, "  default: False", "  manual: True"]
        library modules dependencies = ["library", "  exposed-modules: " <> modules, "  build-depends: base" <> dependencies, "  default-language: Haskell2010"]
        answerModule helper =
          [ "module Answer (difference) where",
            "{-# INLINE difference #-}",
            "difference :: Int -> Int -> Int",
            "difference x y = " <> helper,
            "{-# NOINLINE helper #-}",
            "helper :: Int -> Int -> Int",
            helper <> " = x - y"
          ]
        intoStore plan
          | planName plan == answer = plan {planOrigin = PlanHackage}
          | otherwise = plan
        run constraints = do
          let options =
                (InstallOptions (directoryOf "asker") (Just store) (Just buildRoot) False False False False False False False False O1 False False False False False Nothing buildHostTarget Nothing defaultPlanOptions)
                  { installPlanOptions = defaultPlanOptions {planConstraints = constraints, planUseLock = False, planLocalPackages = Map.singleton answer (directoryOf "answer")}
                  }
          planned <- planInstall reporter options
          let plan = planned {planDependencyPlans = map intoStore (planDependencyPlans planned)}
              plansBelow found = found : concatMap plansBelow (planDependencyPlans found)
              lookupPlan name = maybe (assertFailure ("no plan of " <> show name)) pure (find ((== canonicalPackageName name) . planName) (plansBelow plan))
              locations = InstallLocations (store </> targetDirectory) (buildRoot </> targetDirectory) False False
          config <- newModuleCompileConfig buildHostTarget (store </> targetDirectory) False O1
          executable <- buildPlannedExecutable config {compileProgress = reporter} locations lookupPlan plan "asker"
          (status, output, errors) <- readProcessWithExitCode executable [] ""
          assertEqual ("exit status, stderr: " <> errors) ExitSuccess status
          entries <- filter ("answer-1.0.0-" `isPrefixOf`) <$> listDirectory (store </> targetDirectory)
          objects <- filter ("Ask.o" `isSuffixOf`) <$> filesBelow buildRoot
          assertBool "the build makes the object of Ask" (not (null objects))
          times <- mapM getModificationTime objects
          pure (output, length entries, times)
    write (directoryOf "answer" </> "answer.cabal") (header "answer" <> flag "swapped" <> flag "unused" <> library "Answer" "" <> ["  if flag(swapped)", "    hs-source-dirs: swapped", "  else", "    hs-source-dirs: plain"])
    write (directoryOf "answer" </> "plain" </> "Answer.hs") (answerModule "helper x y")
    write (directoryOf "answer" </> "swapped" </> "Answer.hs") (answerModule "helper y x")
    write (directoryOf "asker" </> "asker.cabal") (header "asker" <> library "Ask" ", answer" <> ["  hs-source-dirs: src", "executable asker", "  main-is: Main.hs", "  build-depends: base, asker", "  default-language: Haskell2010"])
    write (directoryOf "asker" </> "src" </> "Ask.hs") ["module Ask (ask) where", "import Answer (difference)", "ask :: Int -> Int", "ask x = difference x 3"]
    write (directoryOf "asker" </> "Main.hs") ["module Main (main) where", "import Ask (ask)", "main :: IO ()", "main = print (ask 10)"]
    (firstOutput, firstEntries, firstTimes) <- run []
    assertEqual "output with the first entry" ("7\n", 1) (firstOutput, firstEntries)
    (equalOutput, equalEntries, equalTimes) <- run ["answer +unused"]
    assertEqual "output with an entry that has equal interfaces" ("7\n", 2) (equalOutput, equalEntries)
    assertEqual "the build keeps the object when the interfaces are equal" firstTimes equalTimes
    (otherOutput, otherEntries, _) <- run ["answer +swapped"]
    assertEqual "output with an entry that has other interfaces" ("7\n", 3) (otherOutput, otherEntries)
    (againOutput, againEntries, _) <- run []
    assertEqual "output with the first entry again" ("7\n", 3) (againOutput, againEntries)

-- | With one directory for the store and the build root, the other packages of
-- a local package are store entries and local packages. Before, the build found
-- none of them, so it compiled each unit again that imports one of them. The
-- names of the two local packages are shorter than the fingerprint of an entry.
test_stampStoreIsBuildRoot :: Assertion
test_stampStoreIsBuildRoot =
  withSystemTempDirectory "aihc-stamp-roots" $ \store -> do
    let first = T.unpack (storeEntryName "answer-1.0.0" "0123456789abcdef")
        second = T.unpack (storeEntryName "answer-1.0.0" "fedcba9876543210")
        interface name = store </> name </> "A.opt"
    forM_ [(first, "one"), (second, "two"), ("low-1.0.0", "low"), ("mid-1.0.0", "mid")] $ \(name, contents) -> do
      createDirectoryIfMissing True (store </> name)
      writeFile (interface name) contents
    createDirectoryIfMissing True (store </> "top-1.0.0")
    let stampRoots = newFileDigests Nothing >>= newStampRoots (store </> "top-1.0.0") store [] store (pure Nothing) store
        check names stamps = do
          roots <- stampRoots
          used <- usedPackages roots (map (store </>) names)
          maybe (pure False) (filesMatchStamps roots) (mapM (fileOfUsedPackage roots used) stamps)
    roots <- stampRoots
    recorded <- stampExternalFiles roots (map interface [first, "low-1.0.0", "mid-1.0.0"])
    check [first, "low-1.0.0", "mid-1.0.0"] recorded >>= assertBool "the packages of the stamps match"
    check [second, "low-1.0.0", "mid-1.0.0"] recorded >>= assertBool "an entry with another interface does not match" . not
    writeFile (interface second) "one"
    check [second, "low-1.0.0", "mid-1.0.0"] recorded >>= assertBool "an entry with an equal interface matches"

-- | The files below a directory.
filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
  names <- listDirectory directory
  concat
    <$> forM
      names
      ( \name -> do
          let path = directory </> name
          isDirectory <- doesDirectoryExist path
          if isDirectory then filesBelow path else pure [path]
      )

-- A package with @cxx-sources@ compiles them as C++ with its
-- @cxx-options@, records in its manifest that its objects need the C++
-- standard library, and an executable that links the package links that
-- library, directly and through a bundle. The fixture's C++ allocates a
-- vector, so the link fails without it. A @.m@ file in the field is
-- compiled as Objective-C with the @cc-options@, as GHC does.
test_buildCxxSources :: IO SeedStore -> Assertion
test_buildCxxSources getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/cxx-sources"
  withSandbox getStore "aihc-build-cxx-sources" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = fixtureRoot,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "triangle"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "triangle") [] ""
    assertEqual "triangle exit status" ExitSuccess status
    assertEqual "triangle stdout" "55\n42\n" stdout
    assertEqual "triangle stderr" "" stderr
    let packageRoot = targetRoot </> "cxx-sources-0.1.0.0"
    assertFileExists (packageRoot </> "cbits" </> "cbits_triangle.o")
    manifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath packageRoot)
    assertBool "the package manifest records its C++ sources" (packageManifestCxxStdLib manifest)
    let bundles = root </> "bundles"
    bundleOutputs <- build options {buildNoLink = True, buildOutput = Just bundles}
    assertEqual "written bundles" [bundles </> "triangle"] bundleOutputs
    bundle <- either assertFailure pure =<< readLinkBundle (linkBundleManifestPath (bundles </> "triangle"))
    assertBool "the bundle asks for the C++ standard library" (any (`elem` ["-lc++", "-lstdc++"]) (linkBundleArguments bundle))
    assertBool "the bundle lists the archive with the C++ object" (any ("libcxx-sources.a" `isSuffixOf`) (linkBundleArguments bundle))
    let linked = root </> "linked" </> "triangle"
    runLinkExe LinkExeOptions {linkExeBundle = bundles </> "triangle", linkExeOutputFile = linked}
    (linkedStatus, linkedStdout, _) <- readProcessWithExitCode linked [] ""
    assertEqual "linked executable exit status" ExitSuccess linkedStatus
    assertEqual "linked executable stdout" "55\n42\n" linkedStdout

-- | An ELF link uses LLD when @ld.lld@ is on the path. A linker that the
-- @ld-options@ of the executable select has priority. LLD writes its name
-- into the executable, and GNU ld does not. The second build changes only
-- the options, so it also shows that the link does not keep the executable of
-- the other linker.
test_buildLinker :: IO SeedStore -> Assertion
test_buildLinker getStore
  | System.Info.os == "darwin" = pure ()
  | otherwise =
      withBuildPackageSandbox getStore "aihc-build-linker" $ \sandbox buildRoot options -> do
        let source = sandboxRoot sandbox </> "package"
            hello = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin" </> "hello"
            linkedByLld extra = do
              writeFile
                (source </> "hello.cabal")
                ( unlines
                    ( [ "cabal-version: 3.0",
                        "name: hello",
                        "version: 0.1.0.0",
                        "build-type: Simple",
                        "executable hello",
                        "  main-is: Hello.hs",
                        "  build-depends: base",
                        "  default-language: Haskell2010"
                      ]
                        <> extra
                    )
                )
              _ <- build options {buildInput = source}
              output <- readProcess hello [] ""
              assertEqual "the output of the executable" "hello\n" output
              BS.isInfixOf "Linker: LLD" <$> BS.readFile hello
        createDirectoryIfMissing True source
        writeFile (source </> "Hello.hs") "module Main (main) where\n\nmain :: IO ()\nmain = putStrLn \"hello\"\n"
        available <- isJust <$> findExecutable "ld.lld"
        automatic <- linkedByLld []
        assertEqual "LLD links the executable when it is on the path" available automatic
        selected <- linkedByLld ["  ld-options: -fuse-ld=ld"]
        assertBool "the linker of the package links the executable" (not selected)

-- A package that names a C archive in @extra-libraries@ and
-- @extra-lib-dirs@ records the link arguments in its manifest, and an
-- executable that links the package links the archive, directly and
-- through a bundle. The fixture's Haskell calls a function that only the
-- archive defines, so the link fails without the arguments. The test
-- compiles the archive in a copy of the fixture, because a binary file
-- cannot be a fixture.
test_buildExtraLibraries :: IO SeedStore -> Assertion
test_buildExtraLibraries getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/extra-libraries"
  withSandbox getStore "aihc-build-extra-libraries" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        packageSource = root </> "package"
        libraryDirectory = packageSource </> "lib"
        buildRoot = root </> "build"
        targetRoot = buildRoot </> nativeTargetStoreDirectory buildHostTarget
        options =
          BuildOptions
            { buildInput = packageSource,
              buildSourceDirectories = [],
              buildPackageConstraints = [],
              buildTarget = buildHostTarget,
              buildStoreRoot = Just storeRoot,
              buildBuildRoot = Just buildRoot,
              buildWorkspace = Nothing,
              buildKeepCore = False,
              buildRemarks = False,
              buildKeepGrin = False,
              buildKeepLir = False,
              buildKeepNative = False,
              buildLint = False,
              buildCheckPrimBounds = False,
              buildProfileAllocations = False,
              buildTicky = False,
              buildCoverage = False,
              buildProfile = False,
              buildDebugSymbols = False,
              buildInfoTableMap = False,
              buildLto = False,
              buildOptimization = O0,
              buildObjectModel = EnumeratedObjects,
              buildNoLink = False,
              buildOnlyDependencies = False,
              buildNoPie = False,
              buildEngineImage = False,
              buildVerbose = False,
              buildPrintTimings = False,
              buildTimingReport = Nothing,
              buildOutput = Nothing,
              buildExecutables = [],
              buildPlanOptions = defaultPlanOptions
            }
    copyWritable fixtureRoot packageSource
    createDirectoryIfMissing True libraryDirectory
    (compiler, compilerArguments) <- backendCompiler buildHostTarget
    archiver <- backendArchiver buildHostTarget
    let archiveObject = root </> "answer.o"
    void (readProcess compiler (compilerArguments <> ["-c", packageSource </> "archive" </> "answer.c", "-o", archiveObject]) "")
    void (readProcess archiver ["rcs", libraryDirectory </> "libanswer.a", archiveObject] "")
    outputs <- build options
    assertEqual "built executables" [targetRoot </> "bin" </> "answer"] outputs
    (status, stdout, stderr) <- readProcessWithExitCode (targetRoot </> "bin" </> "answer") [] ""
    assertEqual "answer exit status" ExitSuccess status
    assertEqual "answer stdout" "42\n" stdout
    assertEqual "answer stderr" "" stderr
    let packageRoot = targetRoot </> "extra-libraries-0.1.0.0"
        expectedArguments = ["-L" <> libraryDirectory, "-lanswer"]
    manifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath packageRoot)
    assertEqual "the package manifest records its link arguments" (map T.pack expectedArguments) (packageManifestLinkArguments manifest)
    let bundles = root </> "bundles"
    bundleOutputs <- build options {buildNoLink = True, buildOutput = Just bundles}
    assertEqual "written bundles" [bundles </> "answer"] bundleOutputs
    bundle <- either assertFailure pure =<< readLinkBundle (linkBundleManifestPath (bundles </> "answer"))
    assertEqual "the bundle records the library arguments" (expectedArguments <> ["-lm", "-lpthread"]) (filter (\argument -> "-L" `isPrefixOf` argument || "-l" `isPrefixOf` argument) (linkBundleArguments bundle))
    let linked = root </> "linked" </> "answer"
    runLinkExe LinkExeOptions {linkExeBundle = bundles </> "answer", linkExeOutputFile = linked}
    (linkedStatus, linkedStdout, _) <- readProcessWithExitCode linked [] ""
    assertEqual "linked executable exit status" ExitSuccess linkedStatus
    assertEqual "linked executable stdout" "42\n" linkedStdout

-- | A package can link more than one macOS framework. Each framework
-- gets its own -framework argument in the link.
test_buildFrameworks :: IO SeedStore -> Assertion
test_buildFrameworks getStore
  | System.Info.os /= "darwin" = pure ()
  | otherwise =
      withBuildPackageSandbox getStore "aihc-build-frameworks" $ \_ buildRoot options -> do
        fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/build/frameworks"
        let binDirectory = buildRoot </> nativeTargetStoreDirectory (buildTarget options) </> "bin"
        outputs <- build options {buildInput = fixtureRoot}
        assertEqual "built executables" [binDirectory </> "clock"] outputs
        (status, stdout, stderr) <- readProcessWithExitCode (binDirectory </> "clock") [] ""
        assertEqual "clock exit status" ExitSuccess status
        assertEqual "clock stdout" "True\n" stdout
        assertEqual "clock stderr" "" stderr

-- | The store key of a package includes what pkg-config gives for its
-- @pkgconfig-depends@. The first install runs when pkg-config does not know
-- the library, so the store entry records no link arguments. The second
-- install runs when pkg-config gives the flags. It must not use the store
-- entry of the first install, because then an executable does not link.
test_installPkgConfigFlags :: IO SeedStore -> Assertion
test_installPkgConfigFlags getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/pkgconfig-depends"
  withSandbox getStore "aihc-install-pkgconfig-depends" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let root = sandboxRoot sandbox
        toolDirectory = root </> "tools"
        flagsFile = toolDirectory </> "answer.libs"
        libraryDirectory = root </> "lib"
        options =
          (InstallOptions fixtureRoot (Just store) (Just (root </> "build")) False False False False False False False False O0 False True False False False Nothing buildHostTarget Nothing defaultPlanOptions)
            { installImmutable = True
            }
    createDirectoryIfMissing True toolDirectory
    -- A pkg-config that knows the library only when the flags file exists.
    let tool = toolDirectory </> "pkg-config"
    writeFile
      tool
      ( unlines
          [ "#!/bin/sh",
            "if [ ! -f '" <> flagsFile <> "' ]; then echo 'Package answer was not found' >&2; exit 1; fi",
            "if [ \"$1\" = --libs ]; then cat '" <> flagsFile <> "'; else echo; fi"
          ]
      )
    setPermissions tool (setOwnerExecutable True (setOwnerReadable True emptyPermissions))
    path <- fromMaybe "" <$> lookupEnv "PATH"
    withEnvironment [("PATH", toolDirectory <> ":" <> path)] $ do
      first <- install options
      firstManifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath (installStorePath first))
      assertEqual "no link arguments without pkg-config" [] (packageManifestLinkArguments firstManifest)
      writeFile flagsFile ("-L" <> libraryDirectory <> " -lanswer\n")
      second <- install options
      secondManifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath (installStorePath second))
      assertEqual "the link arguments from pkg-config" (map T.pack ["-L" <> libraryDirectory, "-lanswer"]) (packageManifestLinkArguments secondManifest)

-- | The @--keep-*@ flags of @build@ keep the output of each phase beside
-- the object of the module. They name the modules of the executable alone:
-- the installed packages are built as @install@ builds them, so a store
-- entry that holds none of these outputs still serves the build.
test_buildModuleKeepIntermediates :: IO SeedStore -> Assertion
test_buildModuleKeepIntermediates getStore =
  withBuildModuleSandbox getStore "aihc-build-keep" $ \sandbox _fixtureRoot _storeRoot options -> do
    let root = sandboxRoot sandbox
        target = buildTarget options
        keepOptions =
          options
            { buildKeepCore = True,
              buildRemarks = False,
              buildKeepGrin = True,
              buildKeepLir = True,
              buildKeepNative = True
            }
        moduleRoot = root </> ".aihc-target" </> nativeTargetStoreDirectory target </> "Main"
    void (build keepOptions)
    assertCoreFile (moduleRoot </> "core.fc")
    forM_ ["plain.grin", "cps.grin", "gc.grin"] $ \name -> assertFileExists (moduleRoot </> name)
    -- The object backends of the host write the object themselves, so the
    -- Lir text is also the native source there.
    assertFileExists (moduleRoot </> "Main.o" <> ".lir")
    assertFileExists (moduleRoot </> "Main.o" <> nativeArtifactExtension target)
    -- A build without the flags leaves no kept output behind.
    let plainRoot = root </> "plain"
    void (build options {buildBuildRoot = Just plainRoot})
    let plainModuleRoot = plainRoot </> nativeTargetStoreDirectory target </> "Main"
    assertFileExists (plainModuleRoot </> "Main.o")
    forM_ ["core.fc", "plain.grin", "cps.grin", "gc.grin", "Main.o.lir"] $ \name ->
      assertFileDoesNotExist (plainModuleRoot </> name)

findFixtureRoot :: FilePath -> IO FilePath
findFixtureRoot fixture = do
  configuredRoot <- lookupEnv "AIHC_TEST_ROOT"
  case configuredRoot of
    Just root -> validate (root </> fixture)
    Nothing -> getCurrentDirectory >>= findUp
  where
    validate candidate = do
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else assertFailure ("could not find fixture " <> candidate)
    findUp directory = do
      let candidate = directory </> fixture
      exists <- doesDirectoryExist candidate
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          if parent == directory
            then assertFailure ("could not find fixture " <> fixture)
            else findUp parent

assertCoreFile :: FilePath -> Assertion
assertCoreFile = void . readCoreFile

-- | The System FC a kept @core@ file holds, which must decode.
readCoreFile :: FilePath -> IO Fc.Program
readCoreFile path = do
  assertFileExists path
  loaded <- Fc.readProgramFile path
  case loaded of
    Left message -> assertFailure ("invalid Core file " <> T.unpack message)
    Right program -> pure program

-- The first install writes the warning of the unit to its warning file.
-- Each subsequent install changes only the warning flags. It must reuse the
-- module, and the report must apply the new flags to the stored warning.
test_installStoredWarnings :: IO SeedStore -> Assertion
test_installStoredWarnings getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/type-warning"
  withSandbox getStore "aihc-install-stored-warnings" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let options = InstallOptions fixtureRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False True False False False Nothing buildHostTarget Nothing defaultPlanOptions
        run settings = do
          (path, handle) <- openTempFile (sandboxRoot sandbox) "progress.txt"
          outcome <- try (withProgress handle (\reporter -> installWithConfig reporter options (\config -> config {compileWarningOptions = WarningOptions settings})))
          hClose handle
          output <- readFile path
          pure (outcome :: Either IOException InstallResult, output)
        shown = "src/Demo.hs:10:"
        warning = ": warning: [-Wderiving-defaults] "
        reused label outcome =
          case outcome of
            Right result -> do
              assertEqual (label <> ": written modules") [] (installWrittenModules result)
              assertEqual (label <> ": reused modules") ["Demo", "Quiet"] (sort (installReusedModules result))
            Left err -> assertFailure (label <> ": unexpected error: " <> show err)
    (first, firstOutput) <- run []
    case first of
      Right result -> assertEqual "first install: written modules" ["Demo", "Quiet"] (sort (installWrittenModules result))
      Left err -> assertFailure ("first install: unexpected error: " <> show err)
    assertBool ("first install shows the warning:\n" <> firstOutput) (shown `isInfixOf` firstOutput && warning `isInfixOf` firstOutput)
    assertBool ("first install shows the parser warning:\n" <> firstOutput) ("src/Demo.hs:16:15: warning: [-Woperator-whitespace-ext-conflict] " `isInfixOf` firstOutput)
    -- The pragma of the module hides one warning. It cannot show the other
    -- one, because the command line does not show it.
    assertBool ("the OPTIONS_GHC pragma hides the warning of its module:\n" <> firstOutput) (not ("src/Quiet.hs:" `isInfixOf` firstOutput))
    (hidden, hiddenOutput) <- run [WarningDisable "deriving-defaults"]
    reused "hidden warning" hidden
    assertBool ("-Wno-deriving-defaults hides the warning:\n" <> hiddenOutput) (not (warning `isInfixOf` hiddenOutput))
    let resolverWarning = "src/Demo.hs:21:5: warning: [-Wunused-local-binds] "
    assertBool ("the default flags hide the resolver warning:\n" <> firstOutput) (not (resolverWarning `isInfixOf` firstOutput))
    (unused, unusedOutput) <- run [WarningEnable "unused-binds"]
    reused "resolver warning" unused
    assertBool ("-Wunused-binds shows the stored resolver warning:\n" <> unusedOutput) (resolverWarning `isInfixOf` unusedOutput)
    (fatal, _) <- run [WarningErrorAll]
    case fatal of
      Left err -> assertBool ("-Werror names the flag: " <> show err) (": error: [-Wderiving-defaults, -Werror=deriving-defaults] " `isInfixOf` show err)
      Right _ -> assertFailure "-Werror accepted a package with a warning"
    (again, againOutput) <- run []
    reused "stored warning" again
    assertBool ("a reused module shows its stored warning:\n" <> againOutput) (warning `isInfixOf` againOutput)
    assertBool ("a reused module shows its stored parser warning:\n" <> againOutput) (": warning: [-Woperator-whitespace-ext-conflict] " `isInfixOf` againOutput)
    assertBool ("a reused module keeps its hidden warning:\n" <> againOutput) (not ("src/Quiet.hs:" `isInfixOf` againOutput))

-- | The module @User@ imports @Real@ with a SOURCE pragma, and @Real@
-- imports @User@. Thus, the unit of @User@ ends before the exports of @Real@
-- are known. The report compares the two modules at the end of the package.
-- A change of @Real@ alone does not compile @User@ again, and the report
-- must use the new exports of @Real@.
test_installRequiredBootFile :: IO SeedStore -> Assertion
test_installRequiredBootFile getStore =
  withSandbox getStore "aihc-install-required-boot-file" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False True False False False Nothing target Nothing defaultPlanOptions
        run = do
          (path, handle) <- openTempFile (sandboxRoot sandbox) "progress.txt"
          result <- withProgress handle (\reporter -> installWithConfig reporter options id)
          hClose handle
          output <- readFile path
          pure (sort (installWrittenModules result), output)
        writeReal extra = writeFile (sourceDir </> "Real.hs") (unlines (["module Real where", "import User", "infixr 6 <+>", "(<+>) :: a -> a -> a", "x <+> _ = second Text x"] <> extra))
        nameWarning = "src/User.hs:4:11: warning: [-Wrequired-boot-file] "
        fixityWarning = "src/Real.hs-boot:2:2: warning: [-Wrequired-boot-file] "
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Real User",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeReal ["data Doc = Doc"]
    writeFile (sourceDir </> "Real.hs-boot") (unlines ["module Real where", "(<+>) :: a -> a -> a"])
    writeFile (sourceDir </> "User.hs") (unlines ["module User where", "import {-# SOURCE #-} Real", "data Doc = Text", "second :: Doc -> b -> b", "second _ y = y <+> y"])
    (first, firstOutput) <- run
    assertEqual "the first install compiles each module" ["Real", "User"] first
    assertBool ("the first install shows the warning for the name:\n" <> firstOutput) (nameWarning `isInfixOf` firstOutput)
    assertBool ("the first install shows the warning for the fixity:\n" <> firstOutput) (fixityWarning `isInfixOf` firstOutput)
    writeReal []
    (second, secondOutput) <- run
    assertEqual "the second install compiles only the changed module" ["Real"] second
    assertBool ("the second install uses the new exports:\n" <> secondOutput) (not (nameWarning `isInfixOf` secondOutput))
    assertBool ("the second install still shows the warning for the fixity:\n" <> secondOutput) (fixityWarning `isInfixOf` secondOutput)

-- A Hackage release that depends on a local package cannot go into the
-- store, because the local package changes. It builds in place under the
-- build root, as Cabal builds it. The test suite of bytestring is an
-- example: it needs binary, and binary depends on the local bytestring.
-- Here the root demo takes the part of the Hackage release, and its sibling
-- dep is the local package.
test_installHackageAboveLocal :: IO SeedStore -> Assertion
test_installHackageAboveLocal getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/local-dependencies"
  withSandbox getStore "aihc-install-hackage-above-local" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let buildRoot = sandboxRoot sandbox </> "build"
        options = InstallOptions (fixtureRoot </> "demo") (Just storeRoot) (Just buildRoot) False False False False False False False False O0 False False False False False Nothing buildHostTarget Nothing defaultPlanOptions
        reporter = quietProgress SystemIO.stdout
    plan <- planInstall reporter options
    result <- installPlanned reporter options id plan {planOrigin = PlanHackage}
    assertBool ("the release builds under the build root: " <> installStorePath result) ((buildRoot <> "/") `isPrefixOf` installStorePath result)

-- | The store has @upper@, but not @lower@, which is below @upper@. The
-- remote build cache can give such a store. The install takes @upper@ from
-- the store and compiles @lower@ and @root@. The module of @root@ imports
-- only @upper@, but the type of its value is in @lower@. Thus the type check
-- of @root@ must wait for @lower@. Before, it did not wait, and the install
-- stopped because @lower@ had no type facts. The three modules of @lower@
-- compile one after the other, so the check of @root@ was always first.
test_installBelowStorePackage :: IO SeedStore -> Assertion
test_installBelowStorePackage getStore =
  withSandbox getStore "aihc-install-below-store-package" $ \sandbox -> do
    store <- sandboxStore sandbox "store"
    let workspace = sandboxRoot sandbox </> "workspace"
        targetStore = store </> nativeTargetStoreDirectory buildHostTarget
        writePackage name dependencies modules = do
          let directory = workspace </> name
          createDirectoryIfMissing True directory
          writeFile
            (directory </> (name <> ".cabal"))
            ( unlines
                [ "cabal-version: 3.0",
                  "name: " <> name,
                  "version: 1.0.0",
                  "build-type: Simple",
                  "library",
                  "  exposed-modules: " <> unwords (map fst modules),
                  "  hs-source-dirs: .",
                  "  build-depends: base" <> concatMap (", " <>) dependencies,
                  "  default-language: Haskell2010"
                ]
            )
          forM_ modules $ \(moduleName, body) ->
            writeFile (directory </> (moduleName <> ".hs")) (unlines (("module " <> moduleName <> " where") : body))
        options =
          (InstallOptions (workspace </> "root") (Just store) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing buildHostTarget Nothing defaultPlanOptions)
            { installImmutable = True,
              installWorkspace = Just workspace
            }
        removeEntry name = do
          entries <- filter ((name <> "-1.0.0-") `isPrefixOf`) <$> listDirectory targetStore
          assertEqual ("store entries of " <> name) 1 (length entries)
          forM_ entries (removeDirectoryRecursive . (targetStore </>))
    writePackage
      "lower"
      []
      [ ("First", ["newtype First = First Int deriving (Show)"]),
        ("Second", ["import First", "newtype Second = Second First deriving (Show)"]),
        ("Third", ["import Second", "newtype Third = Third Second deriving (Show)"])
      ]
    writePackage "upper" ["lower"] [("Upper", ["import First", "import Second", "import Third", "upper :: Third", "upper = Third (Second (First 7))"])]
    writePackage "root" ["upper"] [("Root", ["import Upper", "root :: String", "root = show upper"])]
    void (install options)
    mapM_ removeEntry ["lower", "root"]
    void (install options)

test_installArchSourceDirs :: IO SeedStore -> Assertion
test_installArchSourceDirs getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/arch-source-dirs"
  targets <- installTestTargets
  withSandbox getStore "aihc-install-arch-source-dirs" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    forM_ targets $ \target -> do
      result <- install (InstallOptions fixtureRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False True False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
      core <- T.unpack . Fc.renderProgram <$> readCoreFile (installStorePath result </> "Payload" </> "core.fc")
      let expected = archSourceDirPayload target
          unexpected = if expected == "32#" then "64#" else "32#"
      assertBool
        ("Core for " <> show target <> " contains " <> expected)
        (expected `isInfixOf` core)
      assertBool
        ("Core for " <> show target <> " does not contain " <> unexpected)
        (not (unexpected `isInfixOf` core))

archSourceDirPayload :: NativeTarget -> String
archSourceDirPayload target =
  case target of
    Wasm32Wasip3 -> "32#"
    _ -> "64#"

-- A file that guards code on @MIN_VERSION_base@ must see the version of
-- the aihc-base it is compiled against, not an unconditional yes. The wrong
-- branch here is not Haskell, so the install only succeeds when the macro
-- compares honestly.
test_installMinVersionMacros :: IO SeedStore -> Assertion
test_installMinVersionMacros getStore =
  withSandbox getStore "aihc-install-min-version-macros" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        baseVersion = maybe [] bootLibraryVersion (lookupBootLibrary "base" emulatedGhc)
        (major, minor) = case baseVersion of
          a : b : _ -> (a, b)
          _ -> error "the emulated release has no base version"
        guardOn a b = "MIN_VERSION_base(" <> show a <> "," <> show b <> ",0)"
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "  default-extensions: CPP"
          ]
      )
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo (current) where",
            "#if " <> guardOn major minor <> " && !" <> guardOn major (minor + 1) <> " && !MIN_VERSION_GLASGOW_HASKELL(99,0,0,0)",
            "current = ()",
            "#else",
            "this is not haskell (",
            "#endif"
          ]
      )
    target <- hostBackendTarget
    result <- install (InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
    assertEqual "written modules" ["Demo"] (installWrittenModules result)

-- A module that includes an RTS header by its own name resolves it out of
-- the compiler's include directory. @unix@ does exactly this: the module
-- @System.Posix.Signals.hsc@ generates carries an @#include "rts/Signals.h"@
-- and then names the action codes that header defines, so the include has to
-- resolve through the subdirectory and the macros have to reach the Haskell
-- that follows.
test_installRtsHeaderInclude :: IO SeedStore -> Assertion
test_installRtsHeaderInclude getStore =
  withSandbox getStore "aihc-install-rts-header-include" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "  default-extensions: CPP"
          ]
      )
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo (defaultAction) where",
            "#include \"rts/Signals.h\"",
            "defaultAction :: Int",
            "defaultAction = STG_SIG_DFL"
          ]
      )
    target <- hostBackendTarget
    result <- install (InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
    assertEqual "written modules" ["Demo"] (installWrittenModules result)

-- | A change of only a header compiles the C source that includes it again.
-- Before, the key of the archive had only the C sources, so the archive of
-- a local package kept the old code.
test_installCSourceHeader :: IO SeedStore -> Assertion
test_installCSourceHeader getStore =
  withSandbox getStore "aihc-install-c-source-header" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        cbits = sourceRoot </> "cbits"
    createDirectoryIfMissing True (sourceRoot </> "src")
    createDirectoryIfMissing True cbits
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  c-sources: cbits/value.c",
            "  build-depends: base",
            "  default-language: Haskell2010"
          ]
      )
    writeFile (sourceRoot </> "src" </> "Demo.hs") "module Demo where\n"
    writeFile (cbits </> "value.c") "#include \"value.h\"\nint demo_value(void) { return DEMO_VALUE; }\n"
    target <- hostBackendTarget
    let archiveWith value = do
          writeFile (cbits </> "value.h") ("#define DEMO_VALUE " <> show (value :: Int) <> "\n")
          result <- install (InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
          BS.readFile (installStorePath result </> "lib" </> "libdemo.a")
    old <- archiveWith 1
    new <- archiveWith 2
    assertBool "the archive has the new value" (old /= new)

-- | GHC gives @ghcversion.h@ to the compile of each C source, so C code
-- sees @__GLASGOW_HASKELL__@. @old-time@ puts all of @cbits/timeUtils.c@
-- in a condition on this macro, and its Haskell imports the functions of
-- the file.
test_installCSourceGhcVersion :: IO SeedStore -> Assertion
test_installCSourceGhcVersion getStore =
  withSandbox getStore "aihc-install-c-source-ghc-version" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
    createDirectoryIfMissing True (sourceRoot </> "src")
    createDirectoryIfMissing True (sourceRoot </> "cbits")
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  c-sources: cbits/version.c",
            "  build-depends: base",
            "  default-language: Haskell2010"
          ]
      )
    writeFile (sourceRoot </> "src" </> "Demo.hs") "module Demo where\n"
    writeFile
      (sourceRoot </> "cbits" </> "version.c")
      ( unlines
          [ "#if !defined(__GLASGOW_HASKELL__) || !MIN_VERSION_GLASGOW_HASKELL(9,0,0,0)",
            "#error \"the C source does not see the GHC version\"",
            "#endif",
            "int demo_ghc_version(void) { return __GLASGOW_HASKELL__; }"
          ]
      )
    target <- hostBackendTarget
    result <- install (InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
    assertEqual "written modules" ["Demo"] (installWrittenModules result)

-- | The runtime is an installed package that aihc-prim depends on, so the
-- seed of aihc-prim brings it along for every target. Its C sources and
-- Lir units are compiled into its @cbits@ directory, which a link takes
-- object by object, and a Lir unit of constants alone produces no object.
test_installRuntimePackage :: IO SeedStore -> Assertion
test_installRuntimePackage getStore = do
  targets <- installTestTargets
  withSandbox getStore "aihc-rts-install" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    forM_ targets $ \target -> do
      rtsPackage <- seededPackagePath storeRoot target "aihc-rts"
      manifest <- either assertFailure pure =<< readPackageManifest (packageManifestPath rtsPackage)
      assertEqual "the runtime has no modules" [] (packageManifestModules manifest)
      assertFileExists (rtsPackage </> "lib" </> "libaihc-rts.a")
      let cbits = rtsPackage </> "cbits"
          hostObject = case target of
            Wasm32Wasip3 -> "native_aihc_host_wasip3.o"
            _ -> "native_aihc_host_posix.o"
      forM_ ["native_aihc_runtime.o", "native_aihc_gc.o", "native_aihc_heap_regions.o", hostObject, "native_rts.o"] $ \object ->
        assertFileExists (cbits </> object)
      -- The Lir units are one object: rts.lir includes them, and only it is
      -- named by x-aihc-lir-sources.
      forM_ ["native_aihc_constants.o", "native_aihc_helpers.o", "native_aihc_array.o"] $ \object ->
        assertFileDoesNotExist (cbits </> object)
      case target of
        Wasm32Wasip3 -> do
          assertFileExists (cbits </> "wasm_aihc_wasip3.o")
          assertFileExists (cbits </> "wasm_generated_command.o")
        _ -> assertFileDoesNotExist (cbits </> "wasm_aihc_wasip3.o")

-- | Each heap object of a @--profile@ build has an era word, and the
-- runtime of such a build reserves the space for it. A program with the
-- code of a profile build and a runtime without era words never completes
-- a heap check. Thus a profile build must not use the store entry of the
-- runtime that the seed installed without the flag.
test_installProfileRuntimeEntry :: IO SeedStore -> Assertion
test_installProfileRuntimeEntry getStore = do
  target <- hostBackendTarget
  rtsRoot <- findCoreLibraryRoot "aihc-rts"
  withSandbox getStore "aihc-rts-profile" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    plainEntry <- seededPackagePath storeRoot target "aihc-rts"
    result <-
      installWithConfig
        (quietProgress SystemIO.stdout)
        (InstallOptions rtsRoot (Just storeRoot) Nothing True False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions)
        (\config -> config {compileProfile = True})
    assertBool
      ("the profile build uses the store entry " <> plainEntry)
      (installStorePath result /= plainEntry)

-- A @capi@ import that names @Rts.h@ compiles its wrapper against the
-- compiler's copy of the header. @unix@ imports @stopTimer@ this way before it
-- forks, and @process@ calls the same entry points from its @c-sources@.
-- The package depends on base, so this installs for the target that the
-- seeded aihc-base is built for. The C compile of that target is the host's
-- own.
test_installRtsCapi :: IO SeedStore -> Assertion
test_installRtsCapi getStore =
  withSandbox getStore "aihc-install-rts-capi" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010",
            "  default-extensions: CApiFFI, MagicHash"
          ]
      )
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo (disableTimers, boundThreads) where",
            "import GHC.Prim (Int32#)",
            "data Int32 = I32# Int32#",
            "foreign import capi unsafe \"Rts.h stopTimer\" disableTimers :: IO ()",
            "foreign import capi unsafe \"Rts.h rtsSupportsBoundThreads\" boundThreads :: Int32"
          ]
      )
    result <- install (InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing buildHostTarget Nothing defaultPlanOptions)
    let stubSource = installStorePath result </> "Demo" </> "Demo.capi.c"
    stub <- readFile stubSource
    assertBool "the wrapper includes Rts.h" ("#include \"Rts.h\"" `isInfixOf` stub)
    symbols <- readProcess "nm" [installStorePath result </> "lib" </> "libdemo.a"] ""
    assertBool "the archive defines the timer wrapper" ("aihc_capi_demo_m0_d1_d0_d0_Demo_disableTimers" `isInfixOf` symbols)

-- Every standin under core-libs claims the version of the boot library it
-- replaces, and the emulated release is the single source of that version.
test_coreLibsMatchRelease :: Assertion
test_coreLibsMatchRelease =
  forM_ coreProviders $ \provider -> do
    sourcePath <- coreProviderSourcePath provider
    cabalFiles <- filter ((== ".cabal") . takeExtension) <$> listDirectory sourcePath
    cabalFile <- case cabalFiles of
      [file] -> pure (sourcePath </> file)
      _ -> assertFailure ("expected one .cabal file under " <> sourcePath)
    contents <- readFile cabalFile
    let declared = [dropWhile isSpace rest | line <- lines contents, Just rest <- [stripPrefix "version:" line]]
    assertEqual (coreProviderName provider <> " version") [coreProviderVersion provider] declared

-- | A dependency file is one make rule, so a name in it may be split across
-- lines and may hold escaped spaces, colons and dollars.
test_parseDependencyFile :: Assertion
test_parseDependencyFile = do
  assertEqual
    "a rule over several lines"
    ["stub.c", "/usr/include/stdio.h", "/usr/include/stdlib.h"]
    ( parseDependencyFile
        (unlines ["stub.o: stub.c \\", "  /usr/include/stdio.h \\", "  /usr/include/stdlib.h"])
    )
  assertEqual
    "escaped separators inside names"
    ["a b.h", "c:d.h", "e$f.h"]
    (parseDependencyFile "stub.o: a\\ b.h c\\:d.h e$$f.h\n")
  assertEqual "a rule with no prerequisites" [] (parseDependencyFile "stub.o:\n")
  assertEqual "text that is no rule at all" [] (parseDependencyFile "")

-- | A @capi@ import reaches its entity through the C API of a header, so the
-- compiler writes a C wrapper for it. The finish of the package compiles the
-- wrappers of all its modules to one object and archives that object with
-- the module objects.  The entities here have no symbol of their own at
-- all: one is a macro and the other a @static inline@ function.
--
-- The headers a wrapper included are recorded, so editing one compiles the
-- wrappers again even though no Haskell source changed.  The module object
-- does not read the header, so the module does not compile again.
--
-- This installs for the LLVM target rather than a named one.  A wrapper
-- includes headers, and a host has only the headers of its own platform
-- unless it was given a cross SDK, which this check is not; the LLVM target
-- compiles C for whatever host runs the test.
test_installCapi :: IO SeedStore -> Assertion
test_installCapi getStore =
  withSandbox getStore "aihc-install-capi" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        includeDir = sourceRoot </> "include"
        header = includeDir </> "demo_capi.h"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing Llvm Nothing defaultPlanOptions
    createDirectoryIfMissing True sourceDir
    createDirectoryIfMissing True includeDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  include-dirs: include",
            "  default-language: Haskell2010",
            "  default-extensions: CApiFFI, MagicHash"
          ]
      )
    let headerText answer =
          unlines
            [ -- A package header can include the configuration headers of
              -- the compiler.  The compile of a wrapper thus searches the
              -- include directory of the runtime.  A C source of the package
              -- searches the same directory.
              "#include <ghcautoconf.h>",
              "#if !defined(SIZEOF_VOID_P)",
              "#error ghcautoconf.h must define the word size",
              "#endif",
              "#define DEMO_ANSWER " <> show (answer :: Int),
              "static inline int demo_double(int value) { return value * 2; }"
            ]
    writeFile header (headerText 42)
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo where",
            "import GHC.Prim (Addr#, Int32#)",
            "data Int32 = I32# Int32#",
            "foreign import capi unsafe \"demo_capi.h value DEMO_ANSWER\" answer :: Int32",
            "foreign import capi unsafe \"demo_capi.h demo_double\" double :: Int32 -> Int32",
            -- An address import names a symbol the linker resolves, so it
            -- goes through no wrapper, which is what GHC does for capi \"&x\".
            "foreign import capi unsafe \"demo_capi.h &demo_data\" demoData :: Addr#"
          ]
      )
    first <- install options
    let packageRoot = installStorePath first
        stubSource = packageRoot </> "Demo" </> "Demo.capi.c"
    assertFileExists stubSource
    stub <- readFile stubSource
    assertBool "the wrapper includes the header of its entity" ("#include \"demo_capi.h\"" `isInfixOf` stub)
    assertBool "the value wrapper reads the macro" ("return DEMO_ANSWER;" `isInfixOf` stub)
    assertBool "the call wrapper calls the inline function" ("demo_double(a1)" `isInfixOf` stub)
    assertBool "the address import goes through no wrapper" (not ("demo_data" `isInfixOf` stub))
    assertEqual "one wrapper for each import that needs one" 2 (length (filter ("aihc_capi_" `isPrefixOf`) (words stub)))
    let archivePath = packageRoot </> "lib" </> "libdemo.a"
    members <- filter (not . ("__.SYMDEF" `isPrefixOf`)) . lines <$> readProcess "ar" ["-t", archivePath] ""
    assertEqual "archive members" ["Demo.o", "wrappers.capi.o"] (sort members)
    symbols <- readProcess "nm" [archivePath] ""
    -- The wrapper name carries the package, the module and the Haskell name
    -- of the import, so that nothing else linked in can spell the same symbol.
    assertBool "the archive defines the value wrapper" ("aihc_capi_demo_m0_d1_d0_d0_Demo_answer" `isInfixOf` symbols)
    assertBool "the archive defines the call wrapper" ("aihc_capi_demo_m0_d1_d0_d0_Demo_double" `isInfixOf` symbols)
    unchanged <- install options
    assertEqual "an unchanged package rebuilds nothing" [] (installWrittenModules unchanged)
    let wrapperObject = packageRoot </> "capi-wrappers" </> "wrappers.capi.o"
    before <- BS.readFile wrapperObject
    archiveBefore <- BS.readFile archivePath
    -- The Haskell source is untouched, so only the recorded headers can tell
    -- the build that the wrapper is out of date.
    writeFile header (headerText 43)
    changed <- install options
    assertEqual "a changed header compiles no module" [] (installWrittenModules changed)
    after <- BS.readFile wrapperObject
    assertBool "a changed header compiles the wrappers again" (before /= after)
    archiveAfter <- BS.readFile archivePath
    assertBool "a changed wrapper object makes the archive again" (archiveBefore /= archiveAfter)
    rebuilt <- readFile stubSource
    assertBool "the wrapper still reads the macro" ("return DEMO_ANSWER;" `isInfixOf` rebuilt)
    settled <- install options
    assertEqual "the rebuilt package is reusable again" [] (installWrittenModules settled)

-- | A module with a type warning, and no error, is complete. An install
-- that finds the module with no change does not compile it again. The
-- splice package of a package compiles its copied modules in each splice
-- run, so a module that compiles again there costs much time.
test_installReusesWarningModule :: IO SeedStore -> Assertion
test_installReusesWarningModule getStore =
  withSandbox getStore "aihc-install-warning-reuse" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010"
          ]
      )
    -- The UNPACK pragma has no effect on a field with a sum type. The
    -- type checker gives a warning for it.
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo where",
            "data Choice = Left | Right",
            "data Box = Box {-# UNPACK #-} !Choice"
          ]
      )
    first <- install options
    assertEqual "the first install compiles the module" ["Demo"] (installWrittenModules first)
    second <- install options
    assertEqual "the second install compiles nothing" [] (installWrittenModules second)

-- | At @-O0@, a change to a body only does not change what an importer
-- reads. Thus the install compiles only the changed module. The body
-- change uses more uniques in the type checker, and the body is small
-- enough for an optimizer interface. A change to the type of the value
-- changes what the importers read, so they compile again.
test_installReusesImportersOfBodyChange :: IO SeedStore -> Assertion
test_installReusesImportersOfBodyChange getStore =
  withSandbox getStore "aihc-install-body-change" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions
        writeA body = writeFile (sourceDir </> "A.hs") (unlines ("module A where" : body))
        written label expected = do
          result <- install options
          assertEqual label expected (sort (installWrittenModules result))
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A B C",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeA ["value :: a -> a", "value x = x"]
    writeFile (sourceDir </> "B.hs") (unlines ["module B where", "import A", "result x = value x"])
    writeFile (sourceDir </> "C.hs") (unlines ["module C where", "import B", "final x = result x"])
    written "the first install compiles each module" ["A", "B", "C"]
    writeA ["value :: a -> a", "value x = let y = x; z = y in z"]
    written "a body change compiles only its module" ["A"]
    writeA ["value :: a -> b -> a", "value x _ = x"]
    written "a type change compiles the importers" ["A", "B", "C"]

-- | The warnings of an importer depend on the @COMPLETE@ pragmas of the
-- modules below it, also when it gets the pattern synonyms through a
-- re-export. Thus a change of a pragma compiles the importers again.
test_installCompletePragma :: IO SeedStore -> Assertion
test_installCompletePragma getStore =
  withSandbox getStore "aihc-install-complete-pragma" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing target Nothing defaultPlanOptions
        writeA pragmas = writeFile (sourceDir </> "A.hs") (unlines (["module A where", "data T = L | R", "pattern P :: T", "pattern P = L"] <> pragmas))
        written label expected = do
          result <- install options
          assertEqual label expected (sort (installWrittenModules result))
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A B C",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude PatternSynonyms"
          ]
      )
    writeA ["{-# COMPLETE P, R #-}"]
    writeFile (sourceDir </> "B.hs") (unlines ["module B (T (..), pattern P) where", "import A"])
    writeFile (sourceDir </> "C.hs") (unlines ["module C where", "import B", "swap :: T -> T", "swap P = R", "swap R = L"])
    written "the first install compiles each module" ["A", "B", "C"]
    writeA []
    written "a change of the pragma compiles the importers" ["A", "B", "C"]

-- | At @-O1@, an importer can hold a copy of a body of the module that it
-- imports. Thus a change to that body compiles the importer again, although
-- the types stay the same. Before, the install examined the optimizer
-- interface of the changed module before the desugar of that module wrote
-- the new one. The install then kept the importer with the old body, and
-- the program gave a wrong result. The changed module has many
-- declarations, so that its desugar ends after the type check of the
-- importer.
--
-- The last installs use a build cache that has the importer only with the
-- first body. Before, that entry also put the old optimizer interface in
-- the place of the new one, and the install accepted the importer.
test_installCompilesImportersOfInlinedBody :: IO SeedStore -> Assertion
test_installCompilesImportersOfInlinedBody getStore =
  withSandbox getStore "aihc-install-inlined-body-change" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O1 False False False False False Nothing target Nothing defaultPlanOptions
        writeA body =
          writeFile
            (sourceDir </> "A.hs")
            ( unlines
                ( ["module A where", "data Choice = One | Two | Three", "pick :: a -> a -> a", body]
                    <> concat
                      [ [name <> " :: Choice -> Choice -> Choice", name <> " One y = y", name <> " Two One = Three", name <> " x _ = x"]
                      | index <- [1 .. 100 :: Int],
                        let name = "step" <> show index
                      ]
                )
            )
        cacheSettings =
          CacheSettings
            { settingsRoot = Just (sandboxRoot sandbox </> "cas"),
              settingsMaxSize = 1024 * 1024 * 1024,
              settingsGracePeriod = 3600,
              settingsRemote = Nothing,
              settingsRemotePublicUrl = Nothing,
              settingsRemoteWrite = False,
              settingsRemoteStorePackages = False
            }
        installCached name =
          installWithConfig
            (quietProgress SystemIO.stderr)
            options {installBuildRoot = Just (sandboxRoot sandbox </> name)}
            (\config -> config {compileCacheSettings = Just cacheSettings})
        importerObject name = BS.readFile (sandboxRoot sandbox </> name </> nativeTargetStoreDirectory target </> "demo-0.1.0.0" </> "B" </> "B.o")
        written label expected = do
          result <- install options
          assertEqual label expected (sort (installWrittenModules result))
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A B",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeA "pick x _ = x"
    writeFile (sourceDir </> "B.hs") (unlines ["module B where", "import A", "result :: a -> a -> a", "result x y = pick x y"])
    written "the first install compiles each module" ["A", "B"]
    writeA "pick _ y = y"
    written "a change to an inlined body compiles the importer" ["A", "B"]
    written "the next install compiles nothing" []
    writeA "pick x _ = x"
    _ <- installCached "first-build"
    writeA "pick _ y = y"
    _ <- installCached "second-build"
    old <- importerObject "first-build"
    new <- importerObject "second-build"
    assertBool "the importer has the new body, although the cache has it with the old body" (new /= old)
    inPlace <- importerObject "build"
    assertBool "the two builds of the new body give the same object" (new == inPlace)

-- | An importer compiles again only when a part of an optimizer interface
-- that it uses changes. The importer B uses only @used@ of the module A.
-- Before, each change to the interface compiled B, also a new line in A or
-- a new body of @other@.
--
-- The other edits change what the interface offers for @used@: a body, a
-- strict parameter, and a rule. Before some of these edits, the interface
-- offers nothing of that kind for @used@. Each of these edits must compile
-- B. After each edit, the object of B is the object of a new build. The
-- edits follow each other in one build root, and the last edit gives the
-- first source again.
--
-- With @--info-table-map@, an object has the locations of the bodies that
-- it copied, so a new line in A compiles B too.
test_installInterfaceParts :: IO SeedStore -> Assertion
test_installInterfaceParts getStore =
  withSandbox getStore "aihc-install-interface-parts" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O1 False False False False False Nothing target Nothing defaultPlanOptions
        installAt root locations name =
          installWithConfig
            (quietProgress SystemIO.stderr)
            options {installStoreRoot = Just root, installBuildRoot = Just (sandboxRoot sandbox </> name)}
            (\config -> config {compileInfoTableMap = locations})
        importerObject name = BS.readFile (sandboxRoot sandbox </> name </> nativeTargetStoreDirectory target </> "demo-0.1.0.0" </> "B" </> "B.o")
        writeA body = writeFile (sourceDir </> "A.hs") (unlines (["module A where", "data Choice = One | Two"] <> body))
        edit locations root (label, body, expected) = do
          writeA body
          result <- installAt storeRoot locations root
          assertEqual label expected (sort (installWrittenModules result))
        usedType = "used :: Choice -> Choice"
        otherType = "other :: Choice -> Choice"
        first = [usedType, "used x = x", otherType, "other One = Two", "other Two = One"]
        noInline = "{-# NOINLINE used #-}"
        strictUsed = ["used One = Two", "used Two = One"]
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A B",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeFile (sourceDir </> "B.hs") (unlines ["module B where", "import A", "result :: Choice -> Choice", "result x = used x"])
    mapM_
      (edit False "build")
      [ ("the first install compiles each module", first, ["A", "B"]),
        ("a new line compiles only its module", "-- A line." : first, ["A"]),
        ("a new body of an unused value compiles only its module", [usedType, "used x = x", otherType, "other One = One", "other Two = Two"], ["A"])
      ]
    -- The importer did not compile again, so its object must be the object
    -- of a new build of the present source.
    kept <- importerObject "build"
    -- The new build has its own store, because the build cache is in the store.
    newStore <- sandboxStore sandbox "store-clean"
    _ <- installAt newStore False "clean"
    new <- importerObject "clean"
    assertBool "the object that stays is the object of a new build" (kept == new)
    mapM_
      (edit False "build")
      [ ("the interface stops the offer of a body", [usedType, noInline, "used _ = Two"], ["A", "B"]),
        ("the interface offers a strict parameter", [usedType, noInline] <> strictUsed, ["A", "B"]),
        ("the interface offers a rule", [usedType, noInline] <> strictUsed <> ["{-# RULES \"used\" forall x. used x = One #-}"], ["A", "B"]),
        ("the interface offers a body", [usedType] <> strictUsed, ["A", "B"]),
        ("the first source compiles the importer", first, ["A", "B"])
      ]
    returned <- importerObject "build"
    assertBool "the first source gives the first object" (returned == kept)
    mapM_
      (edit True "locations")
      [ ("the first install with locations compiles each module", first, ["A", "B"]),
        ("a new line compiles the importer that has its locations", "-- A line." : first, ["A", "B"])
      ]

-- | A new comment does not change the code of a module, so the module keeps
-- its object. The test gives the object an old modification time, and a new
-- object does not have that time.
--
-- A build that stops can leave a new object below an old stamp. The test
-- writes different bytes to the object. Then the next build must make the
-- object again, although the code is the same.
test_installKeepsObject :: IO SeedStore -> Assertion
test_installKeepsObject getStore =
  withSandbox getStore "aihc-install-keeps-object" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        buildRoot = sandboxRoot sandbox </> "build"
        options = InstallOptions sourceRoot (Just storeRoot) (Just buildRoot) False False False False False False False False O1 False False False False False Nothing target Nothing defaultPlanOptions
        object = buildRoot </> nativeTargetStoreDirectory target </> "demo-0.1.0.0" </> "A" </> "A.o"
        oldTime = UTCTime (fromGregorian 2001 1 1) 0
        installA body = do
          writeFile (sourceRoot </> "A.hs") (unlines (["module A where", "data Choice = One | Two"] <> body))
          void (installWithConfig (quietProgress SystemIO.stderr) options id)
          BS.readFile object
        code = ["turn :: Choice -> Choice", "turn One = Two", "turn Two = One"]
    createDirectoryIfMissing True sourceRoot
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    first <- installA code
    setModificationTime object oldTime
    commented <- installA ("-- A comment." : code)
    keptTime <- getModificationTime object
    assertEqual "a new comment keeps the object" oldTime keptTime
    assertBool "the object has the same bytes" (commented == first)
    BS.writeFile object "the object of a build that stopped"
    repaired <- installA ("-- A different comment." : code)
    assertBool "an object that does not agree with its stamp is made again" (repaired == first)
    changed <- installA ["turn :: Choice -> Choice", "turn _ = Two"]
    assertBool "a new body gives a new object" (changed /= first)

-- | Two interfaces have the facts of one name of a third module: A and D
-- have bodies that call @pick@ of P. The importer B uses only the body of
-- D. When the body of A leaves its interface, the facts of @pick@ leave it
-- too, but B still has the same facts from D. Before, B compiled again.
--
-- The second edit makes @pick@ strict: the facts of each copy change, and
-- the importers must compile. The System FC of C stays the same, but C must
-- now calculate the argument of @pick@ before the call. After each edit,
-- the objects of B and C are the objects of a new build.
test_installInterfaceFacts :: IO SeedStore -> Assertion
test_installInterfaceFacts getStore =
  withSandbox getStore "aihc-install-interface-facts" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        options = InstallOptions sourceRoot (Just storeRoot) Nothing False False False False False False False False O1 False False False False False Nothing target Nothing defaultPlanOptions
        installAt root name = installWithConfig (quietProgress SystemIO.stderr) options {installStoreRoot = Just root, installBuildRoot = Just (sandboxRoot sandbox </> name)} id
        importerObjects name = mapM (\importer -> BS.readFile (sandboxRoot sandbox </> name </> nativeTargetStoreDirectory target </> "demo-0.1.0.0" </> importer </> importer <> ".o")) ["B", "C"]
        writeModule name imports body = writeFile (sourceDir </> name <> ".hs") (unlines (["module " <> name <> " where"] <> map ("import " <>) imports <> body))
        writeP = writeModule "P" [] . (["data Choice = One | Two", "pick :: Choice -> Choice", "{-# NOINLINE pick #-}"] <>)
        writeA pragmas = writeModule "A" ["P"] (["used :: Choice -> Choice", "used x = x", "other :: Choice -> Choice", "other x = pick x"] <> pragmas)
        check label root expected = do
          result <- installAt storeRoot "build"
          assertEqual label expected (sort (installWrittenModules result))
          -- The build cache is in the store. With the same store, the new
          -- build takes the objects of the first build from the cache.
          newStore <- sandboxStore sandbox ("store-" <> root)
          _ <- installAt newStore root
          kept <- importerObjects "build"
          new <- importerObjects root
          assertBool (label <> ": the objects of the importers are the objects of a new build") (kept == new)
    createDirectoryIfMissing True sourceDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: P A D B C",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeP ["pick _ = One"]
    writeA []
    writeModule "D" ["P"] ["also :: Choice -> Choice", "also x = pick x"]
    writeModule "B" ["P", "A", "D"] ["result :: Choice -> Choice", "result x = used (also x)"]
    writeModule "C" ["P"] ["{-# NOINLINE turn #-}", "turn :: Choice -> Choice", "turn One = Two", "turn Two = One", "direct :: Choice -> Choice", "direct x = pick (turn x)"]
    check "the first install compiles each module" "clean-1" ["A", "B", "C", "D", "P"]
    writeA ["{-# NOINLINE other #-}"]
    check "a body that leaves an interface takes a second copy of the facts with it" "clean-2" ["A"]
    writeP ["pick One = Two", "pick Two = One"]
    check "new facts compile each module that uses them" "clean-3" ["A", "B", "C", "D", "P"]

-- | An edit gives the interface of A the facts of a function of a store
-- package. The importer B uses that function too, but it does not use the
-- body of A that calls it. Thus the object of B stays the same. Before, B
-- compiled again.
--
-- The interface of @GHC.Prim.Integer@ also has the strict parameter of
-- @integerToInt#@. The interface of A has only its type, so the two
-- interfaces have different facts of the name.
test_installStoreInterfaceFacts :: IO SeedStore -> Assertion
test_installStoreInterfaceFacts getStore =
  withSandbox getStore "aihc-install-store-interface-facts" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    target <- hostBackendTarget
    let sourceRoot = sandboxRoot sandbox </> "source"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O1 False False False False False Nothing target Nothing defaultPlanOptions
        imports = ["import GHC.Classes (not)", "import GHC.Prim.Integer (Integer, integerToInt#)", "import GHC.Types (Bool, Int (..))"]
        writeModule name body = writeFile (sourceRoot </> name <> ".hs") (unlines (["{-# LANGUAGE MagicHash #-}", "module " <> name <> " where"] <> body))
        check label other expected = do
          writeModule "A" (imports <> ["used :: Bool -> Bool", "used x = x", "flag :: Bool -> Bool", "number :: Integer -> Int -> Int"] <> other)
          result <- installWithConfig (quietProgress SystemIO.stderr) options id
          assertEqual label expected (sort (installWrittenModules result))
    createDirectoryIfMissing True sourceRoot
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: A B",
            "  build-depends: aihc-prim",
            "  default-language: Haskell2010",
            "  default-extensions: NoImplicitPrelude"
          ]
      )
    writeModule "B" (["import A (used)"] <> imports <> ["result :: Bool -> Bool", "result x = used (not x)", "size :: Integer -> Int", "size x = I# (integerToInt# x)"])
    check "the first install compiles each module" ["flag x = x", "number _ y = y"] ["A", "B"]
    check "the interface gets a function of the store" ["flag x = not x", "number _ y = y"] ["A"]
    check "the interface gets a function of the store with a strict parameter" ["flag x = not x", "number x _ = I# (integerToInt# x)"] ["A"]
    check "the two functions leave the interface" ["flag x = x", "number _ y = y"] ["A"]

-- | A @capi@ entity may be a macro that reads through a pointer argument,
-- as the signal-set macros of macOS do, and a @void *@ cannot be read
-- through.  The wrapper therefore spells a pointer argument as a pointer to
-- the C type the pointee's @CTYPE@ pragma names, as GHC does, and a value
-- with a pragma of its own by that pragma.  The header a pragma names is
-- included ahead of the entity's header.  A pointer whose pointee has no
-- pragma keeps the @HsPtr@ spelling, which any C function accepts.
-- | Two installs of one package into two stores give the same store. The
-- installs read the package from two source directories, as from the
-- Hackage caches of two users, and build in two build roots. The package
-- has a configure script whose logs record the process and the time, a
-- @.hsc@ module, and a capi wrapper that includes a header of the
-- configure script. Thus the store entry holds stamps, preprocessed
-- modules, and wrapper objects that a path, a time, or a process could
-- change.
--
-- The test cannot give the installs two working directories or two home
-- directories: the tests of the suite run at the same time in one process.
test_installReproducibleStore :: IO SeedStore -> Assertion
test_installReproducibleStore getStore = do
  fixtureRoot <- findFixtureRoot "bin/aihc/test/Test/Fixtures/install/reproducible-store"
  target <- hostBackendTarget
  withSandbox getStore "aihc-install-reproducible-store" $ \sandbox -> do
    let installIn name = do
          let root = sandboxRoot sandbox </> name
              source = root </> "home" </> ".cache" </> "aihc" </> "hackage" </> "reproducible-store-0.1.0.0"
          copyWritable fixtureRoot source
          storeRoot <- sandboxStore sandbox (name </> "store")
          result <-
            install
              InstallOptions
                { installPackageTarget = source,
                  installStoreRoot = Just storeRoot,
                  installBuildRoot = Just (root </> "work" </> "build"),
                  installImmutable = True,
                  installKeepCore = False,
                  installRemarks = False,
                  installKeepGrin = False,
                  installKeepNative = False,
                  installLint = False,
                  installCheckPrimBounds = False,
                  installLto = False,
                  installOptimization = O0,
                  installReinstall = False,
                  installNoCode = False,
                  installPositionIndependent = False,
                  installVerbose = False,
                  installPrintTimings = False,
                  installTimingReport = Nothing,
                  installTarget = target,
                  installWorkspace = Nothing,
                  installPlanOptions = defaultPlanOptions
                }
          let targetStore = storeRoot </> nativeTargetStoreDirectory target
          paths <- filesUnder targetStore
          files <- mapM (\path -> (,) path <$> BS.readFile (targetStore </> path)) paths
          pure (makeRelativeTo targetStore (installStorePath result), Map.fromList files)
    (firstEntry, firstFiles) <- installIn "first"
    (secondEntry, secondFiles) <- installIn "second-place"
    assertEqual "the store entry" firstEntry secondEntry
    assertBool "the store entry is in the store" (any ((firstEntry <> "/") `isPrefixOf`) (Map.keys firstFiles))
    assertEqual "the files only in the first store" [] (Map.keys (Map.difference firstFiles secondFiles))
    assertEqual "the files only in the second store" [] (Map.keys (Map.difference secondFiles firstFiles))
    assertEqual "the files that differ" [] (Map.keys (Map.filter not (Map.intersectionWith (==) firstFiles secondFiles)))
  where
    makeRelativeTo directory path = fromMaybe path (stripPrefix (directory <> "/") path)
    filesUnder root = do
      entries <- listDirectory root
      concat
        <$> mapM
          ( \entry -> do
              isDirectory <- doesDirectoryExist (root </> entry)
              if isDirectory then map (entry </>) <$> filesUnder (root </> entry) else pure [entry]
          )
          entries

test_installCapiCType :: IO SeedStore -> Assertion
test_installCapiCType getStore =
  withSandbox getStore "aihc-install-capi-ctype" $ \sandbox -> do
    storeRoot <- sandboxStore sandbox "store"
    let sourceRoot = sandboxRoot sandbox </> "source"
        sourceDir = sourceRoot </> "src"
        includeDir = sourceRoot </> "include"
        options = InstallOptions sourceRoot (Just storeRoot) (Just (sandboxRoot sandbox </> "build")) False False False False False False False False O0 False False False False False Nothing Llvm Nothing defaultPlanOptions
    createDirectoryIfMissing True sourceDir
    createDirectoryIfMissing True includeDir
    writeFile
      (sourceRoot </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "library",
            "  exposed-modules: Demo",
            "  hs-source-dirs: src",
            "  include-dirs: include",
            "  default-language: Haskell2010",
            "  default-extensions: CApiFFI, MagicHash"
          ]
      )
    writeFile
      (includeDir </> "demo_cell.h")
      (unlines ["struct demo_cell { int value; };", "typedef int demo_count;"])
    writeFile
      (includeDir </> "demo_macros.h")
      ( unlines
          [ "#define demo_cell_value(cell) ((cell)->value)",
            "#define demo_cell_set(cell, count) ((cell)->value = (count), 0)",
            "#define demo_count_double(count) ((count) * 2)",
            "#define demo_opaque_id(pointer) (pointer)"
          ]
      )
    writeFile
      (sourceDir </> "Demo.hs")
      ( unlines
          [ "module Demo where",
            "import GHC.Prim (Addr#, Int32#)",
            "data Int32 = I32# Int32#",
            "data Ptr a = Ptr Addr#",
            "data {-# CTYPE \"demo_cell.h\" \"struct demo_cell\" #-} Cell",
            "newtype {-# CTYPE \"demo_count\" #-} Count = Count Int32",
            "data Opaque",
            "foreign import capi unsafe \"demo_macros.h demo_cell_value\" cellValue :: Ptr Cell -> Int32",
            "foreign import capi unsafe \"demo_macros.h demo_cell_set\" cellSet :: Ptr Cell -> Count -> Int32",
            "foreign import capi unsafe \"demo_macros.h demo_count_double\" countDouble :: Count -> Count",
            "foreign import capi unsafe \"demo_macros.h demo_opaque_id\" opaqueId :: Ptr Opaque -> Ptr Opaque"
          ]
      )
    result <- install options
    stub <- readFile (installStorePath result </> "Demo" </> "Demo.capi.c")
    assertBool "the pointee's header is included before the entity's" (("#include \"demo_cell.h\"" `isInfixOf` stub) && ("#include \"demo_cell.h\"\n#include \"demo_macros.h\"" `isInfixOf` stub))
    assertBool "a pointer argument is spelled from the pointee's pragma" ("(struct demo_cell * a1)" `isInfixOf` stub)
    assertBool "a value argument is spelled from its own pragma" ("(struct demo_cell * a1, demo_count a2)" `isInfixOf` stub)
    assertBool "a result is spelled from its pragma" ("demo_count aihc_capi_demo_m0_d1_d0_d0_Demo_countDouble(demo_count a1)" `isInfixOf` stub)
    assertBool "a pointer to a type without a pragma keeps the ABI spelling" ("HsPtr aihc_capi_demo_m0_d1_d0_d0_Demo_opaqueId(HsPtr a1)" `isInfixOf` stub)

assertFileExists :: FilePath -> Assertion
assertFileExists path = do
  exists <- doesFileExist path
  assertBool ("expected file to exist: " <> path) exists

assertFileDoesNotExist :: FilePath -> Assertion
assertFileDoesNotExist path = do
  exists <- doesFileExist path
  assertBool ("expected file not to exist: " <> path) (not exists)

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action = do
  tempRoot <- getTemporaryDirectory
  (tempFile, tempHandle) <- openTempFile tempRoot (prefix <> "-XXXXXX")
  hClose tempHandle
  removeFile tempFile
  createDirectory tempFile
  bracket
    (pure tempFile)
    removeDirectoryRecursive
    action

-- | The task graph cancels the tasks of a failed graph. A cancelled task
-- that owns a memo key must not give its cancellation to a task that
-- waits for the key: that task then reports the cancellation in place of
-- the failure of the graph.
test_memoCancelledOwner :: Assertion
test_memoCancelledOwner = do
  memo <- newMemo
  started <- newEmptyMVar
  never <- newEmptyMVar
  owner <- async (memo () (putMVar started () >> takeMVar never))
  takeMVar started
  waiter <- async (memo () (pure (42 :: Int)))
  cancel owner
  result <- waitCatch waiter
  case result of
    Right value -> assertEqual "the value of the waiting task" 42 value
    Left exception -> assertFailure ("The waiting task failed: " <> displayException exception)

-- | A graph with more threads than slots draws one timeline row for each
-- slot. The threads more than the slots run tasks too, but a task runs
-- only on a slot, so no more rows are necessary. Each task waits, and thus
-- holds its slot while other threads try to take one.
test_timelineSlotRows :: Assertion
test_timelineSlotRows = do
  slots <- newWorkerSlots 2
  let task number = Task (TaskId number) TaskParse number Set.empty 0 (Nothing <$ threadDelay 200)
  timings <- runTaskGraphWithSlots noTaskObserver slots 16 (`addTasks` map task [1 .. 64])
  let rows = [line | line <- lines (renderTaskTimeline False [] timings), " |" `isInfixOf` line]
  assertEqual "the rows of the timeline" 2 (length rows)

-- | The long message of FIPS 180-4, in chunks that do not end with a block.
-- A wrong digest gives no error in a build, but each cache key changes.
test_sha256Chunks :: Assertion
test_sha256Chunks = do
  let message = BL.fromChunks (replicate 200 (BS8.replicate 4999 'a') <> [BS8.replicate 200 'a'])
      digest = concatMap (\byte -> (if byte < 16 then "0" else "") <> showHex byte "") (BS.unpack (SHA256.hashlazy message))
  assertEqual "the digest" "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0" digest

-- | Task 2 is ready when task 0 adds task 3 above it. The chain of task 2
-- is then longer than task 1, and most of the remaining time.
test_criticalChainFirst :: Assertion
test_criticalChainFirst = do
  order <- startOrder $ \task graph ->
    [ task 0 TaskPackage [] 0 (addTasks graph [task 3 TaskBackend [2] 20 (pure ())]),
      task 1 TaskBackend [] 5 (pure ()),
      task 2 TaskBackend [] 3 (pure ())
    ]
  assertEqual "the order of the tasks" [0, 2, 3, 1] order

-- | Task 5 has the longest chain, but it is only a small part of the
-- remaining time. If it went first, a type check with a short chain would
-- come last, and its errors also.
test_shortChainKeepsPlace :: Assertion
test_shortChainKeepsPlace = do
  order <- startOrder $ \task _ ->
    task 5 TaskBackend [] 8 (pure ()) : [task number TaskBackend [] 5 (pure ()) | number <- [1 .. 4]]
  assertEqual "the order of the tasks" [1 .. 5] order

-- | Run a graph on one slot, and give the numbers of its tasks in the
-- order in which they started.
startOrder :: ((Int -> TaskKind -> [Int] -> Int -> IO () -> Task) -> TaskGraph -> [Task]) -> IO [Int]
startOrder graphTasks = do
  slots <- newWorkerSlots 1
  started <- newIORef []
  let task number kind dependencies cost action =
        Task (TaskId number) kind number (Set.fromList (map TaskId dependencies)) cost (Nothing <$ (modifyIORef' started (number :) >> action))
  _ <- runTaskGraphWithSlots noTaskObserver slots 0 (\graph -> addTasks graph (graphTasks task graph))
  reverse <$> readIORef started
