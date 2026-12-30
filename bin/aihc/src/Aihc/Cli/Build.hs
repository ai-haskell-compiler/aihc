{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The @build@ command: an install with extra steps that link
-- executables.
--
-- A Haskell source file is the main module of one executable, which
-- "Aihc.Cli.BuildModule" finds from the source directories and package
-- constraints of the command line. Anything else is a Cabal package: a local
-- directory, or a Hackage release named as @install@ names it. Its
-- executables are found in the Cabal file, and each is built from the
-- sources and the @build-depends@ its own stanza declares. The library of
-- the package, when an executable depends on it, is installed like any
-- other dependency: in place under the build directory for a local package,
-- and into the store for a Hackage release.
--
-- Either way, the install graph compiles the executables together with the
-- packages below them, and then each executable is linked.
--
-- The @test@ command builds the test suites of a package on the same path:
-- each @exitcode-stdio-1.0@ test suite is an executable with its own
-- @build-depends@, and 'buildTestSuites' links it under the build root.
module Aihc.Cli.Build
  ( build,
    buildWith,
    buildWithConfig,
    buildWithCaches,
    runBuild,
    runBuildWith,
    BuiltProgram (..),
    buildTestSuites,
    buildExecutableToRun,
    buildPlannedExecutable,
  )
where

import Aihc.Cli.BuildModule (mainModuleExecutable, plannedPackage, writeEntryModule)
import Aihc.Cli.CommandCaches (CommandCaches, newCommandCaches)
import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.Install
  ( CompiledExecutable (..),
    ExecutableComponent (..),
    InstallLocations (..),
    InstalledPackage (..),
    ModuleCompileConfig (..),
    TargetRoot (..),
    cabalPlatformForTarget,
    coverageCompileConfig,
    defaultBuildRoot,
    dependencyPlans,
    inProgressItem,
    installExecutables,
    installPlans,
    installTargetRoot,
    newModuleCompileConfig,
    planPackagesChecked,
    planProgressItems,
    planRequestFor,
    sourceFileModuleName,
  )
import Aihc.Cli.Link (linkCompiledExecutable)
import Aihc.Cli.Options (BuildOptions (..), PlanOptions (..))
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..), quietProgress, withProgress)
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Cabal qualified as Cabal
import Aihc.Hackage.Cabal (ExecutableInfo (..))
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (PackageName, mkPackageName, unPackageName)
import Aihc.Native (NativeTarget (..), PositionIndependence (..), nativeTargetStoreDirectory)
import Aihc.PackagePlan
  ( PackagePlan (..),
    PlanOrigin (..),
    PlanRequest (..),
    PlannedPackages (..),
    ToolPlan (..),
    coreLibsEmbedded,
    planBuildContext,
  )
import Aihc.PackagePlan.Project (ProjectComponent (..))
import Aihc.Resolve (Package (..), PackageId (..))
import Control.Monad (forM, forM_, unless, when)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import System.Directory (canonicalizePath, doesFileExist, getCurrentDirectory, makeAbsolute)
import System.FilePath (dropExtension, takeFileName, (<.>), (</>))
import System.IO (hPutStrLn, stderr, stdout)

-- | Build with the progress on stderr, and name each output on stdout.
runBuild :: BuildOptions -> IO ()
runBuild = runBuildWith id

-- | 'runBuild' with a change to the compile config that the options give.
runBuildWith :: (ModuleCompileConfig -> ModuleCompileConfig) -> BuildOptions -> IO ()
runBuildWith adjust options = do
  when (buildNoPie options) $
    hPutStrLn stderr "warning: --no-pie links each Linux executable at a fixed address. ASLR cannot then move its code and static data. Do not use --no-pie for a program that processes untrusted input."
  outputs <- withProgress stderr (\reporter -> buildWithConfig reporter options adjust)
  let label = if buildNoLink options then "bundle: " else "executable: "
  mapM_ (putStrLn . (label <>)) outputs

-- | Whether the executables are position independent. The default is a
-- position-independent executable.
positionIndependence :: BuildOptions -> PositionIndependence
positionIndependence options
  | buildNoPie options = PositionDependent
  | otherwise = PositionIndependent

-- | Build without progress. The verbose messages go to stdout. A library
-- caller, such as a test, uses this entry point.
build :: BuildOptions -> IO [FilePath]
build = buildWith (quietProgress stdout)

-- | One executable of a build: what the install graph compiles, and where
-- the executable or its link bundle goes.
data ExecutableTarget = ExecutableTarget
  { executableName :: !String,
    executableComponent :: !ExecutableComponent,
    executableOutput :: !FilePath,
    -- | The environment variables that a run of the program adds. See
    -- 'builtEnvironment'.
    executableEnvironment :: ![(String, String)]
  }

-- | One program that a build linked.
data BuiltProgram = BuiltProgram
  { builtName :: !String,
    -- | The directory of the package the program belongs to, or the
    -- working directory for a main module. A test suite runs there.
    builtPackageRoot :: !FilePath,
    -- | The executable, or its link bundle with @--no-link@.
    builtOutput :: !FilePath,
    -- | The source directory of each local package that the build of the
    -- program reads: the package of the program, the local packages below
    -- it, and the local packages of its build tools. See
    -- 'componentLocalRoots'.
    builtLocalRoots :: ![FilePath],
    -- | The environment variables that a run of the program adds: the
    -- @<name>_datadir@ variables of 'dataDirectoryVariables'. Thus the
    -- @Paths_@ module of each package finds the data files of the package.
    builtEnvironment :: ![(String, String)],
    -- | The directory of each build tool of the program. A test suite runs
    -- with them first on the search path, as Cabal runs it. Thus a test
    -- suite can run an executable that its @build-tool-depends@ names.
    builtToolDirectories :: ![FilePath]
  }
  deriving (Eq, Show)

-- | What a package build makes.
data ProgramKind
  = ProgramExecutable
  | ProgramTestSuite
  deriving (Eq)

-- | Build what the input names and return the paths of the executables, or
-- of their link bundles with @--no-link@. An existing file is a main
-- module; everything else is a package.
buildWith :: ProgressReporter -> BuildOptions -> IO [FilePath]
buildWith reporter options = buildWithConfig reporter options id

-- | 'buildWith' with a change to the compile config that the options give.
-- A tool that reads the output of each phase uses it to set
-- 'compileObserver'.
buildWithConfig :: ProgressReporter -> BuildOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO [FilePath]
buildWithConfig reporter options adjust = do
  caches <- newCommandCaches
  buildWithCaches caches reporter options adjust

-- | 'buildWithConfig' that is a part of a command.
buildWithCaches :: CommandCaches -> ProgressReporter -> BuildOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO [FilePath]
buildWithCaches caches reporter options adjust = do
  when (buildEngineImage options && buildTarget options == Llvm) $
    ioError (userError "--wasm-image requires the wasm32-wasip3 target or a native target that is not llvm")
  isFile <- doesFileExist (buildInput options)
  when (isFile && not (null (buildExecutables options))) $
    ioError (userError "--executable selects the executables of a package, and a main module is one executable")
  map builtOutput <$> linkPrograms caches reporter options adjust (if isFile then mainModuleTarget else packageTargets ProgramExecutable)

-- | Build the test suites of the package the input names, and return
-- each with the directory it runs in. The options select the test suites
-- as they select executables. A package without a buildable test suite
-- builds nothing.
buildTestSuites :: CommandCaches -> ProgressReporter -> BuildOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO [BuiltProgram]
buildTestSuites caches reporter options adjust = linkPrograms caches reporter options adjust (packageTargets ProgramTestSuite)

-- | Build the one executable that the input names, for the @run@ command.
-- A main module is one executable. A package must have one buildable
-- executable, or @--executable@ must select one. The check occurs before
-- the compilation starts.
buildExecutableToRun :: CommandCaches -> ProgressReporter -> BuildOptions -> (ModuleCompileConfig -> ModuleCompileConfig) -> IO BuiltProgram
buildExecutableToRun caches reporter options adjust = do
  isFile <- doesFileExist (buildInput options)
  when (isFile && not (null (buildExecutables options))) $
    ioError (userError "--executable selects the executables of a package, and a main module is one executable")
  programs <- linkPrograms caches reporter options adjust (oneTarget (if isFile then mainModuleTarget else packageTargets ProgramExecutable))
  case programs of
    [program] -> pure program
    _ -> ioError (userError ("The build of " <> buildInput options <> " did not make one executable"))
  where
    oneTarget targetsOf targetOptions config storeTargetRoot = do
      (locations, targets) <- targetsOf targetOptions config storeTargetRoot
      case targets of
        [_] -> pure (locations, targets)
        [] -> ioError (userError (buildInput options <> " has no buildable executable"))
        _ ->
          ioError
            ( userError
                ( buildInput options
                    <> " has "
                    <> show (length targets)
                    <> " executables: "
                    <> unwords (map executableName targets)
                    <> ". Use --executable NAME to select one"
                )
            )

-- | Compile the programs that the targets name in one install graph, and
-- link each of them.
linkPrograms ::
  CommandCaches ->
  ProgressReporter ->
  BuildOptions ->
  (ModuleCompileConfig -> ModuleCompileConfig) ->
  (BuildOptions -> ModuleCompileConfig -> FilePath -> IO (InstallLocations, [ExecutableTarget])) ->
  IO [BuiltProgram]
linkPrograms caches reporter options adjust targetsOf = do
  -- The cost-centre profiler samples from a POSIX timer signal.
  -- Only the POSIX hosts write the ticky report at exit.
  when (buildTicky options && buildTarget options == Wasm32Wasip3) $
    ioError (userError "--ticky needs a POSIX target")
  when (buildProfile options && buildTarget options == Wasm32Wasip3) $
    ioError (userError "--profile needs a POSIX target")
  when (buildInfoTableMap options && buildTarget options == Wasm32Wasip3) $
    ioError (userError "--info-table-map needs a POSIX target")
  -- Only the POSIX hosts write the .tix file at exit.
  when (buildCoverage options && buildTarget options == Wasm32Wasip3) $
    ioError (userError "--coverage needs a POSIX target")
  storeRoot <- maybe defaultStoreRoot makeAbsolute (buildStoreRoot options)
  let target = buildTarget options
      targetDirectory = nativeTargetStoreDirectory target
      report = progressReport reporter
      verbose message = when (buildVerbose options) (report (ProgressLog message))
      printTimings = if buildPrintTimings options then Just (report . ProgressLog) else Nothing
  levelConfig <- newModuleCompileConfig caches target (storeRoot </> targetDirectory) (buildLto options) (buildOptimization options)
  -- A whole-program build optimizes the modules of the named packages
  -- together with the modules of the dependencies. The passes could then
  -- copy a tick box into a module of a dependency.
  when (buildCoverage options && compileLto levelConfig) $
    ioError (userError "--coverage needs a build of each module: use -O0 or -O1 without --lto")
  let config =
        (if buildCoverage options then coverageCompileConfig else id) . adjust $
          levelConfig
            { compileKeepCore = buildKeepCore options,
              compileRemarks = buildRemarks options,
              compileKeepGrin = buildKeepGrin options,
              compileKeepLir = buildKeepLir options,
              compileKeepNative = buildKeepNative options,
              compilePackagePatches = planPackagePatches (buildPlanOptions options),
              compileObjectModel = buildObjectModel options,
              compileLint = buildLint options,
              compileCheckPrimBounds = buildCheckPrimBounds options,
              compileProfileAllocations = buildProfileAllocations options,
              compileTicky = buildTicky options,
              compileProfile = buildProfile options,
              compileDebugSymbols = buildDebugSymbols options,
              compileInfoTableMap = buildInfoTableMap options,
              compileVerbose = verbose,
              compilePrintTimings = printTimings,
              compileTimingReport = buildTimingReport options,
              compileCacheSettings = Nothing,
              compileUseColor = progressColor reporter,
              compileProgress = reporter
            }
  (locations, targets) <- targetsOf options config (storeRoot </> targetDirectory)
  if
    | null targets -> pure []
    | buildOnlyDependencies options -> do
        let plans = dependencyPlans locations (map executableComponent targets)
        report (ProgressPlan (planProgressItems plans))
        installPlans config locations plans
        pure []
    | otherwise -> do
        let components = map executableComponent targets
        report (ProgressPlan (planProgressItems (concatMap componentDependencies components) <> map componentItem components))
        compiled <- installExecutables config locations components
        forM (zip targets compiled) $ \(executable, compiledExecutable) -> do
          let output = executableOutput executable
              component = executableComponent executable
          report (ProgressLink (componentItem component))
          inProgressItem (componentItem component) $
            linkCompiledExecutable config (positionIndependence options) (buildEngineImage options) (buildNoLink options) (componentOutputRoot component) output compiledExecutable
          report (ProgressDone (componentItem component))
          pure (BuiltProgram (executableName executable) (componentSourceRoot component) output (componentLocalRoots component) (executableEnvironment executable) (compiledToolDirectories compiledExecutable))

-- | The source directories of the local packages that a component reads.
-- The source directory of the component is the first. A development build
-- of aihc reads the core libraries from its checkout, so their directories
-- are also in the list. A release build holds the core libraries in its
-- executable.
componentLocalRoots :: ExecutableComponent -> [FilePath]
componentLocalRoots component =
  componentSourceRoot component : Set.toAscList (go Set.empty Set.empty (componentDependencies component <> concatMap toolPlans (componentBuildTools component)))
  where
    -- The plans share their dependencies, so each plan is visited once.
    go _ roots [] = roots
    go seen roots (plan : rest)
      | Set.member key seen = go seen roots rest
      | otherwise =
          go
            (Set.insert key seen)
            (if readsSources plan then Set.insert (planSourcePath plan) roots else roots)
            (planDependencyPlans plan <> concatMap toolPlans (planBuildTools plan) <> rest)
      where
        key = (planName plan, planSourcePath plan)
    toolPlans tool = toolPlanRoot tool : Map.elems (toolPlanPackages tool)
    readsSources plan = planOrigin plan == PlanLocal || (planOrigin plan == PlanCore && not coreLibsEmbedded)

-- | The executable of a main module. Its modules build under the build
-- root, as the local packages that the constraints name do. The other
-- packages go into the store. A main module has no Cabal file, so its lock
-- lives in the working directory.
mainModuleTarget :: BuildOptions -> ModuleCompileConfig -> FilePath -> IO (InstallLocations, [ExecutableTarget])
mainModuleTarget options config storeTargetRoot = do
  currentDirectory <- getCurrentDirectory
  hackageSource <- defaultHackageSource (planOffline (buildPlanOptions options)) (progressReport (compileProgress config) . ProgressLog)
  let target = compileTarget config
      output = fromMaybe (dropExtension (buildInput options)) (buildOutput options)
  localBuildRoot <- maybe (pure (currentDirectory </> ".aihc-target")) makeAbsolute (buildBuildRoot options)
  let buildRoot = localBuildRoot </> nativeTargetStoreDirectory target
  request <- planRequestFor hackageSource (buildPlanOptions options) (cabalPlatformForTarget target) Nothing (maybe [] pure (buildWorkspace options)) (Just currentDirectory) (compileVerbose config)
  component <- mainModuleExecutable (compileCaches config) (compileProgress config) options currentDirectory buildRoot request
  pure
    ( buildLocations storeTargetRoot buildRoot,
      [ExecutableTarget (takeFileName output) component output []]
    )

-- | Every executable or every test suite of the Cabal package the input
-- names, or the ones that the input and @--executable@ select.
packageTargets :: ProgramKind -> BuildOptions -> ModuleCompileConfig -> FilePath -> IO (InstallLocations, [ExecutableTarget])
packageTargets kind options config storeTargetRoot = do
  currentDirectory <- getCurrentDirectory
  hackageSource <- defaultHackageSource (planOffline (buildPlanOptions options)) (progressReport (compileProgress config) . ProgressLog)
  TargetRoot rootPackage origin lockDirectory targetComponents project <- installTargetRoot (compileCaches config) (planProject (buildPlanOptions options)) (buildInput options)
  let target = compileTarget config
      platform = cabalPlatformForTarget target
      noun = case kind of
        ProgramExecutable -> "executable"
        ProgramTestSuite -> "test suite"
      -- The components of the input that this build does not make. The
      -- error names the command that makes them.
      (selectedNames, otherNames, otherNoun, otherCommand) =
        case kind of
          ProgramExecutable -> ([name | ProjectExecutable name <- targetComponents], [name | ProjectTestSuite name <- targetComponents], "a test suite", "test")
          ProgramTestSuite -> ([name | ProjectTestSuite name <- targetComponents], [name | ProjectExecutable name <- targetComponents], "an executable", "build")
      -- The selected programs, or every program when none is named.
      named = selectedNames <> buildExecutables options
      selection = if null named then Nothing else Just (nub named)
  forM_ otherNames $ \name ->
    ioError (userError (buildInput options <> " names " <> otherNoun <> ", and this command makes " <> noun <> "s. Use " <> otherCommand <> " for " <> name))
  -- The package itself and its siblings resolve locally before the
  -- workspace and Hackage, so an executable that depends on the library
  -- of its own package finds it in the source tree.
  request <- planRequestFor hackageSource (buildPlanOptions options) platform project (maybe [] pure (buildWorkspace options)) lockDirectory (compileVerbose config)
  planned <-
    planPackagesChecked
      (compileCaches config)
      (planKeepIncompatible (buildPlanOptions options))
      (compileProgress config)
      request
        { requestRoots = [rootPackage],
          -- The test suites contribute their dependencies in place of the
          -- executables.
          requestExecutables = if kind == ProgramTestSuite then Just [] else selection,
          requestTestSuites = kind == ProgramTestSuite
        }
  rootPlan <- case plannedRoots planned of
    [plan] -> pure plan
    _ -> ioError (userError "The plan has no root")
  let root = planSourcePath rootPlan
      -- A Hackage release builds its executables under the working
      -- directory: its source tree is the download cache, which is shared
      -- by every build that unpacks the release.
      usualBuildRoot = if origin == PlanLocal then defaultBuildRoot root else currentDirectory </> ".aihc-target"
  localBuildRoot <- maybe (pure usualBuildRoot) makeAbsolute (buildBuildRoot options)
  let buildRoot = localBuildRoot </> nativeTargetStoreDirectory target
  targets <- programTargets kind config (plannedPackage planned) rootPlan origin buildRoot (buildOutput options) selection
  pure (buildLocations storeTargetRoot buildRoot, targets)

-- | The executables or the test suites of a planned package, or the ones
-- that the selection names. The lookup gives the plan of each dependency
-- of a program. The origin is what the user asked for: a directory is
-- local, a Hackage release is not. The artifacts go under the build root,
-- and the programs go into the output directory, or else under the build
-- root.
programTargets :: ProgramKind -> ModuleCompileConfig -> (PackageName -> IO PackagePlan) -> PackagePlan -> PlanOrigin -> FilePath -> Maybe FilePath -> Maybe [String] -> IO [ExecutableTarget]
programTargets kind config lookupPlan rootPlan origin buildRoot output selection = do
  let target = compileTarget config
      platform = cabalPlatformForTarget target
      root = planSourcePath rootPlan
      gpd = planDescription rootPlan
      (noun, item, artifactDirectory, binDirectory) =
        case kind of
          ProgramExecutable -> ("executable", ItemExecutable, "exe", "bin")
          ProgramTestSuite -> ("test suite", ItemTestSuite, "test", "test-bin")
      -- Packages of one project can each have a test suite of one name,
      -- for example spec. Thus the directories of a test suite include the
      -- name of its package, and one test suite does not replace another.
      packageDirectory = case kind of
        ProgramExecutable -> ""
        ProgramTestSuite -> unPackageName (planName rootPlan)
      outputDirectory = fromMaybe (buildRoot </> binDirectory </> packageDirectory) output
      collect = case kind of
        ProgramExecutable -> HackageCabal.collectExecutablesIn
        ProgramTestSuite -> HackageCabal.collectTestSuitesIn
  buildable <- collect (progressReport (compileProgress config) . ProgressLog) (planBuildContext platform rootPlan) gpd root
  -- A package without a test suite has nothing to test, and the command
  -- that tests a project passes over it.
  when (null buildable && kind == ProgramExecutable) $
    ioError (userError ("The package " <> unPackageName (planName rootPlan) <> " has no buildable " <> noun))
  let buildableNames = map executableInfoName buildable
      executables = maybe buildable (\names -> filter ((`elem` names) . executableInfoName) buildable) selection
  forM_ (fromMaybe [] selection) $ \name ->
    unless (name `elem` buildableNames) $
      ioError
        ( userError
            ("The package " <> unPackageName (planName rootPlan) <> " has no buildable " <> noun <> " " <> name <> "; its buildable " <> noun <> "s are " <> unwords buildableNames)
        )
  canonicalRoot <- canonicalizePath root
  forM executables $ \executable -> do
    let name = executableInfoName executable
        outputRoot = buildRoot </> artifactDirectory </> packageDirectory </> name
    let named = executableInfoDependencies executable
    plans <- mapM lookupPlan (nub (named <> map mkPackageName ["aihc-base", "aihc-prim"]))
    -- The stanza can name @base@, and its plan is the plan of @aihc-base@.
    namedPlans <- mapM lookupPlan named
    let hidden = Set.fromList (map planName plans) `Set.difference` Set.fromList (map planName namedPlans)
    -- The plan finds the package being built by its name, which marks
    -- it local. What the user asked for decides instead: a directory is
    -- local, a Hackage release is not.
    rootedPlans <- mapM (markRootPlan canonicalRoot origin) plans
    environment <- dataDirectoryVariables rootPlan {planSourcePath = canonicalRoot} rootedPlans
    let component =
          ExecutableComponent
            { -- The entry archive of the target refers to the entry of the
              -- package whose identity is @exe@, so every executable
              -- carries that identity; its name is its own.
              componentPackage = Package (T.pack name) (PackageId "exe"),
              componentSourceRoot = root,
              componentOutputRoot = outputRoot,
              componentDependencies = rootedPlans,
              componentHiddenDependencies = hidden,
              componentWarnings = origin == PlanLocal,
              componentItem = item (T.pack name),
              componentRuntimeOptions = map T.pack (executableInfoRuntimeOptions executable),
              componentBuildTools = planComponentBuildTools rootPlan,
              componentInputs = \packages -> do
                -- The main module is the module that the @main-is@ file
                -- declares, as MicroHs builds it. GHC instead needs
                -- @-main-is@ for a main module that is not @Main@.
                mainModule <- maybe (pure "Main") (sourceFileModuleName config root packages) (executableInfoMainFile executable)
                entry <- writeEntryModule outputRoot mainModule (map (packageManifestName . installedManifest) packages)
                pure (executableInfoFiles executable <> [entry], executableInfoCCompileInfo executable),
              componentFindModule = HackageCabal.unlistedProgramModuleFile root executable
            }
    pure (ExecutableTarget name component (outputDirectory </> executableFileName target name) environment)

-- | The @<name>_datadir@ variable of the package of a program and of each
-- package below the program that has data files. Cabal gives the variable
-- of the package to a test suite, and the other packages find their data
-- files in their installation. The @Paths_@ module of a package of aihc
-- names a directory under @/usr/local@, so the variable gives the
-- @data-dir@ of each package in its source directory. The variable of the
-- package of the program is first.
dataDirectoryVariables :: PackagePlan -> [PackagePlan] -> IO [(String, String)]
dataDirectoryVariables rootPlan plans = do
  let below = Map.elems (go Map.empty plans)
      go found pending =
        case pending of
          [] -> found
          plan : rest
            | Map.member (planName plan) found -> go found rest
            | otherwise -> go (Map.insert (planName plan) plan found) (planDependencyPlans plan <> rest)
      hasDataFiles plan = isJust (Cabal.packageFieldText (planDescription plan) "data-files")
  forM (rootPlan : [plan | plan <- below, planName plan /= planName rootPlan, hasDataFiles plan]) $ \plan -> do
    root <- makeAbsolute (planSourcePath plan)
    let dataDirectory = maybe "" (T.unpack . T.strip) (Cabal.packageFieldText (planDescription plan) "data-dir")
    pure (map underscore (unPackageName (planName plan)) <> "_datadir", root </> dataDirectory)
  where
    underscore character = if character == '-' then '_' else character

-- | Build and link one executable of a package whose plan is already
-- solved, and give the absolute path of the executable. The lookup gives
-- the plan of each dependency of the executable. The executable goes into
-- the @bin@ directory of the build root of the locations.
buildPlannedExecutable :: ModuleCompileConfig -> InstallLocations -> (PackageName -> IO PackagePlan) -> PackagePlan -> String -> IO FilePath
buildPlannedExecutable config locations lookupPlan rootPlan name = do
  targets <- programTargets ProgramExecutable config lookupPlan rootPlan (planOrigin rootPlan) (locationBuildRoot locations) Nothing (Just [name])
  compiled <- installExecutables config locations (map executableComponent targets)
  case zip targets compiled of
    [(executable, compiledExecutable)] -> do
      let component = executableComponent executable
      linkCompiledExecutable config PositionIndependent False False (componentOutputRoot component) (executableOutput executable) compiledExecutable
      makeAbsolute (executableOutput executable)
    _ -> ioError (userError ("The build of " <> name <> " gave no executable"))

-- | Where the packages below the executables go. Nothing is reinstalled:
-- the user named the executables, and a package below them is a
-- dependency. A local package builds in place under the build root, also
-- below a main module such as the image of a splice engine: the name of a
-- store entry has no digest of the sources, so an entry of a local package
-- would stay the same after a change of the package.
buildLocations :: FilePath -> FilePath -> InstallLocations
buildLocations storeTargetRoot buildRoot =
  InstallLocations
    { locationStoreRoot = storeTargetRoot,
      locationBuildRoot = buildRoot,
      locationImmutable = False,
      locationReinstall = False
    }

-- | Give the plan of the package being built the origin the user asked for.
-- The dependencies of that plan keep theirs: a plan never names the package
-- at its root again, because the plan of a package with a cycle is an error.
markRootPlan :: FilePath -> PlanOrigin -> PackagePlan -> IO PackagePlan
markRootPlan canonicalRoot origin plan = do
  source <- canonicalizePath (planSourcePath plan)
  pure (if source == canonicalRoot then plan {planOrigin = origin} else plan)

-- | The file an executable is written to. A WebAssembly component carries
-- the suffix its runtimes expect.
executableFileName :: NativeTarget -> String -> FilePath
executableFileName target name =
  case target of
    Wasm32Wasip3 -> name <.> "wasm"
    _ -> name
