-- | Run the front end of the compiler over packages one phase at a time,
-- and say how long each phase took.
--
-- An install interleaves the phases per unit in one task graph, so no
-- phase has a duration of its own there. This driver runs preprocessing,
-- parsing, name resolution and type checking as four consecutive phases
-- over the whole package, each one on every unit before the next starts,
-- and stops at the first phase that reports an error.
--
-- The packages are processed in the order given, and each one is
-- resolved and checked against the packages before it on the command line
-- and nothing else: the core libraries are not added, so a package that
-- needs them is preceded by them.
--
-- With a corpus directory, the packages come from the file @plan.tsv@ of
-- the directory, which has the output of @aihc plan@. The directory
-- @NAME-VERSION@ has the source of each package. A package sees only the
-- packages that its row names. A package that fails does not stop the
-- run, but the packages that depend on it do not run.
module Aihc.Dev.Frontend
  ( FrontendOptions (..),
    runFrontend,
    resolveFrontendTarget,
  )
where

import Aihc.Cabal qualified as Cabal
import Aihc.Cli.BuiltinTool (defaultHsc2hsLocator)
import Aihc.Cli.CompilerHeaders (ensureCompilerHeaders)
import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install
  ( InstanceProvider,
    ModuleCompileConfig (..),
    PackageInputs (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    UnitId (..),
    addReferencedFacts,
    buildEnvironmentIdentity,
    builtinFunctionScope,
    configMergeCheck,
    configurePackage,
    excerptSourceLoader,
    interfaceInstanceProviders,
    moduleTypeInterface,
    packagePrimIdentity,
    parsePackageTarget,
    parseSource,
    preprocessPackage,
    primKinds,
    readPackageInputs,
    renderFrontendFailure,
    runConfigureScript,
    selectInstanceProviders,
    sourceDependencyNames,
    sourceModuleUnits,
    takePackageModuleUnits,
    takeUnitBootUnits,
    typeLiteralKindTyCons,
    typeLiteralSupportTerms,
    unitLabel,
    wiredInterfaceModules,
  )
import Aihc.Cli.OptimizationPlan (ObjectModel (..))
import Aihc.Cli.Progress (quietProgress)
import Aihc.Cli.StageReport (stageClockNSec)
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Cli.TaskGraph (Task (..), TaskId (..), TaskKind (..), endTask, renderDuration, runTaskGraph)
import Aihc.Cli.Warning (defaultWarningOptions)
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (mkFlagAssignment, packageNameOf, packageNameText, showVersion)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.Native (NativeTarget, defaultOptimizationLevel, hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.PackagePlan (DependencyVersions, PackagePlan (..), PlanOrigin (..), dependencyVersionsFromManifests, parseSourcePackageDescriptionAt)
import Aihc.PackagePlan.Diagnostic (Diagnostic, DiagnosticSourceMap)
import Aihc.Prim.Wiring (primTcConfig)
import Aihc.Resolve
  ( ModuleExports,
    ModuleKey (..),
    Package (..),
    PackageId (..),
    Located (..),
    ResolveError,
    ResolveFailure (..),
    ResolvedModule (..),
    ResolvedUnit,
    filterModuleExports,
    prepareUnitWithBoots,
    preparedOwnExports,
    preparedVisibleExports,
    resolvePreparedUnit,
    resolvedModules,
  )
import Aihc.Tc
  ( MergeCheck (..),
    TcDiagnostic (..),
    TcInterface,
    TcSeverity (..),
    emptyTcInterface,
    mergeTcInterfaces,
    tcInterfaceInstanceFacts,
    tcModuleLocatedDiagnostics,
    factEnvFromInterface,
    factEnvWithBoots,
    typecheckImportedBoots,
    typecheckModuleSccWithFacts,
  )
import Aihc.Tc.Share (shareTcInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Wasm.Lir qualified as Wasm
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.STM (TMVar, atomically, newEmptyTMVarIO, putTMVar, readTMVar)
import Control.DeepSeq (force, rnf)
import Control.Exception (IOException, SomeException, bracket, evaluate, fromException, throwIO, try)
import Control.Monad (filterM, foldM, forM_, replicateM, unless, when)
import Data.List (find, inits, nub, sortOn, transpose)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import GHC.Stats (RTSStats (allocated_bytes), getRTSStats, getRTSStatsEnabled)
import System.Directory (doesDirectoryExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..), die, exitFailure)
import System.FilePath ((</>))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.Mem (performMajorGC)
import System.Posix.Temp (mkdtemp)

data FrontendOptions = FrontendOptions
  { -- | Package directories and versioned Hackage names, in the order
    -- they are processed.
    frontendPackages :: ![String],
    -- | How many units a phase works on at once; the capabilities of the
    -- process when not given.
    frontendJobs :: !(Maybe Int),
    frontendVerbose :: !Bool,
    -- | A directory with a file @plan.tsv@ and the packages of the plan.
    frontendCorpus :: !(Maybe FilePath),
    -- | Stop after name resolution.
    frontendResolveOnly :: !Bool,
    -- | How many times to resolve and to check each package. The time is
    -- the minimum.
    frontendIterations :: !Int,
    -- | How many of the slowest units of the last phase to print.
    frontendSlowest :: !Int,
    -- | The target whose headers the preprocessor and CPP see; the host
    -- when not given.
    frontendTarget :: !(Maybe NativeTarget),
    -- | An action on each module after its type check, with the name of its
    -- package. Units run in parallel, so the action must be safe for threads.
    frontendOnModule :: !(Text -> TcSyntax.Module -> IO ())
  }

-- | What the packages after one on the command line see of it: the same
-- view an installed package gives, without the artifacts.
data CheckedPackage = CheckedPackage
  { checkedName :: !Text,
    checkedVersion :: !Text,
    checkedExports :: !ModuleExports,
    checkedTypes :: !(Map.Map Text TcInterface),
    checkedInstanceFacts :: !TcInterface,
    checkedInstanceProviders :: !(Map.Map Text (Set.Set InstanceProvider))
  }

-- | The time of each phase, in nanoseconds. With one capability, it is the
-- CPU time of the process. With more, it is the wall-clock time.
data PhaseTimes = PhaseTimes
  { preprocessNs :: !Word64,
    parseNs :: !Word64,
    resolveNs :: !Word64,
    typecheckNs :: !Word64,
    -- | The time of the type checker alone. The type check phase also has
    -- the assembly of the interfaces.
    checkerNs :: !Word64,
    -- | The bytes that one resolution allocates, or zero without @+RTS -T@.
    resolveBytes :: !Word64,
    -- | The bytes that one type check allocates, or zero without @+RTS -T@.
    typecheckBytes :: !Word64,
    -- | The time of each unit in the last phase.
    unitNs :: ![(Text, Word64)]
  }

instance Semigroup PhaseTimes where
  left <> right =
    PhaseTimes
      { preprocessNs = preprocessNs left + preprocessNs right,
        parseNs = parseNs left + parseNs right,
        resolveNs = resolveNs left + resolveNs right,
        typecheckNs = typecheckNs left + typecheckNs right,
        checkerNs = checkerNs left + checkerNs right,
        resolveBytes = resolveBytes left + resolveBytes right,
        typecheckBytes = typecheckBytes left + typecheckBytes right,
        unitNs = unitNs left <> unitNs right
      }

instance Monoid PhaseTimes where
  mempty = PhaseTimes 0 0 0 0 0 0 0 []

-- | A unit after name resolution: what the units above it import from it
-- and the resolved modules the type checker takes.
data ResolvedSourceUnit = ResolvedSourceUnit
  { resolvedUnit :: !SourceUnit,
    resolvedUnitExports :: !ModuleExports,
    resolvedUnitResult :: !(Either ResolveFailure ResolvedUnit),
    resolvedUnitErrors :: ![Located ResolveError]
  }

-- | A unit after type checking: the interface of each of its modules, the
-- instance facts it declares, the instance closure it saw plus its own, and
-- what the checker reported.
data CheckedUnit = CheckedUnit
  { checkedUnitTypes :: !(Map.Map Text TcInterface),
    checkedUnitOwnFacts :: !TcInterface,
    checkedUnitInstanceInterface :: !TcInterface,
    checkedUnitDiagnostics :: ![(Text, Located TcDiagnostic)]
  }

runFrontend :: FrontendOptions -> IO ()
runFrontend options = do
  target <-
    case frontendTarget options of
      Just chosen -> pure chosen
      Nothing -> maybe (die "This host is not a supported target; pass --target") pure hostNativeTarget
  -- Every argument is checked, and every release fetched, before any work
  -- starts, so a mistake in the last argument does not cost the others.
  named <- mapM resolveFrontendTarget (frontendPackages options)
  rows <- maybe (pure []) readCorpus (frontendCorpus options)
  let roots = [(root, Nothing) | root <- named] <> rows
  when (null roots) (die "Give a package or a corpus directory")
  capabilities <- getNumCapabilities
  let jobs = max 1 (fromMaybe capabilities (frontendJobs options))
  storeRoot <- defaultStoreRoot
  headerDirectory <- ensureCompilerHeaders target (storeRoot </> nativeTargetStoreDirectory target)
  caches <- newCommandCaches
  buildIdentity <- buildEnvironmentIdentity caches target
  hsc2hs <- defaultHsc2hsLocator
  let config =
        ModuleCompileConfig
          { compileBuildIdentity = buildIdentity,
            compileCaches = caches,
            compileKeepCore = False,
            compileKeepGrin = False,
            compileKeepLir = False,
            compileKeepNative = False,
            compileLint = False,
            compileCheckPrimBounds = False,
            compileLto = False,
            compilePasses = [],
            compileGrinPointsTo = False,
            compileObjectModel = EnumeratedObjects,
            compileGrinNodeResults = False,
            compileModuleInterfaces = False,
            compileProfileAllocations = False,
            compileProfile = False,
            compileTicky = False,
            compileCoverage = False,
            compileFuzz = False,
            compileDebugSymbols = False,
            compileInfoTableMap = False,
            compileNoCode = True,
            compileFlatRoot = Nothing,
            compileFlatHidden = False,
            compileOptimization = defaultOptimizationLevel,
            compileTarget = target,
            compileCodeModel = Wasm.Static,
            compileHeaderDirectory = headerDirectory,
            compileHsc2hs = hsc2hs,
            compilePackagePatches = True,
            compileVerbose = when (frontendVerbose options) . hPutStrLn stderr,
            compilePrintTimings = Nothing,
            compileTimingReport = Nothing,
            compileCacheSettings = Nothing,
            compileUseColor = False,
            compileWarningOptions = defaultWarningOptions,
            compileProgress = quietProgress stderr,
            compileObserver = Nothing, compileRemarks = False,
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
  (checked, totals) <-
    foldM
      ( \(checked, totals) (root, needs) ->
          case mapM (\need -> find ((== need) . checkedName) checked) (fromMaybe (map checkedName checked) needs) of
            Nothing -> do
              putStrLn ("skipped, a dependency failed: " <> root)
              pure (checked, totals)
            Just dependencies -> do
              result <- try (runPackage options (isJust needs) config jobs headerDirectory dependencies root)
              case result of
                Right (package, times) -> pure (checked <> [package], totals <> times)
                Left failure
                  | isJust needs, Just (ExitFailure _) <- fromException failure -> pure (checked, totals)
                  | isJust needs, Just ioFailure <- fromException failure -> do
                      putStrLn ("failed: " <> root <> ": " <> show (ioFailure :: IOException))
                      pure (checked, totals)
                  | otherwise -> throwIO (failure :: SomeException)
      )
      ([], mempty)
      roots
  when (length roots > 1) $ do
    putStrLn ("total, " <> show (length checked) <> " of " <> show (length roots) <> " packages")
    reportTimes totals
  forM_ (take (frontendSlowest options) (sortOn (Down . snd) (unitNs totals))) $ \(label, time) ->
    putStrLn (padLeft 12 (renderDuration time) <> "  " <> T.unpack label)

-- | The packages of a corpus directory: the source directory of each
-- package and the names of the packages that it can import from. The
-- syntax uses names of @aihc-prim@ and @aihc-base@, thus each package
-- after them sees them. A package without a source directory is not in the
-- result.
readCorpus :: FilePath -> IO [(FilePath, Maybe [Text])]
readCorpus directory = do
  plan <- TIO.readFile (directory </> "plan.tsv")
  let rows =
        [ (name, (directory </> T.unpack (name <> "-" <> version), Just (nub ([wired | wired <- wiredPackages, wired `elem` before] <> [need | need <- T.splitOn "," needs, need /= "-", not (T.null need)]))))
        | (before, [name, version, _, needs]) <- zip (inits names) (map (T.splitOn "\t") (T.lines plan))
        ]
      names = map (T.takeWhile (/= '\t')) (T.lines plan)
  map snd <$> filterM (doesDirectoryExist . fst . snd) rows
  where
    wiredPackages = ["aihc-prim", "aihc-base"]

-- | Turn a command-line argument into a package directory.
--
-- An existing directory is used as-is. Anything else must be a Hackage
-- package with a version, @NAME-VERSION@, which is downloaded into the
-- Hackage cache once and read from there afterwards. A name without a
-- version is refused rather than resolved to the preferred version, so a
-- run names exactly the sources it measured.
resolveFrontendTarget :: String -> IO FilePath
resolveFrontendTarget argument = do
  isDirectory <- doesDirectoryExist argument
  if isDirectory
    then pure argument
    else case parsePackageTarget argument of
      Just (name, Just version) -> do
        source <- defaultHackageSource False (hPutStrLn stderr)
        case source of
          Just hackage -> hackageDownload hackage PackageSpec {pkgName = name, pkgVersion = version}
          Nothing -> die (argument <> " is not an existing directory, and this build of aihc has no Hackage support (Cabal flag -hackage)")
      Just (_, Nothing) ->
        die (argument <> " is not an existing directory, and a Hackage package needs its version (NAME-VERSION)")
      Nothing ->
        die (argument <> " is not an existing directory nor a Hackage package (NAME-VERSION)")

-- | Run the four phases over one package against the packages before it.
-- The second argument is whether the package is a flat package of a corpus.
runPackage :: FrontendOptions -> Bool -> ModuleCompileConfig -> Int -> FilePath -> [CheckedPackage] -> FilePath -> IO (CheckedPackage, PhaseTimes)
runPackage options isFlat config jobs headerDirectory dependencies root = do
  (cabalFile, gpd) <- parseSourcePackageDescriptionAt root
  let plan =
        PackagePlan
          { planName = packageNameOf gpd,
            planSourcePath = root,
            planCabalFile = cabalFile,
            planDescription = gpd,
            planOrigin = PlanLocal,
            planRevision = Nothing,
            planPatchDigest = Nothing,
            planFlags = mkFlagAssignment [],
            planSubLibraries = Set.empty,
            planDependencyPlans = [],
            planBuildTools = [],
            planComponentBuildTools = []
          }
  found <- readPackageInputs config plan
  -- A flat package does not need the results of its configure script.
  let inputs = if isFlat then found {inputConfigureScript = Nothing} else found
  let (name, version) = packageNameAndVersion gpd
      identity = name <> "-" <> version
      resolvePackage = Package name (PackageId identity)
      versions = dependencyVersionsFromManifests [(checkedName dependency, checkedVersion dependency) | dependency <- dependencies]
  putStrLn (T.unpack identity <> " (" <> root <> ")")
  hFlush stdout
  withScratchDirectory $ \scratch -> do
    -- Preprocess: run configure when the package has a script, then turn
    -- each @.hsc@ source into a Haskell module. Both write under the
    -- scratch directory, so nothing is reused from a previous run.
    (files, preprocessTime) <- timed $ do
      directory <- runConfigureScript config scratch inputs
      (configured, cInfo) <- configurePackage root name inputs directory
      preprocessPackage config versions root scratch [] (inputConfigureScript inputs) [] "" cInfo configured
    preprocessed <- length . filter (isJust . HackageCabal.fileInfoPreprocessor) <$> inputSources inputs
    reportPhase "preprocess" preprocessTime (show preprocessed <> " " <> plural preprocessed "file")
    let loader = excerptSourceLoader headerDirectory root versions files
    -- Parse: every module, in parallel, forced to the last leaf.
    ((sources, parseDiagnostics), parseTime) <- timed (parseModules jobs headerDirectory root versions files)
    reportPhase "parse" parseTime (show (length sources) <> " " <> plural (length sources) "module")
    stopOnFailure loader (concat parseDiagnostics) [] []
    -- Resolve: every unit, in dependency order, against the exports of
    -- the units below it and of the packages before this one.
    let units = sourceModuleUnits (packageName resolvePackage) sources
        dependencyExports = mconcat (map checkedExports dependencies)
    _ <- evaluate dependencyExports
    let measureUnits = measuredUnits (max 1 (frontendIterations options)) [identity <> ":" <> unitLabel unit | unit <- units]
    (resolved, resolveTime, resolveAllocated, resolveUnitTimes) <- measureUnits (resolveUnits jobs resolvePackage dependencyExports units)
    reportPhase "resolve" resolveTime (show (length units) <> " " <> plural (length units) "unit")
    stopOnFailure loader [] (concatMap resolvedUnitErrors resolved) []
    -- Type check: every unit, in dependency order, against the interfaces
    -- of what it imports.
    let primIdentity = packagePrimIdentity resolvePackage dependencyExports
        -- Two packages can have a module with the same name, and a module can
        -- import both with package imports.
        dependencyTypes = Map.unionsWith (\left right -> mergeTcInterfaces (configMergeCheck config) [left, right]) (map checkedTypes dependencies)
        dependencyInstanceFacts = mergeTcInterfaces (configMergeCheck config) (map checkedInstanceFacts dependencies)
        dependencyInstanceProviders = Map.unionsWith Set.union (map checkedInstanceProviders dependencies)
    _ <- evaluate (rnf (dependencyTypes, dependencyInstanceFacts, dependencyInstanceProviders))
    (checked, typecheckTime, typecheckAllocated, typecheckUnitTimes) <-
      if frontendResolveOnly options then pure ([], 0, 0, []) else measureUnits (typecheckUnits jobs (frontendOnModule options name) config resolvePackage primIdentity dependencyTypes dependencyInstanceFacts dependencyInstanceProviders resolved)
    unless (frontendResolveOnly options) (reportPhase "typecheck" typecheckTime (checkerTime (sum (map snd typecheckUnitTimes))))
    stopOnFailure loader [] [] [diagnostic | unit <- checked, diagnostic@(_, Located _ TcDiagnostic {diagSeverity = TcError}) <- checkedUnitDiagnostics unit]
    let exposedNames = Set.fromList (HackageCabal.collectLibraryExposedModules gpd)
        ownExports =
          filterModuleExports
            (\moduleKey -> moduleKeyPackage moduleKey == resolvePackage && moduleKeyName moduleKey `Set.member` exposedNames)
            (mconcat (map resolvedUnitExports resolved))
        providers =
          Map.fromList
            [ (sourceModuleName source, interfaceInstanceProviders (checkedUnitInstanceInterface unit))
            | (resolvedOne, unit) <- zip resolved checked,
              source <- sourceUnitSources (resolvedUnit resolvedOne)
            ]
    evaluate (rnf ownExports)
    package <-
      evaluate
        CheckedPackage
          { checkedName = name,
            checkedVersion = version,
            checkedExports = ownExports,
            checkedTypes = Map.restrictKeys (Map.unions (map checkedUnitTypes checked) `Map.union` dependencyTypes) exposedNames,
            checkedInstanceFacts = mergeTcInterfaces (configMergeCheck config) (dependencyInstanceFacts : map checkedUnitOwnFacts checked),
            checkedInstanceProviders = Map.restrictKeys providers exposedNames
          }
    pure
      ( package,
        PhaseTimes
          { preprocessNs = preprocessTime,
            parseNs = parseTime,
            resolveNs = resolveTime,
            typecheckNs = typecheckTime,
            checkerNs = sum (map snd typecheckUnitTimes),
            resolveBytes = resolveAllocated,
            typecheckBytes = typecheckAllocated,
            unitNs = if frontendResolveOnly options then resolveUnitTimes else typecheckUnitTimes
          }
      )

packageNameAndVersion :: Cabal.Package -> (Text, Text)
packageNameAndVersion gpd =
  ( packageNameText (packageNameOf gpd),
    T.pack (showVersion (Cabal.packageVersion gpd))
  )

-- | Parse every source of the package, each on its own task, and force
-- the whole tree of each: the parser is lazy past the module header, and
-- the time of the rest belongs to this phase, not to the resolver.
parseModules :: Int -> FilePath -> FilePath -> DependencyVersions -> [HackageCabal.FileInfo] -> IO ([SourceModule], [[Diagnostic]])
parseModules jobs headerDirectory root versions files = do
  results <- mapM (const newEmptyTMVarIO) files
  let task order fileInfo result =
        Task
          { taskId = TaskId order,
            taskKind = TaskParse,
            taskOrder = order,
            taskDependencies = Set.empty,
            taskCost = 0,
            taskAction = endTask $ do
              (source, _, _) <- parseSource (hPutStrLn stderr) headerDirectory root versions fileInfo
              loaded <- sourceModuleLoad source
              evaluate (rnf (loadedModuleTree loaded, loadedModuleDiagnostics loaded))
              -- Keep the tree: the resolve phase must not parse again,
              -- or its time would include a parse.
              atomically (putTMVar result (source {sourceModuleLoad = pure loaded}, loadedModuleDiagnostics loaded))
          }
  _ <- runTaskGraph jobs (zipWith3 task [0 ..] files results)
  unzip <$> mapM (atomically . readTMVar) results

-- | Resolve every unit, each once the units it imports are resolved. The
-- second result is the time of each unit.
resolveUnits :: Int -> Package -> ModuleExports -> [SourceUnit] -> IO ([ResolvedSourceUnit], [Word64])
resolveUnits jobs resolvePackage dependencyExports units = do
  results <- unitResults units
  let task unit =
        unitTask TaskResolve unit $ do
          started <- stageClockNSec
          below <- readBelow results unit
          let availableExports = mconcat (map (resolvedUnitExports . fst) below) <> dependencyExports
          (_, packageModules) <- takePackageModuleUnits resolvePackage (sourceUnitSources unit)
          bootUnits <- takeUnitBootUnits resolvePackage (sourceUnitSources unit)
          let prepared = prepareUnitWithBoots availableExports bootUnits packageModules
              exports = preparedOwnExports prepared
              builtinScope = builtinFunctionScope resolvePackage (preparedVisibleExports prepared)
              result = resolvePreparedUnit builtinScope prepared
              errors = either failureErrors (const []) result
          -- The resolver annotates lazily: the exports alone would leave
          -- the bodies to the type checker's clock.
          _ <- evaluate (force exports)
          _ <- evaluate (rnf (map resolvedModuleSyntax (either failureModules resolvedModules result)))
          _ <- evaluate (length errors)
          ended <- stageClockNSec
          atomically (putTMVar (unitResult results unit) (ResolvedSourceUnit {resolvedUnit = unit, resolvedUnitExports = exports, resolvedUnitResult = result, resolvedUnitErrors = errors}, ended - started))
  _ <- runTaskGraph jobs (map task units)
  unzip <$> mapM (atomically . readTMVar . unitResult results) units

-- | Type check every unit, each once the units it imports are checked.
-- The second result is the time of each unit in the type checker. The
-- interfaces a unit sees are assembled exactly as an install assembles
-- them: the imported modules' interfaces, the instance closure of the
-- units below, and the instances of the dependency packages whose modules
-- it imports.
typecheckUnits ::
  Int ->
  (TcSyntax.Module -> IO ()) ->
  ModuleCompileConfig ->
  Package ->
  PackageId ->
  Map.Map Text TcInterface ->
  TcInterface ->
  Map.Map Text (Set.Set InstanceProvider) ->
  [ResolvedSourceUnit] ->
  IO ([CheckedUnit], [Word64])
typecheckUnits jobs onModule config resolvePackage primIdentity dependencyTypes dependencyInstanceFacts dependencyInstanceProviders resolvedUnits = do
  let units = map resolvedUnit resolvedUnits
      kinds = primKinds primIdentity
      supportTerms = typeLiteralSupportTerms primIdentity
      mergeCheck = configMergeCheck config
  results <- unitResults units
  let task resolvedOne =
        let unit = resolvedUnit resolvedOne
         in unitTask TaskTypeCheck unit $ do
              below <- map fst <$> readBelow results unit
              let sources = sourceUnitSources unit
                  unitNames = map sourceModuleName sources
                  importedNames = nub (concatMap sourceDependencyNames sources)
                  dependencyNames = [name | name <- nub (importedNames <> wiredInterfaceModules), name `notElem` unitNames]
                  availableTypes = Map.unions (map checkedUnitTypes below) `Map.union` dependencyTypes
                  externalProviders = Set.unions [Map.findWithDefault Set.empty name dependencyInstanceProviders | name <- dependencyNames]
                  externalInstanceInterface = selectInstanceProviders dependencyInstanceFacts externalProviders
                  importedInstanceInterface = mergeTcInterfaces TrustMergedFacts (externalInstanceInterface : map checkedUnitInstanceInterface below)
                  importedTypes =
                    mergeTcInterfaces
                      mergeCheck
                      (importedInstanceInterface : [interface | name <- dependencyNames, Just interface <- [Map.lookup name availableTypes]])
                  -- The frontend stops after name resolution when a unit
                  -- failed. Thus, the failure case checks no module.
                  -- A SOURCE import sees the facts of the boot file. A
                  -- module that a unit below checked has its real facts.
                  importedFacts = factEnvFromInterface importedTypes
                  checkedBelow = Set.fromList (concatMap (Map.keys . checkedUnitTypes) below)
                  bootFacts resolved =
                    Map.filterWithKey
                      (\(name, _) _ -> name `Set.notMember` checkedBelow)
                      (snd (typecheckImportedBoots (primTcConfig primIdentity) importedFacts resolved))
                  (checkedModules, newInterface) =
                    either
                      (const ([], emptyTcInterface))
                      (\resolved -> typecheckModuleSccWithFacts (primTcConfig primIdentity) (factEnvWithBoots (bootFacts resolved) importedFacts) resolved)
                      (resolvedUnitResult resolvedOne)
                  checkedInterface = shareTcInterface newInterface
                  diagnostics = [(unitLabel unit, diagnostic) | diagnostic <- concatMap tcModuleLocatedDiagnostics checkedModules]
                  completeInterface = mergeTcInterfaces mergeCheck [importedTypes, checkedInterface]
                  ownFacts = addReferencedFacts (typeLiteralKindTyCons kinds) supportTerms completeInterface (tcInterfaceInstanceFacts checkedInterface)
                  unitTypes = map (moduleTypeInterface kinds supportTerms (resolvedUnitExports resolvedOne) resolvePackage completeInterface) sources
                  checked =
                    CheckedUnit
                      { checkedUnitTypes = Map.fromList (zip unitNames unitTypes),
                        checkedUnitOwnFacts = ownFacts,
                        checkedUnitInstanceInterface = mergeTcInterfaces TrustMergedFacts [importedInstanceInterface, ownFacts],
                        checkedUnitDiagnostics = diagnostics
                      }
              -- The time of a unit is the time of the type checker alone. The
              -- phase also has the assembly of the interfaces.
              _ <- evaluate importedFacts
              started <- stageClockNSec
              _ <- evaluate (length diagnostics)
              -- Dependencies already forced their facts. Force only the new
              -- facts, then the strict maps that select and combine them.
              _ <- evaluate (force checkedInterface)
              ended <- stageClockNSec
              _ <- evaluate checked
              mapM_ onModule checkedModules
              atomically (putTMVar (unitResult results unit) (checked, ended - started))
  _ <- runTaskGraph jobs (map task resolvedUnits)
  unzip <$> mapM (atomically . readTMVar . unitResult results) units

-- | One result slot per unit, by unit identity.
unitResults :: [SourceUnit] -> IO (Map.Map UnitId (TMVar value))
unitResults units = Map.fromList <$> mapM (\unit -> (,) (sourceUnitId unit) <$> newEmptyTMVarIO) units

unitResult :: Map.Map UnitId (TMVar value) -> SourceUnit -> TMVar value
unitResult results unit =
  fromMaybe (error "missing unit result") (Map.lookup (sourceUnitId unit) results)

-- | The results of the units a unit imports, which the task graph has
-- finished before the unit's own task starts.
readBelow :: Map.Map UnitId (TMVar value) -> SourceUnit -> IO [value]
readBelow results unit =
  mapM (\dependency -> atomically (readTMVar (fromMaybe (error "missing unit result") (Map.lookup dependency results)))) (sourceUnitDependencies unit)

-- | A task of one phase for one unit, waiting on the same phase of the
-- units it imports.
unitTask :: TaskKind -> SourceUnit -> IO () -> Task
unitTask kind unit action =
  Task
    { taskId = unitTaskId (sourceUnitId unit),
      taskKind = kind,
      taskOrder = sourceUnitOrder unit,
      taskDependencies = Set.fromList (map unitTaskId (sourceUnitDependencies unit)),
      taskCost = 0,
      taskAction = endTask action
    }

unitTaskId :: UnitId -> TaskId
unitTaskId (UnitId order) = TaskId order

-- | Report the errors of a phase and exit, unless there are none.
stopOnFailure :: (FilePath -> IO DiagnosticSourceMap) -> [Diagnostic] -> [Located ResolveError] -> [(Text, Located TcDiagnostic)] -> IO ()
stopOnFailure loader parseDiagnostics resolveDiagnostics typeDiagnostics = do
  failure <- renderFrontendFailure loader parseDiagnostics resolveDiagnostics typeDiagnostics
  unless (null failure) $ do
    hFlush stdout
    hPutStrLn stderr failure
    exitFailure

timed :: IO value -> IO (value, Word64)
timed action = do
  start <- stageClockNSec
  value <- action
  end <- stageClockNSec
  pure (value, end - start)

-- | The result, the time, and the allocated bytes of an action. A full
-- collection runs before the action, thus the action does not pay for the
-- garbage of the work before it. The runtime counts the bytes at a
-- collection, thus a collection also runs before the last sample. Its time is
-- not in the result.
measured :: IO value -> IO (value, Word64, Word64)
measured action = do
  enabled <- getRTSStatsEnabled
  let allocated = if enabled then allocated_bytes <$> getRTSStats else pure 0
  performMajorGC
  before <- allocated
  (value, time) <- timed action
  when enabled performMajorGC
  after <- allocated
  pure (value, time, after - before)

-- | The part of the type check phase that is the type checker itself.
checkerTime :: Word64 -> String
checkerTime time = renderDuration time <> " in the type checker"

-- | Do the work of one phase for the units of a package a number of times.
-- The result is the results of the units, the minimum time, the minimum
-- allocation, and the label and the minimum time of each unit.
measuredUnits :: Int -> [Text] -> IO ([value], [Word64]) -> IO ([value], Word64, Word64, [(Text, Word64)])
measuredUnits iterations labels action = do
  runs <- replicateM iterations (measured action)
  let results = concat (take 1 [result | ((result, _), _, _) <- runs])
      time = minimum [runTime | (_, runTime, _) <- runs]
      allocated = minimum [bytes | (_, _, bytes) <- runs]
      unitTimes = zip labels (map minimum (transpose [times | ((_, times), _, _) <- runs]))
  -- A lazy part of these values keeps all the syntax trees of the package.
  evaluate (rnf (time, allocated, unitTimes))
  pure (results, time, allocated, unitTimes)

reportPhase :: String -> Word64 -> String -> IO ()
reportPhase phase nanoseconds detail = do
  putStrLn ("  " <> padRight 11 phase <> padLeft 10 (renderDuration nanoseconds) <> (if null detail then "" else "  " <> detail))
  hFlush stdout

reportTimes :: PhaseTimes -> IO ()
reportTimes times = do
  reportPhase "preprocess" (preprocessNs times) ""
  reportPhase "parse" (parseNs times) ""
  reportPhase "resolve" (resolveNs times) (allocation (resolveBytes times))
  reportPhase "typecheck" (typecheckNs times) (checkerTime (checkerNs times) <> "  " <> allocation (typecheckBytes times))
  where
    allocation bytes = if bytes == 0 then "" else show (bytes `div` 1000000) <> " MB allocated"

padRight :: Int -> String -> String
padRight width text = text <> replicate (width - length text) ' '

padLeft :: Int -> String -> String
padLeft width text = replicate (width - length text) ' ' <> text

plural :: Int -> String -> String
plural 1 noun = noun
plural _ noun = noun <> "s"

-- | A directory for what configure and the preprocessors write, gone when
-- the package is done.
withScratchDirectory :: (FilePath -> IO value) -> IO value
withScratchDirectory =
  bracket
    (getTemporaryDirectory >>= \temporary -> mkdtemp (temporary </> "aihc-dev-frontend-"))
    removeDirectoryRecursive
