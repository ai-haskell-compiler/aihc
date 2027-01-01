-- | The parse tasks, the partition task, and the unit tasks of the modules of
-- a package or an executable.
module Aihc.Cli.Install.ModuleTasks
  ( addModuleBuild,
    slotDependency,
    inProgressItem,
    canonicalPackageText,
    countSourceTokens,
  )
where

import Aihc.Cli.BuildStamp
  ( ModuleDigests (..),
    PackageDigests (..),
    newStampRoots,
    packageDigestsPath,
    usedPackages,
    writeRecord,
  )
import Aihc.Cli.Install.Backend (measureTime)
import Aihc.Cli.Install.PackageStamp (packageStampKey, reuseUnchangedUnits, writePackageStamp)
import Aihc.Cli.Install.Source
  ( byModuleLookupName,
    byModuleUnions,
    excerptSourceLoader,
    externalModuleKeys,
    withWiredModules,
    loadExcerptSources,
    ownModules,
    parseSource,
    primKinds,
    renderFrontendFailure,
    renderWarnings,
    sourceDependencies,
    sourceModuleUnitsWithReexports,
  )
import Aihc.Cli.Install.Types
  ( CompiledPackageModules (..),
    InstallLocations (..),
    InstallResult (..),
    InstallShared (..),
    InstalledPackage (..),
    ModuleBuild (..),
    ModuleCompileConfig (..),
    PackageSlot (..),
    PackageTaskContext (..),
    PreparedDependency (..),
    PreparedPackage (..),
    QuoteLibrary (..),
    ResolveUnitResult (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    TypeUnitResult (..),
    UnitRuntime (..),
    backendOptionsKey,
    frontendOptionsKey,
    implicitModules,
    reportLog,
    sourceName,
    unitLabel,
  )
import Aihc.Cli.Install.Units
  ( lookupRuntime,
    runBackendUnit,
    runDesugarUnit,
    runResolveUnit,
    runTypeUnit,
    unitFactsPath,
    writeFlatText,
  )
import Aihc.Cli.ModuleProvider
  ( newModuleProvider,
    writeTypeImports,
    providerModuleOrigin,
    providerPackageRoots,
    storePackage,
  )
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..), renderProgressItem)
import Aihc.Cli.StageReport
  ( Stage (..),
    addStageTime,
    newUnitClock,
    readUnitTimes,
    timeStage,
  )
import Aihc.Cli.TaskGraph
  ( NextTask (..),
    Task (..),
    TaskGraph,
    TaskId (..),
    TaskKind (..),
    addTasks,
    allocateTaskIds,
    endTask,
    packageTask,
  )
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningAction (..), reportAction, sourceImportWarnings)
import Aihc.Cli.WorkerSlots (withWorkerSlot, workerSlotCount)
import Aihc.Fc qualified as Fc
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Mixin (PackageMixin, PackageView (..), applyMixins, combineMixins, renderMixin)
import Aihc.Hackage.Package (mkPackageName, unPackageName)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Native.Emit (largeModuleParts)
import Aihc.PackagePlan (canonicalPackageName)
import Aihc.Parser.Syntax (Extension, ImportDecl (..), Module)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Parser.Token qualified as Token
import Aihc.Resolve
  ( Located (..),
    ModuleKey (..),
    Package (..),
    PackageId (..),
    SourceImport (..),
    lookupModuleExport,
    noModuleSource,
  )
import Aihc.Tc (TcDiagnostic (..), TcSeverity (..))
import Aihc.Th.Quote (moduleHasQuote, quoteImports, quoteLibraryModules)
import Aihc.Th.Splices (PackageFile (..), SpliceRequest (..), moduleHasTypedSplice, moduleSplices)
import Aihc.Util.Parallel (parallelMapIO)
import Control.Concurrent.MVar (readMVar)
import Control.Concurrent.STM (TMVar, atomically, newEmptyTMVarIO, putTMVar, readTMVar, takeTMVar)
import Control.DeepSeq (force)
import Control.Exception (ErrorCall (..), Handler (..), catches, evaluate, throwIO)
import Control.Monad (forM, forM_, unless)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, nub, partition)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.IO.Exception (IOException (..))
import System.Directory (makeAbsolute)
import System.FilePath (makeRelative, takeDirectory, (</>))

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

-- | The name of the package that a dependency resolves to.
canonicalPackageText :: Text -> Text
canonicalPackageText = T.pack . unPackageName . canonicalPackageName . mkPackageName . T.unpack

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
        packageTask
          order
          (moduleBuildPartitionTask build)
          (Set.fromList (map taskId parseTasks <> moduleBuildPartitionAfter build))
          (inItem (partitionModules graph shared build sourceSlots))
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
                      spliceRequestMixins = [(package, renderMixin mixin) | mixin@(package, _) <- moduleBuildMixins build],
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

-- | The dependencies of a module build. A build with the quote library
-- below its dependencies also sees that library when a module imports it.
-- It sees no other module of @aihc-internal@, as the component does not
-- depend on that package.
moduleBuildDependenciesFor :: ModuleBuild -> [SourceModule] -> IO [PreparedDependency]
moduleBuildDependenciesFor build sources = do
  dependencies <- mixDependencies (moduleBuildMixins build) <$> moduleBuildDependencies build
  case moduleBuildQuoteLibrary build of
    QuoteLibraryBelow below
      | any importsQuoteLibrary sources -> do
          library <- slotDependency below
          pure (dependencies <> [library {dependencyExposed = Set.fromList quoteLibraryModules}])
    _ -> pure dependencies
  where
    importsQuoteLibrary source = any ((`elem` quoteLibraryModules) . snd) (sourceModuleImports source)

-- | The mixins of the components that compile in a module build.
moduleBuildMixins :: ModuleBuild -> [PackageMixin]
moduleBuildMixins = combineMixins canonicalPackageText . HackageCabal.fileMixins . moduleBuildFiles

-- | The dependencies of a module build after its mixins.
mixDependencies :: [PackageMixin] -> [PreparedDependency] -> [PreparedDependency]
mixDependencies mixins dependencies =
  zipWith mixed dependencies (applyMixins implicitModules mixins (map viewOf dependencies))
  where
    viewOf dependency =
      PackageView
        { viewPackage = packageName (dependencyPackage dependency),
          viewUnit = packageIdText (packageId (dependencyPackage dependency)),
          viewModules = Set.toAscList (dependencyExposed dependency),
          viewReexports = dependencyReexports dependency
        }
    mixed dependency view = dependency {dependencyExposed = Set.fromList (viewModules view), dependencyReexports = viewReexports view}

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
        <*> newIORef Map.empty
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
            taskStoreKey = T.pack (moduleBuildOutputRoot build),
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
        packageTask
          order
          (moduleBuildFinishTask build)
          (Set.fromList
                ( concat [runtimeTypeTask runtime : concat [[runtimeDesugarTask runtime, runtimeBackendTask runtime] | not noCode] | runtime <- taskRuntimes]
                    <> moduleBuildFinishAfter build
                ))
          (inItem (finishModules build recordPackage runtimes parsed >>= moduleBuildFinished build))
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
