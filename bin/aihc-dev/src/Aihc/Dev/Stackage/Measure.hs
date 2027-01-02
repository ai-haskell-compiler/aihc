-- | Run the compiler over a corpus on one core, one module group at a time.
--
-- The process works through the packages in dependency order. It writes the
-- interfaces of each module group to the disk, in the form of an aihc
-- store. A package reads the interfaces of the packages below it from the
-- disk one time, and it keeps them until the package is complete. Then the
-- next package starts with no interface in memory.
--
-- The phases after the type checker are the steps of an install at @-O1@,
-- which compiles each module alone. They write the optimizer interfaces and
-- the objects. Nothing reads an object, thus it goes away at once.
--
-- The process has no protection from a module group that does not end or
-- that uses all the memory. "Aihc.Dev.Stackage" supervises it, and starts it
-- again after such a module group.
module Aihc.Dev.Stackage.Measure
  ( measureCorpus,
    selectPackages,
  )
where

import Aihc.Cli.BuildStamp (ModuleDigests (..), PackageDigests (..), TypeDigests (..), packageDigestsPath, readStamp, writeRecord)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install
  ( FcModule (..),
    InterfaceReader (..),
    LowerTimings (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    SourceBoot (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    UnitFacts (..),
    UnitId (..),
    aliasedExports,
    compileFcModules,
    completeInstanceFacts,
    desugarCheckedModules,
    ImportedModules (..),
    importCanBeLocal,
    importedModuleExports,
    unitBuiltins,
    findImportedModules,
    withWiredModules,
    externalTypedFacts,
    importedModuleReaches,
    interfaceInstanceProviders,
    isPrivateValue,
    moduleOutputPaths,
    newModuleCompileConfig,
    noLiveProbe,
    optimizeUnitFcModules,
    ownModules,
    preparePackageUnit,
    implicitModules,
    primKinds,
    readUnitInterfaces,
    sourceDependencies,
    sourceModuleUnitsWithReexports,
    takePackageModuleUnits,
    takeUnitBootUnits,
    unitDesugarConfigs,
    unitDesugarFacts,
    unitFactsPath,
    unitLabel,
    unitUniqueBase,
    writeArtifact,
    writeTypeArtifact,
  )
import Aihc.Cli.ModuleProvider (ModuleFacts (..), ModuleProvider, PackageLocator, PackageSource, ResolvedModuleFacts (..), ResolvedModules (..), groupReaches, importedFactEnv, makeModuleFacts, moduleNameDirectory, newModuleProvider, newProviderCache, providerPackagesOf, reachModules, reachOrigin, storePackage, writePackageImports)
import Aihc.Cli.StageReport (stageClockNSec)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), encodeTypeArtifactParts)
import Aihc.Dev.Stackage.Corpus
import Aihc.Doc.Table (emptyModuleDocs)
import Aihc.Fc qualified as Fc
import Aihc.Hackage.Mixin (PackageView (..), applyMixins)
import Aihc.Native (NativeTarget, OptimizationLevel (O1))
import Aihc.Native.Emit (ModuleParts, largeModuleParts)
import Aihc.Native.Template (newTemplateCache)
import Aihc.PackagePlan.Source (interfaceParserConfig, parseInterfaceSourceWithErrors)
import Aihc.Parser.Instances.NFData ()
import Aihc.Parser.Syntax (Extension (ImplicitPrelude), ImportDecl (..), Module (..), SourceSpan)
import Aihc.Prim.Wiring (primTcConfig)
import Aihc.Resolve (Located (..), ModuleExports, Package (..), PackageId (..), ResolveError (..), ResolveFailure (failureErrors), ResolvedModule (..), ResolvedUnit, SourceLocation (..), mkModuleSource, preparedOwnExports, resolvedBoots, resolvedModules)
import Aihc.Tc (MergeCheck (..), TcConfig (tcConfigDerivingTables), TcDiagnostic (..), TcInterface, TcModuleIdentity (..), TcSeverity (..), addInstanceFacts, comparedInstanceFacts, emptyTcInterface, factEnvWithBoots, mergeTcInterfaces, partitionTcInterfaceByModule, renderTcErrorKind, tcInterfaceInstanceFacts, tcModuleLocatedDiagnostics, typecheckImportedBoots, typecheckModuleSccWithFacts)
import Aihc.Tc.Share (PublishedInterface (..), publishTcInterface)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Th.Prepare (resolveUnitQuotes)
import Aihc.Th.Quote (quoteImports, quoteLibraryModules)
import Control.DeepSeq (force, rnf)
import Control.Exception (SomeAsyncException, SomeException, displayException, evaluate, fromException, throwIO, try)
import Control.Monad (foldM, foldM_, forM, forM_, void, when, zipWithM_)
import Data.ByteString.Lazy qualified as BL
import Data.Containers.ListUtils (nubOrd)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import System.FilePath (replaceExtension, takeDirectory, takeExtension, (</>))
import System.IO (Handle, IOMode (AppendMode), hFlush, hSetEncoding, utf8, withFile)

-- | What a package above needs to know of a finished package. The value has
-- names only. The interfaces stay on the disk.
data Finished = Finished
  { finishedPackage :: !CorpusPackage,
    finishedDirectory :: !FilePath,
    -- | The same directory as a source of interfaces.
    finishedSource :: !PackageSource,
    -- | The modules whose interfaces are on the disk.
    finishedModules :: !(Set Text),
    -- | The exposed modules that have an interface, and the other exposed
    -- modules. Each package above reads the two lists.
    finishedExposed :: ![Text],
    finishedMissing :: ![Text]
  }

-- | The finished packages by name, and the place of each package unit. Each
-- package adds itself to the two maps. A new map of all the places for each
-- package makes the time quadratic in the number of packages.
data FinishedPackages = FinishedPackages
  { finishedByName :: !(Map Text Finished),
    finishedLocator :: !PackageLocator
  }

noFinishedPackages :: FinishedPackages
noFinishedPackages = FinishedPackages Map.empty Map.empty

-- | Add a package with the directory and the modules of its interfaces.
addFinished :: CorpusPackage -> FilePath -> Set Text -> FinishedPackages -> FinishedPackages
addFinished package directory modules (FinishedPackages names locator) =
  rnf exposed `seq`
    rnf missing `seq`
      FinishedPackages
        (Map.insert (corpusName package) (finishedWith exposed missing) names)
        (Map.insert (PackageId (corpusIdentity package)) source locator)
  where
    source = storePackage directory
    finishedWith = Finished package directory source modules
    -- A package can expose its own module with a different name. Thus, the
    -- test needs the package itself.
    own = finishedWith [] []
    (exposed, missing) = partition (finishedHas (Map.insert (corpusName package) own names) own) (corpusExposed package)

-- | What the module groups of one package share.
data PackageContext = PackageContext
  { contextPhase :: !Phase,
    contextCorpus :: !CorpusPackage,
    contextPackage :: !Package,
    contextDirectory :: !FilePath,
    -- | 'contextDirectory' as a text, for the paths of the artifacts.
    contextDirectoryKey :: !Text,
    contextProvider :: !ModuleProvider,
    contextPrimitive :: !PackageId,
    contextEvents :: !(Event -> IO ()),
    contextFailures :: !FilePath,
    -- | The modules that no unit can import, because an earlier phase, a
    -- run before this one, or the preparation did not accept them.
    contextUnavailable :: !(Set Text),
    -- | A dependency is not in the corpus. Then an import with no module can
    -- be an import from that dependency.
    contextIncomplete :: !Bool,
    contextNumbers :: !(Map Text (Int, Int)),
    -- | What the phases after the type checker need. A run that stops
    -- before them has nothing here.
    contextBackend :: !(Maybe Backend)
  }

-- | What the phases after the type checker need for a package.
data Backend = Backend
  { backendConfig :: !ModuleCompileConfig,
    backendParts :: !ModuleParts
  }

-- | A module group that the package completed: what the groups above it
-- import from it.
data UnitResult = UnitResult
  { resultUnit :: !SourceUnit,
    resultExports :: !ModuleExports,
    resultFacts :: !(Maybe UnitFacts),
    resultDigests :: !(Map Text ModuleDigests)
  }

-- | The groups that a package completed, and the names of their modules.
data CompletedUnits = CompletedUnits
  { completedResults :: !(Map UnitId UnitResult),
    completedModules :: !(Set Text)
  }

-- | Run the phase over the corpus. The process continues from the last
-- complete package of the events file.
measureCorpus :: Phase -> NativeTarget -> StatePaths -> [Text] -> IO ()
measureCorpus phase target paths selection = do
  corpus <- readCorpus (stateIndex paths)
  failures <- readFailures (stateFailures paths)
  earlier <- readEvents (stateEvents paths)
  let hidden = Map.fromListWith Set.union [(failurePackage failure, Set.fromList (failureModules failure)) | failure <- failures, failureHides phase failure]
      complete = Set.fromList [package | PackageFinished package _ <- earlier]
  createDirectoryIfMissing True (stateRun paths)
  config <-
    if phase > PhaseTypecheck
      then do
        caches <- newCommandCaches
        Just <$> newModuleCompileConfig caches target (stateRun paths </> "store") False O1
      else pure Nothing
  withFile (stateEvents paths) AppendMode $ \events -> do
    hSetEncoding events utf8
    foldM_ (step config events hidden complete) noFinishedPackages (selectPackages selection corpus)
    writeEvent events RunFinished
  where
    step config events hidden complete finished package = do
      let identity = corpusIdentity package
          directory = stateRun paths </> "interfaces" </> T.unpack identity
      done <-
        if identity `Set.member` complete
          then maybe Set.empty (Map.keysSet . packageDigestsModules) <$> readStamp (packageDigestsPath directory)
          else do
            -- An earlier process can have stopped in this package.
            partial <- doesDirectoryExist directory
            if partial then removeDirectoryRecursive directory else pure ()
            createDirectoryIfMissing True directory
            writeEvent events (PackageStarted identity)
            clock <- newClock
            modules <- measurePackage clock phase config paths (writeEvent events) (Map.findWithDefault Set.empty identity hidden) finished directory package
            writeEvent events . PackageFinished identity =<< takeCost clock
            pure modules
      let summary = package {corpusModules = []}
      -- The names must not keep the interfaces of the package.
      evaluate (rnf done)
      pure $! addFinished summary directory done finished

readEvents :: FilePath -> IO [Event]
readEvents path = do
  exists <- doesFileExist path
  if exists then mapMaybe parseEvent . T.lines <$> readText path else pure []

writeEvent :: Handle -> Event -> IO ()
writeEvent events event = TIO.hPutStr events (renderEvent event) >> hFlush events

-- | The given packages and the packages below them, or all packages.
selectPackages :: [Text] -> [CorpusPackage] -> [CorpusPackage]
selectPackages [] corpus = corpus
selectPackages names corpus = filter ((`Set.member` wanted) . corpusName) corpus
  where
    -- The dependencies of a package are before it.
    wanted = foldr (\package found -> if corpusName package `Set.member` found then found <> Set.fromList (corpusDependencies package) else found) (Set.fromList names) corpus

-- | Run the phase over one package. The result is the modules whose
-- interfaces are on the disk. The clock gets the cost that belongs to no
-- module group.
measurePackage :: Clock -> Phase -> Maybe ModuleCompileConfig -> StatePaths -> (Event -> IO ()) -> Set Text -> FinishedPackages -> FilePath -> CorpusPackage -> IO (Set Text)
measurePackage clock phase config paths events hidden FinishedPackages {finishedByName = finished, finishedLocator = locator} directory corpus = do
  let resolvePackage = Package (corpusName corpus) (PackageId (corpusIdentity corpus))
      problems = Set.fromList (mapMaybe problemModule (corpusProblems corpus))
      -- The expansion of a splice runs code. The parser reads a splice, but
      -- the later phases need its result.
      spliced = Set.fromList [corpusModuleName modu | phase > PhaseParse, modu <- corpusModules corpus, corpusModuleSplices modu]
      unavailable = Set.unions [hidden, problems, spliced]
      (left, modules) = partitionModules unavailable (corpusModules corpus)
      dependencies = [found | name <- corpusDependencies corpus, Just found <- [Map.lookup name finished]]
      broken = any (any (not . isJust . problemModule) . corpusProblems . finishedPackage) dependencies
      numbers = Map.fromList [(corpusModuleName modu, (corpusModuleBytes modu, corpusModuleTokens modu)) | modu <- corpusModules corpus]
  forM_ (Map.toList (Map.fromListWith (+) ([(reasonOf hidden modu, 1) | modu <- left] <> [("not in the corpus", 1) | _ <- Set.toList problems]))) $ \(reason, count) ->
    events (UnitSkipped (corpusIdentity corpus) count reason)
  provider <- charge clock resolvePackageCost $ packageProvider corpus resolvePackage directory finished locator dependencies
  -- An install shares the templates of the machine code between its packages.
  -- Here each package has its own, as it has its own interfaces. Thus the
  -- cost of a package does not depend on the selected packages.
  backend <- forM config $ \found -> Backend found . largeModuleParts 1 id . Just <$> newTemplateCache
  let context =
        PackageContext
          { contextPhase = phase,
            contextCorpus = corpus,
            contextPackage = resolvePackage,
            contextDirectory = directory,
            contextDirectoryKey = T.pack directory,
            contextProvider = provider,
            contextPrimitive = primitiveOf resolvePackage dependencies,
            contextEvents = events,
            contextFailures = stateFailures paths,
            contextUnavailable =
              Set.unions
                [ unavailable,
                  Set.fromList (concatMap finishedMissing dependencies),
                  Map.keysSet (Map.filter (not . originalHas finished) (externalReexports corpus))
                ],
            contextIncomplete = broken || not (null (corpusAbsent corpus)) || length dependencies /= length (corpusDependencies corpus),
            contextNumbers = numbers,
            contextBackend = backend
          }
  if phase == PhaseParse
    then Set.empty <$ mapM_ (parseOnly context) modules
    else do
      loaded <- charge clock parseCost $ mapM (loadModule clock context) modules
      units <- charge clock resolvePackageCost $ do
        let sources = [source | Just source <- loaded]
            units = sourceModuleUnitsWithReexports (packageName resolvePackage) (corpusAliases corpus) sources
        units <$ evaluate (sum (map (length . sourceUnitSources) units))
      events . PackagePrepared (corpusIdentity corpus) =<< takeCost clock
      let moduleUnits = Map.fromList [(sourceModuleName source, sourceUnitId unit) | unit <- units, source <- sourceUnitSources unit]
      results <- foldM (measureUnit clock context moduleUnits) (CompletedUnits Map.empty Set.empty) units
      let digests = Map.unions (map resultDigests (Map.elems (completedResults results)))
      charge clock resolvePackageCost $ writeRecord (packageDigestsPath directory) (PackageDigests digests)
      -- An install writes this file for the consumers of the package also.
      when (phase >= PhaseTypecheck) . charge clock typecheckCost $
        writePackageImports directory (packageId resolvePackage) Set.empty [(map sourceModuleName (sourceUnitSources unit), unitFactsPath unit) | unit <- map resultUnit (Map.elems (completedResults results))]
      pure (Map.keysSet digests)
  where
    reasonOf known modu
      | corpusModuleName modu `Set.member` known = "known failure"
      | otherwise = "Template Haskell splice"
    partitionModules bad = foldr (\modu (out, kept) -> if corpusModuleName modu `Set.member` bad then (modu : out, kept) else (out, modu : kept)) ([], [])

-- | Whether the interface of an exposed module is on the disk. A reexport
-- has its interface in the package that defines the module.
finishedHas :: Map Text Finished -> Finished -> Text -> Bool
finishedHas finished found name =
  case Map.lookup name (corpusReexports (finishedPackage found)) of
    Nothing -> name `Set.member` finishedModules found
    Just original -> originalHas finished original

-- | Whether the interface of the original module of a reexport is on the
-- disk. The original has the unit id of its package.
originalHas :: Map Text Finished -> (Text, Text) -> Bool
originalHas finished (unit, original) =
  any (\found -> corpusIdentity (finishedPackage found) == unit && original `Set.member` finishedModules found) (Map.lookup (T.dropEnd 1 (fst (T.breakOnEnd "-" unit))) finished)

-- | The reexports of modules of other packages. The modules of the package
-- see them.
externalReexports :: CorpusPackage -> Map Text (Text, Text)
externalReexports corpus = Map.filter ((/= corpusIdentity corpus) . fst) (corpusReexports corpus)

-- | The unit id of the primitive package.
primitiveOf :: Package -> [Finished] -> PackageId
primitiveOf own dependencies
  | packageName own == "aihc-prim" = packageId own
  | otherwise =
      case [PackageId (corpusIdentity (finishedPackage found)) | found <- dependencies, corpusName (finishedPackage found) == "aihc-prim"] of
        identity : _ -> identity
        [] -> PackageId "aihc-prim"

-- | A provider with an empty cache. It reads the interfaces of the finished
-- packages from the disk, and it keeps each interface while the package
-- uses the provider.
packageProvider :: CorpusPackage -> Package -> FilePath -> Map Text Finished -> PackageLocator -> [Finished] -> IO ModuleProvider
packageProvider corpus resolvePackage directory finished locator dependencies = do
  cache <- newProviderCache
  let primitive = primitiveOf resolvePackage dependencies
      viewOf found =
        PackageView
          { viewPackage = corpusName (finishedPackage found),
            viewUnit = corpusIdentity (finishedPackage found),
            viewModules = finishedExposed found,
            viewReexports = corpusReexports (finishedPackage found)
          }
      views = applyMixins implicitModules (corpusMixins corpus) (map viewOf dependencies)
      source found view =
        ( Package (viewPackage view) (PackageId (viewUnit view)),
          viewModules view,
          viewReexports view,
          finishedSource found
        )
      -- A module with a quote imports the quote library. The text of a flat
      -- module can also import it, for a quote that the text has as code.
      quoteLibrary =
        [ source found (viewOf found) {viewModules = filter (finishedHas finished found) quoteLibraryModules}
        | corpusQuoteLibraryBelow corpus,
          Just found <- [Map.lookup "aihc-internal" finished]
        ]
      external = Map.filter (originalHas finished) (externalReexports corpus)
  newModuleProvider
    (Fc.factIndex (primKinds primitive) primitive)
    cache
    locator
    ( zipWith source dependencies views
        <> quoteLibrary
        <> [(resolvePackage, Map.keys external, external, storePackage directory) | not (Map.null external)]
    )

-- | The clocks of one module group, or of the work of a package that
-- belongs to no module group.
newtype Clock = Clock (IORef UnitCost)

newClock :: IO Clock
newClock = Clock <$> newIORef mempty

-- | The cost since the start of the clock, or since the last use of this
-- function.
takeCost :: Clock -> IO UnitCost
takeCost (Clock cost) = readIORef cost <* writeIORef cost mempty

addCost :: Clock -> UnitCost -> IO ()
addCost (Clock cost) more = modifyIORef' cost (<> more)

-- | Run an action, and add its CPU time to the cost of the clock.
-- The action must make the values that it measures. The optimizer can
-- evaluate a value from outside the action before the clock starts.
charge :: Clock -> (Word64 -> UnitCost) -> IO value -> IO value
charge clock toCost action = do
  started <- stageClockNSec
  result <- try action
  ended <- stageClockNSec
  addCost clock (toCost (ended - started))
  either (throwIO :: SomeException -> IO value) pure result
{-# NOINLINE charge #-}

parseCost, resolveCost, resolvePackageCost, typecheckCost, desugarCost, optimizeCost, codegenCost :: Word64 -> UnitCost
parseCost time = mempty {costParse = time}
resolveCost time = mempty {costResolve = time}
resolvePackageCost time = mempty {costResolve = time, costResolvePackage = time}
typecheckCost time = mempty {costTypecheck = time}
desugarCost time = mempty {costDesugar = time}
optimizeCost time = mempty {costOptimize = time}
codegenCost time = mempty {costCodegen = time}

-- | The parts of a phase. The clock of the phase also runs during these
-- actions, thus they add nothing to the cost of the phase.
readSourceCost, parseImportsCost, resolveReadCost, resolveWriteCost, typecheckReadCost, typecheckWriteCost, optimizeReadCost :: Word64 -> UnitCost
readSourceCost time = mempty {costParseRead = time}
parseImportsCost time = mempty {costParseImports = time}
resolveReadCost time = mempty {costResolveRead = time}
resolveWriteCost time = mempty {costResolveWrite = time}
typecheckReadCost time = mempty {costTypecheckRead = time}
typecheckWriteCost time = mempty {costTypecheckWrite = time}
optimizeReadCost time = mempty {costOptimizeRead = time}

-- | Why a module group stopped.
data Stop = Stop !Phase !Text !Text

-- | Run the phases of one module group. A failure goes to the file of the
-- known failures at once, because the process can stop later.
runUnit :: PackageContext -> Text -> [Text] -> (Clock -> (Phase -> IO ()) -> IO (Either Stop result)) -> IO (Maybe result)
runUnit context label modules action = do
  let identity = corpusIdentity (contextCorpus context)
      count = length modules
      sizes = [Map.findWithDefault (0, 0) name (contextNumbers context) | name <- modules]
  clock <- newClock
  current <- newIORef PhaseParse
  let enter phase = do
        writeIORef current phase
        contextEvents context (UnitStarted phase identity label)
  enter PhaseParse
  outcome <- try (action clock enter)
  spent <- takeCost clock
  phase <- readIORef current
  let failed (Stop stopPhase kind message) = do
        appendFailure (contextFailures context) (Failure stopPhase identity modules kind message)
        contextEvents context (UnitFailed identity label count spent)
        pure Nothing
  case outcome of
    Right (Right result) -> do
      contextEvents context (UnitFinished identity label count (sum (map fst sizes)) (sum (map snd sizes)) spent)
      pure (Just result)
    Right (Left stop) -> failed stop
    Left failure
      | Just asynchronous <- fromException failure -> throwIO (asynchronous :: SomeAsyncException)
      | otherwise -> do
          -- The message can also throw.
          message <- try (evaluate (force (oneLine (T.pack (displayException (failure :: SomeException))))))
          failed (Stop phase "exception" (either (\problem -> const "the message of the exception failed" (problem :: SomeException)) id message))

-- | Parse a module and its boot file, and force their full trees.
parseOnly :: PackageContext -> CorpusModule -> IO ()
parseOnly context modu = do
  text <- readText (corpusModuleText modu)
  _ <- evaluate text
  boot <- forM (corpusModuleBoot modu) $ \(path, extensions) -> (,) extensions <$> (readText path >>= evaluate)
  void . runUnit context (corpusModuleName modu) [corpusModuleName modu] $ \clock _ ->
    charge clock parseCost $ do
      errors <- forM ((corpusModuleFile modu, (corpusModuleExtensions modu, text)) : [(bootFileName modu, found) | found <- maybeToList boot]) $ \(file, (extensions, source)) -> snd <$> parseAll file extensions source
      parseOutcome (concat errors)

-- | The name of the boot file of a module for the messages.
bootFileName :: CorpusModule -> FilePath
bootFileName modu = replaceExtension file (if takeExtension file == ".lhs" then "lhs-boot" else "hs-boot")
  where
    file = corpusModuleFile modu

-- | Parse a text, and force its full tree.
parseAll :: FilePath -> [Extension] -> Text -> IO (Module, [(SourceSpan, Text)])
parseAll file extensions text = do
  let (_, errors, _, tree) = parseInterfaceSourceWithErrors file extensions text
  evaluate (rnf tree)
  pure (tree, errors)

parseOutcome :: [(SourceSpan, Text)] -> IO (Either Stop ())
parseOutcome errors = do
  _ <- evaluate (length errors)
  pure $ case errors of
    [] -> Right ()
    (_, message) : _ -> Left (Stop PhaseParse "error" message)

-- | Read the imports of a module. The load of the module parses it.
loadModule :: Clock -> PackageContext -> CorpusModule -> IO (Maybe SourceModule)
loadModule clock context modu = do
  (text, boot) <- charge clock readSourceCost $ do
    text <- evaluate =<< readText (corpusModuleText modu)
    boot <- forM (corpusModuleBoot modu) $ \(path, extensions) -> (,) extensions <$> (evaluate =<< readText path)
    pure (text, bootOf <$> boot)
  result <- try . charge clock parseImportsCost $ do
    forM_ boot (evaluate . rnf . sourceBootImports)
    evaluate (importsOf file (corpusModuleExtensions modu) text)
  case result of
    Left failure
      | Just asynchronous <- fromException failure -> throwIO (asynchronous :: SomeAsyncException)
      | otherwise -> Nothing <$ report (T.pack (displayException (failure :: SomeException)))
    Right imports -> do
      let quoted = if corpusModuleQuotes modu then quoteImports else []
      Just
        <$> evaluate
          SourceModule
            { sourceModulePath = corpusModuleText modu,
              sourceModuleFileName = file,
              sourceModuleSize = corpusModuleBytes modu,
              sourceModuleParseNs = 0,
              sourceModuleTextSize = corpusModuleBytes modu,
              sourceModuleTokens = corpusModuleTokens modu,
              sourceModuleHash = "",
              sourceModuleLoad = do
                tree <- parsed file (corpusModuleExtensions modu) text
                pure
                  LoadedModule
                    { loadedModuleTree = tree {moduleImports = moduleImports tree <> quoted},
                      loadedModuleSource = sourceOf file (corpusModuleExtensions modu) text,
                      loadedModuleDiagnostics = [],
                      loadedModuleWarnings = []
                    },
              sourceModuleName = corpusModuleName modu,
              sourceModuleDirectory = moduleNameDirectory (corpusModuleName modu),
              sourceModuleImports = nubOrd (importPairs imports <> importPairs quoted),
              sourceModuleSourceImports = sourceImports imports,
              sourceModuleBoot = boot,
              sourceModuleImportedBoots = [],
              sourceModuleExtensions = corpusModuleExtensions modu,
              sourceModuleIgnoreAsserts = Nothing,
              sourceModuleUnboxStrictFields = False,
              sourceModuleUnoptimized = False,
              sourceModuleWarningOptions = [],
              sourceModuleDocs = \_ _ -> emptyModuleDocs,
              sourceModuleSpliceRequest = Nothing
            }
  where
    file = corpusModuleFile modu
    bootFile = bootFileName modu
    parsed path extensions text = do
      (tree, errors) <- parseAll path extensions text
      parseOutcome errors >>= either (\(Stop _ _ message) -> ioError (userError (T.unpack message))) pure
      pure tree
    sourceOf path extensions = mkModuleSource (interfaceParserConfig path extensions)
    importPairs imports = [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- imports]
    sourceImports imports = [importDeclModule importDecl | importDecl <- imports, isJust (importDeclSourcePragma importDecl)]
    bootOf (extensions, text) =
      let imports = importsOf bootFile extensions text
       in SourceBoot
            { sourceBootModuleName = corpusModuleName modu,
              sourceBootFileName = bootFile,
              sourceBootHash = "",
              sourceBootImports = importPairs imports <> [(Nothing, "Prelude") | ImplicitPrelude `elem` extensions],
              sourceBootSourceImports = sourceImports imports,
              sourceBootExtensions = extensions,
              sourceBootUnboxStrictFields = False,
              sourceBootLoad = do
                tree <- parsed bootFile extensions text
                pure (tree, sourceOf bootFile extensions text)
            }
    report message = do
      let identity = corpusIdentity (contextCorpus context)
      appendFailure (contextFailures context) (Failure PhaseParse identity [corpusModuleName modu] "error" message)
      contextEvents context (UnitFailed identity (corpusModuleName modu) 1 mempty)
    importsOf path extensions text =
      let ((_, imports), _, _, _) = parseInterfaceSourceWithErrors path extensions text
       in force imports

-- | Resolve one module group, and run the later phases of the run on it. The
-- map has the group of each module of the package. The clock is the clock of
-- the package.
measureUnit :: Clock -> PackageContext -> Map Text UnitId -> CompletedUnits -> SourceUnit -> IO CompletedUnits
measureUnit packageClock context moduleUnits completed unit = do
  skipped <- charge packageClock resolvePackageCost (evaluate blocked)
  if skipped
    then do
      contextEvents context (UnitSkipped (corpusIdentity corpus) (length sources) "blocked by a failure below")
      pure completed
    else do
      result <- runUnit context (unitLabel unit) unitNames $ \clock enter -> do
        resolved <- resolveStep context clock enter below unit
        case resolved of
          Left stop -> pure (Left stop)
          Right (ResolvedStep available exports tree)
            | contextPhase context == PhaseResolve ->
                pure (Right (UnitResult unit exports Nothing digests))
            | otherwise -> do
                enter PhaseTypecheck
                checked <- typecheckStep context clock done below unit exports tree
                case checked of
                  Left stop -> pure (Left stop)
                  Right (facts, checkedUnit) -> do
                    forM_ (contextBackend context) $ \backend ->
                      backendSteps context backend moduleUnits clock enter unit available exports checkedUnit
                    pure (Right (UnitResult unit exports (Just facts) digests))
      pure (maybe completed (\found -> CompletedUnits (Map.insert (sourceUnitId unit) found done) (foldr Set.insert (completedModules completed) unitNames)) result)
  where
    done = completedResults completed
    corpus = contextCorpus context
    sources = sourceUnitSources unit
    unitNames = map sourceModuleName sources
    -- Nothing compares the digests, because each run makes all interfaces.
    digests = Map.fromList [(name, ModuleDigests "" (TypeDigests "" "")) | name <- unitNames]
    below = [found | dependency <- sourceUnitDependencies unit, Just found <- [Map.lookup dependency done]]
    imported = concatMap sourceDependencies sources
    provided (qualifier, name) =
      name `elem` unitNames
        || isLocal qualifier name
        || any (\package -> maybe True (`elem` ["this", packageName package]) qualifier) (providerPackagesOf (contextProvider context) name)
    -- An alias has an interface when its original module has one.
    providedAlias (qualifier, name) = maybe False (\original -> provided (qualifier, original) || isLocal qualifier original) (Map.lookup name (corpusAliases corpus))
    isLocal qualifier name = importCanBeLocal (packageName (contextPackage context)) qualifier && name `Set.member` completedModules completed
    originalOf name = Map.findWithDefault name name (corpusAliases corpus)
    -- A module with no interface blocks the group. An import of a module
    -- that no package has is an error of the group, and the resolver
    -- reports it.
    blocked =
      length below /= length (sourceUnitDependencies unit)
        || or [originalOf name `Set.member` contextUnavailable context || contextIncomplete context | dependency@(_, name) <- imported, not (provided dependency), not (providedAlias dependency)]

-- | The imports of a module group with the modules that the compiler uses
-- itself.
unitDependencies :: SourceUnit -> [(Maybe Text, Text)]
unitDependencies unit = withWiredModules (concatMap sourceDependencies (sourceUnitSources unit))

-- | The exports that a module group can see, its own exports, and its tree.
data ResolvedStep = ResolvedStep !ModuleExports !ModuleExports !ResolvedUnit

resolveStep :: PackageContext -> Clock -> (Phase -> IO ()) -> [UnitResult] -> SourceUnit -> IO (Either Stop ResolvedStep)
resolveStep context clock enter below unit = do
  packageModules <- charge clock parseCost $ do
    (_, found) <- takePackageModuleUnits package sources
    evaluate (length found)
    pure found
  bootUnits <- charge clock parseCost (takeUnitBootUnits package sources)
  enter PhaseResolve
  charge clock resolveCost $ do
    visible <- charge clock resolveReadCost $ do
      found <- findImportedModules provider package unitNames (concatMap sourceDependencies sources)
      -- An install reads the exports of a wired module only when a unit
      -- needs them. Then the time of the read belongs to the resolver.
      forM_ (resolvedModulesFacts (importedModulesOwn found)) (evaluate . resolvedModuleScope . snd)
      pure found
    let available = aliasedExports package aliases (mconcat (map resultExports below) <> importedModuleExports visible)
        prepared = preparePackageUnit package aliases available bootUnits packageModules
        exports = preparedOwnExports prepared
        modulesBelow = concatMap (map sourceModuleName . sourceUnitSources . resultUnit) below
        wired = unitBuiltins package (modulesBelow <> Map.keys aliases) visible prepared
        outcome = resolveUnitQuotes Nothing wired prepared
    evaluate (rnf exports)
    -- The resolver is lazy. The names in the bodies belong to its time.
    evaluate (either (const ()) (\resolved -> rnf (map resolvedModuleSyntax (resolvedModules resolved <> resolvedBoots resolved))) outcome)
    evaluate (either (length . failureErrors) (const 0) outcome)
    case outcome of
      Left failure -> pure (Left (Stop PhaseResolve "error" (maybe "name resolution failed" resolveMessage (firstOf (failureErrors failure)))))
      Right resolved -> do
        charge clock resolveWriteCost . forM_ sources $ \source ->
          writeArtifact (const (pure ())) exports package (contextDirectoryKey context) source
        pure (Right (ResolvedStep available exports resolved))
  where
    package = contextPackage context
    provider = contextProvider context
    aliases = corpusAliases (contextCorpus context)
    sources = sourceUnitSources unit
    unitNames = map sourceModuleName sources
    resolveMessage (Located at problem) = located' at <> T.pack (resolveErrorMessage problem) <> " " <> resolveErrorName problem

firstOf :: [value] -> Maybe value
firstOf values = case values of
  [] -> Nothing
  first : _ -> Just first

located' :: Maybe SourceLocation -> Text
located' at = maybe "" (\place -> locationSourceName place <> ":" <> T.pack (show (locationStartLine place)) <> ": ") at

-- | What the desugarer takes from the type checker.
data CheckedUnit = CheckedUnit
  { checkedUnitModules :: ![TcSyntax.Module],
    checkedUnitInterface :: !TcInterface,
    -- | The field is lazy, because only the desugarer needs the tables.
    checkedUnitFacts :: Fc.DesugarFacts
  }

-- | Type check a module group as an install does. See
-- 'Aihc.Cli.Install.checkTypeUnit'.
typecheckStep :: PackageContext -> Clock -> Map UnitId UnitResult -> [UnitResult] -> SourceUnit -> ModuleExports -> ResolvedUnit -> IO (Either Stop (UnitFacts, CheckedUnit))
typecheckStep context clock done below unit exports resolved = charge clock typecheckCost $ do
  external <- charge clock typecheckReadCost (externalTypedFacts provider package unitNames dependencies)
  (importedInstances, instanceProviders) <- charge clock typecheckReadCost (completeInstanceFacts provider package unitBelow (pure . ownInstanceFacts) unit belowUnits external)
  let importedModules = reachModules reaches
      reaches = importedModuleReaches (corpusAliases (contextCorpus context)) package unitNames dependencies belowFacts external
      inheritedBoots = Map.withoutKeys (Map.unions (map unitFactsBootFacts belowFacts)) (Set.fromList ownOrigins)
      importedFacts = importedFactEnv importedModules importedInstances
      factsBelow = factEnvWithBoots inheritedBoots importedFacts
      (bootDiagnostics, bootFacts) = typecheckImportedBoots config factsBelow resolved
      (checkedModules, interface) = typecheckModuleSccWithFacts config (factEnvWithBoots bootFacts factsBelow) resolved
      errors = [diagnostic | diagnostic@(Located _ found) <- bootDiagnostics <> concatMap tcModuleLocatedDiagnostics checkedModules, diagSeverity found == TcError]
  evaluate (length errors)
  evaluate (rnf interface)
  case errors of
    Located at diagnostic : _ -> pure (Left (Stop PhaseTypecheck "error" (located' at <> T.pack (renderTcErrorKind (diagKind diagnostic)))))
    [] -> charge clock typecheckWriteCost $ do
      let base = unitUniqueBase package unitNames
          -- A package with no splices does not name a private value of a
          -- module below, thus only the public facts go to the disk.
          PublishedInterface public _ = publishTcInterface base (isPrivateValue package unitNames exports interface) interface
          (ownInterfaces, foreignFacts) = partitionTcInterfaceByModule (packageId package) unitNames public
          ownInstances = mergeTcInterfaces TrustMergedFacts [tcInterfaceInstanceFacts public, foreignFacts]
          unitTypes = [Map.findWithDefault emptyTcInterface name ownInterfaces | name <- unitNames]
          ownProviders = interfaceInstanceProviders ownInstances
          !providers = Set.union ownProviders instanceProviders
          origins = Set.toAscList (Set.fromList [TcModuleIdentity origin name | (name, origin) <- map reachOrigin reaches])
          bootNames = [name | (name, _) <- Map.keys bootFacts, name `notElem` unitNames]
          factsFile = contextDirectory context </> unitFactsPath unit
          own = [((name, packageId package), moduleFacts types) | (name, types) <- zip unitNames unitTypes]
          factsArtifact =
            TypeArtifact
              { typeArtifactModuleName = "$unit",
                typeArtifactImports = [],
                typeArtifactNamed = [],
                typeArtifactBoots = [],
                typeArtifactSiblings = [],
                typeArtifactProviders = Set.toAscList ownProviders,
                typeArtifactUniqueBase = base,
                typeArtifactInterface = ownInstances
              }
          group = factsArtifact {typeArtifactImports = origins, typeArtifactBoots = bootNames, typeArtifactSiblings = unitNames}
      zipWithM_ (writeTypeArtifact group (\source -> contextDirectory context </> sourceModuleDirectory source </> "type.cbor")) sources unitTypes
      createDirectoryIfMissing True (takeDirectory factsFile)
      BL.writeFile factsFile (fst (encodeTypeArtifactParts factsArtifact))
      facts <-
        evaluate
          UnitFacts
            { unitFactsTypes = ownModules package (Map.fromList (zip unitNames unitTypes)),
              unitFactsReach = ownModules package (Map.fromList (zip unitNames (groupReaches ownOrigins own (Set.toAscList ownProviders) reaches []))),
              unitFactsOwnInstanceInterface = ownInstances,
              unitFactsInstances = Just (comparedInstanceFacts (addInstanceFacts importedInstances ownInstances)),
              unitFactsInstanceProviders = providers,
              unitFactsBootFacts = Map.union (Map.withoutKeys bootFacts (Set.fromList ownOrigins)) inheritedBoots
            }
      pure (Right (facts, CheckedUnit checkedModules interface (unitDesugarFacts primitive interface importedModules (Map.union bootFacts inheritedBoots) importedInstances)))
  where
    package = contextPackage context
    provider = contextProvider context
    primitive = contextPrimitive context
    -- The optimization level selects the form of the derived code. Thus the
    -- phases after the type checker get the code of an install.
    config = maybe id (\backend checks -> checks {tcConfigDerivingTables = compileDerivingTables (backendConfig backend)}) (contextBackend context) (primTcConfig primitive)
    sources = sourceUnitSources unit
    unitNames = map sourceModuleName sources
    ownOrigins = map (,packageId package) unitNames
    dependencies = unitDependencies unit
    belowFacts = mapMaybe resultFacts below
    belowUnits = [(sourceUnitId (resultUnit result), facts) | result <- below, Just facts <- [resultFacts result]]
    unitBelow identifier = maybe IntSet.empty (sourceUnitBelow . resultUnit) (Map.lookup identifier done)
    ownInstanceFacts identifiers = [unitFactsOwnInstanceInterface facts | identifier <- identifiers, Just facts <- [resultFacts =<< Map.lookup identifier done]]
    moduleFacts :: TcInterface -> ModuleFacts
    moduleFacts types = makeModuleFacts (Fc.factIndex (primKinds primitive) primitive) types

-- | Run the phases after the type checker as the tasks of an install do. An
-- error of a phase is an exception. The steps do not compile the C wrappers
-- of the @capi@ imports, because that is the work of the C compiler.
backendSteps :: PackageContext -> Backend -> Map Text UnitId -> Clock -> (Phase -> IO ()) -> SourceUnit -> ModuleExports -> ModuleExports -> CheckedUnit -> IO ()
backendSteps context (Backend config parts) moduleUnits clock enter unit available exports checked = do
  enter PhaseDesugar
  desugared <-
    charge clock desugarCost $
      desugarCheckedModules
        config
        silent
        primitive
        (checkedUnitFacts checked)
        outputPaths
        T.unpack
        -- The run measures each module at the same optimization level.
        (const False)
        (unitDesugarConfigs config primitive package available exports (sourceUnitSources unit) (checkedUnitInterface checked) (checkedUnitModules checked))
        (checkedUnitModules checked)
  when (contextPhase context >= PhaseOptimize) $ do
    enter PhaseOptimize
    optimized <- charge clock optimizeCost $ do
      (interfaces, _, _) <- charge clock optimizeReadCost (readUnitInterfaces reader unit (Fc.interfaceRoots (Fc.mergePrograms (map fcProgram desugared))))
      fst <$> optimizeUnitFcModules primitive config noLiveProbe silent outputPaths (map snd interfaces) desugared
    when (contextPhase context >= PhaseCodegen) $ do
      enter PhaseCodegen
      timings <- charge clock codegenCost (compileFcModules primitive config noLiveProbe silent outputPaths parts optimized)
      addCost clock mempty {costCodegenGrin = lowerGrinNs timings, costCodegenNative = lowerNativeNs timings}
      forM_ optimized (removeFile . outputObjectPath . outputPaths . fcModuleName)
  where
    silent = const (pure ())
    package = contextPackage context
    primitive = contextPrimitive context
    outputPaths = moduleOutputPaths (contextDirectory context) (compileTarget config)
    reader =
      InterfaceReader
        { readerConfig = config,
          readerPackage = package,
          readerStorePath = contextDirectory context,
          readerProvider = contextProvider context,
          readerModuleUnits = moduleUnits
        }
