-- | Make the corpus of a Stackage snapshot: the text of each library module
-- after the preprocessors and the splices.
--
-- The preparation downloads each package, runs its configure script and
-- its preprocessors, and runs CPP. This needs no aihc code of the packages.
--
-- A splice is different: it runs compiled code. Thus the preparation can
-- run @aihc flatten@ for each package with a splice. That command compiles
-- the dependencies of the package, and it writes the package with no
-- splices. The corpus then has the flat text, and a run of the front end
-- over the corpus needs no code. The flat packages stay in the state
-- directory, so each package is flattened only one time
-- for the same patches.
module Aihc.Dev.Stackage.Prepare
  ( PrepareOptions (..),
    prepareCorpus,
    hasFlatText,
    flattenedBefore,
    flattenFailedPath,
    failureRecord,
    compilerCommand,
    applyHiddenNames,
  )
where

import Aihc.Cabal qualified as Cabal
import Aihc.Cli.ArtifactCache (compilerBuildIdentity)
import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install
  ( InstallResult (..),
    InstalledPackage (..),
    ModuleCompileConfig (..),
    PackageInputs (..),
    appendIncludeDirs,
    cabalPlatformForTarget,
    canonicalPackageText,
    configurePackage,
    countSourceTokens,
    externalIncludeDirs,
    installPackageHeaders,
    newModuleCompileConfig,
    packageHeaderDirectory,
    packageLocalReexports,
    packageReexports,
    preprocessPackage,
    readPackageInputs,
    runConfigureScript,
  )
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.Store (defaultStoreRoot)
import Aihc.Dev.Stackage.Corpus
import Aihc.Dev.Stackage.Queue (runBuilds)
import Aihc.Dev.Stackage.Snapshot
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Mixin (PackageMixin, combineMixins)
import Aihc.Hackage.Preprocessor (usesCompilerPlugin)
import Aihc.Hackage.Package (PackageName, mkPackageName, packageNameOf, parsePackageDescription, parseVersionString, showVersion, unFlagAssignment, unFlagName, unPackageName)
import Aihc.Native (NativeTarget, OptimizationLevel (..), nativeTargetStoreDirectory, renderNativeTarget)
import Aihc.PackagePlan
  ( DependencyVersions,
    PackagePlan (..),
    PlanOrigin (..),
    canonicalPackageName,
    coreProviderSourcePath,
    coreProviders,
    dependencyVersionsFromManifests,
    packagePatchesPath,
    parseSourcePackageDescriptionAt,
    releaseCabalFile,
    releaseSource,
    unsupportedPackages,
  )
import Aihc.PackagePlan.Diagnostic (isCppWarning, renderHumanDiagnostic)
import Aihc.PackagePlan.Source (ParsedInterfaceFile (..), bootFileInfo, parseInterfaceFile, parseInterfaceSourceWithErrors)
import Aihc.Parser.Token qualified as Token
import Aihc.Parser.Syntax (Extension (..), sourceSpanEndOffset, sourceSpanStartOffset)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Th.Flatten (HiddenName (..), parseHiddenNameLine)
import Aihc.Th.Quote (moduleHasQuote)
import Aihc.Th.Splices (moduleHasTypedSplice, moduleSplices)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, writeTVar)
import Control.DeepSeq (force)
import Control.Exception (SomeAsyncException, SomeException, bracket_, displayException, evaluate, finally, fromException, mask, onException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isUpper)
import Data.Either (lefts, rights)
import Data.List (nub, partition, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Clock (getMonotonicTime)
import GHC.Conc (getNumCapabilities, threadDelay)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Environment (getExecutablePath, setEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, replaceExtension, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (IOMode (WriteMode), hFlush, stdout, withFile)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, getProcessExitCode, proc, waitForProcess)

data PrepareOptions = PrepareOptions
  { prepareTarget :: !NativeTarget,
    -- | Expand the splices with @aihc flatten@. With 'False', the corpus also
    -- does not use the flat text of an earlier preparation.
    prepareFlatten :: !Bool,
    -- | The directory of a different corpus. The modules of this corpus also
    -- export the hidden names of the flat text of that corpus.
    prepareHiddenNames :: !(Maybe FilePath),
    -- | The most time to flatten one package, in seconds.
    prepareFlattenSeconds :: !Int,
    -- | The number of packages to flatten at once.
    prepareFlattenJobs :: !Int,
    -- | Try the failures of an earlier preparation again.
    prepareRetry :: !Bool
  }

-- | The source of a package and what the preprocessors need to know.
data Source = Source
  { sourceInputs :: !PackageInputs,
    sourceRoot :: !FilePath,
    sourceFiles :: ![HackageCabal.FileInfo],
    sourceCInfo :: !HackageCabal.CCompileInfo,
    -- | The include directories that the package gives to the packages above.
    sourceIncludeDirs :: ![FilePath]
  }

-- | The modules that a package gives to the packages above it.
data Exposure = Exposure
  { exposureModules :: ![Text],
    exposureReexports :: !(Map Text (Text, Text)),
    exposureAliases :: !(Map Text Text),
    exposureMixins :: ![PackageMixin]
  }

-- | Make the corpus, and write its index.
prepareCorpus :: PrepareOptions -> StatePaths -> Snapshot -> IO ()
prepareCorpus options paths snapshot = do
  -- Preprocessors such as happy read their input in the encoding of the
  -- locale, and packages write UTF-8.
  setEnv "LC_ALL" "C.UTF-8"
  forM_ [stateText paths, stateWork paths, stateFlat paths] (createDirectoryIfMissing True)
  storeRoot <- defaultStoreRoot
  caches <- newCommandCaches
  config <- newModuleCompileConfig caches (prepareTarget options) (storeRoot </> nativeTargetStoreDirectory (prepareTarget options)) False O0
  hackage <- defaultHackageSource False (const (pure ())) >>= maybe (ioError (userError "This build of aihc has no Hackage support")) pure
  patchesPath <- packagePatchesPath >>= makeAbsolute
  -- The flatten step runs in a different directory, and it must use the
  -- same core libraries: the path is ROOT/core-libs/aihc-data/patches.
  setEnv "AIHC_CORE_LIBS_ROOT" (takeDirectory (takeDirectory (takeDirectory patchesPath)))
  let patches = Just patchesPath
  let releases =
        [ (canonicalPackageName name, name, version)
        | (nameText, versionText) <- Map.toList (snapshotPackages snapshot),
          let name = mkPackageName (T.unpack nameText),
          canonicalPackageName name == name,
          Map.notMember name unsupportedPackages,
          Just version <- [parseVersionString (T.unpack versionText)]
        ]
  progress ("Read the Cabal files of " <> show (length releases) <> " packages")
  -- The packages wait for the network, thus more of them can run at once.
  found <- inParallel 16 releases $ \(canonical, name, version) -> attempt $ do
    (revision, (_, bytes)) <- releaseCabalFile patches hackage (unPackageName name) version Nothing >>= either (ioError . userError) pure
    description <- either (ioError . userError) pure (parsePackageDescription bytes)
    pure (canonical, description, Right (version, revision))
  core <- forM coreProviders $ \provider -> do
    root <- coreProviderSourcePath provider
    (cabalFile, description) <- parseSourcePackageDescriptionAt root
    pure (packageNameOf description, description, Left (root, cabalFile))
  let known = core <> rights found
      descriptions = Map.fromList [(name, description) | (name, description, _) <- known]
      origins = Map.fromList [(name, origin) | (name, _, origin) <- known]
      coreNames = Set.fromList [name | (name, _, _) <- core]
      coreAndReleases = coreNames <> Set.fromList [canonical | (canonical, _, _) <- releases]
      everything = planSnapshot (cabalPlatformForTarget (prepareTarget options)) coreNames (snapshotFlags snapshot) descriptions
      versionOf name = maybe "0" (T.pack . showVersion . Cabal.packageVersion) (Map.lookup name descriptions)
      identityOf name = T.pack (unPackageName name) <> "-" <> versionOf name
      namesOf = unwords . map unPackageName . Set.toAscList
      absentUsers = Map.keysSet needsWindows <> needsAbsentPackage coreAndReleases everything
      (candidates, absentGone) = withoutPackages absentUsers everything
      absentNeeded = Set.intersection absentUsers absentGone
  forM_ (lefts found) (\problem -> progress ("  no Cabal file: " <> T.unpack problem))
  progress ("Leave out " <> show (Set.size absentNeeded) <> " packages that need Windows or a package outside the snapshot: " <> namesOf absentNeeded)
  progress ("Leave out " <> show (Set.size (absentGone Set.\\ absentNeeded)) <> " packages above them: " <> namesOf (absentGone Set.\\ absentNeeded))

  progress ("Download and configure " <> show (length candidates) <> " packages")
  capabilities <- getNumCapabilities
  sources <- fmap (LazyMap.fromList . zip (map plannedPackageName candidates)) . inParallel (2 * capabilities) candidates $ \package -> attempt $ do
    let name = plannedPackageName package
        description = descriptions Map.! name
        workRoot = stateWork paths </> T.unpack (identityOf name)
    (root, cabalFile, origin, revision, digest) <- case origins Map.! name of
      Left (root, cabalFile) -> pure (root, cabalFile, PlanCore, Nothing, Nothing)
      Right (version, revision) -> do
        (root, digest) <- releaseSource patches hackage (unPackageName name) version revision
        (cabalFile, _) <- parseSourcePackageDescriptionAt root
        pure (root, cabalFile, PlanHackage, Just revision, digest)
    inputs <-
      readPackageInputs
        config
        PackagePlan
          { planName = name,
            planSourcePath = root,
            planCabalFile = cabalFile,
            planDescription = description,
            planOrigin = origin,
            planRevision = revision,
            planPatchDigest = digest,
            planFlags = plannedPackageFlags package,
            planSubLibraries = plannedPackageSubLibraries package,
            planDependencyPlans = [],
            planBuildTools = [],
            planComponentBuildTools = []
          }
    configured <- runConfigureScript config (stateWork paths </> "configure") inputs
    (files, cInfo) <- configurePackage root (T.pack (unPackageName name)) inputs configured
    createDirectoryIfMissing True workRoot
    installPackageHeaders root workRoot cInfo
    pure
      Source
        { sourceInputs = inputs,
          sourceRoot = root,
          sourceFiles = files,
          sourceCInfo = cInfo,
          sourceIncludeDirs = packageHeaderDirectory workRoot : externalIncludeDirs root configured cInfo
        }

  let setupUsers =
        Map.keysSet needsCustomSetup
          <> Set.fromList
            [ name
            | (name, Right source) <- LazyMap.toList sources,
              let present = map (moduleNameOfFile . HackageCabal.fileInfoName) (sourceFiles source),
              not (null (setupModules (inputContext (sourceInputs source)) (inputDescription (sourceInputs source)) present))
            ]
      (withoutSetup, setupGone) = withoutPackages setupUsers candidates
      setupNeeded = Set.intersection setupUsers setupGone
  progress ("Leave out " <> show (Set.size setupNeeded) <> " packages that need a custom Setup.hs: " <> namesOf setupNeeded)
  progress ("Leave out " <> show (Set.size (setupGone Set.\\ setupNeeded)) <> " packages above them: " <> namesOf (setupGone Set.\\ setupNeeded))

  -- aihc does not have the plugins of GHC, thus a package that uses one is
  -- not a test of the front end.
  let versionsFor dependencies = dependencyVersionsFromManifests [(T.pack (unPackageName dependency), versionOf dependency) | dependency <- dependencies]
  plugins <- inParallel (2 * capabilities) withoutSetup $ \package ->
    case Map.lookup (plannedPackageName package) sources of
      Just (Right source) -> packageUsesPlugin config (versionsFor (plannedPackageDependencies package)) source
      _ -> pure False
  let pluginUsers = Set.fromList [plannedPackageName package | (package, True) <- zip withoutSetup plugins]
      (planned, pluginGone) = withoutPackages pluginUsers withoutSetup
  progress ("Leave out " <> show (Set.size pluginUsers) <> " packages that use a GHC plugin: " <> namesOf pluginUsers)
  progress ("Leave out " <> show (Set.size (pluginGone Set.\\ pluginUsers)) <> " packages above them: " <> namesOf (pluginGone Set.\\ pluginUsers))

  let exposures = foldl' addExposure Map.empty planned
      addExposure below package =
        case Map.lookup name sources of
          Just (Right source) -> Map.insert name (packageExposure (identityOf name) source [(dependency, versionOf dependency, exposure) | dependency <- plannedPackageDependencies package, Just (Right exposure) <- [Map.lookup dependency below]]) below
          _ -> below
        where
          name = plannedPackageName package
      -- The packages below each package. The packages are in dependency
      -- order, thus the sets of the dependencies are complete.
      closures = foldl' (\below package -> Map.insert (plannedPackageName package) (Set.unions [Set.insert dependency (Map.findWithDefault Set.empty dependency below) | dependency <- plannedPackageDependencies package]) below) Map.empty planned
      quoteLibrary = mkPackageName "aihc-internal"
      -- The names that the flat modules of the packages use and that no
      -- module exports, for each package that uses them, and for each
      -- package and module that has them. See 'applyHiddenNames'.
      readHidden = do
        used <- Map.fromList <$> inParallel (2 * capabilities) planned (\package -> (,) (plannedPackageName package) <$> hiddenNamesIn (plannedPackageName package))
        other <- maybe (pure Set.empty) (hiddenNamesOf . stateFlat . statePaths) (prepareHiddenNames options)
        owned <- evaluate (Map.fromListWith (Map.unionWith Set.union) [(hiddenPackage name, Map.singleton (globalNameModule (hiddenGlobal name)) (Set.fromList [global | HiddenByModule global <- [name]])) | names <- other : Map.elems used, name <- Set.toList names])
        pure (used, owned)
      hiddenNamesIn name =
        case Map.lookup name sources of
          Just (Right source) -> do
            flat <- hasFlatText options paths (identityOf name) (patchesOf source)
            if flat then hiddenNamesOf (stateFlat paths </> T.unpack (identityOf name)) else pure Set.empty
          _ -> pure Set.empty
      write fresh (used, owned) package = do
        let name = plannedPackageName package
            -- The packages of the hidden names of this package. The code of
            -- a splice comes from the packages below, thus these packages
            -- are also below.
            hiddenDependencies = Set.toAscList (Set.map hiddenPackage (Map.findWithDefault Set.empty name used) `Set.intersection` closure Set.\\ Set.fromList dependencies)
            hiddenIn packages = Map.unionsWith Set.union [names | below <- packages, Just names <- [Map.lookup below owned]]
            hiddenHere = hiddenIn [name]
            hiddenBelow = hiddenIn (name : dependencies)
            identity = identityOf name
            closure = Map.findWithDefault Set.empty name closures
            dependencies = plannedPackageDependencies package
            blank =
              CorpusPackage
                { corpusName = T.pack (unPackageName name),
                  corpusVersion = versionOf name,
                  corpusDependencies = map (T.pack . unPackageName) (dependencies <> hiddenDependencies),
                  corpusAbsent = map (T.pack . unPackageName) (plannedPackageAbsent package),
                  corpusQuoteLibraryBelow = quoteLibrary `Set.member` closure && quoteLibrary `notElem` dependencies,
                  corpusExposed = [],
                  corpusReexports = Map.empty,
                  corpusAliases = Map.empty,
                  corpusMixins = [],
                  corpusModules = [],
                  corpusProblems = []
                }
            broken problem = blank {corpusProblems = [CorpusProblem Nothing problem]}
        case (Map.findWithDefault (Left "the package has no source") name sources, Map.findWithDefault (Left "the package has no source") name exposures) of
          (Left problem, _) -> pure (broken problem)
          (_, Left problem) -> pure (broken problem)
          (Right source, Right exposure) -> do
            includes <- filterM doesDirectoryExist (nub (concat [sourceIncludeDirs below | dependency <- dependencies <> Set.toList (closure Set.\\ Set.fromList dependencies), Just (Right below) <- [Map.lookup dependency sources]]))
            let versions = versionsFor dependencies
                stamp = T.pack (show (corpusFormat, plannedPackageFlags package, plannedPackageSubLibraries package, map identityOf dependencies, sourceRoot source))
                complete = blank {corpusExposed = nub (exposureModules exposure <> Map.keys hiddenHere), corpusReexports = exposureReexports exposure, corpusAliases = exposureAliases exposure, corpusMixins = exposureMixins exposure}
            result <- attempt (preparePackage options config paths fresh (name `Set.member` coreNames) stamp hiddenHere hiddenBelow versions includes source identity)
            pure $ case result of
              Left problem -> broken problem
              Right (modules, problems) -> complete {corpusModules = modules, corpusProblems = problems}
  progress ("Preprocess " <> show (length planned) <> " packages")
  -- The second call of a preparation is fresh: this process wrote the text.
  let writePackages fresh = do
        packages <- readHidden >>= inParallel (2 * capabilities) planned . write fresh
        pure (packages, filter hasContent packages)
      hasContent package = not (null (corpusModules package) && null (corpusProblems package) && null (corpusExposed package))
  prepared <- replaceCorpus paths (writePackages False)
  when (prepareFlatten options) $ do
    let constraintsOf plan package
          | plannedPackageName plan `Set.member` coreNames = []
          | otherwise =
              (T.unpack (corpusName package) <> " ==" <> T.unpack (corpusVersion package))
                : [T.unpack (corpusName package) <> (if value then " +" else " -") <> unFlagName flag | (flag, value) <- unFlagAssignment (plannedPackageFlags plan)]
        constraints = Map.fromList [(plannedPackageName plan, constraintsOf plan package) | (plan, package) <- zip planned prepared]
        -- The solver asks for each package of a constraint, thus the
        -- constraints name only the packages below the package.
        constraintsFor name = concat (Map.elems (Map.restrictKeys constraints (Set.insert name (Map.findWithDefault Set.empty name closures))))
        -- A module with a splice blocks the modules above it. Thus the
        -- packages with the most modules above them come first.
        modulesAbove name = sum [length (corpusModules above) | (plan, above) <- zip planned prepared, name `Set.member` Map.findWithDefault Set.empty (plannedPackageName plan) closures]
        pending = sortOn (Down . modulesAbove . plannedPackageName . fst) [(plan, package) | (plan, package) <- zip planned prepared, any corpusModuleSplices (corpusModules package), plannedPackageName plan `Set.notMember` coreNames]
    compiler <- compilerBuildIdentity
    -- A new build can replace the executable while this step runs, and the
    -- path of a running program that has no file is not correct.
    executable <- getExecutablePath
    progress ("Flatten " <> show (length pending) <> " packages with splices")
    complete <- newTVarIO (0 :: Int)
    let needs plan = Set.map identityOf (Map.findWithDefault Set.empty (plannedPackageName plan) closures)
        report package written = do
          index <- atomically $ do
            index <- (+ 1) <$> readTVar complete
            index <$ writeTVar complete index
          progress ("  " <> show index <> "/" <> show (length pending) <> " " <> T.unpack (corpusIdentity package) <> ": " <> if written then "flat" else "failed")
    -- A result of an earlier preparation compiles nothing. Thus it takes no
    -- part in the queue, and it does not tell what the store has.
    work <- fmap concat . forM pending $ \(plan, package) -> do
      let digest = either (const Nothing) patchesOf (sources Map.! plannedPackageName plan)
      earlier <- flattenedBefore options paths compiler (corpusIdentity package) digest
      case earlier of
        Just written -> [] <$ report package written
        Nothing -> pure [(needs plan, (plan, package, digest))]
    -- A killed preparation can leave build output.
    removeBuildOutput (flattenBuildRoot paths)
    runBuilds (prepareFlattenJobs options) work $ \stored (plan, package, digest) -> do
      written <-
        flattenPackage options executable compiler paths stored (constraintsFor (plannedPackageName plan)) (corpusIdentity package) digest
          `finally` removeBuildOutput (packageBuildRoot paths (corpusIdentity package))
      when written (stored (needs plan))
      report package written
    -- A flat package changes its own text. Its hidden names change the text
    -- of the packages below it.
    progress "Write the packages that the flat text changed"
    void (replaceCorpus paths (writePackages True))

-- | Whether the library of a package uses a plugin of GHC. CPP can remove
-- the pragma that loads the plugin, thus CPP runs first.
packageUsesPlugin :: ModuleCompileConfig -> DependencyVersions -> Source -> IO Bool
packageUsesPlugin config versions source
  | usesCompilerPlugin componentOptions "" = pure True
  | otherwise = or <$> mapM fileUsesPlugin (sourceFiles source)
  where
    context = inputContext (sourceInputs source)
    description = inputDescription (sourceInputs source)
    evalCond = HackageCabal.conditionEvaluatorIn context description
    componentOptions =
      [ T.unpack option
      | (_, tree) <- HackageCabal.installedLibraryTrees evalCond (HackageCabal.contextSubLibraries context) description,
        option <- Cabal.ghcOptions (HackageCabal.collectMergedBuildInfo evalCond tree)
      ]
    fileUsesPlugin file = do
      let path = HackageCabal.fileInfoPath file
      exists <- doesFileExist path
      text <- if exists then TE.decodeUtf8Lenient <$> BS.readFile path else pure ""
      if
        | not ("-fplugin" `T.isInfixOf` text) -> pure False
        | isJust (HackageCabal.fileInfoPreprocessor file) -> pure (usesCompilerPlugin [] text)
        | otherwise -> do
            parsed <- attempt (parseInterfaceFile (compileHeaderDirectory config) (sourceRoot source) versions file)
            pure (usesCompilerPlugin [] (either (const text) (withoutLineDirectives . parsedFileSource) parsed))
    -- CPP writes these lines between the pragmas.
    withoutLineDirectives = T.unlines . filter (not . ("#line " `T.isPrefixOf`)) . T.lines

-- | The format of the prepared text. A change of the format prepares each
-- package again.
corpusFormat :: Int
corpusFormat = 5

progress :: String -> IO ()
progress message = putStrLn message >> hFlush stdout

-- | Run an action for each value, and at most the given number at once.
inParallel :: Int -> [value] -> (value -> IO result) -> IO [result]
inParallel limit values action = do
  slots <- newQSem (max 1 limit)
  forConcurrently values (bracket_ (waitQSem slots) (signalQSem slots) . action)

-- | The result, or the message of the exception.
attempt :: IO value -> IO (Either Text value)
attempt action = do
  result <- try action
  case result of
    Right value -> pure (Right value)
    Left failure
      | Just asynchronous <- fromException failure -> throwIO (asynchronous :: SomeAsyncException)
      | otherwise -> Left <$> evaluate (force (oneLine (T.pack (displayException (failure :: SomeException)))))

-- | The modules that a package exposes. The reexports come from the
-- manifests of the dependencies, as in an install.
packageExposure :: Text -> Source -> [(PackageName, Text, Exposure)] -> Either Text Exposure
packageExposure identity source dependencies =
  either (Left . T.pack) Right $ do
    reexports <- packageReexports identity inputs (map installed dependencies)
    aliases <- packageLocalReexports identity inputs reexports
    pure (Exposure (nub (HackageCabal.collectLibraryExposedModulesIn (inputContext inputs) (inputDescription inputs) <> Map.keys reexports)) reexports aliases mixins)
  where
    inputs = sourceInputs source
    mixins = combineMixins canonicalPackageText (HackageCabal.collectLibraryMixinsIn (inputContext inputs) (inputDescription inputs))
    installed (name, version, exposure) =
      let nameText = T.pack (unPackageName name)
          unit = nameText <> "-" <> version
       in InstalledPackage
            { installedResult = InstallResult "" [] [],
              installedName = nameText,
              installedVersion = version,
              installedIdentity = unit,
              installedImmutable = True,
              installedManifest =
                PackageManifest
                  { packageManifestName = nameText,
                    packageManifestVersion = version,
                    packageManifestIdentity = unit,
                    packageManifestUnitId = unit,
                    packageManifestDependencies = [],
                    packageManifestModules = exposureModules exposure,
                    packageManifestReexports = exposureReexports exposure,
                    packageManifestCompiledModules = [],
                    packageManifestFlags = [],
                    packageManifestCxxStdLib = False,
                    packageManifestLinkArguments = [],
                    packageManifestIncludeDirs = [],
                    packageManifestCabalFlags = Map.empty
                  }
            }

-- | Write the text of the modules of a package. A package that did not
-- change keeps its text. The sources of a core library can change, thus the
-- first pass of a preparation always writes them again. The second pass is
-- fresh, and it does not.
--
-- The stamp has two lines. The first line is for the source and the
-- preprocessors. The second line is for the flat text and the hidden names.
-- If only the second line is different, 'updateModule' changes the modules,
-- and no preprocessor runs again.
preparePackage :: PrepareOptions -> ModuleCompileConfig -> StatePaths -> Bool -> Bool -> Text -> Map Text (Set GlobalName) -> Map Text (Set GlobalName) -> DependencyVersions -> [FilePath] -> Source -> Text -> IO ([CorpusModule], [CorpusProblem])
preparePackage options config paths fresh isCore stamp hidden hiddenBelow versions includes source identity = do
  flat <- hasFlatText options paths identity (patchesOf source)
  let sourceStamp = T.unwords (T.words stamp)
      textStamp = T.unwords (["flat" | flat] <> T.words (T.pack (concat [show (Map.toList hiddenBelow) | not (Map.null hiddenBelow)])))
      complete (modules, problems) = do
        let part = CorpusPackage {corpusName = identity, corpusVersion = "", corpusDependencies = [], corpusAbsent = [], corpusQuoteLibraryBelow = False, corpusExposed = [], corpusReexports = Map.empty, corpusAliases = Map.empty, corpusMixins = [], corpusModules = modules, corpusProblems = problems}
        writeCorpus partPath [part]
        writeText recordPath (T.unlines [sourceStamp, textStamp])
        pure (modules, problems)
      prepareAll = do
        exists <- doesDirectoryExist textRoot
        when exists (removeDirectoryRecursive textRoot)
        createDirectoryIfMissing True textRoot
        (files, toolProblems) <- preprocess
        results <- forM (zip [0 :: Int ..] files) (\(index, file) -> writeModule flat index file)
        complete (rights results, toolProblems <> lefts results)
  current <- doesFileExist recordPath
  recorded <- if current && (fresh || not isCore) then T.lines <$> readText recordPath else pure []
  before <- if take 1 recorded == [sourceStamp] then readCorpus partPath else pure []
  let modulesBefore = concatMap corpusModules before
      problemsBefore = concatMap corpusProblems before
      flatBefore = any ((== ["flat"]) . take 1 . T.words) (drop 1 recorded)
      again = null before || not fresh && prepareRetry options && not (null problemsBefore)
  if
    | again -> prepareAll
    | drop 1 recorded == [textStamp] -> pure (modulesBefore, problemsBefore)
    -- An update cannot get back a splice that the flat text replaced. It
    -- also does not try the modules that have a problem again.
    | flatBefore /= flat && (flatBefore || not (null problemsBefore)) -> prepareAll
    | otherwise -> do
        -- A preparation that stops here must not leave the old stamp.
        removeFile recordPath
        updated <- attempt (forM modulesBefore (updateModule flat))
        either (const prepareAll) (\modules -> complete (modules, problemsBefore)) updated
  where
    textRoot = stateText paths </> T.unpack identity
    flatRoot = stateFlat paths </> T.unpack identity
    workRoot = stateWork paths </> T.unpack identity
    recordPath = textRoot </> "stamp"
    partPath = textRoot </> "modules.tsv"
    root = sourceRoot source
    cInfo = (sourceCInfo source) {HackageCabal.cCompileIncludeDirs = nub (HackageCabal.cCompileIncludeDirs (sourceCInfo source) <> includes)}
    ownFiles = map (appendIncludeDirs includes) (sourceFiles source)

    run = preprocessPackage config versions root workRoot [stateWork paths] (inputConfigureScript (sourceInputs source)) [] "" cInfo
    -- One file can stop the preprocessors of the package. Then each file
    -- runs on its own, and only the bad files are not in the corpus.
    preprocess = do
      together <- attempt (run ownFiles)
      case together of
        Right files -> pure (files, [])
        Left _ -> do
          let (chsFiles, others) = partition ((== Just HackageCabal.C2hs) . HackageCabal.fileInfoPreprocessor) ownFiles
          results <- forM others $ \file -> either (Left . problemOf file) Right <$> attempt (run [file])
          (chsDone, chsProblems) <- runChs [] [] chsFiles
          pure (concat (rights results) <> chsDone, lefts results <> chsProblems)

    -- A @.chs@ file can import a different one. Thus each file runs with the
    -- files that are complete, until no more file can be complete.
    runChs good written files = do
      results <- forM files $ \file -> (,) file <$> attempt (run (good <> [file]))
      case [(file, output) | (file, Right outputs@(_ : _)) <- results, let output = last outputs] of
        [] -> pure (written, [problemOf file problem | (file, Left problem) <- results])
        new -> runChs (good <> map fst new) (written <> map snd new) [file | (file, Left _) <- results]

    problemOf file = CorpusProblem (Just (moduleNameOfFile (HackageCabal.fileInfoName file)))

    writeModule flat index file = do
      result <- attempt $ do
        parsed <- loadFile root file
        splices <- evaluate (hasSplices parsed)
        flatText <- if splices then loadFlatFile flat file else pure Nothing
        let textPath = textRoot </> show index <> ".hs"
            final = fromMaybe parsed flatText
            extensions = parsedFileExtensions final
        (size, tokens) <- writeModuleText textPath extensions (parsedFileModule final) (parsedFileSource final)
        boot <- bootFileInfo root file
        bootText <- forM boot $ \bootFile -> do
          parsedBoot <- loadFile root bootFile
          let bootPath = textPath <> "-boot"
          writeText bootPath (parsedFileSource parsedBoot)
          pure (bootPath, parsedFileExtensions parsedBoot)
        evaluate . force' $
          CorpusModule
            { -- A copy does not keep the full text in memory.
              corpusModuleName = T.copy (fromMaybe "Main" (parsedFileModuleName final)),
              corpusModuleFile = HackageCabal.fileInfoName file,
              corpusModuleText = textPath,
              corpusModuleBoot = bootText,
              corpusModuleBytes = size,
              corpusModuleTokens = tokens,
              corpusModuleExtensions = extensions,
              corpusModuleSplices = splices && isNothing flatText,
              corpusModuleQuotes = hasQuotes final
            }
      pure (either (Left . problemOf file) Right result)
    -- Change a module of an earlier pass for the flat text and the hidden
    -- names of this pass. The boot file does not change.
    updateModule flat modu = do
      let textPath = corpusModuleText modu
          name = corpusModuleFile modu
      flatText <- if corpusModuleSplices modu then maybe (pure Nothing) (loadFlatFile flat) (Map.lookup name filesByName) else pure Nothing
      case flatText of
        Just final -> do
          let extensions = parsedFileExtensions final
          (size, tokens) <- writeModuleText textPath extensions (parsedFileModule final) (parsedFileSource final)
          evaluate . force' $ modu {corpusModuleBytes = size, corpusModuleTokens = tokens, corpusModuleExtensions = extensions, corpusModuleSplices = False, corpusModuleQuotes = hasQuotes final}
        Nothing -> do
          edited <- doesFileExist (plainPath textPath)
          text <- readText (if edited then plainPath textPath else textPath)
          -- Most modules import no module with hidden names. The parser does
          -- not read these modules again.
          if not edited && not (any (`Map.member` hiddenBelow) (T.split (not . inModuleName) text))
            then pure modu
            else do
              let extensions = corpusModuleExtensions modu
                  (_, _, _, parsed) = parseInterfaceSourceWithErrors name extensions text
              (size, tokens) <- writeModuleText textPath extensions parsed text
              evaluate modu {corpusModuleBytes = size, corpusModuleTokens = tokens}
    filesByName = Map.fromList [(HackageCabal.fileInfoName file, file) | file <- ownFiles]
    inModuleName char = isAlphaNum char || char `elem` ("._'" :: String)

    -- Write the text of a module with its hidden names, and give its size
    -- and its tokens. If the hidden names change the text, a second file
    -- keeps the plain text for a later update.
    writeModuleText textPath extensions modu plain = do
      let final
            | Map.null hiddenBelow = plain
            | otherwise = applyHiddenNames extensions hidden hiddenBelow modu plain
          bytes = TE.encodeUtf8 final
      BS.writeFile textPath bytes
      if final == plain
        then do
          edited <- doesFileExist (plainPath textPath)
          when edited (removeFile (plainPath textPath))
        else writeText (plainPath textPath) plain
      tokens <- evaluate (countSourceTokens extensions final)
      pure (BS.length bytes, tokens)
    plainPath = (<> "-plain")

    -- The flat text of a file with a splice, if it is there.
    loadFlatFile flat file = do
      let flatFile = flatRoot </> replaceExtension (HackageCabal.fileInfoName file) "hs"
      expanded <- if flat then doesFileExist flatFile else pure False
      if expanded
        then
          Just
            <$> loadFile
              flatRoot
              file
                { HackageCabal.fileInfoPath = flatFile,
                  HackageCabal.fileInfoPreprocessor = Nothing,
                  -- CPP ran before, and the flat text has no splice. It
                  -- can have a quote.
                  HackageCabal.fileInfoExtensions = [if extension == "TemplateHaskell" then "TemplateHaskellQuotes" else extension | extension <- HackageCabal.fileInfoExtensions file, extension `notElem` ["CPP", "QuasiQuotes"]]
                }
        else pure Nothing

    -- The record keeps the parse tree until its fields have their values.
    force' modu = T.length (corpusModuleName modu) `seq` length (corpusModuleExtensions modu) `seq` maybe 0 (length . snd) (corpusModuleBoot modu) `seq` modu

    loadFile directory file = do
      parsed <- parseInterfaceFile (compileHeaderDirectory config) directory versions file
      let problems = filter (not . isCppWarning) (parsedFileCppDiagnostics parsed)
      unless (null problems) (ioError (userError ("CPP failed: " <> concatMap renderHumanDiagnostic (take 1 problems))))
      pure parsed

    hasSplices parsed = any (`elem` parsedFileExtensions parsed) [TemplateHaskell, QuasiQuotes] && not (null (moduleSplices (parsedFileModule parsed)))
    hasQuotes parsed = any (`elem` parsedFileExtensions parsed) [TemplateHaskell, TemplateHaskellQuotes] && (moduleHasQuote (parsedFileModule parsed) || moduleHasTypedSplice (parsedFileModule parsed))

-- | Whether the corpus uses the flat text of a package. A new patch of aihc
-- changes the source of a package and not its version. Thus the flat text
-- must be from the same patches.
hasFlatText :: PrepareOptions -> StatePaths -> Text -> Maybe String -> IO Bool
hasFlatText options paths identity patches = do
  recorded <- doesFileExist record
  if prepareFlatten options && recorded then (== patchRecord patches) . T.strip <$> readText record else pure False
  where
    record = stateFlat paths </> T.unpack identity </> flatRecord

-- | The file of a flat package that names its patches.
flatRecord :: FilePath
flatRecord = ".aihc-patches"

patchRecord :: Maybe String -> Text
patchRecord = maybe "no patches" (("patches " <>) . T.pack)

patchesOf :: Source -> Maybe String
patchesOf = inputPatchDigest . sourceInputs

-- | The hidden names of the flat modules of a package.
hiddenNamesOf :: FilePath -> IO (Set HiddenName)
hiddenNamesOf root = do
  exists <- doesDirectoryExist root
  if exists then Set.fromList <$> walk root else pure Set.empty
  where
    walk directory = do
      entries <- listDirectory directory
      fmap concat . forM entries $ \entry -> do
        let path = directory </> entry
        isDirectory <- doesDirectoryExist path
        if
          | isDirectory -> walk path
          | takeExtension path == ".hs" ->
              mapMaybe parseHiddenNameLine . takeWhile ("-- " `T.isPrefixOf`) . T.lines <$> readText path
          | otherwise -> pure []

-- | The package of a hidden name.
hiddenPackage :: HiddenName -> PackageName
hiddenPackage = packageNameOfGlobal . hiddenGlobal

packageNameOfGlobal :: GlobalName -> PackageName
packageNameOfGlobal = mkPackageName . T.unpack . T.dropEnd 1 . fst . T.breakOnEnd "-" . packageIdText . globalNamePackage

hiddenGlobal :: HiddenName -> GlobalName
hiddenGlobal hidden =
  case hidden of
    HiddenByModule global -> global
    HiddenByPackage global -> global

-- | Change the text of a module for the hidden names of the corpus. The
-- first map has the hidden names of the modules of the package, and the
-- second map also has the names of the modules of its dependencies.
--
-- The result of a splice can use a name that its module does not export,
-- and a source text can do that only through an export. Thus the module
-- exports its hidden names. A module with no export list exports all its
-- names. A release can have a name in a different module than the corpus
-- of 'prepareHiddenNames'. Thus a module exports only the names in its text.
--
-- A new export can make a name ambiguous. Thus an import with no list of
-- names hides the new exports, when the module that imports has the same
-- name in its text, or when it exports its imports again.
--
-- The change adds no line. Thus the lines of the module keep their numbers.
applyHiddenNames :: [Extension] -> Map Text (Set GlobalName) -> Map Text (Set GlobalName) -> Syntax.Module -> Text -> Text
applyHiddenNames extensions here below modu text
  | null edits = text
  | otherwise = TE.decodeUtf8Lenient (foldl' insert bytes (sortOn (Down . fst) edits))
  where
    bytes = TE.encodeUtf8 text
    insert whole (offset, new) = let (before, after) = BS.splitAt offset whole in before <> TE.encodeUtf8 new <> after
    edits = exportEdit <> concatMap importEdit (Syntax.moduleImports modu)
    exports = map peelExport (concat (Syntax.moduleHead modu >>= Syntax.moduleHeadExports))
    exportEdit =
      [ (sourceSpanEndOffset (Token.lexTokenSpan open), T.concat (map ((<> ", ") . exportItem) names))
      | Just name <- [Syntax.moduleName modu],
        names@(_ : _) <- [filter ((`T.isInfixOf` text) . globalNameText) (Set.toAscList (Map.findWithDefault Set.empty name here))],
        _ : header <- [dropWhile ((/= Token.TkKeywordModule) . Token.lexTokenKind) (Token.lexModuleTokensWithExtensions extensions text)],
        open : _ <- [dropWhile ((`notElem` [Token.TkSpecialLParen, Token.TkKeywordWhere]) . Token.lexTokenKind) header],
        Token.lexTokenKind open == Token.TkSpecialLParen
      ]
    fromPackage importDecl name = maybe True (`elem` ["this", T.pack (unPackageName (packageNameOfGlobal name))]) (Syntax.importDeclPackage importDecl)
    -- A module without MagicHash cannot have a name with a hash sign.
    readable name = MagicHash `elem` extensions || not ("#" `T.isSuffixOf` globalNameText name)
    exportsModules = or [True | Syntax.ExportModule _ _ <- exports]
    importEdit importDecl =
      [ edit
      | not (Syntax.importDeclQualified importDecl || Syntax.importDeclQualifiedPost importDecl),
        names@(_ : _) <- [[name | name <- Set.toAscList (Map.findWithDefault Set.empty (Syntax.importDeclModule importDecl) below), fromPackage importDecl name, readable name, exportsModules || globalNameText name `T.isInfixOf` text]],
        edit <- case Syntax.importDeclSpec importDecl of
          Nothing -> [(sourceSpanEndOffset (Syntax.importDeclSourceSpan importDecl), " hiding (" <> T.intercalate ", " (map exportItem names) <> ")")]
          Just list
            | Syntax.importSpecHiding list ->
                let start = sourceSpanStartOffset (Syntax.importSpecSourceSpan list)
                 in [(start + BS.length (BS.takeWhile (/= 40) (BS.drop start bytes)) + 1, T.concat (map ((<> ", ") . exportItem) names))]
            | otherwise -> []
      ]

peelExport :: Syntax.ExportSpec -> Syntax.ExportSpec
peelExport spec =
  case spec of
    Syntax.ExportSourceSpan _ inner -> peelExport inner
    _ -> spec

-- | An item of an export list or an import list for a name.
exportItem :: GlobalName -> Text
exportItem global
  -- A type name with no keyword also hides a constructor of the same name.
  | globalNameNamespace global == ResolutionNamespaceType = "type " <> spelled
  -- This form gives a constructor without its type.
  | isUpper first || first == ':' = "data " <> spelled
  | otherwise = spelled
  where
    name = globalNameText global
    first = T.head name
    operator = not (isAlpha first || first == '_')
    spelled = if operator then "(" <> name <> ")" else name

-- | The name of the module of a source file, from its path: the longest end
-- of the path whose parts all start with a capital letter.
moduleNameOfFile :: FilePath -> Text
moduleNameOfFile path =
  T.intercalate "." (map T.pack (reverse (takeWhile capital (reverse (splitDirectories (dropExtension path))))))
  where
    capital part = any isUpper (take 1 part)

-- | The result of an earlier preparation for a package with the same
-- patches: whether the flat package is there. The result is nothing if the
-- preparation must flatten the package now. A failure counts only for the
-- compiler with the same identity, because a change of the compiler can
-- correct it.
flattenedBefore :: PrepareOptions -> StatePaths -> String -> Text -> Maybe String -> IO (Maybe Bool)
flattenedBefore options paths compiler package patches = do
  done <- hasFlatText options paths package patches
  failed <- doesFileExist failedPath
  failedBefore <- if failed then (== failureRecord compiler patches) . T.unlines . drop 1 . T.lines <$> readText failedPath else pure False
  pure $
    if
      | done -> Just True
      | failedBefore && not (prepareRetry options) -> Just False
      | otherwise -> Nothing
  where
    failedPath = flattenFailedPath paths package

-- | The file that records that @aihc flatten@ failed for a package.
flattenFailedPath :: StatePaths -> Text -> FilePath
flattenFailedPath paths package = stateFlat paths </> "logs" </> takeFileName (T.unpack package) <> ".failed"

-- | The directory for the build output of the packages that the preparation
-- flattens now.
flattenBuildRoot :: StatePaths -> FilePath
flattenBuildRoot paths = stateFlat paths </> ".build"

-- | The build output of one package. Without this directory, the compiler
-- uses the directory of the source, and no one deletes the output. It is
-- approximately 100 MB for each package.
packageBuildRoot :: StatePaths -> Text -> FilePath
packageBuildRoot paths package = flattenBuildRoot paths </> takeFileName (T.unpack package)

-- | Delete build output. An error here must not stop the preparation. The
-- next preparation deletes the files that remain.
removeBuildOutput :: FilePath -> IO ()
removeBuildOutput directory = do
  found <- doesDirectoryExist directory
  when found (void (attempt (removeDirectoryRecursive directory)))

-- | The compiler and the patches of a failure. In the file, they follow the
-- line with the kind of the failure.
failureRecord :: String -> Maybe String -> Text
failureRecord compiler patches = T.unlines ["compiler " <> T.pack compiler, patchRecord patches]

-- | The internal command of @aihc-dev@ that is @aihc@. The flatten step
-- runs its own executable with this command. Thus the compiler is always
-- the compiler of the checkout, and never an @aihc@ of the machine.
compilerCommand :: String
compilerCommand = "stackage-compiler"

-- | Run @aihc flatten@ for a package. The arguments after the options are
-- the executable with the 'compilerCommand' and the identity of its
-- compiler.
-- The result is whether the flat package is there. Calls for different packages can run at once. The given
-- action gets the packages that are in the store, also when the compiler fails.
flattenPackage :: PrepareOptions -> FilePath -> String -> StatePaths -> (Set Text -> IO ()) -> [String] -> Text -> Maybe String -> IO Bool
flattenPackage options executable compiler paths stored constraints package patches = do
  createDirectoryIfMissing True (takeDirectory logPath)
  createDirectoryIfMissing True (takeDirectory partialOutput)
  failed <- doesFileExist failedPath
  partial <- doesDirectoryExist partialOutput
  when partial (removeDirectoryRecursive partialOutput)
  when failed (removeFile failedPath)
  -- A stop between the start of the process and the handler must not leave
  -- the process.
  code <- withFile logPath WriteMode $ \logHandle -> mask $ \restore -> do
    -- Some packages use all the memory. The limit protects the machine.
    (_, _, _, process) <-
      createProcess
        (proc executable ([compilerCommand, "flatten", "--allow-hidden-names", "-w", "-O0", "--ignore-project", "--unsafe-allow-known-bad-libraries", "--build-root", packageBuildRoot paths package, "-o", partialOutput, identity, "--target", renderNativeTarget (prepareTarget options)] <> concat [["--constraint", constraint] | constraint <- constraints] <> ["+RTS", "-T", "-M8G", "-RTS"]))
          { -- This directory has no directory with the name of a package.
            cwd = Just (takeDirectory logPath),
            std_in = NoStream,
            std_out = UseHandle logHandle,
            std_err = UseHandle logHandle,
            create_group = True
          }
    group <- getPid process
    -- A wait for the process stops all threads, thus this is a poll.
    started <- getMonotonicTime
    let poll checked = do
          exit <- getProcessExitCode process
          now <- getMonotonicTime
          if isJust exit || now - started > fromIntegral (prepareFlattenSeconds options)
            then pure exit
            else do
              threadDelay 100000
              -- The compiler names a package of the store when it finds it.
              if now - checked < 1 then poll checked else loggedPackages "store" >>= stored >> poll now
    let kill = forM_ group (attempt . signalProcessGroup sigKILL) >> waitForProcess process
    finished <- restore (poll started) `onException` kill
    if isJust finished
      then pure finished
      else do
        -- The process can end before the signal. Then its result counts.
        last' <- kill
        pure (if last' == ExitSuccess then Just last' else Nothing)
  -- The compiler moves the packages that it built to the store when it
  -- ends, also after an error. A killed process does not do that.
  names <- if isJust code then (<>) <$> loggedPackages "store" <*> loggedPackages "built" else loggedPackages "store"
  stored names
  written <- doesDirectoryExist partialOutput
  if code == Just ExitSuccess && written
    then do
      writeText (partialOutput </> flatRecord) (patchRecord patches <> "\n")
      -- The old text is from different patches.
      old <- doesDirectoryExist output
      when old (removeDirectoryRecursive output)
      True <$ renameDirectory partialOutput output
    else False <$ writeText failedPath ((if isJust code then "failed\n" else "timeout\n") <> failureRecord compiler patches)
  where
    identity = T.unpack package
    output = stateFlat paths </> identity
    partialOutput = stateFlat paths </> ".partial" </> identity
    logPath = stateFlat paths </> "logs" </> takeFileName identity <> ".log"
    -- The packages of the log lines that start with the word. The last line
    -- can be incomplete.
    loggedPackages word = do
      text <- TE.decodeUtf8Lenient <$> BS.readFile logPath
      pure (Set.fromList [name | line <- drop 1 (reverse (T.splitOn "\n" text)), found : name : _ <- [T.words line], found == word])
    failedPath = flattenFailedPath paths package
