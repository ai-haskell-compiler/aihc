{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Aihc.PackagePlan
-- Description : Dependency resolution shared by the aihc tools
--
-- Turns a set of root packages into a plan: one version and one flag
-- assignment for every package the build needs, each resolved to a source
-- directory. The versions come from the solver in "Aihc.PackagePlan.Solver"
-- and are kept in the @aihc.lock@ file of "Aihc.PackagePlan.Lock", so that
-- a later build reuses the plan instead of solving. Core libraries (@base@,
-- @ghc-prim@, @ghc-internal@, @template-haskell@) are redirected to the
-- standins under @core-libs@; local packages and the packages of a
-- workspace shadow Hackage; everything else is a Hackage release.
--
-- The compiler and the documentation tool share this module so that both
-- see the same dependency graph for a package.
module Aihc.PackagePlan
  ( -- * Planning
    PlanRequest (..),
    defaultPlanRequest,
    PlanRoot (..),
    LockMode (..),
    CoreLibsMode (..),
    parseCoreLibsMode,
    renderCoreLibsMode,
    PlannedPackages (..),
    planPackages,
    planPackagesWith,
    solvePackages,
    PackagePlan (..),
    ToolPlan (..),
    BuildTool (..),
    PlanOrigin (..),
    planBuildContext,
    canonicalPackageName,
    packageAliases,
    unsupportedPackages,
    releaseCabalFile,
    releaseSource,
    parseConstraint,

    -- * Core libraries
    DependencyVersions,
    dependencyVersionsFromManifests,
    coreProviders,
    coreProviderSourcePath,
    coreLibsFilePath,
    packagePatchesPath,
    coreLibsEmbedded,
    sourceTreeDigest,
    aihcRtsProvider,
    CoreProvider (..),
    lookupCoreProvider,

    -- * Cabal files
    DescriptionCache,
    newDescriptionCache,
    cachedSourcePackageDescriptionAt,
    packageSpecFromSource,
    parseSourcePackageDescription,
    parseSourcePackageDescriptionAt,
    parseDescriptionsAhead,
  )
where

import Aihc.Cabal (Package, packageVersion)
import Aihc.Hackage.Cabal (BuildContext (..))
import Aihc.Hackage.Cpp (DependencyVersions)
import Aihc.Hackage.Package
  ( Arch,
    buildArch,
    buildOS,
    showVersionRange,
    FlagAssignment,
    OS,
    PackageName,
    Version,
    VersionRange,
    anyVersion,
    mkFlagAssignment,
    mkFlagName,
    mkPackageName,
    packageNameOf,
    parseDependencyString,
    parsePackageDescription,
    parsePackageIdentifier,
    showVersion,
    thisVersion,
    unPackageName,
    versionFromList,
    withinRange,
  )
import Aihc.Hackage.Release (BootLibrary (..), GhcRelease (..), emulatedGhc, lookupBootLibraryByStandin, releaseVersionText, showVersionBranch)
import Aihc.Hackage.Source (HackageRelease (..), HackageSource (..))
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.Hackage.Util (hexBytes)
import Aihc.Hackage.Util qualified as HackageUtil
import Aihc.PackagePlan.EmbeddedCoreLibs (embeddedCoreLibs)
import Aihc.PackagePlan.Lock
import Aihc.PackagePlan.Patch
import Aihc.PackagePlan.Solver
import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (IOException, SomeException, bracket_, displayException, finally, onException, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isPrefixOf, sort, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory
  ( copyFile,
    XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesPathExist,
    getCurrentDirectory,
    getXdgDirectory,
    listDirectory,
    makeAbsolute,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
  )
import System.Environment (lookupEnv)
import System.FilePath (dropTrailingPathSeparator, normalise, takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)

-- | One package of a plan, with the plans of its dependencies.
data PackagePlan = PackagePlan
  { planName :: !PackageName,
    -- | The absolute path of the package root. The build tools and the
    -- configure script of a package do not run in the working directory of
    -- the command, so a relative path is not correct for them.
    planSourcePath :: !FilePath,
    -- | The @.cabal@ file under 'planSourcePath'.
    planCabalFile :: !FilePath,
    -- | What the plan solved with. For a Hackage release this is the
    -- cabal file of the recorded revision, which may be newer than the one
    -- in the source tree.
    planDescription :: Package,
    planOrigin :: !PlanOrigin,
    -- | The cabal file revision of a Hackage release.
    planRevision :: !(Maybe Int),
    -- | The digest of the original archive and of the patches, when aihc
    -- changes a Hackage release. See "Aihc.PackagePlan.Patch".
    planPatchDigest :: !(Maybe String),
    -- | The flags the solver decided. Every other flag takes its default.
    planFlags :: !FlagAssignment,
    -- | Its sub-libraries that other packages of the plan or its selected
    -- test suites depend on.
    planSubLibraries :: !(Set.Set Text),
    planDependencyPlans :: ![PackagePlan],
    -- | The executables that the library runs while it builds, from its
    -- @build-tool-depends@. Each has a plan of its own for the build host.
    planBuildTools :: ![ToolPlan],
    -- | The build tools of a root for the executables and the test suites
    -- that the request selects. These are the tools of each selected
    -- component, the library included. A package that is not a root has
    -- none. The build of the library does not use them.
    planComponentBuildTools :: ![ToolPlan]
  }
  deriving (Eq, Show)

-- | The plan of a build tool. Cabal solves a build tool apart from the
-- packages that use it, so the tool and the plan can have different
-- versions of one package. The tool runs on the build host, so its plan is
-- for the platform of the host and not for the target of the plan.
data ToolPlan = ToolPlan
  { toolPlanTool :: !BuildTool,
    -- | The plan of the package of the tool.
    toolPlanRoot :: !PackagePlan,
    -- | Every package of the plan of the tool, under its canonical name.
    toolPlanPackages :: !(Map PackageName PackagePlan)
  }
  deriving (Eq, Show)

-- | Where the source of a planned package comes from. The origin decides
-- whether the package is immutable: a Hackage release and a core library
-- never change for a given compiler, while a local directory is edited.
data PlanOrigin
  = -- | A directory the user works in.
    PlanLocal
  | -- | A Hackage release.
    PlanHackage
  | -- | A standin under @core-libs@.
    PlanCore
  deriving (Eq, Ord, Show)

-- | The conditions a planned package is built under on one platform.
planBuildContext :: (OS, Arch) -> PackagePlan -> BuildContext
planBuildContext (os, arch) plan = BuildContext os arch (planFlags plan) (planSubLibraries plan)

-- | A package the plan is made for.
data PlanRoot
  = -- | A directory holding a cabal file.
    RootLocal FilePath
  | -- | A Hackage package, at one version or at whichever the solver
    -- picks.
    RootHackage String (Maybe Version)
  deriving (Eq, Show)

-- | What to do with the lock file.
data LockMode
  = -- | Take a valid lock, solve around a stale or absent one and rewrite
    -- it.
    LockNormal
  | -- | Fail instead of rewriting a stale or absent lock.
    LockLocked
  | -- | Ignore the lock for every package and rewrite it.
    LockUpdateAll
  | -- | Ignore the lock for these packages and their dependents, and
    -- rewrite it.
    LockUpdate [PackageName]
  deriving (Eq, Show)

-- | How the plan uses the version ranges of the dependencies on the core
-- libraries.
data CoreLibsMode
  = -- | Obey each range. A package that needs a different version of a core
    -- library than aihc has gets no plan.
    CoreLibsStrict
  | -- | Ignore each range on @base@, @ghc-prim@, @ghc-bignum@,
    -- @ghc-internal@, @template-haskell@ and @rts@, and on their standins.
    CoreLibsFlexible
  deriving (Eq, Show)

-- | Parse a value of @--core-libs@.
parseCoreLibsMode :: String -> Either String CoreLibsMode
parseCoreLibsMode text =
  case text of
    "strict" -> Right CoreLibsStrict
    "flexible" -> Right CoreLibsFlexible
    _ -> Left ("Invalid value " <> text <> ". Give strict or flexible")

renderCoreLibsMode :: CoreLibsMode -> String
renderCoreLibsMode mode =
  case mode of
    CoreLibsStrict -> "strict"
    CoreLibsFlexible -> "flexible"

-- | The standins whose ranges a mode ignores.
unboundedCoreLibs :: CoreLibsMode -> Set.Set PackageName
unboundedCoreLibs mode =
  case mode of
    CoreLibsStrict -> Set.empty
    CoreLibsFlexible ->
      Set.fromList
        ( map
            (canonicalPackageName . mkPackageName)
            ["base", "ghc-prim", "ghc-bignum", "ghc-internal", "template-haskell", "rts"]
        )

data PlanRequest = PlanRequest
  { requestRoots :: ![PlanRoot],
    -- | Packages to plan besides the roots, each with the range it must
    -- satisfy: the @-p@ constraints of a main module.
    requestGoals :: ![(PackageName, VersionRange)],
    -- | The executables of the roots whose dependencies the plan takes.
    -- 'Nothing' takes every executable.
    requestExecutables :: !(Maybe [String]),
    -- | Take the dependencies of the test suites of the roots as well.
    requestTestSuites :: !Bool,
    -- | Plan the build tools of the packages, and fail when a package needs
    -- a build tool that aihc cannot supply. A request that only reports
    -- the plan turns this off.
    requestCheckBuildTools :: !Bool,
    -- | The local packages of a project, by name. They come after the
    -- roots and the core libraries, and before the siblings of the roots
    -- and the workspaces.
    requestProjectPackages :: !(Map PackageName FilePath),
    -- | The roots whose plan includes each executable and each test suite,
    -- whatever 'requestExecutables' and 'requestTestSuites' say. A project
    -- with @tests: True@ names its packages here, so that each command
    -- makes the same plan of a package and one lock is correct for each.
    requestWholePackages :: !(Set.Set PackageName),
    -- | Directories whose subdirectory @NAME@ is the source of the package
    -- @NAME@, before Hackage.
    requestWorkspaces :: ![FilePath],
    -- | Where a package that no local directory and no core library
    -- provides comes from. With 'Nothing', the plan uses only the local
    -- packages and the core libraries, and a package that they do not
    -- provide is a plan error.
    requestHackage :: !(Maybe HackageSource),
    -- | The directory with the patches for Hackage releases, see
    -- 'packagePatchesPath'. With 'Nothing', the plan uses each release
    -- with no change.
    requestPatches :: !(Maybe FilePath),
    requestPlatform :: !(OS, Arch),
    requestConstraints :: ![Constraint],
    requestCoreLibs :: !CoreLibsMode,
    -- | Hackage releases that the plan must take at a version and a
    -- revision, when it needs them. The solver reads no version list and no
    -- revision list for them, as for the entries of a lock file. The
    -- Template Haskell build gives the plan of the module build here.
    requestPins :: !(Map PackageName (Version, Int)),
    -- | The @pkg-config@ modules of the host, which select the automatic
    -- flags that guard @pkgconfig-depends@. 'Nothing' leaves those flags
    -- at their defaults.
    requestPkgConfigModules :: !(Maybe (Set.Set String)),
    -- | The local lock file. Hackage targets have no lock file.
    requestLockFile :: !(Maybe FilePath),
    requestLockMode :: !LockMode,
    -- | Accept a plan that has a package of 'knownBadPackages'. Without
    -- it, such a plan is an error.
    requestAllowKnownBad :: !Bool,
    requestVerbose :: String -> IO ()
  }

-- | A request for a platform and roots, with no other option. The plan has
-- no Hackage source and no lock file.
defaultPlanRequest :: (OS, Arch) -> [PlanRoot] -> PlanRequest
defaultPlanRequest platform roots =
  PlanRequest
    { requestRoots = roots,
      requestPlatform = platform,
      requestGoals = [],
      requestExecutables = Nothing,
      requestTestSuites = False,
      requestCheckBuildTools = True,
      requestProjectPackages = Map.empty,
      requestWholePackages = Set.empty,
      requestWorkspaces = [],
      requestHackage = Nothing,
      requestPatches = Nothing,
      requestConstraints = [],
      requestCoreLibs = CoreLibsFlexible,
      requestPins = Map.empty,
      requestPkgConfigModules = Nothing,
      requestLockFile = Nothing,
      requestLockMode = LockNormal,
      requestAllowKnownBad = False,
      requestVerbose = const (pure ())
    }

data PlannedPackages = PlannedPackages
  { plannedSolution :: !Solution,
    -- | Every package of the plan under its canonical name.
    plannedPlans :: !(Map PackageName PackagePlan),
    -- | The roots, in request order.
    plannedRoots :: ![PackagePlan]
  }

-- | The name a dependency resolves to: the standin of a boot library, or
-- the name itself.
canonicalPackageName :: PackageName -> PackageName
canonicalPackageName name = fromMaybe name (Map.lookup name packageAliases)

-- | The standin of each boot library that has a different name than its
-- standin.
packageAliases :: Map PackageName PackageName
packageAliases =
  Map.fromList
    [ (mkPackageName (bootLibraryName library), mkPackageName (bootLibraryStandin library))
    | library <- releaseBootLibraries emulatedGhc,
      bootLibraryName library /= bootLibraryStandin library
    ]

-- | Packages that aihc can never build, with the reason. A plan that
-- needs one of them fails with a short message that names the chain of
-- dependencies to it. The solver does not look for older releases that do
-- not need it: such releases are often years old and do not compile with
-- the current boot libraries.
unsupportedPackages :: Map PackageName String
unsupportedPackages =
  Map.fromList
    [ (mkPackageName "ghc", "it is the GHC compiler as a library, and it needs the internals of GHC itself"),
      (mkPackageName "ghci", "it is the GHC interpreter library, and it needs the internals of GHC itself")
    ]

-- | Packages that aihc can build but refuses by default, with the reason.
-- Each of them has known defects. A plan that has one of them, at any
-- version, fails. The option @--unsafe-allow-known-bad-libraries@ accepts
-- such a plan.
knownBadPackages :: Map PackageName String
knownBadPackages =
  Map.fromList
    [ (mkPackageName "cryptonite", "it is no longer maintained and it has known bugs. Use crypton instead")
    ]

-- | Fail when a solution has a package of 'knownBadPackages', unless the
-- request accepts them. The message gives a chain of dependencies from a
-- root or goal to each bad package.
checkKnownBad :: PlanRequest -> [PackageName] -> Solution -> IO ()
checkKnownBad request starts solution
  | requestAllowKnownBad request = pure ()
  | otherwise =
      case [(name, reason, assignment) | (name, reason) <- Map.toAscList knownBadPackages, Just assignment <- [Map.lookup name solution]] of
        [] -> pure ()
        bad ->
          ioError . userError . intercalate "\n" $
            "The plan has packages with known defects:"
              : concat
                [ [ "  " <> unPackageName name <> "-" <> showVersion (assignmentVersion assignment) <> ": " <> reason <> ".",
                    case Map.lookup name paths of
                      Just path@(_ : _ : _) -> "    Dependency chain: " <> intercalate " -> " (map unPackageName path)
                      _ -> "    You asked for it directly."
                  ]
                | (name, reason, assignment) <- bad
                ]
              <> ["Remove the dependency, or give --unsafe-allow-known-bad-libraries to build the plan all the same."]
  where
    -- The shortest chain from a start to each package of the solution.
    paths = breadthFirst (Map.fromList [(start, [start]) | start <- starts']) starts'
    starts' = filter (`Map.member` solution) (map canonicalPackageName starts)
    breadthFirst known [] = known
    breadthFirst known frontier =
      let next =
            Map.fromList
              [ (dependency, (known Map.! name) <> [dependency])
              | name <- frontier,
                Just assignment <- [Map.lookup name solution],
                dependency <- Map.keys (assignmentDependencies assignment),
                Map.notMember dependency known
              ]
          known' = Map.union known next
       in breadthFirst known' (Map.keys next)

-- | Parse a @--constraint@ argument: @NAME RANGE@, or @NAME@ followed by
-- @+flag@ and @-flag@ words.
parseConstraint :: String -> Either String [Constraint]
parseConstraint input =
  case words input of
    [] -> Left "empty constraint"
    name : flags@(_ : _)
      | all isFlagWord flags,
        Just (packageName, Nothing) <- parsePackageIdentifier name ->
          Right [ConstraintFlag packageName (mkFlagName (drop 1 flag)) (take 1 flag == "+") | flag <- flags]
    _ ->
      case parseDependencyString input of
        Just (name, range) -> Right [ConstraintVersion name range]
        Nothing -> Left ("Invalid constraint: " <> input <> " (expected NAME RANGE, NAME +flag, or NAME -flag)")
  where
    isFlagWord flag = case flag of
      '+' : _ : _ -> True
      '-' : _ : _ -> True
      _ -> False

-- | Plan the roots and goals of a request.
planPackages :: PlanRequest -> IO PlannedPackages
planPackages request = do
  cache <- newDescriptionCache
  planPackagesWith cache request

-- | 'planPackages' with the parsed Cabal files of earlier plans.
planPackagesWith :: DescriptionCache -> PlanRequest -> IO PlannedPackages
planPackagesWith cache = planPackagesFor cache []

-- | Solve the roots and goals of a request, as 'planPackages' does, but
-- give only the solution. This does not make the plan trees, so it does
-- not download the Hackage releases of the plan. A command that only
-- reports the plan uses it. The lock is written as 'planPackages' writes
-- it.
solvePackages :: DescriptionCache -> PlanRequest -> IO Solution
solvePackages cache = planWith cache [] (\_ _ _ _ _ solution _ -> pure solution)

-- | 'planPackages' inside the plans of the build tools in the list. The
-- list is the path from the first plan, and it finds a tool that needs
-- itself.
planPackagesFor :: DescriptionCache -> [BuildTool] -> PlanRequest -> IO PlannedPackages
planPackagesFor cache toolPath =
  planWith cache toolPath $ \request inputs dependenciesOf toolPlans componentToolPlans solution rootNames -> do
    plans <- buildPlans request inputs dependenciesOf toolPlans componentToolPlans solution
    pure
      PlannedPackages
        { plannedSolution = solution,
          plannedPlans = plans,
          plannedRoots = [plans Map.! canonicalPackageName name | name <- rootNames]
        }

-- | Solve a request, then give the solution to the function. The function
-- gets the request, the inputs of the solver, the dependencies that the
-- plan of a package installs, the plans of the build tools of the
-- libraries, the plans of the build tools of the selected components of the
-- roots, the solution, and the names of the roots in request order.
planWith ::
  DescriptionCache ->
  [BuildTool] ->
  ( PlanRequest ->
    SolverInputs IO ->
    (PackageName -> Assignment -> Package -> [PackageName]) ->
    Map PackageName [ToolPlan] ->
    Map PackageName [ToolPlan] ->
    Solution ->
    [PackageName] ->
    IO a
  ) ->
  PlanRequest ->
  IO a
planWith cache toolPath finish request = do
  roots <- forM (requestRoots request) $ \case
    RootLocal path -> do
      (cabalFile, gpd) <- cachedSourcePackageDescriptionAt cache path
      pure (packageNameOf gpd, Left (path, cabalFile, gpd))
    RootHackage name version -> pure (mkPackageName name, Right version)
  descriptions <- newIORef Map.empty
  prefetchSlots <- newQSem prefetchLimit
  prefetched <- newIORef Set.empty
  prefetchThreads <- newIORef (Just Set.empty)
  let localRoots = Map.fromList [(name, path) | (name, Left (path, _, _)) <- roots]
      -- The package itself and its siblings resolve before the workspace,
      -- and the workspace before Hackage.
      localDirectories = [takeDirectory (normalise path) | (_, Left (path, _, _)) <- roots] <> requestWorkspaces request
      config =
        SolverConfig
          { configPlatform = requestPlatform request,
            configAliases = packageAliases,
            configUnbounded = unboundedCoreLibs (requestCoreLibs request),
            configConstraints =
              requestConstraints request
                <> [ConstraintVersion name (thisVersion version) | (name, Right (Just version)) <- roots],
            configPreferences = Map.empty,
            configRoots = Map.fromList [(name, stanzasOf name) | (name, _) <- roots],
            -- Every package depends on aihc-prim, so the plan needs it even
            -- when no cabal file names it; see 'withImplicitPrimDependency'.
            configGoals =
              requestGoals request
                <> [(prim, anyVersion) | all ((`notElem` [prim, mkPackageName "aihc-rts"]) . fst) roots],
            configUnsupported = unsupportedPackages,
            configPkgConfigModules = requestPkgConfigModules request,
            configSubLibraries = mempty,
            configMaxConflicts = 10000
          }
      prefetcher = Prefetcher prefetchSlots prefetched prefetchThreads
      inputs = solverInputs cache request descriptions prefetcher localRoots localDirectories
  forM_ (Map.toList localRoots) $ \(name, path) ->
    when (Map.member name packageAliases) $
      ioError (userError ("The package " <> unPackageName name <> " at " <> path <> " has the name of a boot library"))
  -- The background questions help only the solver. They stop when the
  -- solver stops, with a plan or with a failure. Otherwise, a background
  -- thread shows a message at the same time as the build or as the report
  -- of the failure, and the characters of the two mix on stderr.
  (solution, solved, toolPlans, componentToolPlans) <-
    ( do
        (solution, solved) <- solveWithLock request inputs config localDirectories
        checkKnownBad request (map fst roots <> map fst (requestGoals request)) solution
        (toolPlans, componentToolPlans) <-
          if requestCheckBuildTools request
            then do
              checkBuildTools request inputs config solution
              solveBuildTools cache toolPath request inputs (configRoots config) solution
            else pure (Map.empty, Map.empty)
        pure (solution, solved, toolPlans, componentToolPlans)
    )
      `finally` stopPrefetcher prefetcher
  result <- finish request inputs (installDependencies config (Set.fromList (map fst roots))) toolPlans componentToolPlans solution (map fst roots)
  when (any usesHackage (Map.elems solution) && requestLockMode request /= LockLocked) $
    writeLock request solved solution
  pure result
  where
    usesHackage assignment = assignmentSource assignment == CandidateHackage
    prim = mkPackageName "aihc-prim"
    stanzasOf name
      | Set.member name (requestWholePackages request) = noStanzas {stanzasTests = True, stanzasExecutables = Nothing}
      | otherwise = requestedStanzas
    requestedStanzas =
      noStanzas
        { stanzasTests = requestTestSuites request,
          stanzasExecutables = Set.fromList . map T.pack <$> requestExecutables request
        }
    -- The solver plans the selected components of a root, and each
    -- component of a whole package, so that one lock is correct for each
    -- command. But the plan of a package is the plan of its library. Each
    -- executable and each test suite has its own list of dependencies.
    -- Thus the plan of a root has only the dependencies of its library.
    -- Otherwise, the library of a root has different dependencies for
    -- the build of an executable and for the build of a test suite, and
    -- each of the two builds makes the library again. A package that is
    -- a dependency of a root gives its library, and the solver planned
    -- only the dependencies of that library.
    installDependencies config rootNames name assignment gpd
      | Set.member name rootNames =
          Map.keys
            ( candidateDependencies
                (configPlatform config)
                (configAliases config)
                (configUnbounded config)
                (assignmentFlags assignment)
                (assignmentSubLibraries assignment)
                Nothing
                gpd
            )
      | otherwise = Map.keys (assignmentDependencies assignment)

-- | Take the plan from a valid lock, or solve and say so.
solveWithLock :: PlanRequest -> SolverInputs IO -> SolverConfig -> [FilePath] -> IO (Solution, Bool)
solveWithLock request inputs config localDirectories
  | Nothing <- requestLockFile request = runSolve config
  | Just lockPath <- requestLockFile request = do
      lock <- readLockFile lockPath
      entries <-
        case lock of
          Nothing -> pure Nothing
          Just (Left (LockInvalid problem)) -> ioError (userError ("Invalid lock file " <> lockPath <> ": " <> problem))
          Just (Right file)
            | lockCompiler file /= compilerName -> do
                requestVerbose request ("Ignoring " <> lockPath <> ": it was written for " <> lockCompiler file <> ", this compiler is " <> compilerName)
                pure Nothing
            | otherwise -> pure (Map.lookup platform (lockPlatforms file))
      verified <-
        case entries of
          Just locked | requestLockMode request /= LockUpdateAll -> do
            readRecorded (lockRecorded locked)
            Just <$> verifySolution inputs config (lockRecorded locked)
          _ -> pure Nothing
      case (requestLockMode request, entries, verified) of
        (LockLocked, Nothing, _) ->
          ioError (userError ("No plan for " <> platform <> " in " <> lockPath <> ", and --locked forbids solving"))
        (LockLocked, Just _, Just (Left problem)) ->
          ioError (userError ("The lock file " <> lockPath <> " is stale (" <> problem <> "), and --locked forbids solving"))
        (mode, Just _, Just (Right solution))
          | mode == LockNormal || mode == LockLocked -> do
              requestVerbose request ("Plan taken from " <> lockPath)
              pure (solution, False)
        (mode, Just locked, _) -> do
          case verified of
            Just (Left problem) -> requestVerbose request ("The lock file " <> lockPath <> " is stale: " <> problem)
            _ -> pure ()
          let dropped = case mode of
                LockUpdate names -> Set.fromList (map canonicalPackageName names)
                _ -> Set.empty
              dependents = case verified of
                Just (Right solution) -> transitiveDependents solution dropped
                _ -> dropped
              preferences = Map.withoutKeys (lockPreferences locked) dependents
          runSolve config {configPreferences = if mode == LockUpdateAll then Map.empty else preferences}
        (_, Nothing, _) -> runSolve config
  where
    platform = uncurry platformKey (requestPlatform request)
    -- The check of a lock reads the Cabal file of each package that the
    -- lock names, one after the other. This parses them first, at the same
    -- time.
    readRecorded recorded =
      parseDescriptionsAhead
        [ inputsPinnedCandidates inputs name version revision
            >>= mapM_ (inputsDescription inputs) . take 1 . filter ((== version) . candidateVersion)
        | (name, (version, revision, _)) <- Map.toList recorded
        ]
    runSolve solverConfig = do
      result <- solve inputs solverConfig
      case result of
        Left failure
          | NeedsUnsupported _ <- failure -> ioError (userError ("Could not resolve dependencies. " <> renderSolveFailure failure))
          | Just _ <- requestHackage request -> ioError (userError ("Could not resolve dependencies:\n" <> renderSolveFailure failure))
          | otherwise -> do
              unavailable <- unavailablePackages inputs solverConfig
              ioError (userError (renderLocalFailure localDirectories unavailable failure))
        Right solution -> pure (solution, True)

-- | Explain a failed solve without Hackage. The packages that no local
-- directory provides come first, because a user acts on them first. When
-- every package is present, the solver log tells which versions conflict.
renderLocalFailure :: [FilePath] -> [(PackageName, [(Dependent, VersionRange)])] -> SolveFailure -> String
renderLocalFailure localDirectories unavailable failure =
  intercalate "\n" $
    case unavailable of
      [] ->
        [ "Could not resolve dependencies from the local packages alone. This build has no Hackage support:",
          renderSolveFailure failure
        ]
      _ ->
        ["Could not resolve dependencies. This build has no Hackage support, and no local package provides:"]
          <> ["  " <> unPackageName name <> ", needed by " <> renderDependents dependents | (name, dependents) <- unavailable]
          <> searched
          <> ["Put the source of each package in a subdirectory with its name, or use a build with the Cabal flag +hackage."]
  where
    searched =
      case localDirectories of
        [] -> ["No directory was searched for local packages."]
        directories -> "Local packages were searched for in:" : ["  " <> directory | directory <- directories]

-- | The packages that depend on any of the given ones, transitively,
-- together with the given ones.
transitiveDependents :: Solution -> Set.Set PackageName -> Set.Set PackageName
transitiveDependents solution = go
  where
    go known =
      let next =
            Set.fromList
              [ name
              | (name, assignment) <- Map.toList solution,
                any (`Set.member` known) (Map.keys (assignmentDependencies assignment))
              ]
       in if next `Set.isSubsetOf` known then known else go (Set.union known next)

compilerName :: String
compilerName = "ghc-" <> releaseVersionText emulatedGhc

-- | Write the lock of a plan. A new solve always writes it. A plan from the
-- lock writes it only when the digests or the dependencies of an entry
-- change, as when a lock of an earlier aihc does not give them.
writeLock :: PlanRequest -> Bool -> Solution -> IO ()
writeLock request solved solution = forM_ (requestLockFile request) $ \lockPath -> do
  existing <- readLockFile lockPath
  let existingFile =
        case existing of
          Just (Right file) | lockCompiler file == compilerName -> Just file
          _ -> Nothing
      otherPlatforms = maybe Map.empty lockPlatforms existingFile
      previousEntries = Map.lookup platform otherPlatforms
      previous = Map.fromList [(lockName entry, entry) | entry <- fromMaybe [] previousEntries]
  entries <- mapM (withDigests previous) (lockEntriesFromSolution dependenciesOf solution)
  let unchanged = (Map.fromList . map (\entry -> (lockName entry, entry)) <$> previousEntries) == Just (Map.fromList [(lockName entry, entry) | entry <- entries])
  when (solved || not unchanged) $ do
    -- Only a plan with a Hackage release writes a lock, so a plan without a
    -- Hackage source records no index state. A plan from the lock keeps the
    -- index state of the lock.
    state <-
      if solved
        then fmap (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" . posixSecondsToUTCTime . fromIntegral) <$> traverse hackageIndexState (requestHackage request)
        else pure (existingFile >>= lockIndexState)
    let lock =
          LockFile
            { lockCompiler = compilerName,
              lockIndexState = state,
              lockPlatforms = Map.insert platform entries otherPlatforms
            }
    requestVerbose request ("Writing " <> lockPath)
    writeLockFile lockPath lock
  where
    platform = uncurry platformKey (requestPlatform request)
    dependenciesOf name assignment =
      filter (/= name) (withImplicitPrimDependency name (Map.keys (assignmentDependencies assignment)))
    -- The digests of a Hackage release. When a digest is not available, as
    -- in offline mode with a cache of an earlier aihc, the entry keeps the
    -- digest of the same release in the earlier lock.
    --
    -- A release at one version and revision never changes. Thus, when the
    -- earlier lock has both digests of the same release, the entry keeps
    -- them, and the download cache is not read.
    withDigests previous entry
      | lockSource entry /= LockHackage = pure entry
      | Just old <- Map.lookup (lockName entry) previous,
        lockVersion old == lockVersion entry,
        lockRevision old == lockRevision entry,
        Just archiveDigest <- lockArchiveDigest old,
        Just cabalDigest <- lockCabalDigest old =
          pure entry {lockArchiveDigest = Just archiveDigest, lockCabalDigest = Just cabalDigest}
      | otherwise = do
          source <- requireHackage request
          let name = unPackageName (lockName entry)
              release = name <> "-" <> showVersion (lockVersion entry)
              earlier =
                case Map.lookup (lockName entry) previous of
                  Just old | lockVersion old == lockVersion entry, lockRevision old == lockRevision entry -> Just old
                  _ -> Nothing
              known what select result =
                case result of
                  Right digest -> pure (Just digest)
                  Left problem -> do
                    requestVerbose request ("No " <> what <> " digest for " <> release <> ": " <> problem)
                    pure (earlier >>= select)
          archive <- hackageArchiveDigest source PackageSpec {pkgName = name, pkgVersion = showVersion (lockVersion entry)}
          cabal <- hackageCabalFile source name (lockVersion entry) (lockRevision entry)
          archiveDigest <- known "archive" lockArchiveDigest archive
          cabalDigest <- known "cabal file" lockCabalDigest (hexDigest . snd <$> cabal)
          pure entry {lockArchiveDigest = archiveDigest, lockCabalDigest = cabalDigest}

-- | Every build tool the plan needs must be one that aihc can supply.
checkBuildTools :: PlanRequest -> SolverInputs IO -> SolverConfig -> Solution -> IO ()
checkBuildTools request inputs config solution = do
  problems <- forM (Map.toList solution) $ \(name, assignment) -> do
    (_, gpd) <- inputsDescription inputs (assignmentCandidate name assignment)
    let needs = buildToolNeeds (requestPlatform request) (assignmentFlags assignment) (assignmentSubLibraries assignment) (Map.lookup name (configRoots config)) gpd
    pure [unPackageName name <> "-" <> showVersion (assignmentVersion assignment) <> " needs the build tool " <> T.unpack tool <> ": " <> reason | (tool, ToolUnsupported reason) <- needs]
  unless (all null problems) $
    ioError (userError ("The plan needs build tools that aihc cannot supply:\n" <> intercalate "\n" (map ("  " <>) (concat problems))))

-- | The plans of the build tools of the libraries of a solution, for each
-- package that has tools. The second map gives the plans of the build tools
-- of the selected components of each root.
--
-- A tool has a plan of its own, as Cabal gives it: the plan of the package
-- of the tool, with the executable selected, for the platform of the host.
-- The constraints, the lock, and the project of the request are for the
-- packages of the target, so the plan of a tool does not use them. The
-- siblings of the local roots and the workspaces stay candidates. The
-- plans of one tool are made one time, however many packages need it.
--
-- A component of a local root can run an executable of its own package.
-- The plan of that tool takes the package from the same directory, as
-- Cabal does, and not from Hackage.
--
-- The plan of a package is the plan of its library. See
-- 'installDependencies' in 'planPackagesFor'. Thus the tools of the
-- executables and the test suites of a root are in a different map. A
-- test suite can run a tool such as hspec-discover as a source filter.
solveBuildTools :: DescriptionCache -> [BuildTool] -> PlanRequest -> SolverInputs IO -> Map PackageName Stanzas -> Solution -> IO (Map PackageName [ToolPlan], Map PackageName [ToolPlan])
solveBuildTools cache toolPath request inputs roots solution = do
  needs <- forM (Map.toList solution) $ \(name, assignment) -> do
    (_, gpd) <- inputsDescription inputs (assignmentCandidate name assignment)
    let toolsFor stanzas = [tool | (_, ToolExecutable tool) <- buildToolNeeds (requestPlatform request) (assignmentFlags assignment) (assignmentSubLibraries assignment) stanzas gpd]
    pure (name, toolsFor Nothing, maybe [] (toolsFor . Just) (Map.lookup name roots))
  planned <- newIORef Map.empty
  let plansOf select =
        fmap (Map.filter (not . null) . Map.fromList) $
          forM needs $ \need ->
            let (name, tools) = select need
             in (name,) <$> mapM (toolPlan planned) tools
  libraryPlans <- plansOf (\(name, tools, _) -> (name, tools))
  componentPlans <- plansOf (\(name, _, tools) -> (name, tools))
  pure (libraryPlans, componentPlans)
  where
    host = (buildOS, buildArch)
    toolKey tool = (buildToolPackage tool, buildToolExecutable tool, showVersionRange (buildToolRange tool))
    toolPlan planned tool = do
      known <- Map.lookup (toolKey tool) <$> readIORef planned
      case known of
        Just plan -> pure plan
        Nothing -> do
          plan <- planTool tool
          modifyIORef' planned (Map.insert (toolKey tool) plan)
          pure plan
    planTool tool
      | any ((== buildToolPackage tool) . buildToolPackage) toolPath =
          ioError (userError ("The build tool " <> describeTool tool <> " needs itself: " <> intercalate " -> " (map describeTool (reverse (tool : toolPath)))))
      | otherwise = do
          requestVerbose request ("Plan the build tool " <> describeTool tool)
          result <-
            try
              ( planPackagesFor
                  cache
                  (tool : toolPath)
                  request
                    { requestRoots = [toolRoot (buildToolPackage tool)],
                      requestGoals = [],
                      requestExecutables = Just [T.unpack (buildToolExecutable tool)],
                      requestTestSuites = False,
                      requestProjectPackages = Map.empty,
                      requestWholePackages = Set.empty,
                      requestWorkspaces = [takeDirectory (normalise path) | RootLocal path <- requestRoots request] <> requestWorkspaces request,
                      requestPlatform = host,
                      requestConstraints = [ConstraintVersion (buildToolPackage tool) (buildToolRange tool)],
                      requestPins = Map.empty,
                      requestPkgConfigModules = if requestPlatform request == host then requestPkgConfigModules request else Nothing,
                      requestLockFile = Nothing
                    }
              )
          case result of
            Left problem -> ioError (userError ("Cannot plan the build tool " <> describeTool tool <> ": " <> displayIOError problem))
            Right toolPlanned -> case plannedRoots toolPlanned of
              [root] -> pure (ToolPlan tool root (plannedPlans toolPlanned))
              _ -> ioError (userError ("The plan of the build tool " <> describeTool tool <> " has no root"))
    describeTool tool = unPackageName (buildToolPackage tool) <> ":" <> T.unpack (buildToolExecutable tool)
    localRoots = Map.fromList [(name, path) | (name, assignment) <- Map.toList solution, Map.member name roots, CandidateLocal path <- [assignmentSource assignment]]
    toolRoot name = maybe (RootHackage (unPackageName name) Nothing) RootLocal (Map.lookup name localRoots)
    displayIOError :: IOException -> String
    displayIOError = displayException

assignmentCandidate :: PackageName -> Assignment -> Candidate
assignmentCandidate name assignment =
  Candidate
    { candidateName = name,
      candidateVersion = assignmentVersion assignment,
      -- Only a Hackage release reads a numbered revision, and keying a
      -- local or core candidate the way the solver did keeps the cabal file
      -- it parsed.
      candidateRevision = case assignmentSource assignment of
        CandidateHackage -> Just (assignmentRevision assignment)
        _ -> Nothing,
      candidateDeprecated = False,
      candidateSource = assignmentSource assignment
    }

-- | How many Hackage questions a hint of the solver asks at the same time.
-- A cold plan waits mostly for round trips, and each question is small.
prefetchLimit :: Int
prefetchLimit = 16

-- | The state of the background questions of one plan: the slots of
-- 'prefetchLimit', the packages that have had a hint, and the threads that
-- ask now. The threads are 'Nothing' after 'stopPrefetcher'.
data Prefetcher = Prefetcher !QSem !(IORef (Set.Set PackageName)) !(IORef (Maybe (Set.Set ThreadId)))

-- | Stop the background questions of a plan. When this returns, no
-- background thread asks Hackage or shows a message, and no new background
-- thread starts. A question that a stopped thread asked has no answer in
-- the source, thus a later question asks again.
stopPrefetcher :: Prefetcher -> IO ()
stopPrefetcher (Prefetcher _ _ threads) = do
  running <- atomicModifyIORef' threads (\known -> (Nothing, maybe [] Set.toList known))
  -- 'killThread' returns when the thread has the exception.
  mapM_ killThread running

-- | The candidates and cabal files the solver reads: core standins, the
-- roots, the project packages, the siblings of the roots and the
-- workspace, then Hackage.
--
-- A hint of the solver asks Hackage in background threads, at most
-- 'prefetchLimit' at a time. The source keeps each answer, and it shares a
-- question that is in flight. Thus a background question only makes a
-- later question of the solver faster. A background failure is ignored:
-- the solver asks again when it needs the answer, and then it sees the
-- failure.
solverInputs :: DescriptionCache -> PlanRequest -> IORef (Map FilePath (FilePath, Package)) -> Prefetcher -> Map PackageName FilePath -> [FilePath] -> SolverInputs IO
solverInputs cache request descriptions (Prefetcher prefetchSlots prefetched prefetchThreads) localRoots localDirectories =
  SolverInputs
    { inputsCandidates = candidates,
      inputsPinnedCandidates = pinnedCandidates,
      inputsDescription = description,
      inputsPrefetch = prefetch,
      inputsPrefetchDescriptions = prefetchDescriptions
    }
  where
    prefetch hints =
      case requestHackage request of
        Nothing -> pure ()
        Just source ->
          forM_ hints $ \hint -> do
            -- Each package gets one hint. A hint from the solver and a hint
            -- that follows from a cabal file can name the same package.
            first <- atomicModifyIORef' prefetched (\known -> (Set.insert (prefetchName hint) known, not (Set.member (prefetchName hint) known)))
            when (first && not (knownElsewhere (prefetchName hint))) $
              inBackground (prefetchHackage source hint)

    prefetchDescriptions hinted =
      case requestHackage request of
        Nothing -> pure ()
        Just source ->
          forM_ hinted $ \candidate ->
            case candidateSource candidate of
              CandidateHackage ->
                inBackground (void (hackageCabalFile source (unPackageName (candidateName candidate)) (candidateVersion candidate) (candidateRevision candidate)))
              _ -> pure ()

    -- The thread records itself before it asks, and it does not start
    -- after 'stopPrefetcher'. Thus 'stopPrefetcher' finds each thread that
    -- can ask.
    inBackground action =
      void . forkIO $ do
        self <- myThreadId
        started <- atomicModifyIORef' prefetchThreads (\known -> (Set.insert self <$> known, isJust known))
        when started $ do
          answer <- try (bracket_ (waitQSem prefetchSlots) (signalQSem prefetchSlots) action)
          case answer of
            Left (_ :: SomeException) -> pure ()
            Right () -> pure ()
          atomicModifyIORef' prefetchThreads (\known -> (Set.delete self <$> known, ()))

    -- A package that is not on Hackage for this plan. The check of the
    -- local directories reads the disk, so it is in the background thread.
    knownElsewhere name =
      Map.member name localRoots
        || isJust (lookupCoreProvider (unPackageName name))
        || Map.member name (requestProjectPackages request)
        || Map.member name (requestPins request)

    -- The version list, then the cabal file of the version that the solver
    -- probably chooses: the preferred one, else the newest one that is not
    -- deprecated, as 'chooseVersion' does. Then the hints that follow from
    -- that cabal file, so that the questions go ahead of the solver.
    prefetchHackage source (Prefetch name preference ranges next) = do
      local <- findLocal name localDirectories
      when (isNothing local) $ do
        listed <- hackageCandidates name preference source
        let inRanges candidate = all (withinRange (candidateVersion candidate)) ranges
            allowed = filter inRanges listed
            preferred = [candidate | Just chosen <- [preference], candidate <- allowed, candidateVersion candidate == preferredVersion chosen]
            newest = sortOn (Down . candidateVersion)
        case preferred <> newest (filter (not . candidateDeprecated) allowed) <> newest allowed of
          chosen : _ -> do
            (_, gpd) <- description chosen
            prefetch (next gpd)
          [] -> pure ()

    candidates name preference = do
      local <- nonHackageCandidates name
      case (local, Map.lookup name (requestPins request)) of
        (Just found, _) -> pure found
        (Nothing, Just (version, revision)) -> pure (pinnedHackageCandidates name version revision)
        (Nothing, Nothing) -> maybe (pure []) (hackageCandidates name preference) (requestHackage request)

    -- A Hackage release that a lock file names at a revision needs no
    -- version list: the cabal file at that revision is the candidate. A
    -- boot library from Hackage still has only the version of the
    -- emulated release.
    pinnedCandidates name version revision = do
      local <- nonHackageCandidates name
      case (local, revision) of
        (Just found, _) -> pure found
        (Nothing, Just wanted) -> pure (pinnedHackageCandidates name version wanted)
        (Nothing, Nothing) -> candidates name (Just (Preference version revision (mkFlagAssignment [])))

    pinnedHackageCandidates name version revision
      | Just _ <- requestHackage request,
        releaseAllows name version =
          [Candidate name version (Just revision) False CandidateHackage]
      | otherwise = []

    releaseAllows name version =
      maybe True ((== version) . versionFromList) (lookup (unPackageName name) (releaseHackageBootLibraries emulatedGhc))

    -- The candidate of a root, a core library, a project package, or a
    -- local directory, or 'Nothing' for a package that only Hackage has.
    nonHackageCandidates name =
      case Map.lookup name localRoots of
        Just path -> Just . pure <$> localCandidate name path
        Nothing ->
          case lookupCoreProvider (unPackageName name) of
            Just provider -> do
              path <- coreProviderSourcePath provider
              pure (Just [Candidate name (versionFromList (bootVersion provider)) Nothing False (CandidateCore path)])
            Nothing -> do
              local <- case Map.lookup name (requestProjectPackages request) of
                Just path -> pure (Just path)
                Nothing -> findLocal name localDirectories
              traverse (fmap pure . localCandidate name) local

    bootVersion provider =
      maybe [] bootLibraryVersion (lookupBootLibraryByStandin (coreProviderName provider) emulatedGhc)

    findLocal _ [] = pure Nothing
    findLocal name (directory : rest) = do
      let candidate = directory </> unPackageName name
      exists <- doesDirectoryExist candidate
      cabalFiles <- if exists then HackageUtil.findCabalFiles candidate else pure []
      if null cabalFiles then findLocal name rest else pure (Just candidate)

    localCandidate name path = do
      (_, gpd) <- describeLocal path
      let actual = packageNameOf gpd
      when (actual /= name) $
        ioError (userError ("The package at " <> path <> " is " <> unPackageName actual <> ", not " <> unPackageName name))
      pure (Candidate name (packageVersion gpd) Nothing False (CandidateLocal path))

    -- Hackage lists the versions of a package without their cabal file
    -- revisions, so a candidate reads the newest revision there is. Only a
    -- lock file names one, for the version it pinned.
    --
    -- A boot library of the emulated release that comes from Hackage has
    -- only the version of that release. This is not a solver constraint:
    -- the solver reads the versions of each constrained package before it
    -- starts, and a plan that does not need the library must not ask
    -- Hackage for it.
    hackageCandidates name preference source = do
      releases <- hackageReleases source (unPackageName name)
      let releaseVersion = versionFromList <$> lookup (unPackageName name) (releaseHackageBootLibraries emulatedGhc)
      pure
        [ Candidate name (hackageReleaseVersion release) revision (hackageReleaseDeprecated release) CandidateHackage
        | release <- fromMaybe [] releases,
          maybe True (== hackageReleaseVersion release) releaseVersion,
          let revision =
                case preference of
                  Just chosen
                    | preferredVersion chosen == hackageReleaseVersion release ->
                        preferredRevision chosen
                  _ -> Nothing
        ]

    description candidate =
      case candidateSource candidate of
        CandidateLocal path -> (,) 0 . snd <$> describeLocal path
        CandidateCore path -> (,) 0 . snd <$> describeLocal path
        CandidateHackage -> do
          source <- requireHackage request
          result <- releaseCabalFile (requestPatches request) source (unPackageName (candidateName candidate)) (candidateVersion candidate) (candidateRevision candidate)
          case result of
            Left problem -> ioError (userError problem)
            Right (revision, (_, bytes)) ->
              (,) revision
                <$> cachedDescription
                  cache
                  (unPackageName (candidateName candidate) <> "-" <> showVersion (candidateVersion candidate) <> " from Hackage")
                  bytes

    describeLocal path = do
      known <- Map.lookup path <$> readIORef descriptions
      case known of
        Just parsed -> pure parsed
        Nothing -> do
          parsed <- cachedSourcePackageDescriptionAt cache path
          atomicModifyIORef' descriptions (\others -> (Map.insert path parsed others, ()))
          pure parsed

-- | Turn the solution into plan trees, one node per package, fetching the
-- Hackage releases it chose. The function gives the dependencies that the
-- plan of a package installs.
buildPlans :: PlanRequest -> SolverInputs IO -> (PackageName -> Assignment -> Package -> [PackageName]) -> Map PackageName [ToolPlan] -> Map PackageName [ToolPlan] -> Solution -> IO (Map PackageName PackagePlan)
buildPlans request inputs dependenciesOf toolPlans componentToolPlans solution = do
  downloadAll
  built <- newIORef Map.empty
  forM_ (Map.keys solution) (build built [])
  readIORef built
  where
    -- The walk below needs the releases one at a time, and each one is a
    -- round trip. Thus the releases are downloaded first, at the same
    -- time. The walk waits until all of them are done, because two
    -- downloads of the same release must not unpack into the same
    -- directory at the same time. A failure is ignored here: the walk
    -- downloads the release again and shows the failure.
    downloadAll =
      case requestHackage request of
        Nothing -> pure ()
        Just source ->
          concurrentlyIgnoringFailures
            downloadLimit
            [ void (hackageDownload source PackageSpec {pkgName = unPackageName name, pkgVersion = showVersion (assignmentVersion assignment)})
            | (name, assignment) <- Map.toList solution,
              CandidateHackage <- [assignmentSource assignment]
            ]

    build built stack name
      | name `elem` stack =
          ioError (userError ("Cyclic dependency: " <> intercalate " -> " (map unPackageName (reverse (name : stack)))))
      | otherwise = do
          known <- Map.lookup name <$> readIORef built
          case known of
            Just plan -> pure plan
            Nothing -> do
              let assignment = solution Map.! name
              (_, gpd) <- inputsDescription inputs (assignmentCandidate name assignment)
              let dependencyNames = withImplicitPrimDependency name (dependenciesOf name assignment gpd)
              dependencies <- mapM (build built (name : stack)) (sort dependencyNames)
              (givenPath, origin, patchDigest) <-
                case assignmentSource assignment of
                  CandidateLocal path -> pure (path, PlanLocal, Nothing)
                  CandidateCore path -> pure (path, PlanCore, Nothing)
                  CandidateHackage -> do
                    source <- requireHackage request
                    (path, digest) <- releaseSource (requestPatches request) source (unPackageName name) (assignmentVersion assignment) (assignmentRevision assignment)
                    pure (path, PlanHackage, digest)
              sourcePath <- dropTrailingPathSeparator . normalise <$> makeAbsolute givenPath
              cabalFiles <- HackageUtil.findCabalFiles sourcePath
              cabalFile <-
                case cabalFiles of
                  [] -> ioError (userError ("No .cabal file found under " <> sourcePath))
                  files -> pure (HackageUtil.chooseBestCabalFile sourcePath files)
              let plan =
                    PackagePlan
                      { planName = name,
                        planSourcePath = sourcePath,
                        planCabalFile = cabalFile,
                        planDescription = gpd,
                        planOrigin = origin,
                        planRevision = case assignmentSource assignment of
                          CandidateHackage -> Just (assignmentRevision assignment)
                          _ -> Nothing,
                        planPatchDigest = patchDigest,
                        planFlags = assignmentFlags assignment,
                        planSubLibraries = assignmentSubLibraries assignment,
                        planDependencyPlans = dependencies,
                        planBuildTools = Map.findWithDefault [] name toolPlans,
                        planComponentBuildTools = Map.findWithDefault [] name componentToolPlans
                      }
              modifyIORef' built (Map.insert name plan)
              pure plan

-- | The Cabal file of a release at a revision, with the revision and the
-- patch that aihc applied to it. The lock file has the digest of the
-- original file, so 'writeLock' does not use this function.
releaseCabalFile :: Maybe FilePath -> HackageSource -> String -> Version -> Maybe Int -> IO (Either String (Int, (Maybe BS.ByteString, BS.ByteString)))
releaseCabalFile patchRoot source name version wantedRevision = do
  result <- hackageCabalFile source name version wantedRevision
  patches <- releasePatches patchRoot release
  case (result, patches) of
    (Right (revision, bytes), Just directory) -> do
      found <- releasePatch directory release PatchCabal (hexDigest bytes)
      pure $ case found of
        Nothing -> Right (revision, (Nothing, bytes))
        Just patch ->
          case applyCabalPatch patch bytes of
            Left problem -> Left ("The patch of aihc for the Cabal file of " <> release <> " does not apply: " <> problem)
            Right patched -> Right (revision, (Just patch, patched))
    _ -> pure (fmap (Nothing,) <$> result)
  where
    release = name <> "-" <> showVersion version

-- | The patch directory, if it has patches for the release
-- @NAME-VERSION@.
releasePatches :: Maybe FilePath -> String -> IO (Maybe FilePath)
releasePatches patchRoot release =
  case patchRoot of
    Nothing -> pure Nothing
    Just directory -> do
      exists <- hasReleasePatches directory release
      pure (if exists then Just directory else Nothing)

-- | The source directory of a release, and the digest of its patches. A
-- release with no patch has the directory of the download. A release with a
-- patch has a copy of that directory, and the download does not change. The
-- copy has the patched Cabal file at the revision of the plan. The name of
-- the copy has the digest of the original archive and of the patches, so a
-- changed patch gives a new copy.
releaseSource :: Maybe FilePath -> HackageSource -> String -> Version -> Int -> IO (FilePath, Maybe String)
releaseSource patchRoot source name version revision = do
  original <- hackageDownload source spec
  patches <- releasePatches patchRoot release
  case patches of
    Nothing -> pure (original, Nothing)
    Just directory -> do
      cabal <- releaseCabalFile patchRoot source name version (Just revision)
      (cabalPatch, cabalBytes) <- either failure (pure . snd) cabal
      archive <- hackageArchiveDigest source spec
      archiveDigest <- either (failure . ("The patches need the digest of the release archive. " <>)) pure archive
      sourcePatch <- releasePatch directory release PatchSource archiveDigest
      -- A new revision of a Cabal file has a new digest, and then the patch
      -- does not apply. The message explains the build errors that follow.
      unpatched <- filterM (hasPatchKind directory release) ([PatchCabal | isNothing cabalPatch] <> [PatchSource | isNothing sourcePatch])
      forM_ unpatched $ \kind ->
        hackageMessage source $
          "aihc has a patch for "
            <> release
            <> ", but not for "
            <> case kind of
              PatchCabal -> "revision " <> show revision <> " of its Cabal file"
              PatchSource -> "the archive with the SHA-256 digest " <> archiveDigest
      case catMaybes [cabalPatch, sourcePatch] of
        [] -> pure (original, Nothing)
        _ -> do
          let digest = sourceFilesDigest ([("archive", BS8.pack archiveDigest), ("cabal", cabalBytes)] <> [("source", patch) | Just patch <- [sourcePatch]])
              copyName = release <> "-" <> take 16 digest
              root = hackagePatchedRoot source </> copyName
          publishDirectory root $ \copy -> do
            hackageMessage source ("Applying the patches of aihc to " <> release)
            copySourceTree original copy
            forM_ sourcePatch $ \patch ->
              applySourcePatch patch copy >>= either (failure . ("A patch does not apply. " <>)) pure
            forM_ cabalPatch $ \_ -> do
              cabalFiles <- HackageUtil.findCabalFiles copy
              case cabalFiles of
                [] -> failure ("No .cabal file found under " <> copy)
                files -> BS.writeFile (HackageUtil.chooseBestCabalFile copy files) cabalBytes
          pure (root, Just digest)
  where
    release = name <> "-" <> showVersion version
    spec = PackageSpec {pkgName = name, pkgVersion = showVersion version}
    failure :: String -> IO a
    failure problem = ioError (userError ("Could not patch " <> release <> ": " <> problem))

-- | Copy the files of a source tree. A name that starts with a dot is not a
-- source, such as the marker of the download cache.
copySourceTree :: FilePath -> FilePath -> IO ()
copySourceTree from to = do
  createDirectoryIfMissing True to
  names <- filter (not . isPrefixOf ".") <$> listDirectory from
  forM_ names $ \name -> do
    directory <- doesDirectoryExist (from </> name)
    (if directory then copySourceTree else copyFile) (from </> name) (to </> name)

-- | How many releases 'buildPlans' downloads at the same time.
downloadLimit :: Int
downloadLimit = 8

-- | Run actions that parse Cabal files, at the same time. The cache of
-- the actions keeps each parse, see 'DescriptionCache'. A failure is
-- ignored: the caller reads the files again and shows the failure.
parseDescriptionsAhead :: [IO ()] -> IO ()
parseDescriptionsAhead = concurrentlyIgnoringFailures parseLimit

-- | How many Cabal files are parsed at the same time.
parseLimit :: Int
parseLimit = 16

-- | Run the actions, at most the given number at a time, and wait for all
-- of them. A failure of an action is ignored.
concurrentlyIgnoringFailures :: Int -> [IO ()] -> IO ()
concurrentlyIgnoringFailures limit actions = do
  slots <- newQSem limit
  finished <- forM actions $ \action -> do
    done <- newEmptyMVar
    _ <- forkIO $ do
      _ <- try @SomeException (bracket_ (waitQSem slots) (signalQSem slots) action)
      putMVar done ()
    pure done
  mapM_ takeMVar finished

-- | The Hackage source of a request that chose a Hackage release. Only a
-- request with a source has Hackage candidates, so the error is a defect.
requireHackage :: PlanRequest -> IO HackageSource
requireHackage request =
  maybe (ioError (userError "A Hackage release was chosen, but the plan has no Hackage source")) pure (requestHackage request)

-- | Every package depends on @aihc-prim@, whether its Cabal file says so or
-- not. The two packages below it are the exception: @aihc-prim@ itself, and
-- the runtime it depends on, which has no Haskell modules.
withImplicitPrimDependency :: PackageName -> [PackageName] -> [PackageName]
withImplicitPrimDependency name dependencies
  | unPackageName name `elem` ["aihc-prim", "aihc-rts"] = dependencies
  | prim `elem` dependencies = dependencies
  | otherwise = prim : dependencies
  where
    prim = mkPackageName "aihc-prim"

data CoreProvider = CoreProvider
  { coreProviderName :: !String,
    coreProviderVersion :: !String,
    coreProviderSourceRel :: !FilePath
  }

-- | Read the package name and version from the Cabal file of a source tree.
packageSpecFromSource :: FilePath -> IO PackageSpec
packageSpecFromSource sourcePath =
  packageSpecFromDescription <$> parseSourcePackageDescription sourcePath

packageSpecFromDescription :: Package -> PackageSpec
packageSpecFromDescription gpd =
  PackageSpec
    { pkgName = unPackageName (packageNameOf gpd),
      pkgVersion = showVersion (packageVersion gpd)
    }

parseSourcePackageDescription :: FilePath -> IO Package
parseSourcePackageDescription sourcePath = snd <$> parseSourcePackageDescriptionAt sourcePath

-- | Parse the @.cabal@ file of a source tree and say which file it was.
parseSourcePackageDescriptionAt :: FilePath -> IO (FilePath, Package)
parseSourcePackageDescriptionAt sourcePath = do
  cache <- newDescriptionCache
  cachedSourcePackageDescriptionAt cache sourcePath

-- | 'parseSourcePackageDescriptionAt' with a cache.
cachedSourcePackageDescriptionAt :: DescriptionCache -> FilePath -> IO (FilePath, Package)
cachedSourcePackageDescriptionAt cache sourcePath = do
  cabalFiles <- HackageUtil.findCabalFiles sourcePath
  cabalFile <-
    case cabalFiles of
      [] -> ioError (userError ("No .cabal file found under " <> sourcePath))
      files -> pure (HackageUtil.chooseBestCabalFile sourcePath files)
  cabalBytes <- BS.readFile cabalFile
  parsed <- cachedDescription cache cabalFile cabalBytes
  pure (cabalFile, parsed)

-- | Parsed Cabal files, by content.
--
-- A command asks for the same Cabal file many times: the project reads it,
-- the solver reads it, and each check of the plan reads it. Thus a cache
-- parses each content one time. The key is the content and not the path, so
-- a changed file always gives a new parse. More than one thread can use a
-- cache at the same time.
newtype DescriptionCache = DescriptionCache (IORef (Map BS.ByteString (Either String Package)))

-- | An empty cache.
newDescriptionCache :: IO DescriptionCache
newDescriptionCache = DescriptionCache <$> newIORef Map.empty

-- | Parse the contents of a Cabal file, or take the parse from the cache.
-- The label names the file in an error.
cachedDescription :: DescriptionCache -> String -> BS.ByteString -> IO Package
cachedDescription (DescriptionCache descriptions) label cabalBytes = do
  known <- Map.lookup cabalBytes <$> readIORef descriptions
  -- The table is lazy. It gets the parse before the parse runs, so a second
  -- thread that asks for the same content gets the same value.
  parsed <- case known of
    Just parsed -> pure parsed
    Nothing ->
      atomicModifyIORef' descriptions $ \others ->
        let table = LazyMap.insertWith (\_ first -> first) cabalBytes (parsePackageDescription cabalBytes) others
         in (table, table Map.! cabalBytes)
  case parsed of
    Right description -> pure description
    Left err -> ioError (userError ("Failed to parse " <> label <> ": " <> err))

-- | The standin that provides a package name, under either the name of the
-- boot library or the name of the standin itself.
lookupCoreProvider :: String -> Maybe CoreProvider
lookupCoreProvider name =
  case name of
    "base" -> Just aihcBaseProvider
    "aihc-base" -> Just aihcBaseProvider
    "ghc-prim" -> Just aihcPrimProvider
    "aihc-prim" -> Just aihcPrimProvider
    "rts" -> Just aihcRtsProvider
    "aihc-rts" -> Just aihcRtsProvider
    "ghc-heap" -> Just aihcHeapProvider
    "aihc-heap" -> Just aihcHeapProvider
    "ghc-internal" -> Just aihcInternalProvider
    "aihc-internal" -> Just aihcInternalProvider
    "template-haskell" -> Just aihcTemplateHaskellProvider
    "aihc-template-haskell" -> Just aihcTemplateHaskellProvider
    "system-cxx-std-lib" -> Just systemCxxStdLibProvider
    "ghc-bignum" -> Just aihcBignumProvider
    "aihc-bignum" -> Just aihcBignumProvider
    "ghc-experimental" -> Just aihcExperimentalProvider
    "aihc-experimental" -> Just aihcExperimentalProvider
    _ -> Nothing

-- | Every standin under @core-libs@, with the version of the boot library it
-- replaces. The versions come from the emulated GHC release so that a
-- package sees the same @base@ version in its @MIN_VERSION_base@ macro, in
-- its resolved dependencies and in the standin's own @.cabal@ file.
coreProviders :: [CoreProvider]
coreProviders = map (uncurry coreProvider) coreProviderSources
  where
    coreProviderSources =
      [ ("aihc-base", "core-libs" </> "aihc-base"),
        ("aihc-prim", "core-libs" </> "aihc-prim"),
        ("aihc-rts", "core-libs" </> "aihc-rts"),
        ("aihc-heap", "core-libs" </> "aihc-heap"),
        ("aihc-internal", "core-libs" </> "aihc-internal"),
        ("aihc-template-haskell", "core-libs" </> "aihc-template-haskell"),
        ("system-cxx-std-lib", "core-libs" </> "system-cxx-std-lib"),
        ("aihc-bignum", "core-libs" </> "aihc-bignum"),
        ("aihc-experimental", "core-libs" </> "aihc-experimental")
      ]
    coreProvider name sourceRel =
      CoreProvider
        { coreProviderName = name,
          coreProviderVersion =
            maybe
              (error ("core-libs package " <> name <> " is not a boot library of the emulated GHC release"))
              (showVersionBranch . bootLibraryVersion)
              (lookupBootLibraryByStandin name emulatedGhc),
          coreProviderSourceRel = sourceRel
        }

namedCoreProvider :: String -> CoreProvider
namedCoreProvider name =
  case [provider | provider <- coreProviders, coreProviderName provider == name] of
    provider : _ -> provider
    [] -> error ("unknown core provider " <> name)

aihcBaseProvider :: CoreProvider
aihcBaseProvider = namedCoreProvider "aihc-base"

aihcPrimProvider :: CoreProvider
aihcPrimProvider = namedCoreProvider "aihc-prim"

-- | The runtime system: the C and Lir units every program links.
aihcRtsProvider :: CoreProvider
aihcRtsProvider = namedCoreProvider "aihc-rts"

aihcHeapProvider :: CoreProvider
aihcHeapProvider = namedCoreProvider "aihc-heap"

aihcInternalProvider :: CoreProvider
aihcInternalProvider = namedCoreProvider "aihc-internal"

aihcTemplateHaskellProvider :: CoreProvider
aihcTemplateHaskellProvider = namedCoreProvider "aihc-template-haskell"

systemCxxStdLibProvider :: CoreProvider
systemCxxStdLibProvider = namedCoreProvider "system-cxx-std-lib"

-- | The modules of ghc-bignum, which aihc-base has.
aihcBignumProvider :: CoreProvider
aihcBignumProvider = namedCoreProvider "aihc-bignum"

-- | The modules of ghc-experimental that aihc supports, which aihc-base has.
aihcExperimentalProvider :: CoreProvider
aihcExperimentalProvider = namedCoreProvider "aihc-experimental"

-- | The versions a file's @MIN_VERSION_*@ macros report, from the manifests
-- of the packages it is compiled against. A standin is reachable under both
-- its own name and the name of the boot library it replaces, because a
-- Hackage package writes @MIN_VERSION_base@ while the installed package is
-- called @aihc-base@.
dependencyVersionsFromManifests :: [(Text, Text)] -> DependencyVersions
dependencyVersionsFromManifests manifests =
  Map.fromList (concatMap entries manifests)
  where
    entries (name, versionText) =
      case mapM readComponent (T.splitOn "." versionText) of
        Just version ->
          (name, version)
            : [ (T.pack (bootLibraryName library), version)
              | Just library <- [lookupBootLibraryByStandin (T.unpack name) emulatedGhc]
              ]
        Nothing -> []
    readComponent component =
      case reads (T.unpack component) of
        [(value, "")] -> Just value
        _ -> Nothing

-- | Whether the executable holds the sources of the core libraries. A
-- development build does not: it reads them from its checkout.
coreLibsEmbedded :: Bool
coreLibsEmbedded = isJust embeddedCoreLibs

-- | The source directory of a core library. See 'coreLibsFilePath'.
coreProviderSourcePath :: CoreProvider -> IO FilePath
coreProviderSourcePath provider =
  coreLibsPath
    (coreProviderSourceRel provider)
    (coreProviderSourceRel provider </> coreProviderName provider <> ".cabal")

-- | The path of a file or a directory under @core-libs@, for example
-- @aihc-data/wasm/driver.mjs@. The compiler gets its runtime files in this
-- way, so the executable needs no installed data directory.
--
-- @AIHC_CORE_LIBS_ROOT@ names the directory that holds @core-libs@ when it
-- is set. Otherwise a release build uses the sources in its executable, and
-- a development build looks for the file in the current directory and in
-- each parent directory. A release build does not look in the current
-- directory, because a checkout there can have sources that are different
-- from its own.
coreLibsFilePath :: FilePath -> IO FilePath
coreLibsFilePath relative = coreLibsPath path path
  where
    path = "core-libs" </> relative

-- | The directory with the patches for Hackage releases. See
-- "Aihc.PackagePlan.Patch".
packagePatchesPath :: IO FilePath
packagePatchesPath = coreLibsFilePath ("aihc-data" </> "patches")

-- | The path under the directory that holds @core-libs@. A development
-- build finds that directory with the marker, a path that must exist under
-- it.
coreLibsPath :: FilePath -> FilePath -> IO FilePath
coreLibsPath relative marker = do
  override <- lookupEnv "AIHC_CORE_LIBS_ROOT"
  case (override, embeddedCoreLibs) of
    (Just root, _) -> pure (root </> relative)
    (Nothing, Just files) -> (</> relative) <$> extractEmbeddedCoreLibs files
    (Nothing, Nothing) -> do
      cwd <- getCurrentDirectory
      findAncestorContaining cwd
  where
    findAncestorContaining dir = do
      exists <- doesPathExist (dir </> marker)
      if exists
        then pure (dir </> relative)
        else do
          let parent = takeDirectory dir
          if parent == dir
            then ioError (userError ("Could not find " <> marker <> " from the current directory. Set AIHC_CORE_LIBS_ROOT to the directory that holds core-libs."))
            else findAncestorContaining parent

-- | Write the core-libs sources of the executable to the cache, unless
-- they are there, and give the directory that holds @core-libs@. The
-- directory name is the hash of the sources, so two executables with the
-- same sources share one directory.
extractEmbeddedCoreLibs :: [(FilePath, BS.ByteString)] -> IO FilePath
extractEmbeddedCoreLibs files = do
  cacheRoot <- (</> "core-libs") <$> getXdgDirectory XdgCache "aihc"
  let root = cacheRoot </> embeddedCoreLibsName
  publishDirectory root $ \temporaryRoot ->
    forM_ files $ \(relative, bytes) -> do
      let path = temporaryRoot </> "core-libs" </> relative
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path bytes
  pure root

-- | The name of the directory for the sources in the executable. It is a
-- constant, so one process hashes the sources only one time. The constant
-- holds the name and not the sources.
embeddedCoreLibsName :: FilePath
embeddedCoreLibsName = take 16 (maybe "" sourceFilesDigest embeddedCoreLibs)
{-# NOINLINE embeddedCoreLibsName #-}

-- | Make a directory with the action, unless it is there. The name of the
-- directory identifies its contents. The action writes into a temporary
-- directory first and a rename publishes it, so that a process never sees a
-- part of the files.
publishDirectory :: FilePath -> (FilePath -> IO ()) -> IO ()
publishDirectory root write = do
  published <- doesDirectoryExist root
  unless published $ do
    let parent = takeDirectory root
    createDirectoryIfMissing True parent
    (temporaryRoot, handle) <- openBinaryTempFile parent (".tmp-" <> takeFileName root <> "-")
    hClose handle
    removeFile temporaryRoot
    write temporaryRoot
      `onException` (doesDirectoryExist temporaryRoot >>= \exists -> when exists (removeDirectoryRecursive temporaryRoot))
    result <- try (renameDirectory temporaryRoot root)
    case result of
      Right () -> pure ()
      Left err -> do
        -- Another process can publish the same directory first.
        removeDirectoryRecursive temporaryRoot
        other <- doesDirectoryExist root
        unless other (throwIO (err :: IOException))

-- | The SHA-256 of each file under a directory, with its path relative to
-- that directory, in hex. A core library is identified by its sources
-- together with the compiler, so the store keys of a core library use this
-- digest. Names that start with a dot are not sources, such as the
-- @.aihc-target@ directory of a local build.
sourceTreeDigest :: FilePath -> IO String
sourceTreeDigest root = sourceFilesDigest <$> go ""
  where
    go relative = do
      names <- filter (not . isPrefixOf ".") <$> listDirectory (root </> relative)
      concat
        <$> forM
          names
          ( \name -> do
              let path = relative </> name
              directory <- doesDirectoryExist (root </> path)
              if directory
                then go path
                else (\bytes -> [(path, bytes)]) <$> BS.readFile (root </> path)
          )

-- | The SHA-256 of the paths and the contents of the files, in hex. The
-- order of the files has no effect.
sourceFilesDigest :: [(FilePath, BS.ByteString)] -> String
sourceFilesDigest files =
  hexBytes (SHA256.finalize (SHA256.updates SHA256.init (concatMap fields (sortOn fst files))))
  where
    fields (relative, bytes) = concatMap field [BS8.pack relative, bytes]
    field bytes = [BS8.pack (show (BS.length bytes) <> ":"), bytes]
