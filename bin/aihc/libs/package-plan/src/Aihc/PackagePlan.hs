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

import Aihc.Cabal (Package)
import Aihc.Hackage.Cabal (BuildContext (..))
import Aihc.Hackage.Cpp (DependencyVersions)
import Aihc.Hackage.Package
  ( Arch,
    buildArch,
    buildOS,
    showVersionRange,
    OS,
    PackageName,
    anyVersion,
    mkFlagName,
    mkPackageName,
    packageNameOf,
    parseDependencyString,
    parsePackageIdentifier,
    showVersion,
    thisVersion,
    unPackageName,
  )
import Aihc.PackagePlan.Build (assignmentCandidate, buildPlans, checkBuildTools)
import Aihc.PackagePlan.CoreLibs
  ( CoreProvider (..),
    aihcRtsProvider,
    coreLibsEmbedded,
    coreLibsFilePath,
    coreProviderSourcePath,
    coreProviders,
    dependencyVersionsFromManifests,
    lookupCoreProvider,
    packagePatchesPath,
    sourceTreeDigest,
  )
import Aihc.PackagePlan.Description
  ( DescriptionCache (..),
    cachedSourcePackageDescriptionAt,
    newDescriptionCache,
    packageSpecFromSource,
    parseDescriptionsAhead,
    parseSourcePackageDescription,
    parseSourcePackageDescriptionAt,
  )
import Aihc.PackagePlan.Input (Prefetcher (..), prefetchLimit, solverInputs, stopPrefetcher)
import Aihc.PackagePlan.Locked (solveWithLock, writeLock)
import Aihc.PackagePlan.Release (releaseCabalFile, releaseSource)
import Aihc.PackagePlan.Solver
import Aihc.PackagePlan.Types
  ( CoreLibsMode (..),
    LockMode (..),
    PackagePlan (..),
    PlanOrigin (..),
    PlanRequest (..),
    PlanRoot (..),
    PlannedPackages (..),
    ToolPlan (..),
    canonicalPackageName,
    packageAliases,
    parseCoreLibsMode,
    renderCoreLibsMode,
    unboundedCoreLibs,
  )
import Control.Concurrent.QSem (newQSem)
import Control.Exception (IOException, displayException, finally, try)
import Control.Monad (forM, forM_, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import System.FilePath (normalise, takeDirectory)

-- | The conditions a planned package is built under on one platform.
planBuildContext :: (OS, Arch) -> PackagePlan -> BuildContext
planBuildContext (os, arch) plan = BuildContext os arch (planFlags plan) (planSubLibraries plan)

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
