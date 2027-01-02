-- | The candidates and the cabal files that the solver reads.
module Aihc.PackagePlan.Input
  ( prefetchLimit,
    Prefetcher (..),
    stopPrefetcher,
    solverInputs,
  )
where

import Aihc.Cabal (Package, packageVersion)
import Aihc.Hackage.Package
  ( PackageName,
    mkFlagAssignment,
    packageNameOf,
    showVersion,
    unPackageName,
    versionFromList,
    withinRange,
  )
import Aihc.Hackage.Release (BootLibrary (..), GhcRelease (..), emulatedGhc, lookupBootLibraryByStandin)
import Aihc.Hackage.Source (HackageRelease (..), HackageSource (..))
import Aihc.Hackage.Util qualified as HackageUtil
import Aihc.PackagePlan.CoreLibs (CoreProvider (..), coreProviderSourcePath, lookupCoreProvider)
import Aihc.PackagePlan.Description (DescriptionCache (..), cachedDescription, cachedSourcePackageDescriptionAt)
import Aihc.PackagePlan.Release (releaseCabalFile)
import Aihc.PackagePlan.Solver
import Aihc.PackagePlan.Types (PlanRequest (..), requireHackage)
import Control.Concurrent (ThreadId, forkIO, killThread, myThreadId)
import Control.Concurrent.QSem (QSem, signalQSem, waitQSem)
import Control.Exception (SomeException, bracket_, try)
import Control.Monad (forM_, void, when)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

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
