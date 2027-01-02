-- | The solution from the lock file, and the lock file from a solution.
module Aihc.PackagePlan.Locked
  ( solveWithLock,
    writeLock,
    withImplicitPrimDependency,
  )
where

import Aihc.Hackage.Package (PackageName, VersionRange, mkPackageName, showVersion, unPackageName)
import Aihc.Hackage.Release (emulatedGhc, releaseVersionText)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.PackagePlan.Description (parseDescriptionsAhead)
import Aihc.PackagePlan.Lock
import Aihc.PackagePlan.Patch
import Aihc.PackagePlan.Solver
import Aihc.PackagePlan.Types (LockMode (..), PlanRequest (..), canonicalPackageName, requireHackage)
import Control.Monad (forM_, when)
import Data.List (intercalate)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)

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
