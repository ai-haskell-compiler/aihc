-- | The plan trees of a solution.
module Aihc.PackagePlan.Build
  ( checkBuildTools,
    assignmentCandidate,
    buildPlans,
  )
where

import Aihc.Cabal (Package)
import Aihc.Hackage.Package (PackageName, showVersion, unPackageName)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.PackagePlan.Description (concurrentlyIgnoringFailures, requireCabalFile)
import Aihc.PackagePlan.Locked (withImplicitPrimDependency)
import Aihc.PackagePlan.Release (releaseSource)
import Aihc.PackagePlan.Solver
import Aihc.PackagePlan.Types (PackagePlan (..), PlanOrigin (..), PlanRequest (..), ToolPlan (..), requireHackage)
import Control.Monad (forM, forM_, unless, void)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (intercalate, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.Directory (makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, normalise)

-- | Every build tool the plan needs must be one that aihc can supply.
checkBuildTools :: PlanRequest -> SolverInputs IO -> SolverConfig -> Solution -> IO ()
checkBuildTools request inputs config solution = do
  problems <- forM (Map.toList solution) $ \(name, assignment) -> do
    (_, gpd) <- inputsDescription inputs (assignmentCandidate name assignment)
    let needs = buildToolNeeds (requestPlatform request) (assignmentFlags assignment) (assignmentSubLibraries assignment) (Map.lookup name (configRoots config)) gpd
    pure [unPackageName name <> "-" <> showVersion (assignmentVersion assignment) <> " needs the build tool " <> T.unpack tool <> ": " <> reason | (tool, ToolUnsupported reason) <- needs]
  unless (all null problems) $
    ioError (userError ("The plan needs build tools that aihc cannot supply:\n" <> intercalate "\n" (map ("  " <>) (concat problems))))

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
              cabalFile <- requireCabalFile sourcePath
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

-- | How many releases 'buildPlans' downloads at the same time.
downloadLimit :: Int
downloadLimit = 8
