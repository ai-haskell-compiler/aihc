-- | The checks of a solution.
module Aihc.PackagePlan.Solver.Check
  ( unsupportedDependencies,
    unavailablePackages,
    verifySolution,
  )
where

import Aihc.Hackage.Cabal (targetFlagOverrides)
import Aihc.Hackage.Package
  ( FlagAssignment,
    PackageName,
    Version,
    VersionRange,
    anyVersion,
    mkFlagAssignment,
    packageNameOf,
    showVersion,
    showVersionRange,
    unFlagAssignment,
    unPackageName,
    withinRange,
  )
import Aihc.PackagePlan.Solver.Description (candidateDependencies, usedSubLibraries)
import Aihc.PackagePlan.Solver.Explain (Dependent (..), UnsupportedDependency (..))
import Aihc.PackagePlan.Solver.Flag (FlagSetup (..), completeFlags, constrainedFlags, flagSetup)
import Aihc.PackagePlan.Solver.Memo (Memo (..), memoCandidatesOf, memoDescriptionOf)
import Aihc.PackagePlan.Solver.Types
  ( Assignment (..),
    Candidate (..),
    Constraint (..),
    Solution,
    SolverConfig (..),
    SolverInputs (..),
    alias,
    demandedSubLibraries,
    withUsedSubLibraries,
  )
import Control.Monad (foldM)
import Control.Monad.Trans.State.Strict (evalStateT)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set qualified as Set

-- | The packages of a plan that aihc cannot build, each with the shortest
-- chain of dependencies from a root to it.
unsupportedDependencies :: SolverConfig -> Solution -> [UnsupportedDependency]
unsupportedDependencies config solution =
  [ UnsupportedDependency name reason path
  | (name, reason) <- Map.toAscList (configUnsupported config),
    Just path <- [Map.lookup name paths]
  ]
  where
    starts = map (alias config) (Map.keys (configRoots config) <> map fst (configGoals config))
    paths = search (Map.fromList [(start, []) | start <- starts]) starts
    search known [] = known
    search known frontier =
      let next =
            Map.fromList
              [ (dependency, (known Map.! name) <> [(name, assignmentVersion assignment)])
              | name <- frontier,
                Just assignment <- [Map.lookup name solution],
                dependency <- Map.keys (assignmentDependencies assignment),
                Map.notMember dependency known
              ]
       in search (Map.union known next) (Map.keys next)

-- | Every package that the roots and goals reach and that has no
-- candidate, with the packages that need it. The walk follows each
-- candidate of a known package under its default flag assignment. It
-- ignores the version ranges, so the result names only the packages that
-- are absent, not the ones in the wrong version. A caller uses it to
-- explain a failed solve when the candidates come from a restricted
-- source.
unavailablePackages :: (Monad m) => SolverInputs m -> SolverConfig -> m [(PackageName, [(Dependent, VersionRange)])]
unavailablePackages inputs config =
  evalStateT (walk Set.empty Map.empty start) (Memo Map.empty Map.empty)
  where
    start =
      [(alias config name, DependentRoot, anyVersion) | name <- Map.keys (configRoots config)]
        <> [(alias config name, DependentRoot, range) | (name, range) <- configGoals config]

    walk _ missing [] = pure (Map.toAscList (Map.map reverse missing))
    walk seen missing ((name, dependent, range) : rest) = do
      candidates <- memoCandidatesOf inputs config name
      if null candidates
        then walk (Set.insert name seen) (Map.insertWith (<>) name [(dependent, range)] missing) rest
        else
          if Set.member name seen
            then walk seen missing rest
            else do
              next <- concat <$> mapM (dependenciesOf name) candidates
              walk (Set.insert name seen) missing (rest <> next)

    dependenciesOf name candidate = do
      (_, gpd) <- memoDescriptionOf inputs candidate
      let root = Map.lookup name (configRoots config)
          setup = flagSetup config name root gpd
          flags = completeFlags setup [(flag, setupDefaults setup Map.! flag) | flag <- setupSearched setup]
          dependent = DependentPackage name (candidateVersion candidate) flags
      pure
        [ (dependency, dependent, dependencyRange)
        | (dependency, dependencyRange) <- Map.toAscList (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd)
        ]

-- | Check that an assignment, from a lock file say, still solves the
-- configuration: every root and goal is present in the demanded range,
-- every constraint holds, the dependencies of every package are present in
-- range, and nothing is listed that the roots do not reach. The result
-- carries the dependencies each package has under its recorded flags.
verifySolution :: (Monad m) => SolverInputs m -> SolverConfig -> Map PackageName (Version, Maybe Int, FlagAssignment) -> m (Either String Solution)
verifySolution inputs initial recorded = do
  candidates <- foldM candidateFor (Right Map.empty) (Map.toAscList recorded)
  case candidates of
    Left problem -> pure (Left problem)
    Right chosen -> checks <$> assignmentsFor initial chosen
  where
    -- The assignments with the sub-libraries that they use from each other.
    assignmentsFor subConfig chosen = do
      solution <- Map.traverseWithKey (assignmentFor subConfig) chosen
      case withUsedSubLibraries subConfig solution of
        Just grown -> assignmentsFor grown chosen
        Nothing -> pure solution

    config = initial

    candidateFor acc (name, (version, revision, flags)) =
      case acc of
        Left problem -> pure (Left problem)
        Right chosen -> do
          available <- inputsPinnedCandidates inputs name version revision
          case [candidate | candidate <- available, candidateVersion candidate == version] of
            candidate : _
              -- A recorded revision must be the one the candidate reads, so
              -- that the plan is the cabal file the lock was solved with.
              | maybe True (\wanted -> candidateRevision candidate == Just wanted) revision ->
                  pure (Right (Map.insert name (candidate, flags) chosen))
              | otherwise -> pure (Left (unPackageName name <> "-" <> showVersion version <> " cannot be read at revision " <> maybe "" show revision))
            [] -> pure (Left ("no candidate " <> unPackageName name <> "-" <> showVersion version))

    assignmentFor subConfig name (candidate, flags) = do
      (revision, gpd) <- inputsDescription inputs candidate
      let root = Map.lookup name (configRoots config)
          decided = Map.union (constrainedFlags config name) (Map.fromList (targetFlagOverrides (snd (configPlatform config)) (packageNameOf gpd)))
          full = mkFlagAssignment (Map.toAscList (Map.union decided (Map.fromList (unFlagAssignment flags))))
      pure
        Assignment
          { assignmentVersion = candidateVersion candidate,
            assignmentRevision = revision,
            assignmentFlags = full,
            assignmentSource = candidateSource candidate,
            assignmentDependencies = candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) full (demandedSubLibraries subConfig name) root gpd,
            assignmentUsedSubLibraries = usedSubLibraries (configPlatform config) (configAliases config) full (demandedSubLibraries subConfig name) root gpd,
            assignmentSubLibraries = demandedSubLibraries subConfig name
          }

    checks solution =
      case catMaybes (rootChecks solution <> constraintChecks solution <> dependencyChecks solution <> reachabilityChecks solution) of
        problem : _ -> Left problem
        [] -> Right solution

    rootChecks solution =
      [ satisfied solution "the root" name range
      | (name, range) <- [(alias config root, anyVersion) | root <- Map.keys (configRoots config)] <> [(alias config name, range) | (name, range) <- configGoals config]
      ]
    -- A constraint limits a package that the plan uses. It does not add
    -- the package to the plan, as the solver does not add it either.
    -- A constraint on a flag needs no check, because assignmentFor gives the
    -- flag the value of its last constraint.
    constraintChecks solution =
      [ satisfied solution "a constraint" (alias config name) range
      | ConstraintVersion name range <- configConstraints config,
        Map.member (alias config name) solution
      ]
    dependencyChecks solution =
      [ satisfied solution (unPackageName name <> "-" <> showVersion (assignmentVersion assignment)) dependency range
      | (name, assignment) <- Map.toAscList solution,
        (dependency, range) <- Map.toAscList (assignmentDependencies assignment)
      ]
    reachabilityChecks solution =
      [ Just (unPackageName name <> " is no longer needed")
      | name <- Map.keys solution,
        not (Set.member name (reachable solution))
      ]
    reachable solution = go Set.empty (map (alias config) (Map.keys (configRoots config)) <> map (alias config . fst) (configGoals config))
      where
        go seen [] = seen
        go seen (name : rest)
          | Set.member name seen = go seen rest
          | otherwise = go (Set.insert name seen) (maybe [] (Map.keys . assignmentDependencies) (Map.lookup name solution) <> rest)

    satisfied solution who name range =
      case Map.lookup name solution of
        Nothing -> Just (who <> " needs " <> unPackageName name <> ", which is not listed")
        Just assignment
          | withinRange (assignmentVersion assignment) range -> Nothing
          | otherwise -> Just (who <> " needs " <> unPackageName name <> " " <> showVersionRange range <> ", but " <> showVersion (assignmentVersion assignment) <> " is listed")
