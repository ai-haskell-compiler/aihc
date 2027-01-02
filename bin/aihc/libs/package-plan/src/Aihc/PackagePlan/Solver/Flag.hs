-- | The flags of a package: those that the search sets, and those that
-- have a fixed value.
module Aihc.PackagePlan.Solver.Flag
  ( constrainedFlags,
    FlagSetup (..),
    flagSetup,
    completeFlags,
  )
where

import Aihc.Cabal (Package, flagDefault, flagName, packageFlags)
import Aihc.Hackage.Cabal (targetFlagOverrides)
import Aihc.Hackage.Package (FlagAssignment, FlagName, PackageName, mkFlagAssignment, packageNameOf)
import Aihc.PackagePlan.Solver.Description (pkgConfigFlags, searchableFlags)
import Aihc.PackagePlan.Solver.Types (Constraint (..), SolverConfig (..), Stanzas (..), alias)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The flags the constraints fix for a package. The last constraint on a
-- flag wins.
constrainedFlags :: SolverConfig -> PackageName -> Map FlagName Bool
constrainedFlags config name =
  Map.fromList [(flag, value) | ConstraintFlag constrained flag value <- configConstraints config, alias config constrained == name]

-- | The flags of one version of a package: the ones a constraint or the
-- target fixes, the automatic ones the search decides, and the defaults.
data FlagSetup = FlagSetup
  { setupFixed :: !(Map FlagName Bool),
    setupSearched :: ![FlagName],
    setupDefaults :: !(Map FlagName Bool)
  }

-- | More searchable flags than this leave the rest at their defaults, so
-- that the dependency clauses of a version are evaluated under at most
-- @2 ^ maxSearchedFlags@ assignments.
maxSearchedFlags :: Int
maxSearchedFlags = 8

flagSetup :: SolverConfig -> PackageName -> Maybe Stanzas -> Package -> FlagSetup
flagSetup config name root gpd =
  FlagSetup
    { setupFixed = fixed,
      setupSearched = take maxSearchedFlags [flag | flag <- nub (searchableFlags (configPlatform config) root gpd <> pkgConfigFlags config root gpd), not (Map.member flag fixed)],
      setupDefaults = Map.fromList [(flagName flag, flagDefault flag) | flag <- packageFlags gpd]
    }
  where
    fixed = Map.union (constrainedFlags config name) (Map.fromList (targetFlagOverrides (snd (configPlatform config)) (packageNameOf gpd)))

-- | The flag assignment a plan records: the fixed flags and the searched
-- ones at the given values.
completeFlags :: FlagSetup -> [(FlagName, Bool)] -> FlagAssignment
completeFlags setup searched = mkFlagAssignment (Map.toAscList (Map.union (setupFixed setup) (Map.fromList searched)))
