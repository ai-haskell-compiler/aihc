-- |
-- Module      : Aihc.PackagePlan.Incompatibility
-- Description : Known incompatibilities that the bounds of Hackage do not show
--
-- Some Hackage releases do not work with new versions of a dependency,
-- but their cabal files do not have an upper bound for that dependency.
-- The solver cannot know this, and it can make a plan that will not build.
-- This module keeps a list of these incompatibilities. It finds them in a
-- plan, and it gives the constraint that corrects each of them.
module Aihc.PackagePlan.Incompatibility
  ( Incompatibility (..),
    knownIncompatibilities,
    FoundIncompatibility (..),
    findIncompatibilities,
    incompatibilityConstraint,
    renderIncompatibilityConstraint,
  )
where

import Aihc.Hackage.Package (PackageName, Version, VersionRange, parseDependencyString, showVersionRange, unPackageName, withinRange)
import Aihc.PackagePlan.Solver (Assignment (..), Constraint (..), Solution)
import Data.Map.Strict qualified as Map

-- | Versions of a package that need a range of a dependency, but whose
-- cabal files permit more versions of that dependency.
data Incompatibility = Incompatibility
  { incompatibilityPackage :: !PackageName,
    -- | The versions of the package that have the problem.
    incompatibilityVersions :: !VersionRange,
    incompatibilityDependency :: !PackageName,
    -- | The versions of the dependency that work with the package.
    incompatibilityRange :: !VersionRange
  }
  deriving (Eq, Show)

-- | Each known incompatibility. Add a new incompatibility to this list.
knownIncompatibilities :: [Incompatibility]
knownIncompatibilities =
  [ known "recaptcha ==0.1.*" "xhtml <3000.3",
    -- hledger 2.0 uses the MonadThrow forms of mkQueryKey and
    -- mkQueryValue. modern-uri 1.0 removed these forms.
    known "hledger ==2.0" "modern-uri <1",
    -- semialign 1.4 made Unzip a superclass of Semialign. subcategories
    -- derives Semialign for CZippy without Unzip, and it uses Unzip f
    -- as if it gives Zip f.
    known "subcategories <=0.2.1.2" "semialign <1.4"
  ]
  where
    known package dependency =
      case (parseDependencyString package, parseDependencyString dependency) of
        (Just (name, versions), Just (dependencyName, range)) -> Incompatibility name versions dependencyName range
        _ -> error ("Invalid known incompatibility: " <> package <> ", " <> dependency)

-- | An incompatibility in a plan, with the versions that the plan chose.
data FoundIncompatibility = FoundIncompatibility
  { foundIncompatibility :: !Incompatibility,
    foundPackageVersion :: !Version,
    foundDependencyVersion :: !Version
  }
  deriving (Eq, Show)

-- | The incompatibilities of the list in a plan. An incompatibility is in
-- the plan when the package depends on the dependency, and the plan
-- chose a version of the dependency outside the range that works.
findIncompatibilities :: [Incompatibility] -> Solution -> [FoundIncompatibility]
findIncompatibilities incompatibilities solution =
  [ FoundIncompatibility incompatibility (assignmentVersion package) (assignmentVersion dependency)
  | incompatibility <- incompatibilities,
    Just package <- [Map.lookup (incompatibilityPackage incompatibility) solution],
    withinRange (assignmentVersion package) (incompatibilityVersions incompatibility),
    Map.member (incompatibilityDependency incompatibility) (assignmentDependencies package),
    Just dependency <- [Map.lookup (incompatibilityDependency incompatibility) solution],
    not (withinRange (assignmentVersion dependency) (incompatibilityRange incompatibility))
  ]

-- | The constraint that corrects an incompatibility.
incompatibilityConstraint :: Incompatibility -> Constraint
incompatibilityConstraint incompatibility =
  ConstraintVersion (incompatibilityDependency incompatibility) (incompatibilityRange incompatibility)

-- | The constraint that corrects an incompatibility, in the form that
-- @--constraint@ reads.
renderIncompatibilityConstraint :: Incompatibility -> String
renderIncompatibilityConstraint incompatibility =
  unPackageName (incompatibilityDependency incompatibility) <> " " <> showVersionRange (incompatibilityRange incompatibility)
