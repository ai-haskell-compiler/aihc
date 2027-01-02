-- | The inputs and the result of the solver.
module Aihc.PackagePlan.Solver.Types
  ( CandidateSource (..),
    Candidate (..),
    SolverInputs (..),
    Prefetch (..),
    Stanzas (..),
    noStanzas,
    Constraint (..),
    Preference (..),
    SolverConfig (..),
    Assignment (..),
    Solution,
    IncompatId,
    alias,
    isUnsupported,
    demandedSubLibraries,
    withUsedSubLibraries,
  )
where

import Aihc.Cabal (Package)
import Aihc.Hackage.Package (Arch, FlagAssignment, FlagName, OS, PackageName, Version, VersionRange)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Where a candidate's sources come from.
data CandidateSource
  = -- | A Hackage release, fetched when chosen.
    CandidateHackage
  | -- | A directory the user works in.
    CandidateLocal FilePath
  | -- | A standin under @core-libs@.
    CandidateCore FilePath
  deriving (Eq, Ord, Show)

-- | One version of one package the solver may choose.
data Candidate = Candidate
  { candidateName :: !PackageName,
    candidateVersion :: !Version,
    -- | The revision of the cabal file to read, or 'Nothing' for the
    -- newest revision there is. A lock file names a revision; nothing else
    -- does, since learning the newest revision of a Hackage release costs a
    -- request for its cabal file. 'inputsDescription' says which revision
    -- it read, and that is the revision the solution records.
    candidateRevision :: !(Maybe Int),
    -- | The maintainer's @preferred-versions@ exclude this version, so it
    -- is tried after every version they do not.
    candidateDeprecated :: !Bool,
    candidateSource :: !CandidateSource
  }
  deriving (Eq, Ord, Show)

-- | Everything the solver reads. A package with no candidates is unknown.
data SolverInputs m = SolverInputs
  { -- | The candidates of a package, in any order. The preference, when
    -- there is one, names the revision to read for the version it prefers.
    inputsCandidates :: PackageName -> Maybe Preference -> m [Candidate],
    -- | The candidates of one version of a package, at the revision when
    -- one is given, as a lock file names them. A source can give such a
    -- candidate without the list of all versions. The list of a Hackage
    -- package changes, but a cabal file at a revision does not. Thus the
    -- check of a lock file reads only answers that do not change.
    inputsPinnedCandidates :: PackageName -> Version -> Maybe Int -> m [Candidate],
    -- | The cabal file of a candidate at its revision, with the revision
    -- that was read. The revision is zero for anything but a Hackage
    -- release.
    inputsDescription :: Candidate -> m (Int, Package),
    -- | A hint: the solver will soon want the candidates of these packages,
    -- and probably the cabal file of the newest version in the ranges of
    -- each one. A source can start to get them now, all at the same time,
    -- so that the questions that follow do not wait. The hint must not
    -- change an answer.
    inputsPrefetch :: [Prefetch] -> m (),
    -- | A hint: the solver will probably want the cabal files of these
    -- candidates soon. The hint must not change an answer.
    inputsPrefetchDescriptions :: [Candidate] -> m ()
  }

-- | One package of a hint from the solver to its inputs.
data Prefetch = Prefetch
  { prefetchName :: !PackageName,
    -- | The preference of the lock file, as the candidates get it.
    prefetchPreference :: !(Maybe Preference),
    -- | The ranges that the dependents demand. The newest version in all
    -- of them is the probable choice.
    prefetchRanges :: ![VersionRange],
    -- | The hints that follow from the cabal file of the probable choice:
    -- its dependencies under its default flags. A source can use them to
    -- get answers before the solver comes to the package.
    prefetchNext :: Package -> [Prefetch]
  }

-- | The optional components of a root package that contribute
-- dependencies.
data Stanzas = Stanzas
  { stanzasTests :: !Bool,
    stanzasBenchmarks :: !Bool,
    -- | The executables that contribute. 'Nothing' selects every
    -- executable.
    stanzasExecutables :: !(Maybe (Set.Set Text))
  }
  deriving (Eq, Show)

-- | No test suites, no benchmarks, and every executable.
noStanzas :: Stanzas
noStanzas = Stanzas False False Nothing

-- | A restriction from the command line, or from the lock file when the
-- lock is being kept.
data Constraint
  = ConstraintVersion !PackageName !VersionRange
  | ConstraintFlag !PackageName !FlagName !Bool
  deriving (Eq, Show)

-- | What an earlier solve chose for a package, tried first so that a plan
-- that changes for one package keeps the versions of the others.
data Preference = Preference
  { preferredVersion :: !Version,
    preferredRevision :: !(Maybe Int),
    preferredFlags :: !FlagAssignment
  }
  deriving (Eq, Show)

data SolverConfig = SolverConfig
  { configPlatform :: !(OS, Arch),
    -- | Package names that stand for another package: @base@ for
    -- @aihc-base@. A dependency on the left is a dependency on the right.
    configAliases :: !(Map PackageName PackageName),
    -- | Packages, after aliasing, whose dependents can use each version.
    -- When no plan obeys the version ranges of the dependencies on them,
    -- the solver ignores those ranges.
    configUnbounded :: !(Set PackageName),
    configConstraints :: ![Constraint],
    configPreferences :: !(Map PackageName Preference),
    -- | The packages to plan, and which of their optional components
    -- contribute dependencies.
    configRoots :: !(Map PackageName Stanzas),
    -- | Further packages to plan, with the range each must satisfy. A main
    -- module built against a set of packages has these and no root.
    configGoals :: ![(PackageName, VersionRange)],
    -- | Packages that aihc can never build, each with the reason. A solve
    -- fails when its plan has one of them. The solver does not look for an
    -- older release that does not need it.
    configUnsupported :: !(Map PackageName String),
    -- | The @pkg-config@ modules of the host. 'Nothing' when the solver
    -- does not examine them, for example for a target that does not run on
    -- the host.
    configPkgConfigModules :: !(Maybe (Set String)),
    -- | The sub-libraries of each package that other packages of the plan
    -- or the selected test suites of the package depend on. Their
    -- dependencies are dependencies of the package. A caller gives an empty map, and 'solve' and 'verifySolution' fill it.
    configSubLibraries :: !(MonoidMap PackageName (Set Text)),
    -- | Give up after this many conflicts. A normal solve resolves a few
    -- conflicts at most, so the limit is a guard against a search that
    -- does not end.
    configMaxConflicts :: !Int
  }

-- | What the solver decided for one package.
data Assignment = Assignment
  { assignmentVersion :: !Version,
    assignmentRevision :: !Int,
    -- | The flags the solver searched or a constraint fixed. Every other
    -- flag takes its default.
    assignmentFlags :: !FlagAssignment,
    assignmentSource :: !CandidateSource,
    -- | The packages it depends on, after aliasing, with the range each
    -- must satisfy.
    assignmentDependencies :: !(Map PackageName VersionRange),
    -- | The sub-libraries of other packages that it depends on, after
    -- aliasing. For a root, also its own sub-libraries that its selected
    -- test suites depend on.
    assignmentUsedSubLibraries :: !(MonoidMap PackageName (Set Text)),
    -- | Its sub-libraries that other packages of the plan or its selected
    -- test suites depend on.
    assignmentSubLibraries :: !(Set Text)
  }
  deriving (Eq, Show)

type Solution = Map PackageName Assignment

type IncompatId = Int

alias :: SolverConfig -> PackageName -> PackageName
alias config name = fromMaybe name (Map.lookup name (configAliases config))

-- | Whether aihc can never build the package.
isUnsupported :: SolverConfig -> PackageName -> Bool
isUnsupported config name = Map.member name (configUnsupported config)

-- | The sub-libraries of a package that the configuration says other
-- packages or the selected test suites of the package depend on.
demandedSubLibraries :: SolverConfig -> PackageName -> Set Text
demandedSubLibraries config name = MonoidMap.get name (configSubLibraries config)

-- | The configuration with the sub-libraries that the packages of a
-- solution use added, or 'Nothing' when the configuration has them all. A
-- sub-library has dependencies of its own, so a caller computes the
-- solution again with the new configuration. The set of each package only
-- grows and a package has a finite number of sub-libraries, so this ends.
withUsedSubLibraries :: SolverConfig -> Solution -> Maybe SolverConfig
withUsedSubLibraries config solution
  | used `MonoidMap.isSubmapOf` configSubLibraries config = Nothing
  | otherwise = Just config {configSubLibraries = configSubLibraries config <> used}
  where
    used = foldMap assignmentUsedSubLibraries solution
