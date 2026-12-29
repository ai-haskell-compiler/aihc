-- |
-- Module      : Aihc.PackagePlan.Solver
-- Description : Choose one version and one flag assignment per package
--
-- The solver turns the @build-depends@ of a set of root packages into an
-- assignment of exactly one version and one flag assignment to every
-- package the build needs. It is a function of its inputs alone: the
-- candidates of each package and their cabal files arrive through
-- 'SolverInputs', which a test instantiates with pure maps and the compiler
-- with the Hackage queries.
--
-- The search is PubGrub, the version solving algorithm of Dart's @pub@. A
-- search variable is a package, an automatic flag of a package, or the
-- root that stands for the roots and goals. A term says that a variable
-- is in a set of versions, or that it is not. An incompatibility is a set
-- of terms that cannot all hold. Every dependency is one: @tls-2.4.14@
-- needs @serialise >=0.2 && <0.3@ is the incompatibility
-- @{tls == 2.4.14, not serialise >=0.2 && <0.3}@. A dependency under a
-- flag carries the flag as a term: @{pandoc == 3.13, pandoc +http, not
-- tls >=2.0.1 && <2.5}@.
--
-- The partial solution is a list of assignments, each a decision or a
-- derivation at a decision level. Unit propagation derives the negation
-- of the one unsatisfied term of an incompatibility whose other terms
-- hold. A decision picks the undecided variable with the fewest versions
-- left and its preferred version, newest first with deprecated versions
-- last. When every term of an incompatibility holds, conflict resolution
-- combines it with the cause of its most recent satisfier until one term
-- is at the most recent decision level, then returns to the level that
-- makes that term the only open one, and keeps the combined
-- incompatibility. A conflict is thus derived once. Without this the
-- @time-1.15@ conflict of @pandoc@ was derived again under each of the
-- thousands of combinations of its dependents.
--
-- A failed solve returns the derivation of the final incompatibility,
-- which the renderer writes as an explanation.
--
-- The search is deterministic, so the same inputs give the same plan.
--
-- Only automatic flags that guard a @build-depends@ clause are searched.
-- Every other flag takes its default or its constraint, since no assignment
-- of it can make the plan fail.
--
-- An automatic flag that guards a @pkgconfig-depends@ module that the host
-- does not have is searched too, as cabal-install does. Its first value is
-- the one with fewer missing modules. The missing modules do not make an
-- incompatibility, so a dependency can still select the other value.
--
-- A package that aihc can never build has one version that is in each
-- range. Thus, the search does not go back to an older release that does
-- not need such a package. When the plan has such a package, the solve
-- fails. An automatic flag takes the value that needs fewer of them.
module Aihc.PackagePlan.Solver
  ( -- * Inputs
    SolverInputs (..),
    Prefetch (..),
    Candidate (..),
    CandidateSource (..),
    SolverConfig (..),
    Stanzas (..),
    noStanzas,
    Constraint (..),
    Preference (..),

    -- * Outputs
    Solution,
    Assignment (..),
    SolveFailure (..),
    Dependent (..),
    renderSolveFailure,
    renderDependents,
    UnsupportedDependency (..),
    solve,
    unavailablePackages,
    verifySolution,

    -- * Cabal file inspection
    candidateDependencies,
    searchableFlags,
    unbuildableLibraries,
    usedSubLibraries,
    BuildTool (..),
    BuildToolNeed (..),
    buildToolNeeds,
  )
where

import Aihc.Cabal
  ( Branch (..),
    BuildInfo,
    Component (..),
    ComponentKind (..),
    Condition (..),
    Conditional (..),
    Dependency (..),
    LibraryTarget (..),
    Package,
    ToolDependency (..),
    buildTools,
    dependencies,
    flagDefault,
    flagManual,
    flagName,
    packageComponents,
    packageFlags,
  )
import Aihc.Hackage.Cabal (BuildContext (..), collectMergedBuildInfo, conditionEvaluatorIn, extractPkgconfigDepends, installedLibraryTrees, isBuildable, targetFlagOverrides)
import Aihc.Hackage.Package
  ( Arch,
    FlagAssignment,
    FlagName,
    OS,
    PackageName,
    Version,
    VersionRange,
    anyVersion,
    intersectVersionRanges,
    lookupFlagAssignment,
    mkFlagAssignment,
    mkPackageName,
    packageNameOf,
    showVersion,
    showVersionRange,
    simplifyVersionRange,
    unFlagAssignment,
    unFlagName,
    unPackageName,
    versionFromList,
    withinRange,
  )
import Aihc.Hackage.Preprocessor (Preprocessor, preprocessorToolName)
import Control.Monad (foldM, forM, forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, execState, get, gets, modify', put, runStateT)
import Data.Char (toUpper)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (intercalate, nub, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Monoid (Sum)
import Data.Monoid.Null (MonoidNull)
import Data.Monoid.Null qualified as MonoidNull
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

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

-- | The executables of a root package that its stanzas select.
selectedExecutableTrees :: Stanzas -> Package -> [Conditional BuildInfo]
selectedExecutableTrees stanzas gpd =
  [ tree
  | Component (Executable name) tree <- packageComponents gpd,
    maybe True (Set.member name) (stanzasExecutables stanzas)
  ]

-- | The test suites and the benchmarks of a root package that its stanzas
-- select.
selectedTestTrees :: Stanzas -> Package -> [Conditional BuildInfo]
selectedTestTrees stanzas gpd =
  [tree | stanzasTests stanzas, Component (TestSuite _) tree <- packageComponents gpd]
    <> [tree | stanzasBenchmarks stanzas, Component (Benchmark _) tree <- packageComponents gpd]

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

-- | Who demanded a range of a package.
data Dependent
  = DependentRoot
  | DependentConstraint
  | DependentPackage !PackageName !Version !FlagAssignment
  deriving (Eq, Show)

-- | A search variable.
data Var
  = -- | Stands for the roots and the goals. It has the single version
    -- 'rootVersion', and its dependencies are the roots and goals.
    VarRoot
  | VarPackage !PackageName
  | -- | An automatic flag of a package that guards a dependency. Its
    -- versions are 'flagOff' and 'flagOn'.
    VarFlag !PackageName !FlagName
  deriving (Eq, Ord, Show)

rootVersion, unsupportedVersion, flagOff, flagOn :: Version
rootVersion = versionFromList [0]
unsupportedVersion = versionFromList [0]
flagOff = versionFromList [0]
flagOn = versionFromList [1]

flagVersions :: Set Version
flagVersions = Set.fromList [flagOff, flagOn]

flagVersion :: Bool -> Version
flagVersion on = if on then flagOn else flagOff

-- | A statement about one variable. A positive term says the variable
-- takes a version in the set; a negative term says it does not, which a
-- variable outside the plan also satisfies.
data Term
  = Positive !(Set Version)
  | Negative !(Set Version)
  deriving (Eq, Ord, Show)

-- | The intersection of two terms.
instance Semigroup Term where
  Positive a <> Positive b = Positive (Set.intersection a b)
  Positive a <> Negative b = Positive (Set.difference a b)
  Negative a <> Positive b = Positive (Set.difference b a)
  Negative a <> Negative b = Negative (Set.union a b)

-- | The term that excludes nothing.
instance Monoid Term where
  mempty = Negative Set.empty

instance MonoidNull Term where
  null (Positive _) = False
  null (Negative versions) = Set.null versions

negateTerm :: Term -> Term
negateTerm (Positive versions) = Negative versions
negateTerm (Negative versions) = Positive versions

-- | Every value that satisfies the first term satisfies the second.
subsetOf :: Term -> Term -> Bool
subsetOf (Positive a) (Positive b) = Set.isSubsetOf a b
subsetOf (Positive a) (Negative b) = Set.disjoint a b
subsetOf (Negative _) (Positive _) = False
subsetOf (Negative a) (Negative b) = Set.isSubsetOf b a

-- | No value satisfies both terms.
disjointTerms :: Term -> Term -> Bool
disjointTerms (Positive a) (Positive b) = Set.disjoint a b
disjointTerms (Positive a) (Negative b) = Set.isSubsetOf a b
disjointTerms (Negative a) (Positive b) = Set.isSubsetOf b a
disjointTerms (Negative _) (Negative _) = False

type IncompatId = Int

-- | A set of terms that cannot all hold.
data Incompat = Incompat
  { incTerms :: !(MonoidMap Var Term),
    incKind :: !Kind
  }
  deriving (Eq, Show)

-- | Where an incompatibility comes from. The root and the dependencies
-- are the external facts; a derived incompatibility names the two it was
-- combined from.
data Kind
  = -- | The root must be in the plan.
    KindRoot
  | -- | The root needs a package in a range. The flag says that the
    -- package has no candidate at all.
    KindRootNeeds !PackageName !VersionRange !Bool
  | -- | A constraint forbids the versions of a package outside a range.
    KindConstraint !PackageName !VersionRange
  | -- | The positive terms, a package with its flags, need a package in a
    -- range. The flag says that the package has no candidate at all.
    KindDependency !PackageName !VersionRange !Bool
  | -- | A version of a package has a searchable flag.
    KindFlag !PackageName !FlagName
  | -- | The library of a version of a package is not buildable on the
    -- target, with the flags of the terms.
    KindUnbuildable !PackageName
  | KindDerived !IncompatId !IncompatId
  deriving (Eq, Show)

-- | The incompatibilities a failed solve derived, and the one that shows
-- that no plan exists.
data Proof = Proof
  { proofIncompatibilities :: !(IntMap Incompat),
    proofRoot :: !IncompatId,
    -- | The versions of every package the proof mentions, in increasing
    -- order, so that a set of versions renders as a range.
    proofUniverses :: !(Map PackageName [Version])
  }
  deriving (Eq, Show)

data SolveFailure
  = -- | The derivation of an incompatibility that no plan satisfies.
    NoSolution !Proof
  | -- | The search stopped at the conflict limit; the proof is of the
    -- last conflict it saw.
    ConflictLimit !Int !Proof
  | -- | The plan has packages that aihc cannot build.
    NeedsUnsupported ![UnsupportedDependency]
  deriving (Eq, Show)

-- | The failure as an explanation a user can act on: the chain of facts
-- from the cabal files to the incompatibility that no plan satisfies.
renderSolveFailure :: SolveFailure -> String
renderSolveFailure failure =
  intercalate "\n" $
    case failure of
      NoSolution proof -> explain proof
      ConflictLimit limit proof ->
        ("Gave up after " <> show limit <> " conflicts; the last conflict was:") : explain proof
      NeedsUnsupported unsupported ->
        "The plan needs packages that aihc cannot build:" : concatMap renderUnsupported unsupported
  where
    renderUnsupported dependency =
      ("  " <> unPackageName (unsupportedPackage dependency) <> ": " <> unsupportedReason dependency <> ".")
        : case unsupportedPath dependency of
          [] -> ["    You asked for it directly."]
          path ->
            [ "    Dependency chain: "
                <> intercalate " -> " ([unPackageName name <> "-" <> showVersion version | (name, version) <- path] <> [unPackageName (unsupportedPackage dependency)])
            ]

-- | A package that aihc cannot build and that a plan needs.
data UnsupportedDependency = UnsupportedDependency
  { unsupportedPackage :: !PackageName,
    unsupportedReason :: !String,
    -- | A chain of dependencies to the package, from a root or goal to the
    -- release that depends on the package. It is empty when the package is
    -- a root or goal.
    unsupportedPath :: ![(PackageName, Version)]
  }
  deriving (Eq, Show)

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

-- | The packages that demanded a range of a goal, each with its range.
renderDependents :: [(Dependent, VersionRange)] -> String
renderDependents dependents =
  intercalate ", " [renderDependent dependent <> rangeSuffix range | (dependent, range) <- dependents]
  where
    rangeSuffix range
      | range == anyVersion = ""
      | otherwise = " (" <> showVersionRange range <> ")"
    renderDependent dependent =
      case dependent of
        DependentRoot -> "the root"
        DependentConstraint -> "a constraint"
        DependentPackage name version flags -> renderCandidateName name version flags

renderCandidateName :: PackageName -> Version -> FlagAssignment -> String
renderCandidateName name version flags =
  unPackageName name
    <> "-"
    <> showVersion version
    <> concat [" " <> (if value then "+" else "-") <> unFlagName flag | (flag, value) <- unFlagAssignment flags]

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

-- | The candidates and cabal files already fetched.
data Memo = Memo
  { memoCandidates :: !(Map PackageName [Candidate]),
    memoDescriptions :: !(Map (PackageName, Version, Maybe Int, CandidateSource) (Int, Package))
  }

memoCandidatesOf :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> StateT Memo m [Candidate]
memoCandidatesOf inputs config name = do
  known <- gets (Map.lookup name . memoCandidates)
  case known of
    Just candidates -> pure candidates
    Nothing -> do
      candidates <-
        if isUnsupported config name
          then pure []
          else lift (inputsCandidates inputs name (Map.lookup name (configPreferences config)))
      modify' (\memo -> memo {memoCandidates = Map.insert name candidates (memoCandidates memo)})
      pure candidates

memoDescriptionOf :: (Monad m) => SolverInputs m -> Candidate -> StateT Memo m (Int, Package)
memoDescriptionOf inputs candidate = do
  let key = (candidateName candidate, candidateVersion candidate, candidateRevision candidate, candidateSource candidate)
  known <- gets (Map.lookup key . memoDescriptions)
  case known of
    Just described -> pure described
    Nothing -> do
      described <- lift (inputsDescription inputs candidate)
      modify' (\memo -> memo {memoDescriptions = Map.insert key described (memoDescriptions memo)})
      pure described

alias :: SolverConfig -> PackageName -> PackageName
alias config name = fromMaybe name (Map.lookup name (configAliases config))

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

-- | One assignment of the partial solution: a decision when it has no
-- cause, else the derivation from the incompatibility it names.
data Assigned = Assigned
  { asgVar :: !Var,
    asgTerm :: !Term,
    asgLevel :: !Int,
    asgCause :: !(Maybe IncompatId)
  }

data Partial = Partial
  { -- | Newest first.
    partialHistory :: ![Assigned],
    -- | The intersection of the terms of each variable.
    partialTerms :: !(MonoidMap Var Term),
    partialDecisions :: !(Map Var Version),
    partialLevel :: !Int
  }

emptyPartial :: Partial
emptyPartial = Partial [] MonoidMap.empty Map.empty 0

assign :: Assigned -> Partial -> Partial
assign assigned partial =
  partial
    { partialHistory = assigned : partialHistory partial,
      partialTerms = MonoidMap.adjust (asgTerm assigned <>) (asgVar assigned) (partialTerms partial),
      partialDecisions =
        case (asgCause assigned, asgTerm assigned) of
          (Nothing, Positive versions) | [version] <- Set.toList versions -> Map.insert (asgVar assigned) version (partialDecisions partial)
          _ -> partialDecisions partial
    }

decideIn :: Var -> Version -> Partial -> Partial
decideIn var version partial =
  (assign (Assigned var (Positive (Set.singleton version)) level Nothing) partial) {partialLevel = level}
  where
    level = partialLevel partial + 1

-- | Drop every assignment above a decision level.
backtrackTo :: Int -> Partial -> Partial
backtrackTo level partial =
  (foldl (flip assign) emptyPartial (reverse (filter ((<= level) . asgLevel) (partialHistory partial)))) {partialLevel = level}

-- | How the partial solution stands to an incompatibility.
data Relation
  = -- | Every term holds: a conflict.
    Satisfied
  | -- | Every term but one holds, so the negation of that one follows.
    AlmostSatisfied !Var !Term
  | Inconclusive
  | Contradicted
  deriving (Eq, Show)

relationOf :: Partial -> Incompat -> Relation
relationOf partial inc = go Satisfied (MonoidMap.toList (incTerms inc))
  where
    go relation [] = relation
    go relation ((var, term) : rest)
      | subsetOf assigned term = go relation rest
      | disjointTerms assigned term = Contradicted
      | Satisfied <- relation = go (AlmostSatisfied var term) rest
      | otherwise = go Inconclusive rest
      where
        assigned = MonoidMap.get var (partialTerms partial)

-- | The key under which the dependency incompatibilities of the versions
-- of one package merge: the package, its flag terms, the dependency and
-- its term, and the range as written, for the explanation.
type MergeKey = (PackageName, MonoidMap Var Term, PackageName, Term, String)

data St = St
  { stIncompats :: !(IntMap Incompat),
    stNextId :: !IncompatId,
    -- | The live incompatibilities that mention each variable. A merged
    -- incompatibility leaves the index and stays in the store, since a
    -- derivation can name it.
    stIndex :: !(MonoidMap Var IntSet),
    stMerge :: !(Map MergeKey IncompatId),
    stPartial :: !Partial,
    stMemo :: !Memo,
    -- | The versions whose incompatibilities are in the store.
    stExpanded :: !(Set (Var, Version)),
    stConflicts :: !Int
  }

type Solve m = StateT St m

-- | Solve the roots and goals of the configuration.
--
-- When the configuration ignores the ranges on some packages, the solver
-- first obeys those ranges. It ignores them only when that solve fails.
-- A range on @base@ is frequently the only range that excludes a very old
-- release. If the solver ignores the range, it can find a plan with such a
-- release, for example @aeson-0.8.0.2@ next to @time-1.16@, although a
-- plan exists that obeys each range.
solve :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solve inputs config
  | Set.null (configUnbounded config) = solveGrowing inputs config
  | otherwise = do
      bounded <- solveGrowing inputs config {configUnbounded = Set.empty}
      case bounded of
        Right solution -> pure (Right solution)
        Left failure@(NeedsUnsupported _) -> pure (Left failure)
        Left _ -> solveGrowing inputs config

-- | Solve, and solve again while the solution uses more sub-libraries than
-- the configuration gives.
solveGrowing :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solveGrowing inputs config = do
  result <- solveOnce inputs config
  case result of
    Right solution | Just grown <- withUsedSubLibraries config solution -> solveGrowing inputs grown
    _ -> pure result

-- | Solve with the sub-libraries that the configuration gives.
solveOnce :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solveOnce inputs config =
  evalStateT start (St IntMap.empty 0 MonoidMap.empty Map.empty emptyPartial (Memo Map.empty Map.empty) Set.empty 0)
  where
    start = do
      _ <- addIncompat (Incompat (MonoidMap.singleton VarRoot (Negative (Set.singleton rootVersion))) KindRoot)
      forM_ [(alias config constrained, range) | ConstraintVersion constrained range <- configConstraints config] $ \(name, range) -> unless (isUnsupported config name) $ do
        universe <- universeOf inputs config (VarPackage name)
        let outside = Set.filter (\version -> not (withinRange version range)) universe
        unless (Set.null outside) $
          void (addIncompat (Incompat (MonoidMap.singleton (VarPackage name) (Positive outside)) (KindConstraint name range)))
      loop VarRoot

    loop var = do
      propagated <- propagate config var
      case propagated of
        Left failure -> pure (Left failure)
        Right () -> do
          next <- decide inputs config
          case next of
            Nothing -> do
              solution <- extractSolution inputs config
              pure $ case unsupportedDependencies config solution of
                [] -> Right solution
                unsupported -> Left (NeedsUnsupported unsupported)
            Just var' -> loop var'

lookupIncompat :: (Monad m) => IncompatId -> Solve m Incompat
lookupIncompat incId = gets (\st -> stIncompats st IntMap.! incId)

-- | Put an incompatibility in the store without indexing it.
store :: (Monad m) => Incompat -> Solve m IncompatId
store inc = do
  st <- get
  let incId = stNextId st
  put st {stIncompats = IntMap.insert incId inc (stIncompats st), stNextId = incId + 1}
  pure incId

indexIncompat :: (Monad m) => IncompatId -> Solve m ()
indexIncompat incId = do
  inc <- lookupIncompat incId
  modify' (\st -> st {stIndex = foldr (MonoidMap.adjust (IntSet.insert incId)) (stIndex st) (MonoidMap.nonNullKeys (incTerms inc))})

unindexIncompat :: (Monad m) => IncompatId -> Solve m ()
unindexIncompat incId = do
  inc <- lookupIncompat incId
  modify' (\st -> st {stIndex = foldr (MonoidMap.adjust (IntSet.delete incId)) (stIndex st) (MonoidMap.nonNullKeys (incTerms inc))})

addIncompat :: (Monad m) => Incompat -> Solve m IncompatId
addIncompat inc = do
  incId <- store inc
  indexIncompat incId
  pure incId

candidatesOf :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Solve m [Candidate]
candidatesOf inputs config name = withMemo (memoCandidatesOf inputs config name)

descriptionOf :: (Monad m) => SolverInputs m -> Candidate -> Solve m (Int, Package)
descriptionOf inputs candidate = withMemo (memoDescriptionOf inputs candidate)

-- | Run a fetch against the memo of the search.
withMemo :: (Monad m) => StateT Memo m a -> Solve m a
withMemo action = do
  memo <- gets stMemo
  (result, memo') <- lift (runStateT action memo)
  modify' (\st -> st {stMemo = memo'})
  pure result

-- | The versions a variable can take: one for the root, two for a flag,
-- the candidates of a package. A package that aihc cannot build has one
-- version, which 'wantedVersions' puts in each range.
universeOf :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Solve m (Set Version)
universeOf inputs config var =
  case var of
    VarRoot -> pure (Set.singleton rootVersion)
    VarFlag _ _ -> pure flagVersions
    VarPackage name
      | isUnsupported config name -> pure (Set.singleton unsupportedVersion)
      | otherwise -> Set.fromList . map candidateVersion <$> candidatesOf inputs config name

-- | The versions of a package that a range permits.
wantedVersions :: SolverConfig -> PackageName -> VersionRange -> Set Version -> Set Version
wantedVersions config name range universe
  | isUnsupported config name = universe
  | otherwise = Set.filter (`withinRange` range) universe

-- | Whether aihc can never build the package.
isUnsupported :: SolverConfig -> PackageName -> Bool
isUnsupported config name = Map.member name (configUnsupported config)

-- | The candidate of a package at a version. The first one when a
-- version is listed twice, as a local package before a Hackage release.
candidateAt :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Version -> Solve m Candidate
candidateAt inputs config name version = do
  candidates <- candidatesOf inputs config name
  case [candidate | candidate <- candidates, candidateVersion candidate == version] of
    candidate : _ -> pure candidate
    [] -> error ("solver: no candidate " <> unPackageName name <> "-" <> showVersion version)

-- | Unit propagation from a variable whose terms changed. A conflict goes
-- through resolution, and propagation continues from the variable the
-- learned incompatibility decides.
propagate :: (Monad m) => SolverConfig -> Var -> Solve m (Either SolveFailure ())
propagate config start = go (Set.singleton start)
  where
    go changed =
      case Set.minView changed of
        Nothing -> pure (Right ())
        Just (var, rest) -> do
          ids <- gets (IntSet.toDescList . MonoidMap.get var . stIndex)
          step rest ids

    step changed [] = go changed
    step changed (incId : ids) = do
      inc <- lookupIncompat incId
      partial <- gets stPartial
      case relationOf partial inc of
        Satisfied -> do
          resolved <- resolveConflict config incId
          case resolved of
            Left failure -> pure (Left failure)
            Right rootCause -> do
              cause <- lookupIncompat rootCause
              partial' <- gets stPartial
              case relationOf partial' cause of
                AlmostSatisfied var term -> do
                  derive var term rootCause
                  go (Set.singleton var)
                relation -> error ("solver: the learned incompatibility is " <> show relation)
        AlmostSatisfied var term -> do
          derive var term incId
          step (Set.insert var changed) ids
        _ -> step changed ids

derive :: (Monad m) => Var -> Term -> IncompatId -> Solve m ()
derive var term cause =
  modify' (\st -> st {stPartial = assign (Assigned var (negateTerm term) (partialLevel (stPartial st)) (Just cause)) (stPartial st)})

-- | An incompatibility that no plan satisfies: no term, or the root alone.
isFailure :: Incompat -> Bool
isFailure inc =
  case MonoidMap.toList (incTerms inc) of
    [] -> True
    [(VarRoot, Positive _)] -> True
    _ -> False

-- | Combine the conflict with the causes of its satisfiers until it has one
-- term at the current decision level, go back to the level that leaves
-- that term open, and keep the result.
resolveConflict :: (Monad m) => SolverConfig -> IncompatId -> Solve m (Either SolveFailure IncompatId)
resolveConflict config conflictId = do
  conflicts <- gets ((+ 1) . stConflicts)
  modify' (\st -> st {stConflicts = conflicts})
  if conflicts > configMaxConflicts config
    then Left . ConflictLimit (configMaxConflicts config) <$> proofOf conflictId
    else go False conflictId
  where
    go isNew incId = do
      inc <- lookupIncompat incId
      if isFailure inc
        then Left . NoSolution <$> proofOf incId
        else do
          history <- gets (zip [0 :: Int ..] . reverse . partialHistory . stPartial)
          let satisfiedAt = firstSatisfying history
              satisfiers = [(each, eachTerm, fromMaybe (error "solver: a conflict with an open term") (satisfiedAt each eachTerm)) | (each, eachTerm) <- MonoidMap.toList (incTerms inc)]
              (var, term, (_, satisfier)) = last (sortOn (\(_, _, (index, _)) -> index) satisfiers)
              newTerm = negateTerm (asgTerm satisfier <> negateTerm term)
              previousLevel =
                maximum
                  ( 1
                      : [asgLevel other | (otherVar, _, (_, other)) <- satisfiers, otherVar /= var]
                        <> [asgLevel earlier | not (MonoidNull.null newTerm), Just (_, earlier) <- [satisfiedAt var newTerm]]
                  )
          case asgCause satisfier of
            Just causeId | previousLevel == asgLevel satisfier -> do
              cause <- lookupIncompat causeId
              let terms = MonoidMap.set var newTerm (incTerms inc <> incTerms cause)
              newId <- store (Incompat (dropRoot terms) (KindDerived incId causeId))
              go True newId
            _ -> do
              modify' (\st -> st {stPartial = backtrackTo previousLevel (stPartial st)})
              when isNew (indexIncompat incId)
              pure (Right incId)

    -- The root is always in the plan, so a positive root term adds
    -- nothing to an incompatibility with other terms.
    dropRoot terms
      | MonoidMap.nonNullCount terms > 1, Positive _ <- MonoidMap.get VarRoot terms = MonoidMap.nullify VarRoot terms
      | otherwise = terms

-- | The first assignment at which the terms of a variable so far satisfy
-- a term, with its position in the history.
firstSatisfying :: [(Int, Assigned)] -> Var -> Term -> Maybe (Int, Assigned)
firstSatisfying history var term = go mempty history
  where
    go _ [] = Nothing
    go acc ((index, assigned) : rest)
      | asgVar assigned /= var = go acc rest
      | otherwise =
          let acc' = asgTerm assigned <> acc
           in if subsetOf acc' term then Just (index, assigned) else go acc' rest

-- | Pick the undecided variable with the fewest versions left and a version
-- for it, add the incompatibilities of that version, and decide it unless
-- one of them already rules it out. The result is the variable to
-- propagate from, or 'Nothing' when every variable in the plan is decided.
--
-- The flags of a package are decided before any other package, as part
-- of the choice of the package. A conflict between a flag at its default
-- and a package decided later then changes the package, and the flag only
-- when no version of the later packages helps.
--
-- A backjump can remove the decision of a package and keep a term of one
-- of its flags. That flag waits until the package has a version again,
-- since the default of the flag comes from that version.
decide :: (Monad m) => SolverInputs m -> SolverConfig -> Solve m (Maybe Var)
decide inputs config = do
  partial <- gets stPartial
  let pending =
        [ ((rank var, Set.size allowed, var), var, allowed)
        | (var, Positive allowed) <- MonoidMap.toList (partialTerms partial),
          not (Map.member var (partialDecisions partial))
        ]
      rank :: Var -> Int
      rank var = case var of
        VarPackage _ -> 1
        VarFlag name _
          | Map.member (VarPackage name) (partialDecisions partial) -> 0
          | otherwise -> 2
        VarRoot -> 0
  case sortOn (\(key, _, _) -> key) pending of
    [] -> pure Nothing
    (_, var, allowed) : _ -> do
      version <- chooseVersion inputs config var allowed
      prefetchOlder inputs config var version allowed
      expand inputs config var version
      ids <- gets (IntSet.toDescList . MonoidMap.get var . stIndex)
      partial' <- gets stPartial
      let trial = decideIn var version partial'
      satisfied <- or <$> mapM (fmap ((== Satisfied) . relationOf trial) . lookupIncompat) ids
      unless satisfied $
        modify' (\st -> st {stPartial = decideIn var version (stPartial st)})
      pure (Just var)

-- | When the solver tries a second version of a package, it often goes on
-- to try older versions one at a time, and each try reads one cabal file.
-- Thus a try after the first gives a hint for the next older versions, so
-- that their cabal files arrive at the same time.
prefetchOlder :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Version -> Set Version -> Solve m ()
prefetchOlder inputs config var version allowed =
  case var of
    VarPackage name -> do
      expanded <- gets stExpanded
      -- The set is ordered by the variable first, so the tries of this
      -- package are one range of it.
      let tried = Set.takeWhileAntitone ((== var) . fst) (Set.dropWhileAntitone ((< var) . fst) expanded)
          retry = any ((/= version) . snd) tried
          older = take olderPrefetchCount (Set.toDescList (fst (Set.split version allowed)))
          fresh = [candidate | candidate <- older, not (Set.member (var, candidate) expanded)]
      when (retry && not (null fresh)) $ do
        candidates <- mapM (candidateAt inputs config name) fresh
        lift (inputsPrefetchDescriptions inputs candidates)
    _ -> pure ()

-- | How many older versions a hint of 'prefetchOlder' names.
olderPrefetchCount :: Int
olderPrefetchCount = 8

-- | The version to try first: the preferred one when the lock has one,
-- else the newest that is not deprecated, else the newest.
chooseVersion :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Set Version -> Solve m Version
chooseVersion inputs config var allowed =
  case var of
    VarRoot -> pure rootVersion
    VarFlag name flag -> do
      decisions <- gets (partialDecisions . stPartial)
      preferred <- case Map.lookup name (configPreferences config) >>= lookupFlagAssignment flag . preferredFlags of
        Just value -> pure value
        Nothing -> do
          -- The default of the flag in the decided version of the package,
          -- unless the other value needs fewer packages that aihc cannot
          -- build, or as many of them and fewer missing pkg-config modules.
          case Map.lookup (VarPackage name) decisions of
            Just version -> do
              candidate <- candidateAt inputs config name version
              (_, gpd) <- descriptionOf inputs candidate
              let defaultValue = fromMaybe True (lookup flag [(flagName f, flagDefault f) | f <- packageFlags gpd])
                  setup = flagSetup config name (Map.lookup name (configRoots config)) gpd
                  root = Map.lookup name (configRoots config)
                  missingWith value =
                    let flags =
                          completeFlags
                            setup
                            [ (searched, if searched == flag then value else maybe (setupDefaults setup Map.! searched) (== flagOn) (Map.lookup (VarFlag name searched) decisions))
                            | searched <- setupSearched setup
                            ]
                     in ( length (filter (isUnsupported config) (Map.keys (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd))),
                          length (missingPkgConfigModules config name flags root gpd)
                        )
              pure (if missingWith (not defaultValue) < missingWith defaultValue then not defaultValue else defaultValue)
            Nothing -> pure True
      pure (if Set.member (flagVersion preferred) allowed then flagVersion preferred else flagVersion (not preferred))
    VarPackage name | isUnsupported config name -> pure unsupportedVersion
    VarPackage name -> do
      candidates <- candidatesOf inputs config name
      let deprecated = Set.fromList [candidateVersion candidate | candidate <- candidates, candidateDeprecated candidate]
          fresh = Set.difference allowed deprecated
          preferred = [version | Just preference <- [Map.lookup name (configPreferences config)], let version = preferredVersion preference, Set.member version allowed]
      pure $ case preferred of
        version : _ -> version
        []
          | not (Set.null fresh) -> Set.findMax fresh
          | not (Set.null allowed) -> Set.findMax allowed
          | otherwise -> error ("solver: no version left for " <> unPackageName name)

-- | Put the incompatibilities of one version of a variable in the store,
-- once.
expand :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Version -> Solve m ()
expand inputs config var version = do
  done <- gets (Set.member (var, version) . stExpanded)
  unless done $ do
    modify' (\st -> st {stExpanded = Set.insert (var, version) (stExpanded st)})
    case var of
      VarFlag _ _ -> pure ()
      VarRoot -> do
        let needed = [(alias config name, anyVersion) | name <- Map.keys (configRoots config)] <> [(alias config name, range) | (name, range) <- configGoals config]
        prefetch inputs config needed
        forM_ needed $ \(name, range) -> do
          universe <- universeOf inputs config (VarPackage name)
          let wanted = wantedVersions config name range universe
          addIncompat
            ( Incompat
                ( MonoidMap.fromList
                    [ (VarRoot, Positive (Set.singleton rootVersion)),
                      (VarPackage name, Negative wanted)
                    ]
                )
                (KindRootNeeds name range (Set.null universe))
            )
      VarPackage name -> unless (isUnsupported config name) (expandPackage inputs config name version)

expandPackage :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Version -> Solve m ()
expandPackage inputs config name version = do
  candidate <- candidateAt inputs config name version
  (_, gpd) <- descriptionOf inputs candidate
  let root = Map.lookup name (configRoots config)
      setup = flagSetup config name root gpd
      self = MonoidMap.singleton (VarPackage name) (Positive (Set.singleton version))
      flagTermsOf flags =
        MonoidMap.fromList
          [ (VarFlag name flag, Positive (Set.singleton (flagVersion value)))
          | (flag, value) <- flags
          ]
  forM_ (setupSearched setup) $ \flag ->
    addIncompat
      ( Incompat
          (self <> MonoidMap.singleton (VarFlag name flag) (Negative flagVersions))
          (KindFlag name flag)
      )
  let assignments = sequence [[(flag, False), (flag, True)] | flag <- setupSearched setup]
  -- A different package uses the library of a package that is not a root.
  -- Thus the version is not possible when that library is not buildable on
  -- the target. Cabal also rejects such a version. Without this, the plan
  -- has a library without modules, and an import of its modules fails.
  when (isNothing root) $
    forM_ assignments $ \flags ->
      case unbuildableLibraries (configPlatform config) (completeFlags setup flags) (demandedSubLibraries config name) gpd of
        [] -> pure ()
        _ ->
          void $
            addIncompat
              ( Incompat
                  (self <> flagTermsOf flags)
                  (KindUnbuildable name)
              )
  -- The dependencies under every assignment of the searched flags, grouped
  -- by dependency and range. A flag that no assignment of the group
  -- depends on is left out of its terms.
  let grouped =
        Map.fromListWith
          (\(range, new) (_, old) -> (range, old <> new))
          [ ((dependency, showVersionRange range), (range, [Map.fromList flags]))
          | flags <- assignments,
            (dependency, range) <- Map.toAscList (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) (completeFlags setup flags) (demandedSubLibraries config name) root gpd)
          ]
  prefetch inputs config [(dependency, range) | ((dependency, _), (range, _)) <- Map.toAscList grouped]
  forM_ (Map.toAscList grouped) $ \((dependency, _), (range, under)) -> do
    universe <- universeOf inputs config (VarPackage dependency)
    let wanted = wantedVersions config dependency range universe
        relevant = [flag | flag <- setupSearched setup, not (all (\flags -> Map.adjust not flag flags `elem` under) under)]
        conditions = nub [Map.restrictKeys flags (Set.fromList relevant) | flags <- under]
    forM_ conditions $ \condition ->
      addDependency
        name
        version
        (flagTermsOf (Map.toAscList condition))
        dependency
        range
        wanted
        (Set.null universe)

-- | Give the inputs a hint about the packages that the solver will want
-- next. A package whose candidates the solver has already is left out.
prefetch :: (Monad m) => SolverInputs m -> SolverConfig -> [(PackageName, VersionRange)] -> Solve m ()
prefetch inputs config needed = do
  known <- gets (memoCandidates . stMemo)
  let wanted =
        Map.fromListWith
          (flip (<>))
          [ (name, [range])
          | (name, range) <- needed,
            not (Map.member name known),
            not (isUnsupported config name)
          ]
  unless (Map.null wanted) $
    lift (inputsPrefetch inputs [prefetchFor config name ranges | (name, ranges) <- Map.toAscList wanted])

-- | The hint for one package. Its dependencies use the default flags, as
-- 'unavailablePackages' does. The solver can choose other flags, but the
-- hint only has to be probable.
prefetchFor :: SolverConfig -> PackageName -> [VersionRange] -> Prefetch
prefetchFor config name ranges =
  Prefetch
    { prefetchName = name,
      prefetchPreference = Map.lookup name (configPreferences config),
      prefetchRanges = ranges,
      prefetchNext = \gpd ->
        let root = Map.lookup name (configRoots config)
            setup = flagSetup config name root gpd
            flags = completeFlags setup [(flag, setupDefaults setup Map.! flag) | flag <- setupSearched setup]
         in [ prefetchFor config dependency [range]
            | (dependency, range) <- Map.toAscList (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd),
              not (isUnsupported config dependency)
            ]
    }

-- | Add a dependency incompatibility, or widen the versions of the one
-- that the other versions of the package added for the same dependency.
addDependency :: (Monad m) => PackageName -> Version -> MonoidMap Var Term -> PackageName -> VersionRange -> Set Version -> Bool -> Solve m ()
addDependency name version flagTerms dependency range wanted unknown = do
  let dependencyTerm = Negative wanted
      key = (name, flagTerms, dependency, dependencyTerm, showVersionRange range)
  existing <- gets (Map.lookup key . stMerge)
  newId <- case existing of
    Just oldId -> do
      old <- lookupIncompat oldId
      let versions = case MonoidMap.get (VarPackage name) (incTerms old) of
            Positive known -> known
            Negative _ -> Set.empty
      unindexIncompat oldId
      addIncompat old {incTerms = MonoidMap.set (VarPackage name) (Positive (Set.insert version versions)) (incTerms old)}
    Nothing ->
      addIncompat
        ( Incompat
            ( mconcat
                [ MonoidMap.singleton (VarPackage name) (Positive (Set.singleton version)),
                  flagTerms,
                  MonoidMap.singleton (VarPackage dependency) dependencyTerm
                ]
            )
            (KindDependency dependency range unknown)
        )
  modify' (\st -> st {stMerge = Map.insert key newId (stMerge st)})

-- | The assignments of the decided packages.
extractSolution :: (Monad m) => SolverInputs m -> SolverConfig -> Solve m Solution
extractSolution inputs config = do
  decisions <- gets (partialDecisions . stPartial)
  assignments <- forM [(name, version) | (VarPackage name, version) <- Map.toAscList decisions, not (isUnsupported config name)] $ \(name, version) -> do
    candidate <- candidateAt inputs config name version
    (revision, gpd) <- descriptionOf inputs candidate
    let root = Map.lookup name (configRoots config)
        setup = flagSetup config name root gpd
        flags =
          completeFlags
            setup
            [ (flag, maybe (setupDefaults setup Map.! flag) (== flagOn) (Map.lookup (VarFlag name flag) decisions))
            | flag <- setupSearched setup
            ]
    pure
      ( name,
        Assignment
          { assignmentVersion = version,
            assignmentRevision = revision,
            assignmentFlags = flags,
            assignmentSource = candidateSource candidate,
            assignmentDependencies = candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd,
            assignmentUsedSubLibraries = usedSubLibraries (configPlatform config) (configAliases config) flags (demandedSubLibraries config name) root gpd,
            assignmentSubLibraries = demandedSubLibraries config name
          }
      )
  pure (Map.fromList assignments)

proofOf :: (Monad m) => IncompatId -> Solve m Proof
proofOf incId = do
  st <- get
  pure
    Proof
      { proofIncompatibilities = stIncompats st,
        proofRoot = incId,
        proofUniverses = Map.map (Set.toAscList . Set.fromList . map candidateVersion) (memoCandidates (stMemo st))
      }

-- | Write the derivation of the proof's incompatibility, as Dart's @pub@
-- does: one line per derived incompatibility, with the external facts
-- inline, and a number for a derived incompatibility that two derivations
-- share.
explain :: Proof -> [String]
explain proof =
  case incKind rootInc of
    KindDerived _ _ -> reverse (writerLines (execState (visit (proofRoot proof) False) (Writer [] IntMap.empty 1)))
    _ -> [capitalise (external rootInc) <> "."]
  where
    rootInc = incompat (proofRoot proof)
    incompat incId = proofIncompatibilities proof IntMap.! incId

    -- How many derivations use each derived incompatibility.
    uses :: MonoidMap Int (Sum Int)
    uses = countUses MonoidMap.empty (proofRoot proof)
    countUses counts incId
      | MonoidMap.nonNullKey incId counts = counted
      | KindDerived left right <- incKind (incompat incId) =
          countUses (countUses counted left) right
      | otherwise = counts
      where
        counted = MonoidMap.adjust (+ 1) incId counts

    isDerived incId = case incKind (incompat incId) of
      KindDerived _ _ -> True
      _ -> False

    -- A derived incompatibility whose two causes are external.
    isSingleLine incId = case incKind (incompat incId) of
      KindDerived left right -> not (isDerived left) && not (isDerived right)
      _ -> False

    conclusionOf incId =
      let inc = incompat incId
       in if isFailure inc then "no plan exists" else describe proof inc

    numberOf incId = gets (IntMap.lookup incId . writerNumbers)

    visit incId isConclusion =
      case incKind (incompat incId) of
        KindDerived left right -> visitDerived incId isConclusion left right (conclusionOf incId)
        _ -> write incId isConclusion (capitalise (external (incompat incId)) <> ".")

    visitDerived incId isConclusion left right conclusion =
      case (isDerived left, isDerived right) of
        (False, False) ->
          write incId isConclusion ("Because " <> external (incompat left) <> " and " <> external (incompat right) <> ", " <> conclusion <> ".")
        (True, True) -> do
          leftNumber <- numberOf left
          rightNumber <- numberOf right
          case (leftNumber, rightNumber) of
            (Just a, Just b) ->
              write incId isConclusion ("Because " <> describe proof (incompat left) <> " (" <> show a <> ") and " <> describe proof (incompat right) <> " (" <> show b <> "), " <> conclusion <> ".")
            (Just a, Nothing) -> do
              visit right False
              write incId isConclusion ("And because " <> describe proof (incompat left) <> " (" <> show a <> "), " <> conclusion <> ".")
            (Nothing, Just b) -> do
              visit left False
              write incId isConclusion ("And because " <> describe proof (incompat right) <> " (" <> show b <> "), " <> conclusion <> ".")
            (Nothing, Nothing)
              | isSingleLine left -> do
                  visit right False
                  visit left False
                  write incId isConclusion ("Thus, " <> conclusion <> ".")
              | isSingleLine right -> do
                  visit left False
                  visit right False
                  write incId isConclusion ("Thus, " <> conclusion <> ".")
              | otherwise -> do
                  visit left True
                  visit right False
                  number <- numberOf left
                  write incId isConclusion ("And because " <> describe proof (incompat left) <> maybe "" (\n -> " (" <> show n <> ")") number <> ", " <> conclusion <> ".")
        (True, False) -> derivedAndExternal incId isConclusion left right conclusion
        (False, True) -> derivedAndExternal incId isConclusion right left conclusion

    derivedAndExternal incId isConclusion derived ext conclusion = do
      number <- numberOf derived
      case number of
        Just n ->
          write incId isConclusion ("Because " <> external (incompat ext) <> " and " <> describe proof (incompat derived) <> " (" <> show n <> "), " <> conclusion <> ".")
        Nothing ->
          -- A chain of one derived and one external cause reads as one
          -- line per step; the step before is folded into this line when
          -- it has no number of its own.
          case incKind (incompat derived) of
            KindDerived a b
              | isDerived a,
                not (isDerived b),
                MonoidMap.get derived uses < 2 -> do
                  visit a False
                  write incId isConclusion ("And because " <> external (incompat b) <> " and " <> external (incompat ext) <> ", " <> conclusion <> ".")
              | isDerived b,
                not (isDerived a),
                MonoidMap.get derived uses < 2 -> do
                  visit b False
                  write incId isConclusion ("And because " <> external (incompat a) <> " and " <> external (incompat ext) <> ", " <> conclusion <> ".")
            _ -> do
              visit derived False
              write incId isConclusion ("And because " <> external (incompat ext) <> ", " <> conclusion <> ".")

    write incId isConclusion line = do
      writer <- get
      let numbered = isConclusion || MonoidMap.get incId uses > 1
          number = writerNext writer
      put
        writer
          { writerLines = (if numbered then line <> " (" <> show number <> ")" else line) : writerLines writer,
            writerNumbers = if numbered then IntMap.insert incId number (writerNumbers writer) else writerNumbers writer,
            writerNext = if numbered then number + 1 else number
          }

    external inc =
      case incKind inc of
        KindRoot -> "the root must be in the plan"
        KindRootNeeds dependency range unknown -> "the root needs " <> dependencyText dependency range <> noneSuffix inc dependency unknown
        KindConstraint dependency range -> "a constraint needs " <> dependencyText dependency range
        KindDependency dependency range unknown -> dependentsText inc <> " needs " <> dependencyText dependency range <> noneSuffix inc dependency unknown
        KindFlag _ flag -> dependentsText inc <> " has the automatic flag " <> unFlagName flag
        KindUnbuildable _ -> dependentsText inc <> " has a library that is not buildable on the target"
        KindDerived _ _ -> describe proof inc

    dependencyText dependency range
      | range == anyVersion = unPackageName dependency
      | otherwise = unPackageName dependency <> " " <> showVersionRange range

    noneSuffix inc dependency unknown
      | unknown = ", which is an unknown package"
      | MonoidMap.nonNullKey (VarPackage dependency) (incTerms inc) = ""
      | otherwise = ", which no version of " <> unPackageName dependency <> " satisfies"

    -- The package and the flags of a dependency incompatibility.
    dependentsText inc =
      unwords
        ( [renderPositive proof var versions | (var@(VarPackage _), Positive versions) <- MonoidMap.toList (incTerms inc)]
            <> [(if versions == Set.singleton flagOn then "+" else "-") <> unFlagName flag | (VarFlag _ flag, Positive versions) <- MonoidMap.toList (incTerms inc)]
        )

data Writer = Writer
  { writerLines :: ![String],
    writerNumbers :: !(IntMap Int),
    writerNext :: !Int
  }

capitalise :: String -> String
capitalise [] = []
capitalise (c : rest) = toUpper c : rest

-- | A derived incompatibility as a sentence about its terms.
describe :: Proof -> Incompat -> String
describe proof inc =
  case (positives, negatives) of
    ([], []) -> "no plan exists"
    ([(VarRoot, _)], []) -> "no plan exists"
    ([positive], []) -> renderPos positive <> " is forbidden"
    ([], [negative]) -> renderNeg negative <> " is required"
    ([positive], [negative]) -> renderPos positive <> " requires " <> renderNeg negative
    ([first, second], []) -> renderPos first <> " is incompatible with " <> renderPos second
    (_, []) -> "one of " <> intercalate ", " (map renderPos positives) <> " must be false"
    ([], _) -> "one of " <> intercalate ", " (map renderNeg negatives) <> " must be true"
    _ -> "if " <> intercalate " and " (map renderPos positives) <> " then " <> intercalate " or " (map renderNeg negatives)
  where
    positives = [(var, versions) | (var, Positive versions) <- MonoidMap.toList (incTerms inc)]
    negatives = [(var, versions) | (var, Negative versions) <- MonoidMap.toList (incTerms inc)]
    renderPos = uncurry (renderPositive proof)
    renderNeg = uncurry (renderNegative proof)

-- | A positive term: the variable takes one of the versions.
renderPositive :: Proof -> Var -> Set Version -> String
renderPositive proof var versions =
  case var of
    VarRoot -> "the root"
    VarFlag name flag -> renderFlag name flag versions
    VarPackage name
      | Set.size versions > 1, Just universe <- Map.lookup name (proofUniverses proof), Set.fromList universe == versions -> "every version of " <> unPackageName name
      | otherwise -> renderPackageSet proof name versions

-- | A negative term as the thing it requires when negated.
renderNegative :: Proof -> Var -> Set Version -> String
renderNegative proof var versions =
  case var of
    VarRoot -> "the root"
    VarFlag name flag -> renderFlag name flag versions
    VarPackage name
      | Set.size versions > 1, Just universe <- Map.lookup name (proofUniverses proof), Set.fromList universe == versions -> unPackageName name
      | otherwise -> renderPackageSet proof name versions

renderFlag :: PackageName -> FlagName -> Set Version -> String
renderFlag name flag versions
  | versions == Set.singleton flagOn = unPackageName name <> " +" <> unFlagName flag
  | versions == Set.singleton flagOff = unPackageName name <> " -" <> unFlagName flag
  | otherwise = "the flag " <> unFlagName flag <> " of " <> unPackageName name

-- | A package at one version, or with a range over its known versions.
renderPackageSet :: Proof -> PackageName -> Set Version -> String
renderPackageSet proof name versions =
  case Set.toAscList versions of
    [version] -> unPackageName name <> "-" <> showVersion version
    _ -> unPackageName name <> " " <> renderVersionSet (Map.findWithDefault (Set.toAscList versions) name (proofUniverses proof)) versions

-- | A set of versions as a union of ranges over the known versions, so
-- that consecutive known versions join into one range.
renderVersionSet :: [Version] -> Set Version -> String
renderVersionSet universe versions =
  intercalate " || " (map run (runs universe) <> ["==" <> showVersion version | version <- Set.toAscList versions, version `notElem` universe])
  where
    runs [] = []
    runs (version : rest)
      | Set.member version versions =
          let (inside, outside) = span (`Set.member` versions) rest
           in (version : inside) : runs outside
      | otherwise = runs rest
    run inside =
      case (inside, reverse inside) of
        ([version], _) -> "==" <> showVersion version
        (first : _, final : _) -> ">=" <> showVersion first <> " && <=" <> showVersion final
        _ -> ""

-- | The automatic flags of a package that guard a @build-depends@ clause
-- in a component that contributes dependencies. Only these can change the
-- plan, so only these are searched.
searchableFlags :: (OS, Arch) -> Maybe Stanzas -> Package -> [FlagName]
searchableFlags _ root gpd =
  [ flagName flag
  | flag <- packageFlags gpd,
    not (flagManual flag),
    flagName flag `Set.member` guarding
  ]
  where
    guarding =
      Set.unions
        ( map guardingFlags (allLibraryTrees gpd)
            <> concat
              [ map guardingFlags (selectedExecutableTrees stanzas gpd)
                  <> map guardingFlags (selectedTestTrees stanzas gpd)
              | Just stanzas <- [root]
              ]
        )

-- | The flags in the conditions of the branches under which some node
-- states a dependency.
guardingFlags :: Conditional BuildInfo -> Set.Set FlagName
guardingFlags = guardingFlagsOf (not . null . dependencies)

-- | The flags in the conditions of the branches under which some node has
-- the property.
guardingFlagsOf :: (BuildInfo -> Bool) -> Conditional BuildInfo -> Set.Set FlagName
guardingFlagsOf property tree =
  Set.unions (map branch (branches tree))
  where
    branch (Branch condition thenTree elseTree) =
      Set.unions
        ( [conditionFlags condition | holds thenTree || maybe False holds elseTree]
            <> [guardingFlagsOf property thenTree]
            <> [guardingFlagsOf property subtree | Just subtree <- [elseTree]]
        )
    holds subtree =
      property (unconditional subtree)
        || any (\(Branch _ t e) -> holds t || maybe False holds e) (branches subtree)

-- | The automatic flags of a package that guard a @pkgconfig-depends@
-- module that the host does not have. The solver searches them, so that it
-- can select the branch without the module.
pkgConfigFlags :: SolverConfig -> Maybe Stanzas -> Package -> [FlagName]
pkgConfigFlags config root gpd =
  case configPkgConfigModules config of
    Nothing -> []
    Just available ->
      let missing build = any (`Set.notMember` available) (extractPkgconfigDepends build)
          guarding =
            Set.unions
              ( map (guardingFlagsOf missing) (allLibraryTrees gpd)
                  <> [guardingFlagsOf missing tree | Just stanzas <- [root], tree <- selectedExecutableTrees stanzas gpd]
              )
       in [flagName flag | flag <- packageFlags gpd, not (flagManual flag), flagName flag `Set.member` guarding]

-- | The @pkgconfig-depends@ modules that a candidate names under one flag
-- assignment and that the host does not have.
missingPkgConfigModules :: SolverConfig -> PackageName -> FlagAssignment -> Maybe Stanzas -> Package -> [String]
missingPkgConfigModules config name flags root gpd =
  case configPkgConfigModules config of
    Nothing -> []
    Just available ->
      nub
        [ module'
        | build <- contributingBuildInfos (configPlatform config) flags (demandedSubLibraries config name) root gpd,
          module' <- extractPkgconfigDepends build,
          module' `Set.notMember` available
        ]

conditionFlags :: Condition -> Set.Set FlagName
conditionFlags condition =
  case condition of
    FlagValue flag -> Set.singleton flag
    Literal _ -> Set.empty
    OS _ -> Set.empty
    Arch _ -> Set.empty
    Impl _ _ -> Set.empty
    Not inner -> conditionFlags inner
    Or left right -> Set.union (conditionFlags left) (conditionFlags right)
    And left right -> Set.union (conditionFlags left) (conditionFlags right)

-- | All library trees. A flag can change which sub-libraries an install
-- builds, so the flag search examines each of them.
allLibraryTrees :: Package -> [Conditional BuildInfo]
allLibraryTrees gpd = [tree | Component (Library _) tree <- packageComponents gpd]

-- | The build infos of the components that contribute dependencies under
-- one flag assignment: the buildable libraries that an install builds, and for a root package its
-- executables and requested stanzas as well. The set gives the
-- sub-libraries that other packages of the plan or the selected test
-- suites of the package depend on.
contributingBuildInfos :: (OS, Arch) -> FlagAssignment -> Set Text -> Maybe Stanzas -> Package -> [BuildInfo]
contributingBuildInfos platform flags demanded root gpd =
  map snd (taggedBuildInfos platform flags demanded root gpd)

-- | The contributing build infos, each with 'True' for a library and
-- 'False' for an executable, a test suite, or a benchmark.
taggedBuildInfos :: (OS, Arch) -> FlagAssignment -> Set Text -> Maybe Stanzas -> Package -> [(Bool, BuildInfo)]
taggedBuildInfos (os, arch) flags demanded root gpd =
  filter
    (isBuildable . snd)
    ( [(True, merged tree) | (_, tree) <- installedLibraryTrees evalCond demanded gpd]
        <> concat
          [ map ((False,) . merged) (selectedExecutableTrees stanzas gpd)
              <> map ((False,) . merged) (selectedTestTrees stanzas gpd)
          | Just stanzas <- [root]
          ]
    )
  where
    evalCond = conditionEvaluatorIn (BuildContext os arch flags demanded) gpd
    merged = collectMergedBuildInfo evalCond

-- | The libraries of a package that a different package uses, and that are
-- not buildable under one flag assignment. These are the main library and
-- the sub-libraries that the set gives. 'Nothing' is the main library.
unbuildableLibraries :: (OS, Arch) -> FlagAssignment -> Set Text -> Package -> [Maybe Text]
unbuildableLibraries (os, arch) flags demanded gpd =
  [ library
  | Component (Library libraryName) tree <- packageComponents gpd,
    let library = case libraryName of
          MainLibrary -> Nothing
          NamedLibrary named -> Just named,
    maybe True (`Set.member` demanded) library,
    not (isBuildable (collectMergedBuildInfo evalCond tree))
  ]
  where
    evalCond = conditionEvaluatorIn (BuildContext os arch flags demanded) gpd

-- | The packages a candidate needs under one flag assignment, after
-- aliasing, each with the intersection of the ranges the components
-- demand. A dependency on the package itself, which a sub-library or an
-- executable states, is not a dependency of the plan. A dependency on an
-- unbounded package can use each version.
candidateDependencies :: (OS, Arch) -> Map PackageName PackageName -> Set PackageName -> FlagAssignment -> Set Text -> Maybe Stanzas -> Package -> Map PackageName VersionRange
candidateDependencies platform aliases unbounded flags demanded root gpd =
  Map.map
    simplifyVersionRange
    ( Map.fromListWith
        intersectVersionRanges
        [ (resolved, if name == ghcPrim || Set.member resolved unbounded then anyVersion else range)
        | build <- contributingBuildInfos platform flags demanded root gpd,
          Dependency packageName range _ <- dependencies build,
          let name = mkPackageName (T.unpack packageName)
              resolved = fromMaybe name (Map.lookup name aliases),
          resolved /= self
        ]
    )
  where
    self = fromMaybe (packageNameOf gpd) (Map.lookup (packageNameOf gpd) aliases)
    -- Each dependency on ghc-prim is a dependency on aihc-prim, whatever
    -- the range. The bounds on ghc-prim follow the GHC releases, and aihc
    -- has one ghc-prim for each of them.
    ghcPrim = mkPackageName "ghc-prim"

-- | The sub-libraries of other packages that a candidate depends on under
-- one flag assignment, after aliasing. For a root, these are also its own
-- sub-libraries that its selected test suites and benchmarks depend on.
-- 'installedLibraryTrees' finds the own sub-libraries that the main library
-- and the executables use, so they are not here.
usedSubLibraries :: (OS, Arch) -> Map PackageName PackageName -> FlagAssignment -> Set Text -> Maybe Stanzas -> Package -> MonoidMap PackageName (Set Text)
usedSubLibraries platform aliases flags demanded root gpd =
  MonoidMap.fromList
    [ (resolved, Set.singleton library)
    | build <- contributingBuildInfos platform flags demanded root gpd,
      Dependency packageName _ libraries <- dependencies build,
      let name = mkPackageName (T.unpack packageName)
          resolved = fromMaybe name (Map.lookup name aliases),
      resolved /= self,
      NamedLibrary library <- NE.toList libraries
    ]
    <> MonoidMap.fromList
      [ (self, Set.singleton library)
      | Just stanzas <- [root],
        tree <- selectedTestTrees stanzas gpd,
        let build = collectMergedBuildInfo evalCond tree,
        isBuildable build,
        Dependency packageName _ libraries <- dependencies build,
        mkPackageName (T.unpack packageName) == packageNameOf gpd,
        NamedLibrary library <- NE.toList libraries
      ]
  where
    (os, arch) = platform
    evalCond = conditionEvaluatorIn (BuildContext os arch flags demanded) gpd
    self = fromMaybe (packageNameOf gpd) (Map.lookup (packageNameOf gpd) aliases)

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

-- | An executable of a Hackage package that a component runs while it
-- builds.
data BuildTool = BuildTool
  { buildToolPackage :: !PackageName,
    buildToolExecutable :: !Text,
    buildToolRange :: !VersionRange
  }
  deriving (Eq, Show)

-- | What a build tool of a component needs from the plan.
data BuildToolNeed
  = -- | A preprocessor that aihc runs itself. It comes from the search
    -- path. See "Aihc.Hackage.Preprocessor".
    ToolPreprocessor
  | -- | An executable that the plan must build from its package.
    ToolExecutable !BuildTool
  | -- | A tool that aihc cannot supply, with the reason.
    ToolUnsupported !String
  deriving (Eq, Show)

-- | The build tools that the contributing components ask for, each with
-- what it needs. Tools run on the build host, so the plan does not solve
-- them with the packages of the target.
--
-- A @build-tool-depends@ entry names the package and the executable, and
-- the plan builds that executable. A @build-tools@ entry names only the
-- tool. Cabal reads it as the executable of the package with the same name
-- if the name is in a fixed list of known tools. Cabal expects each other
-- name on the search path, and aihc does not supply such a tool.
--
-- An executable, a test suite, or a benchmark can run an executable of
-- its own package. Cabal builds that executable first, and so does aihc:
-- the tool has a plan of its own, as each other tool has. A library cannot
-- run an executable of its own package, because the executable usually
-- needs the library.
buildToolNeeds :: (OS, Arch) -> FlagAssignment -> Set Text -> Maybe Stanzas -> Package -> [(Text, BuildToolNeed)]
buildToolNeeds platform flags demanded root gpd =
  nub
    [ (toolName dependency, need library dependency)
    | (library, build) <- taggedBuildInfos platform flags demanded root gpd,
      dependency <- buildTools build
    ]
  where
    self = packageNameOf gpd
    preprocessors = map (T.pack . preprocessorToolName) [minBound .. maxBound :: Preprocessor]
    ownExecutables = [name | Component (Executable name) _ <- packageComponents gpd]
    -- The tools that Cabal reads as a package of the same name. The four
    -- preprocessors are also in the list of Cabal.
    knownLegacyTools = ["hscolour", "haddock", "cpphs", "greencard", "hspec-discover"]
    need library dependency =
      case toolPackage dependency of
        _ | toolName dependency `elem` preprocessors -> ToolPreprocessor
        Just package
          | mkPackageName (T.unpack package) == self -> ownExecutable library dependency
          | otherwise -> ToolExecutable (BuildTool (mkPackageName (T.unpack package)) (toolName dependency) (toolRange dependency))
        Nothing
          | toolName dependency `elem` ownExecutables -> ownExecutable library dependency
          | toolName dependency `elem` knownLegacyTools ->
              ToolExecutable (BuildTool (mkPackageName (T.unpack (toolName dependency))) (toolName dependency) (toolRange dependency))
          | otherwise -> ToolUnsupported "it is not a known tool, and build-tools does not name its package"
    ownExecutable library dependency
      | library = ToolUnsupported "it is an executable of the same package, and a library cannot run one"
      | otherwise = ToolExecutable (BuildTool self (toolName dependency) (toolRange dependency))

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
