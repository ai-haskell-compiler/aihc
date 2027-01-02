-- | The facts that the solver reads from a package description.
module Aihc.PackagePlan.Solver.Description
  ( searchableFlags,
    pkgConfigFlags,
    missingPkgConfigModules,
    unbuildableLibraries,
    candidateDependencies,
    usedSubLibraries,
    configuredDependencies,
    assignmentOf,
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
    flagManual,
    flagName,
    packageComponents,
    packageFlags,
  )
import Aihc.Hackage.Cabal (BuildContext (..), collectMergedBuildInfo, conditionEvaluatorIn, extractPkgconfigDepends, installedLibraryTrees, isBuildable)
import Aihc.Hackage.Package
  ( Arch,
    FlagAssignment,
    FlagName,
    OS,
    PackageName,
    VersionRange,
    anyVersion,
    intersectVersionRanges,
    mkPackageName,
    packageNameOf,
    simplifyVersionRange,
  )
import Aihc.Hackage.Preprocessor (Preprocessor, preprocessorToolName)
import Aihc.PackagePlan.Solver.Types (Assignment (..), Candidate (..), SolverConfig (..), Stanzas (..), demandedSubLibraries)
import Data.List (nub)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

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

-- | 'candidateDependencies' for a package of a configuration.
configuredDependencies :: SolverConfig -> PackageName -> FlagAssignment -> Package -> Map PackageName VersionRange
configuredDependencies config name flags =
  candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) (Map.lookup name (configRoots config))

-- | The assignment of a candidate at a revision, under one flag
-- assignment.
assignmentOf :: SolverConfig -> PackageName -> Candidate -> Int -> FlagAssignment -> Package -> Assignment
assignmentOf config name candidate revision flags gpd =
  Assignment
    { assignmentVersion = candidateVersion candidate,
      assignmentRevision = revision,
      assignmentFlags = flags,
      assignmentSource = candidateSource candidate,
      assignmentDependencies = configuredDependencies config name flags gpd,
      assignmentUsedSubLibraries = usedSubLibraries (configPlatform config) (configAliases config) flags demanded (Map.lookup name (configRoots config)) gpd,
      assignmentSubLibraries = demanded
    }
  where
    demanded = demandedSubLibraries config name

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
