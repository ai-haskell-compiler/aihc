-- | The request for a plan, and the plan.
module Aihc.PackagePlan.Types
  ( PackagePlan (..),
    ToolPlan (..),
    PlanOrigin (..),
    PlanRoot (..),
    LockMode (..),
    CoreLibsMode (..),
    parseCoreLibsMode,
    renderCoreLibsMode,
    unboundedCoreLibs,
    PlanRequest (..),
    PlannedPackages (..),
    canonicalPackageName,
    packageAliases,
    requireHackage,
  )
where

import Aihc.Cabal (Package)
import Aihc.Hackage.Package (Arch, FlagAssignment, OS, PackageName, Version, VersionRange, mkPackageName)
import Aihc.Hackage.Release (BootLibrary (..), GhcRelease (..), emulatedGhc)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.PackagePlan.Solver
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

-- | One package of a plan, with the plans of its dependencies.
data PackagePlan = PackagePlan
  { planName :: !PackageName,
    -- | The absolute path of the package root. The build tools and the
    -- configure script of a package do not run in the working directory of
    -- the command, so a relative path is not correct for them.
    planSourcePath :: !FilePath,
    -- | The @.cabal@ file under 'planSourcePath'.
    planCabalFile :: !FilePath,
    -- | What the plan solved with. For a Hackage release this is the
    -- cabal file of the recorded revision, which may be newer than the one
    -- in the source tree.
    planDescription :: Package,
    planOrigin :: !PlanOrigin,
    -- | The cabal file revision of a Hackage release.
    planRevision :: !(Maybe Int),
    -- | The digest of the original archive and of the patches, when aihc
    -- changes a Hackage release. See "Aihc.PackagePlan.Patch".
    planPatchDigest :: !(Maybe String),
    -- | The flags the solver decided. Every other flag takes its default.
    planFlags :: !FlagAssignment,
    -- | Its sub-libraries that other packages of the plan or its selected
    -- test suites depend on.
    planSubLibraries :: !(Set.Set Text),
    planDependencyPlans :: ![PackagePlan],
    -- | The executables that the library runs while it builds, from its
    -- @build-tool-depends@. Each has a plan of its own for the build host.
    planBuildTools :: ![ToolPlan],
    -- | The build tools of a root for the executables and the test suites
    -- that the request selects. These are the tools of each selected
    -- component, the library included. A package that is not a root has
    -- none. The build of the library does not use them.
    planComponentBuildTools :: ![ToolPlan]
  }
  deriving (Eq, Show)

-- | The plan of a build tool. Cabal solves a build tool apart from the
-- packages that use it, so the tool and the plan can have different
-- versions of one package. The tool runs on the build host, so its plan is
-- for the platform of the host and not for the target of the plan.
data ToolPlan = ToolPlan
  { toolPlanTool :: !BuildTool,
    -- | The plan of the package of the tool.
    toolPlanRoot :: !PackagePlan,
    -- | Every package of the plan of the tool, under its canonical name.
    toolPlanPackages :: !(Map PackageName PackagePlan)
  }
  deriving (Eq, Show)

-- | Where the source of a planned package comes from. The origin decides
-- whether the package is immutable: a Hackage release and a core library
-- never change for a given compiler, while a local directory is edited.
data PlanOrigin
  = -- | A directory the user works in.
    PlanLocal
  | -- | A Hackage release.
    PlanHackage
  | -- | A standin under @core-libs@.
    PlanCore
  deriving (Eq, Ord, Show)

-- | A package the plan is made for.
data PlanRoot
  = -- | A directory holding a cabal file.
    RootLocal FilePath
  | -- | A Hackage package, at one version or at whichever the solver
    -- picks.
    RootHackage String (Maybe Version)
  deriving (Eq, Show)

-- | What to do with the lock file.
data LockMode
  = -- | Take a valid lock, solve around a stale or absent one and rewrite
    -- it.
    LockNormal
  | -- | Fail instead of rewriting a stale or absent lock.
    LockLocked
  | -- | Ignore the lock for every package and rewrite it.
    LockUpdateAll
  | -- | Ignore the lock for these packages and their dependents, and
    -- rewrite it.
    LockUpdate [PackageName]
  deriving (Eq, Show)

-- | How the plan uses the version ranges of the dependencies on the core
-- libraries.
data CoreLibsMode
  = -- | Obey each range. A package that needs a different version of a core
    -- library than aihc has gets no plan.
    CoreLibsStrict
  | -- | Ignore each range on @base@, @ghc-prim@, @ghc-bignum@,
    -- @ghc-internal@, @template-haskell@ and @rts@, and on their standins.
    CoreLibsFlexible
  deriving (Eq, Show)

-- | Parse a value of @--core-libs@.
parseCoreLibsMode :: String -> Either String CoreLibsMode
parseCoreLibsMode text =
  case text of
    "strict" -> Right CoreLibsStrict
    "flexible" -> Right CoreLibsFlexible
    _ -> Left ("Invalid value " <> text <> ". Give strict or flexible")

renderCoreLibsMode :: CoreLibsMode -> String
renderCoreLibsMode mode =
  case mode of
    CoreLibsStrict -> "strict"
    CoreLibsFlexible -> "flexible"

-- | The standins whose ranges a mode ignores.
unboundedCoreLibs :: CoreLibsMode -> Set.Set PackageName
unboundedCoreLibs mode =
  case mode of
    CoreLibsStrict -> Set.empty
    CoreLibsFlexible ->
      Set.fromList
        ( map
            (canonicalPackageName . mkPackageName)
            ["base", "ghc-prim", "ghc-bignum", "ghc-internal", "template-haskell", "rts"]
        )

data PlanRequest = PlanRequest
  { requestRoots :: ![PlanRoot],
    -- | Packages to plan besides the roots, each with the range it must
    -- satisfy: the @-p@ constraints of a main module.
    requestGoals :: ![(PackageName, VersionRange)],
    -- | The executables of the roots whose dependencies the plan takes.
    -- 'Nothing' takes every executable.
    requestExecutables :: !(Maybe [String]),
    -- | Take the dependencies of the test suites of the roots as well.
    requestTestSuites :: !Bool,
    -- | Plan the build tools of the packages, and fail when a package needs
    -- a build tool that aihc cannot supply. A request that only reports
    -- the plan turns this off.
    requestCheckBuildTools :: !Bool,
    -- | The local packages of a project, by name. They come after the
    -- roots and the core libraries, and before the siblings of the roots
    -- and the workspaces.
    requestProjectPackages :: !(Map PackageName FilePath),
    -- | The roots whose plan includes each executable and each test suite,
    -- whatever 'requestExecutables' and 'requestTestSuites' say. A project
    -- with @tests: True@ names its packages here, so that each command
    -- makes the same plan of a package and one lock is correct for each.
    requestWholePackages :: !(Set.Set PackageName),
    -- | Directories whose subdirectory @NAME@ is the source of the package
    -- @NAME@, before Hackage.
    requestWorkspaces :: ![FilePath],
    -- | Where a package that no local directory and no core library
    -- provides comes from. With 'Nothing', the plan uses only the local
    -- packages and the core libraries, and a package that they do not
    -- provide is a plan error.
    requestHackage :: !(Maybe HackageSource),
    -- | The directory with the patches for Hackage releases, see
    -- 'packagePatchesPath'. With 'Nothing', the plan uses each release
    -- with no change.
    requestPatches :: !(Maybe FilePath),
    requestPlatform :: !(OS, Arch),
    requestConstraints :: ![Constraint],
    requestCoreLibs :: !CoreLibsMode,
    -- | Hackage releases that the plan must take at a version and a
    -- revision, when it needs them. The solver reads no version list and no
    -- revision list for them, as for the entries of a lock file. The
    -- Template Haskell build gives the plan of the module build here.
    requestPins :: !(Map PackageName (Version, Int)),
    -- | The @pkg-config@ modules of the host, which select the automatic
    -- flags that guard @pkgconfig-depends@. 'Nothing' leaves those flags
    -- at their defaults.
    requestPkgConfigModules :: !(Maybe (Set.Set String)),
    -- | The local lock file. Hackage targets have no lock file.
    requestLockFile :: !(Maybe FilePath),
    requestLockMode :: !LockMode,
    -- | Accept a plan that has a package of 'knownBadPackages'. Without
    -- it, such a plan is an error.
    requestAllowKnownBad :: !Bool,
    requestVerbose :: String -> IO ()
  }

data PlannedPackages = PlannedPackages
  { plannedSolution :: !Solution,
    -- | Every package of the plan under its canonical name.
    plannedPlans :: !(Map PackageName PackagePlan),
    -- | The roots, in request order.
    plannedRoots :: ![PackagePlan]
  }

-- | The name a dependency resolves to: the standin of a boot library, or
-- the name itself.
canonicalPackageName :: PackageName -> PackageName
canonicalPackageName name = fromMaybe name (Map.lookup name packageAliases)

-- | The standin of each boot library that has a different name than its
-- standin.
packageAliases :: Map PackageName PackageName
packageAliases =
  Map.fromList
    [ (mkPackageName (bootLibraryName library), mkPackageName (bootLibraryStandin library))
    | library <- releaseBootLibraries emulatedGhc,
      bootLibraryName library /= bootLibraryStandin library
    ]

-- | The Hackage source of a request that chose a Hackage release. Only a
-- request with a source has Hackage candidates, so the error is a defect.
requireHackage :: PlanRequest -> IO HackageSource
requireHackage request =
  maybe (ioError (userError "A Hackage release was chosen, but the plan has no Hackage source")) pure (requestHackage request)
