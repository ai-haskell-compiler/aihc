-- | The @plan@ command.
--
-- It solves the dependency plan of a package as @build@ does, and prints
-- the plan instead of a build. It does not read or write @aihc.lock@, and
-- it does not download the Hackage releases. Each line is one package, and a package
-- comes after all of its dependencies:
--
-- > NAME<TAB>VERSION<TAB>SOURCE<TAB>DEPENDENCIES
--
-- The source is @core@ for a core library, @hackage:REVISION@ for a Hackage
-- release at a cabal file revision, or @local:PATH@ for a directory. The
-- dependencies are a comma-separated list of names, or @-@ for none.
module Aihc.Cli.Plan
  ( PlanRow (..),
    PlanRowSource (..),
    planPackageRows,
    renderPlanRow,
    runPlan,
  )
where

import Aihc.Cli.Hackage (defaultHackageSource)
import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install (TargetRoot (..), cabalPlatformForTarget, installTargetRoot, planRequestFor, solvePackagesChecked)
import Aihc.Cli.Options (PlanCommandOptions (..), PlanOptions (..), defaultPlanOptions)
import Aihc.Hackage.Package (PackageName, showVersion, unPackageName)
import Aihc.Cli.Progress (quietProgress)
import Aihc.PackagePlan (PlanRequest (..))
import Aihc.PackagePlan.Project (ProjectComponent (..))
import Aihc.PackagePlan.Solver (Assignment (..), CandidateSource (..))
import Control.Monad (when)
import Data.List (intercalate, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import System.IO (hPutStrLn, stderr)

-- | One package of a plan.
data PlanRow = PlanRow
  { planRowName :: !String,
    planRowVersion :: !String,
    planRowSource :: !PlanRowSource,
    -- | The packages of the plan it depends on, by name, in name order.
    planRowDependencies :: ![String]
  }
  deriving (Eq, Show)

data PlanRowSource
  = PlanRowCore
  | -- | A Hackage release at a cabal file revision.
    PlanRowHackage !Int
  | PlanRowLocal !FilePath
  deriving (Eq, Show)

runPlan :: PlanCommandOptions -> IO ()
runPlan options = planPackageRows options >>= mapM_ (putStrLn . renderPlanRow)

-- | Solve the plan of the package the options name, and give its packages
-- in dependency order. Packages that are ready at the same time come in
-- name order, so the order does not change from one run to the next.
planPackageRows :: PlanCommandOptions -> IO [PlanRow]
planPackageRows options = do
  caches <- newCommandCaches
  hackageSource <- defaultHackageSource (planCommandOffline options) (hPutStrLn stderr)
  TargetRoot root _ lockDirectory components project <- installTargetRoot caches (planCommandProject options) (planCommandInput options)
  let verbose message = when (planCommandVerbose options) (putStrLn message)
      usesLock = planCommandLocked options || planCommandUpdate options || not (null (planCommandUpdatePackages options))
      executables = [name | ProjectExecutable name <- components] <> planCommandExecutables options
      -- A test suite target adds the dependencies of the test suites.
      testSuites = not (null [() | ProjectTestSuite _ <- components])
  request <-
    planRequestFor
      hackageSource
      defaultPlanOptions
        { planConstraints = planCommandConstraints options,
          planLocked = planCommandLocked options,
          planUpdate = planCommandUpdate options,
          planUpdatePackages = planCommandUpdatePackages options,
          planCoreLibs = planCommandCoreLibs options,
          planAllowKnownBad = planCommandAllowKnownBad options,
          planKeepIncompatible = planCommandKeepIncompatible options,
          planPackagePatches = planCommandPackagePatches options
        }
      (cabalPlatformForTarget (planCommandTarget options))
      project
      (maybe [] pure (planCommandWorkspace options))
      -- The command only reports the plan. It uses the lock only when an
      -- option asks for it: --locked reads the lock, and --update and
      -- --update-package write it. Thus a plan for a different target can
      -- write the lock of that platform.
      (if usesLock then lockDirectory else Nothing)
      verbose
  -- The rows go to stdout. Thus a message goes to stderr. The rows need
  -- only the solution. Thus the plan does not download the Hackage
  -- releases.
  solution <-
    solvePackagesChecked
      caches
      (planCommandKeepIncompatible options)
      (quietProgress stderr)
      request
        { requestRoots = [root],
          -- A test suite target alone takes no executable.
          requestExecutables =
            if null executables
              then (if testSuites then Just [] else Nothing)
              else Just (nub executables),
          requestTestSuites = testSuites,
          -- A build tool the host cannot run stops the build of one
          -- package, not the plan.
          requestCheckBuildTools = False
        }
  pure (dependencyOrder (map (uncurry planRow) (Map.toList solution)))

planRow :: PackageName -> Assignment -> PlanRow
planRow name assignment =
  PlanRow
    { planRowName = unPackageName name,
      planRowVersion = showVersion (assignmentVersion assignment),
      planRowSource =
        case assignmentSource assignment of
          CandidateCore _ -> PlanRowCore
          CandidateHackage -> PlanRowHackage (assignmentRevision assignment)
          CandidateLocal path -> PlanRowLocal path,
      planRowDependencies = map unPackageName (Map.keys (assignmentDependencies assignment))
    }

-- | Kahn's algorithm. The solver gives a plan without cycles. A row whose
-- dependencies never become ready still comes out, at the end.
dependencyOrder :: [PlanRow] -> [PlanRow]
dependencyOrder = go Set.empty . sortOn planRowName
  where
    go done rows =
      case break (all (`Set.member` done) . planRowDependencies) rows of
        (before, ready : after) -> ready : go (Set.insert (planRowName ready) done) (before <> after)
        (_, []) -> rows

renderPlanRow :: PlanRow -> String
renderPlanRow row =
  intercalate
    "\t"
    [ planRowName row,
      planRowVersion row,
      renderSource (planRowSource row),
      if null (planRowDependencies row) then "-" else intercalate "," (planRowDependencies row)
    ]
  where
    renderSource source =
      case source of
        PlanRowCore -> "core"
        PlanRowHackage revision -> "hackage:" <> show revision
        PlanRowLocal path -> "local:" <> path
