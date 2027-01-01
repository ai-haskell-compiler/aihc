-- | The build tools of a build: the executables that a package runs while
-- it builds, from its @build-tool-depends@.
--
-- The plan of each tool is solved with the plan of the build, for the
-- build host. See 'Aihc.PackagePlan.ToolPlan'. A package of the install
-- graph builds its tools only when it builds, before it runs its
-- preprocessors. Then the preprocessors see the directory of each tool on
-- the search path. A package that the store has does not build its tools.
module Aihc.Cli.BuildTool
  ( withBuildTools,
  )
where

import Aihc.Cabal qualified as Cabal
import Aihc.Cli.Build (buildPlannedExecutable)
import Aihc.Cli.Install (InstallLocations (..), ModuleCompileConfig (..), newModuleCompileConfig)
import Aihc.Cli.Progress (nestedProgress)
import Aihc.Hackage.Package (showVersion, unPackageName)
import Aihc.Native (hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.PackagePlan (BuildTool (..), PackagePlan (..), ToolPlan (..), canonicalPackageName)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.FilePath (takeDirectory, (</>))

-- | Make a build build the tools of its packages. The change applies after
-- the given change, and the builds of the tools get both changes. Thus a
-- tool can run splices, and a tool can have tools of its own.
withBuildTools :: (ModuleCompileConfig -> ModuleCompileConfig) -> ModuleCompileConfig -> ModuleCompileConfig
withBuildTools inner = adjust
  where
    adjust config = (inner config) {compileBuildTool = Just (buildTool adjust config)}

-- | Build the executable of a tool for the build host, and give its path.
--
-- The packages of the tool go into the store of the build, under the
-- directory of the host target. The executable and the artifacts of its
-- modules go under the build root of the build, in a directory for the
-- tool. The tool is not a part of the program, so all its packages have the
-- level of the dependencies.
buildTool :: (ModuleCompileConfig -> ModuleCompileConfig) -> ModuleCompileConfig -> InstallLocations -> ToolPlan -> IO FilePath
buildTool adjust outer locations toolPlan = do
  -- The tool runs on the machine that aihc runs on.
  target <- maybe (ioError (userError "aihc cannot build the build tools of a package on this host: it has no native target for the host")) pure hostNativeTarget
  let targetDirectory = nativeTargetStoreDirectory target
      tool = toolPlanTool toolPlan
      root = toolPlanRoot toolPlan
      release = unPackageName (planName root) <> "-" <> showVersion (Cabal.packageVersion (planDescription root))
      executable = T.unpack (buildToolExecutable tool)
      storeRoot = takeDirectory (locationStoreRoot locations)
      toolLocations =
        InstallLocations
          { locationStoreRoot = storeRoot </> targetDirectory,
            locationBuildRoot = takeDirectory (locationBuildRoot locations) </> "build-tools" </> release </> targetDirectory,
            locationImmutable = locationImmutable locations,
            locationReinstall = False
          }
      lookupPlan name =
        maybe
          (ioError (userError ("The plan of the build tool " <> release <> " has no package " <> unPackageName name)))
          pure
          (Map.lookup (canonicalPackageName name) (toolPlanPackages toolPlan))
  compileVerbose outer ("Build the build tool " <> executable <> " of " <> release)
  levelConfig <- newModuleCompileConfig (compileCaches outer) target (locationStoreRoot toolLocations) False (compileDependencyOptimization outer)
  let config =
        adjust
          levelConfig
            { compileVerbose = compileVerbose outer,
              compileProgress = nestedProgress (compileProgress outer)
            }
  buildPlannedExecutable config toolLocations lookupPlan root executable
