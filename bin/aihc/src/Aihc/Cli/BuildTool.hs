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
import Aihc.Cli.Progress (quietProgress)
import Aihc.Hackage.Package (showVersion, unPackageName)
import Aihc.Native (NativeTarget (..), hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.PackagePlan (BuildTool (..), PackagePlan (..), ToolPlan (..), canonicalPackageName)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)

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
-- tool.
buildTool :: (ModuleCompileConfig -> ModuleCompileConfig) -> ModuleCompileConfig -> InstallLocations -> ToolPlan -> IO FilePath
buildTool adjust outer locations toolPlan = do
  let -- The tool runs on the machine that aihc runs on. The LLVM target
      -- is that machine when aihc has no native target for it.
      target = fromMaybe Llvm hostNativeTarget
      targetDirectory = nativeTargetStoreDirectory target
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
  levelConfig <- newModuleCompileConfig target (locationStoreRoot toolLocations) False (compileOptimization outer)
  let config =
        adjust
          levelConfig
            { compileVerbose = compileVerbose outer,
              -- The progress of the build of the tool does not go into the
              -- progress of the build that needs the tool.
              compileProgress = quietProgress stderr
            }
  buildPlannedExecutable config toolLocations lookupPlan root executable
