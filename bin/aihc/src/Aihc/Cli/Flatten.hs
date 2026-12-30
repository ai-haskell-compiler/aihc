-- | The command @aihc flatten@: write a Cabal package as plain Haskell.
--
-- The command builds the library of the package. For each
-- module, it writes the source text after the preprocessors (CPP, alex,
-- happy, hsc2hs, and the others) and after the splices of Template
-- Haskell. See "Aihc.Th.Flatten". Then it copies the other files of the
-- package, such as the Cabal file and the C sources. A flat file replaces
-- the input file of its preprocessor.
--
-- The result is correct only for the configuration of the build: the
-- target, the versions of the dependencies, and the flags.
module Aihc.Cli.Flatten
  ( flattenWith,
    runFlatten,
  )
where

import Aihc.Cli.CommandCaches (newCommandCaches)
import Aihc.Cli.Install (ModuleCompileConfig (..), installPlanned, planInstall)
import Aihc.Cli.Options (FlattenOptions (..), InstallOptions (..))
import Aihc.Cli.Progress (ProgressReporter, withProgress)
import Aihc.PackagePlan (PackagePlan (..))
import Control.Monad (forM_, unless, void, when)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute)
import System.FilePath (makeRelative, replaceExtension, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (stderr)

-- | Write the flat package. The first argument changes the compile
-- config, as for @aihc install@.
runFlatten :: (ModuleCompileConfig -> ModuleCompileConfig) -> FlattenOptions -> IO ()
runFlatten adjust options = do
  output <- withProgress stderr (\reporter -> flattenWith reporter adjust options)
  putStrLn ("flat package: " <> output)

-- | Write the flat package, and report the progress to the reporter. The
-- result is the directory of the flat package.
flattenWith :: ProgressReporter -> (ModuleCompileConfig -> ModuleCompileConfig) -> FlattenOptions -> IO FilePath
flattenWith reporter adjust options = do
  output <- makeAbsolute (flattenOutput options)
  exists <- doesDirectoryExist output
  when exists $ do
    entries <- listDirectory output
    unless (null entries) $
      ioError (userError ("The output directory " <> output <> " is not empty."))
  -- The flat text comes from the parse and the splices of each module.
  -- Thus the command builds the package again. The splices need the code
  -- of the dependencies, but not the code of the package: a splice package
  -- compiles its own copies of the modules that a splice uses. Thus the
  -- build makes code only for the dependencies. See
  -- 'Aihc.Cli.Install.dependencyCompileConfig'.
  let install = (flattenInstall options) {installReinstall = True}
  caches <- newCommandCaches
  plan <- planInstall caches reporter install
  void (installPlanned caches reporter install (\config -> (adjust config) {compileNoCode = True, compileFlatRoot = Just output, compileFlatHidden = flattenAllowHidden options}) plan)
  copyPackageFiles (planSourcePath plan) output
  pure output

-- | Copy the files of the package root that the build did not write. A
-- file that the build wrote is not copied again. The input file of a
-- preprocessor is not copied when the build wrote its flat text.
copyPackageFiles :: FilePath -> FilePath -> IO ()
copyPackageFiles root output = go root
  where
    go directory = do
      entries <- listDirectory directory
      forM_ entries $ \entry -> do
        let path = directory </> entry
        isDirectory <- doesDirectoryExist path
        if isDirectory
          then unless (entry `elem` skippedDirectories || path == output) (go path)
          else copyOne path
    copyOne path = do
      let target = output </> makeRelative root path
      written <- doesFileExist target
      flatWritten <-
        if takeExtension path `elem` preprocessorSuffixes
          then doesFileExist (replaceExtension target "hs")
          else pure False
      unless (written || flatWritten || takeFileName path == ".DS_Store") $ do
        createDirectoryIfMissing True (takeDirectory target)
        copyFile path target
    -- The build directories of aihc, Cabal, and Stack, and the history of
    -- git, are not part of the package.
    skippedDirectories = [".aihc-target", "dist-newstyle", "dist", ".stack-work", ".git"]
    preprocessorSuffixes = [".x", ".y", ".ly", ".hsc", ".chs", ".lhs", ".cpphs", ".gc"]
