{-# LANGUAGE MultiWayIf #-}

-- | The run stamp: a record that lets the @run@ command start an executable
-- without a plan, a compile, or a link, when no input of its build changed.
--
-- A run stamp has a name and a body. The name is a digest of the request:
-- the options, the working directory, the compiler and the tools, and the
-- environment variables that change a build. The body is a list of the
-- inputs of the build, each with the SHA-256 digest of its content:
--
-- * the lock file and the project files,
-- * the names of the directories beside the package, where the plan looks
--   for local packages,
-- * the packages that @pkg-config@ knows, for a build for the host,
-- * each file in the source directory of each local package of the build,
--   and of each core library for a development build of aihc.
--
-- The stamp records no time. The same inputs give the same bytes.
--
-- The digests of the inputs are taken before the build and again after it.
-- A build writes the stamp only when the two agree. Thus a file that
-- changes during the build does not get a stamp that hides the change.
module Aihc.Cli.RunStamp
  ( RunStamp,
    prepareRunStamp,
    checkRunStamp,
    RunInputs,
    recordRunStamp,
  )
where

import Aihc.Cli.ArtifactCache (fileDigest, hashChunks)
import Aihc.Cli.Install (TargetRoot (..), buildEnvironmentIdentity, defaultBuildRoot, installTargetRoot)
import Aihc.Cli.Options (BuildOptions (..), PlanOptions (..))
import Aihc.Native (hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.PackagePlan (PlanOrigin (..), PlanRoot (..))
import Aihc.PackagePlan.Lock (lockFileName)
import Aihc.PackagePlan.Project (Project (..))
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (IOException, try)
import Control.Monad (filterM, when, (<=<))
import Data.ByteString.Char8 qualified as BS8
import Data.List (isPrefixOf, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import System.Directory
  ( canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
    renameFile,
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (joinPath, splitDirectories, takeDirectory, (</>))
import System.Process (proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

-- | Where the run stamp of a request is, and the inputs that each stamp of
-- the request has.
data RunStamp = RunStamp
  { -- | The file of the stamp.
    runStampFile :: !FilePath,
    -- | The canonical source directory of the package of the executable.
    -- A path in the stamp is relative to it.
    runStampBase :: !FilePath,
    -- | The canonical directories that a walk of a source directory does
    -- not enter: the build directory and the output directory.
    runStampExcluded :: ![FilePath],
    -- | The inputs that do not come from the plan.
    runStampFixed :: ![(InputKind, FilePath)]
  }

-- | How the digest of an input is taken.
data InputKind
  = -- | The bytes of a file. An absent file has a digest of its own.
    InputFile
  | -- | The names of the directories in a directory.
    InputListing
  | -- | The output of @pkg-config --list-all@. The path is not used.
    InputPkgConfig
  | -- | The path and the bytes of each file in a directory and in the
    -- directories below it.
    InputTree
  deriving (Eq, Ord, Show, Read)

-- | The digest of each input, by kind and canonical path.
type RunInputs = Map.Map (InputKind, FilePath) String

-- | The run stamp of a request, or 'Nothing' when the request cannot use a
-- stamp. The text is a key of the options that the build options do not
-- hold. A request can use a stamp when it builds an executable of a local
-- package with a lock file. Without a lock, a plan can change when Hackage
-- changes.
prepareRunStamp :: String -> BuildOptions -> IO (Maybe RunStamp)
prepareRunStamp extraKey options
  | not usable = pure Nothing
  | otherwise = do
      environment <- getEnvironment
      -- The core libraries and aihc-prim can come from a directory that
      -- the stamp does not know.
      if any ((`elem` ["AIHC_CORE_LIBS_ROOT", "AIHC_PRIM_SRC"]) . fst) environment
        then pure Nothing
        else do
          isFile <- doesFileExist (buildInput options)
          root <- if isFile then pure (Left ()) else either (const (Left ())) Right <$> tryIO (installTargetRoot (planProject planOptions) (buildInput options))
          case root of
            Right (TargetRoot (RootLocal directory) PlanLocal (Just lockDirectory) _ project) ->
              Just <$> stampFor environment directory lockDirectory project
            _ -> pure Nothing
  where
    planOptions = buildPlanOptions options
    target = buildTarget options
    usable =
      not (buildNoLink options)
        && not (buildOnlyDependencies options)
        && null (buildWorkspace options)
        && null (buildTimingReport options)
        && planUseLock planOptions
        && not (planUpdate planOptions)
        && null (planUpdatePackages planOptions)
    stampFor environment directory lockDirectory project = do
      base <- canonicalizePath directory
      workingDirectory <- canonicalizePath =<< getCurrentDirectory
      identity <- buildEnvironmentIdentity target
      buildRoot <- canonicalizePath =<< makeAbsolute (fromMaybe (defaultBuildRoot directory) (buildBuildRoot options))
      output <- traverse (canonicalizePath <=< makeAbsolute) (buildOutput options)
      lock <- canonicalizePath (lockDirectory </> lockFileName)
      let variables = sort [(name, value) | (name, value) <- environment, "AIHC_" `isPrefixOf` name || name `elem` buildVariables]
          key =
            hashChunks
              (map BS8.pack ["aihc-run-stamp-2", show keyOptions, extraKey, workingDirectory, identity, show variables])
          -- The options that only change the messages of a build are not
          -- in the key.
          keyOptions = options {buildVerbose = False, buildPrintTimings = False}
          projectFiles = case project of
            Just found -> [projectFile found, projectFile found <> ".freeze", projectFile found <> ".local"]
            Nothing -> []
          -- A plan for the host reads pkg-config.
          pkgConfig = [(InputPkgConfig, "") | Just target == hostNativeTarget]
      pure
        RunStamp
          { runStampFile = buildRoot </> nativeTargetStoreDirectory target </> "run" </> key,
            runStampBase = base,
            runStampExcluded = buildRoot : maybe [] pure output,
            runStampFixed =
              [(InputFile, lock)]
                <> [(InputFile, path) | path <- projectFiles]
                <> [(InputListing, takeDirectory base)]
                <> pkgConfig
          }

-- | The environment variables, other than the @AIHC_@ variables, that can
-- change a build: the search path of the tools, the C include path, the
-- store, and the SDK of the C compiler.
buildVariables :: [String]
buildVariables = ["PATH", "CPATH", "HOME", "XDG_CACHE_HOME", "SDKROOT", "DEVELOPER_DIR"]

-- | Check the stamp. The result is the executable of the stamp, if the
-- stamp exists and the digest of each of its inputs is the same now.
-- Otherwise, the result is the digests of the inputs before the build:
-- the fixed inputs, the source directory of the package, and the source
-- directories of the stamp from an earlier build.
checkRunStamp :: RunStamp -> IO (Either RunInputs (FilePath, [(String, String)]))
checkRunStamp stamp = do
  recorded <- readRunStamp stamp
  let earlier = maybe Map.empty (\(inputs, _, _) -> inputs) recorded
      entries = Set.toAscList (Set.fromList (runStampFixed stamp <> [(InputTree, runStampBase stamp)] <> Map.keys earlier))
  current <- Map.fromList <$> mapConcurrently (\entry@(kind, path) -> (entry,) <$> inputDigest stamp kind path) entries
  case recorded of
    -- An input that the request has now and the stamp does not have, such
    -- as a new project file, is a change.
    Just (inputs, executable, environment) | current == inputs -> do
      exists <- doesFileExist executable
      pure (if exists then Right (executable, environment) else Left current)
    _ -> pure (Left current)

-- | Write the stamp of a build. The first inputs are the digests from before
-- the build. The roots are the source directories of the local packages
-- of the build. The environment is the variables that a run of the
-- executable adds, with absolute paths as values. If an input of both lists
-- changed during the build, no stamp is written.
recordRunStamp :: RunStamp -> RunInputs -> [FilePath] -> FilePath -> [(String, String)] -> IO ()
recordRunStamp stamp before roots executable environment = do
  canonicalRoots <- mapM canonicalizePath roots
  canonicalEnvironment <- mapM (\(name, value) -> (,) name <$> canonicalizePath value) environment
  let entries = runStampFixed stamp <> [(InputTree, path) | path <- Set.toAscList (Set.fromList (runStampBase stamp : canonicalRoots))]
  after <- mapConcurrently (\entry@(kind, path) -> (entry,) <$> inputDigest stamp kind path) entries
  let unchanged = and [maybe True (== digest) (Map.lookup entry before) | (entry, digest) <- after]
  when unchanged $ do
    let path = runStampFile stamp
        temporary = path <> ".tmp"
    createDirectoryIfMissing True (takeDirectory path)
    writeFile temporary (renderRunStamp stamp after executable canonicalEnvironment)
    renameFile temporary path

-- | The digest of one input.
inputDigest :: RunStamp -> InputKind -> FilePath -> IO String
inputDigest stamp kind path =
  case kind of
    InputFile -> do
      exists <- doesFileExist path
      if exists then fileDigest path else pure "absent"
    InputListing -> do
      exists <- doesDirectoryExist path
      if exists
        then do
          names <- sort <$> listDirectory path
          directories <- filterM (doesDirectoryExist . (path </>)) names
          pure (hashChunks (map BS8.pack directories))
        else pure "absent"
    InputPkgConfig -> do
      result <- tryIO (readCreateProcessWithExitCode (proc "pkg-config" ["--list-all"]) "")
      pure $ case result of
        Left _ -> "absent"
        Right (ExitSuccess, output, _) -> hashChunks (map BS8.pack (sort [name | name : _ <- map words (lines output)]))
        Right (ExitFailure _, _, _) -> "failed"
    InputTree -> treeDigest (runStampExcluded stamp) path

-- | The digest of the files in a directory and in the directories below it.
-- The walk does not enter a directory or read a file whose name starts
-- with a dot, such as @.git@ or a build directory. It does not enter the
-- excluded directories. It follows a symbolic link, but it enters each
-- directory only one time.
treeDigest :: [FilePath] -> FilePath -> IO String
treeDigest excluded root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure "absent"
    else do
      files <- snd <$> walk (Set.singleton root) [] root
      -- The files are read in parallel. A tree can have thousands of them.
      digests <- concat <$> mapConcurrently (mapM fileEntry) (chunks files)
      pure (hashChunks (map BS8.pack (concat [[relative, digest] | (relative, digest) <- sortOn fst digests])))
  where
    fileEntry (relative, path) = do
      isFile <- doesFileExist path
      digest <- if isFile then fileDigest path else pure "special"
      pure (relative, digest)
    chunks files = [every n files | n <- [0 .. min parallelReads (length files) - 1]]
      where
        every n = map snd . filter ((== n) . (`mod` parallelReads) . fst) . zip [0 :: Int ..]
    -- The files of a directory, as their relative and full paths.
    walk visited relative directory = do
      names <- sort . filter (not . ("." `isPrefixOf`)) <$> listDirectory directory
      foldM' visited names $ \seen name -> do
        let path = directory </> name
            relativePath = relative <> [name]
        isDirectory <- doesDirectoryExist path
        if
          | path `elem` excluded -> pure (seen, [])
          | isDirectory -> do
              isLink <- pathIsSymbolicLink path
              canonical <- if isLink then canonicalizePath path else pure path
              if Set.member canonical seen || canonical `elem` excluded
                then pure (seen, [])
                else walk (Set.insert canonical seen) relativePath path
          | otherwise -> pure (seen, [(joinPath relativePath, path)])
    foldM' seen [] _ = pure (seen, [])
    foldM' seen (name : rest) step = do
      (seen', found) <- step seen name
      (seen'', others) <- foldM' seen' rest step
      pure (seen'', found <> others)

-- | How many files a tree digest reads at the same time.
parallelReads :: Int
parallelReads = 16

-- | The text of a stamp. Each path is relative to the base directory of the
-- stamp, so that the text does not depend on where the project is.
renderRunStamp :: RunStamp -> [((InputKind, FilePath), String)] -> FilePath -> [(String, String)] -> String
renderRunStamp stamp inputs executable environment =
  unlines
    ( "aihc-run-stamp-2"
        : [show (kind, relativePath kind path, digest) | ((kind, path), digest) <- inputs]
          <> [show (relativeTo (runStampBase stamp) executable)]
          <> [show [(name, relativeTo (runStampBase stamp) value) | (name, value) <- environment]]
    )
  where
    -- The pkg-config input has no path.
    relativePath InputPkgConfig path = path
    relativePath _ path = relativeTo (runStampBase stamp) path

-- | The inputs, the executable, and the added environment of the stamp,
-- with absolute paths.
readRunStamp :: RunStamp -> IO (Maybe (RunInputs, FilePath, [(String, String)]))
readRunStamp stamp = do
  exists <- doesFileExist (runStampFile stamp)
  if not exists
    then pure Nothing
    else do
      text <- tryIO (readFile' (runStampFile stamp))
      pure $ case fmap lines text of
        Right ("aihc-run-stamp-2" : rest@(_ : _ : _)) -> do
          inputs <- mapM (readMaybe :: String -> Maybe (InputKind, FilePath, String)) (init (init rest))
          executable <- readMaybe (last (init rest))
          environment <- readMaybe (last rest) :: Maybe [(String, FilePath)]
          pure
            ( Map.fromList [((kind, if kind == InputPkgConfig then path else absolute path), digest) | (kind, path, digest) <- inputs],
              absolute executable,
              [(name, absolute value) | (name, value) <- environment]
            )
        _ -> Nothing
  where
    absolute path = normalisePath (runStampBase stamp </> path)
    readFile' path = do
      text <- readFile path
      length text `seq` pure text

-- | The path of a canonical absolute path relative to a canonical absolute
-- directory. The result can start with @..@.
relativeTo :: FilePath -> FilePath -> FilePath
relativeTo base path =
  let baseParts = splitDirectories base
      pathParts = splitDirectories path
      common = length (takeWhile id (zipWith (==) baseParts pathParts))
      parts = replicate (length baseParts - common) ".." <> drop common pathParts
   in if null parts then "." else joinPath parts

-- | Remove each @..@ part and the part before it, and each @.@ part.
normalisePath :: FilePath -> FilePath
normalisePath = joinPath . reverse . foldl step [] . splitDirectories
  where
    step (previous : rest) ".." | previous /= ".." && previous /= "/" = rest
    step parts "." = parts
    step parts part = part : parts

tryIO :: IO a -> IO (Either IOException a)
tryIO = try
