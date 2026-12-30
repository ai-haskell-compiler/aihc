-- | Shared utilities for files and digests.
module Aihc.Hackage.Util
  ( existingPaths,
    findCabalFiles,
    chooseBestCabalFile,
    moduleFilesForBuildInfo,
    moduleNameFilePath,
    sourceDirs,
    removeFileIfExists,
    replaceFile,
    hexBytes,
  )
where

import Aihc.Cabal (BuildInfo)
import Aihc.Cabal qualified as Cabal
import Aihc.Hackage.Preprocessor (cppSourceExtension, preprocessorExtensions)
import Control.Exception (bracket, try)
import Control.Monad (forM, when)
import Data.ByteString qualified as BS
import Data.Char (isAscii, toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
    removeFile,
    renameFile,
  )
import System.FilePath (makeRelative, normalise, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))
import System.IO (Handle, hClose, openBinaryTempFileWithDefaultPermissions)
import System.IO.Error (isDoesNotExistError)

-- | Return only the paths that exist on disk, normalised.
existingPaths :: [FilePath] -> IO [FilePath]
existingPaths candidates = do
  existing <- forM candidates $ \candidate -> do
    fileExists <- doesFileExist candidate
    pure (if fileExists then Just (normalise candidate) else Nothing)
  pure (catMaybes existing)

-- | Keep the first occurrence of each path, in order.
dedupePaths :: [FilePath] -> [FilePath]
dedupePaths = go Set.empty
  where
    go _ [] = []
    go seen (path : rest)
      | Set.member path seen = go seen rest
      | otherwise = path : go (Set.insert path seen) rest

-- | Find the @.cabal@ files under a directory (recursive, skips @.git@).
--
-- A directory holding a @.cabal@ file of its own stops the search: every
-- caller passes the result to 'chooseBestCabalFile', which prefers the file
-- closest to the root, so descending further can only find files that lose.
-- The stop matters because a source tree can hold thousands of entries and
-- walking it costs a stat per entry.
findCabalFiles :: FilePath -> IO [FilePath]
findCabalFiles dir = do
  entries <- listDirectory dir
  let cabalHere = [dir </> entry | entry <- entries, ".cabal" `isSuffixOf` entry]
  paths <-
    if not (null cabalHere)
      then pure cabalHere
      else fmap concat $
        forM entries $ \entry -> do
          let fullPath = dir </> entry
          isDir <- doesDirectoryExist fullPath
          if isDir && not (".git" `isPrefixOf` entry)
            then findCabalFiles fullPath
            else pure []
  pure (dedupePaths (map normalise paths))

-- | When multiple @.cabal@ files are found, pick the \"best\" one.
--
-- Heuristic: prefer files closer to the root and outside test\/example
-- directories.
chooseBestCabalFile :: FilePath -> [FilePath] -> FilePath
chooseBestCabalFile extractedRoot files =
  case sortOn rank files of
    best : _ -> best
    [] -> error ("chooseBestCabalFile: no .cabal files found under " ++ extractedRoot)
  where
    rank file =
      let rel = splitDirectories (makeRelative extractedRoot file)
          dirParts = case reverse rel of
            _fileName : restRev -> reverse restRev
            [] -> []
          lowerDirParts = map (map toLower) dirParts
          isLikelyFixtureDir = any (`elem` fixtureDirNames) lowerDirParts
       in ( if isLikelyFixtureDir then (1 :: Int) else 0,
            length rel,
            length dirParts,
            scoreByFileName (map toLower (takeFileName file)),
            file
          )

    scoreByFileName fileNameLower
      | "test-" `isPrefixOf` fileNameLower = 1 :: Int
      | "example-" `isPrefixOf` fileNameLower = 1
      | otherwise = 0

    fixtureDirNames =
      [ "test",
        "tests",
        "testing",
        "example",
        "examples",
        "benchmark",
        "benchmarks"
      ]

-- | Resolve module names to source files for a 'BuildInfo'. The result
-- gives each module, and its file if one exists.
--
-- Each module uses the first file that exists in @hs-source-dirs@ order.
moduleFilesForBuildInfo :: FilePath -> BuildInfo -> [Text] -> IO [(Text, Maybe FilePath)]
moduleFilesForBuildInfo packageRoot build modules = do
  let dirs = sourceDirs packageRoot build
  listings <- newIORef Map.empty
  mapM (\modu -> (,) modu <$> firstExistingModule listings dirs modu) modules

-- | The file a module is found as. Like Cabal, the search covers the
-- suffixes of the preprocessors after the plain Haskell ones, so a module
-- that ships both @Foo.hs@ and @Foo.hsc@ takes the plain file.
--
-- A package with many source directories has each module in only one of
-- them. Thus the search reads each directory one time, and it tries the
-- suffixes only in a directory that can have the module.
firstExistingModule :: IORef (Map FilePath DirectoryStems) -> [FilePath] -> Text -> IO (Maybe FilePath)
firstExistingModule listings dirs modu = go dirs
  where
    relative = moduleNameFilePath modu
    go [] = pure Nothing
    go (dir : rest) = do
      let stem = dir </> relative
      stems <- directoryStems listings (takeDirectory stem)
      found <-
        if mayHaveStem stems (takeFileName stem)
          then firstExisting [stem <.> ext | ext <- ["hs", "lhs"] <> preprocessorExtensions <> [cppSourceExtension]]
          else pure Nothing
      maybe (go rest) (pure . Just) found

-- | The names of the entries of a directory without their suffixes, in
-- lower case. The value is nothing when the directory exists but its
-- entries are not known.
type DirectoryStems = Maybe (Set String)

-- | Read the entries of a directory, or get them from an earlier read. A
-- directory that does not exist has no entries.
directoryStems :: IORef (Map FilePath DirectoryStems) -> FilePath -> IO DirectoryStems
directoryStems listings directory = do
  known <- Map.lookup directory <$> readIORef listings
  case known of
    Just stems -> pure stems
    Nothing -> do
      entries <- try (listDirectory directory)
      let stems = case entries of
            Right names -> Just (Set.fromList (map (map toLower . takeWhile (/= '.')) names))
            Left failure
              | isDoesNotExistError failure -> Just Set.empty
              | otherwise -> Nothing
      modifyIORef' listings (Map.insert directory stems)
      pure stems

-- | Whether a directory can have a file with this name and some suffix. A
-- file system can ignore the case of a name, or give a name with
-- non-ASCII characters in a different normal form. Thus this function
-- ignores the case, and it does not refuse a name that is not ASCII.
mayHaveStem :: DirectoryStems -> String -> Bool
mayHaveStem stems name =
  case stems of
    Just known | all isAscii name -> Set.member (map toLower name) known
    _ -> True

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (candidate : rest) = do
  exists <- doesFileExist candidate
  if exists
    then pure (Just (normalise candidate))
    else firstExisting rest

-- | The relative path of a module without a suffix: @Data/Map@ for
-- @Data.Map@.
moduleNameFilePath :: Text -> FilePath
moduleNameFilePath = T.unpack . T.replace (T.pack ".") (T.pack "/")

-- | Compute source directories from a 'BuildInfo'.
sourceDirs :: FilePath -> BuildInfo -> [FilePath]
sourceDirs packageRoot build =
  case Cabal.sourceDirs build of
    [] -> [packageRoot]
    dirs -> [packageRoot </> dir | dir <- dirs]

-- | Remove a file if it exists.
removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | Write a temporary file in the same directory, then rename it. A
-- rename replaces the file in one step, so a process that reads the file
-- gets the old file or the new file, and never a part of a file.
replaceFile :: FilePath -> (Handle -> IO ()) -> IO ()
replaceFile path write =
  bracket (openBinaryTempFileWithDefaultPermissions (takeDirectory path) (takeFileName path <> ".tmp")) (\(temporary, handle) -> hClose handle >> removeFileIfExists temporary) $ \(temporary, handle) -> do
    write handle
    hClose handle
    renameFile temporary path

-- | The bytes in hexadecimal, with two digits for each byte.
hexBytes :: BS.ByteString -> String
hexBytes = concatMap hex . BS.unpack
  where
    hex byte = let digits = showHex byte "" in replicate (2 - length digits) '0' <> digits
