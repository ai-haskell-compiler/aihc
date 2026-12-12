-- | Shared file-system utilities for Hackage package processing.
module Aihc.Hackage.Util
  ( existingPaths,
    findCabalFiles,
    chooseBestCabalFile,
    moduleFilesForBuildInfo,
    moduleNameFilePath,
    sourceDirs,
  )
where

import Aihc.Cabal (BuildInfo)
import Aihc.Cabal qualified as Cabal
import Aihc.Hackage.Preprocessor (cppSourceExtension, preprocessorExtensions)
import Control.Monad (forM)
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.FilePath (makeRelative, normalise, splitDirectories, takeFileName, (<.>), (</>))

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

-- | Resolve module names to existing source files for a 'BuildInfo'.
--
-- Each module uses the first file that exists in @hs-source-dirs@ order.
moduleFilesForBuildInfo :: FilePath -> BuildInfo -> [Text] -> IO [FilePath]
moduleFilesForBuildInfo packageRoot build modules = do
  let dirs = sourceDirs packageRoot build
  fmap catMaybes (mapM (firstExistingModule dirs) modules)

-- | The file a module is found as. Like Cabal, the search covers the
-- suffixes of the preprocessors after the plain Haskell ones, so a module
-- that ships both @Foo.hs@ and @Foo.hsc@ takes the plain file.
firstExistingModule :: [FilePath] -> Text -> IO (Maybe FilePath)
firstExistingModule dirs modu =
  firstExisting
    [ dir </> moduleNameFilePath modu <.> ext
    | dir <- dirs,
      ext <- ["hs", "lhs"] <> preprocessorExtensions <> [cppSourceExtension]
    ]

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
