-- | The parsed cabal files of packages.
module Aihc.PackagePlan.Description
  ( parseDescriptionsAhead,
    concurrentlyIgnoringFailures,
    packageSpecFromSource,
    parseSourcePackageDescription,
    parseSourcePackageDescriptionAt,
    cachedSourcePackageDescriptionAt,
    requireCabalFile,
    DescriptionCache (..),
    newDescriptionCache,
    cachedDescription,
  )
where

import Aihc.Cabal (Package, packageVersion)
import Aihc.Hackage.Package (packageNameOf, parsePackageDescription, showVersion, unPackageName)
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.Hackage.Util qualified as HackageUtil
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (SomeException, bracket_, try)
import Control.Monad (forM)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Run actions that parse Cabal files, at the same time. The cache of
-- the actions keeps each parse, see 'DescriptionCache'. A failure is
-- ignored: the caller reads the files again and shows the failure.
parseDescriptionsAhead :: [IO ()] -> IO ()
parseDescriptionsAhead = concurrentlyIgnoringFailures parseLimit

-- | How many Cabal files are parsed at the same time.
parseLimit :: Int
parseLimit = 16

-- | Run the actions, at most the given number at a time, and wait for all
-- of them. A failure of an action is ignored.
concurrentlyIgnoringFailures :: Int -> [IO ()] -> IO ()
concurrentlyIgnoringFailures limit actions = do
  slots <- newQSem limit
  finished <- forM actions $ \action -> do
    done <- newEmptyMVar
    _ <- forkIO $ do
      _ <- try @SomeException (bracket_ (waitQSem slots) (signalQSem slots) action)
      putMVar done ()
    pure done
  mapM_ takeMVar finished

-- | Read the package name and version from the Cabal file of a source tree.
packageSpecFromSource :: FilePath -> IO PackageSpec
packageSpecFromSource sourcePath =
  packageSpecFromDescription <$> parseSourcePackageDescription sourcePath

packageSpecFromDescription :: Package -> PackageSpec
packageSpecFromDescription gpd =
  PackageSpec
    { pkgName = unPackageName (packageNameOf gpd),
      pkgVersion = showVersion (packageVersion gpd)
    }

parseSourcePackageDescription :: FilePath -> IO Package
parseSourcePackageDescription sourcePath = snd <$> parseSourcePackageDescriptionAt sourcePath

-- | Parse the @.cabal@ file of a source tree and say which file it was.
parseSourcePackageDescriptionAt :: FilePath -> IO (FilePath, Package)
parseSourcePackageDescriptionAt sourcePath = do
  cache <- newDescriptionCache
  cachedSourcePackageDescriptionAt cache sourcePath

-- | 'parseSourcePackageDescriptionAt' with a cache.
cachedSourcePackageDescriptionAt :: DescriptionCache -> FilePath -> IO (FilePath, Package)
cachedSourcePackageDescriptionAt cache sourcePath = do
  cabalFile <- requireCabalFile sourcePath
  cabalBytes <- BS.readFile cabalFile
  parsed <- cachedDescription cache cabalFile cabalBytes
  pure (cabalFile, parsed)

-- | The Cabal file of a source directory.
requireCabalFile :: FilePath -> IO FilePath
requireCabalFile sourcePath = do
  cabalFiles <- HackageUtil.findCabalFiles sourcePath
  case cabalFiles of
    [] -> ioError (userError ("No .cabal file found under " <> sourcePath))
    files -> pure (HackageUtil.chooseBestCabalFile sourcePath files)

-- | Parsed Cabal files, by content.
--
-- A command asks for the same Cabal file many times: the project reads it,
-- the solver reads it, and each check of the plan reads it. Thus a cache
-- parses each content one time. The key is the content and not the path, so
-- a changed file always gives a new parse. More than one thread can use a
-- cache at the same time.
newtype DescriptionCache = DescriptionCache (IORef (Map BS.ByteString (Either String Package)))

-- | An empty cache.
newDescriptionCache :: IO DescriptionCache
newDescriptionCache = DescriptionCache <$> newIORef Map.empty

-- | Parse the contents of a Cabal file, or take the parse from the cache.
-- The label names the file in an error.
cachedDescription :: DescriptionCache -> String -> BS.ByteString -> IO Package
cachedDescription (DescriptionCache descriptions) label cabalBytes = do
  known <- Map.lookup cabalBytes <$> readIORef descriptions
  -- The table is lazy. It gets the parse before the parse runs, so a second
  -- thread that asks for the same content gets the same value.
  parsed <- case known of
    Just parsed -> pure parsed
    Nothing ->
      atomicModifyIORef' descriptions $ \others ->
        let table = LazyMap.insertWith (\_ first -> first) cabalBytes (parsePackageDescription cabalBytes) others
         in (table, table Map.! cabalBytes)
  case parsed of
    Right description -> pure description
    Left err -> ioError (userError ("Failed to parse " <> label <> ": " <> err))
