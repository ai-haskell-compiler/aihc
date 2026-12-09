-- | The @aihc cache@ command: show or collect the shared build cache.
module Aihc.Cli.Cache
  ( runCache,
  )
where

import Aihc.Cli.BuildCache
  ( CacheSettings (..),
    CacheStatistics (..),
    CollectOptions (..),
    CollectReport (..),
    cacheStatistics,
    collectGarbage,
    collectIfDue,
    defaultCollectOptions,
    readCacheSettings,
    renderSize,
  )
import Aihc.Cli.CacheRemote (directoryOperations, serveStream)
import Aihc.Cli.Options (CacheAction (..), CacheCollectOptions (..), CacheOptions (..))
import Aihc.Cli.Store (defaultStoreRoot)
import Control.Monad (forM_, when)
import Data.Maybe (fromMaybe)
import Data.Time.Format.ISO8601 (iso8601Show)
import System.Directory (createDirectoryIfMissing)
import System.IO (stdin, stdout)

runCache :: CacheOptions -> IO ()
runCache options = do
  storeRoot <- maybe defaultStoreRoot pure (cacheStoreRoot options)
  settings <- readCacheSettings storeRoot
  root <- case (cacheDirectory options, settingsRoot settings) of
    (Just path, _) -> pure path
    (Nothing, Just path) -> pure path
    (Nothing, Nothing) -> ioError (userError "the build cache is off: see AIHC_CACHE and ~/.config/aihc/cache.toml")
  case cacheAction options of
    CacheServe -> do
      createDirectoryIfMissing True root
      serveStream (directoryOperations root) stdin stdout
      collectIfDue root settings
    CacheShowStatistics -> do
      statistics <- cacheStatistics root
      putStrLn ("Cache root: " <> statisticsRoot statistics)
      putStrLn ("Size: " <> renderSize (statisticsBytes statistics) <> " in " <> show (statisticsBlobs statistics) <> " blobs (limit " <> renderSize (settingsMaxSize settings) <> ")")
      putStrLn ("Entries: " <> show (statisticsEntries statistics))
      putStrLn ("Builds: " <> show (statisticsBuilds statistics) <> ", hits: " <> show (statisticsHits statistics) <> ", misses: " <> show (statisticsMisses statistics))
      putStrLn ("Last collection: " <> maybe "never" iso8601Show (statisticsLastCollection statistics))
      putStrLn ("Build roots: " <> show (length (statisticsRoots statistics)))
      forM_ (statisticsRoots statistics) $ \(path, exists) ->
        putStrLn ("  " <> path <> (if exists then "" else " (missing)"))
    CacheCollect collect -> do
      let defaults = defaultCollectOptions settings
          limit = fromMaybe (collectMaxSize defaults) (cacheCollectMaxSize collect)
      report <-
        collectGarbage
          root
          defaults
            { collectMaxSize = limit,
              collectKeepCompilers = cacheCollectKeepCompilers collect,
              collectDryRun = cacheCollectDryRun collect
            }
      if reportSkipped report
        then putStrLn "A different process is collecting this cache."
        else do
          let verb = if cacheCollectDryRun collect then "Would remove" else "Removed"
          putStrLn ("Build roots: " <> show (reportRoots report) <> " (" <> show (reportRemovedRoots report) <> " missing)")
          putStrLn ("Kept " <> show (reportKeptEntries report) <> " entries and " <> show (reportKeptBlobs report) <> " blobs (" <> renderSize (reportKeptBytes report) <> ")")
          putStrLn (verb <> " " <> show (reportRemovedEntries report) <> " entries and " <> show (reportRemovedBlobs report) <> " blobs (" <> renderSize (reportRemovedBytes report) <> ")")
          when (reportKeptBytes report > limit) $
            putStrLn "warning: the entries that the build roots use are larger than the size limit"
