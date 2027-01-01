
-- | The stamps of a unit: their paths, and the reuse of the output of a
-- unit from the cache.
module Aihc.Cli.Install.Units.Stamp
  ( writeUnitStamp,
    orFromCache,
    resolveCacheKey,
    unitCacheKey,
    publishToCache,
    reuseFromCache,
    moduleInterfacePath,
    unitFactsPath,
    unitWarningsPath,
    unitRootsPath,
    unitResolveStampPath,
    unitStampPath,
    unitBackendPaths,
  )
where

import Aihc.Cli.BuildCache (CacheFile (..), cacheKey, lookupEntries, publishEntry, recordHit, recordMiss, restoreEntry)
import Aihc.Cli.BuildStamp
  ( BackendStamp (..),
    FileStamp (..),
    StampBase (..),
    StampRoots,
    UnitStamp (..),
    stampFiles,
    writeStamp,
  )
import Aihc.Cli.Install.Tools (moduleOutputPaths)
import Aihc.Cli.Install.Types
  ( ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageTaskContext (..),
    PendingStamp (..),
    SourceUnit (..),
    backendOptionsKey,
    coversModule,
    frontendOptionsKey,
    keepNativeIsKeepLir,
    keepsLirText,
    sourceName,
    stableHash,
    unitLabel,
  )
import Aihc.Cli.ModuleProvider (providerOriginInterfacePath)
import Aihc.Resolve (Package (..), PackageId (..))
import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.FilePath ((<.>), (</>))

-- | Write the stamp of a unit. The result is the files of the unit that the
-- stamp names. It does not have the interfaces of the units below: an entry
-- of the build cache must not replace the interface that a unit below wrote.
writeUnitStamp :: StampRoots -> PendingStamp -> Maybe BackendStamp -> IO [FileStamp]
writeUnitStamp roots pending backendStamp = do
  files <- stampFiles roots (pendingStampFrontendFiles pending)
  writeStamp
    (pendingStampPath pending)
    UnitStamp
      { unitStampInputs = pendingStampInputs pending,
        unitStampTypes = pendingStampTypes pending,
        unitStampFiles = files,
        unitStampBackend = backendStamp
      }
  pure (files <> foldMap backendStampFiles backendStamp)

-- | Use the first action. When it gives nothing, use the second.
orFromCache :: IO (Maybe a) -> IO (Maybe a) -> IO (Maybe a)
orFromCache first second = first >>= maybe second (pure . Just)

-- | The action key of the resolve stamp of a unit. The inputs of the stamp
-- name the compiler.
resolveCacheKey :: PackageTaskContext -> SourceUnit -> [(Text, Text)] -> Text
resolveCacheKey context unit inputs =
  cacheKey
    ( [ "aihc-resolve-1",
        packageIdText (packageId (taskResolvePackage context)),
        T.pack (unitResolveStampPath unit)
      ]
        <> concat [[name, value] | (name, value) <- inputs]
    )

-- | The action key of the unit stamp of a unit. The stamp holds the backend
-- options, and its artifacts depend on the outputs that the build keeps,
-- so the key has both.
unitCacheKey :: PackageTaskContext -> SourceUnit -> [(Text, Text)] -> Text
unitCacheKey context unit inputs =
  cacheKey
    ( [ "aihc-unit-1",
        T.pack (frontendOptionsKey config),
        T.pack (backendOptionsKey config),
        T.pack (show (compileNoCode config, compileModuleInterfaces config, taskWarnings context)),
        packageIdText (packageId (taskResolvePackage context)),
        T.pack (unitStampPath unit)
      ]
        <> concat [[name, value] | (name, value) <- inputs]
    )
  where
    config = taskModuleCompileConfig context

-- | Put the stamp of a unit and its artifacts in the build cache.
publishToCache :: PackageTaskContext -> Text -> FilePath -> [FileStamp] -> IO ()
publishToCache context key stampPath files =
  forM_ (taskBuildCache context) $ \cache ->
    publishEntry
      cache
      key
      (T.pack (compileBuildIdentity (taskModuleCompileConfig context)))
      (taskStorePath context)
      stampPath
      [CacheFile (T.unpack (fileStampPath file)) (fileStampDigest file) (fileStampSize file) | file <- files, fileStampBase file == BasePackage]

-- | Put the entries of a key from the build cache in place, one at a time,
-- until the reuse check accepts one.
reuseFromCache :: PackageTaskContext -> Text -> FilePath -> IO (Maybe a) -> IO (Maybe a)
reuseFromCache context key stampPath reuse =
  case taskBuildCache context of
    Nothing -> pure Nothing
    Just cache -> do
      entries <- lookupEntries cache key
      result <- tryEntries cache entries
      maybe (recordMiss cache) (const (recordHit cache)) result
      pure result
  where
    tryEntries _ [] = pure Nothing
    tryEntries cache (entry : rest) = do
      restored <- restoreEntry cache (taskStampRoots context) (taskStorePath context) stampPath entry
      if restored
        then do
          compileVerbose (taskModuleCompileConfig context) ("Restore from the build cache: " <> stampPath)
          reuse `orFromCache` tryEntries cache rest
        else tryEntries cache rest

-- | The path of the interface of a module of the package of the task, or of
-- a package that it can read.
moduleInterfacePath :: PackageTaskContext -> PackageId -> Text -> Maybe FilePath
moduleInterfacePath context package name
  | package == packageId (taskResolvePackage context) =
      Just (outputInterfacePath (moduleOutputPaths (taskStorePath context) (compileTarget (taskModuleCompileConfig context)) name))
  | otherwise = providerOriginInterfacePath (taskModuleProvider context) package name

unitStampDirectory :: FilePath
unitStampDirectory = ".units"

unitStampBase :: SourceUnit -> FilePath
unitStampBase unit = unitStampDirectory </> stableHash [TE.encodeUtf8 (unitLabel unit)]

-- | The digests of a package have this path for each module, thus the
-- function does not search the hash for an extension.
unitFactsPath :: SourceUnit -> FilePath
unitFactsPath unit = unitStampBase unit <> ".cbor"

-- | The warnings of a unit of a local package.
unitWarningsPath :: SourceUnit -> FilePath
unitWarningsPath unit = unitStampBase unit <.> "warnings.cbor"

-- | The roots of a unit of a local package, see "Aihc.Cli.InterfaceSlice".
unitRootsPath :: SourceUnit -> FilePath
unitRootsPath unit = unitStampBase unit <.> "roots.cbor"

unitResolveStampPath :: SourceUnit -> FilePath
unitResolveStampPath unit = unitStampBase unit <.> "resolve.cbor"

unitStampPath :: SourceUnit -> FilePath
unitStampPath unit = unitStampBase unit <.> "unit.cbor"

-- | The backend outputs of a unit, relative to the package. A @--lto@ unit
-- writes the System FC of each module and nothing below it.
unitBackendPaths :: ModuleCompileConfig -> SourceUnit -> [FilePath]
unitBackendPaths config unit = concatMap paths (sourceUnitSources unit)
  where
    paths source
      | compileLto config = [outputFcPath (output source)]
      | otherwise =
          [outputObjectPath (output source)]
            <> [outputFcPath (output source) | compileKeepCore config]
            <> [outputRemarksPath (output source) | compileRemarks config]
            <> [outputMixPath (output source) | coversModule config (sourceName source)]
            <> concat [[outputGrinPath (output source), outputCpsGrinPath (output source), outputGcGrinPath (output source)] | compileKeepGrin config]
            <> [outputLirPath (output source) | keepsLirText config]
            <> [outputNativePath (output source) | compileKeepNative config, not (keepNativeIsKeepLir config)]
    output source = moduleOutputPaths "" (compileTarget config) (sourceName source)
