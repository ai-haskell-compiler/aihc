{-# LANGUAGE OverloadedStrings #-}

-- | The shared build cache. Two build roots, for example the checkouts of
-- two Git worktrees, use the units that the other one compiled.
--
-- The cache keeps the stamp of each unit of a local package and the
-- artifacts that the stamp names. An artifact is a blob: a read-only file
-- with the SHA-256 digest of its bytes as its name. An entry joins a stamp
-- and its blobs. The action key of an entry is a digest of everything that
-- the stamp was built from.
--
-- A build that has no matching stamp in its build root looks for the key
-- in the cache. On a hit, it puts the blobs in the build root and writes
-- the stamp. Then the usual stamp check decides whether it can use them.
-- Thus a cache entry can only make a build skip work that the stamp check
-- accepts.
--
-- A blob goes into a build root as a copy-on-write clone where the file
-- system can clone, and as a copy elsewhere. The cache does not use hard
-- links: a compiler step can write over an output file in place, and that
-- write would change the blob.
--
-- Garbage collection can make a cache miss, but not an incorrect build:
--
-- * An entry whose blob is not there is a miss, and the lookup removes it.
-- * The collector keeps each file that is newer than the grace period.
-- * A write of a blob that is already there sets its modification time.
--
-- See the "Shared build cache" page of the manual.
module Aihc.Cli.BuildCache
  ( BuildCache,
    cacheRoot,
    CacheSettings (..),
    CacheEntry (..),
    CacheFile (..),
    openBuildCache,
    hasRemoteStore,
    readCacheSettings,
    defaultCacheRoot,
    cacheKey,
    recordHit,
    recordMiss,
    lookupEntries,
    restoreEntry,
    publishEntry,
    packEntry,
    unpackEntry,
    remoteStorePackages,
    fetchStorePackage,
    uploadStorePackage,
    finishBuild,
    collectIfDue,
    CollectOptions (..),
    CollectReport (..),
    defaultCollectOptions,
    collectGarbage,
    CacheStatistics (..),
    cacheStatistics,
    parseSize,
    renderSize,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborBytes, cborText, decodeCbor, encodeCbor, expectArray, getBytes, getText, (<*!>))
import Aihc.Cli.ArtifactCache (hashChunks)
import Aihc.Cli.BuildStamp (StampRoots, rememberFileDigest)
import Aihc.Cli.CacheRemote (Remote (..), StoreOperations (..), compressBlob, decompressBlob, openRemote)
import Aihc.Cli.SecondTry (SecondTries (..), newSecondTries, secondTryLimit)
import Aihc.Cli.Sha256 qualified as SHA256
import Aihc.Cli.WorkerSlots (WorkerSlots, withoutWorkerSlot)
import Aihc.Hackage.Url (hideUrlCredentials)
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (mapConcurrently, mapConcurrently_)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, retry)
import Aihc.PackagePlan.Toml (Value (..), parseToml)
import Control.Exception (IOException, SomeAsyncException, SomeException, bracket, bracket_, displayException, evaluate, finally, fromException, onException, throwIO, try)
import Control.Monad (filterM, foldM, forM, forM_, join, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit, isSpace, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import GHC.IO.Handle.Lock qualified as HandleLock
import Numeric (showHex)
import System.Directory
  ( XdgDirectory (XdgConfig),
    canonicalizePath,
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    executable,
    getFileSize,
    getModificationTime,
    getPermissions,
    getXdgDirectory,
    listDirectory,
    pathIsSymbolicLink,
    removeDirectory,
    removeFile,
    renameFile,
    setModificationTime,
    setOwnerExecutable,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (lookupEnv)
import System.FilePath (isRelative, splitDirectories, takeDirectory, takeFileName, (<.>), (</>))
import System.IO (IOMode (ReadWriteMode), hClose, openBinaryTempFile, openFile)

foreign import ccall unsafe "aihc_clone_file"
  c_aihc_clone_file :: CString -> CString -> IO CInt

-- | An open cache and the counts of this process.
data BuildCache = BuildCache
  { cacheRoot :: !FilePath,
    cacheSettings :: !CacheSettings,
    -- | The build root of this process. See 'registerBuildRoot'.
    cacheBuildRoot :: !FilePath,
    cacheRegistered :: !(IORef Bool),
    cacheHits :: !(IORef Int),
    cacheMisses :: !(IORef Int),
    -- | The bytes of the new blobs that this process wrote.
    cacheBytesAdded :: !(IORef Integer),
    -- | The remote store: not open, open, or failed. See 'withRemote'.
    cacheRemote :: !(MVar RemoteState),
    -- | The second tries of the requests to the remote store.
    cacheSecondTries :: !SecondTries,
    -- | The uploads to the remote store that did not end.
    cacheUploads :: !(TVar Int),
    cacheUploadSlots :: !QSem,
    -- | The downloads of blobs from the remote store that can run at one
    -- time, for all workers together. See 'fetchRemoteEntry'.
    cacheDownloadSlots :: !QSem,
    -- | The slots of the task graph that uses the cache. A request to the
    -- remote store gives back the slot of its task. See 'withRemote'.
    cacheWorkerSlots :: !(Maybe WorkerSlots),
    -- | Show a warning.
    cacheWarn :: !(String -> IO ())
  }

-- | Whether the settings of the cache name a remote store.
hasRemoteStore :: BuildCache -> Bool
hasRemoteStore = isJust . settingsRemote . cacheSettings

data RemoteState
  = RemoteNone
  | RemoteClosed !String
  | RemoteOpen !Remote
  | RemoteFailed

-- | The settings of the cache.
data CacheSettings = CacheSettings
  { -- | Nothing when the cache is off.
    settingsRoot :: !(Maybe FilePath),
    settingsMaxSize :: !Integer,
    -- | The grace period, in seconds.
    settingsGracePeriod :: !Integer,
    -- | The URL of the remote store, if there is one.
    settingsRemote :: !(Maybe String),
    -- | The public URL of an S3 remote store, if there is one. Without
    -- credentials, the store reads through this URL and does not write.
    settingsRemotePublicUrl :: !(Maybe String),
    -- | Whether builds put their units in the remote store.
    settingsRemoteWrite :: !Bool,
    -- | Whether the remote store also keeps the store packages, as the
    -- Hackage packages and the core libraries.
    settingsRemoteStorePackages :: !Bool
  }
  deriving (Eq, Show)

-- | The default cache root of a store root.
defaultCacheRoot :: FilePath -> FilePath
defaultCacheRoot storeRoot = storeRoot </> "cas"

-- | Read the settings. The configuration file is
-- @~/.config/aihc/cache.toml@. The environment variables @AIHC_CACHE@ and
-- @AIHC_CACHE_DIR@ override the file. An error in the file is an error.
readCacheSettings :: FilePath -> IO CacheSettings
readCacheSettings storeRoot = do
  configDirectory <- getXdgDirectory XdgConfig "aihc"
  let configPath = configDirectory </> "cache.toml"
  exists <- doesFileExist configPath
  table <-
    if exists
      then do
        contents <- TIO.readFile configPath
        either (\message -> ioError (userError (configPath <> ": " <> hideSourceLines message))) pure (parseToml configPath contents)
      else pure Map.empty
  let local = case Map.lookup "local" table of
        Just (Table values) -> values
        _ -> Map.empty
  maxSize <- case Map.lookup "max-size" local of
    Nothing -> pure defaultMaxSize
    Just (String text) -> either (configError configPath) pure (parseSize (T.unpack text))
    Just _ -> configError configPath "max-size must be a string, such as \"10GiB\""
  grace <- case Map.lookup "grace-period" local of
    Nothing -> pure defaultGracePeriod
    Just (String text) -> either (configError configPath) pure (parseDuration (T.unpack text))
    Just _ -> configError configPath "grace-period must be a string, such as \"1h\""
  configuredPath <- case Map.lookup "path" local of
    Nothing -> pure Nothing
    Just (String text) -> Just <$> expandHome (T.unpack text)
    Just _ -> configError configPath "path must be a string"
  enabled <- case Map.lookup "enabled" local of
    Nothing -> pure True
    Just (Bool value) -> pure value
    Just _ -> configError configPath "enabled must be true or false"
  let remoteTable = case Map.lookup "remote" table of
        Just (Table values) -> values
        _ -> Map.empty
  configuredRemote <- case Map.lookup "url" remoteTable of
    Nothing -> pure Nothing
    Just (String text) -> pure (Just (T.unpack text))
    Just _ -> configError configPath "the url of [remote] must be a string"
  configuredWrite <- case Map.lookup "write" remoteTable of
    Nothing -> pure False
    Just (Bool value) -> pure value
    Just _ -> configError configPath "the write of [remote] must be true or false"
  configuredPublicUrl <- case Map.lookup "public-url" remoteTable of
    Nothing -> pure Nothing
    Just (String text) -> pure (Just (T.unpack text))
    Just _ -> configError configPath "the public-url of [remote] must be a string"
  storePackages <- case Map.lookup "store-packages" remoteTable of
    Nothing -> pure True
    Just (Bool value) -> pure value
    Just _ -> configError configPath "the store-packages of [remote] must be true or false"
  remoteVariable <- lookupEnv "AIHC_CACHE_REMOTE"
  publicUrlVariable <- lookupEnv "AIHC_CACHE_PUBLIC_URL"
  readOnly <- fmap (map toLower) <$> lookupEnv "AIHC_CACHE_READONLY"
  let remote = case remoteVariable of
        Just url -> if null url then Nothing else Just url
        Nothing -> configuredRemote
      publicUrl = case publicUrlVariable of
        Just url -> if null url then Nothing else Just url
        Nothing -> configuredPublicUrl
      remoteWrite = configuredWrite && readOnly `notElem` map Just ["1", "true", "yes", "on"]
  switch <- fmap (map toLower) <$> lookupEnv "AIHC_CACHE"
  directory <- lookupEnv "AIHC_CACHE_DIR"
  let on = case switch of
        Just value | value `elem` ["off", "0", "false", "no"] -> False
        Just value | value `elem` ["on", "1", "true", "yes"] -> True
        _ -> enabled
      root = case directory of
        Just path | not (null path) -> path
        _ -> fromMaybe (defaultCacheRoot storeRoot) configuredPath
  pure
    CacheSettings
      { settingsRoot = if on then Just root else Nothing,
        settingsMaxSize = maxSize,
        settingsGracePeriod = grace,
        settingsRemote = remote,
        settingsRemotePublicUrl = publicUrl,
        settingsRemoteWrite = remoteWrite,
        settingsRemoteStorePackages = storePackages
      }
  where
    configError path message = ioError (userError (path <> ": " <> message))
    -- A syntax error shows the source line after its number and a bar. The
    -- line can have the URL of the remote store with a password. The
    -- message also has the line number and the column, so they are enough.
    hideSourceLines = unlines . filter (not . isSourceLine) . lines
    isSourceLine line = take 1 (dropWhile (`elem` (' ' : ['0' .. '9'])) line) == "|"
    expandHome ('~' : '/' : rest) = do
      home <- fromMaybe "" <$> lookupEnv "HOME"
      pure (home </> rest)
    expandHome path = pure path

defaultMaxSize :: Integer
defaultMaxSize = 10 * 1024 * 1024 * 1024

defaultGracePeriod :: Integer
defaultGracePeriod = 3600

-- | Open the cache of a store root for a build root, or nothing when the
-- cache is off. A cache that AIHC cannot make is off, so that a read-only
-- file system does not stop a build. The worker slots are those of the
-- task graph that does the lookups, if there is one. The function shows a
-- warning.
openBuildCache :: (String -> IO ()) -> Maybe CacheSettings -> Maybe WorkerSlots -> FilePath -> FilePath -> IO (Maybe BuildCache)
openBuildCache warn given workerSlots storeRoot buildRoot = do
  settings <- maybe (readCacheSettings storeRoot) pure given
  case settingsRoot settings of
    Nothing -> pure Nothing
    Just root -> do
      made <- try (mapM_ (createDirectoryIfMissing True . (root </>)) ["blobs", "actions", "roots", "tmp"]) :: IO (Either IOException ())
      case made of
        Left _ -> pure Nothing
        Right () -> do
          registered <- newIORef False
          hits <- newIORef 0
          misses <- newIORef 0
          added <- newIORef 0
          remote <- newMVar (maybe RemoteNone RemoteClosed (settingsRemote settings))
          secondTries <- newSecondTries secondTryLimit
          uploads <- newTVarIO 0
          slots <- newQSem maxConcurrentUploads
          downloads <- newQSem maxConcurrentDownloads
          pure (Just (BuildCache root settings buildRoot registered hits misses added remote secondTries uploads slots downloads workerSlots warn))

-- | The most blob downloads from the remote store at one time. A request
-- to a remote store takes a long time and uses little processor time.
-- Thus this limit is larger than the number of workers.
maxConcurrentDownloads :: Int
maxConcurrentDownloads = 16

-- | The most requests of uploads to the remote store at one time. See
-- 'uploadRequest'.
maxConcurrentUploads :: Int
maxConcurrentUploads = 16

-- | The action key of a list of parts. Each part has a length prefix, so two
-- lists give the same key only when they are equal.
cacheKey :: [Text] -> Text
cacheKey parts = T.pack (hashChunks (map TE.encodeUtf8 parts))

-- | One artifact of an entry, relative to the build directory of the
-- package.
data CacheFile = CacheFile
  { cacheFilePath :: !FilePath,
    cacheFileDigest :: !Text,
    cacheFileSize :: !Integer
  }
  deriving (Eq, Show)

-- | A stamp and the artifacts that it names.
data CacheEntry = CacheEntry
  { -- | The compiler identity of the build that wrote the entry.
    entryCompiler :: !Text,
    entryFiles :: ![CacheFile],
    -- | The bytes of the stamp file.
    entryStamp :: !BS.ByteString,
    -- | Where the entry is in the cache. It is not part of the encoding.
    entryLocation :: !FilePath
  }

instance Cbor CacheFile where
  toCbor file = cborArray 3 <> toCbor (cacheFilePath file) <> toCbor (cacheFileDigest file) <> toCbor (cacheFileSize file)
  fromCbor = do
    expectArray 3
    CacheFile <$> fromCbor <*!> fromCbor <*!> fromCbor

instance Cbor CacheEntry where
  toCbor entry =
    cborArray 4
      <> cborText "aihc-cache-entry-1"
      <> toCbor (entryCompiler entry)
      <> toCbor (entryFiles entry)
      <> cborBytes (entryStamp entry)
  fromCbor = do
    expectArray 4
    "aihc-cache-entry-1" <- getText
    compiler <- fromCbor
    files <- fromCbor
    stamp <- getBytes
    pure (CacheEntry compiler files stamp "")

-- | An entry and the bytes of its blobs in one object, for a remote store
-- with 'storePacksBlobs'. The archive is one zstd frame with the bytes of
-- the blobs, one after the other, in the order of 'entryBlobs'.
packEntry :: CacheEntry -> Map.Map Text BS.ByteString -> BS.ByteString
packEntry entry blobs =
  BL.toStrict . encodeCbor $
    PackedEntry entry (compressBlob (BS.concat [Map.findWithDefault BS.empty (cacheFileDigest file) blobs | file <- entryBlobs entry]))

-- | The entry and the blobs of an object of 'packEntry'. The result is
-- nothing when a blob does not have its size and its digest.
unpackEntry :: BS.ByteString -> Maybe (CacheEntry, Map.Map Text BS.ByteString)
unpackEntry bytes = case decodeCbor (BL.fromStrict bytes) of
  Left _ -> Nothing
  Right (PackedEntry entry archive) -> do
    let files = entryBlobs entry
    raw <- decompressBlob (sum (map cacheFileSize files)) archive
    blobs <- split files raw
    pure (entry, Map.fromList blobs)
  where
    split [] _ = Just []
    split (file : rest) raw = do
      let (value, after) = BS.splitAt (fromInteger (cacheFileSize file)) raw
      blob <- acceptBlob (cacheFileSize file) (cacheFileDigest file) (Just value)
      ((cacheFileDigest file, blob) :) <$> split rest after

data PackedEntry = PackedEntry !CacheEntry !BS.ByteString

instance Cbor PackedEntry where
  toCbor (PackedEntry entry archive) = cborArray 3 <> cborText "aihc-cache-packed-1" <> toCbor entry <> cborBytes archive
  fromCbor = do
    expectArray 3
    "aihc-cache-packed-1" <- getText
    PackedEntry <$> fromCbor <*!> getBytes

-- | The blobs of an entry, each one time. Two files of an entry can have
-- the same blob.
entryBlobs :: CacheEntry -> [CacheFile]
entryBlobs entry = Map.elems (Map.fromList [(cacheFileDigest file, file) | file <- entryFiles entry])

-- | The most entries that a lookup reads for one key. A key has more than
-- one entry when the backend of a unit read different interfaces.
maxEntriesPerKey :: Int
maxEntriesPerKey = 8

actionDirectory :: FilePath -> Text -> FilePath
actionDirectory root key = root </> "actions" </> T.unpack (T.take 2 key) </> T.unpack key

blobPath :: FilePath -> Text -> FilePath
blobPath root digest = root </> "blobs" </> T.unpack (T.take 2 digest) </> T.unpack digest

hexDigest :: BS.ByteString -> Text
hexDigest bytes = T.pack (concatMap hex (BS.unpack (SHA256.hash bytes)))
  where
    hex byte = let value = showHex byte "" in replicate (2 - length value) '0' <> value

-- | Record the build root of this process one time, so that the collector
-- keeps the entries that it uses. The record is a file with the absolute
-- path of the build root.
registerBuildRoot :: BuildCache -> IO ()
registerBuildRoot cache = do
  first <- atomicModifyIORef' (cacheRegistered cache) (\done -> (True, not done))
  when first $ ignoreErrors $ do
    canonical <- canonicalizePath (cacheBuildRoot cache)
    let path = cacheRoot cache </> "roots" </> T.unpack (cacheKey [T.pack canonical])
    exists <- doesFileExist path
    unless exists $ writeAtomic cache path (BL.fromStrict (TE.encodeUtf8 (T.pack canonical)))

-- | Count a unit that the cache gave.
recordHit :: BuildCache -> IO ()
recordHit cache = atomicModifyIORef' (cacheHits cache) (\count -> (count + 1, ()))

-- | Count a unit that the cache did not give.
recordMiss :: BuildCache -> IO ()
recordMiss cache = atomicModifyIORef' (cacheMisses cache) (\count -> (count + 1, ()))

-- | The entries of a key, the most recently used first.
lookupEntries :: BuildCache -> Text -> IO [CacheEntry]
lookupEntries cache key = do
  let directory = actionDirectory (cacheRoot cache) key
  result <- trySync $ do
    exists <- doesDirectoryExist directory
    if not exists
      then pure []
      else do
        names <- listDirectory directory
        dated <- forM names $ \name -> (,) name <$> getModificationTime (directory </> name)
        entries <- forM (take maxEntriesPerKey (sortOn (Down . snd) dated)) $ \(name, _) -> do
          let path = directory </> name
          bytes <- try (BL.readFile path) :: IO (Either IOException BL.ByteString)
          case decodeCbor =<< either (Left . show) Right bytes of
            Right entry -> pure (Just entry {entryLocation = path})
            Left _ -> do
              ignoreErrors (removeFile path)
              pure Nothing
        pure (catMaybes entries)
  case result :: Either SomeException [CacheEntry] of
    Right entries@(_ : _) -> pure entries
    _ -> fetchRemoteEntry cache key

-- | Get the entry of a key and its blobs from the remote store into the
-- local cache. A blob whose bytes do not have its digest is refused. A blob
-- that does not decompress is refused too. Then the lookup is a miss.
--
-- A store with 'storePacksBlobs' gives the entry and its blobs in one
-- request. For a different store, the blobs of the entry download at the
-- same time, because each request
-- waits mostly for the network. 'cacheDownloadSlots' limits the downloads
-- of all workers together.
fetchRemoteEntry :: BuildCache -> Text -> IO [CacheEntry]
fetchRemoteEntry cache key = do
  fetched <- withRemote cache $ \remote -> do
    let store = remoteOperations remote
    bytes <- storeGetEntry store key
    if storePacksBlobs store
      then case unpackEntry =<< bytes of
        Nothing -> pure Nothing
        Just (entry, blobs) -> do
          missing <- missingBlobs entry
          forM_ missing $ \file ->
            forM_ (Map.lookup (cacheFileDigest file) blobs) $
              writeBlob cache (blobPath (cacheRoot cache) (cacheFileDigest file))
          Just <$> keepEntry entry
      else fetchBlobs store bytes
  pure (maybe [] pure (join fetched))
  where
    fetchBlobs store bytes = case decodeCbor . BL.fromStrict =<< maybe (Left "absent") Right bytes of
      Left _ -> pure Nothing
      Right entry -> do
        missing <- missingBlobs entry
        fetched <- mapConcurrently (bracket_ (waitQSem (cacheDownloadSlots cache)) (signalQSem (cacheDownloadSlots cache)) . fetchBlob store) missing
        if not (and fetched)
          then pure Nothing
          else Just <$> keepEntry entry
    missingBlobs = filterM (fmap not . doesFileExist . blobPath (cacheRoot cache) . cacheFileDigest) . entryBlobs
    -- Write the entry into the local cache. Its blobs must be there.
    keepEntry entry = do
      let directory = actionDirectory (cacheRoot cache) key
          path = directory </> T.unpack (hexDigest (entryStamp entry))
      createDirectoryIfMissing True directory
      writeAtomic cache path (encodeCbor entry)
      pure entry {entryLocation = path}
    fetchBlob store file = do
      content <- storeGetBlob store (cacheFileDigest file)
      case acceptBlob (cacheFileSize file) (cacheFileDigest file) content of
        Just value -> do
          writeBlob cache (blobPath (cacheRoot cache) (cacheFileDigest file)) value
          pure True
        Nothing -> pure False

-- | The raw bytes of a blob from the remote store, if they have the size
-- and the digest. An HTTP server can give the raw bytes in place of the
-- zstd data, as bazel-remote can do. The digest check accepts these bytes.
acceptBlob :: Integer -> Text -> Maybe BS.ByteString -> Maybe BS.ByteString
acceptBlob size digest content =
  case filter valid . candidates =<< maybe [] pure content of
    value : _ -> Just value
    [] -> Nothing
  where
    valid value = toInteger (BS.length value) == size && hexDigest value == digest
    candidates value = maybe [] pure (decompressBlob size value) <> [value]

-- | Write a new blob into the local cache as a read-only file.
writeBlob :: BuildCache -> FilePath -> BS.ByteString -> IO ()
writeBlob cache blob bytes = do
  (temporary, handle) <- openBinaryTempFile (cacheRoot cache </> "tmp") "blob"
  BS.hPut handle bytes
  hClose handle
  permissions <- getPermissions temporary
  setPermissions temporary (setOwnerWritable False permissions)
  createDirectoryIfMissing True (takeDirectory blob)
  renameFile temporary blob

allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
allM predicate = foldM (\ok item -> if ok then predicate item else pure False) True

-- | Run an action with the remote store. The store opens at the first use.
-- When the store fails one time, AIHC shows a warning and does not use the
-- store again in this process. The result is nothing then.
--
-- The action waits mostly for the network. The zstd step of a blob takes
-- about 3 ms for each MB. Thus a task of the graph gives back its worker
-- slot while it runs.
withRemote :: BuildCache -> (Remote -> IO a) -> IO (Maybe a)
withRemote cache action = do
  state <- modifyMVar (cacheRemote cache) $ \current -> case current of
    RemoteClosed url -> do
      opened <- trySync (openRemote (cacheWarn cache) (cacheSecondTries cache) (settingsRemotePublicUrl (cacheSettings cache)) url)
      case opened of
        Right remote -> pure (RemoteOpen remote, RemoteOpen remote)
        Left (failure :: SomeException) -> do
          warnRemote cache (hideUrlCredentials url) failure
          pure (RemoteFailed, RemoteFailed)
    other -> pure (other, other)
  case state of
    RemoteOpen remote -> do
      result <- trySync (maybe id withoutWorkerSlot (cacheWorkerSlots cache) (action remote))
      case result of
        Right value -> pure (Just value)
        Left (failure :: SomeException) -> do
          failed <- modifyMVar (cacheRemote cache) $ \current -> case current of
            RemoteOpen _ -> pure (RemoteFailed, True)
            other -> pure (other, False)
          when failed $ do
            warnRemote cache (remoteDescription remote) failure
            ignoreErrors (remoteClose remote)
          pure Nothing
    _ -> pure Nothing

-- | Show the warning for a remote store that failed. The description must
-- not have a credential.
warnRemote :: BuildCache -> String -> SomeException -> IO ()
warnRemote cache description failure =
  cacheWarn cache ("warning: the remote build cache " <> description <> " failed, and this build does not use it again: " <> take 300 (unwords (words (displayException failure))))

-- | Put the artifacts of an entry in the build directory of a package and
-- write its stamp. The result is false when a blob is not there. Then the
-- entry is removed, and the build directory can hold a part of the
-- artifacts, which the stamp check refuses.
restoreEntry :: BuildCache -> StampRoots -> FilePath -> FilePath -> CacheEntry -> IO Bool
restoreEntry cache roots packageDirectory stampPath entry = do
  registerBuildRoot cache
  result <- trySync $ do
    present <- allM (doesFileExist . blobPath (cacheRoot cache) . cacheFileDigest) (entryFiles entry)
    if not present
      then do
        ignoreErrors (removeFile (entryLocation entry))
        pure False
      else do
        forM_ (entryFiles entry) $ \file -> do
          let destination = packageDirectory </> cacheFilePath file
          placeFile (blobPath (cacheRoot cache) (cacheFileDigest file)) destination
          rememberFileDigest roots (cacheFilePath file) (cacheFileDigest file)
        createDirectoryIfMissing True (takeDirectory stampPath)
        let temporary = stampPath <.> "cache-tmp"
        BS.writeFile temporary (entryStamp entry)
        renameFile temporary stampPath
        freshen (entryLocation entry)
        pure True
  case result of
    Left (_ :: SomeException) -> pure False
    Right restored -> pure restored

-- | Put a blob at a path of a build directory as a writable file. The file
-- that was there is replaced in one rename.
--
-- Each call uses its own temporary file. With a shared temporary name, one
-- call can remove or move the file of a different call.
placeFile :: FilePath -> FilePath -> IO ()
placeFile blob destination = do
  let directory = takeDirectory destination
  createDirectoryIfMissing True directory
  -- The clone needs a path with no file, but the name must be unique.
  (temporary, handle) <- openBinaryTempFile directory (takeFileName destination <.> "cache-tmp")
  hClose handle
  removeFile temporary
  ( do
      cloneOrCopy blob temporary
      permissions <- getPermissions temporary
      setPermissions temporary (setOwnerWritable True permissions)
      renameFile temporary destination
    )
    `onException` ignoreErrors (removeFile temporary)

-- | Make a clone of a file where the file system can clone, or a copy.
-- The destination must not exist.
cloneOrCopy :: FilePath -> FilePath -> IO ()
cloneOrCopy source destination = do
  result <- withCString source $ \sourceString -> withCString destination $ \destinationString -> c_aihc_clone_file sourceString destinationString
  when (result /= 0) (copyFile source destination)

-- | Put a unit in the cache: its artifacts as blobs and its stamp file as an
-- entry of the key. A failure leaves the cache without the entry, and it
-- does not stop the build.
publishEntry :: BuildCache -> Text -> Text -> FilePath -> FilePath -> [CacheFile] -> IO ()
publishEntry cache key compiler packageDirectory stampPath files = ignoreErrors $ do
  registerBuildRoot cache
  stamp <- BS.readFile stampPath
  forM_ files $ \file -> do
    let blob = blobPath (cacheRoot cache) (cacheFileDigest file)
    exists <- doesFileExist blob
    if exists
      then freshen blob
      else do
        temporary <- temporaryPath cache
        cloneOrCopy (packageDirectory </> cacheFilePath file) temporary
        permissions <- getPermissions temporary
        setPermissions temporary (setOwnerWritable False permissions)
        createDirectoryIfMissing True (takeDirectory blob)
        renameFile temporary blob
        atomicModifyIORef' (cacheBytesAdded cache) (\total -> (total + cacheFileSize file, ()))
  let directory = actionDirectory (cacheRoot cache) key
      path = directory </> T.unpack (hexDigest stamp)
      entry = CacheEntry compiler files stamp ""
  exists <- doesFileExist path
  if exists
    then freshen path
    else do
      createDirectoryIfMissing True directory
      writeAtomic cache path (encodeCbor entry)
  when (settingsRemoteWrite (cacheSettings cache) && hasRemoteStore cache) $
    upload cache $ \remote -> do
      let store = remoteOperations remote
      if storePacksBlobs store
        then uploadRequest cache $ do
          blobs <- forM (entryBlobs entry) $ \file -> (,) (cacheFileDigest file) <$> readBlob file
          storePutEntry store key (packEntry entry (Map.fromList blobs))
        else do
          mapConcurrently_ (uploadRequest cache . putBlob store) files
          uploadRequest cache (storePutEntry store key (BL.toStrict (encodeCbor entry)))
  where
    readBlob file = BS.readFile (blobPath (cacheRoot cache) (cacheFileDigest file))
    putBlob store file = do
      present <- storeHasBlob store (cacheFileDigest file)
      unless present $ readBlob file >>= storePutBlob store (cacheFileDigest file) . compressBlob

-- | Run an upload in the background. 'finishBuild' waits for all of them.
-- The upload must make each request to the remote store through
-- 'uploadRequest'.
upload :: BuildCache -> (Remote -> IO ()) -> IO ()
upload cache action = do
  atomically (modifyTVar' (cacheUploads cache) (+ 1))
  void . forkIO $
    void (withRemote cache action)
      `finally` atomically (modifyTVar' (cacheUploads cache) (subtract 1))

-- | Make a request of an upload. 'maxConcurrentUploads' requests of all
-- uploads together can run at one time.
--
-- Each request waits mostly for the network, so many requests must run at
-- one time. When only a few run, the uploads of a large build fall far
-- behind it, and the build waits for them at its end.
uploadRequest :: BuildCache -> IO a -> IO a
uploadRequest cache = bracket_ (waitQSem (cacheUploadSlots cache)) (signalQSem (cacheUploadSlots cache))

-- | One file of a store package, relative to the directory of the package.
data StoreFile = StoreFile
  { storeFilePath :: !FilePath,
    storeFileDigest :: !Text,
    storeFileSize :: !Integer,
    storeFileExecutable :: !Bool
  }

-- | The directories and the files of a store package.
--
-- The files are in one blob, the archive: their bytes one after the other,
-- in the order of 'storeEntryFiles'. A store package has many small files,
-- and each request to a remote store takes a long time. With one blob for
-- each file, a fetch of a large package made thousands of requests.
data StoreEntry = StoreEntry
  { storeEntryDirectories :: ![FilePath],
    storeEntryFiles :: ![StoreFile],
    -- | The digest of the archive.
    storeEntryArchive :: !Text
  }

instance Cbor StoreFile where
  toCbor file = cborArray 4 <> toCbor (storeFilePath file) <> toCbor (storeFileDigest file) <> toCbor (storeFileSize file) <> toCbor (storeFileExecutable file)
  fromCbor = do
    expectArray 4
    StoreFile <$> fromCbor <*!> fromCbor <*!> fromCbor <*!> fromCbor

instance Cbor StoreEntry where
  toCbor entry =
    cborArray 4
      <> cborText "aihc-store-entry-2"
      <> toCbor (storeEntryDirectories entry)
      <> toCbor (storeEntryFiles entry)
      <> toCbor (storeEntryArchive entry)
  fromCbor = do
    expectArray 4
    "aihc-store-entry-2" <- getText
    StoreEntry <$> fromCbor <*!> fromCbor <*!> fromCbor

-- | Whether the remote store of the cache keeps store packages. A fetch
-- or an upload of a store package then can have an effect.
remoteStorePackages :: BuildCache -> Bool
remoteStorePackages cache =
  hasRemoteStore cache && settingsRemoteStorePackages (cacheSettings cache)

-- | Get the store package of a key from the remote store into an empty
-- directory. The result is true when the archive has its digest and the
-- size of all files. When the result is false, the directory can hold a
-- part of the files, and the caller must remove it.
--
-- The store package does not go into the local cache. The store is the
-- local copy of the store packages.
fetchStorePackage :: BuildCache -> Text -> FilePath -> IO Bool
fetchStorePackage cache key destination
  | not (remoteStorePackages cache) = pure False
  | otherwise = do
      fetched <- withRemote cache $ \remote -> do
        let store = remoteOperations remote
        bytes <- storeGetEntry store key
        case decodeCbor . BL.fromStrict =<< maybe (Left "absent") Right bytes of
          Left _ -> pure False
          Right entry
            | not (all safeRelativePath (storeEntryDirectories entry <> map storeFilePath (storeEntryFiles entry))) -> pure False
            | otherwise -> do
                let files = storeEntryFiles entry
                    size = sum (map storeFileSize files)
                content <- bracket_ (waitQSem (cacheDownloadSlots cache)) (signalQSem (cacheDownloadSlots cache)) (storeGetBlob store (storeEntryArchive entry))
                case acceptBlob size (storeEntryArchive entry) content of
                  Nothing -> pure False
                  Just archive -> do
                    forM_ (storeEntryDirectories entry) (createDirectoryIfMissing True . (destination </>))
                    writeFiles files archive
                    pure True
      pure (fromMaybe False fetched)
  where
    writeFiles [] _ = pure ()
    writeFiles (file : rest) archive = do
      let (value, after) = BS.splitAt (fromInteger (storeFileSize file)) archive
          path = destination </> storeFilePath file
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path value
      when (storeFileExecutable file) $ do
        permissions <- getPermissions path
        setPermissions path (setOwnerExecutable True permissions)
      writeFiles rest after

-- | A path in a store entry must stay in the directory of the package.
safeRelativePath :: FilePath -> Bool
safeRelativePath path =
  not (null path) && isRelative path && all (`notElem` ["..", "."]) (splitDirectories path)

-- | Put a store package in the remote store, in the background, when the
-- remote store accepts writes and keeps store packages. The archive goes
-- first and the entry goes last. Thus a build that reads the entry finds
-- its archive. A package with a symbolic link or a different special file
-- does not go into the remote store.
uploadStorePackage :: BuildCache -> Text -> FilePath -> IO ()
uploadStorePackage cache key directory =
  when (remoteStorePackages cache && settingsRemoteWrite (cacheSettings cache)) $
    upload cache $ \remote -> do
      let store = remoteOperations remote
      listed <- readStoreEntry directory
      forM_ listed $ \(directories, files, archive) -> do
        let digest = hexDigest archive
        uploadRequest cache $ do
          present <- storeHasBlob store digest
          unless present $ storePutBlob store digest (compressBlob archive)
        uploadRequest cache (storePutEntry store key (BL.toStrict (encodeCbor (StoreEntry directories files digest))))

-- | The directories and the files below a directory, in sorted order, and
-- the bytes of the files one after the other. The result is nothing when
-- the directory has a symbolic link or a file that is not a regular file.
readStoreEntry :: FilePath -> IO (Maybe ([FilePath], [StoreFile], BS.ByteString))
readStoreEntry root = do
  listed <- walk ""
  pure $ do
    items <- listed
    pure ([path | Left path <- items], [file | Right (file, _) <- items], BS.concat [bytes | Right (_, bytes) <- items])
  where
    walk relative = do
      names <- sort <$> listDirectory (root </> relative)
      fmap (fmap concat . sequence) . forM names $ \name -> do
        let path = if null relative then name else relative </> name
            absolute = root </> path
        link <- pathIsSymbolicLink absolute
        isDirectory <- doesDirectoryExist absolute
        isFile <- doesFileExist absolute
        case () of
          _
            | link -> pure Nothing
            | isDirectory -> fmap (Left path :) <$> walk path
            | isFile -> do
                bytes <- BS.readFile absolute
                runnable <- executable <$> getPermissions absolute
                pure (Just [Right (StoreFile path (hexDigest bytes) (toInteger (BS.length bytes)) runnable, bytes)])
            | otherwise -> pure Nothing

-- | A new path in the temporary directory of the cache. The file does not
-- exist.
temporaryPath :: BuildCache -> IO FilePath
temporaryPath cache = do
  (path, handle) <- openBinaryTempFile (cacheRoot cache </> "tmp") "blob"
  hClose handle
  removeFile path
  pure path

writeAtomic :: BuildCache -> FilePath -> BL.ByteString -> IO ()
writeAtomic cache path bytes = do
  (temporary, handle) <- openBinaryTempFile (cacheRoot cache </> "tmp") "entry"
  BL.hPut handle bytes
  hClose handle
  renameFile temporary path

-- | Set the modification time of a file to now, if it is more than one hour
-- older. The time is the time of last use. A newer time also keeps the
-- file from a collection that runs at the same time.
freshen :: FilePath -> IO ()
freshen path = ignoreErrors $ do
  now <- getCurrentTime
  modified <- getModificationTime path
  when (diffUTCTime now modified > 3600) (setModificationTime path now)

ignoreErrors :: IO () -> IO ()
ignoreErrors action = void (trySync action)

-- | Catch the exceptions of an action, except an asynchronous exception.
-- A cache error must not stop a build. But the task graph stops the other
-- workers with an asynchronous exception when one task fails, and a worker
-- that ignored it would wait for tasks that never complete.
trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  result <- try action
  case result of
    Left failure | Just (_ :: SomeAsyncException) <- fromException failure -> throwIO failure
    _ -> pure result

-- | Record the counts of this process, and collect the garbage when the
-- cache grew by more than a tenth of its limit or when the last collection
-- is more than one day old. The result is the hits, the misses, and the
-- second tries that got an answer from the remote store.
finishBuild :: BuildCache -> IO (Int, Int, Int)
finishBuild cache = do
  atomically (readTVar (cacheUploads cache) >>= \pending -> when (pending > 0) retry)
  remote <- modifyMVar (cacheRemote cache) $ \current -> case current of
    RemoteOpen opened -> pure (maybe RemoteNone RemoteClosed (settingsRemote (cacheSettings cache)), Just opened)
    other -> pure (other, Nothing)
  forM_ remote (ignoreErrors . remoteClose)
  hits <- readIORef (cacheHits cache)
  misses <- readIORef (cacheMisses cache)
  added <- readIORef (cacheBytesAdded cache)
  now <- getCurrentTime
  when (hits + misses > 0 || added > 0) $
    ignoreErrors $
      appendFile (cacheRoot cache </> "stats.log") (unwords [show (posixSeconds now), show hits, show misses, show added] <> "\n")
  collectIfDue (cacheRoot cache) (cacheSettings cache)
  answered <- readIORef (secondTriesAnswered (cacheSecondTries cache))
  pure (hits, misses, answered)

-- | Collect the garbage of a cache when the builds added more than a tenth
-- of its limit since the last collection, or when the last collection is
-- more than one day old. A cache without a collection gets the time of
-- now as the time of its last collection.
collectIfDue :: FilePath -> CacheSettings -> IO ()
collectIfDue root settings = ignoreErrors $ do
  now <- getCurrentTime
  lastCollection <- readLastCollection root
  case lastCollection of
    Nothing -> writeLastCollection root now
    Just time -> do
      records <- readStatistics root
      let addedSince = sum [bytes | (stamp, _, _, bytes) <- records, stamp > posixSeconds time]
      when (addedSince * 10 > settingsMaxSize settings || diffUTCTime now time > 86400) $
        void (collectGarbage root (defaultCollectOptions settings))

posixSeconds :: UTCTime -> Integer
posixSeconds = floor . utcTimeToPOSIXSeconds

lastCollectionPath :: FilePath -> FilePath
lastCollectionPath root = root </> "gc.stamp"

readLastCollection :: FilePath -> IO (Maybe UTCTime)
readLastCollection root = do
  contents <- try (readFile (lastCollectionPath root)) :: IO (Either IOException String)
  pure $ case contents of
    Right text | [(seconds, _)] <- reads text -> Just (posixSecondsToUTCTime (fromInteger seconds))
    _ -> Nothing

writeLastCollection :: FilePath -> UTCTime -> IO ()
writeLastCollection root time = do
  let path = lastCollectionPath root
  writeFile (path <.> "tmp") (show (posixSeconds time))
  renameFile (path <.> "tmp") path

-- | The records of the statistics file: the time, the hits, the misses,
-- and the bytes added by one build.
readStatistics :: FilePath -> IO [(Integer, Int, Int, Integer)]
readStatistics root = do
  contents <- try (readFile (root </> "stats.log")) :: IO (Either IOException String)
  case contents of
    Left _ -> pure []
    Right text -> do
      _ <- evaluate (length text)
      pure (mapMaybe record (lines text))
  where
    record line = case words line of
      [time, hits, misses, bytes] | all (all isDigit) [time, hits, misses, bytes] -> Just (read time, read hits, read misses, read bytes)
      _ -> Nothing

-- | What a collection does.
data CollectOptions = CollectOptions
  { collectMaxSize :: !Integer,
    -- | The grace period, in seconds.
    collectGracePeriod :: !Integer,
    -- | Keep only the entries of this many compilers, the most recently used
    -- first.
    collectKeepCompilers :: !(Maybe Int),
    collectDryRun :: !Bool
  }
  deriving (Eq, Show)

defaultCollectOptions :: CacheSettings -> CollectOptions
defaultCollectOptions settings =
  CollectOptions
    { collectMaxSize = settingsMaxSize settings,
      collectGracePeriod = settingsGracePeriod settings,
      collectKeepCompilers = Nothing,
      collectDryRun = False
    }

-- | What a collection found and removed.
data CollectReport = CollectReport
  { reportSkipped :: !Bool,
    reportRoots :: !Int,
    reportRemovedRoots :: !Int,
    reportKeptEntries :: !Int,
    reportRemovedEntries :: !Int,
    reportKeptBlobs :: !Int,
    reportKeptBytes :: !Integer,
    reportRemovedBlobs :: !Int,
    reportRemovedBytes :: !Integer
  }
  deriving (Eq, Show)

-- | One entry as the collector sees it.
data EntryInfo = EntryInfo
  { infoPath :: !FilePath,
    infoName :: !Text,
    infoTime :: !UTCTime,
    infoCompiler :: !Text,
    infoBlobs :: ![(Text, Integer)]
  }

-- | Collect the garbage of a cache.
--
-- 1. Keep all entries that a build root names.
-- 2. Add the other entries, the most recently used first, until the cache
--    is at its size limit.
-- 3. Keep each blob that a kept entry names.
-- 4. Remove the other entries and blobs that are older than the grace
--    period.
--
-- The collector holds @gc.lock@. When a different process holds it, the
-- collector does nothing.
collectGarbage :: FilePath -> CollectOptions -> IO CollectReport
collectGarbage root options = do
  createDirectoryIfMissing True root
  bracket (openFile (root </> "gc.lock") ReadWriteMode) hClose $ \handle -> do
    locked <- HandleLock.hTryLock handle HandleLock.ExclusiveLock
    if not locked
      then pure emptyReport {reportSkipped = True}
      else do
        report <- collectLocked root options
        unless (collectDryRun options) $ getCurrentTime >>= writeLastCollection root
        HandleLock.hUnlock handle
        pure report
  where
    emptyReport = CollectReport False 0 0 0 0 0 0 0 0

collectLocked :: FilePath -> CollectOptions -> IO CollectReport
collectLocked root options = do
  now <- getCurrentTime
  let graceLimit = addUTCTime (fromInteger (negate (collectGracePeriod options))) now
      remove path = unless (collectDryRun options) (ignoreErrors (removeFile path))
  -- The stamps of the build roots.
  rootFiles <- listFiles (root </> "roots")
  rootStates <- forM rootFiles $ \path -> do
    target <- try (TIO.readFile path) :: IO (Either IOException Text)
    case target of
      Right buildRoot -> do
        exists <- doesDirectoryExist (T.unpack buildRoot)
        if exists then pure (Right (T.unpack buildRoot)) else pure (Left path)
      Left _ -> pure (Left path)
  let liveRoots = [buildRoot | Right buildRoot <- rootStates]
      deadRoots = [path | Left path <- rootStates]
  mapM_ remove deadRoots
  rootStamps <- Set.fromList . concat <$> mapM stampDigests liveRoots
  -- The entries.
  entryPaths <- listFilesBelow 2 (root </> "actions")
  entries <- fmap catMaybes . forM entryPaths $ \path -> do
    bytes <- try (BL.readFile path) :: IO (Either IOException BL.ByteString)
    time <- try (getModificationTime path) :: IO (Either IOException UTCTime)
    case (decodeCbor =<< either (Left . show) Right bytes, time) of
      (Right entry, Right modified) ->
        pure (Just (EntryInfo path (T.pack (takeFileName path)) modified (entryCompiler entry) [(cacheFileDigest file, cacheFileSize file) | file <- entryFiles entry]))
      _ -> do
        remove path
        pure Nothing
  -- The compilers to keep.
  let compilerTimes = Map.fromListWith max [(infoCompiler info, infoTime info) | info <- entries]
      keptCompilers = case collectKeepCompilers options of
        Nothing -> Map.keysSet compilerTimes
        Just count -> Set.fromList (map fst (take count (sortOn (Down . snd) (Map.toList compilerTimes))))
      allowed info = infoCompiler info `Set.member` keptCompilers
      (rooted, others) = foldr (\info (inRoots, rest) -> if infoName info `Set.member` rootStamps then (info : inRoots, rest) else (inRoots, info : rest)) ([], []) entries
      choose (kept, blobs, size) info =
        let new = [(digest, bytes) | (digest, bytes) <- infoBlobs info, not (digest `Set.member` blobs)]
            size' = size + sum (map snd new)
         in if size' <= collectMaxSize options
              then (info : kept, foldr (Set.insert . fst) blobs new, size')
              else (kept, blobs, size)
      keepAll (kept, blobs, size) info =
        let new = [(digest, bytes) | (digest, bytes) <- infoBlobs info, not (digest `Set.member` blobs)]
         in (info : kept, foldr (Set.insert . fst) blobs new, size + sum (map snd new))
      afterRoots = foldl keepAll ([], Set.empty, 0) (filter allowed rooted)
      (keptEntries, keptBlobs, keptBytes) = foldl choose afterRoots (sortOn (Down . infoTime) (filter allowed others))
      keptPaths = Set.fromList (map infoPath keptEntries)
      removedEntries = [info | info <- entries, not (infoPath info `Set.member` keptPaths), infoTime info < graceLimit]
  mapM_ (remove . infoPath) removedEntries
  -- The blobs.
  blobPaths <- listFilesBelow 1 (root </> "blobs")
  removedBlobs <- fmap catMaybes . forM blobPaths $ \path ->
    if T.pack (takeFileName path) `Set.member` keptBlobs
      then pure Nothing
      else do
        info <- try ((,) <$> getModificationTime path <*> getFileSize path) :: IO (Either IOException (UTCTime, Integer))
        case info of
          Right (modified, size) | modified < graceLimit -> do
            remove path
            pure (Just size)
          _ -> pure Nothing
  -- The temporary files of builds that stopped.
  temporaryFiles <- listFiles (root </> "tmp")
  forM_ temporaryFiles $ \path -> do
    modified <- try (getModificationTime path) :: IO (Either IOException UTCTime)
    case modified of
      Right time | time < graceLimit -> remove path
      _ -> pure ()
  unless (collectDryRun options) (removeEmptyDirectories (root </> "actions"))
  pure
    CollectReport
      { reportSkipped = False,
        reportRoots = length liveRoots,
        reportRemovedRoots = length deadRoots,
        reportKeptEntries = length keptEntries,
        reportRemovedEntries = length removedEntries,
        reportKeptBlobs = Set.size keptBlobs,
        reportKeptBytes = keptBytes,
        reportRemovedBlobs = length removedBlobs,
        reportRemovedBytes = sum removedBlobs
      }

-- | The digests of the stamp files under a build root. The name of an entry
-- is the digest of its stamp file, so these digests name the entries that
-- the build root uses.
stampDigests :: FilePath -> IO [Text]
stampDigests buildRoot = do
  paths <- stampFilesBelow buildRoot
  fmap catMaybes . forM paths $ \path -> do
    bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
    pure (either (const Nothing) (Just . hexDigest) bytes)

-- | The unit stamps and the resolve stamps under a directory: the files
-- named @*.unit.cbor@ and @*.resolve.cbor@ in a @.units@ directory.
stampFilesBelow :: FilePath -> IO [FilePath]
stampFilesBelow directory = do
  names <- either (const []) id <$> (try (listDirectory directory) :: IO (Either IOException [FilePath]))
  fmap concat . forM names $ \name -> do
    let path = directory </> name
    isDirectory <- doesDirectoryExist path
    if isDirectory
      then
        if name == ".units"
          then do
            stamps <- either (const []) id <$> (try (listDirectory path) :: IO (Either IOException [FilePath]))
            pure [path </> stamp | stamp <- stamps, ".unit.cbor" `isSuffixOf` stamp || ".resolve.cbor" `isSuffixOf` stamp]
          else stampFilesBelow path
      else pure []

-- | The files of a directory.
listFiles :: FilePath -> IO [FilePath]
listFiles directory = do
  names <- either (const []) id <$> (try (listDirectory directory) :: IO (Either IOException [FilePath]))
  filterM doesFileExist (map (directory </>) names)

-- | The files at a depth below a directory: depth 1 is the files of its
-- subdirectories.
listFilesBelow :: Int -> FilePath -> IO [FilePath]
listFilesBelow depth directory
  | depth <= 0 = listFiles directory
  | otherwise = do
      names <- either (const []) id <$> (try (listDirectory directory) :: IO (Either IOException [FilePath]))
      subdirectories <- filterM doesDirectoryExist (map (directory </>) names)
      concat <$> mapM (listFilesBelow (depth - 1)) subdirectories

-- | Remove the empty directories below a directory, but not the directory.
removeEmptyDirectories :: FilePath -> IO ()
removeEmptyDirectories directory = do
  names <- either (const []) id <$> (try (listDirectory directory) :: IO (Either IOException [FilePath]))
  forM_ names $ \name -> do
    let path = directory </> name
    isDirectory <- doesDirectoryExist path
    when isDirectory $ do
      removeEmptyDirectories path
      remaining <- either (const ["?"]) id <$> (try (listDirectory path) :: IO (Either IOException [FilePath]))
      when (null remaining) (ignoreErrors (removeDirectory path))

-- | The size and the use of a cache.
data CacheStatistics = CacheStatistics
  { statisticsRoot :: !FilePath,
    statisticsBlobs :: !Int,
    statisticsBytes :: !Integer,
    statisticsEntries :: !Int,
    statisticsRoots :: ![(FilePath, Bool)],
    statisticsBuilds :: !Int,
    statisticsHits :: !Int,
    statisticsMisses :: !Int,
    statisticsLastCollection :: !(Maybe UTCTime)
  }
  deriving (Eq, Show)

cacheStatistics :: FilePath -> IO CacheStatistics
cacheStatistics root = do
  blobs <- listFilesBelow 1 (root </> "blobs")
  sizes <- forM blobs $ \path -> either (const 0) id <$> (try (getFileSize path) :: IO (Either IOException Integer))
  entries <- listFilesBelow 2 (root </> "actions")
  rootFiles <- listFiles (root </> "roots")
  roots <- forM rootFiles $ \path -> do
    target <- try (TIO.readFile path) :: IO (Either IOException Text)
    case target of
      Right buildRoot -> (,) (T.unpack buildRoot) <$> doesDirectoryExist (T.unpack buildRoot)
      Left _ -> pure (path, False)
  records <- readStatistics root
  lastCollection <- readLastCollection root
  pure
    CacheStatistics
      { statisticsRoot = root,
        statisticsBlobs = length blobs,
        statisticsBytes = sum sizes,
        statisticsEntries = length entries,
        statisticsRoots = sortOn fst roots,
        statisticsBuilds = length records,
        statisticsHits = sum [hits | (_, hits, _, _) <- records],
        statisticsMisses = sum [misses | (_, _, misses, _) <- records],
        statisticsLastCollection = lastCollection
      }

-- | Read a size such as @10GiB@, @500MB@, or @1024@ (bytes).
parseSize :: String -> Either String Integer
parseSize text =
  case span isDigit (filter (not . isSpace) text) of
    ("", _) -> Left ("not a size: " <> text)
    (digits, unit) -> case lookup (map toLower unit) units of
      Just factor -> Right (read digits * factor)
      Nothing -> Left ("unknown size unit in " <> text <> ": use B, KiB, MiB, GiB, TiB, KB, MB, GB, or TB")
  where
    units =
      [ ("", 1),
        ("b", 1),
        ("k", 1024),
        ("kib", 1024),
        ("m", 1024 ^ (2 :: Int)),
        ("mib", 1024 ^ (2 :: Int)),
        ("g", 1024 ^ (3 :: Int)),
        ("gib", 1024 ^ (3 :: Int)),
        ("t", 1024 ^ (4 :: Int)),
        ("tib", 1024 ^ (4 :: Int)),
        ("kb", 1000),
        ("mb", 1000 ^ (2 :: Int)),
        ("gb", 1000 ^ (3 :: Int)),
        ("tb", 1000 ^ (4 :: Int))
      ]

-- | Read a duration such as @1h@, @30m@, @2d@, or @90s@, in seconds.
parseDuration :: String -> Either String Integer
parseDuration text =
  case span isDigit (filter (not . isSpace) text) of
    ("", _) -> Left ("not a duration: " <> text)
    (digits, unit) -> case lookup (map toLower unit) [("", 1), ("s", 1), ("m", 60), ("h", 3600), ("d", 86400)] of
      Just factor -> Right (read digits * factor)
      Nothing -> Left ("unknown duration unit in " <> text <> ": use s, m, h, or d")

-- | Show a size in the largest binary unit that gives a number of 1 or more.
renderSize :: Integer -> String
renderSize bytes =
  case [(name, factor) | (name, factor) <- [("TiB", 1024 ^ (4 :: Int)), ("GiB", 1024 ^ (3 :: Int)), ("MiB", 1024 ^ (2 :: Int)), ("KiB", 1024)], bytes >= factor] of
    (name, factor) : _ -> showTenths (fromInteger bytes / fromInteger factor :: Double) <> " " <> name
    [] -> show bytes <> " B"
  where
    showTenths value = let tenths = round (value * 10) :: Integer in show (tenths `div` 10) <> "." <> show (tenths `mod` 10)
