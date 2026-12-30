{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The Hackage package index, read one package at a time.
--
-- Hackage serves the whole index as a tarball, and reading that tarball is
-- how aihc used to answer every question about a package. The tarball is a
-- 140 megabyte download and a gigabyte on disk, which is a large price for
-- the few hundred cabal files that one plan reads.
--
-- This module asks Hackage for one package at a time instead. The questions
-- go to the mirror at 'defaultHackageUrl', which serves the Hackage answers
-- from a copy of the index. The environment variable @AIHC_HACKAGE_URL@
-- sets a different base URL. Two endpoints answer every question the
-- planner has:
--
--   * @\/package\/NAME.json@ gives every version of a package and whether
--     the maintainer deprecates it. The body is a few hundred bytes.
--   * @\/package\/NAME-VERSION\/NAME.cabal@ gives the newest revision of
--     one cabal file, and @\/package\/NAME-VERSION\/revision\/N.cabal@
--     gives revision @N@ of it.
--
-- Each answer is kept in the query directory of the 'HackageCache' of the
-- options, for example @~\/.cache\/aihc\/hackage-query@. A cabal file
-- at a numbered revision never changes, so it is cached for good. A version
-- list and the newest revision of a cabal file do change, so they are
-- refetched once they reach 'queryMaxAge'.
--
-- The cache file name is 'caseDistinctComponent' of the package name.
-- Hackage has packages whose names differ only by case, such as @hset@
-- and @HSet@. A file system that ignores case would then keep one answer
-- for both packages.
--
-- The cost of this is round trips: a cold plan of forty packages makes a
-- few hundred small requests, where the tarball made one large one. A plan
-- that a lock file pins reads only cached files and makes none. To make
-- the round trips cheaper, the planner asks some questions from more than
-- one thread at a time. A question that is already in flight is not asked
-- again: the second asker waits for the answer of the first.
module Aihc.Hackage.Query
  ( HackageQueries,
    QueryOptions (..),
    defaultQueryOptions,
    newHackageQueries,
    queryShowMessage,
    queriesCache,
    queryClient,
    QueryVersion (..),
    queryPackageVersions,
    queryCabalFile,

    -- * The endpoints
    defaultHackageUrl,
    hackageUrlVariable,
    getHackageUrl,
    hackageVersionsUrl,
    hackageCabalUrl,

    -- * The pieces of an answer
    parseVersionsJson,
    cabalFileRevision,
    caseDistinctComponent,
  )
where

import Aihc.Hackage.Cache (HackageCache (..))
import Aihc.Hackage.Package (Version, parseVersionString, showVersion)
import Aihc.Http (HttpClient, httpGet, newHttpClient)
import Aihc.Json.Decode qualified as Decode
import Aihc.Json.Parse qualified as Json
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, withMVar)
import Control.Exception (SomeAsyncException (..), SomeException, displayException, fromException, mask, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAsciiUpper, isDigit, isSpace, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text qualified as T
import Data.Time.Clock (NominalDiffTime, diffUTCTime, getCurrentTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, getModificationTime, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)

-- | The base URL of the package metadata when 'hackageUrlVariable' is not
-- set. The mirror keeps a copy of the Hackage index that an hourly job
-- updates. When the copy is more than three hours old, the mirror asks
-- Hackage itself. The mirror does not serve source archives, so
-- "Aihc.Hackage.Download" still gets them from Hackage.
defaultHackageUrl :: String
defaultHackageUrl = "https://hackage.aihc.app/hackage"

-- | The environment variable that sets the base URL of the package
-- metadata, for example @https://hackage.haskell.org@.
hackageUrlVariable :: String
hackageUrlVariable = "AIHC_HACKAGE_URL"

-- | The base URL of the package metadata, without a trailing slash. An
-- empty value of 'hackageUrlVariable' counts as no value.
getHackageUrl :: IO String
getHackageUrl = do
  configured <- lookupEnv hackageUrlVariable
  pure $ case dropWhileEnd (== '/') <$> configured of
    Just url | not (null url) -> url
    _ -> defaultHackageUrl

-- | Where one package's versions are listed, under a base URL.
hackageVersionsUrl :: String -> String -> String
hackageVersionsUrl base name = base <> "/package/" <> name <> ".json"

-- | Where one cabal file is served, under a base URL, at a numbered
-- revision or at the newest one.
hackageCabalUrl :: String -> String -> Version -> Maybe Int -> String
hackageCabalUrl base name version revision =
  base
    <> "/package/"
    <> name
    <> "-"
    <> showVersion version
    <> case revision of
      Nothing -> "/" <> name <> ".cabal"
      Just wanted -> "/revision/" <> show wanted <> ".cabal"

-- | How the queries may be made.
data QueryOptions = QueryOptions
  { -- | The cache that holds the answers.
    queryCache :: !HackageCache,
    -- | Reask for an answer that can change once the cached copy is older
    -- than this.
    queryMaxAge :: !NominalDiffTime,
    -- | Allow asking Hackage. A cached answer is still read when this is
    -- off.
    queryAllowNetwork :: !Bool,
    queryVerbose :: !Bool,
    -- | Show a progress message or a warning. A caller with a live
    -- progress display gives a function that writes above it.
    queryMessage :: String -> IO ()
  }

-- | Keep the answers in the cache. Reask for a day-old answer, over the
-- network, with progress on stderr.
defaultQueryOptions :: HackageCache -> QueryOptions
defaultQueryOptions cache =
  QueryOptions
    { queryCache = cache,
      queryMaxAge = 24 * 60 * 60,
      queryAllowNetwork = True,
      queryVerbose = True,
      queryMessage = hPutStrLn stderr
    }

-- | A handle on the queries, holding the answers this process has already.
--
-- A plan asks for the same version list once per package and the same cabal
-- file once per candidate it tries, so the answers are kept for the rest of
-- the process and the disk is read once. More than one thread can use the
-- handle at the same time.
data HackageQueries = HackageQueries
  { queryOptions :: !QueryOptions,
    -- | The client of the metadata requests and of the downloads.
    queryClient :: !HttpClient,
    -- | The base URL of the metadata requests, from 'getHackageUrl'.
    queryBaseUrl :: !String,
    queryVersionMemo :: !(Memo String (Maybe [QueryVersion])),
    queryCabalMemo :: !(Memo (String, Version, Maybe Int) (Either String (Int, BS.ByteString)))
  }

-- | The answers of this process. An empty variable is an answer that one
-- thread is getting now.
type Memo k v = IORef (Map k (MVar (Either SomeException v)))

-- | Show a message the way the handle shows its own: one message at a
-- time, whatever the thread.
queryShowMessage :: HackageQueries -> String -> IO ()
queryShowMessage = queryMessage . queryOptions

-- | The cache that the handle keeps its answers in.
queriesCache :: HackageQueries -> HackageCache
queriesCache = queryCache . queryOptions

-- | One version of a package as Hackage lists it.
data QueryVersion = QueryVersion
  { queryVersionVersion :: !Version,
    -- | The maintainer's @preferred-versions@ exclude this version.
    queryVersionDeprecated :: !Bool
  }
  deriving (Eq, Show)

-- | Create a handle that asks Hackage as questions arrive.
--
-- Threads that ask at the same time show their messages one at a time.
-- Otherwise the characters of two messages can mix on stderr. A thread
-- that gets an asynchronous exception shows its message fully first.
-- Thus the caller that stops the thread never sees a part of a message.
newHackageQueries :: QueryOptions -> IO HackageQueries
newHackageQueries opts = do
  lock <- newMVar ()
  let message text = withMVar lock (\() -> uninterruptibleMask_ (queryMessage opts text))
  HackageQueries opts {queryMessage = message} <$> newHttpClient <*> getHackageUrl <*> newIORef Map.empty <*> newIORef Map.empty

-- | A cache name that stays distinct when the file system ignores case.
--
-- An uppercase letter is stored as an underscore and the lower letter.
-- An underscore is stored as two underscores. A lower-case name is
-- stored unchanged, so an existing cache file keeps its name.
caseDistinctComponent :: String -> String
caseDistinctComponent = concatMap one
  where
    one '_' = "__"
    one c
      | isAsciiUpper c = '_' : [toLower c]
      | otherwise = [c]

-- | The versions of a package, newest first, or 'Nothing' for a package
-- Hackage does not have.
queryPackageVersions :: HackageQueries -> String -> IO (Maybe [QueryVersion])
queryPackageVersions queries name =
  shared (queryVersionMemo queries) name $ do
    let cacheDir = hackageQueryDir (queriesCache queries)
        path = cacheDir </> "versions" </> (caseDistinctComponent name <> ".json")
    body <- fetchCached queries path (hackageVersionsUrl (queryBaseUrl queries) name) ("the versions of " <> name) Mutable
    case body of
      NotFound -> pure Nothing
      Fetched contents ->
        case parseVersionsJson contents of
          Left problem -> ioError (userError ("Hackage listed the versions of " <> name <> " in a shape aihc does not read: " <> problem))
          Right versions -> pure (Just versions)

-- | The cabal file of one version at one revision, or at the newest
-- revision when none is given, with the revision that was read.
queryCabalFile :: HackageQueries -> String -> Version -> Maybe Int -> IO (Either String (Int, BS.ByteString))
queryCabalFile queries name version wantedRevision =
  shared (queryCabalMemo queries) (name, version, wantedRevision) $ do
    let cacheDir = hackageQueryDir (queriesCache queries)
        path = cacheDir </> "cabal" </> cabalFileName name version wantedRevision
        -- A numbered revision of a cabal file never changes, so it is
        -- cached for good. The newest revision changes when the
        -- maintainer revises the release.
        freshness = maybe Mutable (const Immutable) wantedRevision
    body <- fetchCached queries path (hackageCabalUrl (queryBaseUrl queries) name version wantedRevision) description freshness
    case body of
      NotFound -> pure (Left missing)
      Fetched contents -> do
        -- A file asked for by number is at that number, whatever it
        -- holds: the endpoint names the revision it serves. Only the
        -- newest revision has to be read out of the file.
        let revision = fromMaybe (cabalFileRevision contents) wantedRevision
        -- The newest revision turned out to be this numbered one, so the
        -- answer is kept under that number too. A later ask for it, to
        -- replay a lock file say, is then free.
        case wantedRevision of
          Just _ -> pure ()
          Nothing -> do
            let numbered = cacheDir </> "cabal" </> cabalFileName name version (Just revision)
            exists <- doesFileExist numbered
            unless exists (writeFileAtomically numbered contents)
            remember (queryCabalMemo queries) (name, version, Just revision) (Right (revision, contents))
        pure (Right (revision, contents))
  where
    release = name <> "-" <> showVersion version
    description =
      "the cabal file of " <> release <> case wantedRevision of
        Nothing -> ""
        Just wanted -> " at revision " <> show wanted
    missing = case wantedRevision of
      Nothing -> "Hackage has no " <> release
      Just wanted -> "Hackage has no revision " <> show wanted <> " of " <> release

-- | Where one cabal file is cached. A numbered revision is named by its
-- number; the newest revision has no number until it is read, so it is
-- cached under its own name.
cabalFileName :: String -> Version -> Maybe Int -> FilePath
cabalFileName name version revision =
  caseDistinctComponent name
    <> "-"
    <> showVersion version
    <> case revision of
      Nothing -> "-latest.cabal"
      Just wanted -> "-r" <> show wanted <> ".cabal"

-- | Keep an answer that is known now, unless the memo has one.
remember :: (Ord k) => Memo k v -> k -> v -> IO ()
remember ref key value = do
  known <- newMVar (Right value)
  atomicModifyIORef' ref (\memo -> (Map.insertWith (\_ old -> old) key known memo, ()))

-- | The answer of the memo, or get it once and keep it. When a different
-- thread gets the answer now, wait for that thread. A failure goes to each
-- thread that waits for it, but it is not kept: a later question asks
-- again, as it did before the first one.
shared :: (Ord k) => Memo k v -> k -> IO v -> IO v
shared ref key action = do
  -- Most questions have an answer already. A read of the memo is much less
  -- work than a write, because all threads share the memo.
  known <- Map.lookup key <$> readIORef ref
  case known of
    Just answer -> readMVar answer >>= either throwIO pure
    Nothing -> do
      fresh <- newEmptyMVar
      existing <-
        atomicModifyIORef' ref $ \memo ->
          case Map.lookup key memo of
            Just answer -> (memo, Just answer)
            Nothing -> (Map.insert key fresh memo, Nothing)
      maybe (fill fresh) (\answer -> readMVar answer >>= either throwIO pure) existing
  where
    fill fresh = do
      -- The variable is filled on each path, also when the thread gets an
      -- asynchronous exception. Otherwise a waiting thread waits forever.
      result <- mask $ \restore -> do
        result <- try (restore action)
        case result of
          Right _ -> pure ()
          Left _ -> atomicModifyIORef' ref (\memo -> (Map.delete key memo, ()))
        putMVar fresh result
        pure result
      either throwIO pure result

-- | Whether a cached answer may be used without asking again.
data Freshness
  = -- | The answer can change, so a cached copy expires.
    Mutable
  | -- | The answer never changes, so a cached copy is kept for good.
    Immutable

-- | What an answer turned out to be.
data Answer
  = Fetched !BS.ByteString
  | -- | Hackage does not have it. This is an answer, not a failure.
    NotFound

-- | Answer from the cache, or ask Hackage and cache what it says.
--
-- A failed request falls back to a stale cached copy, so a broken network
-- degrades a plan to yesterday's answers rather than failing it.
--
-- An answer that Hackage does not have the item is cached too, as an empty
-- marker file beside the path. Hackage can get the item later, so the
-- marker expires as a mutable answer does. Without the marker, a plan asks
-- for the same missing item on each run, and a plan without the network
-- fails. A solver asks for a missing package when a cabal file depends on
-- it only to forbid a combination of flags.
fetchCached :: HackageQueries -> FilePath -> String -> String -> Freshness -> IO Answer
fetchCached queries path url description freshness = do
  usable <- cachedIsUsable opts path freshness
  missingUsable <- cachedIsUsable opts missingPath Mutable
  if
    | usable -> Fetched <$> BS.readFile path
    | missingUsable -> pure NotFound
    | not (queryAllowNetwork opts) -> do
        cached <- cachedAnswer
        case cached of
          Just answer -> pure answer
          Nothing -> ioError (userError ("Hackage is not cached for " <> description <> " and the network is disabled"))
    | otherwise -> do
        when (queryVerbose opts) $
          queryMessage opts ("Asking Hackage for " <> description <> "...")
        fetched <- try (httpGet (queryClient queries) url)
        case fetched of
          Right (Right body) -> do
            let contents = LBS.toStrict body
            createDirectoryIfMissing True (takeDirectory path)
            writeFileAtomically path contents
            removeIfPresent missingPath
            pure (Fetched contents)
          Right (Left failure)
            | isNotFound failure -> do
                createDirectoryIfMissing True (takeDirectory path)
                writeFileAtomically missingPath BS.empty
                removeIfPresent path
                pure NotFound
            | otherwise -> fallback failure
          Left (err :: SomeException)
            -- An asynchronous exception stops this thread. It is not a
            -- failure of the request, thus it gives no warning and no
            -- cached answer.
            | Just (SomeAsyncException _) <- fromException err -> throwIO err
            | otherwise -> fallback (displayException err)
  where
    opts = queryOptions queries
    missingPath = path <> ".not-found"
    -- The cached answer of any age. A file and a marker are not both
    -- present, because each write removes the other.
    cachedAnswer = do
      cached <- doesFileExist path
      missing <- doesFileExist missingPath
      if
        | cached -> Just . Fetched <$> BS.readFile path
        | missing -> pure (Just NotFound)
        | otherwise -> pure Nothing
    fallback failure = do
      cached <- cachedAnswer
      case cached of
        Just answer -> do
          queryMessage opts ("Warning: could not ask Hackage for " <> description <> ", using the cached answer: " <> failure)
          pure answer
        Nothing -> ioError (userError ("Failed to ask Hackage for " <> description <> ": " <> failure))

-- | Remove a file if it exists.
removeIfPresent :: FilePath -> IO ()
removeIfPresent path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | A cached file is present and, when the answer can change, young
-- enough.
cachedIsUsable :: QueryOptions -> FilePath -> Freshness -> IO Bool
cachedIsUsable opts path freshness = do
  exists <- doesFileExist path
  if not exists
    then pure False
    else case freshness of
      Immutable -> pure True
      Mutable -> do
        modified <- getModificationTime path
        now <- getCurrentTime
        pure (diffUTCTime now modified <= queryMaxAge opts)

-- | Both HTTP backends of 'Aihc.Http' report a status this way.
isNotFound :: String -> Bool
isNotFound failure = "HTTP 404 " `isPrefixOf` failure

-- | Write through a temporary file in the same directory, so an
-- interrupted write leaves no half-written answer behind. The name is
-- unique, because two solves can cache the same answer at the same time and
-- must not rename each other's unfinished file into place.
writeFileAtomically :: FilePath -> BS.ByteString -> IO ()
writeFileAtomically path contents = do
  (temporary, handle) <- openBinaryTempFile (takeDirectory path) (takeFileName path <> ".tmp")
  BS.hPut handle contents
  hClose handle
  renameFile temporary path

-- | Read what @\/package\/NAME.json@ says: an object of one field per
-- version, whose value is @normal@, @deprecated@ or @unpreferred@. Only
-- @deprecated@ marks a version as deprecated. An @unpreferred@ version
-- stays usable. The versions come back
-- newest first, as the planner tries them in that order.
parseVersionsJson :: BS.ByteString -> Either String [QueryVersion]
parseVersionsJson contents = do
  parsed <- either (Left . T.unpack . Json.renderParseError) Right (Json.parseJson contents)
  listed <- either (Left . T.unpack . Decode.renderDecodeError) Right (Decode.decodeValue (Decode.members Decode.text) parsed)
  versions <- traverse one [(T.unpack versionText, status) | (versionText, status) <- listed]
  pure (sortOn (Down . queryVersionVersion) versions)
  where
    one (versionText, status) =
      case parseVersionString versionText of
        Nothing -> Left ("could not read the version " <> show versionText)
        Just version -> Right (QueryVersion version (status == T.pack "deprecated"))

-- | The revision a cabal file is at. A revised file carries the field
-- @x-revision@; the first upload of a release carries no such field and is
-- revision zero.
cabalFileRevision :: BS.ByteString -> Int
cabalFileRevision contents =
  case [value | line <- BSC.lines contents, Just value <- [revisionField line]] of
    value : _ -> value
    [] -> 0
  where
    revisionField line = do
      let (field, rest) = BSC.break (== ':') line
      if BSC.map toLower (BSC.dropWhile isSpace field) /= BSC.pack "x-revision"
        then Nothing
        else do
          let value = BSC.dropWhile isSpace (BSC.drop 1 rest)
          (number, remaining) <- BSC.readInt (BSC.takeWhile isDigit value)
          if BS.null remaining then Just number else Nothing
