{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Hackage.Cache (HackageCache (..), hackageCacheUnder)
import Aihc.Hackage.Download (unpackRelease)
import Aihc.Hackage.Package (Version, parseVersionString, showVersion)
import Aihc.Hackage.Query
  ( QueryOptions (..),
    QueryVersion (..),
    cabalFileRevision,
    caseDistinctComponent,
    defaultHackageUrl,
    defaultQueryOptions,
    getHackageUrl,
    hackageCabalUrl,
    hackageUrlVariable,
    hackageVersionsUrl,
    newHackageQueries,
    parseVersionsJson,
    queryCabalFile,
    queryPackageVersions,
  )
import Aihc.Http (failureCanPass, failureReason, limitConnectTime)
import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Exception (IOException, SomeException, bracket, toException, try)
import Control.Monad (filterM, forM, forM_, void)
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.Char (toLower)
import Data.List (isInfixOf)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (ioe_type))
import Hedgehog (Property, property, success)
import Network.Connection (HostCannotConnect (..))
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Proxy (..), Request (..), defaultManagerSettings, httpNoBody, managerSetProxy, newManager, parseRequest, proxyFromRequest)
import Network.HTTP.Client.Internal (ManagerSettings (..))
import Network.TLS (TLSError (Error_EOF, Error_Misc), TLSException (HandshakeFailed))
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main =
  defaultMain . testGroup "aihc-hackage-fetch" $
    [ testCase "reads the versions Hackage lists for a package" test_readsVersionsJson,
      testCase "reads the revision a cabal file is at" test_readsCabalFileRevision,
      testCase "answers from the cache without the network" test_answersFromCache,
      testCase "keeps version lists of names that differ only by case" test_caseDistinctVersionCache,
      testCase "gives the reason of a failed request without its headers" test_failureReason,
      testCase "stops a connection that takes too long" test_limitConnectTime,
      testCase "unpacks one release in eight threads at the same time" test_unpacksAtTheSameTime,
      -- One case, because both parts change the same environment variable
      -- and tasty runs cases in parallel.
      testCase "asks the aihc mirror by default and the base URL that AIHC_HACKAGE_URL sets" $ do
        test_defaultHackageUrl
        test_overrideHackageUrl,
      testProperty "Hedgehog options" prop_dummy
    ]

-- The build cache shows the reason in a warning. The request can have a
-- credential in a header, in the URL, or in the query string. Also the
-- reason itself can have a header.
test_failureReason :: Assertion
test_failureReason = do
  plain <- parseRequest "https://user:secret@example.com/path?token=secret"
  let request = plain {requestHeaders = ("x-amz-security-token", "secret") : requestHeaders plain}
      check expected content = assertEqual expected expected (failureReason (toException (HttpExceptionRequest request content)))
  check "ConnectionTimeout" ConnectionTimeout
  check "ConnectionFailure: user error (refused)" (ConnectionFailure (toException (userError "refused")))
  check "InternalException: NoResponseDataReceived" (InternalException (toException (HttpExceptionRequest request NoResponseDataReceived)))
  check "InvalidRequestHeader" (InvalidRequestHeader "x-amz-security-token: secret")
  -- A second try after a timeout can wait for the full time again.
  let canPass content = failureCanPass (toException (HttpExceptionRequest request content))
      refused = userError "refused"
      timedOut = refused {ioe_type = TimeExpired}
  assertEqual
    "faults that a second try can correct"
    [True, True, True, True, True]
    ( map
        canPass
        [ ConnectionClosed,
          NoResponseDataReceived,
          ConnectionFailure (toException refused),
          InternalException (toException (HostCannotConnect "example.com" [refused])),
          InternalException (toException (HandshakeFailed Error_EOF))
        ]
    )
  assertEqual
    "timeouts and other faults"
    [False, False, False, False, False]
    ( map
        canPass
        [ ConnectionTimeout,
          ResponseTimeout,
          ConnectionFailure (toException timedOut),
          InternalException (toException (HostCannotConnect "example.com" [refused, timedOut])),
          InternalException (toException (HandshakeFailed (Error_Misc "<<timeout>>")))
        ]
    )
  assertEqual "invalid URL" "invalid URL: no host" (failureReason (toException (InvalidUrlException "https://user:secret@" "no host")))

-- A server that does not answer must not stop a build for the response
-- timeout. Each of the three functions that make a connection must have the
-- limit. Without the limit, a function here fails with a different reason.
-- No connection is made, and the proxy of the environment has no effect.
test_limitConnectTime :: Assertion
test_limitConnectTime = do
  let slow = threadDelay 2000000 >> ioError (userError "no limit")
      settings =
        defaultManagerSettings
          { managerRawConnection = pure (\_ _ _ -> slow),
            managerTlsConnection = pure (\_ _ _ -> slow),
            managerTlsProxyConnection = pure (\_ _ _ _ _ _ -> slow)
          }
      check url useProxy expected = do
        manager <- newManager (managerSetProxy proxyFromRequest (limitConnectTime 1000 settings))
        request <- parseRequest url
        result <- try (httpNoBody request {proxy = useProxy} manager)
        assertEqual url (Left ("ConnectionFailure: timeout (no connection to " <> expected <> " in the permitted time)", False)) (either (\failure -> Left (failureReason failure, failureCanPass failure)) (const (Right ())) result)
  check "http://example.com/" Nothing "example.com"
  check "https://example.com/" Nothing "example.com"
  check "https://example.com/" (Just (Proxy "proxy.example.com" 8080)) "proxy.example.com"

-- Each caller must get a directory with all the files, also while the other
-- callers unpack the same release. Each caller starts from a directory
-- that a stopped download left without a marker.
test_unpacksAtTheSameTime :: Assertion
test_unpacksAtTheSameTime = withTempDir "aihc-unpack-release" $ \cacheDir -> do
  let release = "dep-1.0"
      names = ["src/Module" <> show number <> ".hs" | number <- [1 .. 200 :: Int]]
  entries <- forM names $ \name -> do
    path <- either assertFailure pure (Tar.toTarPath False (release <> "/" <> name))
    pure (Tar.fileEntry path (LBSC.pack name))
  let archive = GZip.compress (Tar.write entries)
  createDirectoryIfMissing True (cacheDir </> release </> "src")
  writeFile (cacheDir </> release </> "src" </> "Old.hs") "old"
  start <- newEmptyMVar
  answers <- forM [1 .. 8 :: Int] $ \_ -> do
    answer <- newEmptyMVar
    void . forkIO $ do
      readMVar start
      result <- try $ do
        directory <- unpackRelease cacheDir release archive
        filterM (fmap not . doesFileExist . (directory </>)) (".complete" : names)
      putMVar answer (either (Left . show @SomeException) Right result)
    pure answer
  putMVar start ()
  forM_ answers $ \answer -> takeMVar answer >>= assertEqual "no caller has a missing file" (Right [])
  old <- doesFileExist (cacheDir </> release </> "src" </> "Old.hs")
  assertBool "the files of the stopped download are gone" (not old)

-- | Keep the repository Hedgehog options accepted by this test suite.
prop_dummy :: Property
prop_dummy = property success

-- The body of @\/package\/NAME.json@: one field per version, whose value
-- says whether the maintainer deprecates it. The versions must come back
-- newest first, because that is the order the planner tries them in, and a
-- deprecated version must be marked, because the planner tries those last.
test_readsVersionsJson :: Assertion
test_readsVersionsJson = do
  let body = BSC.pack "{\"1.0\":\"normal\",\"1.10.0\":\"deprecated\",\"1.2\":\"normal\"}"
  versions <- either (assertFailure . ("failed to read the versions: " <>)) pure (parseVersionsJson body)
  assertEqual
    "newest first, with the deprecated version marked"
    [("1.10.0", True), ("1.2", False), ("1.0", False)]
    [(showVersion (queryVersionVersion listed), queryVersionDeprecated listed) | listed <- versions]
  assertBool
    "a body that is not an object of versions is refused"
    (either (const True) (const False) (parseVersionsJson (BSC.pack "[\"1.0\"]")))

-- The revision is what the lock file pins and what joins a package's
-- identity in the store, so reading it from the wrong field, or defaulting
-- a revised file to zero, pins the wrong cabal file.
test_readsCabalFileRevision :: Assertion
test_readsCabalFileRevision = do
  assertEqual
    "the first upload of a release carries no x-revision field"
    0
    (cabalFileRevision (BSC.pack "cabal-version:  1.12\nname:           dep\nversion:        1.0\n"))
  assertEqual
    "a revised file carries its number"
    2
    (cabalFileRevision (BSC.pack "cabal-version:  1.12\nname:           dep\nversion:        1.0\nx-revision: 2\n"))
  assertEqual
    "the field is read whatever its case and spacing"
    7
    (cabalFileRevision (BSC.pack "name: dep\nX-Revision:   7\n"))
  assertEqual
    "a field that only starts the same way is not the revision"
    0
    (cabalFileRevision (BSC.pack "name: dep\nx-revision-history: 4\n"))

-- A plan that a lock file pins reads cached answers and must make no
-- request, so every answer has to be readable from the cache alone. Reading
-- the newest revision of a cabal file also records it under the number it
-- turned out to be, so replaying a lock that names that number is free.
--
-- Without a cached answer and without the network there is nothing to say,
-- and the failure must name what was wanted rather than report the package
-- as one Hackage does not have: a plan that silently drops a package
-- resolves to the wrong thing. An answer that Hackage does not have a
-- package is cached as well, because a plan asks for such packages on each
-- run.
test_answersFromCache :: Assertion
test_answersFromCache =
  withTempDir "aihc-hackage-query" $ \root -> do
    let cache = hackageCacheUnder root
        cacheDir = hackageQueryDir cache
    createDirectoryIfMissing True (cacheDir </> "versions")
    createDirectoryIfMissing True (cacheDir </> "cabal")
    BSC.writeFile (cacheDir </> "versions" </> "dep.json") (BSC.pack "{\"1.0\":\"normal\",\"2.0\":\"deprecated\"}")
    BSC.writeFile (cacheDir </> "cabal" </> "dep-1.0-latest.cabal") (BSC.pack "name: dep\nversion: 1.0\nx-revision: 3\n")
    queries <- newHackageQueries (offline cache)
    versions <- queryPackageVersions queries "dep"
    assertEqual
      "the cached versions of dep"
      (Just [("2.0", True), ("1.0", False)])
      (map (\version' -> (showVersion (queryVersionVersion version'), queryVersionDeprecated version')) <$> versions)
    one <- version "1.0"
    newest <- queryCabalFile queries "dep" one Nothing
    assertEqual "the newest cached revision of dep-1.0" (Right 3) (fst <$> newest)
    numbered <- queryCabalFile queries "dep" one (Just 3)
    assertEqual
      "the same answer under the number it turned out to be"
      newest
      numbered
    -- Whether a release has a fourth revision is a question only Hackage
    -- can answer, so offline there is nothing to say about it.
    missing <- try (queryCabalFile queries "dep" one (Just 4))
    case missing of
      Right answer -> assertFailure ("expected a failure, got " <> show (fst <$> answer))
      Left err -> assertBool (show err) ("at revision 4" `isInfixOf` show (err :: IOException))
    -- An earlier run learned that Hackage does not have the package, so
    -- the answer without the network is that Hackage does not have it.
    BSC.writeFile (cacheDir </> "versions" </> "gone.json.not-found") BSC.empty
    gone <- queryPackageVersions queries "gone"
    assertEqual "a cached answer that Hackage does not have gone" Nothing (map queryVersionVersion <$> gone)
    unknown <- try (queryPackageVersions queries "no-such-package")
    case unknown of
      Right answer -> assertFailure ("expected a failure, got " <> show (fmap (map queryVersionVersion) answer))
      Left err -> do
        let message = show (err :: IOException)
        assertBool message ("the versions of no-such-package" `isInfixOf` message)
        assertBool message ("network is disabled" `isInfixOf` message)

-- Hackage has packages whose names differ only by case, such as hset and
-- HSet. The version list of one must not replace the version list of the
-- other when the file system ignores case. The same rule applies to a
-- cabal file.
test_caseDistinctVersionCache :: Assertion
test_caseDistinctVersionCache = do
  assertEqual "a lower-case name is unchanged" "hset" (caseDistinctComponent "hset")
  assertBool
    "hset and HSet share a cache file"
    (map toLower (caseDistinctComponent "hset") /= map toLower (caseDistinctComponent "HSet"))
  assertBool
    "interpolation and Interpolation share a cache file"
    (map toLower (caseDistinctComponent "interpolation") /= map toLower (caseDistinctComponent "Interpolation"))
  withTempDir "aihc-hackage-query-case" $ \root -> do
    one <- version "0.1"
    let cache = hackageCacheUnder root
        cacheDir = hackageQueryDir cache
    createDirectoryIfMissing True (cacheDir </> "versions")
    createDirectoryIfMissing True (cacheDir </> "cabal")
    BSC.writeFile
      (cacheDir </> "versions" </> caseDistinctComponent "hset" <> ".json")
      (BSC.pack "{\"2.2.0\":\"normal\"}")
    BSC.writeFile
      (cacheDir </> "versions" </> caseDistinctComponent "HSet" <> ".json")
      (BSC.pack "{\"0.0.2\":\"normal\"}")
    BSC.writeFile
      (cacheDir </> "cabal" </> caseDistinctComponent "interpolation" <> "-0.1-latest.cabal")
      (BSC.pack "name: interpolation\nversion: 0.1\n")
    BSC.writeFile
      (cacheDir </> "cabal" </> caseDistinctComponent "Interpolation" <> "-0.1-latest.cabal")
      (BSC.pack "name: Interpolation\nversion: 0.1\nx-revision: 4\n")
    queries <- newHackageQueries (offline cache)
    lower <- queryPackageVersions queries "hset"
    upper <- queryPackageVersions queries "HSet"
    assertEqual "the versions of hset" (Just ["2.2.0"]) (versionsOf lower)
    assertEqual "the versions of HSet" (Just ["0.0.2"]) (versionsOf upper)
    lowerCabal <- queryCabalFile queries "interpolation" one Nothing
    upperCabal <- queryCabalFile queries "Interpolation" one Nothing
    assertEqual "the cabal revision of interpolation-0.1" (Right 0) (fst <$> lowerCabal)
    assertEqual "the cabal revision of Interpolation-0.1" (Right 4) (fst <$> upperCabal)
  where
    versionsOf = fmap (map (showVersion . queryVersionVersion))

-- Without a configured base URL, the metadata requests must go to the aihc
-- mirror. A request to a different host, or a path that the mirror does not
-- serve, gives a 404 or a slow answer for each package of a plan.
test_defaultHackageUrl :: Assertion
test_defaultHackageUrl =
  withHackageUrl Nothing $ do
    base <- getHackageUrl
    assertEqual "the default base URL" "https://hackage.aihc.app/hackage" base
    assertEqual "the default base URL is the exported one" defaultHackageUrl base
    textVersion <- version "2.1.2"
    assertEqual
      "the version list"
      "https://hackage.aihc.app/hackage/package/text.json"
      (hackageVersionsUrl base "text")
    assertEqual
      "the newest cabal file"
      "https://hackage.aihc.app/hackage/package/text-2.1.2/text.cabal"
      (hackageCabalUrl base "text" textVersion Nothing)
    assertEqual
      "one cabal file revision"
      "https://hackage.aihc.app/hackage/package/text-2.1.2/revision/1.cabal"
      (hackageCabalUrl base "text" textVersion (Just 1))
    -- An empty value is not a base URL.
    withHackageUrl (Just "") $ do
      empty <- getHackageUrl
      assertEqual "an empty value gives the default" defaultHackageUrl empty

-- The environment variable must replace the base URL. A trailing slash must
-- not give a double slash in the paths, because the mirror refuses them.
test_overrideHackageUrl :: Assertion
test_overrideHackageUrl =
  withHackageUrl (Just "https://hackage.haskell.org/") $ do
    base <- getHackageUrl
    assertEqual "the configured base URL" "https://hackage.haskell.org" base
    assertEqual
      "the version list"
      "https://hackage.haskell.org/package/text.json"
      (hackageVersionsUrl base "text")

-- | Run with 'hackageUrlVariable' set to a value, or not set.
withHackageUrl :: Maybe String -> IO a -> IO a
withHackageUrl value action =
  bracket (lookupEnv hackageUrlVariable) (maybe (unsetEnv hackageUrlVariable) (setEnv hackageUrlVariable)) $ \_ -> do
    maybe (unsetEnv hackageUrlVariable) (setEnv hackageUrlVariable) value
    action

offline :: HackageCache -> QueryOptions
offline cache = (defaultQueryOptions cache) {queryAllowNetwork = False, queryVerbose = False}

version :: String -> IO Version
version text = maybe (assertFailure ("not a version: " <> text)) pure (parseVersionString text)

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action = do
  tempRoot <- getTemporaryDirectory
  (tempFile, tempHandle) <- openTempFile tempRoot (prefix ++ "-XXXXXX")
  hClose tempHandle
  removeFile tempFile
  createDirectory tempFile
  bracket (pure tempFile) removeDirectoryRecursive action
