{-# LANGUAGE OverloadedStrings #-}

-- | The remote stores of the build cache.
--
-- A remote store keeps entries by action key and blobs by digest, as the
-- local cache does. A remote store keeps each blob as one zstd frame at
-- level 3, and the name of the blob is the digest of the raw bytes. An
-- entry is not compressed, because it is small. See 'compressBlob' and
-- 'decompressBlob'.
--
-- Each store keeps the compressed blobs below a @zstd@ part of its
-- path. aihc 0.3.6 kept raw blobs without this part. Thus the two
-- layouts do not share objects. These kinds of stores are available:
--
-- * @file:///path@: the directory @/path/zstd@ with the layout of a local
--   cache, for example on a shared disk.
-- * @http://host/prefix@ and @https://host/prefix@: a server with the HTTP
--   cache protocol of Bazel. An entry is at @zstd/ac/KEY@ and a blob is at
--   @zstd/cas/DIGEST@. @bazel-remote@ is such a server. It ignores the
--   @zstd@ part of the path.
-- * @s3://bucket/prefix@: an S3 bucket, or an R2 bucket through
--   @AWS_ENDPOINT_URL@. The store writes below a prefix for each month and
--   reads the current and the previous month. A lifecycle rule of the
--   bucket removes the old months. Without credentials, the store can read
--   the objects through a public URL of the bucket, and it does not write.
-- * @ssh://host/path@: the command @aihc cache serve --stdio --dir
--   PATH/zstd@ on the host, through @ssh@.
module Aihc.Cli.CacheRemote
  ( Remote (..),
    openRemote,
    directoryRemote,
    streamRemote,
    serveStream,
    StoreOperations (..),
    directoryOperations,
    signV4,
    compressBlob,
    decompressBlob,
  )
where

import Aihc.Cli.CacheHttp (cacheHttpRequest)
import Aihc.Cli.SecondTry (RequestFailure (..), SecondTries, requestOutcome, withSecondTry)
import Aihc.Hackage.Url (hideUrlCredentials)
import Control.Concurrent (threadDelay)
import Codec.Compression.Zstd qualified as Zstd
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum, isDigit, ord, toLower)
import Data.List (isPrefixOf, sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (addGregorianMonthsClip)
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getModificationTime, getPermissions, listDirectory, renameFile, setModificationTime, setOwnerWritable, setPermissions)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (BlockBuffering), Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering, openBinaryTempFile)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)

-- | A remote store. An operation that cannot reach the store is an
-- 'IOException'. A key or a digest that the store does not have is
-- 'Nothing' or 'False'.
data Remote = Remote
  { remoteDescription :: !String,
    remoteOperations :: !StoreOperations,
    remoteClose :: !(IO ())
  }

-- | The operations of a store.
data StoreOperations = StoreOperations
  { storeGetEntry :: Text -> IO (Maybe BS.ByteString),
    storePutEntry :: Text -> BS.ByteString -> IO (),
    storeGetBlob :: Text -> IO (Maybe BS.ByteString),
    storeHasBlob :: Text -> IO Bool,
    storePutBlob :: Text -> BS.ByteString -> IO ()
  }

-- | Open the remote store of a URL. The first argument is the public URL
-- of an S3 bucket, if there is one. The other stores do not use it. A
-- request to an HTTP or S3 server can have a second try. See
-- 'withSecondTry'.
openRemote :: SecondTries -> Maybe String -> String -> IO Remote
openRemote tries publicUrl url
  | Just path <- stripScheme "file://" url = pure (directoryRemote (dropTrailingSlash path <> "/" <> layoutName))
  | "http://" `isPrefixOf` url || "https://" `isPrefixOf` url = httpRemote tries url
  | Just rest <- stripScheme "s3://" url = s3Remote tries url publicUrl rest
  | Just rest <- stripScheme "ssh://" url = sshRemote url rest
  | otherwise = ioError (userError ("unknown build cache URL: " <> hideUrlCredentials url <> ": use file://, http://, https://, s3://, or ssh://"))
  where
    stripScheme scheme value = if scheme `isPrefixOf` value then Just (drop (length scheme) value) else Nothing

-- | The name of the part of a remote path that holds the compressed
-- layout.
layoutName :: String
layoutName = "zstd"

-- | The zstd level of the blobs of a remote store. Level 3 makes the
-- blobs of a typical build 8 times smaller, and it compresses about 300
-- MB each second on one processor.
compressionLevel :: Int
compressionLevel = 3

-- | Compress the bytes of a blob for a remote store.
compressBlob :: BS.ByteString -> BS.ByteString
compressBlob = Zstd.compress compressionLevel

-- | The raw bytes of a compressed blob of a remote store, with the size of
-- its raw bytes. The result is nothing when the bytes are not one zstd
-- frame of that size. The frame header gives the size, and the function
-- refuses a different size before it decompresses. Thus a bad header does
-- not cause a large allocation. The caller must check the digest.
decompressBlob :: Integer -> BS.ByteString -> Maybe BS.ByteString
decompressBlob size bytes
  -- A frame of no bytes has no size in its header. The only blob of this
  -- size has no bytes.
  | size == 0 = Just BS.empty
  | otherwise = case Zstd.decompressedSize bytes of
      Just frameSize
        | toInteger frameSize == size -> case Zstd.decompress bytes of
            Zstd.Decompress raw -> Just raw
            _ -> Nothing
      _ -> Nothing

-- | A store in a directory, with the layout of a local cache.
directoryRemote :: FilePath -> Remote
directoryRemote root = Remote ("file://" <> root) (directoryOperations root) (pure ())

-- | The operations of a directory with the layout of a local cache: the
-- entries of a key in @actions/@, each with the digest of its bytes as its
-- name, and the blobs in @blobs/@. A read of a key gives its most recent
-- entry.
directoryOperations :: FilePath -> StoreOperations
directoryOperations root =
  StoreOperations
    { storeGetEntry = \key -> do
        let directory = root </> "actions" </> T.unpack (T.take 2 key) </> T.unpack key
        exists <- doesDirectoryExist directory
        if not exists
          then pure Nothing
          else do
            names <- listDirectory directory
            dated <- mapM (\name -> (,) name <$> getModificationTime (directory </> name)) names
            case sortOn (Down . snd) dated of
              (name, _) : _ -> do
                touch (directory </> name)
                Just <$> BS.readFile (directory </> name)
              [] -> pure Nothing,
      storePutEntry = \key bytes -> do
        let path = root </> "actions" </> T.unpack (T.take 2 key) </> T.unpack key </> T.unpack (sha256Hex bytes)
        writeNew path bytes False,
      storeGetBlob = \digest -> do
        let path = blobFile digest
        exists <- doesFileExist path
        if exists then touch path >> Just <$> BS.readFile path else pure Nothing,
      storeHasBlob = \digest -> do
        let path = blobFile digest
        exists <- doesFileExist path
        when exists (touch path)
        pure exists,
      storePutBlob = \digest bytes -> writeNew (blobFile digest) bytes True
    }
  where
    blobFile digest = root </> "blobs" </> T.unpack (T.take 2 digest) </> T.unpack digest
    -- A read is a use. The collector of the directory keeps the files that
    -- were used most recently.
    touch path = do
      _ <- try (getCurrentTime >>= setModificationTime path) :: IO (Either IOException ())
      pure ()
    writeNew path bytes readOnly = do
      exists <- doesFileExist path
      if exists
        then touch path
        else do
          createDirectoryIfMissing True (root </> "tmp")
          createDirectoryIfMissing True (takeDirectory path)
          (temporary, handle) <- openBinaryTempFile (root </> "tmp") "remote"
          BS.hPut handle bytes
          hClose handle
          when readOnly $ do
            permissions <- getPermissions temporary
            setPermissions temporary (setOwnerWritable False permissions)
          renameFile temporary path

-- | A server with the HTTP cache protocol of Bazel. The paths have the
-- prefix @zstd/@.
--
-- A put of a blob says that its body is zstd data, and it gives the size
-- of the raw bytes. A get of a blob accepts zstd data. Thus @bazel-remote@
-- decompresses the blob and checks its digest. It can give the raw bytes
-- of a blob, and the build cache accepts them when they have the digest.
httpRemote :: SecondTries -> String -> IO Remote
httpRemote tries url = do
  request <- requireHttp url
  let base = dropTrailingSlash url <> "/" <> layoutName
      operations =
        httpOperations
          tries
          [("Accept-Encoding", "zstd")]
          (\bytes -> [("Content-Encoding", "zstd"), ("X-Digest-SizeBytes", BS8.pack (show (maybe 0 id (Zstd.decompressedSize bytes))))])
          (\method path headers body -> request method (base <> "/" <> path) headers body)
  pure (Remote (hideUrlCredentials url) operations (pure ()))

-- | The operations of an HTTP server with paths @ac/KEY@ and @cas/DIGEST@,
-- through a function that makes one request. The first argument gives the
-- headers of a get of a blob. The second one gives the headers of a put of
-- a blob from its body.
--
-- A second try makes a new request, so an S3 request gets a new signature.
-- A second put is safe, because it writes the same bytes to the same path.
httpOperations ::
  SecondTries ->
  [(String, BS.ByteString)] ->
  (BS.ByteString -> [(String, BS.ByteString)]) ->
  (BS.ByteString -> String -> [(String, BS.ByteString)] -> BS.ByteString -> IO (Either RequestFailure (Int, BL.ByteString))) ->
  StoreOperations
httpOperations tries blobGetHeaders blobPutHeaders requestOnce =
  StoreOperations
    { storeGetEntry = \key -> get ("ac/" <> T.unpack key) [],
      storePutEntry = \key bytes -> put ("ac/" <> T.unpack key) [] bytes,
      storeGetBlob = \digest -> get ("cas/" <> T.unpack digest) blobGetHeaders,
      storeHasBlob = \digest -> do
        answer <- request "HEAD" ("cas/" <> T.unpack digest) [] BS.empty
        case answer of
          Right (status, _) -> pure (status >= 200 && status < 300)
          Left failure -> ioError (userError (requestFailureReason failure <> " for a check of cas/" <> T.unpack digest)),
      storePutBlob = \digest bytes -> put ("cas/" <> T.unpack digest) (blobPutHeaders bytes) bytes
    }
  where
    request method path headers body =
      withSecondTry tries (threadDelay 1000000) requestOutcome (requestOnce method path headers body)
    get path headers = do
      answer <- request "GET" path headers BS.empty
      case answer of
        Right (status, body)
          | status >= 200 && status < 300 -> pure (Just (BL.toStrict body))
          | status == 404 || status == 403 -> pure Nothing
          | otherwise -> ioError (userError ("HTTP " <> show status <> " for a get of " <> path))
        Left failure -> ioError (userError (requestFailureReason failure <> " for a get of " <> path))
    put path headers bytes = do
      answer <- request "PUT" path headers bytes
      case answer of
        Right (status, _)
          | status >= 200 && status < 300 -> pure ()
          | otherwise -> ioError (userError ("HTTP " <> show status <> " for a put of " <> path))
        Left failure -> ioError (userError (requestFailureReason failure <> " for a put of " <> path))

requireHttp :: String -> IO (BS.ByteString -> String -> [(String, BS.ByteString)] -> BS.ByteString -> IO (Either RequestFailure (Int, BL.ByteString)))
requireHttp url =
  case cacheHttpRequest of
    Just request -> pure request
    Nothing -> ioError (userError ("this aihc has no HTTP client, so it cannot use " <> hideUrlCredentials url))

dropTrailingSlash :: String -> String
dropTrailingSlash = reverse . dropWhile (== '/') . reverse

-- | An S3 bucket. The URL is @s3://BUCKET/PREFIX@. The endpoint comes from
-- @AWS_ENDPOINT_URL@, or from the region for AWS. The credentials come from
-- @AWS_ACCESS_KEY_ID@, @AWS_SECRET_ACCESS_KEY@, and @AWS_SESSION_TOKEN@.
--
-- The store writes below @PREFIX/gen-zstd/YYYY-MM/@ and reads the current and
-- the previous month. An entry or a blob that it finds only in the
-- previous month goes into the current month too. Thus a lifecycle rule
-- that removes the files that are older than 60 days keeps all files that
-- builds use.
--
-- Without @AWS_ACCESS_KEY_ID@ or @AWS_SECRET_ACCESS_KEY@, the store uses
-- the public URL, if there is one. A public URL gives the objects of the
-- bucket without a signature: @PUBLIC/PREFIX/gen-zstd/YYYY-MM/ac/KEY@ is
-- the object @PREFIX/gen-zstd/YYYY-MM/ac/KEY@. An R2 bucket with a custom
-- domain is such a URL. The store then only reads, and it ignores each
-- put. Thus a job without credentials, such as a pull request from a
-- fork, reads the units and cannot write.
s3Remote :: SecondTries -> String -> Maybe String -> String -> IO Remote
s3Remote tries url publicUrl rest = do
  request <- requireHttp url
  let (bucket, prefixPart) = break (== '/') rest
      prefix = dropTrailingSlash (drop 1 prefixPart)
  when (null bucket) $ ioError (userError ("no bucket in " <> hideUrlCredentials url))
  accessKey <- nonEmptyVariable "AWS_ACCESS_KEY_ID"
  secretKey <- nonEmptyVariable "AWS_SECRET_ACCESS_KEY"
  sessionToken <- lookupEnv "AWS_SESSION_TOKEN"
  configuredEndpoint <- lookupEnv "AWS_ENDPOINT_URL"
  configuredRegion <- firstVariable ["AWS_REGION", "AWS_DEFAULT_REGION"]
  let region = case (configuredRegion, configuredEndpoint) of
        (Just value, _) -> value
        (Nothing, Just _) -> "auto"
        (Nothing, Nothing) -> "us-east-1"
      endpoint = dropTrailingSlash (maybe ("https://s3." <> region <> ".amazonaws.com") id configuredEndpoint)
      (scheme, hostAndPath) = break (== ':') endpoint
      host = takeWhile (/= '/') (drop 3 hostAndPath)
      basePath = dropWhile (/= '/') (drop 3 hostAndPath)
      signed access secret method objectPath body = do
        now <- getCurrentTime
        let path = basePath <> "/" <> uriEncodePath (bucket <> "/" <> objectPath)
            headers = signV4 (BS8.pack access) (BS8.pack secret) (BS8.pack <$> sessionToken) region now method host path [] body
        request method (scheme <> "://" <> host <> path) headers body
      unsigned public method objectPath body =
        request method (dropTrailingSlash public <> "/" <> uriEncodePath objectPath) [] body
  (send, limit, description) <- case (accessKey, secretKey, publicUrl) of
    (Just access, Just secret, _) -> pure (signed access secret, id, hideUrlCredentials url)
    (_, _, Just public) | not (null public) -> pure (unsigned public, readOnlyOperations, hideUrlCredentials url <> " (read only through " <> hideUrlCredentials public <> ")")
    _ -> ioError (userError ("AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY must be set to use " <> hideUrlCredentials url <> ", or give a public URL"))
  let generation offset = do
        now <- getCurrentTime
        let month = addGregorianMonthsClip offset (utctDay now)
        pure ((if null prefix then "" else prefix <> "/") <> "gen-" <> layoutName <> "/" <> formatTime defaultTimeLocale "%Y-%m" month <> "/")
      inGeneration offset = do
        directory <- generation offset
        pure (limit (httpOperations tries [] (const []) (\method path _ body -> send method (directory <> path) body)))
      operations =
        StoreOperations
          { storeGetEntry = \key -> readThrough (\store -> storeGetEntry store key) (\store -> storePutEntry store key),
            storePutEntry = \key bytes -> inGeneration 0 >>= \store -> storePutEntry store key bytes,
            storeGetBlob = \digest -> readThrough (\store -> storeGetBlob store digest) (\store -> storePutBlob store digest),
            storeHasBlob = \digest -> do
              current <- inGeneration 0
              present <- storeHasBlob current digest
              if present
                then pure True
                else do
                  -- A blob of the previous month goes into this month, so
                  -- that the entry that names it does not lose it.
                  previous <- inGeneration (-1)
                  bytes <- storeGetBlob previous digest
                  case bytes of
                    Just value -> storePutBlob current digest value >> pure True
                    Nothing -> pure False,
            storePutBlob = \digest bytes -> inGeneration 0 >>= \store -> storePutBlob store digest bytes
          }
      readThrough getFrom putTo = do
        current <- inGeneration 0
        found <- getFrom current
        case found of
          Just value -> pure (Just value)
          Nothing -> do
            previous <- inGeneration (-1)
            older <- getFrom previous
            case older of
              Just value -> do
                -- A store that the user cannot write to only gives a read.
                _ <- try (putTo current value) :: IO (Either IOException ())
                pure (Just value)
              Nothing -> pure Nothing
  pure (Remote description operations (pure ()))
  where
    nonEmptyVariable name = do
      value <- lookupEnv name
      pure (case value of Just text | not (null text) -> Just text; _ -> Nothing)
    firstVariable names = do
      values <- mapM lookupEnv names
      pure (case [value | Just value <- values, not (null value)] of value : _ -> Just value; [] -> Nothing)

-- | The operations of a store that only reads: each put does nothing.
readOnlyOperations :: StoreOperations -> StoreOperations
readOnlyOperations store =
  store
    { storePutEntry = \_ _ -> pure (),
      storePutBlob = \_ _ -> pure ()
    }

-- | Encode each segment of a path for a URL and a signature: all bytes
-- except the unreserved characters and the slash.
uriEncodePath :: String -> String
uriEncodePath = concatMap encode . BS.unpack . BS8.pack
  where
    encode byte
      | isAlphaNum char && ord char < 128 = [char]
      | char `elem` ("-_.~/" :: String) = [char]
      | otherwise = '%' : hexByte byte
      where
        char = toEnum (fromIntegral byte)
    hexByte byte = map toUpperHex (pad (showHex byte ""))
    pad text = replicate (2 - length text) '0' <> text
    toUpperHex c = if c >= 'a' && c <= 'f' then toEnum (fromEnum c - 32) else c

-- | The headers of an AWS Signature Version 4 request to S3, with the
-- @Authorization@ header: the access key, the secret key, the session
-- token, the region, the time, the method, the host, the encoded path,
-- other headers to sign, and the body. The result does not have the
-- @host@ header, because the HTTP client adds it.
signV4 :: BS.ByteString -> BS.ByteString -> Maybe BS.ByteString -> String -> UTCTime -> BS.ByteString -> String -> String -> [(String, BS.ByteString)] -> BS.ByteString -> [(String, BS.ByteString)]
signV4 accessKey secretKey sessionToken region time method host path extraHeaders body =
  ("Authorization", authorization) : [(name, value) | (name, value) <- headers, name /= "host"]
  where
    amzDate = BS8.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" time)
    dateStamp = BS8.pack (formatTime defaultTimeLocale "%Y%m%d" time)
    payloadHash = BS8.pack (sha256HexBytes body)
    headers =
      sortOn (map toLower . fst) $
        [ ("host", BS8.pack host),
          ("x-amz-content-sha256", payloadHash),
          ("x-amz-date", amzDate)
        ]
          <> [("x-amz-security-token", token) | Just token <- [sessionToken]]
          <> [(map toLower name, value) | (name, value) <- extraHeaders]
    signedHeaders = BS.intercalate ";" [BS8.pack name | (name, _) <- headers]
    canonicalHeaders = BS.concat [BS8.pack name <> ":" <> value <> "\n" | (name, value) <- headers]
    canonicalRequest = BS.intercalate "\n" [method, BS8.pack path, "", canonicalHeaders, signedHeaders, payloadHash]
    scope = BS.intercalate "/" [dateStamp, BS8.pack region, "s3", "aws4_request"]
    stringToSign = BS.intercalate "\n" ["AWS4-HMAC-SHA256", amzDate, scope, BS8.pack (sha256HexBytes canonicalRequest)]
    signingKey = foldl SHA256.hmac ("AWS4" <> secretKey) [dateStamp, BS8.pack region, "s3", "aws4_request"]
    signature = BS8.pack (hexString (SHA256.hmac signingKey stringToSign))
    authorization = "AWS4-HMAC-SHA256 Credential=" <> accessKey <> "/" <> scope <> ", SignedHeaders=" <> signedHeaders <> ", Signature=" <> signature

sha256Hex :: BS.ByteString -> Text
sha256Hex = T.pack . sha256HexBytes

sha256HexBytes :: BS.ByteString -> String
sha256HexBytes = hexString . SHA256.hash

hexString :: BS.ByteString -> String
hexString = concatMap hex . BS.unpack
  where
    hex byte = let value = showHex byte "" in replicate (2 - length value) '0' <> value

-- | A host through @ssh@. The URL is @ssh://[USER@]HOST[:PORT]/PATH@. The
-- host runs @aihc cache serve --stdio --dir /PATH/zstd@. The server keeps
-- the bytes that it gets, so it does not know about the compression. An
-- older server thus also keeps the compressed blobs apart from the raw
-- blobs of an older client. The command can be a
-- different one through @AIHC_CACHE_SSH_COMMAND@, for example a full path
-- of @aihc@.
sshRemote :: String -> String -> IO Remote
sshRemote url rest = do
  let (authority, path) = break (== '/') rest
      (host, port) = break (== ':') authority
  when (null host || null path) $ ioError (userError ("give a host and a path in " <> hideUrlCredentials url))
  -- In a URL with a password, the port here has the password. The command
  -- ssh would show it in an error.
  unless (all isDigit (drop 1 port)) $ ioError (userError ("the port is not a number in " <> hideUrlCredentials url <> ". An ssh:// URL cannot have a password"))
  command <- maybe "aihc" id <$> lookupEnv "AIHC_CACHE_SSH_COMMAND"
  let arguments =
        ["-o", "BatchMode=yes"]
          <> (if null port then [] else ["-p", drop 1 port])
          <> [host, "--", command, "cache", "serve", "--stdio", "--dir", dropTrailingSlash path <> "/" <> layoutName]
  (Just input, Just output, _, process) <- createProcess (proc "ssh" arguments) {std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit}
  remote <- streamRemote (hideUrlCredentials url) output input
  pure
    remote
      { remoteClose = do
          remoteClose remote
          _ <- try (hClose input) :: IO (Either SomeException ())
          _ <- try (terminateProcess process) :: IO (Either SomeException ())
          _ <- waitForProcess process
          pure ()
      }

-- | A store at the other end of two streams: the first one gives the
-- answers, and the second one takes the requests. One request runs at a
-- time.
--
-- A request is one byte for the operation, the key or the digest, and for
-- a put, the bytes. An answer is one byte: 0 for no value, 1 for a value
-- or for true, and 2 for an error, which a message follows. A value of a
-- get follows its byte. Each string has a length of 8 bytes before it.
streamRemote :: String -> Handle -> Handle -> IO Remote
streamRemote description input output = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering output (BlockBuffering Nothing)
  lock <- newMVar ()
  let call operation key body = withMVar lock $ \() -> do
        BS.hPut output (BS.singleton operation <> framed (BS8.pack (T.unpack key)) <> maybe BS.empty framed body)
        hFlush output
        status <- BS.hGet input 1
        case BS.unpack status of
          [0] -> pure Nothing
          [1] -> Just <$> readFramed input
          [2] -> do
            message <- readFramed input
            ioError (userError (description <> ": " <> BS8.unpack message))
          _ -> ioError (userError (description <> ": the connection ended"))
      operations =
        StoreOperations
          { storeGetEntry = \key -> call 101 key Nothing,
            storePutEntry = \key bytes -> () <$ call 69 key (Just bytes),
            storeGetBlob = \digest -> call 98 digest Nothing,
            storeHasBlob = \digest -> maybe False (const True) <$> call 104 digest Nothing,
            storePutBlob = \digest bytes -> () <$ call 66 digest (Just bytes)
          }
  pure (Remote description operations (pure ()))

-- | Serve the operations of a store on two streams until the requests
-- end: the first stream gives the requests, and the second one takes the
-- answers. See 'streamRemote'.
serveStream :: StoreOperations -> Handle -> Handle -> IO ()
serveStream store input output = do
  hSetBinaryMode input True
  hSetBinaryMode output True
  hSetBuffering output (BlockBuffering Nothing)
  let loop = do
        operation <- BS.hGet input 1
        unless (BS.null operation) $ do
          key <- T.pack . BS8.unpack <$> readFramed input
          let op = BS.head operation
          body <- if op == 69 || op == 66 then Just <$> readFramed input else pure Nothing
          answer <- try $ case (op, body) of
            (101, _) -> storeGetEntry store key
            (69, Just bytes) -> Just BS.empty <$ storePutEntry store key bytes
            (98, _) -> storeGetBlob store key
            (104, _) -> (\present -> if present then Just BS.empty else Nothing) <$> storeHasBlob store key
            (66, Just bytes) -> Just BS.empty <$ storePutBlob store key bytes
            _ -> ioError (userError "unknown operation")
          case answer :: Either SomeException (Maybe BS.ByteString) of
            Right Nothing -> BS.hPut output (BS.singleton 0)
            Right (Just value) -> BS.hPut output (BS.singleton 1 <> framed value)
            Left failure -> BS.hPut output (BS.singleton 2 <> framed (BS8.pack (show failure)))
          hFlush output
          loop
  loop

framed :: BS.ByteString -> BS.ByteString
framed bytes = encodeLength (fromIntegral (BS.length bytes)) <> bytes

encodeLength :: Word64 -> BS.ByteString
encodeLength value = BS.pack [fromIntegral ((value `shiftR` (8 * index)) .&. 255) | index <- [7, 6 .. 0]]

readFramed :: Handle -> IO BS.ByteString
readFramed handle = do
  header <- BS.hGet handle 8
  when (BS.length header /= 8) $ ioError (userError "the connection ended")
  let size = BS.foldl' (\total byte -> (total `shiftL` 8) .|. fromIntegral byte) (0 :: Word64) header
  bytes <- BS.hGet handle (fromIntegral size)
  when (BS.length bytes /= fromIntegral size) $ ioError (userError "the connection ended")
  pure bytes
