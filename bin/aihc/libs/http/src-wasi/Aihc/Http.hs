-- | HTTP GET over wasi:http. The aihc wasm32-wasip3 host opens a path that
-- starts with @http://@ or @https://@ as a read-only stream of the response
-- body, so a get is an ordinary read of such a "file". The host fails the
-- open with the error number 'statusErrnoBase' plus the status when the
-- status is outside 200 to 299. The native build of this package has the
-- same interface over http-client.
module Aihc.Http
  ( HttpClient,
    newHttpClient,
    httpGet,
    httpGetRelease,
    httpGetToFile,
    httpRequest,
    failureReason,
    failureCanPass,
  )
where

import Aihc.Hackage.Url (hideUrlCredentials)
import Control.Exception (IOException, SomeException, displayException, toException, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Foreign.C.Types (CInt (..))
import GHC.IO.Exception (IOException (ioe_errno, ioe_filename))
import System.IO (Handle, IOMode (ReadMode, WriteMode), withBinaryFile)

-- | The host reports HTTP status @s@ as the error number @statusErrnoBase + s@.
statusErrnoBase :: CInt
statusErrnoBase = 10000

-- | The client of the native build keeps its connections. Here, each request
-- is the read of a file, so the client has no state.
data HttpClient = HttpClient

newHttpClient :: IO HttpClient
newHttpClient = pure HttpClient

-- | Get a URL and return the whole body. A status outside 200 to 299 is an
-- error, as is any failure of the connection.
httpGet :: HttpClient -> String -> IO (Either String LBS.ByteString)
httpGet HttpClient url = do
  result <- try (withBinaryFile url ReadMode (readChunks []))
  pure $ case result of
    Left err -> Left (describe url err)
    Right body -> Right body

-- | Get a release file, as 'httpGet' does. The host has no limit on the
-- length of a header line, so this is 'httpGet'.
httpGetRelease :: String -> IO (Either String LBS.ByteString)
httpGetRelease = httpGet HttpClient

-- | Get a URL and stream the body to a file, replacing the file. The body
-- is never held in memory, so this is the call for a large download. A
-- failure is an 'IOError' and leaves the file in an unspecified state.
httpGetToFile :: HttpClient -> String -> FilePath -> IO ()
httpGetToFile HttpClient url path = do
  result <- try (withBinaryFile url ReadMode (withBinaryFile path WriteMode . copy))
  either (ioError . userError . describe url) pure result
  where
    copy :: Handle -> Handle -> IO ()
    copy source target = do
      chunk <- BS.hGetSome source 65536
      unless (BS.null chunk) $ do
        BS.hPut target chunk
        copy source target

-- | Read to the end of the stream. 'BS.hGetContents' is no use here: it
-- sizes its buffer from the file, and a response body has no size.
readChunks :: [BS.ByteString] -> Handle -> IO LBS.ByteString
readChunks chunks source = do
  chunk <- BS.hGetSome source 65536
  if BS.null chunk
    then pure (LBS.fromChunks (reverse chunks))
    else readChunks (chunk : chunks) source

-- | The reason of a failure. The file name of the exception is the URL, so
-- the text does not have it.
describe :: String -> IOException -> String
describe url err = case ioe_errno err of
  Just code
    | code > statusErrnoBase && code < statusErrnoBase + 1000 ->
        "HTTP " ++ show (code - statusErrnoBase) ++ " for " ++ hideUrlCredentials url
  _ -> "Failed to get " ++ hideUrlCredentials url ++ ": " ++ show err {ioe_filename = Nothing}

-- | A request with a method, headers, and a body. The wasi:http host of
-- aihc only opens a URL for a read, so this call is not available.
httpRequest :: HttpClient -> BS.ByteString -> String -> [(String, BS.ByteString)] -> BS.ByteString -> IO (Either SomeException (Int, LBS.ByteString))
httpRequest HttpClient _ url _ _ = pure (Left (toException (userError ("HTTP requests other than GET are not available on wasm32-wasip3: " <> hideUrlCredentials url))))

-- | The reason of a failure of 'httpRequest'.
failureReason :: SomeException -> String
failureReason = displayException

-- | Whether a new request can correct a failure of 'httpRequest'.
failureCanPass :: SomeException -> Bool
failureCanPass _ = False
