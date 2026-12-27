-- | Download the files of a release, and unpack the archive of a tool.
--
-- An archive is a @.tar.gz@ file with one top directory. The caller gives
-- the SHA-256 digest of the archive. If the bytes have a different digest,
-- the function stops with an error and writes nothing.
--
-- The function unpacks the archive into a new directory beside the
-- destination. Then it moves the top directory of the archive to the
-- destination. Thus, a destination that exists always has all the files of
-- the archive. Two processes can download the same tool at the same time.
-- Then the first move wins, and the other process removes its copy.
--
-- The caller can start the tool immediately. While this process unpacks
-- the archive, it has the files open for a write. A different thread can
-- start a child process at that time, such as a C compiler. The child
-- process inherits the open files and keeps them until it ends. Linux does
-- not start a file that a process has open for a write ("Text file busy").
-- A move does not help, because the moved file is the same file. Thus a
-- separate @cp@ process copies the files, and the destination gets the
-- copy. This process never opens the files of the copy.
module Aihc.Hackage.ToolArchive
  ( fetchToolArchive,
    fetchReleaseFile,
    fetchReleaseExecutable,
  )
where

import Aihc.Hackage.Scratch (withScratchDirectory)
import Aihc.Http (httpGetRelease)
import Codec.Archive.Tar qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Exception (throwIO, try)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
    renameDirectory,
  )
import System.FilePath (takeDirectory, (</>))
import System.Process (callProcess)

-- | Download the archive at the URL, check its SHA-256 digest (in
-- hexadecimal), and unpack its top directory to the destination. If the
-- destination exists, the function does nothing.
fetchToolArchive :: String -> String -> FilePath -> IO ()
fetchToolArchive url digest destination = do
  present <- doesDirectoryExist destination
  if present
    then pure ()
    else fetchWithDigest url digest >>= unpackTo
  where
    parent = takeDirectory destination
    unpackTo bytes = do
      createDirectoryIfMissing True parent
      withScratchDirectory parent destination $ \scratch -> do
        Tar.unpack scratch (Tar.read (GZip.decompress bytes))
        entries <- listDirectory scratch
        case entries of
          [top] -> do
            let copy = scratch </> "copy"
            callProcess "cp" ["-R", "-P", "-p", scratch </> top, copy]
            moved <- try (renameDirectory copy destination)
            case moved of
              Right () -> pure ()
              Left err -> do
                -- A different process moved its copy first.
                done <- doesDirectoryExist destination
                if done then pure () else throwIO (err :: IOError)
          _ -> ioError (userError ("The archive " <> url <> " does not have exactly one top directory."))

-- | Download a file of a release. A failure is an 'IOError'.
fetchReleaseFile :: String -> IO LBS.ByteString
fetchReleaseFile url =
  httpGetRelease url
    >>= either (\err -> ioError (userError ("Failed to download " <> url <> ": " <> err))) pure

-- | Download an executable that the release has as a @.gz@ file, check the
-- SHA-256 digest of that file (in hexadecimal), and uncompress it.
fetchReleaseExecutable :: String -> String -> IO LBS.ByteString
fetchReleaseExecutable url digest = GZip.decompress <$> fetchWithDigest url digest

-- | Download a file of a release, and stop with an error if the bytes have
-- a different SHA-256 digest.
fetchWithDigest :: String -> String -> IO LBS.ByteString
fetchWithDigest url digest = do
  bytes <- fetchReleaseFile url
  let actual = hexDigest bytes
  if actual == digest
    then pure bytes
    else ioError (userError ("The file " <> url <> " has the SHA-256 digest " <> actual <> ", but aihc expects " <> digest <> "."))

-- | The hexadecimal SHA-256 digest of the bytes.
hexDigest :: LBS.ByteString -> String
hexDigest = concatMap hex . BS.unpack . SHA256.hashlazy
  where
    hex byte = let digits = showHex byte "" in replicate (2 - length digits) '0' <> digits
