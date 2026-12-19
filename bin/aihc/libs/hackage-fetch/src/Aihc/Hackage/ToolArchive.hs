-- | Download the release archive of a tool and unpack it.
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
module Aihc.Hackage.ToolArchive
  ( fetchToolArchive,
  )
where

import Aihc.Http (httpGetRelease)
import Codec.Archive.Tar qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Exception (throwIO, try)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Numeric (showHex)
import System.Directory
  ( createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
    removeDirectoryRecursive,
    renameDirectory,
  )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)

-- | Download the archive at the URL, check its SHA-256 digest (in
-- hexadecimal), and unpack its top directory to the destination. If the
-- destination exists, the function does nothing.
fetchToolArchive :: String -> String -> FilePath -> IO ()
fetchToolArchive url digest destination = do
  present <- doesDirectoryExist destination
  if present
    then pure ()
    else do
      answer <- httpGetRelease url
      bytes <- either (\err -> ioError (userError ("Failed to download " <> url <> ": " <> err))) pure answer
      let actual = hexDigest bytes
      if actual /= digest
        then ioError (userError ("The archive " <> url <> " has the SHA-256 digest " <> actual <> ", but aihc expects " <> digest <> "."))
        else unpackTo bytes
  where
    parent = takeDirectory destination
    unpackTo bytes = do
      createDirectoryIfMissing True parent
      scratch <- newScratchDirectory (parent </> ("." <> takeFileName destination <> ".partial")) (0 :: Int)
      Tar.unpack scratch (Tar.read (GZip.decompress bytes))
      entries <- listDirectory scratch
      case entries of
        [top] -> do
          moved <- try (renameDirectory (scratch </> top) destination)
          removeDirectoryRecursive scratch
          case moved of
            Right () -> pure ()
            Left err -> do
              -- A different process moved its copy first.
              done <- doesDirectoryExist destination
              if done then pure () else throwIO (err :: IOError)
        _ -> do
          removeDirectoryRecursive scratch
          ioError (userError ("The archive " <> url <> " does not have exactly one top directory."))
    newScratchDirectory stem number = do
      let candidate = stem <> "-" <> show number
      result <- try (createDirectory candidate)
      case result of
        Right () -> pure candidate
        Left err
          | isAlreadyExistsError err -> newScratchDirectory stem (number + 1)
          | otherwise -> throwIO err

-- | The hexadecimal SHA-256 digest of the bytes.
hexDigest :: LBS.ByteString -> String
hexDigest = concatMap hex . BS.unpack . SHA256.hashlazy
  where
    hex byte = let digits = showHex byte "" in replicate (2 - length digits) '0' <> digits
