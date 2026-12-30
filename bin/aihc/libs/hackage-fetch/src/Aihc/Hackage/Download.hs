-- | Download Hackage packages into the local cache.
--
-- The marker file @.complete@ in the directory of an unpacked release
-- holds the SHA-256 digest of the release archive, in hexadecimal. A lock
-- file records this digest, so that Nix can fetch the same archive. A
-- marker from an earlier aihc is empty.
--
-- Two processes can download the same release at the same time. Each
-- process unpacks the archive into its own new directory and writes the
-- marker there. Then it moves the directory to its final name. Thus, a
-- directory with a marker always has all the files of the release.
module Aihc.Hackage.Download
  ( downloadPackageWithOptions,
    archiveDigestWithOptions,
    unpackRelease,
    DownloadOptions (..),
    defaultDownloadOptions,
  )
where

import Aihc.Hackage.Cache (HackageCache (..))
import Aihc.Hackage.FileLock (withFileLock)
import Aihc.Hackage.Scratch (withScratchDirectory)
import Aihc.Hackage.Types (PackageSpec (..), formatPackage)
import Aihc.Http (HttpClient, httpGet)
import Codec.Archive.Tar qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Exception (throwIO, try)
import Control.Monad (unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isHexDigit, isSpace)
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    renameDirectory,
    renameFile,
  )
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Options for downloading a package.
data DownloadOptions = DownloadOptions
  { -- | The cache that holds the unpacked releases.
    downloadCache :: !HackageCache,
    downloadClient :: !HttpClient,
    downloadVerbose :: !Bool,
    downloadAllowNetwork :: !Bool,
    -- | Show a progress message. A caller with a live progress display
    -- gives a function that writes above it.
    downloadMessage :: String -> IO ()
  }

-- | Default download options into the cache: verbose, network allowed.
defaultDownloadOptions :: HttpClient -> HackageCache -> DownloadOptions
defaultDownloadOptions client cache =
  DownloadOptions
    { downloadCache = cache,
      downloadClient = client,
      downloadVerbose = True,
      downloadAllowNetwork = True,
      downloadMessage = hPutStrLn stderr
    }

-- | Download a package with the given options.
downloadPackageWithOptions :: DownloadOptions -> PackageSpec -> IO FilePath
downloadPackageWithOptions opts pkg = do
  let cacheDir = hackageDownloadDir (downloadCache opts)
      pkgDir = cacheDir </> formatPackage pkg
      markerFile = pkgDir </> ".complete"
  markerExists <- doesFileExist markerFile
  if markerExists
    then pure pkgDir
    else
      if not (downloadAllowNetwork opts)
        then ioError (userError ("Package missing from cache in offline mode: " ++ formatPackage pkg))
        else do
          createDirectoryIfMissing True cacheDir
          when (downloadVerbose opts) $
            downloadMessage opts ("Downloading " ++ formatPackage pkg ++ " from Hackage...")
          tarballBytes <- httpGet (downloadClient opts) (archiveUrl pkg)
          case tarballBytes of
            Left err -> ioError (userError ("Failed to download " ++ formatPackage pkg ++ ": " ++ err))
            Right lbs -> unpackRelease cacheDir (formatPackage pkg) lbs

-- | Unpack a release archive into the directory with the name of the
-- release in the cache directory, and return the path of that directory.
-- The cache directory must exist.
--
-- If a different process has a complete directory there first, the
-- function uses that directory and changes none of its files. A directory
-- without a marker is from an earlier aihc that stopped before the end.
-- The function replaces it.
unpackRelease :: FilePath -> String -> LBS.ByteString -> IO FilePath
unpackRelease cacheDir release archive =
  withScratchDirectory cacheDir release $ \scratch -> do
    let unpacked = scratch </> release
    Tar.unpack scratch (Tar.read (GZip.decompress archive))
    present <- doesDirectoryExist unpacked
    if present
      then writeFile (unpacked </> ".complete") (archiveDigest archive)
      else ioError (userError ("The archive of " ++ release ++ " has no directory " ++ release))
    moved <- moveRelease unpacked
    case moved of
      Right () -> pure ()
      Left _ -> replaceIncomplete scratch unpacked
    pure releaseDir
  where
    releaseDir = cacheDir </> release
    marker = releaseDir </> ".complete"
    -- The move fails if the final directory has files.
    moveRelease :: FilePath -> IO (Either IOError ())
    moveRelease unpacked = try (renameDirectory unpacked releaseDir)
    -- The lock stops a second process between the check of the marker and
    -- the move. Without it, that process can move a directory away that
    -- the first process completed after the check.
    replaceIncomplete scratch unpacked =
      withFileLock (cacheDir </> ("." ++ release ++ ".lock")) $ do
        complete <- doesFileExist marker
        unless complete $ do
          occupied <- doesDirectoryExist releaseDir
          when occupied $ renameDirectory releaseDir (scratch </> "incomplete")
          moved <- moveRelease unpacked
          case moved of
            Right () -> pure ()
            Left err -> do
              -- A process that found no directory does not take the lock.
              -- It can move its complete directory here first.
              done <- doesFileExist marker
              unless done (throwIO err)

-- | The SHA-256 digest of the release archive of a downloaded package, in
-- hexadecimal. The digest comes from the marker file. If the marker is
-- empty, the function downloads the archive again to get the digest, but
-- only when the options allow the network.
archiveDigestWithOptions :: DownloadOptions -> PackageSpec -> IO (Either String String)
archiveDigestWithOptions opts pkg = do
  pkgDir <- downloadPackageWithOptions opts pkg
  let markerFile = pkgDir </> ".complete"
  -- Read strictly, because the marker can be replaced below.
  recorded <- trim . BS8.unpack <$> BS.readFile markerFile
  if isDigest recorded
    then pure (Right recorded)
    else
      if not (downloadAllowNetwork opts)
        then pure (Left ("The download cache has no archive digest for " ++ formatPackage pkg ++ " in offline mode"))
        else do
          tarballBytes <- httpGet (downloadClient opts) (archiveUrl pkg)
          case tarballBytes of
            Left err -> pure (Left ("Failed to download " ++ formatPackage pkg ++ ": " ++ err))
            Right lbs -> do
              let digest = archiveDigest lbs
              -- A move replaces the marker in one step, so a different
              -- process never reads a part of the digest.
              withScratchDirectory (hackageDownloadDir (downloadCache opts)) (formatPackage pkg) $ \scratch -> do
                writeFile (scratch </> "digest") digest
                renameFile (scratch </> "digest") markerFile
              pure (Right digest)
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    isDigest text = length text == 64 && all isHexDigit text

archiveUrl :: PackageSpec -> String
archiveUrl pkg =
  "https://hackage.haskell.org/package/"
    ++ formatPackage pkg
    ++ "/"
    ++ formatPackage pkg
    ++ ".tar.gz"

-- | The hexadecimal SHA-256 digest of the bytes.
archiveDigest :: LBS.ByteString -> String
archiveDigest = concatMap hex . BS.unpack . SHA256.hashlazy
  where
    hex byte = let digits = showHex byte "" in replicate (2 - length digits) '0' ++ digits
