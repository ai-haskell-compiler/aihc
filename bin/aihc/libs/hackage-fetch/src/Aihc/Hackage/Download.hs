-- | Download Hackage packages into the local cache.
--
-- The marker file @.complete@ in the directory of an unpacked release
-- holds the SHA-256 digest of the release archive, in hexadecimal. A lock
-- file records this digest, so that Nix can fetch the same archive. A
-- marker from an earlier aihc is empty.
module Aihc.Hackage.Download
  ( downloadPackageWithOptions,
    archiveDigestWithOptions,
    DownloadOptions (..),
    defaultDownloadOptions,
  )
where

import Aihc.Hackage.Cache (HackageCache (..))
import Aihc.Hackage.Types (PackageSpec (..), formatPackage)
import Aihc.Http (httpGet)
import Codec.Archive.Tar qualified as Tar
import Codec.Compression.GZip qualified as GZip
import Control.Monad (when)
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
    removeDirectoryRecursive,
  )
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Options for downloading a package.
data DownloadOptions = DownloadOptions
  { -- | The cache that holds the unpacked releases.
    downloadCache :: !HackageCache,
    downloadVerbose :: !Bool,
    downloadAllowNetwork :: !Bool,
    -- | Show a progress message. A caller with a live progress display
    -- gives a function that writes above it.
    downloadMessage :: String -> IO ()
  }

-- | Default download options into the cache: verbose, network allowed.
defaultDownloadOptions :: HackageCache -> DownloadOptions
defaultDownloadOptions cache =
  DownloadOptions
    { downloadCache = cache,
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
          tarballBytes <- httpGet (archiveUrl pkg)
          case tarballBytes of
            Left err -> ioError (userError ("Failed to download " ++ formatPackage pkg ++ ": " ++ err))
            Right lbs -> do
              let entries = Tar.read (GZip.decompress lbs)
              pkgDirExists <- doesDirectoryExist pkgDir
              when pkgDirExists $ removeDirectoryRecursive pkgDir
              Tar.unpack cacheDir entries
              writeFile markerFile (archiveDigest lbs)
              pure pkgDir

-- | The SHA-256 digest of the release archive of a downloaded package, in
-- hexadecimal. The digest comes from the marker file. If the marker is
-- empty, the function downloads the archive again to get the digest, but
-- only when the options allow the network.
archiveDigestWithOptions :: DownloadOptions -> PackageSpec -> IO (Either String String)
archiveDigestWithOptions opts pkg = do
  pkgDir <- downloadPackageWithOptions opts pkg
  let markerFile = pkgDir </> ".complete"
  -- Read strictly, because the marker can be written again below.
  recorded <- trim . BS8.unpack <$> BS.readFile markerFile
  if isDigest recorded
    then pure (Right recorded)
    else
      if not (downloadAllowNetwork opts)
        then pure (Left ("The download cache has no archive digest for " ++ formatPackage pkg ++ " in offline mode"))
        else do
          tarballBytes <- httpGet (archiveUrl pkg)
          case tarballBytes of
            Left err -> pure (Left ("Failed to download " ++ formatPackage pkg ++ ": " ++ err))
            Right lbs -> do
              let digest = archiveDigest lbs
              writeFile markerFile digest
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
