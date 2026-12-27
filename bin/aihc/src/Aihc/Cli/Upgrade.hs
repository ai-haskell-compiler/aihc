-- |
-- Module      : Aihc.Cli.Upgrade
-- Description : The command that replaces aihc with a release
--
-- The command replaces the executable that runs, at its real path. It does
-- not write a second copy to a different directory, because the order of
-- @PATH@ would then select the version that the user gets.
--
-- The file @SHA256SUMS@ of a release gives its version and its digests.
-- Thus the command does not use the GitHub API, which has a rate limit.
module Aihc.Cli.Upgrade
  ( runUpgrade,
    releaseInSums,
    packageManagerAdvice,
    replaceExecutable,
  )
where

import Aihc.Cli.Hackage (releaseExecutableFetch, releaseFileFetch)
import Aihc.Cli.Options (UpgradeOptions (..))
import Aihc.Hackage.Package (Version, parseVersionString, showVersion)
import Aihc.Native (hostNativeTarget, renderNativeTarget)
import Aihc.Version (aihcVersion)
import Control.Exception (onException)
import Control.Monad (unless)
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (listToMaybe)
import System.Directory (doesFileExist, getPermissions, removeFile, renameFile, writable)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (splitDirectories, takeDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Process (readProcessWithExitCode, showCommandForUser)

runUpgrade :: UpgradeOptions -> IO ()
runUpgrade options = do
  (fetchFile, fetchExecutable) <-
    maybe (failWith "This aihc has no network code, so it cannot download a release.") pure $
      (,) <$> releaseFileFetch <*> releaseExecutableFetch
  target <- maybe (failWith "aihc has no release for this host.") (pure . renderNativeTarget) hostNativeTarget
  let sumsUrl = case upgradeToVersion options of
        Nothing -> releasesUrl <> "latest/download/SHA256SUMS"
        Just version -> downloadUrl version "SHA256SUMS"
  sums <- fetchFile sumsUrl
  (version, digest) <-
    maybe (failWith ("The file " <> sumsUrl <> " has no executable for " <> target <> ".")) pure $
      releaseInSums target (LBS8.unpack sums)
  let new = showVersion version
      isWanted = case upgradeToVersion options of
        -- The user can select an older release.
        Just _ -> Just version /= current
        Nothing -> maybe True (version >) current
  if not isWanted
    then putStrLn ("aihc " <> aihcVersion <> " is " <> maybe "the latest release." (const "already installed.") (upgradeToVersion options))
    else
      if upgradeCheckOnly options
        then putStrLn ("aihc " <> new <> " is available. This is aihc " <> aihcVersion <> ".")
        else do
          path <- getExecutablePath
          checkReplaceable path
          putStrLn ("Downloading aihc " <> new <> "...")
          bytes <- fetchExecutable (downloadUrl version (executableName version target)) digest
          replaceExecutable path new bytes
          putStrLn ("Replaced aihc " <> aihcVersion <> " with aihc " <> new <> " in " <> path <> ".")
  where
    current = parseVersionString aihcVersion
    -- Find each reason that prevents the upgrade before the long download.
    checkReplaceable path = do
      maybe (pure ()) (\advice -> failWith ("A package manager installed " <> path <> ". " <> advice)) (packageManagerAdvice path)
      -- Linux gives a path that does not exist if the file was removed.
      present <- doesFileExist path
      unless present $ failWith ("The executable " <> path <> " does not exist.")
      permissions <- getPermissions (takeDirectory path)
      unless (writable permissions) $
        failWith ("You cannot write to " <> takeDirectory path <> ". Run this command: " <> showCommandForUser "sudo" (path : "upgrade" : versionArguments))
    versionArguments = maybe [] (\version -> ["--version", showVersion version]) (upgradeToVersion options)

-- | The version and the SHA-256 digest of the compressed executable for a
-- target, from the text of a @SHA256SUMS@ file.
releaseInSums :: String -> String -> Maybe (Version, String)
releaseInSums target sums =
  listToMaybe
    [ (version, digest)
    | [digest, name] <- map words (lines sums),
      Just rest <- [stripPrefix "aihc-" name],
      Just versionText <- [stripSuffix ("-" <> target <> ".gz") rest],
      Just version <- [parseVersionString versionText]
    ]
  where
    stripSuffix suffix = fmap reverse . stripPrefix (reverse suffix) . reverse

-- | The instruction for the user if a package manager owns the executable
-- at this real path. A replacement would then make the records of the
-- package manager incorrect.
packageManagerAdvice :: FilePath -> Maybe String
packageManagerAdvice path
  | ["/", "nix", "store"] `isPrefixOf` directories = Just "Use Nix to upgrade it."
  | "Cellar" `elem` directories = Just "Run this command: brew upgrade aihc"
  | directories == ["/", "usr", "bin"] = Just "Use the package manager of your system to upgrade it, for example dnf or apt."
  | otherwise = Nothing
  where
    directories = splitDirectories (takeDirectory path)

-- | Replace the executable at the path with the bytes of the given version.
-- The new file is in the same directory, so the move replaces the old file
-- in one step. The new executable must first start and print its version.
-- If a step fails, the old executable does not change.
replaceExecutable :: FilePath -> String -> LBS.ByteString -> IO ()
replaceExecutable path version bytes = do
  mode <- fileMode <$> getFileStatus path
  (new, handle) <- openBinaryTempFile (takeDirectory path) ".aihc-upgrade"
  flip onException (hClose handle >> removeFile new) $ do
    LBS.hPut handle bytes
    hClose handle
    setFileMode new (mode .&. 0o777)
    (status, output, errors) <- readProcessWithExitCode new ["--version"] ""
    unless (status == ExitSuccess && take 1 (lines output) == ["aihc " <> version]) $
      failWith ("The new executable does not start correctly, so the upgrade stops. Its output is: " <> output <> errors)
    renameFile new path

releasesUrl :: String
releasesUrl = "https://github.com/ai-haskell-compiler/aihc/releases/"

downloadUrl :: Version -> String -> String
downloadUrl version file = releasesUrl <> "download/v" <> showVersion version <> "/" <> file

executableName :: Version -> String -> String
executableName version target = "aihc-" <> showVersion version <> "-" <> target <> ".gz"

failWith :: String -> IO a
failWith = ioError . userError
