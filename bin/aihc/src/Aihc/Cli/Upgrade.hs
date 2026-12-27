-- |
-- Module      : Aihc.Cli.Upgrade
-- Description : The command that installs a release of aihc
--
-- The command keeps each version in its own file, such as @aihc-1.4.0@.
-- The symbolic link @aihc@ in the same directory selects the version. The
-- directory is the one of the executable that runs. With a different
-- directory, the order of @PATH@ would select the version.
--
-- The install instructions write a plain file @aihc@. The first upgrade
-- keeps that file under the name of its version.
--
-- The file @SHA256SUMS@ of a release gives its version and its digests.
-- Thus the command does not use the GitHub API, which has a rate limit.
module Aihc.Cli.Upgrade
  ( runUpgrade,
    releaseInSums,
    packageManagerAdvice,
    addVersion,
    selectVersion,
  )
where

import Aihc.Cli.Hackage (releaseExecutableFetch, releaseFileFetch)
import Aihc.Cli.Options (UpgradeOptions (..))
import Aihc.Hackage.Package (Version, parseVersionString, showVersion)
import Aihc.Native (hostNativeTarget, renderNativeTarget)
import Aihc.Version (aihcVersion)
import Control.Exception (IOException, onException, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.List (isPrefixOf, sort, stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import System.Directory (canonicalizePath, copyFile, doesFileExist, doesPathExist, getPermissions, listDirectory, pathIsSymbolicLink, removeFile, writable)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (splitDirectories, takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, rename, setFileMode)
import System.Posix.Types (FileMode)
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
  path <- getExecutablePath
  let directory = takeDirectory path
      new = showVersion version
      -- The user can select an older release.
      isNewer = maybe (maybe True (version >) current) (const (Just version /= current)) (upgradeToVersion options)
      nothingToDo = putStrLn ("aihc " <> aihcVersion <> " is " <> maybe "the latest release." (const "already installed.") (upgradeToVersion options))
  -- The user can start a version that the link does not select, for example
  -- with @aihc-1.4.0 upgrade@. Then the link must change, also if this
  -- version is the wanted one.
  selected <- isSelected directory path
  if upgradeCheckOnly options
    then if isNewer then putStrLn ("aihc " <> new <> " is available. This is aihc " <> aihcVersion <> ".") else nothingToDo
    else
      if not isNewer && (selected || Just version /= current)
        then nothingToDo
        else do
          checkDirectory path
          present <- executableVersion (directory </> versionedName new)
          when (present /= Just new) $ do
            putStrLn ("Downloading aihc " <> new <> "...")
            bytes <- fetchExecutable (downloadUrl version (executableName version target)) digest
            mode <- fileMode <$> getFileStatus path
            addVersion directory mode new bytes
          selectVersion directory new
          putStrLn ((directory </> linkName) <> " is now aihc " <> new <> ".")
          others <- otherVersions directory version
          unless (null others) $
            putStrLn ("Other versions in " <> directory <> ": " <> unwords others <> ". You can delete the files that you do not need.")
  where
    current = parseVersionString aihcVersion
    -- Find each reason that prevents the upgrade before the long download.
    checkDirectory path = do
      maybe (pure ()) (\advice -> failWith ("A package manager installed " <> path <> ". " <> advice)) (packageManagerAdvice path)
      -- Linux gives a path that does not exist if the file was removed.
      present <- doesFileExist path
      unless present $ failWith ("The executable " <> path <> " does not exist.")
      permissions <- getPermissions (takeDirectory path)
      unless (writable permissions) $
        failWith ("You cannot write to " <> takeDirectory path <> ". Run this command: " <> showCommandForUser "sudo" (path : "upgrade" : versionArguments))
    versionArguments = maybe [] (\version -> ["--version", showVersion version]) (upgradeToVersion options)
    isSelected directory path = do
      let link = directory </> linkName
      present <- doesPathExist link
      if present then (==) <$> canonicalizePath link <*> canonicalizePath path else pure False

-- | The files of the other versions in the directory, the oldest first.
otherVersions :: FilePath -> Version -> IO [FilePath]
otherVersions directory version = do
  names <- listDirectory directory
  let versions = mapMaybe (\name -> stripPrefix "aihc-" name >>= parseVersionString) names
  pure (map (versionedName . showVersion) (sort (filter (/= version) versions)))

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

-- | The name of the link that selects a version.
linkName :: FilePath
linkName = "aihc"

-- | The name of the executable of a version.
versionedName :: String -> FilePath
versionedName version = "aihc-" <> version

-- | Write the executable of a version to its own file in the directory. The
-- new executable must first start and print its version. If a step fails,
-- the files of the directory do not change.
addVersion :: FilePath -> FileMode -> String -> LBS.ByteString -> IO ()
addVersion directory mode version bytes =
  withNewFile directory (directory </> versionedName version) $ \new -> do
    LBS.writeFile new bytes
    setFileMode new (mode .&. 0o777)
    actual <- executableVersion new
    unless (actual == Just version) $
      failWith ("The new executable does not start as aihc " <> version <> ", so the upgrade stops.")

-- | Make the link @aihc@ select a version that is in the directory. If
-- @aihc@ is a plain file, the function first keeps it as the file of its
-- version. The link changes in one step, so @aihc@ always exists.
selectVersion :: FilePath -> String -> IO ()
selectVersion directory version = do
  present <- doesPathExist link
  plain <- if present then not <$> pathIsSymbolicLink link else pure False
  when plain $ do
    old <- executableVersion link >>= maybe (failWith ("The file " <> link <> " is not an executable of aihc. Move it, and then run the upgrade again.")) pure
    let kept = directory </> versionedName old
    keptPresent <- doesPathExist kept
    -- A copy operates on each file system, and also if a different user
    -- owns the file. A hard link does not.
    unless keptPresent $ withNewFile directory kept (copyFile link)
  withNewFile directory link $ \new -> do
    removeFile new
    createSymbolicLink (versionedName version) new
  where
    link = directory </> linkName

-- | Make a file under a temporary name in the directory, and then move it
-- to its final name in one step. If the action fails, remove the file.
withNewFile :: FilePath -> FilePath -> (FilePath -> IO ()) -> IO ()
withNewFile directory path action = do
  (new, handle) <- openBinaryTempFile directory ".aihc-upgrade"
  hClose handle
  (action new >> rename new path) `onException` (try (removeFile new) :: IO (Either IOException ()))

-- | The version that an executable of aihc prints. The result is 'Nothing'
-- if the file does not exist, does not start, or is not aihc.
executableVersion :: FilePath -> IO (Maybe String)
executableVersion path = do
  result <- try (readProcessWithExitCode path ["--version"] "")
  pure $ case result of
    Right (ExitSuccess, output, _) | first : _ <- lines output -> stripPrefix "aihc " first
    Right _ -> Nothing
    Left (_ :: IOException) -> Nothing

releasesUrl :: String
releasesUrl = "https://github.com/ai-haskell-compiler/aihc/releases/"

downloadUrl :: Version -> String -> String
downloadUrl version file = releasesUrl <> "download/v" <> showVersion version <> "/" <> file

executableName :: Version -> String -> String
executableName version target = "aihc-" <> showVersion version <> "-" <> target <> ".gz"

failWith :: String -> IO a
failWith = ioError . userError
