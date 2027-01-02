-- | The patched sources of Hackage releases.
module Aihc.PackagePlan.Release
  ( releaseCabalFile,
    releaseSource,
  )
where

import Aihc.Hackage.Package (Version, showVersion)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.Hackage.Util qualified as HackageUtil
import Aihc.PackagePlan.CoreLibs (publishDirectory, sourceFilesDigest)
import Aihc.PackagePlan.Patch
import Control.Monad (filterM, forM_)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, isNothing)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))

-- | The Cabal file of a release at a revision, with the revision and the
-- patch that aihc applied to it. The lock file has the digest of the
-- original file, so 'writeLock' does not use this function.
releaseCabalFile :: Maybe FilePath -> HackageSource -> String -> Version -> Maybe Int -> IO (Either String (Int, (Maybe BS.ByteString, BS.ByteString)))
releaseCabalFile patchRoot source name version wantedRevision = do
  result <- hackageCabalFile source name version wantedRevision
  patches <- releasePatches patchRoot release
  case (result, patches) of
    (Right (revision, bytes), Just directory) -> do
      found <- releasePatch directory release PatchCabal (hexDigest bytes)
      pure $ case found of
        Nothing -> Right (revision, (Nothing, bytes))
        Just patch ->
          case applyCabalPatch patch bytes of
            Left problem -> Left ("The patch of aihc for the Cabal file of " <> release <> " does not apply: " <> problem)
            Right patched -> Right (revision, (Just patch, patched))
    _ -> pure (fmap (Nothing,) <$> result)
  where
    release = name <> "-" <> showVersion version

-- | The patch directory, if it has patches for the release
-- @NAME-VERSION@.
releasePatches :: Maybe FilePath -> String -> IO (Maybe FilePath)
releasePatches patchRoot release =
  case patchRoot of
    Nothing -> pure Nothing
    Just directory -> do
      exists <- hasReleasePatches directory release
      pure (if exists then Just directory else Nothing)

-- | The source directory of a release, and the digest of its patches. A
-- release with no patch has the directory of the download. A release with a
-- patch has a copy of that directory, and the download does not change. The
-- copy has the patched Cabal file at the revision of the plan. The name of
-- the copy has the digest of the original archive and of the patches, so a
-- changed patch gives a new copy.
releaseSource :: Maybe FilePath -> HackageSource -> String -> Version -> Int -> IO (FilePath, Maybe String)
releaseSource patchRoot source name version revision = do
  original <- hackageDownload source spec
  patches <- releasePatches patchRoot release
  case patches of
    Nothing -> pure (original, Nothing)
    Just directory -> do
      cabal <- releaseCabalFile patchRoot source name version (Just revision)
      (cabalPatch, cabalBytes) <- either failure (pure . snd) cabal
      archive <- hackageArchiveDigest source spec
      archiveDigest <- either (failure . ("The patches need the digest of the release archive. " <>)) pure archive
      sourcePatch <- releasePatch directory release PatchSource archiveDigest
      -- A new revision of a Cabal file has a new digest, and then the patch
      -- does not apply. The message explains the build errors that follow.
      unpatched <- filterM (hasPatchKind directory release) ([PatchCabal | isNothing cabalPatch] <> [PatchSource | isNothing sourcePatch])
      forM_ unpatched $ \kind ->
        hackageMessage source $
          "aihc has a patch for "
            <> release
            <> ", but not for "
            <> case kind of
              PatchCabal -> "revision " <> show revision <> " of its Cabal file"
              PatchSource -> "the archive with the SHA-256 digest " <> archiveDigest
      case catMaybes [cabalPatch, sourcePatch] of
        [] -> pure (original, Nothing)
        _ -> do
          let digest = sourceFilesDigest ([("archive", BS8.pack archiveDigest), ("cabal", cabalBytes)] <> [("source", patch) | Just patch <- [sourcePatch]])
              copyName = release <> "-" <> take 16 digest
              root = hackagePatchedRoot source </> copyName
          publishDirectory root $ \copy -> do
            hackageMessage source ("Applying the patches of aihc to " <> release)
            copySourceTree original copy
            forM_ sourcePatch $ \patch ->
              applySourcePatch patch copy >>= either (failure . ("A patch does not apply. " <>)) pure
            forM_ cabalPatch $ \_ -> do
              cabalFiles <- HackageUtil.findCabalFiles copy
              case cabalFiles of
                [] -> failure ("No .cabal file found under " <> copy)
                files -> BS.writeFile (HackageUtil.chooseBestCabalFile copy files) cabalBytes
          pure (root, Just digest)
  where
    release = name <> "-" <> showVersion version
    spec = PackageSpec {pkgName = name, pkgVersion = showVersion version}
    failure :: String -> IO a
    failure problem = ioError (userError ("Could not patch " <> release <> ": " <> problem))

-- | Copy the files of a source tree. A name that starts with a dot is not a
-- source, such as the marker of the download cache.
copySourceTree :: FilePath -> FilePath -> IO ()
copySourceTree from to = do
  createDirectoryIfMissing True to
  names <- filter (not . isPrefixOf ".") <$> listDirectory from
  forM_ names $ \name -> do
    directory <- doesDirectoryExist (from </> name)
    (if directory then copySourceTree else copyFile) (from </> name) (to </> name)
