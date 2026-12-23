-- |
-- Module      : Aihc.PackagePlan.Patch
-- Description : The patches that aihc applies to Hackage releases
--
-- Some Hackage releases need the internals of GHC in a few places. aihc has
-- a small patch for such a release. The patch directory has one directory
-- for each release that has patches, for example
-- @ghc-lib-parser-9.12.3.20251228@. Its files are unified diffs:
--
-- * @cabal-DIGEST.patch@ changes the Cabal file with the SHA-256 digest.
-- * @source-DIGEST.patch@ changes the files of the release archive with the
--   SHA-256 digest. It does not change the Cabal file.
--
-- The two are separate, because the solver reads the Cabal file at its
-- newest revision and does not have the archive. The digest makes sure that
-- a patch applies only to the contents it was written for. Thus the
-- application of a patch is exact: each line of a hunk must be at the line
-- number that the hunk gives.
module Aihc.PackagePlan.Patch
  ( PatchKind (..),
    releasePatch,
    hasReleasePatches,
    hasPatchKind,
    applyCabalPatch,
    applySourcePatch,
    hexDigest,
  )
where

import Control.Monad (foldM, unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (</>))

-- | What a patch changes.
data PatchKind
  = PatchCabal
  | PatchSource

-- | The changes of one file. An absent path is @\/dev\/null@.
data FilePatch = FilePatch
  { patchOld :: !(Maybe FilePath),
    patchNew :: !(Maybe FilePath),
    patchHunks :: ![Hunk]
  }

-- | The number of lines before the hunk in the old file, and the lines of
-- the hunk. A line includes its newline character.
data Hunk = Hunk !Int ![Line]

data Line
  = Context !BS.ByteString
  | Removed !BS.ByteString
  | Added !BS.ByteString

-- | Whether the patch directory has patches for the release @NAME-VERSION@.
hasReleasePatches :: FilePath -> String -> IO Bool
hasReleasePatches directory release = doesDirectoryExist (directory </> release)

-- | Whether a release with patches has a patch of the kind, for any digest.
hasPatchKind :: FilePath -> String -> PatchKind -> IO Bool
hasPatchKind directory release kind = any (patchPrefix kind `isPrefixOf`) <$> listDirectory (directory </> release)

patchPrefix :: PatchKind -> String
patchPrefix kind =
  case kind of
    PatchCabal -> "cabal-"
    PatchSource -> "source-"

-- | The patch of the release @NAME-VERSION@ for the contents with the
-- digest, if there is one.
releasePatch :: FilePath -> String -> PatchKind -> String -> IO (Maybe BS.ByteString)
releasePatch directory release kind digest = do
  exists <- doesFileExist path
  if exists then Just <$> BS.readFile path else pure Nothing
  where
    path = directory </> release </> (patchPrefix kind <> digest <> ".patch")

-- | Apply the patch of a Cabal file to its contents.
applyCabalPatch :: BS.ByteString -> BS.ByteString -> Either String BS.ByteString
applyCabalPatch patch contents = do
  files <- parsePatch patch
  case files of
    [FilePatch (Just _) (Just _) hunks] -> applyHunks hunks contents
    _ -> Left "the patch of a Cabal file must change one file"

-- | Apply the patch of a release archive to the files under the directory.
applySourcePatch :: BS.ByteString -> FilePath -> IO (Either String ())
applySourcePatch patch root =
  case parsePatch patch of
    Left problem -> pure (Left problem)
    Right files -> foldM (\result file -> either (pure . Left) (const (applyFile file)) result) (Right ()) files
  where
    applyFile file = do
      old <- maybe (pure (Right BS.empty)) readOld (patchOld file)
      case old >>= applyHunks (patchHunks file) of
        Left problem -> pure (Left (fromMaybe "/dev/null" (patchOld file) <> ": " <> problem))
        Right contents -> do
          mapM_ (removeFile . (root </>)) (patchOld file)
          mapM_ (writeNew contents) (patchNew file)
          pure (Right ())
    readOld path = do
      exists <- doesFileExist (root </> path)
      if exists then Right <$> BS.readFile (root </> path) else pure (Left "the file does not exist")
    writeNew contents path = do
      createDirectoryIfMissing True (takeDirectory (root </> path))
      BS.writeFile (root </> path) contents

-- | Read a unified diff. The text before the first file and between two
-- files is a comment.
parsePatch :: BS.ByteString -> Either String [FilePatch]
parsePatch = files . splitLines
  where
    files (old : new : rest)
      | Just oldName <- BS.stripPrefix "--- " old,
        Just newName <- BS.stripPrefix "+++ " new = do
          oldPath <- filePath oldName
          newPath <- filePath newName
          (parsed, rest') <- hunks rest
          when (null parsed) (Left "a file of the patch has no hunk")
          (FilePatch oldPath newPath parsed :) <$> files rest'
    files (_ : rest) = files rest
    files [] = Right []

    -- The first component of a path is the @a@ or @b@ of the diff. A time
    -- can follow the path after a tab.
    filePath text
      | name == "/dev/null" = Right Nothing
      | (_ : path@(_ : _)) <- splitDirectories name,
        not (isAbsolute name),
        ".." `notElem` path =
          Right (Just (foldr1 (</>) path))
      | otherwise = Left ("the patch has an incorrect path: " <> name)
      where
        name = BS8.unpack (BS8.takeWhile (`notElem` ("\t\r\n" :: String)) text)

    hunks (header : rest)
      | "@@ " `BS.isPrefixOf` header = do
          (oldStart, oldCount, newCount) <- maybe (Left ("the patch has an incorrect hunk: " <> BS8.unpack header)) Right (hunkHeader header)
          (body, rest') <- hunkLines oldCount newCount rest
          -- The start of a hunk with no old line is the line before it.
          let before = if oldCount == 0 then oldStart else oldStart - 1
          (more, rest'') <- hunks rest'
          pure (Hunk before body : more, rest'')
    hunks rest = Right ([], rest)

    hunkHeader header =
      case BS8.words header of
        (_ : old : new : _) -> do
          (oldStart, oldCount) <- range "-" old
          (_, newCount) <- range "+" new
          pure (oldStart, oldCount, newCount)
        _ -> Nothing
    range sign text = do
      (start, rest) <- BS8.readInt =<< BS.stripPrefix sign text
      case BS8.uncons rest of
        Nothing -> Just (start, 1)
        Just (',', count) | Just (value, "") <- BS8.readInt count -> Just (start, value)
        _ -> Nothing

    hunkLines :: Int -> Int -> [BS.ByteString] -> Either String ([Line], [BS.ByteString])
    hunkLines 0 0 rest = Right ([], rest)
    hunkLines old new (line : rest) = do
      let (contents, rest') = case rest of
            (marker : after) | "\\" `BS.isPrefixOf` marker -> (BS8.dropWhileEnd (== '\n') (BS.drop 1 line), after)
            _ -> (BS.drop 1 line, rest)
          continue constructor old' new'
            | old' < 0 || new' < 0 = Left "a hunk has more lines than its header gives"
            | otherwise = do
                (more, after) <- hunkLines old' new' rest'
                pure (constructor contents : more, after)
      case BS8.uncons line of
        Just (' ', _) -> continue Context (old - 1) (new - 1)
        Just ('-', _) -> continue Removed (old - 1) new
        Just ('+', _) -> continue Added old (new - 1)
        _ -> Left ("a hunk has an incorrect line: " <> BS8.unpack line)
    hunkLines _ _ [] = Left "a hunk has fewer lines than its header gives"

applyHunks :: [Hunk] -> BS.ByteString -> Either String BS.ByteString
applyHunks patches = fmap BS.concat . go 0 patches . splitLines
  where
    go _ [] rest = Right rest
    go position (Hunk before body : more) rest = do
      let (kept, rest') = splitAt (before - position) rest
      unless (length kept == before - position) (Left ("no line " <> show before))
      (changed, after, position') <- hunk before body rest'
      ((kept <> changed) <>) <$> go position' more after
    hunk position [] rest = Right ([], rest, position)
    hunk position (line : body) rest =
      case line of
        Added text -> do
          (changed, after, end) <- hunk position body rest
          pure (text : changed, after, end)
        Context text -> do
          remaining <- expect position text rest
          (changed, after, end) <- hunk (position + 1) body remaining
          pure (text : changed, after, end)
        Removed text -> expect position text rest >>= hunk (position + 1) body
    expect position text rest =
      case rest of
        (found : remaining) | found == text -> Right remaining
        _ -> Left ("line " <> show (position + 1) <> " is not the line of the patch")

-- | The lines of the text, each with its newline character.
splitLines :: BS.ByteString -> [BS.ByteString]
splitLines text
  | BS.null text = []
  | otherwise =
      let (line, rest) = BS8.break (== '\n') text
       in if BS.null rest then [line] else BS.snoc line 10 : splitLines (BS.drop 1 rest)

-- | The SHA-256 digest of the bytes in hexadecimal.
hexDigest :: BS.ByteString -> String
hexDigest = concatMap hexByte . BS.unpack . SHA256.hash
  where
    hexByte byte = let digits = showHex byte "" in replicate (2 - length digits) '0' <> digits
