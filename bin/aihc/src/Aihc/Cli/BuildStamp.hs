{-# LANGUAGE OverloadedStrings #-}

-- | Records of what a build directory holds, so that the next build can
-- reuse an artifact without reading it.
--
-- A local package builds in place. Every unit of the package writes a stamp
-- beside its artifacts: the digests of the inputs it was built from, the
-- digests of the artifacts it wrote, and the size and content digest of
-- each artifact file. A later build compares the recorded inputs with the
-- digests it has in hand for the same unit, checks that the artifact files
-- are the ones the stamp describes, and reuses them on a match.
--
-- A stamp is a part of the store, and two builds of the same plan must
-- write the same bytes. Thus a stamp records no modification time and no
-- path that names the build directory, the store, or the package source.
-- A path is relative to one of those roots, see 'StampBase'. The build
-- root also has one table with the digest of each file that the stamps of
-- its packages name, see 'FileDigests'. The table records the size and the
-- modification time of each file when its digest was taken, so that a
-- later check reads a file again only when that file changed. The files of
-- a store package that builds are not in the table: nothing checks the
-- stamps of a store package, because the store never builds an entry again
-- in place.
--
-- A package writes one 'PackageDigests' record next to its manifest so that a
-- consumer learns the digests of its interfaces without encoding them again.
module Aihc.Cli.BuildStamp
  ( FileStamp (..),
    StampBase (..),
    StampRoots (..),
    FileDigests,
    fileState,
    newFileDigests,
    saveFileDigests,
    newStampRoots,
    ResolveStamp (..),
    UnitStamp (..),
    BackendStamp (..),
    PackageDigests (..),
    ModuleDigests (..),
    TypeDigests (..),
    VisibleFacts,
    visibleFact,
    visibleDigests,
    packageDigestsPath,
    readStamp,
    writeStamp,
    writeRecord,
    stampFiles,
    stampExternalFiles,
    stampedPath,
    storeEntryName,
    UsedPackages,
    usedPackages,
    fileOfUsedPackage,
    bytesDigest,
    filesMatchStamps,
    rememberFileDigest,
    knownFileDigest,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborText, decodeCbor, encodeCbor, expectArray, getText, (<*!>))
import Aihc.Cli.ArtifactCache (hashField)
import Aihc.Cli.Sha256 qualified as SHA256
import Aihc.Util.Parallel (parallelMapIO)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM, forM_, unless, (<$!>))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf, partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath (joinPath, splitDirectories, takeDirectory, takeFileName, (</>))
import System.Posix.Files (FileStatus, fileSize, getFileStatus, isRegularFile, modificationTimeHiRes)

-- | The identity of an artifact file as the stamp saw it: where it is, its
-- size, and the SHA-256 digest of its bytes.
data FileStamp = FileStamp
  { fileStampBase :: !StampBase,
    -- | The path relative to the root of the base, or an absolute path
    -- for 'BaseAbsolute'.
    fileStampPath :: !Text,
    fileStampSize :: !Integer,
    fileStampDigest :: !Text
  }
  deriving (Eq, Show)

-- | The root that the path of a 'FileStamp' is relative to.
data StampBase
  = -- | The build directory of the package.
    BasePackage
  | -- | The directory that holds the build directory of the package. For a
    -- store package, it is the store root. For a local package, it is the
    -- build root, with the other local packages and the configure outputs.
    BaseSiblings
  | -- | The store root of the target.
    BaseStore
  | -- | The source directory of the package.
    BaseSource
  | -- | No root: a file outside every root, such as a system header.
    BaseAbsolute
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The roots of the paths in the stamps of one package, and what the
-- package build knows about the files it stamped.
data StampRoots = StampRoots
  { stampRootPackage :: !FilePath,
    stampRootSiblings :: !FilePath,
    -- | Directories that hold paths of 'BaseSiblings' too: the staging
    -- directory of a store package, whose dependencies move from there to
    -- the store root when the install ends.
    stampRootSiblingAliases :: ![FilePath],
    stampRootStore :: !FilePath,
    -- | The staging directory of the install, if it has one. It holds the
    -- store packages that the install builds, until it publishes them to
    -- the store root. Thus its paths are paths of 'BaseStore' too. The
    -- install makes the directory when it builds its first store package,
    -- which can be after the roots are made.
    stampRootStaging :: !(IO (Maybe FilePath)),
    stampRootSource :: !FilePath,
    -- | The digests of the files that the install knows.
    stampRootsDigests :: !FileDigests
  }

-- | The size, the modification time in nanoseconds, and the digest of a
-- file.
data FileTime = FileTime !Integer !Int64 !Text
  deriving (Eq, Show)

-- | The digests of the files that an install knows. A file that many units
-- name, such as a header or an optimizer interface, is then read only one
-- time.
--
-- An entry is correct only while the file keeps its size and its
-- modification time. Thus each use of an entry compares them with the file.
data FileDigests = FileDigests
  { -- | The file that keeps the table for the next build, if there is one.
    digestsPath :: !(Maybe FilePath),
    -- | The table of an earlier build, by absolute path. The paths of a
    -- build have a long common prefix, and a comparison of two keys reads
    -- all of it. Thus the keys are texts and not strings.
    digestsRecorded :: !(Map.Map Text FileTime),
    -- | The state of the file when the install read the table.
    digestsReadState :: !(Maybe (Integer, Int64)),
    -- | The entries that this install made, by absolute path.
    digestsKnown :: !(IORef (Map.Map Text FileTime)),
    -- | The size and the digest of the store files that this install
    -- checked, by path relative to the store root. A file in the store
    -- does not change while the install runs: the install makes a store
    -- package in a staging directory, and publishes it at the end. Thus
    -- one check of a store file is sufficient for all units.
    digestsStore :: !(IORef (Map.Map Text (Integer, Text)))
  }

-- | An empty table, or the table that an earlier build kept in the file.
-- An unreadable table is an empty table: the files are then read again.
newFileDigests :: Maybe FilePath -> IO FileDigests
newFileDigests path = do
  state <- maybe (pure Nothing) fileState path
  recorded <- maybe (pure Nothing) readStamp path
  FileDigests path (Map.fromList [(name, time) | TimeEntry name time <- concat recorded]) state
    <$> newIORef Map.empty
    <*> newIORef Map.empty

-- | Keep the table for the next build. A build that changed no file writes
-- nothing. If the table gets the entry of a new file, each entry of a file
-- that does not exist leaves the table. Thus the table does not grow without
-- limit, and a build that only changes files does not look for all of them.
--
-- The table only prevents work. Thus a failure to write it is not a
-- failure of the build.
saveFileDigests :: FileDigests -> IO ()
saveFileDigests digests =
  forM_ (digestsPath digests) $ \path -> do
    known <- readIORef (digestsKnown digests)
    unless (Map.null known) $ do
      -- An install in this install, for example of a build tool, can have
      -- the same build root. It wrote its entries after this one started.
      state <- fileState path
      latest <- if state == digestsReadState digests then pure Nothing else readStamp path
      let recorded = maybe (digestsRecorded digests) (\entries -> Map.fromList [(name, time) | TimeEntry name time <- entries]) latest
      -- This build read the known files. Thus the check is only for the
      -- entries of earlier builds.
      let others = Map.difference recorded known
          onlyKnownNames = Map.size others + Map.size known == Map.size recorded
          whenExists entry@(name, _) = (\exists -> if exists then Just entry else Nothing) <$> doesFileExist (T.unpack name)
      earlier <- if onlyKnownNames then pure others else Map.fromDistinctAscList . catMaybes <$> parallelMapIO whenExists (Map.toAscList others)
      let entries = Map.union known earlier
      _ <- try (writeRecord path (map (uncurry TimeEntry) (Map.toAscList entries))) :: IO (Either IOException ())
      pure ()

-- | The roots of a package build: the build directory, the directory of
-- the other packages and its aliases, the store root, and the source
-- directory. The roots are canonical paths, so that a canonical path of a
-- header gets the correct root.
newStampRoots :: FilePath -> FilePath -> [FilePath] -> FilePath -> IO (Maybe FilePath) -> FilePath -> FileDigests -> IO StampRoots
newStampRoots package siblings aliases store staging source digests = do
  package' <- canonicalizePath package
  siblings' <- canonicalizePath siblings
  aliases' <- mapM canonicalizePath aliases
  store' <- canonicalizePath store
  source' <- canonicalizePath source
  pure
    StampRoots
      { stampRootPackage = package',
        stampRootSiblings = siblings',
        stampRootSiblingAliases = aliases',
        stampRootStore = store',
        stampRootStaging = staging,
        stampRootSource = source',
        stampRootsDigests = digests
      }

stampRoot :: StampRoots -> StampBase -> FilePath
stampRoot roots base =
  case base of
    BasePackage -> stampRootPackage roots
    BaseSiblings -> stampRootSiblings roots
    BaseStore -> stampRootStore roots
    BaseSource -> stampRootSource roots
    BaseAbsolute -> ""

-- | The absolute path of a stamped file.
stampedPath :: StampRoots -> FileStamp -> FilePath
stampedPath roots stamp = stampRoot roots (fileStampBase stamp) </> T.unpack (fileStampPath stamp)

-- | The directories of the packages that a build uses, as the paths of the
-- stamps name them.
data UsedPackages = UsedPackages
  { -- | The name of the store entry of each @NAME-VERSION@. See
    -- 'storeEntryName'.
    usedStoreEntries :: !(Map.Map Text Text),
    -- | The names of the used directories in the store or in its staging
    -- directory. With one directory for the store and the build root, they
    -- include the local packages.
    usedStoreNames :: !(Set.Set Text),
    -- | The canonical paths of the packages that are not in the store.
    usedDirectories :: ![[FilePath]]
  }

-- | The number of digits of the fingerprint in the name of a store entry.
storeEntryDigits :: Int
storeEntryDigits = 16

-- | The name of a store entry, from the @NAME-VERSION@ of the package and
-- the fingerprint of the entry.
storeEntryName :: Text -> Text -> Text
storeEntryName package fingerprint = package <> "-" <> T.take storeEntryDigits fingerprint

-- | The @NAME-VERSION@ in a name that 'storeEntryName' made.
storeEntryPackage :: Text -> Text
storeEntryPackage = T.dropEnd (storeEntryDigits + 1)

-- | Make the 'UsedPackages' from the directories of the packages. A store
-- entry has the same name in the staging directory and in the store.
--
-- The directories are those of one module provider. It has one directory for
-- each @NAME-VERSION@, because the names in the interfaces have only the
-- @NAME-VERSION@. Two builds can use two entries of one version, for example
-- the build of a package and the build of its build tool. Then each build has
-- its own provider.
usedPackages :: StampRoots -> [FilePath] -> IO UsedPackages
usedPackages roots directories = do
  staging <- stampRootStaging roots >>= mapM canonicalizePath
  -- Most packages have one parent directory: the store.
  parents <- Map.traverseWithKey (\parent () -> canonicalizePath parent) (Map.fromList [(takeDirectory directory, ()) | directory <- directories])
  let inStore directory = Just parent == staging || parent == stampRootStore roots
        where
          parent = canonicalParent directory
      canonicalParent directory = parents Map.! takeDirectory directory
      (stored, others) = partition inStore directories
      entries = map (T.pack . takeFileName) stored
  pure
    UsedPackages
      { usedStoreEntries = Map.fromList [(storeEntryPackage entry, entry) | entry <- entries],
        usedStoreNames = Set.fromList entries,
        usedDirectories = [splitDirectories (canonicalParent directory </> takeFileName directory) | directory <- others]
      }

-- | The stamp of a file of another package, for the packages that this
-- build uses.
--
-- The store keeps the entry of a package when a build uses another entry of
-- the same version, for example with another cabal flag. Thus a file that is
-- still as the stamp recorded it can belong to a package that this build
-- does not use.
--
-- The function gives the entry that this build uses for the @NAME-VERSION@
-- of a store entry. Then the result names the file in that entry, with the
-- size and the digest that the stamp recorded. The caller compares them with
-- the file. The result is nothing when this build uses no such package.
--
-- The place of the file decides, not only the base of its stamp. The store can
-- also be the directory of the other packages. Then a stamp names a store entry
-- relative to 'BaseSiblings'.
fileOfUsedPackage :: StampRoots -> UsedPackages -> FileStamp -> Maybe FileStamp
fileOfUsedPackage roots used file =
  case fileStampBase file of
    BasePackage -> Just file
    BaseStore -> storeFile
    BaseSiblings | stampRootSiblings roots == stampRootStore roots -> storeFile
    _
      | any (`isPrefixOf` splitDirectories (stampedPath roots file)) (usedDirectories used) -> Just file
      | otherwise -> Nothing
  where
    (entry, rest) = T.breakOn "/" (fileStampPath file)
    storeFile
      | entry `Set.member` usedStoreNames used = Just file
      | otherwise = do
          present <- Map.lookup (storeEntryPackage entry) (usedStoreEntries used)
          pure file {fileStampBase = BaseStore, fileStampPath = present <> rest}

-- | What the resolve phase of a unit was built from and produced.
data ResolveStamp = ResolveStamp
  { resolveStampInputs :: ![(Text, Text)],
    -- | The scope digest of each module of the unit.
    resolveStampScopes :: !(Map.Map Text Text),
    resolveStampFiles :: ![FileStamp]
  }
  deriving (Eq, Show)

-- | What the type-check and backend phases of a unit were built from and
-- produced.
data UnitStamp = UnitStamp
  { unitStampInputs :: ![(Text, Text)],
    -- | The digests of the facts that the unit declares.
    unitStampTypes :: !TypeDigests,
    -- | The type artifacts and the facts artifact.
    unitStampFiles :: ![FileStamp],
    -- | The objects, or nothing when the unit has none.
    unitStampBackend :: !(Maybe BackendStamp)
  }
  deriving (Eq, Show)

-- | The backend outputs of a unit and the options they were built with.
data BackendStamp = BackendStamp
  { backendStampOptions :: !Text,
    -- | The digest of all that the search for the optimizer interfaces
    -- started from. See 'backendStartDigest' of "Aihc.Cli.Install". It is
    -- an empty text for a store package.
    backendStampStart :: !Text,
    -- | The digest of all that the backend made the outputs from, apart
    -- from the options. See 'backendCodeDigest' of "Aihc.Cli.Install". It
    -- is an empty text for a store package.
    backendStampCode :: !Text,
    -- | The digest of the part of the optimizer interfaces that the backend
    -- used, see "Aihc.Cli.InterfaceSlice". It is an empty text for a store
    -- package, and for a build without interfaces.
    backendStampSlice :: !Text,
    backendStampFiles :: ![FileStamp],
    -- | The files outside the unit that its backend read, by path: the
    -- headers the capi wrappers included, and the optimizer interfaces of
    -- the modules the unit imports. Nothing else in the build reads these
    -- files, so without them a changed header would leave a wrapper that
    -- calls the old C API in place, and a changed interface would leave
    -- an object that holds the body of a value that is gone.
    backendStampExternalFiles :: ![FileStamp],
    -- | The modules whose optimizer interface the unit asked for and that
    -- had none, by package unit and name. If one of the interfaces is there
    -- later, the backend can make different outputs.
    backendStampMissing :: ![(Text, Text)]
  }
  deriving (Eq, Show)

-- | The digests of the type facts of a unit, or of the type facts that a
-- consumer of a module sees. The facts of a unit include its instances, its
-- family instances, and its @COMPLETE@ pragmas.
data TypeDigests = TypeDigests
  { -- | The facts that each module above can read.
    typeDigestPublic :: !Text,
    -- | The public facts and the private values. A module with a splice
    -- depends on this digest, because the result of a splice can name a
    -- private value.
    typeDigestFull :: !Text
  }
  deriving (Eq, Show)

-- | The facts that a unit can read: the digests of each unit below it, by
-- the package and the modules of the unit. A module of a store package is
-- one entry.
--
-- The table does not have the import structure. Thus a unit below can
-- import one more module, and a unit that sees the module already keeps its
-- inputs.
--
-- Each unit makes a table, and a table can have an entry for each module of a
-- large package. Thus a table shares the entries of a table below it, and
-- the digest of a table is the sum of the digests of its entries. A new
-- entry then costs the same for a small table and for a large table.
data VisibleFacts = VisibleFacts
  { -- | The public digest of each entry, by its full digest.
    visibleEntries :: !(Map.Map EntryDigest EntryDigest),
    visiblePublic :: !EntryDigest,
    visibleFull :: !EntryDigest
  }

instance Semigroup VisibleFacts where
  left <> right
    | Map.size (visibleEntries left) < Map.size (visibleEntries right) = addVisible right left
    | otherwise = addVisible left right

instance Monoid VisibleFacts where
  mempty = VisibleFacts Map.empty noDigest noDigest

-- | Add the entries of the second table that the first table does not have.
addVisible :: VisibleFacts -> VisibleFacts -> VisibleFacts
addVisible large small =
  Map.foldlWithKey' add large (Map.difference (visibleEntries small) (visibleEntries large))
  where
    add (VisibleFacts entries public full) entryFull entryPublic =
      VisibleFacts (Map.insert entryFull entryPublic entries) (addDigest public entryPublic) (addDigest full entryFull)

-- | A SHA-256 digest, or the sum of some digests, as four words.
data EntryDigest = EntryDigest !Word64 !Word64 !Word64 !Word64
  deriving (Eq, Ord)

noDigest :: EntryDigest
noDigest = EntryDigest 0 0 0 0

addDigest :: EntryDigest -> EntryDigest -> EntryDigest
addDigest (EntryDigest a b c d) (EntryDigest a' b' c' d') = EntryDigest (a + a') (b + b') (c + c') (d + d')

entryDigest :: [BS.ByteString] -> EntryDigest
entryDigest chunks = EntryDigest (word 0) (word 8) (word 16) (word 24)
  where
    digest = SHA256.hash (hashField chunks)
    word offset = BS.foldl' (\number byte -> number * 256 + fromIntegral byte) 0 (BS.take 8 (BS.drop offset digest))

-- | The entry of a unit, by its package id and its label, or of a module of
-- a store package, by its package id and its name. The digests of a store
-- module cover its unit and each unit below it.
visibleFact :: Text -> Text -> TypeDigests -> VisibleFacts
visibleFact package label digests = VisibleFacts (Map.singleton full public) public full
  where
    public = entry "public" typeDigestPublic
    full = entry "full" typeDigestFull
    entry kind select = entryDigest [kind, TE.encodeUtf8 (package <> ":" <> label), TE.encodeUtf8 (select digests)]

-- | The digests of all the facts of a table. The order of the imports has no
-- effect.
visibleDigests :: VisibleFacts -> TypeDigests
visibleDigests facts = TypeDigests (digestText visiblePublic) (digestText visibleFull)
  where
    digestText select =
      let EntryDigest a b c d = select facts
       in T.pack (concatMap hexWord [a, b, c, d])
    hexWord word = let digits = showHex word "" in replicate (16 - length digits) '0' <> digits

-- | The digests of the interfaces of one module of an installed package.
data ModuleDigests = ModuleDigests
  { moduleScopeDigest :: !Text,
    -- | The digests of the facts of the unit of the module and of every
    -- unit below that unit, in the package and in the packages it depends
    -- on.
    moduleTypeDigests :: !TypeDigests,
    -- | The facts artifact of the unit of the module, relative to the
    -- package.
    moduleFactsArtifact :: !Text
  }
  deriving (Eq, Show)

-- | The digests of everything a consumer of an installed package reads.
newtype PackageDigests = PackageDigests
  { packageDigestsModules :: Map.Map Text ModuleDigests
  }
  deriving (Eq, Show)

instance Cbor FileStamp where
  toCbor value =
    cborArray 5
      <> cborText "aihc-filestamp-2"
      <> toCbor (fileStampBase value)
      <> toCbor (fileStampPath value)
      <> toCbor (fileStampSize value)
      <> toCbor (fileStampDigest value)
  fromCbor = do
    expectArray 5
    "aihc-filestamp-2" <- getText
    FileStamp
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

instance Cbor StampBase where
  toCbor base =
    cborText $
      case base of
        BasePackage -> "package"
        BaseSiblings -> "siblings"
        BaseStore -> "store"
        BaseSource -> "source"
        BaseAbsolute -> "absolute"
  fromCbor = do
    name <- getText
    case name of
      "package" -> pure BasePackage
      "siblings" -> pure BaseSiblings
      "store" -> pure BaseStore
      "source" -> pure BaseSource
      "absolute" -> pure BaseAbsolute
      _ -> fail "unexpected stamp base"

-- | One entry of the file of a digest table.
data TimeEntry = TimeEntry !Text !FileTime

instance Cbor TimeEntry where
  toCbor (TimeEntry path (FileTime size modified digest)) =
    cborArray 4 <> toCbor path <> toCbor size <> toCbor (toInteger modified) <> toCbor digest
  fromCbor = do
    expectArray 4
    path <- fromCbor
    size <- fromCbor
    modified <- fromCbor
    digest <- fromCbor
    pure (TimeEntry path (FileTime size (fromInteger modified) digest))

instance Cbor ResolveStamp where
  toCbor value =
    cborArray 4
      <> cborText "aihc-resolvestamp-1"
      <> toCbor (resolveStampInputs value)
      <> toCbor (resolveStampScopes value)
      <> toCbor (resolveStampFiles value)
  fromCbor = do
    expectArray 4
    "aihc-resolvestamp-1" <- getText
    ResolveStamp
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

instance Cbor BackendStamp where
  toCbor value =
    cborArray 8
      <> cborText "aihc-backendstamp-4"
      <> toCbor (backendStampOptions value)
      <> toCbor (backendStampStart value)
      <> toCbor (backendStampCode value)
      <> toCbor (backendStampSlice value)
      <> toCbor (backendStampFiles value)
      <> toCbor (backendStampExternalFiles value)
      <> toCbor (backendStampMissing value)
  fromCbor = do
    expectArray 8
    "aihc-backendstamp-4" <- getText
    BackendStamp
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

instance Cbor UnitStamp where
  toCbor value =
    cborArray 5
      <> cborText "aihc-unitstamp-3"
      <> toCbor (unitStampInputs value)
      <> toCbor (unitStampTypes value)
      <> toCbor (unitStampFiles value)
      <> toCbor (unitStampBackend value)
  fromCbor = do
    expectArray 5
    "aihc-unitstamp-3" <- getText
    UnitStamp
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

instance Cbor TypeDigests where
  toCbor value = cborArray 2 <> toCbor (typeDigestPublic value) <> toCbor (typeDigestFull value)
  fromCbor = expectArray 2 >> (TypeDigests <$!> fromCbor <*!> fromCbor)

instance Cbor ModuleDigests where
  toCbor value =
    cborArray 4
      <> cborText "aihc-moduledigests-3"
      <> toCbor (moduleScopeDigest value)
      <> toCbor (moduleTypeDigests value)
      <> toCbor (moduleFactsArtifact value)
  fromCbor = do
    expectArray 4
    "aihc-moduledigests-3" <- getText
    ModuleDigests
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

instance Cbor PackageDigests where
  toCbor value =
    cborArray 2
      <> cborText "aihc-packagedigests-1"
      <> toCbor (packageDigestsModules value)
  fromCbor = do
    expectArray 2
    "aihc-packagedigests-1" <- getText
    PackageDigests <$!> fromCbor

packageDigestsPath :: FilePath -> FilePath
packageDigestsPath packageRoot = packageRoot </> "digests.cbor"

-- | Read a stamp. An absent or unreadable stamp is no stamp: the artifacts
-- it would describe are rebuilt.
readStamp :: (Cbor stamp) => FilePath -> IO (Maybe stamp)
readStamp path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      result <- try (BL.readFile path) :: IO (Either IOException BL.ByteString)
      pure (either (const Nothing) (either (const Nothing) Just . decodeCbor) result)

-- | Write a stamp after the artifacts it describes, so that a stamp never
-- describes artifacts that are not there.
writeStamp :: (Cbor stamp) => FilePath -> stamp -> IO ()
writeStamp = writeRecord

-- | Write a record that describes no files, such as 'PackageDigests'.
writeRecord :: (Cbor record) => FilePath -> record -> IO ()
writeRecord path record = do
  createDirectoryIfMissing True (takeDirectory path)
  writeAtomic path (encodeCbor record)

-- | Write a whole file and then rename it, so a reader never sees a part.
writeAtomic :: FilePath -> BL.ByteString -> IO ()
writeAtomic path bytes = do
  let temporary = path <> ".tmp"
  BL.writeFile temporary bytes
  renameFile temporary path

-- | Record the artifact files of a unit as they are now. The paths are
-- relative to the build directory of the package.
stampFiles :: StampRoots -> [FilePath] -> IO [FileStamp]
stampFiles roots = mapM (stampFile roots BasePackage)

-- | Record files outside the unit, such as headers and the interfaces of
-- other packages. Each path is absolute, and the stamp records it relative
-- to the most specific root that holds it.
stampExternalFiles :: StampRoots -> [FilePath] -> IO [FileStamp]
stampExternalFiles roots paths = do
  staging <- stampRootStaging roots >>= mapM canonicalizePath
  forM paths $ \path -> do
    canonical <- canonicalizePath path
    let (base, relative) = relativeToRoots roots [(BaseStore, directory) | directory <- maybe [] pure staging] canonical
    -- The file is read where it is now. A file in the staging directory
    -- gets the path that it has in the store after the install, where it
    -- is not yet.
    FileTime size _ digest <- fileTime (stampRootsDigests roots) canonical
    pure (FileStamp base (T.pack relative) size digest)

-- | The base and the relative path of a canonical absolute path. The
-- longest root that holds the path wins, so that a build directory inside
-- the source directory gives paths relative to the build directory.
relativeToRoots :: StampRoots -> [(StampBase, FilePath)] -> FilePath -> (StampBase, FilePath)
relativeToRoots roots extra path =
  case sortOn (Down . length . fst) candidates of
    (_, (base, relative)) : _ -> (base, relative)
    [] -> (BaseAbsolute, path)
  where
    parts = splitDirectories path
    roots' =
      [(base, stampRoot roots base) | base <- [minBound .. maxBound], base /= BaseAbsolute]
        <> [(BaseSiblings, alias) | alias <- stampRootSiblingAliases roots]
        <> extra
    candidates =
      [ (rootParts, (base, joinPath (drop (length rootParts) parts)))
      | (base, root) <- roots',
        let rootParts = splitDirectories root,
        rootParts `isPrefixOf` parts,
        length rootParts < length parts
      ]

stampFile :: StampRoots -> StampBase -> FilePath -> IO FileStamp
stampFile roots base path = do
  let absolute = stampRoot roots base </> path
  FileTime size _ digest <- fileTime (stampRootsDigests roots) absolute
  pure (FileStamp base (T.pack path) size digest)

-- | The size and the modification time of a file as it is now, or nothing
-- when the file does not exist.
--
-- The two numbers are evaluated here. A thunk would keep the file status,
-- which names a mutable object. With several capabilities, each write of
-- such a thunk to a shared table needs a collection.
fileState :: FilePath -> IO (Maybe (Integer, Int64))
fileState path = do
  result <- try (getFileStatus path) :: IO (Either IOException FileStatus)
  case result of
    Right status | isRegularFile status -> do
      size <- evaluate (toInteger (fileSize status))
      modified <- evaluate (truncate (modificationTimeHiRes status * 1000000000))
      pure (Just (size, modified))
    _ -> pure Nothing

-- | The size, modification time and digest of a file as it is now.
fileTime :: FileDigests -> FilePath -> IO FileTime
fileTime digests path =
  fileState path >>= maybe (ioError (userError ("The file " <> path <> " does not exist"))) (fileTimeAt digests path)

-- | The digest of a file as it is now. The path is canonical and absolute,
-- as the paths of the table are.
knownFileDigest :: FileDigests -> FilePath -> IO Text
knownFileDigest digests path = do
  FileTime _ _ digest <- fileTime digests path
  pure digest

-- | The digest of a file with the size and the modification time that it
-- has now. The caller reads the time before this function reads the bytes: a
-- file that changes during the read gets a new time, and the next check
-- reads it again.
fileTimeAt :: FileDigests -> FilePath -> (Integer, Int64) -> IO FileTime
fileTimeAt digests path (size, modified) = do
  known <- readIORef (digestsKnown digests)
  case (Map.lookup key known, Map.lookup key (digestsRecorded digests)) of
    (Just time, _) | current time -> pure time
    (_, Just time) | current time -> pure time
    _ -> do
      time <- FileTime size modified <$> fileDigest path
      remember digests path time
      pure time
  where
    key = T.pack path
    current (FileTime knownSize knownModified _) = knownSize == size && knownModified == modified

remember :: FileDigests -> FilePath -> FileTime -> IO ()
remember digests path time =
  atomicModifyIORef' (digestsKnown digests) (\known -> (Map.insert (T.pack path) time known, ()))

fileDigest :: FilePath -> IO Text
fileDigest path = do
  bytes <- BL.readFile path
  evaluate (bytesDigest bytes)

-- | The digest of the bytes of a file, as 'fileStampDigest' has it.
bytesDigest :: BL.ByteString -> Text
bytesDigest bytes = T.pack (concatMap hex (BS.unpack (SHA256.hashlazy bytes)))
  where
    hex byte = let value = showHex byte "" in replicate (2 - length value) '0' <> value

-- | Record the digest of a file of the build directory of the package,
-- relative to that directory, as it is now. The build cache calls it for
-- a file that it put in place, so the stamp check does not read the file
-- again.
rememberFileDigest :: StampRoots -> FilePath -> Text -> IO ()
rememberFileDigest roots relative digest = do
  let path = stampRootPackage roots </> relative
  state <- fileState path
  case state of
    Just (size, modified) -> remember (stampRootsDigests roots) path (FileTime size modified digest)
    Nothing -> pure ()

-- | Whether every file is the one the stamp recorded. A file whose size
-- and modification time are those in the digest table has the digest of the
-- table. Any other file is read again. A file that a build rewrote has a
-- new digest, so a build that stopped between writing an artifact and its
-- stamp does not pass off the new artifact as the old.
--
-- A store package of this install stays in the staging directory until the
-- install ends. The stamp names its files at their place in the store, see
-- 'stampExternalFiles'. Thus, when such a file is not in the store yet, the
-- check reads it in the staging directory.
filesMatchStamps :: StampRoots -> [FileStamp] -> IO Bool
filesMatchStamps roots stamps = do
  staging <- stampRootStaging roots
  allM (matches staging) stamps
  where
    digests = stampRootsDigests roots
    allM check values =
      case values of
        [] -> pure True
        value : rest -> do
          holds <- check value
          if holds then allM check rest else pure False
    matches staging stamp
      | fileStampBase stamp == BaseStore = do
          checked <- Map.lookup (fileStampPath stamp) <$> readIORef (digestsStore digests)
          case checked of
            Just found -> pure (found == (fileStampSize stamp, fileStampDigest stamp))
            Nothing -> do
              let path = stampedPath roots stamp
              state <- fileState path
              case (state, staging) of
                (Just now, _) -> do
                  FileTime size _ digest <- fileTimeAt digests path now
                  atomicModifyIORef' (digestsStore digests) (\known -> (Map.insert (fileStampPath stamp) (size, digest) known, ()))
                  pure (size == fileStampSize stamp && digest == fileStampDigest stamp)
                (Nothing, Just directory) -> matchesAt stamp (directory </> T.unpack (fileStampPath stamp))
                (Nothing, Nothing) -> pure False
      | otherwise = matchesAt stamp (stampedPath roots stamp)
    matchesAt stamp path = do
      state <- fileState path
      case state of
        Just now@(size, _)
          | size == fileStampSize stamp -> do
              FileTime _ _ digest <- fileTimeAt digests path now
              pure (digest == fileStampDigest stamp)
        _ -> pure False
