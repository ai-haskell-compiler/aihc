-- | The core libraries of aihc, and the directories of their sources.
module Aihc.PackagePlan.CoreLibs
  ( CoreProvider (..),
    lookupCoreProvider,
    coreProviders,
    aihcRtsProvider,
    dependencyVersionsFromManifests,
    coreLibsEmbedded,
    coreProviderSourcePath,
    coreLibsFilePath,
    packagePatchesPath,
    publishDirectory,
    sourceTreeDigest,
    sourceFilesDigest,
  )
where

import Aihc.Hackage.Cpp (DependencyVersions)
import Aihc.Hackage.Release (BootLibrary (..), emulatedGhc, lookupBootLibraryByStandin, showVersionBranch)
import Aihc.Hackage.Util (hexBytes)
import Aihc.PackagePlan.EmbeddedCoreLibs (embeddedCoreLibs)
import Control.Exception (IOException, onException, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
  ( XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesPathExist,
    getCurrentDirectory,
    getXdgDirectory,
    listDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
  )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)

data CoreProvider = CoreProvider
  { coreProviderName :: !String,
    coreProviderVersion :: !String,
    coreProviderSourceRel :: !FilePath
  }

-- | The standin that provides a package name, under either the name of the
-- boot library or the name of the standin itself.
lookupCoreProvider :: String -> Maybe CoreProvider
lookupCoreProvider name =
  case name of
    "base" -> Just aihcBaseProvider
    "aihc-base" -> Just aihcBaseProvider
    "ghc-prim" -> Just aihcPrimProvider
    "aihc-prim" -> Just aihcPrimProvider
    "rts" -> Just aihcRtsProvider
    "aihc-rts" -> Just aihcRtsProvider
    "ghc-heap" -> Just aihcHeapProvider
    "aihc-heap" -> Just aihcHeapProvider
    "ghc-internal" -> Just aihcInternalProvider
    "aihc-internal" -> Just aihcInternalProvider
    "template-haskell" -> Just aihcTemplateHaskellProvider
    "aihc-template-haskell" -> Just aihcTemplateHaskellProvider
    "system-cxx-std-lib" -> Just systemCxxStdLibProvider
    "ghc-bignum" -> Just aihcBignumProvider
    "aihc-bignum" -> Just aihcBignumProvider
    "ghc-experimental" -> Just aihcExperimentalProvider
    "aihc-experimental" -> Just aihcExperimentalProvider
    _ -> Nothing

-- | Every standin under @core-libs@, with the version of the boot library it
-- replaces. The versions come from the emulated GHC release so that a
-- package sees the same @base@ version in its @MIN_VERSION_base@ macro, in
-- its resolved dependencies and in the standin's own @.cabal@ file.
coreProviders :: [CoreProvider]
coreProviders = map (uncurry coreProvider) coreProviderSources
  where
    coreProviderSources =
      [ ("aihc-base", "core-libs" </> "aihc-base"),
        ("aihc-prim", "core-libs" </> "aihc-prim"),
        ("aihc-rts", "core-libs" </> "aihc-rts"),
        ("aihc-heap", "core-libs" </> "aihc-heap"),
        ("aihc-internal", "core-libs" </> "aihc-internal"),
        ("aihc-template-haskell", "core-libs" </> "aihc-template-haskell"),
        ("system-cxx-std-lib", "core-libs" </> "system-cxx-std-lib"),
        ("aihc-bignum", "core-libs" </> "aihc-bignum"),
        ("aihc-experimental", "core-libs" </> "aihc-experimental")
      ]
    coreProvider name sourceRel =
      CoreProvider
        { coreProviderName = name,
          coreProviderVersion =
            maybe
              (error ("core-libs package " <> name <> " is not a boot library of the emulated GHC release"))
              (showVersionBranch . bootLibraryVersion)
              (lookupBootLibraryByStandin name emulatedGhc),
          coreProviderSourceRel = sourceRel
        }

namedCoreProvider :: String -> CoreProvider
namedCoreProvider name =
  case [provider | provider <- coreProviders, coreProviderName provider == name] of
    provider : _ -> provider
    [] -> error ("unknown core provider " <> name)

aihcBaseProvider :: CoreProvider
aihcBaseProvider = namedCoreProvider "aihc-base"

aihcPrimProvider :: CoreProvider
aihcPrimProvider = namedCoreProvider "aihc-prim"

-- | The runtime system: the C and Lir units every program links.
aihcRtsProvider :: CoreProvider
aihcRtsProvider = namedCoreProvider "aihc-rts"

aihcHeapProvider :: CoreProvider
aihcHeapProvider = namedCoreProvider "aihc-heap"

aihcInternalProvider :: CoreProvider
aihcInternalProvider = namedCoreProvider "aihc-internal"

aihcTemplateHaskellProvider :: CoreProvider
aihcTemplateHaskellProvider = namedCoreProvider "aihc-template-haskell"

systemCxxStdLibProvider :: CoreProvider
systemCxxStdLibProvider = namedCoreProvider "system-cxx-std-lib"

-- | The modules of ghc-bignum, which aihc-base has.
aihcBignumProvider :: CoreProvider
aihcBignumProvider = namedCoreProvider "aihc-bignum"

-- | The modules of ghc-experimental that aihc supports, which aihc-base has.
aihcExperimentalProvider :: CoreProvider
aihcExperimentalProvider = namedCoreProvider "aihc-experimental"

-- | The versions a file's @MIN_VERSION_*@ macros report, from the manifests
-- of the packages it is compiled against. A standin is reachable under both
-- its own name and the name of the boot library it replaces, because a
-- Hackage package writes @MIN_VERSION_base@ while the installed package is
-- called @aihc-base@.
dependencyVersionsFromManifests :: [(Text, Text)] -> DependencyVersions
dependencyVersionsFromManifests manifests =
  Map.fromList (concatMap entries manifests)
  where
    entries (name, versionText) =
      case mapM readComponent (T.splitOn "." versionText) of
        Just version ->
          (name, version)
            : [ (T.pack (bootLibraryName library), version)
              | Just library <- [lookupBootLibraryByStandin (T.unpack name) emulatedGhc]
              ]
        Nothing -> []
    readComponent component =
      case reads (T.unpack component) of
        [(value, "")] -> Just value
        _ -> Nothing

-- | Whether the executable holds the sources of the core libraries. A
-- development build does not: it reads them from its checkout.
coreLibsEmbedded :: Bool
coreLibsEmbedded = isJust embeddedCoreLibs

-- | The source directory of a core library. See 'coreLibsFilePath'.
coreProviderSourcePath :: CoreProvider -> IO FilePath
coreProviderSourcePath provider =
  coreLibsPath
    (coreProviderSourceRel provider)
    (coreProviderSourceRel provider </> coreProviderName provider <> ".cabal")

-- | The path of a file or a directory under @core-libs@, for example
-- @aihc-data/wasm/driver.mjs@. The compiler gets its runtime files in this
-- way, so the executable needs no installed data directory.
--
-- @AIHC_CORE_LIBS_ROOT@ names the directory that holds @core-libs@ when it
-- is set. Otherwise a release build uses the sources in its executable, and
-- a development build looks for the file in the current directory and in
-- each parent directory. A release build does not look in the current
-- directory, because a checkout there can have sources that are different
-- from its own.
coreLibsFilePath :: FilePath -> IO FilePath
coreLibsFilePath relative = coreLibsPath path path
  where
    path = "core-libs" </> relative

-- | The directory with the patches for Hackage releases. See
-- "Aihc.PackagePlan.Patch".
packagePatchesPath :: IO FilePath
packagePatchesPath = coreLibsFilePath ("aihc-data" </> "patches")

-- | The path under the directory that holds @core-libs@. A development
-- build finds that directory with the marker, a path that must exist under
-- it.
coreLibsPath :: FilePath -> FilePath -> IO FilePath
coreLibsPath relative marker = do
  override <- lookupEnv "AIHC_CORE_LIBS_ROOT"
  case (override, embeddedCoreLibs) of
    (Just root, _) -> pure (root </> relative)
    (Nothing, Just files) -> (</> relative) <$> extractEmbeddedCoreLibs files
    (Nothing, Nothing) -> do
      cwd <- getCurrentDirectory
      findAncestorContaining cwd
  where
    findAncestorContaining dir = do
      exists <- doesPathExist (dir </> marker)
      if exists
        then pure (dir </> relative)
        else do
          let parent = takeDirectory dir
          if parent == dir
            then ioError (userError ("Could not find " <> marker <> " from the current directory. Set AIHC_CORE_LIBS_ROOT to the directory that holds core-libs."))
            else findAncestorContaining parent

-- | Write the core-libs sources of the executable to the cache, unless
-- they are there, and give the directory that holds @core-libs@. The
-- directory name is the hash of the sources, so two executables with the
-- same sources share one directory.
extractEmbeddedCoreLibs :: [(FilePath, BS.ByteString)] -> IO FilePath
extractEmbeddedCoreLibs files = do
  cacheRoot <- (</> "core-libs") <$> getXdgDirectory XdgCache "aihc"
  let root = cacheRoot </> embeddedCoreLibsName
  publishDirectory root $ \temporaryRoot ->
    forM_ files $ \(relative, bytes) -> do
      let path = temporaryRoot </> "core-libs" </> relative
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path bytes
  pure root

-- | The name of the directory for the sources in the executable. It is a
-- constant, so one process hashes the sources only one time. The constant
-- holds the name and not the sources.
embeddedCoreLibsName :: FilePath
embeddedCoreLibsName = take 16 (maybe "" sourceFilesDigest embeddedCoreLibs)
{-# NOINLINE embeddedCoreLibsName #-}

-- | Make a directory with the action, unless it is there. The name of the
-- directory identifies its contents. The action writes into a temporary
-- directory first and a rename publishes it, so that a process never sees a
-- part of the files.
publishDirectory :: FilePath -> (FilePath -> IO ()) -> IO ()
publishDirectory root write = do
  published <- doesDirectoryExist root
  unless published $ do
    let parent = takeDirectory root
    createDirectoryIfMissing True parent
    (temporaryRoot, handle) <- openBinaryTempFile parent (".tmp-" <> takeFileName root <> "-")
    hClose handle
    removeFile temporaryRoot
    write temporaryRoot
      `onException` (doesDirectoryExist temporaryRoot >>= \exists -> when exists (removeDirectoryRecursive temporaryRoot))
    result <- try (renameDirectory temporaryRoot root)
    case result of
      Right () -> pure ()
      Left err -> do
        -- Another process can publish the same directory first.
        removeDirectoryRecursive temporaryRoot
        other <- doesDirectoryExist root
        unless other (throwIO (err :: IOException))

-- | The SHA-256 of each file under a directory, with its path relative to
-- that directory, in hex. A core library is identified by its sources
-- together with the compiler, so the store keys of a core library use this
-- digest. Names that start with a dot are not sources, such as the
-- @.aihc-target@ directory of a local build.
sourceTreeDigest :: FilePath -> IO String
sourceTreeDigest root = sourceFilesDigest <$> go ""
  where
    go relative = do
      names <- filter (not . isPrefixOf ".") <$> listDirectory (root </> relative)
      concat
        <$> forM
          names
          ( \name -> do
              let path = relative </> name
              directory <- doesDirectoryExist (root </> path)
              if directory
                then go path
                else (\bytes -> [(path, bytes)]) <$> BS.readFile (root </> path)
          )

-- | The SHA-256 of the paths and the contents of the files, in hex. The
-- order of the files has no effect.
sourceFilesDigest :: [(FilePath, BS.ByteString)] -> String
sourceFilesDigest files =
  hexBytes (SHA256.finalize (SHA256.updates SHA256.init (concatMap fields (sortOn fst files))))
  where
    fields (relative, bytes) = concatMap field [BS8.pack relative, bytes]
    field bytes = [BS8.pack (show (BS.length bytes) <> ":"), bytes]
