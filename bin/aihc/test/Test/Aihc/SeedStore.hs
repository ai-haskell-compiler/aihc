{-# LANGUAGE OverloadedStrings #-}

-- | The core libraries are installed once for a whole test run instead of once
-- per test.
--
-- Installing anything into an empty store compiles aihc-prim from source
-- first, and @build@ additionally needs aihc-base. Measured against a cold
-- store, installing a two-module package allocates ~21 GB; against a store
-- that already holds aihc-prim the same install allocates ~5 MB. aihc-base
-- costs a further ~520 GB. Every test used to pay the cold price into its own
-- temporary directory, which accounted for about two thirds of everything the
-- suite allocated.
--
-- Under CI the store is handed to us: a Nix derivation installs the core
-- libraries once and passes the path in @AIHC_PREBUILT_STORE@. Everywhere else
-- the store is populated once by a tasty 'Test.Tasty.withResource'. Either way
-- a test never works on the seeded store directly -- it gets a private
-- writable copy, because several tests corrupt stored artefacts on purpose.
module Test.Aihc.SeedStore
  ( SeedStore,
    Sandbox (..),
    acquireHostPrimStore,
    acquireOptimizedPrimStore,
    acquireOptimizedStore,
    acquirePrimStore,
    acquireCoreStore,
    acquireTemplateHaskellStore,
    acquireEngineStore,
    acquireLtoStore,
    acquireLlvmLtoStore,
    releaseSeedStore,
    lazySeedStore,
    forceSeedStore,
    releaseLazySeedStore,
    releaseLazySeedStoreWith,
    seedStoreRoot,
    withSandbox,
    copyWritable,
    seededPackagePath,
    installTestTargets,
    buildHostTarget,
    findCoreLibraryRoot,
    prebuiltStoreVariable,
  )
where

import Aihc.Cli.Install (ModuleCompileConfig, installWithConfig)
import Aihc.Cli.Options (InstallOptions (..), defaultPlanOptions)
import Aihc.Cli.Progress (quietProgress)
import Aihc.Cli.Splice (withSandboxedSplices)
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), hostNativeTarget, nativeTargetStoreDirectory, wasmSysroot)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (IOException, bracket, bracketOnError, try)
import Control.Monad (forM_, unless, void)
import Data.List (intercalate, isPrefixOf, nub)
import Data.Maybe (fromMaybe, isJust, maybeToList)
import System.Directory
  ( copyFile,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getCurrentDirectory,
    getPermissions,
    getTemporaryDirectory,
    listDirectory,
    removeDirectoryRecursive,
    removeFile,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile, stdout)
import System.Info qualified as System
import System.Process (readProcess)

-- | The environment variable through which CI hands us a directory holding
-- the seeded stores, one per subdirectory named below.
prebuiltStoreVariable :: String
prebuiltStoreVariable = "AIHC_PREBUILT_STORE"

-- | The subdirectory of the prebuilt store holding aihc-prim only. This
-- store and the core store are built at the default level, which compiles
-- each module to its own object; @-O2@ compiles the whole program at once
-- and has the @lto@ store.
primStoreDirectory :: FilePath
primStoreDirectory = "prim"

-- | The subdirectory of the prebuilt store holding aihc-prim at @-O1@ for
-- the target of @build@.
optimizedPrimStoreDirectory :: FilePath
optimizedPrimStoreDirectory = "prim-O1"

-- | The subdirectory of the prebuilt store holding aihc-prim, aihc-base,
-- and aihc-internal at @-O1@ for the target of @build@.
optimizedStoreDirectory :: FilePath
optimizedStoreDirectory = "O1"

-- | The subdirectory of the prebuilt store holding aihc-prim and aihc-base.
coreStoreDirectory :: FilePath
coreStoreDirectory = "core"

-- | The subdirectory of the prebuilt store holding aihc-prim, aihc-base,
-- aihc-internal, and aihc-template-haskell.
templateHaskellStoreDirectory :: FilePath
templateHaskellStoreDirectory = "th"

-- | The subdirectory of the prebuilt store holding aihc-prim and aihc-base
-- for @wasm32-wasip3@.
engineStoreDirectory :: FilePath
engineStoreDirectory = "engine"

-- | The subdirectory of the prebuilt store holding aihc-prim and aihc-base
-- built at @-O2@, which implies @--lto@.
ltoStoreDirectory :: FilePath
ltoStoreDirectory = "lto"

-- | The subdirectory of the prebuilt store holding aihc-prim and aihc-base
-- built at @-O2@ for the @llvm@ target, whose @--lto@ build links through
-- LLVM's own link-time optimization.
llvmLtoStoreDirectory :: FilePath
llvmLtoStoreDirectory = "lto-llvm"

-- | A store holding the core libraries, ready to be copied for a single test.
data SeedStore
  = -- | Built by this process; removed again when the resource is released.
    OwnedStore FilePath
  | -- | Handed to us by CI; read-only and not ours to delete.
    BorrowedStore FilePath

seedStoreRoot :: SeedStore -> FilePath
seedStoreRoot store =
  case store of
    OwnedStore root -> root
    BorrowedStore root -> root

-- | A private temporary directory for one test, plus a way to materialise
-- writable copies of the seeded store inside it.
data Sandbox = Sandbox
  { -- | A scratch directory owned by the test.
    sandboxRoot :: FilePath,
    -- | Copy the seeded store to the named entry of 'sandboxRoot' and return
    -- its path. Tests that need several independent stores call this more than
    -- once.
    sandboxStore :: FilePath -> IO FilePath
  }

-- | The targets the @install@ tests exercise, and therefore the targets
-- aihc-prim is seeded for. Seeding the extra targets is cheap because the
-- frontend Core is shared: only the backend runs again.
--
-- The native target is the host's own, never a foreign one: aihc-prim
-- depends on the runtime package, whose C sources compile with the C
-- compiler of the target, and only wasm32-wasip3 comes with a toolchain for
-- that. @LinuxAmd64@ used to be listed outright, which was the host on the
-- CI runner and a cross compilation that failed everywhere else.
installTestTargets :: IO [NativeTarget]
installTestTargets = do
  foreignArchives <- arSupportsForeignObjects
  wasm <- clangSupportsWasm
  -- The runtime package has C sources, so a wasm install compiles C against
  -- the WASI sysroot, and even reading a wasm store entry needs the sysroot
  -- that is part of its fingerprint.
  sysroot <- wasmSysrootAvailable
  pure $
    [Llvm]
      <> maybeToList hostNativeTarget
      <> [Wasm32Wasip3 | wasm && foreignArchives && sysroot]

-- | Every target the seed store holds aihc-prim for: what the install tests
-- ask for, plus whatever @build@ compiles to. Seeding the extra targets is
-- cheap because the frontend Core is shared across them.
primSeedTargets :: IO [NativeTarget]
primSeedTargets = nub . (buildHostTarget :) <$> installTestTargets

-- | The target @build@ compiles for, and therefore the target aihc-base is
-- seeded for.
buildHostTarget :: NativeTarget
buildHostTarget = fromMaybe Llvm hostNativeTarget

-- | Seed aihc-prim for the target of @build@ only. The core store and the
-- stores above it start from this store. A group of tests that uses only
-- those stores then does not install aihc-prim for the other targets. One
-- install of aihc-prim runs its modules on one worker, and it takes as much
-- time as the install of aihc-base.
--
-- The prebuilt store has no directory for this store. The prebuilt prim
-- store has all targets, so it serves.
acquireHostPrimStore :: IO SeedStore
acquireHostPrimStore =
  withPreparedStore primStoreDirectory $ \root -> do
    primRoot <- findCoreLibraryRoot "aihc-prim"
    installCoreLibrary primRoot root buildHostTarget

-- | Seed aihc-prim at @-O1@ for the target of @build@. The level is a part
-- of the key of a store package. Thus, the entries of the default level do
-- not serve an install at @-O1@. The install fixtures at @-O1@ that need
-- only aihc-prim use this store. The store of 'acquireOptimizedStore'
-- starts from it.
acquireOptimizedPrimStore :: IO SeedStore
acquireOptimizedPrimStore =
  withPreparedStore optimizedPrimStoreDirectory $ \root -> do
    primRoot <- findCoreLibraryRoot "aihc-prim"
    installCoreLibraryWith O1 primRoot root buildHostTarget

-- | Seed aihc-prim, aihc-base, and aihc-internal at @-O1@ for the target
-- of @build@. Without this store, each build test at @-O1@ compiles
-- aihc-base at @-O1@, which is the most costly compile of the suite.
--
-- Some tests need a store package that their own build compiles. At @-O1@
-- the modules of a local package read the optimizer interfaces of such a
-- package in the staging directory. These tests use aihc-heap, which is
-- small. It needs aihc-internal, so this store holds aihc-internal.
acquireOptimizedStore :: IO SeedStore -> IO SeedStore
acquireOptimizedStore getOptimizedPrimStore =
  withPreparedStore optimizedStoreDirectory $ \root -> do
    optimizedPrimStore <- getOptimizedPrimStore
    copyWritable (seedStoreRoot optimizedPrimStore) root
    internalRoot <- findCoreLibraryRoot "aihc-internal"
    installCoreLibraryWith O1 internalRoot root buildHostTarget

-- | A seed store that is populated when the first test asks for it. tasty
-- acquires a resource when a selected test is below it, also when the test
-- does not use it. The prim store is around all tests, so as a usual
-- resource it is populated for each selection of tests. The type of the
-- store is a parameter, because the engine store can be absent.
newtype LazySeedStore a = LazySeedStore (MVar (Either (IO a) a))

-- | Make a store that the action populates on the first 'forceSeedStore'.
lazySeedStore :: IO a -> IO (LazySeedStore a)
lazySeedStore populate = LazySeedStore <$> newMVar (Left populate)

-- | The store, populated one time. Tests that ask at the same time wait
-- for the one that populates it.
forceSeedStore :: IO (LazySeedStore a) -> IO a
forceSeedStore getLazy = do
  LazySeedStore state <- getLazy
  modifyMVar state $ \current -> do
    store <- either id pure current
    pure (Right store, store)

-- | Release the store if a test populated it.
releaseLazySeedStore :: LazySeedStore SeedStore -> IO ()
releaseLazySeedStore = releaseLazySeedStoreWith releaseSeedStore

-- | Release the store with the action if a test populated it.
releaseLazySeedStoreWith :: (a -> IO ()) -> LazySeedStore a -> IO ()
releaseLazySeedStoreWith release (LazySeedStore state) =
  readMVar state >>= either (const (pure ())) release

-- | Seed aihc-prim for every target the install tests use.
acquirePrimStore :: IO SeedStore -> IO SeedStore
acquirePrimStore getHostPrimStore =
  withPreparedStore primStoreDirectory $ \root -> do
    -- Reuse the aihc-prim of the target of @build@.
    hostPrimStore <- getHostPrimStore
    copyWritable (seedStoreRoot hostPrimStore) root
    primRoot <- findCoreLibraryRoot "aihc-prim"
    targets <- primSeedTargets
    forM_ (filter (/= buildHostTarget) targets) (installCoreLibrary primRoot root)

-- | Seed aihc-prim and aihc-base. Only @build@ and the @install@ tests of
-- packages that depend on base need aihc-base, so this is a separate
-- resource: tasty initialises it only when one of those tests runs.
acquireCoreStore :: IO SeedStore -> IO SeedStore
acquireCoreStore getHostPrimStore =
  withPreparedStore coreStoreDirectory $ \root -> do
    -- Reuse the aihc-prim the sibling resource already installed rather than
    -- compiling it a second time.
    primStore <- getHostPrimStore
    copyWritable (seedStoreRoot primStore) root
    baseRoot <- findCoreLibraryRoot "aihc-base"
    installCoreLibrary baseRoot root buildHostTarget

-- | Seed aihc-template-haskell over the core store. The install also puts
-- aihc-internal into the store. The build tests that use Template Haskell
-- share this store. Without it, each of these tests compiles the two
-- packages again, and the tests run at the same time.
--
-- The splice mode of a build is a part of the key of each package that can
-- run splices. A plain install runs no splices, and a build with the
-- default splice mode gives the same key. A build that keeps the sandbox
-- for the packages that it does not name, as 'withSandboxedSplices' and
-- 'Aihc.Cli.Splice.withNativeSplices' do, gives a different key. Thus the
-- store holds the two packages in the two modes.
acquireTemplateHaskellStore :: IO SeedStore -> IO SeedStore
acquireTemplateHaskellStore getCoreStore =
  withPreparedStore templateHaskellStoreDirectory $ \root -> do
    coreStore <- getCoreStore
    copyWritable (seedStoreRoot coreStore) root
    templateHaskellRoot <- findCoreLibraryRoot "aihc-template-haskell"
    installCoreLibrary templateHaskellRoot root buildHostTarget
    installCoreLibraryWithConfig withSandboxedSplices O0 templateHaskellRoot root buildHostTarget

-- | Seed aihc-prim, aihc-base, aihc-internal, and aihc-template-haskell
-- for @wasm32-wasip3@. An image of the WebAssembly engine contains aihc-prim
-- and aihc-base. The engine tests that run splices also need aihc-internal
-- and aihc-template-haskell for this target. Without them in the store,
-- each of these tests compiles the two packages again. The engine tests
-- and a build test whose splices run in the engine use this store. There
-- is no store when the toolchain of the target, the linker, or Node.js is
-- not installed, and the engine tests then do nothing.
acquireEngineStore :: IO SeedStore -> IO (Maybe SeedStore)
acquireEngineStore getPrimStore = do
  targets <- installTestTargets
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["wasm-ld", "node"]
  required <- lookupEnv requireEngineVariable
  let missing =
        ["the wasm32-wasip3 toolchain (Clang for wasm32, an archive tool for foreign objects, and the WASI sysroot)" | Wasm32Wasip3 `notElem` targets]
          <> [tool | (tool, Nothing) <- tools]
  case missing of
    [] ->
      Just
        <$> withPreparedStore
          engineStoreDirectory
          ( \root -> do
              primStore <- getPrimStore
              copyWritable (seedStoreRoot primStore) root
              templateHaskellRoot <- findCoreLibraryRoot "aihc-template-haskell"
              installCoreLibrary templateHaskellRoot root Wasm32Wasip3
          )
    _
      | maybe False (not . null) required ->
          fail (requireEngineVariable <> " is set, and the engine tests cannot run. Missing: " <> intercalate "; " missing)
      | otherwise -> pure Nothing

-- | The environment variable that makes the engine tests necessary. The
-- tests do nothing on a machine without their tools, and a result of that
-- type looks the same as a pass. CI sets this variable, so that missing
-- tools are a failure there.
requireEngineVariable :: String
requireEngineVariable = "AIHC_REQUIRE_ENGINE_TESTS"

-- | Seed aihc-prim and aihc-base at @-O2@ for the host target, which is a
-- @--lto@ build. The build is part of the identity of a package, so the
-- entries of the other stores do not serve it. Only the @lto@ tests need
-- this store.
acquireLtoStore :: IO SeedStore
acquireLtoStore = acquireLtoStoreFor ltoStoreDirectory buildHostTarget

-- | Seed aihc-prim and aihc-base at @-O2@ for the @llvm@ target. Only the
-- test of the link-time optimized link of that target needs this store. On
-- a host without a native backend, it is the store 'acquireLtoStore' seeds.
acquireLlvmLtoStore :: IO SeedStore
acquireLlvmLtoStore = acquireLtoStoreFor llvmLtoStoreDirectory Llvm

acquireLtoStoreFor :: FilePath -> NativeTarget -> IO SeedStore
acquireLtoStoreFor subdirectory target =
  withPreparedStore subdirectory $ \root -> do
    primRoot <- findCoreLibraryRoot "aihc-prim"
    baseRoot <- findCoreLibraryRoot "aihc-base"
    installCoreLibraryWith O2 primRoot root target
    installCoreLibraryWith O2 baseRoot root target

-- | Use the store CI handed us, or build one in a temporary directory that is
-- cleaned up if the seeding itself fails. The stores are kept separate in
-- both cases, so a test sees the same contents wherever it runs.
withPreparedStore :: FilePath -> (FilePath -> IO ()) -> IO SeedStore
withPreparedStore subdirectory populate = do
  prebuilt <- lookupEnv prebuiltStoreVariable
  case prebuilt of
    Just prebuiltRoot | not (null prebuiltRoot) -> do
      let root = prebuiltRoot </> subdirectory
      exists <- doesDirectoryExist root
      unless exists (fail (prebuiltStoreVariable <> " has no " <> subdirectory <> " store: " <> root))
      pure (BorrowedStore root)
    _ ->
      bracketOnError
        (createTemporaryDirectory ("aihc-seed-store-" <> subdirectory))
        removeDirectoryRecursive
        (\root -> populate root >> pure (OwnedStore root))

releaseSeedStore :: SeedStore -> IO ()
releaseSeedStore store =
  case store of
    OwnedStore root -> removeDirectoryRecursive root
    BorrowedStore _ -> pure ()

installCoreLibrary :: FilePath -> FilePath -> NativeTarget -> IO ()
installCoreLibrary = installCoreLibraryWith O0

-- | Install a core library into the store at a level.
installCoreLibraryWith :: OptimizationLevel -> FilePath -> FilePath -> NativeTarget -> IO ()
installCoreLibraryWith = installCoreLibraryWithConfig id

-- | Install a core library into the store at a level, with a change to the
-- compile config.
installCoreLibraryWithConfig :: (ModuleCompileConfig -> ModuleCompileConfig) -> OptimizationLevel -> FilePath -> FilePath -> NativeTarget -> IO ()
installCoreLibraryWithConfig adjust level source storeRoot target =
  void (installWithConfig (quietProgress stdout) (coreLibraryOptions level source storeRoot target) adjust)

-- | The options of the install of a core library into the store.
coreLibraryOptions :: OptimizationLevel -> FilePath -> FilePath -> NativeTarget -> InstallOptions
coreLibraryOptions level source storeRoot target =
  InstallOptions source (Just storeRoot) Nothing True False False False False False False False level False False False False False Nothing target Nothing defaultPlanOptions

-- | Give a test a scratch directory and copies of the seeded store.
withSandbox :: IO SeedStore -> String -> (Sandbox -> IO a) -> IO a
withSandbox getStore prefix action =
  bracket (createTemporaryDirectory prefix) removeDirectoryRecursive $ \root -> do
    store <- getStore
    let newStore name = do
          let destination = root </> name
          copyWritable (seedStoreRoot store) destination
          pure destination
    action Sandbox {sandboxRoot = root, sandboxStore = newStore}

-- | Copy a directory tree, making every entry writable. Both the store CI
-- hands us and, on some systems, the artefacts the compiler writes are
-- read-only, and tests overwrite stored artefacts to exercise repair paths.
copyWritable :: FilePath -> FilePath -> IO ()
copyWritable source destination = do
  createDirectoryIfMissing True destination
  entries <- listDirectory source
  forM_ entries $ \entry -> do
    let from = source </> entry
        to = destination </> entry
    isDirectory <- doesDirectoryExist from
    if isDirectory
      then copyWritable from to
      else do
        copyFile from to
        permissions <- getPermissions to
        setPermissions to (setOwnerWritable True permissions)

-- | The store directory of a package the seed installed, such as @aihc-base@.
seededPackagePath :: FilePath -> NativeTarget -> String -> IO FilePath
seededPackagePath storeRoot target name = do
  let targetRoot = storeRoot </> nativeTargetStoreDirectory target
  entries <- listDirectory targetRoot
  case filter ((name <> "-") `isPrefixOf`) entries of
    [entry] -> pure (targetRoot </> entry)
    matches -> fail ("expected one " <> name <> " package in " <> targetRoot <> ", found " <> show matches)

-- | Locate a core library source tree, preferring the environment variable the
-- Nix checks set. If that variable is not set, look in the checkout that
-- @AIHC_CORE_LIBS_ROOT@ names. If that variable is not set too, look up from
-- the current directory.
findCoreLibraryRoot :: FilePath -> IO FilePath
findCoreLibraryRoot name = do
  configured <- lookupEnv (coreLibraryEnvironment name)
  checkout <- lookupEnv "AIHC_CORE_LIBS_ROOT"
  case (configured, checkout) of
    (Just root, _) -> validate root
    (Nothing, Just root) -> findUp root
    (Nothing, Nothing) -> getCurrentDirectory >>= findUp
  where
    coreLibraryEnvironment library
      | library == "aihc-base" = "AIHC_BASE_SRC"
      | library == "aihc-prim" = "AIHC_PRIM_SRC"
      | otherwise = "AIHC_CORE_LIBRARY_SRC"
    validate root = do
      exists <- doesFileExist (root </> name <> ".cabal")
      if exists
        then pure root
        else fail (coreLibraryEnvironment name <> " has no " <> name <> ".cabal: " <> root)
    findUp directory = do
      let candidate = directory </> "core-libs" </> name
      exists <- doesFileExist (candidate </> name <> ".cabal")
      if exists
        then pure candidate
        else do
          let parent = takeDirectory directory
          if parent == directory
            then fail ("could not find core-libs/" <> name)
            else findUp parent

createTemporaryDirectory :: String -> IO FilePath
createTemporaryDirectory prefix = do
  tempRoot <- getTemporaryDirectory
  (tempFile, tempHandle) <- openTempFile tempRoot (prefix <> "-XXXXXX")
  hClose tempHandle
  removeFile tempFile
  createDirectory tempFile
  pure tempFile

clangSupportsWasm :: IO Bool
clangSupportsWasm = do
  result <- try (readProcess "clang" ["-print-targets"] "") :: IO (Either IOException String)
  pure $ case result of
    Left _ -> False
    Right targets -> any isWasmTarget (lines targets)
  where
    isWasmTarget line =
      case words line of
        target : _ -> target == "wasm32"
        [] -> False

wasmSysrootAvailable :: IO Bool
wasmSysrootAvailable = do
  result <- try (void wasmSysroot) :: IO (Either IOException ())
  pure (either (const False) (const True) result)

-- | Whether the archive tool that the compiler selects keeps the objects
-- of a foreign target. The compiler takes @AIHC_LLVM_AR@, then @llvm-ar@,
-- then @ar@. The @ar@ of macOS does not keep such objects.
arSupportsForeignObjects :: IO Bool
arSupportsForeignObjects = do
  override <- lookupEnv "AIHC_LLVM_AR"
  llvmArchiveTool <- findExecutable "llvm-ar"
  archiveTool <- findExecutable "ar"
  pure (isJust override || isJust llvmArchiveTool || System.os /= "darwin" || archiveTool /= Just "/usr/bin/ar")
