-- | The steps that build one package: read its description, take it from the
-- store or prepare its build, and publish and finish the result.
module Aihc.Cli.Install.Package
  ( PackageCode (..),
    packageCodeKey,
    readPackageInputs,
    prepareStorePackage,
    prepareLocalPackage,
    fetchStoreEntry,
    publishStorePackage,
    finishPackageBuild,
    storePackageIdentityFrom,
    removeTemporaryStoreRoot,
    packageLinkArguments,
    packageReexports,
    packageLocalReexports,
    archiveIdentityPath,
    moduleObjectPaths,
  )
where

import Aihc.Cabal qualified as Cabal
import Aihc.Cli.ArtifactCache (sourceFilesHash)
import Aihc.Cli.BuildCache (cacheKey, fetchStorePackage, remoteStorePackages, uploadStorePackage)
import Aihc.Cli.BuildStamp
  ( FileDigests,
    knownFileDigest,
    storeEntryName,
  )
import Aihc.Cli.CompilerHeaders (cabalPlatformForTarget)
import Aihc.Cli.Install.ModuleTasks (canonicalPackageText)
import Aihc.Cli.Install.Tools
  ( appendIncludeDirs,
    buildLibraryArchive,
    capiStubOptions,
    capiWrapperObjects,
    compileCapiWrappers,
    compilePackageCFiles,
    compileSpliceForeignFiles,
    configureInputsHash,
    configurePackage,
    dependencyExternalIncludeDirs,
    dependencyIncludeDirs,
    externalIncludeDirs,
    foreignHeadersHash,
    includeDirectoriesHash,
    installPackageHeaders,
    moduleOutputPaths,
    packageUnitIdentity,
    preprocessPackage,
    runConfigureScript,
    spliceForeignObjects,
    wasmSysrootIncludeArguments,
  )
import Aihc.Cli.Install.Types
  ( CompiledPackageModules (..),
    InstallLocations (..),
    InstallResult (..),
    InstallShared (..),
    InstalledPackage (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageBuild (..),
    PublishTarget (..),
    PrepareInputs (..),
    buildImmutable,
    PackageInputs (..),
    Prefetched (..),
    backendOptionsKey,
    checkPrimBoundsKeyParts,
    codeModelKeyParts,
    compilerKeyParts,
    flatKeyParts,
    ltoKeyParts,
    nativeSplicesKeyParts,
    optimizationFlagName,
    optimizationKeyParts,
    profileKeyParts,
    quotePackageKeyParts,
    readStampText,
    reportLog,
    sourceName,
    stableHash,
  )
import Aihc.Cli.PackageManifest (PackageManifest (..), packageArtifactFormatVersion, packageManifestPath, readPackageManifest, writePackageManifest)
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Mixin (PackageView (..), applyMixins, combineMixins)
import Aihc.Hackage.Package (mkPackageName, packageNameOf, showVersion, unFlagAssignment, unFlagName, unPackageName)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Hackage.Util (removeFileIfExists)
import Aihc.Lir.Resolve qualified as Lir
import Aihc.Native (NativeTarget (..), defaultOptimizationLevel, nativeTargetHasFrameworks, targetRunsOnHost)
import Aihc.PackagePlan
  ( PackagePlan (..),
    canonicalPackageName,
    dependencyVersionsFromManifests,
    lookupCoreProvider,
    planBuildContext,
    sourceTreeDigest,
  )
import Aihc.Util.Parallel (parallelMapIO)
import Control.Concurrent.Async (async, wait)
import Control.Concurrent.MVar (modifyMVar)
import Control.Exception (throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (atomicModifyIORef')
import Data.List (intercalate, nub, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.IO.Exception (IOException (..))
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.Process (proc, readCreateProcessWithExitCode)

-- | The code of a package of the graph, for 'resolvedModuleCodeDigest'.
data PackageCode
  = -- | The name of the store entry, which identifies all the code. A build
    -- that finds the package in the store gets the same name.
    StoreCode !Text
  | -- | The digest of the foreign code of a local package. It is empty when
    -- the package has no such code.
    LocalCode !Text

-- | The code of a package that builds. A splice can call the C code of a
-- local package through its modules.
packageCodeKey :: ModuleCompileConfig -> PackageBuild -> IO PackageCode
packageCodeKey config build
  | buildImmutable build = pure (StoreCode (T.pack (buildPackageDirectory build)))
  | null (HackageCabal.cCompileSources info <> HackageCabal.cCompileCxxSources info <> HackageCabal.cCompileAsmSources info <> HackageCabal.cCompileLirSources info) = pure (LocalCode "")
  | otherwise = LocalCode . T.pack <$> archiveInputsHash config (buildSourceRoot build) (buildDependencies build) (buildInputs build) (buildHeaderHash build)
  where
    info = inputCCompileInfo (buildInputs build)

-- | Read what the installer needs from a planned package. The @.cabal@ file
-- is the one the plan already parsed, so it is not read again here.
readPackageInputs :: ModuleCompileConfig -> PackagePlan -> IO PackageInputs
readPackageInputs config plan = do
  let root = planSourcePath plan
      cabalFile = planCabalFile plan
      gpd = planDescription plan
  let context = planBuildContext (cabalPlatformForTarget (compileTarget config)) plan
  configureScript <- case HackageCabal.packageBuildType gpd of
    HackageCabal.Configure -> do
      let script = root </> "configure"
      exists <- doesFileExist script
      unless exists $
        ioError (userError ("The package has build-type Configure but no configure script: " <> script))
      pure (Just script)
    _ -> pure Nothing
  cCompileInfo0 <- either (ioError . userError . ((cabalFile <> ": ") <>)) pure (HackageCabal.collectLibraryCCompileInfoIn context gpd root)
  (applyToFiles, cCompileInfo, pkgConfigKey) <- applyPkgConfigDepends (reportLog config) (compileTarget config) cabalFile cCompileInfo0
  -- A core library counts as one also when the plan installs it from its
  -- directory, as @aihc install core-libs/aihc-prim@ does.
  sourceDigest <-
    if isJust (lookupCoreProvider (unPackageName (planName plan)))
      then Just <$> sourceTreeDigest root
      else pure Nothing
  pure
    PackageInputs
      { inputCabalFile = cabalFile,
        inputDescription = gpd,
        inputContext = context,
        inputRevision = planRevision plan,
        inputPatchDigest = planPatchDigest plan,
        inputSources = applyToFiles <$> HackageCabal.collectLibraryFilesIn (reportLog config) context gpd root,
        inputCCompileInfo = cCompileInfo,
        inputConfigureScript = configureScript,
        inputAutogenIncludes = HackageCabal.collectLibraryAutogenIncludesIn context gpd,
        inputSourceDigest = sourceDigest,
        inputPkgConfigKey = pkgConfigKey
      }

-- | Add the flags of the @pkgconfig-depends@ packages to the C inputs and
-- to the include directories of the sources, as Cabal does.
--
-- pkg-config describes the libraries of the host. Thus only a target whose
-- code runs on the host gets the flags. If pkg-config is not available, or
-- it does not know a package, the build continues without the flags and a
-- warning tells why. The headers can then come from @CPATH@, and a missing
-- header stops the build with its own error. Cabal also continues when a
-- flag of the package can turn off the dependency.
--
-- The first result adds the include directories to the sources. The third
-- result is for the store key. The flags change what the package
-- compiles and links, so a store entry built without them must not serve a
-- build that has them. The key is empty when pkg-config does not run, thus
-- the other packages keep their store keys.
applyPkgConfigDepends :: (String -> IO ()) -> NativeTarget -> FilePath -> HackageCabal.CCompileInfo -> IO ([HackageCabal.FileInfo] -> [HackageCabal.FileInfo], HackageCabal.CCompileInfo, [Text])
applyPkgConfigDepends report target cabalFile cInfo
  | null packages || not (targetRunsOnHost target) = pure (id, cInfo, [])
  | otherwise = do
      cflags <- query "--cflags"
      libs <- query "--libs"
      case (cflags, libs) of
        (Right compileFlags, Right linkFlags) -> do
          let apply files = HackageCabal.applyPkgConfigFlags compileFlags linkFlags files cInfo
          pure (fst . apply, snd (apply []), [pkgConfigKey (Just (compileFlags, linkFlags))])
        (Left problem, _) -> warn problem
        (_, Left problem) -> warn problem
  where
    packages = HackageCabal.cCompilePkgconfigDepends cInfo
    query option = do
      result <- try (readCreateProcessWithExitCode (proc "pkg-config" (option : packages)) "")
      pure $ case result of
        Left err -> Left (show (err :: IOException))
        Right (ExitSuccess, output, _) -> Right (words output)
        Right (ExitFailure _, _, errors) -> Left (unwords (lines errors))
    warn problem = do
      report (cabalFile <> ": warning: pkg-config gave no flags for " <> unwords packages <> ": " <> problem)
      pure (id, cInfo, [pkgConfigKey Nothing])
    pkgConfigKey result = T.pack (show (packages, result :: Maybe ([String], [String])))

-- | Prepare an immutable package for the store, unless the store has it.
prepareStorePackage :: InstallShared -> ModuleCompileConfig -> Prefetched -> Bool -> Bool -> PrepareInputs -> IO (InstalledPackage, Maybe PackageBuild)
prepareStorePackage shared config prefetched named reinstall sources = do
  let storeRoot = locationStoreRoot (sharedLocations shared)
      dependencies = prepareDependencies sources
      inputs = preparePackageInputs sources
      configured = prepareConfigured sources
  (packageDirectory, unitIdentity, storeKey) <- storePackageIdentity config dependencies inputs
  forM_ dependencies $ \dependency ->
    unless (installedImmutable dependency) $
      ioError
        ( userError
            ( "The package "
                <> T.unpack unitIdentity
                <> " is installed into the store but depends on the local package "
                <> T.unpack (installedIdentity dependency)
                <> ". Pass --immutable to install both into the store."
            )
        )
  let storePath = storeRoot </> packageDirectory
  exists <- doesDirectoryExist storePath
  staged <- case Map.lookup packageDirectory (compileStagedPackages config) of
    Just path | not exists -> do
      complete <- doesDirectoryExist path
      pure (if complete then Just path else Nothing)
    _ -> pure Nothing
  case staged of
    _
      | exists && not reinstall -> reuse storePath
    Just path
      | not reinstall -> reuse path
    _ -> do
      createDirectoryIfMissing True storeRoot
      -- The prefetch task asked the remote build cache for this entry
      -- already, unless it computed a different entry.
      let asked = prefetchedAsked prefetched && prefetchedIdentity prefetched == Just (T.pack packageDirectory)
      fetched <-
        if reinstall || asked
          then pure False
          else fetchStoreEntry shared config named storeKey storeRoot storePath packageDirectory
      if fetched
        then reuse storePath
        else do
          -- The script task does not run the configure script of a package
          -- that the prefetch found. Such a package builds only when the
          -- prefetch computed a different entry.
          configuredNow <- case (configured, inputConfigureScript inputs) of
            (Nothing, Just _) -> runConfigureScript config (storeRoot </> ".configure") inputs
            _ -> pure configured
          temporaryRoot <- createTemporaryStoreRoot shared storeRoot packageDirectory
          atomicModifyIORef' (sharedTemporaryRoots shared) (\roots -> (Set.insert temporaryRoot roots, ()))
          let target =
                PublishTarget
                  { publishStorePath = storePath,
                    publishReplaces = exists,
                    publishStoreKey = storeKey
                  }
          preparePackageBuild config packageDirectory unitIdentity temporaryRoot (Just target) sources {prepareConfigured = configuredNow}
  where
    -- A package of the store, or a package that an install around this
    -- one finished and did not publish yet. See 'compileStagedPackages'.
    reuse path = do
      package <- loadInstalledPackage True path
      requireInstalledFlags config named package
      pure (package, Nothing)

-- | Get a store package from the remote build cache into a temporary root,
-- and then rename the root to the store entry. The result is true when the
-- store entry is there. A store package of the remote store that this
-- build cannot use is a miss, and the package builds.
fetchStoreEntry :: InstallShared -> ModuleCompileConfig -> Bool -> Text -> FilePath -> FilePath -> FilePath -> IO Bool
fetchStoreEntry shared config named storeKey storeRoot storePath packageDirectory =
  case sharedBuildCache shared of
    Just cache | remoteStorePackages cache -> do
      createDirectoryIfMissing True storeRoot
      temporaryRoot <- createTemporaryStoreRoot shared storeRoot packageDirectory
      fetched <- fetchStorePackage cache storeKey temporaryRoot
      usable <- if fetched then usableStorePackage temporaryRoot else pure False
      placed <-
        if not usable
          then pure False
          else do
            renamed <- try (renameDirectory temporaryRoot storePath)
            case renamed of
              Right () -> pure True
              -- A different process put the same entry in the store.
              Left (_ :: IOException) -> doesDirectoryExist storePath
      removeTemporaryStoreRoot temporaryRoot
      when placed $
        compileVerbose config ("Store package from the build cache: " <> packageDirectory)
      pure placed
    _ -> pure False
  where
    -- The manifest must name the store entry, and the entry must have the
    -- outputs that this build needs.
    usableStorePackage directory = do
      loaded <- try (loadInstalledPackage True directory >>= \package -> requireInstalledFlags config named package >> pure package)
      pure $ case loaded of
        Right package -> installedIdentity package == T.pack packageDirectory
        Left (_ :: IOException) -> False

-- | Move a built package from its temporary root to its store entry.
publishStorePackage :: InstallShared -> PackageBuild -> PublishTarget -> InstalledPackage -> IO InstalledPackage
publishStorePackage shared build target built = do
  let storePath = publishStorePath target
      temporaryRoot = buildPath build
  when (publishReplaces target) (removeDirectoryRecursive storePath)
  publishResult <- try (renameDirectory temporaryRoot storePath)
  package <- case publishResult of
    Right () -> do
      let published = setInstalledStorePath storePath built
      when (plainStorePackage published) $
        forM_ (sharedBuildCache shared) $ \cache ->
          uploadStorePackage cache (publishStoreKey target) storePath
      pure published
    Left err -> do
      published <- doesDirectoryExist storePath
      if published
        then loadInstalledPackage True storePath
        else throwIO (err :: IOException)
  removeTemporaryStoreRoot temporaryRoot
  atomicModifyIORef' (sharedTemporaryRoots shared) (\roots -> (Set.delete temporaryRoot roots, ()))
  pure package

-- | Whether a store package has code and no kept outputs. The key of a
-- store package does not have these flags, and the remote store keeps one
-- entry for each key. Thus only this form goes into the remote store, and
-- each build that needs code can use it.
plainStorePackage :: InstalledPackage -> Bool
plainStorePackage package =
  not (any (`elem` packageManifestFlags (installedManifest package)) ["no-code", "keep-core", "remarks", "keep-grin", "keep-lir", "keep-native"])

-- | Prepare a local package to build in place under the build root.
prepareLocalPackage :: ModuleCompileConfig -> Bool -> FilePath -> PrepareInputs -> IO (InstalledPackage, Maybe PackageBuild)
prepareLocalPackage config reinstall buildRoot sources = do
  let (packageDirectory, unitIdentity) = localPackageIdentity (preparePackageInputs sources)
      buildPath = buildRoot </> packageDirectory
  exists <- doesDirectoryExist buildPath
  when (exists && reinstall) (removeDirectoryRecursive buildPath)
  createDirectoryIfMissing True buildPath
  preparePackageBuild config packageDirectory unitIdentity buildPath Nothing sources

-- | The flags the store entry was built with must cover the flags of this
-- install: the entry is never changed, so a missing output stays missing.
-- The extra outputs matter for the package the user named; a dependency
-- only has to have code when code is wanted.
requireInstalledFlags :: ModuleCompileConfig -> Bool -> InstalledPackage -> IO ()
requireInstalledFlags config named package = do
  let built = packageManifestFlags (installedManifest package)
      missing =
        [ flag
        | named,
          (wanted, flag) <-
            [ (compileKeepCore config, "keep-core"),
              (compileRemarks config, "remarks"),
              (compileKeepGrin config, "keep-grin"),
              (compileKeepLir config, "keep-lir"),
              (compileKeepNative config, "keep-native")
            ],
          wanted,
          flag `notElem` built
        ]
          <> ["code" | not (compileNoCode config), "no-code" `elem` built]
  unless (null missing) $
    ioError
      ( userError
          ( "The store holds "
              <> T.unpack (installedIdentity package)
              <> " built without "
              <> intercalate ", " (map (("--" <>) . T.unpack) missing)
              <> ". Pass --reinstall to build it again."
          )
      )

-- | Apply the answers of the configure script, preprocess a package, and
-- record what its finish needs. The package is returned as its dependents
-- see it while it builds.
preparePackageBuild :: ModuleCompileConfig -> FilePath -> Text -> FilePath -> Maybe PublishTarget -> PrepareInputs -> IO (InstalledPackage, Maybe PackageBuild)
preparePackageBuild config packageDirectory unitIdentity buildPath target sources = do
  let root = prepareSourceRoot sources
      dependencies = prepareDependencies sources
      headerPackages = prepareHeaderPackages sources
      inputs = preparePackageInputs sources
      configured = prepareConfigured sources
      verbose = compileVerbose config
  verbose ("Read Cabal package: " <> root)
  let gpd = inputDescription inputs
      packageNameText = HackagePackage.packageNameText (packageNameOf gpd)
  (configuredFiles, configuredCInfo) <- configurePackage root packageNameText inputs configured
  storeHeaderDirs <- dependencyIncludeDirs headerPackages
  headerHash <- includeDirectoriesHash storeHeaderDirs
  externalHeaderDirs <- dependencyExternalIncludeDirs headerPackages
  let dependencyVersions =
        dependencyVersionsFromManifests
          [(installedName dependency, installedVersion dependency) | dependency <- dependencies]
      headerDirs = nub (storeHeaderDirs <> externalHeaderDirs)
      cCompileInfo = configuredCInfo {HackageCabal.cCompileIncludeDirs = nub (HackageCabal.cCompileIncludeDirs configuredCInfo <> headerDirs)}
      sourceFiles = map (appendIncludeDirs headerDirs) configuredFiles
  installPackageHeaders root buildPath configuredCInfo
  toolDirectories <- prepareTools sources
  files <- preprocessPackage config dependencyVersions root buildPath (nub (map takeDirectory (buildPath : maybe [] (pure . publishStorePath) target))) (inputConfigureScript inputs) toolDirectories headerHash cCompileInfo sourceFiles
  reexports <- either (ioError . userError) pure (packageReexports unitIdentity inputs dependencies)
  localReexports <- either (ioError . userError) pure (packageLocalReexports unitIdentity inputs reexports)
  -- The name of a store entry already identifies the headers of the package.
  localHeaderHash <- if isJust target then pure "" else foreignHeadersHash config root buildPath cCompileInfo
  let build =
        PackageBuild
          { buildSourceRoot = root,
            buildPath = buildPath,
            buildPublishTarget = target,
            buildPackageDirectory = packageDirectory,
            buildUnitIdentity = unitIdentity,
            buildInputs = inputs,
            buildFiles = files,
            buildCCompileInfo = cCompileInfo,
            buildExternalIncludeDirs = externalIncludeDirs root configured configuredCInfo,
            buildHeaderHash = headerHash <> localHeaderHash,
            buildReexports = reexports,
            buildLocalReexports = localReexports,
            buildDependencies = dependencies,
            buildCObjects = Nothing
          }
      -- The compiled modules are known once the modules are parsed; the
      -- manifest written at the finish names them.
      manifest = packageBuildManifest config build []
  cObjects <- startPackageCFiles config build
  pure (installedPackageOf build (InstallResult buildPath [] []) manifest, Just build {buildCObjects = cObjects})

-- | Start the compile of the C sources of a package when the archive of the
-- package must be made again whatever its modules do: when there is no
-- archive, or when the inputs of the archive changed. The C sources do not
-- depend on the modules of the package, so the compile runs while the
-- modules compile, and not after them. The result is the action that waits
-- for the objects. Otherwise, 'finishPackageBuild' decides at the finish.
startPackageCFiles :: ModuleCompileConfig -> PackageBuild -> IO (Maybe (IO [FilePath]))
startPackageCFiles config build
  | compileNoCode config = pure Nothing
  | otherwise = do
      let storePath = buildPath build
          archive = storePath </> "lib" </> "lib" <> T.unpack (HackagePackage.packageNameText (packageNameOf (inputDescription (buildInputs build)))) <> ".a"
      archiveInputs <- archiveInputsHash config (buildSourceRoot build) (buildDependencies build) (buildInputs build) (buildHeaderHash build)
      previous <- readStampText (storePath </> "lib" </> "archive.hash")
      archiveExists <- doesFileExist archive
      if archiveExists && previous == Just archiveInputs
        then pure Nothing
        else do
          compiling <- async (compilePackageCFiles (compileTarget config) (compileOptimization config) (compileProfile config) (compileHeaderDirectory config) (compileVerbose config) (buildSourceRoot build) storePath (buildCCompileInfo build))
          pure (Just (wait compiling))

installedPackageOf :: PackageBuild -> InstallResult -> PackageManifest -> InstalledPackage
installedPackageOf build result manifest =
  InstalledPackage
    { installedResult = result,
      installedName = packageManifestName manifest,
      installedVersion = packageManifestVersion manifest,
      installedIdentity = T.pack (buildPackageDirectory build),
      installedImmutable = buildImmutable build,
      installedManifest = manifest
    }

-- | Resolve Cabal module reexports to their original package units.
packageReexports :: Text -> PackageInputs -> [InstalledPackage] -> Either String (Map.Map Text (Text, Text))
packageReexports identity inputs dependencies = do
  declarations <- HackageCabal.collectLibraryReexportsIn context description
  let mixins = combineMixins canonicalPackageText (HackageCabal.collectLibraryMixinsIn context description)
      localModules = HackageCabal.collectLibraryExposedModulesIn context description
      self = HackagePackage.packageNameText (packageNameOf description)
      originals =
        [(self, name, (identity, name)) | name <- localModules]
          <> [ (viewPackage view, name, Map.findWithDefault (viewUnit view, name) name (viewReexports view))
             | view <- applyMixins Set.empty mixins (map installedView dependencies),
               name <- viewModules view
             ]
      resolve seen declaration
        | HackageCabal.reexportName declaration `elem` seen = Left ("Cyclic Cabal module reexport: " <> T.unpack (HackageCabal.reexportName declaration))
        | otherwise = do
            let name = HackageCabal.reexportOriginal declaration
                qualifier = HackageCabal.reexportPackage declaration
                canonical = canonicalPackageName . mkPackageName . T.unpack
                matches package = maybe True ((== canonical package) . canonical) qualifier
                direct = [origin | (package, original, origin) <- originals, original == name, matches package]
                aliases =
                  [ alias
                  | alias <- declarations,
                    HackageCabal.reexportName alias == name,
                    HackageCabal.reexportName alias /= HackageCabal.reexportName declaration,
                    matches self
                  ]
            indirect <- if null direct then traverse (resolve (HackageCabal.reexportName declaration : seen)) aliases else pure []
            case nub (direct <> indirect) of
              [origin] -> Right origin
              [] -> Left ("Cabal module reexport not found: " <> T.unpack name)
              _ -> Left ("Ambiguous Cabal module reexport: " <> T.unpack name)
  entries <- traverse (\declaration -> (HackageCabal.reexportName declaration,) <$> resolve [] declaration) declarations
  let grouped = Map.fromListWith (<>) [(name, [origin]) | (name, origin) <- entries]
  forM_ (Map.toList grouped) $ \(name, origins) ->
    when (length (nub origins) /= 1) (Left ("Conflicting Cabal module reexports: " <> T.unpack name))
  pure (Map.fromList entries)
  where
    context = inputContext inputs
    description = inputDescription inputs

-- | The modules and the reexports of an installed package.
installedView :: InstalledPackage -> PackageView
installedView installed =
  PackageView
    { viewPackage = installedName installed,
      viewUnit = packageManifestUnitId manifest,
      viewModules = packageManifestModules manifest,
      viewReexports = packageManifestReexports manifest
    }
  where
    manifest = installedManifest installed

-- | The reexports that the modules of the package see, from the alias to
-- its original module. The modules of the package do not see a reexport
-- of the main library, as in GHC. A reexport that a sub-library declares
-- is different: the other components that depend on the sub-library see
-- it. For example, the sub-library @tabular@ of @happy-lib@ reexports
-- @Paths_happy_lib@ as @Happy.Paths@, and the sub-library @backend-lalr@
-- imports @Happy.Paths@. The package builds all its libraries as one
-- unit, thus all its modules see these aliases.
packageLocalReexports :: Text -> PackageInputs -> Map.Map Text (Text, Text) -> Either String (Map.Map Text Text)
packageLocalReexports identity inputs reexports = do
  declarations <- HackageCabal.collectLibraryReexportsIn (inputContext inputs) (inputDescription inputs)
  pure $
    Map.fromList
      [ (name, original)
      | declaration <- declarations,
        HackageCabal.reexportSubLibrary declaration,
        let name = HackageCabal.reexportName declaration,
        Just (origin, original) <- [Map.lookup name reexports],
        origin == identity,
        name /= original
      ]

packageBuildManifest :: ModuleCompileConfig -> PackageBuild -> [Text] -> PackageManifest
packageBuildManifest config build compiledModules =
  PackageManifest
    { packageManifestName = HackagePackage.packageNameText (packageNameOf gpd),
      packageManifestVersion = T.pack (showVersion (Cabal.packageVersion gpd)),
      packageManifestIdentity = T.pack (buildPackageDirectory build),
      packageManifestUnitId = buildUnitIdentity build,
      packageManifestDependencies = sortOn id (map installedIdentity (buildDependencies build)),
      packageManifestModules = Set.toAscList (Set.fromList (HackageCabal.collectLibraryExposedModulesIn (inputContext inputs) gpd <> Map.keys (buildReexports build))),
      packageManifestReexports = buildReexports build,
      packageManifestCompiledModules = sortOn id compiledModules,
      packageManifestFlags = compileFlagNames config,
      packageManifestCabalFlags = Map.fromList [(T.pack (unFlagName flag), value) | (flag, value) <- unFlagAssignment (HackageCabal.contextFlags (inputContext inputs))],
      packageManifestCxxStdLib = not (null (HackageCabal.cCompileCxxSources (buildCCompileInfo build))),
      packageManifestLinkArguments = map T.pack (packageLinkArguments (compileTarget config) (buildCCompileInfo build)),
      packageManifestIncludeDirs = map T.pack (buildExternalIncludeDirs build)
    }
  where
    inputs = buildInputs build
    gpd = inputDescription inputs

-- | The arguments that link the system libraries a package names in its
-- Cabal file, for the linker of the target.
packageLinkArguments :: NativeTarget -> HackageCabal.CCompileInfo -> [String]
packageLinkArguments target = HackageCabal.cCompileLinkArguments (nativeTargetHasFrameworks target)

-- | Archive the compiled modules of a package and write its manifest.
finishPackageBuild :: FileDigests -> ModuleCompileConfig -> PackageBuild -> CompiledPackageModules -> IO InstalledPackage
finishPackageBuild digests config build compiled = do
  let target = compileTarget config
      verbose = compileVerbose config
      inputs = buildInputs build
      root = buildSourceRoot build
      storePath = buildPath build
      dependencies = buildDependencies build
      cCompileInfo = buildCCompileInfo build
      packageNameText = HackagePackage.packageNameText (packageNameOf (inputDescription inputs))
      parsed = compiledSources compiled
      written = compiledWritten compiled
      reused = compiledReused compiled
  unless (compileNoCode config) $ do
    let archive = storePath </> "lib" </> "lib" <> T.unpack packageNameText <> ".a"
    -- A @--lto@ archive holds the wrapper and C objects only: the Haskell
    -- code of the package reaches the executable as System FC.
    capiWrappersChanged <- compileCapiWrappers config (capiStubOptions (buildFiles build) cCompileInfo) (not (buildImmutable build)) storePath (map sourceName parsed)
    foreignFilesChanged <- compileSpliceForeignFiles config (buildFiles build) cCompileInfo (not (buildImmutable build)) storePath parsed
    let wrappersChanged = capiWrappersChanged || foreignFilesChanged
    moduleObjects <- moduleObjectPaths (not (compileLto config)) storePath target (map sourceName parsed)
    -- The archive follows its objects and the C sources. The stamp of the C
    -- sources is its own file, because 'startPackageCFiles' reads it before
    -- the modules compile.
    archiveInputs <- archiveInputsHash config root dependencies inputs (buildHeaderHash build)
    let stampPath = storePath </> "lib" </> "archive.hash"
        identityPath = archiveIdentityPath storePath
    -- A local package records the identity of its archive: the C sources and
    -- the digest of each object. The digests are in the table of the install,
    -- because the stamps of the units name the objects. Thus no step reads
    -- the archive. A unit that compiled to the same object keeps the archive.
    -- An archive that an interrupted build did not write again is found also.
    -- A store package does not need the identity: the name of its directory
    -- identifies its content.
    identity <-
      if buildImmutable build
        then pure Nothing
        else do
          canonicalRoot <- canonicalizePath storePath
          members <- flip parallelMapIO moduleObjects $ \object -> do
            let member = makeRelative storePath object
            digest <- knownFileDigest digests (canonicalRoot </> member)
            pure (T.pack member, digest)
          pure (Just (stableHash (BS8.pack archiveInputs : concat [[TE.encodeUtf8 member, TE.encodeUtf8 digest] | (member, digest) <- members])))
    archiveExists <- doesFileExist archive
    current <- case identity of
      Nothing -> do
        previous <- readStampText stampPath
        pure (archiveExists && Set.null written && not wrappersChanged && previous == Just archiveInputs)
      Just _ -> do
        previous <- readStampText identityPath
        pure (archiveExists && previous == identity)
    if current
      then verbose ("Reuse archive: " <> archive)
      else do
        -- Remove the old identity first. Thus, a failed archive step never
        -- leaves an identity that does not agree with the archive.
        removeFileIfExists identityPath
        cObjects <- fromMaybe (compilePackageCFiles target (compileOptimization config) (compileProfile config) (compileHeaderDirectory config) verbose root storePath cCompileInfo) (buildCObjects build)
        buildLibraryArchive target verbose archive (moduleObjects <> cObjects)
        BS8.writeFile stampPath (BS8.pack archiveInputs)
        forM_ identity (BS8.writeFile identityPath . BS8.pack)
  let manifest = packageBuildManifest config build (map sourceName parsed)
  writePackageManifest (packageManifestPath storePath) manifest
  pure (installedPackageOf build (InstallResult storePath (Set.toAscList written) (Set.toAscList reused)) manifest)

-- | The file that holds the identity of the archive of a local package. It
-- changes with each member of the archive. The argument is the directory of
-- the package.
archiveIdentityPath :: FilePath -> FilePath
archiveIdentityPath packageDirectory = packageDirectory </> "lib" </> "archive.identity"

-- | The names of the flags an installed package records in its manifest.
compileFlagNames :: ModuleCompileConfig -> [Text]
compileFlagNames config =
  [ flag
  | (set, flag) <-
      [ (compileKeepCore config, "keep-core"),
        (compileRemarks config, "remarks"),
        (compileKeepGrin config, "keep-grin"),
        (compileKeepLir config, "keep-lir"),
        (compileKeepNative config, "keep-native"),
        (compileLint config, "lint"),
        (compileCheckPrimBounds config, "check-prim-bounds"),
        (compileLto config, "lto"),
        (compileNoCode config, "no-code"),
        (compileOptimization config /= defaultOptimizationLevel, optimizationFlagName (compileOptimization config))
      ],
    set
  ]

-- | The objects of a set of modules: one for each module when the modules
-- have objects, the objects of the capi wrappers of the package, and the
-- objects of the foreign source files that the splices of the package
-- added.
--
-- The wrapper objects are found on disk rather than reported by the backend,
-- because 'compileCapiWrappers' writes them for all the modules together, and
-- a build that changed no wrapper keeps the objects it built before.
--
-- A module with no declarations has an empty object file. The linker
-- refuses an empty file, so these objects are not in the list.
moduleObjectPaths :: Bool -> FilePath -> NativeTarget -> [Text] -> IO [FilePath]
moduleObjectPaths withModuleObjects root target names = do
  capiObjects <- capiWrapperObjects root
  foreignObjects <- spliceForeignObjects root
  moduleObjects <- catMaybes <$> parallelMapIO existing [outputObjectPath (paths name) | withModuleObjects, name <- names]
  pure (sortOn id (moduleObjects <> capiObjects <> foreignObjects))
  where
    paths = moduleOutputPaths root target
    existing object = do
      size <- getFileSize object
      pure (if size > 0 then Just object else Nothing)

-- | The directory name and unit identity of a package in the store.
--
-- The fingerprint is a function of the plan: the package name and version,
-- the cabal flags and revision the plan decided, the compiler, the target,
-- and the identities of the dependencies. It does not read the sources of
-- a Hackage release, because a release never changes. When aihc patches the
-- release, the digest of the patches is a part of it. It reads the sources
-- of a core library, because @AIHC_CORE_LIBS_ROOT@ can give one compiler
-- different core-libs sources. It reads the flags that pkg-config gave for
-- the @pkgconfig-depends@ of the package, because they come from the host,
-- not from the plan.
storePackageIdentity :: ModuleCompileConfig -> [InstalledPackage] -> PackageInputs -> IO (FilePath, Text, Text)
storePackageIdentity config dependencies = storePackageIdentityFrom config (map installedIdentity dependencies)

-- | 'storePackageIdentity' from the identities of the dependencies.
storePackageIdentityFrom :: ModuleCompileConfig -> [Text] -> PackageInputs -> IO (FilePath, Text, Text)
storePackageIdentityFrom config dependencyIdentities inputs = do
  let (unitIdentity, packageNameText, packageVersionText) = packageUnitIdentity inputs
      cInputs = inputCCompileInfo inputs
      -- A configure script answers for the sysroot it saw, and its answers
      -- reach the Haskell sources through the CPP pass, so they count even
      -- without code.
      -- So does hsc2hs, which computes its constants with the C compiler of
      -- the target.
      usesPreprocessor = any (isJust . HackageCabal.fileInfoPreprocessor) <$> inputSources inputs
      usesSysroot = isJust (inputConfigureScript inputs) || not (compileNoCode config || (null (HackageCabal.cCompileSources cInputs) && null (HackageCabal.cCompileCxxSources cInputs) && null (HackageCabal.cCompileAsmSources cInputs)))
  cSysrootArguments <-
    case compileTarget config of
      Wasm32Wasip3 -> do
        needed <- if usesSysroot then pure True else usesPreprocessor
        if needed then wasmSysrootIncludeArguments Wasm32Wasip3 else pure []
      -- The other targets have no sysroot. Thus the search for the sources
      -- is not necessary.
      _ -> pure []
  let fingerprint =
        stableHash
          ( map
              TE.encodeUtf8
              ( packageArtifactFormatVersion
                  : T.pack (packageOptionsKey config)
                  : T.pack (show cSysrootArguments)
                  : packageNameText
                  : packageVersionText
                  : packageFlagsKey inputs
                  : packageSubLibrariesKey inputs
                    <> inputPkgConfigKey inputs
                    <> maybe [] (pure . T.pack) (inputSourceDigest inputs)
                    <> maybe [] (pure . T.pack . ("patches " <>)) (inputPatchDigest inputs)
                    <> sortOn id dependencyIdentities
              )
          )
  let packageDirectory = T.unpack (storeEntryName unitIdentity (T.pack fingerprint))
  -- The name of the store entry has 16 digits of the fingerprint. The key
  -- of the remote build cache has all of them, because many machines can
  -- write to one remote store.
  pure (packageDirectory, unitIdentity, cacheKey ["aihc-store-2", T.pack packageDirectory, T.pack fingerprint])

-- | The cabal flags the plan decided and the revision it read, so that a
-- package built with a flag on and with it off are two store entries.
packageFlagsKey :: PackageInputs -> Text
packageFlagsKey inputs =
  T.pack
    ( show
        ( sortOn fst [(unFlagName flag, value) | (flag, value) <- unFlagAssignment (HackageCabal.contextFlags (inputContext inputs))],
          inputRevision inputs
        )
    )

-- | The sub-libraries that other packages of the plan or the selected test
-- suites of the package depend on, so that a package built with one of them
-- and without it are two store entries. A
-- package without such a sub-library adds nothing to its key.
packageSubLibrariesKey :: PackageInputs -> [Text]
packageSubLibrariesKey inputs =
  [ T.pack (show ("sub-libraries" :: String, Set.toAscList libraries))
  | let libraries = HackageCabal.contextSubLibraries (inputContext inputs),
    not (Set.null libraries)
  ]

-- | The directory name and unit identity of a package in a build directory.
localPackageIdentity :: PackageInputs -> (FilePath, Text)
localPackageIdentity inputs =
  let (unitIdentity, _, _) = packageUnitIdentity inputs
   in (T.unpack unitIdentity, unitIdentity)

-- | What the package archive depends on besides the module objects.
archiveInputsHash :: ModuleCompileConfig -> FilePath -> [InstalledPackage] -> PackageInputs -> String -> IO String
archiveInputsHash config root dependencies inputs headerHash = do
  let cInputs = inputCCompileInfo inputs
  lirSources <- lirSourceFiles (HackageCabal.cCompileLirSources cInputs)
  sourceHash <- sourceFilesHash root (inputCabalFile inputs : HackageCabal.cCompileSources cInputs <> HackageCabal.cCompileCxxSources cInputs <> HackageCabal.cCompileAsmSources cInputs <> lirSources)
  -- A build without code compiles no C source. It must also work without a
  -- sysroot.
  cSysrootArguments <-
    if compileNoCode config || (null (HackageCabal.cCompileSources cInputs) && null (HackageCabal.cCompileCxxSources cInputs) && null (HackageCabal.cCompileAsmSources cInputs))
      then pure []
      else wasmSysrootIncludeArguments (compileTarget config)
  -- The C sources include the headers configure wrote.
  configureHash <- maybe (pure "") (configureInputsHash config) (inputConfigureScript inputs)
  pure
    ( stableHash
        ( map
            TE.encodeUtf8
            ( T.pack (backendOptionsKey config)
                : T.pack sourceHash
                : T.pack (show cSysrootArguments)
                : T.pack configureHash
                : T.pack headerHash
                : sortOn id (map installedIdentity dependencies)
            )
        )
    )

-- | Every file the Lir sources of a package depend on: the sources the
-- Cabal file names and the files their includes reach. A unit that is only
-- included is named by no field, so nothing else would fingerprint it, and
-- an edit to it would leave a stale store entry behind.
--
-- A source that does not parse is left to the compile step, which reports
-- it properly. Hashing the file itself is right in the meantime: it is what
-- the expansion would have read first.
lirSourceFiles :: [FilePath] -> IO [FilePath]
lirSourceFiles sources = concat <$> mapM expand sources
  where
    expand source = do
      exists <- doesFileExist source
      if not exists
        then pure [source]
        else do
          result <- Lir.loadModuleWithIncludes source
          pure (source : either (const []) snd result)

-- | The part of the configuration that changes what a package is: the
-- compiler, the target, the optimization level, whether the package stops
-- at System FC, whether its array primitives check their bounds, and
-- whether its heap objects have era words. Flags that add or drop outputs,
-- such as @--keep-core@, or that only check, such as @--lint@, are
-- recorded in the manifest instead.
packageOptionsKey :: ModuleCompileConfig -> String
packageOptionsKey config = stableHash (compilerKeyParts config <> optimizationKeyParts config <> ltoKeyParts config <> checkPrimBoundsKeyParts config <> codeModelKeyParts config <> nativeSplicesKeyParts config <> quotePackageKeyParts config <> flatKeyParts config <> profileKeyParts config)

-- | The temporary root of a store package: a directory with the name of
-- the store entry, in the staging directory of the install. See
-- 'sharedStagingRoot'.
createTemporaryStoreRoot :: InstallShared -> FilePath -> FilePath -> IO FilePath
createTemporaryStoreRoot shared storeRoot packageDirectory = do
  staging <- modifyMVar (sharedStagingRoot shared) $ \current ->
    case current of
      Just path -> pure (current, path)
      Nothing -> do
        (path, handle) <- openBinaryTempFile storeRoot ".tmp-install-.d"
        hClose handle
        removeFile path
        createDirectory path
        pure (Just path, path)
  let path = staging </> packageDirectory
  removeTemporaryStoreRoot path
  createDirectory path
  pure path

removeTemporaryStoreRoot :: FilePath -> IO ()
removeTemporaryStoreRoot path = do
  exists <- doesDirectoryExist path
  when exists (removeDirectoryRecursive path)

setInstalledStorePath :: FilePath -> InstalledPackage -> InstalledPackage
setInstalledStorePath storePath installed =
  installed
    { installedResult =
        (installedResult installed)
          { installStorePath = storePath
          }
    }

-- | An installed package, from its manifest. The modules it holds are
-- read on request through a 'ModuleProvider'.
loadInstalledPackage :: Bool -> FilePath -> IO InstalledPackage
loadInstalledPackage immutable storePath = do
  manifestResult <- readPackageManifest (packageManifestPath storePath)
  manifest <- either (ioError . userError . ("Invalid installed package manifest: " <>)) pure manifestResult
  pure
    InstalledPackage
      { installedResult = InstallResult storePath [] (packageManifestModules manifest),
        installedName = packageManifestName manifest,
        installedVersion = packageManifestVersion manifest,
        installedIdentity = packageManifestIdentity manifest,
        installedImmutable = immutable,
        installedManifest = manifest
      }
