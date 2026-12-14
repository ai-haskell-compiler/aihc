{-# LANGUAGE OverloadedStrings #-}

-- | Run the splices of a module in a WebAssembly engine.
--
-- A build that has 'withSplices' in its compile config gives each module
-- with splices to 'runSplices'. For one module, 'runSplices' does these
-- steps:
--
-- 1. Build an engine image for @wasm32-wasip3@. The image has the guest
--    program and the packages that the module can import.
-- 2. Write a package with one module, the splice module of
--    "Aihc.Th.Splices", and install it with the position-independent code
--    model.
-- 3. Link the package as a shared module and load it into the image.
-- 4. Give the caller a function that runs the closure of one splice,
--    answers its requests, and converts its result to the surface syntax.
--    The caller runs the splices in source order.
--
-- The splice code has no access to the build machine, apart from read
-- access to the directory of the package. See "Aihc.Wasm.Engine".
--
-- The body of a splice can use the modules of its own package that the
-- module imports. The splice package has a copy of each of these modules,
-- and compiles them again. The names of the copies have the package id of
-- the splice package. Thus, the compiler changes that package id to the
-- package id of the original package in each message from the splice, and
-- back in each reply. A module of the same dependency cycle as the module
-- is not available.
--
-- For @reify@, the build gives the facts of the names of the module and of
-- its own package. The facts of the other names come from the type
-- artifacts of the packages that the splice package depends on, in the
-- store.
--
-- The splices of a package run in a native program with no sandbox, not in
-- the WebAssembly engine, in two cases:
--
-- * The user trusts the package with @--unsafe-disable-th-sandbox=PACKAGE@.
-- * The build has @--th-sandboxing=off-by-default@, and the host can run
--   the code of the target. This is the default of the command line.
--
-- 'withSpliceOptions' and 'withNativeSplices' set this. The splice package
-- then also has an executable, which gives the
-- closures of the splices to "Aihc.TH.NativeEngine". The build installs the
-- package and builds the executable for a native target, with the same
-- store as the build of the module. Thus, the packages that the module
-- imports are already in the store, and the build uses them again. The
-- program speaks the protocol of the engine, so the requests of a splice
-- get the same answers.
module Aihc.Cli.Splice
  ( withSplices,
    withSandboxedSplices,
    withNativeSplices,
    withSpliceOptions,
    runSplices,
  )
where

import Aihc.Cli.Build (buildWithConfig)
import Aihc.Cli.Install (InstallResult (..), ModuleCompileConfig (..), SpliceGate, installWithConfig, newSpliceGate, withSpliceGate)
import Aihc.Cli.ModuleProvider (moduleNameDirectory, readTypeArtifactFile)
import Aihc.Cli.Options (BuildOptions (..), InstallOptions (..), PlanOptions (..), SpliceOptions (..), ThSandboxing (..), defaultPlanOptions)
import Aihc.Cli.PackageManifest (PackageManifest (..), packageManifestPath, readPackageManifest)
import Aihc.Cli.Progress (quietProgress)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.TypeArtifact (TypeArtifact (..))
import Aihc.Hackage.Package (PackageName, Version, mkPackageName, versionFromList)
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.Resolve (OperatorFixity)
import Aihc.Resolve.Types (GlobalName (..), PackageId (..))
import Aihc.Th.Reify (exportedFixity)
import Aihc.Th.Run (SpliceEnvironment (..), convertResult, describeFailure, docsFromTree, docsTree, renamePackageId, resultTrees, runSpliceClosure, spliceAt)
import Aihc.Th.Splices (FactsAnswer, PackageFile (..), RunSplice, SpliceRequest (..), spliceClosureName, spliceModuleName, spliceModuleText, splicePackageId, splicePackageName, splicePackageVersion, spliceDocsPath, spliceResultsPath)
import Aihc.Th.Wire (Tree (..), decodeTree, encodeTree)
import Aihc.Wasm.Engine (engineGuestPath, linkSharedModule, loadSharedModule, runClosure, runIndexedClosure, startGuest, withEngine, withNativeEngine)
import Control.Exception (catch)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, makeAbsolute, removePathForcibly)
import System.FilePath (replaceExtension, takeDirectory, takeExtension, (<.>), (</>))
import System.IO (hPutStrLn, stderr, stdout)

-- | Make a build run the expression splices of its modules as the command
-- line does by default ('ThSandboxingOffByDefault'). The builds that
-- 'runSplices' starts do the same, so a package of the image can also have
-- splices.
withSplices :: ModuleCompileConfig -> ModuleCompileConfig
withSplices = withSpliceOptions SpliceOptions {spliceSandboxing = ThSandboxingOffByDefault, spliceNativePackages = []}

-- | Make a build run the expression splices of each package in the
-- WebAssembly sandbox.
withSandboxedSplices :: ModuleCompileConfig -> ModuleCompileConfig
withSandboxedSplices = withNativeSplices []

-- | 'withSplices' that runs the splices of the packages in the list in a
-- native program with no sandbox, in place of the WebAssembly engine. A
-- package without a version names each version. The program is for the
-- target of the build if the host can run that target. Otherwise, it is
-- for the target of the host.
withNativeSplices :: [(PackageName, Maybe Version)] -> ModuleCompileConfig -> ModuleCompileConfig
withNativeSplices packages = withSpliceOptions SpliceOptions {spliceSandboxing = ThSandboxingOnByDefault, spliceNativePackages = packages}

-- | Make a build run the expression splices of its modules where the
-- options tell. With 'ThSandboxingOffByDefault', the splices of each
-- package run in a native program with no sandbox if the host can run the
-- code of the target. For a different target, only the packages of
-- 'spliceNativePackages' run their splices with no sandbox.
withSpliceOptions :: SpliceOptions -> ModuleCompileConfig -> ModuleCompileConfig
withSpliceOptions options config =
  spliceConfig
    SpliceSettings
      { settingsNativeTarget = nativeEngineTarget (compileTarget config),
        settingsNativePackages = spliceNativePackages options,
        settingsSandboxing = spliceSandboxing options,
        settingsNativeLevel = (compileOptimization config, compileLto config)
      }
    Nothing
    config

-- | What the builds that run splices have in common: the packages whose
-- splices run as native code, and the target of that code.
data SpliceSettings = SpliceSettings
  { -- | The target of the native program. A host that aihc does not
    -- support has no target.
    settingsNativeTarget :: !(Maybe NativeTarget),
    settingsNativePackages :: ![(PackageName, Maybe Version)],
    -- | The sandbox of the packages that are not in
    -- 'settingsNativePackages'.
    settingsSandboxing :: !ThSandboxing,
    -- | The optimization level and the LTO flag of the native program. They
    -- are the level and the flag of the build that runs the splices. The
    -- store key of a package has them, so the native program then uses
    -- the packages of that build again. With a different level, each
    -- splice package builds all its dependencies again at that level.
    settingsNativeLevel :: !(OptimizationLevel, Bool)
  }

-- | Where the splices of a module run.
data SpliceEngine
  = -- | The WebAssembly engine, with a sandbox.
    WasmEngine
  | -- | A native program for the target, with no sandbox.
    NativeEngine !NativeTarget

-- | The native target of the program that runs splices for a build with
-- the target. The host must run the program, so a build for a different
-- target uses the target of the host.
nativeEngineTarget :: NativeTarget -> Maybe NativeTarget
nativeEngineTarget target
  | target == Llvm = Just Llvm
  | Just target == hostNativeTarget = Just target
  | otherwise = hostNativeTarget

-- | The host can run the code of the target. 'Llvm' is code for the host.
hostRunsTarget :: NativeTarget -> Bool
hostRunsTarget target = target == Llvm || Just target == hostNativeTarget

-- | The target of the packages of an engine.
engineTarget :: SpliceEngine -> NativeTarget
engineTarget engine =
  case engine of
    WasmEngine -> Wasm32Wasip3
    NativeEngine target -> target

-- | Make a build run splices with the settings. A splice package of the
-- origin gets the results of the build of the original package.
spliceConfig :: SpliceSettings -> Maybe SpliceOrigin -> ModuleCompileConfig -> ModuleCompileConfig
spliceConfig settings origin config =
  config
    { compileSplices = Just (\gate outer -> runSplicesFor settings origin gate (keepBuildTools outer)),
      compileNativeSplicePackages = settingsNativePackages settings,
      -- A build for a different target keeps the sandbox, because the host
      -- cannot run the code of that target. The image of the WebAssembly
      -- engine is such a build.
      compileNativeSplicesByDefault = settingsSandboxing settings == ThSandboxingOffByDefault && hostRunsTarget (compileTarget config),
      compileHostRunsTarget = hostRunsTarget (compileTarget config),
      -- The quotes of the copies give the names the id of the original
      -- package, as the splices of the original package see them.
      compileSpliceOrigin = (\found -> (originSplicePackage found, originPackageId found)) <$> origin
    }

-- | Prepare the splices of a request, and give a function that runs one
-- splice to the action. The action runs the splices in the order of the
-- request.
runSplices :: SpliceRequest -> (RunSplice -> IO a) -> IO a
runSplices request action = do
  gate <- newSpliceGate
  runSplicesFor SpliceSettings {settingsNativeTarget = Nothing, settingsNativePackages = [], settingsSandboxing = ThSandboxingOnByDefault, settingsNativeLevel = (O0, False)} Nothing gate id request action

-- | The original package of a splice package. The splice package has
-- copies of modules of the original package.
data SpliceOrigin = SpliceOrigin
  { -- | The name of the splice package.
    originSplicePackage :: !Text,
    -- | The directory of the original package. A splice in a copy reads the
    -- files of the original package.
    originPackageRoot :: !FilePath,
    -- | The package id of the names of the original package.
    originPackageId :: !Text,
    -- | The file with the splice results of each copied module that has
    -- splices, from the build of the original package.
    originResults :: !(Map Text FilePath),
    -- | The engine of the original package. A copy runs its splices in the
    -- same engine.
    originEngine :: !SpliceEngine
  }

-- | A change that gives a build the build tools of the configuration. A
-- package that a splice needs can have build tools, as the packages of
-- the build that runs the splice can.
keepBuildTools :: ModuleCompileConfig -> ModuleCompileConfig -> ModuleCompileConfig
keepBuildTools outer config = config {compileBuildTool = compileBuildTool outer}

-- | 'runSplices' for the build of a splice package. A request of the
-- splice package gets the directory of the original package. If the build
-- of the original package ran the splices of the module, the copy gets
-- the same results. Thus, the copy does not make a splice package of its
-- own, and splice packages do not go in each other.
--
-- The builds of the splices get the change of the function. It gives them
-- the build tools of the build that runs the splices.
--
-- The builds that prepare the engine go through the gate. The engine then
-- runs the splices with no lock, so the splices of different modules run
-- at the same time.
runSplicesFor :: SpliceSettings -> Maybe SpliceOrigin -> SpliceGate -> (ModuleCompileConfig -> ModuleCompileConfig) -> SpliceRequest -> (RunSplice -> IO a) -> IO a
runSplicesFor settings origin gate withTools given action =
  run `catch` \failure ->
    ioError (userError ("Template Haskell failed in module " <> T.unpack (spliceRequestModule request) <> ": " <> describeFailure failure <> unavailableNote))
  where
    ownOrigin = case origin of
      Just found | spliceRequestPackage given == originSplicePackage found -> Just found
      _ -> Nothing
    request = maybe given (\found -> given {spliceRequestPackageRoot = originPackageRoot found}) ownOrigin
    -- The engine of the request: the engine of the original package for a
    -- copy, and a native program for a package with no sandbox.
    chosenEngine =
      case ownOrigin of
        Just found -> Right (originEngine found)
        Nothing
          | spliceRequestNative request -> maybe (Left "Template Haskell with no sandbox needs a native target for this host, and aihc does not support this host") (Right . NativeEngine) (settingsNativeTarget settings)
          | otherwise -> Right WasmEngine
    root = spliceRequestBuildRoot request
    resultsPath = spliceResultsPath request
    docsPath = spliceDocsPath request (spliceRequestModule request)
    -- A splice cannot use a module of the same dependency cycle. A failure
    -- names these modules, because the failure is often an unbound name of
    -- such a module.
    unavailableNote =
      case spliceRequestUnavailableImports request of
        [] -> ""
        names -> "\nThe splices of the module cannot use these modules of its own package, because they are in the same import cycle as the module: " <> intercalate ", " (map T.unpack names) <> "."
    -- Each module has a splice package of its own, so the modules can
    -- build their splice packages at the same time.
    packageDirectory = root </> "package"
    package = splicePackageName request
    -- The keys of the gate: the packages that the builds of the engine
    -- need, for the target of the engine. Each build also needs the
    -- packages of Template Haskell, and the target alone names them.
    gateKeys engine =
      let target = T.pack (show (engineTarget engine))
       in target : [target <> " " <> name <> "-" <> T.pack (renderVersion version) | (name, version) <- spliceRequestDependencies request]
    run = do
      createDirectoryIfMissing True root
      removePathForcibly resultsPath
      removePathForcibly docsPath
      recorded <- case ownOrigin >>= Map.lookup (spliceRequestModule request) . originResults of
        Just path -> do
          exists <- doesFileExist path
          pure (if exists then Just path else Nothing)
        Nothing -> pure Nothing
      results <- newIORef Map.empty
      docs <- newIORef []
      outcome <- maybe (runEngine results docs) (replay results docs) recorded
      trees <- readIORef results
      BS.writeFile resultsPath (encodeTree (TreeNode "Results" [TreeNode "Result" [TreeInteger (toInteger index), tree] | (index, tree) <- Map.toList trees]))
      entries <- readIORef docs
      unless (null entries) (BS.writeFile docsPath (encodeTree (docsTree (reverse entries))))
      pure outcome
    -- The splice results of the build of the original package, with the
    -- package id of this package in place of the id of that package. The
    -- documentation of the module also comes from that build.
    replay results docs path = do
      bytes <- BS.readFile path
      recorded <- either (ioError . userError . T.unpack) pure (decodeTree bytes >>= resultTrees)
      let from = maybe (spliceRequestPackageId request) originPackageId ownOrigin
          rename = renamePackageId from (spliceRequestPackageId request)
          renamed = Map.map rename recorded
          recordedDocs = takeDirectory path </> "docs.tree"
      docsExist <- doesFileExist recordedDocs
      when docsExist $ do
        docBytes <- BS.readFile recordedDocs
        entries <- either (ioError . userError . T.unpack) pure (decodeTree docBytes >>= docsFromTree)
        writeIORef docs (reverse [(rename place, text) | (place, text) <- entries])
      action $ \index _ _ _ -> do
        splice <- spliceAt request index
        tree <- maybe (ioError (userError ("The recorded results in " <> path <> " have no result for splice " <> show index <> "."))) pure (Map.lookup index renamed)
        modifyIORef' results (Map.insert index tree)
        either (ioError . userError . T.unpack) pure (convertResult splice tree)
    -- Keep the documentation at a location. A later entry for the same
    -- location replaces an earlier one, as with GHC.
    putDoc docs place text = modifyIORef' docs (((place, text) :) . filter ((/= place) . fst))
    -- The documentation from a splice of another module of the package.
    -- The build ran the splices of that module before, because this module
    -- imports it.
    getDoc place =
      case docModule place of
        Just (ownerPackage, moduleName)
          | ownerPackage == spliceRequestPackageId request,
            moduleName /= spliceRequestModule request -> do
              let path = spliceDocsPath request moduleName
              exists <- doesFileExist path
              if not exists
                then pure Nothing
                else do
                  bytes <- BS.readFile path
                  entries <- either (ioError . userError . T.unpack) pure (decodeTree bytes >>= docsFromTree)
                  pure (lookup place entries)
        _ -> pure Nothing
    docModule place =
      case place of
        TreeNode _ (TreeNode "Name" [_, TreeNode "NameG" [_, TreeNode "PkgName" [TreeString ownerPackage], TreeNode "ModName" [TreeString moduleName]]] : _) -> Just (ownerPackage, moduleName)
        _ -> Nothing
    runEngine results docs = do
      engine <- either (ioError . userError) pure chosenEngine
      absolute <- absoluteRequest request
      createDirectoryIfMissing True (packageDirectory </> "src")
      writeChangedFile (packageDirectory </> T.unpack package <> ".cabal") (TE.encodeUtf8 (T.pack (splicePackageDescription engine absolute)))
      writeChangedFile (packageDirectory </> "src" </> T.unpack spliceModuleName <> ".hs") (TE.encodeUtf8 (spliceModuleText request))
      mapM_ (copyOwnModule absolute (packageDirectory </> "src")) (spliceRequestOwnModules absolute)
      case engine of
        WasmEngine -> pure ()
        NativeEngine _ -> do
          createDirectoryIfMissing True (packageDirectory </> "guest")
          writeChangedFile (packageDirectory </> "guest" </> "Main.hs") (TE.encodeUtf8 (nativeGuestText request))
      packageRoot <- makeAbsolute (spliceRequestPackageRoot request)
      let nested =
            SpliceOrigin
              { originSplicePackage = package,
                originPackageRoot = packageRoot,
                originPackageId = spliceRequestPackageId request,
                originResults = Map.fromList (spliceRequestOwnResults absolute),
                originEngine = engine
              }
          -- The nested builds take the store packages that the build of
          -- the module finished and did not publish yet.
          withOriginalFiles config = withTools (spliceConfig settings (Just nested) config) {compileStagedPackages = spliceRequestStagedPackages request}
      (installed, prepared) <- withSpliceGate gate (gateKeys engine) $ do
        installed <- installWithConfig (quietProgress stdout) (packageOptions settings engine request packageDirectory) withOriginalFiles
        prepared <- prepareSpliceEngine engine settings withTools request packageDirectory installed withOriginalFiles
        pure (installed, prepared)
      packages <- packageDirectories (spliceRequestStoreRoot request </> nativeTargetStoreDirectory (engineTarget engine)) (spliceRequestStagedPackages request) (installStorePath installed)
      storeFacts <- newReifier (Map.map snd packages)
      storeFixity <- newFixityReader (Map.map snd packages)
      let environment =
            SpliceEnvironment
              { spliceEnvironmentRequest = request,
                spliceEnvironmentPackageIds = (splicePackageId request, spliceRequestPackageId request),
                spliceEnvironmentPrimPackage = primPackageId packages,
                spliceEnvironmentFacts = storeFacts,
                spliceEnvironmentFixity = storeFixity,
                spliceEnvironmentWarn = \message ->
                  hPutStrLn stderr ("warning: Template Haskell in module " <> T.unpack (spliceRequestModule request) <> ": " <> T.unpack message),
                spliceEnvironmentPutDoc = putDoc docs,
                spliceEnvironmentGetDoc = getDoc
              }
      withSpliceEngine request packageRoot prepared $ \runIndex ->
        action $ \index lookupName localFacts localFixity -> do
          (tree, result) <- runSpliceClosure (\answer -> runIndex answer index) environment index lookupName localFacts localFixity
          modifyIORef' results (Map.insert index tree)
          pure result

-- | An engine that is ready to start: the image of the WebAssembly
-- engine with the shared module of the splice package, or the program of
-- a native engine.
data PreparedEngine
  = PreparedWasm !FilePath !FilePath
  | PreparedNative !FilePath

-- | Build what the engine of a request needs. The WebAssembly engine needs
-- an image with the packages of the module, and the splice package as a
-- shared module. A native engine is the executable of the splice package.
prepareSpliceEngine ::
  SpliceEngine ->
  SpliceSettings ->
  (ModuleCompileConfig -> ModuleCompileConfig) ->
  SpliceRequest ->
  FilePath ->
  InstallResult ->
  (ModuleCompileConfig -> ModuleCompileConfig) ->
  IO PreparedEngine
prepareSpliceEngine engine settings withTools request packageDirectory installed adjust =
  case engine of
    WasmEngine -> do
      image <- buildImage settings withTools request
      let shared = spliceRequestBuildRoot request </> "splices.wasm"
      linkSharedModule shared [] [installStorePath installed </> "lib" </> "lib" <> T.unpack (splicePackageName request) <> ".a"]
      pure (PreparedWasm image shared)
    NativeEngine target -> do
      programs <- buildWithConfig (quietProgress stdout) (nativeProgramOptions settings target request packageDirectory) adjust
      case programs of
        [built] -> PreparedNative <$> makeAbsolute built
        _ -> ioError (userError "the build of the splice program gave no executable")

-- | Start the engine of a request and give the action a function that
-- runs the splice at an index. The function gets the function that answers
-- the requests of the splice. The engine runs in the directory of the
-- original package.
withSpliceEngine ::
  SpliceRequest ->
  FilePath ->
  PreparedEngine ->
  (((ByteString -> IO ByteString) -> Int -> IO [ByteString]) -> IO a) ->
  IO a
withSpliceEngine request packageRoot prepared action =
  case prepared of
    PreparedWasm image shared ->
      withEngine (Just packageRoot) image $ \running -> do
        startGuest running
        loadSharedModule running shared
        action (\answer index -> runClosure running answer (splicePackageId request) spliceModuleName (spliceClosureName index))
    PreparedNative program ->
      withNativeEngine (Just packageRoot) program $ \running ->
        action (runIndexedClosure running)

-- | The request with absolute paths for the source files and the include
-- directories of the package. The Cabal file of the splice package names
-- them, and a relative path in that file starts at the splice package.
absoluteRequest :: SpliceRequest -> IO SpliceRequest
absoluteRequest request = do
  ownModules <- mapM (\(name, path) -> (name,) <$> makeAbsolute path) (spliceRequestOwnModules request)
  ownResults <- mapM (\(name, path) -> (name,) <$> makeAbsolute path) (spliceRequestOwnResults request)
  files <-
    Map.fromList
      <$> mapM
        ( \(path, file) -> do
            absolute <- makeAbsolute path
            includeDirs <- mapM makeAbsolute (packageFileIncludeDirs file)
            pure (absolute, file {packageFileIncludeDirs = includeDirs})
        )
        [entry | entry@(path, _) <- Map.toList (spliceRequestPackageFiles request), path `elem` map snd (spliceRequestOwnModules request)]
  pure request {spliceRequestOwnModules = ownModules, spliceRequestOwnResults = ownResults, spliceRequestPackageFiles = files}

-- | The package id of the @aihc-prim@ package, if the splice package
-- depends on it.
primPackageId :: Map PackageId (Text, FilePath) -> Maybe PackageId
primPackageId packages =
  case [identity | (identity, (name, _)) <- Map.toList packages, name == "aihc-prim"] of
    identity : _ -> Just identity
    [] -> Nothing

-- | Copy the source file of a module of the original package into the
-- source directory of the splice package. The copy starts with the
-- extensions of the component of the file, because the components of a
-- package can have different default extensions. The @.hs-boot@ file of
-- the module, if there is one, also goes into the directory.
copyOwnModule :: SpliceRequest -> FilePath -> (Text, FilePath) -> IO ()
copyOwnModule request directory (name, path) = do
  let target = directory </> moduleNameDirectory name <.> drop 1 (takeExtension path)
      extensions = maybe [] packageFileExtensions (Map.lookup path (spliceRequestPackageFiles request))
      -- A literate source has its code in marked lines, so it gets no
      -- extra lines.
      pragmas
        | takeExtension path == ".lhs" = ""
        | otherwise = T.pack (concat ["{-# LANGUAGE " <> extension <> " #-}\n" | extension <- extensions])
  createDirectoryIfMissing True (takeDirectory target)
  source <- BS.readFile path
  writeChangedFile target (TE.encodeUtf8 pragmas <> source)
  let boot = replaceExtension path "hs-boot"
  hasBoot <- doesFileExist boot
  when hasBoot (BS.readFile boot >>= writeChangedFile (replaceExtension target "hs-boot"))

-- | Write a file of the splice package only when its contents change. A
-- new build of the module uses the splice package again, and a file that
-- keeps its time does not make the build read the file again.
writeChangedFile :: FilePath -> ByteString -> IO ()
writeChangedFile path contents = do
  exists <- doesFileExist path
  same <- if exists then (== contents) <$> BS.readFile path else pure False
  unless same (BS.writeFile path contents)

-- | The name and the store directory of each package below a package, by
-- the package id that names of the package have. The manifest of a package names the
-- store directories of the packages that it depends on. A package that is
-- not in the store or in the staged packages, such as a local package, is
-- not in the result.
packageDirectories :: FilePath -> Map FilePath FilePath -> FilePath -> IO (Map PackageId (Text, FilePath))
packageDirectories storeRoot staged root = do
  manifest <- readManifest root
  go Map.empty (maybe [] packageManifestDependencies manifest)
  where
    go found [] = pure found
    go found (identity : rest) = do
      let stored = storeRoot </> T.unpack identity
      published <- doesDirectoryExist stored
      -- A package that the build of the module finished is in the staging
      -- directory of that build until the build ends.
      let directory = if published then stored else fromMaybe stored (Map.lookup (T.unpack identity) staged)
      manifest <- readManifest directory
      case manifest of
        Just dependency
          | not (Map.member (PackageId (packageManifestUnitId dependency)) found) ->
              go (Map.insert (PackageId (packageManifestUnitId dependency)) (packageManifestName dependency, directory) found) (packageManifestDependencies dependency <> rest)
        _ -> go found rest
    readManifest directory = do
      let path = packageManifestPath directory
      exists <- doesFileExist path
      if exists
        then readPackageManifest path >>= either (\message -> ioError (userError ("Invalid package manifest " <> path <> ": " <> message))) (pure . Just)
        else pure Nothing

-- | Give the facts of a name from the type artifact of its module. The
-- reifier reads each artifact one time.
newReifier :: Map PackageId FilePath -> IO (FactsAnswer -> GlobalName -> IO (Either Text Tree))
newReifier packages = do
  artifacts <- newIORef Map.empty
  let artifactOf directory home = do
        cached <- Map.lookup (directory, home) <$> readIORef artifacts
        case cached of
          Just artifact -> pure artifact
          Nothing -> do
            let path = directory </> moduleNameDirectory home </> "type.cbor"
            exists <- doesFileExist path
            artifact <- if exists then Just <$> readTypeArtifactFile path else pure Nothing
            atomicModifyIORef' artifacts (\known -> (Map.insert (directory, home) artifact known, ()))
            pure artifact
  pure $ \answer global ->
    case Map.lookup (globalNamePackage global) packages of
      Nothing -> pure (Left ("The splice cannot use the package " <> packageIdText (globalNamePackage global) <> " of " <> globalNameText global <> "."))
      Just directory -> do
        artifact <- artifactOf directory (globalNameModule global)
        pure $ case artifact of
          Nothing -> Left ("The package " <> packageIdText (globalNamePackage global) <> " has no type facts of the module " <> globalNameModule global <> ".")
          Just found -> answer (typeArtifactInterface found) global

-- | Give the fixity of a name from the resolve artifact of its module.
-- The reader reads each artifact one time.
newFixityReader :: Map PackageId FilePath -> IO (GlobalName -> IO (Either Text (Maybe OperatorFixity)))
newFixityReader packages = do
  artifacts <- newIORef Map.empty
  let artifactOf directory home = do
        cached <- Map.lookup (directory, home) <$> readIORef artifacts
        case cached of
          Just artifact -> pure artifact
          Nothing -> do
            let path = directory </> moduleNameDirectory home </> "resolve.cbor"
            exists <- doesFileExist path
            artifact <-
              if exists
                then either (\message -> ioError (userError ("Invalid resolve artifact " <> path <> ": " <> message))) (pure . Just) . decodeResolveArtifact =<< BS.readFile path
                else pure Nothing
            atomicModifyIORef' artifacts (\known -> (Map.insert (directory, home) artifact known, ()))
            pure artifact
  pure $ \global ->
    case Map.lookup (globalNamePackage global) packages of
      Nothing -> pure (Left ("The splice cannot use the package " <> packageIdText (globalNamePackage global) <> " of " <> globalNameText global <> "."))
      Just directory -> do
        artifact <- artifactOf directory (globalNameModule global)
        pure $ case artifact of
          Nothing -> Left ("The package " <> packageIdText (globalNamePackage global) <> " has no resolve facts of the module " <> globalNameModule global <> ".")
          Just found -> Right (exportedFixity (resolveArtifactExports found) global)

-- | Build the image of a request and give its path. A package of the
-- image that the user trusts runs its splices as native code.
buildImage :: SpliceSettings -> (ModuleCompileConfig -> ModuleCompileConfig) -> SpliceRequest -> IO FilePath
buildImage settings withTools request = do
  guest <- engineGuestPath
  images <-
    buildWithConfig
      (quietProgress stdout)
      BuildOptions
        { buildInput = guest,
          buildSourceDirectories = [takeDirectory guest],
          buildPackageConstraints = map constraint (spliceRequestDependencies request) <> ["aihc-template-haskell"],
          buildTarget = Wasm32Wasip3,
          buildStoreRoot = Just (spliceRequestStoreRoot request),
          buildBuildRoot = Just (spliceRequestBuildRoot request </> "image"),
          buildWorkspace = Nothing,
          buildKeepCore = False,
          buildRemarks = False,
          buildKeepGrin = False,
          buildKeepLir = False,
          buildKeepNative = False,
          buildLint = False,
          buildCheckPrimBounds = False,
          buildProfileAllocations = False,
          buildTicky = False,
          buildProfile = False,
          buildDebugSymbols = False,
          buildInfoTableMap = False,
          buildLto = False,
          buildOptimization = O0,
          buildNoLink = False,
          buildOnlyDependencies = False,
          buildNoPie = False,
          buildEngineImage = True,
          buildVerbose = False,
          buildPrintTimings = False,
          buildTimingReport = Nothing,
          buildOutput = Just (spliceRequestBuildRoot request </> "image.wasm"),
          buildExecutables = [],
          buildPlanOptions = splicePlanOptions request
        }
      (withTools . spliceConfig settings Nothing)
  case images of
    [image] -> pure image
    _ -> ioError (userError "the image build gave no image")
  where
    constraint (name, version) = T.unpack name <> " == " <> renderVersion version

-- | The options that build the executable of the splice package for a
-- native engine. The build root is the build root of the install of the
-- package, so the build uses the modules of the install again. The level
-- is the level of the install.
nativeProgramOptions :: SpliceSettings -> NativeTarget -> SpliceRequest -> FilePath -> BuildOptions
nativeProgramOptions settings target request directory =
  BuildOptions
    { buildInput = directory,
      buildSourceDirectories = [],
      buildPackageConstraints = [],
      buildTarget = target,
      buildStoreRoot = Just (spliceRequestStoreRoot request),
      buildBuildRoot = Just (spliceRequestBuildRoot request </> "package-build"),
      buildWorkspace = Nothing,
      buildKeepCore = False,
      buildRemarks = False,
      buildKeepGrin = False,
      buildKeepLir = False,
      buildKeepNative = False,
      buildLint = False,
      buildCheckPrimBounds = False,
      buildProfileAllocations = False,
      buildTicky = False,
      buildProfile = False,
      buildDebugSymbols = False,
      buildInfoTableMap = False,
      buildLto = snd (settingsNativeLevel settings),
      buildOptimization = fst (settingsNativeLevel settings),
      buildNoLink = False,
      buildOnlyDependencies = False,
      buildNoPie = False,
      buildEngineImage = False,
      buildVerbose = False,
      buildPrintTimings = False,
      buildTimingReport = Nothing,
      buildOutput = Just (spliceRequestBuildRoot request </> "bin"),
      buildExecutables = [nativeGuestName],
      buildPlanOptions = splicePlanOptions request
    }

-- | The options that install the splice package: for a shared module of
-- the WebAssembly engine, or for the executable of a native engine. The
-- install for a native engine has the level of 'settingsNativeLevel'. The
-- WebAssembly engine has its own target, and its install has level 0.
packageOptions :: SpliceSettings -> SpliceEngine -> SpliceRequest -> FilePath -> InstallOptions
packageOptions settings engine request directory =
  InstallOptions
    { installPackageTarget = directory,
      installStoreRoot = Just (spliceRequestStoreRoot request),
      installBuildRoot = Just (spliceRequestBuildRoot request </> "package-build"),
      installImmutable = False,
      installKeepCore = False,
      installRemarks = False,
      installKeepGrin = False,
      installKeepNative = False,
      installLint = False,
      installCheckPrimBounds = False,
      installLto = snd level,
      installOptimization = fst level,
      installReinstall = False,
      installNoCode = False,
      installPositionIndependent = case engine of
        WasmEngine -> True
        NativeEngine _ -> False,
      installVerbose = False,
      installPrintTimings = False,
      installTimingReport = Nothing,
      installTarget = engineTarget engine,
      installWorkspace = Nothing,
      installPlanOptions = splicePlanOptions request
    }
  where
    level = case engine of
      WasmEngine -> (O0, False)
      NativeEngine _ -> settingsNativeLevel settings

-- | The plan options of the image build and of the splice package install.
-- The constraints pin the version and the flags of each package below the
-- module, so the builds use no lock. The pins give the cabal file revision
-- of each Hackage release, so the builds read no version lists. A lock would be in the working
-- directory of the user, and the modules of a package run their splices at
-- the same time. The pins come from the plan of the module, which already
-- passed the check for packages with known defects and the check for
-- known incompatibilities, or which the user accepted. Thus these builds
-- do not do the checks again.
splicePlanOptions :: SpliceRequest -> PlanOptions
splicePlanOptions request =
  defaultPlanOptions
    { planUseLock = False,
      planAllowKnownBad = True,
      planKeepIncompatible = True,
      planConstraints = spliceRequestPlanConstraints request,
      planPins = Map.fromList [(mkPackageName (T.unpack name), (versionFromList version, revision)) | (name, version, revision) <- spliceRequestPlanPins request]
    }

-- | The Cabal file of the splice package. The package depends on each
-- package that the module can import, at the version that the build of the
-- module uses.
splicePackageDescription :: SpliceEngine -> SpliceRequest -> String
splicePackageDescription engine request =
  unlines
    ( [ "cabal-version: 3.0",
        "name: " <> T.unpack (splicePackageName request),
        "version: " <> T.unpack splicePackageVersion,
        "build-type: Simple",
        "",
        "library",
        "  exposed-modules: " <> T.unpack spliceModuleName,
        "  hs-source-dirs: src",
        "  build-depends:"
      ]
        <> ["    " <> T.unpack name <> " ==" <> renderVersion version <> "," | (name, version) <- spliceRequestDependencies request]
        <> ["    template-haskell," | "template-haskell" `notElem` map fst (spliceRequestDependencies request)]
        <> ["  default-extensions:" | not (null extensions)]
        <> ["    " <> extension | extension <- extensions]
        <> ["  default-language: " <> language | Just language <- [spliceRequestLanguage request]]
        <> ["  other-modules:" | not (null ownModules)]
        <> ["    " <> T.unpack name | (name, _) <- ownModules]
        <> ["  include-dirs:" | not (null includeDirs)]
        <> ["    " <> directory | directory <- includeDirs]
        <> ["  cpp-options:" | not (null cppOptions)]
        <> ["    " <> option | option <- cppOptions]
        <> executable
    )
  where
    -- The executable of a native engine. It depends on the packages of the
    -- library, so its main module can use the Prelude.
    executable =
      case engine of
        WasmEngine -> []
        NativeEngine _ ->
          [ "",
            "executable " <> nativeGuestName,
            "  main-is: Main.hs",
            "  hs-source-dirs: guest",
            "  default-language: Haskell2010",
            "  build-depends:",
            "    " <> T.unpack (splicePackageName request) <> ","
          ]
            <> ["    " <> T.unpack name <> " ==" <> renderVersion version <> "," | (name, version) <- spliceRequestDependencies request]
            <> ["    template-haskell," | "template-haskell" `notElem` map fst (spliceRequestDependencies request)]
    extensions = spliceRequestExtensions request
    ownModules = spliceRequestOwnModules request
    -- The settings of the files of the module and of the copied modules.
    files = mapMaybe (\(_, path) -> Map.lookup path (spliceRequestPackageFiles request)) ownModules
    -- A copied file can include a file beside its original with a
    -- relative path, so the directory of each original file is also an
    -- include directory.
    includeDirs = nub (concatMap packageFileIncludeDirs files <> map (takeDirectory . snd) ownModules)
    cppOptions = nub (concatMap packageFileCppOptions files)

-- | The name of the executable of a native engine.
nativeGuestName :: String
nativeGuestName = "aihc-splice-guest"

-- | The main module of the executable of a native engine. It gives the
-- closure of each splice to "Aihc.TH.NativeEngine", in the order of the
-- splices, so the index of a closure is the index of its splice.
nativeGuestText :: SpliceRequest -> Text
nativeGuestText request =
  T.unlines
    ( [ "module Main (main) where",
        "",
        "import qualified " <> spliceModuleName,
        "import qualified Aihc.TH.NativeEngine",
        "",
        "main :: IO ()",
        "main =",
        "  Aihc.TH.NativeEngine.serveSplices"
      ]
        <> closureLines
    )
  where
    names = [spliceModuleName <> "." <> spliceClosureName index | index <- [0 .. length (spliceRequestSplices request) - 1]]
    closureLines =
      case names of
        [] -> ["    []"]
        first : rest -> ["    [ " <> first] <> ["    , " <> name | name <- rest] <> ["    ]"]

renderVersion :: [Int] -> String
renderVersion = intercalate "." . map show
