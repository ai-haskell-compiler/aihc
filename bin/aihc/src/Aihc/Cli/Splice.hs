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
import Aihc.Cli.Install (InstallResult (..), ModuleCompileConfig (..), SessionCompiler, compileSessionModule, installWithConfig, newSpliceSessionCompiler, planInstall, sessionCompilerStorePath)
import Aihc.Cli.ModuleProvider (moduleNameDirectory, readTypeArtifactFile)
import Aihc.Cli.Options (BuildOptions (..), InstallOptions (..), PlanOptions (..), SpliceOptions (..), ThSandboxing (..), defaultPlanOptions)
import Aihc.Cli.PackageManifest (PackageManifest (..), packageManifestPath, readPackageManifest)
import Aihc.Cli.Progress (quietProgress)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.StageReport (stageClockNSec)
import Aihc.Cli.TypeArtifact (TypeArtifact (..))
import Aihc.Hackage.Package (PackageName, Version, mkPackageName, versionFromList)
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), hostNativeTarget, nativeTargetStoreDirectory)
import Aihc.Resolve (OperatorFixity)
import Aihc.Resolve.Types (GlobalName (..), PackageId (..))
import Aihc.Th.Reify (exportedFixity)
import Aihc.Th.Run (SpliceEnvironment (..), convertResult, describeFailure, docsFromTree, docsTree, renamePackageId, resultTrees, runSpliceClosure, spliceAt)
import Aihc.Th.Splices (FactsAnswer, PackageFile (..), RunSplice, SpliceRequest (..), spliceClosureName, spliceModuleName, spliceModuleText, splicePackageId, splicePackageName, splicePackageVersion, spliceDocsPath, spliceResultsPath)
import Aihc.Th.Wire (Tree (..), decodeTree, encodeTree)
import Aihc.Wasm.Engine (NativeLoader, engineGuestPath, linkSharedModule, loadNativeObject, loadSharedModule, newNativeLoader, runClosure, runIndexedClosure, startGuest, startNativeEngine, tryRunNativeClosureWith, withEngine, withNativeEngine)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (catch)
import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isUpper)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, makeAbsolute, removePathForcibly)
import System.Environment (lookupEnv)
import System.FilePath (replaceExtension, takeDirectory, takeExtension, (<.>), (</>))
import System.IO (hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)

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
    { compileSplices = Just (runSplicesFor settings origin . keepBuildTools),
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
runSplices = runSplicesFor SpliceSettings {settingsNativeTarget = Nothing, settingsNativePackages = [], settingsSandboxing = ThSandboxingOnByDefault, settingsNativeLevel = (O0, False)} Nothing id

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
    originResults :: !(IORef (Map Text FilePath)),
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
runSplicesFor :: SpliceSettings -> Maybe SpliceOrigin -> (ModuleCompileConfig -> ModuleCompileConfig) -> SpliceRequest -> (RunSplice -> IO a) -> IO a
runSplicesFor settings origin withTools given action =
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
    -- All the modules of the package use the same splice package. The
    -- splices of the modules of a package run one at a time, because
    -- 'sharedSpliceLock' of the install that runs them is held.
    packageDirectory = spliceRequestPackageBuildRoot request </> "package"
    package = splicePackageName request
    run = do
      createDirectoryIfMissing True root
      removePathForcibly resultsPath
      removePathForcibly docsPath
      known <- maybe (pure Map.empty) (readIORef . originResults) ownOrigin
      traceResident ("replay lookup " <> T.unpack (spliceRequestModule request) <> " in " <> show (Map.keys known))
      recorded <- case Map.lookup (spliceRequestModule request) known of
        Just path | isJust ownOrigin -> do
          exists <- doesFileExist path
          pure (if exists then Just path else Nothing)
        _ -> pure Nothing
      results <- newIORef Map.empty
      docs <- newIORef []
      resident <- lookupEnv "AIHC_RESIDENT_SPLICES"
      let runChosen = case (resident, chosenEngine) of
            (Just _, Right (NativeEngine target)) -> runResident results docs target
            _ -> runEngine results docs
      outcome <- maybe runChosen (replay results docs) recorded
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
    -- The splices of the module run in the resident engine of the package.
    -- The engine compiles the splice module in this process and loads its
    -- code. It does not build and link a program for the module.
    runResident results docs target = do
      absolute <- absoluteRequest request
      resident <- obtainResident settings withTools target request absolute
      started <- stageClockNSec
      moduleName <- prepareResidentModule resident request absolute
      prepared <- stageClockNSec
      traceResident ("module " <> T.unpack (spliceRequestModule request) <> ": compile and load " <> show ((prepared - started) `div` 1000000) <> " ms")
      let environment =
            SpliceEnvironment
              { spliceEnvironmentRequest = request,
                spliceEnvironmentPackageIds = (splicePackageId request, spliceRequestPackageId request),
                spliceEnvironmentPrimPackage = residentPrim resident,
                spliceEnvironmentFacts = residentFacts resident,
                spliceEnvironmentFixity = residentFixity resident,
                spliceEnvironmentWarn = \message ->
                  hPutStrLn stderr ("warning: Template Haskell in module " <> T.unpack (spliceRequestModule request) <> ": " <> T.unpack message),
                spliceEnvironmentPutDoc = putDoc docs,
                spliceEnvironmentGetDoc = getDoc
              }
      action $ \index lookupName localFacts localFixity -> do
        (tree, result) <- runSpliceClosure (\answer -> runResidentClosure resident request moduleName answer index) environment index lookupName localFacts localFixity
        modifyIORef' results (Map.insert index tree)
        pure result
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
      ownResults <- newIORef (Map.fromList (spliceRequestOwnResults absolute))
      let nested =
            SpliceOrigin
              { originSplicePackage = package,
                originPackageRoot = packageRoot,
                originPackageId = spliceRequestPackageId request,
                originResults = ownResults,
                originEngine = engine
              }
          -- The nested builds take the store packages that the build of
          -- the module finished and did not publish yet.
          withOriginalFiles config = withTools (spliceConfig settings (Just nested) config) {compileStagedPackages = spliceRequestStagedPackages request}
      installed <- installWithConfig (quietProgress stdout) (packageOptions settings engine request packageDirectory) withOriginalFiles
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
      withSpliceEngine engine settings withTools request packageDirectory packageRoot installed withOriginalFiles $ \runIndex ->
        action $ \index lookupName localFacts localFixity -> do
          (tree, result) <- runSpliceClosure (\answer -> runIndex answer index) environment index lookupName localFacts localFixity
          modifyIORef' results (Map.insert index tree)
          pure result

-- | Start the engine of a request and give the action a function that
-- runs the splice at an index. The function gets the function that answers
-- the requests of the splice.
--
-- The WebAssembly engine has an image with the packages of the module, and
-- loads the splice package as a shared module. A native engine is the
-- executable of the splice package, which runs in the directory of the
-- original package.
withSpliceEngine ::
  SpliceEngine ->
  SpliceSettings ->
  (ModuleCompileConfig -> ModuleCompileConfig) ->
  SpliceRequest ->
  FilePath ->
  FilePath ->
  InstallResult ->
  (ModuleCompileConfig -> ModuleCompileConfig) ->
  (((ByteString -> IO ByteString) -> Int -> IO [ByteString]) -> IO a) ->
  IO a
withSpliceEngine engine settings withTools request packageDirectory packageRoot installed adjust action =
  case engine of
    WasmEngine -> do
      image <- buildImage settings withTools request
      let shared = spliceRequestBuildRoot request </> "splices.wasm"
      linkSharedModule shared [] [installStorePath installed </> "lib" </> "lib" <> T.unpack (splicePackageName request) <> ".a"]
      withEngine (Just packageRoot) image $ \running -> do
        startGuest running
        loadSharedModule running shared
        action (\answer index -> runClosure running answer (splicePackageId request) spliceModuleName (spliceClosureName index))
    NativeEngine target -> do
      programs <- buildWithConfig (quietProgress stdout) (nativeProgramOptions settings target request packageDirectory) adjust
      program <- case programs of
        [built] -> makeAbsolute built
        _ -> ioError (userError "the build of the splice program gave no executable")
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

-- | Write a file of the splice package only when its contents change. The
-- modules of a package use one splice package, and a file that keeps its
-- time does not make the build read the file again.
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
          buildCoverage = False,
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
      buildBuildRoot = Just (spliceRequestPackageBuildRoot request </> "package-build"),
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
      buildCoverage = False,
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
      installBuildRoot = Just (spliceRequestPackageBuildRoot request </> "package-build"),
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
-- of each Hackage release, so the builds read no version lists. The local
-- packages of the plan come from their directories, because Hackage does
-- not have them. A lock would be in the working directory of the user, and the modules of a package run their splices at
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
      planPins = Map.fromList [(mkPackageName (T.unpack name), (versionFromList version, revision)) | (name, version, revision) <- spliceRequestPlanPins request],
      planLocalPackages = Map.fromList [(mkPackageName (T.unpack name), directory) | (name, directory) <- spliceRequestPlanLocals request]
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
    -- A copied module can hide an import behind the version macro of a
    -- dependency that the splice package does not have, as @#if
    -- !MIN_VERSION_monad_logger(0,3,30)@ in the @Init@ module of
    -- @persistent-test@. Without the macro, the import becomes active.
    -- Thus each such dependency gives its version as a @VERSION_@ option,
    -- and the CPP pass makes the @MIN_VERSION_@ macro from it.
    cppOptions = nub (concatMap packageFileCppOptions files <> missingVersionOptions)
    missingVersionOptions =
      [ "-DVERSION_" <> map (\character -> if character == '-' then '_' else character) (T.unpack name) <> "=\"" <> renderVersion version <> "\""
      | (name, version) <- nub (concatMap packageFileDependencies files),
        name `notElem` map fst (spliceRequestDependencies request)
      ]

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

-- Resident splice engine (prototype).
--
-- With @AIHC_RESIDENT_SPLICES@ set, the native splices of a package run in
-- one engine that stays alive. Without it, each module with splices
-- installs a splice package and links a new executable for it. The link of
-- that executable has the closure of all dependencies of the package, such
-- as @lens@. Thus each module pays the same fixed cost.
--
-- A resident engine does these steps one time for a package:
--
-- 1. Build an image. The image has the dependencies of the package and
--    "Aihc.TH.NativeEngine". It has no splice code.
-- 2. Start the image. It stays alive until the compiler stops.
-- 3. Make a session compiler for the splice package, as @aihc repl@ does.
--
-- For each module with splices, the engine does these steps:
--
-- 1. Compile each module of the package that the module imports, and that
--    an earlier module did not need. The compiler compiles it as a module
--    of the session. It loads the object into the memory of the image.
-- 2. Compile the splice module in this process and load its object.
-- 3. Run each closure by its address. The requests of the splice have the
--    same answers as with a program of its own.
data Resident = Resident
  { residentDirectory :: !FilePath,
    residentLoader :: !NativeLoader,
    residentCompiler :: !SessionCompiler,
    -- | The names of the copied modules that the engine loaded.
    residentCopies :: !(IORef (Set Text)),
    -- | The number of the next splice module. Each splice module has a
    -- name of its own, because the engine never forgets a loaded symbol.
    residentCounter :: !(IORef Int),
    -- | The results of the splices of the modules of the package, for the
    -- copied modules that have splices.
    residentResults :: !(IORef (Map Text FilePath)),
    residentFacts :: !(FactsAnswer -> GlobalName -> IO (Either Text Tree)),
    residentFixity :: !(GlobalName -> IO (Either Text (Maybe OperatorFixity))),
    residentPrim :: !(Maybe PackageId)
  }

-- | The resident engines of this process. The key is the build root of the
-- splice package and the dependencies of the splice modules. The splices of
-- a package run one at a time, so the engine has no other users.
residentEngines :: MVar (Map (FilePath, [(Text, [Int])]) Resident)
residentEngines = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE residentEngines #-}

-- | Write a line about the time of the engine to the standard error, if
-- @AIHC_RESIDENT_SPLICES@ is @trace@.
traceResident :: String -> IO ()
traceResident message = do
  setting <- lookupEnv "AIHC_RESIDENT_SPLICES"
  when (setting == Just "trace") (hPutStrLn stderr ("aihc resident splices: " <> message))

obtainResident :: SpliceSettings -> (ModuleCompileConfig -> ModuleCompileConfig) -> NativeTarget -> SpliceRequest -> SpliceRequest -> IO Resident
obtainResident settings withTools target request absolute =
  modifyMVar residentEngines $ \known ->
    case Map.lookup key known of
      Just resident -> pure (known, resident)
      Nothing -> do
        started <- stageClockNSec
        resident <- startResident settings withTools target request absolute
        finished <- stageClockNSec
        traceResident ("start of the engine of " <> T.unpack (splicePackageName request) <> ": " <> show ((finished - started) `div` 1000000) <> " ms")
        pure (Map.insert key resident known, resident)
  where
    key = (spliceRequestPackageBuildRoot request, spliceRequestDependencies request)

residentGuestName :: String
residentGuestName = "aihc-splice-resident"

startResident :: SpliceSettings -> (ModuleCompileConfig -> ModuleCompileConfig) -> NativeTarget -> SpliceRequest -> SpliceRequest -> IO Resident
startResident settings withTools target request absolute = do
  let directory = spliceRequestPackageBuildRoot request </> "resident"
      sessionDirectory = directory </> "session"
      guestDirectory = directory </> "guest"
      package = splicePackageName request
      engine = NativeEngine target
      reporter = quietProgress stdout
      dependencies = ["    " <> T.unpack name <> " ==" <> renderVersion version <> "," | (name, version) <- spliceRequestDependencies request] <> ["    template-haskell," | "template-haskell" `notElem` map fst (spliceRequestDependencies request)]
  createDirectoryIfMissing True (sessionDirectory </> "src")
  createDirectoryIfMissing True guestDirectory
  -- The package of the splice modules has no module at the start.
  writeChangedFile (sessionDirectory </> T.unpack package <.> "cabal") $
    TE.encodeUtf8 . T.pack . unlines $
      ["cabal-version: 3.0", "name: " <> T.unpack package, "version: " <> T.unpack splicePackageVersion, "build-type: Simple", "", "library", "  hs-source-dirs: src", "  default-language: " <> fromMaybe "Haskell2010" (spliceRequestLanguage request), "  build-depends:", "    base ==4.21.2.0,"]
        <> dependencies
  writeChangedFile (guestDirectory </> residentGuestName <.> "cabal") $
    TE.encodeUtf8 . T.pack . unlines $
      ["cabal-version: 3.0", "name: " <> residentGuestName, "version: 0", "build-type: Simple", "", "executable " <> residentGuestName, "  main-is: Main.hs", "  default-language: Haskell2010", "  build-depends:", "    base,"]
        <> dependencies
  writeChangedFile (guestDirectory </> "Main.hs") $
    TE.encodeUtf8 "{-# LANGUAGE MagicHash #-}\nmodule Main (main) where\n\nimport qualified Aihc.TH.NativeEngine\nimport GHC.Exts (unsafeCoerce#)\nimport GHC.Ptr (Ptr (..))\n\nmain :: IO ()\nmain = Aihc.TH.NativeEngine.serveResidentWith closureAction\n\nclosureAction :: Ptr () -> IO ()\nclosureAction (Ptr address) = unsafeCoerce# address\n"
  packageRoot <- makeAbsolute (spliceRequestPackageRoot request)
  ownResults <- newIORef (Map.fromList (spliceRequestOwnResults absolute))
  let nested =
        SpliceOrigin
          { originSplicePackage = package,
            originPackageRoot = packageRoot,
            originPackageId = spliceRequestPackageId request,
            originResults = ownResults,
            originEngine = engine
          }
      adjust config = withTools (spliceConfig settings (Just nested) config) {compileStagedPackages = spliceRequestStagedPackages request}
  imageStart <- stageClockNSec
  programs <- buildWithConfig reporter (residentProgramOptions settings target request guestDirectory directory) adjust
  program <- case programs of
    [built] -> makeAbsolute built
    _ -> ioError (userError "the build of the resident splice program gave no executable")
  imageEnd <- stageClockNSec
  traceResident ("image build: " <> show ((imageEnd - imageStart) `div` 1000000) <> " ms")
  (running, _stop) <- startNativeEngine (Just packageRoot) program
  loader <- newNativeLoader running
  let options = (packageOptions settings engine request sessionDirectory) {installBuildRoot = Just (directory </> "session-build")}
  plan <- planInstall reporter options
  compiler <- newSpliceSessionCompiler reporter options adjust plan (spliceRequestLanguage request)
  packages <- packageDirectories (spliceRequestStoreRoot request </> nativeTargetStoreDirectory target) (spliceRequestStagedPackages request) (sessionCompilerStorePath compiler)
  facts <- newReifier (Map.map snd packages)
  fixity <- newFixityReader (Map.map snd packages)
  copies <- newIORef Set.empty
  counter <- newIORef 0
  pure
    Resident
      { residentDirectory = directory,
        residentLoader = loader,
        residentCompiler = compiler,
        residentCopies = copies,
        residentCounter = counter,
        residentResults = ownResults,
        residentFacts = facts,
        residentFixity = fixity,
        residentPrim = primPackageId packages
      }

-- | The options of the build of the image of a resident engine: the
-- options of the program of a native engine, with the image link.
residentProgramOptions :: SpliceSettings -> NativeTarget -> SpliceRequest -> FilePath -> FilePath -> BuildOptions
residentProgramOptions settings target request guestDirectory directory =
  (nativeProgramOptions settings target request guestDirectory)
    { buildBuildRoot = Just (directory </> "guest-build"),
      buildOutput = Just (directory </> "bin"),
      buildExecutables = [residentGuestName],
      buildEngineImage = True
    }

-- | Compile and load the modules that the splice module needs, and then
-- the splice module. The result is the name of the splice module.
prepareResidentModule :: Resident -> SpliceRequest -> SpliceRequest -> IO Text
prepareResidentModule resident request absolute = do
  let sourceDirectory = residentDirectory resident </> "session" </> "src"
  modifyIORef' (residentResults resident) (Map.union (Map.fromList (spliceRequestOwnResults absolute)))
  copied <- readIORef (residentCopies resident)
  pending <- orderOwnModules [entry | entry@(name, _) <- spliceRequestOwnModules absolute, name `Set.notMember` copied]
  forM_ pending $ \(name, path) -> do
    copyOwnModule absolute sourceDirectory (name, path)
    let file = sourceDirectory </> moduleNameDirectory name <.> drop 1 (takeExtension path)
    compileAndLoad resident file
    modifyIORef' (residentCopies resident) (Set.insert name)
  number <- atomicModifyIORef' (residentCounter resident) (\current -> (current + 1, current))
  let name = spliceModuleName <> T.pack (show number)
      extensions = T.concat ["{-# LANGUAGE " <> T.pack extension <> " #-}\n" | extension <- spliceRequestExtensions request]
      text = extensions <> T.replace ("module " <> spliceModuleName <> " ") ("module " <> name <> " ") (spliceModuleText request)
      file = sourceDirectory </> T.unpack name <.> "hs"
  TIO.writeFile file text
  compileAndLoad resident file
  pure name

-- | Compile a module of the session, and load its object if it has code.
compileAndLoad :: Resident -> FilePath -> IO ()
compileAndLoad resident file = do
  traceResident ("compile " <> file)
  object <- compileSessionModule (residentCompiler resident) file
  size <- getFileSize object
  when (size > 0) (loadNativeObject (residentLoader resident) object)

-- | Put the modules in an order where each module follows the modules that
-- it imports. The imports come from the lines of the source, so an import
-- behind a CPP condition counts too.
orderOwnModules :: [(Text, FilePath)] -> IO [(Text, FilePath)]
orderOwnModules entries = do
  imports <- mapM (\(name, path) -> (name,) . importedNames <$> BS.readFile path) entries
  let importMap = Map.fromList imports
      pathMap = Map.fromList entries
      visit (done, order) name
        | name `Set.member` done = (done, order)
        | otherwise =
            let below = filter (`Map.member` pathMap) (Map.findWithDefault [] name importMap)
                (done', order') = foldl visit (Set.insert name done, order) below
             in (done', name : order')
      (_, reversed) = foldl visit (Set.empty, []) (map fst entries)
  pure [(name, path) | name <- reverse reversed, Just path <- [Map.lookup name pathMap]]
  where
    importedNames bytes =
      [ name
      | line <- T.lines (TE.decodeLatin1 bytes),
        Just rest <- [T.stripPrefix "import " line],
        name : _ <- [filter isModuleName (T.words (T.takeWhile (/= '(') rest))]
      ]
    isModuleName word = case T.uncons word of
      Just (first, _) -> isUpper first && T.all (\character -> isAlphaNum character || character `elem` ("._'" :: String)) word
      Nothing -> False

-- | Run the closure of a splice of a loaded splice module.
runResidentClosure :: Resident -> SpliceRequest -> Text -> (ByteString -> IO ByteString) -> Int -> IO [ByteString]
runResidentClosure resident request moduleName answer index =
  tryRunNativeClosureWith (residentLoader resident) answer (splicePackageId request) moduleName (spliceClosureName index)
    >>= either (ioError . userError . ("the engine failed: " <>)) pure
