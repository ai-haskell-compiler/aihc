-- | The external tools of a package build: C compilers, configure scripts,
-- preprocessors, and archives.
module Aihc.Cli.Install.Tools
  ( coverageDirectory,
    removeFileIfExists,
    capiWrapperObjects,
    compileCapiWrappers,
    spliceForeignFileName,
    spliceForeignObjects,
    compileSpliceForeignFiles,
    packageUnitIdentity,
    moduleOutputPaths,
    interfaceDigestsPath,
    withFinalNewline,
    CapiStubOutput (..),
    capiStubOptions,
    packageHeaderDirectory,
    appendIncludeDirs,
    dependencyIncludeDirs,
    dependencyExternalIncludeDirs,
    externalIncludeDirs,
    includeDirectoriesHash,
    installPackageHeaders,
    capiStubPaths,
    removeFileIfPresent,
    compilePackageCFiles,
    foreignHeadersHash,
    runConfigureScript,
    configurePackage,
    preprocessPackage,
    targetRunsOnHost,
    withSearchPath,
    buildToolDirectories,
    toolPlanDirectories,
    configureInputsHash,
    wasmSysrootIncludeArguments,
    buildLibraryArchive,
    archiveHasMembers,
    runTool,
  )
where

import Aihc.Cabal (HookedBuildInfo (..), parseHookedBuildInfo, parseValue)
import Aihc.Cabal qualified as Cabal
import Aihc.Capi (parseDependencyFile)
import Aihc.Cli.ArtifactCache (sourceFilesHash)
import Aihc.Cli.Backend (compileLirObject, lirModuleDefinesCode, lowerTargetFor, nativeSourceExtension)
import Aihc.Cli.CapiStub (CapiStubOptions (..), capiStubArguments)
import Aihc.Cli.CompilerHeaders (cabalPlatformForTarget, hostPlatformMacros)
import Aihc.Cli.ModuleProvider (moduleNameDirectory)
import Aihc.Cli.PackageManifest (PackageManifest (..), packageArtifactFormatVersion)
import Aihc.Cli.Progress (ProgressEvent (..), ProgressReporter (..))
import Aihc.Fc qualified as Fc
import Aihc.Fc.Coverage qualified as Coverage
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Cpp (cabalMacrosHeader)
import Aihc.Hackage.FileLock (withFileLock)
import Aihc.Hackage.Package (packageNameOf, showVersion, unPackageName)
import Aihc.Hackage.Package qualified as HackagePackage
import Aihc.Hackage.Preprocessor (Preprocessor (..), SourceFilter (..), c2hsImports, preprocessorEnvironmentVariable, preprocessorToolName, sourceFilter)
import Aihc.Lir.Lower qualified as Lower
import Aihc.Lir.Resolve qualified as Lir
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), WasmSysroot (..), backendArchiver, backendCompiler, cxxStandardLibraryArguments, filePrefixMapArguments, handwrittenCArguments, handwrittenCOverrideArguments, hostNativeTarget, llvmLto, llvmLtoArguments, wasmSysroot, wasmSysrootArchives)
import Aihc.PackagePlan
  ( BuildTool (..),
    DependencyVersions,
    PackagePlan (..),
    ToolPlan (..),
    aihcRtsProvider,
    coreProviderSourcePath,
  )
import Aihc.Th.Request (ForeignSourceLanguage (..))
import Aihc.Th.Run (foreignFilesFromTree)
import Aihc.Th.Wire (decodeTree)
import Aihc.Util.Parallel (parallelMapIO)
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.QSem (QSem, newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_, finally, try)
import Control.Monad (filterM, foldM, forM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (intercalate, isPrefixOf, isSuffixOf, nub, sortOn, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.IO qualified as TIO
import GHC.IO.Exception (IOException (..))
import System.Directory (XdgDirectory (XdgCache), canonicalizePath, copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, findExecutablesInDirectories, getFileSize, getXdgDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, dropTrailingPathSeparator, isAbsolute, isPathSeparator, isRelative, makeRelative, normalise, pathSeparator, searchPathSeparator, splitDirectories, takeDirectory, takeExtension, takeFileName, (<.>), (</>))
import System.Process (CreateProcess (cwd, env), proc, readCreateProcess, readCreateProcessWithExitCode)
import Aihc.Cli.Install.Types
  ( InstallResult (..),
    InstallShared (..),
    InstalledPackage (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageInputs (..),
    SourceModule (..),
    backendOptionsKey,
    buildEnvironmentIdentity,
    readStampText,
    sourceName,
    stableHash,
  )

-- | The directory of the @.mix@ files of a component, below its build
-- directory.
coverageDirectory :: FilePath
coverageDirectory = "hpc"

removeFileIfExists :: FilePath -> IO ()
removeFileIfExists path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | The directory of the capi wrapper objects of a package or an
-- executable. A module name cannot have a hyphen, so no module directory
-- has this name.
capiWrapperDirectory :: FilePath -> FilePath
capiWrapperDirectory root = root </> "capi-wrappers"

-- | The capi wrapper objects that 'compileCapiWrappers' wrote below a root.
capiWrapperObjects :: FilePath -> IO [FilePath]
capiWrapperObjects root = do
  let directory = capiWrapperDirectory root
  exists <- doesDirectoryExist directory
  if exists
    then sortOn id . map (directory </>) . filter (".capi.o" `isSuffixOf`) <$> listDirectory directory
    else pure []

-- | Compile the capi wrappers of the modules of a package or an executable,
-- and give 'True' when the wrapper objects changed.
--
-- Each unit writes the C source of the wrappers of its modules. This step
-- compiles all the sources as one translation unit, because the start of
-- the C compiler and the parse of the headers cost more than the
-- wrappers. For @unix@, one compile takes 80 ms, and one compile for each
-- of its 30 modules takes 1.3 s. A wrapper has a name that is unique in
-- the program, so two wrappers cannot have the same name.
--
-- The headers of two modules can disagree, for example when one header
-- defines a feature macro after an other module included a system header.
-- If the compile of the translation unit fails, each module source is
-- compiled to its own object, as GHC does.
--
-- With 'True' for the stamp, a stamp records the sources, the arguments,
-- and the headers that the compile read. Thus a changed header compiles the
-- wrappers again, and a build with no change does not start the C compiler.
-- The stamp names absolute paths, so an immutable store package does not
-- keep one: its directory must be the same in each place.
compileCapiWrappers :: ModuleCompileConfig -> CapiStubOptions -> Bool -> FilePath -> [Text] -> IO Bool
compileCapiWrappers config options keepStamp root names = do
  sources <- fmap catMaybes . flip parallelMapIO (sortOn id names) $ \name -> do
    let path = outputCapiSourcePath (moduleOutputPaths root target name)
    exists <- doesFileExist path
    if exists then Just . (,) name <$> BS.readFile path else pure Nothing
  exists <- doesDirectoryExist directory
  if null sources
    then do
      when exists (removeDirectoryRecursive directory)
      pure exists
    else do
      arguments <- capiStubArguments target (compileOptimization config) (compileLto config) options (compileHeaderDirectory config)
      let inputsHash = stableHash (BS8.pack (show arguments) : concat [[TE.encodeUtf8 name, source] | (name, source) <- sources])
      current <- capiWrapperStampCurrent (capiWrapperObjects root) stampPath inputsHash
      if current
        then do
          verbose ("Reuse capi wrappers: " <> directory)
          pure False
        else do
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          (compiler, _) <- backendCompiler target
          let compile source object dependency =
                runTool
                  compiler
                  ( arguments
                      <> filePrefixMapArguments [takeDirectory source]
                      <> ["-MD", "-MF", dependency, "-c", source, "-o", object]
                  )
              unitSource = directory </> "wrappers.c"
          BS.writeFile unitSource (BS.intercalate (BS8.pack "\n") (map snd sources))
          verbose ("Compile capi wrappers: " <> directory)
          together <- try (compile unitSource (directory </> "wrappers.capi.o") (directory </> "wrappers.d"))
          dependencies <- case together of
            Right () -> pure [directory </> "wrappers.d"]
            Left (failure :: IOException) -> do
              verbose ("Compile capi wrappers of each module, because the compile of all failed: " <> show failure)
              mapM_ removeFileIfPresent [unitSource, directory </> "wrappers.capi.o", directory </> "wrappers.d"]
              forM sources $ \(name, _) -> do
                let dependency = directory </> T.unpack name <> ".d"
                compile (outputCapiSourcePath (moduleOutputPaths root target name)) (directory </> T.unpack name <> ".capi.o") dependency
                pure dependency
          ownSources <- mapM canonicalizePath (unitSource : [outputCapiSourcePath (moduleOutputPaths root target name) | (name, _) <- sources])
          recorded <- forM dependencies $ \dependency -> do
            text <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            mapM canonicalizePath (parseDependencyFile text)
          let headers = sortOn id (nub (filter (`notElem` ownSources) (concat recorded)))
          when keepStamp $ do
            headerHashes <- mapM (\header -> (,) header . stableHash . pure <$> BS.readFile header) headers
            writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- headerHashes]))
          pure True
  where
    target = compileTarget config
    verbose = compileVerbose config
    directory = capiWrapperDirectory root
    stampPath = directory </> "inputs.hash"

-- | Whether the wrapper objects below a stamp are current: the stamp names
-- the same inputs, each header that it records has the same content, and
-- the objects are there.
capiWrapperStampCurrent :: IO [FilePath] -> FilePath -> String -> IO Bool
capiWrapperStampCurrent listObjects stampPath inputsHash = do
  exists <- doesFileExist stampPath
  if not exists
    then pure False
    else do
      recorded <- lines . BS8.unpack <$> BS.readFile stampPath
      objects <- listObjects
      case recorded of
        first : headers | first == inputsHash, not (null objects) -> allM headerCurrent headers
        _ -> pure False
  where
    headerCurrent line = do
      let (hash, header) = fmap (drop 1) (break (== ' ') line)
      exists <- doesFileExist header
      if exists then (== hash) . stableHash . pure <$> BS.readFile header else pure False
    allM check = foldM (\ok item -> if ok then check item else pure False) True

-- | The name of the file with the foreign source files of a module, in the
-- directory of the module. The splices of the module added these files,
-- for example with @addForeignSource@. The format is the format of
-- 'foreignFilesTree'. Each module with splices has the file, also when it
-- has no foreign source file. Thus, the stamp of its unit can name the
-- file.
spliceForeignFileName :: FilePath
spliceForeignFileName = "th-foreign.tree"

-- | The directory of the objects of the foreign source files of a package
-- or an executable. A module name cannot have a hyphen, so no module
-- directory has this name.
spliceForeignDirectory :: FilePath -> FilePath
spliceForeignDirectory root = root </> "th-foreign"

-- | The objects that 'compileSpliceForeignFiles' wrote below a root.
spliceForeignObjects :: FilePath -> IO [FilePath]
spliceForeignObjects root = do
  let directory = spliceForeignDirectory root
  exists <- doesDirectoryExist directory
  if exists
    then sortOn id . map (directory </>) . filter (".th.o" `isSuffixOf`) <$> listDirectory directory
    else pure []

-- | Compile the foreign source files that the splices of the modules of a
-- package or an executable added, and give 'True' when the objects
-- changed.
--
-- Each file is a translation unit of its own, as with GHC: two files can
-- have static definitions with the same name. A C file gets the
-- @cc-options@ of the package, and a C++ file gets its @cxx-options@. All
-- the files get the include directories of the package. These are the
-- options of the @c-sources@ and of the capi wrappers of the package.
--
-- The stamp is the stamp of 'compileCapiWrappers'. It records the
-- sources, the arguments, and the headers that the compiles read.
compileSpliceForeignFiles :: ModuleCompileConfig -> [HackageCabal.FileInfo] -> HackageCabal.CCompileInfo -> Bool -> FilePath -> [SourceModule] -> IO Bool
compileSpliceForeignFiles config files info keepStamp root modules = do
  -- A module with no splice request has no splices in this build. An old
  -- file of such a module is not current.
  sources <- fmap concat . forM (sortOn id [sourceName source | source <- modules, isJust (sourceModuleSpliceRequest source)]) $ \name -> do
    let path = root </> moduleNameDirectory name </> spliceForeignFileName
    exists <- doesFileExist path
    if not exists
      then pure []
      else do
        bytes <- BS.readFile path
        entries <- either (\message -> ioError (userError (path <> ": " <> T.unpack message))) pure (decodeTree bytes >>= foreignFilesFromTree)
        pure [(T.unpack name <> "." <> show index, language, TE.encodeUtf8 text) | (index, (language, text)) <- zip [0 :: Int ..] entries]
  exists <- doesDirectoryExist directory
  if null sources
    then do
      when exists (removeDirectoryRecursive directory)
      pure exists
    else do
      (compiler, _) <- backendCompiler target
      let options = capiStubOptions files info
          cxxOptions = options {capiStubCcOptions = HackageCabal.cCompileCxxOptions info}
          -- The assembler has no optimization level and no LLVM bitcode.
          assemblyOptions = options {capiStubCcOptions = HackageCabal.cCompileCcOptions info}
      cArguments <- capiStubArguments target (compileOptimization config) (compileLto config) options (compileHeaderDirectory config)
      cxxArguments <- capiStubArguments target (compileOptimization config) (compileLto config) cxxOptions (compileHeaderDirectory config)
      assemblyArguments <- capiStubArguments target (compileOptimization config) False assemblyOptions (compileHeaderDirectory config)
      let -- GHC gives @ghcversion.h@ to each compile of a C or C++ source.
          versionArguments = ["-include", compileHeaderDirectory config </> "ghcversion.h"]
          arguments language =
            case language of
              ForeignC -> cArguments <> versionArguments <> ["-x", "c"]
              ForeignObjectiveC -> cArguments <> versionArguments <> ["-x", "objective-c"]
              ForeignCxx -> cxxArguments <> versionArguments <> ["-x", "c++"]
              ForeignObjectiveCxx -> cxxArguments <> versionArguments <> ["-x", "objective-c++"]
              ForeignAssembly -> assemblyArguments <> ["-x", "assembler"]
          suffix language =
            case language of
              ForeignC -> "c"
              ForeignObjectiveC -> "m"
              ForeignCxx -> "cpp"
              ForeignObjectiveCxx -> "mm"
              ForeignAssembly -> "s"
          inputsHash = stableHash (concat [[BS8.pack stem, BS8.pack (show (arguments language)), text] | (stem, language, text) <- sources])
      when (any (\(_, language, _) -> language `elem` [ForeignCxx, ForeignObjectiveCxx]) sources) $
        either (ioError . userError) (const (pure ())) (cxxStandardLibraryArguments target)
      current <- capiWrapperStampCurrent (spliceForeignObjects root) stampPath inputsHash
      if current
        then do
          verbose ("Reuse foreign files of splices: " <> directory)
          pure False
        else do
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          recorded <- forM sources $ \(stem, language, text) -> do
            let source = directory </> stem <.> suffix language
                dependency = directory </> stem <.> "d"
            BS.writeFile source text
            verbose ("Compile foreign file of a splice: " <> source)
            runTool
              compiler
              ( arguments language
                  <> filePrefixMapArguments [directory]
                  <> ["-MD", "-MF", dependency, "-c", source, "-o", directory </> stem <.> "th.o"]
              )
            dependencyText <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            own <- canonicalizePath source
            filter (/= own) <$> mapM canonicalizePath (parseDependencyFile dependencyText)
          let headers = sortOn id (nub (concat recorded))
          when keepStamp $ do
            headerHashes <- mapM (\header -> (,) header . stableHash . pure <$> BS.readFile header) headers
            writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- headerHashes]))
          pure True
  where
    target = compileTarget config
    verbose = compileVerbose config
    directory = spliceForeignDirectory root
    stampPath = directory </> "inputs.hash"

packageUnitIdentity :: PackageInputs -> (Text, Text, Text)
packageUnitIdentity inputs =
  let packageNameText = HackagePackage.packageNameText (packageNameOf (inputDescription inputs))
      packageVersionText = T.pack (showVersion (Cabal.packageVersion (inputDescription inputs)))
   in (packageNameText <> "-" <> packageVersionText, packageNameText, packageVersionText)

moduleOutputPaths :: FilePath -> NativeTarget -> Text -> ModuleOutputPaths
moduleOutputPaths storePath target name =
  ModuleOutputPaths
    { outputFcPath = directory </> Fc.programFileName,
      outputRemarksPath = directory </> Fc.remarkFileName,
      outputInterfacePath = directory </> Fc.interfaceFileName,
      outputInterfaceDigestsPath = interfaceDigestsPath (directory </> Fc.interfaceFileName),
      outputGrinPath = directory </> "plain.grin",
      outputCpsGrinPath = directory </> "cps.grin",
      outputGcGrinPath = directory </> "gc.grin",
      outputLirPath = objectPath <> ".lir",
      outputNativePath = objectPath <> nativeSourceExtension target,
      outputObjectPath = objectPath,
      outputCapiSourcePath = capiPath <> ".c",
      outputCapiObjectPath = capiPath <> ".o",
      outputCapiDependencyPath = capiPath <> ".d",
      outputMixPath = storePath </> coverageDirectory </> Coverage.mixFileName name
    }
  where
    directory = storePath </> moduleNameDirectory name
    objectPath = directory </> T.unpack name <> ".o"
    capiPath = directory </> T.unpack name <> ".capi"

-- | The file with the digests of the parts of an interface, next to the
-- interface.
interfaceDigestsPath :: FilePath -> FilePath
interfaceDigestsPath interface = takeDirectory interface </> "interface.digests.cbor"

withFinalNewline :: String -> String
withFinalNewline rendered
  | "\n" `isSuffixOf` rendered = rendered
  | otherwise = rendered <> "\n"

-- | A module that has capi wrappers. The unit writes the C source of the
-- wrappers, and 'compileCapiWrappers' compiles it.
newtype CapiStubOutput = CapiStubOutput
  { capiStubModule :: Text
  }
  deriving (Eq, Show)

-- | The include directories and options of a package, which its capi wrappers
-- are compiled with just as its own C sources are.
capiStubOptions :: [HackageCabal.FileInfo] -> HackageCabal.CCompileInfo -> CapiStubOptions
capiStubOptions files info =
  CapiStubOptions
    { capiStubIncludeDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files <> HackageCabal.cCompileIncludeDirs info),
      capiStubCcOptions = HackageCabal.cCompileCcOptions info <> HackageCabal.cCompileGhcCcOptions info
    }

-- | Public headers stay inside the package when its temporary directory moves.
packageHeaderDirectory :: FilePath -> FilePath
packageHeaderDirectory root = root </> "include"

-- | Search package headers before dependency headers.
appendIncludeDirs :: [FilePath] -> HackageCabal.FileInfo -> HackageCabal.FileInfo
appendIncludeDirs directories file =
  file {HackageCabal.fileInfoIncludeDirs = nub (HackageCabal.fileInfoIncludeDirs file <> directories)}

-- | Use only headers that each dependency installed for this target.
dependencyIncludeDirs :: [InstalledPackage] -> IO [FilePath]
dependencyIncludeDirs dependencies =
  filterM doesDirectoryExist (map (packageHeaderDirectory . installStorePath . installedResult) dependencies)

-- | The include directories outside the store that the dependencies name,
-- such as the directory of @libpq-fe.h@ that the configure script of
-- @postgresql-libpq-configure@ finds. Cabal gives these directories to the
-- C compiles and to hsc2hs of each dependent package. A directory that does
-- not exist is left out.
dependencyExternalIncludeDirs :: [InstalledPackage] -> IO [FilePath]
dependencyExternalIncludeDirs dependencies =
  filterM doesDirectoryExist (nub [T.unpack directory | dependency <- dependencies, directory <- packageManifestIncludeDirs (installedManifest dependency)])

-- | The include directories of a package that are outside its source
-- directory and outside the output of its configure script. These are the
-- absolute include directories of its Cabal file, of the buildinfo of its
-- configure script, and of pkg-config. A directory inside the package is
-- private: a dependent package sees only the headers the package installs.
externalIncludeDirs :: FilePath -> Maybe FilePath -> HackageCabal.CCompileInfo -> [FilePath]
externalIncludeDirs root configured info =
  [ directory
  | directory <- HackageCabal.cCompileIncludeDirs info,
    isAbsolute directory,
    not (any (`containsPath` directory) (root : maybe [] pure configured))
  ]
  where
    containsPath parent child =
      let parentParts = splitDirectories (normalise parent)
       in parentParts == take (length parentParts) (splitDirectories (normalise child))

-- | Header changes in local dependencies invalidate C and hsc2hs outputs.
includeDirectoriesHash :: [FilePath] -> IO String
includeDirectoriesHash directories = do
  -- Each file is named by its path in its include directory, which is the
  -- name an @#include@ line gives, and by the place of that directory in
  -- the search order. The place of the store is not a part.
  hashes <- forM (zip [0 :: Int ..] directories) $ \(index, directory) -> do
    files <- directoryFiles directory
    hash <- sourceFilesHash directory files
    pure (BS8.pack (show index <> ":" <> hash))
  pure (stableHash hashes)
  where
    directoryFiles directory = do
      names <- listDirectory directory
      concat
        <$> forM
          names
          ( \name -> do
              let path = directory </> name
              isDirectory <- doesDirectoryExist path
              if isDirectory then directoryFiles path else pure [path]
          )

-- | Copy declared public headers. Generated include directories take precedence.
installPackageHeaders :: FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO ()
installPackageHeaders root storePath info = do
  headers <- forM (HackageCabal.cCompileInstallIncludes info) $ \header -> do
    unless (isRelative header && ".." `notElem` splitDirectories header) $
      ioError (userError ("Install header path is invalid: " <> header))
    candidates <- filterM doesFileExist [directory </> header | directory <- HackageCabal.cCompileIncludeDirs info <> [root]]
    case candidates of
      [] -> ioError (userError ("Install header is absent: " <> header))
      source : _ -> (header,) <$> BS.readFile source
  let output = packageHeaderDirectory storePath
  exists <- doesDirectoryExist output
  when exists (removeDirectoryRecursive output)
  forM_ headers $ \(header, bytes) -> do
    let path = output </> header
    createDirectoryIfMissing True (takeDirectory path)
    BS.writeFile path bytes

-- | What the capi wrappers of a unit add to its recorded backend outputs.
capiStubPaths :: NativeTarget -> [CapiStubOutput] -> [FilePath]
capiStubPaths target outputs =
  [ path
  | output <- outputs,
    let paths = moduleOutputPaths "" target (capiStubModule output),
    path <- [outputCapiSourcePath paths]
  ]

removeFileIfPresent :: FilePath -> IO ()
removeFileIfPresent path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | Compile the @c-sources@, the @cxx-sources@, and the Lir units of a
-- package into its @cbits@ directory. A link takes every object of the
-- runtime there as it is, so the units of the runtime reach a program
-- whether or not a symbol of theirs is referenced before them. The archive
-- of the package also holds the objects.
--
-- A C++ source goes through the same driver as C++, with the @cxx-options@
-- of the package in place of its @cc-options@. As in GHC, the suffix of a
-- file in @cxx-sources@ selects its language: see 'cxxSourceLanguage'. The objects need the C++
-- standard library, which the link adds for a package whose manifest says
-- it has C++ sources; a target without that library refuses the package
-- here rather than at the link of every program that depends on it.
--
-- A @--lto@ build of the LLVM target compiles every object here to bitcode,
-- so that the link optimizes the runtime and the C of the packages with the
-- program; see 'llvmLtoArguments'.
--
-- A @--profile@ build gives each heap object an era word. The C sources
-- then get the define of 'Lower.heapErasCArguments', and the Lir sources
-- get the constant of 'Lower.runtimeLirUnit'. Only the runtime reads
-- them. The store keeps the packages of such a build apart, because the
-- name of the store entry has the profile: see 'profileKeyParts'.
compilePackageCFiles :: NativeTarget -> OptimizationLevel -> Bool -> Bool -> FilePath -> (String -> IO ()) -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO [FilePath]
compilePackageCFiles target level lto heapEras headerDirectory verbose packageRoot storePath info
  | not (hasForeignCompiles info) && null (HackageCabal.cCompileLirSources info) = pure []
  | otherwise = do
      (compiler, compiles) <- foreignCompiles target level lto heapEras headerDirectory packageRoot storePath info
      unless (null (HackageCabal.cCompileCxxSources info)) $
        either (ioError . userError) (const (pure ())) (cxxStandardLibraryArguments target)
      let objectRoot = storePath </> "cbits"
      createDirectoryIfMissing True objectRoot
      objects <- forEachForeignCompile compiles $ \compile -> do
        let source = foreignCompileSource compile
            object = objectRoot </> cObjectFileName (makeRelative packageRoot source)
        exists <- doesFileExist source
        unless exists (ioError (userError (foreignCompileKind compile <> " source is absent: " <> source)))
        verbose ("Compile " <> foreignCompileKind compile <> " source: " <> source)
        runTool compiler (foreignCompileArguments compile <> ["-c", source, "-o", object])
        pure object
      lirObjects <- forM (HackageCabal.cCompileLirSources info) $ \source -> do
        exists <- doesFileExist source
        unless exists (ioError (userError ("Lir source is absent: " <> source)))
        loaded <- either (ioError . userError . Lir.renderLoadError) pure =<< Lir.loadModule source
        lirModule <- either (ioError . userError . show) pure (Lower.runtimeLirUnit (lowerTargetFor target) heapEras loaded)
        -- A unit of constants alone is there to be included by the others
        -- and has no object.
        if lirModuleDefinesCode lirModule
          then do
            let object = objectRoot </> cObjectFileName (makeRelative packageRoot source)
            verbose ("Compile Lir source: " <> source)
            compileLirObject lto target (dropExtension (takeFileName object)) lirModule objectRoot object
            pure (Just object)
          else pure Nothing
      pure (objects <> catMaybes lirObjects)

-- | One run of the C compiler driver for a foreign source of a package.
data ForeignCompile = ForeignCompile
  { foreignCompileKind :: !String,
    foreignCompileSource :: !FilePath,
    -- | The arguments without the source and the output.
    foreignCompileArguments :: ![String]
  }

-- | Whether the package has sources for the C compiler driver.
hasForeignCompiles :: HackageCabal.CCompileInfo -> Bool
hasForeignCompiles info = not (null (HackageCabal.cCompileSources info) && null (HackageCabal.cCompileCxxSources info) && null (HackageCabal.cCompileAsmSources info))

-- | The C compiler driver, and its runs for the C, C++, and assembly
-- sources of a package.
foreignCompiles :: NativeTarget -> OptimizationLevel -> Bool -> Bool -> FilePath -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO (FilePath, [ForeignCompile])
foreignCompiles target level lto heapEras headerDirectory packageRoot storePath info = do
  (compiler, targetArguments) <- backendCompiler target
  sysrootIncludes <- wasmSysrootIncludeArguments target
  let includeArguments =
        sysrootIncludes
          <> ["-I" <> directory | directory <- HackageCabal.cCompileIncludeDirs info]
          <> ["-I" <> headerDirectory]
          -- A source is named relative to the package root, and a
          -- header relative to its directory, so that the objects do
          -- not depend on where the package and the store are.
          <> filePrefixMapArguments [packageRoot, storePath, headerDirectory]
      -- GHC gives @ghcversion.h@ to each compile of a C or C++ source.
      -- Thus a source such as @cbits/timeUtils.c@ of @old-time@ sees
      -- @__GLASGOW_HASKELL__@.
      versionArguments = ["-include", headerDirectory </> "ghcversion.h"]
      ltoArguments = llvmLtoArguments target lto
      cOptions = HackageCabal.cCompileCcOptions info <> HackageCabal.cCompileGhcCcOptions info
      cArguments =
        targetArguments
          <> handwrittenCArguments level
          <> ltoArguments
          <> cOptions
          <> handwrittenCOverrideArguments level
          <> [argument | heapEras, argument <- Lower.heapErasCArguments]
          <> Lower.pointerTagCArguments (lowerTargetFor target)
          <> includeArguments
          <> versionArguments
      cxxArguments source =
        let language = cxxSourceLanguage source
            options
              | foreignLanguageIsCxx language = HackageCabal.cCompileCxxOptions info <> HackageCabal.cCompileGhcCxxOptions info
              | otherwise = cOptions
         in targetArguments
              <> handwrittenCArguments level
              <> ltoArguments
              <> options
              <> handwrittenCOverrideArguments level
              <> includeArguments
              <> versionArguments
              <> ["-x", foreignLanguageName language]
      -- The assembly has no LLVM bitcode form, so it gets no LTO arguments.
      asmArguments = targetArguments <> HackageCabal.cCompileCcOptions info <> includeArguments
  pure
    ( compiler,
      [ForeignCompile "C" source cArguments | source <- HackageCabal.cCompileSources info]
        <> [ForeignCompile "C++" source (cxxArguments source) | source <- HackageCabal.cCompileCxxSources info]
        <> [ForeignCompile "assembly" source asmArguments | source <- HackageCabal.cCompileAsmSources info]
    )

-- | Do an action for each compile. The sources are independent, and a
-- package such as @crypton@ has many. Thus the actions run in parallel,
-- with a maximum of one tool for each capability, as 'preprocessPackage'
-- does.
forEachForeignCompile :: [ForeignCompile] -> (ForeignCompile -> IO a) -> IO [a]
forEachForeignCompile compiles action = do
  capabilities <- getNumCapabilities
  limit <- newQSem (max 1 capabilities)
  mapConcurrently (bracket_ (waitQSem limit) (signalQSem limit) . action) compiles

-- | The digest of the files that the foreign sources of a local package
-- include, without the headers of the system. It is empty when there are
-- no such files.
--
-- The C compiler gives the list of the files, so the list has the files
-- that a macro names and the headers that the configure script wrote. A
-- file in the package directory keeps the list with the digest of each
-- file. Thus, a build with no change does not start the C compiler. The
-- digest must be known before the C sources compile, because it is a part
-- of the key of the splices that can call them.
--
-- If the C compiler gives no list, the digest is empty. The compile of the
-- source then reports the error. A build without code can continue.
foreignHeadersHash :: ModuleCompileConfig -> FilePath -> FilePath -> HackageCabal.CCompileInfo -> IO String
foreignHeadersHash config root storePath info
  | not (hasForeignCompiles info) = pure ""
  | otherwise = do
      listed <- try list
      case listed of
        Right headers -> digestOf headers
        Left (failure :: IOException) -> do
          compileVerbose config ("No list of the included files: " <> show failure)
          removeFileIfExists stampPath
          pure ""
  where
    stampPath = storePath </> "foreign-headers.hash"
    list = do
      (compiler, compiles) <- foreignCompiles (compileTarget config) (compileOptimization config) (compileLto config) (compileProfile config) (compileHeaderDirectory config) root storePath info
      sources <- mapM (BS.readFile . foreignCompileSource) compiles
      let inputsHash = stableHash (BS8.pack (backendOptionsKey config) : BS8.pack (show [(foreignCompileSource compile, foreignCompileArguments compile) | compile <- compiles]) : sources)
      recorded <- fmap lines <$> readStampText stampPath
      current <- case recorded of
        Just (first : headers) | first == inputsHash -> do
          let entries = [(drop 1 header, hash) | line <- headers, let (hash, header) = break (== ' ') line]
          digests <- mapM (fileHash . fst) entries
          pure (if digests == map (Just . snd) entries then Just entries else Nothing)
        _ -> pure Nothing
      case current of
        Just entries -> pure entries
        Nothing -> do
          createDirectoryIfMissing True storePath
          -- Assembly in a @.s@ file has no preprocessor step.
          included <- forEachForeignCompile (filter ((/= ".s") . takeExtension . foreignCompileSource) compiles) $ \compile -> do
            let source = foreignCompileSource compile
                dependency = storePath </> "foreign-headers-" <> map (\c -> if c == '/' then '-' else c) (cObjectFileName (makeRelative root source)) <.> "d"
            runTool compiler (foreignCompileArguments compile <> ["-MM", "-MF", dependency, source])
            text <- T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile dependency
            removeFile dependency
            own <- canonicalizePath source
            filter (/= own) <$> mapM canonicalizePath (parseDependencyFile text)
          entries <- forM (sortOn id (nub (concat included))) $ \header -> (,) header . stableHash . pure <$> BS.readFile header
          writeFile stampPath (unlines (inputsHash : [hash <> " " <> header | (header, hash) <- entries]))
          pure entries
    fileHash path = do
      exists <- doesFileExist path
      if exists then Just . stableHash . pure <$> BS.readFile path else pure Nothing
    -- The digest has no absolute path, because it goes into stamps that
    -- other build roots use.
    digestOf [] = pure ""
    digestOf entries = do
      roots <- mapM canonicalizePath [storePath, root]
      let name path = case [relative | directory <- roots, let relative = makeRelative directory path, isRelative relative] of
            relative : _ -> relative
            [] -> takeFileName path
      pure (stableHash (concat [[TE.encodeUtf8 (T.pack (name path)), BS8.pack hash] | (path, hash) <- entries]))

-- | A language that the C compiler driver compiles.
data ForeignLanguage = LanguageC | LanguageCxx | LanguageObjectiveC | LanguageObjectiveCxx

-- | The name of the language for the @-x@ argument of the driver.
foreignLanguageName :: ForeignLanguage -> String
foreignLanguageName language =
  case language of
    LanguageC -> "c"
    LanguageCxx -> "c++"
    LanguageObjectiveC -> "objective-c"
    LanguageObjectiveCxx -> "objective-c++"

-- | Whether the language is a C++ language. GHC gives the @cxx-options@ to
-- a C++ language and the @cc-options@ to the other languages.
foreignLanguageIsCxx :: ForeignLanguage -> Bool
foreignLanguageIsCxx language =
  case language of
    LanguageCxx -> True
    LanguageObjectiveCxx -> True
    LanguageC -> False
    LanguageObjectiveC -> False

-- | The language of a file in @cxx-sources@. GHC selects the language of
-- a file from its suffix, not from the field. Thus, a @.m@ file is
-- Objective-C, as in @hfsevents@. A file with a different suffix is C++.
cxxSourceLanguage :: FilePath -> ForeignLanguage
cxxSourceLanguage source =
  case takeExtension source of
    ".c" -> LanguageC
    ".m" -> LanguageObjectiveC
    ".mm" -> LanguageObjectiveCxx
    _ -> LanguageCxx

-- | Run the configure script of a @build-type: Configure@ package, and
-- return the directory that holds its outputs. A package without a script
-- has no such directory.
--
-- Cabal runs the script in the package directory, so the generated headers
-- land beside their templates. Here the source tree is shared by every
-- target -- a Hackage release is unpacked once into the cache -- while the
-- answers configure finds are per target, so the script runs out of tree.
-- Autoconf supports this: the outputs of @AC_CONFIG_HEADERS@ and
-- @AC_CONFIG_FILES@ are written relative to the working directory and
-- @srcdir@ is derived from the script path.
--
-- The directory is under the cache root, and its name is the package and
-- the hash of what the outputs depend on. An earlier run with the same
-- hash wrote a stamp, and then the script does not run again. A lock file
-- beside the directory stops two installs that share the cache root from
-- running the same script in the same directory.
--
-- The script sees the C compiler of the target, so its feature tests answer
-- for the target rather than the host.
runConfigureScript :: ModuleCompileConfig -> FilePath -> PackageInputs -> IO (Maybe FilePath)
runConfigureScript config cacheRoot inputs =
  forM (inputConfigureScript inputs) $ \script -> do
    inputsHash <- configureInputsHash config script
    let (package, _, _) = packageUnitIdentity inputs
        directory = cacheRoot </> (T.unpack package <> "-" <> take 16 inputsHash)
        stampPath = directory </> "configure.hash"
    createDirectoryIfMissing True cacheRoot
    withFileLock (directory <.> "lock") $ do
      previous <- readStampText stampPath
      if previous == Just inputsHash
        then verbose ("Reuse configure: " <> directory)
        else do
          (executable, arguments, environment) <- configureCommand (compileTarget config) (compileOptimization config) script
          exists <- doesDirectoryExist directory
          when exists (removeDirectoryRecursive directory)
          createDirectoryIfMissing True directory
          verbose ("Configure: " <> unwords (executable : arguments))
          runToolIn directory environment executable arguments
            `finally` moveConfigureLogs verbose directory (takeFileName directory)
          BS8.writeFile stampPath (BS8.pack inputsHash)
    pure directory
  where
    verbose = compileVerbose config

-- | Move the logs of a configure run out of its directory, to the cache
-- directory of aihc. Autoconf writes the load average, the host name, the
-- date and absolute paths into @config.log@ and @config.status@. The
-- configure directory of a store package is a part of the store, and two
-- builds of one plan must give the same store. Nothing reads the logs
-- again, so they go where a user can read them after a failure.
--
-- The cache directory can be absent or read-only, for example in a build
-- sandbox. Then the logs are deleted: a log is not a reason for an install
-- to fail.
moveConfigureLogs :: (String -> IO ()) -> FilePath -> FilePath -> IO ()
moveConfigureLogs verbose directory name =
  forM_ ["config.log", "config.status"] $ \logName -> do
    let source = directory </> logName
    exists <- doesFileExist source
    when exists $ do
      copied <- try $ do
        logRoot <- getXdgDirectory XdgCache ("aihc" </> "logs" </> "configure" </> name)
        createDirectoryIfMissing True logRoot
        copyFile source (logRoot </> logName)
        pure (logRoot </> logName)
      removeFile source
      case copied of
        Right destination -> verbose ("Configure log: " <> destination)
        Left (failure :: IOException) -> verbose ("Configure log not kept: " <> source <> ": " <> show failure)

-- | Return the sources and C inputs of a package with the outputs of its
-- configure script in their include paths.
--
-- Every include directory of the package gets a counterpart under the
-- configure directory that is searched first, which is how the generated
-- headers reach both the CPP pass over the Haskell sources and the C
-- compiles. A @<package>.buildinfo@ the script writes is merged the way
-- Cabal merges it.
configurePackage :: FilePath -> Text -> PackageInputs -> Maybe FilePath -> IO ([HackageCabal.FileInfo], HackageCabal.CCompileInfo)
configurePackage root packageName inputs configured = do
  files <- inputSources inputs
  case configured of
    Nothing -> pure (files, cInfo)
    Just buildDirectory -> do
      let packageIncludeDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files <> HackageCabal.cCompileIncludeDirs cInfo)
          -- An include directory outside the package has no generated
          -- counterpart.
          counterparts =
            [ buildDirectory </> relative
            | directory <- packageIncludeDirs,
              let relative = makeRelative root directory,
              isRelative relative
            ]
      generatedDirs <- filterM doesDirectoryExist counterparts
      hooked <- readHookedBuildInfo buildDirectory packageName
      (files', cInfo') <-
        either (ioError . userError) pure $
          HackageCabal.applyHookedBuildInfo
            (Cabal.cabalVersion (inputDescription inputs))
            buildDirectory
            hooked
            (map (HackageCabal.prependIncludeDirs generatedDirs) files)
            cInfo {HackageCabal.cCompileIncludeDirs = nub (generatedDirs <> HackageCabal.cCompileIncludeDirs cInfo)}
      let searchDirs = nub (concatMap HackageCabal.fileInfoIncludeDirs files' <> HackageCabal.cCompileIncludeDirs cInfo')
      forM_ (inputAutogenIncludes inputs) $ \header -> do
        found <- filterM (\directory -> doesFileExist (directory </> header)) searchDirs
        when (null found) $
          ioError
            ( userError
                ( "The configure script of "
                    <> T.unpack packageName
                    <> " did not write the autogen-includes header "
                    <> header
                    <> " under "
                    <> buildDirectory
                )
            )
      pure (files', cInfo')
  where
    cInfo = inputCCompileInfo inputs

-- | The command that runs a configure script for a target: the shell, since
-- an unpacked release does not keep the executable bit; the script and its
-- arguments; and an environment naming the C compiler of the target.
--
-- @CC@ and @CFLAGS@ are what the C sources of the package are later compiled
-- with, so a feature test and the code that acts on its answer see the same
-- compiler, target and sysroot.
--
-- Autoconf and aihc use the word host for opposite machines. Autoconf's
-- build machine is where the compiler runs, which aihc calls the host; its
-- host machine is where the compiled code runs, which aihc calls the target.
-- So the aihc target is passed as @--host@, and only when it is not the aihc
-- host: that tells the script it cannot run the programs it compiles. When
-- the two coincide nothing is passed, as Cabal passes nothing: the build
-- machine is guessed by the script, and a named host that differs from that
-- guess, even only by a version suffix, counts as cross-compiling too.
configureCommand :: NativeTarget -> OptimizationLevel -> FilePath -> IO (FilePath, [String], [(String, String)])
configureCommand target level script = do
  (compiler, cflagList) <- targetCCompiler target level
  inherited <- getEnvironment
  linkOverrides <- configureLinkOverrides target
  let cflags = unwords cflagList
      crossArguments = ["--host=" <> name | Just target /= hostNativeTarget, Just name <- [autoconfHostName target]]
      -- Autoconf runs the preprocessor as @$CC -E $CPPFLAGS@ and never
      -- gives it @CFLAGS@. A check that preprocesses a header, such as one
      -- for a macro that fcntl.h defines, would then read the headers of
      -- the host and not those of the target.
      preprocessorOverrides = [("CPPFLAGS", cflags) | not (null crossArguments)]
      overrides = [("CC", compiler), ("CFLAGS", cflags)] <> preprocessorOverrides <> linkOverrides
      environment = overrides <> [entry | entry@(name, _) <- inherited, name `notElem` map fst overrides]
  pure ("sh", script : crossArguments, environment)

-- | What a configure script needs to link its test programs. The wasm
-- linker finds no startup files or runtime library on its own, and aihc
-- links its own entry, so a test program links against the libc archive of
-- the sysroot alone and without an entry point.
--
-- With no entry point the linker has no root to keep, so it discards
-- @main@ before it looks for undefined symbols, and a test for a function
-- that the libc lacks would pass. Exporting @main@ keeps it, so the test
-- fails as it should.
configureLinkOverrides :: NativeTarget -> IO [(String, String)]
configureLinkOverrides target =
  case target of
    Wasm32Wasip3 -> do
      sysroot <- wasmSysroot
      runtime <- coreProviderSourcePath aihcRtsProvider
      -- The libc finds its stack pointer and its thread-local storage through
      -- functions that a link of the runtime gets from the runtime. A test
      -- program gets them from the same source, which the compiler builds as
      -- one more input. The libc keeps thread-local storage in a segment, and
      -- the linker wants the atomics feature for that.
      pure
        [ ("LDFLAGS", "-nostartfiles -nodefaultlibs -Wl,--no-entry -Wl,--export=main -Wl,--extra-features=atomics"),
          ("LIBS", unwords ((runtime </> "wasm" </> "aihc_wasip3_libc.c") : wasmSysrootArchives sysroot))
        ]
    _ -> pure []

-- | The C compiler of a target and the flags handwritten C is compiled
-- with: the target arguments, the level, and the sysroot includes. A tool
-- that compiles C on the package's behalf, such as a configure script or
-- hsc2hs, gets these so that what it learns about the target holds for the
-- code that is later compiled for it.
targetCCompiler :: NativeTarget -> OptimizationLevel -> IO (FilePath, [String])
targetCCompiler target level = do
  (compiler, targetArguments) <- backendCompiler target
  sysrootIncludes <- wasmSysrootIncludeArguments target
  pure (compiler, targetArguments <> handwrittenCArguments level <> sysrootIncludes)

-- | Turn the sources a preprocessor owns into Haskell modules, and return
-- the source list with those files pointing at the generated modules.
--
-- The generated files live under @<storePath>/preprocess@, mirroring the
-- package layout. That directory is per target, as it must be: hsc2hs
-- answers with the sizes and constants of the target, so the same @.hsc@
-- file yields a different module per target. The package's own tree is
-- shared across targets and stays untouched.
--
-- Each output carries a stamp of everything it was made from, and an
-- unchanged stamp skips the tool. The configure hash is part of it because
-- a @.hsc@ file includes the headers configure wrote, and the macro header
-- is part of it because a @.hsc@ file branches on the versions it reports.
--
-- Beside each output goes that file's @cabal_macros.h@: the preprocessor
-- resolves the file's @#if@ lines with a C compiler, which knows nothing of
-- the macros aihc's own CPP pass prepends to a Haskell source. The header is
-- per file because @cpp-options@ and @build-depends@ are per component.
--
-- Most files are independent. Thus this function preprocesses them in
-- parallel, with a maximum of one tool for each capability. Each tool runs
-- the C compiler, and a package such as @unix@ has dozens of @.hsc@ files.
--
-- A @.chs@ file can import a different @.chs@ file of the package with an
-- @{\# import \#}@ hook. c2hs then reads the @.chi@ file that it wrote for
-- the imported module. Thus an import waits until c2hs has processed the
-- imported module, as in Cabal. The @.chi@ files are part of the stamp.
preprocessPackage :: ModuleCompileConfig -> DependencyVersions -> FilePath -> FilePath -> [FilePath] -> Maybe FilePath -> [FilePath] -> String -> HackageCabal.CCompileInfo -> [HackageCabal.FileInfo] -> IO [HackageCabal.FileInfo]
preprocessPackage config versions root storePath siblings configureScript toolDirectories headerHash cInfo files = do
  capabilities <- getNumCapabilities
  limit <- newQSem (max 1 capabilities)
  imports <- forM files $ \file ->
    case HackageCabal.fileInfoPreprocessor file of
      Just C2hs -> mapMaybe c2hsImportTarget . c2hsImports . TE.decodeUtf8With lenientDecode <$> BS.readFile (HackageCabal.fileInfoPath file)
      _ -> pure []
  case [members | CyclicSCC members <- stronglyConnComp [(index, index, map fst targets) | (index, targets) <- zip [0 :: Int ..] imports]] of
    members : _ -> ioError (userError ("The .chs files import each other in a cycle: " <> intercalate ", " [HackageCabal.fileInfoPath (files !! index) | index <- members]))
    [] -> pure ()
  finished <- Map.fromList <$> forM (zip [0 :: Int ..] files) (\(index, _) -> (,) index <$> newEmptyMVar)
  let finish index = putMVar (finished Map.! index) ()
      -- A thread for each file costs more than the test of a file that has
      -- no preprocessor.
      overFiles
        | any (isJust . HackageCabal.fileInfoPreprocessor) files = mapConcurrently
        | otherwise = parallelMapIO
  results <-
    overFiles
      ( \(index, file, targets) -> do
          -- The wait is before the semaphore, so that a file that waits does
          -- not keep a tool slot from the files it waits for.
          forM_ targets $ \(target, _) -> readMVar (finished Map.! target)
          result <- bracket_ (waitQSem limit) (signalQSem limit) (preprocessFile index file (map snd targets) [stemAt target <.> "chi" | (target, _) <- targets])
          finish index
          pure result
      )
      (zip3 [0 :: Int ..] files imports)
  runHscBatch config limit (storePath </> "preprocess") (mapMaybe snd results)
  pure (map fst results)
  where
    verbose = compileVerbose config
    placeholders = buildPlaceholders config root storePath siblings

    stemFor file = storePath </> "preprocess" </> dropExtension (makeRelative root (HackageCabal.fileInfoPath file))
    stemAt index = stemFor (files !! index)

    -- The @.chs@ file of the package that is the module, and the root of
    -- the generated tree that the @.chi@ file of the module is in. c2hs
    -- finds the file at the path of the module under that root.
    c2hsImportTarget importedModule =
      listToMaybe
        [ (index, take (length stem - length modulePath - 1) stem)
        | (index, file) <- zip [0 :: Int ..] files,
          HackageCabal.fileInfoPreprocessor file == Just C2hs,
          let stem = stemFor file,
          (pathSeparator : modulePath) `isSuffixOf` stem
        ]
      where
        modulePath = map (\c -> if c == '.' then pathSeparator else c) importedModule

    preprocessFile index file importRoots chiPaths =
      case HackageCabal.fileInfoPreprocessor file of
        Nothing -> filterFile file
        Just preprocessor -> do
          let input = HackageCabal.fileInfoPath file
              stem = stemFor file
              output = stem <.> "hs"
              macrosPath = stem <.> "macros.h"
              stampPath = output <.> "hash"
              macros = cabalMacrosHeader (HackageCabal.fileInfoCppOptions file) versions (HackageCabal.fileInfoDependencies file) (HackageCabal.fileInfoBuildTools file)
          -- The tool runs in the package root and reads the input by its
          -- relative path, so the LINE pragmas of the module name the
          -- input relative to the root, as the spans of the package do.
          let relativeInput = makeRelative root input
              toolFile
                | isRelative relativeInput = file {HackageCabal.fileInfoPath = relativeInput}
                | otherwise = file
          (executable, arguments) <- preprocessorCommand config preprocessor cInfo toolFile output macrosPath importRoots
          toolIdentity <- preprocessorIdentity executable
          inputBytes <- BS.readFile input
          chiBytes <- mapM BS.readFile chiPaths
          configureHash <- maybe (pure "") (configureInputsHash config) configureScript
          environmentIdentity <- buildEnvironmentIdentity (compileTarget config)
          let inputsHash =
                stableHash $
                  [ TE.encodeUtf8 packageArtifactFormatVersion,
                    inputBytes,
                    TE.encodeUtf8 macros,
                    BS8.pack toolIdentity,
                    BS8.pack (show (map (placeholderPaths placeholders) arguments)),
                    BS8.pack configureHash,
                    BS8.pack headerHash,
                    BS8.pack environmentIdentity
                  ]
                    <> chiBytes
          previous <- readStampText stampPath
          exists <- doesFileExist output
          job <-
            if exists && previous == Just inputsHash
              then Nothing <$ verbose ("Reuse preprocessed: " <> output)
              else do
                createDirectoryIfMissing True (takeDirectory output)
                TIO.writeFile macrosPath macros
                -- The tool keeps its scratch files next to the output, and
                -- an @#include "..."@ in the source resolves against the
                -- source's own directory through the -I passed above.
                environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
                let job =
                      HscJob
                        { hscJobIndex = index,
                          hscJobDirectory = if isRelative relativeInput then root else takeDirectory output,
                          hscJobEnvironment = environment,
                          hscJobExecutable = executable,
                          hscJobArguments = arguments,
                          hscJobOutput = output,
                          hscJobStamp = (stampPath, inputsHash)
                        }
                if preprocessor == Hsc2hs && targetRunsOnHost (compileTarget config) && not (hscDefinesC inputBytes)
                  then do
                    prepared <- prepareHscJob verbose job
                    pure (if prepared then Just job else Nothing)
                  else Nothing <$ runPreprocessJob verbose job
          pure (file {HackageCabal.fileInfoPath = output, HackageCabal.fileInfoPreprocessor = Nothing}, job)

    -- A Haskell module can name a source filter in its options. The
    -- filter runs each time: its output can depend on more than the
    -- module. For example, hspec-discover reads the directory of the
    -- module. GHC gives the filter the output of CPP. Here the filter gets
    -- the module as it is, which is the same for a module without CPP.
    filterFile file
      | takeExtension input == ".lhs",
        Just requested <- HackageCabal.fileInfoLiterateFilter file =
          unlitFile file requested
      | takeExtension input /= ".hs" = pure (file, Nothing)
      | otherwise = do
          bytes <- BS.readFile input
          -- Most modules do not have the option, and the test is fast.
          if not (BS8.pack "-pgmF" `BS.isInfixOf` bytes)
            then pure (file, Nothing)
            else case sourceFilter (TE.decodeUtf8With lenientDecode bytes) of
              Nothing -> pure (file, Nothing)
              Just requested -> do
                let output = stemFor file <.> "hs"
                    relativeInput = makeRelative root input
                    directory = if isRelative relativeInput then root else takeDirectory input
                executable <- sourceFilterExecutable toolDirectories (sourceFilterProgram requested)
                environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
                createDirectoryIfMissing True (takeDirectory output)
                let arguments = [relativeInput, relativeInput, output] <> sourceFilterOptions requested
                verbose ("Filter: " <> unwords (executable : arguments))
                runToolIn directory environment executable arguments
                pure (file {HackageCabal.fileInfoPath = output}, Nothing)
      where
        input = HackageCabal.fileInfoPath file

    -- A component can name its own unlit program with @-pgmL@. GHC gives
    -- the program the values of @-optL@, then @-h@, the name of the file
    -- for its line directives, the input, and the output. The output is a
    -- plain Haskell source. As with a source filter, the program runs each
    -- time.
    unlitFile file requested = do
      let input = HackageCabal.fileInfoPath file
          output = stemFor file <.> "hs"
          relativeInput = makeRelative root input
          directory = if isRelative relativeInput then root else takeDirectory input
      executable <- sourceFilterExecutable toolDirectories (sourceFilterProgram requested)
      environment <- withSearchPath toolDirectories <$> preprocessorEnvironment
      createDirectoryIfMissing True (takeDirectory output)
      let arguments = sourceFilterOptions requested <> ["-h", HackageCabal.fileInfoName file, relativeInput, output]
      verbose ("Unlit: " <> unwords (executable : arguments))
      runToolIn directory environment executable arguments
      pure (file {HackageCabal.fileInfoPath = output}, Nothing)

-- | The path of the program of a source filter. A name without a directory
-- is first looked for in the directories of the build tools, then on the
-- search path. Cabal puts the build tools on the search path of GHC in the
-- same manner.
sourceFilterExecutable :: [FilePath] -> String -> IO FilePath
sourceFilterExecutable toolDirectories program
  | hasDirectory program = pure program
  | otherwise = do
      inTools <- findExecutablesInDirectories toolDirectories program
      found <- maybe (findExecutable program) (pure . Just) (listToMaybe inTools)
      maybe
        (ioError (userError ("A module needs the source filter " <> program <> ", which is not a build tool of the package and is not on the PATH.")))
        pure
        found
  where
    hasDirectory = any isPathSeparator

-- | One run of a preprocessor over one file: where it runs, the command,
-- the output, and the stamp that a finished run writes.
data HscJob = HscJob
  { hscJobIndex :: !Int,
    hscJobDirectory :: !FilePath,
    hscJobEnvironment :: ![(String, String)],
    hscJobExecutable :: !FilePath,
    hscJobArguments :: ![String],
    hscJobOutput :: !FilePath,
    hscJobStamp :: !(FilePath, String)
  }

-- | Run the preprocessor of a job as Cabal runs it, and write the stamp.
runPreprocessJob :: (String -> IO ()) -> HscJob -> IO ()
runPreprocessJob verbose job = do
  verbose ("Preprocess: " <> unwords (hscJobExecutable job : hscJobArguments job))
  runToolIn (hscJobDirectory job) (hscJobEnvironment job) (hscJobExecutable job) (hscJobArguments job)
  uncurry BS8.writeFile (fmap BS8.pack (hscJobStamp job))

-- | Whether a @.hsc@ file can define C code with the @#def@ directive.
-- Then hsc2hs writes a C header and a C source beside the module, and only
-- a normal run of hsc2hs writes them. The C directive @#define@ is not a
-- @#def@ directive.
hscDefinesC :: BS.ByteString -> Bool
hscDefinesC = go
  where
    go bytes =
      case BS8.elemIndex '#' bytes of
        Nothing -> False
        Just at ->
          let rest = BS8.drop (at + 1) bytes
              body = BS8.dropWhile (`elem` [' ', '\t']) (BS8.dropWhile (== '{') rest)
           in isDef body || go rest
    isDef body = BS8.pack "def" `BS8.isPrefixOf` body && BS8.indexMaybe body 3 `elem` map Just [' ', '\t']

-- | The C compiler and its arguments that hsc2hs gives to the compile of
-- the program of a file: the @--cc@ value, the @--cflag@ values, and the
-- include directories.
hscCompileCommand :: HscJob -> Maybe (FilePath, [String])
hscCompileCommand job = do
  compiler <- listToMaybe (mapMaybe (stripPrefix "--cc=") arguments)
  pure (compiler, mapMaybe (stripPrefix "--cflag=") arguments <> filter ("-I" `isPrefixOf`) arguments)
  where
    arguments = hscJobArguments job

-- | The C program that hsc2hs writes for a file, and its object.
hscMakeSource, hscMakeObject :: HscJob -> FilePath
hscMakeSource job = dropExtension (hscJobOutput job) <> "_hsc_make.c"
hscMakeObject job = dropExtension (hscJobOutput job) <> "_hsc_make.o"

-- | Make the program of a @.hsc@ file ready for 'runHscBatch', and give
-- 'True'. hsc2hs writes the C program of the file and stops, and the C
-- compiler compiles it with its own name for @main@. If a step fails,
-- hsc2hs runs as usual and this gives 'False'.
--
-- hsc2hs compiles a helper source, links one program, and runs it for
-- each file. For @unix@, these steps take more than half of the 0.2 s of
-- each of its 48 files. The batch does them one time for all the files.
prepareHscJob :: (String -> IO ()) -> HscJob -> IO Bool
prepareHscJob verbose job =
  case hscCompileCommand job of
    Nothing -> False <$ runPreprocessJob verbose job
    Just (compiler, flags) -> do
      verbose ("Preprocess: " <> unwords (hscJobExecutable job : "--no-compile" : hscJobArguments job))
      prepared <-
        try $ do
          runToolIn (hscJobDirectory job) (hscJobEnvironment job) (hscJobExecutable job) ("--no-compile" : hscJobArguments job)
          runToolIn (hscJobDirectory job) (hscJobEnvironment job) compiler (["-c", hscMakeSource job, "-o", hscMakeObject job, "-Dmain=" <> hscMainName job] <> flags)
      case prepared of
        Right () -> pure True
        Left (failure :: IOException) -> do
          verbose ("Preprocess without a batch, because the program did not compile: " <> show failure)
          removeHscJobFiles job
          False <$ runPreprocessJob verbose job

hscMainName :: HscJob -> String
hscMainName job = "aihc_hsc_main_" <> show (hscJobIndex job)

removeHscJobFiles :: HscJob -> IO ()
removeHscJobFiles job = mapM_ removeFileIfPresent [hscMakeSource job, hscMakeObject job]

-- | Link the programs that 'prepareHscJob' compiled into one program, and
-- run it one time. The program calls the @main@ of each file with the
-- standard output in the output of that file. Then the stamps are written.
-- If a step fails, hsc2hs runs as usual for each file, so that its errors
-- are the errors of hsc2hs.
--
-- The helper source is the one that hsc2hs writes for each file. Its first
-- line includes the template header of hsc2hs, and the program of each
-- file starts with the same line.
runHscBatch :: ModuleCompileConfig -> QSem -> FilePath -> [HscJob] -> IO ()
runHscBatch _ _ _ [] = pure ()
runHscBatch config limit directory jobs@(first : _) = do
  let batch = directory </> ".hsc2hs-batch"
      utilsSource = batch </> "hsc_utils.c"
      driverSource = batch </> "hsc_driver.c"
      program = batch </> "hsc_driver"
  linked <-
    try $ do
      (compiler, flags) <- maybe (ioError (userError "hsc2hs has no C compiler")) pure (hscCompileCommand first)
      template <- takeWhile (/= '\n') . T.unpack . TE.decodeUtf8With lenientDecode <$> BS.readFile (hscMakeSource first)
      unless ("#include " `isPrefixOf` template) (ioError (userError "the hsc2hs program does not include its template"))
      createDirectoryIfMissing True batch
      writeFile utilsSource (unlines (template : hscUtilsBody))
      writeFile driverSource (hscDriverSource (map hscMainName jobs))
      let run = runToolIn (hscJobDirectory first) (hscJobEnvironment first)
      verbose ("Preprocess " <> show (length jobs) <> " hsc2hs programs in one program")
      run compiler (["-c", utilsSource, "-o", batch </> "hsc_utils.o"] <> flags)
      run compiler (["-c", driverSource, "-o", batch </> "hsc_driver.o"] <> flags)
      run compiler (["-o", program, batch </> "hsc_driver.o", batch </> "hsc_utils.o"] <> map hscMakeObject jobs)
      run program (map hscJobOutput jobs)
  mapM_ removeHscJobFiles jobs
  exists <- doesDirectoryExist batch
  when exists (removeDirectoryRecursive batch)
  case linked of
    Right () -> forM_ jobs $ \job -> uncurry BS8.writeFile (fmap BS8.pack (hscJobStamp job))
    Left (failure :: IOException) -> do
      verbose ("Preprocess each file, because the program of all files failed: " <> show failure)
      void (mapConcurrently (bracket_ (waitQSem limit) (signalQSem limit) . runPreprocessJob verbose) jobs)
  where
    verbose = compileVerbose config

-- | The definitions of the helper source that hsc2hs 0.68 writes for its
-- program. The template header declares them.
hscUtilsBody :: [String]
hscUtilsBody =
  [ "#include <stddef.h>",
    "#include <string.h>",
    "#include <stdio.h>",
    "#include <stdarg.h>",
    "#include <ctype.h>",
    "int hsc_printf(const char *format, ...) {",
    "    int r;",
    "    va_list argp;",
    "    va_start(argp, format);",
    "    r = vprintf(format, argp);",
    "    va_end(argp);",
    "    return r;",
    "}",
    "int hsc_toupper(int c) { return toupper(c); }",
    "int hsc_tolower(int c) { return tolower(c); }",
    "int hsc_putchar(int c) { return putchar(c); }",
    "int hsc_fputs(const char *s, void *stream) { return fputs(s, (FILE *)stream); }",
    "void *hsc_stdout(void) { return (void *)stdout; }"
  ]

-- | The @main@ of the program of all files. Argument @i@ is the output of
-- the program of file @i@.
hscDriverSource :: [String] -> String
hscDriverSource mains =
  unlines $
    ["#include <stdio.h>"]
      <> ["int " <> name <> "(void);" | name <- mains]
      <> ["int main(int argc, char **argv) {", "  if (argc != " <> show (length mains + 1) <> ") return 2;"]
      <> [ "  if (!freopen(argv[" <> show index <> "], \"w\", stdout) || " <> name <> "() != 0 || fflush(stdout) != 0) return 1;"
         | (index, name) <- zip [1 :: Int ..] mains
         ]
      <> ["  return 0;", "}"]

-- | The executable and arguments that run a preprocessor over one file,
-- given the path of that file's @cabal_macros.h@ and, for c2hs, the roots
-- of the generated trees that hold the @.chi@ files of its imports.
preprocessorCommand :: ModuleCompileConfig -> Preprocessor -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> [FilePath] -> IO (FilePath, [String])
preprocessorCommand config preprocessor cInfo file output macrosPath importRoots = do
  executable <- preprocessorExecutable config preprocessor
  arguments <-
    case preprocessor of
      C2hs -> c2hsArguments config cInfo file output macrosPath importRoots
      Hsc2hs -> hsc2hsArguments config cInfo file output macrosPath
      Alex -> pure (alexArguments file output)
      Happy -> pure (happyArguments file output)
  pure (executable, arguments)

-- | The arguments Cabal gives alex for GHC: @-g@ selects GHC extensions
-- and unboxed tables. aihc claims to be GHC, so a package gets the same
-- lexer that it gets under GHC.
alexArguments :: HackageCabal.FileInfo -> FilePath -> [String]
alexArguments file output = ["-g", "-o", output, HackageCabal.fileInfoPath file]

-- | The arguments Cabal gives happy for GHC: @-agc@ selects array tables,
-- GHC extensions, and coercions. aihc claims to be GHC, so a package gets
-- the same parser that it gets under GHC.
happyArguments :: HackageCabal.FileInfo -> FilePath -> [String]
happyArguments file output = ["-agc", "-o", output, HackageCabal.fileInfoPath file]

-- | The arguments Cabal would give hsc2hs.
--
-- When the code of the target runs on the host, hsc2hs runs in its native
-- mode, as Cabal runs it: it compiles one program for the file, runs that
-- program, and the program writes the module. This is fast, and the
-- program sees every @#include@ of the file before any condition, as GHC
-- sees them. For example, the export list of a @unix@ module tests
-- @B7200@ before the module includes @termios.h@.
--
-- For any other target, hsc2hs runs in cross-compilation mode. In that
-- mode hsc2hs finds every constant by compiling test programs with the C
-- compiler of the target and never runs one. It compiles one test program
-- for each condition and for each constant, and it tests a condition with
-- only the text above it. Thus a file the size of
-- @System.Posix.Terminal.Common@ costs about 275 compiler runs.
--
-- Cross-compilation mode is paired with @--via-asm@, which reads the
-- constants back out of the assembly of a single compilation per file.
-- Without it hsc2hs binary-searches for each constant separately, which
-- costs dozens of C compiler runs per constant: a package the size of
-- @unix@ spends minutes there instead of seconds.
--
-- The C compiler is the target's, with the flags handwritten C is compiled
-- with, plus the package's @cc-options@ and @cpp-options@ and its include
-- directories, which by now include the ones configure wrote. The template
-- hsc2hs wraps the file in includes @HsFFI.h@, so the runtime's include
-- directory is searched too. The @*_HOST_OS@ and @*_HOST_ARCH@ macros are
-- defined the way Cabal defines them, and the @cabal_macros.h@ of the file
-- is force-included the way Cabal includes it, since a @.hsc@ file resolves
-- its own @#if@ lines through the C compiler rather than through aihc's CPP
-- pass: without the header a @MIN_VERSION_*@ guard is not merely wrong but
-- a C error, an undefined function-like macro.
hsc2hsArguments :: ModuleCompileConfig -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> IO [String]
hsc2hsArguments config cInfo file output macrosPath = do
  let target = compileTarget config
      input = HackageCabal.fileInfoPath file
  (compiler, cflags) <- targetCCompiler target (compileOptimization config)
  let includeDirs = nub (takeDirectory input : HackageCabal.fileInfoIncludeDirs file <> HackageCabal.cCompileIncludeDirs cInfo <> [compileHeaderDirectory config])
      options = HackageCabal.cCompileCcOptions cInfo <> HackageCabal.fileInfoCppOptions file
  pure
    ( [flag | not (targetRunsOnHost target), flag <- "--cross-compile" : ["--via-asm" | targetHasAsmConstants target]]
        <> ["--cc=" <> compiler, "--ld=" <> compiler]
        <> map ("--cflag=" <>) (cflags <> options <> hostPlatformMacros target <> ["-include", macrosPath])
        <> map ("-I" <>) includeDirs
        <> ["-o", output, input]
    )

-- | The arguments Cabal would give c2hs.
--
-- c2hs reads the C headers of the file through the C preprocessor. The
-- preprocessor is the C compiler of the target with @-E@, and it gets the
-- same flags, include directories, platform macros and @cabal_macros.h@
-- that hsc2hs gets. c2hs writes the module, its @.chi@ file and its
-- @.chs.h@ header beside the output. It finds the @.chi@ file of an
-- imported module under one of the import roots. The header of the
-- @x-c2hs-header@ field comes before the file, as Gtk2Hs gives it.
--
-- c2hs computes the sizes and the alignments of C types for the machine
-- that it runs on. Cabal has the same limit.
c2hsArguments :: ModuleCompileConfig -> HackageCabal.CCompileInfo -> HackageCabal.FileInfo -> FilePath -> FilePath -> [FilePath] -> IO [String]
c2hsArguments config cInfo file output macrosPath importRoots = do
  let target = compileTarget config
      input = HackageCabal.fileInfoPath file
  (compiler, cflags) <- targetCCompiler target (compileOptimization config)
  let includeDirs = nub (takeDirectory input : HackageCabal.fileInfoIncludeDirs file <> HackageCabal.cCompileIncludeDirs cInfo <> [compileHeaderDirectory config])
      options = HackageCabal.cCompileCcOptions cInfo <> HackageCabal.fileInfoCppOptions file
  pure
    ( ["--cpp=" <> compiler, "--cppopts=-E"]
        <> map ("--cppopts=" <>) (cflags <> c2hsDialectArguments target <> options <> hostPlatformMacros target <> ["-include", macrosPath] <> map ("-I" <>) includeDirs)
        <> map ("--include=" <>) (nub importRoots)
        <> ["--output-dir=" <> takeDirectory output, "--output=" <> takeFileName output]
        <> maybeToList (HackageCabal.fileInfoC2hsHeader file)
        <> [input]
    )

-- | The C preprocessor arguments that make the glibc headers give the GNU C
-- dialect that c2hs parses. c2hs parses C as a GCC newer than version 7,
-- where @_Float32@ and @_Float128@ are keywords. Clang tells the headers that
-- it is GCC 4.2, and glibc also examines the Clang version. Thus glibc
-- declares @typedef float _Float32;@ and @typedef __float128 _Float128;@,
-- and c2hs stops with a syntax error. These arguments remove the Clang
-- version and give a GCC version, as a GCC preprocessor does. @__clang__@
-- stays: with it, glibc only selects declarations that c2hs can parse.
c2hsDialectArguments :: NativeTarget -> [String]
c2hsDialectArguments target
  | fst (cabalPlatformForTarget target) == HackagePackage.Linux = ["-U__clang_major__", "-U__clang_minor__", "-fgnuc-version=13"]
  | otherwise = []

-- | Whether hsc2hs can read the constants of a target out of its assembly.
-- Its parser reads the assembly of a native target. The assembly of
-- WebAssembly has custom sections that are strings in directives the parser
-- cannot combine, so hsc2hs finds each constant by compiling test programs.
targetHasAsmConstants :: NativeTarget -> Bool
targetHasAsmConstants target = target /= Wasm32Wasip3

-- | Whether the code of a target runs on the machine that aihc runs on. The
-- LLVM target is always that machine.
targetRunsOnHost :: NativeTarget -> Bool
targetRunsOnHost target = target == Llvm || Just target == hostNativeTarget

-- | Where a preprocessor's executable is: the environment variable named
-- for it, or else the search path. hsc2hs comes from the locator of the
-- build. See "Aihc.Cli.BuiltinTool".
preprocessorExecutable :: ModuleCompileConfig -> Preprocessor -> IO FilePath
preprocessorExecutable config Hsc2hs = compileHsc2hs config (progressReport (compileProgress config) . ProgressLog)
preprocessorExecutable _ preprocessor = do
  let name = preprocessorToolName preprocessor
      variable = preprocessorEnvironmentVariable preprocessor
  override <- lookupEnv variable
  case override of
    Just path | not (null path) -> pure path
    _ -> do
      found <- findExecutable name
      case found of
        Just path -> pure path
        Nothing ->
          ioError
            ( userError
                ( "The package has a source that needs "
                    <> name
                    <> ", which is not on the PATH. Install it, or name it with "
                    <> variable
                    <> "."
                )
            )

-- | What identifies a preprocessor for the stamps of its outputs: what it
-- says its version is. The place of the tool is not a part: the same tool
-- in a different directory gives the same outputs, and the store must not
-- depend on where the toolchain is.
preprocessorIdentity :: FilePath -> IO String
preprocessorIdentity executable = do
  environment <- preprocessorEnvironment
  version <- readCreateProcess (proc executable ["--version"]) {env = Just environment} ""
  pure (stableHash [BS8.pack version])

-- | The directories of a package build that the arguments of a tool can
-- name, each with the name a hash uses for it. A hash of the arguments
-- then does not depend on where the source, the build directory, or the
-- store is.
--
-- The siblings are the directories that hold the other packages of the
-- build. For a store package, they are the store root and the staging
-- directory of the install, so that a dependency gets the same name in the
-- store and in the staging directory.
buildPlaceholders :: ModuleCompileConfig -> FilePath -> FilePath -> [FilePath] -> [(FilePath, String)]
buildPlaceholders config root storePath siblings =
  sortOn
    (Down . length . fst)
    ( [(storePath, "$build")]
        <> [(directory, "$siblings") | directory <- siblings]
        <> [ (root, "$source"),
             (compileHeaderDirectory config, "$headers"),
             (takeDirectory (compileHeaderDirectory config), "$store")
           ]
    )

-- | An argument with each directory of the placeholders replaced by its
-- name. The longest directory is replaced first, so that a directory inside
-- a different one gets its own name.
placeholderPaths :: [(FilePath, String)] -> String -> String
placeholderPaths placeholders argument = T.unpack (foldl replace (T.pack argument) placeholders)
  where
    replace text (directory, name)
      | null directory = text
      | otherwise =
          let directory' = T.pack (dropTrailingPathSeparator directory)
              replaced = T.replace (directory' <> "/") (T.pack name <> "/") text
           in if directory' `T.isSuffixOf` replaced
                then T.dropEnd (T.length directory') replaced <> T.pack name
                else replaced

-- | The environment a preprocessor runs in: that of aihc, without the RTS
-- options meant for aihc itself. hsc2hs is a GHC program too, and one that
-- is not built with @-threaded@, so a @GHCRTS=-N@ that aihc is given would
-- stop it at start-up before it reads its arguments.
preprocessorEnvironment :: IO [(String, String)]
preprocessorEnvironment = filter ((/= "GHCRTS") . fst) <$> getEnvironment

-- | An environment with the directories first on the search path.
withSearchPath :: [FilePath] -> [(String, String)] -> [(String, String)]
withSearchPath [] environment = environment
withSearchPath directories environment =
  ("PATH", intercalate [searchPathSeparator] (directories <> maybe [] pure (lookup "PATH" environment)))
    : filter ((/= "PATH") . fst) environment

-- | The directories of the build tools of a package, after each tool is
-- built. A package calls it only when it builds, so a package that the
-- store has does not build its tools.
buildToolDirectories :: InstallShared -> ModuleCompileConfig -> PackagePlan -> IO [FilePath]
buildToolDirectories shared config plan =
  toolPlanDirectories shared config ("package " <> unPackageName (planName plan)) (planBuildTools plan)

-- | The directories of the build tools in the list, after each tool is
-- built. The text names the component that needs the tools.
toolPlanDirectories :: InstallShared -> ModuleCompileConfig -> String -> [ToolPlan] -> IO [FilePath]
toolPlanDirectories shared config user toolPlans =
  forM toolPlans $ \toolPlan -> do
    let tool = toolPlanTool toolPlan
        name = unPackageName (buildToolPackage tool) <> ":" <> T.unpack (buildToolExecutable tool)
    builder <-
      maybe
        (ioError (userError ("The " <> user <> " needs the build tool " <> name <> ", and this command does not build tools")))
        pure
        (compileBuildTool config)
    executable <-
      sharedBuildTools
        shared
        (buildToolPackage tool, buildToolExecutable tool, planSourcePath (toolPlanRoot toolPlan))
        (builder (sharedLocations shared) toolPlan)
    pure (takeDirectory executable)

-- | The name autoconf gives the machine an aihc target's code runs on, in
-- autoconf's vocabulary the host, for the @--host@ argument of a configure
-- script. The names are the canonical ones config.sub produces, which is not
-- always the Clang triple: Clang says @arm64@ where autoconf says @aarch64@.
autoconfHostName :: NativeTarget -> Maybe String
autoconfHostName target =
  case target of
    AppleArm64 -> Just "aarch64-apple-darwin"
    LinuxAmd64 -> Just "x86_64-unknown-linux-gnu"
    Wasm32Wasip3 -> Just "wasm32-unknown-wasi"
    -- The LLVM target is whatever machine aihc runs on, so it has no name
    -- of its own and is never a cross target.
    Llvm -> Nothing

-- | What the outputs of a configure run depend on: the script, the compiler
-- and arguments it sees, and the target.
configureInputsHash :: ModuleCompileConfig -> FilePath -> IO String
configureInputsHash config script = do
  let target = compileTarget config
  scriptBytes <- BS.readFile script
  environmentIdentity <- buildEnvironmentIdentity target
  (executable, arguments, environment) <- configureCommand target (compileOptimization config) script
  pure
    ( stableHash
        [ TE.encodeUtf8 packageArtifactFormatVersion,
          scriptBytes,
          BS8.pack environmentIdentity,
          -- The script is named by its file name: its directory is where the
          -- package source is, which does not change the outputs.
          BS8.pack (show (executable, map (\argument -> if argument == script then takeFileName script else argument) arguments, map (`lookup` environment) ["CC", "CFLAGS", "CPPFLAGS", "LDFLAGS", "LIBS"]))
        ]
    )

-- | The @<package>.buildinfo@ a configure script wrote, if it wrote one.
readHookedBuildInfo :: FilePath -> Text -> IO HookedBuildInfo
readHookedBuildInfo buildDirectory packageName = do
  let path = buildDirectory </> T.unpack packageName <.> "buildinfo"
  exists <- doesFileExist path
  if not exists
    then pure (HookedBuildInfo Nothing Map.empty)
    else do
      bytes <- BS.readFile path
      case parseValue (parseHookedBuildInfo bytes) of
        Right value -> pure value
        Left errors -> ioError (userError ("Failed to parse " <> path <> ": " <> show errors))

-- | What the C compiler is given for the headers of the wasm sysroot.
--
-- The sysroot has @dlfcn.h@, with @RTLD_NEXT@ and @RTLD_DEFAULT@ in it, so
-- @HAVE_DLFCN_H@ is true here. A package that includes the header only when
-- that macro is set cannot rely on its own configure script to set it:
-- @unix@ never checks for the header, and on other platforms another header
-- includes @dlfcn.h@ for it.
--
-- WASI has no true @mmap@, and the @sys/mman.h@ of the sysroot stops with an
-- error unless @_WASI_EMULATED_MMAN@ is defined. Some packages include it
-- only for its constants, such as @memory@. When the sysroot has the archive
-- of the emulation, the C compiler gets the macro and a link gets the
-- archive. The code of a splice has no files to map, so the emulation is
-- sufficient.
--
-- The compiler of the WASI target defines no operating system macro other
-- than @__wasi__@. It does not define @__unix__@. Some packages identify a
-- POSIX system before they include a libc header, and stop with an error
-- for an unknown system. An example is @foundation_system.h@ of
-- @basement@, which tests @_POSIX_VERSION@ last. The libc is POSIX, and its
-- @unistd.h@ defines @_POSIX_VERSION@ as @200809L@. Thus the C compiler gets
-- the same definition before any header. The definition in @unistd.h@ is
-- identical, so it is not a redefinition error.
wasmSysrootIncludeArguments :: NativeTarget -> IO [String]
wasmSysrootIncludeArguments target =
  case target of
    Wasm32Wasip3 -> do
      sysroot <- wasmSysroot
      pure (["-isystem" <> wasmSysrootInclude sysroot, "-DHAVE_DLFCN_H=1", "-D_POSIX_VERSION=200809L"] <> ["-D_WASI_EMULATED_MMAN" | isJust (wasmSysrootEmulatedMman sysroot)])
    _ -> pure []

cObjectFileName :: FilePath -> FilePath
cObjectFileName source =
  map replaceSeparator (dropExtension source) <.> "o"
  where
    replaceSeparator character =
      if character == '/' || character == '\\'
        then '_'
        else character

-- | Archive the objects of a package. A link-time optimized build of the
-- LLVM target writes the archive without a symbol table: its members are
-- bitcode, which an archive tool of another LLVM cannot read, and the link
-- takes the members as objects rather than through the archive; see
-- 'llvmLto'.
buildLibraryArchive :: NativeTarget -> Bool -> (String -> IO ()) -> FilePath -> [FilePath] -> IO ()
buildLibraryArchive target lto verbose archive objects = do
  createDirectoryIfMissing True (takeDirectory archive)
  archiveExists <- doesFileExist archive
  when archiveExists (removeFile archive)
  archiver <- backendArchiver target
  -- BSD ar refuses to create an archive with no members, and a package whose
  -- modules are all empty standins has none: 'moduleObjectPaths' leaves out
  -- their empty objects. Every archive format begins with the
  -- same global header, and an archive that stops there is a valid empty
  -- archive for GNU ld, lld and wasm-ld. 'archiveHasMembers' keeps it away
  -- from ld64.
  if null objects
    then BS.writeFile archive emptyArchive
    else do
      environment <- getEnvironment
      -- Set archive timestamps only in the child process environment.
      let archiveEnvironment = ("ZERO_AR_DATE", "1") : filter ((/= "ZERO_AR_DATE") . fst) environment
      let modifiers = if llvmLto target lto then "rcS" else "rcs"
      runToolWithEnvironment (Just archiveEnvironment) archiver ([modifiers, archive] <> objects)
  verbose ("Write archive: " <> archive)

-- | The global header every archive format begins with. An archive that
-- stops here holds no member.
emptyArchive :: BS.ByteString
emptyArchive = BS8.pack "!<arch>\n"

-- | Whether the archive holds a member. An archive of the header alone is a
-- valid empty archive for GNU ld, lld and wasm-ld, but the ld64 of the
-- cctools binutils rejects it as a file too small to read, so the link
-- leaves such an archive out rather than passing it to the linker.
archiveHasMembers :: FilePath -> IO Bool
archiveHasMembers archive = do
  size <- getFileSize archive
  pure (size > fromIntegral (BS.length emptyArchive))

runTool :: FilePath -> [String] -> IO ()
runTool = runToolWithEnvironment Nothing

runToolWithEnvironment :: Maybe [(String, String)] -> FilePath -> [String] -> IO ()
runToolWithEnvironment environment = runToolWith (\process -> process {env = environment})

-- | Run a tool from a directory with the given environment.
runToolIn :: FilePath -> [(String, String)] -> FilePath -> [String] -> IO ()
runToolIn directory environment = runToolWith (\process -> process {cwd = Just directory, env = Just environment})

runToolWith :: (CreateProcess -> CreateProcess) -> FilePath -> [String] -> IO ()
runToolWith adjust executable arguments = do
  (status, output, errors) <- readCreateProcessWithExitCode (adjust (proc executable arguments)) ""
  case status of
    ExitSuccess -> pure ()
    ExitFailure code ->
      ioError
        ( userError
            ( executable
                <> " failed with exit code "
                <> show code
                <> ":\n"
                <> if null errors then output else errors
            )
        )
