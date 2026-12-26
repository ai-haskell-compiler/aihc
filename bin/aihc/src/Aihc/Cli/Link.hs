{-# LANGUAGE OverloadedStrings #-}

-- | The final step of @build@: link the objects of an executable and the
-- packages below it, or write them to a link bundle for @link-exe@.
module Aihc.Cli.Link
  ( LinkBundle (..),
    linkBundleManifestPath,
    readLinkBundle,
    linkCompiledExecutable,
    runLinkExe,
  )
where

import Aihc.Cli.ArtifactCache (fileDigest, hashChunks)
import Aihc.Cli.Backend (compileEntryObjectFor, lowerTargetFor)
import Aihc.Lir.Lower qualified as Lower
import Aihc.Cli.Install
  ( CompiledExecutable (..),
    InstallResult (..),
    InstalledPackage (..),
    ModuleCompileConfig (..),
    archiveIdentityPath,
    archiveHasMembers,
    buildEnvironmentIdentity,
    moduleObjectPaths,
    packageLinkArguments,
  )
import Aihc.Cli.Lto (compileLtoProgram, moduleCorePath)
import Aihc.Cli.Options (LinkExeOptions (..))
import Aihc.Cli.TaskGraph (renderDuration)
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Native (NativeTarget (..), PositionIndependence (..), backendCompiler, backendSymbolReader, cxxStandardLibraryArguments, executableLinkArguments, llvmLto, llvmLtoLinkArguments, llvmLtoPartitionArguments, lldReadsClangBitcode, parseNativeTarget, readWasmClangProcessWithExitCode, renderNativeTarget, wasmSysroot, wasmSysrootArchives)
import Aihc.Wasm (wasip3WorldPath)
import Aihc.Wasm.Engine qualified as Engine
import Control.Monad (filterM, foldM, forM, forM_, unless, when)
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Directory
  ( canonicalizePath,
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getFileSize,
    getModificationTime,
    listDirectory,
    makeAbsolute,
    removeFile,
  )
import System.Exit (ExitCode (..))
import System.Info qualified as System
import System.Mem (performMajorGC)
import System.FilePath (takeDirectory, takeFileName, (</>))
import GHC.Clock (getMonotonicTimeNSec)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)

-- | Turn a compiled executable and the packages below it into the
-- executable, into an image of the WebAssembly engine, or into a link
-- bundle when the link is deferred. The runtime
-- is the @aihc-rts@ package among the packages; the entry unit is generated
-- in the build directory of the executable, where a @--lto@ build also
-- writes the program object.
linkCompiledExecutable :: ModuleCompileConfig -> PositionIndependence -> Bool -> Bool -> FilePath -> FilePath -> CompiledExecutable -> IO ()
linkCompiledExecutable compileConfig independence wasmImage noLink buildRoot output executable = do
  let target = compileTarget compileConfig
      packages = compiledPackages executable
      cCompileInfo = compiledCCompileInfo executable
  validatePackageNames packages
  mapM_ requirePackageArchive packages
  createDirectoryIfMissing True buildRoot
  let entry = buildRoot </> "entry.o"
      lto = compileLto compileConfig
  createDirectoryIfMissing True (takeDirectory output)
  let orderedPackages = linkOrderedPackages packages
  -- The runtime units reach the program whether or not a symbol of theirs
  -- is referenced before them, so the objects of the runtime are linked as
  -- they are. The linker takes the C objects of each other package from
  -- its archive only when the program needs them, as in GHC. Two packages
  -- can define the same C symbol: @hourglass@ and @time-hourglass@ both
  -- define @hourglass_clock_calendar@.
  let linksCObjectsDirectly package =
        llvmLto target lto || packageManifestName (installedManifest package) == "aihc-rts"
  cObjects <- fmap concat (mapM packageCObjects (filter linksCObjectsDirectly orderedPackages))
  -- A link-time optimized build of the LLVM target links no archive: the
  -- archive of each package holds bitcode without a symbol table, so the
  -- link takes the wrapper objects of the package as objects; see
  -- 'llvmLto'. Its C objects are among the objects already.
  wrapperObjects <-
    if llvmLto target lto
      then fmap concat (mapM (packageWrapperObjects target) orderedPackages)
      else pure []
  -- The objects that follow the program object of a @--lto@ build.
  let otherObjects = compiledModuleObjects executable <> [entry] <> compiledCObjects executable <> cObjects <> wrapperObjects
  -- A package whose archive holds no member is left out of the link: a
  -- @--lto@ build leaves the archive of a package without C sources empty,
  -- and so does a package whose modules are all empty standins.
  archivePackages <-
    if llvmLto target lto
      then pure []
      else filterM (archiveHasMembers . packageArchive) orderedPackages
  let archives = map packageArchive archivePackages
  -- A package with cxx-sources says so in its manifest, and its objects
  -- need the C++ standard library however the program reaches them. So do
  -- the objects of the executable itself.
  let cxxStdLib =
        not (null (HackageCabal.cCompileCxxSources cCompileInfo))
          || any (packageManifestCxxStdLib . installedManifest) orderedPackages
      -- The system libraries come after every archive, so the members of
      -- each archive can resolve their symbols from them. Only a list that
      -- is the same as an earlier list is removed. A word in a list can be
      -- the value of the word before it, as in "-framework Security", and
      -- that word must stay in the link.
      linkArguments =
        concat
          ( nub
              ( packageLinkArguments target cCompileInfo
                  : map (map T.unpack . packageManifestLinkArguments . installedManifest) orderedPackages
              )
          )
      -- A @--lto@ build of the LLVM target has compiled every object to
      -- bitcode, and the link is where the whole program is optimized.
      libraries =
        LinkLibraries
          { linkCxxStdLib = cxxStdLib,
            linkArguments,
            linkLtoArguments = llvmLtoLinkArguments target lto (compileOptimization compileConfig),
            linkPositionIndependence = independence
          }
      -- A @--lto@ build compiles the System FC of the whole program at each
      -- link, and a bundle copies its inputs. Thus only the other links
      -- have a stamp.
      stamped = not lto && not noLink
      stampPath = buildRoot </> "link.stamp"
  lld <- if noLink then pure Nothing else preferredLld target (llvmLto target lto) linkArguments
  key <-
    if stamped
      then linkStampKey compileConfig independence wasmImage output entry otherObjects archivePackages libraries lld (compiledRuntimeOptions executable)
      else pure Nothing
  previous <- readLinkStamp stampPath
  outputExists <- doesFileExist output
  if isJust key && previous == key && outputExists
    then compileVerbose compileConfig ("Reuse executable: " <> output)
    else do
      -- Remove the old stamp first. Thus, a failed link never leaves a
      -- stamp that does not agree with the output.
      removeLinkStamp stampPath
      started <- getMonotonicTimeNSec
      -- The program defines its entry functions when it enumerates its
      -- thunks and closures. See 'Aihc.Grin.Enumerate'.
      let entryCalls
            | compileGrinPointsTo compileConfig && Lower.lowerPointerTags (lowerTargetFor target) = Lower.DirectEntries
            | otherwise = Lower.IndirectEntries
      compileEntryObjectFor entryCalls lto (compileProfile compileConfig) (compiledRuntimeOptions executable) target buildRoot entry
      -- A @--lto@ build compiles the System FC of every module of the
      -- program, from the packages and the executable alike, into one
      -- object. The package archives then hold only their C and capi
      -- wrapper objects.
      programObjects <-
        if lto
          then do
            let corePaths =
                  [ moduleCorePath target (packageRoot package) name
                  | package <- packages,
                    name <- packageManifestCompiledModules (installedManifest package)
                  ]
                    <> [moduleCorePath target buildRoot name | name <- compiledModuleNames executable]
            object <- compileLtoProgram (compiledPrimPackage executable) compileConfig buildRoot corePaths
            pure [object]
          else pure []
      let objects = programObjects <> otherObjects
      -- The data of the compilation is dead here, but the heap keeps its
      -- memory until a full collection. The linker of a large program
      -- needs gigabytes, and a process of the size of the build next to it
      -- can exceed the memory of the machine. The full collection gives
      -- the memory of the dead data back to the host before the link.
      unless noLink performMajorGC
      linked <- getMonotonicTimeNSec
      if noLink
        then writeLinkBundle target output libraries objects archives
        else
          if wasmImage
            then do
              -- An image has each member of each archive, and the C objects of
              -- the packages are among the members.
              let imageObjects = programObjects <> compiledModuleObjects executable <> [entry] <> compiledCObjects executable
              if target == Wasm32Wasip3
                then Engine.linkImage output imageObjects archives linkArguments
                else do
                  (wholePackages, sharedPackages) <- partitionSharedCSymbols archivePackages
                  sharedObjects <- concat <$> mapM (packageUnsharedObjects target) sharedPackages
                  linkNativeImage
                    target
                    output
                    libraries
                    lld
                    (imageObjects <> sharedObjects)
                    (map packageArchive wholePackages)
                    [packageArchive package | (package, _) <- sharedPackages]
            else linkExecutable target output libraries lld objects archives
      finished <- getMonotonicTimeNSec
      -- The native link of a @--lto@ build is where LLVM optimizes the
      -- program, so its time is a step of its own.
      forM_ (compilePrintTimings compileConfig) $ \printTimings ->
        printTimings
          ( unlines
              [ "link native link: " <> renderDuration (finished - linked),
                "link total: " <> renderDuration (finished - started)
              ]
          )
      forM_ key (TIO.writeFile stampPath . T.pack)

-- | The key of the link stamp: a digest of every input of the link. The
-- inputs are the compiler and the tools, the LLD if the link uses it, the
-- options of the link, the bytes of each object, and the identity of each
-- archive. The entry object follows from the options, so its path is in the
-- key and its bytes are not. The identity of a store archive is the name of
-- its package directory, which identifies its content. The identity of a
-- local archive is the one that its package build recorded. If a local
-- archive has no identity, the link has no key, and it occurs each time.
linkStampKey :: ModuleCompileConfig -> PositionIndependence -> Bool -> FilePath -> FilePath -> [FilePath] -> [InstalledPackage] -> LinkLibraries -> Maybe Lld -> [Text] -> IO (Maybe String)
linkStampKey compileConfig independence wasmImage output entry objects archivePackages libraries lld runtimeOptions = do
  let target = compileTarget compileConfig
  environment <- buildEnvironmentIdentity target
  objectDigests <- forM objects $ \object ->
    if object == entry then pure "entry" else fileDigest object
  archiveIdentities <- forM archivePackages $ \package ->
    if installedImmutable package
      then pure (Just ("store:" <> T.unpack (installedIdentity package)))
      else do
        let identityPath = archiveIdentityPath (packageRoot package)
        exists <- doesFileExist identityPath
        if exists then Just . ("local:" <>) . T.unpack <$> TIO.readFile identityPath else pure Nothing
  pure $ case sequence archiveIdentities of
    Nothing -> Nothing
    Just identities ->
      Just
        ( hashChunks
            ( map
                (TE.encodeUtf8 . T.pack)
                ( [ "aihc-link-stamp-2",
                    environment,
                    maybe "default linker" lldIdentity lld,
                    renderNativeTarget target,
                    show independence,
                    show wasmImage,
                    show (compileProfile compileConfig),
                    show runtimeOptions,
                    show (linkCxxStdLib libraries),
                    show (linkArguments libraries),
                    show (linkLtoArguments libraries),
                    output
                  ]
                    <> concat [[object, digest] | (object, digest) <- zip objects objectDigests]
                    <> concat [[packageArchive package, identity] | (package, identity) <- zip archivePackages identities]
                )
            )
        )

readLinkStamp :: FilePath -> IO (Maybe String)
readLinkStamp path = do
  exists <- doesFileExist path
  if exists then Just . T.unpack <$> TIO.readFile path else pure Nothing

removeLinkStamp :: FilePath -> IO ()
removeLinkStamp path = do
  exists <- doesFileExist path
  when exists (removeFile path)

-- | The directory of an installed package: in the store, or in the build
-- directory for a local package.
packageRoot :: InstalledPackage -> FilePath
packageRoot = installStorePath . installedResult

-- | The packages below an executable hold one build of each package name.
validatePackageNames :: [InstalledPackage] -> IO ()
validatePackageNames packages =
  forM_ (Map.toList packagesByName) $ \(name, builds) ->
    case builds of
      [_] -> pure ()
      _ -> ioError (userError ("The dependency plan selects more than one build of " <> T.unpack name))
  where
    packagesByName =
      Map.fromListWith
        (<>)
        [ (packageManifestName (installedManifest package), [package])
        | package <- packages
        ]

-- | The target and Clang arguments for a native link.
-- Input paths are relative to the bundle directory.
data LinkBundle = LinkBundle
  { linkBundleTarget :: !NativeTarget,
    linkBundleArguments :: ![String]
  }
  deriving (Eq, Show)

linkBundleManifestPath :: FilePath -> FilePath
linkBundleManifestPath bundle = bundle </> "link.args"

linkBundleTargetPath :: FilePath -> FilePath
linkBundleTargetPath bundle = bundle </> "link.target"

readLinkBundle :: FilePath -> IO (Either String LinkBundle)
readLinkBundle path = do
  target <- TIO.readFile (linkBundleTargetPath (takeDirectory path))
  arguments <- TIO.readFile path
  pure $ LinkBundle <$> parseNativeTarget (T.unpack (T.strip target)) <*> parseLinkArguments (T.unpack arguments)

-- | Each argument has double quotes. Escape quotes and backslashes.
renderLinkArguments :: [String] -> T.Text
renderLinkArguments = T.pack . unlines . map quote
  where
    quote argument = "\"" <> concatMap escape argument <> "\""
    escape character
      | character `elem` ['\"', '\\'] = ['\\', character]
      | otherwise = [character]

-- | Read the quoted arguments that the bundle writer produces.
parseLinkArguments :: String -> Either String [String]
parseLinkArguments input =
  case dropWhile isSpace input of
    [] -> Right []
    '"' : rest -> do
      (argument, remaining) <- quoted [] rest
      case remaining of
        character : _ | not (isSpace character) -> Left "invalid response file separator"
        _ -> (argument :) <$> parseLinkArguments remaining
    _ -> Left "expected a quoted response file argument"
  where
    quoted result ('"' : rest) = Right (reverse result, rest)
    quoted result ('\\' : character : rest)
      | character `elem` ['"', '\\'] = quoted (character : result) rest
    quoted _ ('\\' : _) = Left "invalid response file escape"
    quoted _ [] = Left "incomplete response file argument"
    quoted result (character : rest) = quoted (character : result) rest

-- | Each bundle has copies of its inputs and a Clang response file.
writeLinkBundle :: NativeTarget -> FilePath -> LinkLibraries -> [FilePath] -> [FilePath] -> IO ()
writeLinkBundle Wasm32Wasip3 _ _ _ _ = ioError (userError "AIHC does not support WASM link bundles")
writeLinkBundle target bundle libraries objects archives = do
  let inputs = bundle </> "inputs"
  createDirectoryIfMissing True inputs
  copied <- forM (zip [0 :: Int ..] (objects <> archives)) $ \(index, source) -> do
    let name = padIndex index <> "-" <> takeFileName source
    copyFile source (inputs </> name)
    pure ("inputs" </> name)
  arguments <- either (ioError . userError) pure (nativeLinkArguments target libraries copied)
  TIO.writeFile (linkBundleManifestPath bundle) (renderLinkArguments arguments)
  TIO.writeFile (linkBundleTargetPath bundle) (T.pack (renderNativeTarget target <> "\n"))
  where
    padIndex index = replicate (4 - length (show index)) '0' <> show index

runLinkExe :: LinkExeOptions -> IO ()
runLinkExe options = do
  bundle <- makeAbsolute (linkExeBundle options)
  output <- makeAbsolute (linkExeOutputFile options)
  let manifest = linkBundleManifestPath bundle
  exists <- doesFileExist manifest
  unless exists (ioError (userError ("No link response file at " <> manifest)))
  decoded <- readLinkBundle manifest
  LinkBundle {linkBundleTarget, linkBundleArguments} <-
    either (ioError . userError . (("Invalid link bundle " <> manifest <> ": ") <>)) pure decoded
  when (linkBundleTarget == Wasm32Wasip3) (ioError (userError "AIHC does not support WASM link bundles"))
  createDirectoryIfMissing True (takeDirectory output)
  (compiler, hostArguments) <- backendCompiler linkBundleTarget
  -- The bundle does not record the linker, because it depends on the tools
  -- of the machine that links. A bundle of bitcode has the argument of LTO.
  lld <- preferredLld linkBundleTarget ("-flto" `elem` linkBundleArguments) linkBundleArguments
  result <- readCreateProcessWithExitCode (proc compiler (hostArguments <> lldArguments lld <> ["@link.args", "-o", output])) {cwd = Just bundle} ""
  checkToolResult compiler result

-- | Put a package before the packages it depends on.
-- GNU ld searches each archive once, so a later archive cannot satisfy an
-- earlier archive.
linkOrderedPackages :: [InstalledPackage] -> [InstalledPackage]
linkOrderedPackages packages =
  reverse (snd (foldl visit (Set.empty, []) packages))
  where
    byIdentity =
      Map.fromList
        [ (packageIdentity package, package)
        | package <- packages
        ]
    packageIdentity = packageManifestIdentity . installedManifest
    visit (seen, ordered) package
      | Set.member (packageIdentity package) seen = (seen, ordered)
      | otherwise =
          let seenSelf = Set.insert (packageIdentity package) seen
              dependencies =
                mapMaybe
                  (`Map.lookup` byIdentity)
                  (packageManifestDependencies (installedManifest package))
              (seenDeps, orderedDeps) = foldl visit (seenSelf, ordered) dependencies
           in (seenDeps, orderedDeps ++ [package])

packageCObjects :: InstalledPackage -> IO [FilePath]
packageCObjects package = do
  let directory = packageRoot package </> "cbits"
  exists <- doesDirectoryExist directory
  if not exists
    then pure []
    else do
      names <- listDirectory directory
      pure (sortOn id [directory </> name | name <- names, ".o" `isSuffixOf` name])

-- | The objects of the capi wrappers of the modules of an installed
-- package: what its archive holds besides the C objects when the build
-- stops at System FC.
packageWrapperObjects :: NativeTarget -> InstalledPackage -> IO [FilePath]
packageWrapperObjects target package =
  moduleObjectPaths False (packageRoot package) target (packageManifestCompiledModules (installedManifest package))

-- | Find the packages of an image that define a C symbol of an earlier
-- package again. @hourglass@ and @time-hourglass@ are an example. The first
-- list has the other packages. The second list gives, with each package, its
-- C objects that define such a symbol.
--
-- An image has each member of each archive, but a linker does not accept two
-- definitions of a symbol. The first definition is in the image, as when a
-- dynamic loader loads the libraries of the packages in sequence.
partitionSharedCSymbols :: [InstalledPackage] -> IO ([InstalledPackage], [(InstalledPackage, [FilePath])])
partitionSharedCSymbols packages = do
  withObjects <- forM packages $ \package -> (,) package <$> packageCObjects package
  -- Only two packages with C objects can define the same symbol.
  symbolReader <-
    if length (filter (not . null . snd) withObjects) < 2
      then pure Nothing
      else backendSymbolReader
  case symbolReader of
    Nothing -> pure (packages, [])
    Just reader -> do
      (_, whole, shared) <- foldM (visit reader) (Set.empty, [], []) withObjects
      pure (reverse whole, reverse shared)
  where
    visit reader (seen, whole, shared) (package, objects) = do
      symbols <- forM objects $ \object -> (,) object <$> definedSymbols reader object
      let repeated = [object | (object, defined) <- symbols, not (Set.disjoint defined seen)]
          seen' = Set.unions (seen : map snd symbols)
      pure $
        if null repeated
          then (seen', package : whole, shared)
          else (seen', whole, (package, repeated) : shared)

-- | The global symbols that an object defines.
definedSymbols :: FilePath -> FilePath -> IO (Set.Set String)
definedSymbols reader object = do
  result@(_, output, _) <- readProcessWithExitCode reader ["-g", "-P", "--defined-only", object] ""
  checkToolResult reader result
  pure (Set.fromList [symbol | line <- lines output, symbol : _ : _ <- [words line]])

-- | The objects of a package without the given C objects.
packageUnsharedObjects :: NativeTarget -> (InstalledPackage, [FilePath]) -> IO [FilePath]
packageUnsharedObjects target (package, repeated) = do
  moduleObjects <- moduleObjectPaths True (packageRoot package) target (packageManifestCompiledModules (installedManifest package))
  cObjects <- packageCObjects package
  pure (moduleObjects <> filter (`notElem` repeated) cObjects)

packageArchive :: InstalledPackage -> FilePath
packageArchive package =
  packageRoot package
    </> "lib"
    </> "lib"
      <> T.unpack (packageManifestName (installedManifest package))
      <> ".a"

requirePackageArchive :: InstalledPackage -> IO ()
requirePackageArchive package = do
  let archive = packageArchive package
  exists <- doesFileExist archive
  unless exists $
    ioError
      ( userError
          ( "The library "
              <> T.unpack (packageManifestName (installedManifest package))
              <> " is not compiled for the target: "
              <> archive
          )
      )

-- | The libraries that a link adds after the objects and archives of the
-- program.
data LinkLibraries = LinkLibraries
  { -- | An input was compiled from @cxx-sources@, so the link adds the
    -- C++ standard library of the target.
    linkCxxStdLib :: !Bool,
    -- | The arguments that link the system libraries the packages name in
    -- their Cabal files.
    linkArguments :: ![String],
    -- | The arguments of a link whose inputs are bitcode: the LTO argument
    -- and the level of the build. Empty for every other link.
    linkLtoArguments :: ![String],
    -- | Whether an ELF executable is position independent.
    linkPositionIndependence :: !PositionIndependence
  }

-- | Link the objects and archives into the executable. The runtime units
-- and the entry are among the objects: the C and Lir objects of the
-- runtime are linked as they are, so nothing of the runtime is left to a
-- member search. A program with an input from @cxx-sources@ also links
-- the C++ standard library of the target. The system libraries of the
-- packages follow the archives.
linkExecutable :: NativeTarget -> FilePath -> LinkLibraries -> Maybe Lld -> [FilePath] -> [FilePath] -> IO ()
linkExecutable Wasm32Wasip3 output LinkLibraries {linkCxxStdLib, linkArguments} _ objects archives = do
  when linkCxxStdLib (either (ioError . userError) (const (pure ())) (cxxStandardLibraryArguments Wasm32Wasip3))
  sysroot <- wasmSysroot
  world <- wasip3WorldPath
  -- wasm-component-ld links the core module with wasm-ld and encodes it as a
  -- component. The libc of the sysroot carries the component type of the
  -- interfaces it imports, and the world of the runtime is added to it. The
  -- libc archive follows every other input: a linker takes only the members
  -- that resolve a symbol it has already seen. The libc keeps its thread-local
  -- storage in a segment, which needs the atomics feature, although the
  -- program has one thread: the runtime supplies the functions that find the
  -- stack pointer and the segment. WASI has no file modes, so the runtime
  -- answers chmod and fchmod itself.
  runTool
    "wasm-component-ld"
    ( ["-m", "wasm32", "--no-entry", "--export-memory", "--component-type", world, "--append-lld-flag=--extra-features=atomics", "--append-lld-flag=--wrap=chmod", "--append-lld-flag=--wrap=fchmod"]
        <> objects
        <> archives
        <> linkArguments
        <> wasmSysrootArchives sysroot
        <> ["-o", output]
    )
  runTool "wasm-tools" ["validate", output]
linkExecutable target output libraries preferred objects archives = do
  (compiler, hostArguments) <- backendCompiler target
  arguments <- either (ioError . userError) pure (nativeLinkArguments target libraries (objects <> archives))
  -- The link generates the code of a link-time optimized program in
  -- parallel partitions, when LLD is available; see
  -- 'llvmLtoPartitionArguments'. A link bundle does not record these
  -- arguments, because they depend on the tools of the machine that links.
  let lto = not (null (linkLtoArguments libraries))
  lld <- if llvmLto target lto then lldReadsBitcodeOf compiler else pure False
  let partitions = llvmLtoPartitionArguments target lto lld
  runTool compiler (hostArguments <> lldArguments preferred <> arguments <> partitions <> ["-o", output])

-- | Link the image of a native engine. The image is an executable that has
-- each member of each archive, and that exports each global symbol. The
-- native engine of the repl loads code that refers to any symbol of the
-- packages, and finds the symbol with @dlsym@. Thus the link does not
-- remove unreachable code, and it does not hide the symbols. From each archive
-- of the second list, the linker takes only the members that the image needs.
linkNativeImage :: NativeTarget -> FilePath -> LinkLibraries -> Maybe Lld -> [FilePath] -> [FilePath] -> [FilePath] -> IO ()
linkNativeImage target output LinkLibraries {linkCxxStdLib, linkArguments} preferred objects archives sharedArchives = do
  (compiler, hostArguments) <- backendCompiler target
  cxxArguments <- if linkCxxStdLib then either (ioError . userError) pure (cxxStandardLibraryArguments target) else pure []
  let apple = target == AppleArm64
      wholeArchives
        | apple = ["-Wl,-force_load," <> archive | archive <- archives]
        | otherwise = ["-Wl,--whole-archive"] <> archives <> ["-Wl,--no-whole-archive"]
      exports
        | apple = []
        | otherwise = ["-Wl,--export-dynamic"]
      dynamicLoader
        | apple = []
        | otherwise = ["-ldl"]
  runTool compiler (hostArguments <> lldArguments preferred <> exports <> objects <> wholeArchives <> sharedArchives <> linkArguments <> ["-lm", "-lpthread"] <> dynamicLoader <> cxxArguments <> ["-o", output])

-- | The LLD that an ELF link uses in place of the default linker of Clang.
newtype Lld = Lld
  { -- | The path, the size, and the modification time. The key of the link
    -- stamp has it, thus a different LLD links the executable again.
    lldIdentity :: String
  }

-- | The LLD of an ELF link, when @ld.lld@ is on the path. GNU ld uses one
-- thread, and it takes five times longer than LLD for a large program.
--
-- The build examines only files and does not start a process. A process for
-- each build would make a build with no change slower.
--
-- Clang looks for @ld.lld@ in its own directory before the path. If only
-- that directory has an LLD, the link uses the default linker. If the two
-- have different LLDs, the identity is that of the LLD on the path. Then a
-- change of the other LLD does not link the executable again.
--
-- The Clang of Nix leaves the run path to the wrapper of its linker. Thus the
-- LLD must have a wrapper for the same C library. An LLD with no wrapper gives
-- an executable that does not find the shared libraries of Nix. See
-- 'nixWrapperLibc'.
--
-- An argument of a package that selects a linker has priority. A link of
-- bitcode selects its linker with 'lldReadsBitcodeOf'.
preferredLld :: NativeTarget -> Bool -> [String] -> IO (Maybe Lld)
preferredLld target bitcode arguments
  | bitcode || not elf || any selectsLinker arguments = pure Nothing
  | otherwise = do
      (compiler, _) <- backendCompiler target
      clang <- findExecutable compiler
      lld <- findExecutable "ld.lld"
      clangLibc <- maybe (pure Nothing) nixWrapperLibc clang
      lldLibc <- maybe (pure Nothing) nixWrapperLibc lld
      if clangLibc == lldLibc then mapM identify lld else pure Nothing
  where
    elf =
      case target of
        LinuxAmd64 -> True
        Llvm -> System.os /= "darwin"
        AppleArm64 -> False
        Wasm32Wasip3 -> False
    selectsLinker argument = any (`isPrefixOf` argument) ["-fuse-ld", "--ld-path"]
    identify path = do
      size <- getFileSize path
      modified <- getModificationTime path
      pure (Lld (show (path, size, modified)))

-- | The C library of a tool with a wrapper of Nix. The wrapper records it in
-- its package. A tool with no wrapper gives 'Nothing'.
nixWrapperLibc :: FilePath -> IO (Maybe BS.ByteString)
nixWrapperLibc tool = do
  path <- canonicalizePath tool
  let record = takeDirectory (takeDirectory path) </> "nix-support" </> "orig-libc"
  exists <- doesFileExist record
  if exists then Just <$> BS.readFile record else pure Nothing

lldArguments :: Maybe Lld -> [String]
lldArguments = maybe [] (const ["-fuse-ld=lld"])

-- | Whether Clang finds an LLD that can read its bitcode; see
-- 'lldReadsClangBitcode'. Clang with @-fuse-ld=lld@ runs the @ld.lld@ that
-- @-print-prog-name@ gives. That LLD can be from a different LLVM release
-- than Clang, for example when a different package puts it on the path.
lldReadsBitcodeOf :: FilePath -> IO Bool
lldReadsBitcodeOf compiler = do
  linker <- toolOutput compiler ["-print-prog-name=ld.lld"]
  lld <- maybe (pure Nothing) (findExecutable . trim) linker
  case lld of
    Nothing -> pure False
    Just path -> do
      clangVersion <- toolOutput compiler ["--version"]
      lldVersion <- toolOutput path ["--version"]
      pure (fromMaybe False (lldReadsClangBitcode <$> clangVersion <*> lldVersion))
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    toolOutput tool arguments = do
      (exitCode, stdout, _) <- readProcessWithExitCode tool arguments ""
      pure (if exitCode == ExitSuccess then Just stdout else Nothing)

-- | Keep input order. System libraries follow all objects and archives.
nativeLinkArguments :: NativeTarget -> LinkLibraries -> [FilePath] -> Either String [String]
nativeLinkArguments target LinkLibraries {linkCxxStdLib, linkArguments, linkLtoArguments, linkPositionIndependence} inputs = do
  cxxArguments <- if linkCxxStdLib then cxxStandardLibraryArguments target else pure []
  pure (executableLinkArguments linkPositionIndependence target <> linkLtoArguments <> inputs <> linkArguments <> ["-lm", "-lpthread"] <> cxxArguments)

runTool :: FilePath -> [String] -> IO ()
runTool tool arguments = do
  result <-
    if tool == "clang" && any ("--target=wasm32" `isPrefixOf`) arguments
      then readWasmClangProcessWithExitCode tool arguments
      else readProcessWithExitCode tool arguments ""
  checkToolResult tool result

checkToolResult :: FilePath -> (ExitCode, String, String) -> IO ()
checkToolResult tool result =
  case result of
    (ExitSuccess, _, _) -> pure ()
    (exitCode, stdout, stderr) -> ioError (userError (tool <> " failed (" <> show exitCode <> "): " <> if null stderr then stdout else stderr))
