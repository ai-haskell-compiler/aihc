-- | Cabal-file parsing utilities: condition evaluation, component file discovery.
module Aihc.Hackage.Cabal
  ( -- * File info
    FileInfo (..),
    packageRelativeName,
    CCompileInfo (..),
    cCompileLinkArguments,

    -- * Component file discovery
    ExecutableInfo (..),
    unlistedProgramModuleFile,
    lirSourcesField,
    collectComponentFiles,
    collectExecutablesFor,
    collectExecutablesIn,
    collectTestSuitesIn,
    collectLibraryCCompileInfo,
    collectLibraryCCompileInfoFor,
    collectLibraryCCompileInfoIn,
    collectLibraryExposedModules,
    collectLibraryExposedModulesIn,
    ModuleReexport (..),
    collectLibraryReexportsIn,
    collectLibraryFiles,
    collectLibraryFilesFor,
    collectLibraryFilesIn,
    installedLibraryTrees,

    -- * Condition evaluation
    BuildContext (..),
    hostBuildContext,
    buildContextFor,
    conditionEvaluator,
    conditionEvaluatorFor,
    conditionEvaluatorIn,
    packageFlagAssignment,
    targetFlagOverrides,
    collectCondTreeData,
    collectMergedBuildInfo,
    isBuildable,

    -- * Configure build type
    BuildType (..),
    packageBuildType,
    collectLibraryAutogenIncludesFor,
    collectLibraryAutogenIncludesIn,
    applyHookedBuildInfo,
    applyPkgConfigFlags,
    prependIncludeDirs,

    -- * Build tool dependency extraction
    buildToolDependencyNames,
    packageUsesCustomPreprocessor,

    -- * Preprocessors
    Preprocessor (..),
    filePreprocessor,

    -- * Extension / language extraction
    extractExtensions,
    extractLanguage,
    extractDependencies,
    extractPkgconfigDepends,
    packageDefaultsToHaskell98,
  )
where

import Aihc.Cabal
  ( Branch (..),
    BuildInfo,
    Component (..),
    ComponentKind (..),
    Condition (..),
    Conditional (..),
    Dependency (..),
    HookedBuildInfo (..),
    LibraryTarget (..),
    Package,
    ToolDependency (..),
    asmSources,
    autogenIncludes,
    autogenModules,
    buildTools,
    buildable,
    cSources,
    cabalVersion,
    ccOptions,
    cppOptions,
    cxxOptions,
    cxxSources,
    defaultLanguage,
    dependencies,
    emptyBuildInfo,
    exposedModules,
    extensions,
    extraFields,
    extraFrameworkDirs,
    extraLibDirs,
    fieldPaths,
    fieldText,
    flagDefault,
    flagName,
    frameworks,
    ghcOptions,
    includeDirs,
    installIncludes,
    legacyExtensions,
    mainIs,
    mergeBuildInfo,
    otherModules,
    packageComponents,
    packageFlags,
    packageVersion,
    renderDiagnostic,
  )
import Aihc.Cabal qualified as Cabal
import Aihc.Hackage.Package
  ( Arch (..),
    FlagAssignment,
    FlagName,
    OS,
    PackageName,
    Version,
    archName,
    buildArch,
    buildOS,
    mkFlagAssignment,
    mkFlagName,
    mkPackageName,
    osName,
    packageNameOf,
    platformCppOptions,
    unFlagAssignment,
    unPackageName,
    versionFromList,
  )
import Aihc.Hackage.PathsModule (generatePathsModule, pathsModuleName)
import Aihc.Hackage.Preprocessor (Preprocessor (..), SourceFilter, ignoreAssertsOption, literateFilter, preprocessorForExtension, unboxStrictFieldsOption)
import Aihc.Hackage.Release (GhcRelease (..), emulatedGhc)
import Aihc.Hackage.Unlit (LayoutChecks (..), layoutChecksOption)
import Aihc.Hackage.Util (existingPaths, moduleFilesForBuildInfo, moduleNameFilePath, sourceDirs)
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.List (intercalate, isPrefixOf, nub, stripPrefix)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath (isRelative, makeRelative, normalise, takeDirectory, takeExtension, takeFileName, (<.>), (</>))
import System.IO (hClose, hPutStrLn, openBinaryTempFileWithDefaultPermissions, stderr)

-- | Information about a Haskell source file discovered via a @.cabal@ file.
data FileInfo = FileInfo
  { -- | The path that the compiler reads the file from.
    fileInfoPath :: FilePath,
    -- | The name of the file in the compiler output: in source spans, in the
    -- @#line@ directives of CPP, and in @__FILE__@. It is the path of the
    -- file relative to the root of its package, as GHC under Cabal names a
    -- file. Thus the output does not change when the package is in a
    -- different directory.
    fileInfoName :: FilePath,
    -- | Extension names as strings (e.g. @\"OverloadedStrings\"@, @\"NoImplicitPrelude\"@).
    fileInfoExtensions :: [String],
    -- | CPP options from the @cpp-options@ field. For a file of a build
    -- context, the platform macros of the context come first.
    fileInfoCppOptions :: [String],
    -- | Include search directories from the @include-dirs@ field.
    fileInfoIncludeDirs :: [FilePath],
    -- | Default language from the @default-language@ field.
    fileInfoLanguage :: Maybe String,
    -- | Build dependency package names. For a file of a build context,
    -- the package itself comes first, as in @cabal_macros.h@.
    fileInfoDependencies :: [Text],
    -- | The names of the build tools of the component, from its
    -- @build-tools@ and @build-tool-depends@ fields. Each one gets a
    -- @MIN_TOOL_VERSION_@ macro, as in @cabal_macros.h@.
    fileInfoBuildTools :: [Text],
    -- | The tool that turns the file into Haskell, when its suffix names one.
    -- The file at 'fileInfoPath' is that tool's input; a plain Haskell
    -- source has none.
    fileInfoPreprocessor :: Maybe Preprocessor,
    -- | The C header that c2hs reads for each @.chs@ file of the component,
    -- from its @x-c2hs-header@ field. The packages of Gtk2Hs use this field.
    -- Their @.chs@ files do not include the header themselves.
    fileInfoC2hsHeader :: Maybe FilePath,
    -- | The program that removes the literate markup of a literate source,
    -- when the @ghc-options@ of the component name one with @-pgmL@.
    -- Without it, aihc removes the markup as the unlit program of GHC does.
    fileInfoLiterateFilter :: Maybe SourceFilter,
    -- | Whether aihc reports a doubtful layout of a literate source, from
    -- the @-optL@ options of the component.
    fileInfoLayoutChecks :: LayoutChecks,
    -- | The choice of the @ghc-options@ of the component about assertions:
    -- 'Just' 'True' for @-fignore-asserts@ and 'Just' 'False' for
    -- @-fno-ignore-asserts@. With 'Nothing', the optimization level decides.
    fileInfoIgnoreAsserts :: Maybe Bool,
    -- | The choice of the @ghc-options@ of the component about strict
    -- fields: 'Just' 'True' for @-funbox-strict-fields@ and 'Just' 'False'
    -- for @-fno-unbox-strict-fields@.
    fileInfoUnboxStrictFields :: Maybe Bool
  }
  deriving (Show)

-- | The preprocessor a source file's suffix selects.
filePreprocessor :: FilePath -> Maybe Preprocessor
filePreprocessor path = preprocessorForExtension (drop 1 (takeExtension path))

-- | C compile inputs from the active library @c-sources@, @cxx-sources@,
-- @asm-sources@,
-- @include-dirs@, @cc-options@, and @cxx-options@ fields, and the link
-- inputs from its @extra-libraries@, @extra-lib-dirs@, @frameworks@,
-- @extra-framework-dirs@, and @ld-options@ fields.
data CCompileInfo = CCompileInfo
  { cCompileSources :: [FilePath],
    -- | The @cxx-sources@ of the package. They are compiled as C++ with
    -- the @cxx-options@, and a package that has any links the C++ standard
    -- library into every executable that depends on it.
    cCompileCxxSources :: [FilePath],
    -- | The @asm-sources@ of the package. The C compiler assembles them
    -- with the @cc-options@ and the include directories, and runs the C
    -- preprocessor on a @.S@ file.
    cCompileAsmSources :: [FilePath],
    -- | The Lir units of the package, from the aihc-specific field
    -- @x-aihc-lir-sources@. They are compiled with the Lir backend of the
    -- target and their objects join the C objects of the package.
    cCompileLirSources :: [FilePath],
    cCompileIncludeDirs :: [FilePath],
    -- | Public headers, relative to the include directories.
    cCompileInstallIncludes :: [FilePath],
    cCompileCcOptions :: [String],
    cCompileCxxOptions :: [String],
    -- | The options that the @ghc-options@ give to the C compiler with
    -- @-optc@. GHC compiles the C sources and the capi wrappers of a
    -- component with them. The preprocessors do not get them.
    cCompileGhcCcOptions :: [String],
    -- | The options that the @ghc-options@ give to the C++ compiler with
    -- @-optcxx@.
    cCompileGhcCxxOptions :: [String],
    -- | The system libraries that an executable which links the package
    -- must also link, from @extra-libraries@.
    cCompileExtraLibraries :: [String],
    -- | The directories the linker searches for the extra libraries.
    cCompileExtraLibDirs :: [FilePath],
    -- | The macOS frameworks that the package links, from @frameworks@.
    cCompileFrameworks :: [String],
    cCompileExtraFrameworkDirs :: [FilePath],
    -- | The options that the C compiler driver gives to the linker, from
    -- @ld-options@.
    cCompileLdOptions :: [String],
    -- | The names of the pkg-config packages that the package needs, from
    -- @pkgconfig-depends@. The version ranges are not kept.
    cCompilePkgconfigDepends :: [String]
  }
  deriving (Eq, Show)

-- | Collect all source files from a parsed package description.
--
-- Returns deduplicated 'FileInfo' records for every library and executable
-- component whose @buildable@ flag is true.
collectComponentFiles :: Package -> FilePath -> IO [FileInfo]
collectComponentFiles package packageRoot = do
  libraryFiles <- collectLibraryFiles package packageRoot
  executableFiles <- collectExecutableFiles package packageRoot
  pure (dedupeFiles (libraryFiles <> executableFiles))

-- | Collect source files from buildable library components only.
collectLibraryFiles :: Package -> FilePath -> IO [FileInfo]
collectLibraryFiles = collectLibraryFilesFor buildOS buildArch

-- | Collect source files from buildable library components for one platform.
collectLibraryFilesFor :: OS -> Arch -> Package -> FilePath -> IO [FileInfo]
collectLibraryFilesFor os arch = collectLibraryFilesIn warnToStderr (buildContextFor os arch)

-- | Collect source files from buildable library components under the
-- conditions of one build context. The function gets each warning.
collectLibraryFilesIn :: (String -> IO ()) -> BuildContext -> Package -> FilePath -> IO [FileInfo]
collectLibraryFilesIn warn context package packageRoot = do
  let evalCond = conditionEvaluatorIn context package
      libraryTrees = installedLibraryTrees evalCond (contextSubLibraries context) package
  libraryFiles <- fmap concat (mapM (uncurry (libraryFilesFor warn (contextPlatform context) package evalCond packageRoot)) libraryTrees)
  pure (map (withPlatformCppOptions context package) (dedupeFiles libraryFiles))

-- | Collect C compile inputs from buildable library components for the host.
-- The result is an error when a field of the inputs is not valid.
collectLibraryCCompileInfo :: Package -> FilePath -> Either String CCompileInfo
collectLibraryCCompileInfo = collectLibraryCCompileInfoFor buildOS buildArch

-- | Collect C compile inputs from buildable library components for one platform.
collectLibraryCCompileInfoFor :: OS -> Arch -> Package -> FilePath -> Either String CCompileInfo
collectLibraryCCompileInfoFor os arch = collectLibraryCCompileInfoIn (buildContextFor os arch)

-- | Collect C compile inputs from buildable library components under the
-- conditions of one build context.
collectLibraryCCompileInfoIn :: BuildContext -> Package -> FilePath -> Either String CCompileInfo
collectLibraryCCompileInfoIn context package packageRoot =
  mergeCCompileInfo
    <$> sequence
      [ cCompileInfoFromBuild (cabalVersion package) packageRoot build
      | build <- activeLibraryBuildInfos context package
      ]

-- | The merged build information of each buildable library component that
-- an install builds.
activeLibraryBuildInfos :: BuildContext -> Package -> [BuildInfo]
activeLibraryBuildInfos context package =
  [ build
  | (_, tree) <- installedLibraryTrees evalCond (contextSubLibraries context) package,
    let build = collectMergedBuildInfo evalCond tree,
    isBuildable build
  ]
  where
    evalCond = conditionEvaluatorIn context package

-- | The C compile inputs of one build information. The Cabal format version
-- gives the list rules of the Lir source field.
cCompileInfoFromBuild :: Version -> FilePath -> BuildInfo -> Either String CCompileInfo
cCompileInfoFromBuild spec packageRoot build = do
  lirSources <- extractLirSources spec packageRoot build
  extraLibraries <- extractExtraLibraries spec build
  pure
    CCompileInfo
      { cCompileSources = extractCSources packageRoot build,
        cCompileCxxSources = extractCxxSources packageRoot build,
        cCompileAsmSources = nub [packageRoot </> path | path <- asmSources build],
        cCompileLirSources = lirSources,
        cCompileIncludeDirs = extractIncludeDirs packageRoot build,
        cCompileInstallIncludes = installIncludes build,
        cCompileCcOptions = map T.unpack (ccOptions build),
        cCompileCxxOptions = map T.unpack (cxxOptions build),
        cCompileGhcCcOptions = ghcOptionsCcOptions (map T.unpack (ghcOptions build)),
        cCompileGhcCxxOptions = ghcOptionsCxxOptions (map T.unpack (ghcOptions build)),
        cCompileExtraLibraries = extraLibraries,
        cCompileExtraLibDirs = nub [packageRoot </> path | path <- extraLibDirs build],
        cCompileFrameworks = map T.unpack (frameworks build),
        cCompileExtraFrameworkDirs = nub [packageRoot </> path | path <- extraFrameworkDirs build],
        cCompileLdOptions = extractLdOptions build,
        cCompilePkgconfigDepends = extractPkgconfigDepends build
      }

mergeCCompileInfo :: [CCompileInfo] -> CCompileInfo
mergeCCompileInfo items =
  CCompileInfo
    { cCompileSources = nub (concatMap cCompileSources items),
      cCompileCxxSources = nub (concatMap cCompileCxxSources items),
      cCompileAsmSources = nub (concatMap cCompileAsmSources items),
      cCompileLirSources = nub (concatMap cCompileLirSources items),
      cCompileIncludeDirs = nub (concatMap cCompileIncludeDirs items),
      cCompileInstallIncludes = nub (concatMap cCompileInstallIncludes items),
      cCompileCcOptions = concatMap cCompileCcOptions items,
      cCompileCxxOptions = concatMap cCompileCxxOptions items,
      cCompileGhcCcOptions = concatMap cCompileGhcCcOptions items,
      cCompileGhcCxxOptions = concatMap cCompileGhcCxxOptions items,
      cCompileExtraLibraries = nub (concatMap cCompileExtraLibraries items),
      cCompileExtraLibDirs = nub (concatMap cCompileExtraLibDirs items),
      cCompileFrameworks = nub (concatMap cCompileFrameworks items),
      cCompileExtraFrameworkDirs = nub (concatMap cCompileExtraFrameworkDirs items),
      cCompileLdOptions = concatMap cCompileLdOptions items,
      cCompilePkgconfigDepends = nub (concatMap cCompilePkgconfigDepends items)
    }

-- | Add the output of @pkg-config --cflags@ and @pkg-config --libs@ to the
-- C inputs of a package, the way Cabal adds it.
--
-- An @-I@ flag of the C flags is an include directory. The CPP pass over
-- the Haskell sources and the C compiles both search it, as they search
-- the @include-dirs@ of the package. The other C flags are C options. An
-- @-l@ flag of the link flags is an extra library, an @-L@ flag is an extra
-- library directory, and the other link flags are linker options. The
-- directories of the package come first in the search order.
applyPkgConfigFlags :: [String] -> [String] -> [FileInfo] -> CCompileInfo -> ([FileInfo], CCompileInfo)
applyPkgConfigFlags cflags libs files cInfo =
  ( map addIncludeDirs files,
    cInfo
      { cCompileIncludeDirs = nub (cCompileIncludeDirs cInfo <> includeDirectories),
        cCompileCcOptions = cCompileCcOptions cInfo <> otherCflags,
        cCompileExtraLibraries = nub (cCompileExtraLibraries cInfo <> libraries),
        cCompileExtraLibDirs = nub (cCompileExtraLibDirs cInfo <> libraryDirectories),
        cCompileLdOptions = cCompileLdOptions cInfo <> otherLibs
      }
  )
  where
    includeDirectories = [drop 2 flag | flag <- cflags, "-I" `isPrefixOf` flag]
    otherCflags = [flag | flag <- cflags, not ("-I" `isPrefixOf` flag)]
    libraries = [drop 2 flag | flag <- libs, "-l" `isPrefixOf` flag]
    libraryDirectories = [drop 2 flag | flag <- libs, "-L" `isPrefixOf` flag]
    otherLibs = [flag | flag <- libs, not ("-l" `isPrefixOf` flag || "-L" `isPrefixOf` flag)]
    addIncludeDirs file = file {fileInfoIncludeDirs = nub (fileInfoIncludeDirs file <> includeDirectories)}

-- | The arguments that give the link inputs of the package to a C compiler
-- driver, in the order GHC gives them. The search directories come before
-- the libraries. Frameworks exist only on macOS, so the caller selects
-- them with the first argument, as Cabal ignores them on other systems.
cCompileLinkArguments :: Bool -> CCompileInfo -> [String]
cCompileLinkArguments withFrameworks info =
  ["-L" <> directory | directory <- cCompileExtraLibDirs info]
    <> ["-l" <> library | library <- cCompileExtraLibraries info]
    <> frameworkArguments
    <> cCompileLdOptions info
  where
    frameworkArguments
      | withFrameworks =
          ["-F" <> directory | directory <- cCompileExtraFrameworkDirs info]
            <> concat [["-framework", framework] | framework <- cCompileFrameworks info]
      | otherwise = []

-- | How a package is built.
data BuildType = Simple | Configure | Custom | Make | Hooks
  deriving (Eq, Show)

-- | The build type of a package. A missing @build-type@ field defaults the
-- way Cabal defaults it: @Simple@ from @cabal-version@ 2.2, @Custom@
-- before it, and @Custom@ when the file has a @custom-setup@ stanza.
packageBuildType :: Package -> BuildType
packageBuildType package =
  case T.unpack (Cabal.buildType package) of
    "Configure" -> Configure
    "Custom" -> Custom
    "Make" -> Make
    "Hooks" -> Hooks
    _ -> Simple

-- | The headers the active library components declare as @autogen-includes@
-- for one platform: the files a configure script is expected to write. The
-- paths are relative to the include directories.
collectLibraryAutogenIncludesFor :: OS -> Arch -> Package -> [FilePath]
collectLibraryAutogenIncludesFor os arch = collectLibraryAutogenIncludesIn (buildContextFor os arch)

-- | The @autogen-includes@ of the active library components under the
-- conditions of one build context.
collectLibraryAutogenIncludesIn :: BuildContext -> Package -> [FilePath]
collectLibraryAutogenIncludesIn context package =
  nub [path | build <- activeLibraryBuildInfos context package, path <- autogenIncludes build]

-- | Apply the library build information from @<package>.buildinfo@.
-- Read public headers, include directories, C sources, and C and CPP options.
-- Resolve relative paths from the configure output directory.
-- Read the link inputs, such as @extra-libraries@ and @extra-lib-dirs@.
-- The Cabal format version is the version of the package.
applyHookedBuildInfo :: Version -> FilePath -> HookedBuildInfo -> [FileInfo] -> CCompileInfo -> Either String ([FileInfo], CCompileInfo)
applyHookedBuildInfo spec buildRoot hooked files cInfo =
  case hookedLibrary hooked of
    Nothing -> Right (files, cInfo)
    Just build -> do
      hookedInfo <- cCompileInfoFromBuild spec buildRoot build
      pure (map (overlayFile build) files, mergeCCompileInfo [hookedInfo, cInfo])
  where
    overlayFile build file =
      file
        { fileInfoCppOptions = fileInfoCppOptions file <> map T.unpack (cppOptions build),
          fileInfoIncludeDirs = nub (extractIncludeDirs buildRoot build <> fileInfoIncludeDirs file)
        }

-- | Search the given directories before the include directories of a file.
prependIncludeDirs :: [FilePath] -> FileInfo -> FileInfo
prependIncludeDirs directories file =
  file {fileInfoIncludeDirs = nub (directories <> fileInfoIncludeDirs file)}

-- | Collect the public module interface selected by active Cabal conditions.
-- Private @other-modules@ are intentionally absent even though
-- 'collectLibraryFiles' includes their source files for compilation.
collectLibraryExposedModules :: Package -> [Text]
collectLibraryExposedModules = collectLibraryExposedModulesIn hostBuildContext

-- | The exposed modules of the active library components under the
-- conditions of one build context.
collectLibraryExposedModulesIn :: BuildContext -> Package -> [Text]
collectLibraryExposedModulesIn context package =
  nubOrd [moduleName | build <- activeLibraryBuildInfos context package, moduleName <- exposedModules build]

-- | A module reexport from a Cabal library.
data ModuleReexport = ModuleReexport
  { reexportPackage :: Maybe Text,
    reexportOriginal :: Text,
    reexportName :: Text,
    -- | True when a sub-library declares the reexport. The other
    -- components of the package that depend on the sub-library see it.
    reexportSubLibrary :: Bool
  }
  deriving (Eq, Show)

-- | Read the reexports of the active library components.
collectLibraryReexportsIn :: BuildContext -> Package -> Either String [ModuleReexport]
collectLibraryReexportsIn context package =
  nub <$> traverse (uncurry parseReexport) entries
  where
    evalCond = conditionEvaluatorIn context package
    entries =
      [ (isJust component, T.strip entry)
      | (component, tree) <- installedLibraryTrees evalCond (contextSubLibraries context) package,
        let build = collectMergedBuildInfo evalCond tree,
        isBuildable build,
        field <- Map.findWithDefault [] (T.pack "reexported-modules") (extraFields build),
        entry <- T.splitOn (T.pack ",") (fieldText field),
        not (T.null (T.strip entry))
      ]
    parseReexport subLibrary entry =
      case T.words entry of
        [original] -> fromOriginal subLibrary original Nothing
        [original, keyword, name] | keyword == T.pack "as" -> fromOriginal subLibrary original (Just name)
        _ -> Left ("Invalid Cabal module reexport: " <> T.unpack entry)
    fromOriginal subLibrary original renamed =
      case T.splitOn (T.pack ":") original of
        [name] -> Right (ModuleReexport Nothing name (fromMaybe name renamed) subLibrary)
        [packageName, name]
          | not (T.null packageName || T.null name) ->
              Right (ModuleReexport (Just packageName) name (fromMaybe name renamed) subLibrary)
        _ -> Left ("Invalid Cabal module reexport: " <> T.unpack original)

-- | The library components that an install builds under the active
-- conditions. These are the main library and each sub-library that the main
-- library, an executable, a different package of the plan, or a selected
-- test suite of a root package uses, directly or through a different
-- sub-library. The second argument gives the sub-libraries that the other
-- packages and the selected test suites use. The solver finds them, because
-- the plan has the dependencies of the test suites of a root only. Cabal
-- builds only these components of a dependency, and a
-- sub-library that nothing uses can have dependencies that the plan does not
-- have (the @benchmarks-O2@ library of vector depends on tasty). A package
-- without a main library and without executables gives all its
-- sub-libraries. The main library has no name.
installedLibraryTrees :: (Condition -> Bool) -> Set.Set Text -> Package -> [(Maybe Text, Conditional BuildInfo)]
installedLibraryTrees evalCond demanded package
  | null mainLibrary && null executables = subLibraries
  | otherwise = mainLibrary <> filter (maybe False (`Set.member` used) . fst) subLibraries
  where
    self = Cabal.packageName package
    mainLibrary = [(Nothing, tree) | Component (Library MainLibrary) tree <- packageComponents package]
    subLibraries = [(Just name, tree) | Component (Library (NamedLibrary name)) tree <- packageComponents package]
    executables = [tree | Component (Executable _) tree <- packageComponents package]
    subLibraryTrees = Map.fromList [(name, tree) | (Just name, tree) <- subLibraries]
    rootDependencies = concatMap (activeDependencies . snd) mainLibrary <> concatMap activeDependencies executables
    used = reach Set.empty (ownLibraries rootDependencies <> Set.toAscList demanded)
    reach seen [] = seen
    reach seen (name : rest)
      | name `Set.member` seen = reach seen rest
      | otherwise =
          reach
            (Set.insert name seen)
            (rest <> maybe [] (ownLibraries . activeDependencies) (Map.lookup name subLibraryTrees))
    activeDependencies tree =
      let build = collectMergedBuildInfo evalCond tree
       in if isBuildable build then dependencies build else []
    -- The Cabal parser rewrites a dependency on an internal library name to
    -- a dependency on this package, so this finds each use.
    ownLibraries deps =
      [ library
      | dependency <- deps,
        dependencyPackage dependency == self,
        NamedLibrary library <- NE.toList (dependencyLibraries dependency)
      ]

collectExecutableFiles :: Package -> FilePath -> IO [FileInfo]
collectExecutableFiles package packageRoot = do
  let evalCond = conditionEvaluator package
  executableFiles <-
    fmap
      concat
      (sequence [executableFilesFor warnToStderr (buildOS, buildArch) package evalCond packageRoot "-exe-" name tree | Component (Executable name) tree <- packageComponents package])
  pure (dedupeFiles executableFiles)

-- | One buildable executable of a package, as the active conditions of one
-- platform select it.
data ExecutableInfo = ExecutableInfo
  { executableInfoName :: String,
    -- | The sources of the executable: its @main-is@ file, its
    -- @other-modules@, and the generated @Paths_@ module when it lists one.
    executableInfoFiles :: [FileInfo],
    -- | The packages in the @build-depends@ of the executable.
    executableInfoDependencies :: [PackageName],
    -- | The @c-sources@, @include-dirs@, and @cc-options@ of the executable.
    executableInfoCCompileInfo :: CCompileInfo,
    -- | The @main-is@ file of the executable, when it exists. It is also in
    -- 'executableInfoFiles'.
    executableInfoMainFile :: Maybe FileInfo,
    -- | The RTS options that the @-with-rtsopts@ option in the
    -- @ghc-options@ of the executable gives, one option in each element.
    executableInfoRuntimeOptions :: [String],
    -- | The @hs-source-dirs@ of the executable, in order.
    executableInfoSourceDirs :: [FilePath]
  }
  deriving (Show)

-- | The source file of a module that a program imports from its
-- @hs-source-dirs@ but does not list in its @other-modules@. GHC finds
-- such a module on its search path, and Cabal only gives a warning. The
-- module gets the settings of the @main-is@ file, for example its
-- @cpp-options@. As in GHC, the search covers only plain Haskell files:
-- Cabal runs a preprocessor only on a module that the Cabal file lists.
unlistedProgramModuleFile :: FilePath -> ExecutableInfo -> Text -> IO (Maybe FileInfo)
unlistedProgramModuleFile packageRoot program name =
  case executableInfoMainFile program of
    Nothing -> pure Nothing
    Just mainFile -> do
      paths <- existingPaths [dir </> moduleNameFilePath name <.> ext | dir <- executableInfoSourceDirs program, ext <- ["hs", "lhs"]]
      pure (fileAt mainFile <$> listToMaybe paths)
  where
    fileAt mainFile path =
      mainFile
        { fileInfoPath = path,
          fileInfoName = packageRelativeName packageRoot path,
          fileInfoPreprocessor = Nothing
        }

-- | The buildable executables of a package for one platform, in the order
-- the Cabal file declares them.
collectExecutablesFor :: OS -> Arch -> Package -> FilePath -> IO [ExecutableInfo]
collectExecutablesFor os arch = collectExecutablesIn warnToStderr (buildContextFor os arch)

-- | The buildable executables of a package under the conditions of one
-- build context, in the order the Cabal file declares them. The function
-- gets each warning.
collectExecutablesIn :: (String -> IO ()) -> BuildContext -> Package -> FilePath -> IO [ExecutableInfo]
collectExecutablesIn warn context package packageRoot =
  concat <$> sequence [programInfo warn context package packageRoot "-exe-" name tree | Component (Executable name) tree <- packageComponents package]

-- | The buildable test suites of a package, each as the program that runs
-- it. Only an @exitcode-stdio-1.0@ test suite is a program: a buildable
-- test suite of another type is an error. The function gets each warning.
collectTestSuitesIn :: (String -> IO ()) -> BuildContext -> Package -> FilePath -> IO [ExecutableInfo]
collectTestSuitesIn warn context package packageRoot =
  concat <$> sequence [testSuiteInfo name tree | Component (TestSuite name) tree <- packageComponents package]
  where
    evalCond = conditionEvaluatorIn context package
    testSuiteInfo name tree = do
      let build = collectMergedBuildInfo evalCond tree
          testType = map fieldText (Map.findWithDefault [] (T.pack "type") (extraFields build))
      when (isBuildable build && testType /= [T.pack "exitcode-stdio-1.0"]) $
        ioError (userError ("The test suite " <> T.unpack name <> " has the type " <> T.unpack (T.intercalate (T.pack ", ") testType) <> ", and aihc runs exitcode-stdio-1.0 test suites only"))
      programInfo warn context package packageRoot "-test-" name tree

-- | One executable or test suite, when it is buildable. The suffix names
-- the component in its generated @Paths_@ module.
programInfo :: (String -> IO ()) -> BuildContext -> Package -> FilePath -> String -> Text -> Conditional BuildInfo -> IO [ExecutableInfo]
programInfo warn context package packageRoot suffix exeName tree = do
  let evalCond = conditionEvaluatorIn context package
      build = collectMergedBuildInfo evalCond tree
  files <- executableFilesFor warn (contextPlatform context) package evalCond packageRoot suffix exeName tree
  mainFiles <- executableMainFiles packageRoot build
  cInfo <- either (ioError . userError) pure (cCompileInfoFromBuild (cabalVersion package) packageRoot build)
  pure
    [ ExecutableInfo
        { executableInfoName = T.unpack exeName,
          executableInfoFiles = map (withPlatformCppOptions context package) files,
          executableInfoDependencies = [mkPackageName (T.unpack (dependencyPackage dependency)) | dependency <- dependencies build],
          executableInfoCCompileInfo = cInfo,
          executableInfoMainFile = withPlatformCppOptions context package <$> listToMaybe mainFiles,
          executableInfoRuntimeOptions = ghcOptionsRuntimeOptions (map T.unpack (ghcOptions build)),
          executableInfoSourceDirs = sourceDirs packageRoot build
        }
    | isBuildable build
    ]

-- | Put the platform macros of a build context and the macros of the
-- package before the @cpp-options@ of a file. GHC defines @<os>_HOST_OS@
-- and @<arch>_HOST_ARCH@ for each Haskell source that it preprocesses.
-- Packages use them to select code for one operating system. A @-U@ in the
-- @cpp-options@ of the package comes after them, so it can still remove
-- them.
--
-- Cabal writes the version macros of the package itself into
-- @cabal_macros.h@, as it writes the macros of each dependency. Thus the
-- package is also in the dependencies of the file. The CPP pass gets the
-- version of the package from its @VERSION_@ option.
withPlatformCppOptions :: BuildContext -> Package -> FileInfo -> FileInfo
withPlatformCppOptions context package file =
  file
    { fileInfoCppOptions =
        platformCppOptions (contextOs context) (contextArch context)
          <> packageCppOptions package
          <> fileInfoCppOptions file,
      fileInfoDependencies = nub (T.pack (unPackageName (packageNameOf package)) : fileInfoDependencies file)
    }

-- | The macros of the package that Cabal writes into @cabal_macros.h@.
-- Packages use @CURRENT_PACKAGE_VERSION@ or @VERSION_<package>@ as their
-- version string. The Cabal library reads its own version from its
-- @Paths_@ module only when @CURRENT_PACKAGE_KEY@ is defined, and
-- otherwise reports version 3.0.
packageCppOptions :: Package -> [String]
packageCppOptions package =
  [ "-DCURRENT_PACKAGE_KEY=" <> quoted packageId,
    "-DCURRENT_COMPONENT_ID=" <> quoted packageId,
    "-DCURRENT_PACKAGE_VERSION=" <> quoted version,
    "-DVERSION_" <> map macroChar name <> "=" <> quoted version
  ]
  where
    name = unPackageName (packageNameOf package)
    version = T.unpack (Cabal.renderVersion (packageVersion package))
    packageId = name <> "-" <> version
    quoted text = "\"" <> text <> "\""
    macroChar '-' = '_'
    macroChar c = c

-- | Keep the first 'FileInfo' of each path, in order.
--
-- The paths of one package share a long directory prefix, so comparing them
-- pairwise costs far more than the list length suggests: a set keyed on the
-- path keeps this linear.
dedupeFiles :: [FileInfo] -> [FileInfo]
dedupeFiles = go Set.empty
  where
    go _ [] = []
    go seen (f : fs)
      | Set.member (fileInfoPath f) seen = go seen fs
      | otherwise = f : go (Set.insert (fileInfoPath f) seen) fs

libraryFilesFor :: (String -> IO ()) -> (OS, Arch) -> Package -> (Condition -> Bool) -> FilePath -> Maybe Text -> Conditional BuildInfo -> IO [FileInfo]
libraryFilesFor warn platform package evalCond packageRoot libName tree = do
  let build = collectMergedBuildInfo evalCond tree
      moduleNames = nubOrd (exposedModules build <> otherModules build <> autogenModules build)
  if not (isBuildable build)
    then pure []
    else do
      paths <- listedModuleFiles warn package (maybe "the library" (("the library " <>) . T.unpack) libName) packageRoot build moduleNames
      generatedPaths <- generatedPathsFiles platform packageRoot package (maybe "" (("-lib-" <>) . T.unpack) libName) moduleNames
      pure $
        sourceFileInfos packageRoot build paths
          <> [generatedPathsFileInfo packageRoot path | path <- generatedPaths]

executableFilesFor :: (String -> IO ()) -> (OS, Arch) -> Package -> (Condition -> Bool) -> FilePath -> String -> Text -> Conditional BuildInfo -> IO [FileInfo]
executableFilesFor warn platform package evalCond packageRoot suffix exeName tree = do
  let build = collectMergedBuildInfo evalCond tree
      moduleNames = nubOrd (otherModules build <> autogenModules build)
  if not (isBuildable build)
    then pure []
    else do
      moduleFiles <- listedModuleFiles warn package ("the program " <> T.unpack exeName) packageRoot build moduleNames
      mainFiles <- executableMainFiles packageRoot build
      generatedPaths <- generatedPathsFiles platform packageRoot package (suffix <> T.unpack exeName) moduleNames
      pure $
        sourceFileInfos packageRoot build moduleFiles
          <> mainFiles
          <> [generatedPathsFileInfo packageRoot path | path <- generatedPaths]

-- | The source files of the modules that a component lists. As in Cabal, a
-- module without a source file is an error. The error names each such
-- module of the component. Without it, the build is a success without the
-- module, and the store keeps an incomplete package.
--
-- A generated module can have no file: a module in @autogen-modules@, and
-- a @Paths_@ or @PackageInfo_@ module. Many packages list the last two only
-- in @other-modules@. The setup program or the configure script of a package
-- can also make a module, so a package that is not @Simple@ only gets a
-- warning, which the function gets.
listedModuleFiles :: (String -> IO ()) -> Package -> String -> FilePath -> BuildInfo -> [Text] -> IO [FilePath]
listedModuleFiles warn package component packageRoot build moduleNames = do
  found <- moduleFilesForBuildInfo packageRoot build moduleNames
  let missing = [name | (name, Nothing) <- found, not (isGenerated name)]
      message =
        "The package "
          <> unPackageName (packageNameOf package)
          <> "-"
          <> T.unpack (Cabal.renderVersion (packageVersion package))
          <> " has no source file for these modules of "
          <> component
          <> ": "
          <> intercalate ", " (map T.unpack missing)
          <> ". The source directories are: "
          <> intercalate ", " (sourceDirs packageRoot build)
  unless (null missing) $
    if packageBuildType package == Simple
      then ioError (userError message)
      else warn ("warning: " <> message)
  pure (mapMaybe snd found)
  where
    isGenerated name =
      name `elem` autogenModules build
        || any ((`T.isPrefixOf` name) . T.pack) ["Paths_", "PackageInfo_"]

-- | Show a warning on the standard error. A command with a live progress
-- frame must give its warnings to its progress reporter instead.
warnToStderr :: String -> IO ()
warnToStderr = hPutStrLn stderr

-- | The @main-is@ file of an executable in each source directory that has it.
executableMainFiles :: FilePath -> BuildInfo -> IO [FileInfo]
executableMainFiles packageRoot build = do
  paths <- existingPaths [dir </> mainPath | dir <- sourceDirs packageRoot build, mainPath <- maybe [] pure (mainIs build)]
  pure (sourceFileInfos packageRoot build paths)

-- | The files of a component. The files share the settings of the
-- component: a component can have thousands of files.
sourceFileInfos :: FilePath -> BuildInfo -> [FilePath] -> [FileInfo]
sourceFileInfos packageRoot build paths = [settings {fileInfoPath = path, fileInfoName = packageRelativeName packageRoot path, fileInfoPreprocessor = filePreprocessor path} | path <- paths]
  where
    settings =
      FileInfo
        { fileInfoPath = packageRoot,
          fileInfoName = "",
          fileInfoExtensions = extractExtensions build,
          fileInfoCppOptions = map T.unpack (cppOptions build),
          fileInfoIncludeDirs = extractIncludeDirs packageRoot build,
          fileInfoLanguage = extractLanguage build,
          fileInfoDependencies = extractDependencies build,
          fileInfoBuildTools = nub [toolName tool | tool <- buildTools build],
          fileInfoPreprocessor = Nothing,
          fileInfoC2hsHeader = extractC2hsHeader build,
          fileInfoLiterateFilter = literateFilter (map T.unpack (ghcOptions build)),
          fileInfoLayoutChecks = layoutChecksOption (map T.unpack (ghcOptions build)),
          fileInfoIgnoreAsserts = ignoreAssertsOption (map T.unpack (ghcOptions build)),
          fileInfoUnboxStrictFields = unboxStrictFieldsOption (map T.unpack (ghcOptions build))
        }

-- | The name of a file of a package in the compiler output: its path
-- relative to the package root. A file outside the package root keeps its
-- path.
packageRelativeName :: FilePath -> FilePath -> FilePath
packageRelativeName packageRoot path
  | isRelative relative = normalise relative
  | otherwise = path
  where
    relative = makeRelative packageRoot path

-- | Collect package and executable names referenced by active build-tool fields.
buildToolDependencyNames :: Package -> [Text]
buildToolDependencyNames package =
  nub $
    concatMap buildInfoToolNames (activeComponentBuildInfos package)

-- | Return whether any active source component uses Cabal's Haskell98 default.
--
-- Cabal treats a missing @default-language@ as Haskell98. AIHC does not support
-- Haskell98 as a package language target, so progress tooling filters these
-- packages before parsing their files.
packageDefaultsToHaskell98 :: Package -> Bool
packageDefaultsToHaskell98 =
  any buildInfoDefaultsToHaskell98 . activeSourceComponentBuildInfos

buildInfoDefaultsToHaskell98 :: BuildInfo -> Bool
buildInfoDefaultsToHaskell98 bi =
  case defaultLanguage bi of
    Nothing -> True
    Just lang -> lang == T.pack "Haskell98"

activeSourceComponentBuildInfos :: Package -> [BuildInfo]
activeSourceComponentBuildInfos package =
  [ collectMergedBuildInfo evalCond tree
  | Component kind tree <- packageComponents package,
    isSource kind
  ]
  where
    evalCond = conditionEvaluator package
    isSource kind =
      case kind of
        Library _ -> True
        Executable _ -> True
        _ -> False

-- | Return whether any active component requests a custom GHC preprocessor.
packageUsesCustomPreprocessor :: Package -> Bool
packageUsesCustomPreprocessor package =
  any buildInfoUsesCustomPreprocessor (activeComponentBuildInfos package)

activeComponentBuildInfos :: Package -> [BuildInfo]
activeComponentBuildInfos package =
  [collectMergedBuildInfo evalCond tree | Component _ tree <- packageComponents package]
  where
    evalCond = conditionEvaluator package

buildInfoToolNames :: BuildInfo -> [Text]
buildInfoToolNames bi =
  concat [maybe [toolName tool] (\toolPackageName -> [toolPackageName, toolName tool]) (toolPackage tool) | tool <- buildTools bi]

buildInfoUsesCustomPreprocessor :: BuildInfo -> Bool
buildInfoUsesCustomPreprocessor bi =
  ghcOptionsUseCustomPreprocessor (map T.unpack (ghcOptions bi))

ghcOptionsUseCustomPreprocessor :: [String] -> Bool
ghcOptionsUseCustomPreprocessor opts =
  "-F" `elem` opts && any isPgmFOption opts
  where
    isPgmFOption opt = "-pgmF" `isPrefixOf` opt

-- | The RTS options that @-with-rtsopts@ gives, one option in each element.
-- GHC accepts @-with-rtsopts=<options>@ and @-with-rtsopts <options>@. The
-- last @-with-rtsopts@ replaces each earlier one, as in GHC.
ghcOptionsRuntimeOptions :: [String] -> [String]
ghcOptionsRuntimeOptions = go []
  where
    flag = "-with-rtsopts"
    go found opts = case opts of
      [] -> found
      opt : rest
        | Just value <- stripPrefix (flag <> "=") opt -> go (words value) rest
        | opt == flag, value : after <- rest -> go (words value) after
        | otherwise -> go found rest

-- | The options that @-optc@ gives to the C compiler, in the sequence of
-- the options. GHC accepts @-optc<option>@, @-optc=<option>@, and
-- @-optc <option>@.
ghcOptionsCcOptions :: [String] -> [String]
ghcOptionsCcOptions options = [value | (False, value) <- ghcOptionsCompilerOptions options]

-- | The options that @-optcxx@ gives to the C++ compiler, in the sequence
-- of the options. The forms are the forms of @-optc@.
ghcOptionsCxxOptions :: [String] -> [String]
ghcOptionsCxxOptions options = [value | (True, value) <- ghcOptionsCompilerOptions options]

-- | The value of each @-optc@ and @-optcxx@ option. The flag is 'True' for
-- @-optcxx@.
ghcOptionsCompilerOptions :: [String] -> [(Bool, String)]
ghcOptionsCompilerOptions opts = case opts of
  [] -> []
  opt : rest
    | Just value <- stripPrefix "-optcxx" opt -> argument True value rest
    | Just value <- stripPrefix "-optc" opt -> argument False value rest
    | otherwise -> ghcOptionsCompilerOptions rest
  where
    -- An option with no value in it takes the next option as its value.
    argument isCxx value rest = case (dropEquals value, rest) of
      ("", next : after) -> (isCxx, next) : ghcOptionsCompilerOptions after
      ("", []) -> []
      (attached, _) -> (isCxx, attached) : ghcOptionsCompilerOptions rest
    dropEquals value = fromMaybe value (stripPrefix "=" value)

generatedPathsFileInfo :: FilePath -> FilePath -> FileInfo
generatedPathsFileInfo packageRoot path =
  FileInfo
    { fileInfoPath = path,
      fileInfoName = packageRelativeName packageRoot path,
      fileInfoExtensions = [],
      fileInfoCppOptions = [],
      fileInfoIncludeDirs = [],
      fileInfoLanguage = Nothing,
      fileInfoDependencies = [T.pack "base"],
      fileInfoBuildTools = [],
      fileInfoPreprocessor = Nothing,
      fileInfoC2hsHeader = Nothing,
      fileInfoLiterateFilter = Nothing,
      fileInfoLayoutChecks = CheckLayout,
      fileInfoIgnoreAsserts = Nothing,
      fileInfoUnboxStrictFields = Nothing
    }

-- | Write the @Paths_@ module of a component when the component lists it.
-- The suffix names the component in the unit name, as Cabal does. The
-- platform is the target platform. Its names appear in the directories of
-- the module, so a cross build must not use the platform of the compiler.
generatedPathsFiles :: (OS, Arch) -> FilePath -> Package -> String -> [Text] -> IO [FilePath]
generatedPathsFiles platform packageRoot package componentSuffix moduleNames
  | T.pack moduleName `notElem` moduleNames = pure []
  | otherwise = do
      let path = packageRoot </> ".aihc-autogen" </> moduleNameFilePath (T.pack moduleName) <.> "hs"
          version = packageVersion package
          packageId = unPackageName (packageNameOf package) <> "-" <> showPackageVersion
          showPackageVersion = T.unpack (Cabal.renderVersion version)
      createDirectoryIfMissing True (takeDirectory path)
      writeGeneratedFile
        path
        ( generatePathsModule
            platform
            compilerMajorMinor
            (unPackageName (packageNameOf package))
            version
            (packageId <> componentSuffix)
        )
      pure [path]
  where
    moduleName = pathsModuleName (unPackageName (packageNameOf package))
    compilerMajorMinor =
      case releaseCompilerVersion emulatedGhc of
        major : minor : _ -> (major, minor)
        major : _ -> (major, 0)
        [] -> (0, 0)

-- | Write a generated source file. Two builds of one process can generate
-- the same file at the same time, for example the nested builds of two
-- splices, and a build can read the file while a different build writes
-- it. Thus a file with the same contents stays, and a new file goes to a
-- temporary file in the same directory that a rename puts in place.
writeGeneratedFile :: FilePath -> String -> IO ()
writeGeneratedFile path contents = do
  let bytes = TE.encodeUtf8 (T.pack contents)
  exists <- doesFileExist path
  current <- if exists then Just <$> BS.readFile path else pure Nothing
  when (current /= Just bytes) $
    bracket (openBinaryTempFileWithDefaultPermissions (takeDirectory path) (takeFileName path <> ".tmp")) (\(temporary, handle) -> hClose handle >> removeIfPresent temporary) $ \(temporary, handle) -> do
      BS.hPut handle bytes
      hClose handle
      renameFile temporary path
  where
    removeIfPresent temporary = do
      present <- doesFileExist temporary
      when present (removeFile temporary)

-- | What closes the conditions of a Cabal file: the platform the package is
-- built for and the flags the plan decided. Flags the plan did not decide
-- take their defaults.
data BuildContext = BuildContext
  { contextOs :: !OS,
    contextArch :: !Arch,
    -- | The flags the dependency plan decided for the package, on top of
    -- the defaults and the target's overrides.
    contextFlags :: !FlagAssignment,
    -- | The sub-libraries of the package that other packages of the plan
    -- or the selected test suites of the package depend on. An install builds them in addition to the sub-libraries
    -- that the main library and the executables use.
    contextSubLibraries :: !(Set.Set Text)
  }
  deriving (Eq, Show)

-- | The target platform of a build context.
contextPlatform :: BuildContext -> (OS, Arch)
contextPlatform context = (contextOs context, contextArch context)

-- | The host platform with every flag at its default.
hostBuildContext :: BuildContext
hostBuildContext = buildContextFor buildOS buildArch

-- | One platform with every flag at its default.
buildContextFor :: OS -> Arch -> BuildContext
buildContextFor os arch = BuildContext os arch (mkFlagAssignment []) Set.empty

-- | Evaluate cabal conditions using the emulated compiler and default flag values.
conditionEvaluator :: Package -> Condition -> Bool
conditionEvaluator = conditionEvaluatorIn hostBuildContext

-- | Evaluate cabal conditions for one OS and architecture.
conditionEvaluatorFor :: Package -> OS -> Arch -> Condition -> Bool
conditionEvaluatorFor package os arch = conditionEvaluatorIn (buildContextFor os arch) package

-- | The value of every flag of a package under a build context: the
-- default, unless the target overrides it or the context decided it.
packageFlagAssignment :: BuildContext -> Package -> Map.Map FlagName Bool
packageFlagAssignment context package =
  Map.unions
    [ Map.fromList (unFlagAssignment (contextFlags context)),
      Map.fromList (targetFlagOverrides (contextArch context) (packageNameOf package)),
      Map.fromList [(flagName flag, flagDefault flag) | flag <- packageFlags package]
    ]

-- | Evaluate cabal conditions under one build context.
--
-- "Aihc.Cabal" compares the names with the aliases of Cabal, so
-- @os(darwin)@ is true on macOS, and @arch(arm64)@ is false, as in Cabal.
conditionEvaluatorIn :: BuildContext -> Package -> Condition -> Bool
conditionEvaluatorIn context package =
  Cabal.evaluateCondition environment (packageFlagAssignment context package)
  where
    -- aihc presents itself as the GHC release in "Aihc.Hackage.Release", the
    -- same one the CPP macros describe; the host compiler is irrelevant.
    environment =
      Cabal.Environment
        { Cabal.targetOS = T.pack (osName (contextOs context)),
          Cabal.targetArch = T.pack (archName (contextArch context)),
          Cabal.compiler = T.pack "ghc",
          Cabal.compilerVersion = versionFromList (releaseCompilerVersion emulatedGhc)
        }

-- | The flags of a package a target sets away from their defaults.
--
-- This list has the few flags that aihc cannot use at their default value.
-- A @--constraint@ on the command line can still change them.
--
-- aihc cannot compile Cmm. On GHC 9.4 and later, @atomic-counter@ adds
-- @cmm-sources@ and defines @USE_CMM@. Then its counter operations are
-- @foreign import prim@ calls into the Cmm file. Thus @no-cmm@ is on for
-- each target, and the package uses its @MutableByteArray#@ routines.
--
-- The other two entries are @text@ on the WebAssembly target.
--
-- The target has a libc but no C++ standard library in its sysroot, and
-- @text@ enables its @cxx-sources@ (the simdutf validator) on every
-- architecture but JavaScript, so @simdutf@ is turned off there.
--
-- @pure-haskell@ replaces the rest of the C routines with Haskell ones.
-- @text@ calls them through @size_t@, which is four bytes on wasm32 while an
-- @Int@ is eight (see 'Aihc.Hackage.Headers.haskellWordBytes'), a combination
-- no GHC platform has. @Data.Text.length@ is
-- @negate . measureOff maxBound@, and @measureOff@ hands that bound to
-- @_hs_text_measure_off@ as a @CSize@: on wasm32 @fromIntegral (maxBound ::
-- Int)@ wraps to @0xffffffff@, the C routine subtracts the characters it
-- measured from it, and the difference is no longer a count, so @length@
-- answers 1 for every non-empty string. The Haskell routines count
-- characters directly and never depend on that bound fitting, so the target
-- takes them.
targetFlagOverrides :: Arch -> PackageName -> [(FlagName, Bool)]
targetFlagOverrides arch name
  | arch == Wasm32 && name == mkPackageName "text" =
      [(mkFlagName "simdutf", False), (mkFlagName "pure-haskell", True)]
  | name == mkPackageName "atomic-counter" = [(mkFlagName "no-cmm", True)]
  | otherwise = []

-- | Collect the data of the active branches of a conditional tree, in
-- source order.
collectCondTreeData :: (Condition -> Bool) -> Conditional a -> [a]
collectCondTreeData evalCond tree =
  unconditionalData : concatMap collectBranch (branches tree)
  where
    unconditionalData = unconditional tree
    collectBranch (Branch cond thenTree elseTree) =
      if evalCond cond
        then collectCondTreeData evalCond thenTree
        else maybe [] (collectCondTreeData evalCond) elseTree

-- | Merge the 'BuildInfo' of all active branches of a conditional tree.
collectMergedBuildInfo :: (Condition -> Bool) -> Conditional BuildInfo -> BuildInfo
collectMergedBuildInfo evalCond =
  foldl mergeBuildInfo emptyBuildInfo . collectCondTreeData evalCond

-- | A component is buildable unless a @buildable: False@ field is active.
isBuildable :: BuildInfo -> Bool
isBuildable = fromMaybe True . buildable

-- | Extract extension names as strings from a 'BuildInfo'.
extractExtensions :: BuildInfo -> [String]
extractExtensions bi = nub (map T.unpack (extensions bi <> legacyExtensions bi))

-- | Extract the default language as a string from a 'BuildInfo'.
extractLanguage :: BuildInfo -> Maybe String
extractLanguage bi = T.unpack <$> defaultLanguage bi

-- | Extract include search directories from a 'BuildInfo'.
extractIncludeDirs :: FilePath -> BuildInfo -> [FilePath]
extractIncludeDirs packageRoot bi =
  nub [packageRoot </> dir | dir <- includeDirs bi]

-- | Extract C source paths from a 'BuildInfo'.
extractCSources :: FilePath -> BuildInfo -> [FilePath]
extractCSources packageRoot bi =
  nub [packageRoot </> path | path <- cSources bi]

-- | Extract C++ source paths from a 'BuildInfo'.
extractCxxSources :: FilePath -> BuildInfo -> [FilePath]
extractCxxSources packageRoot bi =
  nub [packageRoot </> path | path <- cxxSources bi]

-- | The field naming the Lir units of a component. The parser keeps a field
-- it does not know, so the units are listed like @c-sources@ and read from
-- here with the list rules of @c-sources@.
lirSourcesField :: String
lirSourcesField = "x-aihc-lir-sources"

-- | Extract the Lir unit paths from a 'BuildInfo'. The field holds paths
-- separated by whitespace or commas, as @c-sources@ does.
extractLirSources :: Version -> FilePath -> BuildInfo -> Either String [FilePath]
extractLirSources spec packageRoot bi =
  case mapM (fieldPaths spec) (Map.findWithDefault [] (T.pack lirSourcesField) (extraFields bi)) of
    Right paths -> Right (nub [packageRoot </> path | path <- concat paths])
    Left diagnostic -> Left ("Invalid " <> lirSourcesField <> " field: " <> T.unpack (renderDiagnostic diagnostic))

-- | Extract the @extra-libraries@ of a 'BuildInfo'. The parser keeps the
-- field as text. The names are separated by whitespace or commas.
extractExtraLibraries :: Version -> BuildInfo -> Either String [String]
extractExtraLibraries spec bi =
  case mapM (fieldPaths spec) (Map.findWithDefault [] (T.pack "extra-libraries") (extraFields bi)) of
    Right names -> Right (nub (concat names))
    Left diagnostic -> Left ("Invalid extra-libraries field: " <> T.unpack (renderDiagnostic diagnostic))

-- | Extract the C header of the @x-c2hs-header@ field from a 'BuildInfo'.
extractC2hsHeader :: BuildInfo -> Maybe FilePath
extractC2hsHeader bi =
  listToMaybe (concatMap (words . T.unpack . fieldText) (Map.findWithDefault [] (T.pack "x-c2hs-header") (extraFields bi)))

-- | Extract the @ld-options@ of a 'BuildInfo'. The parser keeps the field
-- as text. The options are separated by whitespace.
extractLdOptions :: BuildInfo -> [String]
extractLdOptions bi =
  concatMap (words . T.unpack . fieldText) (Map.findWithDefault [] (T.pack "ld-options") (extraFields bi))

-- | Extract the package names of @pkgconfig-depends@ from a 'BuildInfo'.
-- The field is a list separated by commas. Each item is a package name
-- and, as an option, a version range. Only the names are kept.
extractPkgconfigDepends :: BuildInfo -> [String]
extractPkgconfigDepends bi =
  nub
    [ T.unpack name
    | field <- Map.findWithDefault [] (T.pack "pkgconfig-depends") (extraFields bi),
      item <- T.splitOn (T.pack ",") (fieldText field),
      name : _ <- [T.words item]
    ]

-- | Extract build dependency package names from a 'BuildInfo'.
extractDependencies :: BuildInfo -> [Text]
extractDependencies bi =
  map dependencyPackage (dependencies bi)
