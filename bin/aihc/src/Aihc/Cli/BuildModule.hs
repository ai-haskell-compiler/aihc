{-# LANGUAGE OverloadedStrings #-}

-- | The executable of a main module: the packages that the command line
-- names, and the modules that the main module reaches from the source
-- directories.
module Aihc.Cli.BuildModule
  ( mainModuleExecutable,
    plannedPackage,
    writeEntryModule,
  )
where

import Aihc.Cli.CommandCaches (CommandCaches)
import Aihc.Cli.Install
  ( ExecutableComponent (..),
    entryModuleName,
    entryTopHandlerModule,
    InstalledPackage (..),
    planPackagesChecked,
  )
import Aihc.Cli.Options (BuildOptions (..), PlanOptions (..))
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.Progress (ProgressItem (..), ProgressReporter)
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (PackageName, VersionRange, anyVersion, mkPackageName, parseDependencyString, unPackageName)
import Aihc.Hackage.Unlit (LayoutChecks (..))
import Aihc.PackagePlan (PackagePlan, PlanRequest (..), PlannedPackages (..), canonicalPackageName)
import Aihc.Parser (ParseResult (..), ParserConfig (..), defaultConfig)
import Aihc.Parser.Flat (parseModuleImports)
import Aihc.Parser.Syntax
  ( Extension (ImplicitPrelude),
    ImportDecl (..),
    LanguageEdition (Haskell98Edition),
    effectiveExtensions,
    headerExtensionSettings,
    headerLanguageEdition,
  )
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Parser.Token (readModuleHeaderPragmas)
import Aihc.Resolve (Package (..), PackageId (..))
import Control.Monad (filterM, foldM, unless, when)
import Data.List (nub, nubBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (dropExtension, isRelative, takeDirectory, takeFileName, (</>))

data PackageConstraint = PackageConstraint
  { constraintName :: !Text,
    constraintRange :: !VersionRange
  }

data SourceModule = SourceModule
  { sourcePath :: !FilePath,
    sourceModuleName :: !Text,
    sourceDependencies :: ![SourceDependency]
  }

data SourceDependency = SourceDependency
  { sourceDependencyPackage :: !(Maybe Text),
    sourceDependencyModule :: !Text
  }
  deriving (Eq, Ord, Show)

data InstalledModule = InstalledModule
  { installedModulePackage :: !InstalledPackage,
    installedModuleName :: !Text
  }

type InstalledModuleIndex = Map.Map Text [InstalledModule]

-- | The executable of the main module that the options name, compiled in
-- the given directory. The packages the constraints name are planned
-- here. The modules are found when the packages below the executable are
-- known, because an import of an installed module ends the search.
mainModuleExecutable :: CommandCaches -> ProgressReporter -> BuildOptions -> FilePath -> FilePath -> PlanRequest -> IO ExecutableComponent
mainModuleExecutable caches reporter options sourceRoot outputRoot request = do
  constraints <- mapM parsePackageConstraint (buildPackageConstraints options)
  let goals =
        [ (canonicalPackageName (mkPackageName (T.unpack (constraintName constraint))), constraintRange constraint)
        | constraint <- constraints <> map implicitConstraint ["aihc-base", "aihc-prim"]
        ]
      sourceDirectories = case buildSourceDirectories options of [] -> ["."]; values -> values
  planned <- planPackagesChecked caches (planKeepIncompatible (buildPlanOptions options)) reporter request {requestGoals = goals}
  plans <- mapM (plannedPackage planned . fst) goals
  pure
    ExecutableComponent
      { componentPackage = Package "exe" (PackageId "exe"),
        componentSourceRoot = sourceRoot,
        componentOutputRoot = outputRoot,
        componentDependencies = plans,
        -- A main module has no Cabal stanza. It sees the implicit packages.
        componentHiddenDependencies = Set.empty,
        -- A main module is a file of the user.
        componentWarnings = True,
        -- The executable is named as its file is, with the extension of
        -- the main module removed.
        -- A main module has no Cabal stanza, thus it has no default RTS options.
        componentRuntimeOptions = [],
        -- A main module has no Cabal stanza, thus it has no build tools.
        componentBuildTools = [],
        componentItem = ItemExecutable (T.pack (takeFileName (fromMaybe (dropExtension (buildInput options)) (buildOutput options)))),
        componentInputs = \packages -> do
          let moduleIndex = buildInstalledModuleIndex packages
          sources <- discoverSources sourceDirectories moduleIndex (buildInput options)
          validateInstalledDependencies moduleIndex sources
          let names = sourceName sourceRoot (takeDirectory (buildInput options)) sourceDirectories
          files <- sourceFiles outputRoot names (map (packageManifestName . installedManifest) packages) sources
          pure (files, noCCompileInfo),
        -- The inputs already have each module that the main module reaches.
        componentFindModule = const (pure Nothing)
      }

-- | A main module has no Cabal file, so it has no C inputs.
noCCompileInfo :: HackageCabal.CCompileInfo
noCCompileInfo = HackageCabal.CCompileInfo [] [] [] [] [] [] [] [] [] [] [] [] [] [] [] []

-- | The plan of one package, which the solver must have chosen.
plannedPackage :: PlannedPackages -> PackageName -> IO PackagePlan
plannedPackage planned name =
  maybe
    (ioError (userError ("The dependency plan has no package " <> unPackageName name)))
    pure
    (Map.lookup (canonicalPackageName name) (plannedPlans planned))

implicitConstraint :: Text -> PackageConstraint
implicitConstraint name = PackageConstraint name anyVersion

parsePackageConstraint :: String -> IO PackageConstraint
parsePackageConstraint input =
  case parseDependencyString input of
    Just (name, versionRange) -> pure (PackageConstraint (T.pack (unPackageName name)) versionRange)
    Nothing -> ioError (userError ("Invalid package constraint: " <> input))

buildInstalledModuleIndex :: [InstalledPackage] -> InstalledModuleIndex
buildInstalledModuleIndex packages =
  Map.fromListWith (<>) [(installedModuleName entry, [entry]) | entry <- entries]
  where
    entries =
      [ InstalledModule package name
      | package <- packages,
        name <- packageManifestModules (installedManifest package)
      ]

discoverSources :: [FilePath] -> InstalledModuleIndex -> FilePath -> IO [SourceModule]
discoverSources sourceDirectories moduleIndex mainPath = do
  mainSource <- parseSource mainPath
  unless (sourceModuleName mainSource == "Main") (ioError (userError ("The input file does not define module Main: " <> mainPath)))
  discovered <- visit Map.empty mainSource
  when (Map.member entryModuleName discovered) (ioError (userError ("Source module conflicts with generated module " <> T.unpack entryModuleName)))
  entrySource <- parseSourceText entrySourceName generatedEntryText
  pure (Map.elems discovered <> [entrySource])
  where
    visit found source = do
      let name = sourceModuleName source
      case Map.lookup name found of
        Just previous
          | sourcePath previous == sourcePath source -> pure found
          | otherwise -> ioError (userError ("More than one source file defines module " <> T.unpack name))
        Nothing -> do
          let found' = Map.insert name source found
          foldM visitImport found' (sourceDependencies source)
    visitImport found dependency
      | not (isLocalSourceDependency dependency), Map.member name moduleIndex = pure found
      | isNothing (sourceDependencyPackage dependency), Map.member name moduleIndex = pure found
      | Map.member name found = pure found
      | not (isLocalSourceDependency dependency) = pure found
      | otherwise = do
          path <- findSourceFile sourceDirectories name
          parseSource path >>= visit found
      where
        name = sourceDependencyModule dependency

generatedEntryText :: Text
generatedEntryText = entryModuleText "Main"

-- | The name the generated entry module has among the discovered sources,
-- which have a file each. The entry is written with the other sources.
entrySourceName :: FilePath
entrySourceName = "<aihc-entry>"

-- | The generated module that starts an executable with the function
-- @main@ of its main module.
entryModuleText :: Text -> Text
entryModuleText mainModule =
  T.unlines
    [ "{-# LANGUAGE NoImplicitPrelude #-}",
      "module " <> entryModuleName <> " where",
      "import qualified " <> mainModule,
      "import " <> entryTopHandlerModule <> " (runEntryIO)",
      "entry = runEntryIO " <> mainModule <> ".main"
    ]

validateInstalledDependencies :: InstalledModuleIndex -> [SourceModule] -> IO ()
validateInstalledDependencies moduleIndex sources = mapM_ validateDependency externalDependencies
  where
    localNames = Set.fromList (map sourceModuleName sources)
    externalDependencies =
      nub
        [ dependency
        | source <- sources,
          dependency <- sourceDependencies source,
          not (isLocalSourceDependency dependency)
            || sourceDependencyModule dependency `Set.notMember` localNames
        ]
    validateDependency dependency =
      case matchingModules dependency of
        [] ->
          ioError
            ( userError
                ( "Required installed module not found: "
                    <> maybe "" ((<> ":") . T.unpack) (sourceDependencyPackage dependency)
                    <> T.unpack (sourceDependencyModule dependency)
                )
            )
        [_] -> pure ()
        _ -> ioError (userError ("Ambiguous installed module: " <> T.unpack (sourceDependencyModule dependency)))
    matchingModules dependency =
      nubBy (\left right -> origin left == origin right) selected
      where
        selected = case sourceDependencyPackage dependency of
          Nothing -> candidates
          Just packageName' ->
            filter
              ((== packageName') . packageManifestName . installedManifest . installedModulePackage)
              candidates
        candidates = Map.findWithDefault [] (sourceDependencyModule dependency) moduleIndex
        origin entry =
          let manifest = installedManifest (installedModulePackage entry)
              name = installedModuleName entry
           in Map.findWithDefault (packageManifestUnitId manifest, name) name (packageManifestReexports manifest)

-- | The source files of the executable: the modules the main module
-- reaches, and the generated entry module.
sourceFiles :: FilePath -> (FilePath -> FilePath) -> [Text] -> [SourceModule] -> IO [HackageCabal.FileInfo]
sourceFiles outputRoot names dependencyNames sources = do
  entry <- writeEntryModule outputRoot "Main" dependencyNames
  pure ([sourceFileInfo dependencyNames (sourcePath source) (names (sourcePath source)) | source <- sources, sourcePath source /= entrySourceName] <> [entry])

-- | The name of a source file of a main module in the compiler output. The
-- name must not depend on the directory of the build, so it is never a
-- full path. A relative path stays as the command line gives it. A full
-- path is made relative to the working directory, to the directory of the
-- main module, or to the source directory that has the file, in that order.
sourceName :: FilePath -> FilePath -> [FilePath] -> FilePath -> FilePath
sourceName currentDirectory mainDirectory sourceDirectories path =
  case [relative | root <- roots, let relative = HackageCabal.packageRelativeName root path, isRelative relative] of
    relative : _ -> relative
    [] -> takeFileName path
  where
    roots = [currentDirectory, currentDirectory </> mainDirectory] <> map (currentDirectory </>) sourceDirectories

-- | Describe a source file the way the Cabal file of a package describes
-- the sources of an executable.
sourceFileInfo :: [Text] -> FilePath -> FilePath -> HackageCabal.FileInfo
sourceFileInfo dependencyNames path name =
  HackageCabal.FileInfo
    { HackageCabal.fileInfoPath = path,
      HackageCabal.fileInfoName = name,
      HackageCabal.fileInfoExtensions = [],
      HackageCabal.fileInfoCppOptions = [],
      HackageCabal.fileInfoIncludeDirs = [],
      HackageCabal.fileInfoLanguage = Nothing,
      HackageCabal.fileInfoDependencies = dependencyNames,
      HackageCabal.fileInfoBuildTools = [],
      HackageCabal.fileInfoPreprocessor = Nothing,
      HackageCabal.fileInfoC2hsHeader = Nothing,
      HackageCabal.fileInfoLiterateFilter = Nothing,
      HackageCabal.fileInfoLayoutChecks = CheckLayout,
      HackageCabal.fileInfoIgnoreAsserts = Nothing,
      HackageCabal.fileInfoUnboxStrictFields = Nothing
    }

-- | Write the generated entry module of an executable and describe it the
-- way the Cabal file describes the executable's own sources. The entry
-- calls the function @main@ of the main module.
writeEntryModule :: FilePath -> Text -> [Text] -> IO HackageCabal.FileInfo
writeEntryModule outputRoot mainModule dependencyNames = do
  let path = outputRoot </> "generated" </> "Aihc" </> "Entry.hs"
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path (entryModuleText mainModule)
  -- The entry module is named without the output directory, which can be
  -- anywhere.
  pure (sourceFileInfo dependencyNames path ("Aihc" </> "Entry.hs"))

findSourceFile :: [FilePath] -> Text -> IO FilePath
findSourceFile directories name = do
  let relative = foldl (</>) "" (map T.unpack (T.splitOn "." name)) <> ".hs"
      candidates = map (</> relative) directories
  matches <- filterM doesFileExist candidates
  case matches of
    [path] -> pure path
    [] -> ioError (userError ("Source module not found: " <> T.unpack name))
    _ -> ioError (userError ("More than one source file provides module " <> T.unpack name))

parseSource :: FilePath -> IO SourceModule
parseSource path = TIO.readFile path >>= parseSourceText path

parseSourceText :: FilePath -> Text -> IO SourceModule
parseSourceText path source = do
  let extensions = sourceExtensions source
      -- CPP does not run here. The parse of the imports stops at the first
      -- line that is not an import, such as a CPP directive. Thus, an import
      -- that a CPP condition removes is not a dependency.
      (header, imports) =
        case parseModuleImports (parserConfig path source) source of
          ParseOk parsed -> parsed
          ParseErr _ -> (Nothing, [])
      name = maybe "Main" Syntax.moduleHeadName header
      dependencies =
        nub
          ( map importDependency imports
              <> implicitSourceDependencies "exe" extensions
          )
  pure
    SourceModule
      { sourcePath = path,
        sourceModuleName = name,
        sourceDependencies = dependencies
      }

importDependency :: ImportDecl -> SourceDependency
importDependency importDecl =
  SourceDependency
    { sourceDependencyPackage = importDeclPackage importDecl,
      sourceDependencyModule = importDeclModule importDecl
    }

implicitSourceDependencies :: Text -> [Extension] -> [SourceDependency]
implicitSourceDependencies currentPackage extensions =
  compilerDependencies
    <> [ SourceDependency (Just "aihc-base") "Prelude"
       | currentPackage /= "aihc-base",
         ImplicitPrelude `elem` extensions
       ]

compilerDependencies :: [SourceDependency]
compilerDependencies =
  [ SourceDependency (Just "aihc-prim") "GHC.Types",
    SourceDependency (Just "aihc-prim") "GHC.CString",
    SourceDependency (Just "aihc-prim") "GHC.Prim.Base",
    SourceDependency (Just "aihc-prim") "GHC.Prim.Enum",
    SourceDependency (Just "aihc-prim") "GHC.Classes",
    SourceDependency (Just "aihc-prim") "GHC.Prim.Num",
    SourceDependency (Just "aihc-prim") "GHC.Prim.MonadFail",
    SourceDependency (Just "aihc-prim") "GHC.Prim.MonadFix",
    SourceDependency (Just "aihc-prim") "GHC.Prim.Real",
    SourceDependency (Just "aihc-prim") "GHC.Prim.String"
  ]

isLocalSourceDependency :: SourceDependency -> Bool
isLocalSourceDependency dependency =
  isNothing (sourceDependencyPackage dependency)
    || sourceDependencyPackage dependency == Just "this"

parserConfig :: FilePath -> Text -> ParserConfig
parserConfig path source =
  defaultConfig
    { parserSourceName = path,
      parserExtensions = sourceExtensions source
    }

sourceExtensions :: Text -> [Extension]
sourceExtensions source = effectiveExtensions language (headerExtensionSettings header)
  where
    header = readModuleHeaderPragmas source
    language = fromMaybe Haskell98Edition (headerLanguageEdition header)
