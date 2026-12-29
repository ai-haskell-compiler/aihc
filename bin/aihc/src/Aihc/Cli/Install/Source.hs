-- | The source modules of a package: their parse, their units, their imports,
-- and the diagnostics of the front end.
module Aihc.Cli.Install.Source
  ( byModuleFromList,
    ownModules,
    byModuleUnions,
    byModuleLookupName,
    dependencyInputs,
    primKinds,
    packagePrimIdentity,
    dependencyPrimIdentity,
    externalModuleKeys,
    withWiredModules,
    importSelects,
    importCanBeLocal,
    ImportedModules (..),
    findImportedModules,
    importedModuleFacts,
    importedModuleExports,
    unitBuiltins,
    externalTypedFacts,
    externalTypedDigests,
    parseSource,
    takeUnitBootUnits,
    unitSourceHashes,
    unitUnboxStrictFields,
    sourceModuleUnits,
    sourceModuleUnitsWithReexports,
    renderResolveErrors,
    renderFrontendFailure,
    loadExcerptSources,
    excerptSourceLoader,
    renderTypeErrors,
    renderWarnings,
    renderTypeErrorKind,
    takePackageModuleUnits,
    sourceDependencyNames,
    sourceDependencies,
    sourceLocalDependencyNames,
    moduleUsesImplicitPrelude,
    selectInstanceProviders,
    builtinFunctionScope,
    moduleTypeInterface,
    typeLiteralKindTyCons,
    typeLiteralSupportTerms,
    addReferencedFacts,
    writeTypeArtifact,
    unitUniqueBase,
    isPrivateValue,
    noTypeDigests,
    writeArtifact,
    readTypeArtifactFile,
  )
where

import Aihc.Doc.Table (moduleDocs)
import Aihc.Cli.ArtifactFile (readArtifactFile, writeArtifactFile, writeModuleArtifact)
import Aihc.Cli.BuildStamp (TypeDigests (..))
import Aihc.Cli.InterfaceTyCons (classInfoTyCons, dataTypeInfoTyCons, interfaceNonTermRootTyCons, interfaceTermTyCons, tyConInfoTyCons, typeSchemeTyCons, typeTyCons)
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    ModuleProvider,
    ResolvedModuleFacts (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    moduleNameDirectory,
    providerPackagesOf,
    providerWiredModules,
    resolvedModules,
    ResolvedModules (..),
    WiredModules (..),
    providerResolvedOf,
    providerTyped,
    providerTypedDigests,
  )
import Aihc.Cli.PackageManifest (PackageManifest (..))
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), encodeResolveArtifactParts)
import Aihc.Cli.Warning (Warning (..), WarningAction (..))
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact, encodeTypeArtifactParts)
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Preprocessor (moduleIgnoreAsserts, moduleUnboxStrictFields, moduleWarningOptions)
import Aihc.PackagePlan (DependencyVersions)
import Aihc.PackagePlan.Diagnostic (Diagnostic, DiagnosticSourceMap, isCppWarning, renderHumanDiagnostic)
import Aihc.PackagePlan.Source (ParsedInterfaceFile (..), bootFileInfo, moduleDepsDigest, interfaceParserConfig, parseInterfaceBytes, ParsedDeclarations (..), parseInterfaceDeclarations)
import Aihc.Parser.Syntax (Extension (ImplicitPrelude), ImportDecl (..), Module)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Prim.Wiring (builtinFunctionModules, primTcWiring)
import Aihc.Resolve
  ( Builtins,
    Entity (..),
    GlobalName (..),
    Located (..),
    ModuleExports,
    ModuleKey (..),
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    PreparedUnit,
    ResolutionNamespace (..),
    ResolveError (..),
    SourceLocation (..),
    builtins,
    exportedTerms,
    exportedTypes,
    lookupModuleExport,
    moduleExportKeys,
    sharedModuleExports,
    mkModuleSource,
    modulesInPackage,
    preparedBuiltins,
    spanLocation,
  )
import Aihc.Tc
  ( CompleteSet (..),
    ClassInfo (..),
    termKeysNamed,
    DataConFieldInfo (..),
    DataConInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    InstanceInfo (..),
    TcDiagnostic (..),
    TcErrorKind (..),
    TcInterface (..),
    TcKinds,
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    emptyTcInterface,
    mkTcKinds,
    renderFunDepNames,
    renderPred,
    renderTcType,
    tyConKey,
  )
import Aihc.Tc.Types (TyCon, kindsCharTyCon, kindsNaturalTyCon, kindsSymbolTyCon, tyConModuleName, tyConName, tyConNamespace, tyConPackageId)
import Aihc.Util.Occurrences qualified as Occurrences
import Control.DeepSeq (force)
import Control.Exception (evaluate, try)
import Control.Monad (forM, unless)
import Data.Array (Array, array, listArray, (!))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (digitToInt, isAlpha, isUpper)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Foldable (toList)
import Data.Graph (scc)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (foldl', intercalate, nub, nubBy, partition, sortOn)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Foreign qualified as Text.Foreign
import GHC.IO.Exception (IOException (..))
import Numeric.Natural (Natural)
import System.FilePath (takeExtension, (</>))
import Aihc.Cli.Install.Types
  ( ByModule,
    InstalledPackage (..),
    SourceBoot (..),
    LoadedModule (..),
    SourceModule (..),
    SourceUnit (..),
    UnitId (..),
    sourceName,
    stableHash,
    wiredTypeModules,
    wiredInterfaceModules,
  )

byModuleFromList :: [(ModuleKey, value)] -> ByModule value
byModuleFromList entries =
  MonoidMap.fromList
    [(name, Map.singleton package value) | (ModuleKey package name, value) <- entries]

-- | The facts of the modules of one package.
ownModules :: Package -> Map.Map Text value -> ByModule value
ownModules package = MonoidMap.fromMapWith (Map.singleton package)

-- | Left-biased, as 'Map.union' is: where two maps hold a fact for the same
-- module of the same package, the left one wins.
byModuleUnions :: [ByModule value] -> ByModule value
byModuleUnions = mconcat

-- | The fact of the module of that name in each package that holds one.
byModuleLookupName :: Text -> ByModule value -> [(Package, value)]
byModuleLookupName name = Map.toList . MonoidMap.get name

-- | The stamp inputs of a unit for the digests of the modules it imports
-- from outside itself, one for each package that holds such a module.
dependencyInputs :: Text -> Package -> [Text] -> [(Maybe Text, Text)] -> ByModule Text -> [(Text, Text)]
dependencyInputs label own unitNames dependencies digests =
  nub
    [ (label <> packageIdText (packageId package) <> ":" <> name, digest)
    | dependency@(_, name) <- dependencies,
      (package, digest) <- byModuleLookupName name digests,
      importSelects own unitNames dependency package
    ]

-- | The kind vocabulary of the aihc core libraries, given the identity of
-- the primitive package.
primKinds :: PackageId -> TcKinds
primKinds = mkTcKinds . primTcWiring

packagePrimIdentity :: Package -> ModuleExports -> PackageId
packagePrimIdentity resolvePackage dependencyExports =
  fromMaybe (PackageId "aihc-prim") $
    if packageName resolvePackage == "aihc-prim"
      then Just (packageId resolvePackage)
      else
        listToMaybe
          [ dependencyIdentity
          | ModuleKey (Package dependencyName dependencyIdentity) _ <- moduleExportKeys dependencyExports,
            dependencyName == "aihc-prim"
          ]

-- | The identity of the primitive package among the dependencies of a
-- package, as 'packagePrimIdentity' finds it among the exports.
dependencyPrimIdentity :: Package -> [InstalledPackage] -> PackageId
dependencyPrimIdentity resolvePackage dependencies =
  fromMaybe (PackageId "aihc-prim") $
    if packageName resolvePackage == "aihc-prim"
      then Just (packageId resolvePackage)
      else
        listToMaybe
          [ PackageId (packageManifestUnitId (installedManifest dependency))
          | dependency <- dependencies,
            installedName dependency == "aihc-prim"
          ]

-- | The imports of a unit without duplicates, with the modules that the
-- compiler uses itself. Almost all of the result is these modules, thus the
-- function searches only the imports.
withWiredModules :: [(Maybe Text, Text)] -> [(Maybe Text, Text)]
withWiredModules imports = own <> filter (`Set.notMember` Set.fromList own) wiredDependencies
  where
    own = nubOrd imports

wiredDependencies :: [(Maybe Text, Text)]
wiredDependencies = nubOrd [(Nothing, name) | name <- wiredInterfaceModules]

wiredModuleNames :: Set.Set Text
wiredModuleNames = Set.fromList wiredInterfaceModules

-- | The keys of the modules a unit imports from the dependency packages:
-- every package that exposes a module of an imported name, since the
-- resolver sees them all and decides between them. An import with a
-- package qualifier takes only the module of that package.
externalModuleKeys :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> [ModuleKey]
externalModuleKeys provider own unitNames dependencies =
  -- The dependencies have no duplicates. Thus, only an import with a
  -- package qualifier can give a key that a different import also gives.
  (if any (isJust . fst) dependencies then nubOrdOn (\(ModuleKey package name) -> (name, package)) else id)
    [ ModuleKey package name
    | dependency@(_, name) <- dependencies,
      package <- providerPackagesOf provider name,
      importSelects own unitNames dependency package
    ]

-- | Whether an import of a unit can take its module from a package
-- outside the unit. An import without a package qualifier takes a module
-- of the unit when the unit has one of that name. An import with the
-- qualifier of a different package takes only the module of that
-- package, also when the unit has a module of the same name.
importSelects :: Package -> [Text] -> (Maybe Text, Text) -> Package -> Bool
importSelects own unitNames (qualifier, name) package =
  case qualifier of
    Just requested
      | not (importCanBeLocal (packageName own) qualifier) -> packageName package == requested
    _ -> name `notElem` unitNames

-- | Whether an import can name a module of the package itself: it has no
-- package qualifier, the qualifier @this@, or the name of the package.
importCanBeLocal :: Text -> Maybe Text -> Bool
importCanBeLocal ownName qualifier =
  case qualifier of
    Nothing -> True
    Just "this" -> True
    Just requested -> requested == ownName

-- | The modules of the dependency packages that a unit can see.
data ImportedModules = ImportedModules
  { -- | The modules that the unit imports.
    importedModulesOwn :: !ResolvedModules,
    -- | The other modules that the compiler uses itself, if the units of
    -- the package share them.
    importedModulesWired :: !(Maybe WiredModules)
  }

importedModuleFacts :: ImportedModules -> [(ModuleKey, ResolvedModuleFacts)]
importedModuleFacts (ImportedModules own wired) = resolvedModulesFacts own <> foldMap (resolvedModulesFacts . wiredModulesFound) wired

importedModuleExports :: ImportedModules -> ModuleExports
importedModuleExports (ImportedModules own wired) = resolvedModulesExports own <> foldMap (resolvedModulesExports . wiredModulesFound) wired

-- | The builtins of a prepared unit of the package. The names are the
-- modules of the package that the unit can see.
--
-- The units that share the wired modules also share their builtins. Then the
-- compiler finds each builtin one time for the package. A module of the
-- package with the name of a wired module can hide the wired module, thus
-- the unit finds its own builtins.
unitBuiltins :: Package -> [Text] -> ImportedModules -> PreparedUnit -> Builtins
unitBuiltins package names imported prepared =
  case importedModulesWired imported of
    Just wired | not (any (`Set.member` wiredModuleNames) names) -> wiredModulesBuiltins wired
    _ -> preparedBuiltins package builtinFunctionModules prepared

-- | The modules of the dependency packages that a unit with the given
-- imports can see. The exports of a module are read when the unit first
-- needs them, if no unit read them before.
findImportedModules :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO ImportedModules
findImportedModules provider own unitNames imports
  -- A module of the unit can hide a wired module, and an import with a
  -- package qualifier can name one. Then the unit cannot share them.
  | any (isJust . fst) imports || any (`Set.member` wiredModuleNames) unitNames =
      (`ImportedModules` Nothing) <$> found (withWiredModules imports)
  | otherwise =
      ImportedModules
        <$> found (nubOrd (filter ((`Set.notMember` wiredModuleNames) . snd) imports))
        <*> (Just <$> providerWiredModules provider (wiredModules <$> found wiredDependencies))
  where
    found = fmap (resolvedModules provider) . externalResolvedFacts provider own unitNames
    wiredModules modules =
      WiredModules
        modules {resolvedModulesExports = sharedModuleExports (resolvedModulesExports modules)}
        (builtins own (resolvedModulesExports modules) builtinFunctionModules)

-- | The resolve facts of the modules a unit imports from the dependency
-- packages.
--
-- The dependencies must have no duplicates.
externalResolvedFacts :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, ResolvedModuleFacts)]
externalResolvedFacts provider own unitNames dependencies =
  forM found $ \(key, facts) -> (,) key <$> facts
  where
    -- See 'externalModuleKeys'. One search gives the packages and the facts.
    found =
      (if any (isJust . fst) dependencies then nubOrdOn (\(ModuleKey package name, _) -> (name, package)) else id)
        [ (ModuleKey package name, facts)
        | dependency@(_, name) <- dependencies,
          (package, facts) <- providerResolvedOf provider name,
          importSelects own unitNames dependency package
        ]

-- | The type facts of the modules a unit imports from the dependency
-- packages.
externalTypedFacts :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, TypedModuleFacts)]
externalTypedFacts provider own unitNames dependencies =
  forM (externalModuleKeys provider own unitNames dependencies) $ \key ->
    (,) key <$> providerTyped provider key

-- | The digests of the type facts of the modules a unit imports from the
-- dependency packages. The query reads no facts.
externalTypedDigests :: ModuleProvider -> Package -> [Text] -> [(Maybe Text, Text)] -> IO [(ModuleKey, TypedModuleDigests)]
externalTypedDigests provider own unitNames dependencies =
  forM (externalModuleKeys provider own unitNames dependencies) $ \key ->
    (,) key <$> providerTypedDigests provider key

-- | Parse a module: its header fields, its tree, and the text after CPP.
-- The declarations of the tree are suspended until a caller demands them. A
-- caller that wants to keep a tree uses 'sourceModuleLoad'. The first
-- argument shows the CPP warnings.
parseSource :: (String -> IO ()) -> FilePath -> FilePath -> DependencyVersions -> HackageCabal.FileInfo -> IO (SourceModule, Module, Text)
parseSource warn headerDir root versions fileInfo = do
  bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
  ParsedInterfaceFile
    { parsedFilePath = path,
      parsedFileModuleName = headerName,
      parsedFileImports = importDecls,
      parsedFileModule = modu,
      parsedFileLiterateDiagnostics = literateDiagnostics,
      parsedFileCppDiagnostics = cppDiagnostics,
      parsedFileExtensions = extensions,
      parsedFileSource = sourceText,
      parsedFileDeps = deps
    } <-
    parseInterfaceBytes headerDir root versions fileInfo bytes
  let (cppWarnings, cppErrors) = partition isCppWarning cppDiagnostics
  mapM_ (warn . renderHumanDiagnostic) cppWarnings
  unless (null cppErrors) $
    ioError (userError ("Preprocess failed:\n" <> concatMap renderHumanDiagnostic cppErrors))
  -- The effective extensions of the module: the cabal default extensions,
  -- the language edition and the module's own pragmas folded into one set.
  -- Name resolution and the type checker take that set as data, so neither
  -- reads the pragmas again.
  let name = fromMaybe "Main" headerName
  -- The header fields are forced in full. A lazy tail would keep the tree
  -- after the resolve task took it.
  imports <- evaluate (force [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- importDecls])
  sourceImports <- evaluate (force [importDeclModule importDecl | importDecl <- importDecls, isJust (importDeclSourcePragma importDecl)])
  boot <- bootFileInfo root fileInfo >>= traverse (parseBoot warn headerDir root versions name)
  bootDiagnostics <- evaluate (force (foldMap snd boot))
  _ <- evaluate (force literateDiagnostics)
  -- GHC reads the OPTIONS_GHC pragmas before CPP, because CPP can put
  -- line markers before them. A literate file has its pragmas in code
  -- lines, thus the text after the unlit pass is the source of its
  -- pragmas. The choice is forced now, so the module does not keep the
  -- bytes of the file.
  let pragmaText
        | takeExtension (HackageCabal.fileInfoPath fileInfo) == ".lhs" = sourceText
        | otherwise = TE.decodeUtf8With lenientDecode bytes
  ignoreAsserts <- evaluate (force (moduleIgnoreAsserts (HackageCabal.fileInfoIgnoreAsserts fileInfo) pragmaText))
  unboxStrictFields <- evaluate (moduleUnboxStrictFields (HackageCabal.fileInfoUnboxStrictFields fileInfo) pragmaText)
  warningOptions <- evaluate (force (moduleWarningOptions pragmaText))
  let fileName = HackageCabal.fileInfoName fileInfo
      -- The errors and the warnings share the suspended parse with the tree.
      -- Forced now, they do not keep the tree after its last use. The fields
      -- of a warning and of a location are strict, so the evaluation of each
      -- pair is sufficient.
      --
      -- Each load gives a new source. Thus, the module does not keep the
      -- source map after the last use of the tree.
      load = do
        let parsed = parseInterfaceDeclarations fileName extensions sourceText
            warnings = parsedDeclarationsWarnings parsed
        errors <- evaluate (force (parsedDeclarationsErrors parsed))
        evaluate (foldr (\(at, warning) rest -> foldr seq () at `seq` warning `seq` rest) () warnings)
        tree <- evaluate (parsedDeclarationsModule parsed)
        pure
          LoadedModule
            { loadedModuleTree = tree,
              loadedModuleSource = mkModuleSource (interfaceParserConfig fileName extensions) sourceText,
              loadedModuleDiagnostics = literateDiagnostics <> errors <> bootDiagnostics,
              loadedModuleWarnings = warnings
            }
  -- Built here rather than returned as a thunk: the strict fields below
  -- are what the phases after this one read instead of the parse tree,
  -- and they only run when the record is built. Left to 'pure', the
  -- first read of any of them built every module's -- the digest, the
  -- name, the imports -- on the serial stretch before the task graph.
  source <-
    evaluate
      SourceModule
        { sourceModulePath = path,
          sourceModuleFileName = HackageCabal.fileInfoName fileInfo,
          sourceModuleSize = BS.length bytes,
          sourceModuleParseNs = 0,
          sourceModuleTextSize = Text.Foreign.lengthWord8 sourceText,
          sourceModuleTokens = 0,
          sourceModuleHash = moduleDepsDigest deps,
          sourceModuleLoad = load,
          sourceModuleName = name,
          sourceModuleDirectory = moduleNameDirectory name,
          sourceModuleImports = imports,
          sourceModuleSourceImports = sourceImports,
          sourceModuleBoot = (\(file, _) -> file {sourceBootUnboxStrictFields = unboxStrictFields}) <$> boot,
          sourceModuleImportedBoots = [],
          sourceModuleExtensions = extensions,
          sourceModuleIgnoreAsserts = ignoreAsserts,
          sourceModuleUnboxStrictFields = unboxStrictFields,
          sourceModuleWarningOptions = warningOptions,
          sourceModuleDocs = moduleDocs (HackageCabal.fileInfoName fileInfo) extensions sourceText . spanLocation,
          sourceModuleSpliceRequest = Nothing
        }
  pure (source, modu, sourceText)

-- | Parse the boot file of a module: the boot file record and the parse
-- diagnostics of the boot file. The last argument is the name of the
-- module. The first argument shows the CPP warnings.
parseBoot :: (String -> IO ()) -> FilePath -> FilePath -> DependencyVersions -> Text -> HackageCabal.FileInfo -> IO (SourceBoot, [Diagnostic])
parseBoot warn headerDir root versions name fileInfo = do
  bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
  ParsedInterfaceFile
    { parsedFileImports = importDecls,
      parsedFileParseDiagnostics = parseDiagnostics,
      parsedFileCppDiagnostics = cppDiagnostics,
      parsedFileExtensions = extensions,
      parsedFileDeps = deps
    } <-
    parseInterfaceBytes headerDir root versions fileInfo bytes
  let (cppWarnings, cppErrors) = partition isCppWarning cppDiagnostics
  mapM_ (warn . renderHumanDiagnostic) cppWarnings
  unless (null cppErrors) $
    ioError (userError ("Preprocess failed:\n" <> concatMap renderHumanDiagnostic cppErrors))
  let imports = [(importDeclPackage importDecl, importDeclModule importDecl) | importDecl <- importDecls]
      sourceImports = [importDeclModule importDecl | importDecl <- importDecls, isJust (importDeclSourcePragma importDecl)]
      implicitPrelude = [(Nothing, "Prelude") | ImplicitPrelude `elem` extensions]
  boot <-
    evaluate
      SourceBoot
        { sourceBootModuleName = name,
          sourceBootFileName = HackageCabal.fileInfoName fileInfo,
          sourceBootHash = moduleDepsDigest deps,
          sourceBootImports = imports <> implicitPrelude,
          sourceBootSourceImports = sourceImports,
          sourceBootExtensions = extensions,
          -- The load of the real module sets the choice.
          sourceBootUnboxStrictFields = False,
          sourceBootLoad = do
            parsed <- parseInterfaceBytes headerDir root versions fileInfo bytes
            pure (parsedFileModule parsed, mkModuleSource (interfaceParserConfig (HackageCabal.fileInfoName fileInfo) extensions) (parsedFileSource parsed))
        }
  pure (boot, parseDiagnostics)

-- | Give each module the boot files of the modules of the package that it
-- imports with a SOURCE pragma, and the boot files that these boot files
-- import with a SOURCE pragma. A SOURCE import of a module without a boot
-- file gets no boot file here, and the resolver reports it.
attachImportedBoots :: [SourceModule] -> [SourceModule]
attachImportedBoots sources = map attach sources
  where
    boots = Map.fromList [(sourceModuleName source, boot) | source <- sources, Just boot <- [sourceModuleBoot source]]
    -- The own boot file of the module is checked in its unit, thus the
    -- boot files that it imports are also necessary.
    attach source =
      source
        { sourceModuleImportedBoots =
            closure
              (Set.singleton (sourceModuleName source))
              []
              (sourceModuleSourceImports source <> foldMap sourceBootSourceImports (sourceModuleBoot source))
        }
    closure _ found [] = reverse found
    closure seen found (name : rest)
      | name `Set.member` seen = closure seen found rest
      | Just boot <- Map.lookup name boots = closure (Set.insert name seen) (boot : found) (rest <> sourceBootSourceImports boot)
      | otherwise = closure (Set.insert name seen) found rest

-- | The boot files that the modules of a unit import with a SOURCE pragma,
-- as module units for the resolver.
takeUnitBootUnits :: Package -> [SourceModule] -> IO [ModuleUnit]
takeUnitBootUnits package sources =
  forM (unitBoots sources) $ \boot ->
    (\(modu, source) -> ModuleUnit package (sourceBootExtensions boot) modu mempty [] source) <$> sourceBootLoad boot

-- | The boot files that the modules of a unit import with a SOURCE pragma,
-- and the boot files of the modules of the unit, each one time. The unit
-- checks each module against its own boot file.
unitBoots :: [SourceModule] -> [SourceBoot]
unitBoots sources =
  nubBy
    (\left right -> sourceBootModuleName left == sourceBootModuleName right)
    (concatMap sourceModuleImportedBoots sources <> mapMaybe sourceModuleBoot sources)

-- | The stamp inputs of the source files of a unit: the modules, and the
-- boot files that the modules import. The choice of a boot file about
-- strict fields can come from a pragma of the real module, which is not in
-- the hash of the boot file.
unitSourceHashes :: [SourceModule] -> [(Text, Text)]
unitSourceHashes sources =
  [("source:" <> T.pack (sourceModuleFileName source), sourceModuleHash source) | source <- sources]
    <> [("boot:" <> T.pack (sourceBootFileName boot), sourceBootHash boot) | boot <- unitBoots sources]
    <> [("boot-options:" <> T.pack (sourceBootFileName boot), "unbox-strict-fields") | boot <- unitBoots sources, sourceBootUnboxStrictFields boot]

-- | The modules of a unit, and the boot files that they import, that
-- unpack each strict field that can be unpacked.
unitUnboxStrictFields :: [SourceModule] -> Set.Set Text
unitUnboxStrictFields sources =
  Set.fromList
    ( [sourceModuleName source | source <- sources, sourceModuleUnboxStrictFields source]
        <> [sourceBootModuleName boot | boot <- unitBoots sources, sourceBootUnboxStrictFields boot]
    )

-- | The units of the modules of a package. The argument is the name of
-- the package.
sourceModuleUnits :: Text -> [SourceModule] -> [SourceUnit]
sourceModuleUnits ownName = sourceModuleUnitsWithReexports ownName Map.empty

-- | The units of the modules of a package whose modules see the local
-- aliases in the map. An import of an alias depends on the original
-- module. See 'packageLocalReexports'.
sourceModuleUnitsWithReexports :: Text -> Map.Map Text Text -> [SourceModule] -> [SourceUnit]
sourceModuleUnitsWithReexports ownName reexports parsedSources = withBelow (zipWith makeUnit [0 ..] orderedComponents)
  where
    -- The units come in topological order, thus the units below a unit
    -- have their sets already. A unit comes after the units below it, thus
    -- the largest dependency almost always has the other ones in its set.
    withBelow = reverse . snd . foldl' addBelow (IntMap.empty, [])
    addBelow (known, done) unit =
      let below = foldr addDependency IntSet.empty (sourceUnitDependencies unit)
          addDependency (UnitId dependency) found
            | IntSet.member dependency found = found
            | otherwise = IntSet.insert dependency (IntSet.union (IntMap.findWithDefault IntSet.empty dependency known) found)
          UnitId identifier = sourceUnitId unit
       in (IntMap.insert identifier below known, unit {sourceUnitBelow = below} : done)
    -- The graph has the position of each module as its name, because a
    -- comparison of two positions is cheaper than one of two names.
    sources = attachImportedBoots parsedSources
    lastSource = length sources - 1
    sourceTable = listArray (0, lastSource) sources
    positions = Map.fromList (zip (map sourceName sources) [0 :: Int ..])
    packageWiredModules = [(name, position) | name <- wiredTypeModules, Just position <- [Map.lookup name positions]]
    -- Only the modules of the package. Most imports name a module of a
    -- different package.
    moduleDependencies source =
      [position | (name, position) <- packageWiredModules, name /= sourceName source]
        <> mapMaybe ((`Map.lookup` positions) . original) (sourceLocalDependencyNames ownName source)
    original name
      | Map.null reexports = name
      | otherwise = Map.findWithDefault name name reexports
    dependencyTable = listArray (0, lastSource) (map moduleDependencies sources) :: Array Int [Int]
    componentPositions = map (sortOn (sourceName . (sourceTable !)) . toList) (scc dependencyTable)
    components = map (map (sourceTable !)) componentPositions
    -- The component of each module.
    componentOf = array (0, lastSource) [(position, index) | (index, component) <- zip [0 ..] componentPositions, position <- component] :: Array Int Int
    componentDependencies =
      IntMap.fromDistinctAscList
        [ (index, IntSet.toAscList (IntSet.delete index (IntSet.fromList [componentOf ! below | position <- component, below <- dependencyTable ! position])))
        | (index, component) <- zip [0 ..] componentPositions
        ]
    -- The modules of a component are in the order of their names.
    componentLabel component = case component of
      source : _ -> sourceName source
      [] -> error "a source component has no module"
    orderedIndices = canonicalTopologicalOrder components componentDependencies componentLabel
    componentTable = IntMap.fromDistinctAscList (zip [0 ..] components)
    orderedComponents = [(index, componentTable IntMap.! index) | index <- orderedIndices]
    orderedIdByOldIndex = IntMap.fromList (zip orderedIndices [0 ..])
    makeUnit order (oldIndex, component) =
      SourceUnit
        { sourceUnitId = UnitId order,
          sourceUnitOrder = order,
          sourceUnitSources = component,
          sourceUnitBelow = IntSet.empty,
          sourceUnitDependencies =
            map UnitId . IntSet.toAscList $
              IntSet.fromList [orderedIdByOldIndex IntMap.! dependency | dependency <- IntMap.findWithDefault [] oldIndex componentDependencies]
        }

-- | The components in dependency order. Of the components that are ready,
-- the one with the smallest label comes first. Each component waits for a
-- number of components, and it is ready when that number is zero. The list
-- of the dependencies of a component names each of them one time.
canonicalTopologicalOrder :: [[SourceModule]] -> IntMap.IntMap [Int] -> ([SourceModule] -> Text) -> [Int]
canonicalTopologicalOrder components dependencies label = go initialWaits initialReady 0 []
  where
    componentCount = length components
    labels = IntMap.fromDistinctAscList (zip [0 ..] (map label components))
    entry index = (labels IntMap.! index, index)
    edges = IntMap.toAscList dependencies
    initialWaits = IntMap.fromDistinctAscList [(index, length below) | (index, below) <- edges]
    dependents = IntMap.fromListWith (<>) [(below, [index]) | (index, belows) <- edges, below <- belows]
    initialReady = Set.fromList [entry index | (index, []) <- edges]
    go waits ready done ordered =
      case Set.minView ready of
        Nothing
          | done == componentCount -> reverse ordered
          | otherwise -> error "source component graph is cyclic"
        Just ((_, index), rest) ->
          let (waits', ready') = foldl' release (waits, rest) (IntMap.findWithDefault [] index dependents)
           in go waits' ready' (done + 1 :: Int) (index : ordered)
    release (waits, ready) index =
      let count = waits IntMap.! index - 1
       in (IntMap.insert index count waits, if count == 0 then Set.insert (entry index) ready else ready)

renderResolveErrors :: DiagnosticSourceMap -> [Located ResolveError] -> String
renderResolveErrors sourceLines errors =
  "Name resolution failed:\n"
    <> intercalate "\n\n" (map (renderResolveError sourceLines) errors)
    <> "\n"

renderResolveError :: DiagnosticSourceMap -> Located ResolveError -> String
renderResolveError sourceLines (Located at (ResolveError _ name namespace message)) =
  case at of
    Nothing ->
      "error: " <> renderResolveMessage message name namespace
    Just location ->
      renderResolveLocation location
        <> ": error: "
        <> renderResolveMessage message name namespace
        <> renderResolveExcerpt sourceLines location

renderResolveLocation :: SourceLocation -> String
renderResolveLocation (SourceLocation sourcePath startLine startColumn _ _) =
  T.unpack sourcePath <> ":" <> show startLine <> ":" <> show startColumn

renderResolveMessage :: String -> Text -> ResolutionNamespace -> String
renderResolveMessage message name namespace
  | message == "unbound" = "unbound " <> renderedNamespace <> " name ‘" <> T.unpack name <> "’"
  | message == "not found" = renderedNamespace <> " ‘" <> T.unpack name <> "’ not found"
  | otherwise = message <> ": " <> renderedNamespace <> " name ‘" <> T.unpack name <> "’"
  where
    renderedNamespace =
      case namespace of
        ResolutionNamespaceTerm -> "term"
        ResolutionNamespaceType -> "type"
        ResolutionNamespaceModule -> "module"

renderResolveExcerpt :: DiagnosticSourceMap -> SourceLocation -> String
renderResolveExcerpt sourceLines location =
  case location of
    SourceLocation sourcePath startLine startColumn endLine endColumn ->
      case Map.lookup startLine (MonoidMap.get (T.unpack sourcePath) sourceLines) of
        Nothing -> ""
        Just sourceLine ->
          let lineNumber = show startLine
              gutterWidth = length lineNumber
              caretStart = max 0 (startColumn - 1)
              caretWidth
                | startLine == endLine = max 1 (endColumn - startColumn)
                | otherwise = max 1 (T.length sourceLine - caretStart)
           in "\n  "
                <> lineNumber
                <> " | "
                <> T.unpack sourceLine
                <> "\n  "
                <> replicate gutterWidth ' '
                <> " | "
                <> replicate caretStart ' '
                <> replicate caretWidth '^'

-- | The report of a failed frontend. The excerpts load the source files
-- again here: nothing keeps the lines of every module in memory for the
-- rare build that needs a few of them.
renderFrontendFailure :: (FilePath -> IO DiagnosticSourceMap) -> [Diagnostic] -> [Located ResolveError] -> [(Text, Located TcDiagnostic)] -> IO String
renderFrontendFailure loadSource parseDiagnostics resolveDiagnostics typeDiagnostics = do
  sourceLines <-
    loadExcerptSources
      loadSource
      (mapMaybe locatedAt resolveDiagnostics <> mapMaybe (locatedAt . snd) typeDiagnostics)
  let sections =
        [renderParseDiagnostics parseDiagnostics | not (null parseDiagnostics)]
          <> [renderResolveErrors sourceLines resolveDiagnostics | not (null resolveDiagnostics)]
          <> [renderTypeErrors sourceLines typeDiagnostics | not (null typeDiagnostics)]
  pure $
    case sections of
      [] -> ""
      _ -> intercalate "\n\n" (map dropFinalNewlines sections) <> "\n"
  where
    dropFinalNewlines = reverse . dropWhile (== '\n') . reverse

-- | The lines of the files of some locations, by file and line.
loadExcerptSources :: (FilePath -> IO DiagnosticSourceMap) -> [SourceLocation] -> IO DiagnosticSourceMap
loadExcerptSources loadSource locations =
  mconcat
    <$> mapM loadSource (nub (map (T.unpack . locationSourceName) locations))

-- | How the excerpts of a package's diagnostics find their lines. A module
-- of the package is read through the preprocessor again, so an excerpt
-- shows the line as the compiler saw it and maps included files back to
-- their own paths, exactly as the parse did. Any other file (a header a
-- span points into) is read as it is. A file that cannot be read gets no
-- excerpt.
--
-- A span names its file relative to the package root, so the loader finds
-- a module by its name and reads any other file under the package root. A
-- preprocessed module keeps the name of its source file, for example a
-- @.hsc@ file, and the spans of the module point into that file. Thus the
-- loader reads that source file and not the generated module.
excerptSourceLoader :: FilePath -> FilePath -> DependencyVersions -> [HackageCabal.FileInfo] -> FilePath -> IO DiagnosticSourceMap
excerptSourceLoader headerDir root versions files name =
  case Map.lookup name fileInfos of
    Just fileInfo -> do
      bytes <- BS.readFile (HackageCabal.fileInfoPath fileInfo)
      parsedFileSourceLines <$> parseInterfaceBytes headerDir root versions fileInfo bytes
    Nothing -> do
      result <- try (BS.readFile (root </> name))
      pure $
        case result of
          Left (_ :: IOException) -> MonoidMap.empty
          Right bytes -> MonoidMap.singleton name (Map.fromList (zip [1 ..] (T.lines (TE.decodeUtf8With lenientDecode bytes))))
  where
    fileInfos =
      Map.fromList
        [ (HackageCabal.fileInfoName fileInfo, fileInfo)
        | fileInfo <- files,
          takeExtension (HackageCabal.fileInfoName fileInfo) == takeExtension (HackageCabal.fileInfoPath fileInfo)
        ]

renderParseDiagnostics :: [Diagnostic] -> String
renderParseDiagnostics diagnostics =
  "Parse failed:\n" <> intercalate "\n" (map renderHumanDiagnostic diagnostics)

renderTypeErrors :: DiagnosticSourceMap -> [(Text, Located TcDiagnostic)] -> String
renderTypeErrors sourceLines diagnostics =
  "Type check failed:\n"
    <> intercalate "\n\n" (map renderTypeError diagnostics)
    <> "\n"
  where
    renderTypeError (label, Located at diagnostic) =
      case at of
        Nothing -> "<unknown location in " <> T.unpack label <> ">: error: " <> renderTypeErrorKind (diagKind diagnostic)
        Just location ->
          renderResolveLocation location
            <> ": error: "
            <> renderTypeErrorKind (diagKind diagnostic)
            <> renderResolveExcerpt sourceLines location

-- | The warnings of a package, one after the other. A warning that the
-- flags make an error names the flag that does so.
renderWarnings :: DiagnosticSourceMap -> [(WarningAction, Warning)] -> String
renderWarnings sourceLines = intercalate "\n\n" . map render
  where
    render (action, warning) =
      location warning
        <> severity action (warningFlag warning)
        <> T.unpack (warningMessage warning)
        <> maybe "" (renderResolveExcerpt sourceLines) (warningLocation warning)
    location warning =
      case warningLocation warning of
        Nothing -> "<unknown location in " <> T.unpack (warningUnit warning) <> ">"
        Just at -> renderResolveLocation at
    severity action flag =
      case (action, flag) of
        (WarningFatal, Just name) -> ": error: [-W" <> T.unpack name <> ", -Werror=" <> T.unpack name <> "] "
        (WarningFatal, Nothing) -> ": error: [-Werror] "
        (_, Just name) -> ": warning: [-W" <> T.unpack name <> "] "
        (_, Nothing) -> ": warning: "

renderTypeErrorKind :: TcErrorKind -> String
renderTypeErrorKind kind =
  case kind of
    UnificationError left right _ _ ->
      "could not match " <> renderTcType left <> " with " <> renderTcType right
    OccursCheckError variable ty ->
      "occurs check failed: " <> renderTcType variable <> " occurs in " <> renderTcType ty
    UnboundVariable name ->
      "unbound variable " <> name
    KindMismatch expected actual ->
      "kind mismatch: expected " <> renderTcType expected <> ", got " <> renderTcType actual
    UnsolvedWanted pred' _ ->
      "unsolved constraint " <> renderPred pred'
    InjectivityLimit limit predicate ->
      "unsolved constraint "
        <> renderPred predicate
        <> ". The injectivity of a type family gave no solution after "
        <> show limit
        <> " steps, which is the limit. If the constraint has a solution, add a type annotation that gives it."
    TopLevelUnliftedBinding name ty ->
      "top-level binding " <> T.unpack name <> " has unlifted type " <> renderTcType ty
    MissingTopLevelSignature name ty ->
      "top-level binding with no type signature: " <> T.unpack name <> " :: " <> renderTcType ty
    RepresentationPolymorphicFunctionArgument name ty ->
      "function argument " <> T.unpack name <> " has type " <> renderTcType ty <> " without a fixed runtime representation"
    FunDepUnknownTyVar className name ->
      "the functional dependency of class " <> T.unpack className <> " names " <> T.unpack name <> ", which is not a parameter of the class"
    InstanceFunDepCoverage predicate determiners determined ->
      "instance " <> renderPred predicate <> " does not determine " <> unwords (map T.unpack determined) <> " from " <> unwords (map T.unpack determiners)
    InstanceFunDepConflict predicate other determiners determined ->
      "instance " <> renderPred predicate <> " conflicts with instance " <> renderPred other <> " under the functional dependency " <> renderFunDepNames determiners determined
    OtherError message ->
      message

-- | Take the parse trees of the modules of a unit, as the later phases take
-- them: each with the extension set that reading its source decided. The
-- first list has what the parse of each module gave. The resolve task of
-- the unit calls this once.
takePackageModuleUnits :: Package -> [SourceModule] -> IO ([LoadedModule], [ModuleUnit])
takePackageModuleUnits package sources = do
  loaded <- mapM sourceModuleLoad sources
  pure (loaded, modulesInPackage package [(loadedModuleTree modu, loadedModuleSource modu, sourceModuleExtensions source) | (source, modu) <- zip sources loaded])

sourceDependencyNames :: SourceModule -> [Text]
sourceDependencyNames = map snd . sourceDependencies

-- | The imports of a module with their package qualifiers, the imports of
-- the boot files that it imports with a SOURCE pragma, the imports of its
-- own boot file, and the implicit Prelude import. The unit of the module
-- calculates the scopes and the facts of these boot files, thus it needs
-- the modules that they import.
--
-- A SOURCE import of a module with a boot file is not a dependency, as in
-- GHC. The importer sees the boot file and not the module. Thus the module
-- graph has no edge for it, and a cycle of modules through a boot file is
-- not one unit.
sourceDependencies :: SourceModule -> [(Maybe Text, Text)]
sourceDependencies source =
  withoutBootImports (sourceModuleSourceImports source) (sourceModuleImports source)
    <> concat [withoutBootImports (sourceBootSourceImports boot) (sourceBootImports boot) | boot <- sourceModuleImportedBoots source <> maybeToList (sourceModuleBoot source)]
    <> [(Nothing, "Prelude") | moduleUsesImplicitPrelude source]
  where
    booted = Set.fromList (map sourceBootModuleName (sourceModuleImportedBoots source))
    -- A SOURCE import of a module without a boot file stays a dependency.
    -- The resolver reports the missing boot file. A module can import the
    -- same module with and without a SOURCE pragma. Then the import without
    -- the pragma stays a dependency, as in GHC.
    withoutBootImports sourceImports imports
      | Set.null booted = imports
      | otherwise =
          [ dependency
          | dependency@(qualifier, name) <- imports,
            not (isNothing qualifier && name `Set.member` booted && MonoidMap.nullKey name (nonSourceImportCounts sourceImports imports))
          ]
    -- The number of times that the module imports each name without a SOURCE
    -- pragma. The list of all imports also has each SOURCE import.
    nonSourceImportCounts ::
      [Text] -> [(Maybe Text, Text)] -> MonoidMap Text (Sum Natural)
    nonSourceImportCounts sourceImports imports =
      allCounts `MonoidMap.monus` sourceCounts
      where
        allCounts = Occurrences.count (map snd imports)
        sourceCounts = Occurrences.count sourceImports

-- | The names of the imports of a module that can name a module of the
-- package itself. The argument is the name of the package.
sourceLocalDependencyNames :: Text -> SourceModule -> [Text]
sourceLocalDependencyNames ownName source =
  [name | (qualifier, name) <- sourceDependencies source, importCanBeLocal ownName qualifier]

moduleUsesImplicitPrelude :: SourceModule -> Bool
moduleUsesImplicitPrelude = elem ImplicitPrelude . sourceModuleExtensions

-- | The instance facts of a dependency, which already carries everything
-- its own modules refer to, so it needs no extra roots.
selectInstanceProviders :: TcInterface -> Set.Set InstanceProvider -> TcInterface
selectInstanceProviders complete providers
  | Set.null providers = emptyTcInterface
  | otherwise =
      addReferencedFacts
        []
        []
        complete
        emptyTcInterface
          { tcInterfaceInstanceMap = Map.filter ((`Set.member` providers) . first PackageId . iiDictOrigin) (tcInterfaceInstanceMap complete),
            tcInterfaceDataFamilyInstanceMap = Map.filter ((`Set.member` providers) . tyConOrigin . dfiiRepresentationTyCon) (tcInterfaceDataFamilyInstanceMap complete),
            tcInterfaceTypeFamilyInstanceMap = Map.filter ((`Set.member` providers) . tfiiOrigin) (tcInterfaceTypeFamilyInstanceMap complete),
            tcInterfaceCompleteSets = Set.filter ((`Set.member` providers) . completeSetOrigin) (tcInterfaceCompleteSets complete),
            tcInterfaceUniqueBound = tcInterfaceUniqueBound complete
          }
  where
    first transform (left, right) = (transform left, right)
    tyConOrigin tyCon = (tyConPackageId tyCon, tyConModuleName tyCon)

-- | The scope of the functions that desugaring reaches without an import.
-- The argument is everything the unit can see, as 'preparedVisibleExports'
-- gives it.
builtinFunctionScope :: Package -> ModuleExports -> Builtins
builtinFunctionScope currentPackage visibleExports =
  builtins currentPackage visibleExports builtinFunctionModules

-- Applied to the unit's interface and no more, this gives a function the
-- unit's modules share, so 'addReferencedFacts' prepares its tables once.
moduleTypeInterface :: TcKinds -> [Entity] -> ModuleExports -> Package -> TcInterface -> SourceModule -> TcInterface
moduleTypeInterface kinds supportTerms exports package interface = go
  where
    addReference = addReferencedFacts (typeLiteralKindTyCons kinds) supportTerms interface
    go source =
      addReference
        interface
          { tcInterfaceTermMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfaceTermMap interface),
            tcInterfaceTyConMap = Map.filter visibleTyCon (tcInterfaceTyConMap interface),
            tcInterfaceDataTypeMap = visibleDataTypes,
            tcInterfaceClassMap = Map.filter visibleClass (tcInterfaceClassMap interface),
            tcInterfaceInstanceMap = Map.filter visibleInstance (tcInterfaceInstanceMap interface),
            tcInterfaceDataFamilyInstanceMap = Map.filter visibleDataFamilyInstance (tcInterfaceDataFamilyInstanceMap interface),
            tcInterfaceTypeFamilyInstanceMap = Map.filter visibleTypeFamilyInstance (tcInterfaceTypeFamilyInstanceMap interface),
            tcInterfacePatSynMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfacePatSynMap interface),
            tcInterfaceForeignImportMap = Map.filterWithKey (\key _ -> visibleTerm key) (tcInterfaceForeignImportMap interface),
            tcInterfaceCompleteSets = Set.filter ((== (packageId package, name)) . completeSetOrigin) (tcInterfaceCompleteSets interface)
          }
      where
        name = sourceModuleName source
        scope = fromMaybe (error "missing resolve scope") (lookupModuleExport (ModuleKey package name) exports)
        scopeTerms = exportedTerms scope
        scopeTypes = exportedTypes scope
        termIdentities = Set.fromList (mapMaybe resolvedIdentity (Map.elems scopeTerms))
        typeIdentities = Set.fromList (mapMaybe resolvedIdentity (Map.elems scopeTypes))
        localIdentity identifier = (packageId package, name, identifier)
        localTyCon tyCon = tyConPackageId tyCon == packageId package && tyConModuleName tyCon == name
        visibleDataTypes = Map.filterWithKey (\key _ -> visibleTypeIdentity key) (tcInterfaceDataTypeMap interface)
        -- The constructors of a visible data type are visible to the
        -- compiler, whether or not the scope names them. A record update
        -- names its fields and not its constructor, and it rebuilds the
        -- constructor that a hidden module defines, as @aeson@ does for
        -- @Options@.
        constructorIdentities =
          Set.fromList
            [ (constructorPackage, constructorModule, dciName constructor)
            | dataType <- Map.elems visibleDataTypes,
              constructor <- dtiConstructors dataType,
              let (constructorPackage, constructorModule) = dciOrigin constructor
            ]
        visibleTerm key = case key of
          EntityGlobal (GlobalName identifier packageId' moduleName' _) ->
            visibleTermIdentity (packageId', moduleName', identifier)
              || (packageId', moduleName', identifier) `Set.member` constructorIdentities
              || any (visibleTermIdentity . (packageId',moduleName',)) (patSynHelperBase identifier)
          EntityLocal {} -> False
          EntitySyntax -> False
        visibleTermIdentity identity@(_, _, identifier) =
          Map.member identifier scopeTerms
            || identity `Set.member` termIdentities
            || identity `Set.member` methodIdentities
            || identity == localIdentity identifier
        -- The methods of a visible class are visible. An instance defines
        -- them, and a derived instance does so when the scope has the class
        -- but not its methods, as after an export of @Show@ without @(..)@.
        methodIdentities =
          Set.fromList
            [ (PackageId packageIdText', moduleName', method)
            | info <- Map.elems (tcInterfaceClassMap interface),
              visibleClass info,
              Just (packageIdText', moduleName') <- [ciOrigin info],
              (method, _) <- ciMethods info
            ]
        -- The matcher and the builder of a visible pattern synonym are visible.
        patSynHelperBase identifier = mapMaybe (`T.stripPrefix` identifier) ["$m", "$b"]
        visibleTyCon info =
          let tyCon = tciTyCon info
              identity = (tyConPackageId tyCon, tyConModuleName tyCon, tciName info)
              (namespaceScope, namespaceIdentities) =
                case tyConNamespace tyCon of
                  ResolutionNamespaceTerm -> (scopeTerms, termIdentities)
                  ResolutionNamespaceType -> (scopeTypes, typeIdentities)
                  ResolutionNamespaceModule -> (Map.empty, Set.empty)
           in Map.member (tciName info) namespaceScope || identity `Set.member` namespaceIdentities || identity == localIdentity (tciName info)
        visibleTypeIdentity (GlobalName identifier packageId' moduleName' namespace) =
          let identity = (packageId', moduleName', identifier)
           in namespace == ResolutionNamespaceType
                && (Map.member identifier scopeTypes || identity `Set.member` typeIdentities || identity == localIdentity identifier)
        visibleClass info =
          case ciOrigin info of
            Just (packageIdText, moduleName') ->
              let identity = (PackageId packageIdText, moduleName', ciName info)
               in Map.member (ciName info) scopeTypes || identity `Set.member` typeIdentities || identity == localIdentity (ciName info)
            Nothing -> False
        visibleInstance info = iiDictOrigin info == (packageIdText (packageId package), name)
        visibleDataFamilyInstance = localTyCon . dfiiRepresentationTyCon
        visibleTypeFamilyInstance info = any localTyCon (typeTyCons (tfiiLeft info) <> typeTyCons (tfiiRight info))
        resolvedIdentity resolved = case resolved of
          EntityGlobal global -> Just (globalNamePackage global, globalNameModule global, globalNameText global)
          _ -> Nothing

-- | The kinds of the type-level literals. A literal names no type
-- constructor of its own, but its kind is one and the desugarer needs that
-- kind's declaration, so every module carries the three.
typeLiteralKindTyCons :: TcKinds -> [TyCon]
typeLiteralKindTyCons kinds =
  [kindsNaturalTyCon kinds, kindsSymbolTyCon kinds, kindsCharTyCon kinds]

-- | The terms and type constructors that the evidence of a defaulted
-- implicit parameter refers to, for each type of such a parameter. They
-- are in the module of that type.
implicitParamHelpers :: [(Text, ([Text], [Text]))]
implicitParamHelpers =
  [ ("CallStack", (["pushCallSite#", "emptyCallStack"], [])),
    ("ExceptionContext", (["emptyExceptionContext"], []))
  ]

-- | The terms that the evidence of a known type-level literal and a large
-- 'Integer' literal are built from. The desugarer writes a call of these
-- whether or not the module names the module they come from.
typeLiteralSupportTerms :: PackageId -> [Entity]
typeLiteralSupportTerms prim =
  [ GlobalTerm prim "GHC.Prim.Natural" "naturalFromInteger#",
    GlobalTerm prim "GHC.Prim.Integer" "integerFromLimbs#"
  ]

-- | Carry into an interface the facts it refers to but does not hold.
-- The selected interface must contain only facts from the complete interface.
--
-- The extra roots are type constructors the module needs that nothing in
-- its own facts names: the kinds of the type-level literals, which a
-- literal refers to without naming.
-- Applying this to the complete interface and no more gives a function the
-- modules of a unit share: they all close over the same facts, and the
-- dependencies of each fact are then found once rather than once per module.
addReferencedFacts :: [TyCon] -> [Entity] -> TcInterface -> TcInterface -> TcInterface
addReferencedFacts extraRoots extraTerms complete = go
  where
    availableTyCons = tcInterfaceTyConMap complete
    availableDataTypes = tcInterfaceDataTypeMap complete
    availableClasses = tcInterfaceClassMap complete
    -- The type constructors that each fact of the complete interface refers
    -- to. The values are thunks, so a fact no module reaches costs its key
    -- alone, and one that many modules reach is walked once for all of them.
    tyConDependencies :: LazyMap.Map GlobalName [TyCon]
    tyConDependencies =
      LazyMap.fromSet
        ( \key ->
            Set.toList
              ( maybe mempty tyConInfoTyCons (Map.lookup key availableTyCons)
                  <> maybe mempty dataTypeInfoTyCons (Map.lookup key availableDataTypes)
                  <> maybe mempty classInfoTyCons (Map.lookup key availableClasses)
              )
        )
        (Map.keysSet availableTyCons <> Map.keysSet availableDataTypes <> Map.keysSet availableClasses)
    closeTyCons found [] = found
    closeTyCons found (tyCon : pending)
      | tyCon `Set.member` found = closeTyCons found pending
      | otherwise =
          let dependencies = LazyMap.findWithDefault [] (tyConKey tyCon) tyConDependencies
           in closeTyCons (Set.insert tyCon found) (dependencies <> pending)
    go interface =
      interface
        { tcInterfaceTermMap = tcInterfaceTermMap interface <> Map.fromList (implicitParamSupportTerms <> typeableSupportTerms),
          tcInterfaceTyConMap = Map.restrictKeys availableTyCons reachableKeys,
          tcInterfaceDataTypeMap = Map.restrictKeys availableDataTypes reachableKeys,
          tcInterfaceClassMap = Map.restrictKeys availableClasses reachableKeys,
          tcInterfaceUniqueBound = max (tcInterfaceUniqueBound interface) (tcInterfaceUniqueBound complete)
        }
      where
        termTyCons = interfaceTermTyCons interface
        -- The evidence for an implicit parameter of type CallStack or
        -- ExceptionContext desugars to calls of helpers in the module of
        -- that type, even when the module does not import them.
        implicitParamModules =
          [ (tyConPackageId tyCon, tyConModuleName tyCon, helpers)
          | tyCon <- Set.toList termTyCons,
            Just helpers <- [lookup (tyConName tyCon) implicitParamHelpers]
          ]
        implicitParamSupportTerms =
          [ (key, scheme)
          | (package', moduleName', (terms, _)) <- implicitParamModules,
            identifier <- terms,
            let key = GlobalTerm package' moduleName' identifier,
            key `Map.notMember` tcInterfaceTermMap interface,
            Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
          ]
            <> [ (key, scheme)
               | key <- extraTerms,
                 key `Map.notMember` tcInterfaceTermMap interface,
                 Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
               ]
        implicitParamSupportTyCons =
          [ tyCon
          | (package', moduleName', (_, tyConNames)) <- implicitParamModules,
            tyConName' <- tyConNames,
            Just info <- [Map.lookup (GlobalName tyConName' package' moduleName' ResolutionNamespaceType) availableTyCons],
            let tyCon = tciTyCon info
          ]
        referenced =
          termTyCons
            <> interfaceNonTermRootTyCons interface
            <> Set.unions (map (typeSchemeTyCons . snd) implicitParamSupportTerms)
            <> Set.fromList implicitParamSupportTyCons
            <> Set.fromList extraRoots
        ordinaryReachable = closeTyCons Set.empty (Set.toList referenced)
        reachable = closeTyCons ordinaryReachable (Set.toList (Set.unions (map (typeSchemeTyCons . snd) typeableSupportTerms)))
        -- Typeable evidence for an applied type desugars to a call of the
        -- class's @typeRep#@ selector on the evidence of each argument, and
        -- an application with a variable head to a call of @mkTrApp@. The
        -- class reaches a module as the superclass of one it names, so the
        -- module may hold the class without ever importing the selector.
        -- The literal helpers are in "Type.Reflection.Literal". That module
        -- can be in a package other than the class, thus the keys come from
        -- the complete interface by module and name.
        typeableSupportTerms =
          [ (key, scheme)
          | tyCon <- Set.toList ordinaryReachable,
            tyConName tyCon == "Typeable",
            tyConModuleName tyCon `elem` ["Type.Reflection", "Type.Reflection.Internal"],
            key <-
              [GlobalTerm (tyConPackageId tyCon) (tyConModuleName tyCon) name | name <- ["typeRep#", "mkTrApp"]]
                <> [ key
                   | name <- ["typeRepNat", "typeRepSymbol", "typeRepChar"],
                     key@(GlobalTerm _ "Type.Reflection.Literal" _) <- termKeysNamed name (tcInterfaceTermMap complete)
                   ],
            key `Map.notMember` tcInterfaceTermMap interface,
            Just scheme <- [Map.lookup key (tcInterfaceTermMap complete)]
          ]
        reachableKeys = Set.map tyConKey reachable

-- | Write the type artifact of a module and return the digest of the
-- facts inside it.
writeTypeArtifact :: Int -> (SourceModule -> FilePath) -> [(PackageId, Text)] -> [Text] -> [Text] -> SourceModule -> TcInterface -> IO Text
writeTypeArtifact uniqueBase artifactPath imports boots unitNames source interface = do
  let path = artifactPath source
      name = sourceModuleName source
      (artifactBytes, digestBytes) = encodeTypeArtifactParts (TypeArtifact name Map.empty imports boots (filter (/= name) unitNames) uniqueBase interface)
  writeArtifactFile path artifactBytes
  pure (T.pack (stableHash [BL.toStrict digestBytes]))

-- | The first unique of the facts of a unit. Each unit has its own range of
-- uniques, because a substitution into a type does not rename the bound
-- variables of the type. The range comes from the names of the modules, and
-- not from the modules below. Thus a change below does not change it.
--
-- There are 2^40 ranges with 2^20 numbers each. A check starts its uniques
-- above each range that it imports, and the numbers of a machine word go up
-- to 2^63. The largest unit of the core libraries, lens, aeson and servant
-- uses 15,265 numbers. If a unit uses more than 2^20 numbers, the rest are in
-- the next range. This is only a problem if a unit in the same program has
-- that range.
unitUniqueBase :: Package -> [Text] -> Int
unitUniqueBase package unitNames =
  foldl' (\number digit -> number * 16 + digitToInt digit) 0 (take 10 identity) * 2 ^ (20 :: Int)
  where
    identity = stableHash (map TE.encodeUtf8 (packageIdText (packageId package) : unitNames))

-- | Whether a term is a private value of the unit: a function or a constant
-- that no module of the unit exports. Without a splice, a module above
-- cannot name it. The optimizer interface has the private values that an
-- unfolding names.
--
-- All other facts are public, also when no module exports them. A type, a
-- class, a constructor, or a field can come to a module above through the
-- type of an exported value or through an instance. The compiler itself can
-- name a generated name, for example a default method.
isPrivateValue :: Package -> [Text] -> ModuleExports -> TcInterface -> Entity -> Bool
isPrivateValue package unitNames exports interface = \entity ->
  case entity of
    EntityGlobal global ->
      globalNamePackage global == packageId package
        && Set.member (globalNameModule global) modules
        && Set.notMember entity exported
        && valueName (globalNameText global)
        && Set.notMember (globalNameText global) memberNames
    _ -> False
  where
    modules = Set.fromList unitNames
    exported = Set.fromList (concat [Map.elems (exportedTerms scope) | name <- unitNames, Just scope <- [lookupModuleExport (ModuleKey package name) exports]])
    valueName name =
      case T.unpack (T.take 2 name) of
        ['$', next] | isAlpha next -> False
        first : _ -> not (isUpper first) && first /= ':'
        [] -> False
    constructors =
      concatMap dtiConstructors (Map.elems (tcInterfaceDataTypeMap interface))
        <> concatMap dfiiConstructors (Map.elems (tcInterfaceDataFamilyInstanceMap interface))
    memberNames =
      Set.fromList $
        map dciName constructors
          <> mapMaybe dcfiLabel (concatMap dciFields constructors)
          <> concatMap (map fst . ciMethods) (Map.elems (tcInterfaceClassMap interface))
          <> [globalNameText global | EntityGlobal global <- Map.keys (tcInterfacePatSynMap interface)]

-- | The digests of the facts of a unit that did not check.
noTypeDigests :: TypeDigests
noTypeDigests = TypeDigests "" ""

-- | Write the resolve artifact of a module and return the digest of the
-- scope inside it, taken from the bytes as written.
writeArtifact :: (String -> IO ()) -> ModuleExports -> Package -> Text -> SourceModule -> IO (Text, Text)
writeArtifact verbose exports package directory source = do
  let name = sourceModuleName source
      scope = fromMaybe (error "missing resolve scope") (lookupModuleExport (ModuleKey package name) exports)
      (artifactBytes, scopeBytes) = encodeResolveArtifactParts (ResolveArtifact name scope)
  writeModuleArtifact directory name "resolve.cbor" (BL.fromStrict artifactBytes)
  verbose ("Write resolve context: " <> T.unpack name)
  pure (name, T.pack (stableHash [scopeBytes]))

-- | Read a type artifact and report its path if the bytes are not valid.
readTypeArtifactFile :: FilePath -> IO TypeArtifact
readTypeArtifactFile path = readArtifactFile path >>= readTypeArtifact path

readTypeArtifact :: FilePath -> BS.ByteString -> IO TypeArtifact
readTypeArtifact path bytes =
  either (ioError . userError . (("Invalid type artifact " <> path <> ": ") <>)) pure (decodeTypeArtifact bytes)
