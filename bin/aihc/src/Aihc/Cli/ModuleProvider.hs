-- | The facts a consumer takes from the modules of the packages it depends
-- on, one module at a time.
--
-- A unit asks for the modules it imports and nothing else, so the facts
-- of a package are read when a unit first needs them, by the task that
-- needs them, and once for every unit that asks.
module Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    PackageLocator,
    PackageSource (..),
    storePackage,
    ModuleProvider,
    ProviderCache,
    typeImportsPath,
    writeTypeImports,
    makeModuleFacts,
    importedFactEnv,
    ResolvedModuleFacts (..),
    ResolvedModules (..),
    WiredModules (..),
    resolvedModules,
    TypedModuleFacts (..),
    TypedModuleDigests (..),
    ModuleReach (..),
    moduleReach,
    groupReaches,
    reachModules,
    ModuleFacts (..),
    newModuleProvider,
    newProviderCache,
    providerCacheForGraph,
    providerPackagesOf,
    providerModuleNames,
    providerModuleOrigin,
    providerPackageRoot,
    providerInterfacePaths,
    providerOriginInterfacePath,
    providerPackageRoots,
    providerForeignCode,
    providerResolved,
    providerResolvedOf,
    providerWiredModules,
    providerTyped,
    providerTypedDigests,
    providerInstanceFacts,
    interfaceInstanceProviders,
    providerReadInterface,
    moduleNameDirectory,
    readTypeArtifactFile,
    readPrivateTypeArtifactFile,
    privateTypeArtifactName,
  )
where

import Aihc.Cli.ArtifactFile (readArtifactFile, readModuleArtifact, writeArtifactFile)
import Aihc.Cli.BuildStamp (ModuleDigests (..), PackageDigests (..), TypeDigests (..), VisibleFacts, packageDigestsPath, readStamp, visibleFact)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.TypeArtifact (TypeImports (..), decodeTypeImports, encodeTypeImports, typeArtifactTypeImports, TypeArtifact (..), decodeTypeArtifact)
import Aihc.Fc (interfaceFileName)
import Aihc.Fc qualified as Fc
import Aihc.Resolve (Builtins, Exports, ModuleExports, ModuleKey (..), Package (..), PackageId (..), moduleExportsFromList, moduleExportsWithOrigins, packageIdText)
import Aihc.Tc (CompleteSet (..), DataFamilyInstanceInfo (..), FactEnv, InstanceFacts, InstanceInfo (..), MergeCheck (..), ModuleOrigin, TcInterface (..), TypeFamilyInstanceInfo (..), factEnvFromInstanceFacts, instanceFactsFromInterface, mergeTcInterfaces, tcInterfaceDataFamilyInstances, tcInterfaceInstances, tcInterfaceTypeFamilyInstances)
import Aihc.Tc.Types (TcModuleIdentity (..), tyConModuleIdentity)
import Aihc.Util.Parallel (parallelMapIO)
import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.FilePath (pathSeparator, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

-- | The package and module that declare an instance.
type InstanceProvider = TcModuleIdentity

-- | Where the package of each identity is. The instances a module sees can
-- come from a package below the dependencies of its own package.
type PackageLocator = Map PackageId PackageSource

-- | Where the facts of the modules of a package come from: its directory
-- in the store, or the units that compile it in the same graph.
data PackageSource
  = -- | The directory, and the same directory as the key of a table. The
    -- key is lazy, because a unit uses only a few of the packages. Use
    -- 'storePackage' to make the value.
    StorePackage !FilePath Text
  | GraphPackage
      { -- | Where the units of the package write the artifacts of their
        -- modules, as a store directory holds them.
        graphOutputRoot :: FilePath,
        -- | The digest of the code of the package that its modules do not
        -- have, such as its C sources.
        graphForeignCode :: Text,
        graphResolved :: Text -> IO ResolvedModuleFacts,
        graphTyped :: Text -> IO TypedModuleFacts,
        -- | The digests of 'graphTyped', without the facts.
        graphTypedDigests :: Text -> IO TypedModuleDigests,
        -- | The instance facts that the units of the modules declare. Each
        -- unit gives its facts one time.
        graphOwnFacts :: [Text] -> IO [TcInterface]
      }

-- | A package in a directory of the store.
storePackage :: FilePath -> PackageSource
storePackage directory = StorePackage directory (T.pack directory)

-- | What the resolve phase of a consumer takes from a module.
data ResolvedModuleFacts = ResolvedModuleFacts
  { -- | The exports of the module. The field is lazy: a unit that reuses
    -- its artifacts needs only the digest.
    resolvedModuleScope :: Exports,
    -- | The field is lazy: only a unit that can reuse its artifacts needs the
    -- digest.
    resolvedModuleScopeDigest :: Text,
    -- | The digest of the code that a splice runs when it uses the module:
    -- the sources of the module and of each module below it. The name of a
    -- store entry identifies the code of a store package.
    resolvedModuleCodeDigest :: !Text,
    -- | Whether the module resolved. A module from the store did.
    resolvedModuleSuccess :: !Bool
  }

-- | What the type phase of a consumer takes from a module.
data TypedModuleFacts = TypedModuleFacts
  { -- | The facts that the module declares.
    --
    -- The field is lazy: a consumer can see hundreds of modules of the store,
    -- and it reads only the files of the modules whose facts it uses.
    typedModuleInterface :: TcInterface,
    -- | The module with its package, and the facts of each module that
    -- its facts can refer to.
    typedModuleReach :: !ModuleReach,
    -- | The facts of the modules that the module and the modules below it
    -- see only through a SOURCE import. The facts of the reach can refer to
    -- the types of these modules. The field is lazy, because most of the
    -- modules do not need it.
    typedModuleBootFacts :: Map ModuleOrigin TcInterface,
    -- | The digests of the facts of the unit of the module and of each unit
    -- below it.
    typedModuleTypeDigests :: !TypeDigests,
    -- | The modules whose instances the module sees. The field is lazy,
    -- because a unit needs it only for the modules that it imports.
    typedModuleInstanceProviders :: Set InstanceProvider,
    -- | Whether the module type checked. A module from the store did.
    typedModuleSuccess :: !Bool
  }

-- | What a consumer takes from a module to find whether its own type
-- artifacts can be reused: the digests of 'TypedModuleFacts' and the
-- success. A query of the digests reads no facts.
data TypedModuleDigests = TypedModuleDigests
  { -- | The digests of the facts that a consumer of the module sees.
    typedDigestVisible :: !VisibleFacts,
    typedDigestSuccess :: !Bool,
    -- | Whether the optimizer interfaces of the module and of each module
    -- below it are complete, so that a stamp check can read them. The
    -- interfaces of a store package are complete.
    typedDigestSettled :: !Bool
  }

-- | A module and the facts that it can refer to: its own facts, and the
-- facts of each module below it in the import graph. There is one
-- interface for each module, and all consumers share that interface.
--
-- The value is a node of the import graph. The map of all the modules below
-- shares its parts with the map of a node below, see 'reachModules'. Thus
-- the maps of all nodes are not quadratic in the number of modules.
data ModuleReach = ModuleReach
  { reachOrigin :: !ModuleOrigin,
    -- | The facts of the modules of the module group of this module.
    reachOwn :: ![(ModuleOrigin, ModuleFacts)],
    -- | The modules of other module groups that this group imports.
    reachImports :: ![ModuleReach],
    -- | The modules of the module group and each module below them. The
    -- field is lazy: only a unit that is checked needs the map.
    reachBelow :: Map ModuleOrigin ModuleFacts
  }

-- | The node of each module of a module group, with the lists in weak head
-- normal form, so that a node keeps nothing else alive. The modules of the
-- group have one map of the modules below.
groupReaches :: [ModuleOrigin] -> [(ModuleOrigin, ModuleFacts)] -> [ModuleReach] -> [ModuleReach]
groupReaches origins own imports =
  foldr (\(name, facts) rest -> name `seq` facts `seq` rest) () own `seq`
    foldr seq () imports `seq`
      [ModuleReach origin own imports below | origin <- origins]
  where
    below = addOwnFacts own (reachModules imports)

-- | The node of one module.
moduleReach :: ModuleOrigin -> [(ModuleOrigin, ModuleFacts)] -> [ModuleReach] -> ModuleReach
moduleReach origin own imports =
  case groupReaches [origin] own imports of
    reach : _ -> reach
    [] -> error "moduleReach: a module has no node"

addOwnFacts :: [(ModuleOrigin, ModuleFacts)] -> Map ModuleOrigin ModuleFacts -> Map ModuleOrigin ModuleFacts
addOwnFacts own known = foldl' (\modules (origin, facts) -> Map.insert origin facts modules) known own

-- | The modules and each module below them, with their facts.
--
-- A visit of one module adds the facts of all the modules of its group.
-- The other modules of the group are then known, and the function does not
-- read their imports. Thus 'reachImports' of each module must have the
-- imports of the full group, and not only of the module.
--
-- The function starts with the largest map of a module of the list. It
-- visits only the modules that this map does not have.
reachModules :: [ModuleReach] -> Map ModuleOrigin ModuleFacts
reachModules reaches = foldl' visit (foldl' larger Map.empty (map reachBelow reaches)) reaches
  where
    larger left right
      | Map.size right > Map.size left = right
      | otherwise = left
    visit known reach
      | Map.member (reachOrigin reach) known = known
      | otherwise = foldl' visit (addOwnFacts (reachOwn reach) known) (reachImports reach)

-- | The facts that a module declares, and the tables that the desugarer
-- reads from them. The tables are lazy: the first unit that desugars a
-- reference to the module makes them, and each later unit shares them.
--
-- The interface is lazy also. See 'typedModuleInterface'.
data ModuleFacts = ModuleFacts
  { moduleFactsInterface :: TcInterface,
    -- | A number above each unique in the interface.
    moduleFactsUniqueBound :: !Int,
    moduleFactsIndex :: Fc.FactIndex
  }

-- | The facts of a module whose interface is in memory.
makeModuleFacts :: (TcInterface -> Fc.FactIndex) -> TcInterface -> ModuleFacts
makeModuleFacts indexOf interface = ModuleFacts interface (tcInterfaceUniqueBound interface) (indexOf interface)

-- | The environment of a unit from the facts of the modules below it and the
-- instance facts that it sees. It reads no interface.
importedFactEnv :: Map ModuleOrigin ModuleFacts -> InstanceFacts -> FactEnv
importedFactEnv modules =
  factEnvFromInstanceFacts
    (Map.foldl' (\bound facts -> max bound (moduleFactsUniqueBound facts)) 0 modules)
    (LazyMap.map moduleFactsInterface modules)

-- | The modules of the dependency packages, by name, and their facts on
-- request.
data ModuleProvider = ModuleProvider
  { -- | The packages that expose each module, with the resolve facts of the
    -- module there. A package that is not available has no facts.
    providerModules :: !(Map Text [(Package, Maybe (IO ResolvedModuleFacts))]),
    providerResolved :: ModuleKey -> IO ResolvedModuleFacts,
    -- | Find the modules that the compiler uses itself with the given
    -- action, one time for the provider. Each unit of a package uses the
    -- same of these modules.
    providerWiredModules :: IO WiredModules -> IO WiredModules,
    providerTyped :: ModuleKey -> IO TypedModuleFacts,
    -- | The digests of 'providerTyped'. For a module of a store package,
    -- the query reads only the digests file of the package.
    providerTypedDigests :: ModuleKey -> IO TypedModuleDigests,
    -- | Where each dependency package keeps the artifacts of its modules.
    providerRoots :: Map PackageId FilePath,
    -- | The digest of the foreign code of each package that compiles in the
    -- graph.
    providerForeignCode :: Map PackageId Text,
    providerReexports :: Map ModuleKey (PackageId, Text),
    -- | The instance facts of the given providers, merged as a unit merges
    -- the facts of the units below it. The provider keeps the result for
    -- each set of providers.
    providerInstanceFacts :: Set InstanceProvider -> IO InstanceFacts,
    -- | Decode an optimizer interface with the given action one time for
    -- each path. The caller reads only a file that exists, so the cache
    -- never holds an interface that a running unit has not written yet.
    providerReadInterface :: FilePath -> IO Fc.Program -> IO Fc.Program
  }

-- | The modules that declare an instance, a family instance or a
-- @COMPLETE@ pragma of an interface.
interfaceInstanceProviders :: TcInterface -> Set InstanceProvider
interfaceInstanceProviders interface =
  Set.fromList
    ( map iiDictOrigin (tcInterfaceInstances interface)
        <> map (tyConModuleIdentity . dfiiRepresentationTyCon) (tcInterfaceDataFamilyInstances interface)
        <> map tfiiOrigin (tcInterfaceTypeFamilyInstances interface)
        <> map completeSetOrigin (Set.toList (tcInterfaceCompleteSets interface))
    )

-- | The resolve facts of some modules of the dependency packages.
data ResolvedModules = ResolvedModules
  { resolvedModulesFacts :: [(ModuleKey, ResolvedModuleFacts)],
    -- | The exports of the modules, as a unit that imports them sees them.
    resolvedModulesExports :: !ModuleExports
  }

-- | The modules that the compiler uses itself.
data WiredModules = WiredModules
  { wiredModulesFound :: !ResolvedModules,
    -- | The builtins that only these modules give.
    wiredModulesBuiltins :: Builtins
  }

-- | The exports come from the facts. The function reads no file.
resolvedModules :: ModuleProvider -> [(ModuleKey, ResolvedModuleFacts)] -> ResolvedModules
resolvedModules provider facts =
  ResolvedModules facts $
    -- Only a reexport has an origin that is not its own key.
    if Map.null (providerReexports provider)
      then exports
      else moduleExportsWithOrigins [(key, providerModuleOrigin provider key) | (key, _) <- facts] exports
  where
    exports = moduleExportsFromList [(key, resolvedModuleScope found) | (key, found) <- facts]

-- | The names of the modules that the dependency packages expose.
providerModuleNames :: ModuleProvider -> [Text]
providerModuleNames = Map.keys . providerModules

-- | The dependency packages that expose a module of the name.
providerPackagesOf :: ModuleProvider -> Text -> [Package]
providerPackagesOf provider name = map fst (Map.findWithDefault [] name (providerModules provider))

-- | The dependency packages that expose a module of the name, each with
-- 'providerResolved' of the module.
providerResolvedOf :: ModuleProvider -> Text -> [(Package, IO ResolvedModuleFacts)]
providerResolvedOf provider name =
  [ (package, fromMaybe (providerResolved provider (ModuleKey package name)) facts)
  | (package, facts) <- Map.findWithDefault [] name (providerModules provider)
  ]

-- | The original package unit and module of an import.
providerModuleOrigin :: ModuleProvider -> ModuleKey -> (PackageId, Text)
providerModuleOrigin provider key@(ModuleKey package name) =
  Map.findWithDefault (packageId package, name) key (providerReexports provider)

-- | The directory with the artifacts of the modules of a dependency
-- package, if the provider knows the package.
providerPackageRoot :: ModuleProvider -> PackageId -> Maybe FilePath
providerPackageRoot provider package = Map.lookup package (providerRoots provider)

-- | The packages that the provider knows, each with the directory of its
-- artifacts.
providerPackageRoots :: ModuleProvider -> [(PackageId, FilePath)]
providerPackageRoots = Map.toAscList . providerRoots

-- | Where the optimizer interface of a module can be, one path for each
-- selected dependency package that exposes a module of the name. A package that
-- compiles in the graph writes it under its own output root, as an
-- installed package holds it under its store directory.
-- Each path has the package unit and the module that it belongs to.
providerInterfacePaths :: ModuleProvider -> (Package -> Bool) -> Text -> [((PackageId, Text), FilePath)]
providerInterfacePaths provider selected name =
  [ ((identity, original), root </> moduleNameDirectory original </> interfaceFileName)
  | package <- filter selected (providerPackagesOf provider name),
    let (identity, original) = providerModuleOrigin provider (ModuleKey package name),
    Just root <- [Map.lookup identity (providerRoots provider)]
  ]

-- | Locate a defining module, including a hidden module of a transitive dependency.
providerOriginInterfacePath :: ModuleProvider -> PackageId -> Text -> Maybe FilePath
providerOriginInterfacePath provider identity name =
  (\root -> root </> moduleNameDirectory name </> interfaceFileName) <$> Map.lookup identity (providerRoots provider)

-- | The facts that the providers of one graph read from the store, each
-- decoded once. A store package does not change while a graph runs, so
-- all of its packages can share the facts. Without this cache, each
-- package keeps its own copy of the facts of the same dependencies.
data ProviderCache = ProviderCache
  { -- | The key is the package directory.
    cacheImports :: Text -> IO (Map Text TypeImports) -> IO (Map Text TypeImports),
    -- | The key is the package directory.
    cacheDigests :: Text -> IO PackageDigests -> IO PackageDigests,
    -- | The key is the module name and the package directory. The name
    -- is first: the directories of a store have a long common prefix, and
    -- a comparison of two keys read all of it.
    cacheResolved :: (Text, Text) -> IO ResolvedModuleFacts -> IO ResolvedModuleFacts,
    cacheTyped :: (Text, Text) -> IO TypedModuleFacts -> IO TypedModuleFacts,
    -- | The key is the package directory with a module name, for the type
    -- artifact of the module, or with the path of a facts file below the
    -- directory. The path has a separator, thus it is not a module name.
    cacheFacts :: (Text, Text) -> IO TypeArtifact -> IO TypeArtifact,
    -- | The key is the path of an optimizer interface. Each unit reads the
    -- interfaces of the modules it imports, and many units import one
    -- module, so the cache decodes each interface one time.
    cacheInterfaces :: FilePath -> IO Fc.Program -> IO Fc.Program
  }

-- | An empty cache for the providers of one graph.
newProviderCache :: IO ProviderCache
newProviderCache = ProviderCache <$> newMemo <*> newMemo <*> newMemo <*> newMemo <*> newMemo <*> newPathMemo

-- | A memo table with a path as its key. The paths of a store have a long
-- common prefix, and a comparison of two keys reads all of it. Thus the
-- table keeps the keys as texts and not as strings.
newPathMemo :: IO (FilePath -> IO value -> IO value)
newPathMemo = (. T.pack) <$> newMemo

-- | The cache for one more graph, from a cache that an earlier graph used.
-- The graph keeps the facts of the store packages, because a published
-- store package does not change. The optimizer interfaces get a new
-- table: the key of an interface is its path, and a later graph can write
-- a different interface of the package that it builds at the same path.
providerCacheForGraph :: ProviderCache -> IO ProviderCache
providerCacheForGraph cache = (\interfaces -> cache {cacheInterfaces = interfaces}) <$> newPathMemo

-- | A provider over the dependencies of a package, each with the modules
-- it exposes and where its facts come from, and the locator for every
-- package below them.
--
-- The provider keeps no facts of a graph package. The graph keeps them.
newModuleProvider :: (TcInterface -> Fc.FactIndex) -> ProviderCache -> PackageLocator -> [(Package, [Text], Map Text (Text, Text), PackageSource)] -> IO ModuleProvider
newModuleProvider indexOf cache locator dependencies = do
  instanceMemo <- newMemo
  wiredMemo <- newMemo
  let digestsMemo = cacheDigests cache
      sources =
        Map.fromList
          [ (packageId package, source)
          | (package, _, _, source) <- dependencies
          ]
      packages = Map.union sources locator
      sourceRoot source =
        case source of
          StorePackage directory _ -> Just directory
          GraphPackage {graphOutputRoot} -> Just graphOutputRoot
      foreignCode source =
        case source of
          StorePackage _ _ -> Nothing
          GraphPackage {graphForeignCode} -> Just graphForeignCode
      locate packageId' =
        maybe
          (ioError (userError ("The package unit is not available: " <> T.unpack (packageIdText packageId'))))
          pure
          (Map.lookup packageId' packages)
      reexports =
        Map.fromList
          [ (ModuleKey package name, (PackageId identity, original))
          | (package, _, aliases, _) <- dependencies,
            (name, (identity, original)) <- Map.toList aliases
          ]
      -- The package that defines each exposed module, and the name of the
      -- module there. Each unit asks for all of its imports, thus the table
      -- keeps the action that gives the resolve facts. An entry is lazy: a
      -- package uses only a few of the exposed modules.
      moduleSources =
        LazyMap.unionsWith
          (<>)
          [ LazyMap.fromList [(name, [(package, definingSource (ModuleKey package name))]) | name <- names]
          | (package, names, _, _) <- dependencies
          ]
      definingSource key@(ModuleKey package name) = do
        let (identity, original) = Map.findWithDefault (packageId package, name) key reexports
        source <- Map.lookup identity packages
        Just $ case source of
          GraphPackage {graphResolved} -> graphResolved original
          StorePackage directory directoryKey -> storeResolved directory directoryKey original
      resolved key@(ModuleKey package name) =
        case lookup package (Map.findWithDefault [] name moduleSources) of
          Just (Just found) -> found
          _ -> do
            let (identity, original) = Map.findWithDefault (packageId package, name) key reexports
            source <- locate identity
            case source of
              GraphPackage {graphResolved} -> graphResolved original
              StorePackage directory directoryKey -> storeResolved directory directoryKey original
      packageDigests directory directoryKey =
        digestsMemo directoryKey $
          readStamp (packageDigestsPath directory)
            >>= maybe (ioError (userError ("The installed package has no digests: " <> directory))) pure
      moduleDigests directory directoryKey name = do
        digests <- packageDigests directory directoryKey
        maybe
          (ioError (userError ("The installed package has no digests for module " <> T.unpack name <> ": " <> directory)))
          pure
          (Map.lookup name (packageDigestsModules digests))
      -- The decoder makes a fact when a unit first looks it up, so the
      -- memo holds the bytes of the artifact and the facts in use.
      unitFacts directory directoryKey path = cacheFacts cache (path, directoryKey) (readTypeArtifactFile (directory </> T.unpack path))
      storeResolved directory directoryKey name =
        cacheResolved cache (name, directoryKey) $ do
          digest <- unsafeInterleaveIO (moduleScopeDigest <$> moduleDigests directory directoryKey name)
          let path = moduleArtifactPath directory name "resolve.cbor"
          -- A store package does not change while the graph runs, so
          -- the read can wait until a unit needs the exports.
          scope <- unsafeInterleaveIO $ do
            bytes <- readModuleArtifact directoryKey name "resolve.cbor"
            artifact <- either (ioError . userError . (("Invalid resolve artifact " <> path <> ": ") <>)) pure (decodeResolveArtifact bytes)
            unless (resolveArtifactModuleName artifact == name) (ioError (userError ("Resolve artifact module name does not match " <> path)))
            evaluate (resolveArtifactExports artifact)
          pure (ResolvedModuleFacts scope digest (T.takeWhileEnd (/= pathSeparator) directoryKey) True)
      typed key@(ModuleKey package name) = do
        let (identity, original) = Map.findWithDefault (packageId package, name) key reexports
        source <- locate identity
        typedAt identity source original
      typedDigests key@(ModuleKey package exposed) = do
        let (identity, name) = Map.findWithDefault (packageId package, exposed) key reexports
        source <- locate identity
        case source of
          GraphPackage {graphTypedDigests} -> graphTypedDigests name
          StorePackage directory directoryKey -> do
            digests <- moduleDigests directory directoryKey name
            pure (TypedModuleDigests (visibleFact (packageIdText identity) name (moduleTypeDigests digests)) True True)
      moduleImports directory directoryKey name = do
        imports <- cacheImports cache directoryKey (readTypeImports directory)
        maybe
          (ioError (userError ("The installed package has no imports for module " <> T.unpack name <> ": " <> directory)))
          pure
          (Map.lookup name imports)
      -- The type artifact of a module of a store package. The memo of the
      -- facts artifacts also holds these, by their path.
      moduleArtifact directory directoryKey name = do
        let path = moduleArtifactPath directory name "type.cbor"
        artifact <- cacheFacts cache (name, directoryKey) (readModuleArtifact directoryKey name "type.cbor" >>= decodeTypeArtifactFile path)
        unless (typeArtifactModuleName artifact == name) (ioError (userError ("Type artifact module name does not match " <> path)))
        pure artifact
      typedAt identity source name =
        case source of
          GraphPackage {graphTyped} -> graphTyped name
          StorePackage directory directoryKey ->
            cacheTyped cache (name, directoryKey) $ do
              let -- A store package does not change while the graph runs, so
                  -- the read can wait until a unit uses a fact.
                  lazyInterface = unsafeInterleaveIO . fmap typeArtifactInterface . moduleArtifact directory directoryKey
              digests <- moduleDigests directory directoryKey name
              imported <- moduleImports directory directoryKey name
              -- Only the providers need the facts of the unit, and only a
              -- module that a unit imports needs the providers.
              facts <- unsafeInterleaveIO (unitFacts directory directoryKey (moduleFactsArtifact digests))
              -- The modules of one module group import each other, so
              -- the reach takes their facts and not their reach.
              own <- forM (name : typeImportsSiblings imported) $ \member -> do
                bound <- typeImportsUniqueBound <$> moduleImports directory directoryKey member
                memberInterface <- lazyInterface member
                pure ((member, identity), ModuleFacts memberInterface bound (indexOf memberInterface))
              imports <- forM (typeImportsModules imported) $ \(TcModuleIdentity importIdentity importName) -> do
                importSource <- locate importIdentity
                typedAt importIdentity importSource importName
              -- A module of a SOURCE import can be above this module. Thus
              -- take its facts and not its reach. The package is complete, so
              -- the artifact of the real module is there.
              boots <- forM (typeImportsBoots imported) $ \boot ->
                (,) (boot, identity) <$> lazyInterface boot
              interface <- lazyInterface name
              let providers = Set.fromDistinctAscList (Map.findWithDefault [] name (typeArtifactInstanceProviders facts))
                  reach = moduleReach (name, identity) own (map typedModuleReach imports)
                  bootFacts = LazyMap.unions (LazyMap.fromList boots : map typedModuleBootFacts imports)
              evaluate (TypedModuleFacts interface reach bootFacts (moduleTypeDigests digests) providers True)
      -- Many units of a package see the same providers.
      instanceFacts providers = instanceMemo providers $ do
        let byPackage = Map.fromListWith (<>) [(packageId', [name]) | TcModuleIdentity packageId' name <- Set.toList providers]
        interfaces <- forM (Map.toList byPackage) $ \(packageId', names) -> do
          source <- locate packageId'
          case source of
            GraphPackage {graphOwnFacts} -> graphOwnFacts names
            StorePackage directory directoryKey -> do
              digests <- packageDigests directory directoryKey
              let paths = nubOrd [moduleFactsArtifact entry | name <- names, Just entry <- [Map.lookup name (packageDigestsModules digests)]]
              forM paths $ \path -> typeArtifactInterface <$> unitFacts directory directoryKey path
        -- The facts of each unit are complete, so the merge needs no walk
        -- of the facts.
        evaluate (instanceFactsFromInterface (mergeTcInterfaces TrustMergedFacts (concat interfaces)))
  pure
    ModuleProvider
      { providerModules = moduleSources,
        providerResolved = resolved,
        providerWiredModules = wiredMemo (),
        providerTyped = typed,
        providerTypedDigests = typedDigests,
        providerRoots = Map.mapMaybe sourceRoot packages,
        providerForeignCode = Map.mapMaybe foreignCode packages,
        providerReexports = reexports,
        providerInstanceFacts = instanceFacts,
        providerReadInterface = cacheInterfaces cache
      }

-- | The file with the imports of all modules of a package. See
-- 'encodeTypeImports'.
typeImportsPath :: FilePath -> FilePath
typeImportsPath directory = directory </> "imports.cbor"

readTypeImports :: FilePath -> IO (Map Text TypeImports)
readTypeImports directory = do
  let path = typeImportsPath directory
  bytes <- readArtifactFile path
  either (ioError . userError . (("Invalid file of the type imports " <> path <> ": ") <>)) pure (decodeTypeImports bytes)

-- | Write the file with the imports of the given modules of a package. The
-- type artifacts of these modules must be in the directory of the package.
--
-- The first set of names is for the modules that did not change after the
-- file was written. Their entries come from the file.
writeTypeImports :: FilePath -> Set.Set Text -> [Text] -> IO ()
writeTypeImports directory unchanged names = do
  earlier <- if Set.null unchanged then pure Map.empty else readTypeImports directory
  let known = Map.restrictKeys earlier unchanged
  modules <- flip parallelMapIO (filter (`Map.notMember` known) names) $ \name -> do
    let path = moduleArtifactPath directory name "type.cbor"
    artifact <- readModuleArtifact (T.pack directory) name "type.cbor" >>= decodeTypeArtifactFile path
    imports <- evaluate (typeArtifactTypeImports artifact)
    pure (name, imports)
  writeArtifactFile (typeImportsPath directory) (encodeTypeImports (Map.union (Map.fromList modules) (Map.restrictKeys known (Set.fromList names))))

readTypeArtifactFile :: FilePath -> IO TypeArtifact
readTypeArtifactFile path = readArtifactFile path >>= decodeTypeArtifactFile path

-- | Decode the bytes of the file with the given path.
decodeTypeArtifactFile :: FilePath -> BS.ByteString -> IO TypeArtifact
decodeTypeArtifactFile path bytes =
  either (ioError . userError . (("Invalid type artifact " <> path <> ": ") <>)) pure (decodeTypeArtifact bytes)

-- | The file with the types of the private values of a module, beside its
-- type artifact.
privateTypeArtifactName :: FilePath
privateTypeArtifactName = "type.private.cbor"

-- | Read the private values of a module, from the directory of its package.
-- Only a use that can name a private value reads them: the check of a
-- module with a splice, and the reifier. A build writes the file for each
-- module, also when the module has no private value.
readPrivateTypeArtifactFile :: FilePath -> Text -> IO TypeArtifact
readPrivateTypeArtifactFile directory name = do
  let path = directory </> moduleNameDirectory name </> privateTypeArtifactName
  exists <- doesFileExist path
  unless exists $
    ioError (userError ("The types of the private values of the module " <> T.unpack name <> " are missing: " <> path))
  readTypeArtifactFile path

-- | The path of an artifact of a module in the directory of its package, for
-- an error message.
moduleArtifactPath :: FilePath -> Text -> FilePath -> FilePath
moduleArtifactPath directory name file = directory </> (moduleNameDirectory name <> (pathSeparator : file))

-- | The directory of the artifacts of a module, from the directory of its
-- package. A module name has no empty part.
moduleNameDirectory :: Text -> FilePath
moduleNameDirectory = T.unpack . T.map (\char -> if char == '.' then pathSeparator else char)
