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
    packageImportsPath,
    packageInstancesPath,
    writePackageImports,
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
    providerInstanceInterfaces,
    interfaceInstanceProviders,
    reachesInstanceProviders,
    otherInstanceProviders,
    instanceReach,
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
import Aihc.Cli.InterfaceBytes (arrayEntry)
import Aihc.Cli.PackageImports (GroupRecord (..), ImportGroup (..), PackageImports (..), decodeGroupRecords, decodePackageImports, encodePackageImports, groupRecord)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact)
import Aihc.Fc (interfaceFileName)
import Aihc.Fc qualified as Fc
import Aihc.Resolve (Builtins, Exports, ModuleExports, ModuleKey (..), Package (..), PackageId (..), moduleExportsFromList, moduleExportsWithOrigins, packageIdText)
import Aihc.Tc (CompleteSet (..), DataFamilyInstanceInfo (..), FactEnv, InstanceFacts, InstanceInfo (..), ModuleOrigin, TcInterface (..), TypeFamilyInstanceInfo (..), emptyTcInterface, factEnvFromInstanceFacts, instanceFactsFromInterfaces, tcInterfaceDataFamilyInstances, tcInterfaceInstances, tcInterfaceTypeFamilyInstances)
import Aihc.Tc.Types (TcModuleIdentity (..), tyConModuleIdentity)
import Aihc.Util.Parallel (parallelMapIO)
import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.FilePath (pathSeparator, (</>))
import System.IO.Unsafe (unsafeInterleaveIO, unsafePerformIO)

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
    -- below it. The field is lazy: only the result of a splice needs it.
    typedModuleTypeDigests :: TypeDigests,
    -- | The instance facts of the modules in 'reachInstanceProviders', if the
    -- provider has them already. The unit of the module compared the family
    -- instances in them, see 'comparedInstanceFacts'. The field is lazy: only
    -- the start of a package needs it.
    typedModuleInstances :: Maybe InstanceFacts,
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
    -- | The modules of the module group that declare an instance.
    reachProviders :: ![InstanceProvider],
    -- | The modules of other module groups that this group imports. An import
    -- that is below a different import is not always in the list.
    reachImports :: ![ModuleReach],
    -- | The modules that only the result of a splice of this group names. The
    -- facts can refer to them, but the group does not see their instances.
    reachNamed :: ![ModuleReach],
    -- | Whether this group or a group below it has such a module.
    reachHasNamed :: !Bool,
    -- | An estimate of the number of modules below: the estimate of the largest
    -- import, and the number of the imports.
    reachSize :: !Int,
    -- | The modules that declare the instances that an import of this module
    -- gives: those of the module group and of each module group below it. The
    -- field is lazy, as 'reachBelow'.
    reachInstanceProviders :: Set InstanceProvider,
    -- | The modules of the module group and each module below them. The
    -- field is lazy: only a unit that is checked needs the map.
    reachBelow :: Map ModuleOrigin ModuleFacts
  }

-- | The node of each module of a module group, with the lists in weak head
-- normal form, so that a node keeps nothing else alive. The modules of the
-- group have one map of the modules below. The last two arguments are
-- 'reachImports' and 'reachNamed'.
groupReaches :: [ModuleOrigin] -> [(ModuleOrigin, ModuleFacts)] -> [InstanceProvider] -> [ModuleReach] -> [ModuleReach] -> [ModuleReach]
groupReaches origins own providers imports named =
  foldr (\(name, facts) rest -> name `seq` facts `seq` rest) () own `seq`
    foldr seq () providers `seq`
      foldr seq () imports `seq`
        foldr seq () named `seq`
          size `seq`
            [ModuleReach origin own providers imports named hasNamed size providersBelow below | origin <- origins]
  where
    below = addOwnFacts own (reachModules (imports <> named))
    providersBelow = Set.union (Set.fromList providers) (reachesInstanceProviders imports)
    size = length own + length imports + maybe 0 reachSize (largestReach (imports <> named))
    hasNamed = not (null named) || any reachHasNamed imports

-- | The node of one module.
moduleReach :: ModuleOrigin -> [(ModuleOrigin, ModuleFacts)] -> [ModuleReach] -> ModuleReach
moduleReach origin own imports =
  case groupReaches [origin] own [] imports [] of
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
-- The function starts with the map of the module of the list that has the
-- most modules below it. It visits only the modules that this map does not
-- have. The estimate 'reachSize' selects the module, because the size of a map
-- needs the map. A map for each module below costs much more than the modules
-- that a wrong estimate adds.
reachModules :: [ModuleReach] -> Map ModuleOrigin ModuleFacts
reachModules reaches = foldl' visit (maybe Map.empty reachBelow (largestReach reaches)) reaches
  where
    visit known reach
      | Map.member (reachOrigin reach) known = known
      | otherwise = foldl' visit (foldl' visit (addOwnFacts (reachOwn reach) known) (reachImports reach)) (reachNamed reach)

-- | The module of the list with the largest estimate of the modules below.
largestReach :: [ModuleReach] -> Maybe ModuleReach
largestReach = foldl' larger Nothing
  where
    larger (Just left) right | reachSize left >= reachSize right = Just left
    larger _ right = Just right

-- | The modules that declare the instances that an import of the given
-- modules gives. The function starts with a module of the list, as
-- 'reachModules'.
reachesInstanceProviders :: [ModuleReach] -> Set InstanceProvider
reachesInstanceProviders reaches =
  case largestReach reaches of
    Nothing -> Set.empty
    Just largest -> Set.union (reachInstanceProviders largest) (Set.fromList (otherInstanceProviders (instanceReach largest) reaches))

-- | The modules below a module, if an import of the module gives the
-- instances of all of them. A module that only a splice names gives no
-- instances. If there is such a module, the map is empty, because the map of
-- the modules below does not show which instances the module gives.
instanceReach :: ModuleReach -> Map ModuleOrigin ModuleFacts
instanceReach reach
  | reachHasNamed reach = Map.empty
  | otherwise = reachBelow reach

-- | The modules that declare the instances that an import of the given
-- modules gives. The result does not have the providers at or below the
-- modules of the map, and it can have a provider more than one time.
otherInstanceProviders :: Map ModuleOrigin facts -> [ModuleReach] -> [InstanceProvider]
otherInstanceProviders below = snd . foldl' visit (Set.empty, [])
  where
    visit state@(seen, found) reach
      | Map.member origin below || Set.member origin seen = state
      | otherwise = foldl' visit (Set.insert origin (foldl' (flip (Set.insert . fst)) seen (reachOwn reach)), reachProviders reach <> found) (reachImports reach)
      where
        origin = reachOrigin reach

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
    -- | The instance facts of each module group of the given providers. Each
    -- fact is in one interface only.
    providerInstanceInterfaces :: Set InstanceProvider -> IO [TcInterface],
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
    cacheModules :: Text -> IO (PackageImports StoreGroup) -> IO (PackageImports StoreGroup),
    -- | The key is the package directory.
    cacheDigests :: Text -> IO PackageDigests -> IO PackageDigests,
    -- | The key is the module name and the package directory. The name
    -- is first: the directories of a store have a long common prefix, and
    -- a comparison of two keys read all of it.
    cacheResolved :: (Text, Text) -> IO ResolvedModuleFacts -> IO ResolvedModuleFacts,
    -- | The key is the path of an optimizer interface. Each unit reads the
    -- interfaces of the modules it imports, and many units import one
    -- module, so the cache decodes each interface one time.
    cacheInterfaces :: FilePath -> IO Fc.Program -> IO Fc.Program
  }

-- | What a consumer takes from a module group of a store package. The
-- fields are lazy. A store package does not change while a graph runs, thus
-- a read of a file can wait until a unit needs the value.
data StoreGroup = StoreGroup
  { -- | The node of the first module of the group.
    storeGroupReach :: ModuleReach,
    -- | See 'typedModuleBootFacts'.
    storeGroupBootFacts :: Map ModuleOrigin TcInterface,
    -- | The instance facts that the group declares.
    storeGroupInstances :: TcInterface
  }

-- | An empty cache for the providers of one graph.
newProviderCache :: IO ProviderCache
newProviderCache = ProviderCache <$> newMemo <*> newMemo <*> newMemo <*> newPathMemo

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
        case source of
          GraphPackage {graphTyped} -> graphTyped original
          StorePackage directory directoryKey -> do
            group <- storeGroup identity directory directoryKey original
            reach <- evaluate (storeGroupReach group)
            digests <- unsafeInterleaveIO (moduleTypeDigests <$> moduleDigests directory directoryKey original)
            let origin = (original, identity)
            pure
              TypedModuleFacts
                { typedModuleInterface = maybe emptyTcInterface moduleFactsInterface (lookup origin (reachOwn reach)),
                  typedModuleReach = reach {reachOrigin = origin},
                  typedModuleBootFacts = storeGroupBootFacts group,
                  typedModuleTypeDigests = digests,
                  typedModuleInstances = Nothing,
                  typedModuleSuccess = True
                }
      typedDigests key@(ModuleKey package exposed) = do
        let (identity, name) = Map.findWithDefault (packageId package, exposed) key reexports
        source <- locate identity
        case source of
          GraphPackage {graphTypedDigests} -> graphTypedDigests name
          StorePackage directory directoryKey -> do
            digests <- moduleDigests directory directoryKey name
            pure (TypedModuleDigests (visibleFact (packageIdText identity) name (moduleTypeDigests digests)) True True)
      storeGroup identity directory directoryKey name = do
        modules <- storeModules identity directory directoryKey
        maybe
          (ioError (userError ("The installed package has no imports for module " <> T.unpack name <> ": " <> directory)))
          (pure . arrayEntry (packageImportsGroups modules))
          (packageImportsModule modules name)
      -- The module groups of a store package. The function reads one file,
      -- and the other reads wait until a unit uses a fact.
      storeModules identity directory directoryKey =
        cacheModules cache directoryKey $ do
          bytes <- readArtifactFile path
          instances <- unsafeInterleaveIO (readArtifactFile (packageInstancesPath directory))
          either (ioError . userError) evaluate (decoded instances bytes)
        where
          path = packageImportsPath directory
          decoded instances bytes = result
            where
              result = first (invalidImports directory) (decodePackageImports importedModule (makeStoreGroup instances) bytes)
              groupAt = arrayEntry (packageImportsGroups modules)
              modules = either error id result
              makeStoreGroup file links =
                StoreGroup
                  { storeGroupReach = groupReach,
                    storeGroupBootFacts = LazyMap.unions (LazyMap.fromList [((boot, identity), ownInterface boot) | boot <- importGroupBoots links] : map storeGroupBootFacts local <> map snd (external <> named)),
                    storeGroupInstances = ownInstances
                  }
                where
                  members = importGroupMembers links
                  local = map groupAt (importGroupLocal links)
                  external = importGroupExternal links
                  named = importGroupNamed links
                  -- The modules of one module group import each other, so
                  -- the reach takes their facts and not their reach.
                  own =
                    [ ((member, identity), ModuleFacts interface bound (indexOf interface))
                    | (member, bound) <- members,
                      let interface = unsafePerformIO (moduleInterface directory directoryKey member)
                    ]
                  groupReach =
                    case groupReaches [(member, identity) | (member, _) <- take 1 members] own (importGroupProviders links) (map storeGroupReach local <> map fst external) (map fst named) of
                      reach : _ -> reach
                      [] -> error ("A module group has no module: " <> path)
                  ownInstances =
                    case importGroupInstances links of
                      (_, 0) -> emptyTcInterface
                      (offset, size) ->
                        either (error . (("Invalid instances of a module group in " <> packageInstancesPath directory <> ": ") <>)) typeArtifactInterface $
                          decodeTypeArtifact (BS.take size (BS.drop offset file))
              -- A module of a SOURCE import can be above the module group.
              -- Thus take its facts and not its reach. The package is
              -- complete, so the artifact of the real module is there.
              ownInterface name =
                fromMaybe (error ("The installed package has no imports for module " <> T.unpack name <> ": " <> directory)) $ do
                  number <- packageImportsModule modules name
                  moduleFactsInterface <$> lookup (name, identity) (reachOwn (storeGroupReach (groupAt number)))
      -- The reach of an import of a module group in a different package, and
      -- the facts of the boot files that the module sees.
      importedModule (TcModuleIdentity identity name) =
        unsafePerformIO $ do
          source <- locate identity
          case source of
            GraphPackage {graphTyped} -> (\facts -> (typedModuleReach facts, typedModuleBootFacts facts)) <$> graphTyped name
            StorePackage directory directoryKey -> (\group -> (storeGroupReach group, storeGroupBootFacts group)) <$> storeGroup identity directory directoryKey name
      moduleInterface directory directoryKey name = do
        let path = moduleArtifactPath directory name "type.cbor"
        artifact <- readModuleArtifact directoryKey name "type.cbor" >>= decodeTypeArtifactFile path
        unless (typeArtifactModuleName artifact == name) (ioError (userError ("Type artifact module name does not match " <> path)))
        pure (typeArtifactInterface artifact)
      -- Many units of a package see the same providers.
      instanceFacts providers = instanceMemo providers (instanceInterfaces providers >>= evaluate . instanceFactsFromInterfaces)
      instanceInterfaces providers = do
        let byPackage = Map.fromListWith (<>) [(packageId', [name]) | TcModuleIdentity packageId' name <- Set.toList providers]
        fmap concat . forM (Map.toList byPackage) $ \(packageId', names) -> do
          source <- locate packageId'
          case source of
            GraphPackage {graphOwnFacts} -> graphOwnFacts names
            StorePackage directory directoryKey -> do
              modules <- storeModules packageId' directory directoryKey
              let groups = nubOrd (mapMaybe (packageImportsModule modules) names)
              pure (map (storeGroupInstances . arrayEntry (packageImportsGroups modules)) groups)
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
        providerInstanceInterfaces = instanceInterfaces,
        providerReadInterface = cacheInterfaces cache
      }

-- | The file with the imports of all modules of a package. See
-- 'encodePackageImports'.
packageImportsPath :: FilePath -> FilePath
packageImportsPath directory = directory </> "imports.cbor"

-- | The file with the facts artifacts of all module groups of a package that
-- declare an instance, one after the other. The file with the imports has the
-- place of each artifact.
packageInstancesPath :: FilePath -> FilePath
packageInstancesPath directory = directory </> "instances.cbor"

-- | Write the files with the imports and the instances of a package. The
-- arguments are the directory and the identity of the package, the names of
-- some modules, and the modules of each module group with the path of the
-- facts artifact of the group. The artifacts must be in the directory.
--
-- The names are for the modules that did not change after the files were
-- written. Their records come from the files.
writePackageImports :: FilePath -> PackageId -> Set Text -> [([Text], FilePath)] -> IO ()
writePackageImports directory identity unchanged groups = do
  earlier <-
    if Set.null unchanged
      then pure Map.empty
      else do
        imports <- readArtifactFile (packageImportsPath directory)
        instances <- readArtifactFile (packageInstancesPath directory)
        either (ioError . userError . invalidImports directory) pure (decodeGroupRecords identity imports instances)
  records <- flip parallelMapIO groups $ \(names, factsPath) ->
    case [found | name : _ <- [names], all (`Set.member` unchanged) names, Just found <- [Map.lookup name earlier], map fst (recordMembers found) == names] of
      found : _ -> pure found
      [] -> do
        artifacts <- forM names $ \name ->
          readModuleArtifact (T.pack directory) name "type.cbor" >>= decodeTypeArtifactFile (moduleArtifactPath directory name "type.cbor")
        instances <- if any (not . null . typeArtifactProviders) artifacts then readArtifactFile (directory </> factsPath) else pure BS.empty
        pure (groupRecord artifacts instances)
  let (imports, instances) = encodePackageImports identity records
  writeArtifactFile (packageInstancesPath directory) instances
  writeArtifactFile (packageImportsPath directory) imports

invalidImports :: FilePath -> String -> String
invalidImports directory problem = "Invalid file of the type imports " <> packageImportsPath directory <> ": " <> problem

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
