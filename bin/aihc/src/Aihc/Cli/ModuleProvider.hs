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
    ResolvedModuleFacts (..),
    TypedModuleFacts (..),
    TypedModuleDigests (..),
    ModuleReach (..),
    moduleReach,
    unitModuleReaches,
    ReachedModules (..),
    reachModules,
    ModuleFacts (..),
    interfaceModuleFacts,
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
    providerResolved,
    providerTyped,
    providerTypedDigests,
    providerInstanceFacts,
    interfaceInstanceProviders,
    providerInterfaceParts,
    providerReadInterface,
    moduleNameDirectory,
    readTypeArtifactFile,
    readPrivateTypeArtifactFile,
    privateTypeArtifactName,
  )
where

import Aihc.Cli.BuildStamp (ModuleDigests (..), PackageDigests (..), TypeDigests (..), VisibleFacts, packageDigestsPath, readPackageDigests, visibleFact)
import Aihc.Cli.InterfaceReach (InterfacePartIndex)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.PackageTypes (ModuleTypes (..), PackageTypes (..), readPackageTypes)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact)
import Aihc.Fc (interfaceFileName)
import Aihc.Fc qualified as Fc
import Aihc.Resolve (Exports, ModuleKey (..), Package (..), PackageId (..), packageIdText)
import Aihc.Tc (CompleteSet (..), DataFamilyInstanceInfo (..), InstanceFacts, InstanceInfo (..), ModuleOrigin, TcInterface (..), TypeFamilyInstanceInfo (..), instanceFacts, mergeInstanceFacts, tcInterfaceDataFamilyInstances, tcInterfaceInstances, tcInterfaceTypeFamilyInstances)
import Aihc.Tc.Types (tyConModuleName, tyConPackageId)
import Control.Exception (evaluate, throw)
import Control.Monad (forM, unless)
import Data.ByteString qualified as BS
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
import System.IO.Unsafe (unsafeInterleaveIO, unsafePerformIO)

-- | The package and module that declare an instance.
type InstanceProvider = (PackageId, Text)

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
  { -- | The facts that the module declares. The field is lazy, see
    -- 'ModuleFacts'.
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
    -- below it. The field is lazy, because most of the consumers do not need
    -- it.
    typedModuleTypeDigests :: TypeDigests,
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
-- The value is a node of the import graph. A map of all the modules below,
-- for each module, is quadratic in the number of modules. Thus only a unit
-- that is checked makes that map, with 'reachModules'.
data ModuleReach = ModuleReach
  { reachOrigin :: !ModuleOrigin,
    -- | The facts of the modules of the module group of this module.
    reachOwn :: ![(ModuleOrigin, ModuleFacts)],
    -- | The modules of other module groups that this group imports.
    reachImports :: ![ModuleReach],
    -- | The result of 'reachModules' for this node, when a unit that is
    -- checked made it. A unit above starts from this result. A module of a
    -- store package has no result.
    reachKnown :: Maybe ReachedModules
  }

-- | A node with its lists in weak head normal form, so that it keeps
-- nothing else alive.
moduleReach :: ModuleOrigin -> [(ModuleOrigin, ModuleFacts)] -> [ModuleReach] -> ModuleReach
moduleReach origin own imports =
  foldr (\(name, facts) rest -> name `seq` facts `seq` rest) () own `seq`
    foldr seq () imports `seq`
      ModuleReach origin own imports Nothing

-- | The nodes of the modules of one unit that is checked. The nodes share
-- the modules that they reach.
unitModuleReaches :: [(ModuleOrigin, ModuleFacts)] -> [ModuleReach] -> [ModuleReach]
unitModuleReaches own imports =
  [(moduleReach origin own imports) {reachKnown = Just known} | (origin, _) <- own]
  where
    known = addReachedModules own (reachModules imports)

-- | The modules that a unit can refer to. Each field is lazy: the type
-- checker and the desugarer use different fields.
data ReachedModules = ReachedModules
  { reachedFacts :: Map ModuleOrigin ModuleFacts,
    reachedInterfaces :: Map ModuleOrigin TcInterface,
    -- | A number above each unique in the interfaces.
    reachedUniqueBound :: Int
  }

addReachedModules :: [(ModuleOrigin, ModuleFacts)] -> ReachedModules -> ReachedModules
addReachedModules modules reached =
  ReachedModules
    { reachedFacts = foldl' (\known (origin, facts) -> Map.insert origin facts known) (reachedFacts reached) modules,
      reachedInterfaces = foldl' (\known (origin, facts) -> LazyMap.insert origin (moduleFactsInterface facts) known) (reachedInterfaces reached) modules,
      reachedUniqueBound = foldl' (\bound (_, facts) -> max bound (moduleFactsUniqueBound facts)) (reachedUniqueBound reached) modules
    }

-- | The modules and each module below them, with their facts.
--
-- A visit of one module adds the facts of all the modules of its group.
-- The other modules of the group are then known, and the function does not
-- read their imports. Thus 'reachImports' of each module must have the
-- imports of the full group, and not only of the module.
--
-- The visit starts from the largest result of the units below. Most of the
-- modules are in that result, because the units of a package import almost
-- the same modules. A new visit of each module for each unit is quadratic
-- in the number of modules.
reachModules :: [ModuleReach] -> ReachedModules
reachModules reaches = addReachedModules (snd (visitAll (Map.empty, []) reaches)) base
  where
    -- The new modules, as a table for the test and as a list.
    visitAll = foldl' visit
    visit found@(new, _) reach
      | Map.member origin (reachedInterfaces base) || Map.member origin new = found
      | otherwise = visitAll (foldl' add found (reachOwn reach)) (reachImports reach)
      where
        origin = reachOrigin reach
    add (new, modules) entry@(origin, _) = (Map.insert origin () new, entry : modules)
    base =
      case [found | reach <- reaches, Just found <- [reachKnown reach]] of
        [] -> ReachedModules Map.empty Map.empty 0
        first : rest -> foldl' larger first rest
    larger left right
      | Map.size (reachedInterfaces right) > Map.size (reachedInterfaces left) = right
      | otherwise = left
-- | The facts that a module declares, and the tables that the desugarer
-- reads from them. The tables are lazy: the first unit that desugars a
-- reference to the module makes them, and each later unit shares them.
--
-- The interface is also lazy: for a module of a store package, the first use
-- of a fact reads the type artifact of the module.
data ModuleFacts = ModuleFacts
  { moduleFactsInterface :: TcInterface,
    -- | A number above each unique in the facts.
    moduleFactsUniqueBound :: !Int,
    moduleFactsIndex :: Fc.FactIndex
  }

-- | The facts of a module whose interface is in memory. The first argument
-- makes the tables for the desugarer.
interfaceModuleFacts :: (TcInterface -> Fc.FactIndex) -> TcInterface -> ModuleFacts
interfaceModuleFacts indexOf interface = ModuleFacts interface (tcInterfaceUniqueBound interface) (indexOf interface)

-- | The modules of the dependency packages, by name, and their facts on
-- request.
data ModuleProvider = ModuleProvider
  { providerModules :: !(Map Text [Package]),
    providerResolved :: ModuleKey -> IO ResolvedModuleFacts,
    providerTyped :: ModuleKey -> IO TypedModuleFacts,
    -- | The digests of 'providerTyped'. For a module of a store package,
    -- the query reads only the digests file of the package.
    providerTypedDigests :: ModuleKey -> IO TypedModuleDigests,
    -- | Where each dependency package keeps the artifacts of its modules.
    providerRoots :: Map PackageId FilePath,
    providerReexports :: Map ModuleKey (PackageId, Text),
    -- | The instance facts of the given providers, merged as a unit merges
    -- the facts of the units below it. The provider keeps the result for
    -- each set of providers.
    providerInstanceFacts :: Set InstanceProvider -> IO InstanceFacts,
    -- | Decode an optimizer interface with the given action one time for
    -- each path. The caller reads only a file that exists, so the cache
    -- never holds an interface that a running unit has not written yet.
    providerReadInterface :: FilePath -> IO Fc.Program -> IO Fc.Program,
    -- | Read the digests of the parts of an optimizer interface with the
    -- given action one time for each path. The rule for a file that a
    -- running unit writes is that of 'providerReadInterface'.
    providerInterfaceParts :: FilePath -> IO (Maybe InterfacePartIndex) -> IO (Maybe InterfacePartIndex)
  }

-- | The modules that declare an instance, a family instance or a
-- @COMPLETE@ pragma of an interface.
interfaceInstanceProviders :: TcInterface -> Set InstanceProvider
interfaceInstanceProviders interface =
  Set.fromList
    ( map (first PackageId . iiDictOrigin) (tcInterfaceInstances interface)
        <> map (tyConOrigin . dfiiRepresentationTyCon) (tcInterfaceDataFamilyInstances interface)
        <> map tfiiOrigin (tcInterfaceTypeFamilyInstances interface)
        <> map completeSetOrigin (Set.toList (tcInterfaceCompleteSets interface))
    )
  where
    first transform (left, right) = (transform left, right)
    tyConOrigin tyCon = (tyConPackageId tyCon, tyConModuleName tyCon)

-- | The names of the modules that the dependency packages expose.
providerModuleNames :: ModuleProvider -> [Text]
providerModuleNames = Map.keys . providerModules

-- | The dependency packages that expose a module of the name.
providerPackagesOf :: ModuleProvider -> Text -> [Package]
providerPackagesOf provider name = Map.findWithDefault [] name (providerModules provider)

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
    cacheDigests :: Text -> IO PackageDigests -> IO PackageDigests,
    -- | The key is the module name and the package directory. The name
    -- is first: the directories of a store have a long common prefix, and
    -- a comparison of two keys read all of it.
    cacheResolved :: (Text, Text) -> IO ResolvedModuleFacts -> IO ResolvedModuleFacts,
    -- | The key is the package directory.
    cacheStoreTypes :: Text -> IO StoreTypes -> IO StoreTypes,
    cacheFacts :: FilePath -> IO TypeArtifact -> IO TypeArtifact,
    -- | The key is the path of an optimizer interface. Each unit reads the
    -- interfaces of the modules it imports, and many units import one
    -- module, so the cache decodes each interface one time.
    cacheInterfaces :: FilePath -> IO Fc.Program -> IO Fc.Program,
    -- | The key is the path of the digests of an optimizer interface.
    cacheInterfaceParts :: FilePath -> IO (Maybe InterfacePartIndex) -> IO (Maybe InterfacePartIndex)
  }

-- | The type facts of a store package.
data StoreTypes = StoreTypes
  { storeTypesIndex :: !PackageTypes,
    -- | What a consumer takes from each module. The values are lazy, and
    -- they share the import graph.
    storeTypesModules :: !(Map Text TypedModuleFacts)
  }

-- | An empty cache for the providers of one graph.
newProviderCache :: IO ProviderCache
newProviderCache = ProviderCache <$> newMemo <*> newMemo <*> newMemo <*> newPathMemo <*> newPathMemo <*> newPathMemo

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
providerCacheForGraph cache = (\interfaces parts -> cache {cacheInterfaces = interfaces, cacheInterfaceParts = parts}) <$> newPathMemo <*> newPathMemo

-- | A provider over the dependencies of a package, each with the modules
-- it exposes and where its facts come from, and the locator for every
-- package below them.
--
-- The provider keeps no facts of a graph package. The graph keeps them.
newModuleProvider :: (TcInterface -> Fc.FactIndex) -> ProviderCache -> PackageLocator -> [(Package, [Text], Map Text (Text, Text), PackageSource)] -> IO ModuleProvider
newModuleProvider indexOf cache locator dependencies = do
  instanceMemo <- newMemo
  let digestsMemo = cacheDigests cache
      moduleFacts types =
        let interface = moduleTypesInterface types
         in ModuleFacts interface (moduleTypesUniqueBound types) (indexOf interface)
      factsMemo = cacheFacts cache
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
      modules = LazyMap.map (map fst) moduleSources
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
      -- keeps the result. An entry is lazy: a package uses only a few of
      -- the exposed modules.
      moduleSources =
        LazyMap.fromListWith
          (flip (<>))
          [ (name, [(package, definingSource (ModuleKey package name))])
          | (package, names, _, _) <- dependencies,
            name <- names
          ]
      definingSource key@(ModuleKey package name) = do
        let (identity, original) = Map.findWithDefault (packageId package, name) key reexports
        source <- Map.lookup identity packages
        Just (source, original)
      moduleSource key@(ModuleKey package name) =
        case lookup package (Map.findWithDefault [] name moduleSources) of
          Just (Just found) -> pure found
          _ -> do
            let (identity, original) = Map.findWithDefault (packageId package, name) key reexports
            source <- locate identity
            pure (source, original)
      packageDigests directory directoryKey =
        digestsMemo directoryKey $
          readPackageDigests (packageDigestsPath directory)
            >>= maybe (ioError (userError ("The installed package has no digests: " <> directory))) pure
      moduleDigests directory directoryKey name = do
        digests <- packageDigests directory directoryKey
        maybe
          (ioError (userError ("The installed package has no digests for module " <> T.unpack name <> ": " <> directory)))
          pure
          (Map.lookup name (packageDigestsModules digests))
      -- The decoder makes a fact when a unit first looks it up, so the
      -- memo holds the bytes of the artifact and the facts in use.
      factsArtifact path = factsMemo path (readTypeArtifactFile path)
      resolved key = do
        (source, name) <- moduleSource key
        case source of
          GraphPackage {graphResolved} -> graphResolved name
          StorePackage directory directoryKey ->
            cacheResolved cache (name, directoryKey) $ do
              digest <- unsafeInterleaveIO (moduleScopeDigest <$> moduleDigests directory directoryKey name)
              let path = directory </> moduleNameDirectory name </> "resolve.cbor"
              -- A store package does not change while the graph runs, so
              -- the read can wait until a unit needs the exports.
              scope <- unsafeInterleaveIO $ do
                bytes <- BS.readFile path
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
      moduleInterface directory name = do
        let path = directory </> moduleNameDirectory name </> "type.cbor"
        artifact <- readTypeArtifactFile path
        unless (typeArtifactModuleName artifact == name) (ioError (userError ("Type artifact module name does not match " <> path)))
        pure (typeArtifactInterface artifact)
      typedAt identity source name =
        case source of
          GraphPackage {graphTyped} -> graphTyped name
          StorePackage directory directoryKey -> do
            types <- storeTypes identity directory directoryKey
            evaluate (storeModule directory types name)
      storeModule directory types name =
        fromMaybe
          (throw (userError ("The installed package has no types for module " <> T.unpack name <> ": " <> directory)))
          (Map.lookup name (storeTypesModules types))
      -- A store package does not change while the graph runs, so the read
      -- of a package below and of the facts of a module can wait until a
      -- unit needs them.
      storeTypes identity directory directoryKey =
        cacheStoreTypes cache directoryKey $ do
          index <- readPackageTypes identity (moduleInterface directory) directory
          digests <- unsafeInterleaveIO (packageDigests directory directoryKey)
          below <- forM (packageTypesPackages index) $ \package -> do
            find <-
              unsafeInterleaveIO $
                locate package >>= \source -> case source of
                  GraphPackage {graphTyped} -> pure (unsafePerformIO . graphTyped)
                  StorePackage belowDirectory belowKey -> storeModule belowDirectory <$> storeTypes package belowDirectory belowKey
            pure (package, find)
          let imported = LazyMap.fromList ((identity, storeModule directory types) : below)
              types = StoreTypes index (LazyMap.mapWithKey typedModule (packageTypesModules index))
              facts = LazyMap.map moduleFacts (packageTypesModules index)
              typedModule name entry =
                let origin = (name, identity)
                    imports = [(imported Map.! package) importName | (package, importName) <- moduleTypesImports entry]
                    -- The modules of one module group import each other, so
                    -- the reach takes their facts and not their reach.
                    own = [((member, identity), facts Map.! member) | member <- name : moduleTypesSiblings entry]
                    -- A module of a SOURCE import can be above this module.
                    -- Thus take its facts and not its reach.
                    boots = [((boot, identity), moduleTypesInterface (packageTypesModules index Map.! boot)) | boot <- moduleTypesBoots entry]
                    moduleDigest = fromMaybe (throw (userError ("The installed package has no digests for module " <> T.unpack name <> ": " <> directory))) (Map.lookup name (packageDigestsModules digests))
                 in TypedModuleFacts
                      { typedModuleInterface = moduleTypesInterface entry,
                        typedModuleReach = moduleReach origin own (map typedModuleReach imports),
                        typedModuleBootFacts = LazyMap.unions (LazyMap.fromList boots : map typedModuleBootFacts imports),
                        typedModuleTypeDigests = moduleTypeDigests moduleDigest,
                        -- Only a unit that imports the module needs its
                        -- providers.
                        typedModuleInstanceProviders =
                          Set.fromDistinctAscList (Map.findWithDefault [] name (typeArtifactInstanceProviders (unsafePerformIO (factsArtifact (directory </> moduleFactsArtifact moduleDigest))))),
                        typedModuleSuccess = True
                      }
          pure types
      -- Many units of a package see the same providers.
      providedInstances providers = instanceMemo providers $ do
        let byPackage = Map.fromListWith (<>) [(packageId', [name]) | (packageId', name) <- Set.toList providers]
        found <- forM (Map.toList byPackage) $ \(packageId', names) -> do
          source <- locate packageId'
          case source of
            GraphPackage {graphOwnFacts} -> map instanceFacts <$> graphOwnFacts names
            StorePackage directory directoryKey -> do
              types <- storeTypes packageId' directory directoryKey
              pure [packageTypesInstances (storeTypesIndex types) names]
        -- The facts of each unit are complete, so the merge needs no walk
        -- of the facts.
        evaluate (mergeInstanceFacts (concat found))
  pure
    ModuleProvider
      { providerModules = modules,
        providerResolved = resolved,
        providerTyped = typed,
        providerTypedDigests = typedDigests,
        providerRoots = Map.mapMaybe sourceRoot packages,
        providerReexports = reexports,
        providerInstanceFacts = providedInstances,
        providerReadInterface = cacheInterfaces cache,
        providerInterfaceParts = cacheInterfaceParts cache
      }

readTypeArtifactFile :: FilePath -> IO TypeArtifact
readTypeArtifactFile path = do
  bytes <- BS.readFile path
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

moduleNameDirectory :: Text -> FilePath
moduleNameDirectory = foldl (</>) "" . map T.unpack . T.splitOn "."
