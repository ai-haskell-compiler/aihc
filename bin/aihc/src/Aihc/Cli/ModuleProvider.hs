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
    providerResolved,
    providerTyped,
    providerTypedDigests,
    providerInstanceFacts,
    interfaceInstanceProviders,
    providerInterfaceParts,
    providerInterfaceFacts,
    providerReadInterface,
    moduleNameDirectory,
    readTypeArtifactFile,
    readPrivateTypeArtifactFile,
    privateTypeArtifactName,
  )
where

import Aihc.Cli.BuildStamp (ModuleDigests (..), PackageDigests (..), TypeDigests (..), VisibleFacts, packageDigestsPath, readStamp, visibleFact)
import Aihc.Cli.InterfaceReach (InterfaceFacts, InterfacePartIndex)
import Aihc.Cli.Memo (newMemo)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.TypeArtifact (TypeArtifact (..), decodeTypeArtifact)
import Aihc.Fc (interfaceFileName)
import Aihc.Fc qualified as Fc
import Aihc.Resolve (Exports, ModuleKey (..), Package (..), PackageId (..), packageIdText)
import Aihc.Tc (CompleteSet (..), DataFamilyInstanceInfo (..), InstanceFacts, InstanceInfo (..), MergeCheck (..), ModuleOrigin, TcInterface (..), TypeFamilyInstanceInfo (..), instanceFactsFromInterface, mergeTcInterfaces, tcInterfaceDataFamilyInstances, tcInterfaceInstances, tcInterfaceTypeFamilyInstances)
import Aihc.Tc.Types (tyConModuleName, tyConPackageId)
import Control.DeepSeq (NFData (..), force)
import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (nub)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.FilePath (pathSeparator, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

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
  { -- | The facts that the module declares.
    typedModuleInterface :: !TcInterface,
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
    -- | The modules whose instances the module sees.
    typedModuleInstanceProviders :: !(Set InstanceProvider),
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
data ModuleFacts = ModuleFacts
  { moduleFactsInterface :: !TcInterface,
    moduleFactsIndex :: Fc.FactIndex
  }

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
    providerInterfaceParts :: FilePath -> IO (Maybe InterfacePartIndex) -> IO (Maybe InterfacePartIndex),
    -- | The digests of the facts of an optimizer interface without a file of
    -- digests, from the given action, one time for each path. The rule for a
    -- file that a running unit writes is that of 'providerReadInterface'.
    providerInterfaceFacts :: FilePath -> IO InterfaceFacts -> IO InterfaceFacts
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
  { cacheDigests :: FilePath -> IO PackageDigests -> IO PackageDigests,
    -- | The key is the module name and the package directory. The name
    -- is first: the directories of a store have a long common prefix, and
    -- a comparison of two keys read all of it.
    cacheResolved :: (Text, Text) -> IO ResolvedModuleFacts -> IO ResolvedModuleFacts,
    cacheTyped :: (Text, Text) -> IO TypedModuleFacts -> IO TypedModuleFacts,
    cacheFacts :: FilePath -> IO TypeArtifact -> IO TypeArtifact,
    -- | The key is the path of an optimizer interface. Each unit reads the
    -- interfaces of the modules it imports, and many units import one
    -- module, so the cache decodes each interface one time.
    cacheInterfaces :: FilePath -> IO Fc.Program -> IO Fc.Program,
    -- | The key is the path of the digests of an optimizer interface.
    cacheInterfaceParts :: FilePath -> IO (Maybe InterfacePartIndex) -> IO (Maybe InterfacePartIndex),
    -- | The key is the path of an optimizer interface.
    cacheInterfaceFacts :: FilePath -> IO InterfaceFacts -> IO InterfaceFacts
  }

-- | An empty cache for the providers of one graph.
newProviderCache :: IO ProviderCache
newProviderCache = ProviderCache <$> newPathMemo <*> newMemo <*> newMemo <*> newPathMemo <*> newPathMemo <*> newPathMemo <*> newPathMemo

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
providerCacheForGraph cache = (\interfaces parts facts -> cache {cacheInterfaces = interfaces, cacheInterfaceParts = parts, cacheInterfaceFacts = facts}) <$> newPathMemo <*> newPathMemo <*> newPathMemo

-- | A provider over the dependencies of a package, each with the modules
-- it exposes and where its facts come from, and the locator for every
-- package below them.
--
-- The provider keeps no facts of a graph package. The graph keeps them.
newModuleProvider :: (TcInterface -> Fc.FactIndex) -> ProviderCache -> PackageLocator -> [(Package, [Text], Map Text (Text, Text), PackageSource)] -> IO ModuleProvider
newModuleProvider indexOf cache locator dependencies = do
  instanceMemo <- newMemo
  let digestsMemo = cacheDigests cache
      moduleFacts interface = ModuleFacts interface (indexOf interface)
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
      packageDigests directory =
        digestsMemo directory $
          readStamp (packageDigestsPath directory)
            >>= maybe (ioError (userError ("The installed package has no digests: " <> directory))) pure
      moduleDigests directory name = do
        digests <- packageDigests directory
        maybe
          (ioError (userError ("The installed package has no digests for module " <> T.unpack name <> ": " <> directory)))
          pure
          (Map.lookup name (packageDigestsModules digests))
      factsArtifact path =
        factsMemo path $ do
          artifact <- readTypeArtifactFile path
          _ <- evaluate (force (typeArtifactInterface artifact, typeArtifactInstanceProviders artifact))
          pure artifact
      resolved key = do
        (source, name) <- moduleSource key
        case source of
          GraphPackage {graphResolved} -> graphResolved name
          StorePackage directory directoryKey ->
            cacheResolved cache (name, directoryKey) $ do
              digest <- unsafeInterleaveIO (moduleScopeDigest <$> moduleDigests directory name)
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
          StorePackage directory _ -> do
            digests <- moduleDigests directory name
            pure (TypedModuleDigests (visibleFact (packageIdText identity) name (moduleTypeDigests digests)) True True)
      -- The type artifact of a module of a store package. The memo of the
      -- facts artifacts also holds these, by their path.
      moduleArtifact directory name = do
        let path = directory </> moduleNameDirectory name </> "type.cbor"
        artifact <- factsMemo path (readTypeArtifactFile path >>= \found -> evaluate (force (typeArtifactInterface found)) >> pure found)
        unless (typeArtifactModuleName artifact == name) (ioError (userError ("Type artifact module name does not match " <> path)))
        pure artifact
      typedAt identity source name =
        case source of
          GraphPackage {graphTyped} -> graphTyped name
          StorePackage directory directoryKey ->
            cacheTyped cache (name, directoryKey) $ do
              digests <- moduleDigests directory name
              artifact <- moduleArtifact directory name
              facts <- factsArtifact (directory </> moduleFactsArtifact digests)
              -- The modules of one module group import each other, so
              -- the reach takes their facts and not their reach.
              siblings <- forM (typeArtifactSiblings artifact) $ \sibling ->
                (,) (sibling, identity) . moduleFacts . typeArtifactInterface <$> moduleArtifact directory sibling
              imports <- forM (typeArtifactImports artifact) $ \(importIdentity, importName) -> do
                importSource <- locate importIdentity
                typedAt importIdentity importSource importName
              -- A module of a SOURCE import can be above this module. Thus
              -- take its facts and not its reach. The package is complete, so
              -- the artifact of the real module is there.
              boots <- forM (typeArtifactBoots artifact) $ \boot -> do
                bootInterface <- unsafeInterleaveIO (typeArtifactInterface <$> moduleArtifact directory boot)
                pure ((boot, identity), bootInterface)
              let providers = Set.fromList (Map.findWithDefault [] name (typeArtifactInstanceProviders facts))
                  interface = typeArtifactInterface artifact
                  origin = (name, identity)
                  reach = moduleReach origin ((origin, moduleFacts interface) : siblings) (map typedModuleReach imports)
                  bootFacts = LazyMap.unions (LazyMap.fromList boots : map typedModuleBootFacts imports)
              evaluate (force (TypedModuleFacts interface reach bootFacts (moduleTypeDigests digests) providers True))
      -- Many units of a package see the same providers.
      instanceFacts providers = instanceMemo providers $ do
        let byPackage = Map.fromListWith (<>) [(packageId', [name]) | (packageId', name) <- Set.toList providers]
        interfaces <- forM (Map.toList byPackage) $ \(packageId', names) -> do
          source <- locate packageId'
          case source of
            GraphPackage {graphOwnFacts} -> graphOwnFacts names
            StorePackage directory _ -> do
              digests <- packageDigests directory
              let paths = nub [moduleFactsArtifact entry | name <- names, Just entry <- [Map.lookup name (packageDigestsModules digests)]]
              forM paths $ \path -> typeArtifactInterface <$> factsArtifact (directory </> path)
        -- The facts of each unit are complete, so the merge needs no walk
        -- of the facts.
        evaluate (instanceFactsFromInterface (mergeTcInterfaces TrustMergedFacts (concat interfaces)))
  pure
    ModuleProvider
      { providerModules = modules,
        providerResolved = resolved,
        providerTyped = typed,
        providerTypedDigests = typedDigests,
        providerRoots = Map.mapMaybe sourceRoot packages,
        providerReexports = reexports,
        providerInstanceFacts = instanceFacts,
        providerReadInterface = cacheInterfaces cache,
        providerInterfaceParts = cacheInterfaceParts cache,
        providerInterfaceFacts = cacheInterfaceFacts cache
      }

readTypeArtifactFile :: FilePath -> IO TypeArtifact
readTypeArtifactFile path = do
  bytes <- BL.readFile path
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

instance NFData TypedModuleFacts where
  -- Each interface of the reach is in normal form when the reach gets it.
  -- The boot facts stay lazy.
  rnf (TypedModuleFacts interface reach _ typeDigests providers success) =
    rnf interface `seq` rnf (reachOrigin reach) `seq` typeDigests `seq` rnf providers `seq` rnf success
