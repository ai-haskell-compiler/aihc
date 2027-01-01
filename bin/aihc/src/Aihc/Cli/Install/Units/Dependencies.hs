
-- | The results of the units that a unit depends on.
module Aihc.Cli.Install.Units.Dependencies
  ( lookupRuntime,
    readDependencyResults,
    localReexportExports,
    aliasedExports,
    localReexportFacts,
    localReexportInputs,
    unitImportedTypes,
    importedInstanceFacts,
    completeInstanceFacts,
    importedModuleReaches,
    unitExternalDigests,
    unitsExternalDigests,
    topDependencyResults,
  )
where

import Aihc.Cli.Install.Source
  ( byModuleFromList,
    byModuleLookupName,
    byModuleUnions,
    externalTypedDigests,
    externalTypedFacts,
    importSelects,
    sourceDependencies,
    withWiredModules,
  )
import Aihc.Cli.Install.Types
  ( ByModule,
    PackageTaskContext (..),
    SourceUnit (..),
    TypeUnitResult (..),
    UnitFacts (..),
    UnitId (..),
    UnitRuntime (..),
    sourceName,
  )
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    ModuleProvider,
    ModuleReach (..),
    TypedModuleDigests (..),
    TypedModuleFacts (..),
    importedFactEnv,
    instanceReach,
    interfaceInstanceProviders,
    otherInstanceProviders,
    providerInstanceFacts,
    providerInstanceInterfaces,
    reachModules,
    reachesInstanceProviders,
  )
import Aihc.Resolve
  ( ModuleExports,
    ModuleKey (..),
    Package (..),
    lookupModuleExport,
    moduleExportsFromList,
    moduleExportsWithOrigins,
  )
import Aihc.Tc
  ( InstanceFacts,
    TcInterface (..),
    TcModuleIdentity (..),
    addInstanceFacts,
    addNewInstanceFacts,
    comparedInstanceFacts,
    factEnvInterface,
    instanceFactsInterface,
  )
import Control.Concurrent.STM (TMVar, atomically, readTMVar)
import Data.IntSet qualified as IntSet
import Data.Foldable (maximumBy)
import Data.List (foldl', sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Ord (Down (..), comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

lookupRuntime :: Map.Map UnitId UnitRuntime -> UnitId -> UnitRuntime
lookupRuntime runtimes identifier =
  fromMaybe (error "missing unit runtime") (Map.lookup identifier runtimes)

readDependencyResults :: (UnitRuntime -> TMVar value) -> Map.Map UnitId UnitRuntime -> [UnitId] -> IO [value]
readDependencyResults select runtimes =
  -- One transaction reads all the results. A unit can have thousands of
  -- units below it, and a transaction costs more than a read.
  atomically . mapM (readTMVar . select . lookupRuntime runtimes)

-- | Add the local module aliases of the package to the exports. The
-- identities of the entities do not change. See 'packageLocalReexports'.
localReexportExports :: PackageTaskContext -> ModuleExports -> ModuleExports
localReexportExports context = aliasedExports (taskResolvePackage context) (taskLocalReexports context)

-- | Add the module aliases of a package to the exports. The map goes from
-- the alias to its original module of the package.
aliasedExports :: Package -> Map.Map Text Text -> ModuleExports -> ModuleExports
aliasedExports package aliases exports
  | Map.null aliases = exports
  | otherwise =
      moduleExportsWithOrigins [(ModuleKey package name, (packageId package, original)) | (name, original) <- Map.toList aliases] $
        moduleExportsFromList
          [ (ModuleKey package name, scope)
          | (name, original) <- Map.toList aliases,
            Just scope <- [lookupModuleExport (ModuleKey package original) exports]
          ]
          <> exports

-- | Add the local module aliases of the package to the facts of each
-- module. See 'packageLocalReexports'.
localReexportFacts :: PackageTaskContext -> ByModule value -> ByModule value
localReexportFacts context = aliasedFacts (taskResolvePackage context) (taskLocalReexports context)

-- | Add the module aliases of a package to the facts of each module, as
-- 'aliasedExports' does for the exports.
aliasedFacts :: Package -> Map.Map Text Text -> ByModule value -> ByModule value
aliasedFacts package aliases facts
  | Map.null aliases = facts
  | otherwise =
      byModuleUnions
        [ byModuleFromList
            [ (ModuleKey package name, value)
            | (name, original) <- Map.toList aliases,
              Just value <- [lookup package (byModuleLookupName original facts)]
            ],
          facts
        ]

-- | The stamp input of the local module aliases of the package. A package
-- with no aliases has no input, thus its stamps do not change.
localReexportInputs :: PackageTaskContext -> [(Text, Text)]
localReexportInputs context =
  [("options:reexports", T.pack (show (taskLocalReexports context))) | not (Map.null (taskLocalReexports context))]

-- | The type facts that the modules of a unit import: the facts of the
-- units below it and of the dependency packages.
unitImportedTypes :: PackageTaskContext -> Map.Map UnitId UnitRuntime -> SourceUnit -> IO TcInterface
unitImportedTypes context runtimes unit = do
  dependencyResults <- readDependencyResults runtimeTypeResult runtimes (sourceUnitDependencies unit)
  let provider = taskModuleProvider context
      resolvePackage = taskResolvePackage context
      sources = sourceUnitSources unit
      unitNames = map sourceName sources
      dependencies = withWiredModules (concatMap sourceDependencies sources)
  externalTyped <- externalTypedFacts provider resolvePackage unitNames dependencies
  dependencyFacts <- mapM typeUnitFacts dependencyResults
  (importedInstances, _) <- importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped
  let reaches = importedModuleReaches (taskLocalReexports context) resolvePackage unitNames dependencies dependencyFacts externalTyped
  -- A splice needs one interface, so this merges the facts of each module
  -- that the unit can refer to.
  pure $
    factEnvInterface
      (importedFactEnv (reachModules reaches) importedInstances)

-- | The instance facts that a unit sees from the units below it and from
-- the dependency packages, and the modules that declare these instances.
-- The facts of the units are in the order of 'sourceUnitDependencies'.
--
-- A unit that is checked in this build has all the instance facts that it
-- sees. The function starts with the largest of these facts. Then it adds the
-- own facts of the units that this unit does not have below it. Thus the
-- cost does not depend on the number of all units below. If each dependency
-- reused its artifacts, the function takes the own facts of each unit below.
--
-- The facts of the dependency packages come from the providers of the
-- modules that the unit imports, which can be in packages below the
-- dependencies. A provider gives all the facts of its unit. Thus, when the
-- largest facts have each of these providers, they have all of these facts.
importedInstanceFacts :: ModuleProvider -> Map.Map UnitId UnitRuntime -> Package -> SourceUnit -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> IO (InstanceFacts, Set.Set InstanceProvider)
importedInstanceFacts provider runtimes resolvePackage unit dependencyFacts externalTyped =
  completeInstanceFacts provider resolvePackage unitBelow ownFacts unit (zip (sourceUnitDependencies unit) dependencyFacts) externalTyped
  where
    unitBelow = sourceUnitBelow . runtimeUnit . lookupRuntime runtimes
    ownFacts missing = do
      results <- readDependencyResults runtimeTypeResult runtimes missing
      mapM (fmap unitFactsOwnInstanceInterface . typeUnitFacts) results

-- | 'importedInstanceFacts' for a caller that keeps its units in a different
-- form. The arguments give the units below a unit, and the own instance
-- facts of units.
completeInstanceFacts :: ModuleProvider -> Package -> (UnitId -> IntSet.IntSet) -> ([UnitId] -> IO [TcInterface]) -> SourceUnit -> [(UnitId, UnitFacts)] -> [(ModuleKey, TypedModuleFacts)] -> IO (InstanceFacts, Set.Set InstanceProvider)
completeInstanceFacts provider resolvePackage unitBelow ownFacts unit dependencyFacts externalTyped = do
  own <- ownFacts (map UnitId (IntSet.toAscList missing))
  let baseProviders = maybe Set.empty (\(_, _, facts) -> unitFactsInstanceProviders facts) base
      baseFacts = fmap (\(_, facts, _) -> facts) base
      visibleProviders = addExternalProviders (maybe Map.empty (\(_, _, facts) -> modulesBelow facts) base) baseProviders
  start <- case baseFacts of
    Nothing -> packageInstanceFacts visibleProviders
    Just known
      | Set.size visibleProviders == Set.size baseProviders -> pure known
      | otherwise -> do
          external <- providerInstanceFacts provider (addExternalProviders Map.empty Set.empty)
          pure (addInstanceFacts known (instanceFactsInterface external))
  pure
    ( foldl' addInstanceFacts start own,
      foldl' addProviders visibleProviders (map interfaceInstanceProviders own)
    )
  where
    -- A dependency that is below a different dependency adds no facts.
    belowDependencies = IntSet.unions [unitBelow dependency | (dependency, _) <- dependencyFacts]
    topDependencies = [dependency | dependency@(UnitId identifier, _) <- dependencyFacts, not (identifier `IntSet.member` belowDependencies)]
    -- The units that a dependency with complete facts covers, these facts,
    -- and all facts of the dependency.
    base =
      listToMaybe . sortOn (\(covered, _, _) -> Down (IntSet.size covered)) $
        [ (IntSet.insert identifier (unitBelow dependency), complete, facts)
        | (dependency@(UnitId identifier), facts) <- topDependencies,
          Just complete <- [unitFactsInstances facts]
        ]
    missing = maybe id (\(covered, _, _) -> (`IntSet.difference` covered)) base (sourceUnitBelow unit)
    -- The facts of the given providers, when no unit below has complete
    -- facts. This is the start of a package.
    --
    -- The function starts with the facts that the largest imported module
    -- gives. The unit of that module saw all of these facts, thus it compared
    -- their family instances, and this unit compares only the instances that
    -- it adds to them. If the module is in a package of the same graph, its
    -- unit also has the facts with their indexes.
    packageInstanceFacts providers =
      case maximumBy (comparing (reachSize . typedModuleReach)) <$> NonEmpty.nonEmpty (map snd externalTyped) of
        Nothing -> providerInstanceFacts provider providers
        Just largest -> do
          let known = reachInstanceProviders (typedModuleReach largest)
              others = Set.difference providers known
          start <- maybe (comparedInstanceFacts <$> providerInstanceFacts provider known) pure (typedModuleInstances largest)
          if Set.null others
            then pure start
            else addNewInstanceFacts start <$> providerInstanceInterfaces provider others
    -- The providers that the modules of the dependency packages add to the
    -- given providers.
    --
    -- A unit sees the providers of each module below it. Thus a module that
    -- is below the unit of the given providers adds nothing, and nor does a
    -- module that is one of these providers.
    addExternalProviders below start =
      foldl' addDependency (addProviders start external) [unitFactsInstanceProviders facts | (_, facts) <- topDependencies]
      where
        external
          | Map.null below = reachesInstanceProviders newModules
          | otherwise = Set.fromList (otherInstanceProviders below newModules)
        newModules =
          [ reach
          | (_, facts) <- externalTyped,
            let reach = typedModuleReach facts
                (name, package) = reachOrigin reach,
            not (Set.member (TcModuleIdentity package name) start)
          ]
        addDependency known providers
          | providers `Set.isSubsetOf` known = known
          | otherwise = addProviders known (otherProviders providers)
    -- Almost always the set has the new providers already. Then the result
    -- is the same object.
    addProviders known providers
      | providers `Set.isSubsetOf` known = known
      | Set.null known = providers
      | otherwise = Set.union known providers
    -- The modules of a unit and each module below them. See 'instanceReach'.
    modulesBelow facts =
      case concatMap (Map.elems . snd) (MonoidMap.toList (unitFactsReach facts)) of
        reach : _ -> instanceReach reach
        [] -> Map.empty
    -- The providers of the other packages. The package is the first part of
    -- a provider, so the providers of one package are next to each other.
    otherProviders providers =
      let (before, rest) = Set.spanAntitone ((< packageId resolvePackage) . moduleIdentityPackage) providers
       in Set.union before (Set.dropWhileAntitone ((== packageId resolvePackage) . moduleIdentityPackage) rest)

-- | The reach of each module that the modules of a unit import. Every
-- package that holds an imported module contributes its module: the keys
-- of the facts carry the package, so the modules of two packages with one
-- name do not collide.
importedModuleReaches :: Map.Map Text Text -> Package -> [Text] -> [(Maybe Text, Text)] -> [UnitFacts] -> [(ModuleKey, TypedModuleFacts)] -> [ModuleReach]
importedModuleReaches aliases resolvePackage unitNames dependencies dependencyFacts externalTyped =
  Map.elems
    ( Map.fromList
        [ ((package, name), reach)
        | dependency@(_, name) <- dependencies,
          (package, reach) <- byModuleLookupName name availableReach,
          importSelects resolvePackage unitNames dependency package
        ]
    )
  where
    dependencyReach = byModuleFromList [(key, typedModuleReach facts) | (key, facts) <- externalTyped]
    availableReach = aliasedFacts resolvePackage aliases (byModuleUnions (map unitFactsReach dependencyFacts ++ [dependencyReach]))

-- | The digests of the modules that a unit imports from other packages.
unitExternalDigests :: PackageTaskContext -> SourceUnit -> IO [(ModuleKey, TypedModuleDigests)]
unitExternalDigests context unit = unitsExternalDigests context [unit]

-- | The digests of the modules that some units import from other packages,
-- each module one time.
unitsExternalDigests :: PackageTaskContext -> [SourceUnit] -> IO [(ModuleKey, TypedModuleDigests)]
unitsExternalDigests context units =
  externalTypedDigests (taskModuleProvider context) (taskResolvePackage context) (map sourceName sources) (withWiredModules imports)
  where
    sources = concatMap sourceUnitSources units
    imports = case units of
      [_] -> concatMap sourceDependencies sources
      _ -> Set.toAscList (Set.fromList (concatMap sourceDependencies sources))

-- | The results of the dependencies of a unit that are not below a different
-- dependency. The second list has the results of all dependencies.
topDependencyResults :: Map.Map UnitId UnitRuntime -> SourceUnit -> [TypeUnitResult] -> [TypeUnitResult]
topDependencyResults runtimes unit results =
  [result | (UnitId dependency, result) <- zip (sourceUnitDependencies unit) results, not (dependency `IntSet.member` belowDependencies)]
  where
    belowDependencies = IntSet.unions [sourceUnitBelow (runtimeUnit (lookupRuntime runtimes dependency)) | dependency <- sourceUnitDependencies unit]
