-- | Semantic facts for module imports and exports.
module Aihc.Tc.Interface
  ( TcInterface (..),
    InstanceKey,
    tcInterfaceTerms,
    tcInterfaceTyCons,
    tcInterfaceDataTypes,
    tcInterfaceClasses,
    tcInterfaceInstances,
    tcInterfaceDataFamilyInstances,
    tcInterfaceTypeFamilyInstances,
    tcInterfacePatSyns,
    tcInterfaceForeignImports,
    tcInterfaceFromLists,
    emptyTcInterface,
    evaluateTcInterfaceMaps,
    MergeCheck (..),
    mergeTcInterface,
    mergeTcInterfaces,

    -- * Partition of facts
    tcInterfaceInstanceFacts,
    tcInterfaceWithoutInstanceFacts,
    partitionTcInterfaceByModule,
    tcInterfaceOfModule,

    -- * Instance facts
    InstanceFacts (..),
    instanceFacts,
    mergeInstanceFacts,

    -- * Facts by the module of their origin
    ModuleOrigin,
    FactEnv,
    emptyFactEnv,
    factEnvFromInterface,
    factEnvFromModules,
    factEnvFromModulesBounded,
    factEnvWithBoots,
    factEnvHasModule,
    factEnvUniqueBound,
    factEnvExtra,
    factEnvInstances,
    factEnvInterface,
    entityOrigin,
    globalNameOrigin,
    factEnvTerm,
    factEnvTermPackages,
    termKeysNamed,
    factEnvTyCon,
    factEnvTypeFamily,
    factEnvTypeSynonym,
    factEnvInstancesOfModule,
    factEnvKindPolymorphicTyCon,
    factEnvDataType,
    factEnvClass,
    factEnvPatSyn,
    factEnvForeignImport,
    factEnvRequiredTypeArguments,
    factEnvTyCons,
    factEnvDataTypes,
    factEnvClasses,
    factEnvPatSyns,
    factEnvModuleDataTypes,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Annotations (TcForeignImportInfo)
import Aihc.Tc.Env
import Aihc.Tc.Types
import Control.DeepSeq (NFData)
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)

-- | Semantic facts for type checks across module groups.
-- This interface contains no term implementations.
--
-- Each map uses global identities as keys.
-- Map operations can share unchanged subtrees with the checker state.
-- The list views below use key order.
--
-- The maps are lazy fields, because an interface can come from a file. The
-- decoder makes a map when a consumer first reads it.
data TcInterface = TcInterface
  { tcInterfaceTermMap :: Map.Map Entity TypeScheme,
    tcInterfaceTyConMap :: Map.Map GlobalName TyConInfo,
    tcInterfaceDataTypeMap :: Map.Map GlobalName DataTypeInfo,
    tcInterfaceClassMap :: Map.Map GlobalName ClassInfo,
    tcInterfaceInstanceMap :: Map.Map InstanceKey InstanceInfo,
    tcInterfaceDataFamilyInstanceMap :: Map.Map TcAxiomKey DataFamilyInstanceInfo,
    tcInterfaceTypeFamilyInstanceMap :: Map.Map TcAxiomKey TypeFamilyInstanceInfo,
    tcInterfacePatSynMap :: Map.Map Entity PatSynInfo,
    -- | The checked calling convention of each foreign import.
    tcInterfaceForeignImportMap :: Map.Map Entity TcForeignImportInfo,
    -- | The required type arguments of each function that has some.
    tcInterfaceRequiredArgumentMap :: Map.Map Entity [RequiredTypeArgument],
    -- | The @COMPLETE@ pragmas. As in GHC, a pragma applies in each module
    -- that can see its module, as an instance does.
    tcInterfaceCompleteSets :: Set.Set CompleteSet,
    -- | A number above each unique in the facts. Each type checker run
    -- starts its unique supply at 0, so two runs can give one unique to two
    -- variables. A run that imports these facts starts its supply here, so
    -- a fresh variable never has the unique of an imported variable.
    tcInterfaceUniqueBound :: !Int
  }
  deriving (Eq, Show, Read, Generic)

instance NFData TcInterface

tcInterfaceTerms :: TcInterface -> [(Entity, TypeScheme)]
tcInterfaceTerms = Map.toList . tcInterfaceTermMap

tcInterfaceTyCons :: TcInterface -> [TyConInfo]
tcInterfaceTyCons = Map.elems . tcInterfaceTyConMap

tcInterfaceDataTypes :: TcInterface -> [DataTypeInfo]
tcInterfaceDataTypes = Map.elems . tcInterfaceDataTypeMap

tcInterfaceClasses :: TcInterface -> [ClassInfo]
tcInterfaceClasses = Map.elems . tcInterfaceClassMap

tcInterfaceInstances :: TcInterface -> [InstanceInfo]
tcInterfaceInstances = Map.elems . tcInterfaceInstanceMap

tcInterfaceDataFamilyInstances :: TcInterface -> [DataFamilyInstanceInfo]
tcInterfaceDataFamilyInstances = Map.elems . tcInterfaceDataFamilyInstanceMap

tcInterfaceTypeFamilyInstances :: TcInterface -> [TypeFamilyInstanceInfo]
tcInterfaceTypeFamilyInstances = Map.elems . tcInterfaceTypeFamilyInstanceMap

tcInterfacePatSyns :: TcInterface -> [PatSynInfo]
tcInterfacePatSyns = Map.elems . tcInterfacePatSynMap

tcInterfaceForeignImports :: TcInterface -> [(Entity, TcForeignImportInfo)]
tcInterfaceForeignImports = Map.toList . tcInterfaceForeignImportMap

-- | Build an interface from lists of facts. Two facts with one identity
-- must be equal. The first argument is the unique bound: a number above
-- each unique in the facts. The next check gets new uniques from this
-- number, so a bound that is too low lets two type variables share one
-- unique.
tcInterfaceFromLists :: Int -> [(Entity, TypeScheme)] -> [TyConInfo] -> [DataTypeInfo] -> [ClassInfo] -> [InstanceInfo] -> [DataFamilyInstanceInfo] -> [TypeFamilyInstanceInfo] -> [PatSynInfo] -> [(Entity, TcForeignImportInfo)] -> [(Entity, [RequiredTypeArgument])] -> [CompleteSet] -> TcInterface
tcInterfaceFromLists uniqueBound terms tyCons dataTypes classes instances dataFamilyInstances typeFamilyInstances patSyns foreignImports requiredArguments completeSets =
  TcInterface
    { tcInterfaceTermMap = fromListChecked "term interface" id terms,
      tcInterfaceTyConMap = fromListChecked "type constructor interface" (keyed (tyConKey . tciTyCon)) tyCons,
      tcInterfaceDataTypeMap = fromListChecked "data type interface" (keyed dataTypeKey) dataTypes,
      tcInterfaceClassMap = fromListChecked "class interface" (keyed classInfoKey) classes,
      tcInterfaceInstanceMap = fromListChecked "instance interface" (keyed instanceInfoKey) instances,
      tcInterfaceDataFamilyInstanceMap = fromListChecked "data family instance interface" (keyed dataFamilyAxiomKey) dataFamilyInstances,
      tcInterfaceTypeFamilyInstanceMap = fromListChecked "type family instance interface" (keyed typeFamilyAxiomKey) typeFamilyInstances,
      tcInterfacePatSynMap = fromListChecked "pattern synonym interface" (keyed patSynKey) patSyns,
      tcInterfaceForeignImportMap = fromListChecked "foreign import interface" id foreignImports,
      tcInterfaceRequiredArgumentMap = fromListChecked "required type argument interface" id requiredArguments,
      tcInterfaceCompleteSets = Set.fromList completeSets,
      tcInterfaceUniqueBound = uniqueBound
    }
  where
    keyed key value = (key value, value)
    fromListChecked label key = Map.fromListWithKey (conflict label) . map key

emptyTcInterface :: TcInterface
emptyTcInterface =
  TcInterface
    { tcInterfaceTermMap = Map.empty,
      tcInterfaceTyConMap = Map.empty,
      tcInterfaceDataTypeMap = Map.empty,
      tcInterfaceClassMap = Map.empty,
      tcInterfaceInstanceMap = Map.empty,
      tcInterfaceDataFamilyInstanceMap = Map.empty,
      tcInterfaceTypeFamilyInstanceMap = Map.empty,
      tcInterfacePatSynMap = Map.empty,
      tcInterfaceForeignImportMap = Map.empty,
      tcInterfaceRequiredArgumentMap = Map.empty,
      tcInterfaceCompleteSets = Set.empty,
      tcInterfaceUniqueBound = 0
    }

-- | The same interface, with each map in weak head normal form.
evaluateTcInterfaceMaps :: TcInterface -> TcInterface
evaluateTcInterfaceMaps interface =
  tcInterfaceTermMap interface `seq`
    tcInterfaceTyConMap interface `seq`
      tcInterfaceDataTypeMap interface `seq`
        tcInterfaceClassMap interface `seq`
          tcInterfaceInstanceMap interface `seq`
            tcInterfaceDataFamilyInstanceMap interface `seq`
              tcInterfaceTypeFamilyInstanceMap interface `seq`
                tcInterfacePatSynMap interface `seq`
                  tcInterfaceForeignImportMap interface `seq`
                    tcInterfaceRequiredArgumentMap interface `seq`
                      tcInterfaceCompleteSets interface `seq`
                        interface

-- | The policy for facts with the same identity.
--
-- 'CheckMergedFacts' compares facts with the same identity on both sides.
-- These comparisons can include all imported facts for each module group.
-- 'TrustMergedFacts' omits these comparisons and keeps the left value.
-- The caller must ensure that both sides agree.
data MergeCheck
  = CheckMergedFacts
  | TrustMergedFacts
  deriving (Eq, Show)

-- | Merge interfaces with the specified policy.
-- Facts with one identity must be equal.
-- The first interface supplies the value for each shared identity.
mergeTcInterfaces :: MergeCheck -> [TcInterface] -> TcInterface
mergeTcInterfaces _ [] = emptyTcInterface
mergeTcInterfaces check (first : rest) = List.foldl' (mergeTcInterface check) first rest

mergeTcInterface :: MergeCheck -> TcInterface -> TcInterface -> TcInterface
mergeTcInterface check left right =
  TcInterface
    { tcInterfaceTermMap = merge "term interface" tcInterfaceTermMap,
      tcInterfaceTyConMap = merge "type constructor interface" tcInterfaceTyConMap,
      tcInterfaceDataTypeMap = merge "data type interface" tcInterfaceDataTypeMap,
      tcInterfaceClassMap = merge "class interface" tcInterfaceClassMap,
      tcInterfaceInstanceMap = merge "instance interface" tcInterfaceInstanceMap,
      tcInterfaceDataFamilyInstanceMap = merge "data family instance interface" tcInterfaceDataFamilyInstanceMap,
      tcInterfaceTypeFamilyInstanceMap = merge "type family instance interface" tcInterfaceTypeFamilyInstanceMap,
      tcInterfacePatSynMap = merge "pattern synonym interface" tcInterfacePatSynMap,
      tcInterfaceForeignImportMap = merge "foreign import interface" tcInterfaceForeignImportMap,
      tcInterfaceRequiredArgumentMap = merge "required type argument interface" tcInterfaceRequiredArgumentMap,
      tcInterfaceCompleteSets = Set.union (tcInterfaceCompleteSets left) (tcInterfaceCompleteSets right),
      tcInterfaceUniqueBound = max (tcInterfaceUniqueBound left) (tcInterfaceUniqueBound right)
    }
  where
    merge :: (Ord key, Show key, Eq value) => String -> (TcInterface -> Map.Map key value) -> Map.Map key value
    merge label select = case check of
      CheckMergedFacts -> Map.unionWithKey (conflict label) (select left) (select right)
      TrustMergedFacts -> Map.union (select left) (select right)

conflict :: (Show key, Eq value) => String -> key -> value -> value -> value
conflict label key left right
  | left == right = left
  | otherwise = error ("conflicting " <> label <> " key: " <> show key)

-- | Only the instances, the family instances and the @COMPLETE@ pragmas of
-- an interface. An instance search reads all of these facts, so a module
-- group gets them as the extra facts of its 'FactEnv'.
tcInterfaceInstanceFacts :: TcInterface -> TcInterface
tcInterfaceInstanceFacts interface =
  emptyTcInterface
    { tcInterfaceInstanceMap = tcInterfaceInstanceMap interface,
      tcInterfaceDataFamilyInstanceMap = tcInterfaceDataFamilyInstanceMap interface,
      tcInterfaceTypeFamilyInstanceMap = tcInterfaceTypeFamilyInstanceMap interface,
      tcInterfaceCompleteSets = tcInterfaceCompleteSets interface,
      tcInterfaceUniqueBound = tcInterfaceUniqueBound interface
    }

-- | An interface without the facts of 'tcInterfaceInstanceFacts'.
tcInterfaceWithoutInstanceFacts :: TcInterface -> TcInterface
tcInterfaceWithoutInstanceFacts interface =
  interface
    { tcInterfaceInstanceMap = Map.empty,
      tcInterfaceDataFamilyInstanceMap = Map.empty,
      tcInterfaceTypeFamilyInstanceMap = Map.empty,
      tcInterfaceCompleteSets = Set.empty
    }

-- | An interface with instance facts, and the tables that an instance
-- search reads from them. The tables are lazy.
--
-- 'mergeInstanceFacts' merges the tables of its arguments. The module
-- groups of a package see almost the same instances, and a new table for
-- each group costs time in proportion to all the instances below it.
data InstanceFacts = InstanceFacts
  { instanceFactsInterface :: !TcInterface,
    instanceFactsIndex :: InstanceIndex,
    -- | The instances by the package that declares them.
    instanceFactsPackages :: Map.Map Text (Map.Map InstanceKey InstanceInfo),
    -- | The type family equations, by the family.
    instanceFactsEquations :: Map.Map TyCon (Map.Map TcAxiomKey TypeFamilyInstanceInfo)
  }
  deriving (Show)

-- | The tables of the instances of an interface.
instanceFacts :: TcInterface -> InstanceFacts
instanceFacts interface =
  InstanceFacts
    { instanceFactsInterface = interface,
      instanceFactsIndex = instanceIndexFromMap (tcInterfaceInstanceMap interface),
      instanceFactsPackages = LazyMap.fromDistinctAscList (byPackage (tcInterfaceInstanceMap interface)),
      instanceFactsEquations = familyEquations (tcInterfaceTypeFamilyInstanceMap interface)
    }
  where
    -- The key of an instance starts with its package.
    byPackage instances =
      case Map.lookupMin instances of
        Nothing -> []
        Just (((package, _), _), _) ->
          let (own, rest) = Map.spanAntitone ((== package) . fst . fst) instances
           in (package, own) : byPackage rest

-- | Merge facts that agree on each shared identity. Put the facts with the
-- most instances first.
mergeInstanceFacts :: [InstanceFacts] -> InstanceFacts
mergeInstanceFacts facts =
  case facts of
    [] -> instanceFacts emptyTcInterface
    first : rest -> List.foldl' merge first rest
  where
    merge left right =
      InstanceFacts
        { instanceFactsInterface = mergeTcInterface TrustMergedFacts (instanceFactsInterface left) (instanceFactsInterface right),
          instanceFactsIndex =
            if instanceIndexNull (instanceFactsIndex right)
              then instanceFactsIndex left
              else mergeInstanceIndex (instanceFactsIndex left) (instanceFactsIndex right),
          instanceFactsPackages = LazyMap.unionWith Map.union (instanceFactsPackages left) (instanceFactsPackages right),
          instanceFactsEquations =
            if Map.null (instanceFactsEquations right)
              then instanceFactsEquations left
              else LazyMap.unionWith Map.union (instanceFactsEquations left) (instanceFactsEquations right)
        }

-- | Split the interface of a unit by the module that declares each fact.
--
-- The first result gives the facts of each module of the unit. The second
-- result gives the facts that no module of the unit declares, without the
-- instances. The type checker registers such a fact for a type constructor
-- of a different module, for example a tuple. Each module also keeps these
-- facts, so its artifact is complete.
partitionTcInterfaceByModule :: PackageId -> [Text] -> TcInterface -> (Map.Map Text TcInterface, TcInterface)
partitionTcInterfaceByModule package unitNames interface =
  (Map.fromList [(name, moduleFacts name) | name <- unitNames], foreignFacts)
  where
    termOrigin key = case key of
      EntityGlobal global -> globalOrigin global
      _ -> Nothing
    globalOrigin global
      | globalNamePackage global == package = Just (globalNameModule global)
      | otherwise = Nothing
    foreign' :: (key -> Maybe Text) -> key -> value -> Bool
    foreign' origin key _ = maybe True (`notElem` unitNames) (origin key)
    foreignFacts =
      emptyTcInterface
        { tcInterfaceTermMap = Map.filterWithKey (foreign' termOrigin) (tcInterfaceTermMap interface),
          tcInterfaceTyConMap = Map.filterWithKey (foreign' globalOrigin) (tcInterfaceTyConMap interface),
          tcInterfaceDataTypeMap = Map.filterWithKey (foreign' globalOrigin) (tcInterfaceDataTypeMap interface),
          tcInterfaceClassMap = Map.filterWithKey (foreign' globalOrigin) (tcInterfaceClassMap interface),
          tcInterfacePatSynMap = Map.filterWithKey (foreign' termOrigin) (tcInterfacePatSynMap interface),
          tcInterfaceForeignImportMap = Map.filterWithKey (foreign' termOrigin) (tcInterfaceForeignImportMap interface),
          tcInterfaceRequiredArgumentMap = Map.filterWithKey (foreign' termOrigin) (tcInterfaceRequiredArgumentMap interface),
          tcInterfaceUniqueBound = tcInterfaceUniqueBound interface
        }
    moduleFacts name
      -- Most units have one module, and then no filter is necessary for
      -- the facts with that module as their origin.
      | [_] <- unitNames = interface
      | otherwise = tcInterfaceOfModule package name interface

-- | The facts of an interface that one module declares. Facts of other
-- packages stay, because the type checker registers such a fact for a
-- type constructor of a different package, for example a tuple. Facts of
-- other modules of the same package go.
tcInterfaceOfModule :: PackageId -> Text -> TcInterface -> TcInterface
tcInterfaceOfModule package name interface =
  interface
    { tcInterfaceTermMap = Map.filterWithKey (own termOrigin) (tcInterfaceTermMap interface),
      tcInterfaceTyConMap = Map.filterWithKey (own globalOrigin) (tcInterfaceTyConMap interface),
      tcInterfaceDataTypeMap = Map.filterWithKey (own globalOrigin) (tcInterfaceDataTypeMap interface),
      tcInterfaceClassMap = Map.filterWithKey (own globalOrigin) (tcInterfaceClassMap interface),
      tcInterfaceInstanceMap = Map.filterWithKey (own instanceOrigin) (tcInterfaceInstanceMap interface),
      tcInterfaceDataFamilyInstanceMap = Map.filterWithKey (own axiomOrigin) (tcInterfaceDataFamilyInstanceMap interface),
      tcInterfaceTypeFamilyInstanceMap = Map.filterWithKey (own axiomOrigin) (tcInterfaceTypeFamilyInstanceMap interface),
      tcInterfacePatSynMap = Map.filterWithKey (own termOrigin) (tcInterfacePatSynMap interface),
      tcInterfaceForeignImportMap = Map.filterWithKey (own termOrigin) (tcInterfaceForeignImportMap interface),
      tcInterfaceRequiredArgumentMap = Map.filterWithKey (own termOrigin) (tcInterfaceRequiredArgumentMap interface),
      tcInterfaceCompleteSets = Set.filter ((\(origin, moduleName') -> origin /= package || moduleName' == name) . completeSetOrigin) (tcInterfaceCompleteSets interface)
    }
  where
    own :: (key -> Maybe Text) -> key -> value -> Bool
    own origin key _ = maybe True (== name) (origin key)
    termOrigin key = case key of
      EntityGlobal global -> globalOrigin global
      _ -> Nothing
    globalOrigin global
      | globalNamePackage global == package = Just (globalNameModule global)
      | otherwise = Nothing
    axiomOrigin key
      | axiomKeyPackage key == package = Just (axiomKeyModule key)
      | otherwise = Nothing
    instanceOrigin ((instancePackage, instanceModule), _)
      | instancePackage == packageIdText package = Just instanceModule
      | otherwise = Nothing

-- | The module that declares a fact: its name and its package. The name
-- comes first, because two module names differ sooner than two package
-- identities.
type ModuleOrigin = (Text, PackageId)

-- | The facts that a module group can see, without a merge.
--
-- Each module has one interface with the facts that the module declares.
-- All module groups that can see the module use the same object. The key
-- of a fact gives the module of its origin, so a lookup goes to the
-- interface of that module.
--
-- The extra interface holds the facts that the origin does not find: the
-- instances, the family instances, and the facts that a module group
-- registered for a type constructor of a different module.
data FactEnv = FactEnv
  { factEnvModules :: !(Map.Map ModuleOrigin TcInterface),
    -- | The extra interface, with the tables of its instances.
    factEnvInstances :: !InstanceFacts,
    -- | A number above each unique in the facts.
    factEnvUniqueBound :: !Int
  }
  deriving (Show)

-- | An environment of the given facts.
mkFactEnv :: Map.Map ModuleOrigin TcInterface -> InstanceFacts -> Int -> FactEnv
mkFactEnv modules extra bound =
  FactEnv
    { factEnvModules = modules,
      factEnvInstances = extra,
      factEnvUniqueBound = bound
    }

-- | The extra interface of an environment.
factEnvExtra :: FactEnv -> TcInterface
factEnvExtra = instanceFactsInterface . factEnvInstances

emptyFactEnv :: FactEnv
emptyFactEnv = factEnvFromInterface emptyTcInterface

-- | The facts of one merged interface. Each lookup reads that interface.
factEnvFromInterface :: TcInterface -> FactEnv
factEnvFromInterface interface = mkFactEnv Map.empty (instanceFacts interface) (tcInterfaceUniqueBound interface)

-- | The facts of the given modules, and the extra facts.
factEnvFromModules :: Map.Map ModuleOrigin TcInterface -> TcInterface -> FactEnv
factEnvFromModules modules extra =
  factEnvFromModulesBounded (Map.foldl' (\bound interface -> max bound (tcInterfaceUniqueBound interface)) 0 modules) modules (instanceFacts extra)

-- | The facts of the given modules, and the extra facts. The first argument
-- is a number above each unique in the facts of the modules.
factEnvFromModulesBounded :: Int -> Map.Map ModuleOrigin TcInterface -> InstanceFacts -> FactEnv
factEnvFromModulesBounded bound modules extra =
  mkFactEnv modules extra (max bound (tcInterfaceUniqueBound (instanceFactsInterface extra)))

-- | Add the facts of boot files to an environment. Each interface has the
-- facts that the boot file of one module declares. The facts of a module
-- that the environment has already are the facts of the real module, and
-- they stay: a boot file gives only a part of them. The instances of a
-- boot file go to the extra facts, because an instance search reads all of
-- them.
factEnvWithBoots :: Map.Map ModuleOrigin TcInterface -> FactEnv -> FactEnv
factEnvWithBoots boots env
  | Map.null added = env
  | otherwise =
      mkFactEnv
        (Map.union (factEnvModules env) added)
        (mergeInstanceFacts (factEnvInstances env : map (instanceFacts . tcInterfaceInstanceFacts) (Map.elems added)))
        (Map.foldl' (\bound interface -> max bound (tcInterfaceUniqueBound interface)) (factEnvUniqueBound env) added)
  where
    added = Map.difference boots (factEnvModules env)

-- | Whether an environment has the facts of a module.
factEnvHasModule :: ModuleOrigin -> FactEnv -> Bool
factEnvHasModule origin env = Map.member origin (factEnvModules env)

-- | All facts as one interface. This is a merge of each module, so use it
-- only where a consumer needs one interface.
factEnvInterface :: FactEnv -> TcInterface
factEnvInterface env =
  (mergeTcInterfaces TrustMergedFacts (factEnvExtra env : Map.elems (factEnvModules env)))
    { tcInterfaceUniqueBound = factEnvUniqueBound env
    }

entityOrigin :: Entity -> Maybe ModuleOrigin
entityOrigin entity =
  case entity of
    EntityGlobal global -> Just (globalNameOrigin global)
    _ -> Nothing

globalNameOrigin :: GlobalName -> ModuleOrigin
globalNameOrigin global = (globalNameModule global, globalNamePackage global)

lookupFact :: (Ord key) => (TcInterface -> Map.Map key value) -> Maybe ModuleOrigin -> key -> FactEnv -> Maybe value
lookupFact select origin key env =
  case origin >>= (`Map.lookup` factEnvModules env) of
    Just interface
      | Just value <- Map.lookup key (select interface) -> Just value
    _ -> Map.lookup key (select (factEnvExtra env))
{-# INLINE lookupFact #-}

factEnvTerm :: Entity -> FactEnv -> Maybe TypeScheme
factEnvTerm key = lookupFact tcInterfaceTermMap (entityOrigin key) key

-- | The packages whose module of the given name defines a term of the
-- given name. The caller knows the module and the term, but not the
-- package that has them.
factEnvTermPackages :: Text -> Text -> FactEnv -> [PackageId]
factEnvTermPackages moduleName' name env =
  [ package
  | EntityGlobal (GlobalName _ package termModule _) <-
      termKeysNamed name (tcInterfaceTermMap (factEnvExtra env))
        <> concatMap (termKeysNamed name . tcInterfaceTermMap) (Map.elems (factEnvModules env)),
    termModule == moduleName'
  ]

-- | The global term keys with the given name. A global key orders first
-- by its name, thus the keys with one name are next to each other.
termKeysNamed :: Text -> Map.Map Entity value -> [Entity]
termKeysNamed name =
  Map.keys . Map.takeWhileAntitone named . Map.dropWhileAntitone before
  where
    before (EntityGlobal global) = globalNameText global < name
    before _ = False
    named (EntityGlobal global) = globalNameText global == name
    named _ = False

factEnvTyCon :: GlobalName -> FactEnv -> Maybe TyConInfo
factEnvTyCon key = lookupFact tcInterfaceTyConMap (Just (globalNameOrigin key)) key

-- | The type constructor with the given key, when a fact declares the key
-- as a type family. For each other key, the result is 'Nothing'.
--
-- This is a lookup in one interface. A set of all visible type families
-- would cost time for each module group in proportion to the modules below
-- it. The same is true for the next two functions.
factEnvTypeFamily :: GlobalName -> FactEnv -> Maybe TyConInfo
factEnvTypeFamily key env
  | Just info <- factEnvTyCon key env, tciFlavor info == TypeFamilyTyCon = Just info
  | otherwise = Nothing

-- | The type constructor with the given key, when a fact declares the key
-- as a type synonym. For each other key, the result is 'Nothing'.
factEnvTypeSynonym :: GlobalName -> FactEnv -> Maybe TyConInfo
factEnvTypeSynonym key env
  | Just info <- factEnvTyCon key env, isJust (tciTypeSynonym info) = Just info
  | otherwise = Nothing

-- | The type constructor with the given key, when a fact gives the key a
-- kind scheme with kind variables. For each other key, the result is
-- 'Nothing'.
factEnvKindPolymorphicTyCon :: GlobalName -> FactEnv -> Maybe TyConInfo
factEnvKindPolymorphicTyCon key env
  | Just info <- factEnvTyCon key env,
    ForAll (_ : _) _ _ <- tciKindScheme info =
      Just info
  | otherwise = Nothing

-- | The instances in the facts that the given module declares, in the
-- order of 'tcInterfaceInstances'. The key of an instance starts with its
-- module, thus the instances of one module are next to each other. The
-- function reads only the instances of the package of the module.
factEnvInstancesOfModule :: (Text, Text) -> FactEnv -> [InstanceInfo]
factEnvInstancesOfModule origin@(package, _) =
  maybe [] (Map.elems . Map.takeWhileAntitone ((== origin) . fst) . Map.dropWhileAntitone ((< origin) . fst))
    . Map.lookup package
    . instanceFactsPackages
    . factEnvInstances

factEnvDataType :: GlobalName -> FactEnv -> Maybe DataTypeInfo
factEnvDataType key = lookupFact tcInterfaceDataTypeMap (Just (globalNameOrigin key)) key

factEnvClass :: GlobalName -> FactEnv -> Maybe ClassInfo
factEnvClass key = lookupFact tcInterfaceClassMap (Just (globalNameOrigin key)) key

factEnvPatSyn :: Entity -> FactEnv -> Maybe PatSynInfo
factEnvPatSyn key = lookupFact tcInterfacePatSynMap (entityOrigin key) key

factEnvForeignImport :: Entity -> FactEnv -> Maybe TcForeignImportInfo
factEnvForeignImport key = lookupFact tcInterfaceForeignImportMap (entityOrigin key) key

factEnvRequiredTypeArguments :: Entity -> FactEnv -> Maybe [RequiredTypeArgument]
factEnvRequiredTypeArguments key = lookupFact tcInterfaceRequiredArgumentMap (entityOrigin key) key

-- | Each fact of one table: the extra facts first, then each module.
-- A fact can be in the extra facts and in a module.
allFacts :: (TcInterface -> Map.Map key value) -> FactEnv -> [value]
allFacts select env =
  Map.elems (select (factEnvExtra env)) <> concatMap (Map.elems . select) (Map.elems (factEnvModules env))

factEnvTyCons :: FactEnv -> [TyConInfo]
factEnvTyCons = allFacts tcInterfaceTyConMap

factEnvDataTypes :: FactEnv -> [DataTypeInfo]
factEnvDataTypes = allFacts tcInterfaceDataTypeMap

factEnvClasses :: FactEnv -> [ClassInfo]
factEnvClasses = allFacts tcInterfaceClassMap

factEnvPatSyns :: FactEnv -> [PatSynInfo]
factEnvPatSyns = allFacts tcInterfacePatSynMap

-- | The data types that can have a constructor of the given module: those
-- of the module, and those of the extra facts.
factEnvModuleDataTypes :: ModuleOrigin -> FactEnv -> [DataTypeInfo]
factEnvModuleDataTypes origin env =
  maybe [] (Map.elems . tcInterfaceDataTypeMap) (Map.lookup origin (factEnvModules env))
    <> Map.elems (tcInterfaceDataTypeMap (factEnvExtra env))
