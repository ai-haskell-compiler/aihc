{-# LANGUAGE OverloadedStrings #-}

-- | The type constructors, the classes, the instances, and the pattern
-- synonyms that are in scope.
module Aihc.Tc.Monad.Declaration
  ( lookupTyCon,
    lookupTyConQualified,
    lookupResolvedTyCon,
    lookupResolvedTypeSyntax,
    lookupDeclaredTyCon,
    lookupTyConByIdentity,
    stateTyCon,
    stateTypeFamily,
    stateKindPolymorphicTyCon,
    stateTypeSynonym,
    lookupTypeFamilyByIdentity,
    stateKindLookup,
    getKindLookup,
    extendTyConEnvPermanent,
    replaceTyConEnvPermanent,
    addDataType,
    getDataTypes,
    getModuleDataTypes,
    addPatSyn,
    addDeclaredRecordPatSyn,
    addDeclaredCompletePatSyn,
    declaredCompletePatSyn,
    addCompleteSet,
    visibleCompleteSets,
    declaredRecordPatSynOwners,
    recordPatSynHeads,
    lookupRequiredTypeArguments,
    lookupPatSyn,
    lookupPatSynTarget,
    lookupDataType,
    addInstance,
    getModuleInstances,
    getModuleInstancesForHead,
    isModuleInstanceName,
    getBootInstances,
    addInstanceSpan,
    getInstanceSpan,
    getInstanceEnv,
    getClassInstances,
    getClassInstancesForArguments,
    addDataFamilyInstance,
    getOwnFamilyInstances,
    getDataFamilyInstanceMap,
    getImportedFamilyInstances,
    getImportedFamilyPairs,
    getDataFamilyInstances,
    setConVisibleTyVars,
    lookupConVisibleTyVars,
    addTypeFamilyInstance,
    sameTypeFamilyEquation,
    getTypeFamilyInstances,
    getTypeFamilyInstanceMap,
    getTypeFamilyEquations,
    updateTypeFamilyInstances,
    addClass,
    lookupClass,
    lookupClassByName,
    lookupClassNamed,
    lookupDeclaredClass,
  )
where

import Aihc.Resolve (PackageId (..), ResolutionNamespace (..), Resolved (..), displayIdentifier, globalTerm)
import Aihc.Tc.Env
  ( ClassInfo (..),
    CompleteSet,
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    InstanceEnv,
    InstanceInfo (..),
    PatSynInfo (..),
    RecordHead (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    TypeSynonymInfo,
    addFamilyEquationIndex,
    addInstanceEnv,
    classInfoKey,
    dataFamilyAxiomKey,
    dataTypeKey,
    instanceEnvForClass,
    instanceEnvForClassArguments,
    instanceEnvLocal,
    instanceEnvLocalForHead,
    instanceEnvLocalMember,
    instanceEnvMember,
    patSynKey,
    patSynRecordHead,
    typeFamilyAxiomKey,
  )
import Aihc.Tc.FamilyOverlap (FamilyInstance, FamilyInstanceIndex)
import Aihc.Tc.Interface
  ( ModuleOrigin,
    TcInterface (..),
    factEnvClass,
    factEnvClasses,
    factEnvDataType,
    factEnvDataTypes,
    factEnvExtra,
    factEnvFamilyInstances,
    factEnvFamilyPairs,
    factEnvInstancesOfModule,
    factEnvKindPolymorphicTyCon,
    factEnvModuleDataTypes,
    factEnvPatSyn,
    factEnvPatSyns,
    factEnvTyCon,
    factEnvTyCons,
    factEnvTypeFamily,
    factEnvTypeSynonym,
  )
import Aihc.Tc.Monad.Diagnostics (diagnosticLoc)
import Aihc.Tc.Monad.State
  ( TcBinder (..),
    TcDeclarations (..),
    TcM (..),
    TcState (..),
    abortTc,
    getWiring,
    getsDeclarations,
    getsTcState,
    insertNewMap,
    modifyDeclarations,
    replaceMapEntry,
  )
import Aihc.Tc.Monad.Term (binderResolutionIn, lookupTermKey)
import Aihc.Tc.Syntax (Name (..), SourceSpan, UnqualifiedName (..), nameText, typeResolved, unqualifiedNameText)
import Aihc.Tc.TypeScheme (equivalentTypeSchemes)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Control.Monad (unless, when)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)

lookupTyCon :: Text -> TcM (Maybe TyConInfo)
lookupTyCon = lookupTyConInNamespace ResolutionNamespaceType

lookupTyConInNamespace :: ResolutionNamespace -> Text -> TcM (Maybe TyConInfo)
lookupTyConInNamespace namespace name =
  getsTcState $ find matches . stateTyCons
  where
    matches info =
      tyConNamespace (tciTyCon info) == namespace
        && (tciName info == name || tyConName (tciTyCon info) == name)

lookupTyConQualified :: Text -> Text -> TcM (Maybe TyConInfo)
lookupTyConQualified = lookupTyConQualifiedInNamespace ResolutionNamespaceType

lookupTyConQualifiedInNamespace :: ResolutionNamespace -> Text -> Text -> TcM (Maybe TyConInfo)
lookupTyConQualifiedInNamespace namespace moduleName name =
  getsTcState $ find matches . stateTyCons
  where
    matches info =
      let tyCon = tciTyCon info
       in tyConNamespace tyCon == namespace
            && tyConModuleName tyCon == moduleName
            && (tciName info == name || tyConName tyCon == name)

lookupResolvedTyCon :: Name -> TcM (Maybe TyConInfo)
lookupResolvedTyCon name =
  case typeResolved name of
    Just Resolved {resolutionNamespace = namespace, resolutionTarget = EntityGlobal global} ->
      lookupTyConOrigin namespace (globalNamePackage global) (globalNameModule global) (globalNameText global)
    Just Resolved {resolutionNamespace = namespace} ->
      maybe
        (lookupTyConInNamespace namespace (nameText name))
        (\moduleName -> lookupTyConQualifiedInNamespace namespace moduleName (nameText name))
        (nameQualifier name)
    _ -> maybe (lookupTyCon (nameText name)) (\moduleName -> lookupTyConQualified moduleName (nameText name)) (nameQualifier name)

lookupResolvedTypeSyntax :: Resolved -> TcM (Maybe TyConInfo)
lookupResolvedTypeSyntax resolution =
  case resolution of
    Resolved
      { resolutionNamespace = namespace,
        resolutionTarget = EntityGlobal global
      } ->
        lookupTyConOrigin namespace (globalNamePackage global) (globalNameModule global) (globalNameText global)
    Resolved
      { resolutionIdentifier = identifier,
        resolutionNamespace = namespace
      } -> lookupTyConInNamespace namespace (displayIdentifier identifier)

lookupDeclaredTyCon :: UnqualifiedName -> TcM (Maybe TyConInfo)
lookupDeclaredTyCon name =
  case typeResolution name of
    Just Resolved {resolutionTarget = EntityGlobal global} ->
      lookupTyConOrigin ResolutionNamespaceType (globalNamePackage global) (globalNameModule global) (globalNameText global)
    _ -> lookupTyCon (unqualifiedNameText name)

lookupTyConByIdentity :: TyCon -> TcM (Maybe TyConInfo)
lookupTyConByIdentity tyCon = getsTcState $ stateTyCon (tyConKey tyCon)

-- | The type constructor with the given identity: one that the module
-- group declares, or an imported one.
stateTyCon :: GlobalName -> TcState -> Maybe TyConInfo
stateTyCon key state =
  case Map.lookup key (tcsGlobalTyCons (tcsDeclarations state)) of
    Just info -> Just info
    Nothing -> factEnvTyCon key (tcsFacts (tcsDeclarations state))

-- | The type constructor with the given identity, when it can be a type
-- family. For a type family, the result is the result of 'stateTyCon'.
-- For most other type constructors, the result is 'Nothing'. Use it only
-- to find type families.
stateTypeFamily :: TyCon -> TcState -> Maybe TyConInfo
stateTypeFamily tyCon state
  | tyConIsGenerative tyCon || tyConNamespace tyCon == ResolutionNamespaceTerm = Nothing
  | otherwise =
      case Map.lookup key (tcsGlobalTyCons (tcsDeclarations state)) of
        Just info -> Just info
        Nothing -> factEnvTypeFamily key (tcsFacts (tcsDeclarations state))
  where
    key = tyConKey tyCon

-- | The type constructor with the given identity, when its kind scheme
-- can have kind variables. For a type constructor with kind variables,
-- the result is the result of 'stateTyCon'. For most other imported type
-- constructors, the result is 'Nothing'. Use it only for questions that a
-- kind with no variables answers with no.
stateKindPolymorphicTyCon :: TyCon -> TcState -> Maybe TyConInfo
stateKindPolymorphicTyCon tyCon state
  | tyConIsMonokinded tyCon = Nothing
  | otherwise =
      case Map.lookup key (tcsGlobalTyCons (tcsDeclarations state)) of
        Just info -> Just info
        Nothing -> factEnvKindPolymorphicTyCon key (tcsFacts (tcsDeclarations state))
  where
    key = tyConKey tyCon

-- | The synonym declaration of the type constructor with the given
-- identity, if it has one.
stateTypeSynonym :: TyCon -> TcState -> Maybe TypeSynonymInfo
stateTypeSynonym tyCon state
  | tyConIsGenerative tyCon = Nothing
  | otherwise =
      tciTypeSynonym
        =<< case Map.lookup key (tcsGlobalTyCons (tcsDeclarations state)) of
          Just info -> Just info
          Nothing -> factEnvTypeSynonym key (tcsFacts (tcsDeclarations state))
  where
    key = tyConKey tyCon

-- | The type constructor, when it can be a type family. See
-- 'stateTypeFamily'.
lookupTypeFamilyByIdentity :: TyCon -> TcM (Maybe TyConInfo)
lookupTypeFamilyByIdentity tyCon = getsTcState $ stateTypeFamily tyCon

-- | Each visible type constructor: those of the module group first.
stateTyCons :: TcState -> [TyConInfo]
stateTyCons state = Map.elems (tcsGlobalTyCons (tcsDeclarations state)) <> factEnvTyCons (tcsFacts (tcsDeclarations state))

-- | The kind scheme of each visible type constructor.
stateKindLookup :: TcState -> KindLookup
stateKindLookup state key = tciKindScheme <$> stateTyCon key state

getKindLookup :: TcM KindLookup
getKindLookup = getsTcState stateKindLookup

-- | The type constructor that a resolver identity names. The resolver
-- names the declaration of the list type, which is registered under the
-- identity that 'wiredDeclarationIdentity' gives it.
lookupTyConOrigin :: ResolutionNamespace -> PackageId -> Text -> Text -> TcM (Maybe TyConInfo)
lookupTyConOrigin namespace packageId moduleName name = do
  wiring <- getWiring
  let key = GlobalName name packageId moduleName namespace
      wiredKey
        | key == tyConKey (tcWiringListDeclaration wiring) = tyConKey (tcWiringListTyCon wiring)
        | otherwise = key
  getsTcState $ stateTyCon wiredKey

-- | The type resolution of a binder.
typeResolution :: UnqualifiedName -> Maybe Resolved
typeResolution = binderResolutionIn (== ResolutionNamespaceType)

extendTyConEnvPermanent :: TyConInfo -> TcM ()
extendTyConEnvPermanent info = do
  tyCons <- getsDeclarations tcsGlobalTyCons
  tyCons' <- insertNewMap "global type constructor environment" (tyConKey (tciTyCon info)) info tyCons
  modifyDeclarations $ \state -> state {tcsGlobalTyCons = tyCons'}

replaceTyConEnvPermanent :: TyConInfo -> TcM ()
replaceTyConEnvPermanent info = do
  let key = tyConKey (tciTyCon info)
  tyCons <- getsDeclarations tcsGlobalTyCons
  imported <- getsDeclarations (factEnvTyCon key . tcsFacts)
  case imported of
    -- The replacement of an imported entry is for this module group
    -- only. The result of the check does not contain it.
    Just _
      | Map.notMember key tyCons ->
          modifyDeclarations $ \state ->
            state
              { tcsGlobalTyCons = Map.insert key info tyCons,
                tcsReplacedImports = Set.insert key (tcsReplacedImports state)
              }
    _ -> do
      tyCons' <- replaceMapEntry "global type constructor environment" key info tyCons
      modifyDeclarations $ \state -> state {tcsGlobalTyCons = tyCons'}

addDataType :: DataTypeInfo -> TcM ()
addDataType info = do
  dataTypes <- getsDeclarations tcsDataTypes
  dataTypes' <- insertNewMap "data type state" (dataTypeKey info) info dataTypes
  modifyDeclarations $ \state -> state {tcsDataTypes = dataTypes'}

getDataTypes :: TcM [DataTypeInfo]
getDataTypes = getsDeclarations (\state -> Map.elems (tcsDataTypes state) <> factEnvDataTypes (tcsFacts state))

-- | The data types that can have a constructor of the given module.
getModuleDataTypes :: ModuleOrigin -> TcM [DataTypeInfo]
getModuleDataTypes origin =
  getsDeclarations (\state -> Map.elems (tcsDataTypes state) <> factEnvModuleDataTypes origin (tcsFacts state))

addPatSyn :: PatSynInfo -> TcM ()
addPatSyn info = do
  patSyns <- getsDeclarations tcsPatSyns
  patSyns' <- insertNewMap "pattern synonym state" (patSynKey info) info patSyns
  modifyDeclarations $ \state -> state {tcsPatSyns = patSyns'}

-- | Register the record head of a pattern synonym the component declares,
-- before its own binding group is checked.
addDeclaredRecordPatSyn :: Entity -> RecordHead -> TcM ()
addDeclaredRecordPatSyn key head' =
  modifyDeclarations $ \state ->
    state {tcsDeclaredRecordPatSyns = Map.insert key head' (tcsDeclaredRecordPatSyns state)}

-- | Register a @COMPLETE@ pragma of the component that names one pattern
-- synonym alone, before the pattern synonym is checked.
addDeclaredCompletePatSyn :: Entity -> Maybe Entity -> TcM ()
addDeclaredCompletePatSyn key typeKey =
  modifyDeclarations $ \state ->
    state {tcsDeclaredCompletePatSyns = Map.insertWith (<>) key [typeKey] (tcsDeclaredCompletePatSyns state)}

-- | The types of the @COMPLETE@ pragmas of the component that name this
-- pattern synonym alone.
declaredCompletePatSyn :: Entity -> TcM [Maybe Entity]
declaredCompletePatSyn key =
  getsDeclarations (Map.findWithDefault [] key . tcsDeclaredCompletePatSyns)

-- | Register a @COMPLETE@ pragma of the component.
addCompleteSet :: CompleteSet -> TcM ()
addCompleteSet set =
  modifyDeclarations $ \state -> state {tcsCompleteSets = Set.insert set (tcsCompleteSets state)}

-- | The @COMPLETE@ pragmas of the component and of each module below it.
visibleCompleteSets :: TcM [CompleteSet]
visibleCompleteSets =
  getsDeclarations $ \state ->
    Set.toList (tcsCompleteSets state) <> Set.toList (tcInterfaceCompleteSets (factEnvExtra (tcsFacts state)))

-- | The keys of the declared record pattern synonyms that own the given
-- field labels. Dependency analysis uses them: a record update that names
-- a label has to be checked after the pattern synonym it rebuilds.
declaredRecordPatSynOwners :: [Text] -> TcM [Entity]
declaredRecordPatSynOwners labels = getsDeclarations $ \state ->
  [ key
  | (key, head') <- Map.toList (tcsDeclaredRecordPatSyns state),
    any ((`elem` rhFields head') . Just) labels
  ]

-- | The record heads of every record pattern synonym in scope: the ones
-- the component declares and the ones its imports bring in.
recordPatSynHeads :: TcM [RecordHead]
recordPatSynHeads = getsDeclarations $ \state ->
  let imported =
        Map.fromList
          [ (patSynKey info, patSynRecordHead info)
          | info <- Map.elems (tcsPatSyns state) <> factEnvPatSyns (tcsFacts state),
            not (null (psiFields info))
          ]
   in Map.elems (Map.union (tcsDeclaredRecordPatSyns state) imported)

-- | The required type arguments of a function that the module group
-- declares or imports. The scheme of the function gives them. See
-- 'schemeRequiredTypeArguments'.
lookupRequiredTypeArguments :: Entity -> TcM [(Int, Int)]
lookupRequiredTypeArguments key = do
  binder <- lookupTermKey key
  pure $
    case binder of
      Just (TcIdBinder scheme _) -> schemeRequiredTypeArguments scheme
      -- A variable with a type of higher rank, as the @f@ of @\\f -> f t x@
      -- with @f :: forall a -> a -> a@. Its type keeps its written form,
      -- thus only the binders at the front take arguments here.
      Just (TcMonoIdBinder ty) -> frontRequired 0 0 ty
      _ -> []
  where
    frontRequired :: Int -> Int -> TcType -> [(Int, Int)]
    frontRequired slot index ty =
      case ty of
        TcForAllTy binder body
          | tvVisible binder -> (slot, index) : frontRequired (slot + 1) (index + 1) body
          | otherwise -> frontRequired slot (index + 1) body
        _ -> []

lookupPatSyn :: Entity -> TcM (Maybe PatSynInfo)
lookupPatSyn key =
  getsDeclarations $ \state ->
    case Map.lookup key (tcsPatSyns state) of
      Just info -> Just info
      Nothing -> factEnvPatSyn key (tcsFacts state)

-- | The pattern synonym that a resolved top-level name refers to.
lookupPatSynTarget :: Entity -> TcM (Maybe PatSynInfo)
lookupPatSynTarget target =
  case target of
    EntityGlobal global -> lookupPatSyn (globalTerm (globalNamePackage global) (globalNameModule global) (globalNameText global))
    _ -> pure Nothing

lookupDataType :: TyCon -> TcM (Maybe DataTypeInfo)
lookupDataType tyCon =
  getsDeclarations $ \state ->
    case Map.lookup (tyConKey tyCon) (tcsDataTypes state) of
      Just info -> Just info
      Nothing -> factEnvDataType (tyConKey tyCon) (tcsFacts state)

addInstance :: InstanceInfo -> TcM ()
addInstance instanceInfo = do
  instances <- getsDeclarations tcsInstances
  -- The check reads the instances of the same class only. A check of
  -- all instances for each new instance was quadratic. The dictionary
  -- name contains the name of the class, and the allocation of the name
  -- makes it unique among all instances.
  when (instanceEnvMember instanceInfo instances) $
    abortTc ("duplicate instance state key: " <> show (iiDictName instanceInfo))
  modifyDeclarations $ \state -> state {tcsInstances = addInstanceEnv instanceInfo instances}

-- | The instances in scope that the given module declares, most recent
-- first.
--
-- The state starts with the instances of the facts, and later instances
-- come after them. The instances of the facts can be many thousands, so
-- the search does not read all of them.
getModuleInstances :: TcModuleIdentity -> TcM [InstanceInfo]
getModuleInstances origin = getsDeclarations $ \state ->
  filter ((== origin) . iiDictOrigin) (instanceEnvLocal (tcsInstances state))
    <> factEnvInstancesOfModule origin (tcsFacts state)

-- | The instances of 'getModuleInstances' that have the class and can match
-- the head.
--
-- A module can declare thousands of instances. A search through all of them
-- for each instance was quadratic.
getModuleInstancesForHead :: TcModuleIdentity -> TyCon -> [TcType] -> TcM [InstanceInfo]
getModuleInstancesForHead origin classTyCon headTys = getsDeclarations $ \state ->
  filter ((== origin) . iiDictOrigin) (instanceEnvLocalForHead classTyCon headTys (tcsInstances state))
    <> filter ((== tyConKey classTyCon) . tyConKey . iiClass) (factEnvInstancesOfModule origin (tcsFacts state))

-- | Whether an instance of 'getModuleInstances' has the dictionary name.
isModuleInstanceName :: TcModuleIdentity -> Text -> TcM Bool
isModuleInstanceName origin name = getsDeclarations $ \state ->
  instanceEnvLocalMember (origin, name) (tcsInstances state)
    || any ((== name) . iiDictName) (factEnvInstancesOfModule origin (tcsFacts state))

-- | The instances of the boot files of the module group.
getBootInstances :: TcM [InstanceInfo]
getBootInstances = getsDeclarations tcsBootInstances

-- | Record the place of the head of an instance of a module, by its
-- dictionary name.
addInstanceSpan :: TcModuleIdentity -> Text -> SourceSpan -> TcM ()
addInstanceSpan origin dictName place =
  modifyDeclarations $ \state -> state {tcsInstanceSpans = Map.insert (origin, dictName) place (tcsInstanceSpans state)}

-- | The place of the head of an instance that the module group declares.
getInstanceSpan :: TcModuleIdentity -> Text -> TcM (Maybe SourceSpan)
getInstanceSpan origin dictName = getsDeclarations (Map.lookup (origin, dictName) . tcsInstanceSpans)

-- | The instances in scope, grouped by class.
getInstanceEnv :: TcM InstanceEnv
getInstanceEnv = getsDeclarations tcsInstances

-- | The instances of the exact class, most recent first.
getClassInstances :: TyCon -> TcM [InstanceInfo]
getClassInstances classTyCon = getsDeclarations (instanceEnvForClass classTyCon . tcsInstances)

-- | The instances of a class that can match the arguments now or after a
-- meta variable of the arguments gets a type. See
-- 'instanceEnvForClassArguments'.
getClassInstancesForArguments :: TyCon -> [TcType] -> TcM [InstanceInfo]
getClassInstancesForArguments classTyCon arguments =
  getsDeclarations (instanceEnvForClassArguments classTyCon arguments . tcsInstances)

addDataFamilyInstance :: DataFamilyInstanceInfo -> TcM ()
addDataFamilyInstance instanceInfo = do
  let key = dataFamilyAxiomKey instanceInfo
  instances <- getsDeclarations tcsDataFamilyInstances
  when (Map.member key instances) $
    abortTc ("duplicate data family instance state key: " <> show key)
  modifyDeclarations $ \state -> state {tcsDataFamilyInstances = Map.insert key instanceInfo instances}
  recordFamilyInstance key

-- | Record the place of a family instance of this module group. See
-- 'Aihc.Tc.Validity.checkOwnFamilyInstances'.
recordFamilyInstance :: TcAxiomKey -> TcM ()
recordFamilyInstance key = do
  location <- diagnosticLoc Nothing
  modifyDeclarations $ \state -> state {tcsOwnFamilyInstances = Map.insert key location (tcsOwnFamilyInstances state)}

getOwnFamilyInstances :: TcM (Map TcAxiomKey (Maybe SourceSpan))
getOwnFamilyInstances = getsDeclarations tcsOwnFamilyInstances

getDataFamilyInstanceMap :: TcM (Map TcAxiomKey DataFamilyInstanceInfo)
getDataFamilyInstanceMap = getsDeclarations tcsDataFamilyInstances

-- | The imported instances of open type families and data families.
getImportedFamilyInstances :: TcM FamilyInstanceIndex
getImportedFamilyInstances = getsDeclarations (factEnvFamilyInstances . tcsFacts)

-- | The pairs of imported family instances that this module group must
-- compare. See 'factEnvFamilyPairs'.
getImportedFamilyPairs :: TcM [(FamilyInstance, FamilyInstance)]
getImportedFamilyPairs = getsDeclarations (factEnvFamilyPairs . tcsFacts)

getDataFamilyInstances :: TcM [DataFamilyInstanceInfo]
getDataFamilyInstances = getsDeclarations (Map.elems . tcsDataFamilyInstances)

-- | Record the visible binders of a constructor of this module.
setConVisibleTyVars :: Entity -> [TyVarId] -> TcM ()
setConVisibleTyVars key tyVars =
  modifyDeclarations $ \state -> state {tcsConVisibleTyVars = Map.insert key tyVars (tcsConVisibleTyVars state)}

lookupConVisibleTyVars :: Entity -> TcM (Maybe [TyVarId])
lookupConVisibleTyVars key = getsDeclarations (Map.lookup key . tcsConVisibleTyVars)

-- | Register a type family equation. A module can repeat an open family
-- equation, and GHC accepts the copy because it is compatible with the
-- original. The copy gets the same axiom key, so it is not registered again.
addTypeFamilyInstance :: TypeFamilyInstanceInfo -> TcM ()
addTypeFamilyInstance instanceInfo = do
  let key = typeFamilyAxiomKey instanceInfo
  instances <- getTypeFamilyInstanceMap
  case Map.lookup key instances of
    Just existing
      | sameTypeFamilyEquation existing instanceInfo -> pure ()
      | otherwise -> abortTc ("duplicate type family instance state key: " <> show key)
    Nothing -> do
      insertTypeFamilyInstance key instanceInfo
      unless (tfiiClosed instanceInfo) (recordFamilyInstance key)

-- | Whether two equations are the same up to the names of their variables.
-- The kind of a binder can be a meta-variable that is not zonked. Each
-- occurrence of the variable has the zonked kind, so the comparison of the
-- two sides also compares the kinds, and the binder kinds are not compared.
--
-- The kind arguments of the left sides are also compared. The instances of
-- @class PEq a where type (x :: a) == (y :: a) :: Bool@ at two types can both
-- have @type x == y = DefaultEq x y@. Only the kind argument @a@ of @==@ is
-- different. A kind argument that is still open agrees with each kind.
sameTypeFamilyEquation :: TypeFamilyInstanceInfo -> TypeFamilyInstanceInfo -> Bool
sameTypeFamilyEquation left right =
  tfiiClosed left == tfiiClosed right
    && equivalentTypeSchemes (equationScheme (map fst closedKinds) left) (equationScheme (map snd closedKinds) right)
  where
    closedKinds =
      [ (leftKind, rightKind)
      | (leftKind, rightKind) <- pairedKindArguments (headKinds left) (headKinds right),
        not (typeMentionsMeta leftKind || typeMentionsMeta rightKind)
      ]
    headKinds info =
      case tfiiLeft info of
        TcTyConApp _ kindArguments _ -> kindArguments
        _ -> []
    equationScheme kindArguments info =
      specifiedScheme
        (map withoutKind (tfiiTyVars info))
        []
        (foldr1 TcFunTy (kindArguments <> [tfiiLeft info, tfiiRight info]))
    withoutKind tyVar = mkTyVarId (tvName tyVar) (tvUnique tyVar) TcArrowTy

insertTypeFamilyInstance :: TcAxiomKey -> TypeFamilyInstanceInfo -> TcM ()
insertTypeFamilyInstance key instanceInfo =
  modifyDeclarations (updateTypeFamilyInstances (Map.singleton key instanceInfo))

getTypeFamilyInstances :: TcM [TypeFamilyInstanceInfo]
getTypeFamilyInstances = getsDeclarations (Map.elems . tcsTypeFamilyInstances)

-- | The type family equations in scope, by 'typeFamilyAxiomKey'. The
-- equations can be many thousands, thus a search for one key uses this map
-- and not 'getTypeFamilyInstances'.
getTypeFamilyInstanceMap :: TcM (Map TcAxiomKey TypeFamilyInstanceInfo)
getTypeFamilyInstanceMap = getsDeclarations tcsTypeFamilyInstances

-- | The equations of one type family, by axiom key.
getTypeFamilyEquations :: TyCon -> TcM (Map TcAxiomKey TypeFamilyInstanceInfo)
getTypeFamilyEquations tyCon = getsDeclarations (Map.findWithDefault Map.empty tyCon . tcsFamilyEquations)

-- | Add type-family equations, or replace the equations that have the same
-- keys. The index changes only for the families of these equations.
updateTypeFamilyInstances :: Map TcAxiomKey TypeFamilyInstanceInfo -> TcDeclarations -> TcDeclarations
updateTypeFamilyInstances changed declarations =
  declarations
    { tcsTypeFamilyInstances = Map.union changed (tcsTypeFamilyInstances declarations),
      tcsFamilyEquations = addFamilyEquationIndex changed (tcsFamilyEquations declarations)
    }

addClass :: ClassInfo -> TcM ()
addClass classInfo = do
  classes <- getsDeclarations tcsClasses
  classes' <- insertNewMap "class state" (classInfoKey classInfo) classInfo classes
  modifyDeclarations $ \state -> state {tcsClasses = classes'}

-- | Look up a class by its exact type constructor.
lookupClass :: TyCon -> TcM (Maybe ClassInfo)
lookupClass classTyCon =
  getsDeclarations $ \state ->
    case Map.lookup (tyConKey classTyCon) (tcsClasses state) of
      Just info -> Just info
      Nothing -> factEnvClass (tyConKey classTyCon) (tcsFacts state)

-- | Look up a class by its source name alone. Only for well-known classes
-- whose origin is not available, such as @Typeable@.
lookupClassByName :: Text -> TcM (Maybe ClassInfo)
lookupClassByName className =
  getsDeclarations (\state -> find ((== className) . ciName) (Map.elems (tcsClasses state) <> factEnvClasses (tcsFacts state)))

-- | Look up the class that a resolved class-name occurrence refers to.
lookupClassNamed :: Name -> TcM (Maybe ClassInfo)
lookupClassNamed name = do
  maybeInfo <- lookupResolvedTyCon name
  maybe (pure Nothing) (lookupClass . tciTyCon) maybeInfo

-- | Look up the class declared by a class-declaration binder.
lookupDeclaredClass :: UnqualifiedName -> TcM (Maybe ClassInfo)
lookupDeclaredClass name = do
  maybeInfo <- lookupDeclaredTyCon name
  maybe (pure Nothing) (lookupClass . tciTyCon) maybeInfo
