-- | Entry point for the aihc type checker.
--
-- The type checker consumes a parsed and name-resolved AST, together with
-- the language extensions in force for it, and produces the same AST
-- annotated with typing information. It does not transform the tree
-- structure, and it does not read the module's language pragmas: whoever
-- read the source folded the language edition, the package's default
-- extensions and the pragmas into the extension set of each module.
--
-- The type checker reads the resolved syntax tree of "Aihc.Resolve.Syntax".
-- It gives the checked modules as the syntax tree of "Aihc.Tc.Syntax".
--
-- The implementation follows the OutsideIn(X) algorithm:
--
-- 1. Generate wanted constraints by walking the AST.
-- 2. Solve the constraints using the worklist/inert-set architecture.
-- 3. Zonk meta-variables.
-- 4. Attach type annotations to AST nodes.
module Aihc.Tc
  ( -- * Entry point
    typecheckModulesWithInterface,
    typecheckModuleSccWithInterface,
    typecheckModuleSccWithFacts,
    typecheckImportedBoots,

    -- * Result types
    TcConfig (tcConfigCoverage, tcConfigDerivingTables, tcConfigUnboxStrictFields),
    DerivingTables (..),
    noDerivingTables,
    allDerivingTables,
    mkTcConfig,
    TcWiring (..),
    DerivingReferences (..),
    GenericReferences (..),
    DataReferences (..),
    TableReferences (..),
    UnliftedFieldReferences (..),
    DerivingReference (..),
    ReferencePackage (..),
    StockClassLocation (..),
    derivingReferenceList,
    TcBindingResult (..),
    defaultMethodName,
    Entity (..),
    TcInterface (..),
    termKeysNamed,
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
    tcInterfaceInstanceFacts,
    tcInterfaceWithoutInstanceFacts,
    partitionTcInterfaceByModule,
    ModuleOrigin,
    FactEnv,
    emptyFactEnv,
    factEnvFromModules,
    factEnvFromInstanceFacts,
    InstanceFacts,
    instanceFactsInterface,
    instanceFactsFromInterfaces,
    addNewInstanceFacts,
    addInstanceFacts,
    comparedInstanceFacts,
    factEnvFromInterface,
    factEnvInterface,
    factEnvWithBoots,
    emptyTcInterface,
    MergeCheck (..),
    mergeTcInterface,
    mergeTcInterfaces,

    -- * Module result projections
    tcModuleBindings,
    tcModuleDiagnostics,
    tcModuleLocatedDiagnostics,
    tcModuleSuccess,

    -- * Re-exports for convenience
    TcType (..),
    GlobalName,
    TcAxiomKey (..),
    TcKindEnv,
    TcModuleIdentity (..),
    TyCon (..),
    mkTyConWithNamespace,
    tyConKey,
    tyConModuleIdentity,
    tyConPackageId,
    tyConModuleName,
    TyVarId (..),
    tvKind,
    TypeScheme (..),
    Pred (..),
    InstanceInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    CType (..),
    dataTypeKey,
    DataConInfo (..),
    PatSynDirection (..),
    PatSynInfo (..),
    CompleteSet (..),
    patSynKey,
    DataConFieldInfo (..),
    DataConFieldUnpack (..),
    FieldRep (..),
    applySubstRep,
    repHasUnpack,
    repLeaves,
    unpackableConstructor,
    DataConSourceForm (..),
    dataConArgTypes,
    dataFamilyAxiomKey,
    dataFamilyAxiomName,
    dataFamilyRepresentationName,
    TypeFamilyInstanceInfo (..),
    typeFamilyAxiomKey,
    typeFamilyAxiomName,
    typeFamilyAxiomIndex,
    ClassInfo (..),
    AssociatedTypeInfo (..),
    FunDep (..),
    TyConFlavor (..),
    TyConInfo (..),
    Unique (..),
    TcKinds (..),
    typeKind,
    liftedRep,
    mkTcKinds,
    typeKindInEnv,
    TcAnnotation (..),
    TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
    TcDiagnostic (..),
    TcErrorKind (..),
    TcSeverity (..),
    renderFunDepNames,
    renderPred,
    renderTcErrorKind,
    renderTcSignature,
    renderTcType,
    renderTyLit,
    renderTcTypeInModule,
  )
where

import Aihc.Resolve (Located (..), Package (..), ResolvedModule (..), ResolvedUnit, resolvedBoots, locateBy, resolvedModules, spanLocationIn)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Tc.Annotations (TcAnnotation (..), TcDerivingContext (..), TcDerivingPlan (..), TcDerivingStrategy (..), renderFunDepNames, renderPred, renderTcErrorKind, renderTcSignature, renderTcType, renderTcTypeInModule, renderTyLit)
import Aihc.Tc.Bindings (moduleBindings, moduleDiagnostics)
import Aihc.Tc.Deriving.References (DataReferences (..), DerivingReference (..), DerivingReferences (..), GenericReferences (..), ReferencePackage (..), StockClassLocation (..), TableReferences (..), UnliftedFieldReferences (..), derivingReferenceList)
import Aihc.Tc.Diagnostics (annotateModuleDiagnostics, attachSccDiagnostics, internalAbortDiagnostic)
import Aihc.Tc.Env (classInfoKey, dataConInfoKey, AssociatedTypeInfo (..), CType (..), ClassInfo (..), CompleteSet (..), DataConFieldInfo (..), DataConFieldUnpack (..), DataConInfo (..), DataConSourceForm (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), FunDep (..), InstanceInfo (..), PatSynDirection (..), PatSynInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), applySubstRep, dataConArgTypes, dataFamilyAxiomKey, dataFamilyAxiomName, dataFamilyRepresentationName, dataTypeKey, instanceEnvFromIndex, instanceEnvSince, instanceInfoKey, patSynKey, repHasUnpack, repLeaves, typeFamilyAxiomIndex, typeFamilyAxiomKey, typeFamilyAxiomName)
import Aihc.Tc.Error (TcDiagnostic (..), TcErrorKind (..), TcSeverity (..))
import Aihc.Tc.Generate.Decl (TcBindingResult (..), defaultMethodName, tcBootModules, tcModule, tcModuleScc, withModuleIdentity, workingSyntax)
import Aihc.Tc.Interface
import Aihc.Tc.Monad
import Aihc.Tc.SpanRange (separateSpanRanges)
import Aihc.Tc.Syntax (Module, knownSourceSpan, moduleSourceSpan)
import Aihc.Tc.Syntax qualified as TcSyntax
import Aihc.Tc.TypeScheme (equivalentTypeSchemes, schemeToType)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Types
import Aihc.Tc.Unpack (unpackableConstructor)
import Aihc.Tc.Wiring (mkTcKinds)
import Aihc.Tc.Zonk (finalizeDiagnostics)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Top-level bindings recovered from a type-checked module's annotations.
tcModuleBindings :: TcWiring -> Module -> [TcBindingResult]
tcModuleBindings =
  moduleBindings

-- | Diagnostics recovered from type-checker annotations in a module.
tcModuleDiagnostics :: Module -> [TcDiagnostic]
tcModuleDiagnostics =
  moduleDiagnostics

-- | The diagnostics of a module with their locations in the source.
tcModuleLocatedDiagnostics :: Module -> [Located TcDiagnostic]
tcModuleLocatedDiagnostics modu =
  map (locateBy diagLoc (TcSyntax.moduleSource modu)) (tcModuleDiagnostics modu)

-- | Whether an annotated module contains no type-checker errors.
tcModuleSuccess :: Module -> Bool
tcModuleSuccess =
  not . any isError . tcModuleDiagnostics
  where
    isError diagnostic = diagSeverity diagnostic == TcError

-- | Type-check dependency-ordered modules with an imported semantic interface.
-- Return only facts that the specified modules define.
--
-- The type checker takes only a 'ResolvedUnit', thus only modules whose
-- names all resolved. Use 'selectResolvedModules' to check a part of a unit.
typecheckModulesWithInterface :: TcConfig -> TcInterface -> ResolvedUnit -> ([Module], TcInterface)
typecheckModulesWithInterface config interface = typecheckWithFacts checkModules (factEnvFromInterface interface) . resolvedModules
  where
    checkModules initialState resolved =
      let (finalState, checkedModules) = List.mapAccumL check initialState resolved
       in (checkedModules, finalState)
    check st m =
      let (result, st') = typecheckModuleWithState config st m
       in (st', result)

-- | Type-check one strongly connected module component using only the
-- supplied imported interface.
typecheckModuleSccWithInterface :: TcConfig -> TcInterface -> ResolvedUnit -> ([Module], TcInterface)
typecheckModuleSccWithInterface config = typecheckModuleSccWithFacts config . factEnvFromInterface

-- | Type-check one strongly connected module component with the facts of
-- the imported modules, by the module of their origin.
--
-- The facts must include the facts of the boot files that the component
-- imports with a SOURCE pragma: see 'typecheckImportedBoots' and
-- 'factEnvWithBoots'. A module of the component that has a boot file in
-- the unit must agree with its boot file, as in GHC.
typecheckModuleSccWithFacts :: TcConfig -> FactEnv -> ResolvedUnit -> ([Module], TcInterface)
typecheckModuleSccWithFacts config facts unit =
  case ownBoots of
    [] -> checked
    _ ->
      let (checkedModules, interface) = typecheckWithFacts checkWithBoots facts (resolvedModules unit)
          checkWithBoots state = typecheckModuleSccWithState config state {tcsDeclarations = (tcsDeclarations state) {tcsBootInstances = tcInterfaceInstances bootInterface, tcsBootConstructors = bootConstructors}}
          bootConstructors =
            Set.fromList . map dataConInfoKey $
              concatMap dtiConstructors (tcInterfaceDataTypes bootInterface)
                <> concatMap dfiiConstructors (tcInterfaceDataFamilyInstances bootInterface)
          diagnostics = bootAgreementDiagnostics checkedModules ownBoots bootDiagnostics bootInterface interface
       in -- After an error, the facts of the modules are not complete, and
          -- a comparison gives only more errors.
          if all tcModuleSuccess checkedModules
            then (attachSccDiagnostics diagnostics checkedModules, interface)
            else (checkedModules, interface)
  where
    checked = typecheckWithFacts (typecheckModuleSccWithState config) facts (resolvedModules unit)
    unitOrigins = map resolvedOrigin (resolvedModules unit)
    ownBoots = [boot | boot <- resolvedBoots unit, resolvedOrigin boot `elem` unitOrigins]
    (bootDiagnostics, bootInterface) = typecheckBoots config facts ownBoots

-- | The facts of the boot files that a unit imports with a SOURCE pragma,
-- by the module of their origin. A boot file of a module of the unit, or
-- of a module that the facts already have, gives no facts here. Give the
-- result to 'factEnvWithBoots'.
--
-- The result also has the errors of the check of the boot files. The unit
-- that imports a boot file is below the unit of the real module. Thus the
-- importer must report the errors. The locations are in the boot files.
typecheckImportedBoots :: TcConfig -> FactEnv -> ResolvedUnit -> ([Located TcDiagnostic], Map.Map ModuleOrigin TcInterface)
typecheckImportedBoots config facts unit
  | null imported = ([], Map.empty)
  | otherwise =
      let (diagnostics, interface) = typecheckBoots config facts (imported <> own)
          origins = map resolvedOrigin imported
       in ( [diagnostic | diagnostic <- diagnostics, diagSeverity (located diagnostic) == TcError],
            -- A boot file of the unit is in the same check, thus each
            -- origin takes only the facts of its own module.
            Map.fromList
              [ (origin, tcInterfaceOfModule package name interface)
              | origin@(name, package) <- origins
              ]
          )
  where
    unitOrigins = map resolvedOrigin (resolvedModules unit)
    imported =
      [ boot
      | boot <- resolvedBoots unit,
        let origin = resolvedOrigin boot,
        origin `notElem` unitOrigins,
        not (factEnvHasModule origin facts)
      ]
    -- An imported boot file can import a module of the unit with a SOURCE
    -- pragma. Thus the check also takes the boot files of the unit, but
    -- their facts are not in the result.
    own = [boot | boot <- resolvedBoots unit, resolvedOrigin boot `elem` unitOrigins]

-- | The module of the origin of a resolved module.
resolvedOrigin :: ResolvedModule -> ModuleOrigin
resolvedOrigin modu = (fromMaybe (T.pack "Main") (R.moduleName (resolvedModuleSyntax modu)), packageId (resolvedModulePackage modu))

-- | Check boot files together, and give their diagnostics and their facts.
-- The facts have the identities of the real modules.
typecheckBoots :: TcConfig -> FactEnv -> [ResolvedModule] -> ([Located TcDiagnostic], TcInterface)
typecheckBoots config facts bootFiles =
  case runTcM tcEnv initialState (tcBootModules boots <* finalizeDiagnostics) of
    Left abort -> (map locate (abortDiagnostics abort), emptyTcInterface)
    Right ((), finalState) -> (map locate (reverse (tcsDiagnostics (tcsDeclarations finalState))), tcInterfaceDifference initialState finalState)
  where
    boots = separateSpanRanges bootFiles
    sources = map resolvedModuleSource boots
    locate diagnostic = Located (diagLoc diagnostic >>= spanLocationIn sources) diagnostic
    initialState = initialTcState facts
    commonExtensions =
      case map resolvedModuleExtensions boots of
        [] -> []
        first : rest -> filter (\extension -> all (elem extension) rest) first
    tcEnv = setModuleExtensions commonExtensions (emptyTcEnv config) {tcEnvSources = sources}

-- | The errors of a module that does not agree with its boot file. Each
-- name, instance, data type, and class of the boot file must be in the
-- module with the same type, as in GHC. The errors and the errors of the
-- check of the boot file are at the start of the module.
bootAgreementDiagnostics :: [Module] -> [ResolvedModule] -> [Located TcDiagnostic] -> TcInterface -> TcInterface -> [TcDiagnostic]
bootAgreementDiagnostics checkedModules boots bootDiagnostics bootInterface interface =
  [ diagnostic {diagLoc = location}
  | Located _ diagnostic <- bootDiagnostics,
    diagSeverity diagnostic == TcError
  ]
    <> mapMaybe (bootError . termMismatch) (Map.toList (tcInterfaceTermMap bootInterface))
    <> mapMaybe (bootError . dataMismatch) (Map.elems (tcInterfaceDataTypeMap bootInterface))
    <> mapMaybe (bootError . classMismatch) (Map.elems (tcInterfaceClassMap bootInterface))
    <> mapMaybe (bootError . instanceMismatch) (Map.toList (tcInterfaceInstanceMap bootInterface))
  where
    -- The boot files of one unit are in one component, thus the start of
    -- the first module that has a boot file is a good location.
    location =
      case [checked | checked <- checkedModules, any ((== moduleNameOf checked) . Just . fst . resolvedOrigin) boots] of
        checked : _ -> knownSourceSpan (moduleSourceSpan checked)
        [] -> Nothing
    moduleNameOf = TcSyntax.moduleName
    bootError = fmap (TcDiagnostic location TcError . OtherError)
    termMismatch (entity, bootScheme) =
      case Map.lookup entity (tcInterfaceTermMap interface) of
        Nothing -> Just (renderEntity entity <> " is in the boot file, but the module does not define it")
        Just scheme
          | equivalentTypeSchemes bootScheme scheme -> Nothing
          | otherwise ->
              Just
                ( renderEntity entity
                    <> " has the type "
                    <> renderTcType (schemeToType scheme)
                    <> " in the module, but the boot file gives the type "
                    <> renderTcType (schemeToType bootScheme)
                )
    dataMismatch bootInfo =
      case Map.lookup (dataTypeKey bootInfo) (tcInterfaceDataTypeMap interface) of
        Nothing -> Just ("data type " <> T.unpack (dtiName bootInfo) <> " is in the boot file, but the module does not define it")
        Just info
          | null (dtiConstructors bootInfo) -> Nothing
          | map dciName (dtiConstructors bootInfo) == map dciName (dtiConstructors info) -> Nothing
          | otherwise -> Just ("data type " <> T.unpack (dtiName bootInfo) <> " has different constructors in the module and in the boot file")
    classMismatch bootInfo =
      case Map.lookup (classInfoKey bootInfo) (tcInterfaceClassMap interface) of
        Nothing -> Just ("class " <> T.unpack (ciName bootInfo) <> " is in the boot file, but the module does not define it")
        Just info
          -- A class without methods and superclasses in the boot file is
          -- abstract, as in GHC.
          | null (ciMethods bootInfo) && null (ciSuperClassTypes bootInfo) -> Nothing
          | map fst (ciMethods bootInfo) == map fst (ciMethods info),
            length (ciSuperClassTypes bootInfo) == length (ciSuperClassTypes info) ->
              Nothing
          | otherwise -> Just ("class " <> T.unpack (ciName bootInfo) <> " has different methods or superclasses in the module and in the boot file")
    instanceMismatch (key, bootInfo) =
      case Map.lookup key (tcInterfaceInstanceMap interface) of
        Just info
          | sameInstanceHead info bootInfo -> Nothing
          -- An importer of the boot file uses this dictionary for the boot
          -- instance. Another instance of the module must not have it.
          | otherwise ->
              Just
                ( "the dictionary "
                    <> T.unpack (snd key)
                    <> " of a boot instance of class "
                    <> T.unpack (tyConName (iiClass bootInfo))
                    <> " belongs to a different instance in the module"
                )
        Nothing ->
          Just
            ( "the instance "
                <> T.unpack (snd key)
                <> " of class "
                <> T.unpack (tyConName (iiClass bootInfo))
                <> " is in the boot file, but the module has no instance with this dictionary. The module has: "
                <> unwords [T.unpack name | (_, name) <- Map.keys (tcInterfaceInstanceMap interface)]
            )
    -- The type variables can have different names in the two instances.
    sameInstanceHead info bootInfo =
      tyConKey (iiClass info) == tyConKey (iiClass bootInfo)
        && isJust (matchTypes (heads info) (heads bootInfo))
        && isJust (matchTypes (heads bootInfo) (heads info))
    heads = map eraseKindArguments . iiHead
    renderEntity entity =
      case entity of
        EntityGlobal global -> T.unpack (globalNameText global)
        other -> show other

-- | Use the same module identity and interface rules for both check orders.
--
-- The check gives final syntax trees of the type checker.
typecheckWithFacts :: (TcState -> [ResolvedModule] -> ([Module], TcState)) -> FactEnv -> [ResolvedModule] -> ([Module], TcInterface)
typecheckWithFacts check imported resolved
  -- Name resolution already checked imports and exports. Without declarations,
  -- the modules add no types, evidence, or diagnostics. Only instances of
  -- two imported modules can conflict.
  | null (factEnvFamilyPairs imported),
    all (null . R.moduleDecls . resolvedModuleSyntax) resolved = (map annotateIdentity resolved, emptyTcInterface)
  | otherwise =
      let initialState = initialTcState imported
          (checkedModules, finalState) = check initialState resolved
       in (checkedModules, tcInterfaceDifference initialState finalState)
  where
    annotateIdentity unit = withModuleIdentity (resolvedModulePackage unit) (workingSyntax unit)

-- | The state before the check of a module group. The tables of terms,
-- type constructors, data types, classes, pattern synonyms, and foreign
-- imports start empty, because a lookup finds an imported fact in the
-- fact environment. The instances and the family instances come from the
-- extra facts, because a search reads all of them.
initialTcState :: FactEnv -> TcState
initialTcState facts =
  initTcState
    { tcsNextUnique = factEnvUniqueBound facts,
      tcsDeclarations =
        (tcsDeclarations initTcState)
          { tcsFacts = facts,
            tcsInstances = instanceEnvFromIndex (factEnvInstances facts),
            tcsDataFamilyInstances = tcInterfaceDataFamilyInstanceMap imported,
            tcsTypeFamilyInstances = tcInterfaceTypeFamilyInstanceMap imported,
            tcsFamilyEquations = factEnvFamilyEquations facts
          }
    }
  where
    imported = factEnvExtra facts

tcInterfaceDifference :: TcState -> TcState -> TcInterface
tcInterfaceDifference initialState finalState =
  -- An unevaluated map keeps the checker state alive.
  evaluateTcInterfaceMaps $ TcInterface
    { tcInterfaceTermMap = exportedGlobalTerms (addedEntries (tcsGlobalTerms state) (tcsGlobalTerms initial)),
      tcInterfaceTyConMap = Map.withoutKeys (addedEntries (tcsGlobalTyCons state) (tcsGlobalTyCons initial)) (tcsReplacedImports state),
      tcInterfaceDataTypeMap = addedEntries (tcsDataTypes state) (tcsDataTypes initial),
      tcInterfaceClassMap = addedEntries (tcsClasses state) (tcsClasses initial),
      tcInterfaceInstanceMap =
        Map.fromList
          [ (instanceInfoKey info, info)
          | info <- instanceEnvSince (tcsInstances state) (tcsInstances initial)
          ],
      tcInterfaceDataFamilyInstanceMap = addedEntries (tcsDataFamilyInstances state) (tcsDataFamilyInstances initial),
      tcInterfaceTypeFamilyInstanceMap = addedEntries (tcsTypeFamilyInstances state) (tcsTypeFamilyInstances initial),
      tcInterfacePatSynMap = addedEntries (tcsPatSyns state) (tcsPatSyns initial),
      tcInterfaceForeignImportMap = addedEntries (tcsForeignImports state) (tcsForeignImports initial),
      tcInterfaceCompleteSets = tcsCompleteSets state,
      tcInterfaceUniqueBound = tcsNextUnique finalState
    }
  where
    initial = tcsDeclarations initialState
    state = tcsDeclarations finalState

exportedGlobalTerms :: Map.Map Entity TcBinder -> Map.Map Entity TypeScheme
exportedGlobalTerms = Map.mapMaybe binderScheme
  where
    binderScheme binder =
      case binder of
        TcIdBinder scheme _ -> Just scheme
        _ -> Nothing

-- | The diagnostics of a check that aborted: the diagnostics before the
-- abort, and then the abort. Thus an abort does not hide an earlier error.
abortDiagnostics :: TcAbort -> [TcDiagnostic]
abortDiagnostics abort = tcAbortDiagnostics abort <> [internalAbortDiagnostic (tcAbortMessage abort)]

typecheckModuleSccWithState :: TcConfig -> TcState -> [ResolvedModule] -> ([Module], TcState)
typecheckModuleSccWithState config st unit =
  case runTcM tcEnv (clearDiagnostics st) (tcModuleScc resolved <* finalizeDiagnostics) of
    Left abort ->
      ( attachSccDiagnostics (abortDiagnostics abort) (map workingSyntax resolved),
        st
      )
    Right (annotatedModules, st') ->
      let diags = reverse (tcsDiagnostics (tcsDeclarations st'))
          results = attachSccDiagnostics diags annotatedModules
          nextState = forgetCheckResults st'
       in (results, nextState)
  where
    resolved = separateSpanRanges unit
    -- Each phase that belongs to one module uses the flags of that module.
    -- The phases for the whole component use only the flags that all of
    -- its modules have.
    commonExtensions =
      case map resolvedModuleExtensions resolved of
        [] -> []
        first : rest -> filter (\extension -> all (elem extension) rest) first
    tcEnv = setModuleExtensions commonExtensions (emptyTcEnv config) {tcEnvSources = map resolvedModuleSource resolved}

typecheckModuleWithState :: TcConfig -> TcState -> ResolvedModule -> (Module, TcState)
typecheckModuleWithState config st resolved =
  case runTcM tcEnv (clearDiagnostics st) (tcModule resolved <* finalizeDiagnostics) of
    Left abort ->
      ( annotateModuleDiagnostics (abortDiagnostics abort) (workingSyntax resolved),
        st
      )
    Right (annotatedModule, st') ->
      let diags = reverse (tcsDiagnostics (tcsDeclarations st'))
          result = annotateModuleDiagnostics diags annotatedModule
          nextState = forgetCheckResults st'
       in (result, nextState)
  where
    tcEnv = setModuleExtensions enabledExtensions (emptyTcEnv config) {tcEnvSources = [resolvedModuleSource resolved]}
    enabledExtensions = resolvedModuleExtensions resolved

clearDiagnostics :: TcState -> TcState
clearDiagnostics state = state {tcsDeclarations = (tcsDeclarations state) {tcsDiagnostics = []}}

-- | The state after a check without the parts that only the check needs.
forgetCheckResults :: TcState -> TcState
forgetCheckResults state =
  cleared
    { -- The places of the family instances are places in the checked modules.
      -- The next modules must not compare these instances again.
      tcsDeclarations = (tcsDeclarations cleared) {tcsOwnFamilyInstances = mempty},
      tcsMetaSolutions = mempty,
      tcsLowestSolvedMeta = maxBound,
      tcsTables = (tcsTables state) {tcsSettledTypes = mempty, tcsKindArgumentsRecords = mempty},
      tcsTrackedKindMetas = mempty,
      tcsEvBinds = mempty
    }
  where
    cleared = clearDiagnostics state
