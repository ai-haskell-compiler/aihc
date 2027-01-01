-- | The type checker monad and state.
module Aihc.Tc.Monad
  ( -- * Monad
    TcM,
    runTcM,
    Snapshot (..),
    takeSnapshot,
    TcAbort,
    abortTc,
    tcAbortMessage,
    tcAbortDiagnostics,

    -- * State
    TcState (..),
    TcTables (..),
    TcDeclarations (..),
    lookupRequiredTypeArguments,
    getTcState,
    getsTcState,
    putTcState,
    modifyTcState,
    getsTables,
    modifyTables,
    getsDeclarations,
    modifyDeclarations,
    FamilyResultKindUse (..),
    initTcState,

    -- * Fresh names
    freshUnique,
    freshMetaTv,
    freshMetaTvOfKind,
    freshSkolemTv,
    freshSkolemTvOfKind,
    freshEvVar,
    newWanted,
    newGiven,
    wantedEq,
    getUniqueBoundary,

    -- * Meta-variable solutions
    writeMetaTv,
    readMetaTv,
    TcLevel (..),
    getTcLevel,
    pushTcLevel,
    readMetaTvLevel,
    recordMetaLevel,
    adoptMetaLevels,
    promoteTypes,
    isOuterMeta,
    isUntouchableMeta,
    isOutsideSkolemScope,
    cycleBreaker,
    getCycleBreakers,
    withCycleBreakers,
    readSkolemLevel,
    inImplication,
    withGivenEqualityScope,
    LexicalScope,
    getLexicalScope,
    withLexicalScope,
    withoutUntouchables,
    withMetaProgress,
    forgetSkolemEscapes,
    setSkolemLevel,
    skolemEscapes,
    trackKindMeta,
    isTrackedKindMeta,
    readMetaTvKind,

    -- * Evidence
    bindEvidence,
    lookupEvidence,

    -- * Environment
    TcConfig (..),
    mkTcConfig,
    getDerivingReferences,
    DerivingTables (..),
    noDerivingTables,
    allDerivingTables,
    getDerivingTables,
    getPrimPackage,
    getWiring,
    isCoverageEnabled,
    isUnboxStrictFieldsEnabled,
    getKinds,
    arrowType,
    TcWiring (..),
    wiredTupleTyCon,
    wiredTupleDataCon,
    wiredBuiltinDataCon,
    wiredDeclarationIdentity,
    wiredTyCon,
    wiredTyConIdentity,
    lookupWiredTerm,
    boolType,
    charType,
    stringType,
    unitType,
    listTyConType,
    listTyConOfWiring,
    TcEnv (..),
    TcBinder (..),
    Closedness (..),
    emptyTcEnv,
    mkWiredTyCon,
    registeredWiredTyCon,
    anyTyConOfWiring,
    undeterminedTypeOfKind,
    implicitParamType,
    lookupResolvedTerm,
    lookupTermKey,
    lookupTermPackages,
    resolvedTermKey,
    resolvedTargetTermKey,
    resolvedTermTarget,
    resolvedUnqualifiedTermKey,
    resolvedLocalTermKey,
    extendTermEnv,
    withRecBinders,
    recordRecKnotOccurrence,
    takeRecKnotOccurrences,
    rebindTermEnv,
    extendResolvedTermEnv,
    extendTermKeyEnvPermanent,
    replaceTermKeyEnvPermanent,
    finalizeInferredTermEnvPermanent,
    extendTyConTermEnvPermanent,
    extendResolvedTermEnvPermanent,
    withVisibleTerms,
    isTermVisible,
    lookupTyCon,
    lookupTyConQualified,
    lookupResolvedTyCon,
    lookupResolvedTypeSyntax,
    lookupDeclaredTyCon,
    lookupTyConByIdentity,
    lookupTypeFamilyByIdentity,
    extendTyConEnvPermanent,
    replaceTyConEnvPermanent,
    addDataType,
    addPatSyn,
    addDeclaredRecordPatSyn,
    addDeclaredCompletePatSyn,
    declaredCompletePatSyn,
    addCompleteSet,
    visibleCompleteSets,
    declaredRecordPatSynOwners,
    recordPatSynHeads,
    lookupPatSyn,
    lookupPatSynTarget,
    getDataTypes,
    getModuleDataTypes,
    stateTyCon,
    stateKindPolymorphicTyCon,
    stateTypeFamily,
    stateTypeSynonym,
    stateKindLookup,
    getKindLookup,
    lookupDataType,
    tcMonoLocalBinds,
    tcMonomorphismRestriction,
    tcPostfixOperators,
    tcStrictData,
    tcUndecidableSuperClasses,
    localDefaultTypes,
    getDefaultTypes,
    getOverloadedStrings,
    getExtendedDefaultRules,
    getUndecidableInstances,
    useFunDepFuel,
    useInjectivityFuel,
    injectivityFuel,
    injectivityFuelUsed,
    resetFunDepFuel,
    lookupSolvedDict,
    lookupRecursiveGroup,
    getRecursiveGroup,
    setRecursiveGroup,
    addRecursiveGroupBinding,
    lookupGivenReductions,
    lookupSearchRules,
    recordSearchRules,
    GivenClosure (..),
    ClosureReductions (..),
    lookupGivenClosure,
    lookupGivenNormalRules,
    lookupHeadReduction,
    recordHeadReduction,
    withExactFamilyKinds,
    needsExactFamilyKinds,
    withFamilyKindRewrites,
    getFamilyKindRewrites,
    recordKindConflict,
    observingKindConflict,
    lookupPlainSuperClasses,
    recordPlainSuperClasses,
    lookupReachesFunDep,
    recordReachesFunDep,
    isLargeType,
    largeTypeSize,
    lookupSettledType,
    recordSettledType,
    lookupKindArgumentsRecord,
    recordKindArgumentsRecord,
    recordGivenReductions,
    recordGivenClosure,
    recordGivenNormalRules,
    recordSolvedDict,
    isFailedDict,
    isFailedGivenProof,
    recordFailedGivenProof,
    lookupGivenRewrites,
    recordGivenRewrites,
    GivenSet (..),
    GivenSearch (..),
    numberGivens,
    lookupGivenSet,
    lookupLargestGivenSubset,
    recordGivenSet,
    lookupGivenParts,
    recordGivenParts,
    recordFailedDict,
    clearFailedDicts,
    recordReductionOverflow,
    forgetReductionOverflow,
    hasReductionOverflow,
    reductionOverflowed,
    clearDepthLimitHits,
    countDepthLimitHit,
    depthLimitReached,
    depthLimitHitsUsed,
    getDepthLimitHits,
    withUndecidableInstances,
    withModuleExtensions,
    setModuleExtensions,
    withModuleFixities,
    getModuleFixities,
    deferKindMeta,
    takeDeferredKindMetas,
    deferTopLevelCts,
    getTopLevelDeferredCts,
    takeTopLevelDeferredCts,
    isPolyKindOrigin,
    getPolyKinds,
    getComponentTyCons,
    withComponentTyCons,
    withPolyKindOrigins,
    withScopedTyVars,
    withImpliedScopedTyVars,
    getScopedTyVars,
    withTyVarTypes,
    getTyVarTypes,
    withGivenPredicates,
    withInferredGroup,
    getInferredGroupGivens,
    recordMatchSkolems,
    isMatchSkolem,
    getGivenPredicates,
    enterClosedScope,
    withClosedScopeGivens,
    withTrialSolve,
    inTrialSolve,
    withRecursiveDictionary,
    getRecursiveDictionaries,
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
    getDataFamilyInstances,
    setConVisibleTyVars,
    noteGivenBranch,
    givenBranchCount,
    withLocalUsesFirst,
    localUsesFirst,
    withLocalBodyExpected,
    localBodyExpected,
    withMonoLocalBinderTypes,
    monoLocalBinderTypes,
    lookupConVisibleTyVars,
    addTypeFamilyInstance,
    sameTypeFamilyEquation,
    getOwnFamilyInstances,
    getDataFamilyInstanceMap,
    getImportedFamilyInstances,
    getImportedFamilyPairs,
    getTypeFamilyInstances,
    getTypeFamilyInstanceMap,
    getTypeFamilyEquations,
    updateTypeFamilyInstances,
    addClass,
    lookupClass,
    lookupClassByName,
    lookupClassNamed,
    lookupDeclaredClass,

    -- * GADT constructor registry

    -- * Diagnostics
    emitDiagnostic,
    emitError,
    emitWarning,
    withAmbientSpan,
    sourceLocation,
    withErrorTracking,
    TcSnapshot,
    saveTcSnapshot,
    restoreTcSnapshot,
    restoreMetaSolutions,
    currentErrorCount,

    -- * Speculation
    tcSpeculate,
  )
where

import Aihc.Parser.Syntax (Extension (..))
import Aihc.Resolve (OperatorFixity)
import Aihc.Tc.Constraint (Ct (..), CtFlavor (..), CtOrigin (..), TcLevel (..), mkWantedCt)
import Aihc.Tc.Evidence
import Aihc.Tc.Monad.Declaration
import Aihc.Tc.Monad.Diagnostics
import Aihc.Tc.Monad.Meta
import Aihc.Tc.Monad.Solver
import Aihc.Tc.Monad.State
import Aihc.Tc.Monad.Term
import Aihc.Tc.Monad.Wired
import Aihc.Tc.Syntax (SourceSpan)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Control.Applicative ((<|>))
import Control.Monad (forM_)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Allocate a fresh evidence variable.
freshEvVar :: TcM EvVar
freshEvVar = EvVar <$> freshUnique

-- | A wanted constraint with fresh evidence.
newWanted :: CtOrigin -> Maybe SourceSpan -> Pred -> TcM Ct
newWanted origin sp predicate = do
  evidence <- freshEvVar
  pure (mkWantedCt predicate evidence origin sp)

-- | A given constraint. Its evidence is the predicate itself.
newGiven :: CtOrigin -> Maybe SourceSpan -> Pred -> TcM Ct
newGiven origin sp predicate = do
  given <- newWanted origin sp predicate
  bindEvidence (ctEvVar given) (EvGiven predicate)
  pure given {ctFlavor = Given}

-- | A wanted equality that comes from an application.
wantedEq :: Maybe SourceSpan -> TcType -> TcType -> TcM Ct
wantedEq sp left right = newWanted (AppOrigin sp) sp (EqPred left right)

getLexicalScope :: TcM LexicalScope
getLexicalScope =
  asks $ \env ->
    LexicalScope
      { lexicalTerms = tcEnvTerms env,
        lexicalRecBinders = tcEnvRecBinders env,
        lexicalTyVars = tcEnvScopedTyVars env,
        lexicalTyVarTypes = tcEnvTyVarTypes env
      }

-- | Run an action with the names of an inner scope, but with the givens
-- and the level of the current scope.
withLexicalScope :: LexicalScope -> TcM a -> TcM a
withLexicalScope scope =
  local $ \env ->
    env
      { tcEnvTerms = lexicalTerms scope,
        tcEnvRecBinders = lexicalRecBinders scope,
        tcEnvScopedTyVars = lexicalTyVars scope,
        tcEnvTyVarTypes = lexicalTyVarTypes scope
      }

-- | Bind an evidence variable to an evidence term.
bindEvidence :: EvVar -> EvTerm -> TcM ()
bindEvidence (EvVar (Unique key)) ev = modifyTcState $ \s ->
  s {tcsEvBinds = IntMap.insert key ev (tcsEvBinds s)}

-- | Look up an evidence binding.
lookupEvidence :: EvVar -> TcM (Maybe EvTerm)
lookupEvidence (EvVar (Unique key)) = getsTcState $ \s ->
  IntMap.lookup key (tcsEvBinds s)

noteGivenBranch :: TcM ()
noteGivenBranch = modifyDeclarations $ \state -> state {tcsGivenBranchCount = tcsGivenBranchCount state + 1}

givenBranchCount :: TcM Int
givenBranchCount = getsDeclarations tcsGivenBranchCount

withLocalUsesFirst :: Bool -> TcM a -> TcM a
withLocalUsesFirst usesFirst = local (\env -> env {tcEnvLocalUsesFirst = usesFirst})

localUsesFirst :: TcM Bool
localUsesFirst = asks tcEnvLocalUsesFirst

withLocalBodyExpected :: Maybe TcType -> TcM a -> TcM a
withLocalBodyExpected expected = local (\env -> env {tcEnvLocalBodyExpected = expected})

localBodyExpected :: TcM (Maybe TcType)
localBodyExpected = asks tcEnvLocalBodyExpected

-- | Add the types of monomorphic local binders for the scope of their body.
withMonoLocalBinderTypes :: [TcType] -> TcM a -> TcM a
withMonoLocalBinderTypes types = local (\env -> env {tcEnvMonoLocalBinderTypes = types <> tcEnvMonoLocalBinderTypes env})

monoLocalBinderTypes :: TcM [TcType]
monoLocalBinderTypes = asks tcEnvMonoLocalBinderTypes

-- | Run an action with the candidate types of a module @default@ declaration
-- and with the OverloadedStrings and ExtendedDefaultRules settings of that
-- module.
localDefaultTypes :: Bool -> Bool -> Maybe [TcType] -> TcM a -> TcM a
localDefaultTypes overloadedStrings extendedDefaultRules types =
  local $ \env ->
    env
      { tcEnvDefaultTypes = types,
        tcEnvOverloadedStrings = overloadedStrings,
        tcEnvExtendedDefaultRules = extendedDefaultRules
      }

-- | The candidate types of the module @default@ declaration, if it has one.
getDefaultTypes :: TcM (Maybe [TcType])
getDefaultTypes = asks tcEnvDefaultTypes

-- | Whether OverloadedStrings is on in the current module.
getOverloadedStrings :: TcM Bool
getOverloadedStrings = asks tcEnvOverloadedStrings

-- | Whether ExtendedDefaultRules is on in the current module.
getExtendedDefaultRules :: TcM Bool
getExtendedDefaultRules = asks tcEnvExtendedDefaultRules

-- | Whether UndecidableInstances is on.
getUndecidableInstances :: TcM Bool
getUndecidableInstances = asks tcEnvUndecidableInstances

-- | Check an action as if UndecidableInstances were on.
withUndecidableInstances :: TcM a -> TcM a
withUndecidableInstances = local (\env -> env {tcEnvUndecidableInstances = True})

-- | Check an action with the language flags of one module. A module of an
-- import cycle keeps its own flags, and the flags of the other modules of
-- the cycle have no effect on it.
withModuleExtensions :: [Extension] -> TcM a -> TcM a
withModuleExtensions extensions = local (setModuleExtensions extensions)

-- | Set the language flags of the environment from the extensions of one
-- module.
setModuleExtensions :: [Extension] -> TcEnv -> TcEnv
setModuleExtensions extensions env =
  env
    { tcEnvMonoLocalBinds = MonoLocalBinds `elem` extensions,
      tcEnvMonomorphismRestriction = MonomorphismRestriction `elem` extensions,
      tcEnvScopedTypeVariables = ScopedTypeVariables `elem` extensions,
      tcEnvUndecidableInstances = UndecidableInstances `elem` extensions,
      tcEnvUndecidableSuperClasses = UndecidableSuperClasses `elem` extensions,
      tcEnvPostfixOperators = PostfixOperators `elem` extensions,
      tcEnvStrictData = StrictData `elem` extensions || Strict `elem` extensions
    }

-- | Check an action with the fixity declarations of one module.
withModuleFixities :: Map Text OperatorFixity -> TcM a -> TcM a
withModuleFixities fixities = local (\env -> env {tcEnvModuleFixities = fixities})

-- | The declared fixities of the terms of the module, by name.
getModuleFixities :: TcM (Map Text OperatorFixity)
getModuleFixities = asks tcEnvModuleFixities

-- | Whether the module that declares something at this origin has
-- PolyKinds on.
isPolyKindOrigin :: TcModuleIdentity -> TcM Bool
isPolyKindOrigin origin = asks (elem origin . tcEnvPolyKindOrigins)

-- | Whether any module in the component has PolyKinds on.
getPolyKinds :: TcM Bool
getPolyKinds = asks (not . null . tcEnvPolyKindOrigins)

-- | The type constructors the component declares itself.
getComponentTyCons :: TcM (Set.Set GlobalName)
getComponentTyCons = asks tcEnvComponentTyCons

-- | Run an action with the component's own type constructors in scope.
withComponentTyCons :: Set.Set GlobalName -> TcM a -> TcM a
withComponentTyCons keys = local (\env -> env {tcEnvComponentTyCons = keys})

-- | Run an action with the PolyKinds origins of the component in scope.
withPolyKindOrigins :: [TcModuleIdentity] -> TcM a -> TcM a
withPolyKindOrigins origins = local (\env -> env {tcEnvPolyKindOrigins = origins})

-- | Run an action with more lexically scoped type variables. The new
-- variables shadow outer variables with the same name. Without
-- ScopedTypeVariables the action runs unchanged.
withScopedTyVars :: Map Text (TyVarId, TcType) -> TcM a -> TcM a
withScopedTyVars scoped action = do
  enabled <- asks tcEnvScopedTypeVariables
  if enabled && not (Map.null scoped)
    then local (\env -> env {tcEnvScopedTyVars = scoped `Map.union` tcEnvScopedTyVars env}) action
    else action

-- | Bring type variables into scope whether or not ScopedTypeVariables is
-- on. A @RULES@ pragma turns the extension on for its rules.
withImpliedScopedTyVars :: Map Text (TyVarId, TcType) -> TcM a -> TcM a
withImpliedScopedTyVars scoped =
  local (\env -> env {tcEnvScopedTypeVariables = True, tcEnvScopedTyVars = scoped `Map.union` tcEnvScopedTyVars env})

-- | Extend evidence scope for nested declarations.
withGivenPredicates :: [Pred] -> TcM a -> TcM a
withGivenPredicates predicates = local (\env -> env {tcEnvGivenPredicates = predicates <> tcEnvGivenPredicates env})

-- | Infer or solve a local group without a signature. As in GHC, the
-- wanteds of such a group do not see the given equalities that enclose the
-- group (see 'getInferredGroupGivens'). The evidence of a class wanted can
-- then differ from its evidence outside of the group. So the group has its
-- own cache of solved wanteds.
withInferredGroup :: TcM a -> TcM a
withInferredGroup action = do
  outer <- getsTables tcsSolvedDicts
  modifyTables (\s -> s {tcsSolvedDicts = Map.empty})
  result <- local (\env -> env {tcEnvInferredGroupGivens = Just (length (tcEnvGivenPredicates env))}) action
  modifyTables (\s -> s {tcsSolvedDicts = outer})
  pure result

-- | In a group of 'withInferredGroup', the givens that the group itself
-- brings into scope, and the givens that enclose the group.
getInferredGroupGivens :: TcM (Maybe ([Pred], [Pred]))
getInferredGroupGivens = do
  enclosing <- asks tcEnvInferredGroupGivens
  predicates <- getGivenPredicates
  pure ((\count -> splitAt (length predicates - count) predicates) <$> enclosing)

getGivenPredicates :: TcM [Pred]
getGivenPredicates = asks tcEnvGivenPredicates

-- | Run an action in a scope that only the names of its variables leave, as
-- the statements before a transform statement. The givens of this scope have
-- no use for these variables outside the scope. An inner closed scope has
-- the givens of the outermost one.
enterClosedScope :: TcM a -> TcM a
enterClosedScope =
  local $ \env -> env {tcEnvClosedScopeGivens = tcEnvClosedScopeGivens env <|> Just (tcEnvGivenPredicates env)}

-- | In a closed scope, run an action with only the givens outside that scope.
-- Elsewhere, do nothing.
withClosedScopeGivens :: TcM () -> TcM ()
withClosedScopeGivens action = do
  outside <- asks tcEnvClosedScopeGivens
  forM_ outside $ \givens -> local (\env -> env {tcEnvGivenPredicates = givens}) action

-- | Run a trial solve. See 'tcEnvTrialSolve'.
withTrialSolve :: TcM a -> TcM a
withTrialSolve = local (\env -> env {tcEnvTrialSolve = True})

inTrialSolve :: TcM Bool
inTrialSolve = asks tcEnvTrialSolve

-- | Run an action while the solver builds the instance dictionary of a
-- class predicate.
withRecursiveDictionary :: Pred -> TcM a -> TcM a
withRecursiveDictionary predicate = local (\env -> env {tcEnvRecursiveDictionaries = predicate : tcEnvRecursiveDictionaries env})

getRecursiveDictionaries :: TcM [Pred]
getRecursiveDictionaries = asks tcEnvRecursiveDictionaries

-- | The lexically scoped type variables that are in scope.
getScopedTyVars :: TcM (Map Text (TyVarId, TcType))
getScopedTyVars = asks tcEnvScopedTyVars

-- | Run an action with scoped type variables that stand for types. A use
-- of such a variable converts to its type.
withTyVarTypes :: Map Unique TcType -> TcM a -> TcM a
withTyVarTypes bound action
  | Map.null bound = action
  | otherwise = local (\env -> env {tcEnvTyVarTypes = bound `Map.union` tcEnvTyVarTypes env}) action

-- | The scoped type variables that stand for types, by unique.
getTyVarTypes :: TcM (Map Unique TcType)
getTyVarTypes = asks tcEnvTyVarTypes

tcMonoLocalBinds :: TcM Bool
tcMonoLocalBinds = asks tcEnvMonoLocalBinds

tcMonomorphismRestriction :: TcM Bool
tcMonomorphismRestriction = asks tcEnvMonomorphismRestriction

tcPostfixOperators :: TcM Bool
tcPostfixOperators = asks tcEnvPostfixOperators

tcStrictData :: TcM Bool
tcStrictData = asks tcEnvStrictData

tcUndecidableSuperClasses :: TcM Bool
tcUndecidableSuperClasses = asks tcEnvUndecidableSuperClasses
