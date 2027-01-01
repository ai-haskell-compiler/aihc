{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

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
import Aihc.Resolve (ModuleSource, OperatorFixity, PackageId (..), ResolutionNamespace (..), Resolved (..), SourceLocation, displayIdentifier, globalTerm, spanLocationIn)
import Aihc.Tc.Annotations (TcAnnotation, TcForeignImportInfo)
import Aihc.Tc.Constraint (Ct (..), CtFlavor (..), CtOrigin (..), TcLevel (..), mkWantedCt)
import Aihc.Tc.Deriving.References (DerivingReferences)
import Aihc.Tc.Env (ClassInfo (..), CompleteSet, DataConInfoKey, DataFamilyInstanceInfo (..), DataTypeInfo (..), FamilyEquationIndex, InstanceEnv, InstanceInfo (..), PatSynInfo (..), RecordHead (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), TypeSynonymInfo, addFamilyEquationIndex, addInstanceEnv, classInfoKey, dataFamilyAxiomKey, dataTypeKey, emptyFamilyEquationIndex, emptyInstanceEnv, instanceEnvForClass, instanceEnvForClassArguments, instanceEnvLocal, instanceEnvLocalForHead, instanceEnvLocalMember, instanceEnvMember, patSynKey, patSynRecordHead, typeFamilyAxiomKey)
import Aihc.Tc.Error
import Aihc.Tc.Evidence
import Aihc.Tc.FamilyOverlap (FamilyInstance, FamilyInstanceIndex)
import Aihc.Tc.Interface (FactEnv, ModuleOrigin, TcInterface (..), factEnvExtra, emptyFactEnv, termKeysNamed, factEnvClass, factEnvClasses, factEnvDataType, factEnvDataTypes, factEnvFamilyInstances, factEnvFamilyPairs, factEnvInstancesOfModule, factEnvModuleDataTypes, factEnvPatSyn, factEnvPatSyns, factEnvTerm, factEnvTermPackages, factEnvTyCon, factEnvKindPolymorphicTyCon, factEnvTyCons, factEnvTypeFamily, factEnvTypeSynonym)
import Aihc.Tc.Solve.ProofGraph (Components, ProofGraph, VertexKeys)
import Aihc.Tc.Syntax (Name (..), SourceSpan, TupleFlavor (..), UnqualifiedName (..), binderResolved, nameText, termResolved, typeResolved, unqualifiedNameText)
import Aihc.Tc.TypeScheme (equivalentTypeSchemes)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (BuiltinDataCon, TcWiring (..), builtinDataCon, mkTcKinds, tupleDataCon, tupleTyCon)
import Control.Applicative ((<|>))
import Control.Exception (Exception, evaluate, throw, try)
import Control.Monad (foldM, forM_, unless, when)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (find)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.IO.Unsafe (unsafeDupablePerformIO)

-- | The type checker monad.
--
-- It gives the local environment to each step, and it passes the mutable
-- state (fresh name supply, meta-variable solutions, evidence bindings,
-- diagnostics) from step to step. It is one function and not a stack of
-- monad transformers, because each bind of the checker goes through it.
-- Each step completes its state before the next step. The value of a step
-- can be a thunk, and the state cannot.
--
-- The unboxed tuple keeps the result and the state of a step off the heap.
-- An abort is an exception, so that a step does not test the result of the
-- step before it. See 'abortTc' and 'runTcM'.
newtype TcM a = TcM {unTcM :: TcEnv -> TcState -> (# a, TcState #)}

instance Functor TcM where
  fmap f (TcM run) = TcM $ \env state ->
    case run env state of
      (# value, state' #) -> let !result = f value in (# result, state' #)
  {-# INLINE fmap #-}

instance Applicative TcM where
  pure value = TcM $ \_ state -> (# value, state #)
  {-# INLINE pure #-}
  TcM runFunction <*> TcM runArgument = TcM $ \env state ->
    case runFunction env state of
      (# f, state' #) ->
        case runArgument env state' of
          (# value, state'' #) -> let !result = f value in (# result, state'' #)
  {-# INLINE (<*>) #-}
  TcM first *> TcM second = TcM $ \env state ->
    case first env state of
      (# _, state' #) -> second env state'
  {-# INLINE (*>) #-}

instance Monad TcM where
  TcM run >>= next = TcM $ \env state ->
    case run env state of
      (# value, state' #) -> unTcM (next value) env state'
  {-# INLINE (>>=) #-}
  (>>) = (*>)

-- | One part of the local environment. The part is evaluated now. A lazy
-- part allocates a thunk for each call, and the thunk keeps the full
-- environment.
asks :: (TcEnv -> a) -> TcM a
asks select = TcM $ \env state -> case select env of
  !part -> (# part, state #)

-- | Run an action with a changed local environment.
local :: (TcEnv -> TcEnv) -> TcM a -> TcM a
local change (TcM run) = TcM $ \env state -> run (change env) state

-- | The current state.
getTcState :: TcM TcState
getTcState = TcM $ \_ state -> (# state, state #)

-- | One part of the current state.
getsTcState :: (TcState -> a) -> TcM a
getsTcState select = TcM $ \_ state -> case select state of
  !part -> (# part, state #)

-- | Replace the current state.
putTcState :: TcState -> TcM ()
putTcState !state = TcM $ \_ _ -> (# (), state #)

-- | Change the current state.
modifyTcState :: (TcState -> TcState) -> TcM ()
modifyTcState change = TcM $ \_ state -> case change state of
  !changed -> (# (), changed #)

-- | One part of the tables of the state.
getsTables :: (TcTables -> a) -> TcM a
getsTables select = getsTcState (select . tcsTables)

-- | Change the tables of the state.
modifyTables :: (TcTables -> TcTables) -> TcM ()
modifyTables change = modifyTcState (\state -> state {tcsTables = change (tcsTables state)})

-- | One part of the facts of the module group.
getsDeclarations :: (TcDeclarations -> a) -> TcM a
getsDeclarations select = getsTcState (select . tcsDeclarations)

-- | Change the facts of the module group.
modifyDeclarations :: (TcDeclarations -> TcDeclarations) -> TcM ()
modifyDeclarations change = modifyTcState (\state -> state {tcsDeclarations = change (tcsDeclarations state)})

-- | Fatal abort (internal error, not a user-facing diagnostic). It keeps the
-- diagnostics that the checker gave before the abort, oldest first. An
-- earlier error is frequently the cause of the abort.
data TcAbort = TcAbort String [TcDiagnostic]
  deriving (Show)

instance Exception TcAbort

-- | Run the type checker computation.
--
-- The function catches the abort of 'abortTc'. The state of the result is
-- complete, thus no step runs after the function. Only the same arguments
-- give the abort, and the function changes nothing outside.
runTcM :: TcEnv -> TcState -> TcM a -> Either TcAbort (a, TcState)
runTcM env st m =
  unsafeDupablePerformIO . try . evaluate $
    case unTcM m env st of
      (# value, st' #) -> (value, st')

-- | A run of an action from one saved state. The result is 'Nothing' when
-- the action stops. The changes that the action makes to the state are lost.
newtype Snapshot = Snapshot (forall a. TcM a -> Maybe a)

-- | Save the state for lookups from pure code.
takeSnapshot :: TcM Snapshot
takeSnapshot =
  TcM $ \env state -> (# Snapshot (either (const Nothing) (Just . fst) . runTcM env state), state #)

abortTc :: String -> TcM a
abortTc msg = TcM $ \_ state ->
  -- The tuple has a state that is evaluated, so the exception occurs now.
  case throw (TcAbort msg (reverse (tcsDiagnostics (tcsDeclarations state)))) of
    !never -> (# error msg, never #)

tcAbortMessage :: TcAbort -> String
tcAbortMessage (TcAbort msg _) = msg

-- | The diagnostics that the checker gave before the abort, oldest first.
tcAbortDiagnostics :: TcAbort -> [TcDiagnostic]
tcAbortDiagnostics (TcAbort _ diagnostics) = diagnostics

-- | The local typing environment (read-only within a scope).
data TcEnv = TcEnv
  { tcEnvConfig :: !TcConfig,
    -- | Local term bindings in scope.
    --
    -- The keys come from @aihc-resolve@'s 'EntityLocal' identifiers, not
    -- from source text. This lets TC preserve lexical identity without doing
    -- name resolution or conflating duplicate textual names.
    --
    -- An open meta-variable of a monomorphic type here never has a larger
    -- level than the scope of its binder (see 'promoteBinder').
    tcEnvTerms :: !(Map Entity TcBinder),
    -- | The binders of the enclosing recursive @do@ groups. The knot of a
    -- group binds each of them first. Then the statement of the group binds
    -- it again, and that binding replaces the knot binding.
    tcEnvRecBinders :: !(Set.Set Entity),
    -- | Whether local binding groups follow GHC's MonoLocalBinds rule.
    tcEnvMonoLocalBinds :: !Bool,
    -- | Whether the monomorphism restriction is active.
    tcEnvMonomorphismRestriction :: !Bool,
    -- | The candidate types of the module @default@ declaration.
    --
    -- 'Nothing' means the module has no @default@ declaration, so defaulting
    -- uses the Haskell 2010 standard list. @default ()@ gives @Just []@ and
    -- turns defaulting off.
    tcEnvDefaultTypes :: !(Maybe [TcType]),
    -- | Whether OverloadedStrings is on in the current module. It extends
    -- defaulting as GHC does: IsString counts as a numeric class, and
    -- String follows the standard default list.
    tcEnvOverloadedStrings :: !Bool,
    -- | Whether ExtendedDefaultRules is on in the current module. It
    -- relaxes the group test of defaulting as GHC does.
    tcEnvExtendedDefaultRules :: !Bool,
    -- | Whether ScopedTypeVariables is on. Without it, no binding scopes
    -- its type variables over its body.
    tcEnvScopedTypeVariables :: !Bool,
    -- | Whether UndecidableInstances is on. It relaxes the coverage
    -- condition that a functional dependency puts on an instance.
    tcEnvUndecidableInstances :: !Bool,
    -- | Whether UndecidableSuperClasses is on. Without it, the superclass
    -- graph of the classes must have no cycle.
    tcEnvUndecidableSuperClasses :: !Bool,
    -- | Whether PostfixOperators is on. With it, the left section
    -- @(e op)@ is the application @op e@ and not a function.
    tcEnvPostfixOperators :: !Bool,
    -- | Whether StrictData is on. With it, a constructor field without a
    -- tilde is strict.
    tcEnvStrictData :: !Bool,
    -- | The declared fixities of the terms of the module, by name. A
    -- constructor that is not here has the default fixity.
    tcEnvModuleFixities :: !(Map Text OperatorFixity),
    -- | The package and module of every unit in the component that has
    -- PolyKinds on. An instance declared in one of them quantifies the
    -- kind variables its head leaves open instead of defaulting them.
    tcEnvPolyKindOrigins :: ![TcModuleIdentity],
    -- | The type constructors the component declares itself.
    --
    -- The kind scheme of such a constructor can have open kind metas that
    -- a later declaration of the component gives. All occurrences of the
    -- constructor share these metas. Thus no other declaration quantifies
    -- them for itself. See 'Aihc.Tc.KindGeneralize.reservedKindMetas'.
    tcEnvComponentTyCons :: !(Set.Set GlobalName),
    -- | The predicates that the enclosing scopes give, innermost first.
    tcEnvGivenPredicates :: ![Pred],
    -- | The number of the given predicates that enclose the innermost
    -- local group whose type the checker infers. They are the last ones of
    -- 'tcEnvGivenPredicates'. See 'withInferredGroup'.
    tcEnvInferredGroupGivens :: !(Maybe Int),
    -- | Whether the solver solves a copy of a wanted only to find the
    -- types that it gives to fresh meta variables. Such a trial does not
    -- start another trial.
    tcEnvTrialSolve :: !Bool,
    -- | The class predicates whose instance dictionaries the solver is
    -- building. A wanted that comes back to one of them names that
    -- dictionary, so the evidence is a recursive dictionary.
    tcEnvRecursiveDictionaries :: ![Pred],
    -- | The lexically scoped type variables, by source name. A signature
    -- with an explicit @forall@, an instance head, or a class head binds
    -- them over the bodies it covers.
    tcEnvScopedTyVars :: !(Map Text (TyVarId, TcType)),
    -- | The scoped type variables that stand for a type and not for
    -- themselves, by unique. A pattern signature binds a type variable
    -- that is not in scope to the type it matches: the variable is a meta
    -- variable that unification solves.
    tcEnvTyVarTypes :: !(Map Unique TcType),
    -- | The span of the declaration being checked. A diagnostic that is
    -- emitted without a span of its own, as the checks of internal types
    -- do, reports here instead of nowhere.
    tcEnvAmbientSpan :: !(Maybe SourceSpan),
    -- | The sources of the modules of the check. Their ranges of offsets
    -- are different.
    tcEnvSources :: ![ModuleSource],
    -- | The terms in scope, as the resolver gives them. The set is lazy: a
    -- module sees thousands of terms, and most modules
    -- have no Coercible constraint.
    tcEnvVisibleTerms :: Set.Set Entity,
    -- | Whether the uses of the local binders of the group that is being
    -- checked came first, so that their placeholder types are what the
    -- equations are checked against.
    tcEnvLocalUsesFirst :: !Bool,
    -- | In a scope that only names leave, the givens outside that scope.
    -- See 'enterClosedScope'.
    tcEnvClosedScopeGivens :: !(Maybe [Pred]),
    -- | The type that the body of the local declarations that are being
    -- checked must have, when the body is checked against a type.
    tcEnvLocalBodyExpected :: !(Maybe TcType),
    -- | The types of the monomorphic binders of the enclosing local
    -- declarations, as @where@ and @let@ give them.
    tcEnvMonoLocalBinderTypes :: ![TcType],
    -- | The level of the current scope. See 'TcLevel'.
    tcEnvLevel :: !TcLevel,
    -- | The level of the innermost implication with a given equality that
    -- the solver solves now. A meta variable of a lower level is
    -- untouchable (see 'isUntouchableMeta').
    tcEnvGivenEqLevel :: !TcLevel,
    -- | Whether each meta variable is touchable (see
    -- 'withoutUntouchables').
    tcEnvNoUntouchables :: !Bool
  }
  deriving (Show)

-- | Facts about the surrounding compiler that the type checker cannot
-- derive from source: the identity of the primitive package, the library
-- names that generated deriving code refers to, and the type constructors
-- that built-in syntax denotes.
data TcConfig = TcConfig
  { tcConfigPrimPackage :: !PackageId,
    tcConfigDerivingReferences :: !DerivingReferences,
    tcConfigWiring :: !TcWiring,
    -- | The kind vocabulary of the wiring, resolved once.
    tcConfigKinds :: !TcKinds,
    -- | Whether to run the check for incomplete patterns. The check costs
    -- time, so a build that shows no warning of the package omits it.
    tcConfigCoverage :: !Bool,
    -- | The derived instances that are tables.
    tcConfigDerivingTables :: !DerivingTables,
    -- | The names of the modules that have the GHC option
    -- @-funbox-strict-fields@. The names are of modules of the package
    -- that the check is for. The option does not change a constructor
    -- that a boot file declares: see 'tcsBootConstructors'.
    tcConfigUnboxStrictFields :: !(Set Text)
  }
  deriving (Show)

-- | Which derived @Eq@, @Ord@, and @Show@ instances are tables that library
-- functions read, if the datatype permits it. Each other instance has code
-- of its own.
--
-- A table is small, and the library functions read one field after the
-- other. The code of one instance is faster for a small datatype. But it
-- keeps all the later fields of a constructor while it reads a field. Thus
-- its size grows with the square of the number of fields, and the code of
-- a large record is also slower than the table.
--
-- The cost of the code is thus the sum of the squares of the field counts
-- of the constructors. An instance is a table when its cost is equal to
-- the limit or larger. Without a limit, no instance is a table.
data DerivingTables = DerivingTables
  { -- | The limit for @Eq@ and @Ord@.
    derivingTablesCompare :: !(Maybe Int),
    -- | The limit for @Show@.
    derivingTablesShow :: !(Maybe Int)
  }
  deriving (Eq, Show)

-- | No instance is a table.
noDerivingTables :: DerivingTables
noDerivingTables = DerivingTables {derivingTablesCompare = Nothing, derivingTablesShow = Nothing}

-- | Each instance is a table.
allDerivingTables :: DerivingTables
allDerivingTables = DerivingTables {derivingTablesCompare = Just 0, derivingTablesShow = Just 0}

-- | A configuration from the tables of one compiler. The type checker has
-- no default: every table names a library it does not itself define.
mkTcConfig :: PackageId -> DerivingReferences -> TcWiring -> TcConfig
mkTcConfig primPackage references wiring =
  TcConfig primPackage references wiring (mkTcKinds wiring) False noDerivingTables Set.empty

getDerivingReferences :: TcM DerivingReferences
getDerivingReferences = asks (tcConfigDerivingReferences . tcEnvConfig)

-- | The primitive package of the configuration, which a generated deriving
-- body names its helpers from.
getPrimPackage :: TcM PackageId
getPrimPackage = asks (tcConfigPrimPackage . tcEnvConfig)

-- | The derived instances that the configuration writes as tables.
getDerivingTables :: TcM DerivingTables
getDerivingTables = asks (tcConfigDerivingTables . tcEnvConfig)

-- | Whether a module has the option @-funbox-strict-fields@.
isUnboxStrictFieldsEnabled :: Text -> TcM Bool
isUnboxStrictFieldsEnabled name = asks (Set.member name . tcConfigUnboxStrictFields . tcEnvConfig)

-- | Whether the configuration has the check for incomplete patterns.
isCoverageEnabled :: TcM Bool
isCoverageEnabled = asks (tcConfigCoverage . tcEnvConfig)

getWiring :: TcM TcWiring
getWiring = asks (tcConfigWiring . tcEnvConfig)

-- | The kind vocabulary the type checker builds its own kinds from.
getKinds :: TcM TcKinds
getKinds = asks (tcConfigKinds . tcEnvConfig)

-- | The tuple type constructor that one syntactic form denotes.
wiredTupleTyCon :: TupleFlavor -> Int -> TcM TyCon
wiredTupleTyCon flavor arity = do
  wiring <- getWiring
  pure (tupleTyCon wiring flavor arity)

-- | The tuple data constructor that one syntactic form denotes.
wiredTupleDataCon :: TupleFlavor -> Int -> TcM TyCon
wiredTupleDataCon flavor arity = do
  wiring <- getWiring
  pure (tupleDataCon wiring flavor arity)

-- | The data constructor that one built-in syntactic form denotes.
wiredBuiltinDataCon :: BuiltinDataCon -> TcM TyCon
wiredBuiltinDataCon builtin = do
  wiring <- getWiring
  pure (builtinDataCon wiring builtin)

-- | The identity a source declaration gets. The declaration of the list
-- type, which the wiring names, denotes the list type constructor rather
-- than the name its head spells; any other declaration is its own identity.
wiredDeclarationIdentity :: TyCon -> TcM TyCon
wiredDeclarationIdentity declared = do
  wiring <- getWiring
  pure $
    if tyConKey declared == tyConKey (tcWiringListDeclaration wiring)
      then tcWiringListTyCon wiring
      else declared

-- | The identity that one wiring entry names, without registering a kind.
wiredTyConIdentity :: (TcWiring -> TyCon) -> TcM TyCon
wiredTyConIdentity select = select <$> getWiring

-- | The type constructor that one wiring entry names, with its kind
-- registered on first use. The wiring gives the whole identity, so a
-- declaration of that identity is found by key; a declaration of the same
-- bare name elsewhere is not this constructor and does not take its place.
wiredTyCon :: (TcWiring -> TyCon) -> TcType -> TcM TyCon
wiredTyCon select kind = do
  wired <- wiredTyConIdentity select
  mkWiredTyCon wired kind

-- | The function arrow as a type, and the declaration that goes with it.
--
-- 'TcArrowTy' is a form rather than a type constructor, so the type
-- checker recognises an arrow without consulting the wiring. The
-- desugarer does not: a partially applied arrow reaches it as an ordinary
-- type constructor and the name has to be bound there. Every place that
-- builds an arrow goes through here, so the constructor is declared in
-- the interface of exactly the modules that can mention it.
arrowType :: TcM TcType
arrowType = do
  kinds <- getKinds
  let kind = KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds))
  _ <- wiredTyCon tcWiringArrowTyCon kind
  pure TcArrowTy

-- | The binder of a term that a wiring entry names. The wiring gives the
-- whole identity, so the term is found by key and never by scope.
lookupWiredTerm :: TyCon -> TcM (Maybe TcBinder)
lookupWiredTerm wired = lookupTermKey (tyConTermKey wired)

-- | The @Bool@ type that a guard and an @if@ condition have.
boolType :: TcM TcType
boolType = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringBoolTyCon (typeKind kinds)
  pure (TcTyCon tyCon [])

-- | The @Char@ type that a character literal has.
charType :: TcM TcType
charType = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringCharTyCon (typeKind kinds)
  pure (TcTyCon tyCon [])

-- | The @[Char]@ type that a string literal has without OverloadedStrings.
stringType :: TcM TcType
stringType = do
  listTyCon <- listTyConOfWiring
  elementType <- charType
  pure (TcTyCon listTyCon [elementType])

-- | The unit type @()@.
unitType :: TcM TcType
unitType = do
  kinds <- getKinds
  unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
  pure (TcTyCon unitTyCon [])

-- | The list type constructor @[]@ with no argument.
listTyConType :: TcM TcType
listTyConType = do
  listTyCon <- listTyConOfWiring
  pure (TcTyCon listTyCon [])

-- | The list type constructor, for a list literal or a comprehension.
listTyConOfWiring :: TcM TyCon
listTyConOfWiring = do
  kinds <- getKinds
  wiredTyCon tcWiringListTyCon (KFun (typeKind kinds) (typeKind kinds))

-- | The constraint type for one implicit parameter, such as @?x :: Int@.
--
-- This type is @IP "x" Int@, as in GHC. The name keeps its @?@ prefix.
implicitParamType :: Text -> TcType -> TcM TcType
implicitParamType name payload = do
  wiring <- getWiring
  kinds <- getKinds
  let symbolKind = TcTyCon (kindsSymbolTyCon kinds) []
  tyCon <- mkWiredTyCon (tcWiringImplicitParamClass wiring) (KFun symbolKind (KFun (typeKind kinds) (constraintKind kinds)))
  pure (TcTyCon tyCon [TcTyLit (TyLitSymbol (fromMaybe name (T.stripPrefix "?" name))), payload])

-- | Register the kind of a type constructor whose identity is already
-- known, such as one that comes from the wiring tables. An identity that
-- already has a kind keeps it.
mkWiredTyCon :: TyCon -> TcType -> TcM TyCon
mkWiredTyCon tyCon kind = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> do
      let info = TyConInfo (tyConName tyCon) (tyConArity tyCon) tyCon (Scheme [] [] [] kind) DataTyCon Nothing Nothing
      modifyDeclarations $ \state -> state {tcsGlobalTyCons = Map.insert (tyConKey tyCon) info (tcsGlobalTyCons state)}
      pure tyCon

-- | A wired type constructor whose kind is already registered. A missing
-- registration is an internal error, so no stand-in kind hides it.
registeredWiredTyCon :: TyCon -> TcM TyCon
registeredWiredTyCon tyCon = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> abortTc ("The wired type constructor has no registered kind: " <> show (tyConName tyCon))

-- | The type that a type variable gets when nothing determines it, at the
-- kind of that variable.
--
-- A variable of kind @Type@ becomes the unit type. GHC uses @Any@ there
-- too, but the unit type is a data type with a known representation, so
-- the later stages need no special case for it. A representation becomes
-- the lifted one, and a levity becomes @Lifted@, as GHC defaults them. A
-- variable of each other kind, such as the @v :: Type -> Type@ that a
-- phantom parameter leaves open, becomes @Any@ at that kind. The checked
-- type retains its implicit kind argument.
undeterminedTypeOfKind :: TcType -> TcM TcType
undeterminedTypeOfKind kind = do
  kinds <- getKinds
  case kind of
    KType -> unitType
    KRuntimeRep -> pure (liftedRep kinds)
    KLevity -> pure (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
    _ -> do
      anyTyCon <- anyTyConOfWiring
      -- No visible argument gives the kind of @Any@, thus the application
      -- keeps it, also when it gets arguments.
      pure (TcTyConApp (setTyConKeepsKindArguments True anyTyCon) [kind] [])

-- | Register the kind of the type family @Any :: forall k. k@ on first use.
anyTyConOfWiring :: TcM TyCon
anyTyConOfWiring = do
  wired <- wiredTyConIdentity tcWiringAnyTyCon
  maybeInfo <- lookupTyConByIdentity wired
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> do
      kinds <- getKinds
      kindVar <- freshSkolemTvOfKind "k" (typeKind kinds)
      let scheme = Scheme [] [kindVar] [] (TcTyVar kindVar)
          info = TyConInfo (tyConName wired) (tyConArity wired) wired scheme TypeFamilyTyCon Nothing Nothing
      modifyDeclarations $ \state -> state {tcsGlobalTyCons = Map.insert (tyConKey wired) info (tcsGlobalTyCons state)}
      pure wired

-- | Whether a polymorphic binding is known to have no free type variables.
data Closedness
  = Closed
  | NotClosed
  deriving (Eq, Show)

-- | A binding in the term environment.
data TcBinder
  = -- | Polymorphic binding (top-level or let with signature).
    TcIdBinder !TypeScheme !Closedness
  | -- | Monomorphic binding (lambda-bound, pattern-bound, local let).
    TcMonoIdBinder !TcType
  deriving (Show)

-- | An empty environment at the top level.
emptyTcEnv :: TcConfig -> TcEnv
emptyTcEnv config =
  TcEnv
    { tcEnvConfig = config,
      tcEnvTerms = Map.empty,
      tcEnvRecBinders = Set.empty,
      tcEnvMonoLocalBinds = True,
      tcEnvMonomorphismRestriction = True,
      tcEnvDefaultTypes = Nothing,
      tcEnvOverloadedStrings = False,
      tcEnvExtendedDefaultRules = False,
      tcEnvScopedTypeVariables = False,
      tcEnvUndecidableInstances = False,
      tcEnvUndecidableSuperClasses = False,
      tcEnvPostfixOperators = False,
      tcEnvStrictData = False,
      tcEnvModuleFixities = Map.empty,
      tcEnvPolyKindOrigins = [],
      tcEnvComponentTyCons = Set.empty,
      tcEnvGivenPredicates = [],
      tcEnvInferredGroupGivens = Nothing,
      tcEnvTrialSolve = False,
      tcEnvRecursiveDictionaries = [],
      tcEnvScopedTyVars = Map.empty,
      tcEnvTyVarTypes = Map.empty,
      tcEnvAmbientSpan = Nothing,
      tcEnvSources = [],
      tcEnvVisibleTerms = Set.empty,
      tcEnvLocalUsesFirst = False,
      tcEnvClosedScopeGivens = Nothing,
      tcEnvLocalBodyExpected = Nothing,
      tcEnvMonoLocalBinderTypes = [],
      tcEnvLevel = TcLevel 0,
      tcEnvGivenEqLevel = TcLevel 0,
      tcEnvNoUntouchables = False
    }

-- | The mutable state of the type checker.
data TcState = TcState
  { -- | Next unique identifier to allocate.
    tcsNextUnique :: !Int,
    -- | Solutions for meta (unification) variables.
    tcsMetaSolutions :: !(IntMap TcType),
    -- | The lowest key of the meta variables that got a solution since the
    -- start of the current progress measurement. See 'withMetaProgress'.
    tcsLowestSolvedMeta :: !Int,
    -- | The level of each meta-variable. See 'TcLevel'.
    tcsMetaLevels :: !(IntMap Int),
    -- | The level of each skolem that a scope below the top level made.
    -- A skolem with no recorded level has level 0. See 'skolemEscapes'.
    tcsSkolemLevels :: !(IntMap Int),
    -- | The skolems of 'recordMatchSkolems'.
    tcsMatchSkolems :: !IntSet,
    -- | The cycle breakers of the current solve, each with the type family
    -- application that it stands for. The newest is first. See
    -- 'cycleBreaker'.
    tcsCycleBreakers :: ![(Unique, TcType)],
    -- | For each skolem, the meta-variables of a lower level whose solution
    -- mentioned it when it was written. Such a skolem can escape its scope.
    -- See 'skolemEscapes'.
    tcsEscapedSkolems :: !(IntMap IntSet),
    -- | Meta-variables that can default to 'Type' at a kind boundary.
    tcsTrackedKindMetas :: !IntSet,
    -- | Declared kinds of representation-polymorphic meta-variables.
    tcsMetaKinds :: !(IntMap TcType),
    -- | Evidence bindings accumulated during solving.
    tcsEvBinds :: !(IntMap EvTerm),
    -- | The tables of the solver and of the zonk.
    tcsTables :: !TcTables,
    -- | The facts of the module group, and its diagnostics.
    tcsDeclarations :: !TcDeclarations
  }
  deriving (Show)

-- | The tables that keep results of the solver and of the zonk, so that
-- the checker does not do the same work again. Most tables are for one
-- declaration (see 'resetFunDepFuel').
data TcTables = TcTables
  { -- | The functional dependency improvements with fresh variables that
    -- the current declaration can still make. See 'useFunDepFuel'.
    tcsFunDepFuel :: !Int,
    -- | The meta variables that an injectivity improvement made in the
    -- current declaration, each with the first meta variable of its chain.
    -- See 'useInjectivityFuel'.
    tcsInjectivityOrigins :: !(IntMap Int),
    -- | The injectivity improvements with fresh variables of each chain in
    -- 'tcsInjectivityOrigins', by its first meta variable.
    tcsInjectivityUses :: !(IntMap Int),
    -- | The wanteds of the current declaration whose reduction reached the
    -- depth limit of the dictionary solver, by predicate. A failed instance
    -- candidate restores the state, but keeps this field. A wanted that the
    -- solver then solves loses its record.
    tcsReductionOverflow :: ![Pred],
    -- | How many times the current top-level solve of a class wanted
    -- reached the depth limit of the dictionary solver. A failed instance
    -- candidate keeps this field too. See 'depthLimitHitsUsed'.
    tcsDepthLimitHits :: !Int,
    -- | The solved class wanteds of the current declaration, by their
    -- givens and their predicate. Each key has no meta variables. See
    -- 'lookupSolvedDict'.
    tcsSolvedDicts :: !(Map (Exact [Pred], Exact Pred) EvTerm),
    -- | The group of recursive dictionaries of the instance that the
    -- dictionary solver builds, by the givens and the predicate of each
    -- wanted. Each value has the predicate that names the binding, the
    -- dictionary type, and the dictionary. 'Nothing' when no group is
    -- open. See 'lookupRecursiveGroup'.
    tcsRecursiveGroup :: !(Maybe (Map (Exact [Pred], Exact Pred) (Pred, TcType, EvTerm))),
    -- | The family reductions that the congruence solver found for the
    -- subterms of the givens, by the given equalities and the subterm.
    -- No key has meta variables. See 'lookupGivenReductions'.
    tcsGivenReductions :: !(MonoidMap [(TcType, TcType, Coercion)] (Map (Exact TcType) [(TcType, TcType, Coercion)])),
    -- | The congruence closure of the given equalities alone, by the given
    -- equalities. The key tells whether the closure has the family
    -- reductions of the subterms. No key has meta variables. See
    -- 'lookupGivenClosure'.
    tcsGivenClosures :: !(Map (ClosureReductions, [(TcType, TcType, Coercion)]) GivenClosure),
    -- | The normal form rules of the given equalities, by the equalities.
    -- See 'lookupGivenNormalRules'.
    tcsGivenNormalRules :: !(Map [(TcType, TcType, Coercion)] (Maybe [(TcType, TcType, Coercion)])),
    -- | For the two sides of each rewrite rule, whether the search of the
    -- congruence solver uses the rule. No key has meta variables. See
    -- 'lookupSearchRules'.
    tcsSearchRules :: !(Map (Exact [TcType]) [Bool]),
    -- | The results of family reduction at the head of a type, for the
    -- types of the current declaration. No key or value has meta
    -- variables. The key compares the kind arguments, because a stuck
    -- application keeps them: @TypeError \@Constraint msg@ and
    -- @TypeError \@Type msg@ are two types. See 'lookupHeadReduction'.
    tcsHeadReductions :: !(Map (Exact TcType) TcType),
    -- | Whether a family equation matches only when the kind arguments of
    -- the application and of its arguments agree. See 'withExactFamilyKinds'.
    tcsExactFamilyKinds :: !Bool,
    -- | The equal types of the kind variables while a family equation
    -- matches. See 'withFamilyKindRewrites'.
    tcsFamilyKindRewrites :: !(Map Unique TcType),
    -- | Whether a family reduction found kind arguments that do not agree.
    -- See 'observingKindConflict'.
    tcsKindConflict :: !Bool,
    -- | The classes of the current declaration whose superclasses are all
    -- plain, at each depth. See 'lookupPlainSuperClasses'.
    tcsPlainSuperClasses :: !(Map TyCon Bool),
    -- | Whether a class or one of its superclasses can have a functional
    -- dependency. See 'lookupReachesFunDep'.
    tcsReachesFunDep :: !(Map TyCon Bool),
    -- | Large types with no meta variable that a zonk gives back as they
    -- are. A zonk cannot change such a type later: no meta variable in it
    -- can get a solution. The value is the first object of the type that
    -- the table got. See 'lookupSettledType'.
    tcsSettledTypes :: !(Map (Exact TcType) TcType),
    -- | The results of 'Aihc.Tc.Finalize.recordKindArguments' with no
    -- expected kind for large types with no meta variable.
    tcsKindArgumentsRecords :: !(Map (Exact TcType) TcType),
    -- | The failed class wanteds of the current top-level solve, by their
    -- givens and their predicate. See 'isFailedDict'.
    tcsFailedDicts :: !(Set (Exact [Pred], Exact Pred)),
    -- | The equalities that the congruence solver did not prove from given
    -- equalities in the current declaration. Each key holds the two sides
    -- of each given equality, then the two sides of the wanted, all
    -- zonked. See 'isFailedGivenProof'.
    tcsFailedGivenProofs :: !(Set (Exact [TcType])),
    -- | The set of each list of givens that the solver used before in the
    -- current declaration. See 'numberGivens'.
    tcsGivenLists :: !(Map (Exact [Pred]) IntSet),
    -- | The number of each given in 'tcsGivenLists'.
    tcsGivenNumbers :: !(Map (Exact Pred) Int),
    -- | The rewrites of 'Aihc.Tc.Solve.Equality.givenRewrites' in the
    -- current declaration, by the set of the givens. See
    -- 'lookupGivenRewrites'.
    tcsGivenRewrites :: !(Map IntSet [(TcType, TcType)]),
    -- | The equalities of each set of givens that the solver found before in
    -- the current declaration. See 'lookupGivenSet'.
    tcsGivenSets :: !(Map IntSet GivenSet),
    -- | The equalities and the stuck constraints that each given alone
    -- gives. See 'lookupGivenParts'.
    tcsGivenParts :: !(Map (Exact Pred) ([(TcType, TcType, Coercion)], [(TcType, EvTerm)]))
  }
  deriving (Show)

-- | The facts that the module group declares, the facts that it imports,
-- and the results that the module group collects.
data TcDeclarations = TcDeclarations
  { -- | Diagnostics (errors and warnings) collected.
    tcsDiagnostics :: ![TcDiagnostic],
    -- | The facts of the imported modules. The tables below hold only the
    -- facts that the module group declares. A lookup reads the table of
    -- the module group first, and then these facts.
    tcsFacts :: !FactEnv,
    -- | Global term bindings accumulated from declarations.
    --
    -- Global keys store the package, module, and identifier selected by
    -- @aihc-resolve@.
    tcsGlobalTerms :: !(Map Entity TcBinder),
    -- | Global type constructors accumulated by top-level declarations.
    tcsGlobalTyCons :: !(Map GlobalName TyConInfo),
    -- | The imported type constructors that the module group replaced in
    -- its own table. They are not facts of the module group.
    tcsReplacedImports :: !(Set.Set GlobalName),
    -- | The instances of the boot files of the module group. A real
    -- instance with the same class and head takes the dictionary name of
    -- the boot instance, because the importers of the boot file use it.
    tcsBootInstances :: ![InstanceInfo],
    -- | The constructors that the boot files of the module group declare.
    -- They have no unpacked field: see 'Aihc.Tc.Unpack'.
    tcsBootConstructors :: !(Set DataConInfoKey),
    -- | The place of the head of each instance that the module group
    -- declares, by the module and the dictionary name. Two instances can
    -- have the same checked head, because an arrow does not keep its
    -- multiplicity: @C (->)@ and @C (FUN 'One)@. The place then tells
    -- which dictionary a declaration has.
    tcsInstanceSpans :: !(Map (TcModuleIdentity, Text) SourceSpan),
    -- | Checked constructor layouts for data and newtype declarations.
    tcsDataTypes :: !(Map GlobalName DataTypeInfo),
    -- | Type classes in scope, including their superclass layouts and defaults.
    tcsClasses :: !(Map GlobalName ClassInfo),
    -- | Class instances in scope.
    tcsInstances :: !InstanceEnv,
    -- | Standalone data-family instance equations in scope.
    tcsDataFamilyInstances :: !(Map TcAxiomKey DataFamilyInstanceInfo),
    -- | The visible binders of each GADT constructor of this module whose
    -- signature writes them in another order than its term scheme has
    -- them. 'Aihc.Tc.Env.dciVisibleTyVars' gives them to other modules.
    tcsConVisibleTyVars :: !(Map Entity [TyVarId]),
    -- | How many pattern branches with given equalities the checker has
    -- solved.
    tcsGivenBranchCount :: !Int,
    -- | Type-family equations in scope.
    tcsTypeFamilyInstances :: !(Map TcAxiomKey TypeFamilyInstanceInfo),
    -- | The instances of open type families and of data families that this
    -- module group registered, with their places in the source.
    tcsOwnFamilyInstances :: !(Map TcAxiomKey (Maybe SourceSpan)),
    -- | The same equations by the family of their left-hand side, so that
    -- a reduction reads the equations of one family without a walk over
    -- every equation. 'updateTypeFamilyInstances' keeps the two in step.
    tcsFamilyEquations :: !FamilyEquationIndex,
    -- | Pattern synonyms in scope, keyed like their builder term.
    tcsPatSyns :: !(Map Entity PatSynInfo),
    -- | Record heads of the record pattern synonyms declared in the
    -- component being checked, keyed like their builder term.
    --
    -- A record update names only its field labels, so nothing makes the
    -- binding group of the pattern synonym that owns them come first.
    -- These heads are registered before any body is checked, which is all
    -- a record update needs to expand: the labels give it a field order,
    -- and the expansion checks against the pattern synonym itself.
    tcsDeclaredRecordPatSyns :: !(Map Entity RecordHead),
    -- | The @COMPLETE@ pragmas of the component that name one pattern
    -- synonym alone, by the key of the pattern synonym. Each item is the
    -- type that the pragma gives, if it gives one.
    tcsDeclaredCompletePatSyns :: !(Map Entity [Maybe Entity]),
    -- | The @COMPLETE@ pragmas of the component.
    tcsCompleteSets :: !(Set CompleteSet),
    -- | The checked calling convention of each foreign import in scope.
    tcsForeignImports :: !(Map Entity TcForeignImportInfo),
    -- | Kind meta-variables a generalization left open on purpose.
    --
    -- Under PolyKinds a local binding is quantified before the body that
    -- uses it is checked, and that use is what fixes the kind. The kinds
    -- are therefore settled once the component is checked rather than at
    -- the point of generalization.
    tcsDeferredKindMetas :: !IntSet,
    -- | The constraints of the top-level bindings that the monomorphism
    -- restriction keeps monomorphic. A later use in the module can fix
    -- their type variables. The module solves and defaults them after
    -- all of its bindings are checked, as GHC does.
    tcsTopLevelDeferredCts :: ![Ct],
    -- | The occurrence annotation of each generalized variable of a
    -- recursive @do@ group at the knot of the group. 'inferRecStmt'
    -- takes them after the statements of the group.
    tcsRecKnotOccurrences :: !(Map Entity TcAnnotation),
    -- | The uses of a closed type family whose result kind was still open
    -- at the use. See 'FamilyResultKindUse'.
    tcsFamilyResultKindUses :: ![FamilyResultKindUse]
  }
  deriving (Show)

-- | A use of a closed type family whose result kind the equations of its
-- declaration group have not given yet. The result kind of such a family
-- is one meta-variable, and the kind variables of the family are not in
-- it yet. Thus, the use does not take that meta-variable as its result
-- kind. It takes a new meta-variable. When the equations give the result
-- kind of the family, the result kind of the use is that kind, with the
-- kind variables of the family replaced by the kind arguments of the use.
data FamilyResultKindUse = FamilyResultKindUse
  { -- | The result kind meta-variable of the family.
    frkuFamilyResult :: !Unique,
    -- | The kind variables of the family.
    frkuVariables :: ![TyVarId],
    -- | The kind arguments of the use, one for each kind variable.
    frkuArguments :: ![TcType],
    -- | The result kind of the use.
    frkuUseResult :: !TcType
  }
  deriving (Show)

-- | Initial state with no variables or bindings.
initTcState :: TcState
initTcState =
  TcState
    { tcsNextUnique = 0,
      tcsMetaSolutions = IntMap.empty,
      tcsLowestSolvedMeta = maxBound,
      tcsMetaLevels = IntMap.empty,
      tcsSkolemLevels = IntMap.empty,
      tcsMatchSkolems = IntSet.empty,
      tcsCycleBreakers = [],
      tcsEscapedSkolems = IntMap.empty,
      tcsTrackedKindMetas = IntSet.empty,
      tcsMetaKinds = IntMap.empty,
      tcsEvBinds = IntMap.empty,
      tcsTables =
        TcTables
          { tcsFunDepFuel = funDepFuel,
            tcsInjectivityOrigins = IntMap.empty,
            tcsInjectivityUses = IntMap.empty,
            tcsReductionOverflow = [],
            tcsDepthLimitHits = 0,
            tcsSolvedDicts = Map.empty,
            tcsRecursiveGroup = Nothing,
            tcsGivenReductions = MonoidMap.empty,
            tcsGivenClosures = Map.empty,
            tcsGivenNormalRules = Map.empty,
            tcsSearchRules = Map.empty,
            tcsHeadReductions = Map.empty,
            tcsExactFamilyKinds = False,
            tcsFamilyKindRewrites = Map.empty,
            tcsKindConflict = False,
            tcsPlainSuperClasses = Map.empty,
            tcsReachesFunDep = Map.empty,
            tcsSettledTypes = Map.empty,
            tcsKindArgumentsRecords = Map.empty,
            tcsFailedDicts = Set.empty,
            tcsFailedGivenProofs = Set.empty,
            tcsGivenLists = Map.empty,
            tcsGivenNumbers = Map.empty,
            tcsGivenRewrites = Map.empty,
            tcsGivenSets = Map.empty,
            tcsGivenParts = Map.empty
          },
      tcsDeclarations =
        TcDeclarations
          { tcsDiagnostics = [],
            tcsFacts = emptyFactEnv,
            tcsGlobalTerms = Map.empty,
            tcsGlobalTyCons = Map.empty,
            tcsReplacedImports = Set.empty,
            tcsBootInstances = [],
            tcsBootConstructors = Set.empty,
            tcsInstanceSpans = Map.empty,
            tcsDataTypes = Map.empty,
            tcsClasses = Map.empty,
            tcsInstances = emptyInstanceEnv,
            tcsDataFamilyInstances = Map.empty,
            tcsConVisibleTyVars = Map.empty,
            tcsGivenBranchCount = 0,
            tcsTypeFamilyInstances = Map.empty,
            tcsOwnFamilyInstances = Map.empty,
            tcsFamilyEquations = emptyFamilyEquationIndex,
            tcsPatSyns = Map.empty,
            tcsDeclaredRecordPatSyns = Map.empty,
            tcsDeclaredCompletePatSyns = Map.empty,
            tcsCompleteSets = Set.empty,
            tcsForeignImports = Map.empty,
            tcsDeferredKindMetas = IntSet.empty,
            tcsTopLevelDeferredCts = [],
            tcsRecKnotOccurrences = Map.empty,
            tcsFamilyResultKindUses = []
          }
    }

-- | Allocate a fresh 'Unique'.
freshUnique :: TcM Unique
freshUnique = TcM $ \_ state ->
  let !next = tcsNextUnique state
      !changed = state {tcsNextUnique = next + 1}
   in (# Unique next, changed #)

-- | Allocate a fresh meta (unification) type variable.
freshMetaTv :: TcM TcType
freshMetaTv = do
  kinds <- getKinds
  TcLevel level <- getTcLevel
  -- One state update for both variables. Most of the state updates of the
  -- checker are here.
  TcM $ \_ state ->
    let !kindKey = tcsNextUnique state
        !key = kindKey + 1
        !changed =
          state
            { tcsNextUnique = key + 1,
              tcsMetaKinds = IntMap.insert key (TcMetaTv (Unique kindKey)) (IntMap.insert kindKey (typeKind kinds) (tcsMetaKinds state)),
              tcsTrackedKindMetas = IntSet.insert kindKey (tcsTrackedKindMetas state),
              tcsMetaLevels = IntMap.insert key level (IntMap.insert kindKey level (tcsMetaLevels state))
            }
     in (# TcMetaTv (Unique key), changed #)

freshMetaTvOfKind :: TcType -> TcM TcType
freshMetaTvOfKind kind = do
  case kind of
    TcMetaTv kindUnique -> trackKindMeta kindUnique
    _ -> pure ()
  TcLevel level <- getTcLevel
  TcM $ \_ state ->
    let !key = tcsNextUnique state
        !changed =
          state
            { tcsNextUnique = key + 1,
              tcsMetaKinds = IntMap.insert key kind (tcsMetaKinds state),
              tcsMetaLevels = IntMap.insert key level (tcsMetaLevels state)
            }
     in (# TcMetaTv (Unique key), changed #)

-- | Allocate a fresh skolem (rigid) type variable.
freshSkolemTv :: Text -> TcM TyVarId
freshSkolemTv name = do
  kinds <- getKinds
  freshSkolemTvOfKind name (typeKind kinds)

-- | Allocate a fresh skolem (rigid) type variable of a given kind.
freshSkolemTvOfKind :: Text -> TcType -> TcM TyVarId
freshSkolemTvOfKind name kind = do
  u <- freshUnique
  let variable = mkTyVarId name u kind
  setSkolemLevel [variable]
  pure variable

-- | Give skolems the current level, and forget their earlier escapes. The
-- scope of a skolem is the scope that has this level. A signature
-- variable gets the level of the body that the signature checks, because
-- its scope is that body.
setSkolemLevel :: [TyVarId] -> TcM ()
setSkolemLevel variables = do
  TcLevel level <- getTcLevel
  unless (level == 0 || null variables) $
    modifyTcState $ \state ->
      state
        { tcsSkolemLevels = foldr (\variable -> IntMap.insert (uniqueKey (tvUnique variable)) level) (tcsSkolemLevels state) variables,
          tcsEscapedSkolems = foldr (IntMap.delete . uniqueKey . tvUnique) (tcsEscapedSkolems state) variables
        }
  where
    uniqueKey (Unique key) = key

-- | For each skolem, the meta-variables of a lower level whose solution
-- mentioned it when 'writeMetaTv' wrote it. A later write can replace a
-- solution with a form that does not mention the skolem, as the reduction
-- of a family application. Thus a caller must zonk these meta-variables
-- and test that the skolem still occurs (see
-- 'Aihc.Tc.Generalize.escapedSkolems').
skolemEscapes :: [TyVarId] -> TcM [(TyVarId, [Unique])]
skolemEscapes variables = do
  escapes <- getsTcState tcsEscapedSkolems
  pure
    [ (variable, map Unique (IntSet.toList metas))
    | variable <- variables,
      let Unique key = tvUnique variable,
      Just metas <- [IntMap.lookup key escapes]
    ]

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

-- | Snapshot the unique supply. Uniques below this boundary were allocated
-- before the current type-checking region.
getUniqueBoundary :: TcM Unique
getUniqueBoundary = Unique <$> getsTcState tcsNextUnique

-- | Record the solution for a meta-variable.
writeMetaTv :: Unique -> TcType -> TcM ()
writeMetaTv (Unique key) ty = modifyTcState $ \s ->
  let solutions = IntMap.insert key ty (tcsMetaSolutions s)
      lowest
        | IntMap.member key (tcsMetaSolutions s) = tcsLowestSolvedMeta s
        | otherwise = min key (tcsLowestSolvedMeta s)
      levels = tcsMetaLevels s
   in case IntMap.lookup key levels of
        Just level ->
          let (levels', escaped) = promoteLevels key level s ty (levels, tcsEscapedSkolems s)
           in s {tcsMetaSolutions = solutions, tcsLowestSolvedMeta = lowest, tcsMetaLevels = levels', tcsEscapedSkolems = escaped}
        Nothing -> s {tcsMetaSolutions = solutions, tcsLowestSolvedMeta = lowest}

-- | Move each open meta-variable of a solution, and the meta-variables of
-- its kind, to the level of the solved meta-variable if its level is
-- larger. The solved meta-variable can belong to an enclosing scope. Then
-- the meta-variables of its solution also belong to that scope, and the
-- inner scope cannot quantify them.
--
-- Also record each free skolem of the solution that has a larger level
-- than the solved meta-variable. The meta-variable is outside the scope
-- of such a skolem, thus the skolem can escape (see 'skolemEscapes').
promoteLevels :: Int -> Int -> TcState -> TcType -> (IntMap Int, IntMap IntSet) -> (IntMap Int, IntMap IntSet)
promoteLevels solvedKey level state = goType IntSet.empty
  where
    goType bound ty acc@(levels, escaped) =
      case ty of
        TcMetaTv (Unique key) ->
          case IntMap.lookup key (tcsMetaSolutions state) of
            Just solution -> goType bound solution acc
            Nothing -> case IntMap.lookup key levels of
              Just metaLevel
                | metaLevel > level ->
                    let promoted = (IntMap.insert key level levels, escaped)
                     in maybe promoted (\kind -> goType bound kind promoted) (IntMap.lookup key (tcsMetaKinds state))
              _ -> acc
        TcTyVar variable ->
          let Unique key = tvUnique variable
              escaped'
                | IntSet.notMember key bound,
                  Just skolemLevel <- IntMap.lookup key (tcsSkolemLevels state),
                  skolemLevel > level =
                    IntMap.insertWith IntSet.union key (IntSet.singleton solvedKey) escaped
                | otherwise = escaped
           in goType bound (tvKind variable) (levels, escaped')
        TcTyConApp _ kindArguments arguments -> foldr (goType bound) (foldr (goType bound) acc arguments) kindArguments
        TcArrowTy -> acc
        TcFunTy argument result -> goType bound argument (goType bound result acc)
        TcForAllTy variable body ->
          let Unique key = tvUnique variable
           in goType bound (tvKind variable) (goType (IntSet.insert key bound) body acc)
        TcQualTy predicates body -> foldr (goPred bound) (goType bound body acc) predicates
        TcAppTy function argument -> goType bound function (goType bound argument acc)
        TcTyLit {} -> acc
    goPred bound predicate acc =
      case predicate of
        ClassPredApp _ kindArguments arguments -> foldr (goType bound) (foldr (goType bound) acc arguments) kindArguments
        EqPred left right -> goType bound left (goType bound right acc)
        QuantifiedPred variables antecedents consequent ->
          let bound' = foldr (\variable -> let Unique key = tvUnique variable in IntSet.insert key) bound variables
           in foldr (goType bound . tvKind) (foldr (goPred bound') (goPred bound' consequent acc) antecedents) variables
        IParamPred _ payload -> goType bound payload acc
        IrredPred constraint -> goType bound constraint acc

-- | The functional dependency improvements with fresh variables that one
-- declaration can make. An instance chain such as @instance D a b => C a
-- [b]@ with @instance C a b => D a b@ makes the wanted larger at each
-- improvement and does not end. GHC stops it with its reduction depth
-- limit. Here, the improvement stops when the fuel is used, and the wanted
-- stays unsolved with a diagnostic.
funDepFuel :: Int
funDepFuel = 100

-- | Use one unit of the fuel of functional dependency improvements with
-- fresh variables. The result says whether a unit was left.
useFunDepFuel :: TcM Bool
useFunDepFuel = do
  fuel <- getsTables tcsFunDepFuel
  if fuel <= 0
    then pure False
    else do
      modifyTables (\s -> s {tcsFunDepFuel = fuel - 1})
      pure True

-- | The injectivity improvements with fresh variables that one chain can
-- make. With @type instance D (M a) = M (D a)@, the wanted @D t0 ~ M t0@
-- gives @t0 := M t1@ and then the wanted @D t1 ~ M t1@. This does not end.
-- When the fuel of the chain is used, the improvement stops, and the wanted
-- stays unsolved with a diagnostic.
--
-- The chain of @t0@ has each variable that comes from @t0@. The limit is
-- not for the declaration, because a large declaration can have many
-- chains that end. The limit is not for the depth, because one step can
-- make two variables, as in @D t0 ~ P t0 t0@.
--
-- The types in such a chain can become very large. For a step that makes
-- three variables, a fuel of 30 needs approximately 20 seconds.
injectivityFuel :: Int
injectivityFuel = 15

-- | Use one unit of the fuel of an injectivity improvement that gave a new
-- form to an argument with the given meta variables. The other meta
-- variables are the fresh ones of the improvement.
useInjectivityFuel :: [Unique] -> [Unique] -> TcM ()
useInjectivityFuel argumentMetas fresh = do
  origins <- getsTables tcsInjectivityOrigins
  uses <- getsTables tcsInjectivityUses
  let chains = [IntMap.findWithDefault key key origins | Unique key <- argumentMetas]
      used = maximum (0 : [IntMap.findWithDefault 0 chain uses | chain <- chains])
  -- The kind arguments of a type come first, and many arguments can share
  -- one. Thus the last chain gets the use.
  case reverse [chain | chain <- chains, IntMap.findWithDefault 0 chain uses == used] of
    chain : _ ->
      modifyTables $ \s ->
        s
          { tcsInjectivityOrigins = foldr (\(Unique key) -> IntMap.insert key chain) (tcsInjectivityOrigins s) fresh,
            tcsInjectivityUses = IntMap.insert chain (used + 1) (tcsInjectivityUses s)
          }
    [] -> pure ()

-- | Whether one of the meta variables is in a chain that has no fuel.
injectivityFuelUsed :: [Unique] -> TcM Bool
injectivityFuelUsed metas = do
  origins <- getsTables tcsInjectivityOrigins
  uses <- getsTables tcsInjectivityUses
  let chainUses key = IntMap.findWithDefault 0 (IntMap.findWithDefault key key origins) uses
  pure (any (\(Unique key) -> chainUses key >= injectivityFuel) metas)

-- | Record that the reduction of a wanted reached the depth limit of the
-- dictionary solver.
recordReductionOverflow :: Pred -> TcM ()
recordReductionOverflow predicate =
  modifyTables $ \s ->
    if predicate `elem` tcsReductionOverflow s
      then s
      else s {tcsReductionOverflow = predicate : tcsReductionOverflow s}

-- | Forget the overflow of a wanted that the solver solved after all.
forgetReductionOverflow :: Pred -> TcM ()
forgetReductionOverflow predicate =
  modifyTables $ \s -> s {tcsReductionOverflow = filter (/= predicate) (tcsReductionOverflow s)}

-- | Whether a reduction in the current declaration overflowed.
hasReductionOverflow :: TcM Bool
hasReductionOverflow = getsTables (not . null . tcsReductionOverflow)

-- | Whether the reduction of a wanted with this predicate reached the
-- depth limit.
reductionOverflowed :: Pred -> TcM Bool
reductionOverflowed predicate = getsTables ((predicate `elem`) . tcsReductionOverflow)

-- | Start a top-level solve of a class wanted, which did not reach the depth
-- limit yet.
clearDepthLimitHits :: TcM ()
clearDepthLimitHits = do
  reached <- depthLimitReached
  when reached (modifyTables (\s -> s {tcsDepthLimitHits = 0}))

-- | Count that the top-level solve reached the depth limit.
countDepthLimitHit :: TcM ()
countDepthLimitHit = modifyTables (\s -> s {tcsDepthLimitHits = tcsDepthLimitHits s + 1})

-- | Whether the last top-level solve of a class wanted reached the depth
-- limit. An instance does not reduce such a wanted when the solver leaves it
-- stuck, because the reduction would only start the same search again for
-- each part.
depthLimitReached :: TcM Bool
depthLimitReached = getsTables ((> 0) . tcsDepthLimitHits)

-- | How many times the top-level solve reached the depth limit. When the
-- number did not change, the limit stopped no part of a search.
getDepthLimitHits :: TcM Int
getDepthLimitHits = getsTables tcsDepthLimitHits

-- | Whether the top-level solve reached the depth limit so many times that
-- the solver must stop it.
--
-- One hit does not stop the solve, because another instance or given can
-- solve the wanted with fewer steps. But the depth limit alone does not
-- bound the time. With @instance (C [a], C (Maybe a)) => C a@ each step has
-- two wanteds, which are different at each step, and the solver would try
-- 2^200 of them.
depthLimitHitsUsed :: TcM Bool
depthLimitHitsUsed = getsTables ((>= depthLimitHits) . tcsDepthLimitHits)
  where
    depthLimitHits = 100

-- | Give the next declaration the full fuel of functional dependency
-- improvements, and forget a reduction overflow, the solved
-- dictionaries, the given reductions, the failed given proofs, and the
-- given rewrites of an earlier declaration.
resetFunDepFuel :: TcM ()
resetFunDepFuel = modifyTables (\s -> s {tcsFunDepFuel = funDepFuel, tcsInjectivityOrigins = IntMap.empty, tcsInjectivityUses = IntMap.empty, tcsReductionOverflow = [], tcsSolvedDicts = Map.empty, tcsGivenReductions = MonoidMap.empty, tcsGivenClosures = Map.empty, tcsGivenNormalRules = Map.empty, tcsSearchRules = Map.empty, tcsFailedGivenProofs = Set.empty, tcsGivenLists = Map.empty, tcsGivenNumbers = Map.empty, tcsGivenRewrites = Map.empty, tcsGivenSets = Map.empty, tcsGivenParts = Map.empty, tcsHeadReductions = Map.empty, tcsPlainSuperClasses = Map.empty, tcsReachesFunDep = Map.empty})

-- | The family reductions of subterms that the congruence solver found
-- before with the same given equalities. The solver proves many wanteds
-- from one set of givens, and the search for the reductions of the
-- subterms of the givens gives the same result each time.
lookupGivenReductions :: [(TcType, TcType, Coercion)] -> TcM (Map (Exact TcType) [(TcType, TcType, Coercion)])
lookupGivenReductions equalities = getsTables (MonoidMap.get equalities . tcsGivenReductions)

-- | The result of family reduction at the head of a type that has no meta
-- variables, when an earlier reduction in the current declaration found
-- it. The congruence solver reduces the same stuck family applications
-- many times, and each attempt compares the application with all the
-- equations of the family.
lookupHeadReduction :: TcType -> TcM (Maybe TcType)
lookupHeadReduction ty = getsTables (Map.lookup (Exact ty) . tcsHeadReductions)

-- | Record a result for 'lookupHeadReduction'.
recordHeadReduction :: TcType -> TcType -> TcM ()
recordHeadReduction ty reduced =
  modifyTables (\s -> s {tcsHeadReductions = Map.insert (Exact ty) reduced (tcsHeadReductions s)})

-- | Select how a family equation matches in the action.
--
-- The kind arguments of an application and those of its arguments can give
-- two kinds for one kind variable of an equation. In @App \@(Type -> Type)
-- f ('LoTA \@Type \@k t ts)@, the first gives @k1 := Type@ and the second
-- gives @k1 := k@. A GADT match can prove @k ~ Type@, but the reduction
-- has no evidence for it, and the axiom of System FC does not match. With
-- exact kinds, such an equation does not match.
withExactFamilyKinds :: Bool -> TcM a -> TcM a
withExactFamilyKinds exact action = do
  outer <- getsTables tcsExactFamilyKinds
  modifyTables (\s -> s {tcsExactFamilyKinds = exact})
  result <- action
  modifyTables (\s -> s {tcsExactFamilyKinds = outer})
  pure result

-- | Whether 'withExactFamilyKinds' asks for exact kinds.
needsExactFamilyKinds :: TcM Bool
needsExactFamilyKinds = getsTables tcsExactFamilyKinds

-- | Give the equal types of the variables that the givens rewrite, while
-- the action reduces types that already have these rewrites.
--
-- A rewrite of a type does not change the kind of a variable in it. Two
-- GADT matches give @ins :: Insert as1 bs1 x@, @i :: Index as2 y@ and @as1
-- ~ as2@. In @InsertIndex (a ': as1) (a ': bs1) x y ('InsS ins) ('IS i)@,
-- the equation has the same variable for @as1@ and @as2@. It matches only
-- when the kinds of @ins@ and @i@ have the rewrites too.
withFamilyKindRewrites :: Map Unique TcType -> TcM a -> TcM a
withFamilyKindRewrites rewrites action = do
  outer <- getsTables tcsFamilyKindRewrites
  modifyTables (\s -> s {tcsFamilyKindRewrites = rewrites})
  result <- action
  modifyTables (\s -> s {tcsFamilyKindRewrites = outer})
  pure result

-- | The rewrites that 'withFamilyKindRewrites' gives.
getFamilyKindRewrites :: TcM (Map Unique TcType)
getFamilyKindRewrites = getsTables tcsFamilyKindRewrites

-- | Record a family reduction whose kind arguments do not agree.
recordKindConflict :: TcM ()
recordKindConflict = modifyTables (\s -> s {tcsKindConflict = True})

-- | The result of the action, and whether a family reduction in it found
-- kind arguments that do not agree. A result without such a conflict does
-- not depend on 'withExactFamilyKinds'. Thus only such a result goes into
-- the tables of reductions.
--
-- Most reductions have no conflict. Then the flag stays 'False' and the
-- state needs no change.
observingKindConflict :: TcM a -> TcM (a, Bool)
observingKindConflict action = do
  outer <- getsTables tcsKindConflict
  when outer (modifyTables (\s -> s {tcsKindConflict = False}))
  result <- action
  conflict <- getsTables tcsKindConflict
  when (outer && not conflict) (modifyTables (\s -> s {tcsKindConflict = True}))
  pure (result, conflict)

-- | Whether the superclasses of the class are all plain, when an earlier
-- solve in the current declaration found it. The congruence solver asks
-- this for each class given, each time it collects the given equalities.
-- The answer depends only on the class. The table is for one declaration
-- only, because a class of the module group can come into scope during
-- the check of the group.
lookupPlainSuperClasses :: TyCon -> TcM (Maybe Bool)
lookupPlainSuperClasses tyCon = getsTables (Map.lookup tyCon . tcsPlainSuperClasses)

-- | Record a result for 'lookupPlainSuperClasses'.
recordPlainSuperClasses :: TyCon -> Bool -> TcM ()
recordPlainSuperClasses tyCon plain =
  modifyTables (\s -> s {tcsPlainSuperClasses = Map.insert tyCon plain (tcsPlainSuperClasses s)})

-- | Whether the class or one of its superclasses can have a functional
-- dependency, when an earlier solve in the current declaration found it.
-- The answer depends only on the class, and the table is for one
-- declaration for the reason in 'lookupPlainSuperClasses'.
lookupReachesFunDep :: TyCon -> TcM (Maybe Bool)
lookupReachesFunDep tyCon = getsTables (Map.lookup tyCon . tcsReachesFunDep)

-- | Record a result for 'lookupReachesFunDep'.
recordReachesFunDep :: TyCon -> Bool -> TcM ()
recordReachesFunDep tyCon reaches =
  modifyTables (\s -> s {tcsReachesFunDep = Map.insert tyCon reaches (tcsReachesFunDep s)})

-- | Whether a type has at least 'largeTypeSize' nodes. Only such a type
-- goes into the tables of settled types. A walk of a smaller type costs
-- less than a lookup in a table.
--
-- A large type is often a part of many types. The representation of a
-- derived 'Generic' instance of a sum with 400 constructors has some
-- thousand nodes, and each part of @from@ and @to@ has it in its type.
-- Without the tables, each zonk and each finalization of such a part walks
-- the representation again, and the check of the instance is quadratic in
-- the number of constructors.
isLargeType :: TcType -> Bool
isLargeType ty = go largeTypeSize ty <= 0
  where
    -- The number of nodes that are left after the walk of a type. The walk
    -- stops at zero, and it allocates nothing.
    go :: Int -> TcType -> Int
    go budget current
      | budget <= 0 = budget
      | otherwise =
          case current of
            TcTyConApp _ kindArguments arguments -> goList (goList (budget - 1) kindArguments) arguments
            TcFunTy argument result -> go (go (budget - 1) argument) result
            TcAppTy function argument -> go (go (budget - 1) function) argument
            TcForAllTy _ body -> go (budget - 1) body
            TcQualTy _ body -> go (budget - 1) body
            _ -> budget - 1
    goList :: Int -> [TcType] -> Int
    goList budget types =
      case types of
        [] -> budget
        first : rest
          | budget <= 0 -> budget
          | otherwise -> goList (go budget first) rest

largeTypeSize :: Int
largeTypeSize = 64

-- | The object of the type that 'recordSettledType' recorded, if it
-- recorded the type. A caller gives back this object and not its own
-- copy. Thus the types that the checker builds later share the object,
-- and the next lookup compares two pointers and not two large types.
lookupSettledType :: TcState -> TcType -> Maybe TcType
lookupSettledType state ty = Map.lookup (Exact ty) (tcsSettledTypes (tcsTables state))

-- | Record a large type with no meta variable that a zonk gives back as
-- it is.
recordSettledType :: TcType -> TcM ()
recordSettledType ty =
  modifyTables (\s -> s {tcsSettledTypes = Map.insert (Exact ty) ty (tcsSettledTypes s)})

-- | The result that 'recordKindArgumentsRecord' recorded for the type.
lookupKindArgumentsRecord :: TcType -> TcM (Maybe TcType)
lookupKindArgumentsRecord ty = getsTables (Map.lookup (Exact ty) . tcsKindArgumentsRecords)

-- | Record the result of 'Aihc.Tc.Finalize.recordKindArguments' with no
-- expected kind for a large type with no meta variable.
recordKindArgumentsRecord :: TcType -> TcType -> TcM ()
recordKindArgumentsRecord ty result =
  modifyTables (\s -> s {tcsKindArgumentsRecords = Map.insert (Exact ty) result (tcsKindArgumentsRecords s)})

-- | The congruence closure of the given equalities alone: the closed graph,
-- its components, and the tables that add the subterms of a wanted to it.
data GivenClosure = GivenClosure
  { givenClosureGraph :: !ProofGraph,
    givenClosureComponents :: !Components,
    -- | The types that the closure compared.
    givenClosureVertices :: ![TcType],
    -- | The vertices by the constructor and the roots of their parts. Only
    -- vertices with an equal key can be congruent.
    givenClosureKeys :: VertexKeys
  }
  deriving (Show)

-- | Whether a closure has the family reductions of the subterms.
data ClosureReductions = WithoutReductions | WithReductions
  deriving (Eq, Ord, Show)

-- | The congruence closure of the given equalities that the congruence
-- solver made before in the current declaration. The solver proves many
-- wanteds from one set of givens. The closure of the givens alone is the
-- same for each wanted, and the closure for a wanted can start from it.
lookupGivenClosure :: ClosureReductions -> [(TcType, TcType, Coercion)] -> TcM (Maybe GivenClosure)
lookupGivenClosure reductions equalities = getsTables (Map.lookup (reductions, equalities) . tcsGivenClosures)

-- | Record the closure of the given equalities for 'lookupGivenClosure'.
recordGivenClosure :: ClosureReductions -> [(TcType, TcType, Coercion)] -> GivenClosure -> TcM ()
recordGivenClosure reductions equalities closure =
  modifyTables (\s -> s {tcsGivenClosures = Map.insert (reductions, equalities) closure (tcsGivenClosures s)})

-- | The rules that rewrite a type to its normal form for the given
-- equalities. The outer 'Nothing' is for equalities that the solver did not
-- see before in the current declaration. The inner 'Nothing' is for
-- equalities without such rules. Each class wanted needs the rules.
lookupGivenNormalRules :: [(TcType, TcType, Coercion)] -> TcM (Maybe (Maybe [(TcType, TcType, Coercion)]))
lookupGivenNormalRules equalities = getsTables (Map.lookup equalities . tcsGivenNormalRules)

-- | Record the rules for 'lookupGivenNormalRules'.
recordGivenNormalRules :: [(TcType, TcType, Coercion)] -> Maybe [(TcType, TcType, Coercion)] -> TcM ()
recordGivenNormalRules equalities rules =
  modifyTables (\s -> s {tcsGivenNormalRules = Map.insert equalities rules (tcsGivenNormalRules s)})

-- | For each rewrite rule of a list, whether the search for family
-- reductions uses the rule. The key has the two sides of each rule. The
-- selection rewrites and reduces the right side of each rule with all the
-- other rules. It depends only on the rules, and the solver proves many
-- wanteds with one set of rules. In @generic-data-surgery@, the selection
-- made the check of one function take 40 seconds.
lookupSearchRules :: [TcType] -> TcM (Maybe [Bool])
lookupSearchRules sides = getsTables (Map.lookup (Exact sides) . tcsSearchRules)

-- | Record a selection for 'lookupSearchRules'.
recordSearchRules :: [TcType] -> [Bool] -> TcM ()
recordSearchRules sides selected =
  modifyTables (\s -> s {tcsSearchRules = Map.insert (Exact sides) selected (tcsSearchRules s)})

-- | Record the family reductions of subterms for 'lookupGivenReductions'.
recordGivenReductions :: [(TcType, TcType, Coercion)] -> Map (Exact TcType) [(TcType, TcType, Coercion)] -> TcM ()
recordGivenReductions equalities reductions =
  modifyTables (\s -> s {tcsGivenReductions = MonoidMap.adjust (Map.union reductions) equalities (tcsGivenReductions s)})

-- | The evidence of a class wanted that the solver solved before with the
-- same givens, as in the solved-dictionary cache of GHC. The cache is part
-- of the state. Thus, a failed candidate that restores the state also
-- removes the entries that it added.
lookupSolvedDict :: [Pred] -> Pred -> TcM (Maybe EvTerm)
lookupSolvedDict givens predicate = getsTables (Map.lookup (Exact givens, Exact predicate) . tcsSolvedDicts)

-- | Whether the solver did not solve a class wanted with the same givens
-- before, in the current top-level solve.
isFailedDict :: [Pred] -> Pred -> TcM Bool
isFailedDict givens predicate = getsTables (Set.member (Exact givens, Exact predicate) . tcsFailedDicts)

-- | Record a failed class wanted for 'isFailedDict'.
recordFailedDict :: [Pred] -> Pred -> TcM ()
recordFailedDict givens predicate =
  modifyTables (\s -> s {tcsFailedDicts = Set.insert (Exact givens, Exact predicate) (tcsFailedDicts s)})

-- | Whether the congruence solver did not prove the same equality from the
-- same given equalities before, in the current declaration. The key has
-- the zonked types. A meta variable in the key is thus still open, and the
-- proof attempt gives the same result again. The key starts with the two
-- sides of the wanted, because most keys have the same givens.
--
-- The solver tries a wanted again in each round, and a failed attempt is
-- costly: in @matrixMatrix@ of @lapack@, each one adds the family
-- reductions of hundreds of types.
isFailedGivenProof :: [TcType] -> TcM Bool
isFailedGivenProof key = getsTables (Set.member (Exact key) . tcsFailedGivenProofs)

-- | Record a failed proof for 'isFailedGivenProof'.
recordFailedGivenProof :: [TcType] -> TcM ()
recordFailedGivenProof key =
  modifyTables (\s -> s {tcsFailedGivenProofs = Set.insert (Exact key) (tcsFailedGivenProofs s)})

-- | The rewrites that an earlier call found for the same givens in the
-- current declaration. The solver tries each wanted with the givens of
-- its scope, and the rewrites of the givens are the same for each wanted.
-- In @matrixMatrix@ of @lapack@, the solver made the rewrites of the same
-- 84 given equalities more than 2000 times. The givens of a key have no
-- meta variables, thus a later solution cannot change the rewrites.
lookupGivenRewrites :: IntSet -> TcM (Maybe [(TcType, TcType)])
lookupGivenRewrites givens = getsTables (Map.lookup givens . tcsGivenRewrites)

-- | Record a result for 'lookupGivenRewrites'.
recordGivenRewrites :: IntSet -> [(TcType, TcType)] -> TcM ()
recordGivenRewrites givens rewrites =
  modifyTables (\s -> s {tcsGivenRewrites = Map.insert givens rewrites (tcsGivenRewrites s)})

-- | The set of some givens, as the numbers of the givens in the current
-- declaration. Two equal givens have one number.
--
-- The solver gets the givens of one scope in different orders, and it gets
-- some givens two times. The givens of a branch come before the givens of
-- the scope, after them, or in both places. In @matrixMatrix@ of @lapack@,
-- 462 lists of givens have only 131 sets. The facts that the givens imply
-- depend only on the set.
numberGivens :: [Pred] -> TcM IntSet
numberGivens givens = do
  known <- getsTables (Map.lookup (Exact givens) . tcsGivenLists)
  case known of
    Just set -> pure set
    Nothing -> do
      numbers <- getsTables tcsGivenNumbers
      let (numbers', found) = List.mapAccumL number numbers givens
          set = IntSet.fromList found
      modifyTables (\s -> s {tcsGivenNumbers = numbers', tcsGivenLists = Map.insert (Exact givens) set (tcsGivenLists s)})
      pure set
  where
    number numbers given =
      case Map.lookup (Exact given) numbers of
        Just found -> (numbers, found)
        Nothing -> let next = Map.size numbers in (Map.insert (Exact given) next numbers, next)

-- | The equalities that a set of givens implies, and the search that found
-- them.
data GivenSet = GivenSet
  { givenSetEqualities :: ![(TcType, TcType, Coercion)],
    -- | The state that a larger set continues from. 'Nothing' when a larger
    -- set must not use this search.
    givenSetSearch :: !(Maybe GivenSearch)
  }
  deriving (Show)

-- | The state of the search for the equalities that the givens imply only
-- after a rewrite. See 'Aihc.Tc.Solve.Congruence.collectGivenEqualities'.
data GivenSearch = GivenSearch
  { -- | The two sides of each rewrite rule of the search.
    searchedRules :: !(Set (KindedShape, KindedShape)),
    -- | The equalities from the stuck constraints.
    searchedConstraints :: ![(TcType, TcType, Coercion)],
    -- | The equalities from the stuck sides of the rules.
    searchedSides :: ![(TcType, TcType, Coercion)],
    -- | The reductions of each constraint, and the largest fuel of its
    -- expansions. Reductions with a fresh kind are 'Nothing', because each
    -- use of them needs its own kind.
    searchedReductions :: !(Map KindedShape (Int, Maybe [(TcType, TcType, Coercion)])),
    -- | The constraints that are still stuck, with the fuel of their
    -- expansions. A new rule can let them reduce.
    searchedOpen :: ![(TcType, EvTerm, Int)],
    -- | The sides of the rules that are not stuck any more. The flag tells
    -- whether the side is the left one.
    searchedSettled :: !(Set (KindedShape, KindedShape, Bool))
  }
  deriving (Show)

-- | The equalities that a set of givens with no meta variable gave before
-- in the current declaration. The solver proves many wanteds from one set
-- of givens, and the equalities of the set are the same each time.
--
-- No type or kind in the givens, the equalities, or their proofs has a
-- meta variable.
-- Thus a later solution cannot change an entry.
lookupGivenSet :: IntSet -> TcM (Maybe GivenSet)
lookupGivenSet givens = getsTables (Map.lookup givens . tcsGivenSets)

-- | The search of the largest set of givens in the table that is a subset of
-- these givens. A nested scope has the givens of the enclosing scope, thus
-- this is mostly the search of the enclosing scope.
lookupLargestGivenSubset :: IntSet -> TcM (Maybe GivenSearch)
lookupLargestGivenSubset givens = getsTables (fmap snd . Map.foldlWithKey' larger Nothing . tcsGivenSets)
  where
    larger best set entry
      | Just search <- givenSetSearch entry,
        let size = IntSet.size set,
        maybe True ((< size) . fst) best,
        IntSet.isSubsetOf set givens =
          Just (size, search)
      | otherwise = best

-- | Record a result for 'lookupGivenSet'.
recordGivenSet :: IntSet -> GivenSet -> TcM ()
recordGivenSet givens set =
  modifyTables (\s -> s {tcsGivenSets = Map.insert givens set (tcsGivenSets s)})

-- | The equalities and the stuck constraints that one given with no meta
-- variable gave before in the current declaration. The result does not
-- depend on the other givens, and it has no fresh kind.
lookupGivenParts :: Pred -> TcM (Maybe ([(TcType, TcType, Coercion)], [(TcType, EvTerm)]))
lookupGivenParts given = getsTables (Map.lookup (Exact given) . tcsGivenParts)

-- | Record a result for 'lookupGivenParts'.
recordGivenParts :: Pred -> ([(TcType, TcType, Coercion)], [(TcType, EvTerm)]) -> TcM ()
recordGivenParts given parts =
  modifyTables (\s -> s {tcsGivenParts = Map.insert (Exact given) parts (tcsGivenParts s)})

-- | Forget all failed class wanteds.
clearFailedDicts :: TcM ()
clearFailedDicts = do
  failed <- getsTables tcsFailedDicts
  unless (Set.null failed) (modifyTables (\s -> s {tcsFailedDicts = Set.empty}))

-- | The predicate of the binding for a class wanted in the open group of
-- recursive dictionaries. A cycle of instances can need one wanted at many
-- places. Each place names the one binding, so that the dictionary is not
-- built again at each place. The group is part of the state. Thus, a failed
-- candidate that restores the state also removes the bindings that it added.
lookupRecursiveGroup :: [Pred] -> Pred -> TcM (Maybe Pred)
lookupRecursiveGroup givens predicate =
  getsTables (\s -> (\(binding, _, _) -> binding) <$> (Map.lookup (Exact givens, Exact predicate) =<< tcsRecursiveGroup s))

-- | The open group of recursive dictionaries.
getRecursiveGroup :: TcM (Maybe (Map (Exact [Pred], Exact Pred) (Pred, TcType, EvTerm)))
getRecursiveGroup = getsTables tcsRecursiveGroup

-- | Replace the open group of recursive dictionaries.
setRecursiveGroup :: Maybe (Map (Exact [Pred], Exact Pred) (Pred, TcType, EvTerm)) -> TcM ()
setRecursiveGroup group = modifyTables (\s -> s {tcsRecursiveGroup = group})

-- | Add a binding to the open group of recursive dictionaries.
addRecursiveGroupBinding :: [Pred] -> Pred -> (Pred, TcType, EvTerm) -> TcM ()
addRecursiveGroupBinding givens predicate binding =
  modifyTables (\s -> s {tcsRecursiveGroup = Map.insert (Exact givens, Exact predicate) binding <$> tcsRecursiveGroup s})

-- | Record the evidence of a solved class wanted for 'lookupSolvedDict'.
recordSolvedDict :: [Pred] -> Pred -> EvTerm -> TcM ()
recordSolvedDict givens predicate evidence =
  modifyTables (\s -> s {tcsSolvedDicts = Map.insert (Exact givens, Exact predicate) evidence (tcsSolvedDicts s)})

-- | Look up the current solution for a meta-variable.
readMetaTv :: Unique -> TcM (Maybe TcType)
readMetaTv (Unique key) = getsTcState $ \s ->
  IntMap.lookup key (tcsMetaSolutions s)

readMetaTvKind :: Unique -> TcM TcType
readMetaTvKind (Unique key) = do
  kinds <- getKinds
  getsTcState $ IntMap.findWithDefault (typeKind kinds) key . tcsMetaKinds

-- | Give a new meta-variable the level of the current scope.
recordMetaLevel :: Unique -> TcM ()
recordMetaLevel (Unique key) = do
  TcLevel level <- getTcLevel
  modifyTcState $ \state ->
    state
      { tcsMetaLevels = IntMap.insert key level (tcsMetaLevels state)
      }

-- | Move open meta-variables of an enclosing scope to the current scope.
-- A partial signature needs this. The header phase checks the signature
-- before the binding group of its binder exists, but its wildcards belong
-- to that group, as in GHC.
adoptMetaLevels :: [Unique] -> TcM ()
adoptMetaLevels metas = do
  TcLevel level <- getTcLevel
  modifyTcState $ \state ->
    let adopted = [key | Unique key <- metas, IntMap.notMember key (tcsMetaSolutions state), IntMap.findWithDefault 0 key (tcsMetaLevels state) < level]
     in state
          { tcsMetaLevels = foldr (\key -> IntMap.insert key level) (tcsMetaLevels state) adopted
          }

-- | Move the open meta-variables of some types, and the meta-variables of
-- their kinds, to the given level if their level is larger.
--
-- 'writeMetaTv' does this for a type that a meta-variable carries out of
-- its scope. A type that leaves its scope in a different way needs this
-- action. Otherwise a later scope of the same level takes the
-- meta-variables of the type for its own, and quantifies them.
promoteTypes :: TcLevel -> [TcType] -> TcM ()
promoteTypes (TcLevel level) types =
  modifyTcState $ \state ->
    -- No meta-variable gets a solution here, so no skolem escape is
    -- recorded.
    let promote ty levels = fst (promoteLevels 0 level state ty (levels, IntMap.empty))
     in state {tcsMetaLevels = foldr promote (tcsMetaLevels state) types}

getTcLevel :: TcM TcLevel
getTcLevel = asks tcEnvLevel

-- | Run an action in a new scope one level below the current one. A
-- meta-variable of the new scope keeps its level when the scope ends. The
-- implication of the scope holds its constraints, and the solver solves
-- them at this level (see 'Aihc.Tc.Solve.solveImplication').
pushTcLevel :: TcM a -> TcM a
pushTcLevel action = do
  TcLevel outer <- getTcLevel
  local (\env -> env {tcEnvLevel = TcLevel (outer + 1)}) action

-- | The level of a meta-variable. A meta-variable with no recorded level
-- has level 0.
readMetaTvLevel :: Unique -> TcM TcLevel
readMetaTvLevel (Unique key) = getsTcState $ TcLevel . IntMap.findWithDefault 0 key . tcsMetaLevels

-- | Whether a meta-variable belongs to a scope that encloses the current
-- one.
isOuterMeta :: Unique -> TcM Bool
isOuterMeta unique = (<) <$> readMetaTvLevel unique <*> getTcLevel

-- | Do an action, and say whether it made progress. The action made
-- progress when it gave a solution to a meta variable that was there
-- before the action.
--
-- The solver does a step again after progress. A meta variable that the
-- action made is in no constraint from before the action. Thus its
-- solution is not progress: the same step makes the same variable and
-- the same solution again, without end. A failed search for a dictionary
-- can leave such solutions for its new kind variables.
--
-- The state holds the lowest key of the new solutions. The size of the
-- table of solutions is a walk of all solutions of the module, and that
-- is too slow. An enclosing measurement sees the solutions of this one.
withMetaProgress :: TcM a -> TcM (a, Bool)
withMetaProgress action = do
  boundary <- getsTcState tcsNextUnique
  outer <- getsTcState tcsLowestSolvedMeta
  modifyTcState $ \state -> state {tcsLowestSolvedMeta = maxBound}
  result <- action
  lowest <- getsTcState tcsLowestSolvedMeta
  modifyTcState $ \state -> state {tcsLowestSolvedMeta = min outer lowest}
  pure (result, lowest < boundary)

-- | Forget the recorded escapes of skolems, after a report of them.
forgetSkolemEscapes :: [TyVarId] -> TcM ()
forgetSkolemEscapes variables =
  modifyTcState $ \state ->
    state {tcsEscapedSkolems = foldr (IntMap.delete . (\(Unique key) -> key) . tvUnique) (tcsEscapedSkolems state) variables}

-- | Whether the solver must not give a meta variable a solution now. As in
-- GHC, a meta variable is untouchable in an implication when its level is
-- lower than the level of that implication, and that implication or an
-- implication between them has a given equality. The given equality can
-- prove a wanted that mentions the meta variable, so another branch or the
-- enclosing scope must fix it.
isUntouchableMeta :: Unique -> TcM Bool
isUntouchableMeta unique = do
  breaker <- isJust . lookup unique <$> getCycleBreakers
  noUntouchables <- asks tcEnvNoUntouchables
  if breaker || noUntouchables
    then pure breaker
    else (<) <$> readMetaTvLevel unique <*> asks tcEnvGivenEqLevel

-- | Whether a scope between the meta variable and the current scope binds
-- skolems. The meta variable is outside such a scope, thus its solution
-- must not mention these skolems.
isOutsideSkolemScope :: Unique -> TcM Bool
isOutsideSkolemScope unique = do
  TcLevel level <- readMetaTvLevel unique
  TcLevel current <- getTcLevel
  if level >= current
    then pure False
    else getsTcState (any (\skolemLevel -> skolemLevel > level && skolemLevel <= current) . tcsSkolemLevels)

-- | The cycle breaker for a type family application of a given equality.
--
-- The given @F a ~ [G (F a)]@ rewrites @F a@ to a type that contains it. As
-- in GHC, a fresh opaque variable @c@ stands for @G (F a)@ in the result, so
-- that the rewrite ends. Here @c@ is a meta variable that no unification can
-- solve. An instance head that needs the form of @c@ so does not match,
-- but it could match later, so no other instance is selected. The same
-- application gives the same variable for the full solve.
cycleBreaker :: TcType -> TcM TcType -> TcM TcType
cycleBreaker application kind = do
  known <- List.find (sameType application . snd) <$> getCycleBreakers
  case known of
    Just (unique, _) -> pure (TcMetaTv unique)
    Nothing -> do
      variable <- freshMetaTvOfKind =<< kind
      case variable of
        TcMetaTv unique -> modifyTcState $ \state -> state {tcsCycleBreakers = (unique, application) : tcsCycleBreakers state}
        _ -> pure ()
      pure variable

getCycleBreakers :: TcM [(Unique, TcType)]
getCycleBreakers = getsTcState tcsCycleBreakers

-- | Run one solve. At its end, each cycle breaker gets the application that
-- it stands for as its solution, so no type or evidence keeps a breaker. A
-- solve inside another one leaves this to the outer solve.
withCycleBreakers :: TcM a -> TcM a
withCycleBreakers action = do
  outer <- getCycleBreakers
  result <- action
  breakers <- getCycleBreakers
  when (null outer && not (null breakers)) $ do
    modifyTcState $ \state -> state {tcsCycleBreakers = []}
    -- The rules can contain the breakers.
    modifyTables $ \tables -> tables {tcsGivenNormalRules = Map.empty}
    mapM_ (uncurry writeMetaTv) (reverse breakers)
  pure result

-- | The level of a skolem. A skolem with no recorded level has level 0.
readSkolemLevel :: TyVarId -> TcM Int
readSkolemLevel variable =
  let Unique key = tvUnique variable
   in getsTcState (IntMap.findWithDefault 0 key . tcsSkolemLevels)

-- | Record the variables of an instance head, or the existential variables
-- of a constructor pattern. As in GHC, no wanted waits for the type of such
-- a variable. With the instances @O t@ (overlappable) and @O Char@, the
-- wanted @O a@ takes the first one if @a@ is such a variable. If @a@ is a
-- variable of a signature, the wanted waits for a given such as @a ~ Char@.
recordMatchSkolems :: [TyVarId] -> TcM ()
recordMatchSkolems variables =
  unless (null variables) $
    modifyTcState $ \state ->
      state {tcsMatchSkolems = foldr (\variable -> let Unique key = tvUnique variable in IntSet.insert key) (tcsMatchSkolems state) variables}

-- | Whether 'recordMatchSkolems' recorded the variable.
isMatchSkolem :: Unique -> TcM Bool
isMatchSkolem (Unique key) = getsTcState (IntSet.member key . tcsMatchSkolems)

-- | Make each meta variable touchable, for the equality defaulting at the
-- top level (see 'Aihc.Tc.Solve.solveWithImpls').
withoutUntouchables :: TcM a -> TcM a
withoutUntouchables = local (\env -> env {tcEnvNoUntouchables = True})

-- | Solve inside an implication of the given level. When the implication
-- has a given equality, the meta variables of the lower levels become
-- untouchable.
inImplication :: TcLevel -> Bool -> TcM a -> TcM a
inImplication level givesEquality =
  local
    ( \env ->
        env
          { tcEnvLevel = level,
            tcEnvGivenEqLevel = if givesEquality then level else tcEnvGivenEqLevel env
          }
    )

-- | Check the body of a branch with a given equality. The meta variables
-- of the lower levels are untouchable in the body (see
-- 'isUntouchableMeta').
withGivenEqualityScope :: TcM a -> TcM a
withGivenEqualityScope = local (\env -> env {tcEnvGivenEqLevel = tcEnvLevel env})

-- | The names of a scope: its term binders and its type variables. It does
-- not have the givens or the level of the scope.
data LexicalScope = LexicalScope
  { lexicalTerms :: !(Map Entity TcBinder),
    lexicalRecBinders :: !(Set.Set Entity),
    lexicalTyVars :: !(Map Text (TyVarId, TcType)),
    lexicalTyVarTypes :: !(Map Unique TcType)
  }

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

trackKindMeta :: Unique -> TcM ()
trackKindMeta (Unique key) =
  modifyTcState $ \state ->
    state {tcsTrackedKindMetas = IntSet.insert key (tcsTrackedKindMetas state)}

isTrackedKindMeta :: Unique -> TcM Bool
isTrackedKindMeta (Unique key) =
  getsTcState $ IntSet.member key . tcsTrackedKindMetas

-- | Bind an evidence variable to an evidence term.
bindEvidence :: EvVar -> EvTerm -> TcM ()
bindEvidence (EvVar (Unique key)) ev = modifyTcState $ \s ->
  s {tcsEvBinds = IntMap.insert key ev (tcsEvBinds s)}

-- | Look up an evidence binding.
lookupEvidence :: EvVar -> TcM (Maybe EvTerm)
lookupEvidence (EvVar (Unique key)) = getsTcState $ \s ->
  IntMap.lookup key (tcsEvBinds s)

lookupResolvedTerm :: Text -> Entity -> TcM (Maybe TcBinder)
lookupResolvedTerm displayName resolved =
  resolvedNameTermKey displayName resolved >>= lookupTermKey

lookupTermKey :: Entity -> TcM (Maybe TcBinder)
lookupTermKey key =
  case key of
    EntityLocal _ ->
      asks $ \env -> Map.lookup key (tcEnvTerms env)
    EntityGlobal {} ->
      getsDeclarations $ \s ->
        case Map.lookup key (tcsGlobalTerms s) of
          Just binder -> Just binder
          Nothing -> (`TcIdBinder` Closed) <$> factEnvTerm key (tcsFacts s)
    EntitySyntax -> pure Nothing

-- | The packages whose module of the given name defines a term of the
-- given name, in the current group and in the facts.
lookupTermPackages :: Text -> Text -> TcM [PackageId]
lookupTermPackages moduleName' name =
  getsDeclarations $ \s ->
    [ package
    | EntityGlobal (GlobalName _ package termModule _) <- termKeysNamed name (tcsGlobalTerms s),
      termModule == moduleName'
    ]
      <> factEnvTermPackages moduleName' name (tcsFacts s)

resolvedTermKey :: Name -> TcM Entity
resolvedTermKey name =
  resolvedTargetTermKey (nameText name) =<< resolvedTermTarget name

resolvedTargetTermKey :: Text -> Entity -> TcM Entity
resolvedTargetTermKey = resolvedNameTermKey

resolvedUnqualifiedTermKey :: UnqualifiedName -> TcM Entity
resolvedUnqualifiedTermKey name =
  case termResolution name of
    Just resolution ->
      resolvedNameTermKey (unqualifiedNameText name) (resolutionTarget resolution)
    Nothing ->
      abortTc ("missing resolver annotation for binder " <> show (unqualifiedNameText name))

resolvedNameTermKey :: Text -> Entity -> TcM Entity
resolvedNameTermKey displayName resolved =
  case resolved of
    EntityLocal {} -> pure resolved
    EntityGlobal {} -> pure resolved
    EntitySyntax ->
      abortTc ("built-in syntax has no term key: " <> show displayName)

-- | Use the resolver's scope facts without another name resolution pass.
withVisibleTerms :: [Entity] -> TcM a -> TcM a
withVisibleTerms terms = local (\env -> env {tcEnvVisibleTerms = Set.fromList terms})

isTermVisible :: Entity -> TcM Bool
isTermVisible key = asks (Set.member key . tcEnvVisibleTerms)

-- | Extend the term environment with a new binding for the duration
-- of the given computation.
extendTermEnv :: Entity -> TcBinder -> TcM a -> TcM a
extendTermEnv key binder action = do
  promoteBinder binder
  terms <- asks tcEnvTerms
  recBinders <- asks tcEnvRecBinders
  terms' <-
    if Set.member key recBinders
      then pure (Map.insert key binder terms)
      else insertNewMap "local term environment" key binder terms
  local (\env -> env {tcEnvTerms = terms', tcEnvRecBinders = Set.delete key recBinders}) action

-- | Bind the variables of a recursive @do@ group to their knot types. A
-- statement of the group can then bind each variable again.
withRecBinders :: [(Entity, TcType)] -> TcM a -> TcM a
withRecBinders binders action = do
  mapM_ (promoteBinder . TcMonoIdBinder . snd) binders
  terms <- asks tcEnvTerms
  terms' <- foldM (\acc (key, ty) -> insertNewMap "local term environment" key (TcMonoIdBinder ty) acc) terms binders
  local
    ( \env ->
        env
          { tcEnvTerms = terms',
            tcEnvRecBinders = Set.union (Set.fromList (map fst binders)) (tcEnvRecBinders env)
          }
    )
    action

-- | Record the occurrence annotation of a generalized group variable at
-- the knot of its recursive @do@ group.
recordRecKnotOccurrence :: Entity -> TcAnnotation -> TcM ()
recordRecKnotOccurrence key annotation =
  modifyDeclarations (\s -> s {tcsRecKnotOccurrences = Map.insert key annotation (tcsRecKnotOccurrences s)})

-- | Take the knot occurrence annotations of the given group variables.
takeRecKnotOccurrences :: [Entity] -> TcM [(Entity, TcAnnotation)]
takeRecKnotOccurrences keys = do
  occurrences <- getsDeclarations tcsRecKnotOccurrences
  modifyDeclarations (\s -> s {tcsRecKnotOccurrences = foldr Map.delete (tcsRecKnotOccurrences s) keys})
  pure [(key, annotation) | key <- keys, Just annotation <- [Map.lookup key occurrences]]

rebindTermEnv :: Entity -> TcBinder -> TcM a -> TcM a
rebindTermEnv key binder action = do
  promoteBinder binder
  local (\env -> env {tcEnvTerms = Map.insert key binder (tcEnvTerms env)}) action

-- | Move the open meta-variables of a monomorphic binder type to the level
-- of the current scope, which is the scope of the binder. The type can come
-- from an expression with deeper scopes. In @case \_ -> \_ -> mempty of v
-- -> let g _ = v () () in g ()@, the type of @mempty@ belongs to the
-- second lambda. Without this step, @g@ would quantify it, although the
-- type of @v@ mentions it.
promoteBinder :: TcBinder -> TcM ()
promoteBinder binder =
  case binder of
    TcMonoIdBinder ty -> do
      level <- getTcLevel
      promoteTypes level [ty]
    TcIdBinder {} -> pure ()

extendResolvedTermEnv :: UnqualifiedName -> TcBinder -> TcM a -> TcM a
extendResolvedTermEnv name binder action = do
  key <- resolvedLocalTermKey name
  extendTermEnv key binder action

-- | Permanently extend the global term environment (for top-level
-- declarations like data constructors and top-level bindings).
extendTermKeyEnvPermanent :: Entity -> TcBinder -> TcM ()
extendTermKeyEnvPermanent key binder = do
  terms <- getsDeclarations tcsGlobalTerms
  terms' <- insertNewMap "global term environment" key binder terms
  modifyDeclarations $ \state -> state {tcsGlobalTerms = terms'}

-- | Replace a permanent global term entry. A synthesized binding registers
-- a provisional type before its check and the checked type after it.
replaceTermKeyEnvPermanent :: Entity -> TcBinder -> TcM ()
replaceTermKeyEnvPermanent key binder = do
  modifyDeclarations $ \state -> state {tcsGlobalTerms = Map.insert key binder (tcsGlobalTerms state)}

-- | Replace the temporary monomorphic entries for one inferred top-level
-- binding. No other permanent term entry can use this operation.
finalizeInferredTermEnvPermanent :: Entity -> TcType -> TypeScheme -> TcM ()
finalizeInferredTermEnvPermanent key placeholderTy scheme = do
  terms <- getsDeclarations tcsGlobalTerms
  terms' <- finalizePlaceholder terms key
  modifyDeclarations $ \state -> state {tcsGlobalTerms = terms'}
  where
    finalizedBinder = TcIdBinder scheme Closed
    finalizePlaceholder entries placeholderKey =
      case Map.lookup placeholderKey entries of
        Just (TcMonoIdBinder existingTy)
          | existingTy == placeholderTy ->
              pure (Map.insert placeholderKey finalizedBinder entries)
        Just _ ->
          abortTc ("global term key is not the expected inferred placeholder: " <> show placeholderKey)
        Nothing ->
          abortTc ("missing inferred term placeholder key: " <> show placeholderKey)

extendTyConTermEnvPermanent :: TyCon -> Text -> TcBinder -> TcM ()
extendTyConTermEnvPermanent tyCon name =
  extendTermKeyEnvPermanent (tyConMemberTermKey tyCon name)

-- | Add a source binder under its resolver identity.
extendResolvedTermEnvPermanent :: UnqualifiedName -> TcBinder -> TcM ()
extendResolvedTermEnvPermanent name binder = do
  key <- resolvedUnqualifiedTermKey name
  extendTermKeyEnvPermanent key binder

resolvedTermTarget :: Name -> TcM Entity
resolvedTermTarget name =
  case termResolved name of
    Just resolution -> pure (resolutionTarget resolution)
    Nothing ->
      abortTc ("missing resolver annotation for term occurrence " <> show (nameText name))

resolvedLocalTermKey :: UnqualifiedName -> TcM Entity
resolvedLocalTermKey name =
  case termResolution name of
    Just resolution ->
      case resolutionTarget resolution of
        localKey@EntityLocal {} -> pure localKey
        target ->
          abortTc ("expected local resolver annotation for binder " <> show (unqualifiedNameText name) <> ", got " <> show target)
    Nothing ->
      abortTc ("missing resolver annotation for binder " <> show (unqualifiedNameText name))

-- | The term resolution of a binder.
termResolution :: UnqualifiedName -> Maybe Resolved
termResolution = binderResolutionIn (== ResolutionNamespaceTerm)

-- | The resolution of a binder, when its namespace is a wanted one.
binderResolutionIn :: (ResolutionNamespace -> Bool) -> UnqualifiedName -> Maybe Resolved
binderResolutionIn wanted name =
  case binderResolved name of
    Just resolution | wanted (resolutionNamespace resolution) -> Just resolution
    _ -> Nothing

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

insertNewMap :: (Ord key, Show key) => String -> key -> value -> Map key value -> TcM (Map key value)
insertNewMap label key value entries =
  case Map.insertLookupWithKey (\_ _ existing -> existing) key value entries of
    (Nothing, entries') -> pure entries'
    (Just _, _) -> abortTc ("duplicate " <> label <> " key: " <> show key)

replaceMapEntry :: (Ord key, Show key) => String -> key -> value -> Map key value -> TcM (Map key value)
replaceMapEntry label key value entries
  | Map.member key entries = pure (Map.insert key value entries)
  | otherwise = abortTc ("missing " <> label <> " key for replacement: " <> show key)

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

-- | Record a kind meta-variable whose defaulting is put off until the
-- component is checked.
deferKindMeta :: Unique -> TcM ()
deferKindMeta (Unique key) =
  modifyDeclarations $ \state ->
    state {tcsDeferredKindMetas = IntSet.insert key (tcsDeferredKindMetas state)}

-- | Take the kind meta-variables whose defaulting was put off.
takeDeferredKindMetas :: TcM [Unique]
takeDeferredKindMetas = do
  deferred <- getsDeclarations tcsDeferredKindMetas
  modifyDeclarations (\state -> state {tcsDeferredKindMetas = IntSet.empty})
  pure (map Unique (IntSet.toList deferred))

-- | Record constraints that the module solves after all of its bindings.
deferTopLevelCts :: [Ct] -> TcM ()
deferTopLevelCts cts =
  modifyDeclarations $ \state ->
    state {tcsTopLevelDeferredCts = tcsTopLevelDeferredCts state <> cts}

-- | The constraints that wait for the end of the module.
getTopLevelDeferredCts :: TcM [Ct]
getTopLevelDeferredCts = getsDeclarations tcsTopLevelDeferredCts

-- | Take the constraints that wait for the end of the module.
takeTopLevelDeferredCts :: TcM [Ct]
takeTopLevelDeferredCts = do
  deferred <- getsDeclarations tcsTopLevelDeferredCts
  modifyDeclarations (\state -> state {tcsTopLevelDeferredCts = []})
  pure deferred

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

-- | Emit a diagnostic (error or warning).
emitDiagnostic :: TcDiagnostic -> TcM ()
emitDiagnostic d = modifyDeclarations $ \s ->
  s {tcsDiagnostics = d : tcsDiagnostics s}

-- | Emit an error diagnostic. Without a span it reports at the
-- declaration being checked, when one is known.
emitError :: Maybe SourceSpan -> TcErrorKind -> TcM ()
emitError loc kind = do
  location <- diagnosticLoc loc
  emitDiagnostic
    TcDiagnostic
      { diagLoc = location,
        diagSeverity = TcError,
        diagKind = kind
      }

-- | Emit a warning diagnostic. The first argument is the name of the GHC
-- warning flag that controls the warning, without @-W@. Without a span it
-- reports at the declaration being checked, when one is known.
emitWarning :: Maybe Text -> Maybe SourceSpan -> TcErrorKind -> TcM ()
emitWarning flag loc kind = do
  location <- diagnosticLoc loc
  emitDiagnostic
    TcDiagnostic
      { diagLoc = location,
        diagSeverity = TcWarning flag,
        diagKind = kind
      }

-- | Where a diagnostic reports: its own span, or the span of the
-- declaration being checked when it has none of its own.
diagnosticLoc :: Maybe SourceSpan -> TcM (Maybe SourceSpan)
diagnosticLoc loc = (loc <|>) <$> asks tcEnvAmbientSpan

-- | Run an action with the span of the declaration it checks, so its
-- span-less diagnostics report there. A declaration the compiler
-- synthesized has no span, and keeps the span of the enclosing one.
withAmbientSpan :: Maybe SourceSpan -> TcM a -> TcM a
withAmbientSpan Nothing action = action
withAmbientSpan sp action = local (\env -> env {tcEnvAmbientSpan = sp}) action

-- | The location of a span of a module of the check, if it has one.
sourceLocation :: SourceSpan -> TcM (Maybe SourceLocation)
sourceLocation span' = (`spanLocationIn` span') <$> asks tcEnvSources

-- | Run a recoverable phase and report whether it emitted any errors.
--
-- The type checker intentionally keeps going after many local errors so later
-- declarations can still be checked. Callers that produce successful
-- elaboration metadata use this to avoid treating a recovered binding as a
-- checked binding.
withErrorTracking :: TcM a -> TcM (a, Bool)
withErrorTracking action = do
  before <- currentErrorCount
  deferredBefore <- getTopLevelDeferredCts
  result <- action
  after <- currentErrorCount
  -- A region with an error already has a diagnostic. The constraints that
  -- it deferred to the end of the module would only add more diagnostics.
  when (after > before) $
    modifyDeclarations $ \state -> state {tcsTopLevelDeferredCts = deferredBefore}
  pure (result, after > before)

-- | Run an action, then discard every change it made to the type-checker
-- state.
--
-- Defaulting uses this to test a candidate type against a class constraint
-- without committing the evidence, the meta-variable solutions, or the
-- diagnostics that the trial produces. The unique supply rolls back too, so
-- the result must not mention a unique that the action allocated.
tcSpeculate :: TcM a -> TcM a
tcSpeculate action = do
  saved <- getTcState
  result <- action
  putTcState saved
  pure result

-- | The checker state at one point, to go back to it.
newtype TcSnapshot = TcSnapshot TcState

saveTcSnapshot :: TcM TcSnapshot
saveTcSnapshot = getsTcState TcSnapshot

-- | Go back to a saved state. The unique supply stays as it is now, so a
-- fresh unique never repeats a unique that was given out after the save.
restoreTcSnapshot :: TcSnapshot -> TcM ()
restoreTcSnapshot (TcSnapshot saved) =
  modifyTcState $ \current -> saved {tcsNextUnique = tcsNextUnique current}

-- | Remove the solutions that the meta-variables got after the save. The
-- tables of the solver stay, thus the checker does not do that work again.
restoreMetaSolutions :: TcSnapshot -> TcM ()
restoreMetaSolutions (TcSnapshot saved) =
  modifyTcState $ \current ->
    current
      { tcsMetaSolutions = tcsMetaSolutions saved,
        tcsLowestSolvedMeta = tcsLowestSolvedMeta saved,
        tcsMetaLevels = IntMap.union (tcsMetaLevels saved) (tcsMetaLevels current),
        tcsEscapedSkolems = tcsEscapedSkolems saved
      }

currentErrorCount :: TcM Int
currentErrorCount =
  getsDeclarations $ length . filter isError . tcsDiagnostics
  where
    isError diagnostic = diagSeverity diagnostic == TcError
