{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The type-checker monad, its environment, its configuration, and its
-- state.
module Aihc.Tc.Monad.State
  ( TcM (..),
    asks,
    local,
    getTcState,
    getsTcState,
    putTcState,
    modifyTcState,
    getsTables,
    modifyTables,
    getsDeclarations,
    modifyDeclarations,
    TcAbort (..),
    runTcM,
    Snapshot (..),
    takeSnapshot,
    abortTc,
    tcAbortMessage,
    tcAbortDiagnostics,
    TcEnv (..),
    TcConfig (..),
    mkTcConfig,
    getDerivingReferences,
    getPrimPackage,
    DerivingTables (..),
    noDerivingTables,
    allDerivingTables,
    getDerivingTables,
    isUnboxStrictFieldsEnabled,
    isCoverageEnabled,
    getWiring,
    getKinds,
    Closedness (..),
    TcBinder (..),
    emptyTcEnv,
    MetaVar (..),
    TcState (..),
    TcTables (..),
    TcDeclarations (..),
    FamilyResultKindUse (..),
    initTcState,
    freshUnique,
    funDepFuel,
    injectivityFuel,
    GivenClosure (..),
    ClosureReductions (..),
    GivenSet (..),
    GivenSearch (..),
    LexicalScope (..),
    insertNewMap,
    replaceMapEntry,
  )
where

import Aihc.Resolve (ModuleSource, OperatorFixity, PackageId (..))
import Aihc.Tc.Annotations (TcAnnotation, TcForeignImportInfo)
import Aihc.Tc.Constraint (Ct (..), TcLevel (..))
import Aihc.Tc.Deriving.References (DerivingReferences)
import Aihc.Tc.Env
  ( ClassInfo (..),
    CompleteSet,
    DataConInfoKey,
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    FamilyEquationIndex,
    InstanceEnv,
    InstanceInfo (..),
    PatSynInfo (..),
    RecordHead (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    emptyFamilyEquationIndex,
    emptyInstanceEnv,
  )
import Aihc.Tc.Error
import Aihc.Tc.Evidence
import Aihc.Tc.Interface (FactEnv, emptyFactEnv)
import Aihc.Tc.Solve.ProofGraph (Components, ProofGraph, VertexKeys)
import Aihc.Tc.Syntax (SourceSpan)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..), mkTcKinds)
import Control.Exception (Exception, evaluate, throw, try)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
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

-- | What the checker records when it makes a meta-variable. One map holds
-- both values, because most meta-variables need both.
data MetaVar = MetaVar
  { -- | The level. See 'TcLevel'.
    metaLevel :: !Int,
    -- | The declared kind.
    metaKind :: !TcType
  }
  deriving (Show)

-- | The mutable state of the type checker.
data TcState = TcState
  { -- | Next unique identifier to allocate.
    tcsNextUnique :: !Int,
    -- | Solutions for meta (unification) variables.
    tcsMetaSolutions :: !(IntMap TcType),
    -- | The lowest key of the meta variables that got a solution since the
    -- start of the current progress measurement. See 'withMetaProgress'.
    tcsLowestSolvedMeta :: !Int,
    -- | The level and the kind of each meta-variable.
    tcsMetas :: !(IntMap MetaVar),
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
      tcsMetas = IntMap.empty,
      tcsSkolemLevels = IntMap.empty,
      tcsMatchSkolems = IntSet.empty,
      tcsCycleBreakers = [],
      tcsEscapedSkolems = IntMap.empty,
      tcsTrackedKindMetas = IntSet.empty,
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

-- | The functional dependency improvements with fresh variables that one
-- declaration can make. An instance chain such as @instance D a b => C a
-- [b]@ with @instance C a b => D a b@ makes the wanted larger at each
-- improvement and does not end. GHC stops it with its reduction depth
-- limit. Here, the improvement stops when the fuel is used, and the wanted
-- stays unsolved with a diagnostic.
funDepFuel :: Int
funDepFuel = 100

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

-- | The names of a scope: its term binders and its type variables. It does
-- not have the givens or the level of the scope.
data LexicalScope = LexicalScope
  { lexicalTerms :: !(Map Entity TcBinder),
    lexicalRecBinders :: !(Set.Set Entity),
    lexicalTyVars :: !(Map Text (TyVarId, TcType)),
    lexicalTyVarTypes :: !(Map Unique TcType)
  }

insertNewMap :: (Ord key, Show key) => String -> key -> value -> Map key value -> TcM (Map key value)
insertNewMap label key value entries =
  case Map.insertLookupWithKey (\_ _ existing -> existing) key value entries of
    (Nothing, entries') -> pure entries'
    (Just _, _) -> abortTc ("duplicate " <> label <> " key: " <> show key)

replaceMapEntry :: (Ord key, Show key) => String -> key -> value -> Map key value -> TcM (Map key value)
replaceMapEntry label key value entries
  | Map.member key entries = pure (Map.insert key value entries)
  | otherwise = abortTc ("missing " <> label <> " key for replacement: " <> show key)
